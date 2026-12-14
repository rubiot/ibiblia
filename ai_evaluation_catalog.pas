unit ai_evaluation_catalog;

{$mode objfpc}{$H+}

interface

uses
  ai_evaluation_runs;

const
  CatalogFileName = 'iBiblia.evaluations.json';

function LoadCatalog(const FileName: string; out Runs: TCatalogRuns): Boolean;
function SaveCatalog(const FileName: string; const Runs: TCatalogRuns): Boolean;
// Identical runs count once. A conflicting result for the same run aborts the merge.
function MergeCatalog(var Dest: TCatalogRuns; const Added: TCatalogRuns;
  out NewCount: Integer): Boolean;

implementation

uses
  Classes, SysUtils, DateUtils, Math, LazUTF8, fpjson, jsonparser, jsonscanner,
  ai_association_ranking, ai_providers, export_file_staging;

const
  CatalogSchema = 1;
  MaxBytes = 8 * 1024 * 1024;
  MaxRuns = 10000;
  RunFieldCount = 18;
  UTF8BOM: RawByteString = #$EF#$BB#$BF;
  StateNames: array[esApproved..esUnstable] of string =
    ('approved', 'rejected', 'unstable');
  AccessNames: array[Boolean] of string = ('api', 'subscription');
  ModeNames: array[Boolean] of string = ('new', 'complete');

type
  PCatalogRun = ^TCatalogRun;

function CompareRuns(A, B: Pointer): Integer;
begin
  Result := CompareCatalogRun(PCatalogRun(A)^, PCatalogRun(B)^);
end;

function MergeCatalog(var Dest: TCatalogRuns; const Added: TCatalogRuns;
  out NewCount: Integer): Boolean;
var
  Index: TFPList;
  Combined: TCatalogRuns;
  I, Existing: Integer;

  function IncludeRuns(const Rows: TCatalogRuns): Boolean;
  var J, N: Integer; Current, Previous: PCatalogRun;
  begin
    Result := False;
    if Length(Rows) > MaxRuns then Exit;
    for J := 0 to High(Rows) do
    begin
      if not ValidCatalogRun(Rows[J]) then Exit;
      Index.Add(@Rows[J]);
    end;
    Index.Sort(@CompareRuns);
    N := 0;
    Previous := nil;
    for J := 0 to Index.Count-1 do
    begin
      Current := PCatalogRun(Index[J]);
      if Assigned(Previous) and (CompareCatalogRun(Previous^, Current^) = 0) then
      begin
        if not SameCatalogRun(Previous^, Current^) then Exit;
        Continue;
      end;
      if N >= MaxRuns then Exit;
      Index[N] := Current;
      Previous := Current;
      Inc(N);
    end;
    Index.Count := N;
    Result := True;
  end;

begin
  Result := False;
  NewCount := 0;
  // Sort references only. Neither input is modified during validation.
  Index := TFPList.Create;
  try
    if not IncludeRuns(Dest) then Exit;
    Existing := Index.Count;
    if not IncludeRuns(Added) then Exit;
    SetLength(Combined, Index.Count);
    for I := 0 to Index.Count-1 do Combined[I] := PCatalogRun(Index[I])^;
    Dest := Combined;
    NewCount := Index.Count - Existing;
    Result := True;
  finally
    Index.Free;
  end;
end;

function EncodeRun(const R: TCatalogRun): string;
var Row: TJSONObject;
begin
  // Only synthetic test metrics and public identifiers belong in a catalog.
  Row := TJSONObject.Create([
    'provider', R.Provider, 'access', AccessNames[UsesChatGPTPlan(R.Provider)],
    'model', R.Model, 'mode', ModeNames[R.Complete], 'effort', R.Effort,
    'benchmark_version', R.BenchmarkVersion, 'prompt_version', R.PromptVersion,
    'evaluated_utc', DateToISO8601(R.EvaluatedUTC, True),
    'state', StateNames[R.State], 'points', R.Points, 'calls', R.Calls,
    'duration_ms', R.DurationMS, 'median_ms', R.MedianMS,
    'input_tokens', R.InputTokens, 'output_tokens', R.OutputTokens,
    'total_tokens', R.TotalTokens, 'cached_tokens', R.CachedTokens,
    'cache_write_tokens', R.CacheWriteTokens]);
  try
    Result := Row.AsJSON;
  finally
    Row.Free;
  end;
end;

function SaveCatalog(const FileName: string; const Runs: TCatalogRuns): Boolean;
var
  Stage: TExportFileStaging;
  Stream: TFileStream;
  Items: TCatalogRuns;
  I, Count: Integer;

  procedure WriteText(const S: string);
  begin
    if Stream.Position + Length(S) > MaxBytes then raise ERangeError.Create('Catalog size');
    Stream.WriteBuffer(S[1], Length(S));
  end;

begin
  Result := False;
  Items := nil;
  try
    if not MergeCatalog(Items, Runs, Count) then Exit;
    Stage := TExportFileStaging.Create(FileName);
    try
      Stream := TFileStream.Create(Stage.StagingFileName, fmCreate);
      try
        WriteText('{'#10'  "schema": ' + IntToStr(CatalogSchema) + ','#10'  "runs": [');
        for I := 0 to High(Items) do
        begin
          if I > 0 then WriteText(',');
          WriteText(#10'    ' + EncodeRun(Items[I]));
        end;
        WriteText(#10'  ]'#10'}'#10);
      finally
        Stream.Free;
      end;
      Stage.Publish;
      Result := True;
    finally
      Stage.Free;
    end;
  except
    on Exception do Result := False;
  end;
end;

function Field(Row: TJSONObject; const Key: string; Kind: TJSONType): TJSONData;
begin
  Result := Row.Find(Key);
  if not Assigned(Result) or (Result.JSONType <> Kind) then
    raise EConvertError.Create('Invalid catalog field');
end;

function Whole(Row: TJSONObject; const Key: string): Int64;
var Value: TJSONNumber;
begin
  Value := TJSONNumber(Field(Row, Key, jtNumber));
  if not (Value.NumberType in [ntInteger, ntInt64]) then
    raise EConvertError.Create('Invalid catalog integer');
  Result := Value.AsInt64;
end;

function PositiveInt(Row: TJSONObject; const Key: string): Integer;
var Value: Int64;
begin
  Value := Whole(Row, Key);
  if (Value < 1) or (Value > High(Integer)) then
    raise EConvertError.Create('Invalid catalog count');
  Result := Value;
end;

function DecodeRun(Row: TJSONObject; out R: TCatalogRun): Boolean;
var Value: string;
begin
  Result := False;
  if Row.Count <> RunFieldCount then Exit;
  R.Provider := Field(Row, 'provider', jtString).AsString;
  if Field(Row, 'access', jtString).AsString <> AccessNames[UsesChatGPTPlan(R.Provider)] then Exit;
  R.Model := Field(Row, 'model', jtString).AsString;
  Value := Field(Row, 'mode', jtString).AsString;
  if Value = ModeNames[False] then R.Complete := False
  else if Value = ModeNames[True] then R.Complete := True
  else Exit;
  R.Effort := Field(Row, 'effort', jtString).AsString;
  R.BenchmarkVersion := PositiveInt(Row, 'benchmark_version');
  R.PromptVersion := PositiveInt(Row, 'prompt_version');
  Value := Field(Row, 'evaluated_utc', jtString).AsString;
  if Length(Value) <> 24 then Exit;
  R.EvaluatedUTC := ISO8601ToDate(Value, True);
  if DateToISO8601(R.EvaluatedUTC, True) <> Value then Exit;
  Value := Field(Row, 'state', jtString).AsString;
  if Value = StateNames[esApproved] then R.State := esApproved
  else if Value = StateNames[esRejected] then R.State := esRejected
  else if Value = StateNames[esUnstable] then R.State := esUnstable
  else Exit;
  R.Points := Field(Row, 'points', jtNumber).AsFloat;
  R.Calls := PositiveInt(Row, 'calls');
  R.DurationMS := Whole(Row, 'duration_ms');
  R.MedianMS := Field(Row, 'median_ms', jtNumber).AsFloat;
  R.InputTokens := Whole(Row, 'input_tokens');
  R.OutputTokens := Whole(Row, 'output_tokens');
  R.TotalTokens := Whole(Row, 'total_tokens');
  R.CachedTokens := Whole(Row, 'cached_tokens');
  R.CacheWriteTokens := Whole(Row, 'cache_write_tokens');
  Result := not IsNan(R.Points) and not IsInfinite(R.Points) and
    not IsNan(R.MedianMS) and not IsInfinite(R.MedianMS);
end;

// Check the structural limits before fpjson recursively allocates the document.
function BoundedDocument(const Text: RawByteString): Boolean;
var Scanner: TJSONScanner; Depth, Objects, Fields, RootFields: Integer;
begin
  Result := False;
  if (Pos(#0, Text) > 0) or (FindInvalidUTF8Codepoint(PChar(Text), Length(Text)) >= 0) then Exit;
  Scanner := TJSONScanner.Create(Text, [joStrict, joUTF8]);
  try
    Depth := 0;
    Objects := 0;
    Fields := 0;
    RootFields := 0;
    repeat
      case Scanner.FetchToken of
        tkEOF: Break;
        tkCurlyBraceOpen:
          begin
            if not (Depth in [0,2]) then Exit;
            Inc(Objects);
            if Objects > MaxRuns+1 then Exit;
            Inc(Depth);
            Fields := 0;
          end;
        tkSquaredBraceOpen:
          begin
            if Depth <> 1 then Exit;
            Inc(Depth);
          end;
        tkCurlyBraceClose, tkSquaredBraceClose: Dec(Depth);
        tkColon: if Depth = 1 then
          begin
            Inc(RootFields);
            if RootFields > 2 then Exit;
          end
        else
          begin
            Inc(Fields);
            if Fields > RunFieldCount then Exit;
          end;
        tkString, tkNumber:
          if (Depth = 2) or (Length(Scanner.CurTokenString) > 1024) then Exit;
        tkTrue, tkFalse, tkNull: Exit;
      end;
    until False;
    Result := Depth = 0;
  finally
    Scanner.Free;
  end;
end;

function LoadCatalog(const FileName: string; out Runs: TCatalogRuns): Boolean;
var
  Stream: TFileStream;
  Text: RawByteString;
  Parser: TJSONParser;
  Doc: TJSONData;
  Rows: TJSONArray;
  Decoded: TCatalogRuns;
  I, Count: Integer;
begin
  Result := False;
  Runs := nil;
  try
    Stream := TFileStream.Create(FileName, fmOpenRead or fmShareDenyWrite);
    try
      if (Stream.Size < 2) or (Stream.Size > MaxBytes) then Exit;
      SetLength(Text, Stream.Size);
      Stream.ReadBuffer(Text[1], Length(Text));
    finally
      Stream.Free;
    end;
    if Copy(Text, 1, 3) = UTF8BOM then Delete(Text, 1, 3);
    if not BoundedDocument(Text) then Exit;
    Parser := TJSONParser.Create(Text, [joStrict, joUTF8]);
    try
      Doc := Parser.Parse;
    finally
      Parser.Free;
    end;
    try
      if not (Doc is TJSONObject) or (Doc.Count <> 2) or
        (Whole(TJSONObject(Doc), 'schema') <> CatalogSchema) then Exit;
      Rows := TJSONArray(Field(TJSONObject(Doc), 'runs', jtArray));
      if Rows.Count > MaxRuns then Exit;
      SetLength(Decoded, Rows.Count);
      for I := 0 to Rows.Count-1 do
        if not (Rows.Items[I] is TJSONObject) or not DecodeRun(Rows.Objects[I], Decoded[I]) then Exit;
      Result := MergeCatalog(Runs, Decoded, Count);
    finally
      Doc.Free;
    end;
  except
    on Exception do Result := False;
  end;
end;

end.
