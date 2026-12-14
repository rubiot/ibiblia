unit ai_evaluation_catalog_test;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, ai_evaluation_runs;

type
  TEvaluationCatalogTests = class(TTestCase)
  private
    FFile: string;
    function Sample: TCatalogRun;
    procedure WriteBytes(const Text: RawByteString);
    function ReadBytes: RawByteString;
    procedure Reject(const Text: RawByteString);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure BundledCatalogUsesSupportedSchema;
    procedure AcceptsEmptyCatalogWithOptionalBOM;
    procedure OrdersAndRoundTripsAPIsAndSubscriptions;
    procedure MergesDistinctRunsOnceAndRefusesConflicts;
    procedure RejectsExtraFieldsCoercionAndPartialReads;
    procedure RejectsBrokenOversizedAndDeepDocuments;
    procedure FailedSavePreservesOriginalCatalog;
  end;

implementation

uses
  DateUtils, fpjson, jsonparser, ai_evaluation_catalog, ai_association_ranking,
  ai_providers;

procedure TEvaluationCatalogTests.SetUp;
var ID: TGUID;
begin
  inherited SetUp;
  AssertEquals(0, CreateGUID(ID));
  FFile := ExtractFilePath(ParamStr(0)) + GUIDToString(ID) + '.json';
end;

procedure TEvaluationCatalogTests.TearDown;
begin
  if FileExists(FFile) then AssertTrue(DeleteFile(FFile));
  inherited TearDown;
end;

function TEvaluationCatalogTests.Sample: TCatalogRun;
begin
  Result := Default(TCatalogRun);
  Result.Provider := 'OpenAI';
  Result.Model := 'gpt-6-luna';
  Result.Effort := 'none';
  Result.BenchmarkVersion := CurrentBenchmarkVersion;
  Result.PromptVersion := CurrentPromptVersion;
  Result.EvaluatedUTC := EncodeDateTime(2026, 12, 14, 13, 8, 26, 123);
  Result.State := esApproved;
  Result.Points := 96.25;
  Result.Calls := 10;
  Result.DurationMS := 6805;
  Result.MedianMS := 505.5;
  Result.InputTokens := 4200;
  Result.OutputTokens := 302;
  Result.TotalTokens := 4502;
  Result.CachedTokens := 400;
  Result.CacheWriteTokens := 50;
end;

procedure TEvaluationCatalogTests.WriteBytes(const Text: RawByteString);
var Stream: TFileStream;
begin
  Stream := TFileStream.Create(FFile, fmCreate);
  try
    if Length(Text) > 0 then Stream.WriteBuffer(Text[1], Length(Text));
  finally
    Stream.Free;
  end;
end;

function TEvaluationCatalogTests.ReadBytes: RawByteString;
var Stream: TFileStream;
begin
  Stream := TFileStream.Create(FFile, fmOpenRead);
  try
    Result := '';
    SetLength(Result, Stream.Size);
    if Length(Result) > 0 then Stream.ReadBuffer(Result[1], Length(Result));
  finally
    Stream.Free;
  end;
end;

procedure TEvaluationCatalogTests.Reject(const Text: RawByteString);
var Runs: TCatalogRuns;
begin
  WriteBytes(Text);
  AssertFalse('Unexpectedly accepted ' + Copy(Text, 1, 80), LoadCatalog(FFile, Runs));
  AssertEquals('No partial catalog', 0, Length(Runs));
end;

procedure TEvaluationCatalogTests.BundledCatalogUsesSupportedSchema;
var Path: string; Runs: TCatalogRuns;
begin
  Path := ExtractFilePath(ParamStr(0)) + CatalogFileName;
  if not FileExists(Path) then
    Path := ExpandFileName(ExtractFilePath(ParamStr(0)) + '..' + PathDelim + CatalogFileName);
  AssertTrue(LoadCatalog(Path, Runs));
end;

procedure TEvaluationCatalogTests.AcceptsEmptyCatalogWithOptionalBOM;
const WithBOM: RawByteString = #$EF#$BB#$BF'{"runs":[],"schema":1}';
var Runs: TCatalogRuns;
begin
  AssertFalse(LoadCatalog(FFile, Runs));
  WriteBytes(WithBOM);
  AssertTrue(LoadCatalog(FFile, Runs));
  AssertEquals(0, Length(Runs));
  AssertTrue(SaveCatalog(FFile, Runs));
  AssertTrue(LoadCatalog(FFile, Runs));
  AssertEquals(0, Length(Runs));
end;

procedure TEvaluationCatalogTests.OrdersAndRoundTripsAPIsAndSubscriptions;
var Records, Loaded: TCatalogRuns; Original: RawByteString;
begin
  SetLength(Records, 3);
  Records[0] := Sample;
  Records[1] := Sample;
  Records[1].Provider := ChatGPTProviderId;
  Records[1].Complete := True;
  Records[1].Calls := 7;
  Records[1].InputTokens := -1;
  Records[1].OutputTokens := -1;
  Records[1].TotalTokens := -1;
  Records[1].CachedTokens := 0;
  Records[1].CacheWriteTokens := 0;
  Records[2] := Sample;
  Records[2].EvaluatedUTC := IncMilliSecond(Records[0].EvaluatedUTC, -1);
  Records[2].DurationMS := Int64(High(Integer)) + 100;
  AssertTrue(SaveCatalog(FFile, Records));
  Original := ReadBytes;
  AssertTrue(Pos('"api"', Original) > 0);
  AssertTrue(Pos('"subscription"', Original) > 0);
  AssertTrue(Pos('2026-12-14T13:08:26.123Z', Original) > 0);
  AssertEquals(0, Pos('"cost"', Original));
  AssertEquals(0, Pos('"cases"', Original));
  AssertTrue(LoadCatalog(FFile, Loaded));
  AssertEquals(3, Length(Loaded));
  AssertTrue(SameCatalogRun(Records[1], Loaded[0]));
  AssertTrue(SameCatalogRun(Records[2], Loaded[1]));
  AssertTrue(SameCatalogRun(Records[0], Loaded[2]));
  AssertTrue(SaveCatalog(FFile, Loaded));
  AssertEquals(Original, ReadBytes);
end;

procedure TEvaluationCatalogTests.MergesDistinctRunsOnceAndRefusesConflicts;
var Items, Added, Loaded: TCatalogRuns; N: Integer;
begin
  Items := nil;
  SetLength(Added, 3);
  Added[0] := Sample;
  Added[1] := Added[0];
  Added[2] := Added[0];
  Added[2].Effort := 'low';
  Added[2].State := esRejected;
  Added[2].Calls := 1;
  Added[2].Points := 0;
  AssertTrue(MergeCatalog(Items, Added, N));
  AssertEquals(2, N);
  AssertTrue(MergeCatalog(Items, Added, N));
  AssertEquals(0, N);
  AssertEquals(2, Length(Items));
  Added[2].State := esUnstable;
  Added[2].Calls := 2;
  Added[0].EvaluatedUTC := IncDay(Added[0].EvaluatedUTC);
  AssertFalse(MergeCatalog(Items, Added, N));
  AssertEquals(0, N);
  AssertEquals(2, Length(Items));
  AssertEquals(Ord(esRejected), Ord(Items[0].State));
  Added[2].PromptVersion := Added[2].PromptVersion + 1;
  AssertTrue(MergeCatalog(Items, Added, N));
  AssertEquals(2, N);
  AssertTrue(SaveCatalog(FFile, Items));
  AssertTrue(LoadCatalog(FFile, Loaded));
  AssertEquals(4, Length(Loaded));
  AssertEquals(Ord(esUnstable), Ord(Loaded[1].State));
end;

procedure TEvaluationCatalogTests.RejectsExtraFieldsCoercionAndPartialReads;
var Records: TCatalogRuns; Original: string;

  procedure BadField(const Key, Value: string);
  var Doc, Row: TJSONObject;
  begin
    Doc := GetJSON(Original) as TJSONObject;
    try
      Row := Doc.Arrays['runs'].Objects[1];
      if Row.IndexOfName(Key) >= 0 then Row.Delete(Key);
      if Value <> '' then Row.Add(Key, GetJSON(Value));
      Reject(Doc.AsJSON);
    finally
      Doc.Free;
    end;
  end;

begin
  SetLength(Records, 2);
  Records[0] := Sample;
  Records[1] := Records[0];
  Records[1].Effort := 'medium';
  AssertTrue(SaveCatalog(FFile, Records));
  Original := ReadBytes;
  BadField('answer', '"private"');
  BadField('model', '');
  BadField('model', '"sk-not-a-model"');
  BadField('provider', '"custom"');
  BadField('access', '"subscription"');
  BadField('effort', '"ultra"');
  BadField('mode', '"translation"');
  BadField('state', '"stopped"');
  BadField('calls', '"10"');
  BadField('calls', '10.5');
  BadField('calls', '4294967306');
  BadField('points', '100.1');
  BadField('duration_ms', '-1');
  BadField('total_tokens', '1');
  BadField('evaluated_utc', '"2026-12-14T13:08:26.123"');
  BadField('evaluated_utc', '"2026-02-31T13:08:26.123Z"');
  // Identical duplicate runs never inflate a comparison.
  WriteBytes(StringReplace(Original, '"medium"', '"none"', []));
  AssertTrue(LoadCatalog(FFile, Records));
  AssertEquals(1, Length(Records));
end;

procedure TEvaluationCatalogTests.RejectsBrokenOversizedAndDeepDocuments;
var Runs: TCatalogRuns; Stream: TFileStream;
begin
  Reject('');
  Reject('[]');
  Reject('{"schema":2,"runs":[]}');
  Reject('{"schema":"1","runs":[]}');
  Reject('{"schema":1,"runs":[],"extra":"account"}');
  Reject('{"schema":1,"schema":1,"runs":[]}');
  Reject('{"schema":1,"runs":[{}]}');
  Reject('{"schema":1,"runs":[],}');
  Reject('{"schema":1,"runs":[]}{}');
  Reject('{"schema":1,"runs":[]}'#0'trailing');
  Reject(StringOfChar('[', 2000) + StringOfChar(']', 2000));
  Stream := TFileStream.Create(FFile, fmCreate);
  try
    Stream.Size := 8 * 1024 * 1024 + 1;
  finally
    Stream.Free;
  end;
  AssertFalse(LoadCatalog(FFile, Runs));
end;

procedure TEvaluationCatalogTests.FailedSavePreservesOriginalCatalog;
var Items: TCatalogRuns; Original: RawByteString;
begin
  SetLength(Items, 1);
  Items[0] := Sample;
  AssertTrue(SaveCatalog(FFile, Items));
  Original := ReadBytes;
  SetLength(Items, 2);
  Items[1] := Items[0];
  Items[1].Points := 45;
  AssertFalse(SaveCatalog(FFile, Items));
  AssertEquals(Original, ReadBytes);
  Items[1].Model := 'bad model';
  AssertFalse(SaveCatalog(FFile, Items));
  AssertEquals(Original, ReadBytes);
end;

initialization
  RegisterTest(TEvaluationCatalogTests);
end.
