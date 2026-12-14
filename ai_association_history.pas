unit ai_association_history;

{$mode objfpc}{$H+}

interface

uses
  SysUtils, ai_association_ranking;

function EvaluationHistoryDirectory: string;
function SaveEvaluation(const Directory, Provider: string; Item: TModelEvaluation): Boolean;
// The caller owns the returned evaluations.
function LoadEvaluations(const Directory, Provider: string; out ReadErrors: Boolean): TEvaluations;

implementation

uses
  Classes, DateUtils, Math, fpjson, jsonparser, sha1, export_file_staging,
  ai_association_benchmark, ai_providers, llmclient;

const
  HistorySchema = 1;
  MaxFileSize = 8 * 1024 * 1024;
  MaxCases = 256;
  SavedStates = [esApproved, esRejected, esUnstable];
  StateNames: array[esApproved..esUnstable] of string =
    ('approved', 'rejected', 'unstable');

function EvaluationHistoryDirectory: string;
var Folder: string;
begin
  {$IFDEF MSWINDOWS}
  Folder := GetEnvironmentVariable('LOCALAPPDATA');
  if Folder = '' then Folder := GetEnvironmentVariable('APPDATA');
  {$ELSE}
  Folder := GetEnvironmentVariable('XDG_DATA_HOME');
  if Folder = '' then Folder := IncludeTrailingPathDelimiter(GetUserDir) + '.local/share';
  {$ENDIF}
  if Folder = '' then Folder := GetAppConfigDir(False);
  Result := IncludeTrailingPathDelimiter(Folder) + 'iBiblia' + PathDelim + 'association-history';
end;

function ProviderPrefix(const Provider: string): string;
begin
  Result := SHA1Print(SHA1String(Provider)) + '-';
end;

function HistoryFileName(const Provider, Model, Effort: string; Complete: Boolean): string;
begin
  // The provider ID already distinguishes custom endpoints and subscription access.
  Result := ProviderPrefix(Provider) +
    SHA1Print(SHA1String(Model + #0 + Effort + #0 + IntToStr(Ord(Complete)))) + '.json';
end;

function EncodeEntry(const Entry: TBenchmarkEntry): TJSONObject;
var Messages: TJSONArray; Message: TLLMMessage;
begin
  Result := TJSONObject.Create(['basic', Entry.Qualifier, 'retry', Entry.Retry,
    'answer', Entry.Answer, 'ms', Int64(Entry.Milliseconds)]);
  with Entry.Sample do
    Result.Add('sample', TJSONObject.Create(['title', Title, 'source', SourceText,
      'target', TargetText, 'initial', InitialData, 'expected', ExpectedData,
      'focus', FocusData, 'grouping', GroupingData]));
  with Entry.Score do
    Result.Add('score', TJSONObject.Create(['valid_json', ValidJSON, 'conformant', Conformant,
      'preserved', Preserved, 'correct', Correct, 'received', Received, 'rejected', Rejected,
      'applied', Applied, 'expected', Expected, 'exact', Exact, 'grouped', Grouped,
      'focus_hits', FocusHits, 'focus_total', FocusTotal, 'actual_data', ActualData,
      'exact_data', ExactData, 'grouped_data', GroupedData, 'wrong_data', WrongData,
      'missing_data', MissingData]));
  with Entry.Usage do
    Result.Add('usage', TJSONObject.Create(['prompt', PromptTokens,
      'completion', CompletionTokens, 'total', TotalTokens, 'prompt_known', PromptKnown,
      'completion_known', CompletionKnown, 'total_known', TotalKnown, 'cached', CachedTokens,
      'cache_write', CacheWriteTokens, 'cost_known', CostKnown, 'usd', CostUSD,
      'request_utc', DateToISO8601(RequestUTC, True)]));
  Messages := TJSONArray.Create;
  Result.Add('messages', Messages);
  for Message in Entry.Messages do
    Messages.Add(TJSONObject.Create(['role', Message.Role, 'content', Message.Content]));
end;

function EncodeEvaluation(Item: TModelEvaluation): string;
var Doc: TJSONObject; Rows: TJSONArray; I: Integer;
begin
  Doc := TJSONObject.Create(['schema', HistorySchema, 'provider', Item.Provider,
    'model', Item.Model, 'complete', Item.Complete, 'effort', Item.Effort,
    'benchmark_version', Item.BenchmarkVersion, 'prompt_version', Item.PromptVersion,
    'evaluated_utc', DateToISO8601(Item.EvaluatedUTC, True), 'state', StateNames[Item.State],
    'points', Item.Points, 'tokens', Item.Tokens, 'tokens_known', Item.TokensKnown,
    'usd', Item.CostUSD, 'cost_known', Item.CostKnown, 'interruptions', Item.Interruptions]);
  try
    if Item.State <> esApproved then Doc.Add('reason', Item.Reason);
    Rows := TJSONArray.Create;
    Doc.Add('cases', Rows);
    for I := 0 to Item.Calls-1 do Rows.Add(EncodeEntry(Item.Entries[I]));
    Result := Doc.AsJSON;
  finally
    Doc.Free;
  end;
end;

function SaveEvaluation(const Directory, Provider: string; Item: TModelEvaluation): Boolean;
var Stage: TExportFileStaging; Text, Path: string; Stream: TFileStream; I: Integer;
begin
  Result := False;
  if not Assigned(Item) or (Directory = '') or (Provider = '') or
     (Provider <> Item.Provider) or (Item.Model = '') or (Item.Effort = '') or
     not (Item.State in SavedStates) or (Item.Calls < 1) or (Item.Calls > MaxCases) or
     (Item.Calls > Length(Item.Entries)) then Exit;
  // Never serialize pending cases or transport failures, including login errors.
  for I := 0 to Item.Calls-1 do
    if not Item.Entries[I].Scored or (Item.Entries[I].Error <> '') then Exit;
  try
    if Item.EvaluatedUTC = 0 then Item.EvaluatedUTC := LocalTimeToUniversal(Now);
    Text := EncodeEvaluation(Item);
    if (Length(Text) > MaxFileSize) or not ForceDirectories(Directory) then Exit;
    Path := IncludeTrailingPathDelimiter(Directory) +
      HistoryFileName(Provider, Item.Model, Item.Effort, Item.Complete);
    Stage := TExportFileStaging.Create(Path);
    try
      Stream := TFileStream.Create(Stage.StagingFileName, fmCreate);
      try
        Stream.WriteBuffer(Text[1], Length(Text));
      finally
        Stream.Free;
      end;
      Stage.Publish;
      Result := True;
    finally
      Stage.Free;
    end;
  except
    // A history failure must not abort the comparison or replace earlier results.
    on Exception do Result := False;
  end;
end;

procedure DecodeEntry(Row: TJSONObject; IsComplete: Boolean; out Entry: TBenchmarkEntry);
var Obj: TJSONObject; Messages: TJSONArray; I: Integer; Elapsed: Int64;
begin
  Entry := Default(TBenchmarkEntry);
  Entry.Qualifier := Row.Booleans['basic'];
  Entry.Retry := Row.Booleans['retry'];
  Entry.Answer := Row.Strings['answer'];
  Elapsed := Row.Int64s['ms'];
  if (Elapsed < 0) or (Elapsed > High(LongWord)) then
    raise EConvertError.Create('Invalid case duration');
  Entry.Milliseconds := Elapsed;
  Obj := Row.Objects['sample'];
  with Entry.Sample do
  begin
    Complete := IsComplete;
    Title := Obj.Strings['title'];
    SourceText := Obj.Strings['source'];
    TargetText := Obj.Strings['target'];
    InitialData := Obj.Strings['initial'];
    ExpectedData := Obj.Strings['expected'];
    FocusData := Obj.Strings['focus'];
    GroupingData := Obj.Strings['grouping'];
  end;
  Obj := Row.Objects['score'];
  with Entry.Score do
  begin
    ValidJSON := Obj.Booleans['valid_json'];
    Conformant := Obj.Booleans['conformant'];
    Preserved := Obj.Booleans['preserved'];
    Correct := Obj.Booleans['correct'];
    Received := Obj.Integers['received'];
    Rejected := Obj.Integers['rejected'];
    Applied := Obj.Integers['applied'];
    Expected := Obj.Integers['expected'];
    Exact := Obj.Integers['exact'];
    Grouped := Obj.Integers['grouped'];
    FocusHits := Obj.Integers['focus_hits'];
    FocusTotal := Obj.Integers['focus_total'];
    ActualData := Obj.Strings['actual_data'];
    ExactData := Obj.Strings['exact_data'];
    GroupedData := Obj.Strings['grouped_data'];
    WrongData := Obj.Strings['wrong_data'];
    MissingData := Obj.Strings['missing_data'];
  end;
  Entry.Scored := True;
  Obj := Row.Objects['usage'];
  with Entry.Usage do
  begin
    PromptTokens := Obj.Integers['prompt'];
    CompletionTokens := Obj.Integers['completion'];
    TotalTokens := Obj.Integers['total'];
    PromptKnown := Obj.Booleans['prompt_known'];
    CompletionKnown := Obj.Booleans['completion_known'];
    TotalKnown := Obj.Booleans['total_known'];
    CachedTokens := Obj.Integers['cached'];
    CacheWriteTokens := Obj.Integers['cache_write'];
    CostKnown := Obj.Booleans['cost_known'];
    CostUSD := Obj.Floats['usd'];
    RequestUTC := ISO8601ToDate(Obj.Strings['request_utc'], True);
  end;
  Messages := Row.Arrays['messages'];
  SetLength(Entry.Messages, Messages.Count);
  for I := 0 to Messages.Count-1 do
  begin
    Entry.Messages[I].Role := Messages.Objects[I].Strings['role'];
    Entry.Messages[I].Content := Messages.Objects[I].Strings['content'];
  end;
end;

function DecodeEvaluation(Doc: TJSONObject; const Provider, FileName: string): TModelEvaluation;
var
  Model, Effort, Status: string;
  State: TEvaluationState;
  Complete: Boolean;
  Rows: TJSONArray;
  Entries: TBenchmarkEntries;
  Item: TModelEvaluation;
  Score: Double;
  I: Integer;
begin
  Result := nil;
  if (Doc.Integers['schema'] <> HistorySchema) or (Doc.Strings['provider'] <> Provider) then Exit;
  Model := Doc.Strings['model'];
  Effort := Doc.Strings['effort'];
  Complete := Doc.Booleans['complete'];
  if (Model = '') or (Effort = '') or
    (FileName <> HistoryFileName(Provider, Model, Effort, Complete)) then Exit;
  Status := Doc.Strings['state'];
  if Status = StateNames[esApproved] then State := esApproved
  else if Status = StateNames[esRejected] then State := esRejected
  else if Status = StateNames[esUnstable] then State := esUnstable
  else Exit;
  Score := Doc.Floats['points'];
  if IsNan(Score) or (Score < 0) or (Score > 100) then Exit;
  Rows := Doc.Arrays['cases'];
  if (Rows.Count < 1) or (Rows.Count > MaxCases) then Exit;
  SetLength(Entries, Rows.Count);
  for I := 0 to Rows.Count-1 do DecodeEntry(Rows.Objects[I], Complete, Entries[I]);
  if Entries[High(Entries)].Qualifier = (State = esApproved) then Exit;
  Item := TModelEvaluation.CreateSaved(Provider, Model, Complete, Entries, State,
    Score, Doc.Integers['interruptions']);
  try
    Item.Effort := Effort;
    Item.BenchmarkVersion := Doc.Integers['benchmark_version'];
    Item.PromptVersion := Doc.Integers['prompt_version'];
    Item.EvaluatedUTC := ISO8601ToDate(Doc.Strings['evaluated_utc'], True);
    if State <> esApproved then Item.Reason := Doc.Strings['reason'];
    Item.Tokens := Doc.Int64s['tokens'];
    Item.TokensKnown := Doc.Booleans['tokens_known'];
    if not UsesChatGPTPlan(Provider) then
    begin
      Item.CostUSD := Doc.Floats['usd'];
      Item.CostKnown := Doc.Booleans['cost_known'];
    end;
    if (Item.BenchmarkVersion < 1) or (Item.PromptVersion < 1) or
       (Item.EvaluatedUTC <= 0) or (Item.Interruptions < 0) or (Item.Tokens < 0) or
       IsNan(Item.CostUSD) or IsInfinite(Item.CostUSD) or (Item.CostUSD < 0) then Exit;
    Result := Item;
    Item := nil;
  finally
    Item.Free;
  end;
end;

function LoadEvaluation(const Directory, Provider, FileName: string): TModelEvaluation;
var Stream: TFileStream; Doc: TJSONData;
begin
  Result := nil;
  try
    Stream := TFileStream.Create(IncludeTrailingPathDelimiter(Directory) + FileName,
      fmOpenRead or fmShareDenyNone);
    try
      if (Stream.Size = 0) or (Stream.Size > MaxFileSize) then Exit;
      Doc := GetJSON(Stream);
    finally
      Stream.Free;
    end;
    try
      if Doc is TJSONObject then Result := DecodeEvaluation(TJSONObject(Doc), Provider, FileName);
    finally
      Doc.Free;
    end;
  except
    // A corrupt or incompatible file should not hide the remaining evaluations.
    on Exception do Result := nil;
  end;
end;

function LoadEvaluations(const Directory, Provider: string; out ReadErrors: Boolean): TEvaluations;
var Found: TSearchRec; Item: TModelEvaluation; Pattern: string;
begin
  Result := nil;
  ReadErrors := False;
  if (Directory = '') or (Provider = '') or not DirectoryExists(Directory) then Exit;
  Pattern := IncludeTrailingPathDelimiter(Directory) + ProviderPrefix(Provider) + '*.json';
  if FindFirst(Pattern, faAnyFile, Found) <> 0 then Exit;
  try
    repeat
      if ((Found.Attr and faDirectory) <> 0) or (Pos('.exporting-', Found.Name) > 0) then Continue;
      Item := LoadEvaluation(Directory, Provider, Found.Name);
      if Assigned(Item) then Insert(Item, Result, Length(Result))
      else ReadErrors := True;
    until FindNext(Found) <> 0;
  finally
    FindClose(Found);
  end;
end;

end.
