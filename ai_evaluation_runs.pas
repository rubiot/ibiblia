unit ai_evaluation_runs;

{$mode objfpc}{$H+}

interface

uses
  SysUtils, ai_association_ranking;

type
  // This is the entire public record. Personal cases, credentials and endpoints
  // never cross this boundary, even if the history format acquires new fields.
  TCatalogRun = record
    Provider, Model, Effort: string;
    Complete: Boolean;
    BenchmarkVersion, PromptVersion: Integer;
    EvaluatedUTC: TDateTime;
    State: TEvaluationState;
    Points: Double;
    Calls: Integer;
    DurationMS: Int64;
    MedianMS: Double;
    InputTokens, OutputTokens, TotalTokens, CachedTokens, CacheWriteTokens: Int64;
  end;
  TCatalogRuns = array of TCatalogRun;

function ValidCatalogModelID(const ID: string): Boolean;
function ValidCatalogRun(const R: TCatalogRun): Boolean;
function CompareCatalogRun(const A, B: TCatalogRun): Integer;
function SameCatalogConfiguration(const A, B: TCatalogRun): Boolean;
function SameCatalogRun(const A, B: TCatalogRun): Boolean;
function ExportableRuns(const Items: TEvaluations; out Skipped: Integer): TCatalogRuns;

implementation

uses
  Math, ai_association_benchmark, ai_benchmark_qualification, ai_providers,
  ai_model_pricing, llmclient;

function CompareConfiguration(const A, B: TCatalogRun): Integer;
begin
  Result := CompareStr(A.Provider, B.Provider);
  if Result = 0 then Result := CompareStr(A.Model, B.Model);
  if Result = 0 then Result := Ord(A.Complete) - Ord(B.Complete);
  if Result = 0 then Result := CompareStr(A.Effort, B.Effort);
  if Result = 0 then Result := CompareValue(A.BenchmarkVersion, B.BenchmarkVersion);
  if Result = 0 then Result := CompareValue(A.PromptVersion, B.PromptVersion);
end;

function SameCatalogConfiguration(const A, B: TCatalogRun): Boolean;
begin
  Result := CompareConfiguration(A, B) = 0;
end;

function CompareCatalogRun(const A, B: TCatalogRun): Integer;
begin
  Result := CompareConfiguration(A, B);
  if Result = 0 then
    Result := CompareValue(Round(A.EvaluatedUTC * MSecsPerDay), Round(B.EvaluatedUTC * MSecsPerDay));
end;

function SameCatalogRun(const A, B: TCatalogRun): Boolean;
begin
  Result := (CompareCatalogRun(A, B) = 0) and (A.State = B.State) and
    SameValue(A.Points, B.Points, 1E-8) and (A.Calls = B.Calls) and
    (A.DurationMS = B.DurationMS) and SameValue(A.MedianMS, B.MedianMS, 1E-6) and
    (A.InputTokens = B.InputTokens) and (A.OutputTokens = B.OutputTokens) and
    (A.TotalTokens = B.TotalTokens) and (A.CachedTokens = B.CachedTokens) and
    (A.CacheWriteTokens = B.CacheWriteTokens);
end;

function ValidCatalogModelID(const ID: string): Boolean;
var C: Char;
begin
  if (ID = '') or (Length(ID) > 200) or (Copy(LowerCase(ID), 1, 3) = 'sk-') or
    (Pos('://', ID) > 0) or (Pos('..', ID) > 0) then Exit(False);
  for C in ID do
    if not (C in ['0'..'9','A'..'Z','a'..'z','-','+','_',':','.','/']) then Exit(False);
  Result := True;
end;

function ValidCatalogRun(const R: TCatalogRun): Boolean;
const
  // Schema v1 stores the full number of calls, including a possible basic retry.
  BasicCount = 4;
  FullCount: array[Boolean] of Integer = (10, 7);
var Definition: TAIProviderDefinition;
begin
  Result := False;
  if not TryBuiltinAIProvider(R.Provider, Definition) then Exit;
  if (Definition.Id <> R.Provider) or not ValidCatalogModelID(R.Model) then Exit;
  case R.Effort of
    'default','none','disabled','minimal','low','medium','high','xhigh','max','auto': ;
    else Exit;
  end;
  if (R.BenchmarkVersion < 1) or (R.PromptVersion < 1) or
    IsNan(R.EvaluatedUTC) or (R.EvaluatedUTC < 1) or (R.EvaluatedUTC >= 2958466)
    or not (R.State in [esApproved, esRejected, esUnstable]) then Exit;
  if (R.Calls < 1) or (R.Calls > 256) or IsNan(R.Points) or
    (R.Points < 0) or (R.Points > 100) or
    ((R.State <> esApproved) and (R.Points <> 0)) then Exit;
  if R.BenchmarkVersion = 1 then
    case R.State of
      esApproved: if R.Calls <> FullCount[R.Complete] then Exit;
      esRejected: if R.Calls > BasicCount + 1 then Exit;
      esUnstable: if (R.Calls < 2) or (R.Calls > BasicCount + 1) then Exit;
    end;
  if (R.DurationMS < 0) or (R.DurationMS > Int64(High(LongWord)) * R.Calls)
    or IsNan(R.MedianMS) or (R.MedianMS < 0) or (R.MedianMS > R.DurationMS) then Exit;
  if (R.InputTokens < -1) or (R.InputTokens > High(Integer)) or
    (R.OutputTokens < -1) or (R.OutputTokens > High(Integer)) or
    (R.TotalTokens < -1) or (R.TotalTokens > High(Integer)) or
    (R.CachedTokens < 0) or (R.CachedTokens > High(Integer)) or
    (R.CacheWriteTokens < 0) or (R.CacheWriteTokens > High(Integer)) then Exit;
  if (R.InputTokens >= 0) and (R.CachedTokens + R.CacheWriteTokens > R.InputTokens) then Exit;
  if (R.TotalTokens >= 0) and ((R.InputTokens > R.TotalTokens) or
    (R.OutputTokens > R.TotalTokens)) then Exit;
  if (R.InputTokens >= 0) and (R.OutputTokens >= 0) and
    (R.TotalTokens <> R.InputTokens + R.OutputTokens) then Exit;
  Result := True;
end;

function SummarizeRun(Item: TModelEvaluation; const Plan: TBenchmarkEntries;
  out R: TCatalogRun): Boolean;
var
  I, J, LastBasic, Scored: Integer;
  Seen: array of Boolean;
  Entry: TBenchmarkEntry;
  Failed: Boolean;
  Total: Int64;
  Score: Double;
begin
  Result := False;
  R := Default(TCatalogRun);
  if (Item.BenchmarkVersion <> CurrentBenchmarkVersion) or
    (Item.PromptVersion <> CurrentPromptVersion) or
    not (Item.State in [esApproved, esRejected, esUnstable]) or
    (Item.Calls <= 0) or (Item.Calls > Length(Plan)) or (Item.Calls > Length(Item.Entries)) then Exit;
  R.Provider := Item.Provider;
  R.Model := Item.Model;
  R.Effort := Item.Effort;
  R.Complete := Item.Complete;
  R.BenchmarkVersion := Item.BenchmarkVersion;
  R.PromptVersion := Item.PromptVersion;
  R.EvaluatedUTC := Item.EvaluatedUTC;
  R.State := Item.State;
  R.Calls := Item.Calls;
  // Integer durations have an exact median in half milliseconds. A conversion
  // through seconds must never make a one-call median exceed the total.
  R.MedianMS := Round(Item.MedianSeconds * 2000) / 2;
  Score := 0;
  Scored := 0;
  LastBasic := -1;
  Failed := False;
  Seen := nil;
  SetLength(Seen, Length(Plan));
  for I := 0 to Item.Calls-1 do
  begin
    Entry := Item.Entries[I];
    if not Entry.Scored or (Entry.Error <> '') or (Entry.Milliseconds > High(LongWord)) then Exit;
    // Adaptive retries can reorder the basic cases. Compare content, not localized titles.
    J := 0;
    while J < Length(Plan) do
    begin
      if (Plan[J].Qualifier = Entry.Qualifier) and
        (Plan[J].Sample.SourceText = Entry.Sample.SourceText) and
        (Plan[J].Sample.TargetText = Entry.Sample.TargetText) and
        (Plan[J].Sample.InitialData = Entry.Sample.InitialData) and
        (Plan[J].Sample.ExpectedData = Entry.Sample.ExpectedData) then Break;
      Inc(J);
    end;
    if (J = Length(Plan)) or (Entry.Retry <> Failed) then Exit;
    if Entry.Retry then
    begin
      if not Entry.Qualifier or (J <> LastBasic) or (I <> Item.Calls-1) then Exit;
    end
    else if Seen[J] then Exit;
    Seen[J] := True;
    if Entry.Qualifier then
    begin
      if Scored <> 0 then Exit;
      LastBasic := J;
      Failed := QualificationFailure(Entry.Sample, Entry.Score) <> '';
    end
    else
    begin
      if Item.State <> esApproved then Exit;
      Inc(Scored);
      Score := Score + BenchmarkCasePoints(Entry.Score);
    end;
    Inc(R.DurationMS, Entry.Milliseconds);
    with Entry.Usage do
    begin
      if (PromptTokens < 0) or (CompletionTokens < 0) or (TotalTokens < 0) or
        (CachedTokens < 0) or (CacheWriteTokens < 0) then Exit;
      if not PromptKnown and (PromptTokens = 0) then R.InputTokens := -1
      else if R.InputTokens >= 0 then Inc(R.InputTokens, PromptTokens);
      if not CompletionKnown and (CompletionTokens = 0) then R.OutputTokens := -1
      else if R.OutputTokens >= 0 then Inc(R.OutputTokens, CompletionTokens);
      if not CompleteTokenUsage(Entry.Usage, Total) then
      begin
        R.TotalTokens := -1;
        // A contradictory provider breakdown must not turn a completed run into
        // a missing trial, nor allow the catalog to quote an unreliable price.
        if (PromptKnown or (PromptTokens > 0)) and (CompletionKnown or (CompletionTokens > 0)) then
        begin
          R.InputTokens := -1;
          R.OutputTokens := -1;
        end;
      end
      else if R.TotalTokens >= 0 then Inc(R.TotalTokens, Total);
      Inc(R.CachedTokens, CachedTokens);
      Inc(R.CacheWriteTokens, CacheWriteTokens);
    end;
  end;
  if Item.State = esApproved then
  begin
    if (Item.Calls <> Length(Plan)) or (Scored = 0) or Failed then Exit;
    R.Points := Score / Scored;
    if not SameValue(R.Points, Item.Points, 1E-6) then Exit;
  end
  else if (Item.State = esUnstable) and (not Item.Entries[Item.Calls-1].Retry or Failed) then Exit
  else if (Item.State = esRejected) and not Failed then Exit;
  Result := ValidCatalogRun(R);
end;

function ExportableRuns(const Items: TEvaluations; out Skipped: Integer): TCatalogRuns;
var Plan: TEvaluationPlan; Item, Attempt: TModelEvaluation; N: Integer;
begin
  Result := nil;
  Plan := BuildEvaluationPlan(False);
  Skipped := 0;
  N := 0;
  SetLength(Result, Length(Items));
  for Item in Items do
  begin
    Attempt := Item;
    while Assigned(Attempt) do
    begin
      // Live comparisons keep earlier levels in a chain. The history lists them separately.
      if N = Length(Result) then SetLength(Result, 2*N+1);
      if SummarizeRun(Attempt, Plan[Attempt.Complete], Result[N]) then Inc(N)
      else Inc(Skipped);
      Attempt := Attempt.Previous;
    end;
  end;
  SetLength(Result, N);
end;

end.
