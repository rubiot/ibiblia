unit ai_association_ranking;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, llmclient, ai_association_benchmark;

const
  // Bump independently when the cases/scoring or the prompts change.
  CurrentBenchmarkVersion = 1;
  CurrentPromptVersion = 1;
  RequiredCatalogRuns = 3;

type
  TBasicFailurePolicy = (bfStop, bfRetry, bfMedium, bfMaximum);
  TEvaluationState = (esPending, esRunning, esApproved, esRejected,
    esUnstable, esInconclusive, esStopped);
  TRankMetric = (rmModel, rmPoints, rmTime, rmTokens, rmCost, rmDate, rmEffort);
  TEvaluationPlan = array[Boolean] of TBenchmarkEntries;

  TCatalogSummary = record
    Runs, Passed, Rejected, Unstable: Integer;
    MeanPoints, MedianSeconds: Double;
    InputTokens, OutputTokens: Int64;
  end;

  TModelEvaluation = class
  private
    FProvider: string;
    FChatGPTPlan, FCanResume: Boolean;
    FInterruptions: Integer;
    FConfirmFailure: Boolean;
    FPoints, FMedian: Double;
    FScored, FMedianCalls: Integer;
    FLevels: TReasoningEfforts;
    FPrevious: TModelEvaluation;
    FMaxCalls: Integer;
    procedure RecordUsage(const Usage: TLLMUsage; Elapsed: QWord);
  public
    Model, Reason, Effort: string;
    EvaluatedUTC: TDateTime;
    BenchmarkVersion, PromptVersion: Integer;
    Complete: Boolean;
    State: TEvaluationState;
    Entries: TBenchmarkEntries;
    Calls: Integer;
    TotalMs: QWord;
    Tokens: Int64;
    CostUSD: Double;
    TokensKnown, CostKnown: Boolean;
    Summary: TCatalogSummary;
    constructor CreateSummary(const ProviderID, ModelID: string; ForCompletion: Boolean;
      const Stats: TCatalogSummary);
    constructor Create(const ProviderID, ModelID: string; ForCompletion, ConfirmFailure: Boolean;
      const Plan: TBenchmarkEntries);
    constructor CreateComparison(const ProviderID, ModelID: string; ForCompletion: Boolean;
      Policy: TBasicFailurePolicy; const Plan: TBenchmarkEntries);
    destructor Destroy; override;
    constructor CreateSaved(const ProviderID, ModelID: string; ForCompletion: Boolean;
      const SavedEntries: TBenchmarkEntries; SavedState: TEvaluationState;
      SavedPoints: Double; SavedInterruptions: Integer);
    function NextMessages: TLLMMessageArray;
    procedure RecordResponse(const Response: TLLMResponse; const Failure: string; Elapsed: QWord);
    procedure Pause(const Failure: string);
    procedure Resume;
    procedure Interrupt(const Failure: string);
    function MeanSeconds: Double;
    function MedianSeconds: Double;
    function RankingSeconds: Double;
    function Points: Double;
    function StatusText: string;
    property Provider: string read FProvider;
    property Previous: TModelEvaluation read FPrevious;
    property MaxCalls: Integer read FMaxCalls;
    property CanResume: Boolean read FCanResume;
    property Interruptions: Integer read FInterruptions;
  end;
  TEvaluations = array of TModelEvaluation;

function BuildEvaluationPlan(IncludeMessages: Boolean = True): TEvaluationPlan;
function EffortOrder(const Effort: string): Integer;
function PlannedCalls(const Provider, Model: string; Policy: TBasicFailurePolicy;
  const Plan: TBenchmarkEntries): Integer;
function AdvanceEffort(var Item: TModelEvaluation; const Plan: TBenchmarkEntries): Boolean;
procedure PrepareEvaluationMessages(var Entries: TBenchmarkEntries);
function ProjectedCallCost(const Provider, Model: string; out USD: Double): Boolean;
procedure SortApproved(var Items: TEvaluations; Metric: TRankMetric; Descending: Boolean);

implementation

uses
  Math, ai_model_pricing, ai_benchmark_qualification, ai_providers;

function EffortOrder(const Effort: string): Integer;
begin
  case Effort of
    'none', 'disabled': Result := 0;
    'minimal': Result := 1;
    'low': Result := 2;
    'medium': Result := 3;
    'high': Result := 4;
    'xhigh': Result := 5;
    'max': Result := 6;
    'auto': Result := 7;
    else Result := 8;
  end;
end;

resourcestring
  SWaiting = 'Waiting';
  SRunning = 'Testing';
  SQualified = 'Qualified';
  SRejected = 'Disqualified';
  SUnstable = 'Unstable';
  SInconclusive = 'Inconclusive';
  SStopped = 'Stopped';
  SRetryPassed = 'Passed only on the second attempt.';

procedure PrepareEvaluationMessages(var Entries: TBenchmarkEntries);
var I: Integer;
begin
  for I := 0 to High(Entries) do
    if Length(Entries[I].Messages) = 0 then
      Entries[I].Messages := BenchmarkMessages(Entries[I].Sample);
end;

function BuildEvaluationPlan(IncludeMessages: Boolean): TEvaluationPlan;
var
  Mode: Boolean;
  Standard: TBenchmarkCases;
  Sample: TBenchmarkCase;

  procedure AddCase(const Value: TBenchmarkCase; Basic: Boolean);
  var N: Integer;
  begin
    N := Length(Result[Mode]);
    SetLength(Result[Mode], N+1);
    Result[Mode][N].PlanIndex := N;
    Result[Mode][N].Qualifier := Basic;
    Result[Mode][N].Sample := Value;
  end;

begin
  Result := Default(TEvaluationPlan);
  Standard := StandardBenchmarkCases;
  for Mode := False to True do
  begin
    for Sample in QualificationCases(Mode) do AddCase(Sample, True);
    for Sample in Standard do
      if Sample.Complete = Mode then AddCase(Sample, False);
    if IncludeMessages then PrepareEvaluationMessages(Result[Mode]);
  end;
end;

function ProjectedCallCost(const Provider, Model: string; out USD: Double): Boolean;
var Usage: TLLMUsage;
begin
  if UsesChatGPTPlan(Provider) then
  begin
    USD := 0;
    Exit(False);
  end;
  // A planning reference only. Final totals use the usage of each individual response.
  Usage := Default(TLLMUsage);
  Usage.PromptTokens := 450;
  Usage.CompletionTokens := 50;
  Usage.TotalTokens := 500;
  Result := EstimateModelCost(Provider, Model, Usage, USD);
end;

constructor TModelEvaluation.Create(const ProviderID, ModelID: string;
  ForCompletion, ConfirmFailure: Boolean; const Plan: TBenchmarkEntries);
begin
  inherited Create;
  FProvider := ProviderID;
  FChatGPTPlan := UsesChatGPTPlan(ProviderID);
  Model := ModelID;
  Effort := 'default';
  BenchmarkVersion := CurrentBenchmarkVersion;
  PromptVersion := CurrentPromptVersion;
  Complete := ForCompletion;
  FConfirmFailure := ConfirmFailure;
  Entries := Copy(Plan);
  FMaxCalls := Length(Plan);
  TokensKnown := True;
  CostKnown := not FChatGPTPlan;
end;

function ComparisonLevels(const Provider, Model: string; Policy: TBasicFailurePolicy): TReasoningEfforts;
var Level: string;
begin
  Result := nil;
  if Policy in [bfStop, bfRetry] then
  begin
    SetLength(Result, 1);
    Result[0] := FastResponseEffort(Provider, Model);
    Exit;
  end;
  for Level in AssociationEfforts(Provider, Model) do
  begin
    if (Policy = bfMedium) and (EffortOrder(Level) > EffortOrder('medium')) then Continue;
    Insert(Level, Result, Length(Result));
  end;
  if Length(Result) = 0 then
  begin
    SetLength(Result, 1);
    Result[0] := 'default';
  end;
end;

function CallLimit(const Plan: TBenchmarkEntries; Levels: Integer): Integer;
var I: Integer;
begin
  // Qualification can be attempted at each level. Scoring runs at most once.
  Result := Length(Plan);
  for I := 0 to High(Plan) do
    if Plan[I].Qualifier then Inc(Result, Levels-1);
end;

function PlannedCalls(const Provider, Model: string; Policy: TBasicFailurePolicy;
  const Plan: TBenchmarkEntries): Integer;
begin
  Result := CallLimit(Plan, Length(ComparisonLevels(Provider, Model, Policy)));
end;

constructor TModelEvaluation.CreateComparison(const ProviderID, ModelID: string;
  ForCompletion: Boolean; Policy: TBasicFailurePolicy; const Plan: TBenchmarkEntries);
begin
  Create(ProviderID, ModelID, ForCompletion, Policy = bfRetry, Plan);
  FLevels := ComparisonLevels(ProviderID, ModelID, Policy);
  Effort := FLevels[0];
  FMaxCalls := CallLimit(Plan, Length(FLevels));
end;

destructor TModelEvaluation.Destroy;
begin
  FPrevious.Free;
  inherited Destroy;
end;

function AdvanceEffort(var Item: TModelEvaluation; const Plan: TBenchmarkEntries): Boolean;
var
  Next: TModelEvaluation;
  Failed: Integer;
  Entry: TBenchmarkEntry;
begin
  Result := False;
  if (Item.State <> esRejected) or (Length(Item.FLevels) < 2) or (Item.Calls < 1) then Exit;
  Failed := Item.Entries[Item.Calls-1].PlanIndex;
  if (Failed < 0) or (Failed > High(Plan)) or not Plan[Failed].Qualifier then Exit;
  Next := TModelEvaluation.Create(Item.Provider, Item.Model, Item.Complete, False, Plan);
  try
    Next.FLevels := Copy(Item.FLevels, 1, Length(Item.FLevels)-1);
    Next.Effort := Next.FLevels[0];
    Next.FMaxCalls := CallLimit(Plan, Length(Next.FLevels));
    // Try the last failure first, but require every basic case again at this effort.
    Entry := Next.Entries[Failed];
    Delete(Next.Entries, Failed, 1);
    Insert(Entry, Next.Entries, 0);
    Next.FPrevious := Item;
    Item := Next;
    Next := nil;
    Result := True;
  finally
    Next.Free;
  end;
end;

constructor TModelEvaluation.CreateSummary(const ProviderID, ModelID: string;
  ForCompletion: Boolean; const Stats: TCatalogSummary);
begin
  Create(ProviderID, ModelID, ForCompletion, False, nil);
  Summary := Stats;
  State := esInconclusive;
  TokensKnown := False;
  CostKnown := False;
end;

constructor TModelEvaluation.CreateSaved(const ProviderID, ModelID: string;
  ForCompletion: Boolean; const SavedEntries: TBenchmarkEntries;
  SavedState: TEvaluationState; SavedPoints: Double; SavedInterruptions: Integer);
var I: Integer;
begin
  Create(ProviderID, ModelID, ForCompletion, False, SavedEntries);
  State := SavedState;
  Calls := Length(Entries);
  FInterruptions := SavedInterruptions;
  for I := 0 to Calls-1 do
  begin
    Inc(TotalMs, Entries[I].Milliseconds);
    if not Entries[I].Qualifier then Inc(FScored);
  end;
  // Preserve the original score, even if the scoring algorithm changes.
  FPoints := SavedPoints * FScored;
end;

function TModelEvaluation.NextMessages: TLLMMessageArray;
begin
  if not (State in [esPending, esRunning]) or (Calls >= Length(Entries)) then
    raise EInvalidOp.Create('Evaluation finished');
  State := esRunning;
  Result := Entries[Calls].Messages;
end;

procedure TModelEvaluation.RecordUsage(const Usage: TLLMUsage; Elapsed: QWord);
var Count: Int64; Amount: Double;
begin
  Inc(TotalMs, Elapsed);
  if CompleteTokenUsage(Usage, Count) then Inc(Tokens, Count)
  else TokensKnown := False;
  if FChatGPTPlan then Exit;
  if EstimateModelCost(FProvider, Model, Usage, Amount) then CostUSD := CostUSD + Amount
  else CostKnown := False;
end;

procedure TModelEvaluation.RecordResponse(const Response: TLLMResponse;
  const Failure: string; Elapsed: QWord);
var
  Index: Integer;
  Entry: TBenchmarkEntry;
  Problem: string;
begin
  if State <> esRunning then raise EInvalidOp.Create('No active request');
  if FChatGPTPlan and (Failure <> '') then
  begin
    Pause(Failure);
    Exit;
  end;
  Index := Calls;
  Entry := Entries[Index];
  Entry.Answer := Response.Content;
  Entry.Usage := Response.Usage;
  if FChatGPTPlan then
  begin
    Entry.Usage.CostKnown := False;
    Entry.Usage.CostUSD := 0;
  end;
  Entry.Milliseconds := Elapsed;
  Entry.Error := Failure;
  Entries[Index] := Entry;
  Inc(Calls);
  RecordUsage(Entry.Usage, Elapsed);
  if Failure <> '' then
  begin
    Interrupt(Failure);
    Exit;
  end;
  Entry.Score := EvaluateBenchmarkResponse(Entry.Sample, Entry.Answer);
  Entry.Scored := True;
  Entries[Index] := Entry;
  if Entry.Qualifier then
  begin
    Problem := QualificationFailure(Entry.Sample, Entry.Score);
    if (Problem <> '') and FConfirmFailure and not Entry.Retry then
    begin
      // The first failure already rules out a stable pass. Retry only that case.
      SetLength(Entries, Calls+1);
      Entries[Calls] := Default(TBenchmarkEntry);
      Entries[Calls].Sample := Entry.Sample;
      Entries[Calls].Messages := Entry.Messages;
      Entries[Calls].Qualifier := True;
      Entries[Calls].Retry := True;
      Exit;
    end;
    if Problem <> '' then
    begin
      State := esRejected;
      Reason := Entry.Sample.Title + ' · ' + Problem;
      Exit;
    end;
    if Entry.Retry then
    begin
      State := esUnstable;
      Reason := Entry.Sample.Title + ' · ' + SRetryPassed;
      Exit;
    end;
  end
  else
  begin
    FPoints := FPoints + BenchmarkCasePoints(Entry.Score);
    Inc(FScored);
  end;
  if Calls = Length(Entries) then
  begin
    if FScored > 0 then State := esApproved
    else State := esInconclusive;
  end;
end;

procedure TModelEvaluation.Pause(const Failure: string);
begin
  if not FChatGPTPlan or not (State in [esPending, esRunning]) then Exit;
  // Calls indexes the next case, including a pending qualification retry.
  Inc(FInterruptions);
  State := esInconclusive;
  FCanResume := True;
  Reason := Failure;
end;

procedure TModelEvaluation.Resume;
begin
  if not FCanResume then raise EInvalidOp.Create('Evaluation is not paused');
  FCanResume := False;
  State := esRunning;
  Reason := '';
end;

procedure TModelEvaluation.Interrupt(const Failure: string);
begin
  FCanResume := False;
  if not (State in [esPending, esRunning]) then Exit;
  if Failure = '' then State := esStopped else State := esInconclusive;
  Reason := Failure;
end;

function TModelEvaluation.MeanSeconds: Double;
begin
  if Calls = 0 then Exit(0);
  Result := TotalMs / (1000.0 * Calls);
end;

function TModelEvaluation.MedianSeconds: Double;
var
  Times: array of Double;
  I, J: Integer;
  Milliseconds: Double;
begin
  if Calls = 0 then Exit(0);
  // Sorting may compare the same evaluation many times between responses.
  if FMedianCalls = Calls then Exit(FMedian);
  SetLength(Times, Calls);
  for I := 0 to Calls-1 do
  begin
    Milliseconds := Entries[I].Milliseconds;
    J := I;
    while (J > 0) and (Times[J-1] > Milliseconds) do
    begin
      Times[J] := Times[J-1];
      Dec(J);
    end;
    Times[J] := Milliseconds;
  end;
  FMedian := (Times[(Calls-1) div 2] + Times[Calls div 2]) / 2000;
  FMedianCalls := Calls;
  Result := FMedian;
end;

function TModelEvaluation.RankingSeconds: Double;
begin
  if Summary.Runs > 0 then Exit(Summary.MedianSeconds);
  if FChatGPTPlan then Result := MedianSeconds
  else Result := MeanSeconds;
end;

function TModelEvaluation.Points: Double;
begin
  if (Summary.Runs > 0) and (State = esApproved) then Exit(Summary.MeanPoints);
  if (State <> esApproved) or (FScored = 0) then Exit(0);
  Result := FPoints / FScored;
end;

function TModelEvaluation.StatusText: string;
begin
  Result := '';
  case State of
    esPending: Result := SWaiting;
    esRunning: Result := SRunning;
    esApproved: Result := SQualified;
    esRejected: Result := SRejected;
    esUnstable: Result := SUnstable;
    esInconclusive: Result := SInconclusive;
    esStopped: Result := SStopped;
  end;
end;

procedure SortApproved(var Items: TEvaluations; Metric: TRankMetric; Descending: Boolean);

  function Compare(A, B: TModelEvaluation): Integer;
  begin
    // Missing totals always follow complete measurements in both directions.
    if (Metric = rmCost) and (A.CostKnown <> B.CostKnown) then
      Exit(Ord(B.CostKnown) - Ord(A.CostKnown));
    if (Metric = rmTokens) and (A.TokensKnown <> B.TokensKnown) then
      Exit(Ord(B.TokensKnown) - Ord(A.TokensKnown));
    Result := 0;
    case Metric of
      rmModel: Result := CompareText(A.Model, B.Model);
      rmPoints: Result := CompareValue(A.Points, B.Points);
      rmTime: Result := CompareValue(A.RankingSeconds, B.RankingSeconds);
      rmTokens: if A.TokensKnown then Result := CompareValue(A.Tokens, B.Tokens);
      rmCost: if A.CostKnown then Result := CompareValue(A.CostUSD, B.CostUSD);
      rmDate: Result := CompareValue(A.EvaluatedUTC, B.EvaluatedUTC);
      rmEffort: Result := EffortOrder(A.Effort) - EffortOrder(B.Effort);
    end;
    if Descending then Result := -Result;
    if Result = 0 then Result := CompareValue(B.Points, A.Points);
    if Result = 0 then Result := CompareStr(A.Model, B.Model);
  end;

var I, J: Integer; Item: TModelEvaluation;
begin
  if Metric = rmCost then
  begin
    I := 0;
    while (I < Length(Items)) and Items[I].FChatGPTPlan do Inc(I);
    if I = Length(Items) then Exit;
  end;
  for I := 1 to High(Items) do
  begin
    Item := Items[I];
    J := I;
    while (J > 0) and (Compare(Items[J-1], Item) > 0) do
    begin
      Items[J] := Items[J-1];
      Dec(J);
    end;
    Items[J] := Item;
  end;
end;

end.
