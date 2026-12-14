unit ai_association_ranking_test;

{$mode objfpc}{$H+}

interface

uses
  SysUtils, fpcunit, testregistry, ai_association_ranking;

type
  TAIAssociationRankingTests = class(TTestCase)
  private
    FPlan: TEvaluationPlan;
    procedure Submit(Item: TModelEvaluation; const Data: string = '';
      const Failure: string = ''; Elapsed: QWord = 1200; WithUsage: Boolean = True);
    procedure Finish(Item: TModelEvaluation; Missed: Integer = 0);
  protected
    procedure SetUp; override;
  published
    procedure QualificationPrecedesScoringInBothModes;
    procedure OpeningOnlyNeedsCaseDescriptions;
    procedure EscalationResetsAllBasicsAndStopsAtMedium;
    procedure MaximumUsesSupportedLevelsAndStopsAtFirstPass;
    procedure TechnicalErrorsAndScoringNeverIncreaseEffort;
    procedure FailureEliminatesOnlyTheAffectedMode;
    procedure RetryPassIsUnstableAndCountsBothAttempts;
    procedure RetryFailureStopsAtTheSecondAttempt;
    procedure ProviderFailuresAndCancellationAreNotRejections;
    procedure ScoresOnlyTheClassifyingCases;
    procedure UnknownUsageStaysPartialAndPricesAreProviderSpecific;
    procedure PlanInterruptionsLeaveTheCurrentCaseUntouched;
    procedure PlanPausePreservesTheQualificationRetry;
    procedure CancellationKeepsThePlanResultInconclusive;
    procedure PlanUsageNeverUsesAPICosts;
    procedure PlanRanksByMedianWithoutChangingAPITiming;
    procedure SortsNumericColumnsAndKeepsMissingTotalsLast;
  end;

implementation

uses
  llmclient, ai_association_benchmark, ai_benchmark_qualification, ai_providers;

const
  FixtureProvider = 'synthetic-local-provider';
  ChargePerCall = 0.000123;

procedure TAIAssociationRankingTests.SetUp;
begin
  inherited SetUp;
  FPlan := BuildEvaluationPlan;
end;

procedure TAIAssociationRankingTests.Submit(Item: TModelEvaluation;
  const Data, Failure: string; Elapsed: QWord; WithUsage: Boolean);
var
  Messages: TLLMMessageArray;
  Response: TLLMResponse;
  Entry: TBenchmarkEntry;
begin
  AssertTrue(Item.Calls < Length(Item.Entries));
  Entry := Item.Entries[Item.Calls];
  Messages := Item.NextMessages;
  AssertEquals(Ord(esRunning), Ord(Item.State));
  AssertEquals(2, Length(Messages));
  AssertEquals(Entry.Messages[1].Content, Messages[1].Content);
  Response := Default(TLLMResponse);
  if Failure = '' then
  begin
    if Data = '' then Response.Content := '{"data":' + Entry.Sample.ExpectedData + '}'
    else Response.Content := '{"data":' + Data + '}';
  end;
  if WithUsage then
  begin
    Response.Usage.PromptTokens := 100;
    Response.Usage.CompletionTokens := 20;
    Response.Usage.TotalTokens := 120;
    Response.Usage.PromptKnown := True;
    Response.Usage.CompletionKnown := True;
    Response.Usage.TotalKnown := True;
    Response.Usage.CostKnown := True;
    Response.Usage.CostUSD := ChargePerCall;
  end;
  Item.RecordResponse(Response, Failure, Elapsed);
end;

procedure TAIAssociationRankingTests.Finish(Item: TModelEvaluation; Missed: Integer);
begin
  while Item.State in [esPending, esRunning] do
    if (Missed > 0) and not Item.Entries[Item.Calls].Qualifier then
    begin
      Submit(Item, '[]');
      Dec(Missed);
    end
    else Submit(Item);
  AssertEquals(0, Missed);
  AssertEquals(Ord(esApproved), Ord(Item.State));
end;

procedure TAIAssociationRankingTests.QualificationPrecedesScoringInBothModes;
var
  Mode: Boolean;
  I, Count: Integer;
  Cases: TBenchmarkCases;
begin
  for Mode := False to True do
  begin
    Cases := QualificationCases(Mode);
    Count := Length(Cases);
    if Mode then AssertEquals(Count + 3, Length(FPlan[Mode]))
    else AssertEquals(Count + 6, Length(FPlan[Mode]));
    for I := 0 to High(FPlan[Mode]) do
    begin
      AssertTrue(FPlan[Mode][I].Qualifier = (I < Count));
      AssertTrue(FPlan[Mode][I].Sample.Complete = Mode);
      AssertEquals(2, Length(FPlan[Mode][I].Messages));
      AssertFalse(FPlan[Mode][I].Retry or FPlan[Mode][I].Scored);
    end;
  end;
end;

procedure TAIAssociationRankingTests.EscalationResetsAllBasicsAndStopsAtMedium;
var Item: TModelEvaluation;
begin
  Item := TModelEvaluation.CreateComparison('OpenAI','gpt-6-luna',False,bfMedium,FPlan[False]);
  try
    AssertEquals(18, Item.MaxCalls);
    AssertEquals('none', Item.Effort);
    Submit(Item);
    Submit(Item);
    Submit(Item, '[]');
    AssertTrue(AdvanceEffort(Item,FPlan[False]));
    AssertEquals(14, Item.MaxCalls);
    AssertEquals('low', Item.Effort);
    AssertEquals(2, Item.Entries[0].PlanIndex);
    AssertEquals(0, Item.Entries[1].PlanIndex);
    AssertEquals(0, Item.Calls);
    AssertEquals(3, Item.Previous.Calls);
    Submit(Item);
    Submit(Item, '[]');
    AssertTrue(AdvanceEffort(Item,FPlan[False]));
    AssertEquals('medium', Item.Effort);
    AssertEquals(0, Item.Entries[0].PlanIndex);
    AssertEquals(10, Item.MaxCalls);
    AssertEquals(0, Length(Item.Entries[0].Answer));
    Submit(Item, '[]');
    AssertFalse(AdvanceEffort(Item,FPlan[False]));
    AssertEquals(Ord(esRejected), Ord(Item.State));
    AssertEquals(2, Item.Previous.Calls);
    AssertEquals('none', Item.Previous.Previous.Effort);
    AssertEquals(0, FPlan[False][0].PlanIndex);
  finally
    Item.Free;
  end;
end;

procedure TAIAssociationRankingTests.MaximumUsesSupportedLevelsAndStopsAtFirstPass;
const Levels: array[0..2] of string = ('disabled','low','high');
var Item: TModelEvaluation; Level: string;
begin
  AssertEquals(10, PlannedCalls(FixtureProvider,'gpt-6-luna',bfMaximum,FPlan[False]));
  AssertEquals(14, PlannedCalls('DeepSeek','deepseek-flash',bfMedium,FPlan[False]));
  AssertEquals(18, PlannedCalls('Google','gemini-3.6-flash',bfMedium,FPlan[False]));
  AssertEquals(14, PlannedCalls('Google','gemini-3.8-flash',bfMedium,FPlan[False]));
  AssertEquals(10, PlannedCalls('Google','gemini-2.5-flash-lite',bfMedium,FPlan[False]));
  AssertEquals(14, PlannedCalls('Google','gemini-2.5-flash-lite',bfMaximum,FPlan[False]));
  Item := TModelEvaluation.CreateComparison('DeepSeek','deepseek-flash',True,bfMaximum,FPlan[True]);
  try
    AssertEquals(19, Item.MaxCalls);
    for Level in Levels do
    begin
      AssertEquals(Level, Item.Effort);
      Submit(Item, '[]');
      AssertTrue(AdvanceEffort(Item,FPlan[True]));
    end;
    AssertEquals('max',Item.Effort);
    Finish(Item);
    AssertEquals(7,Item.Calls);
    AssertEquals(840,Item.Tokens);
    AssertEquals(7 * ChargePerCall,Item.CostUSD,0.0000001);
    AssertEquals(100.0,Item.Points,0.001);
    AssertFalse(AdvanceEffort(Item,FPlan[True]));
  finally
    Item.Free;
  end;
end;

procedure TAIAssociationRankingTests.TechnicalErrorsAndScoringNeverIncreaseEffort;
var Item: TModelEvaluation;
begin
  Item := TModelEvaluation.CreateComparison('OpenAI','gpt-6-luna',False,bfMaximum,FPlan[False]);
  try
    Submit(Item, '', 'timeout');
    AssertEquals(Ord(esInconclusive), Ord(Item.State));
    AssertFalse(AdvanceEffort(Item,FPlan[False]));
  finally
    Item.Free;
  end;
  Item := TModelEvaluation.CreateComparison('OpenAI','gpt-6-luna',False,bfMedium,FPlan[False]);
  try
    Finish(Item, 6);
    AssertEquals(10, Item.Calls);
    AssertEquals('none', Item.Effort);
    AssertFalse(AdvanceEffort(Item,FPlan[False]));
  finally
    Item.Free;
  end;
end;

procedure TAIAssociationRankingTests.OpeningOnlyNeedsCaseDescriptions;
var
  Lazy: TEvaluationPlan;
  Mode: Boolean;
  I: Integer;
begin
  Lazy := BuildEvaluationPlan(False);
  for Mode := False to True do
  begin
    AssertEquals(Length(FPlan[Mode]), Length(Lazy[Mode]));
    for I := 0 to High(Lazy[Mode]) do
    begin
      AssertEquals(FPlan[Mode][I].Sample.Title, Lazy[Mode][I].Sample.Title);
      AssertEquals(0, Length(Lazy[Mode][I].Messages));
    end;
    PrepareEvaluationMessages(Lazy[Mode]);
    for I := 0 to High(Lazy[Mode]) do
    begin
      AssertEquals(2, Length(Lazy[Mode][I].Messages));
      AssertEquals(FPlan[Mode][I].Messages[0].Content, Lazy[Mode][I].Messages[0].Content);
      AssertEquals(FPlan[Mode][I].Messages[1].Content, Lazy[Mode][I].Messages[1].Content);
    end;
  end;
end;

procedure TAIAssociationRankingTests.FailureEliminatesOnlyTheAffectedMode;
var
  NewItem, CompleteItem: TModelEvaluation;
begin
  NewItem := TModelEvaluation.Create(FixtureProvider, 'A', False, False, FPlan[False]);
  CompleteItem := TModelEvaluation.Create(FixtureProvider, 'A', True, False, FPlan[True]);
  try
    Submit(NewItem, '[]');
    AssertEquals(Ord(esRejected), Ord(NewItem.State));
    AssertEquals(1, NewItem.Calls);
    AssertTrue(Pos(FPlan[False][0].Sample.Title, NewItem.Reason) > 0);
    AssertEquals(0.0, NewItem.Points, 0.0001);
    AssertFalse(FPlan[False][0].Scored);
    AssertEquals(Ord(esPending), Ord(CompleteItem.State));
    Finish(CompleteItem);
    AssertEquals(100.0, CompleteItem.Points, 0.0001);
    AssertEquals(Length(FPlan[True]), CompleteItem.Calls);
    AssertEquals(Ord(esRejected), Ord(NewItem.State));
  finally
    NewItem.Free;
    CompleteItem.Free;
  end;
end;

procedure TAIAssociationRankingTests.RetryPassIsUnstableAndCountsBothAttempts;
var
  Item: TModelEvaluation;
begin
  Item := TModelEvaluation.Create(FixtureProvider, 'A', True, True, FPlan[True]);
  try
    Submit(Item, '[[[2],[2]],[[1],[1]],[[3],[3]]]', '', 500);
    AssertEquals(Ord(esRunning), Ord(Item.State));
    AssertEquals(1, Item.Entries[0].Score.Rejected);
    AssertTrue(Item.Entries[1].Retry);
    AssertEquals(Item.Entries[0].Messages[1].Content, Item.Entries[1].Messages[1].Content);
    AssertFalse(FPlan[True][1].Retry);
    Submit(Item, '', '', 1500);
    AssertTrue(Item.Entries[1].Score.Correct);
    AssertEquals(Ord(esUnstable), Ord(Item.State));
    AssertTrue(Item.Reason <> '');
    AssertEquals(2, Item.Calls);
    AssertEquals(1.0, Item.MeanSeconds, 0.0001);
    AssertTrue(Item.TokensKnown and Item.CostKnown);
    AssertEquals(Int64(240), Item.Tokens);
    AssertEquals(2 * ChargePerCall, Item.CostUSD, 0.00000001);
    AssertEquals(0.0, Item.Points, 0.0001);
  finally
    Item.Free;
  end;
end;

procedure TAIAssociationRankingTests.RetryFailureStopsAtTheSecondAttempt;
var
  Item: TModelEvaluation;
begin
  Item := TModelEvaluation.Create(FixtureProvider, 'A', False, True, FPlan[False]);
  try
    Submit(Item);
    Submit(Item, '[]');
    Submit(Item, '[]');
    AssertEquals(3, Item.Calls);
    AssertEquals(Ord(esRejected), Ord(Item.State));
    AssertTrue(Pos(FPlan[False][1].Sample.Title, Item.Reason) > 0);
    try
      Item.NextMessages;
      Fail('An eliminated model cannot be queried again');
    except
      on E: EInvalidOp do ;
    end;
  finally
    Item.Free;
  end;
end;

procedure TAIAssociationRankingTests.ProviderFailuresAndCancellationAreNotRejections;
var
  Failed, Stopped: TModelEvaluation;
begin
  Failed := TModelEvaluation.Create(FixtureProvider, 'A', True, True, FPlan[True]);
  Stopped := TModelEvaluation.Create(FixtureProvider, 'B', True, False, FPlan[True]);
  try
    Submit(Failed);
    Submit(Failed, '', 'Rate limited');
    AssertEquals(Ord(esInconclusive), Ord(Failed.State));
    AssertEquals('Rate limited', Failed.Reason);
    AssertFalse(Failed.Entries[1].Scored);
    AssertEquals(2, Failed.Calls);
    AssertEquals(Int64(240), Failed.Tokens);
    AssertEquals(2 * ChargePerCall, Failed.CostUSD, 0.00000001);
    Submit(Stopped);
    Stopped.Interrupt('');
    AssertEquals(Ord(esStopped), Ord(Stopped.State));
    AssertEquals(1, Stopped.Calls);
    AssertEquals(0.0, Stopped.Points, 0.0001);
  finally
    Failed.Free;
    Stopped.Free;
  end;
end;

procedure TAIAssociationRankingTests.ScoresOnlyTheClassifyingCases;
var
  Item: TModelEvaluation;
begin
  Item := TModelEvaluation.Create(FixtureProvider, 'A', False, True, FPlan[False]);
  try
    while Item.Entries[Item.Calls].Qualifier do Submit(Item);
    Submit(Item, '[[[1],[1]],[[2],[2]]]');
    AssertEquals(0.0, Item.Points, 0.0001);
    Finish(Item);
    AssertEquals(Length(FPlan[False]), Item.Calls);
    AssertEquals((80.0 + 5 * 100.0) / 6, Item.Points, 0.0001);
  finally
    Item.Free;
  end;
end;

procedure TAIAssociationRankingTests.UnknownUsageStaysPartialAndPricesAreProviderSpecific;
var
  Item: TModelEvaluation;
  USD: Double;
begin
  AssertFalse(ProjectedCallCost(FixtureProvider, 'gpt-6-luna', USD));
  Item := TModelEvaluation.Create(FixtureProvider, 'gpt-6-luna', True, False, FPlan[True]);
  try
    Submit(Item, '', '', 500, False);
    Finish(Item);
    AssertFalse(Item.TokensKnown);
    AssertFalse(Item.CostKnown);
    AssertEquals(Int64(Item.Calls - 1) * 120, Item.Tokens);
    AssertEquals((Item.Calls - 1) * ChargePerCall, Item.CostUSD, 0.00000001);
    AssertEquals(100.0, Item.Points, 0.0001);
  finally
    Item.Free;
  end;
end;

procedure TAIAssociationRankingTests.PlanInterruptionsLeaveTheCurrentCaseUntouched;
var
  Item: TModelEvaluation;
  Messages: TLLMMessageArray;
  Index: Integer;
  PreviousAnswer: string;
begin
  Item := TModelEvaluation.Create(ChatGPTProviderId, 'A', False, True, FPlan[False]);
  try
    while Item.Entries[Item.Calls].Qualifier do Submit(Item);
    Submit(Item, '[[[1],[1]],[[2],[2]]]');
    Index := Item.Calls;
    PreviousAnswer := Item.Entries[Index-1].Answer;
    Messages := Item.NextMessages;
    Item.Pause('Plan limit');
    Item.Pause('Repeated notification');
    AssertEquals(Ord(esInconclusive), Ord(Item.State));
    AssertEquals(1, Item.Interruptions);
    AssertTrue(Item.CanResume);
    AssertEquals('Plan limit', Item.Reason);
    try
      Item.NextMessages;
      Fail('Paused evaluations require explicit resumption');
    except
      on E: EInvalidOp do ;
    end;
    Item.Resume;
    AssertFalse(Item.CanResume);
    AssertEquals('', Item.Reason);
    Submit(Item, '', 'Session expired', 30000);
    AssertEquals(2, Item.Interruptions);
    AssertEquals('Session expired', Item.Reason);
    AssertTrue(Item.CanResume);
    AssertEquals(Index, Item.Calls);
    AssertEquals(Int64(Index) * 120, Item.Tokens);
    AssertEquals(Int64(Index) * 1200, Int64(Item.TotalMs));
    AssertEquals(PreviousAnswer, Item.Entries[Index-1].Answer);
    AssertFalse(Item.Entries[Index].Scored);
    AssertEquals('', Item.Entries[Index].Error);
    AssertEquals('', Item.Entries[Index].Answer);
    AssertEquals(0, Item.Entries[Index].Usage.TotalTokens);
    AssertEquals(Int64(0), Int64(Item.Entries[Index].Milliseconds));
    Item.Resume;
    AssertEquals(Messages[1].Content, Item.Entries[Item.Calls].Messages[1].Content);
    Finish(Item);
    AssertEquals(Length(FPlan[False]), Item.Calls);
    AssertEquals((80.0 + 5 * 100.0) / 6, Item.Points, 0.0001);
    AssertEquals(Int64(Item.Calls) * 120, Item.Tokens);
    AssertEquals(2, Item.Interruptions);
    Item.Pause('Late interruption');
    AssertFalse(Item.CanResume);
    AssertEquals(Ord(esApproved), Ord(Item.State));
  finally
    Item.Free;
  end;
end;

procedure TAIAssociationRankingTests.PlanPausePreservesTheQualificationRetry;
var
  Item: TModelEvaluation;
  RetryPasses: Boolean;
begin
  for RetryPasses := False to True do
  begin
    Item := TModelEvaluation.Create(ChatGPTProviderId, 'A', False, True, FPlan[False]);
    try
      Submit(Item, '[]');
      AssertTrue(Item.Entries[1].Retry);
      Submit(Item, '', 'Transport error');
      AssertEquals(Ord(esInconclusive), Ord(Item.State));
      AssertEquals(1, Item.Calls);
      AssertTrue(Item.Entries[1].Retry);
      AssertTrue(Item.CanResume);
      Item.Resume;
      if RetryPasses then
      begin
        Submit(Item);
        AssertEquals(Ord(esUnstable), Ord(Item.State));
      end
      else
      begin
        Submit(Item, '[]');
        AssertEquals(Ord(esRejected), Ord(Item.State));
      end;
      AssertEquals(2, Item.Calls);
      AssertEquals(1, Item.Interruptions);
      AssertFalse(Item.CanResume);
    finally
      Item.Free;
    end;
  end;
end;

procedure TAIAssociationRankingTests.CancellationKeepsThePlanResultInconclusive;
var
  Item: TModelEvaluation;
begin
  Item := TModelEvaluation.Create(ChatGPTProviderId, 'A', True, True, FPlan[True]);
  try
    Item.Pause('Sign in again');
    AssertTrue(Item.CanResume);
    Item.Interrupt('');
    AssertEquals(Ord(esInconclusive), Ord(Item.State));
    AssertEquals('Sign in again', Item.Reason);
    AssertEquals(0, Item.Calls);
    AssertFalse(Item.CanResume);
    try
      Item.Resume;
      Fail('Cancelled evaluations cannot resume');
    except
      on E: EInvalidOp do ;
    end;
  finally
    Item.Free;
  end;
end;

procedure TAIAssociationRankingTests.PlanUsageNeverUsesAPICosts;
var
  Items: TEvaluations;
  USD: Double;
begin
  AssertFalse(ProjectedCallCost(ChatGPTProviderId, 'gpt-6-luna', USD));
  SetLength(Items, 2);
  Items[0] := TModelEvaluation.Create(ChatGPTProviderId, 'gpt-6-luna', True, False, FPlan[True]);
  Items[1] := TModelEvaluation.Create(ChatGPTProviderId, 'A', True, False, FPlan[True]);
  try
    AssertFalse(Items[0].CostKnown);
    Finish(Items[0], 1);
    Submit(Items[1], '', '', 500, False);
    Finish(Items[1]);
    AssertFalse(Items[0].CostKnown);
    AssertFalse(Items[0].Entries[0].Usage.CostKnown);
    AssertEquals(0.0, Items[0].CostUSD, 0.00000001);
    AssertTrue(Items[0].TokensKnown);
    AssertEquals(Int64(Items[0].Calls) * 120, Items[0].Tokens);
    AssertFalse(Items[1].TokensKnown);
    SortApproved(Items, rmCost, False);
    AssertEquals('gpt-6-luna', Items[0].Model);
    SortApproved(Items, rmPoints, True);
    AssertEquals('A', Items[0].Model);
    SortApproved(Items, rmTokens, False);
    AssertEquals('gpt-6-luna', Items[0].Model);
  finally
    Items[0].Free;
    Items[1].Free;
  end;
end;

procedure TAIAssociationRankingTests.PlanRanksByMedianWithoutChangingAPITiming;
var
  Items: TEvaluations;
  Provider: string;
  Plan: Boolean;
begin
  for Plan := False to True do
  begin
    if Plan then Provider := ChatGPTProviderId else Provider := FixtureProvider;
    SetLength(Items, 2);
    Items[0] := TModelEvaluation.Create(Provider, 'A', True, False, FPlan[True]);
    Items[1] := TModelEvaluation.Create(Provider, 'B', True, False, FPlan[True]);
    try
      AssertEquals(0.0, Items[0].MedianSeconds, 0.0001);
      Submit(Items[0], '', '', 30000);
      Submit(Items[0], '', '', 600);
      AssertEquals(15.3, Items[0].MedianSeconds, 0.0001);
      Submit(Items[0], '', '', 500);
      AssertEquals(0.6, Items[0].MedianSeconds, 0.0001);
      while Items[0].State = esRunning do Submit(Items[0], '', '', 500);
      Finish(Items[1]);
      AssertTrue(Items[0].MeanSeconds > Items[1].MeanSeconds);
      AssertTrue(Items[0].MedianSeconds < Items[1].MedianSeconds);
      SortApproved(Items, rmTime, False);
      if Plan then AssertEquals('A', Items[0].Model)
      else AssertEquals('B', Items[0].Model);
      SortApproved(Items, rmTime, True);
      if Plan then AssertEquals('B', Items[0].Model)
      else AssertEquals('A', Items[0].Model);
    finally
      Items[0].Free;
      Items[1].Free;
    end;
  end;
end;

procedure TAIAssociationRankingTests.SortsNumericColumnsAndKeepsMissingTotalsLast;
var
  Items: TEvaluations;
  A, B, C: TModelEvaluation;

  procedure CheckOrder(Metric: TRankMetric; Descending: Boolean;
    First, Second, Third: TModelEvaluation);
  begin
    SortApproved(Items, Metric, Descending);
    AssertEquals(First.Model, Items[0].Model);
    AssertEquals(Second.Model, Items[1].Model);
    AssertEquals(Third.Model, Items[2].Model);
  end;

begin
  A := TModelEvaluation.Create(FixtureProvider, 'Alpha', True, False, FPlan[True]);
  B := TModelEvaluation.Create(FixtureProvider, 'Beta', True, False, FPlan[True]);
  C := TModelEvaluation.Create(FixtureProvider, 'Gamma', True, False, FPlan[True]);
  try
    Finish(A, 1);
    Finish(B);
    Submit(C, '', '', 100, False);
    Finish(C, 2);
    SetLength(Items, 3);
    Items[0] := C;
    Items[1] := A;
    Items[2] := B;
    A.TotalMs := 9000;
    B.TotalMs := 10000;
    C.TotalMs := 8000;
    A.Tokens := 12000;
    B.Tokens := 900;
    A.CostUSD := 0.000009;
    B.CostUSD := 0.000010;
    CheckOrder(rmModel, False, A, B, C);
    CheckOrder(rmPoints, True, B, A, C);
    CheckOrder(rmPoints, False, C, A, B);
    CheckOrder(rmTime, False, C, A, B);
    CheckOrder(rmTime, True, B, A, C);
    CheckOrder(rmTokens, False, B, A, C);
    CheckOrder(rmTokens, True, A, B, C);
    CheckOrder(rmCost, False, A, B, C);
    CheckOrder(rmCost, True, B, A, C);
    A.Effort := 'none';
    B.Effort := 'medium';
    C.Effort := 'high';
    CheckOrder(rmEffort, False, A, B, C);
    CheckOrder(rmEffort, True, C, B, A);
    B.CostUSD := A.CostUSD;
    CheckOrder(rmCost, False, B, A, C);
  finally
    A.Free;
    B.Free;
    C.Free;
  end;
end;

initialization
  RegisterTest(TAIAssociationRankingTests);
end.
