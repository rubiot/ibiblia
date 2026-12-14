unit ai_processing_manager_test;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, SyncObjs, fpcunit, testregistry, ai_flows,
  ai_processing_manager, ai_batch_work_item, llmclient, Verse;

type
  TAIProcessingManagerTests = class(TTestCase)
  private
    FManager: TAIProcessingManager;
    FControl: TObject;
    FFlow: IAIVerseFlow;
    FCancelled, FCompleted, FFailed: Integer;
    FCallbackOnWorker: Boolean;
    FReleaseInCallback, FReleaseRefused: Boolean;
    procedure StateChanged(Sender: TObject; JobIndex: Integer;
      NewState: TAIJobState; ErrorMsg: string);
    procedure JobCompleted(Sender: TObject; JobIndex: Integer; Result: TAIFlowResult);
    procedure StartJobs(Count: Integer);
    procedure StartPlan(Count, InterruptAt: Integer);
    procedure WaitPaused;
    procedure VerifyQuotaPause(Streaming: Boolean);
    procedure WaitStopped;
    procedure WaitCalls(Count: Integer);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure CancelReturnsWhileRequestIsBlocked;
    procedure CancellationAfterDequeueDoesNotCallClient;
    procedure CompletedBeforeCancelRemainsAvailable;
    procedure CancelDuringRetryBackoffDoesNotRetry;
    procedure FailureReturningAfterCancelIsNotRetried;
    procedure LateResponseIsNotParsedOrApplied;
    procedure RetryAndNewBatchWorkAfterWorkersStop;
    procedure RetryCannotRequeueExcludedOrPreviousBatchIndexes;
    procedure PendingCountsDoNotDoubleCountTerminalQueue;
    procedure CancelledFormKeepsTimerAndBlocksCloseUntilStopped;
    procedure ForcedBatchReleaseWaitsOutsideUIAndDetachesCallbacks;
    procedure ActiveBorrowedVerseCannotBeReleasedInBackground;
    procedure ReentrantReleaseIsRefusedUntilPumpReturns;
    procedure ResolvedConnectionStaysFrozenAfterProcessingStarts;
    procedure CompletionWorkerPreservesPairsThroughRetryAndReview;
    procedure MixedBatchUsesEffortOfEachAssociationPrompt;
    procedure APIResumeUsesEffortOfNewConnection;
    procedure PlanStopsAtHTTPQuotaAndResumesInOrder;
    procedure PlanStopsAtStreamQuotaAndResumesInOrder;
    procedure ManualPlanPauseCompletesCurrentAndHoldsNext;
    procedure ManualPlanPausePreservesTemporaryErrorWithoutRetry;
    procedure PlanCanCancelWhilePaused;
    procedure PlanRetriesOnlyTemporaryRefusalsWithinBound;
    procedure PlanRequiresSameAccountForReauthorization;
    procedure ExplicitAPIResumeKeepsPriorUsageAndSkipsChangedVerses;
    procedure StaleOnlyResumeLeavesNothingToRetry;
    procedure InterruptedStreamRequiresExplicitResume;
  end;

implementation

uses
  Forms, Graphics, LResources, formaiprocessing, ai_association_flow, DateUtils,
  ai_chatgpt_http, ai_chatgpt_responses, ai_chatgpt_session, ai_effective_settings,
  ai_providers;

type
  TTestControl = class
  public
    RequestEntered, ReleaseRequest, FactoryEntered, ReleaseFactory, Disposed: TEvent;
    Calls, Parses, Applies: LongInt;
    CapturedProvider, CapturedModel, CapturedApiKey, FlowProvider: string;
    Reply, LastVerseMessage: string;
    BlockRequest: Integer;
    BlockFactory, FailFirst: Boolean;
    PlanTest, Streaming: Boolean;
    InterruptAt, FailureCount, InvalidReplyAt: Integer;
    FailureKind: TChatGPTFailureKind;
    Requests, Efforts: array[1..64] of string;
    Fast: array[1..64] of Boolean;
    constructor Create;
    destructor Destroy; override;
  end;

  TFakeClient = class(TBaseLLMClient)
  private
    FControl: TTestControl;
  protected
    function HttpPostJson(const Url, JsonBody: string;
      const ExtraHeaders: array of string): string; override;
  public
    constructor Create(Control: TTestControl);
    function AskChatCompletions(const Messages: array of TLLMMessage): TLLMResponse; override;
  end;

  TTestManager = class(TAIProcessingManager)
  private
    FControl: TTestControl;
  protected
    function CreateLLMClient(const Provider, Model, ApiKey: string): TBaseLLMClient; override;
  public
    constructor Create(Control: TTestControl; Parallel: Integer = 1);
    constructor CreateResolved(Control: TTestControl; const Connection: TAIResolvedConnection);
    destructor Destroy; override;
  end;

  TFakeFlow = class(TInterfacedObject, IAIVerseFlow)
  private
    FControl: TTestControl;
  public
    constructor Create(Control: TTestControl);
    function Name: string;
    function OutputFormat: TLLMOutputFormat;
    procedure PrepareRequest(AVerse: TVerse; out Messages: array of TLLMMessage);
    function BuildMessages(AVerse: TVerse): TLLMMessageArray;
    function ParseResponse(const RawContent: string; AVerse: TVerse): TAIFlowResult;
    procedure ApplyResult(ResultObj: TAIFlowResult; AVerse: TVerse);
    function RequiresIndividualClient: Boolean;
    function ModelOverride: string;
    function ApiKeyOverride: string;
    function ProviderOverride: string;
  end;

function AtomicValue(var Value: LongInt): LongInt;
begin
  Result := InterlockedCompareExchange(Value, 0, 0);
end;

function NewItems(Count: Integer): TAIBatchWorkItemList;
var
  I: Integer;
  Data: TVerseData;
begin
  Result := TAIBatchWorkItemList.Create;
  for I := 0 to Count - 1 do
  begin
    Data := Default(TVerseData);
    Data.ReferenceID := '1,1,' + IntToStr(I + 1);
    Data.ReferenceName := 'Genesis 1:' + IntToStr(I + 1);
    Data.OriginalText := 'source';
    Data.TranslatedText := 'destination';
    Result.AddItem(TAIBatchWorkItem.Create(1, Data));
  end;
end;

constructor TTestControl.Create;
begin
  inherited Create;
  RequestEntered := TEvent.Create(nil, True, False, '');
  ReleaseRequest := TEvent.Create(nil, True, False, '');
  FactoryEntered := TEvent.Create(nil, True, False, '');
  ReleaseFactory := TEvent.Create(nil, True, False, '');
  Disposed := TEvent.Create(nil, True, False, '');
end;

destructor TTestControl.Destroy;
begin
  RequestEntered.Free;
  ReleaseRequest.Free;
  FactoryEntered.Free;
  ReleaseFactory.Free;
  Disposed.Free;
  inherited Destroy;
end;

constructor TFakeClient.Create(Control: TTestControl);
begin
  inherited Create(Control.CapturedModel, Control.CapturedApiKey);
  FProvider := Control.CapturedProvider;
  FControl := Control;
end;

procedure SimulatePlanFailure(Control: TTestControl);
var Stream: TChatGPTResponseStream;
begin
  case Control.FailureKind of
    cfTransient: RaiseChatGPTFailure('subscription_sharing_usage_unavailable',503);
    cfUnsupported: RaiseChatGPTFailure('subscription_sharing_unsupported_capability',400);
    cfSignIn: RaiseChatGPTFailure('subscription_sharing_invalid_user',401);
    cfInterrupted: RaiseChatGPTConnectionFailure(True);
    cfLimit:
      if Control.Streaming then
      begin
        Stream := TChatGPTResponseStream.Create;
        try
          Stream.Feed('data: {"type":"response.output_text.delta","delta":"partial"}'#10#10);
          Stream.Feed('data: {"type":"response.failed","response":{"error":'+
            '{"code":"subscription_sharing_usage_limit_exceeded","message":"private"}}}'#10#10);
        finally
          Stream.Free;
        end;
      end
      else RaiseChatGPTHTTPFailure(
        '{"error":{"code":"subscription_sharing_usage_limit_exceeded","message":"private"}}',
        429,'req_fixture');
  end;
end;

function TFakeClient.AskChatCompletions(const Messages: array of TLLMMessage): TLLMResponse;
var
  Call: Integer;
begin
  Call := InterlockedIncrement(FControl.Calls);
  FControl.Efforts[Call] := ReasoningEffort;
  FControl.Fast[Call] := PreferFastResponse;
  if FControl.PlanTest then FControl.Requests[Call] := Messages[0].Content;
  if Length(Messages) > 1 then FControl.LastVerseMessage := Messages[1].Content;
  if Call = FControl.BlockRequest then
  begin
    FControl.RequestEntered.SetEvent;
    if FControl.ReleaseRequest.WaitFor(5000) <> wrSignaled then
      raise Exception.Create('Test request was not released');
  end;
  if FControl.FailFirst and (Call = 1) then
    raise Exception.Create('Simulated request failure');
  if FControl.PlanTest and (Call >= FControl.InterruptAt) and
     (Call < FControl.InterruptAt + FControl.FailureCount) then
    SimulatePlanFailure(FControl);
  Result := Default(TLLMResponse);
  if FControl.PlanTest then
  begin
    Result.Usage.PromptTokens := 11;
    Result.Usage.CompletionTokens := 5;
    Result.Usage.TotalTokens := 16;
    Result.Usage.CostKnown := True;
    Result.Usage.CostUSD := 0.0004;
  end;
  Result.Content := 'proposal';
  if Call = FControl.InvalidReplyAt then Result.Content := 'invalid';
  if FControl.Reply <> '' then Result.Content := FControl.Reply;
end;

function TFakeClient.HttpPostJson(const Url, JsonBody: string;
  const ExtraHeaders: array of string): string;
begin
  Result := '';
  raise Exception.Create('Network access is not allowed in this test client');
end;

constructor TTestManager.Create(Control: TTestControl; Parallel: Integer);
begin
  inherited Create('model', 'test-key', Parallel, False);
  FControl := Control;
end;

constructor TTestManager.CreateResolved(Control: TTestControl; const Connection: TAIResolvedConnection);
begin
  inherited Create(Connection, 1);
  FControl := Control;
end;

destructor TTestManager.Destroy;
var
  Control: TTestControl;
begin
  Control := FControl;
  inherited Destroy;
  Control.Disposed.SetEvent;
end;

function TTestManager.CreateLLMClient(const Provider, Model, ApiKey: string): TBaseLLMClient;
begin
  FControl.CapturedProvider := Provider;
  FControl.CapturedModel := Model;
  FControl.CapturedApiKey := ApiKey;
  if FControl.BlockFactory then
  begin
    FControl.FactoryEntered.SetEvent;
    if FControl.ReleaseFactory.WaitFor(5000) <> wrSignaled then
      raise Exception.Create('Test client factory was not released');
  end;
  Result := TFakeClient.Create(FControl);
end;

constructor TFakeFlow.Create(Control: TTestControl);
begin
  inherited Create;
  FControl := Control;
end;

function TFakeFlow.OutputFormat: TLLMOutputFormat;
begin
  Result := lofText;
end;

function TFakeFlow.Name: string;
begin Result := 'test'; end;

procedure TFakeFlow.PrepareRequest(AVerse: TVerse; out Messages: array of TLLMMessage);
begin end;

function TFakeFlow.BuildMessages(AVerse: TVerse): TLLMMessageArray;
begin
  Result := nil;
  SetLength(Result, 1);
  Result[0].Role := 'user';
  Result[0].Content := 'offline test';
  if FControl.PlanTest then Result[0].Content := AVerse.ReferenceID;
end;

function TFakeFlow.ParseResponse(const RawContent: string; AVerse: TVerse): TAIFlowResult;
begin
  InterlockedIncrement(FControl.Parses);
  Result := TAIFlowResult.Create;
  if RawContent = 'invalid' then Result.ParseError := 'Simulated invalid suggestion';
end;

procedure TFakeFlow.ApplyResult(ResultObj: TAIFlowResult; AVerse: TVerse);
begin
  InterlockedIncrement(FControl.Applies);
  ResultObj.SetAcceptedDestinationText('proposal');
end;

function TFakeFlow.RequiresIndividualClient: Boolean;
begin Result := False; end;
function TFakeFlow.ModelOverride: string;
begin Result := 'model'; end;
function TFakeFlow.ApiKeyOverride: string;
begin Result := 'test-key'; end;
function TFakeFlow.ProviderOverride: string;
begin Result := FControl.FlowProvider; end;

procedure TAIProcessingManagerTests.SetUp;
begin
  FControl := TTestControl.Create;
  FManager := TTestManager.Create(TTestControl(FControl));
  FManager.OnJobStateChange := @StateChanged;
  FManager.OnJobCompleted := @JobCompleted;
  FFlow := TFakeFlow.Create(TTestControl(FControl));
  FCancelled := 0;
  FCompleted := 0;
  FFailed := 0;
  FCallbackOnWorker := False;
  FReleaseInCallback := False;
  FReleaseRefused := False;
end;

procedure TAIProcessingManagerTests.TearDown;
begin
  TTestControl(FControl).ReleaseRequest.SetEvent;
  TTestControl(FControl).ReleaseFactory.SetEvent;
  if Assigned(FManager) then
  begin
    FManager.CancelAll;
    FManager.Free;
  end
  else
    TTestControl(FControl).Disposed.WaitFor(10000);
  FFlow := nil;
  if TTestControl(FControl).PlanTest then ClearChatGPTSession;
  FControl.Free;
end;

procedure TAIProcessingManagerTests.StateChanged(Sender: TObject; JobIndex: Integer;
  NewState: TAIJobState; ErrorMsg: string);
begin
  FCallbackOnWorker := FCallbackOnWorker or (GetCurrentThreadID <> MainThreadID);
  if FReleaseInCallback and (NewState = ajsCompleted) then
  begin
    try
      ReleaseAIProcessingBatch(FManager);
    except
      on E: Exception do FReleaseRefused := True;
    end;
  end;
  case NewState of
    ajsCompleted: Inc(FCompleted);
    ajsFailed: Inc(FFailed);
    ajsCancelled: Inc(FCancelled);
  end;
end;

procedure TAIProcessingManagerTests.JobCompleted(Sender: TObject; JobIndex: Integer;
  Result: TAIFlowResult);
begin
  FCallbackOnWorker := FCallbackOnWorker or (GetCurrentThreadID <> MainThreadID);
  AssertTrue('Completed result stays available to review', Result.AcceptedDestinationTextSet);
end;

procedure TAIProcessingManagerTests.StartJobs(Count: Integer);
var
  Items: TAIBatchWorkItemList;
begin
  Items := NewItems(Count);
  try
    FManager.StartBatch(FFlow, Items);
  finally
    Items.Free;
  end;
end;

procedure SetTestPlan(const ID: string);
var Names: TStringList;
begin
  Names := TStringList.Create;
  try
    Names.Add('plan-model');
    ActivateChatGPTSession('synthetic-session','Fixture',IncHour(LocalTimeToUniversal(Now)),
      Names,Names,ID);
  finally
    Names.Free;
  end;
end;

procedure TAIProcessingManagerTests.StartPlan(Count, InterruptAt: Integer);
var Control: TTestControl;
begin
  Control := TTestControl(FControl);
  Control.PlanTest := True;
  Control.InterruptAt := InterruptAt;
  if Control.FailureCount = 0 then Control.FailureCount := 1;
  SetTestPlan('test-workspace');
  FreeAndNil(FManager);
  Control.Disposed.ResetEvent;
  // A high API parallelism setting must never start multiple subscription workers.
  FManager := TTestManager.Create(Control,8);
  FManager.ConfigureResolvedConnection(ChatGPTProviderId,'plan-model','');
  FManager.MaxRetries := 1;
  FManager.RetryBaseDelay := 1;
  FManager.OnJobStateChange := @StateChanged;
  FManager.OnJobCompleted := @JobCompleted;
  StartJobs(Count);
end;

procedure TAIProcessingManagerTests.WaitPaused;
var Deadline: QWord;
begin
  Deadline := GetTickCount64 + 5000;
  repeat
    FManager.PumpApply;
    if FManager.IsPaused then Exit;
    AssertFalse('A paused batch must not end',FManager.IsStopped);
    Sleep(5);
  until GetTickCount64 >= Deadline;
  Fail('Manager did not pause and drain its completed proposals');
end;

procedure TAIProcessingManagerTests.VerifyQuotaPause(Streaming: Boolean);
var Control: TTestControl; I: Integer; Pending: TStringList; A,B: Int64; Price: Double;
begin
  Control := TTestControl(FControl);
  Control.Streaming := Streaming;
  StartPlan(50,38);
  WaitPaused;
  AssertEquals(38,AtomicValue(Control.Calls));
  AssertEquals(37,FCompleted);
  AssertEquals(37,AtomicValue(Control.Applies));
  AssertEquals(37,AtomicValue(Control.Parses));
  AssertEquals(0,FManager.InFlightJobs);
  AssertEquals(0,FManager.FailedJobs);
  AssertEquals(13,FManager.PendingJobs);
  AssertEquals(37,FManager.PausedIndex);
  AssertTrue(FManager.PauseKind = cfLimit);
  AssertTrue(Pos('private',FManager.PauseMessage) = 0);
  if Streaming then AssertTrue(Pos('HTTP 200',FManager.PauseMessage) > 0)
  else AssertTrue(Pos('req_fixture',FManager.PauseMessage) > 0);
  AssertFalse(FManager.IsIdle);
  AssertFalse(FManager.IsStopped);
  AssertEquals(0,FManager.RetryFailedJobs);
  Pending := TStringList.Create;
  try
    FManager.PendingIndexes(Pending);
    AssertEquals(13,Pending.Count);
    for I := 0 to 12 do AssertEquals(IntToStr(37+I),Pending[I]);
    Pending.Text := '0';
    try
      FManager.ResumeChatGPT(Pending);
      Fail('An index outside the pending set must reject the entire resume');
    except on E: EInvalidOperation do ; end;
    AssertTrue(FManager.IsPaused);
  finally
    Pending.Free;
  end;
  FManager.PlanAverages(A,B);
  AssertEquals(11,A);
  AssertEquals(5,B);
  AssertFalse(FManager.APIEstimatedCost(Price));
  AssertEquals(13,FManager.ResumeChatGPT);
  WaitStopped;
  AssertEquals(51,AtomicValue(Control.Calls));
  for I := 1 to 38 do AssertEquals('1,1,'+IntToStr(I),Control.Requests[I]);
  for I := 38 to 50 do AssertEquals('1,1,'+IntToStr(I),Control.Requests[I+1]);
  AssertEquals(50,FManager.TotalJobs);
  AssertEquals(50,FCompleted);
  AssertEquals(50,AtomicValue(Control.Applies));
  AssertEquals('plan-model',Control.CapturedModel);
  AssertEquals('',Control.CapturedApiKey);
  AssertEquals('plan-model',FManager.JobUsage(49).Model);
  AssertEquals(50*16,FManager.PlanTokens);
  AssertEquals(0,FManager.APITokens);
  AssertFalse(FCallbackOnWorker);
end;

procedure TAIProcessingManagerTests.PlanStopsAtHTTPQuotaAndResumesInOrder;
begin
  VerifyQuotaPause(False);
end;

procedure TAIProcessingManagerTests.PlanStopsAtStreamQuotaAndResumesInOrder;
begin
  VerifyQuotaPause(True);
end;

procedure TAIProcessingManagerTests.ManualPlanPauseCompletesCurrentAndHoldsNext;
var Control: TTestControl; I: Integer;
begin
  Control := TTestControl(FControl);
  Control.BlockRequest := 2;
  StartPlan(4,0);
  AssertEquals(Ord(wrSignaled),Ord(Control.RequestEntered.WaitFor(5000)));
  AssertTrue(FManager.PauseAfterCurrent);
  AssertFalse(FManager.PauseAfterCurrent);
  AssertFalse(FManager.IsPaused);
  AssertEquals(1,FManager.InFlightJobs);
  Control.ReleaseRequest.SetEvent;
  WaitPaused;
  AssertTrue(FManager.PauseKind = cfManual);
  AssertEquals('',FManager.PauseMessage);
  AssertEquals(2,FCompleted);
  AssertEquals(2,FManager.PausedIndex);
  AssertEquals(2,FManager.PendingJobs);
  AssertEquals(2,AtomicValue(Control.Calls));
  AssertEquals(2,FManager.ResumeChatGPT);
  WaitStopped;
  AssertEquals(4,FCompleted);
  AssertEquals(4,AtomicValue(Control.Calls));
  for I := 1 to 4 do AssertEquals('1,1,'+IntToStr(I),Control.Requests[I]);
  AssertFalse(FManager.PauseAfterCurrent);
end;

procedure TAIProcessingManagerTests.ManualPlanPausePreservesTemporaryErrorWithoutRetry;
var Control: TTestControl;
begin
  Control := TTestControl(FControl);
  Control.BlockRequest := 1;
  Control.FailureKind := cfTransient;
  StartPlan(2,1);
  AssertEquals(Ord(wrSignaled),Ord(Control.RequestEntered.WaitFor(5000)));
  AssertTrue(FManager.PauseAfterCurrent);
  Control.ReleaseRequest.SetEvent;
  WaitPaused;
  AssertTrue(FManager.PauseKind = cfTransient);
  AssertTrue(FManager.PauseMessage <> '');
  AssertEquals(0,FCompleted);
  AssertEquals(0,FManager.PausedIndex);
  AssertEquals(1,AtomicValue(Control.Calls));
  AssertEquals(2,FManager.ResumeChatGPT);
  WaitStopped;
  AssertEquals(2,FCompleted);
  AssertEquals(3,AtomicValue(Control.Calls));
  AssertEquals('1,1,1',Control.Requests[2]);
  AssertEquals('1,1,2',Control.Requests[3]);
end;

procedure TAIProcessingManagerTests.PlanCanCancelWhilePaused;
begin
  StartPlan(4,2);
  WaitPaused;
  FManager.CancelAll;
  WaitStopped;
  AssertFalse(FManager.IsPaused);
  AssertEquals(1,FCompleted);
  AssertEquals(3,FCancelled);
  AssertEquals(0,FFailed);
  AssertEquals(2,AtomicValue(TTestControl(FControl).Calls));
  try
    FManager.ResumeChatGPT;
    Fail('A canceled batch cannot resume');
  except on E: EInvalidOperation do ; end;
end;

procedure TAIProcessingManagerTests.PlanRetriesOnlyTemporaryRefusalsWithinBound;
var Control: TTestControl;
begin
  Control := TTestControl(FControl);
  Control.FailureKind := cfTransient;
  Control.FailureCount := 3;
  StartPlan(2,1);
  WaitPaused;
  AssertEquals(3,AtomicValue(Control.Calls));
  AssertEquals('1,1,1',Control.Requests[2]);
  AssertEquals('1,1,1',Control.Requests[3]);
  AssertTrue(FManager.PauseKind = cfTransient);
  AssertEquals(2,FManager.ResumeChatGPT);
  WaitStopped;
  AssertEquals(5,AtomicValue(Control.Calls));
  AssertEquals('1,1,1',Control.Requests[4]);
  AssertEquals('1,1,2',Control.Requests[5]);
end;

procedure TAIProcessingManagerTests.PlanRequiresSameAccountForReauthorization;
begin
  TTestControl(FControl).FailureKind := cfSignIn;
  StartPlan(2,2);
  WaitPaused;
  AssertEquals('test-workspace',FManager.PlanAccountID);
  AssertEquals('plan-model',FManager.PlanModel);
  SetTestPlan('different-workspace');
  try
    FManager.ResumeChatGPT;
    Fail('A second workspace cannot silently take over the batch');
  except on E: EInvalidOperation do ; end;
  AssertTrue(FManager.IsPaused);
  SetTestPlan('test-workspace');
  AssertEquals(1,FManager.ResumeChatGPT);
  WaitStopped;
  AssertEquals(2,FCompleted);
end;

procedure TAIProcessingManagerTests.ExplicitAPIResumeKeepsPriorUsageAndSkipsChangedVerses;
var Control: TTestControl; API: TAIResolvedConnection; Stale: TStringList; USD: Double;
begin
  Control := TTestControl(FControl);
  Control.FailureKind := cfUnsupported;
  Control.InvalidReplyAt := 2;
  StartPlan(6,3);
  WaitPaused;
  AssertEquals(1,FCompleted);
  AssertEquals(1,FFailed);
  AssertEquals(0,FManager.RetryFailedJobs);
  try
    FManager.ResumeChatGPT;
    Fail('Unsupported request should not be resent');
  except on E: EInvalidOperation do ; end;
  API := Default(TAIResolvedConnection);
  API.Model := 'api-model';
  API.Definition.DisplayName := 'Local fixture';
  API.Definition.BaseURL := 'http://127.0.0.1:1/v1';
  API.Definition := CustomProviderDefinition(API.Definition);
  API.Provider := API.Definition.Id;
  API.ApiKey := 'synthetic-key';
  API.Definition.BaseURL := 'http://127.0.0.1:2/v1';
  try
    FManager.ResumeWithAPI(API);
    Fail('Modified endpoint is not authorized to receive the key or verses');
  except on E: EInvalidOperation do ; end;
  AssertTrue(FManager.IsPaused);
  AssertEquals(3,AtomicValue(Control.Calls));
  API.Definition.BaseURL := 'http://127.0.0.1:1/v1';
  Stale := TStringList.Create;
  try
    Stale.Add('3');
    AssertEquals(3,FManager.ResumeWithAPI(API,Stale));
  finally
    Stale.Free;
  end;
  WaitStopped;
  AssertEquals(6,AtomicValue(Control.Calls));
  AssertEquals('1,1,3',Control.Requests[4]);
  AssertEquals('1,1,5',Control.Requests[5]);
  AssertEquals('1,1,6',Control.Requests[6]);
  AssertEquals(4,FCompleted);
  AssertEquals(2,FFailed);
  AssertEquals(0,FManager.RetryFailedJobs);
  AssertEquals(ChatGPTProviderId,FManager.JobUsage(0).Provider);
  AssertEquals(API.Provider,FManager.JobUsage(2).Provider);
  AssertEquals('api-model',FManager.JobUsage(2).Model);
  AssertEquals(16,FManager.JobUsage(2).APITokens);
  AssertEquals(0,FManager.JobUsage(3).APITokens);
  AssertEquals(32,FManager.PlanTokens);
  AssertEquals(48,FManager.APITokens);
  AssertEquals(80,FManager.TotalTokens);
  AssertTrue(FManager.APIEstimatedCost(USD));
  AssertEquals(0.0012,USD,1e-10);
  try
    StartJobs(1);
    Fail('API continuation does not authorize a new batch');
  except on E: EInvalidOperation do ; end;
end;

procedure TAIProcessingManagerTests.StaleOnlyResumeLeavesNothingToRetry;
var Stale: TStringList;
begin
  StartPlan(3,2);
  WaitPaused;
  Stale := TStringList.Create;
  try
    FManager.PendingIndexes(Stale);
    AssertEquals(0,FManager.ResumeChatGPT(Stale));
  finally
    Stale.Free;
  end;
  WaitStopped;
  AssertEquals(2,FFailed);
  AssertEquals(1,FCompleted);
  AssertEquals(0,FManager.RetryFailedJobs);
  AssertEquals(2,AtomicValue(TTestControl(FControl).Calls));
end;

procedure TAIProcessingManagerTests.InterruptedStreamRequiresExplicitResume;
begin
  TTestControl(FControl).FailureKind := cfInterrupted;
  StartPlan(2,1);
  WaitPaused;
  AssertEquals(1,AtomicValue(TTestControl(FControl).Calls));
  AssertEquals(0,AtomicValue(TTestControl(FControl).Parses));
  AssertTrue(FManager.PauseKind = cfInterrupted);
  AssertEquals(2,FManager.ResumeChatGPT);
  WaitStopped;
  AssertEquals(2,FCompleted);
end;

procedure TAIProcessingManagerTests.WaitStopped;
var
  Deadline: QWord;
begin
  Deadline := GetTickCount64 + 5000;
  repeat
    FManager.PumpApply;
    if FManager.IsStopped then Exit;
    Sleep(5);
  until GetTickCount64 >= Deadline;
  Fail('Manager did not stop and drain its queues');
end;

procedure TAIProcessingManagerTests.WaitCalls(Count: Integer);
var
  Deadline: QWord;
begin
  Deadline := GetTickCount64 + 5000;
  while AtomicValue(TTestControl(FControl).Calls) < Count do
  begin
    if GetTickCount64 >= Deadline then Fail('Request did not start');
    Sleep(5);
  end;
end;

procedure TAIProcessingManagerTests.CancelReturnsWhileRequestIsBlocked;
var
  Control: TTestControl;
  Started: QWord;
begin
  Control := TTestControl(FControl);
  Control.BlockRequest := 1;
  StartJobs(3);
  AssertEquals(Ord(wrSignaled), Ord(Control.RequestEntered.WaitFor(5000)));
  AssertFalse(FManager.PauseAfterCurrent);
  Started := GetTickCount64;
  FManager.CancelAll;
  FManager.CancelAll;
  AssertTrue('Cancellation must not wait for the blocked request', GetTickCount64 - Started < 1000);
  AssertFalse(FManager.IsStopped);
  FManager.PumpApply;
  AssertEquals(2, FCancelled);
  AssertEquals(1, FManager.InFlightJobs);
  Control.ReleaseRequest.SetEvent;
  WaitStopped;
  AssertEquals(3, FManager.CancelledJobs);
  AssertEquals(0, FManager.PendingJobs);
  AssertEquals(0, FManager.InFlightJobs);
  AssertEquals(1, AtomicValue(Control.Calls));
  AssertFalse(FCallbackOnWorker);
end;

procedure TAIProcessingManagerTests.CancellationAfterDequeueDoesNotCallClient;
var
  Control: TTestControl;
begin
  Control := TTestControl(FControl);
  Control.BlockFactory := True;
  StartJobs(1);
  AssertEquals(Ord(wrSignaled), Ord(Control.FactoryEntered.WaitFor(5000)));
  FManager.CancelAll;
  Control.ReleaseFactory.SetEvent;
  WaitStopped;
  AssertEquals(0, AtomicValue(Control.Calls));
  AssertEquals(1, FCancelled);
  AssertEquals(0, FManager.InFlightJobs);
end;

procedure TAIProcessingManagerTests.CompletedBeforeCancelRemainsAvailable;
var
  Control: TTestControl;
begin
  Control := TTestControl(FControl);
  Control.BlockRequest := 2;
  StartJobs(3);
  AssertEquals(Ord(wrSignaled), Ord(Control.RequestEntered.WaitFor(5000)));
  FManager.CancelAll;
  FManager.PumpApply;
  AssertEquals(1, FCompleted);
  AssertEquals(1, AtomicValue(Control.Applies));
  Control.ReleaseRequest.SetEvent;
  WaitStopped;
  AssertEquals(1, FManager.CompletedJobs);
  AssertEquals(2, FManager.CancelledJobs);
  AssertEquals(1, AtomicValue(Control.Parses));
  AssertFalse(FCallbackOnWorker);
end;

procedure TAIProcessingManagerTests.CancelDuringRetryBackoffDoesNotRetry;
var
  Control: TTestControl;
  Deadline: QWord;
begin
  Control := TTestControl(FControl);
  Control.FailFirst := True;
  FManager.RetryBaseDelay := 10000;
  StartJobs(1);
  WaitCalls(1);
  Deadline := GetTickCount64 + 5000;
  while FManager.InFlightJobs <> 0 do
  begin
    if GetTickCount64 >= Deadline then Fail('Failed request did not return to retry queue');
    Sleep(5);
  end;
  AssertEquals(1, FManager.PendingJobs);
  FManager.CancelAll;
  WaitStopped;
  AssertEquals(1, AtomicValue(Control.Calls));
  AssertEquals(1, FCancelled);
  AssertEquals(0, FManager.RetryFailedJobs);
end;

procedure TAIProcessingManagerTests.FailureReturningAfterCancelIsNotRetried;
var
  Control: TTestControl;
begin
  Control := TTestControl(FControl);
  Control.FailFirst := True;
  Control.BlockRequest := 1;
  StartJobs(1);
  AssertEquals(Ord(wrSignaled), Ord(Control.RequestEntered.WaitFor(5000)));
  FManager.CancelAll;
  Control.ReleaseRequest.SetEvent;
  WaitStopped;
  AssertEquals(1, AtomicValue(Control.Calls));
  AssertEquals(0, FManager.FailedJobs);
  AssertEquals(1, FManager.CancelledJobs);
  AssertEquals(0, FManager.RetryFailedJobs);
end;

procedure TAIProcessingManagerTests.LateResponseIsNotParsedOrApplied;
var
  Control: TTestControl;
begin
  Control := TTestControl(FControl);
  Control.BlockRequest := 1;
  StartJobs(1);
  AssertEquals(Ord(wrSignaled), Ord(Control.RequestEntered.WaitFor(5000)));
  FManager.CancelAll;
  Control.ReleaseRequest.SetEvent;
  WaitStopped;
  AssertEquals(0, AtomicValue(Control.Parses));
  AssertEquals(0, AtomicValue(Control.Applies));
  AssertEquals(0, FCompleted);
end;

procedure TAIProcessingManagerTests.RetryAndNewBatchWorkAfterWorkersStop;
var
  Control: TTestControl;
begin
  Control := TTestControl(FControl);
  Control.FailFirst := True;
  FManager.MaxRetries := 1;
  StartJobs(1);
  WaitStopped;
  AssertEquals(1, FManager.FailedJobs);
  AssertEquals(1, FManager.RetryFailedJobs);
  WaitStopped;
  AssertEquals(0, FManager.FailedJobs);
  AssertEquals(1, FManager.CompletedJobs);
  FManager.CancelAll;
  WaitStopped;
  StartJobs(1);
  WaitStopped;
  AssertEquals(2, FManager.CompletedJobs);
  AssertEquals(3, AtomicValue(Control.Calls));
end;

procedure TAIProcessingManagerTests.RetryCannotRequeueExcludedOrPreviousBatchIndexes;
var Selection: TStringList;
begin
  TTestControl(FControl).InvalidReplyAt := 3;
  FManager.MaxRetries := 1;
  StartJobs(3);
  WaitStopped;
  AssertEquals(1,FManager.FailedJobs);
  Selection := TStringList.Create;
  try
    AssertEquals(0,FManager.RetryFailedJobs(Selection));
    Selection.Add('0');
    AssertEquals(0,FManager.RetryFailedJobs(Selection));
  finally
    Selection.Free;
  end;
  StartJobs(1);
  WaitStopped;
  AssertEquals(0,FManager.RetryFailedJobs);
  AssertEquals(4,AtomicValue(TTestControl(FControl).Calls));
end;

procedure TAIProcessingManagerTests.PendingCountsDoNotDoubleCountTerminalQueue;
var
  Deadline: QWord;
begin
  StartJobs(1);
  WaitCalls(1);
  Deadline := GetTickCount64 + 5000;
  while FManager.InFlightJobs <> 0 do
  begin
    if GetTickCount64 >= Deadline then Fail('Request did not reach terminal queue');
    Sleep(5);
  end;
  AssertEquals(1, FManager.PendingJobs);
  AssertFalse(FManager.IsIdle);
  WaitStopped;
  AssertEquals(0, FManager.PendingJobs);
end;

procedure TAIProcessingManagerTests.CompletionWorkerPreservesPairsThroughRetryAndReview;
var
  Control: TTestControl;
  Form: TFrmAIProcessing;
  Items: TAIBatchWorkItemList;
  Data: TVerseData;
  Options: TAIProcessingPreviewOptions;
begin
  Forms.Application.Initialize;
  Control := TTestControl(FControl);
  Control.FailFirst := True;
  Control.Reply := '{"data":[[[1],[2]],[[2],[2]]]}';
  FManager.MaxRetries := 2;
  FManager.RetryBaseDelay := 1;
  FFlow := CreateCompletionAssociationFlow(CreateAIFlowContext(nil));
  Items := TAIBatchWorkItemList.Create;
  Form := TFrmAIProcessing.Create(nil);
  try
    Data := Default(TVerseData);
    Data.ReferenceID := '1,1,1';
    Data.ReferenceName := 'Genesis 1:1';
    Data.OriginalText := 'word word';
    Data.TranslatedText := 'palavra palavra';
    Data.Associations := '<par a="0" b="0">';
    Items.AddItem(TAIBatchWorkItem.Create(1, Data));
    Data.ReferenceID := '1,1,2';
    Data.Associations := Data.Associations + '<par a="2" b="2">';
    Items.AddItem(TAIBatchWorkItem.Create(1, Data));
    AssertEquals(1, FilterAssociationItems(Items, abmComplete));
    Options := Default(TAIProcessingPreviewOptions);
    Options.TokenizerVersion := 1;
    Options.AssociationMode := abmComplete;
    AssertTrue(Form.StartProcessing(FManager, FFlow, Items, Options, nil));
    FManager.StartBatch(FFlow, Items);
    WaitStopped;
    Form.TimerUpdateTimer(Form);
    AssertEquals(1, FManager.CompletedJobs);
    AssertEquals(0, FManager.FailedJobs);
    AssertEquals(2, AtomicValue(Control.Calls));
    AssertTrue(Pos('Existing associations: [[[1],[1]]]', Control.LastVerseMessage) > 0);
    AssertEquals(1, Form.Batch.Count);
    AssertEquals('<par a="0" b="0"><par a="2" b="2">', Form.Batch.Pairs[0]);
    AssertEquals(1, Form.Batch.SkippedAssociationCount[0]);
    AssertTrue(Form.BtnApply.Enabled);
  finally
    Form.DetachManager(FManager);
    Form.Free;
    Items.Free;
  end;
end;

function LocalAssociationConnection: TAIResolvedConnection;
begin
  Result := Default(TAIResolvedConnection);
  Result.Model := 'model';
  Result.Definition.DisplayName := 'Local fixture';
  Result.Definition.BaseURL := 'http://127.0.0.1:1/v1';
  Result.Definition := CustomProviderDefinition(Result.Definition);
  Result.Provider := Result.Definition.Id;
  Result.ApiKey := 'test-key';
  Result.AssociationEfforts[False] := 'low';
  Result.AssociationEfforts[True] := 'medium';
end;

procedure TAIProcessingManagerTests.MixedBatchUsesEffortOfEachAssociationPrompt;
var
  Control: TTestControl;
  Items: TAIBatchWorkItemList;
  Data: TVerseData;
begin
  Control := TTestControl(FControl);
  Control.Reply := '{"data":[[[2],[2]]]}';
  FreeAndNil(FManager);
  FManager := TTestManager.CreateResolved(Control, LocalAssociationConnection);
  Items := TAIBatchWorkItemList.Create;
  try
    Data := Default(TVerseData);
    Data.ReferenceID := '1,1,1';
    Data.OriginalText := 'word word';
    Data.TranslatedText := 'palavra palavra';
    Data.Associations := '<par a="0" b="0">';
    Items.AddItem(TAIBatchWorkItem.Create(1, Data));
    Data.ReferenceID := '1,1,2';
    Data.Associations := '';
    Items.AddItem(TAIBatchWorkItem.Create(1, Data));
    AssertEquals(0, FilterAssociationItems(Items, abmComplete));
    FManager.StartBatch(CreateCompletionAssociationFlow(CreateAIFlowContext(nil)), Items);
    WaitStopped;
    AssertEquals(2, FManager.CompletedJobs);
    AssertTrue(Control.Fast[1] and Control.Fast[2]);
    AssertEquals('medium', Control.Efforts[1]);
    AssertEquals('low', Control.Efforts[2]);
    StartJobs(1); // Unrelated flow using the same connection
    WaitStopped;
    AssertEquals(3, AtomicValue(Control.Calls));
    AssertFalse(Control.Fast[3]);
    AssertEquals('', Control.Efforts[3]);
  finally
    Items.Free;
  end;
end;

procedure TAIProcessingManagerTests.APIResumeUsesEffortOfNewConnection;
var
  Control: TTestControl;
begin
  Control := TTestControl(FControl);
  Control.FailureKind := cfLimit;
  Control.Reply := '{"data":[[[1],[1]]]}';
  FFlow := TAIAssociationFlow.Create;
  StartPlan(1, 1);
  FManager.OnJobCompleted := nil;
  WaitPaused;
  AssertEquals('', Control.Efforts[1]);
  AssertEquals(1, FManager.ResumeWithAPI(LocalAssociationConnection));
  WaitStopped;
  AssertEquals(1, FManager.CompletedJobs);
  AssertEquals('low', Control.Efforts[2]);
end;

procedure TAIProcessingManagerTests.CancelledFormKeepsTimerAndBlocksCloseUntilStopped;
var
  Control: TTestControl;
  Form: TFrmAIProcessing;
  Items: TAIBatchWorkItemList;
  Options: TAIProcessingPreviewOptions;
  Font: TFont;
  CanClose: Boolean;
  Deadline: QWord;
begin
  Control := TTestControl(FControl);
  Control.BlockRequest := 1;
  Forms.Application.Initialize;
  Form := TFrmAIProcessing.Create(nil);
  Items := NewItems(2);
  Font := TFont.Create;
  try
    Options := Default(TAIProcessingPreviewOptions);
    Options.TokenizerVersion := 1;
    Options.SourceFont := Font;
    Options.DestinationFont := Font;
    AssertTrue(Form.StartProcessing(FManager, FFlow, Items, Options, nil));
    FManager.StartBatch(FFlow, Items);
    AssertEquals(Ord(wrSignaled), Ord(Control.RequestEntered.WaitFor(5000)));
    Form.RequestCancellation;
    CanClose := True;
    Form.FormCloseQuery(Form, CanClose);
    AssertFalse('X/Esc cannot release a live manager', CanClose);
    AssertTrue(Form.TimerUpdate.Enabled);
    AssertFalse(Form.BtnApply.Enabled);
    Control.ReleaseRequest.SetEvent;
    Deadline := GetTickCount64 + 5000;
    repeat
      Form.TimerUpdateTimer(Form);
      if not Form.TimerUpdate.Enabled then Break;
      if GetTickCount64 >= Deadline then Fail('Cancelled form did not reach its terminal state');
      Sleep(5);
    until False;
    AssertTrue(FManager.IsStopped);
    AssertTrue(Form.BtnClose.Enabled);
    AssertFalse(Form.BtnApply.Enabled);
    AssertEquals('cancelled', Form.Batch.ProcessingState[0]);
    AssertEquals('cancelled', Form.Batch.ProcessingState[1]);
  finally
    Control.ReleaseRequest.SetEvent;
    Form.DetachManager(FManager);
    Form.Free;
    Font.Free;
    Items.Free;
  end;
end;

procedure TAIProcessingManagerTests.ForcedBatchReleaseWaitsOutsideUIAndDetachesCallbacks;
var
  Control: TTestControl;
  Started: QWord;
begin
  Control := TTestControl(FControl);
  Control.BlockRequest := 1;
  StartJobs(2);
  AssertEquals(Ord(wrSignaled), Ord(Control.RequestEntered.WaitFor(5000)));
  Started := GetTickCount64;
  ReleaseAIProcessingBatch(FManager);
  AssertTrue('Forced teardown must transfer ownership immediately', FManager = nil);
  AssertTrue(GetTickCount64 - Started < 1000);
  AssertEquals(Ord(wrTimeout), Ord(Control.Disposed.WaitFor(0)));
  Control.ReleaseRequest.SetEvent;
  AssertEquals(Ord(wrSignaled), Ord(Control.Disposed.WaitFor(5000)));
  AssertEquals(0, FCompleted);
  AssertEquals(0, FCancelled);
  AssertEquals(0, AtomicValue(Control.Applies));
end;

procedure TAIProcessingManagerTests.ActiveBorrowedVerseCannotBeReleasedInBackground;
var
  Control: TTestControl;
  SourceVerse: TVerse;
  Refused: Boolean;
begin
  Control := TTestControl(FControl);
  Control.BlockRequest := 1;
  SourceVerse := TVerse.Create;
  try
    SourceVerse.Text := 'source';
    FManager.StartSingle(FFlow, SourceVerse);
    AssertEquals(Ord(wrSignaled), Ord(Control.RequestEntered.WaitFor(5000)));
    Refused := False;
    try
      ReleaseAIProcessingBatch(FManager);
    except
      on E: Exception do Refused := True;
    end;
    AssertTrue('A caller-owned verse must stay alive until its worker stops', Refused);
    AssertTrue(Assigned(FManager));
    FManager.CancelAll;
    Control.ReleaseRequest.SetEvent;
    WaitStopped;
  finally
    Control.ReleaseRequest.SetEvent;
    WaitStopped;
    SourceVerse.Free;
  end;
end;

procedure TAIProcessingManagerTests.ReentrantReleaseIsRefusedUntilPumpReturns;
begin
  FReleaseInCallback := True;
  StartJobs(1);
  WaitStopped;
  AssertTrue(FReleaseRefused);
  AssertTrue(Assigned(FManager));
  AssertEquals(1, FManager.CompletedJobs);
  ReleaseAIProcessingBatch(FManager);
  AssertTrue(FManager = nil);
end;

procedure TAIProcessingManagerTests.ResolvedConnectionStaysFrozenAfterProcessingStarts;
var
  Control: TTestControl;
  ReconfigurationRefused: Boolean;
begin
  Control := TTestControl(FControl);
  Control.FlowProvider := 'OpenAI';
  Control.BlockRequest := 1;
  FManager.ConfigureResolvedConnection('Google', 'gemini-snapshot-test',
    'synthetic-frozen-key');
  StartJobs(2);
  AssertEquals(Ord(wrSignaled), Ord(Control.RequestEntered.WaitFor(5000)));
  AssertEquals('Flow provider must not replace the resolved provider',
    'Google', Control.CapturedProvider);
  AssertEquals('Flow model must not replace the resolved model',
    'gemini-snapshot-test', Control.CapturedModel);
  AssertEquals('Flow key must not replace the resolved billing credential',
    'synthetic-frozen-key', Control.CapturedApiKey);
  ReconfigurationRefused := False;
  try
    FManager.ConfigureResolvedConnection('DeepSeek', 'deepseek-new-settings',
      'synthetic-replacement-key');
  except
    on E: Exception do ReconfigurationRefused := True;
  end;
  AssertTrue('A running batch cannot change its resolved connection',
    ReconfigurationRefused);
  Control.ReleaseRequest.SetEvent;
  WaitStopped;
  AssertEquals(2, FManager.CompletedJobs);
  AssertEquals(2, AtomicValue(Control.Calls));
  AssertEquals('Google', Control.CapturedProvider);
  AssertEquals('gemini-snapshot-test', Control.CapturedModel);
  AssertEquals('synthetic-frozen-key', Control.CapturedApiKey);
  AssertFalse(FCallbackOnWorker);
end;

initialization
  {$IFDEF FPCUNIT}
  {$I ../bibletreeview.lrs}
  {$ENDIF}
  RegisterTest(TAIProcessingManagerTests);

end.
