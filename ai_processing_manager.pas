unit ai_processing_manager;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, ai_flows, llmclient, Verse, contnrs,
  ai_batch_work_item, ai_effective_settings, ai_providers, ai_chatgpt_http;

type

  TOnAutoSaveNeeded = procedure(Sender: TObject) of object;
  TGetVerseReferenceFunc = function(Verse: TVerse): string of object;
  TOnJobStateChange = procedure(Sender: TObject; JobIndex: Integer; NewState: TAIJobState; ErrorMsg: string) of object;
  TOnJobCompleted = procedure(Sender: TObject; JobIndex: Integer; Result: TAIFlowResult) of object;

  TAIJobUsage = record
    Provider, Model: string;
    PlanTokens, APITokens: Int64;
  end;

  TAIJob = class
  public
    Verse: TVerse;
    VersePair: TVerse; // separate reference to paired verse (for batch temp verses)
    Flow: IAIVerseFlow;
    State: TAIJobState;
    RawContent: string;
    Parsed: TAIFlowResult;
    ErrorMsg: string;
    AttemptCount: Integer;
    NextRetryTime: TDateTime;
    RequestStartTime: TDateTime;
    WorkItem: TAIBatchWorkItem; // explicit batch input and temp-verse creation seam
    Index: Integer;             // Index in batch for callbacks
    Usage: TLLMUsage;
    Provider, Model: string;
    Requested, Stale: Boolean;
    procedure ReleaseTempVerses;
    destructor Destroy; override;
  end;

  TAIPendingQueue = class(TObjectQueue)
  public
    procedure PushFront(Job: TAIJob);
    function JobAt(Position: Integer): TAIJob;
    procedure RemoveAt(Position: Integer);
  end;

  TAIProcessingManager = class; // fwd

  TAIWorkerThread = class(TThread)
  private
    FClient: TBaseLLMClient;
    FModel: string;
    FApiKey: string;
  protected
    FManager: TAIProcessingManager;
    procedure Execute; override;
  public
    constructor Create(AManager: TAIProcessingManager; const AModel, AApiKey: string);
    destructor Destroy; override;
  end;

  TAIProcessingManager = class
  private
    // Fields
    FModel: string;
    FApiKey: string;
    FResolvedProvider: string;
    FConnectionResolved: Boolean;
    FConnection: TAIResolvedConnection;
    FPending: TAIPendingQueue;
    FApplying: TObjectQueue; // completed awaiting apply
    FWorkers: TList;
    FLock: TRTLCriticalSection;
    FLockInitialized: Boolean;
    FCancel: Boolean;
    FPaused: Boolean;
    FPauseMessage, FPlanModel, FPlanAccountID: string;
    FPauseKind: TChatGPTFailureKind;
    FPauseStarted: TDateTime;
    FMaxParallel: Integer;
    FTotalJobs: Integer;
    FCompleted: Integer;
    FFailed: Integer;
    FCancelled: Integer;
    FInFlight: Integer;
    FPumping: Boolean;
    FBorrowedVerses: Boolean;
    FErrors: TStringList;
    FFlowName: string;
    FMaxRetries: Integer;
    FRetryBaseDelay: Integer; // milliseconds
    FFailedJobs: TList; // list of TAIJob that failed permanently
    // Metrics
    FBatchStartTime: TDateTime;
    FTotalRequestTime: Double; // total seconds spent on requests
    FRequestCount: Integer; // successful request count
    FTotalPromptTokens: Int64;
    FTotalCompletionTokens: Int64;
    FTotalTokens: Int64;
    FJobUsage: array of TAIJobUsage;
    FPlanTokens, FAPITokens, FPlanInput, FPlanOutput, FPlanSamples: Int64;
    FUnpricedUsage: array of record
      Provider, Model: string;
      Usage: TLLMUsage;
    end;
    FUnpricedCount: Integer;
    FAPICost: Double;
    FHasAPIRequests, FUnknownAPICost: Boolean;
    // Autosave
    FAutoSaveInterval: Integer; // save every N completed jobs
    FLastAutoSaveCount: Integer;
    FOnAutoSaveNeeded: TOnAutoSaveNeeded;
    FGetVerseReference: TGetVerseReferenceFunc;
    // Callbacks
    FOnJobStateChange: TOnJobStateChange;
    FOnJobCompleted: TOnJobCompleted;

    // Private helper methods
    function SafeEnterLock: Boolean;
    procedure SafeLeaveLock;
    procedure BeginJobs(Count: Integer);
    procedure EnqueuePending(Job: TAIJob);
    function DequeuePending: TAIJob;
    procedure ReturnWorkerJob(Job: TAIJob; Retry, Pause: Boolean; Kind: TChatGPTFailureKind);
    procedure RecordRequest(Job: TAIJob);
    function ResumePending(const Connection: TAIResolvedConnection; StaleIndexes: TStrings): Integer;
    function CancellationRequested: Boolean;
    function HasPendingWork: Boolean;
    procedure ReapFinishedWorkers;
    function DequeueApplying: TAIJob;
    procedure NotifyStateChange(Job: TAIJob);
    procedure NotifyJobCompleted(Job: TAIJob);
  protected
    function CreateLLMClient(const Provider, Model, ApiKey: string): TBaseLLMClient; virtual;
  public
    constructor Create(const AModel, AApiKey: string; AMaxParallel: Integer = 2;
      RequireTLS: Boolean = True); overload;
    constructor Create(const Connection: TAIResolvedConnection; AMaxParallel: Integer); overload;
    procedure ConfigureResolvedConnection(const Provider, Model, ApiKey: string);
    destructor Destroy; override;
    procedure StartSingle(Flow: IAIVerseFlow; Verse: TVerse); // processes one verse async (apply after PumpApply)
    procedure StartBatch(Flow: IAIVerseFlow; WorkItems: TAIBatchWorkItemList);
    procedure PumpApply; // Call periodically in main thread
    procedure CancelAll;
    function PauseAfterCurrent: Boolean;
    function IsPaused: Boolean;
    function PauseMessage: string;
    function PauseKind: TChatGPTFailureKind;
    function PausedIndex: Integer;
    procedure PendingIndexes(Dest: TStrings);
    function ResumeChatGPT(StaleIndexes: TStrings = nil): Integer;
    function ResumeWithAPI(const Connection: TAIResolvedConnection; StaleIndexes: TStrings = nil): Integer;
    property PlanAccountID: string read FPlanAccountID;
    property PlanModel: string read FPlanModel;
    function RetryFailedJobs(SelectedIndexes: TStrings = nil): Integer; // Re-queue permanently failed jobs
  // Progress / metrics
  function TotalJobs: Integer;
  function CompletedJobs: Integer;
  function FailedJobs: Integer;
  function CancelledJobs: Integer;
  function PendingJobs: Integer;
  function InFlightJobs: Integer;
  function IsIdle: Boolean;
  function IsStopped: Boolean;
  function Errors: TStrings; // returns reference (do not free)
  function FlowName: string;
    // Config
    property MaxRetries: Integer read FMaxRetries write FMaxRetries;
    property RetryBaseDelay: Integer read FRetryBaseDelay write FRetryBaseDelay; // milliseconds
    // Metrics
    function AverageRequestTime: Double; // seconds per request
    function EstimatedTimeRemaining: Double; // seconds
    function GetETAFormatted: string; // returns formatted as hh:mm:ss
    function PromptTokens: Int64;
    function CompletionTokens: Int64;
    function TotalTokens: Int64;
    function PlanTokens: Int64;
    function APITokens: Int64;
    function JobUsage(Index: Integer): TAIJobUsage;
    function APIEstimatedCost(out USD: Double): Boolean;
    procedure PlanAverages(out AvgInput, AvgOutput: Int64);
    // Autosave
    property AutoSaveInterval: Integer read FAutoSaveInterval write FAutoSaveInterval;
    property OnAutoSaveNeeded: TOnAutoSaveNeeded read FOnAutoSaveNeeded write FOnAutoSaveNeeded;
    property GetVerseReference: TGetVerseReferenceFunc read FGetVerseReference write FGetVerseReference;
    // Callbacks
    property OnJobStateChange: TOnJobStateChange read FOnJobStateChange write FOnJobStateChange;
    property OnJobCompleted: TOnJobCompleted read FOnJobCompleted write FOnJobCompleted;
  end;

resourcestring
  SAIProcessingStillStopping = 'The previous AI batch is still stopping. Wait for cancellation to finish.';
  SAIConnectionAlreadyStarted = 'The AI connection cannot change after processing starts.';
  SResumeUnavailable = 'The batch is not ready to resume.';
  SResumeAccount = 'Sign in with the same ChatGPT account and workspace to resume this batch.';
  SResumeAPI = 'Choose a valid API connection to continue this batch.';
  SResumeOutdated = 'The verse or its associations changed. Review it separately.';
  SPlanInterrupted = 'The ChatGPT request was interrupted. It may have used your plan.';

// Transfers an owned batch manager to background cleanup during forced teardown.
// An active StartSingle manager still borrows its caller's verse and is refused.
procedure ReleaseAIProcessingBatch(var Manager: TAIProcessingManager);

implementation

uses
  ai_debug, ai_chatgpt_session, ai_chatgpt_login, ai_chatgpt_vault,
  ai_credential_store, ai_model_pricing;

type
  TAIManagerCleanupThread = class(TThread)
  private
    FManager: TAIProcessingManager;
  protected
    procedure Execute; override;
  public
    constructor Create(Manager: TAIProcessingManager);
  end;

constructor TAIManagerCleanupThread.Create(Manager: TAIProcessingManager);
begin
  inherited Create(True);
  FreeOnTerminate := True;
  FManager := Manager;
  Start;
end;

procedure TAIManagerCleanupThread.Execute;
begin
  FManager.Free;
end;

procedure ReleaseAIProcessingBatch(var Manager: TAIProcessingManager);
var
  OwnedManager: TAIProcessingManager;
begin
  if not Assigned(Manager) then Exit;
  if Manager.FPumping then
    raise Exception.Create(SAIProcessingStillStopping);
  if Manager.FBorrowedVerses and not Manager.IsStopped then
    raise Exception.Create(SAIProcessingStillStopping);
  Manager.OnJobStateChange := nil;
  Manager.OnJobCompleted := nil;
  Manager.OnAutoSaveNeeded := nil;
  Manager.GetVerseReference := nil;
  Manager.CancelAll;
  OwnedManager := Manager;
  Manager := nil;
  if OwnedManager.IsStopped then
    OwnedManager.Free
  else
    TAIManagerCleanupThread.Create(OwnedManager);
end;

{ TAIJob }

procedure TAIJob.ReleaseTempVerses;
begin
  if Assigned(WorkItem) then
  begin
    if Assigned(Verse) then
      Verse.MarkDestroying;
    if Assigned(VersePair) then
      VersePair.MarkDestroying;

    // Restored associations can keep links in both directions during teardown.
    if Assigned(Verse) then Verse.PairedVerse := nil;
    if Assigned(VersePair) then VersePair.PairedVerse := nil;
    FreeAndNil(VersePair);
    FreeAndNil(Verse);
  end;
end;

destructor TAIJob.Destroy;
begin
  // Free temporary verse objects created for batch processing
  ReleaseTempVerses;
  if Assigned(WorkItem) then
    WorkItem.Free;
  // Free parsed result
  if Assigned(Parsed) then
    Parsed.Free;
  inherited Destroy;
end;

{ TQueue inserts at index zero and pops from the end. Keep the interrupted
  verse at the next pop position, including during transient retry backoff. }
procedure TAIPendingQueue.PushFront(Job: TAIJob);
begin
  List.Add(Job);
end;

function TAIPendingQueue.JobAt(Position: Integer): TAIJob;
begin
  Result := TAIJob(List[List.Count - Position - 1]);
end;

procedure TAIPendingQueue.RemoveAt(Position: Integer);
begin
  List.Delete(List.Count - Position - 1);
end;

{ TAIWorkerThread }

constructor TAIWorkerThread.Create(AManager: TAIProcessingManager; const AModel, AApiKey: string);
begin
  inherited Create(True);
  FreeOnTerminate := False;
  FManager := AManager;
  FModel := AModel;
  FApiKey := AApiKey;
  FClient := nil;  // Will be created in Execute to ensure it's in worker thread context
  Start;
end;

destructor TAIWorkerThread.Destroy;
begin
  if Assigned(FClient) then
    FClient.Free;
  inherited;
end;

function ShouldPausePlan(Job: TAIJob; E: Exception; out Kind: TChatGPTFailureKind): Boolean;
var Failure: EChatGPTRequestError;
begin
  Result := True;
  if E is EChatGPTRequestError then
  begin
    Failure := EChatGPTRequestError(E);
    Kind := Failure.Kind;
    if Failure.Status = 200 then Job.ErrorMsg := Job.ErrorMsg + ' (HTTP 200)';
    if Failure.RequestID <> '' then
      Job.ErrorMsg := Job.ErrorMsg + ' [Request ID: ' + Failure.RequestID + ']';
  end
  else if (E is EChatGPTReauthRequired) or (E is EAICredentialError) then
    Kind := cfSignIn
  else if (E is EChatGPTLogin) or (E is EChatGPTVault) then
    Kind := cfTransient
  else if Job.Requested and (Job.RawContent = '') and not (E is EConvertError) then
  begin
    Kind := cfInterrupted;
    Job.ErrorMsg := SPlanInterrupted;
  end
  else Result := False; // A bad suggestion belongs to one verse, not the account.
end;

procedure TAIWorkerThread.Execute;
var
  job: TAIJob;
  association: IAIAssociationRequest;
  completion: Boolean;
  msgs: TLLMMessageArray;
  resp: TLLMResponse;
  retryDelay: Int64;
  retry, pause, plan: Boolean;
  kind: TChatGPTFailureKind;
  effectiveProvider, effectiveModel, effectiveApiKey: string;
begin
  try
    while not Terminated do
    begin
      job := FManager.DequeuePending;
      if job = nil then
      begin
        if FManager.CancellationRequested or not FManager.HasPendingWork then
          Break;
        Sleep(50); // A retry can remain queued until its backoff expires.
        Continue;
      end;

      retry := False;
      pause := False;
      kind := cfInterrupted;
      job.Requested := False;
      try
        try
          if FManager.CancellationRequested then
            Continue;
          Inc(job.AttemptCount);
          job.State := ajsFetching;
          job.RequestStartTime := Now;
          job.Usage := Default(TLLMUsage);
          job.RawContent := '';
          job.ErrorMsg := '';

          if FManager.FConnectionResolved then
          begin
            effectiveProvider := FManager.FResolvedProvider;
            effectiveModel := FModel;
            effectiveApiKey := FApiKey;
          end
          else
          begin
            effectiveProvider := job.Flow.ProviderOverride;
            effectiveModel := job.Flow.ModelOverride;
            if effectiveModel = '' then effectiveModel := FModel;
            effectiveApiKey := job.Flow.ApiKeyOverride;
            if effectiveApiKey = '' then effectiveApiKey := FApiKey;
          end;

          job.Provider := effectiveProvider;
          job.Model := effectiveModel;
          if (FClient = nil) or
             ((effectiveProvider <> '') and (FClient.Provider <> effectiveProvider)) or
             (FClient.Model <> effectiveModel) or
             (FClient.ApiKey <> effectiveApiKey) then
          begin
            FreeAndNil(FClient);
            FClient := FManager.CreateLLMClient(effectiveProvider,
              effectiveModel, effectiveApiKey);
          end;
          if FManager.CancellationRequested then
            Continue;
          if Assigned(job.WorkItem) then
            job.WorkItem.CreateTempVersePair(job.Verse, job.VersePair);
          msgs := job.Flow.BuildMessages(job.Verse);
          if FManager.CancellationRequested then
            Continue;
          FClient.PreferFastResponse := job.Flow.Name = 'association';
          FClient.ReasoningEffort := '';
          if FClient.PreferFastResponse then
          begin
            completion := Supports(job.Flow, IAIAssociationRequest, association) and
              association.UsesCompletionPrompt(job.Verse);
            FClient.ReasoningEffort := FManager.FConnection.AssociationEfforts[completion];
          end;
          CheckAIConnectionSession(FManager.FConnection);
          job.Requested := True;
          try
            resp := FClient.Generate(msgs, job.Flow.OutputFormat);
          except
            job.Usage := FClient.LastUsage;
            raise;
          end;
          job.RawContent := resp.Content;
          job.Usage := resp.Usage;
          if FManager.CancellationRequested then
            Continue;
          job.Parsed := job.Flow.ParseResponse(resp.Content, job.Verse);
          if not Assigned(job.Parsed) then
            raise Exception.Create('Missing parsed AI result');
          if job.Parsed.ParseError <> '' then
            raise Exception.Create('Parse error: ' + job.Parsed.ParseError);
          job.State := ajsCompleted;
        except
          on E: Exception do
          begin
            job.ErrorMsg := E.Message;
            job.State := ajsFailed;
            plan := UsesChatGPTPlan(job.Provider);
            if plan and Assigned(job.WorkItem) then
            begin
              pause := ShouldPausePlan(job,E,kind);
              // Only a definite temporary refusal can be retried automatically.
              // Session rotation and interrupted responses may already have run.
              retry := pause and (kind = cfTransient) and
                (E is EChatGPTRequestError) and (job.AttemptCount < 3);
              if retry then pause := False;
            end
            else
              retry := not plan and not FManager.CancellationRequested and
                (job.AttemptCount < FManager.FMaxRetries);
            if retry or pause then
            begin
              FreeAndNil(job.Parsed);
              job.ReleaseTempVerses;
              if retry then
              begin
                retryDelay := Int64(FManager.FRetryBaseDelay) *
                  (Int64(1) shl (job.AttemptCount - 1));
                if plan then
                begin
                  if retryDelay < 50 then retryDelay := 50;
                  if retryDelay > 10000 then retryDelay := 10000;
                end;
                job.NextRetryTime := Now + (retryDelay / 86400000);
              end;
              job.State := ajsPending;
            end;
          end;
        end;
      finally
        // Every dequeue has exactly one return, even when cancellation wins.
        FManager.ReturnWorkerJob(job, retry, pause, kind);
      end;
    end;
  finally
    FreeAndNil(FClient);
  end;
end;

{ TAIProcessingManager }

procedure TAIProcessingManager.ConfigureResolvedConnection(const Provider, Model, ApiKey: string);
begin
  if (FTotalJobs <> 0) or (FWorkers.Count <> 0) then
    raise Exception.Create(SAIConnectionAlreadyStarted);
  FConnection := Default(TAIResolvedConnection);
  FConnection.Provider := Provider;
  FConnection.Model := Model;
  FResolvedProvider := Provider;
  FModel := Model;
  FApiKey := ApiKey;
  FConnectionResolved := True;
  if UsesChatGPTPlan(Provider) then
  begin
    FConnection.ChatGPTVersion := ChatGPTSessionVersion;
    FMaxParallel := 1;
    FPlanModel := Model;
    FPlanAccountID := ChatGPTSessionClient;
  end;
end;

constructor TAIProcessingManager.Create(const Connection: TAIResolvedConnection; AMaxParallel: Integer);
begin
  Create(Connection.Model,Connection.ApiKey,AMaxParallel,
    not UsesChatGPTPlan(Connection.Provider) and
    not SameText(Copy(Connection.Definition.BaseURL,1,7),'http://'));
  ConfigureResolvedConnection(Connection.Provider,Connection.Model,Connection.ApiKey);
  FConnection := Connection;
end;

constructor TAIProcessingManager.Create(const AModel, AApiKey: string; AMaxParallel: Integer;
  RequireTLS: Boolean);
begin
  inherited Create;
  
  FModel := AModel;
  FApiKey := AApiKey;
  FPending := TAIPendingQueue.Create;
  FApplying := TObjectQueue.Create;
  FWorkers := TList.Create;
  FFailedJobs := TList.Create;
  InitCriticalSection(FLock);
  FLockInitialized := True;
  FCancel := False;
  FMaxParallel := AMaxParallel;
  if FMaxParallel < 1 then FMaxParallel := 1;
  FTotalJobs := 0;
  FCompleted := 0;
  FFailed := 0;
  FCancelled := 0;
  FInFlight := 0;
  FPumping := False;
  FBorrowedVerses := False;
  FErrors := TStringList.Create;
  FMaxRetries := 3;
  FRetryBaseDelay := 1000; // 1 second base delay
  FBatchStartTime := 0;
  FTotalRequestTime := 0;
  FRequestCount := 0;
  FTotalPromptTokens := 0;
  FTotalCompletionTokens := 0;
  FTotalTokens := 0;
  FAutoSaveInterval := 10;
  FLastAutoSaveCount := 0;
  FOnAutoSaveNeeded := nil;
  FGetVerseReference := nil;
  // Initialize TLS on the main thread. The queues must already exist because
  // a missing runtime raises here and FPC then calls Destroy.
  if RequireTLS then llmclient.EnsureSSLInitialized;
end;

destructor TAIProcessingManager.Destroy;
var
  i: Integer;
begin
  CancelAll;
  for i := 0 to FWorkers.Count - 1 do
    TThread(FWorkers[i]).WaitFor;
  for i := 0 to FWorkers.Count - 1 do
    TObject(FWorkers[i]).Free;
  FWorkers.Free;
  if FLockInitialized then
  begin
    // Mark as uninitialized before calling DoneCriticalSection to reduce
    // the race window where another thread might try to enter the lock
    // while it's being destroyed.
    FLockInitialized := False;
    try
      DoneCriticalSection(FLock);
    except
      on E: Exception do
        AIDebugLogFmt('[Manager] Destroy: DoneCriticalSection raised exception: %s', [E.Message]);
    end;
  end
  else
    AIDebugLog('[Manager] Destroy: FLock was not initialized or already done');
  while FPending.Count > 0 do TObject(FPending.Pop).Free;
  while FApplying.Count > 0 do TObject(FApplying.Pop).Free;
  FPending.Free;
  FApplying.Free;
  for i := 0 to FFailedJobs.Count - 1 do
    TObject(FFailedJobs[i]).Free;
  FFailedJobs.Free;
  FErrors.Free;
  inherited Destroy;
end;

function TAIProcessingManager.SafeEnterLock: Boolean;
begin
  Result := False;
  if not FLockInitialized then
  begin
    AIDebugLog('[Manager] SafeEnterLock: Attempt to enter uninitialized lock detected');
    Exit;
  end;
  try
    EnterCriticalSection(FLock);
    Result := True;
  except
    on E: Exception do
    begin
      AIDebugLogFmt('[Manager] SafeEnterLock: EnterCriticalSection failed: %s', [E.Message]);
      Result := False;
    end;
  end;
end;

procedure TAIProcessingManager.SafeLeaveLock;
begin
  if not FLockInitialized then
  begin
    AIDebugLog('[Manager] SafeLeaveLock: Attempt to leave uninitialized lock detected');
    Exit;
  end;
  try
    LeaveCriticalSection(FLock);
  except
    on E: Exception do
      AIDebugLogFmt('[Manager] SafeLeaveLock: LeaveCriticalSection failed: %s', [E.Message]);
  end;
end;

function TAIProcessingManager.CreateLLMClient(const Provider, Model,
  ApiKey: string): TBaseLLMClient;
begin
  if FConnection.Definition.Id <> '' then
    Result := llmclient.CreateBackend(FConnection.Definition,Model,ApiKey,
      FConnection.UseResponses,FConnection.UseNativeJSON)
  else
    Result := llmclient.CreateBackend(Provider,Model,ApiKey);
end;

function TAIProcessingManager.CancellationRequested: Boolean;
begin
  Result := True;
  if not SafeEnterLock then Exit;
  try
    Result := FCancel;
  finally
    SafeLeaveLock;
  end;
end;

function TAIProcessingManager.HasPendingWork: Boolean;
begin
  Result := False;
  if not SafeEnterLock then Exit;
  try
    Result := not FPaused and (FPending.Count > 0);
  finally
    SafeLeaveLock;
  end;
end;

procedure TAIProcessingManager.ReapFinishedWorkers;
var
  I: Integer;
  Worker: TThread;
begin
  for I := FWorkers.Count - 1 downto 0 do
  begin
    Worker := TThread(FWorkers[I]);
    if Worker.Finished then
    begin
      FWorkers.Delete(I);
      Worker.Free;
    end;
  end;
end;

procedure TAIProcessingManager.EnqueuePending(Job: TAIJob);
begin
  SafeEnterLock;
  try
    if FCancel then
    begin
      Job.State := ajsCancelled;
      FApplying.Push(Job);
    end
    else
      FPending.Push(Job);
  finally
    SafeLeaveLock;
  end;
end;

function TAIProcessingManager.DequeuePending: TAIJob;
var
  I, Count: Integer;
  Candidate: TAIJob;
begin
  Result := nil;
  if not SafeEnterLock then Exit;
  try
    if FCancel or FPaused then Exit;
    Count := FPending.Count;
    for I := 1 to Count do
    begin
      Candidate := TAIJob(FPending.Pop);
      if (Candidate.AttemptCount = 0) or
         (Now >= Candidate.NextRetryTime) then
      begin
        Result := Candidate;
        Inc(FInFlight);
        Exit;
      end;
      if UsesChatGPTPlan(Candidate.Provider) then
      begin
        FPending.PushFront(Candidate);
        Exit;
      end;
      FPending.Push(Candidate);
    end;
  finally
    SafeLeaveLock;
  end;
end;

procedure TAIProcessingManager.ReturnWorkerJob(Job: TAIJob; Retry, Pause: Boolean;
  Kind: TChatGPTFailureKind);
begin
  SafeEnterLock;
  try
    Dec(FInFlight);
    if Job.Requested then RecordRequest(Job);
    // Publishing completion and cancellation share the same ordering point.
    if FCancel then
    begin
      Job.State := ajsCancelled;
      Job.ErrorMsg := '';
      FApplying.Push(Job);
    end
    // A concurrent manual pause also stops automatic transient retries. Report
    // the server refusal so resuming explicitly retries this very same verse.
    else if Pause or (Retry and FPaused) then
    begin
      FPaused := True;
      FPauseStarted := Now;
      FPauseKind := Kind;
      FPauseMessage := Job.ErrorMsg;
      FPending.PushFront(Job);
    end
    else if Retry then
    begin
      if UsesChatGPTPlan(Job.Provider) then FPending.PushFront(Job)
      else FPending.Push(Job);
    end
    else
    begin
      if Job.State = ajsCompleted then
      begin
        FTotalRequestTime := FTotalRequestTime +
          (Now - Job.RequestStartTime) * 86400;
        Inc(FRequestCount);
      end;
      FApplying.Push(Job);
    end;
  finally
    SafeLeaveLock;
  end;
end;

// Called under FLock on every attempt, including interrupted and retried work.
// The origin describes the latest attempt. Both totals survive a change of plan.
procedure TAIProcessingManager.RecordRequest(Job: TAIJob);
var Tokens: Int64; I: Integer; Usage: TLLMUsage;
begin
  Usage := Job.Usage;
  Tokens := Usage.TotalTokens;
  if Tokens <= 0 then Tokens := Int64(Usage.PromptTokens) + Usage.CompletionTokens;
  Inc(FTotalPromptTokens,Usage.PromptTokens);
  Inc(FTotalCompletionTokens,Usage.CompletionTokens);
  Inc(FTotalTokens,Tokens);
  FJobUsage[Job.Index].Provider := Job.Provider;
  FJobUsage[Job.Index].Model := Job.Model;
  if UsesChatGPTPlan(Job.Provider) then
  begin
    Inc(FPlanTokens,Tokens);
    Inc(FJobUsage[Job.Index].PlanTokens,Tokens);
    if (Job.State = ajsCompleted) and (Usage.PromptKnown or (Usage.PromptTokens > 0))
       and (Usage.CompletionKnown or (Usage.CompletionTokens > 0)) then
    begin
      Inc(FPlanInput,Usage.PromptTokens);
      Inc(FPlanOutput,Usage.CompletionTokens);
      Inc(FPlanSamples);
    end;
  end
  else
  begin
    Inc(FAPITokens,Tokens);
    Inc(FJobUsage[Job.Index].APITokens,Tokens);
    FHasAPIRequests := True;
    if FUnknownAPICost then Exit;
    I := FUnpricedCount;
    if I = Length(FUnpricedUsage) then SetLength(FUnpricedUsage,2*I+16);
    Inc(FUnpricedCount);
    FUnpricedUsage[I].Provider := Job.Provider;
    FUnpricedUsage[I].Model := Job.Model;
    FUnpricedUsage[I].Usage := Usage;
  end;
end;

function TAIProcessingManager.JobUsage(Index: Integer): TAIJobUsage;
begin
  Result := Default(TAIJobUsage);
  if not SafeEnterLock then Exit;
  try
    if (Index >= 0) and (Index < Length(FJobUsage)) then Result := FJobUsage[Index];
  finally
    SafeLeaveLock;
  end;
end;

function TAIProcessingManager.PlanTokens: Int64;
begin
  SafeEnterLock;
  try Result := FPlanTokens; finally SafeLeaveLock end;
end;

function TAIProcessingManager.APITokens: Int64;
begin
  SafeEnterLock;
  try Result := FAPITokens; finally SafeLeaveLock end;
end;

function TAIProcessingManager.APIEstimatedCost(out USD: Double): Boolean;
var I: Integer; Amount: Double;
begin
  USD := 0;
  SafeEnterLock;
  try
    // The price catalog is loaded lazily, on the main thread only.
    for I := 0 to FUnpricedCount - 1 do
      with FUnpricedUsage[I] do
        if EstimateModelCost(Provider,Model,Usage,Amount) then FAPICost := FAPICost + Amount
        else
        begin
          FUnknownAPICost := True;
          Break;
        end;
    SetLength(FUnpricedUsage,0);
    FUnpricedCount := 0;
    Result := FHasAPIRequests and not FUnknownAPICost;
    if Result then USD := FAPICost;
  finally
    SafeLeaveLock;
  end;
end;

procedure TAIProcessingManager.PlanAverages(out AvgInput, AvgOutput: Int64);
begin
  AvgInput := 0;
  AvgOutput := 0;
  SafeEnterLock;
  try
    if FPlanSamples > 0 then
    begin
      AvgInput := (FPlanInput + FPlanSamples - 1) div FPlanSamples;
      AvgOutput := (FPlanOutput + FPlanSamples - 1) div FPlanSamples;
    end;
  finally
    SafeLeaveLock;
  end;
end;

function TAIProcessingManager.DequeueApplying: TAIJob;
begin
  Result := nil;
  if not SafeEnterLock then
  begin
    AIDebugLog('[Manager] DequeueApplying: could not acquire lock, returning nil');
    Exit;
  end;
  try
    if FApplying.Count > 0 then
    begin
      Result := TAIJob(FApplying.Pop);
      AIDebugLogFmt('[Manager] DequeueApplying: Job popped from applying queue. Remaining: %d', [FApplying.Count]);
    end;
  finally
    SafeLeaveLock;
  end;
end;

procedure TAIProcessingManager.BeginJobs(Count: Integer);
var I: Integer;
begin
  if not IsStopped then
    raise Exception.Create(SAIProcessingStillStopping);
  // Authorization for a change to API covers only the pending verses.
  if (FPlanModel <> '') and not UsesChatGPTPlan(FResolvedProvider) then
    raise EInvalidOperation.Create(SAIConnectionAlreadyStarted);
  // Retry indices and per-verse usage are local to the current batch.
  for I := 0 to FFailedJobs.Count - 1 do TObject(FFailedJobs[I]).Free;
  FFailedJobs.Clear;
  SafeEnterLock;
  try
    FCancel := False;
    SetLength(FJobUsage,0);
    SetLength(FJobUsage,Count);
  finally
    SafeLeaveLock;
  end;
end;

procedure TAIProcessingManager.StartSingle(Flow: IAIVerseFlow; Verse: TVerse);
var
  job: TAIJob;
begin
  BeginJobs(1);
  job := TAIJob.Create;
  FFlowName := Flow.Name;
  FBorrowedVerses := True;
  job.Flow := Flow;
  job.Verse := Verse;
  // Single jobs use visual verses (WorkItem = nil) so destructor won't free them
  job.State := ajsPending;
  job.AttemptCount := 0;
  job.NextRetryTime := 0;
  job.Usage.PromptTokens := 0;
  job.Usage.CompletionTokens := 0;
  job.Usage.TotalTokens := 0;
  FBatchStartTime := Now;
  SafeEnterLock; try Inc(FTotalJobs); finally SafeLeaveLock; end;
  EnqueuePending(job);
  AIDebugLogFmt('[Manager] Job enqueued, creating worker. TotalJobs=%d', [FTotalJobs]);
  if FWorkers.Count = 0 then
    FWorkers.Add(TAIWorkerThread.Create(Self, FModel, FApiKey));
  AIDebugLogFmt('[Manager] Workers count: %d', [FWorkers.Count]);
end;

procedure TAIProcessingManager.StartBatch(Flow: IAIVerseFlow; WorkItems: TAIBatchWorkItemList);
var
  i: Integer;
  job: TAIJob;
  item: TAIBatchWorkItem;
  activeWorkersNeeded: Integer;
  jobCount: Integer;
begin
  if (Flow = nil) or not Assigned(WorkItems) or (WorkItems.Count = 0) then Exit;
  jobCount := WorkItems.Count;
  BeginJobs(jobCount);
  FBorrowedVerses := False;
  if not FConnectionResolved and UsesChatGPTPlan(Flow.ProviderOverride) then
  begin
    if Flow.ModelOverride <> '' then FModel := Flow.ModelOverride;
    ConfigureResolvedConnection(ChatGPTProviderId,FModel,'');
  end;
  AIDebugLogFmt('[Manager] StartBatch called. Jobs count: %d, MaxParallel configuration: %d', [jobCount, FMaxParallel]);
  FFlowName := Flow.Name;
  FBatchStartTime := Now;
  for i := 0 to jobCount - 1 do
  begin
    item := WorkItems.ExtractItem(0);
    job := TAIJob.Create;
    job.Flow := Flow;
    job.State := ajsPending;
    job.AttemptCount := 0;
    job.NextRetryTime := 0;
    job.Usage.PromptTokens := 0;
    job.Usage.CompletionTokens := 0;
    job.Usage.TotalTokens := 0;
    // WorkItem set means batch job — destructor will free temp verses
    job.Index := i; // Store index for callbacks
    job.WorkItem := item;
    job.Verse := nil;
    job.VersePair := nil;
    
    EnqueuePending(job);
    NotifyStateChange(job); // Notify that job is pending
  end;
  SafeEnterLock; try Inc(FTotalJobs, jobCount); finally SafeLeaveLock; end;
  
  // Create worker threads up to FMaxParallel
  activeWorkersNeeded := jobCount;
  if activeWorkersNeeded > FMaxParallel then
    activeWorkersNeeded := FMaxParallel;

  if FWorkers.Count < activeWorkersNeeded then
    AIDebugLogFmt('[Manager] Starting %d worker threads (batch size=%d, MaxParallel=%d)', 
      [activeWorkersNeeded - FWorkers.Count, jobCount, FMaxParallel]);

  while (FWorkers.Count < activeWorkersNeeded) do
    FWorkers.Add(TAIWorkerThread.Create(Self, FModel, FApiKey));
end;

procedure TAIProcessingManager.PumpApply;
var
  job: TAIJob;
  keepForRetry, triggerAutoSave: Boolean;
  reference: string;
begin
  if FPumping then Exit;
  FPumping := True;
  try
    repeat
      job := DequeueApplying;
      if job = nil then Break;
      keepForRetry := False;
      triggerAutoSave := False;
      try
        if job.State = ajsCompleted then
        begin
          try
            if not Assigned(job.Flow) then
              raise Exception.Create('Missing Flow in job when applying result');
            if not Assigned(job.Parsed) then
              raise Exception.Create('Missing Parsed result in job when applying result');
            if job.Parsed.ParseError <> '' then
              raise Exception.Create('Parse error: ' + job.Parsed.ParseError);
            // Batch jobs own temporary verse pairs. A later request can expire
            // the session while completed proposals are still awaiting review.
            if not Assigned(job.WorkItem) then CheckAIConnectionSession(FConnection);
            job.Flow.ApplyResult(job.Parsed, job.Verse);
          except
            on E: Exception do
            begin
              job.ErrorMsg := E.Message;
              job.State := ajsFailed;
            end;
          end;
        end;

        SafeEnterLock;
        try
          case job.State of
            ajsCompleted:
              begin
                Inc(FCompleted);
                if (FAutoSaveInterval > 0) and Assigned(FOnAutoSaveNeeded) and
                   (FCompleted - FLastAutoSaveCount >= FAutoSaveInterval) then
                begin
                  FLastAutoSaveCount := FCompleted;
                  triggerAutoSave := True;
                end;
              end;
            ajsFailed:
              begin
                Inc(FFailed);
                if not job.Stale then
                begin
                  FFailedJobs.Add(job);
                  keepForRetry := True;
                end;
                reference := 'Unknown verse';
                if Assigned(job.Verse) then
                  reference := job.Verse.Reference
                else if Assigned(job.WorkItem) then
                  reference := job.WorkItem.VerseData.ReferenceName;
                FErrors.Add(Format('[%s] Attempt %d/%d: %s',
                  [reference, job.AttemptCount, FMaxRetries, job.ErrorMsg]));
              end;
            ajsCancelled: Inc(FCancelled);
          end;
        finally
          SafeLeaveLock;
        end;

        NotifyStateChange(job);
        if job.State = ajsCompleted then
          NotifyJobCompleted(job);
        if triggerAutoSave then
          FOnAutoSaveNeeded(Self);
      finally
        FreeAndNil(job.Parsed);
        if not keepForRetry then job.Free;
      end;
    until False;
  finally
    ReapFinishedWorkers;
    FPumping := False;
  end;
end;

procedure TAIProcessingManager.CancelAll;
var
  I: Integer;
  Job: TAIJob;
begin
  if not SafeEnterLock then Exit;
  try
    if FCancel then Exit;
    FCancel := True;
    FPaused := False;
    FPauseMessage := '';
    while FPending.Count > 0 do
    begin
      Job := TAIJob(FPending.Pop);
      Job.State := ajsCancelled;
      Job.ErrorMsg := '';
      FApplying.Push(Job);
    end;
  finally
    SafeLeaveLock;
  end;
  for I := 0 to FWorkers.Count - 1 do
    TThread(FWorkers[I]).Terminate;
end;

function TAIProcessingManager.PauseAfterCurrent: Boolean;
begin
  Result := False;
  if not SafeEnterLock then Exit;
  try
    if FCancel or FPaused or FBorrowedVerses or (FPending.Count = 0)
       or not UsesChatGPTPlan(FResolvedProvider) then Exit;
    // DequeuePending observes this immediately. Keep any in-flight result and
    // let IsPaused report readiness only after the worker and apply queue drain.
    FPaused := True;
    FPauseStarted := Now;
    FPauseKind := cfManual;
    FPauseMessage := '';
    Result := True;
  finally
    SafeLeaveLock;
  end;
end;

function TAIProcessingManager.IsPaused: Boolean;
begin
  ReapFinishedWorkers;
  SafeEnterLock;
  try
    Result := FPaused and not FCancel and not FPumping and (FWorkers.Count = 0) and
      (FInFlight = 0) and (FApplying.Count = 0) and (FPending.Count > 0);
  finally
    SafeLeaveLock;
  end;
end;

function TAIProcessingManager.PauseMessage: string;
begin
  SafeEnterLock;
  try Result := FPauseMessage; finally SafeLeaveLock end;
end;

function TAIProcessingManager.PauseKind: TChatGPTFailureKind;
begin
  SafeEnterLock;
  try Result := FPauseKind; finally SafeLeaveLock end;
end;

function TAIProcessingManager.PausedIndex: Integer;
begin
  Result := -1;
  SafeEnterLock;
  try
    if FPaused and (FPending.Count > 0) then Result := FPending.JobAt(0).Index;
  finally
    SafeLeaveLock;
  end;
end;

procedure TAIProcessingManager.PendingIndexes(Dest: TStrings);
var I: Integer;
begin
  Dest.Clear;
  SafeEnterLock;
  try
    for I := 0 to FPending.Count - 1 do Dest.Add(IntToStr(FPending.JobAt(I).Index));
  finally
    SafeLeaveLock;
  end;
end;

function TAIProcessingManager.ResumeChatGPT(StaleIndexes: TStrings): Integer;
var Connection: TAIResolvedConnection;
begin
  if not IsPaused or (FPauseKind = cfUnsupported) then
    raise EInvalidOperation.Create(SResumeUnavailable);
  Connection := FConnection;
  Connection.ChatGPTVersion := ChatGPTSessionVersion;
  if (FPlanAccountID <> ChatGPTSessionClient) or
     ((FPlanAccountID = '') and (Connection.ChatGPTVersion <> FConnection.ChatGPTVersion)) then
    raise EInvalidOperation.Create(SResumeAccount);
  RequireChatGPTModel(FPlanModel);
  CheckAIConnectionSession(Connection);
  Result := ResumePending(Connection,StaleIndexes);
end;

function TAIProcessingManager.ResumeWithAPI(const Connection: TAIResolvedConnection;
  StaleIndexes: TStrings): Integer;
var Expected: TAIProviderDefinition;
begin
  if not IsPaused then raise EInvalidOperation.Create(SResumeUnavailable);
  if (Trim(Connection.Provider) = '') or UsesChatGPTPlan(Connection.Provider) or
     not SameText(Connection.Provider,Connection.Definition.Id) or
     (Trim(Connection.Model) = '') or
     (Connection.Definition.IsBuiltin and (Trim(Connection.ApiKey) = '')) then
    raise EInvalidOperation.Create(SResumeAPI);
  // Reject a changed endpoint, even when the provider ID was left untouched.
  if not TryBuiltinAIProvider(Connection.Provider,Expected) then
    Expected := CustomProviderDefinition(Connection.Definition);
  if (Expected.IsBuiltin <> Connection.Definition.IsBuiltin) or
     (Expected.Protocol <> Connection.Definition.Protocol) or
     (Expected.BaseURL <> Connection.Definition.BaseURL) or
     not SameText(Expected.Id,Connection.Provider) then
    raise EInvalidOperation.Create(SResumeAPI);
  if not SameText(Copy(Connection.Definition.BaseURL,1,7),'http://') then
    llmclient.EnsureSSLInitialized;
  Result := ResumePending(Connection,StaleIndexes);
end;

function TAIProcessingManager.ResumePending(const Connection: TAIResolvedConnection;
  StaleIndexes: TStrings): Integer;
var
  I, Index, Remaining: Integer;
  Job: TAIJob;
  State: array of (notQueued, queued, stale);
begin
  SafeEnterLock;
  try
    if not FPaused or FCancel then raise EInvalidOperation.Create(SResumeUnavailable);
    SetLength(State,Length(FJobUsage));
    Remaining := FPending.Count;
    for I := 0 to FPending.Count - 1 do State[FPending.JobAt(I).Index] := queued;
    if Assigned(StaleIndexes) then
      for I := 0 to StaleIndexes.Count - 1 do
      begin
        if not TryStrToInt(StaleIndexes[I],Index) or (Index < 0) or (Index >= Length(State))
           or (State[Index] <> queued) then raise EInvalidOperation.Create(SResumeUnavailable);
        State[Index] := stale;
        Dec(Remaining);
      end;
    if (Remaining > 0) and UsesChatGPTPlan(Connection.Provider) then
      ResumeChatGPTUsage;
    // Keep the work items themselves and all prior review indices. Only the
    // invalidated items leave the queue, and cannot be retried from Errors.
    for I := FPending.Count - 1 downto 0 do
    begin
      Job := FPending.JobAt(I);
      Job.AttemptCount := 0;
      Job.NextRetryTime := 0;
      Job.ErrorMsg := '';
      if State[Job.Index] = stale then
      begin
        FPending.RemoveAt(I);
        Job.Stale := True;
        Job.State := ajsFailed;
        Job.ErrorMsg := SResumeOutdated;
        FApplying.Push(Job);
      end;
    end;
    FConnection := Connection;
    FResolvedProvider := Connection.Provider;
    FModel := Connection.Model;
    FApiKey := Connection.ApiKey;
    FPaused := False;
    FPauseMessage := '';
    FBatchStartTime := FBatchStartTime + (Now - FPauseStarted);
    Result := Remaining;
  finally
    SafeLeaveLock;
  end;
  if Result > 0 then FWorkers.Add(TAIWorkerThread.Create(Self,FModel,FApiKey));
end;

function TAIProcessingManager.RetryFailedJobs(SelectedIndexes: TStrings): Integer;
var
  i: Integer;
  job: TAIJob;
  JobsToRetry: TList;

  function IndexSelected(JobIndex: Integer): Boolean;
  begin
    Result := (not Assigned(SelectedIndexes)) or
      (SelectedIndexes.IndexOf(IntToStr(JobIndex)) >= 0);
  end;
begin
  Result := 0;
  if not IsStopped then Exit;
  JobsToRetry := TList.Create;
  try
    if SafeEnterLock then
    begin
      try
        FCancel := False;
        for i := FFailedJobs.Count - 1 downto 0 do
        begin
          job := TAIJob(FFailedJobs[i]);
          if not IndexSelected(job.Index) or (FConnectionResolved and
             (not SameText(Job.Provider,FResolvedProvider) or (Job.Model <> FModel))) then
            Continue;

          FFailedJobs.Delete(i);
          if FFailed > 0 then
            Dec(FFailed);
          job.State := ajsPending;
          job.AttemptCount := 0; // Reset retry count
          job.NextRetryTime := 0;
          job.ErrorMsg := '';
          job.RawContent := '';
          job.Usage := Default(TLLMUsage);
          job.ReleaseTempVerses;
          JobsToRetry.Add(job);
        end;
      finally
        SafeLeaveLock;
      end;
    end;

    for i := 0 to JobsToRetry.Count - 1 do
    begin
      job := TAIJob(JobsToRetry[i]);
      EnqueuePending(job);
      NotifyStateChange(job);
      Inc(Result);
    end;

    // Ensure workers are running
    while (Result > FWorkers.Count) and (FWorkers.Count < FMaxParallel) do
      FWorkers.Add(TAIWorkerThread.Create(Self, FModel, FApiKey));
  finally
    JobsToRetry.Free;
  end;
end;

function TAIProcessingManager.TotalJobs: Integer;
begin
  if not FLockInitialized then
  begin
    AIDebugLog('[Manager] TotalJobs called on uninitialized manager');
    Result := 0;
    Exit;
  end;
  if not SafeEnterLock then
    Result := 0
  else
  try
    Result := FTotalJobs;
  finally
    SafeLeaveLock;
  end;
end;

function TAIProcessingManager.CompletedJobs: Integer;
begin
  if not FLockInitialized then
  begin
    AIDebugLog('[Manager] CompletedJobs called on uninitialized manager');
    Result := 0;
    Exit;
  end;
  if not SafeEnterLock then
    Result := 0
  else
  try
    Result := FCompleted;
  finally
    SafeLeaveLock;
  end;
end;

function TAIProcessingManager.FailedJobs: Integer;
begin
  if not FLockInitialized then
  begin
    AIDebugLog('[Manager] FailedJobs called on uninitialized manager');
    Result := 0;
    Exit;
  end;
  if not SafeEnterLock then
    Result := 0
  else
  try
    Result := FFailed;
  finally
    SafeLeaveLock;
  end;
end;

function TAIProcessingManager.CancelledJobs: Integer;
begin
  Result := 0;
  if not SafeEnterLock then Exit;
  try
    Result := FCancelled;
  finally
    SafeLeaveLock;
  end;
end;

function TAIProcessingManager.PendingJobs: Integer;
begin
  if not FLockInitialized then
  begin
    AIDebugLog('[Manager] PendingJobs called on uninitialized manager');
    Result := 0;
    Exit;
  end;
  if not SafeEnterLock then
    Result := 0
  else
  try
    // Additional safety: check queues are still valid before accessing
    if not Assigned(FPending) or not Assigned(FApplying) then
      Result := 0 // Queues freed during shutdown
    else
      // FInFlight already counts jobs being processed (dequeued but not yet in applying)
      // So we count: pending (not started) + in-flight (being processed) + applying (done, waiting for main thread)
      Result := FPending.Count + FInFlight + FApplying.Count;
  finally
    SafeLeaveLock;
  end;
end;

function TAIProcessingManager.InFlightJobs: Integer;
begin
  if not FLockInitialized then
  begin
    AIDebugLog('[Manager] InFlightJobs called on uninitialized manager');
    Result := 0;
    Exit;
  end;
  if not SafeEnterLock then
    Result := 0
  else
  try
    Result := FInFlight;
  finally
    SafeLeaveLock;
  end;
end;

function TAIProcessingManager.IsIdle: Boolean;
begin
  if not FLockInitialized then
  begin
    AIDebugLog('[Manager] IsIdle called on uninitialized manager');
    Result := True;  // Assume idle during shutdown
    Exit;
  end;
  if not SafeEnterLock then
  begin
    // During shutdown, if we can't get the lock, assume not idle (defer further processing)
    Result := False;
    Exit;
  end;
  try
    // Additional safety: check queues are still valid before accessing
    if not Assigned(FPending) or not Assigned(FApplying) then
    begin
      Result := False; // Queues freed during shutdown
      Exit;
    end;
    Result := (FPending.Count = 0) and (FApplying.Count = 0) and (FInFlight = 0);
  finally
    SafeLeaveLock;
  end;
end;

function TAIProcessingManager.IsStopped: Boolean;
begin
  ReapFinishedWorkers;
  Result := IsIdle and (FWorkers.Count = 0) and not FPumping;
end;

function TAIProcessingManager.Errors: TStrings;
begin
  Result := FErrors;
end;

function TAIProcessingManager.FlowName: string;
begin
  Result := FFlowName;
end;

function TAIProcessingManager.AverageRequestTime: Double;
begin
  SafeEnterLock;
  try
    if FRequestCount > 0 then
      Result := FTotalRequestTime / FRequestCount
    else
      Result := 0;
  finally
    SafeLeaveLock;
  end;
end;

function TAIProcessingManager.EstimatedTimeRemaining: Double;
var
  avgTime: Double;
  elapsedSeconds: Double;
  effectiveParallelism: Integer;
  remaining, processed: Integer;
begin
  SafeEnterLock;
  try
    remaining := FTotalJobs - FCompleted - FFailed - FCancelled;
    if remaining <= 0 then
    begin
      Result := 0;
      Exit;
    end;

    processed := FCompleted + FFailed;
    if (FBatchStartTime > 0) and (processed > 0) then
    begin
      elapsedSeconds := (Now - FBatchStartTime) * 24 * 60 * 60;
      if elapsedSeconds > 0 then
      begin
        // Wall-clock throughput already includes actual parallelism, API latency,
        // parsing, and main-thread application time. This avoids underestimating
        // ETA when MaxParallel is greater than the number of remaining verses.
        Result := (remaining * elapsedSeconds) / processed;
        Exit;
      end;
    end;

    if FRequestCount = 0 then
    begin
      Result := 0;
      Exit;
    end;

    avgTime := FTotalRequestTime / FRequestCount;
    effectiveParallelism := FMaxParallel;
    if effectiveParallelism < 1 then
      effectiveParallelism := 1;
    if (FTotalJobs > 0) and (effectiveParallelism > FTotalJobs) then
      effectiveParallelism := FTotalJobs;

    Result := (remaining * avgTime) / effectiveParallelism;
    if (remaining > 0) and (Result < avgTime) then
      Result := avgTime;
  finally
    SafeLeaveLock;
  end;
end;

function TAIProcessingManager.GetETAFormatted: string;
var
  etaSeconds: Double;
  hours, minutes, seconds, totalSeconds: Integer;
begin
  etaSeconds := EstimatedTimeRemaining;
  if etaSeconds <= 0 then
  begin
    Result := '--:--:--';
    Exit;
  end;
  totalSeconds := Trunc(etaSeconds);
  if etaSeconds > totalSeconds then
    Inc(totalSeconds);
  if totalSeconds < 1 then
    totalSeconds := 1;

  hours := totalSeconds div 3600;
  minutes := (totalSeconds mod 3600) div 60;
  seconds := totalSeconds mod 60;
  Result := Format('%.2d:%.2d:%.2d', [hours, minutes, seconds]);
end;

function TAIProcessingManager.PromptTokens: Int64;
begin
  if not FLockInitialized then
  begin
    Result := 0;
    Exit;
  end;
  if not SafeEnterLock then
    Result := 0
  else
  try
    Result := FTotalPromptTokens;
  finally
    SafeLeaveLock;
  end;
end;

function TAIProcessingManager.CompletionTokens: Int64;
begin
  if not FLockInitialized then
  begin
    Result := 0;
    Exit;
  end;
  if not SafeEnterLock then
    Result := 0
  else
  try
    Result := FTotalCompletionTokens;
  finally
    SafeLeaveLock;
  end;
end;

function TAIProcessingManager.TotalTokens: Int64;
begin
  if not FLockInitialized then
  begin
    Result := 0;
    Exit;
  end;
  if not SafeEnterLock then
    Result := 0
  else
  try
    Result := FTotalTokens;
  finally
    SafeLeaveLock;
  end;
end;

procedure TAIProcessingManager.NotifyStateChange(Job: TAIJob);
begin
  if Assigned(FOnJobStateChange) then
    FOnJobStateChange(Self, Job.Index, Job.State, Job.ErrorMsg);
end;

procedure TAIProcessingManager.NotifyJobCompleted(Job: TAIJob);
begin
  if Assigned(FOnJobCompleted) and Assigned(Job.Parsed) then
    FOnJobCompleted(Self, Job.Index, Job.Parsed);
end;

end.
