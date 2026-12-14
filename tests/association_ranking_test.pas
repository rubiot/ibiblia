unit association_ranking_test;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, FormAssociationRanking;

type
  TAssociationRankingFormTests = class(TTestCase)
  private
    FForm: TFrmAssociationRanking;
    FReviewedAnswer, FReviewedPrompt: string;
    FReviewedAttempts: Integer;
    procedure ReadSavedCase(Data: PtrInt);
    procedure RunUntilStopped;
    procedure ConfigureModels;
    procedure ConfigurePlan;
    procedure CaptureIfRequested(const Name: string);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure FilterPreservesHiddenChecksAndNeverCallsProvider;
    procedure CatalogRefreshIsExplicitAndDoesNotStartTests;
    procedure CatalogRefreshFailureKeepsComparisonAvailable;
    procedure CatalogRefreshDetachesAndSkipsUnsupportedProviders;
    procedure CatalogRefreshWaitsForPausedComparison;
    procedure SeparateWinnersDetailsAndExplicitChoice;
    procedure AdaptiveComparisonRetainsEarlierResultsByModeAndEffort;
    procedure AdaptiveCancellationDoesNotStartTheNextEffort;
    procedure AdaptivePlanResumesAtTheCurrentEffort;
    procedure RejectedAndInconclusiveNeverBecomeWinners;
    procedure CancelOnlyWaitsForOneRequest;
    procedure ReviewShowsFailedCaseWithoutNewRequests;
    procedure SavedResultsReopenWithoutNewRequests;
    procedure CatalogAccumulatesIndependentEvaluationsWithoutSharingCases;
    procedure InvalidOrCancelledCatalogPreservesLocalResults;
    procedure CatalogNeverExportsCustomProviderOrChangesCredentials;
    procedure OfflineCatalogDoesNotAddModelsToTheAccount;
    procedure OfficialUpdateReloadsAndPreservesSelection;
    procedure OfficialUpdateStaysInItsSourceAndDetaches;
    procedure OfficialUpdateFailureKeepsCurrentResults;
    procedure SavedPlanCanBeReviewedWhileSignedOut;
    procedure SaveFailureKeepsLiveResults;
    procedure PortugueseLabelsAndLayout;
    procedure PlanRequiresConsentAndIgnoresAPIModels;
    procedure QuotaPausesSecondModelAndResumesOnlyPendingCases;
    procedure ManualPauseKeepsCasesAndBlocksOtherRegistrations;
    procedure RenewalFailureResumesWithOriginalRegistration;
    procedure CancelPausedComparisonKeepsQualifiedModel;
    procedure InvalidPlanDataFailsQualification;
    procedure PlanRanksTwoModelsByModeAndHonorsAccountPause;
    procedure PermissionDenialHoldsTheRestOfTheQueue;
  end;

implementation

uses
  Forms, Controls, Graphics, LCLTranslator, ai_effective_settings, llmclient,
  ai_association_ranking, ai_association_benchmark, FormAssociationBenchmark,
  DateUtils, ai_providers, ai_chatgpt_session, ai_chatgpt_http, ai_options_worker,
  form_ranking_usage, ai_evaluation_runs, ai_evaluation_catalog, ai_recommendation_profiles,
  ai_catalog_update, ai_official_catalog;

type
  TOfflineClient = class(TBaseLLMClient)
  protected
    function HttpPostJson(const Url, JsonBody: string;
      const ExtraHeaders: array of string): string; override;
  public
    function AskChatCompletions(const Messages: array of TLLMMessage): TLLMResponse; override;
    function Generate(const Messages: array of TLLMMessage;
      Format: TLLMOutputFormat): TLLMResponse; override;
  end;

  TCatalogTask = class(TInterfacedObject, IAIOptionsTask)
    Ready, Cancelled: Boolean;
    FailureText: string;
    function Finished: Boolean;
    function Cancel: Boolean;
    function RevocationConfirmed: Boolean;
    function FirstRegistration: Boolean;
    procedure ReadResult(Models: TStrings; out Failure: string);
  end;

  TOfficialTask = class(TInterfacedObject, ICatalogUpdateTask)
    Ready: Boolean;
    Outcome: TCatalogUpdateStatus;
    function Finished: Boolean;
    function Status: TCatalogUpdateStatus;
  end;

  TOfflineRanking = class(TFrmAssociationRanking)
  protected
    function HistoryDirectory: string; override;
    function CatalogPath(Bundled: Boolean): string; override;
    function CatalogCachePath: string; override;
    function BeginCatalogUpdate: ICatalogUpdateTask; override;
    function PickCatalogFile(ForExport: Boolean; out Path: string): Boolean; override;
    function ConfirmCatalog(const Title, Preview: string): Boolean; override;
    function CreateClient(const Connection: TAIResolvedConnection): TBaseLLMClient; override;
    function BeginModelsDevRefresh(const Connection: TAIResolvedConnection): IAIOptionsTask; override;
  public
    Refreshes: Integer;
    OfficialUpdates: Integer;
    OfficialTask: TOfficialTask;
    CatalogFile, Confirmation: string;
    AllowFiles: Boolean;
    Confirmations: Integer;
    RefreshConnection: TAIResolvedConnection;
    Task: TCatalogTask;
  end;

  TPlanRanking = class(TOfflineRanking)
  protected
    function CreateClient(const Connection: TAIResolvedConnection): TBaseLLMClient; override;
    function ConfirmUsage(const Account, Cases: string; MaxCalls: Integer;
      Resuming, Interrupted: Boolean): Boolean; override;
    function BeginSignIn(const ClientID: string): IAIOptionsTask; override;
  public
    ApprovedUsage, IsResume, Warned: Boolean;
    MaxRequests: Integer;
    Summary, LoginID: string;
  end;

  TPlanLogin = class(TInterfacedObject, IAIOptionsTask)
    function Finished: Boolean;
    function Cancel: Boolean;
    function RevocationConfirmed: Boolean;
    function FirstRegistration: Boolean;
    procedure ReadResult(Models: TStrings; out Failure: string);
  end;

var
  Calls: LongInt;
  Plan: TEvaluationPlan;
  FirstModel: string;
  FailAt: Integer;
  FailureKind: TChatGPTFailureKind;
  RequestLog: string;
  EffortLog: string;
  AdaptiveFixture: Boolean;
  TestHistory: string;

function TOfflineRanking.HistoryDirectory: string;
begin
  Result := TestHistory;
end;

function TOfflineRanking.CatalogPath(Bundled: Boolean): string;
begin
  if Bundled then Result := TestHistory + PathDelim + 'bundled.json'
  else Result := TestHistory + PathDelim + 'imported.json';
end;

function TOfflineRanking.CatalogCachePath: string;
begin
  Result := TestHistory + PathDelim + 'cache.json';
end;

function TOfflineRanking.PickCatalogFile(ForExport: Boolean; out Path: string): Boolean;
begin
  Path := CatalogFile;
  Result := Path <> '';
end;

function TOfflineRanking.ConfirmCatalog(const Title, Preview: string): Boolean;
begin
  Inc(Confirmations);
  Confirmation := Preview;
  Result := AllowFiles;
end;

function TCatalogTask.Finished: Boolean;
begin
  Result := Ready;
end;

function TCatalogTask.Cancel: Boolean;
begin
  Cancelled := True;
  Result := True;
end;

function TCatalogTask.RevocationConfirmed: Boolean;
begin
  Result := False;
end;

function TCatalogTask.FirstRegistration: Boolean;
begin
  Result := False;
end;

procedure TCatalogTask.ReadResult(Models: TStrings; out Failure: string);
begin
  Failure := FailureText;
end;

function TOfflineRanking.BeginModelsDevRefresh(const Connection: TAIResolvedConnection): IAIOptionsTask;
begin
  Inc(Refreshes);
  RefreshConnection := Connection;
  Task := TCatalogTask.Create;
  Result := Task;
end;

function TOfflineClient.HttpPostJson(const Url, JsonBody: string;
  const ExtraHeaders: array of string): string;
begin
  Result := '';
  raise Exception.Create('Network unavailable');
end;

function TOfflineClient.AskChatCompletions(const Messages: array of TLLMMessage): TLLMResponse;
begin
  Result := Default(TLLMResponse);
  raise Exception.Create('Expected structured output');
end;

function TOfflineClient.Generate(const Messages: array of TLLMMessage;
  Format: TLLMOutputFormat): TLLMResponse;
var I: Integer; Mode: Boolean; Data: string;
begin
  Result := Default(TLLMResponse);
  if InterlockedIncrement(Calls) = 1 then FirstModel := Model;
  if (Format <> lofJSON) or not PreferFastResponse or
     (GetCurrentThreadID = MainThreadID) or (Length(Messages) <> 2) then
    raise Exception.Create('Bad comparison request');
  if Model = 'fixture-offline' then raise Exception.Create('429 secret-value');
  for Mode := False to True do
    for I := 0 to High(Plan[Mode]) do
      if (Messages[1].Content = Plan[Mode][I].Messages[1].Content) and
         (Messages[0].Content = Plan[Mode][I].Messages[0].Content) then
      begin
        RequestLog := RequestLog + Model + '/' + IntToStr(I) + ' ';
        EffortLog := EffortLog + ReasoningEffort + '/' + IntToStr(I) + ' ';
        if Calls = FailAt then
        begin
          if FailureKind = cfSignIn then ClearChatGPTSession;
          raise EChatGPTRequestError.Create('secret-value',FailureKind);
        end;
        Data := Plan[Mode][I].Sample.ExpectedData;
        if AdaptiveFixture and (Model = 'gpt-6.1-terra') and not Mode and (I = 2)
          and ((ReasoningEffort = 'none') or (ReasoningEffort = 'low')) then Data := '[]';
        if (Model = 'fixture-incomplete') or ((Model = 'gpt-6-luna') and
           ((Mode and (I = 0)) or (not Mode and (I = 4)))) then Data := '[]';
        Result.Content := '{"data":' + Data + '}';
        Result.Usage.PromptTokens := 400;
        Result.Usage.CompletionTokens := 30 + I;
        Exit;
      end;
  raise Exception.Create('Unexpected prompt');
end;

function TOfflineRanking.CreateClient(const Connection: TAIResolvedConnection): TBaseLLMClient;
begin
  if (Connection.Provider <> 'OpenAI') or (Connection.ApiKey <> 'fake') then
    raise Exception.Create('Provider changed');
  Result := TOfflineClient.Create(Connection.Model, '');
end;

procedure TAssociationRankingFormTests.ConfigureModels;
var
  Connection: TAIResolvedConnection;
  Models: TStringList;
begin
  Connection := Default(TAIResolvedConnection);
  Connection.Provider := 'OpenAI';
  Connection.Model := 'gpt-6.1-terra';
  Connection.ApiKey := 'fake';
  Models := TStringList.Create;
  try
    Models.Add('fixture-incomplete');
    Models.Add('fixture-offline');
    Models.Add('gpt-6-luna');
    Models.Add('gpt-6.1-terra');
    FForm := TOfflineRanking.Create(nil);
    FForm.Configure(Connection, Models);
    AssertEquals(Ord(bfMedium), FForm.FailurePolicy.ItemIndex);
    FForm.FailurePolicy.ItemIndex := Ord(bfStop);
    FForm.ModeChanged(nil);
  finally
    Models.Free;
  end;
end;

procedure TAssociationRankingFormTests.SetUp;
var ID: TGUID;
begin
  inherited SetUp;
  AssertEquals(0, CreateGUID(ID));
  TestHistory := ExtractFilePath(ParamStr(0)) + 'ranking-test-' + GUIDToString(ID);
  Application.Initialize;
  Calls := 0;
  FirstModel := '';
  FailAt := 0;
  RequestLog := '';
  EffortLog := '';
  AdaptiveFixture := False;
  Plan := BuildEvaluationPlan;
  ConfigureModels;
end;

procedure TAssociationRankingFormTests.TearDown;
var Search: TSearchRec;
begin
  if FForm is TPlanRanking then ClearChatGPTSession;
  FreeAndNil(FForm);
  if DirectoryExists(TestHistory) then
  begin
    if FindFirst(TestHistory + PathDelim + '*.json', faAnyFile, Search) = 0 then
    try
      repeat
        DeleteFile(TestHistory + PathDelim + Search.Name);
      until FindNext(Search) <> 0;
    finally
      FindClose(Search);
    end;
    AssertTrue(RemoveDir(TestHistory));
  end;
  TestHistory := '';
  Plan := Default(TEvaluationPlan);
  inherited TearDown;
end;

procedure TAssociationRankingFormTests.RunUntilStopped;
var Started: QWord;
begin
  Started := GetTickCount64;
  while FForm.Running and (GetTickCount64 - Started < 10000) do
  begin
    Sleep(2);
    FForm.PollTimer(nil);
  end;
  AssertFalse(FForm.Running);
  AssertFalse(FForm.Poll.Enabled);
  AssertEquals(not FForm.Paused,FForm.ModelList.Enabled);
end;

procedure TAssociationRankingFormTests.FilterPreservesHiddenChecksAndNeverCallsProvider;
begin
  AssertEquals(17,FForm.TotalProgress.Max);
  FForm.Filter.Text := 'luna';
  AssertEquals(1,FForm.ModelList.Count);
  FForm.BtnSelect.Click;
  AssertEquals(34,FForm.TotalProgress.Max);
  FForm.Filter.Clear;
  AssertTrue(FForm.ModelList.Checked[2]);
  AssertTrue(FForm.ModelList.Checked[3]);
  FForm.ChkNew.Checked := False;
  AssertEquals(14,FForm.TotalProgress.Max);
  AssertEquals(1,FForm.ViewMode.ItemIndex);
  FForm.ChkComplete.Checked := False;
  AssertFalse(FForm.BtnStart.Enabled);
  FForm.BtnClear.Click;
  FForm.ChkNew.Checked := True;
  AssertFalse(FForm.BtnStart.Enabled);
  AssertEquals(0,Calls);
end;

procedure TAssociationRankingFormTests.CatalogRefreshIsExplicitAndDoesNotStartTests;
var F: TOfflineRanking;
begin
  F := TOfflineRanking(FForm);
  AssertTrue(F.BtnModelsDev.Visible and F.BtnModelsDev.Enabled);
  AssertTrue(Pos('Models.dev', F.BtnModelsDev.Hint) > 0);
  AssertEquals(0, F.Refreshes);
  F.BtnModelsDev.Click;
  AssertEquals('OpenAI', F.RefreshConnection.Provider);
  AssertEquals('', F.RefreshConnection.Model);
  AssertEquals('', F.RefreshConnection.ApiKey);
  AssertEquals('', F.RefreshConnection.Definition.BaseURL);
  AssertTrue(F.Poll.Enabled);
  F.ModelsDevClick(nil);
  AssertEquals(1, F.Refreshes);
  F.PollTimer(nil);
  F.ChkComplete.Checked := False;
  AssertFalse(F.BtnStart.Enabled);
  AssertFalse(F.BtnModelsDev.Enabled);
  F.StartClick(nil);
  AssertFalse(F.Running);
  F.Task.Ready := True;
  F.LblEstimate.Caption := '';
  F.PollTimer(nil);
  AssertFalse(F.Poll.Enabled);
  AssertEquals(0, Calls);
  AssertTrue(F.BtnStart.Enabled and F.BtnModelsDev.Enabled);
  AssertTrue(Pos('updated', F.LblStatus.Caption) > 0);
  AssertTrue(Pos('10', F.LblEstimate.Caption) > 0);
  AssertEquals(4, F.ModelList.Count);
end;

procedure TAssociationRankingFormTests.CatalogRefreshFailureKeepsComparisonAvailable;
var F: TOfflineRanking; Budget: string;
begin
  F := TOfflineRanking(FForm);
  Budget := F.LblEstimate.Caption;
  F.BtnModelsDev.Click;
  F.Task.FailureText := 'network error secret-value';
  F.Task.Ready := True;
  F.PollTimer(nil);
  AssertEquals(0, Calls);
  AssertEquals(Budget, F.LblEstimate.Caption);
  AssertTrue(Pos('Could not update', F.LblStatus.Caption) > 0);
  AssertEquals(0, Pos('secret-value', F.LblStatus.Caption + F.LblStatus.Hint));
  AssertTrue(F.BtnModelsDev.Enabled);
  F.BtnStart.Click;
  AssertTrue(F.Running);
  AssertFalse(F.BtnModelsDev.Enabled);
  F.ModelsDevClick(nil);
  AssertEquals(1, F.Refreshes);
  RunUntilStopped;
  AssertEquals(17, Calls);
  AssertTrue(F.BtnModelsDev.Enabled);
end;

procedure TAssociationRankingFormTests.CatalogRefreshDetachesAndSkipsUnsupportedProviders;
var F: TOfflineRanking; Owner: IAIOptionsTask; CanClose: Boolean;
  Connection: TAIResolvedConnection; Models: TStringList;
begin
  F := TOfflineRanking(FForm);
  F.BtnModelsDev.Click;
  Owner := F.Task;
  CanClose := False;
  F.FormCloseQuery(nil, CanClose);
  AssertTrue(CanClose and not F.Poll.Enabled);
  AssertTrue(Assigned(Owner) and F.Task.Cancelled);
  FreeAndNil(FForm);
  Connection := Default(TAIResolvedConnection);
  Connection.Provider := 'custom-fixture';
  Models := TStringList.Create;
  try
    Models.Add('gpt-6-luna');
    FForm := TOfflineRanking.Create(nil);
    FForm.Configure(Connection, Models);
    AssertFalse(FForm.BtnModelsDev.Visible);
    FForm.ModelsDevClick(nil);
    AssertEquals(0, TOfflineRanking(FForm).Refreshes);
  finally
    Models.Free;
  end;
end;

procedure TAssociationRankingFormTests.CatalogRefreshWaitsForPausedComparison;
var F: TPlanRanking;
begin
  ConfigurePlan;
  F := TPlanRanking(FForm);
  F.BtnModelsDev.Click;
  AssertEquals(ChatGPTProviderId, F.RefreshConnection.Provider);
  AssertEquals(Int64(0), F.RefreshConnection.ChatGPTVersion);
  AssertEquals('', F.RefreshConnection.Model);
  F.Task.Ready := True;
  F.PollTimer(nil);
  AssertEquals(0, Calls);
  F.BtnStart.Click;
  F.BtnPause.Click;
  RunUntilStopped;
  AssertTrue(F.Paused);
  AssertFalse(F.BtnModelsDev.Enabled);
  F.ModelsDevClick(nil);
  AssertEquals(1, F.Refreshes);
end;

procedure TAssociationRankingFormTests.SeparateWinnersDetailsAndExplicitChoice;
begin
  FForm.BtnSelect.Click;
  FForm.BtnStart.Click;
  RunUntilStopped;
  AssertEquals(32,Calls);
  AssertEquals('gpt-6-luna',FirstModel);
  AssertEquals(3,FForm.Approved.RowCount);
  AssertEquals('gpt-6.1-terra',FForm.Approved.Cells[1,1]);
  AssertEquals('gpt-6-luna',FForm.Approved.Cells[1,2]);
  AssertEquals('4345',FForm.Approved.Cells[4,1]);
  AssertTrue(FForm.Approved.Cells[5,1] <> '—');
  AssertEquals('',FForm.ChosenModel);
  FForm.SortClick(FForm.Approved,True,5);
  AssertEquals('gpt-6-luna', FForm.Approved.Cells[1,1]);
  FForm.ViewMode.ItemIndex := 1;
  FForm.ViewChanged(nil);
  AssertEquals(2,FForm.Approved.RowCount);
  AssertEquals('gpt-6.1-terra',FForm.Approved.Cells[1,1]);
  AssertEquals(4,FForm.Other.RowCount);
  FForm.BtnUse.Click;
  AssertEquals('gpt-6.1-terra', FForm.ChosenModel);
  AssertEquals(mrOK,FForm.ModalResult);
end;

procedure TAssociationRankingFormTests.AdaptiveComparisonRetainsEarlierResultsByModeAndEffort;
var Connection: TAIResolvedConnection; Models: TStringList;
begin
  AdaptiveFixture := True;
  FForm.FailurePolicy.ItemIndex := Ord(bfMedium);
  FForm.ModeChanged(nil);
  AssertEquals(33, FForm.TotalProgress.Max);
  FForm.BtnStart.Click;
  RunUntilStopped;
  AssertEquals(21, Calls);
  AssertEquals(33, FForm.TotalProgress.Position);
  AssertEquals(1, Pos('none/0 none/1 none/2 low/2 medium/2 medium/0 medium/1 medium/3 medium/4 ', EffortLog));
  AssertTrue(Pos('medium/9 none/0 none/1 ', EffortLog) > 0);
  AssertEquals(2, FForm.Approved.RowCount);
  AssertEquals('', FForm.Other.Cells[0,1]);
  AssertEquals('Medium', FForm.Approved.Cells[6,1]);
  AssertEquals('4345', FForm.Approved.Cells[4,1]);
  AssertEquals(FormatFloat('0.000000##', 0.005725), FForm.Approved.Cells[5,1]);
  AssertTrue(Pos('3 attempts', FForm.LblReason.Caption) > 0);
  AssertTrue(Pos('21 ', FForm.LblStatus.Caption) > 0);
  AssertTrue(Pos(FormatFloat('0.000000##', 0.011905), FForm.LblStatus.Caption) > 0);
  CaptureIfRequested('adaptativo');
  Application.QueueAsyncCall(@ReadSavedCase, 0);
  try
    FForm.BtnDetails.Click;
  finally
    Application.RemoveAsyncCalls(Self);
  end;
  AssertEquals(3, FReviewedAttempts);
  AssertTrue(Pos('{"data":[]}', FReviewedAnswer) > 0);
  FForm.ViewMode.ItemIndex := 1;
  FForm.ViewChanged(nil);
  AssertEquals('Off', FForm.Approved.Cells[6,1]);
  FForm.BtnUse.Click;
  AssertTrue(FForm.ChosenComplete);
  AssertEquals('none', FForm.ChosenEffort);
  FreeAndNil(FForm);
  Connection := Default(TAIResolvedConnection);
  Connection.Provider := 'OpenAI';
  Models := TStringList.Create;
  try
    Models.Add('gpt-6.1-terra');
    FForm := TOfflineRanking.Create(nil);
    FForm.Configure(Connection, Models, True);
    AssertEquals(3, FForm.Other.RowCount);
    AssertTrue(FForm.Other.Cells[4,1] <> FForm.Other.Cells[4,2]);
    AssertEquals('Medium', FForm.Approved.Cells[7,1]);
    AssertTrue(FForm.BtnUse.Enabled);
    FForm.BtnUse.Click;
    AssertFalse(FForm.ChosenComplete);
    AssertEquals('medium', FForm.ChosenEffort);
    AssertEquals(21, Calls);
  finally
    Models.Free;
  end;
end;

procedure TAssociationRankingFormTests.AdaptiveCancellationDoesNotStartTheNextEffort;
var Started: QWord;
begin
  AdaptiveFixture := True;
  FForm.ChkComplete.Checked := False;
  FForm.FailurePolicy.ItemIndex := Ord(bfMaximum);
  FForm.ModeChanged(nil);
  AssertEquals(30, FForm.TotalProgress.Max);
  FForm.BtnStart.Click;
  Started := GetTickCount64;
  while FForm.Running and (FForm.TotalProgress.Position < 2) and
    (GetTickCount64 - Started < 10000) do
  begin
    Sleep(2);
    FForm.PollTimer(nil);
  end;
  AssertTrue(FForm.Running);
  FForm.BtnStart.Click;
  RunUntilStopped;
  AssertEquals(3, Calls);
  AssertEquals('none/0 none/1 none/2 ', EffortLog);
  AssertFalse(FForm.BtnUse.Enabled);
  AssertTrue(FForm.BtnDetails.Enabled);
end;

procedure TAssociationRankingFormTests.RejectedAndInconclusiveNeverBecomeWinners;
begin
  FForm.BtnClear.Click;
  FForm.Filter.Text := 'fixture';
  FForm.BtnSelect.Click;
  FForm.ChkComplete.Checked := False;
  FForm.FailurePolicy.ItemIndex := Ord(bfRetry);
  FForm.ModeChanged(nil);
  FForm.BtnStart.Click;
  RunUntilStopped;
  AssertEquals(3,Calls);
  AssertEquals('',FForm.Approved.Cells[1,1]);
  AssertTrue(FForm.Other.Cells[1,1] <> FForm.Other.Cells[1,2]);
  AssertEquals(0,Pos('secret-value',FForm.Other.Cells[2,2] + FForm.LblStatus.Caption));
  AssertTrue(FForm.BtnDetails.Enabled);
  AssertFalse(FForm.BtnUse.Enabled);
  FForm.UseClick(nil);
  AssertEquals('',FForm.ChosenModel);
end;

procedure TAssociationRankingFormTests.CancelOnlyWaitsForOneRequest;
var CanClose: Boolean;
begin
  FForm.BtnStart.Click;
  CanClose := True;
  FForm.FormCloseQuery(nil,CanClose);
  AssertFalse(CanClose);
  RunUntilStopped;
  AssertEquals(1,Calls);
  AssertFalse(FForm.BtnUse.Enabled);
  FForm.BtnStart.Click;
  RunUntilStopped;
  AssertEquals(18,Calls);
  AssertTrue(FForm.BtnUse.Enabled);
end;

procedure TAssociationRankingFormTests.ReviewShowsFailedCaseWithoutNewRequests;
var
  Review: TFrmAssociationBenchmark;
  Entries: TBenchmarkEntries;
  Connection: TAIResolvedConnection;
begin
  Entries := Copy(Plan[True], 0, 1);
  Entries[0].Answer := '{"data":[]}';
  Entries[0].Score := EvaluateBenchmarkResponse(Entries[0].Sample, Entries[0].Answer);
  Entries[0].Scored := True;
  Connection := Default(TAIResolvedConnection);
  Connection.Model := 'fixture';
  Review := TFrmAssociationBenchmark.Create(nil);
  try
    Review.Review(Connection, Entries, 'Mode', 'Failed');
    AssertFalse(Review.BtnStart.Visible);
    AssertEquals(2, Review.GridCases.RowCount);
    AssertTrue(Pos(Entries[0].Sample.Title, Review.GridCases.Cells[0,1]) > 0);
    AssertTrue(Pos('Peter',Review.MemoCompare.Text) > 0);
    AssertTrue(Pos('{"data":[]}',Review.MemoRaw.Text) > 0);
    AssertTrue(Pos('Existing associations',Review.MemoPrompt.Text) > 0);
    AssertEquals(0,Calls);
  finally
    Review.Free;
  end;
end;

procedure TAssociationRankingFormTests.ReadSavedCase(Data: PtrInt);
var I: Integer; Review: TFrmAssociationBenchmark;
begin
  for I := 0 to Screen.FormCount - 1 do
    if (Screen.Forms[I] is TFrmAssociationBenchmark) and
       (fsModal in Screen.Forms[I].FormState) then
    begin
      Review := TFrmAssociationBenchmark(Screen.Forms[I]);
      FReviewedAttempts := Review.AttemptList.Items.Count;
      if Review.AttemptList.Visible then
      begin
        Review.AttemptList.ItemIndex := 0;
        Review.AttemptChanged(nil);
      end;
      FReviewedAnswer := Review.MemoRaw.Text;
      FReviewedPrompt := Review.MemoPrompt.Text;
      Review.ModalResult := mrCancel;
      Exit;
    end;
  if Assigned(Screen.ActiveCustomForm) then Screen.ActiveCustomForm.ModalResult := mrCancel;
end;

{$I association_ranking_catalog_test.inc}

procedure TAssociationRankingFormTests.SavedResultsReopenWithoutNewRequests;
var Connection: TAIResolvedConnection; Models: TStringList; Count: Integer;
begin
  FForm.BtnSelect.Click;
  FForm.BtnStart.Click;
  RunUntilStopped;
  Count := Calls;
  FreeAndNil(FForm);
  Connection := Default(TAIResolvedConnection);
  Connection.Provider := 'OpenAI';
  Models := TStringList.Create;
  try
    FForm := TOfflineRanking.Create(nil);
    FForm.Configure(Connection, Models, True);
    AssertFalse(FForm.BtnStart.Visible);
    AssertFalse(FForm.BtnModelsDev.Visible);
    FForm.ModelsDevClick(nil);
    AssertEquals(0, TOfflineRanking(FForm).Refreshes);
    AssertTrue(FForm.BtnDetails.Enabled);
    AssertFalse(FForm.BtnUse.Enabled);
    AssertEquals(3, FForm.Approved.RowCount);
    AssertEquals('gpt-6.1-terra', FForm.Approved.Cells[1,1]);
    AssertEquals('4345', FForm.Approved.Cells[4,1]);
    AssertTrue(FForm.Approved.Cells[6,1] <> '');
    AssertEquals('Off', FForm.Approved.Cells[7,1]);
    AssertEquals('fixture-incomplete', FForm.Other.Cells[0,1]);
    AssertEquals(2, FForm.Other.RowCount);
    Application.QueueAsyncCall(@ReadSavedCase, 0);
    try
      FForm.BtnDetails.Click;
    finally
      Application.RemoveAsyncCalls(Self);
    end;
    AssertTrue(Pos(Plan[False][0].Sample.ExpectedData, FReviewedAnswer) > 0);
    AssertTrue(Pos('Peter', FReviewedPrompt) > 0);
    FForm.SortClick(FForm.Approved, True, 5);
    AssertEquals('gpt-6-luna', FForm.Approved.Cells[1,1]);
    FForm.ViewMode.ItemIndex := 1;
    FForm.ViewChanged(nil);
    AssertEquals(2, FForm.Approved.RowCount);
    AssertEquals(3, FForm.Other.RowCount);
    FForm.UseClick(nil);
    FForm.StartClick(nil);
    AssertFalse(FForm.Running);
    AssertEquals('', FForm.ChosenModel);
    FreeAndNil(FForm);
    Models.Add('gpt-6.1-terra');
    FForm := TOfflineRanking.Create(nil);
    FForm.Configure(Connection, Models, True);
    AssertTrue(FForm.BtnUse.Enabled);
    FForm.BtnUse.Click;
    AssertEquals('gpt-6.1-terra', FForm.ChosenModel);
    AssertEquals(Count, Calls);
  finally
    Models.Free;
  end;
end;

procedure TAssociationRankingFormTests.SavedPlanCanBeReviewedWhileSignedOut;
var Connection: TAIResolvedConnection; Models: TStringList; Count: Integer;
begin
  ConfigurePlan;
  FForm.BtnStart.Click;
  RunUntilStopped;
  Count := Calls;
  FreeAndNil(FForm);
  ClearChatGPTSession;
  Connection := Default(TAIResolvedConnection);
  Connection.Provider := ChatGPTProviderId;
  Models := TStringList.Create;
  try
    FForm := TOfflineRanking.Create(nil);
    FForm.Configure(Connection, Models, True);
    AssertTrue(FForm.BtnDetails.Enabled);
    AssertFalse(FForm.BtnUse.Enabled);
    AssertFalse(FForm.BtnManage.Visible);
    AssertEquals('ChatGPT plan', FForm.Approved.Cells[5,1]);
    AssertEquals('Default', FForm.Approved.Cells[7,1]);
    Application.QueueAsyncCall(@ReadSavedCase, 0);
    try
      FForm.BtnDetails.Click;
    finally
      Application.RemoveAsyncCalls(Self);
    end;
    AssertTrue(Pos('Peter', FReviewedPrompt) > 0);
    AssertEquals(Count, Calls);
  finally
    Models.Free;
  end;
end;

procedure TAssociationRankingFormTests.SaveFailureKeepsLiveResults;
begin
  TestHistory := '';
  FForm.ChkComplete.Checked := False;
  FForm.BtnStart.Click;
  RunUntilStopped;
  AssertTrue(Pos('could not be saved', FForm.LblStatus.Caption) > 0);
  AssertTrue(FForm.BtnDetails.Enabled and FForm.BtnUse.Enabled);
end;

procedure CaptureDialogIfRequested(Dialog: TCustomForm; const Name: string);
var Bitmap: TBitmap; Picture: TPortableNetworkGraphic; Folder: string;
begin
  Folder := GetEnvironmentVariable('IBIBLIA_RANK_CAPTURE');
  if Folder = '' then Exit;
  Dialog.Show;
  Dialog.Repaint;
  Application.ProcessMessages;
  Bitmap := Dialog.GetFormImage;
  Picture := TPortableNetworkGraphic.Create;
  try
    Picture.Assign(Bitmap);
    Picture.SaveToFile(IncludeTrailingPathDelimiter(Folder) + Name + '.png');
  finally
    Picture.Free;
    Bitmap.Free;
    Dialog.Hide;
  end;
end;

procedure TAssociationRankingFormTests.CaptureIfRequested(const Name: string);
begin
  CaptureDialogIfRequested(FForm,Name);
end;

procedure TAssociationRankingFormTests.PortugueseLabelsAndLayout;
var LanguagesDir: string; Models: TStringList; Connection: TAIResolvedConnection;
begin
  FreeAndNil(FForm);
  LanguagesDir := ExpandFileName(ExtractFilePath(ParamStr(0)) + '..\languages');
  SetDefaultLang('en', LanguagesDir, 'iBiblia', False);
  try
    SetDefaultLang('pt', LanguagesDir, 'iBiblia', False);
    ConfigureModels;
    FForm.FailurePolicy.ItemIndex := Ord(bfMedium);
    FForm.ModeChanged(nil);
    AssertEquals('Aumentar até o nível médio', FForm.FailurePolicy.Text);
    AdaptiveFixture := True;
    AssertEquals('Iniciar comparação',FForm.BtnStart.Caption);
    AssertEquals('Nota ↓',FForm.Approved.Cells[2,0]);
    AssertEquals('Associar do zero',FForm.ChkNew.Caption);
    AssertEquals('Atualizar Models.dev', FForm.BtnModelsDev.Caption);
    AssertTrue(FForm.LblRanking.Left + FForm.LblRanking.Width < FForm.BtnModelsDev.Left);
    AssertTrue(FForm.BtnModelsDev.Left + FForm.BtnModelsDev.Width < FForm.ViewMode.Left);
    AssertTrue(FForm.BtnCases.Left+FForm.BtnCases.Width < FForm.BtnDetails.Left);
    CaptureIfRequested('inicial');
    FForm.BtnSelect.Click;
    FForm.BtnStart.Click;
    RunUntilStopped;
    CaptureIfRequested('ranking');
    FForm.Other.Row := 1;
    FForm.GridClick(FForm.Other);
    AssertFalse(FForm.BtnUse.Enabled);
    CaptureIfRequested('motivo');
    FreeAndNil(FForm);
    Models := TStringList.Create;
    try
      Models.Add('gpt-6.1-terra');
      Connection := Default(TAIResolvedConnection);
      Connection.Provider := 'OpenAI';
      FForm := TOfflineRanking.Create(nil);
      FForm.Configure(Connection, Models, True);
      AssertEquals('Esforço', FForm.Approved.Cells[7,0]);
      AssertEquals('Médio', FForm.Approved.Cells[7,1]);
      FForm.Show;
      Application.ProcessMessages;
      AssertTrue(FForm.BtnUse.Enabled);
      CaptureIfRequested('historico');
      AssertEquals('Minhas avaliações', FForm.ResultSource.Text);
      AssertEquals('Importar catálogo…', FForm.BtnImport.Caption);
      AssertEquals('Exportar resultados…', FForm.BtnExport.Caption);
      TOfflineRanking(FForm).AllowFiles := True;
      TOfflineRanking(FForm).CatalogFile := TestHistory + PathDelim + 'sample.json';
      FForm.BtnExport.Click;
      FForm.BtnImport.Click;
      AssertEquals('Catálogo importado', FForm.ResultSource.Text);
      AssertFalse(FForm.BtnUse.Enabled);
      CaptureIfRequested('catalogo-parcial');
    finally
      Models.Free;
    end;
  finally
    FreeAndNil(FForm);
    SetDefaultLang('en', LanguagesDir, 'iBiblia', False);
  end;
end;

{$I association_ranking_plan_test.inc}

initialization
  RegisterTest(TAssociationRankingFormTests);
end.
