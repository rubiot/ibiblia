unit association_ranking_test;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, FormAssociationRanking;

type
  TAssociationRankingFormTests = class(TTestCase)
  private
    FForm: TFrmAssociationRanking;
    procedure RunUntilStopped;
    procedure ConfigureModels;
    procedure ConfigurePlan;
    procedure CaptureIfRequested(const Name: string);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure FilterPreservesHiddenChecksAndNeverCallsProvider;
    procedure SeparateWinnersDetailsAndExplicitChoice;
    procedure RejectedAndInconclusiveNeverBecomeWinners;
    procedure CancelOnlyWaitsForOneRequest;
    procedure ReviewShowsFailedCaseWithoutNewRequests;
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
  form_ranking_usage;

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

  TOfflineRanking = class(TFrmAssociationRanking)
  protected
    function CreateClient(const Connection: TAIResolvedConnection): TBaseLLMClient; override;
  end;

  TPlanRanking = class(TFrmAssociationRanking)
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
        if Calls = FailAt then
        begin
          if FailureKind = cfSignIn then ClearChatGPTSession;
          raise EChatGPTRequestError.Create('secret-value',FailureKind);
        end;
        Data := Plan[Mode][I].Sample.ExpectedData;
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
  finally
    Models.Free;
  end;
end;

procedure TAssociationRankingFormTests.SetUp;
begin
  inherited SetUp;
  Application.Initialize;
  Calls := 0;
  FirstModel := '';
  FailAt := 0;
  RequestLog := '';
  Plan := BuildEvaluationPlan;
  ConfigureModels;
end;

procedure TAssociationRankingFormTests.TearDown;
begin
  if FForm is TPlanRanking then ClearChatGPTSession;
  FreeAndNil(FForm);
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

procedure TAssociationRankingFormTests.RejectedAndInconclusiveNeverBecomeWinners;
begin
  FForm.BtnClear.Click;
  FForm.Filter.Text := 'fixture';
  FForm.BtnSelect.Click;
  FForm.ChkComplete.Checked := False;
  FForm.ChkConfirm.Checked := True;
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
var LanguagesDir: string;
begin
  FreeAndNil(FForm);
  LanguagesDir := ExpandFileName(ExtractFilePath(ParamStr(0)) + '..\languages');
  SetDefaultLang('en', LanguagesDir, 'iBiblia', False);
  try
    SetDefaultLang('pt', LanguagesDir, 'iBiblia', False);
    ConfigureModels;
    AssertEquals('Iniciar comparação',FForm.BtnStart.Caption);
    AssertEquals('Nota ↓',FForm.Approved.Cells[2,0]);
    AssertEquals('Associar do zero',FForm.ChkNew.Caption);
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
  finally
    FreeAndNil(FForm);
    SetDefaultLang('en', LanguagesDir, 'iBiblia', False);
  end;
end;

{$I association_ranking_plan_test.inc}

initialization
  RegisterTest(TAssociationRankingFormTests);
end.
