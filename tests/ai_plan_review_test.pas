unit ai_plan_review_test;

{$mode objfpc}{$H+}

interface

uses Classes, SysUtils, fpcunit, testregistry;

type
  TAIPlanReviewTests = class(TTestCase)
  private
    FApplyDialogs: Integer;
    procedure AnswerApplyDialog(Data: PtrInt);
    procedure RunApplyReview(const SettingsFile: string; Redo, ExpectDialog: Boolean);
  published
    procedure PausedFormPreservesRejectedVersesAndComments;
    procedure ChangedInputCannotBecomeAnAcceptedPatch;
    procedure PreviewOfAPendingVerseDoesNotDropANewComment;
    procedure AccountLimitBlocksAnotherRequestUntilExplicitResume;
    procedure ApplyOptOutRequiresSuccessfulApplyAndPreservesReview;
    procedure RedoWithSavedPreferenceStillRequiresConfirmation;
  end;

implementation

uses Forms, Controls, Graphics, fpjson, jsonparser, DateUtils, LCLTranslator, SyncObjs,
  ai_flows, ai_batch_work_item, ai_processing_batch, ai_association_flow, ai_processing_manager,
  formaiprocessing, BibleTreeView, PatchFile, ai_chatgpt_session, ai_chatgpt_http,
  ai_effective_settings, ai_providers, llmclient, ai_global_settings,
  form_confirm_associations, ai_flow_config;

type
  TConfirmationReview = class(TFrmAIProcessing)
  protected
    function OpenGlobalSettings: TAIGlobalSettings; override;
  public
    SettingsFile: string;
    function ApplySelected(Proposed, Original: TAIProcessingBatch;
      SelectedIndexes: TAIBatchIndexList): Integer;
  end;

  TMockPlan = class(TProviderLLMClient)
  public
    Calls: PLongInt;
    LimitAt: Integer;
    Started, Release: TEvent;
  protected
    function SendChatGPTRequest(const Body: string): TJSONObject; override;
  end;

  TReviewManager = class(TAIProcessingManager)
  public
    Calls: LongInt;
    Started, Release: TEvent;
  protected
    function CreateLLMClient(const Provider, Model, ApiKey: string): TBaseLLMClient; override;
  end;

function TMockPlan.SendChatGPTRequest(const Body: string): TJSONObject;
var N: Integer;
begin
  N := InterlockedIncrement(Calls^);
  if (N = 1) and Assigned(Started) then
  begin
    Started.SetEvent;
    if Release.WaitFor(5000) <> wrSignaled then raise Exception.Create('Test timed out');
  end;
  if N = LimitAt then
    RaiseChatGPTFailure('subscription_sharing_usage_limit_exceeded',429);
  Result := TJSONObject(GetJSON('{"status":"completed","usage":{"input_tokens":110,"output_tokens":20},' +
    '"output":[{"type":"message","role":"assistant","content":[{"type":"output_text",' +
    '"text":"{\"data\":[[[2],[2]]]}"}]}]}'));
end;

function TReviewManager.CreateLLMClient(const Provider, Model, ApiKey: string): TBaseLLMClient;
var Def: TAIProviderDefinition; Client: TMockPlan;
begin
  if not TryBuiltinAIProvider(Provider,Def) or not UsesChatGPTPlan(Provider) or
     (ApiKey <> '') then raise Exception.Create('Unexpected fixture connection');
  Client := TMockPlan.CreateForProvider(Def,Model,'',True,False,100);
  Client.Calls := @Calls;
  Client.Started := Started;
  Client.Release := Release;
  Client.LimitAt := 38;
  Result := Client;
end;

procedure SelectFixture(const ID: string);
var Slugs: TStringList;
begin
  Slugs := TStringList.Create;
  try
    Slugs.Add('demo');
    ActivateChatGPTSession('fixture-access','example',IncHour(LocalTimeToUniversal(Now)),Slugs,Slugs,ID);
  finally
    Slugs.Free;
  end;
end;

procedure TAIPlanReviewTests.AccountLimitBlocksAnotherRequestUntilExplicitResume;
var Client: TMockPlan; Def: TAIProviderDefinition; Calls: LongInt;
  Messages: array[0..0] of TLLMMessage; I: Integer;
begin
  SelectFixture('quota-account-A');
  ResumeChatGPTUsage;
  AssertTrue(TryBuiltinAIProvider(ChatGPTProviderId,Def));
  Messages[0].Role := 'user';
  Messages[0].Content := 'Example';
  Calls := 0;
  try
    for I := 1 to 3 do
    begin
      Client := TMockPlan.CreateForProvider(Def,'demo','',True,False,100);
      try
        Client.Calls := @Calls;
        Client.LimitAt := 1;
        try
          Client.Generate(Messages,lofText);
          AssertEquals(3,I);
        except
          on E: EChatGPTRequestError do
          begin
            AssertTrue(E.Kind = cfLimit);
            AssertTrue(I < 3);
          end;
        end;
      finally
        Client.Free;
      end;
      if I = 2 then
      begin
        AssertEquals(1,Calls);
        SelectFixture('quota-account-B');
        AssertFalse(ChatGPTUsagePaused);
        SelectFixture('quota-account-A');
        AssertTrue(ChatGPTUsagePaused);
        ResumeChatGPTUsage;
      end;
    end;
    AssertEquals(2,Calls);
  finally
    ResumeChatGPTUsage;
    ClearChatGPTSession;
  end;
end;

procedure TAIPlanReviewTests.PreviewOfAPendingVerseDoesNotDropANewComment;
var Original, Proposals: TAIProcessingBatch; Suggestion: TAIFlowResult;
begin
  Original := TAIProcessingBatch.Create;
  Proposals := TAIProcessingBatch.Create;
  Suggestion := TAIFlowResult.Create;
  try
    Original.Add('1,1,1','word','palavra','','note',1);
    Proposals.Add('1,1,1','word','palavra','','note',1);
    AssertEquals('note',Proposals.EffectiveComments(Original,0));
    Suggestion.SetAcceptedComments('after pause');
    Proposals.ApplyAcceptedResult(0,Suggestion);
    Proposals.AcceptVerseProposal(Original,0);
    AssertEquals('note<br/><br/>after pause',Proposals.EffectiveComments(Original,0));
  finally
    Suggestion.Free;
    Original.Free;
    Proposals.Free;
  end;
end;

procedure TAIPlanReviewTests.ChangedInputCannotBecomeAnAcceptedPatch;
var Original, Proposals: TAIProcessingBatch; Patch: TPatchFile; Data: TVerseData; N: Integer;
begin
  Original := TAIProcessingBatch.Create;
  Proposals := TAIProcessingBatch.Create;
  try
    Original.Add('1,1,1','word','palavra','','note',1);
    Proposals.Add('1,1,1','word','palavra','<par a="0" b="0">','note',1);
    Proposals.AcceptVerseProposal(Original,0);
    Data := Default(TVerseData);
    Data.ReferenceID := '1,1,1';
    Data.OriginalText := 'word';
    Data.TranslatedText := 'palavra';
    Data.Comments := 'note';
    Data.Status := 1;
    AssertTrue(Original.MatchesInput(0,Data));
    Data.Associations := 'new pair';
    AssertFalse(Original.MatchesInput(0,Data));
    Data.Associations := '';
    Data.TranslatedText := 'outra';
    AssertFalse(Original.MatchesInput(0,Data));
    Data.TranslatedText := 'palavra';
    Data.OriginalText := 'different';
    AssertFalse(Original.MatchesInput(0,Data));
    Proposals.MarkOutdated(0,'changed');
    Proposals.AcceptVerseProposal(Original,0);
    AssertFalse(Proposals.HasAcceptedChanges(Original,0));
    AssertEquals('<par a="0" b="0">',Proposals.Pairs[0]);
    Patch := Proposals.CreatePatch(Original,nil,N);
    try
      AssertEquals(0,N);
    finally
      Patch.Free;
    end;
  finally
    Original.Free;
    Proposals.Free;
  end;
end;

procedure TAIPlanReviewTests.PausedFormPreservesRejectedVersesAndComments;
var
  Manager: TReviewManager; Form: TConfirmationReview; Flow: IAIVerseFlow;
  Data: TVerseData; I: Integer; Options: TAIProcessingPreviewOptions;
  Items: TAIBatchWorkItemList; Tree: TBibleTreeView; Connection: TAIResolvedConnection;
  LanguagesDir: string; Capture: Boolean; Image: TBitmap; PNG: TPortableNetworkGraphic;
  FirstStarted, ReleaseFirst: TEvent;

  procedure WaitForReview;
  var Deadline: QWord;
  begin
    Deadline := GetTickCount64 + 15000;
    repeat
      Form.TimerUpdateTimer(nil);
      if not Form.TimerUpdate.Enabled then Exit;
      if GetTickCount64 >= Deadline then Fail('No review state reached');
      Sleep(5);
    until False;
  end;

begin
  Application.Initialize;
  Capture := GetEnvironmentVariable('IBIBLIA_LLM_UI_CAPTURE') = '1';
  LanguagesDir := ExpandFileName(ExtractFilePath(ParamStr(0)) + '..\languages');
  if Capture then SetDefaultLang('pt',LanguagesDir,'iBiblia',False);
  SelectFixture('review-usage');
  ResumeChatGPTUsage;
  Connection := Default(TAIResolvedConnection);
  Connection.Provider := ChatGPTProviderId;
  AssertTrue(TryBuiltinAIProvider(ChatGPTProviderId,Connection.Definition));
  Connection.Model := 'demo';
  Connection.ChatGPTVersion := ChatGPTSessionVersion;
  Manager := TReviewManager.Create(Connection,8);
  FirstStarted := TEvent.Create(nil,True,False,'');
  ReleaseFirst := TEvent.Create(nil,True,False,'');
  Manager.Started := FirstStarted;
  Manager.Release := ReleaseFirst;
  Form := TConfirmationReview.Create(nil);
  Items := TAIBatchWorkItemList.Create;
  try
    Data := Default(TVerseData);
    Data.OriginalText := 'word word';
    Data.TranslatedText := 'palavra palavra';
    Data.Associations := '<par a="0" b="0">';
    for I := 1 to 50 do
    begin
      Data.ReferenceID := '1,1,' + IntToStr(I);
      Data.ReferenceName := 'Test ' + IntToStr(I);
      Items.AddItem(TAIBatchWorkItem.Create(1,Data));
    end;
    AssertEquals(0,FilterAssociationItems(Items,abmComplete));
    Flow := CreateCompletionAssociationFlow(CreateAIFlowContext(nil));
    Options := Default(TAIProcessingPreviewOptions);
    Options.TokenizerVersion := 1;
    Options.AssociationMode := abmComplete;
    AssertTrue(Form.StartProcessing(Manager,Flow,Items,Options,nil));
    AssertTrue(Form.BtnPausePlan.Visible);
    Manager.StartBatch(Flow,Items);
    AssertTrue(FirstStarted.WaitFor(5000) = wrSignaled);
    Form.BtnPausePlan.Click;
    AssertFalse(Form.BtnPausePlan.Enabled);
    ReleaseFirst.SetEvent;
    WaitForReview;
    AssertTrue(Manager.IsPaused);
    AssertTrue(Manager.PauseKind = cfManual);
    AssertFalse(Form.CanRememberApply);
    AssertEquals(1,Manager.Calls);
    AssertTrue(Form.Batch.IsFieldAccepted(0,arfAssociations));
    Form.BtnResumePlan.Click;
    AssertTrue(Form.BtnPausePlan.Visible);
    WaitForReview;
    AssertTrue(Manager.IsPaused);
    AssertFalse(Form.CanRememberApply);
    AssertTrue(Form.BtnResumePlan.Visible and Form.BtnResumePlan.Enabled);
    AssertTrue(Form.BtnContinueAPI.Visible and Form.BtnManageUsage.Visible);
    AssertTrue(Pos('37',Form.LabelProgress.Caption) > 0);
    AssertTrue(Pos('13',Form.LabelProgress.Caption) > 0);
    AssertTrue(Form.BtnApply.Enabled);
    AssertEquals(38,Manager.Calls);
    Tree := nil;
    for I := 0 to Form.GroupBoxVerses.ControlCount - 1 do
      if Form.GroupBoxVerses.Controls[I] is TBibleTreeView then
        Tree := TBibleTreeView(Form.GroupBoxVerses.Controls[I]);
    AssertTrue(Assigned(Tree));
    AssertTrue(Tree.IsVerseChecked(0));
    AssertFalse(Tree.IsVerseChecked(37));
    Tree.SetVerseChecked(0,False);
    Form.Batch.SetCommentsDecision(1,acdUseAI);
    AssertFalse(Form.Batch.IsFieldAccepted(0,arfAssociations));
    if Capture then
    begin
      Form.Show;
      Form.Repaint;
      Application.ProcessMessages;
      AssertTrue(Pos('Uso do plano pausado',Form.LabelProgress.Caption) > 0);
      AssertEquals('Retomar com ChatGPT',Form.BtnResumePlan.Caption);
      Image := Form.GetFormImage;
      PNG := TPortableNetworkGraphic.Create;
      try
        PNG.Assign(Image);
        PNG.SaveToFile(IncludeTrailingPathDelimiter(GetTempDir(False)) + 'plan-paused.png');
      finally
        PNG.Free;
        Image.Free;
      end;
    end;
    AssertEquals(38,Manager.Calls);
    Form.BtnResumePlan.Click;
    WaitForReview;
    AssertTrue(Manager.IsStopped);
    AssertEquals(51,Manager.Calls);
    AssertEquals(50,Manager.CompletedJobs);
    AssertFalse(Tree.IsVerseChecked(0));
    AssertFalse(Form.Batch.IsFieldAccepted(0,arfAssociations));
    AssertTrue(Form.Batch.CommentsDecision[1] = acdUseAI);
    AssertTrue(Tree.IsVerseChecked(37));
    AssertTrue(Form.Batch.IsFieldAccepted(37,arfAssociations));
    AssertEquals('<par a="0" b="0"><par a="2" b="2">',Form.Batch.Pairs[37]);
    AssertTrue(Form.BtnApply.Enabled);
    AssertFalse(Form.BtnResumePlan.Visible);
    AssertTrue(Form.CanRememberApply);
    Form.Batch.SetError(1,'fixture-error');
    AssertFalse(Form.CanRememberApply);
    Form.Batch.SetError(1,'');
    Form.Batch.MarkOutdated(1,'fixture-changed');
    AssertFalse(Form.CanRememberApply);
  finally
    ReleaseFirst.SetEvent;
    Form.DetachManager(Manager);
    Form.Free;
    Manager.Free;
    ReleaseFirst.Free;
    FirstStarted.Free;
    Items.Free;
    ResumeChatGPTUsage;
    ClearChatGPTSession;
    if Capture then SetDefaultLang('en',LanguagesDir,'iBiblia',False);
  end;
end;

function TConfirmationReview.OpenGlobalSettings: TAIGlobalSettings;
begin
  if SettingsFile = '' then raise Exception.Create('Missing test settings file');
  Result := TAIGlobalSettings.Create(SettingsFile);
end;

function TConfirmationReview.ApplySelected(Proposed, Original: TAIProcessingBatch;
  SelectedIndexes: TAIBatchIndexList): Integer;
begin
  Result := Proposed.CountAcceptedVerses(Original,SelectedIndexes);
end;

procedure TAIPlanReviewTests.AnswerApplyDialog(Data: PtrInt);
var Dialog: TFrmConfirmAssociations; Directory: string;
  Image: TBitmap; PNG: TPortableNetworkGraphic;
begin
  if not (Screen.ActiveCustomForm is TFrmConfirmAssociations) then
  begin
    if Assigned(Screen.ActiveCustomForm) then Screen.ActiveCustomForm.ModalResult := mrCancel;
    Exit;
  end;
  Dialog := TFrmConfirmAssociations(Screen.ActiveCustomForm);
  Inc(FApplyDialogs);
  if Dialog.ChkSkip.Checked then FApplyDialogs := -100;
  Dialog.ChkSkip.Checked := True;
  Directory := GetEnvironmentVariable('IBIBLIA_BATCH_UI_CAPTURE');
  if (Directory <> '') and (Data = mrOK) then
  begin
    Dialog.Repaint;
    Image := Dialog.GetFormImage;
    PNG := TPortableNetworkGraphic.Create;
    try
      PNG.Assign(Image);
      PNG.SaveToFile(IncludeTrailingPathDelimiter(Directory) + 'aplicar.png');
    finally
      PNG.Free;
      Image.Free;
    end;
  end;
  if Data = mrOK then Dialog.BtnApply.Click else Dialog.BtnCancel.Click;
end;

procedure TAIPlanReviewTests.RunApplyReview(const SettingsFile: string;
  Redo, ExpectDialog: Boolean);
var
  Manager: TReviewManager; Form: TConfirmationReview; Flow: IAIVerseFlow;
  Data: TVerseData; I: Integer; Options: TAIProcessingPreviewOptions;
  Items: TAIBatchWorkItemList; Connection: TAIResolvedConnection;
  Deadline: QWord; Settings: TAIGlobalSettings;
begin
  Application.Initialize;
  SelectFixture('review-confirm');
  Connection := Default(TAIResolvedConnection);
  Connection.Provider := ChatGPTProviderId;
  AssertTrue(TryBuiltinAIProvider(ChatGPTProviderId,Connection.Definition));
  Connection.Model := 'demo';
  Connection.ChatGPTVersion := ChatGPTSessionVersion;
  Manager := TReviewManager.Create(Connection,1);
  Form := TConfirmationReview.Create(nil);
  Form.SettingsFile := SettingsFile;
  Items := TAIBatchWorkItemList.Create;
  try
    Data := Default(TVerseData);
    Data.OriginalText := 'word word';
    Data.TranslatedText := 'palavra palavra';
    Options := Default(TAIProcessingPreviewOptions);
    Options.TokenizerVersion := 1;
    if Redo then
    begin
      Data.Associations := '<par a="0" b="0">';
      Options.AssociationMode := abmRedo;
    end;
    for I := 1 to 2 do
    begin
      Data.ReferenceID := '1,1,' + IntToStr(I);
      Data.ReferenceName := 'Test ' + IntToStr(I);
      Items.AddItem(TAIBatchWorkItem.Create(1,Data));
    end;
    AssertEquals(0,FilterAssociationItems(Items,Options.AssociationMode));
    Flow := GetFlowConfigById('association').CreateFlowInstance(CreateAIFlowContext(nil));
    AssertTrue(Form.StartProcessing(Manager,Flow,Items,Options,@Form.ApplySelected));
    Manager.StartBatch(Flow,Items);
    Deadline := GetTickCount64 + 10000;
    repeat
      Form.TimerUpdateTimer(nil);
      if not Form.TimerUpdate.Enabled then Break;
      if GetTickCount64 >= Deadline then Fail('Review timed out');
      Sleep(5);
    until False;
    AssertTrue(Form.BtnApply.Enabled);
    AssertEquals(not Redo,Form.CanRememberApply);
    if Redo then Exit;
    FApplyDialogs := 0;
    if ExpectDialog then
    begin
      Application.QueueAsyncCall(@AnswerApplyDialog,mrCancel);
      Form.BtnApplyClick(nil);
      AssertEquals(1,FApplyDialogs);
      AssertEquals(mrNone,Form.ModalResult);
      AssertFalse(FileExists(SettingsFile));
      AssertEquals('',Form.Apply);
    end;
    Application.QueueAsyncCall(@AnswerApplyDialog,mrOK);
    Form.BtnApplyClick(nil);
    Application.RemoveAsyncCalls(Self);
    AssertEquals(Ord(ExpectDialog)*2,FApplyDialogs);
    AssertEquals(mrOK,Form.ModalResult);
    if ExpectDialog then AssertFalse(FileExists(SettingsFile));
    AssertTrue(Pos('2',Form.Apply)>0);
    AssertEquals('',Form.Apply);
    Settings := Form.OpenGlobalSettings;
    try
      AssertTrue(Settings.SkipSafeAssociationConfirmation);
    finally
      Settings.Free;
    end;
  finally
    Application.RemoveAsyncCalls(Self);
    Form.DetachManager(Manager);
    Form.Free;
    Manager.Free;
    Items.Free;
    ClearChatGPTSession;
  end;
end;

procedure TAIPlanReviewTests.ApplyOptOutRequiresSuccessfulApplyAndPreservesReview;
var Path, LanguagesDir: string;
begin
  Path := GetTempFileName(GetTempDir(False),'aic');
  DeleteFile(Path);
  LanguagesDir := ExpandFileName(ExtractFilePath(ParamStr(0)) + '..\languages');
  SetDefaultLang('pt',LanguagesDir,'iBiblia',False);
  try
    RunApplyReview(Path,False,True);
    RunApplyReview(Path,False,False);
  finally
    SetDefaultLang('en',LanguagesDir,'iBiblia',False);
    DeleteFile(Path);
  end;
end;

procedure TAIPlanReviewTests.RedoWithSavedPreferenceStillRequiresConfirmation;
var Path: string; Settings: TAIGlobalSettings;
begin
  Path := GetTempFileName(GetTempDir(False),'aic');
  try
    Settings := TAIGlobalSettings.Create(Path);
    try
      Settings.SkipSafeAssociationConfirmation := True;
      Settings.Save;
    finally
      Settings.Free;
    end;
    RunApplyReview(Path,True,False);
  finally
    DeleteFile(Path);
  end;
end;

initialization
  RegisterTest(TAIPlanReviewTests);
end.
