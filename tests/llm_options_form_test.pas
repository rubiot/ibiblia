unit llm_options_form_test;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, StdCtrls, ExtCtrls,
  ComCtrls, fpcunit, testregistry, Project, FormLlmOptions, ai_credential_store;

type
  TLLMOptionsFormTests = class(TTestCase)
  private
    FTempDir, FSettingsFile, FProjectFile: string;
    FStore: IAICredentialStore;
    FForm: TFrmLLMOptions;
    FHost: TForm;
    FSourcePanel, FDestinationPanel: TScrollBox;
    FStatusCombo: TComboBox;
    FProject: TProject;
    FOriginalTokenizer: Integer;
    FPreviewText: string;
    procedure ReadAndClosePrompt(Data: PtrInt);
    procedure ReadAndCloseRecommendations(Data: PtrInt);
    function InstructionsMemo(Tab: TTabSheet): TMemo;
    function PromptPreview(Tab: TTabSheet): string;
    function TempPath(const Name: string): string;
    function ReadFileText(const FileName: string): string;
    procedure CreateOptionsForm;
    procedure CreateTemporaryProject;
    procedure SeedGlobalSettings;
    procedure SelectProvider(Combo: TComboBox; const Provider: string);
    function FindFlowControl(Parent: TWinControl; const Name: string): TControl;
    procedure CaptureIfRequested(const Name: string);
    function CountSecretEdits(Parent: TWinControl; const Secret: string): Integer;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure ExplicitProviderKeepsManualModelAndSeparateDraftKeys;
    procedure ChatGPTUsesSessionModelsAndKeepsTheAPIKey;
    procedure ChatGPTProjectAndFlowNeverStoreTheSession;
    procedure ChatGPTRankingUsesOnlyCurrentAccountModels;
    procedure ChatGPTRankingRequiresTheOriginalRegistration;
    procedure ChatGPTRankedModelStaysInTheSelectedScope;
    {$IFDEF MSWINDOWS}
    procedure ChatGPTRestoresAndSwitchesProtectedAccounts;
    procedure ChatGPTProjectOpensWithoutAnAccountInAnotherProfile;
    {$ENDIF}
    procedure FlowTestResolvesUnsavedOverridesAndInheritedFields;
    procedure InheritedFlowProviderUsesProjectEndpointWithAnotherModel;
    procedure MissingCustomProviderCanBeReselected;
    procedure EveryChangeOfEndpointClearsThePreviousCredential;
    procedure NoProjectShowsOnlyEditableMachineDefaults;
    procedure MissingOverridesStillAllowsManualSelection;
    procedure BenchmarkUsesUnsavedMachineDefaults;
    procedure BenchmarkFollowsActiveTabAndScopedCredentials;
    procedure BenchmarkRejectsReusingScopedKeyForAnotherProvider;
    procedure RecommendationsFollowProviderAndActiveScope;
    procedure RecommendationsRecheckCatalogAndCredentials;
    procedure RankingUsesCatalogWithoutAnInitialModelAndAddsManualIds;
    procedure RankingReusesTheValidatedConnectionUntilOptionsClose;
    procedure RankedModelChangesOnlyTheCurrentDraft;
    procedure RankedEffortForTheSameModelRequiresOK;
    procedure RankedEffortStaysInTheSelectedProjectAndFlow;
    procedure RankedModelCannotReactivateAnOldFlowKey;
    procedure CancelDiscardsGlobalDraftWithoutCreatingFile;
    procedure RestoreAssociationConfirmationsRequiresOK;
    procedure OKSavesGlobalDraftWithoutAnOpenProject;
    procedure OpeningAndCancellingDoesNotChangeProjectMetadata;
    procedure OneProjectOverrideDoesNotCopyInheritedValues;
    procedure AssociationWordIndicesRoundTripAndReset;
    procedure UntouchedInstructionsStayEmptyOnPreviewAndSave;
    procedure SavedTemplatesAreIgnoredWithoutDiscardingEdits;
    procedure DetachingProjectClearsHiddenCredentialEdits;
    procedure MachineDefaultLabelsFollowSelectedLanguage;
    procedure ProjectInheritanceLabelsFollowSelectedLanguage;
    procedure ConnectionErrorsFollowSelectedLanguage;
  end;

implementation

uses
  LResources, LCLTranslator, BibleScope, project_database_bootstrap, sqlite3conn, sqldb,
  ai_global_settings, ai_settings_types, ai_effective_settings, ai_association_flow,
  ai_translation_flow, ai_flows, ai_flow_config, llmclient, verse_render_buffer,
  ai_providers, form_ai_provider, DateUtils, ai_chatgpt_session, ai_chatgpt_login,
  ai_chatgpt_accounts, FormAssociationRanking, FormAssociationRecommendations, ONTTokenizer,
  ai_model_overrides;

type
  TRankingOptionsAccess = class(TFrmLLMOptions);
  TCountingCredentialStore = class(TMemoryAICredentialStore)
    Reads: Integer;
    function TryRead(const Reference: string; out Secret: string): Boolean; override;
  end;

const
  SyntheticGlobalKey = 'synthetic-ui-global-key';
  SyntheticScopedKey = 'synthetic-ui-scoped-key';

function TCountingCredentialStore.TryRead(const Reference: string; out Secret: string): Boolean;
begin
  Inc(Reads);
  Result := inherited TryRead(Reference, Secret);
end;

function TLLMOptionsFormTests.TempPath(const Name: string): string;
begin
  Result := IncludeTrailingPathDelimiter(FTempDir) + Name;
end;

function TLLMOptionsFormTests.ReadFileText(const FileName: string): string;
var Lines: TStringList;
begin
  Lines := TStringList.Create;
  try
    Lines.LoadFromFile(FileName);
    Result := Lines.Text;
  finally
    Lines.Free;
  end;
end;

procedure TLLMOptionsFormTests.CreateOptionsForm;
var
  TextStream: TFileStream;
  BinaryStream: TMemoryStream;
  Reader: TReader;
  ResourceFile: string;
begin
  FreeAndNil(FForm);
  ResourceFile := ExpandFileName(ExtractFilePath(ParamStr(0)) + '..' +
    PathDelim + 'formllmoptions.lfm');
  if not FileExists(ResourceFile) then
    ResourceFile := ExpandFileName('formllmoptions.lfm');
  AssertTrue('The real LLM options form resource must be available',
    FileExists(ResourceFile));
  RegisterClasses([TLabel, TLabeledEdit, TComboBox, TGroupBox, TCheckBox,
    TScrollBox, TPageControl, TTabSheet, TButton, TFrmLLMOptions]);
  FForm := TFrmLLMOptions.CreateNew(nil);
  TextStream := TFileStream.Create(ResourceFile, fmOpenRead or fmShareDenyNone);
  BinaryStream := TMemoryStream.Create;
  try
    ObjectTextToBinary(TextStream, BinaryStream);
    BinaryStream.Position := 0;
    Reader := TReader.Create(BinaryStream, 4096);
    try
      Reader.ReadRootComponent(FForm);
    finally
      Reader.Free;
    end;
  finally
    BinaryStream.Free;
    TextStream.Free;
  end;
  // CreateNew has completed AfterConstruction before the resource is loaded.
  FForm.FormCreate(FForm);
  FForm.SetProject(nil, FSettingsFile, FStore);
end;

procedure TLLMOptionsFormTests.CreateTemporaryProject;
var Connection: TSQLite3Connection; Transaction: TSQLTransaction;
begin
  FProjectFile := TempPath('project.bib');
  TProjectDatabaseBootstrap.CreateProjectDatabaseFixture(FProjectFile, etNT, 1);
  Connection := TSQLite3Connection.Create(nil);
  try
    Transaction := TSQLTransaction.Create(Connection);
    Connection.Transaction := Transaction;
    Connection.DatabaseName := FProjectFile;
    Connection.Open;
    Connection.ExecuteDirect('update pares set pare_texto_origem = ''Source'', ' +
      'pare_texto_destino = ''Destination''');
    Transaction.Commit;
  finally
    Connection.Free;
  end;
  FHost := TForm.CreateNew(nil);
  FSourcePanel := TScrollBox.Create(FHost);
  FSourcePanel.Parent := FHost;
  FSourcePanel.SetBounds(0, 0, 800, 140);
  FDestinationPanel := TScrollBox.Create(FHost);
  FDestinationPanel.Parent := FHost;
  FDestinationPanel.SetBounds(0, 145, 800, 140);
  FStatusCombo := TComboBox.Create(FHost);
  FStatusCombo.Parent := FHost;
  FProject := TProject.Create([FSourcePanel, FDestinationPanel], nil,
    FStatusCombo, nil);
  FProject.Escopo := etNT;
  FProject.OpenProject(FProjectFile);
end;

procedure TLLMOptionsFormTests.SeedGlobalSettings;
var Settings: TAIGlobalSettings;
begin
  Settings := TAIGlobalSettings.Create(FSettingsFile, FStore);
  try
    Settings.SetValue(aisModel, 'gpt-4o-mini');
    Settings.SetValue(aisMaxParallel, '4');
    Settings.SetValue(aisMaxRetries, '5');
    Settings.SetValue(aisRetryDelay, '1250');
    Settings.SetValue(aisAutoSaveInterval, '12');
    Settings.StageCredential('OpenAI', SyntheticGlobalKey);
    Settings.Save;
  finally
    Settings.Free;
  end;
end;

procedure TLLMOptionsFormTests.CaptureIfRequested(const Name: string);
var Bitmap: TBitmap; Picture: TPortableNetworkGraphic; PreviousShow: TNotifyEvent;
begin
  if GetEnvironmentVariable('IBIBLIA_LLM_UI_CAPTURE') = '' then Exit;
  // Capturing a fixture must not start automatic model discovery.
  PreviousShow := FForm.OnShow;
  FForm.OnShow := nil;
  try
    FForm.Show;
  finally
    FForm.OnShow := PreviousShow;
  end;
  FForm.Repaint;
  Application.ProcessMessages;
  Bitmap := FForm.GetFormImage;
  Picture := TPortableNetworkGraphic.Create;
  try
    Picture.Assign(Bitmap);
    Picture.SaveToFile(IncludeTrailingPathDelimiter(GetTempDir(False)) +
      'ibiblia-llm-' + Name + '.png');
  finally
    Picture.Free;
    Bitmap.Free;
    FForm.Hide;
  end;
end;

function TLLMOptionsFormTests.CountSecretEdits(Parent: TWinControl;
  const Secret: string): Integer;
var I: Integer; Child: TControl;
begin
  Result := 0;
  for I := 0 to Parent.ControlCount - 1 do
  begin
    Child := Parent.Controls[I];
    if (Child is TLabeledEdit) and (TLabeledEdit(Child).Text = Secret) then
      Inc(Result);
    if Child is TWinControl then
      Inc(Result, CountSecretEdits(TWinControl(Child), Secret));
  end;
end;

procedure TLLMOptionsFormTests.SetUp;
begin
  inherited SetUp;
  FOriginalTokenizer := TTokenizerFactory.PreferredVersion;
  Forms.Application.Initialize;
  FTempDir := IncludeTrailingPathDelimiter(GetTempDir(False)) +
    Format('ibiblia_llm_form_%x_%x', [PtrUInt(Self), GetTickCount64]);
  ForceDirectories(FTempDir);
  FSettingsFile := TempPath('llm.ini');
  FStore := TMemoryAICredentialStore.Create(True);
  CreateOptionsForm;
end;

procedure TLLMOptionsFormTests.TearDown;
var Search: TSearchRec;
begin
  FreeAndNil(FForm);
  if Assigned(FProject) then
  begin
    FProject.CloseProject(False);
    FreeAndNil(FProject);
  end;
  // Opening the temporary project changes the tokenizer for subsequently created verses.
  TTokenizerFactory.PreferredVersion := FOriginalTokenizer;
  FreeAndNil(FHost);
  FStore := nil;
  if FindFirst(TempPath('*'), faAnyFile, Search) = 0 then
  try
    repeat
      if (Search.Name <> '.') and (Search.Name <> '..') then
        DeleteFile(TempPath(Search.Name));
    until FindNext(Search) <> 0;
  finally
    FindClose(Search);
  end;
  RemoveDir(FTempDir);
  inherited TearDown;
end;

procedure TLLMOptionsFormTests.SelectProvider(Combo: TComboBox; const Provider: string);
begin
  Combo.ItemIndex := Combo.Items.IndexOf(Provider);
  AssertTrue('Missing provider ' + Provider, Combo.ItemIndex >= 0);
  Combo.OnChange(Combo);
end;

function TLLMOptionsFormTests.FindFlowControl(Parent: TWinControl; const Name: string): TControl;
var I: Integer;
begin
  for I := 0 to Parent.ControlCount - 1 do
  begin
    Result := Parent.Controls[I];
    if Result.Name = Name then Exit;
    if Result is TWinControl then
    begin
      Result := FindFlowControl(TWinControl(Result), Name);
      if Assigned(Result) then Exit;
    end;
  end;
  Result := nil;
end;

procedure SetUpPlanCatalog(const Client: string = '');
var Slugs, Names: TStringList;
begin
  Slugs := TStringList.Create;
  Names := TStringList.Create;
  try
    Slugs.Add('subscription-first');
    Names.Add('First model');
    Slugs.Add('gpt-4o-mini');
    Names.Add('Shared model');
    ActivateChatGPTSession('synthetic-plan-token','synthetic@example.invalid',
      IncHour(LocalTimeToUniversal(Now)),Slugs,Names,Client);
  finally
    Names.Free;
    Slugs.Free;
  end;
end;

{$IFDEF MSWINDOWS}
procedure SeedPlanAccounts(const DirectoryName: string);
var Accounts: TChatGPTAccounts; Login: TChatGPTLogin; Slugs, Names: TStringList;
    Suffix: string; I: Integer;
begin
  Accounts := TChatGPTAccounts.Create(DirectoryName);
  Slugs := TStringList.Create;
  Names := TStringList.Create;
  try
    Login := Default(TChatGPTLogin);
    Login.AccountLabel := 'demo@example.invalid';
    Login.SubjectHash := 'same-subject';
    Login.GrantedScopes := 'openid offline_access chatgpt.tokens.use.direct';
    Login.ExpiresUTC := IncHour(LocalTimeToUniversal(Now));
    for I := 1 to 2 do
    begin
      Suffix := IntToStr(I);
      Login.ClientID := 'test-client-' + Suffix;
      Login.AccessToken := 'private-access-' + Suffix;
      Login.RefreshToken := 'private-refresh-' + Suffix;
      Slugs.Text := 'model-' + Suffix;
      Names.Text := 'Demo ' + Suffix;
      Accounts.SaveLogin(Login,Slugs,Names);
    end;
  finally
    Names.Free;
    Slugs.Free;
    Accounts.Free;
  end;
end;

procedure TLLMOptionsFormTests.ChatGPTRestoresAndSwitchesProtectedAccounts;
var D: TAIProviderDefinition; Before: Int64; Deadline: QWord; Saved: string;
begin
  SeedGlobalSettings;
  SeedPlanAccounts(FTempDir);
  SetChatGPTTestDirectory(FTempDir);
  try
    FForm.SetProject(nil,FSettingsFile,FStore);
    AssertTrue(TryBuiltinAIProvider(ChatGPTProviderId,D));
    SelectProvider(FForm.cbGlobalProvider,D.DisplayName);
    AssertTrue(FForm.cbPlanAccount.Visible);
    AssertEquals(2,FForm.cbPlanAccount.Items.Count);
    AssertEquals(1,FForm.cbPlanAccount.ItemIndex);
    AssertTrue(FForm.cbPlanAccount.Items[0] <> FForm.cbPlanAccount.Items[1]);
    AssertEquals('test-client-2',ChatGPTAccountID);
    AssertEquals('private-access-2',ChatGPTAccessTokenFor('model-2'));
    AssertEquals(1,FForm.cbGlobalModel.Items.Count);
    FForm.cbGlobalModel.ItemIndex := 0;
    FForm.cbGlobalModel.OnChange(FForm.cbGlobalModel);
    AssertEquals('model-2',FForm.DraftConnection.Model);
    Before := ChatGPTSessionVersion;
    FForm.cbPlanAccount.ItemIndex := 0;
    FForm.cbPlanAccount.OnSelect(FForm.cbPlanAccount);
    AssertFalse(FForm.btnOK.Enabled);
    AssertFalse(FForm.btnEvaluate.Enabled);
    Deadline := GetTickCount64 + 5000;
    while (not FForm.btnOK.Enabled) and (GetTickCount64 < Deadline) do
    begin
      Application.ProcessMessages;
      Sleep(10);
    end;
    AssertTrue('A stored account can be selected without the browser', FForm.btnOK.Enabled);
    AssertTrue(FForm.btnEvaluate.Enabled);
    AssertEquals(0,FForm.cbPlanAccount.ItemIndex);
    AssertEquals('test-client-1',ChatGPTAccountID);
    AssertFalse(ChatGPTModelAvailable('model-2'));
    AssertEquals('',FForm.cbGlobalModel.Text);
    AssertEquals(1,FForm.cbGlobalModel.Items.Count);
    AssertTrue(Pos('Demo 1',FForm.cbGlobalModel.Items[0]) > 0);
    try
      ChatGPTAccessTokenFor('model-1',Before);
      Fail('The earlier session must not read the new account.');
    except on E: EAICredentialError do AssertTrue(E.Message <> '') end;
    FForm.cbGlobalModel.ItemIndex := 0;
    FForm.cbGlobalModel.OnChange(FForm.cbGlobalModel);
    AssertEquals('model-1',FForm.DraftConnection.Model);
    AssertEquals('',FForm.DraftConnection.ApiKey);
    CaptureIfRequested('plan-accounts');
    FForm.btnOKClick(nil);
    Saved := ReadFileText(FSettingsFile);
    AssertEquals(0,Pos('private-',Saved));
    AssertEquals(0,Pos('test-client-',Saved));
    AssertEquals(0,Pos('demo@example.invalid',Saved));
    SetChatGPTTestDirectory(FTempDir);
    CreateOptionsForm;
    AssertEquals('test-client-1',ChatGPTAccountID);
    AssertEquals('model-1',FForm.DraftConnection.Model);
    SetChatGPTTestDirectory(TempPath('another-user'));
    CreateOptionsForm;
    AssertEquals('',ChatGPTAccount);
    AssertFalse(FForm.cbPlanAccount.Visible);
    AssertFalse(FForm.btnPlanTest.Enabled);
    AssertEquals(0,FForm.cbGlobalModel.Items.Count);
    SelectProvider(FForm.cbGlobalProvider,'OpenAI');
    AssertEquals(SyntheticGlobalKey,FForm.leGlobalKey.Text);
  finally
    SetChatGPTTestDirectory('');
  end;
end;

procedure TLLMOptionsFormTests.ChatGPTProjectOpensWithoutAnAccountInAnotherProfile;
var D: TAIProviderDefinition; DB: TFileStream; Raw: RawByteString;
begin
  SeedGlobalSettings;
  SeedPlanAccounts(FTempDir);
  SetChatGPTTestDirectory(FTempDir);
  try
    CreateTemporaryProject;
    FForm.SetProject(FProject,FSettingsFile,FStore);
    AssertTrue(TryBuiltinAIProvider(ChatGPTProviderId,D));
    FForm.chkInheritModel.Checked := False;
    SelectProvider(FForm.cbProjectProvider,D.DisplayName);
    FForm.cbModel.ItemIndex := 0;
    FForm.cbModel.OnChange(FForm.cbModel);
    AssertEquals('model-2',FForm.DraftConnection.Model);
    FForm.btnOKClick(nil);
    AssertEquals(mrOK,FForm.ModalResult);
    FreeAndNil(FForm);
    AssertTrue(FProject.SaveProject);
    AssertTrue(FProject.CloseProject(False));
    DB := TFileStream.Create(FProjectFile,fmOpenRead or fmShareDenyNone);
    try
      Raw := '';
      SetLength(Raw,DB.Size);
      DB.ReadBuffer(Raw[1],Length(Raw));
    finally
      DB.Free;
    end;
    AssertTrue(Pos('model-2',Raw) > 0);
    AssertEquals(0,Pos('private-access-',Raw));
    AssertEquals(0,Pos('private-refresh-',Raw));
    AssertEquals(0,Pos('test-client-',Raw));
    AssertEquals(0,Pos('same-subject',Raw));
    AssertEquals(0,Pos('demo@example.invalid',Raw));
    AssertEquals(0,Pos('Demo 2',Raw));
    SetChatGPTTestDirectory(TempPath('another-user'));
    FProject.OpenProject(FProjectFile);
    CreateOptionsForm;
    FForm.SetProject(FProject,FSettingsFile,FStore);
    AssertEquals(ChatGPTProviderId,FForm.DraftConnection(False).Provider);
    AssertEquals('model-2',FForm.DraftConnection(False).Model);
    AssertFalse(FForm.cbPlanAccount.Visible);
    AssertEquals(0,FForm.cbModel.Items.Count);
    try
      FForm.DraftConnection;
      Fail('A project must not authorize a new Windows user.');
    except on E: EAICredentialError do AssertTrue(E.Message <> '') end;
  finally
    SetChatGPTTestDirectory('');
  end;
end;
{$ENDIF}

procedure TLLMOptionsFormTests.ChatGPTUsesSessionModelsAndKeepsTheAPIKey;
var D: TAIProviderDefinition; C: TAIResolvedConnection; Saved: TAIGlobalSettings;
begin
  ClearChatGPTSession;
  try
    SeedGlobalSettings;
    FForm.SetProject(nil,FSettingsFile,FStore);
    AssertTrue(TryBuiltinAIProvider(ChatGPTProviderId,D));
    SelectProvider(FForm.cbGlobalProvider,D.DisplayName);
    AssertFalse(FForm.leGlobalKey.Visible);
    AssertFalse(FForm.btnEvaluate.Visible);
    AssertTrue(FForm.btnHistory.Visible and FForm.btnHistory.Enabled);
    AssertTrue(FForm.btnGlobalRecommendations.Visible and FForm.btnGlobalRecommendations.Enabled);
    AssertTrue(FForm.btnHistory.Left + FForm.btnHistory.Width < FForm.btnPlanUsage.Left);
    AssertFalse(FForm.btnPlanTest.Enabled);
    AssertTrue(FForm.btnPlanLogin.Visible);
    AssertEquals(0,FForm.cbGlobalModel.Items.Count);
    AssertEquals('',FForm.cbGlobalModel.Text);
    AssertFalse(FForm.cbGlobalModel.Enabled);
    CaptureIfRequested('plan-login');
    try
      FForm.DraftConnection;
      Fail('A matching API model and key cannot substitute for a signed-out plan');
    except on E: EAICredentialError do AssertTrue(E.Message <> '') end;
    SetUpPlanCatalog;
    SelectProvider(FForm.cbGlobalProvider,D.DisplayName);
    AssertTrue(FForm.btnPlanTest.Enabled);
    AssertEquals(2,FForm.cbGlobalModel.Items.Count);
    AssertTrue(Pos('First model',FForm.cbGlobalModel.Items[0]) > 0);
    FForm.cbGlobalModel.ItemIndex := 0;
    FForm.cbGlobalModel.OnChange(FForm.cbGlobalModel);
    C := FForm.DraftConnection;
    AssertEquals('subscription-first',C.Model);
    AssertEquals(ChatGPTProviderId,C.Provider);
    AssertEquals('',C.ApiKey);
    AssertTrue(C.UseResponses);
    CaptureIfRequested('plan-connected');
    FForm.btnOKClick(nil);
    Saved := TAIGlobalSettings.Create(FSettingsFile,FStore);
    try
      AssertEquals(ChatGPTProviderId,Saved.ReadValue(aisProvider));
      AssertEquals('subscription-first',Saved.ReadValue(aisModel));
      AssertEquals(SyntheticGlobalKey,Saved.ResolveCredential('OpenAI'));
      AssertFalse(Saved.HasCredential(ChatGPTProviderId));
      AssertEquals(0,Pos('synthetic-plan-token',ReadFileText(FSettingsFile)));
      AssertEquals(0,Pos('synthetic@example.invalid',ReadFileText(FSettingsFile)));
    finally
      Saved.Free;
    end;
    FForm.btnPlanLogin.Click;
    AssertEquals('',ChatGPTAccount);
    AssertEquals(0,FForm.cbGlobalModel.Items.Count);
    SelectProvider(FForm.cbGlobalProvider,'OpenAI');
    AssertTrue(FForm.leGlobalKey.Visible);
    AssertEquals('gpt-4o-mini',FForm.cbGlobalModel.Text);
    AssertEquals(SyntheticGlobalKey,FForm.leGlobalKey.Text);
  finally
    ClearChatGPTSession;
  end;
end;

procedure TLLMOptionsFormTests.ChatGPTRankingUsesOnlyCurrentAccountModels;
var
  D: TAIProviderDefinition;
  C: TAIResolvedConnection;
  Models: TStringList;
  Options: TRankingOptionsAccess;
  Store: TCountingCredentialStore;
  Reads: Integer;
begin
  Options := TRankingOptionsAccess(FForm);
  Store := TCountingCredentialStore.Create(True);
  FStore := Store;
  Models := TStringList.Create;
  SetUpPlanCatalog;
  try
    SeedGlobalSettings;
    FForm.SetProject(nil,FSettingsFile,FStore);
    AssertTrue(TryBuiltinAIProvider(ChatGPTProviderId,D));
    SelectProvider(FForm.cbGlobalProvider,D.DisplayName);
    AssertTrue(FForm.btnEvaluate.Visible);
    AssertTrue(FForm.btnEvaluate.Enabled);
    AssertTrue(FForm.btnPlanTest.Left + FForm.btnPlanTest.Width < FForm.btnEvaluate.Left);
    AssertTrue(FForm.lblCatalog.Left + FForm.lblCatalog.Width < FForm.btnPlanUsage.Left);
    AssertTrue(FForm.btnPlanUsage.Top + FForm.btnPlanUsage.Height < FForm.btnOK.Top);
    FForm.cbGlobalModel.Text := 'manual-api-id';
    Reads := Store.Reads;
    C := Options.RankingConnection(Models);
    AssertEquals(Reads,Store.Reads);
    AssertEquals(ChatGPTProviderId,C.Provider);
    AssertEquals(ChatGPTSessionVersion,C.ChatGPTVersion);
    AssertEquals('',C.ApiKey);
    AssertTrue(C.UseResponses);
    AssertFalse(C.UseNativeJSON);
    AssertEquals('',C.Model);
    AssertEquals(2,Models.Count);
    AssertEquals('subscription-first',Models[0]);
    AssertEquals('gpt-4o-mini',Models[1]);
    try
      Options.ApplyRankedModel(C,'manual-api-id');
      Fail('A manually typed API model is not a ChatGPT choice');
    except on E: EAICredentialError do AssertTrue(E.Message <> '') end;
    Options.ApplyRankedModel(C,'gpt-4o-mini');
    AssertEquals(1,FForm.cbGlobalModel.ItemIndex);
    C := Options.RankingConnection(Models);
    AssertEquals('gpt-4o-mini',C.Model);
    AssertEquals(ChatGPTProviderId,C.Provider);
    AssertEquals('',C.ApiKey);
    SelectProvider(FForm.cbGlobalProvider,'OpenAI');
    AssertEquals(SyntheticGlobalKey,FForm.DraftConnection.ApiKey);
    AssertEquals('gpt-4o-mini',FForm.DraftConnection.Model);
    AssertTrue(FForm.lblCatalog.Left + FForm.lblCatalog.Width < FForm.btnHistory.Left);
    AssertEquals(FForm.lblConnection.Left + FForm.lblConnection.Width,
      FForm.btnHistory.Left + FForm.btnHistory.Width);
  finally
    ClearChatGPTSession;
    Models.Free;
  end;
end;

procedure TLLMOptionsFormTests.ChatGPTRankingRequiresTheOriginalRegistration;
var
  D: TAIProviderDefinition;
  C: TAIResolvedConnection;
  Models: TStringList;
  Options: TRankingOptionsAccess;
begin
  Options := TRankingOptionsAccess(FForm);
  Models := TStringList.Create;
  SetUpPlanCatalog('registration-one');
  try
    AssertTrue(TryBuiltinAIProvider(ChatGPTProviderId,D));
    SelectProvider(FForm.cbGlobalProvider,D.DisplayName);
    C := Options.RankingConnection(Models);
    SetUpPlanCatalog('registration-two');
    try
      Options.RecommendationConnection(FForm.btnGlobalRecommendations, C, 'subscription-first', Models);
      Fail('A recommendation must stay with its original account');
    except on E: EAICredentialError do AssertTrue(E.Message <> '') end;
    try
      Options.RankingConnection(Models);
      Fail('A stale account catalog must not start a comparison');
    except on E: EAICredentialError do AssertTrue(E.Message <> '') end;
    try
      Options.ApplyRankedModel(C,'subscription-first','registration-one');
      Fail('Even a shared model requires the original registration');
    except on E: EAICredentialError do AssertTrue(E.Message <> '') end;
    AssertEquals('',FForm.cbGlobalModel.Text);
    SetUpPlanCatalog('registration-one');
    Options.ApplyRankedModel(C,'subscription-first','registration-one');
    AssertEquals('subscription-first',FForm.DraftConnection.Model);
    AssertEquals(ChatGPTSessionVersion,FForm.DraftConnection.ChatGPTVersion);
    AssertFalse(FileExists(FSettingsFile));
  finally
    ClearChatGPTSession;
    Models.Free;
  end;
end;

procedure TLLMOptionsFormTests.ChatGPTRankedModelStaysInTheSelectedScope;
var
  D: TAIProviderDefinition;
  C: TAIResolvedConnection;
  Models: TStringList;
  Options: TRankingOptionsAccess;
begin
  Options := TRankingOptionsAccess(FForm);
  Models := TStringList.Create;
  SetUpPlanCatalog;
  try
    SeedGlobalSettings;
    CreateTemporaryProject;
    FForm.SetProject(FProject,FSettingsFile,FStore);
    AssertTrue(TryBuiltinAIProvider(ChatGPTProviderId,D));
    FForm.chkInheritModel.Checked := False;
    SelectProvider(FForm.cbProjectProvider,D.DisplayName);
    C := Options.RankingConnection(Models);
    Options.ApplyRankedModel(C,'subscription-first');
    AssertEquals('subscription-first',FForm.DraftConnection.Model);
    AssertEquals('gpt-4o-mini',FForm.cbGlobalModel.Text);
    FForm.pcFlows.ActivePage := FForm.tsAssociation;
    FForm.pcFlows.OnChange(FForm.pcFlows);
    C := Options.RankingConnection(Models);
    AssertEquals('subscription-first',C.Model);
    Options.ApplyRankedModel(C,'gpt-4o-mini');
    C := FForm.DraftConnection;
    AssertEquals('gpt-4o-mini',C.Model);
    AssertEquals(ChatGPTProviderId,C.Provider);
    AssertEquals(Ord(asoFlow),Ord(C.ProviderSource));
    AssertEquals('',C.ApiKey);
    FForm.pcFlows.ActivePage := FForm.tsProject;
    FForm.pcFlows.OnChange(FForm.pcFlows);
    AssertEquals('subscription-first',FForm.DraftConnection.Model);
    FForm.pcFlows.ActivePage := FForm.tsGlobal;
    FForm.pcFlows.OnChange(FForm.pcFlows);
    AssertEquals('OpenAI',FForm.DraftConnection.Provider);
    AssertEquals(SyntheticGlobalKey,FForm.DraftConnection.ApiKey);
    AssertFalse(FProject.Modificado);
  finally
    ClearChatGPTSession;
    Models.Free;
  end;
end;

procedure TLLMOptionsFormTests.ChatGPTProjectAndFlowNeverStoreTheSession;
var D: TAIProviderDefinition; C: TAIResolvedConnection; Flow: IAIVerseFlow;
  OverrideBox: TCheckBox; Provider, Model: TComboBox; Key: TLabeledEdit;
begin
  SetUpPlanCatalog;
  try
    SeedGlobalSettings;
    CreateTemporaryProject;
    FForm.SetProject(FProject,FSettingsFile,FStore);
    AssertTrue(TryBuiltinAIProvider(ChatGPTProviderId,D));
    FForm.chkInheritModel.Checked := False;
    SelectProvider(FForm.cbProjectProvider,D.DisplayName);
    AssertFalse(FForm.leApiKey.Visible);
    FForm.cbModel.ItemIndex := 0;
    FForm.cbModel.OnChange(FForm.cbModel);
    AssertEquals('subscription-first', FForm.DraftConnection.Model);
    FForm.pcFlows.ActivePage := FForm.tsTranslation;
    OverrideBox := FindFlowControl(FForm.tsTranslation,'UseFlowConnection') as TCheckBox;
    Provider := FindFlowControl(FForm.tsTranslation,'FlowProvider') as TComboBox;
    Model := FindFlowControl(FForm.tsTranslation,'FlowModel') as TComboBox;
    Key := FindFlowControl(FForm.tsTranslation,'FlowKey') as TLabeledEdit;
    OverrideBox.Checked := True;
    SelectProvider(Provider,D.DisplayName);
    AssertFalse(Key.Visible);
    AssertFalse(FForm.btnEvaluate.Visible);
    Model.ItemIndex := 1;
    Model.OnChange(Model);
    C := FForm.DraftConnection;
    AssertEquals('',C.ApiKey);
    AssertEquals('gpt-4o-mini',C.Model);
    FForm.btnOKClick(nil);
    AssertEquals('subscription-first',FProject.GetInfo(AISettingConfigKey(aisModel)));
    AssertEquals(ChatGPTProviderId,FProject.GetInfo(AI_TRANSLATION_CONFIG_KEY_PROVIDER));
    AssertEquals('gpt-4o-mini',FProject.GetInfo(AI_TRANSLATION_CONFIG_KEY_MODEL));
    AssertFalse(FProject.HasAIKey(acsTranslation));
    Flow := GetFlowConfigById('translation').CreateFlowInstance(CreateAIFlowContext(FProject.AIConfig));
    C := ResolveAIConnection(FProject.AIConfig,nil,Flow,acsTranslation);
    AssertEquals(ChatGPTProviderId,C.Provider);
    AssertEquals('',C.ApiKey);
  finally
    ClearChatGPTSession;
  end;
end;

procedure TLLMOptionsFormTests.ExplicitProviderKeepsManualModelAndSeparateDraftKeys;
var C: TAIResolvedConnection;
begin
  FForm.cbGlobalModel.Text := 'shared-model-id';
  FForm.leGlobalKey.Text := SyntheticGlobalKey;
  SelectProvider(FForm.cbGlobalProvider, 'DeepSeek');
  AssertEquals('', FForm.leGlobalKey.Text);
  AssertEquals('shared-model-id', FForm.cbGlobalModel.Text);
  FForm.leGlobalKey.Text := SyntheticScopedKey;
  C := FForm.DraftConnection;
  AssertEquals('DeepSeek', C.Provider);
  AssertEquals('shared-model-id', C.Model);
  AssertEquals(SyntheticScopedKey, C.ApiKey);
  SelectProvider(FForm.cbGlobalProvider, 'OpenAI');
  AssertEquals(SyntheticGlobalKey, FForm.leGlobalKey.Text);
  AssertFalse(FileExists(FSettingsFile));
end;

procedure TLLMOptionsFormTests.FlowTestResolvesUnsavedOverridesAndInheritedFields;
var C: TAIResolvedConnection; OverrideBox: TCheckBox; Provider, Model: TComboBox; Key: TLabeledEdit;
begin
  SeedGlobalSettings;
  CreateTemporaryProject;
  FForm.SetProject(FProject, FSettingsFile, FStore);
  FForm.pcFlows.ActivePage := FForm.tsTranslation;
  OverrideBox := FindFlowControl(FForm.tsTranslation, 'UseFlowConnection') as TCheckBox;
  Provider := FindFlowControl(FForm.tsTranslation, 'FlowProvider') as TComboBox;
  Model := FindFlowControl(FForm.tsTranslation, 'FlowModel') as TComboBox;
  Key := FindFlowControl(FForm.tsTranslation, 'FlowKey') as TLabeledEdit;
  OverrideBox.Checked := True;
  SelectProvider(Provider, 'DeepSeek');
  Model.Text := 'shared-custom-id';
  Key.Text := SyntheticScopedKey;
  C := FForm.DraftConnection;
  AssertEquals('DeepSeek', C.Provider);
  AssertEquals('shared-custom-id', C.Model);
  AssertEquals(SyntheticScopedKey, C.ApiKey);
  AssertEquals(Ord(asoFlow), Ord(C.ModelSource));
  SelectProvider(Provider, 'OpenAI');
  try
    FForm.DraftConnection;
    Fail('Changing provider must not send the previous key');
  except on E: EAICredentialError do AssertTrue(E.Message <> '') end;
  FForm.pcFlows.ActivePage := FForm.tsAssociation;
  try
    FForm.ValidateCredentialBindings;
    Fail('Saving from another tab must check the active translation override');
  except on E: EAICredentialError do AssertTrue(E.Message <> '') end;
  FForm.pcFlows.ActivePage := FForm.tsTranslation;
  OverrideBox.Checked := False;
  C := FForm.DraftConnection;
  AssertEquals('OpenAI', C.Provider);
  AssertEquals('gpt-4o-mini', C.Model);
  AssertEquals(SyntheticGlobalKey, C.ApiKey);
  AssertEquals('', FProject.GetInfo('ai.flow.translation.model'));
  OverrideBox.Checked := True;
  Key.Text := '';
  Key.Text := SyntheticScopedKey;
  FForm.btnOKClick(FForm.btnOK);
  AssertEquals(Ord(mrOK), Ord(FForm.ModalResult));
  AssertEquals('OpenAI', FProject.GetInfo(AICredentialProviderKey(acsTranslation)));
end;

procedure TLLMOptionsFormTests.EveryChangeOfEndpointClearsThePreviousCredential;
var D: TAIProviderDefinition; Editor: TAIProviderForm;
begin
  D := Default(TAIProviderDefinition);
  D.BaseURL := 'http://127.0.0.1:8010/v1';
  Editor := TAIProviderForm.Create(nil);
  try
    Editor.LoadDefinition(D, 'key-A');
    Editor.Address.Text := 'http://127.0.0.1:8011/v1';
    AssertEquals('', Editor.ApiKey.Text);
    Editor.ApiKey.Text := 'key-B';
    Editor.Address.Text := 'http://127.0.0.1:8012/v1';
    AssertEquals('', Editor.ApiKey.Text);
  finally Editor.Free end;
end;

procedure TLLMOptionsFormTests.InheritedFlowProviderUsesProjectEndpointWithAnotherModel;
var Settings: TAIGlobalSettings; D: TAIProviderDefinition; C: TAIResolvedConnection;
begin
  Settings := TAIGlobalSettings.Create(FSettingsFile, FStore);
  try
    D := Default(TAIProviderDefinition);
    D.DisplayName := 'Local QA';
    D.BaseURL := 'http://127.0.0.1:9971/v1';
    D.Id := Settings.PutProvider(D);
    Settings.Save;
  finally Settings.Free end;
  CreateTemporaryProject;
  FProject.SetInfo(AISettingConfigKey(aisModel), 'review-model');
  FProject.SetInfo(AISettingConfigKey(aisProvider), D.Id);
  FProject.SetInfo('ai.flow.translation.model', 'different-unlisted-id');
  FProject.SetInfo('ai.flow.translation.provider', AI_INHERIT_PROJECT_PROVIDER);
  FForm.SetProject(FProject, FSettingsFile, FStore);
  AssertTrue(FForm.btnProjectRecommendations.Visible and FForm.btnProjectRecommendations.Enabled);
  FForm.pcFlows.ActivePage := FForm.tsTranslation;
  FForm.pcFlows.OnChange(FForm.pcFlows);
  C := FForm.DraftConnection;
  AssertEquals(D.Id, C.Provider);
  AssertEquals('different-unlisted-id', C.Model);
  AssertEquals(Ord(asoProject), Ord(C.ProviderSource));
  AssertEquals(Ord(asoFlow), Ord(C.ModelSource));
  AssertTrue(Pos('Local QA', FForm.lblConnection.Caption) > 0);
  FForm.btnOKClick(FForm.btnOK);
  AssertEquals(AI_INHERIT_PROJECT_PROVIDER, FProject.GetInfo('ai.flow.translation.provider'));
end;

procedure TLLMOptionsFormTests.MissingCustomProviderCanBeReselected;
var MissingId: string;
begin
  MissingId := 'custom-' + StringOfChar('0', 40);
  CreateTemporaryProject;
  FProject.SetInfo(AISettingConfigKey(aisProvider), MissingId);
  FProject.SetInfo(AISettingConfigKey(aisModel), 'manual-deployment');
  FForm.SetProject(FProject, FSettingsFile, FStore);
  AssertTrue(Pos(MissingId,FForm.cbProjectProvider.Text) > 0);
  AssertFalse(FForm.btnTest.Enabled);
  FForm.cbProjectProvider.ItemIndex := FForm.cbProjectProvider.Items.IndexOf('DeepSeek');
  FForm.cbProjectProvider.OnChange(FForm.cbProjectProvider);
  AssertEquals('manual-deployment', FForm.cbModel.Text);
  FForm.btnOKClick(FForm.btnOK);
  AssertEquals('DeepSeek', FProject.GetInfo(AISettingConfigKey(aisProvider)));
end;

procedure TLLMOptionsFormTests.NoProjectShowsOnlyEditableMachineDefaults;
begin
  AssertTrue(FForm.tsGlobal.TabVisible);
  AssertFalse(FForm.tsProject.TabVisible);
  AssertFalse(FForm.tsAssociation.TabVisible);
  AssertFalse(FForm.tsTranslation.TabVisible);
  AssertTrue(FForm.pcFlows.ActivePage = FForm.tsGlobal);
  AssertTrue(FForm.cbGlobalModel.Enabled);
  AssertTrue(FForm.leGlobalKey.Enabled);
  AssertEquals('*', string(FForm.leGlobalKey.PasswordChar));
  AssertEquals('2', FForm.leGlobalMaxParallel.Text);
  AssertEquals('3', FForm.leGlobalMaxRetries.Text);
  AssertEquals('1000', FForm.leGlobalRetryDelay.Text);
  AssertEquals('10', FForm.leGlobalAutoSave.Text);
  FForm.cbGlobalModel.Text := 'gpt-4o-mini';
  FForm.leGlobalKey.Text := SyntheticGlobalKey;
  CaptureIfRequested('global');
  AssertFalse(FileExists(FSettingsFile));
end;

procedure TLLMOptionsFormTests.MissingOverridesStillAllowsManualSelection;
var Connection: TAIResolvedConnection;
begin
  SetModelOverridesTestDirectory(FTempDir);
  try
    FForm.leGlobalKey.Text := SyntheticGlobalKey;
    AssertEquals(0, FForm.cbGlobalModel.Items.Count);
    AssertTrue(FForm.cbGlobalModel.Enabled);
    FForm.cbGlobalModel.Text := 'gpt-5.4-mini';
    Connection := FForm.DraftConnection;
    AssertEquals('gpt-5.4-mini', Connection.Model);
    AssertTrue(Connection.UseNativeJSON);
    AssertFalse(FileExists(FSettingsFile));
  finally
    SetModelOverridesTestDirectory('');
  end;
end;

procedure TLLMOptionsFormTests.BenchmarkUsesUnsavedMachineDefaults;
var Connection: TAIResolvedConnection;
begin
  AssertTrue(FForm.btnEvaluate.Visible);
  AssertFalse(FForm.btnEvaluate.Enabled);
  AssertTrue(FForm.btnHistory.Visible);
  AssertTrue(FForm.btnHistory.Enabled);
  AssertTrue(Assigned(FForm.btnHistory.OnClick));
  AssertTrue(Assigned(FForm.btnEvaluate.OnClick));
  AssertTrue(FForm.btnTest.Left + FForm.btnTest.Width < FForm.btnModels.Left);
  AssertTrue(FForm.btnModels.Left + FForm.btnModels.Width < FForm.btnPortal.Left);
  AssertTrue(FForm.btnPortal.Left + FForm.btnPortal.Width < FForm.btnEvaluate.Left);
  AssertTrue(FForm.btnEvaluate.Left + FForm.btnEvaluate.Width < FForm.btnOK.Left);
  AssertTrue(FForm.btnOK.Left + FForm.btnOK.Width < FForm.btnCancel.Left);
  FForm.cbGlobalModel.Text := 'gpt-6-luna';
  FForm.leGlobalKey.Text := SyntheticGlobalKey;
  AssertTrue(FForm.btnEvaluate.Enabled);
  Connection := FForm.DraftConnection(True);
  AssertEquals('OpenAI', Connection.Provider);
  AssertEquals('gpt-6-luna', Connection.Model);
  AssertEquals(SyntheticGlobalKey, Connection.ApiKey);
  AssertFalse(FileExists(FSettingsFile));
end;

procedure TLLMOptionsFormTests.BenchmarkFollowsActiveTabAndScopedCredentials;
var
  UseOverride: TCheckBox;
  Provider, Model: TComboBox;
  Key: TLabeledEdit;
  Connection: TAIResolvedConnection;
  procedure Activate(Tab: TTabSheet);
  begin
    FForm.pcFlows.ActivePage := Tab;
    FForm.pcFlows.OnChange(FForm.pcFlows);
  end;
begin
  CreateTemporaryProject;
  FForm.SetProject(FProject, FSettingsFile, FStore);
  Activate(FForm.tsGlobal);
  SelectProvider(FForm.cbGlobalProvider, 'DeepSeek');
  FForm.leGlobalKey.Text := 'synthetic-global-deepseek';
  SelectProvider(FForm.cbGlobalProvider, 'OpenAI');
  FForm.cbGlobalModel.Text := 'gpt-6-luna';
  FForm.leGlobalKey.Text := SyntheticGlobalKey;
  Activate(FForm.tsProject);
  FForm.chkInheritModel.Checked := False;
  FForm.cbModel.Text := 'gpt-6.1-terra';
  FForm.chkInheritKey.Checked := False;
  FForm.leApiKey.Text := 'synthetic-common';
  Activate(FForm.tsGlobal);
  AssertEquals('gpt-6-luna', FForm.DraftConnection(True).Model);
  AssertEquals(SyntheticGlobalKey, FForm.DraftConnection(True).ApiKey);
  Activate(FForm.tsProject);
  AssertEquals('gpt-6.1-terra', FForm.DraftConnection(True).Model);
  AssertEquals('synthetic-common', FForm.DraftConnection(True).ApiKey);
  Activate(FForm.tsTranslation);
  AssertFalse(FForm.btnEvaluate.Visible);
  AssertFalse(FForm.btnHistory.Visible);
  AssertFalse(FForm.btnEvaluate.Enabled);
  Activate(FForm.tsAssociation);
  AssertTrue(FForm.btnEvaluate.Visible);
  AssertTrue(FForm.btnEvaluate.Enabled);
  AssertEquals('gpt-6.1-terra', FForm.DraftConnection(True).Model);
  UseOverride := FindFlowControl(FForm.tsAssociation, 'UseFlowConnection') as TCheckBox;
  Provider := FindFlowControl(FForm.tsAssociation, 'FlowProvider') as TComboBox;
  Model := FindFlowControl(FForm.tsAssociation, 'FlowModel') as TComboBox;
  Key := FindFlowControl(FForm.tsAssociation, 'FlowKey') as TLabeledEdit;
  UseOverride.Checked := True;
  SelectProvider(Provider, 'DeepSeek');
  Model.Text := 'deepseek-chat';
  Connection := FForm.DraftConnection(True);
  AssertEquals('DeepSeek', Connection.Provider);
  AssertEquals('deepseek-chat', Connection.Model);
  AssertEquals('synthetic-global-deepseek', Connection.ApiKey);
  Key.Text := SyntheticScopedKey;
  Connection := FForm.DraftConnection(True);
  AssertEquals(SyntheticScopedKey, Connection.ApiKey);
  Activate(FForm.tsProject);
  AssertEquals('Common connection still ignores flow overrides',
    'synthetic-common', FForm.DraftConnection(True).ApiKey);
  Activate(FForm.tsAssociation);
  AssertEquals(SyntheticScopedKey, FForm.DraftConnection(True).ApiKey);
  UseOverride.Checked := False;
  AssertEquals('synthetic-common', FForm.DraftConnection(True).ApiKey);
  AssertFalse(FProject.Modificado);
  AssertFalse(FileExists(FSettingsFile));
end;

procedure TLLMOptionsFormTests.BenchmarkRejectsReusingScopedKeyForAnotherProvider;
var
  Provider, Model: TComboBox;
  Key: TLabeledEdit;
  procedure CheckRejected;
  begin
    AssertFalse(FForm.btnEvaluate.Enabled);
    AssertFalse(FForm.btnTest.Enabled);
    try
      FForm.DraftConnection(True);
      Fail('An association key must remain bound to its provider');
    except
      on E: EAICredentialError do
      begin
        AssertEquals(0, Pos(SyntheticScopedKey, E.Message));
        AssertEquals(0, Pos('synthetic-edited-key', E.Message));
      end;
    end;
  end;
begin
  CreateTemporaryProject;
  FProject.SetInfo(AI_ASSOCIATION_CONFIG_KEY_PROVIDER, 'OpenAI');
  FProject.SetInfo(AI_ASSOCIATION_CONFIG_KEY_MODEL, 'gpt-6-luna');
  FProject.SetAIKey(acsAssociation, SyntheticScopedKey, 'OpenAI');
  FForm.SetProject(FProject, FSettingsFile, FStore);
  FForm.pcFlows.ActivePage := FForm.tsAssociation;
  FForm.pcFlows.OnChange(FForm.pcFlows);
  AssertTrue('A scoped model can be tested without a common model',
    FForm.btnEvaluate.Enabled);
  AssertTrue(FForm.btnTest.Enabled);
  AssertEquals(SyntheticScopedKey, FForm.DraftConnection(True).ApiKey);
  Provider := FindFlowControl(FForm.tsAssociation, 'FlowProvider') as TComboBox;
  Model := FindFlowControl(FForm.tsAssociation, 'FlowModel') as TComboBox;
  Key := FindFlowControl(FForm.tsAssociation, 'FlowKey') as TLabeledEdit;
  SelectProvider(Provider, 'DeepSeek');
  Model.Text := 'deepseek-chat';
  CheckRejected;
  Key.Text := 'synthetic-edited-key';
  AssertTrue(FForm.btnEvaluate.Enabled);
  AssertEquals('synthetic-edited-key', FForm.DraftConnection(True).ApiKey);
  SelectProvider(Provider, 'OpenAI');
  Model.Text := 'gpt-6-luna';
  CheckRejected;
end;

procedure TLLMOptionsFormTests.ReadAndCloseRecommendations(Data: PtrInt);
var I: Integer; Dialog: TForm;
begin
  for I := 0 to Screen.FormCount - 1 do
  begin
    Dialog := Screen.Forms[I];
    if not (fsModal in Dialog.FormState) then Continue;
    try
      if (Dialog is TFrmAssociationRecommendations) and
         not TFrmAssociationRecommendations(Dialog).BtnUse.Enabled then
        FPreviewText := TFrmAssociationRecommendations(Dialog).LblProvider.Caption;
    finally
      Dialog.ModalResult := mrCancel;
    end;
    Exit;
  end;
end;

procedure TLLMOptionsFormTests.RecommendationsFollowProviderAndActiveScope;
var
  Settings: TAIGlobalSettings;
  UseOverride: TCheckBox;
  FlowButton: TButton;
  FlowModel: TComboBox;

  procedure CheckPreview(Button: TButton; Combo: TComboBox);
  begin
    AssertTrue(Button.Name + ' must follow the selected provider', Button.Visible and Button.Enabled);
    AssertTrue(Button.Name + ' must open the chooser', Assigned(Button.OnClick));
    AssertTrue(Button.Name + ' must not overlap its model', Combo.Left + Combo.Width < Button.Left);
    AssertEquals(rsRecommendations, Button.Caption);
    FPreviewText := '';
    Forms.Application.QueueAsyncCall(@ReadAndCloseRecommendations, 0);
    try
      Button.Click;
    finally
      Forms.Application.RemoveAsyncCalls(Self);
    end;
    AssertTrue('Expected an offline preview without credentials', Pos('OpenAI', FPreviewText) > 0);
  end;

begin
  AssertFalse(FForm.btnEvaluate.Enabled);
  AssertEquals(rsEvaluateAssociations, FForm.btnEvaluate.Caption);
  CheckPreview(FForm.btnGlobalRecommendations, FForm.cbGlobalModel);
  AssertFalse(FileExists(FSettingsFile));
  // Projects inherit persisted settings. The initial global provider is a UI default.
  Settings := TAIGlobalSettings.Create(FSettingsFile, FStore);
  try
    Settings.SetValue(aisProvider, 'OpenAI');
    Settings.Save;
  finally
    Settings.Free;
  end;
  CreateTemporaryProject;
  FForm.SetProject(FProject, FSettingsFile, FStore);
  FForm.pcFlows.ActivePage := FForm.tsProject;
  FForm.pcFlows.OnChange(FForm.pcFlows);
  CheckPreview(FForm.btnProjectRecommendations, FForm.cbModel);
  AssertTrue(FForm.chkInheritModel.Checked);
  AssertFalse(Assigned(FindFlowControl(FForm.tsTranslation, 'FlowRecommendations')));
  FForm.pcFlows.ActivePage := FForm.tsAssociation;
  FForm.pcFlows.OnChange(FForm.pcFlows);
  UseOverride := FindFlowControl(FForm.tsAssociation, 'UseFlowConnection') as TCheckBox;
  FlowButton := FindFlowControl(FForm.tsAssociation, 'FlowRecommendations') as TButton;
  FlowModel := FindFlowControl(FForm.tsAssociation, 'FlowModel') as TComboBox;
  AssertFalse(FlowButton.Visible);
  UseOverride.Checked := True;
  CheckPreview(FlowButton, FlowModel);
  AssertFalse(FProject.Modificado);
  CaptureIfRequested('association');
  UseOverride.Checked := False;
  AssertFalse(FlowButton.Visible);
end;

procedure TLLMOptionsFormTests.RecommendationsRecheckCatalogAndCredentials;
const Model = 'gpt-6-luna';
var
  Options: TRankingOptionsAccess;
  C: TAIResolvedConnection;
  Models: TStringList;

  procedure Reject(Button: TButton; const Candidate: string);
  begin
    try
      Options.RecommendationConnection(Button, C, Candidate, Models);
      Fail('A recommendation must match the original scope, connection and catalog');
    except on E: EAICredentialError do AssertTrue(E.Message <> '') end;
  end;

begin
  Options := TRankingOptionsAccess(FForm);
  Models := TStringList.Create;
  try
    Models.CaseSensitive := True;
    FForm.leGlobalKey.Text := SyntheticGlobalKey;
    FForm.cbGlobalModel.Text := 'manual-deployment';
    C := Options.RankingConnection(Models);
    Reject(FForm.btnGlobalRecommendations, 'manual-deployment');
    AssertEquals(-1, Models.IndexOf('manual-deployment'));
    Reject(FForm.btnGlobalRecommendations, 'deepseek-flash');
    Reject(FForm.btnProjectRecommendations, Model);
    FForm.leGlobalKey.Text := 'synthetic-replacement';
    Reject(FForm.btnGlobalRecommendations, Model);
    AssertEquals('manual-deployment', FForm.cbGlobalModel.Text);
    C := Options.RankingConnection(Models, False);
    C := Options.RecommendationConnection(FForm.btnGlobalRecommendations, C, Model, Models);
    Options.ApplyRankedModel(C, Model, '', 'low', True);
    AssertEquals(Model, FForm.DraftConnection.Model);
    AssertEquals('low', FForm.DraftConnection.AssociationEfforts[True]);
    AssertEquals('', FForm.DraftConnection.AssociationEfforts[False]);
    AssertFalse(FileExists(FSettingsFile));
  finally
    Models.Free;
  end;
end;

procedure TLLMOptionsFormTests.RankingReusesTheValidatedConnectionUntilOptionsClose;
var
  Store: TCountingCredentialStore;
  Models: TStringList;
  C: TAIResolvedConnection;
  BeforeClick: Integer;
begin
  Store := TCountingCredentialStore.Create(True);
  FStore := Store;
  SeedGlobalSettings;
  FForm.SetProject(nil, FSettingsFile, FStore);
  FForm.cbGlobalModel.Text := 'gpt-6.1-terra';
  AssertTrue(FForm.btnEvaluate.Enabled);
  BeforeClick := Store.Reads;
  AssertTrue(BeforeClick > 0);
  Models := TStringList.Create;
  try
    C := TRankingOptionsAccess(FForm).RankingConnection(Models);
    AssertEquals(BeforeClick, Store.Reads);
    AssertEquals('gpt-6.1-terra', C.Model);
    AssertEquals(SyntheticGlobalKey, C.ApiKey);
    FForm.OnHide(FForm);
    try
      TRankingOptionsAccess(FForm).RankingConnection(Models);
      Fail('A closed form must not reuse the credential');
    except
      on E: EAICredentialError do ;
    end;
  finally
    Models.Free;
  end;
end;

procedure TLLMOptionsFormTests.RankingUsesCatalogWithoutAnInitialModelAndAddsManualIds;
var
  Options: TRankingOptionsAccess;
  C: TAIResolvedConnection;
  Models: TStringList;
begin
  Options := TRankingOptionsAccess(FForm);
  Models := TStringList.Create;
  try
    FForm.leGlobalKey.Text := SyntheticGlobalKey;
    AssertFalse(FForm.btnTest.Enabled);
    AssertTrue(FForm.btnEvaluate.Enabled);
    C := Options.RankingConnection(Models);
    AssertEquals('', C.Model);
    AssertTrue(Models.IndexOf('gpt-6-luna') >= 0);
    AssertEquals(-1, Models.IndexOf('deepseek-flash'));
    FForm.cbGlobalModel.Text := 'manual-deployment';
    C := Options.RankingConnection(Models);
    AssertTrue(Models.IndexOf('manual-deployment') >= 0);
    AssertEquals(-1, FForm.cbGlobalModel.Items.IndexOf('manual-deployment'));
    Options.ApplyRankedModel(C, 'gpt-6-luna');
    AssertEquals('gpt-6-luna', FForm.DraftConnection.Model);
    AssertEquals(SyntheticGlobalKey, FForm.DraftConnection.ApiKey);
    AssertFalse(FileExists(FSettingsFile));
  finally
    Models.Free;
  end;
end;

procedure TLLMOptionsFormTests.RankedModelChangesOnlyTheCurrentDraft;
var
  Options: TRankingOptionsAccess;
  UseOverride: TCheckBox;
  Provider: TComboBox;
  Key: TLabeledEdit;
  C: TAIResolvedConnection;
begin
  SeedGlobalSettings;
  CreateTemporaryProject;
  FForm.SetProject(FProject, FSettingsFile, FStore);
  Options := TRankingOptionsAccess(FForm);
  C := FForm.DraftConnection;
  Options.ApplyRankedModel(C, C.Model);
  AssertTrue(FForm.chkInheritModel.Checked);
  Options.ApplyRankedModel(C, 'gpt-6-luna');
  AssertFalse(FForm.chkInheritModel.Checked);
  AssertTrue(FForm.chkInheritKey.Checked);
  AssertEquals('gpt-4o-mini', FForm.cbGlobalModel.Text);
  AssertEquals('gpt-6-luna', FForm.cbModel.Text);
  FForm.pcFlows.ActivePage := FForm.tsAssociation;
  FForm.pcFlows.OnChange(FForm.pcFlows);
  UseOverride := FindFlowControl(FForm.tsAssociation, 'UseFlowConnection') as TCheckBox;
  Provider := FindFlowControl(FForm.tsAssociation, 'FlowProvider') as TComboBox;
  Key := FindFlowControl(FForm.tsAssociation, 'FlowKey') as TLabeledEdit;
  AssertFalse(UseOverride.Checked);
  Options.ApplyRankedModel(FForm.DraftConnection, 'gpt-6.1-terra');
  AssertTrue(UseOverride.Checked);
  C := FForm.DraftConnection;
  AssertEquals(Ord(asoProject), Ord(C.ProviderSource));
  AssertEquals('gpt-6.1-terra', C.Model);
  AssertEquals(SyntheticGlobalKey, C.ApiKey);
  AssertEquals('', Key.Text);
  SelectProvider(Provider, 'DeepSeek');
  Key.Text := SyntheticScopedKey;
  Options.ApplyRankedModel(FForm.DraftConnection, 'deepseek-flash');
  C := FForm.DraftConnection;
  AssertEquals('deepseek-flash', C.Model);
  AssertEquals('DeepSeek', C.Provider);
  AssertEquals(SyntheticScopedKey, C.ApiKey);
  AssertEquals('gpt-6-luna', FForm.cbModel.Text);
  AssertFalse(FProject.Modificado);
end;

procedure TLLMOptionsFormTests.RankedEffortForTheSameModelRequiresOK;
const Model = 'gpt-6-luna';
var Options: TRankingOptionsAccess; C: TAIResolvedConnection; Previous: string;
begin
  FForm.cbGlobalModel.Text := Model;
  FForm.leGlobalKey.Text := SyntheticGlobalKey;
  FForm.btnOKClick(FForm.btnOK);
  Previous := ReadFileText(FSettingsFile);
  CreateOptionsForm;
  Options := TRankingOptionsAccess(FForm);
  Options.ApplyRankedModel(FForm.DraftConnection, Model, '', 'low', False);
  C := FForm.DraftConnection;
  AssertEquals('low', C.AssociationEfforts[False]);
  AssertEquals('', C.AssociationEfforts[True]);
  AssertTrue(FForm.lblConnection.ShowHint);
  AssertTrue(Pos(SRNew, FForm.lblConnection.Hint) > 0);
  AssertTrue(Pos(EffortText('low'), FForm.lblConnection.Hint) > 0);
  AssertEquals(0, Pos(SRComplete, FForm.lblConnection.Hint));
  AssertEquals(0, Pos('|', FForm.lblConnection.Hint));
  FForm.btnCancel.Click;
  AssertEquals(Previous, ReadFileText(FSettingsFile));
  CreateOptionsForm;
  Options := TRankingOptionsAccess(FForm);
  C := FForm.DraftConnection;
  AssertEquals('', C.AssociationEfforts[False]);
  Options.ApplyRankedModel(C, Model, '', 'none', False);
  Options.ApplyRankedModel(C, Model, '', 'medium', True);
  AssertEquals(Previous, ReadFileText(FSettingsFile));
  FForm.btnOKClick(FForm.btnOK);
  AssertEquals(Integer(mrOK), Integer(FForm.ModalResult));
  CreateOptionsForm;
  C := FForm.DraftConnection;
  AssertEquals(Model, C.Model);
  AssertEquals('none', C.AssociationEfforts[False]);
  AssertEquals('medium', C.AssociationEfforts[True]);
  AssertTrue(Pos(SRComplete, FForm.lblConnection.Hint) > 0);
  AssertTrue(Pos(EffortText('medium'), FForm.lblConnection.Hint) > 0);
  AssertEquals(0, Pos(SyntheticGlobalKey, FForm.lblConnection.Hint));
  AssertEquals(0, Pos(SyntheticGlobalKey, ReadFileText(FSettingsFile)));
end;

procedure TLLMOptionsFormTests.RankedEffortStaysInTheSelectedProjectAndFlow;
const Model = 'gpt-6-luna';
var Options: TRankingOptionsAccess; C: TAIResolvedConnection;
  procedure PickEfforts;
  begin
    FForm.SetProject(FProject, FSettingsFile, FStore);
    Options.ApplyRankedModel(FForm.DraftConnection, Model, '', 'low', False);
    FForm.pcFlows.ActivePage := FForm.tsAssociation;
    FForm.pcFlows.OnChange(FForm.pcFlows);
    Options.ApplyRankedModel(FForm.DraftConnection, Model, '', 'medium', True);
    C := FForm.DraftConnection;
    AssertEquals('low', C.AssociationEfforts[False]);
    AssertEquals('medium', C.AssociationEfforts[True]);
  end;
begin
  SeedGlobalSettings;
  CreateTemporaryProject;
  Options := TRankingOptionsAccess(FForm);
  PickEfforts;
  FForm.btnCancel.Click;
  AssertFalse(FProject.Modificado);
  FForm.SetProject(FProject, FSettingsFile, FStore);
  C := FForm.DraftConnection;
  AssertEquals('gpt-4o-mini', C.Model);
  AssertEquals('', C.AssociationEfforts[False]);
  PickEfforts;
  FForm.btnOKClick(FForm.btnOK);
  AssertEquals(Integer(mrOK), Integer(FForm.ModalResult));
  FForm.SetProject(FProject, FSettingsFile, FStore);
  C := FForm.DraftConnection;
  AssertEquals('low', C.AssociationEfforts[False]);
  AssertEquals('', C.AssociationEfforts[True]);
  FForm.pcFlows.ActivePage := FForm.tsAssociation;
  FForm.pcFlows.OnChange(FForm.pcFlows);
  C := FForm.DraftConnection;
  AssertEquals('low', C.AssociationEfforts[False]);
  AssertEquals('medium', C.AssociationEfforts[True]);
  FForm.pcFlows.ActivePage := FForm.tsTranslation;
  FForm.pcFlows.OnChange(FForm.pcFlows);
  C := FForm.DraftConnection;
  AssertEquals('', C.AssociationEfforts[False]);
  AssertEquals('', C.AssociationEfforts[True]);
  AssertEquals(0, Pos(SRNew, FForm.lblConnection.Hint));
  AssertEquals(0, Pos(SRComplete, FForm.lblConnection.Hint));
  FForm.SetProject(nil, FSettingsFile, FStore);
  FForm.cbGlobalModel.Text := Model;
  C := FForm.DraftConnection;
  AssertEquals('', C.AssociationEfforts[False]);
  AssertEquals('', C.AssociationEfforts[True]);
end;

procedure TLLMOptionsFormTests.RankedModelCannotReactivateAnOldFlowKey;
var
  UseOverride: TCheckBox;
  Key: TLabeledEdit;
  C: TAIResolvedConnection;
begin
  SeedGlobalSettings;
  CreateTemporaryProject;
  FForm.SetProject(FProject, FSettingsFile, FStore);
  FForm.pcFlows.ActivePage := FForm.tsAssociation;
  FForm.pcFlows.OnChange(FForm.pcFlows);
  UseOverride := FindFlowControl(FForm.tsAssociation, 'UseFlowConnection') as TCheckBox;
  Key := FindFlowControl(FForm.tsAssociation, 'FlowKey') as TLabeledEdit;
  UseOverride.Checked := True;
  Key.Text := SyntheticScopedKey;
  UseOverride.Checked := False;
  C := FForm.DraftConnection;
  AssertEquals(SyntheticGlobalKey, C.ApiKey);
  try
    TRankingOptionsAccess(FForm).ApplyRankedModel(C, 'gpt-6-luna');
    Fail('A disabled credential must not be reactivated or overwritten');
  except
    on E: EAICredentialError do AssertEquals(0, Pos(SyntheticScopedKey, E.Message));
  end;
  AssertFalse(UseOverride.Checked);
  AssertEquals(SyntheticScopedKey, Key.Text);
  AssertEquals(SyntheticGlobalKey, FForm.DraftConnection.ApiKey);
  AssertFalse(FProject.Modificado);
end;

procedure TLLMOptionsFormTests.CancelDiscardsGlobalDraftWithoutCreatingFile;
var Settings: TAIGlobalSettings;
begin
  FForm.cbGlobalModel.Text := 'gpt-4o-mini';
  FForm.leGlobalKey.Text := SyntheticGlobalKey;
  FForm.leGlobalMaxParallel.Text := '7';
  FForm.btnCancel.Click;
  AssertEquals(Integer(mrCancel), Integer(FForm.ModalResult));
  FreeAndNil(FForm);
  AssertFalse(FileExists(FSettingsFile));
  Settings := TAIGlobalSettings.Create(FSettingsFile, FStore);
  try
    AssertFalse(Settings.HasCredential('OpenAI'));
    AssertEquals('', Settings.ReadValue(aisModel));
  finally
    Settings.Free;
  end;
end;

procedure TLLMOptionsFormTests.RestoreAssociationConfirmationsRequiresOK;
var Settings: TAIGlobalSettings; Previous, LabelOn: string;
begin
  AssertFalse(FForm.btnRestoreConfirmations.Enabled);
  LabelOn := FForm.lblAssociationConfirmation.Caption;
  AssertTrue(LabelOn <> '');
  SeedGlobalSettings;
  Settings := TAIGlobalSettings.Create(FSettingsFile, FStore);
  try
    Settings.SkipSafeAssociationConfirmation := True;
    Settings.Save;
  finally
    Settings.Free;
  end;
  Previous := ReadFileText(FSettingsFile);
  CreateOptionsForm;
  AssertTrue(FForm.btnRestoreConfirmations.Enabled);
  AssertTrue(FForm.lblAssociationConfirmation.Caption <> LabelOn);
  FForm.btnRestoreConfirmations.Click;
  AssertFalse(FForm.btnRestoreConfirmations.Enabled);
  AssertEquals(LabelOn, FForm.lblAssociationConfirmation.Caption);
  FForm.btnCancel.Click;
  AssertEquals(Previous, ReadFileText(FSettingsFile));
  CreateOptionsForm;
  AssertTrue(FForm.btnRestoreConfirmations.Enabled);
  FForm.btnRestoreConfirmations.Click;
  FForm.btnOKClick(FForm.btnOK);
  AssertEquals(Integer(mrOK), Integer(FForm.ModalResult));
  Settings := TAIGlobalSettings.Create(FSettingsFile, FStore);
  try
    AssertFalse(Settings.SkipSafeAssociationConfirmation);
    AssertEquals(SyntheticGlobalKey, Settings.ResolveCredential('OpenAI'));
    AssertEquals('gpt-4o-mini', Settings.ReadValue(aisModel));
    AssertEquals('4', Settings.ReadValue(aisMaxParallel));
  finally
    Settings.Free;
  end;
end;

procedure TLLMOptionsFormTests.OKSavesGlobalDraftWithoutAnOpenProject;
var Settings: TAIGlobalSettings;
begin
  FForm.cbGlobalModel.Text := 'gpt-4o-mini';
  FForm.leGlobalKey.Text := SyntheticGlobalKey;
  FForm.leGlobalMaxParallel.Text := '7';
  FForm.leGlobalRetryDelay.Text := '1200';
  FForm.leGlobalAutoSave.Text := '0';
  FForm.btnOKClick(FForm.btnOK);
  AssertEquals(Integer(mrOK), Integer(FForm.ModalResult));
  AssertTrue(FileExists(FSettingsFile));
  AssertEquals('Plaintext key must never enter the settings file', 0,
    Pos(SyntheticGlobalKey, ReadFileText(FSettingsFile)));
  Settings := TAIGlobalSettings.Create(FSettingsFile, FStore);
  try
    AssertEquals('gpt-4o-mini', Settings.ReadValue(aisModel));
    AssertEquals('7', Settings.ReadValue(aisMaxParallel));
    AssertEquals('1200', Settings.ReadValue(aisRetryDelay));
    AssertEquals('0', Settings.ReadValue(aisAutoSaveInterval));
    AssertEquals(SyntheticGlobalKey, Settings.ResolveCredential('OpenAI'));
  finally
    Settings.Free;
  end;
end;

procedure TLLMOptionsFormTests.OpeningAndCancellingDoesNotChangeProjectMetadata;
var Setting: TAICommonSetting; BeforeGlobal: string;
begin
  SeedGlobalSettings;
  BeforeGlobal := ReadFileText(FSettingsFile);
  CreateTemporaryProject;
  AssertFalse('Fixture starts clean', FProject.Modificado);
  FForm.SetProject(FProject, FSettingsFile, FStore);
  AssertFalse('Opening the dialog is read-only', FProject.Modificado);
  AssertEquals('gpt-4o-mini', FForm.cbModel.Text);
  AssertEquals('4', FForm.leMaxParallel.Text);
  AssertTrue(FForm.chkInheritModel.Checked);
  AssertTrue(FForm.chkInheritKey.Checked);
  AssertFalse(FForm.cbModel.Enabled);
  FForm.chkInheritParallel.Checked := False;
  FForm.leMaxParallel.Text := '9';
  FForm.leGlobalMaxRetries.Text := '11';
  FForm.btnCancel.Click;
  AssertFalse('Cancelling a project draft remains read-only', FProject.Modificado);
  for Setting in TAICommonSetting do
  begin
    AssertFalse(FProject.AIConfig.HasKey(AISettingConfigKey(Setting)));
    AssertFalse(FProject.AIConfig.HasKey(AISettingInheritanceKey(Setting)));
  end;
  AssertFalse(FProject.AIConfig.HasKey(AI_KEY_INHERIT_CONFIG));
  AssertEquals(BeforeGlobal, ReadFileText(FSettingsFile));
end;

procedure TLLMOptionsFormTests.OneProjectOverrideDoesNotCopyInheritedValues;
var Setting: TAICommonSetting;
begin
  SeedGlobalSettings;
  CreateTemporaryProject;
  FForm.SetProject(FProject, FSettingsFile, FStore);
  FForm.leGlobalMaxParallel.Text := '6';
  AssertEquals('Inherited display follows the staged global value', '6',
    FForm.leMaxParallel.Text);
  FForm.chkInheritParallel.Checked := False;
  AssertTrue(FForm.leMaxParallel.Enabled);
  FForm.leMaxParallel.Text := '9';
  FForm.leGlobalMaxParallel.Text := '8';
  AssertEquals('Own value stays independent of a global edit', '9',
    FForm.leMaxParallel.Text);
  CaptureIfRequested('project');
  FForm.btnOKClick(FForm.btnOK);
  AssertEquals(Integer(mrOK), Integer(FForm.ModalResult));
  AssertEquals('9', FProject.GetInfo(AISettingConfigKey(aisMaxParallel)));
  AssertEquals('false', LowerCase(FProject.GetInfo(
    AISettingInheritanceKey(aisMaxParallel))));
  for Setting in TAICommonSetting do
    if Setting <> aisMaxParallel then
      AssertFalse('Inherited values must not be materialized in the project',
        FProject.AIConfig.HasKey(AISettingConfigKey(Setting)));
  AssertFalse(FProject.HasAIKey(acsCommon));
  AssertTrue(FProject.Modificado);
end;

procedure TLLMOptionsFormTests.AssociationWordIndicesRoundTripAndReset;
var
  UseIndices: TCheckBox;
  FormatInfo: TLabel;
  ResetButton: TButton;

  procedure CheckSavedProtocol(Indexed: Boolean);
  var
    Flow: IAIVerseFlow;
    Buffer: TVerseRenderBuffer;
    Messages: TLLMMessageArray;
  begin
    Flow := GetFlowConfigById('association').CreateFlowInstance(
      CreateAIFlowContext(FProject.AIConfig));
    Buffer := TVerseRenderBuffer.Create;
    try
      Buffer.LoadTexts('word word', 'palavra palavra');
      Messages := Flow.BuildMessages(Buffer.SourceVerse);
      AssertEquals(Indexed, Pos('[2]word', Messages[1].Content) > 0);
      AssertEquals(Indexed, Pos('[2]palavra', Messages[1].Content) > 0);
      AssertEquals(Indexed, Pos('[[1],[2]]', Messages[0].Content.Replace(' ', '')) > 0);
      AssertEquals(not Indexed, Pos('word word', Messages[1].Content) > 0);
    finally
      Buffer.Free;
    end;
  end;

  procedure OpenAssociationOptions;
  var
    ScrollBox: TScrollBox;
  begin
    FForm.SetProject(FProject, FSettingsFile, FStore);
    FForm.pcFlows.ActivePage := FForm.tsAssociation;
    ScrollBox := FForm.tsAssociation.Controls[0] as TScrollBox;
    UseIndices := ScrollBox.FindComponent('ChkUseIndices') as TCheckBox;
    FormatInfo := ScrollBox.FindComponent('LblFormatInfo') as TLabel;
    ResetButton := ScrollBox.FindComponent('BtnReset') as TButton;
  end;

begin
  SeedGlobalSettings;
  CreateTemporaryProject;
  OpenAssociationOptions;
  AssertTrue(UseIndices.Checked);
  AssertTrue(Pos(SOutputFormatInfoIndexed, FormatInfo.Caption) > 0);
  UseIndices.Checked := False;
  AssertTrue(Pos(SOutputFormatInfoAssociation, FormatInfo.Caption) > 0);
  AssertFalse(FProject.AIConfig.HasKey(AI_ASSOCIATION_CONFIG_KEY_USE_INDICES));
  FForm.btnOKClick(FForm.btnOK);
  AssertEquals(Integer(mrOK), Integer(FForm.ModalResult));
  AssertEquals('false', LowerCase(FProject.GetInfo(AI_ASSOCIATION_CONFIG_KEY_USE_INDICES)));
  FreeAndNil(FForm);
  AssertTrue(FProject.SaveProject);
  FProject.CloseProject(False);
  FProject.OpenProject(FProjectFile);
  CreateOptionsForm;
  OpenAssociationOptions;
  AssertFalse(UseIndices.Checked);
  CheckSavedProtocol(False);
  AssertTrue(Pos(SOutputFormatInfoAssociation, FormatInfo.Caption) > 0);
  ResetButton.Click;
  AssertTrue(UseIndices.Checked);
  AssertTrue(Pos(SOutputFormatInfoIndexed, FormatInfo.Caption) > 0);
  AssertEquals('false', LowerCase(FProject.GetInfo(AI_ASSOCIATION_CONFIG_KEY_USE_INDICES)));
  FForm.btnOKClick(FForm.btnOK);
  AssertEquals(Integer(mrOK), Integer(FForm.ModalResult));
  AssertEquals('true', LowerCase(FProject.GetInfo(AI_ASSOCIATION_CONFIG_KEY_USE_INDICES)));
  CheckSavedProtocol(True);
end;

function TLLMOptionsFormTests.InstructionsMemo(Tab: TTabSheet): TMemo;
var
  ScrollBox: TScrollBox;
  I: Integer;
begin
  ScrollBox := Tab.Controls[0] as TScrollBox;
  for I := 0 to ScrollBox.ControlCount - 1 do
    if ScrollBox.Controls[I] is TMemo then
      Exit(TMemo(ScrollBox.Controls[I]));
  Fail('Missing instructions memo on ' + Tab.Caption);
end;

procedure TLLMOptionsFormTests.ReadAndClosePrompt(Data: PtrInt);
var
  I, J: Integer;
  Dialog: TForm;
begin
  for I := 0 to Screen.FormCount - 1 do
  begin
    Dialog := Screen.Forms[I];
    if not (fsModal in Dialog.FormState) then Continue;
    try
      for J := 0 to Dialog.ControlCount - 1 do
        if Dialog.Controls[J] is TMemo then
          FPreviewText := TMemo(Dialog.Controls[J]).Text;
    finally
      Dialog.ModalResult := mrCancel;
    end;
    Exit;
  end;
  if Assigned(Screen.ActiveCustomForm) then
    Screen.ActiveCustomForm.ModalResult := mrCancel;
end;

function TLLMOptionsFormTests.PromptPreview(Tab: TTabSheet): string;
var
  ScrollBox: TScrollBox;
  I: Integer;
begin
  FForm.pcFlows.ActivePage := Tab;
  ScrollBox := Tab.Controls[0] as TScrollBox;
  for I := 0 to ScrollBox.ControlCount - 1 do
    if (ScrollBox.Controls[I] is TButton) and
       (TButton(ScrollBox.Controls[I]).Caption = rsBtnViewDefault) then
    begin
      FPreviewText := '';
      Forms.Application.QueueAsyncCall(@ReadAndClosePrompt, 0);
      try
        TButton(ScrollBox.Controls[I]).Click;
      finally
        Forms.Application.RemoveAsyncCalls(Self);
      end;
      AssertTrue('Expected a prompt preview on ' + Tab.Caption, FPreviewText <> '');
      Exit(FPreviewText);
    end;
  Fail('Missing preview button on ' + Tab.Caption);
end;

procedure TLLMOptionsFormTests.UntouchedInstructionsStayEmptyOnPreviewAndSave;
const
  Section = '=== Additional Project-Specific Instructions ===';
begin
  SeedGlobalSettings;
  CreateTemporaryProject;
  FForm.SetProject(FProject, FSettingsFile, FStore);
  AssertEquals('', InstructionsMemo(FForm.tsAssociation).Text);
  AssertEquals('', InstructionsMemo(FForm.tsTranslation).Text);
  AssertEquals(0, Pos(Section, PromptPreview(FForm.tsAssociation)));
  AssertEquals(0, Pos(Section, PromptPreview(FForm.tsTranslation)));
  FForm.btnOKClick(FForm.btnOK);
  AssertEquals(Integer(mrOK), Integer(FForm.ModalResult));
  AssertEquals('', Trim(FProject.GetInfo(AI_ASSOCIATION_CONFIG_KEY_CUSTOM_INSTRUCTIONS)));
  AssertEquals('', Trim(FProject.GetInfo(AI_TRANSLATION_CONFIG_KEY_CUSTOM_INSTRUCTIONS)));
end;

procedure TLLMOptionsFormTests.SavedTemplatesAreIgnoredWithoutDiscardingEdits;
const
  AssociationRule = 'Keep each occurrence of Lord separate.';
  TranslationRule = 'Use the term LORD consistently.';
var
  AssociationMemo, TranslationMemo: TMemo;
begin
  SeedGlobalSettings;
  CreateTemporaryProject;
  FProject.SetInfo(AI_ASSOCIATION_CONFIG_KEY_CUSTOM_INSTRUCTIONS,
    DEFAULT_ASSOCIATION_CUSTOM_INSTRUCTIONS + LineEnding);
  FProject.SetInfo(AI_TRANSLATION_CONFIG_KEY_CUSTOM_INSTRUCTIONS,
    StringReplace(DEFAULT_TRANSLATION_CUSTOM_INSTRUCTIONS, LineEnding, #10, [rfReplaceAll]));
  FForm.SetProject(FProject, FSettingsFile, FStore);
  AssociationMemo := InstructionsMemo(FForm.tsAssociation);
  TranslationMemo := InstructionsMemo(FForm.tsTranslation);
  AssertEquals('', AssociationMemo.Text);
  AssertEquals('', TranslationMemo.Text);
  AssertEquals(0, Pos('Additional guidelines', PromptPreview(FForm.tsAssociation)));
  AssertEquals(0, Pos('Additional translation guidelines', PromptPreview(FForm.tsTranslation)));
  AssertTrue('Opening options must not rewrite old project data',
    FProject.GetInfo(AI_ASSOCIATION_CONFIG_KEY_CUSTOM_INSTRUCTIONS) <> '');
  FForm.btnOKClick(FForm.btnOK);
  AssertEquals('', Trim(FProject.GetInfo(AI_ASSOCIATION_CONFIG_KEY_CUSTOM_INSTRUCTIONS)));
  AssertEquals('', Trim(FProject.GetInfo(AI_TRANSLATION_CONFIG_KEY_CUSTOM_INSTRUCTIONS)));
  AssociationMemo.Text := AssociationRule;
  TranslationMemo.Text := TranslationRule;
  AssertTrue(Pos(AssociationRule, PromptPreview(FForm.tsAssociation)) > 0);
  AssertTrue(Pos(TranslationRule, PromptPreview(FForm.tsTranslation)) > 0);
  FForm.btnOKClick(FForm.btnOK);
  AssertEquals(Integer(mrOK), Integer(FForm.ModalResult));
  FForm.SetProject(FProject, FSettingsFile, FStore);
  AssertEquals(AssociationRule, Trim(AssociationMemo.Text));
  AssertEquals(TranslationRule, Trim(TranslationMemo.Text));
  (AssociationMemo.Parent.FindComponent('BtnReset') as TButton).Click;
  (TranslationMemo.Parent.FindComponent('BtnReset') as TButton).Click;
  AssertEquals('', AssociationMemo.Text);
  AssertEquals('', TranslationMemo.Text);
  FForm.btnOKClick(FForm.btnOK);
  AssertEquals('', Trim(FProject.GetInfo(AI_ASSOCIATION_CONFIG_KEY_CUSTOM_INSTRUCTIONS)));
  AssertEquals('', Trim(FProject.GetInfo(AI_TRANSLATION_CONFIG_KEY_CUSTOM_INSTRUCTIONS)));
end;

procedure TLLMOptionsFormTests.DetachingProjectClearsHiddenCredentialEdits;
begin
  CreateTemporaryProject;
  FProject.AIConfig.AICredentials.Stage(acsAssociation, SyntheticScopedKey);
  FForm.SetProject(FProject, FSettingsFile, FStore);
  AssertEquals('Fixture key is displayed only in its flow', 1,
    CountSecretEdits(FForm, SyntheticScopedKey));
  FForm.SetProject(nil, FSettingsFile, FStore);
  AssertEquals('Detached project credentials must leave hidden controls', 0,
    CountSecretEdits(FForm, SyntheticScopedKey));
  AssertFalse(FForm.tsProject.TabVisible);
  AssertFalse(FForm.tsAssociation.TabVisible);
  AssertFalse(FForm.tsTranslation.TabVisible);
  AssertEquals('', FForm.cbModel.Text);
  AssertEquals('', FForm.leApiKey.Text);
end;

procedure TLLMOptionsFormTests.MachineDefaultLabelsFollowSelectedLanguage;
var LanguagesDir: string;
begin
  LanguagesDir := ExpandFileName(ExtractFilePath(ParamStr(0)) + '..\languages');
  FreeAndNil(FForm);
  SetDefaultLang('en', LanguagesDir, 'iBiblia', False);
  try
    SetDefaultLang('pt', LanguagesDir, 'iBiblia', False);
    CreateOptionsForm;
    AssertEquals('Padrões deste computador', FForm.tsGlobal.Caption);
    AssertEquals('Configuração deste projeto', FForm.tsProject.Caption);
    AssertEquals('Testar conexão', FForm.btnTest.Caption);
    AssertEquals('OpenAI - Chave da API', FForm.leGlobalKey.EditLabel.Caption);
    AssertTrue(FForm.cbGlobalProvider.Items.IndexOf('DeepSeek') >= 0);
    AssertTrue(FForm.cbGlobalProvider.Items.IndexOf('Google') >= 0);
    AssertEquals('Padrões para este usuário do Windows neste computador. ' +
      'As chaves da API são guardadas no cofre local de credenciais. ' +
      'As alterações são salvas ao clicar em OK.', FForm.lblGlobalDescription.Caption);
    AssertEquals('Salva para este usuário do Windows neste computador ao clicar em OK.',
      FForm.leGlobalKey.Hint);
    AssertEquals('Avançado', FForm.gbGlobalAdvanced.Caption);
    AssertEquals('Restaurar confirmações', FForm.btnRestoreConfirmations.Caption);
    AssertEquals('Intervalo entre tentativas (milissegundos)',
      FForm.leGlobalRetryDelay.EditLabel.Caption);
    AssertEquals('Salvar a cada N itens concluídos (0 = desativado)',
      FForm.leGlobalAutoSave.EditLabel.Caption);
    AssertTrue('Retry delay label must be translated',
      Pos('milissegundos', FForm.leGlobalRetryDelay.EditLabel.Caption) > 0);
    AssertTrue('Autosave label must be translated',
      Pos('conclu', FForm.leGlobalAutoSave.EditLabel.Caption) > 0);
    CaptureIfRequested('global-pt');
    SelectProvider(FForm.cbGlobalProvider,'ChatGPT - meu plano');
    AssertEquals('Continuar com ChatGPT',FForm.btnPlanLogin.Caption);
    AssertEquals('Gerenciar uso',FForm.btnPlanUsage.Caption);
    AssertEquals('Testar conexão',FForm.btnPlanTest.Caption);
    CaptureIfRequested('plan-pt');
    {$IFDEF MSWINDOWS}
    SeedPlanAccounts(FTempDir);
    SetChatGPTTestDirectory(FTempDir);
    try
      FForm.SetProject(nil,FSettingsFile,FStore);
      SelectProvider(FForm.cbGlobalProvider,'ChatGPT - meu plano');
      AssertTrue(FForm.cbPlanAccount.Visible);
      CaptureIfRequested('plan-accounts-pt');
    finally
      SetChatGPTTestDirectory('');
    end;
    {$ENDIF}
    SetDefaultLang('en', LanguagesDir, 'iBiblia', True);
    FForm.SetProject(nil, FSettingsFile, FStore);
    AssertEquals('Machine defaults', FForm.tsGlobal.Caption);
    AssertEquals('This project', FForm.tsProject.Caption);
    AssertEquals('Test connection', FForm.btnTest.Caption);
    AssertEquals('OpenAI - API key', FForm.leGlobalKey.EditLabel.Caption);
    AssertEquals('Advanced', FForm.gbGlobalAdvanced.Caption);
    AssertEquals('Retry delay (milliseconds)', FForm.leGlobalRetryDelay.EditLabel.Caption);
    AssertEquals('Autosave every N completed jobs (0 = off)',
      FForm.leGlobalAutoSave.EditLabel.Caption);
    AssertFalse(FileExists(FSettingsFile));
  finally
    FreeAndNil(FForm);
    SetDefaultLang('en', LanguagesDir, 'iBiblia', False);
  end;
end;

procedure TLLMOptionsFormTests.ProjectInheritanceLabelsFollowSelectedLanguage;
var LanguagesDir: string;
begin
  LanguagesDir := ExpandFileName(ExtractFilePath(ParamStr(0)) + '..\languages');
  CreateTemporaryProject;
  FreeAndNil(FForm);
  SetDefaultLang('en', LanguagesDir, 'iBiblia', False);
  try
    SetDefaultLang('pt', LanguagesDir, 'iBiblia', False);
    CreateOptionsForm;
    FForm.SetProject(FProject, FSettingsFile, FStore);
    AssertEquals('Usar padrão global', FForm.chkInheritModel.Caption);
    AssertEquals('Usar padrão global', FForm.chkInheritKey.Caption);
    AssertEquals('Usar padrão global', FForm.chkInheritParallel.Caption);
    AssertEquals('Usar padrão global', FForm.chkInheritRetries.Caption);
    AssertEquals('Usar padrão global', FForm.chkInheritRetryDelay.Caption);
    AssertEquals('Usar padrão global', FForm.chkInheritAutoSave.Caption);
    AssertEquals('Origem: padrão do aplicativo', FForm.lblParallelSource.Caption);
    AssertEquals('Usar os padrões globais neste projeto', FForm.btnUseGlobal.Caption);
    AssertEquals('Copiar configurações atuais para os padrões deste computador...',
      FForm.btnCopyGlobal.Caption);
    AssertEquals('Testar conexão', FForm.btnTest.Caption);
    FForm.leGlobalMaxParallel.Text := '4';
    AssertEquals('Origem: padrões deste computador', FForm.lblParallelSource.Caption);
    FForm.chkInheritParallel.Checked := False;
    AssertEquals('Origem: este projeto', FForm.lblParallelSource.Caption);
    FForm.cbGlobalModel.Text := 'gpt-4o-mini';
    FForm.leGlobalKey.Text := SyntheticGlobalKey;
    AssertEquals('Origem: padrões deste computador (OpenAI)', FForm.lblKeySource.Caption);
    CaptureIfRequested('project-pt');
    SetDefaultLang('en', LanguagesDir, 'iBiblia', True);
    FForm.SetProject(FProject, FSettingsFile, FStore);
    AssertEquals('Use global', FForm.chkInheritModel.Caption);
    AssertEquals('Source: application default', FForm.lblParallelSource.Caption);
    AssertEquals('Use global settings for this project', FForm.btnUseGlobal.Caption);
    AssertEquals('Copy current settings to machine defaults...', FForm.btnCopyGlobal.Caption);
    AssertEquals('Test connection', FForm.btnTest.Caption);
    FForm.leGlobalMaxParallel.Text := '4';
    AssertEquals('Source: machine defaults', FForm.lblParallelSource.Caption);
    FForm.chkInheritParallel.Checked := False;
    AssertEquals('Source: this project', FForm.lblParallelSource.Caption);
    AssertFalse('Changing the display language must not save the project',
      FProject.Modificado);
    AssertFalse(FileExists(FSettingsFile));
  finally
    FreeAndNil(FForm);
    SetDefaultLang('en', LanguagesDir, 'iBiblia', False);
  end;
end;

procedure TLLMOptionsFormTests.ConnectionErrorsFollowSelectedLanguage;
const
  Languages: array[0..1] of string = ('pt', 'en');
  ExpectedConnectionErrors: array[0..1] of string = (
    'Configure o modelo e a chave da API em Opções de IA antes de iniciar o processamento.',
    'Configure the AI model and API key in LLM Options before processing.');
  ExpectedProviderErrors: array[0..1] of string = (
    'O provedor da credencial de IA não é compatível.',
    'The AI credential provider is not supported.');
var
  LanguagesDir, ErrorMessage: string;
  Settings: TAIGlobalSettings;
  Draft: TAIProjectAISettings;
  Setting: TAICommonSetting;
  LanguageIndex: Integer;
begin
  LanguagesDir := ExpandFileName(ExtractFilePath(ParamStr(0)) + '..\languages');
  FreeAndNil(FForm);
  Settings := TAIGlobalSettings.Create(FSettingsFile, FStore);
  Draft := Default(TAIProjectAISettings);
  for Setting in TAICommonSetting do Draft.Inherit[Setting] := True;
  Draft.InheritApiKey := True;
  SetDefaultLang('en', LanguagesDir, 'iBiblia', False);
  try
    for LanguageIndex := Low(Languages) to High(Languages) do
    begin
      SetDefaultLang(Languages[LanguageIndex], LanguagesDir, 'iBiblia', False);
      ErrorMessage := '';
      try
        ResolveAIConnection(Draft, Settings);
      except
        on E: EAICredentialError do ErrorMessage := E.Message;
      end;
      AssertEquals('Missing connection must report a localized error',
        ExpectedConnectionErrors[LanguageIndex], ErrorMessage);
      ErrorMessage := '';
      try
        Settings.ResolveCredential('unsupported-provider');
      except
        on E: EAICredentialError do ErrorMessage := E.Message;
      end;
      AssertEquals('Global settings must report a localized error',
        ExpectedProviderErrors[LanguageIndex], ErrorMessage);
    end;
    AssertFalse(FileExists(FSettingsFile));
  finally
    Settings.Free;
    SetDefaultLang('en', LanguagesDir, 'iBiblia', False);
  end;
end;

initialization
  RegisterTest(TLLMOptionsFormTests);

end.
