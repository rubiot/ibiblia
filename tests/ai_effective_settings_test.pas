unit ai_effective_settings_test;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, project_persistence, project_config,
  ai_credential_store, ai_settings_types, ai_global_settings,
  ai_effective_settings, ai_flows, ai_flow_config, ai_batch_orchestrator, ai_batch_work_item;

type
  TAIEffectiveSettingsTests = class(TTestCase)
  private
    FDirectory: string;
    FPersistence, FOtherPersistence: TProjectPersistence;
    FConfig, FOtherConfig: TProjectConfig;
    FGlobal: TAIGlobalSettings;
    FStore: IAICredentialStore;
    FBatchOrchestrator: TAIBatchOrchestrator;
    FBatchItems: TAIBatchWorkItemList;
    FPreparation: TAIBatchPreparation;
    procedure SetUpAssociationChoice;
    procedure PrepareAssociationChoice;
    procedure CreateProjectFile(const FileName: string);
    procedure SeedRawInfo(const Key, Value: string);
    procedure SeedGlobalConnection;
    procedure CheckConnectionBlocked(const Draft: TAIProjectAISettings);
    function AssociationFlow: IAIVerseFlow;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure EmptyProjectsUseInternalDefaultsWithoutBeingModified;
    procedure ProjectsShareGlobalsAndOverrideOptionsIndependently;
    procedure ExistingCommonAndLegacyValuesRemainProjectOverrides;
    procedure ReadingLegacyCredentialsDoesNotMigrateOrWrite;
    procedure SavingLegacySettingsBindsProviderAndMigratesMetadata;
    procedure LegacyPromptMigratesOnlyRealInstructions;
    procedure StoredTemplatesAreIgnoredBeforeOpeningOptions;
    procedure ProjectKeyOverridesGlobalUntilExplicitlyInherited;
    procedure MissingSelectedProjectKeyNeverFallsBackToGlobal;
    procedure UnavailableProjectKeyNeverFallsBackToGlobal;
    procedure ProjectProviderMismatchBlocksConnection;
    procedure UnknownProjectKeyProviderBlocksConnection;
    procedure ChangingInheritedProviderSelectsOnlyThatGlobalKey;
    procedure GlobalKeyDoesNotEnableAFlowOverride;
    procedure EnabledFlowKeyTakesPriorityOverProjectAndGlobal;
    procedure FlowChangingProviderUsesMatchingGlobalKey;
    procedure FlowKeyWithDifferentBoundProviderIsBlocked;
    procedure OperationSnapshotSurvivesLaterGlobalChanges;
    procedure DraftEditsAreTestableWithoutChangingTheProject;
    procedure InvalidExecutionParametersAreRejected;
    procedure NonpositiveAutoSaveIntervalRemainsSupported;
    procedure BatchPreparationFreezesResolvedExecutionSettings;
    procedure ChatGPTPlanBlocksUnlistedModelsAndStaleSessions;
    procedure ChatGPTPlanRestrictsBatchAndRetries;
    procedure AssociationChoiceConfirmsPlanOnceUsingTheEffectiveModel;
    procedure CancellingAssociationChoiceDoesNotFilterOrStartTheBatch;
    procedure AssociationChoiceCannotAuthorizeAnotherAccount;
    procedure AssociationChoiceKeepsAPIOverrideConfirmation;
    {$IFDEF MSWINDOWS}
    procedure AssociationChoiceDoesNotSilentlyResumePlanUsage;
    {$ENDIF}
    procedure ChatGPTPlanIgnoresDormantKeysFromAnotherComputer;
    procedure ExplicitProviderControlsManualModelAndProtocol;
    procedure RankingRecalculatesModelOptionsWithoutChangingTheProvider;
    procedure RankedEffortsRespectScopeModelProviderAndModality;
    procedure RankedEffortsIsolatePlanAccountsAndAPIContinuation;
    procedure CustomEndpointChangesInvalidateKeys;
    procedure RejectsUnsafeProviderAddresses;
  end;

implementation

uses sqlite3conn, sqldb, ai_providers, ai_association_flow, ai_translation_flow,
  llmclient, verse_render_buffer, ai_chatgpt_session, DateUtils;

procedure TAIEffectiveSettingsTests.RankedEffortsRespectScopeModelProviderAndModality;
const Model = 'gpt-6-luna';
var Draft: TAIProjectAISettings; C: TAIResolvedConnection;
begin
  SeedGlobalConnection;
  FGlobal.SetValue(aisModel, Model);
  Draft := ReadProjectAISettings(FConfig);
  C := ResolveAIConnection(Draft, FGlobal);
  StageRankedAssociationEffort(Draft, FGlobal, asoGlobal, C, Model, 'none', False);
  StageRankedAssociationEffort(Draft, FGlobal, asoGlobal, C, Model, 'low', True);
  StageRankedAssociationEffort(Draft, FGlobal, asoGlobal, C, Model, 'invalid', True);
  FGlobal.StageCredential('OpenAI', 'rotated-key');
  C := ResolveAIConnection(Draft, FGlobal);
  AssertEquals('none', C.AssociationEfforts[False]);
  AssertEquals('low', C.AssociationEfforts[True]);
  C := ConnectionForModel(C, 'gpt-6.1-terra');
  AssertEquals('', C.AssociationEfforts[False]);
  AssertEquals('', C.AssociationEfforts[True]);
  C := ResolveDraftAIConnection(Draft, FGlobal, 'Google', Model, '', '');
  AssertEquals('', C.AssociationEfforts[False]);
  AssertEquals('', C.AssociationEfforts[True]);

  Draft.Inherit[aisModel] := False;
  Draft.Values[aisModel] := Model;
  Draft.Values[aisProvider] := 'OpenAI';
  C := ResolveAIConnection(Draft, FGlobal);
  StageRankedAssociationEffort(Draft, FGlobal, asoProject, C, Model, 'medium', True);
  StageRankedAssociationEffort(Draft, FGlobal, asoFlow, C, Model, 'low', False);
  AssertFalse(FPersistence.UpdatesPending);
  StageProjectAISettings(FConfig, Draft);
  FConfig.WriteBoolean(GetFlowOverrideEnabledConfigKey('association'), True);
  FConfig.WriteString('ai.flow.association.model', Model);
  C := ResolveAIConnection(FConfig, FGlobal, AssociationFlow, acsAssociation);
  AssertEquals('low', C.AssociationEfforts[False]);
  AssertEquals('medium', C.AssociationEfforts[True]);
  C := ResolveAIConnection(FConfig, FGlobal, nil, acsTranslation);
  AssertEquals('', C.AssociationEfforts[False]);
  AssertEquals('', C.AssociationEfforts[True]);
  FConfig.WriteBoolean(GetFlowOverrideEnabledConfigKey('association'), False);
  C := ResolveAIConnection(FConfig, FGlobal, AssociationFlow, acsAssociation);
  AssertEquals('none', C.AssociationEfforts[False]);
  AssertEquals('medium', C.AssociationEfforts[True]);
  C := ResolveAIConnection(FOtherConfig, FGlobal);
  AssertEquals('none', C.AssociationEfforts[False]);
  AssertEquals('low', C.AssociationEfforts[True]);
  FConfig.WriteBoolean(AISettingInheritanceKey(aisModel), True);
  C := ResolveAIConnection(FConfig, FGlobal);
  AssertEquals('low', C.AssociationEfforts[True]);
end;

procedure TAIEffectiveSettingsTests.RankedEffortsIsolatePlanAccountsAndAPIContinuation;
const Model = 'gpt-6-luna';
var Draft: TAIProjectAISettings; C: TAIResolvedConnection; List: TStringList;
begin
  SeedGlobalConnection;
  FGlobal.SetValue(aisModel, Model);
  Draft := ReadProjectAISettings(nil);
  C := ResolveAIConnection(Draft, FGlobal);
  StageRankedAssociationEffort(Draft, FGlobal, asoGlobal, C, Model, 'none', True);
  FGlobal.SetValue(aisProvider, ChatGPTProviderId);
  List := TStringList.Create;
  try
    List.Add(Model);
    ActivateChatGPTSession('session-A', 'test A', IncHour(LocalTimeToUniversal(Now)), List, List, 'client-A');
    C := ResolveAIConnection(Draft, FGlobal);
    AssertEquals('', C.AssociationEfforts[True]);
    StageRankedAssociationEffort(Draft, FGlobal, asoGlobal, C, Model, 'medium', True);
    C := ResolveAIConnection(Draft, FGlobal);
    AssertEquals('medium', C.AssociationEfforts[True]);
    ActivateChatGPTSession('session-B', 'test B', IncHour(LocalTimeToUniversal(Now)), List, List, 'client-B');
    C := ResolveAIConnection(Draft, FGlobal);
    AssertEquals('', C.AssociationEfforts[True]);
    C := ResolveDraftAIConnection(Draft, FGlobal, 'OpenAI', Model, '', '');
    AssertTrue(C.OverridesChatGPTPlan);
    AssertEquals('none', C.AssociationEfforts[True]);
  finally
    ClearChatGPTSession;
    List.Free;
  end;
end;

procedure TAIEffectiveSettingsTests.ExplicitProviderControlsManualModelAndProtocol;
var D: TAIProviderDefinition; Draft: TAIProjectAISettings; C: TAIResolvedConnection;
  Opened: TAIGlobalSettings; Id: string;
begin
  D := Default(TAIProviderDefinition);
  D.DisplayName := 'Test server';
  D.BaseURL := 'http://localhost:4141/v1/';
  Id := FGlobal.PutProvider(D);
  FGlobal.SetValue(aisProvider, Id);
  FGlobal.SetValue(aisModel, 'gpt-6-astra');
  FGlobal.Save;
  Opened := TAIGlobalSettings.Create(FGlobal.FileName, FStore);
  try
    Draft := ReadProjectAISettings(FConfig);
    C := ResolveAIConnection(Draft, Opened);
    AssertEquals(Id, C.Provider);
    AssertEquals('', C.ApiKey);
    AssertEquals('http://localhost:4141/v1', C.Definition.BaseURL);
    AssertFalse(C.UseResponses);
    C := ResolveDraftAIConnection(Draft, Opened, AI_INHERIT_PROJECT_PROVIDER,
      'unregistered-flow-model', '', '');
    AssertEquals(Id, C.Provider);
    AssertEquals(Ord(asoGlobal), Ord(C.ProviderSource));
    AssertEquals(Ord(asoFlow), Ord(C.ModelSource));
    AssertEquals('', C.ApiKey);
    Draft.Inherit[aisModel] := False;
    Draft.Values[aisModel] := 'unlisted-model';
    Draft.Values[aisProvider] := 'DeepSeek';
    Opened.StageCredential('DeepSeek', 'test-only');
    StageProjectAISettings(FConfig, Draft);
    C := ResolveAIConnection(FConfig, Opened);
    AssertEquals('DeepSeek', C.Provider);
    AssertEquals('unlisted-model', C.Model);
    C := ResolveDraftAIConnection(Draft, Opened, 'OpenAI', 'gpt-6-astra',
      'test-only-flow', 'OpenAI');
    AssertTrue(C.UseResponses);
    AssertEquals(Ord(asoFlow), Ord(C.CredentialSource));
    C := ResolveDraftAIConnection(Draft, Opened, 'OpenAI', 'undocumented-deployment',
      'test-only-flow', 'OpenAI');
    AssertTrue(C.UseResponses);
    AssertFalse(C.UseNativeJSON);
    C := ResolveDraftAIConnection(Draft, Opened, 'OpenAI', 'gpt-4o-mini',
      'test-only-flow', 'OpenAI');
    AssertFalse(C.UseResponses);
  finally
    Opened.Free;
  end;
end;

procedure TAIEffectiveSettingsTests.RankingRecalculatesModelOptionsWithoutChangingTheProvider;
var
  Draft: TAIProjectAISettings;
  Base, Candidate: TAIResolvedConnection;
  D: TAIProviderDefinition;
begin
  Draft := ReadProjectAISettings(FConfig);
  Base := ResolveDraftAIConnection(Draft, FGlobal, 'OpenAI', 'gpt-6-astra',
    'test-only-flow', 'OpenAI');
  Candidate := ConnectionForModel(Base, 'gpt-4o-mini');
  AssertFalse(Candidate.UseResponses);
  AssertTrue(Candidate.UseNativeJSON);
  AssertEquals('test-only-flow', Candidate.ApiKey);
  AssertEquals(Ord(asoFlow), Ord(Candidate.CredentialSource));
  AssertEquals('gpt-6-astra', Base.Model);
  AssertTrue(Base.UseResponses);
  AssertFalse(Base.UseNativeJSON);

  D := Default(TAIProviderDefinition);
  D.DisplayName := 'Test server';
  D.BaseURL := 'http://localhost:4142/v1';
  D.Id := FGlobal.PutProvider(D);
  Base := ResolveDraftAIConnection(Draft, FGlobal, D.Id, '', 'local-key', D.Id, False);
  Candidate := ConnectionForModel(Base, 'gpt-6-luna');
  AssertEquals(D.Id, Candidate.Provider);
  AssertEquals(D.BaseURL, Candidate.Definition.BaseURL);
  AssertEquals('local-key', Candidate.ApiKey);
  AssertFalse(Candidate.UseNativeJSON);
  AssertFalse(Candidate.UseResponses);
end;

procedure TAIEffectiveSettingsTests.CustomEndpointChangesInvalidateKeys;
var D: TAIProviderDefinition; OldId, NewId: string; Opened: TAIGlobalSettings;
begin
  D := Default(TAIProviderDefinition);
  D.DisplayName := 'Server';
  D.BaseURL := 'https://example.test/v1';
  OldId := FGlobal.PutProvider(D);
  FGlobal.StageCredential(OldId, 'test-only');
  FGlobal.Save;
  D.DisplayName := 'Renamed';
  AssertEquals(OldId, FGlobal.PutProvider(D));
  AssertEquals('test-only', FGlobal.ResolveCredential(OldId));
  D.BaseURL := 'https://another.test/v1';
  NewId := FGlobal.PutProvider(D);
  FGlobal.RemoveProvider(OldId);
  AssertTrue(OldId <> NewId);
  AssertEquals('', FGlobal.ResolveCredential(NewId));
  FGlobal.Save;
  Opened := TAIGlobalSettings.Create(FGlobal.FileName, FStore);
  try
    AssertFalse(Opened.TryGetProvider(OldId, D));
    AssertTrue(Opened.TryGetProvider(NewId, D));
    AssertFalse(Opened.HasCredential(NewId));
  finally
    Opened.Free;
  end;
end;

procedure TAIEffectiveSettingsTests.RejectsUnsafeProviderAddresses;
const Bad: array[0..7] of string = ('http://example.test', 'http://localhost.evil.test',
  'https://user:secret@example.test', 'ftp://localhost', 'https://host.invalid?key=x',
  'http://127.0.0.1@host.invalid', 'http://[::1]:0', 'http://localhost\@host.invalid');
var S: string; Raised: Boolean;
begin
  for S in Bad do
  begin
    Raised := False;
    try
      ValidateProviderBaseURL(S);
    except
      on E: EConvertError do Raised := True;
    end;
    AssertTrue(S, Raised);
  end;
  AssertEquals('http://[::1]:123/v1', NormalizeProviderBaseURL('HTTP://[::1]:123/v1/'));
end;

procedure TAIEffectiveSettingsTests.CreateProjectFile(const FileName: string);
var
  Connection: TSQLite3Connection;
  Transaction: TSQLTransaction;
begin
  Connection := TSQLite3Connection.Create(nil);
  Transaction := TSQLTransaction.Create(Connection);
  try
    Connection.DatabaseName := FileName;
    Connection.Transaction := Transaction;
    Connection.Open;
    Connection.ExecuteDirect('create table info (id text primary key, valor text)');
    Connection.ExecuteDirect('create table pares (' +
      'pare_id text primary key, pare_ref text, pare_texto_origem text, ' +
      'pare_texto_destino text, pare_texto_consulta1 text, ' +
      'pare_texto_consulta2 text, pare_pares text, pare_situacao number, pare_comentarios text)');
    Connection.ExecuteDirect('insert into pares values (' +
      '''1,1,1'', ''Gen 1:1'', ''source'', ''destination'', '''', '''', '''', 0, '''')');
    Transaction.Commit;
  finally
    Connection.Free;
  end;
end;

procedure TAIEffectiveSettingsTests.SetUp;
begin
  inherited SetUp;
  FDirectory := GetTempFileName(GetTempDir, 'aie');
  DeleteFile(FDirectory);
  AssertTrue(CreateDir(FDirectory));
  FDirectory := IncludeTrailingPathDelimiter(FDirectory);
  CreateProjectFile(FDirectory + 'first.ibiblia');
  CreateProjectFile(FDirectory + 'second.ibiblia');
  FPersistence := TProjectPersistence.Create;
  FPersistence.Open(FDirectory + 'first.ibiblia');
  FOtherPersistence := TProjectPersistence.Create;
  FOtherPersistence.Open(FDirectory + 'second.ibiblia');
  FStore := TMemoryAICredentialStore.Create(True);
  FConfig := TProjectConfig.Create(FPersistence, FStore);
  FOtherConfig := TProjectConfig.Create(FOtherPersistence, FStore);
  FGlobal := TAIGlobalSettings.Create(FDirectory + 'llm.ini', FStore);
end;

procedure TAIEffectiveSettingsTests.TearDown;
var Search: TSearchRec;
begin
  if Assigned(FBatchOrchestrator) then
  begin
    FPreparation.Manager.Free;
    FPreparation.Flow := nil;
    FBatchItems.Free;
    FBatchOrchestrator.Free;
    ResumeChatGPTUsage;
    ClearChatGPTSession;
  end;
  FGlobal.Free;
  FConfig.Free;
  FOtherConfig.Free;
  FPersistence.Free;
  FOtherPersistence.Free;
  FStore := nil;
  if FindFirst(FDirectory + '*', faAnyFile, Search) = 0 then
  begin
    repeat
      if (Search.Attr and faDirectory) = 0 then DeleteFile(FDirectory + Search.Name);
    until FindNext(Search) <> 0;
    FindClose(Search);
  end;
  RemoveDir(ExcludeTrailingPathDelimiter(FDirectory));
  inherited TearDown;
end;

procedure TAIEffectiveSettingsTests.SeedRawInfo(const Key, Value: string);
var
  Connection: TSQLite3Connection;
  Transaction: TSQLTransaction;
  Query: TSQLQuery;
  FileName: string;
begin
  FileName := FPersistence.FileName;
  FPersistence.Close;
  Connection := TSQLite3Connection.Create(nil);
  Transaction := TSQLTransaction.Create(Connection);
  Query := TSQLQuery.Create(Connection);
  try
    Connection.DatabaseName := FileName;
    Connection.Transaction := Transaction;
    Query.DataBase := Connection;
    Query.Transaction := Transaction;
    Connection.Open;
    Query.SQL.Text := 'insert or replace into info (id, valor) values (:id, :value)';
    Query.ParamByName('id').AsString := Key;
    Query.ParamByName('value').AsString := Value;
    Query.ExecSQL;
    Transaction.Commit;
  finally
    Connection.Free;
    FPersistence.Open(FileName);
    FConfig.Attach(FPersistence);
  end;
end;

procedure TAIEffectiveSettingsTests.SeedGlobalConnection;
begin
  FGlobal.SetValue(aisModel, 'gpt-4o-mini');
  FGlobal.StageCredential('OpenAI', 'synthetic-global-openai');
  FGlobal.StageCredential('Google', 'synthetic-global-google');
  FGlobal.StageCredential('DeepSeek', 'synthetic-global-deepseek');
end;

procedure TAIEffectiveSettingsTests.CheckConnectionBlocked(
  const Draft: TAIProjectAISettings);
var Failed: Boolean;
begin
  Failed := False;
  try
    ResolveAIConnection(Draft, FGlobal);
  except
    on E: EAICredentialError do
    begin
      Failed := True;
      AssertTrue('The failure must explain the configuration problem', E.Message <> '');
      AssertEquals('Errors cannot expose credentials', 0, Pos('synthetic-', E.Message));
    end;
  end;
  AssertTrue('An unavailable or inapplicable selected key must block processing', Failed);
end;

function TAIEffectiveSettingsTests.AssociationFlow: IAIVerseFlow;
var FlowConfig: IAIFlowConfig;
begin
  FlowConfig := GetFlowConfigById('association');
  Result := FlowConfig.CreateFlowInstance(CreateAIFlowContext(FConfig));
end;

procedure TAIEffectiveSettingsTests.EmptyProjectsUseInternalDefaultsWithoutBeingModified;
var
  Common: TAICommonSettings;
  Draft: TAIProjectAISettings;
  Setting: TAICommonSetting;
begin
  Draft := ReadProjectAISettings(FConfig);
  Common := ResolveCommonAISettings(Draft, FGlobal);
  AssertEquals(2, Common.MaxParallel);
  AssertEquals(3, Common.MaxRetries);
  AssertEquals(1000, Common.RetryDelay);
  AssertEquals(10, Common.AutoSaveInterval);
  for Setting in TAICommonSetting do
  begin
    AssertTrue(Draft.Inherit[Setting]);
    AssertEquals(Ord(asoDefault), Ord(Common.Sources[Setting]));
  end;
  AssertTrue(Draft.InheritApiKey);
  AssertFalse(FPersistence.UpdatesPending);
  AssertFalse(FConfig.AICredentials.HasPendingChanges);
  AssertFalse(FileExists(FDirectory + 'llm.ini'));
end;

procedure TAIEffectiveSettingsTests.ProjectsShareGlobalsAndOverrideOptionsIndependently;
var
  Draft: TAIProjectAISettings;
  First, Second: TAICommonSettings;
begin
  SeedGlobalConnection;
  FGlobal.SetValue(aisMaxParallel, '5');
  FGlobal.SetValue(aisMaxRetries, '6');
  Draft := ReadProjectAISettings(FConfig);
  Draft.Inherit[aisMaxParallel] := False;
  Draft.Values[aisMaxParallel] := '8';
  StageProjectAISettings(FConfig, Draft);
  First := ResolveCommonAISettings(FConfig, FGlobal);
  Second := ResolveCommonAISettings(FOtherConfig, FGlobal);
  AssertEquals(8, First.MaxParallel);
  AssertEquals(5, Second.MaxParallel);
  AssertEquals(6, First.MaxRetries);
  AssertEquals(6, Second.MaxRetries);
  AssertEquals(Ord(asoProject), Ord(First.Sources[aisMaxParallel]));
  AssertEquals(Ord(asoGlobal), Ord(Second.Sources[aisMaxParallel]));
  FGlobal.SetValue(aisMaxParallel, '7');
  FGlobal.SetValue(aisMaxRetries, '4');
  First := ResolveCommonAISettings(FConfig, FGlobal);
  Second := ResolveCommonAISettings(FOtherConfig, FGlobal);
  AssertEquals(8, First.MaxParallel);
  AssertEquals(7, Second.MaxParallel);
  AssertEquals(4, First.MaxRetries);
  Draft := ReadProjectAISettings(FConfig);
  Draft.Inherit[aisMaxParallel] := True;
  StageProjectAISettings(FConfig, Draft);
  First := ResolveCommonAISettings(FConfig, FGlobal);
  AssertEquals(7, First.MaxParallel);
  AssertEquals(Ord(asoGlobal), Ord(First.Sources[aisMaxParallel]));
  AssertFalse(FOtherPersistence.UpdatesPending);
end;

procedure TAIEffectiveSettingsTests.ExistingCommonAndLegacyValuesRemainProjectOverrides;
var Common: TAICommonSettings; Draft: TAIProjectAISettings;
begin
  SeedRawInfo(AISettingLegacyKey(aisMaxParallel), '9');
  SeedRawInfo(AISettingLegacyKey(aisMaxRetries), '8');
  SeedRawInfo(AISettingConfigKey(aisMaxRetries), '5');
  FGlobal.SetValue(aisMaxParallel, '4');
  FGlobal.SetValue(aisMaxRetries, '2');
  FGlobal.SetValue(aisRetryDelay, '250');
  Draft := ReadProjectAISettings(FConfig);
  Common := ResolveCommonAISettings(Draft, FGlobal);
  AssertEquals(9, Common.MaxParallel);
  AssertEquals('Common keys precede legacy aliases', 5, Common.MaxRetries);
  AssertEquals(250, Common.RetryDelay);
  AssertFalse(Draft.Inherit[aisMaxParallel]);
  AssertFalse(Draft.Inherit[aisMaxRetries]);
  AssertTrue(Draft.Inherit[aisRetryDelay]);
  AssertFalse(FPersistence.UpdatesPending);
end;

procedure TAIEffectiveSettingsTests.ReadingLegacyCredentialsDoesNotMigrateOrWrite;
var Connection: TAIResolvedConnection;
begin
  SeedRawInfo(AISettingLegacyKey(aisModel), 'deepseek-chat');
  SeedRawInfo(AI_LEGACY_COMMON_CREDENTIAL_KEY, 'synthetic-legacy-deepseek');
  SeedGlobalConnection;
  Connection := ResolveAIConnection(FConfig, FGlobal);
  AssertEquals('DeepSeek', Connection.Provider);
  AssertEquals('synthetic-legacy-deepseek', Connection.ApiKey);
  AssertEquals(Ord(asoProject), Ord(Connection.CredentialSource));
  AssertFalse(FPersistence.UpdatesPending);
  AssertFalse(FConfig.AICredentials.HasPendingChanges);
  AssertFalse(FConfig.HasKey(AICredentialProviderKey(acsCommon)));
  AssertFalse(FConfig.HasKey(AISettingConfigKey(aisModel)));
  AssertEquals('synthetic-legacy-deepseek', FConfig.ReadString(AI_LEGACY_COMMON_CREDENTIAL_KEY));
end;

procedure TAIEffectiveSettingsTests.LegacyPromptMigratesOnlyRealInstructions;
const
  Rule = 'Keep names together.';
var
  DefaultPrompt, Header: string;
  Context: IAIFlowContext;
begin
  Context := CreateAIFlowContext(FConfig);
  DefaultPrompt := GetFlowConfigById('association').BuildPromptFromConfig([
    AI_ASSOCIATION_CONFIG_KEY_USE_INDICES, False]);
  Header := LineEnding + LineEnding + '=== Additional Project-Specific Instructions ===' + LineEnding;
  FConfig.WriteString(LEGACY_PROMPT_KEY, StringReplace(DefaultPrompt, LineEnding, #10, [rfReplaceAll]));
  MigrateLegacyAISettings(FConfig);
  AssertEquals('', Context.GetProjectInfo(AI_ASSOCIATION_CONFIG_KEY_CUSTOM_INSTRUCTIONS));
  AssertEquals('', FConfig.ReadString(AI_ASSOCIATION_CONFIG_KEY_CUSTOM_INSTRUCTIONS));
  FConfig.WriteString(LEGACY_PROMPT_KEY, DefaultPrompt + Header + DEFAULT_ASSOCIATION_CUSTOM_INSTRUCTIONS);
  MigrateLegacyAISettings(FConfig);
  AssertEquals('', Context.GetProjectInfo(AI_ASSOCIATION_CONFIG_KEY_CUSTOM_INSTRUCTIONS));
  AssertEquals('', FConfig.ReadString(AI_ASSOCIATION_CONFIG_KEY_CUSTOM_INSTRUCTIONS));
  FConfig.WriteString(LEGACY_PROMPT_KEY, DefaultPrompt + Header + Rule);
  AssertEquals(Rule, Context.GetProjectInfo(AI_ASSOCIATION_CONFIG_KEY_CUSTOM_INSTRUCTIONS));
  MigrateLegacyAISettings(FConfig);
  AssertEquals(Rule, FConfig.ReadString(AI_ASSOCIATION_CONFIG_KEY_CUSTOM_INSTRUCTIONS));
end;

procedure TAIEffectiveSettingsTests.StoredTemplatesAreIgnoredBeforeOpeningOptions;
var
  Buffer: TVerseRenderBuffer;
  Flow: IAIVerseFlow;
  Messages: TLLMMessageArray;
begin
  SeedRawInfo(AI_ASSOCIATION_CONFIG_KEY_CUSTOM_INSTRUCTIONS, DEFAULT_ASSOCIATION_CUSTOM_INSTRUCTIONS);
  SeedRawInfo(AI_TRANSLATION_CONFIG_KEY_CUSTOM_INSTRUCTIONS, DEFAULT_TRANSLATION_CUSTOM_INSTRUCTIONS);
  Buffer := TVerseRenderBuffer.Create;
  try
    Buffer.LoadTexts('word word', 'palavra palavra');
    Flow := AssociationFlow;
    Messages := Flow.BuildMessages(Buffer.SourceVerse);
    AssertEquals(DEFAULT_ASSOCIATION_PROMPT, Messages[0].Content);
    Flow := GetFlowConfigById('translation').CreateFlowInstance(CreateAIFlowContext(FConfig));
    Messages := Flow.BuildMessages(Buffer.SourceVerse);
    AssertEquals(DEFAULT_TRANSLATION_PROMPT, Messages[0].Content);
    AssertEquals(DEFAULT_ASSOCIATION_CUSTOM_INSTRUCTIONS,
      FConfig.ReadString(AI_ASSOCIATION_CONFIG_KEY_CUSTOM_INSTRUCTIONS));
    AssertEquals(DEFAULT_TRANSLATION_CUSTOM_INSTRUCTIONS,
      FConfig.ReadString(AI_TRANSLATION_CONFIG_KEY_CUSTOM_INSTRUCTIONS));
  finally
    Buffer.Free;
  end;
end;

procedure TAIEffectiveSettingsTests.SavingLegacySettingsBindsProviderAndMigratesMetadata;
begin
  SeedRawInfo(AISettingLegacyKey(aisModel), 'deepseek-chat');
  SeedRawInfo(AISettingLegacyKey(aisMaxParallel), '3');
  SeedRawInfo(AI_LEGACY_COMMON_CREDENTIAL_KEY, 'synthetic-legacy-deepseek');
  MigrateLegacyAISettings(FConfig);
  AssertEquals('deepseek-chat', FConfig.ReadString(AISettingConfigKey(aisModel)));
  AssertEquals('3', FConfig.ReadString(AISettingConfigKey(aisMaxParallel)));
  AssertEquals('DeepSeek', FConfig.ReadString(AICredentialProviderKey(acsCommon)));
  FPersistence.Commit;
  FPersistence.Close;
  FPersistence.Open(FDirectory + 'first.ibiblia');
  AssertEquals('DeepSeek', FConfig.ReadString(AICredentialProviderKey(acsCommon)));
  AssertEquals('3', FConfig.ReadString(AISettingConfigKey(aisMaxParallel)));
end;

procedure TAIEffectiveSettingsTests.ProjectKeyOverridesGlobalUntilExplicitlyInherited;
var Draft: TAIProjectAISettings; Connection: TAIResolvedConnection;
begin
  SeedGlobalConnection;
  Draft := ReadProjectAISettings(FConfig);
  Draft.InheritApiKey := False;
  Draft.ApiKey := 'synthetic-project-openai';
  Draft.ApiKeyConfigured := True;
  Draft.ApiKeyProvider := 'OpenAI';
  StageProjectAISettings(FConfig, Draft);
  Connection := ResolveAIConnection(FConfig, FGlobal);
  AssertEquals('synthetic-project-openai', Connection.ApiKey);
  AssertEquals(Ord(asoProject), Ord(Connection.CredentialSource));
  Connection := ResolveAIConnection(FOtherConfig, FGlobal);
  AssertEquals('synthetic-global-openai', Connection.ApiKey);
  Draft := ReadProjectAISettings(FConfig);
  Draft.InheritApiKey := True;
  StageProjectAISettings(FConfig, Draft);
  Connection := ResolveAIConnection(FConfig, FGlobal);
  AssertEquals('synthetic-global-openai', Connection.ApiKey);
  AssertEquals(Ord(asoGlobal), Ord(Connection.CredentialSource));
end;

procedure TAIEffectiveSettingsTests.MissingSelectedProjectKeyNeverFallsBackToGlobal;
var Draft: TAIProjectAISettings;
begin
  SeedGlobalConnection;
  Draft := ReadProjectAISettings(FConfig);
  Draft.InheritApiKey := False;
  Draft.ApiKeyProvider := 'OpenAI';
  CheckConnectionBlocked(Draft);
end;

procedure TAIEffectiveSettingsTests.UnavailableProjectKeyNeverFallsBackToGlobal;
var Draft: TAIProjectAISettings; Connection: TAIResolvedConnection;
begin
  SeedRawInfo(AISettingConfigKey(aisModel), 'gpt-4o-mini');
  SeedRawInfo(AICredentialReferenceKey(acsCommon), NewAICredentialReference);
  SeedGlobalConnection;
  Draft := ReadProjectAISettings(FConfig);
  AssertTrue(Draft.ApiKeyConfigured);
  AssertFalse(Draft.InheritApiKey);
  AssertTrue(Draft.ApiKeyError <> '');
  CheckConnectionBlocked(Draft);
  Draft.InheritApiKey := True;
  Connection := ResolveAIConnection(Draft, FGlobal);
  AssertEquals('Explicit inheritance recovers from an unavailable reference',
    'synthetic-global-openai', Connection.ApiKey);
end;

procedure TAIEffectiveSettingsTests.ProjectProviderMismatchBlocksConnection;
var Draft: TAIProjectAISettings;
begin
  SeedGlobalConnection;
  Draft := ReadProjectAISettings(FConfig);
  Draft.Inherit[aisModel] := False;
  Draft.Values[aisModel] := 'gemini-1.5-flash';
  Draft.InheritApiKey := False;
  Draft.ApiKeyConfigured := True;
  Draft.ApiKey := 'synthetic-project-openai';
  Draft.ApiKeyProvider := 'OpenAI';
  CheckConnectionBlocked(Draft);
end;

procedure TAIEffectiveSettingsTests.UnknownProjectKeyProviderBlocksConnection;
var Draft: TAIProjectAISettings;
begin
  SeedGlobalConnection;
  Draft := ReadProjectAISettings(FConfig);
  Draft.InheritApiKey := False;
  Draft.ApiKeyConfigured := True;
  Draft.ApiKey := 'synthetic-project-unbound';
  CheckConnectionBlocked(Draft);
end;

procedure TAIEffectiveSettingsTests.ChangingInheritedProviderSelectsOnlyThatGlobalKey;
var Connection: TAIResolvedConnection;
begin
  SeedGlobalConnection;
  Connection := ResolveAIConnection(FConfig, FGlobal);
  AssertEquals('synthetic-global-openai', Connection.ApiKey);
  FGlobal.SetValue(aisModel, 'gemini-1.5-flash');
  Connection := ResolveAIConnection(FConfig, FGlobal);
  AssertEquals('Google', Connection.Provider);
  AssertEquals('synthetic-global-google', Connection.ApiKey);
  FGlobal.SetValue(aisModel, 'deepseek-chat');
  Connection := ResolveAIConnection(FConfig, FGlobal);
  AssertEquals('DeepSeek', Connection.Provider);
  AssertEquals('synthetic-global-deepseek', Connection.ApiKey);
end;

procedure TAIEffectiveSettingsTests.GlobalKeyDoesNotEnableAFlowOverride;
var Flow: IAIVerseFlow; Connection: TAIResolvedConnection;
begin
  SeedGlobalConnection;
  Flow := AssociationFlow;
  AssertEquals('', Flow.ModelOverride);
  AssertEquals('', Flow.ProviderOverride);
  AssertEquals('', Flow.ApiKeyOverride);
  Connection := ResolveAIConnection(FConfig, FGlobal, Flow, acsAssociation);
  AssertEquals('synthetic-global-openai', Connection.ApiKey);
  AssertEquals(Ord(asoGlobal), Ord(Connection.CredentialSource));
  AssertFalse(FPersistence.UpdatesPending);
end;

procedure TAIEffectiveSettingsTests.EnabledFlowKeyTakesPriorityOverProjectAndGlobal;
var Connection: TAIResolvedConnection;
begin
  SeedGlobalConnection;
  FConfig.WriteString(AISettingConfigKey(aisModel), 'gpt-4o-mini');
  FConfig.AICredentials.Stage(acsCommon, 'synthetic-project-openai');
  FConfig.WriteBoolean(GetFlowOverrideEnabledConfigKey('association'), True);
  FConfig.AICredentials.Stage(acsAssociation, 'synthetic-flow-openai');
  Connection := ResolveAIConnection(FConfig, FGlobal, AssociationFlow, acsAssociation);
  AssertEquals('synthetic-flow-openai', Connection.ApiKey);
  AssertEquals(Ord(asoFlow), Ord(Connection.CredentialSource));
end;

procedure TAIEffectiveSettingsTests.FlowChangingProviderUsesMatchingGlobalKey;
var Connection: TAIResolvedConnection;
begin
  SeedGlobalConnection;
  FConfig.WriteString(AISettingConfigKey(aisModel), 'gpt-4o-mini');
  FConfig.AICredentials.Stage(acsCommon, 'synthetic-project-openai');
  FConfig.WriteBoolean(GetFlowOverrideEnabledConfigKey('association'), True);
  FConfig.WriteString('ai.flow.association.provider', 'Google');
  FConfig.WriteString('ai.flow.association.model', 'gemini-1.5-flash');
  Connection := ResolveAIConnection(FConfig, FGlobal, AssociationFlow, acsAssociation);
  AssertEquals('Google', Connection.Provider);
  AssertEquals('gemini-1.5-flash', Connection.Model);
  AssertEquals('synthetic-global-google', Connection.ApiKey);
  AssertEquals(Ord(asoFlow), Ord(Connection.ModelSource));
  AssertEquals(Ord(asoGlobal), Ord(Connection.CredentialSource));
end;

procedure TAIEffectiveSettingsTests.FlowKeyWithDifferentBoundProviderIsBlocked;
var Failed: Boolean;
begin
  SeedGlobalConnection;
  FConfig.WriteBoolean(GetFlowOverrideEnabledConfigKey('association'), True);
  FConfig.WriteString('ai.flow.association.provider', 'Google');
  FConfig.WriteString('ai.flow.association.model', 'gemini-1.5-flash');
  FConfig.AICredentials.Stage(acsAssociation, 'synthetic-flow-openai');
  FConfig.WriteString(AICredentialProviderKey(acsAssociation), 'OpenAI');
  Failed := False;
  try
    ResolveAIConnection(FConfig, FGlobal, AssociationFlow, acsAssociation);
  except
    on E: EAICredentialError do Failed := True;
  end;
  AssertTrue('A scoped key must remain bound to its original provider', Failed);
end;

procedure TAIEffectiveSettingsTests.OperationSnapshotSurvivesLaterGlobalChanges;
var
  Started, Later: TAICommonSettings;
  StartedConnection, LaterConnection: TAIResolvedConnection;
begin
  SeedGlobalConnection;
  FGlobal.SetValue(aisMaxParallel, '4');
  FGlobal.SetValue(aisAutoSaveInterval, '12');
  Started := ResolveCommonAISettings(FConfig, FGlobal);
  StartedConnection := ResolveAIConnection(FConfig, FGlobal);
  FGlobal.SetValue(aisModel, 'deepseek-chat');
  FGlobal.SetValue(aisMaxParallel, '9');
  FGlobal.SetValue(aisAutoSaveInterval, '2');
  FGlobal.StageCredential('OpenAI', 'synthetic-updated-openai');
  Later := ResolveCommonAISettings(FConfig, FGlobal);
  LaterConnection := ResolveAIConnection(FConfig, FGlobal);
  AssertEquals(4, Started.MaxParallel);
  AssertEquals(12, Started.AutoSaveInterval);
  AssertEquals('gpt-4o-mini', StartedConnection.Model);
  AssertEquals('synthetic-global-openai', StartedConnection.ApiKey);
  AssertEquals(9, Later.MaxParallel);
  AssertEquals(2, Later.AutoSaveInterval);
  AssertEquals('deepseek-chat', LaterConnection.Model);
  AssertEquals('synthetic-global-deepseek', LaterConnection.ApiKey);
end;

procedure TAIEffectiveSettingsTests.DraftEditsAreTestableWithoutChangingTheProject;
var Draft: TAIProjectAISettings; Connection: TAIResolvedConnection;
begin
  SeedGlobalConnection;
  Draft := ReadProjectAISettings(FConfig);
  Draft.Inherit[aisModel] := False;
  Draft.Values[aisModel] := 'deepseek-chat';
  Draft.InheritApiKey := False;
  Draft.ApiKeyConfigured := True;
  Draft.ApiKey := 'synthetic-unsaved-draft-key';
  Draft.ApiKeyProvider := 'DeepSeek';
  Connection := ResolveAIConnection(Draft, FGlobal);
  AssertEquals('deepseek-chat', Connection.Model);
  AssertEquals('synthetic-unsaved-draft-key', Connection.ApiKey);
  AssertFalse(FPersistence.UpdatesPending);
  AssertFalse(FConfig.AICredentials.HasPendingChanges);
  Connection := ResolveAIConnection(FConfig, FGlobal);
  AssertEquals('gpt-4o-mini', Connection.Model);
  AssertEquals('synthetic-global-openai', Connection.ApiKey);
end;

procedure TAIEffectiveSettingsTests.InvalidExecutionParametersAreRejected;
const InvalidValues: array[0..2] of string = ('0', '-1', 'not-a-number');
var Draft: TAIProjectAISettings; I: Integer; Failed: Boolean;
begin
  Draft := ReadProjectAISettings(FConfig);
  Draft.Inherit[aisMaxParallel] := False;
  for I := Low(InvalidValues) to High(InvalidValues) do
  begin
    Draft.Values[aisMaxParallel] := InvalidValues[I];
    Failed := False;
    try
      ResolveCommonAISettings(Draft, FGlobal);
    except
      on E: EAICredentialError do Failed := True;
    end;
    AssertTrue('Invalid parallelism must not reach worker creation', Failed);
  end;
end;

procedure TAIEffectiveSettingsTests.NonpositiveAutoSaveIntervalRemainsSupported;
var Draft: TAIProjectAISettings; Common: TAICommonSettings;
begin
  Draft := ReadProjectAISettings(FConfig);
  Draft.Inherit[aisAutoSaveInterval] := False;
  Draft.Values[aisAutoSaveInterval] := '0';
  Common := ResolveCommonAISettings(Draft, FGlobal);
  AssertEquals(0, Common.AutoSaveInterval);
  Draft.Values[aisAutoSaveInterval] := '-1';
  Common := ResolveCommonAISettings(Draft, FGlobal);
  AssertEquals(-1, Common.AutoSaveInterval);
end;

procedure TAIEffectiveSettingsTests.ChatGPTPlanBlocksUnlistedModelsAndStaleSessions;
var C, Plan: TAIResolvedConnection; Draft: TAIProjectAISettings; List: TStringList;
begin
  SeedGlobalConnection;
  FGlobal.SetValue(aisProvider,ChatGPTProviderId);
  FGlobal.SetValue(aisModel,'gpt-4o-mini');
  Draft := ReadProjectAISettings(FConfig);
  List := TStringList.Create;
  try
    List.Add('another-model');
    ActivateChatGPTSession('session-A','test A',IncHour(LocalTimeToUniversal(Now)),List,List);
    CheckConnectionBlocked(Draft);
    List.Add('gpt-4o-mini');
    UpdateChatGPTModels('session-A',List,List);
    C := ResolveDraftAIConnection(Draft,FGlobal,'','another-model','unused-key','OpenAI');
    AssertEquals(ChatGPTProviderId,C.Provider);
    AssertEquals('',C.ApiKey);
    AssertEquals('another-model',C.Model);
    Plan := C;
    CheckAIConnectionSession(Plan);
    C := ResolveDraftAIConnection(Draft,FGlobal,'OpenAI','gpt-4o-mini','explicit-api','OpenAI');
    AssertTrue(C.OverridesChatGPTPlan);
    AssertEquals('explicit-api',C.ApiKey);
    List.Delete(1);
    ActivateChatGPTSession('session-B','test B',IncHour(LocalTimeToUniversal(Now)),List,List);
    CheckAIConnectionSession(C);
    try
      CheckAIConnectionSession(Plan);
      Fail('A queued request must not use a different account with the same model.');
    except on E: EAICredentialError do AssertTrue(E.Message <> '') end;
    List.Add('gpt-4o-mini');
    try
      UpdateChatGPTModels('session-A',List,List);
      Fail('An old request may not overwrite another account');
    except on E: EAICredentialError do AssertTrue(E.Message <> '') end;
    CheckConnectionBlocked(Draft);
    AssertFalse(ChatGPTModelAvailable('gpt-4o-mini'));
    AssertEquals('session-B',ChatGPTAccessTokenFor('another-model'));
    try
      ActivateChatGPTSession('expired','expired',IncHour(LocalTimeToUniversal(Now),-1),List,List);
      Fail('An expired token must be rejected');
    except on E: EAICredentialError do AssertTrue(E.Message <> '') end;
    AssertEquals('test B',ChatGPTAccount);
  finally
    ClearChatGPTSession;
    List.Free;
  end;
end;

procedure TAIEffectiveSettingsTests.ChatGPTPlanIgnoresDormantKeysFromAnotherComputer;
var List: TStringList; C: TAIResolvedConnection; Ref: string;
begin
  Ref := NewAICredentialReference;
  SeedRawInfo(AICredentialReferenceKey(acsAssociation),Ref);
  FConfig.WriteString(AICredentialProviderKey(acsAssociation),'OpenAI');
  FConfig.WriteString(AISettingConfigKey(aisProvider),ChatGPTProviderId);
  FConfig.WriteString(AISettingConfigKey(aisModel),'plan-model');
  FConfig.WriteBoolean(GetFlowOverrideEnabledConfigKey('association'),True);
  FConfig.WriteString(AI_ASSOCIATION_CONFIG_KEY_PROVIDER,AI_INHERIT_PROJECT_PROVIDER);
  List := TStringList.Create;
  try
    List.Add('plan-model');
    ActivateChatGPTSession('synthetic','example',IncHour(LocalTimeToUniversal(Now)),List,List);
    C := ResolveAIConnection(FConfig,FGlobal,AssociationFlow,acsAssociation);
    AssertEquals(ChatGPTProviderId,C.Provider);
    AssertEquals('',C.ApiKey);
    AssertEquals(Ref,FConfig.ReadString(AICredentialReferenceKey(acsAssociation)));
  finally
    ClearChatGPTSession;
    List.Free;
  end;
end;

procedure TAIEffectiveSettingsTests.ChatGPTPlanRestrictsBatchAndRetries;
var List: TStringList; WorkItems: TAIBatchWorkItemList; Data: TVerseData;
  Orchestrator: TAIBatchOrchestrator; Preparation: TAIBatchPreparation;
begin
  FGlobal.SetValue(aisProvider,ChatGPTProviderId);
  FGlobal.SetValue(aisModel,'plan-model');
  FGlobal.SetValue(aisMaxRetries,'7');
  List := TStringList.Create;
  WorkItems := TAIBatchWorkItemList.Create;
  Orchestrator := TAIBatchOrchestrator.Create(FConfig,nil,FGlobal);
  try
    List.Add('plan-model');
    ActivateChatGPTSession('synthetic','example',IncHour(LocalTimeToUniversal(Now)),List,List);
    Data := Default(TVerseData);
    Data.ReferenceID := '1,1,1';
    Data.OriginalText := 'source';
    Data.TranslatedText := 'translation';
    WorkItems.AddItem(TAIBatchWorkItem.Create(1,Data));
    Preparation := Orchestrator.PrepareBatch('association',WorkItems,8);
    try
      AssertTrue(Assigned(Preparation.Manager));
      AssertEquals(1,Preparation.Manager.MaxRetries);
      AssertTrue(Preparation.Manager.IsStopped);
    finally
      Preparation.Manager.Free;
    end;
    Data.ReferenceID := '1,1,2';
    WorkItems.AddItem(TAIBatchWorkItem.Create(1,Data));
    Preparation := Orchestrator.PrepareBatch('association',WorkItems,8);
    try
      AssertTrue(Assigned(Preparation.Manager));
      AssertEquals(2,WorkItems.Count);
      AssertEquals(1,Preparation.Manager.MaxRetries);
      AssertEquals(0,Preparation.Manager.AutoSaveInterval);
    finally
      Preparation.Manager.Free;
    end;
  finally
    Orchestrator.Free;
    WorkItems.Free;
    List.Free;
    ClearChatGPTSession;
  end;
end;

type
  TAssociationPromptProbe = record
    Cancel, SwitchAccount, OverridesPlan: Boolean;
    ChoiceCount, SelectionCount, ExtraPrompts, ConfirmedCount: Integer;
    Scope, ConfirmedProvider, ConfirmedModel: string;
    Usage: TAssociationBatchUsage;
  end;

var
  PromptProbe: TAssociationPromptProbe;

procedure SelectBatchAccount(const Account: string);
var Models: TStringList;
begin
  Models := TStringList.Create;
  try
    Models.Add('plan-model');
    Models.Add('flow-model');
    ActivateChatGPTSession('synthetic-session',Account,IncHour(LocalTimeToUniversal(Now)),
      Models,Models,'test-batch-' + Account);
  finally
    Models.Free;
  end;
end;

function ChooseCompletion(const Scope: string; Items: TAIBatchWorkItemList;
  const Usage: TAssociationBatchUsage; out Mode: TAssociationBatchMode): Boolean;
begin
  Inc(PromptProbe.ChoiceCount);
  PromptProbe.Scope := Scope;
  PromptProbe.SelectionCount := Items.Count;
  PromptProbe.Usage := Usage;
  if PromptProbe.SwitchAccount then SelectBatchAccount('other');
  Mode := abmComplete;
  Result := not PromptProbe.Cancel;
end;

function DeclineExtraPrompt(const Provider, Model: string; OverridesPlan: Boolean;
  VerseCount: Integer): Boolean;
begin
  Inc(PromptProbe.ExtraPrompts);
  PromptProbe.ConfirmedProvider := Provider;
  PromptProbe.ConfirmedModel := Model;
  PromptProbe.OverridesPlan := OverridesPlan;
  PromptProbe.ConfirmedCount := VerseCount;
  Result := False;
end;

procedure TAIEffectiveSettingsTests.SetUpAssociationChoice;
var Data: TVerseData;
begin
  PromptProbe := Default(TAssociationPromptProbe);
  FBatchOrchestrator := TAIBatchOrchestrator.Create(FConfig,nil,FGlobal);
  FBatchOrchestrator.ChooseAssociation := @ChooseCompletion;
  FBatchOrchestrator.ConfirmUsage := @DeclineExtraPrompt;
  SelectBatchAccount('example');
  ResumeChatGPTUsage;
  FGlobal.SetValue(aisProvider,ChatGPTProviderId);
  FGlobal.SetValue(aisModel,'plan-model');
  FConfig.WriteBoolean(GetFlowOverrideEnabledConfigKey('association'),True);
  FConfig.WriteString(AI_ASSOCIATION_CONFIG_KEY_MODEL,'flow-model');

  FBatchItems := TAIBatchWorkItemList.Create;
  Data := Default(TVerseData);
  Data.OriginalText := 'one two';
  Data.TranslatedText := 'um dois';
  Data.ReferenceID := '1,1,1';
  FBatchItems.AddItem(TAIBatchWorkItem.Create(1,Data));
  Data.ReferenceID := '1,1,2';
  Data.Associations := '<par a="0" b="0">';
  FBatchItems.AddItem(TAIBatchWorkItem.Create(1,Data));
  Data.ReferenceID := '1,1,3';
  Data.Associations := Data.Associations + '<par a="2" b="2">';
  FBatchItems.AddItem(TAIBatchWorkItem.Create(1,Data));
end;

procedure TAIEffectiveSettingsTests.PrepareAssociationChoice;
begin
  FPreparation := FBatchOrchestrator.PrepareBatch('association',FBatchItems,8,
    abmUnassociated,'Gen 1');
  AssertEquals(1,PromptProbe.ChoiceCount);
  AssertEquals('Gen 1',PromptProbe.Scope);
  AssertEquals(3,PromptProbe.SelectionCount);
end;

procedure TAIEffectiveSettingsTests.AssociationChoiceConfirmsPlanOnceUsingTheEffectiveModel;
begin
  SetUpAssociationChoice;
  PrepareAssociationChoice;
  AssertTrue(PromptProbe.Usage.IsPlan);
  AssertEquals('example',PromptProbe.Usage.Account);
  AssertEquals('flow-model',PromptProbe.Usage.Model);
  AssertEquals(0,PromptProbe.ExtraPrompts);
  AssertEquals(Ord(abmComplete),Ord(FPreparation.AssociationMode));
  AssertEquals(1,FPreparation.SkippedCount);
  AssertEquals(2,FBatchItems.Count);
  AssertEquals('1,1,2',FBatchItems[1].VerseData.ReferenceID);
  AssertTrue(Assigned(FPreparation.Manager));
  AssertEquals('flow-model',FPreparation.Manager.PlanModel);
  AssertEquals('test-batch-example',FPreparation.Manager.PlanAccountID);
  AssertTrue(FPreparation.Manager.IsStopped);
end;

procedure TAIEffectiveSettingsTests.CancellingAssociationChoiceDoesNotFilterOrStartTheBatch;
begin
  SetUpAssociationChoice;
  PromptProbe.Cancel := True;
  PrepareAssociationChoice;
  AssertEquals(3,FBatchItems.Count);
  AssertFalse(Assigned(FPreparation.Manager));
  AssertEquals(0,PromptProbe.ExtraPrompts);
end;

procedure TAIEffectiveSettingsTests.AssociationChoiceCannotAuthorizeAnotherAccount;
begin
  SetUpAssociationChoice;
  PromptProbe.SwitchAccount := True;
  try
    PrepareAssociationChoice;
    Fail('Changing accounts during the dialog must invalidate the original consent.');
  except
    on E: EAICredentialError do AssertTrue(E.Message <> '');
  end;
  AssertEquals(1,PromptProbe.ChoiceCount);
  AssertEquals('example',PromptProbe.Usage.Account);
  AssertEquals('other',ChatGPTAccount);
  AssertFalse(Assigned(FPreparation.Manager));
end;

procedure TAIEffectiveSettingsTests.AssociationChoiceKeepsAPIOverrideConfirmation;
begin
  SetUpAssociationChoice;
  FGlobal.StageCredential('OpenAI','synthetic-api-key');
  FConfig.WriteString(AI_ASSOCIATION_CONFIG_KEY_PROVIDER,'OpenAI');
  FConfig.WriteString(AI_ASSOCIATION_CONFIG_KEY_MODEL,'gpt-4o-mini');
  PrepareAssociationChoice;
  AssertFalse(PromptProbe.Usage.IsPlan);
  AssertEquals('',PromptProbe.Usage.Account);
  AssertEquals('OpenAI',PromptProbe.Usage.Provider);
  AssertEquals('gpt-4o-mini',PromptProbe.Usage.Model);
  AssertEquals(1,PromptProbe.ExtraPrompts);
  AssertTrue(PromptProbe.OverridesPlan);
  AssertEquals('OpenAI',PromptProbe.ConfirmedProvider);
  AssertEquals('gpt-4o-mini',PromptProbe.ConfirmedModel);
  AssertEquals(2,PromptProbe.ConfirmedCount);
  AssertFalse(Assigned(FPreparation.Manager));
end;

{$IFDEF MSWINDOWS}
procedure TAIEffectiveSettingsTests.AssociationChoiceDoesNotSilentlyResumePlanUsage;
var Guard: TChatGPTUsageGuard;
begin
  SetUpAssociationChoice;
  Guard := TChatGPTUsageGuard.Create(ChatGPTSessionVersion);
  try
    Guard.Pause;
  finally
    Guard.Free;
  end;
  PrepareAssociationChoice;
  AssertEquals(1,PromptProbe.ExtraPrompts);
  AssertFalse(PromptProbe.OverridesPlan);
  AssertEquals(ChatGPTProviderId,PromptProbe.ConfirmedProvider);
  AssertEquals(2,PromptProbe.ConfirmedCount);
  AssertTrue(ChatGPTUsagePaused);
  AssertFalse(Assigned(FPreparation.Manager));
end;
{$ENDIF}

procedure TAIEffectiveSettingsTests.BatchPreparationFreezesResolvedExecutionSettings;
var
  Orchestrator: TAIBatchOrchestrator;
  WorkItems: TAIBatchWorkItemList;
  Data: TVerseData;
  Preparation: TAIBatchPreparation;
begin
  SeedGlobalConnection;
  FGlobal.SetValue(aisMaxParallel, '4');
  FGlobal.SetValue(aisMaxRetries, '5');
  FGlobal.SetValue(aisRetryDelay, '250');
  FGlobal.SetValue(aisAutoSaveInterval, '12');
  Data := Default(TVerseData);
  Data.ReferenceID := '1,1,1';
  Data.ReferenceName := 'Gen 1:1';
  Data.OriginalText := 'source';
  Data.TranslatedText := 'destination';
  WorkItems := TAIBatchWorkItemList.Create;
  Orchestrator := TAIBatchOrchestrator.Create(FConfig, nil, FGlobal);
  try
    WorkItems.AddItem(TAIBatchWorkItem.Create(1, Data));
    Preparation := Orchestrator.PrepareBatch('association', WorkItems, 0);
    try
      AssertTrue(Assigned(Preparation.Manager));
      AssertEquals(5, Preparation.Manager.MaxRetries);
      AssertEquals(250, Preparation.Manager.RetryBaseDelay);
      AssertEquals(12, Preparation.Manager.AutoSaveInterval);
      FGlobal.SetValue(aisMaxRetries, '1');
      FGlobal.SetValue(aisRetryDelay, '50');
      FGlobal.SetValue(aisAutoSaveInterval, '0');
      AssertEquals(5, Preparation.Manager.MaxRetries);
      AssertEquals(250, Preparation.Manager.RetryBaseDelay);
      AssertEquals(12, Preparation.Manager.AutoSaveInterval);
      AssertTrue('Preparation must not start requests', Preparation.Manager.IsStopped);
    finally
      Preparation.Manager.Free;
    end;
  finally
    Orchestrator.Free;
    WorkItems.Free;
  end;
end;

initialization
  RegisterTest(TAIEffectiveSettingsTests);

end.
