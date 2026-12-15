unit ai_effective_settings;

{$mode objfpc}{$H+}

interface

uses
  SysUtils, ai_settings_types, ai_global_settings, ai_credential_store,
  project_config, ai_flows, ai_providers;

type
  TAIProjectAISettings = record
    Values: TAISettingValues;
    Inherit: array[TAICommonSetting] of Boolean;
    ApiKey: string;
    InheritApiKey, ApiKeyConfigured: Boolean;
    ApiKeyError, ApiKeyProvider: string;
    ProjectAssociationEfforts, FlowAssociationEfforts: string;
  end;

  TAICommonSettings = record
    Model, Provider: string;
    MaxParallel, MaxRetries, RetryDelay, AutoSaveInterval: Integer;
    Sources: TAISettingSources;
  end;

  TAIResolvedConnection = record
    Provider, Model, ApiKey: string;
    Definition: TAIProviderDefinition;
    UseResponses, UseNativeJSON: Boolean;
    OverridesChatGPTPlan: Boolean;
    ChatGPTVersion: Int64;
    ProviderSource, ModelSource, CredentialSource: TAISettingSource;
    AssociationEfforts: array[Boolean] of string;
  end;

procedure CheckAIConnectionSession(const Connection: TAIResolvedConnection);
function ReadProjectAISettings(Config: TProjectConfig): TAIProjectAISettings;
procedure StageProjectAISettings(Config: TProjectConfig;
  const Draft: TAIProjectAISettings);
procedure StageRankedAssociationEffort(var Draft: TAIProjectAISettings;
  Global: TAIGlobalSettings; Source: TAISettingSource;
  const Connection: TAIResolvedConnection; const Model, Effort: string; Complete: Boolean);
procedure ValidateAISettingValues(const Values: TAISettingValues);
function ResolveCommonAISettings(const Draft: TAIProjectAISettings;
  Global: TAIGlobalSettings): TAICommonSettings; overload;
function ResolveCommonAISettings(Config: TProjectConfig;
  Global: TAIGlobalSettings = nil): TAICommonSettings; overload;
function ResolveDraftAIConnection(const Draft: TAIProjectAISettings; Global: TAIGlobalSettings;
  const FlowProvider, FlowModel, FlowKey, FlowKeyProvider: string;
  RequireModel: Boolean = True; Scope: TAICredentialScope = acsCommon): TAIResolvedConnection;
function ConnectionForModel(const Connection: TAIResolvedConnection;
  const Model: string): TAIResolvedConnection;
procedure ResolveAssociationEfforts(var Connection: TAIResolvedConnection;
  const Draft: TAIProjectAISettings; Global: TAIGlobalSettings; Scope: TAICredentialScope);
function ResolveAIConnection(const Draft: TAIProjectAISettings;
  Global: TAIGlobalSettings): TAIResolvedConnection; overload;
function ResolveAIConnection(Config: TProjectConfig; Global: TAIGlobalSettings = nil;
  Flow: IAIVerseFlow = nil; Scope: TAICredentialScope = acsCommon): TAIResolvedConnection; overload;
function ProjectCredentialProvider(Config: TProjectConfig;
  Scope: TAICredentialScope; const CommonModel: string): string;
procedure BindProjectAICredentials(Config: TProjectConfig);
procedure MigrateLegacyAISettings(Config: TProjectConfig);

implementation

uses Classes, ai_flow_config, ai_association_flow, llmclient, ai_chatgpt_session, sha1;

const
  ProjectAssociationEffortsKey = 'ai.common.association_efforts';
  FlowAssociationEffortsKey = 'ai.flow.association.efforts';

resourcestring
  SAIConfigurationMissing = 'Configure the AI model and API key in LLM Options before processing.';
  SAIProjectKeyMissing = 'The project API key is unavailable. Configure it in LLM Options or explicitly choose the global default.';
  SAICredentialProviderMismatch = 'The configured API key belongs to a different provider. Configure a key for %s or choose the global default.';
  SAIInvalidParameter = 'Invalid AI setting: %s.';
  SAIUnsupportedProvider = 'The selected AI provider is not supported.';
  SAIUnboundCredential = 'The provider of this project API key is unknown. Re-enter the key for the selected provider or choose the global default.';

function IsTrue(const Value: string): Boolean;
begin
  Result := SameText(Trim(Value), 'true') or (Trim(Value) = '1') or
    SameText(Trim(Value), 'yes');
end;

function ReadLocalValue(Config: TProjectConfig; Setting: TAICommonSetting): string;
begin
  Result := '';
  if not Assigned(Config) then Exit;
  Result := Trim(Config.ReadString(AISettingConfigKey(Setting)));
  if Result = '' then
    Result := Trim(Config.ReadString(AISettingLegacyKey(Setting)));
end;

function ProjectCredentialProvider(Config: TProjectConfig;
  Scope: TAICredentialScope; const CommonModel: string): string;
var Prefix, Model, ExplicitProvider: string;
begin
  Result := '';
  if not Assigned(Config) then Exit;
  ExplicitProvider := Trim(Config.ReadString(AICredentialProviderKey(Scope)));
  if ExplicitProvider <> '' then
  begin
    Result := CanonicalAIProvider(ExplicitProvider);
    if Result = '' then raise EAICredentialError.Create(SAIUnsupportedProvider);
    Exit;
  end;
  Model := ReadLocalValue(Config, aisModel);
  if Model = '' then Model := CommonModel;
  if Scope <> acsCommon then
  begin
    if Scope = acsAssociation then Prefix := 'ai.flow.association.'
    else Prefix := 'ai.flow.translation.';
    ExplicitProvider := Trim(Config.ReadString(Prefix + 'provider'));
    if ExplicitProvider <> '' then
    begin
      if ExplicitProvider = AI_INHERIT_PROJECT_PROVIDER then Exit('');
      Result := CanonicalAIProvider(ExplicitProvider);
      if Result = '' then raise EAICredentialError.Create(SAIUnsupportedProvider);
      Exit;
    end;
    if Trim(Config.ReadString(Prefix + 'model')) <> '' then
      Exit(AIProviderForModel(Config.ReadString(Prefix + 'model')));
  end;
  ExplicitProvider := ReadLocalValue(Config, aisProvider);
  if ExplicitProvider <> '' then Result := CanonicalAIProvider(ExplicitProvider)
  else Result := AIProviderForModel(Model);
end;

function ReadProjectAISettings(Config: TProjectConfig): TAIProjectAISettings;
var Setting: TAICommonSetting; Flag: string;
begin
  Result := Default(TAIProjectAISettings);
  for Setting in TAICommonSetting do
  begin
    Result.Values[Setting] := ReadLocalValue(Config, Setting);
    Flag := '';
    if Assigned(Config) then Flag := Config.ReadString(AISettingInheritanceKey(Setting));
    if Flag = '' then Result.Inherit[Setting] := Result.Values[Setting] = ''
    else Result.Inherit[Setting] := IsTrue(Flag);
  end;
  Result.Inherit[aisProvider] := Result.Inherit[aisModel];
  Result.InheritApiKey := True;
  if not Assigned(Config) then Exit;
  Result.ProjectAssociationEfforts := Config.ReadString(ProjectAssociationEffortsKey);
  Result.FlowAssociationEfforts := Config.ReadString(FlowAssociationEffortsKey);
  Result.ApiKeyConfigured := Config.AICredentials.HasConfiguredCredential(acsCommon);
  Flag := Config.ReadString(AI_KEY_INHERIT_CONFIG);
  if Flag = '' then Result.InheritApiKey := not Result.ApiKeyConfigured
  else Result.InheritApiKey := IsTrue(Flag);
  Config.AICredentials.TryResolve(acsCommon, Result.ApiKey, Result.ApiKeyError);
  try
    Result.ApiKeyProvider := ProjectCredentialProvider(Config, acsCommon,
      Result.Values[aisModel]);
  except
    on E: EAICredentialError do Result.ApiKeyError := E.Message;
  end;
end;

procedure ValidateAISettingValues(const Values: TAISettingValues);
var Setting: TAICommonSetting; Value: Integer;
begin
  for Setting in TAICommonSetting do
  begin
    if (Setting in [aisModel, aisProvider]) or (Trim(Values[Setting]) = '') then Continue;
    if not TryStrToInt(Trim(Values[Setting]), Value) then
      raise EAICredentialError.CreateFmt(SAIInvalidParameter, [AISettingConfigKey(Setting)]);
    if ((Setting = aisMaxParallel) and (Value <= 0)) or
       ((Setting in [aisMaxRetries, aisRetryDelay]) and (Value < 0)) then
      raise EAICredentialError.CreateFmt(SAIInvalidParameter, [AISettingConfigKey(Setting)]);
  end;
end;

function ResolveCommonAISettings(const Draft: TAIProjectAISettings;
  Global: TAIGlobalSettings): TAICommonSettings;
var Setting: TAICommonSetting; Values: TAISettingValues; OwnGlobal: Boolean;
begin
  OwnGlobal := not Assigned(Global);
  if OwnGlobal then Global := TAIGlobalSettings.Create;
  try
    Result := Default(TAICommonSettings);
    for Setting in TAICommonSetting do
    begin
      Values[Setting] := '';
      if ((Setting = aisProvider) and not Draft.Inherit[aisModel]) or
         ((Setting <> aisProvider) and not Draft.Inherit[Setting]) then
      begin
        Values[Setting] := Trim(Draft.Values[Setting]);
        Result.Sources[Setting] := asoProject;
      end
      else
      begin
        Values[Setting] := Trim(Global.ReadValue(Setting));
        Result.Sources[Setting] := asoGlobal;
        if Values[Setting] = '' then
        begin
          Values[Setting] := AISettingDefault(Setting);
          Result.Sources[Setting] := asoDefault;
        end;
      end;
      if not (Setting in [aisModel, aisProvider]) and (Values[Setting] = '') then
        raise EAICredentialError.CreateFmt(SAIInvalidParameter, [AISettingConfigKey(Setting)]);
    end;
    ValidateAISettingValues(Values);
    Result.Model := Values[aisModel];
    Result.Provider := Values[aisProvider];
    if Result.Provider = '' then
    begin
      Result.Provider := AIProviderForModel(Result.Model);
      Result.Sources[aisProvider] := Result.Sources[aisModel];
    end;
    Result.MaxParallel := StrToInt(Values[aisMaxParallel]);
    Result.MaxRetries := StrToInt(Values[aisMaxRetries]);
    Result.RetryDelay := StrToInt(Values[aisRetryDelay]);
    Result.AutoSaveInterval := StrToInt(Values[aisAutoSaveInterval]);
  finally
    if OwnGlobal then Global.Free;
  end;
end;

function ResolveCommonAISettings(Config: TProjectConfig;
  Global: TAIGlobalSettings): TAICommonSettings;
begin
  Result := ResolveCommonAISettings(ReadProjectAISettings(Config), Global);
end;

function RouteToResponses(const Definition: TAIProviderDefinition; const Model: string): Boolean;
var Known: TStringList; ModelName: string;
begin
  Result := Definition.Protocol = appOpenAIResponses;
  if not Result or not SameText(Definition.Id, 'OpenAI') then Exit;
  { Preserve Chat Completions for older registered deployments. New OpenAI
    generations and unlisted identifiers use the Responses API. }
  ModelName := LowerCase(Model);
  if (Pos('gpt-4', ModelName) = 1) or (Pos('gpt-3', ModelName) = 1) or
     (Pos('o1', ModelName) = 1) or (Pos('o3', ModelName) = 1) then Exit(False);
  if Pos('gpt-', ModelName) = 1 then Exit;
  Known := TStringList.Create;
  try
    FillSupportedModelNames(Known, 'OpenAI');
    Result := Known.IndexOf(Model) < 0;
  finally
    Known.Free;
  end;
end;

procedure CheckAIConnectionSession(const Connection: TAIResolvedConnection);
begin
  if UsesChatGPTPlan(Connection.Provider) then
    CheckChatGPTSession(Connection.ChatGPTVersion);
end;

procedure ResolveModelOptions(var Connection: TAIResolvedConnection);
begin
  if UsesChatGPTPlan(Connection.Provider) then
  begin
    Connection.UseResponses := True;
    Connection.UseNativeJSON := False;
    Exit;
  end;
  Connection.UseResponses := RouteToResponses(Connection.Definition, Connection.Model);
  Connection.UseNativeJSON := Connection.Definition.IsBuiltin and
    GetModelInfo(Connection.Provider, Connection.Model).SupportsStructOutput;
end;

function ConnectionForModel(const Connection: TAIResolvedConnection;
  const Model: string): TAIResolvedConnection;
begin
  Result := Connection;
  Result.Model := Trim(Model);
  if Result.Model = '' then raise EAICredentialError.Create(SAIConfigurationMissing);
  if Result.Model <> Connection.Model then
  begin
    Result.AssociationEfforts[False] := '';
    Result.AssociationEfforts[True] := '';
  end;
  ResolveModelOptions(Result);
end;

function EffortPreferenceId(const Connection: TAIResolvedConnection;
  const Model: string): string;
var Identity, Account: string;
begin
  if Model = '' then Exit('');
  Identity := 'association' + #0 + Connection.Provider + #0 + Model;
  if UsesChatGPTPlan(Connection.Provider) then
  begin
    Account := ChatGPTSessionClient;
    if Account = '' then Exit('');
    Identity := Identity + #0 + Account;
  end;
  Result := SHA1Print(SHA1String(Identity));
end;

function EffortKey(const Id: string; Complete: Boolean): string;
begin
  if Complete then Result := 'complete.' + Id else Result := 'new.' + Id;
end;

procedure StageRankedAssociationEffort(var Draft: TAIProjectAISettings;
  Global: TAIGlobalSettings; Source: TAISettingSource;
  const Connection: TAIResolvedConnection; const Model, Effort: string; Complete: Boolean);
var Key: string; Choices: TStringList;
begin
  if (Effort = '') or not SupportsAssociationEffort(Connection.Provider, Model, Effort) then Exit;
  Key := EffortPreferenceId(Connection, Model);
  if Key = '' then Exit;
  Key := EffortKey(Key, Complete);
  if Source = asoGlobal then
  begin
    Global.StageAssociationEffort(Key, Effort);
    Exit;
  end;
  Choices := TStringList.Create;
  try
    if Source = asoFlow then Choices.CommaText := Draft.FlowAssociationEfforts
    else Choices.CommaText := Draft.ProjectAssociationEfforts;
    Choices.Values[Key] := Effort;
    if Source = asoFlow then Draft.FlowAssociationEfforts := Choices.CommaText
    else Draft.ProjectAssociationEfforts := Choices.CommaText;
  finally
    Choices.Free;
  end;
end;

procedure ResolveAssociationEfforts(var Connection: TAIResolvedConnection;
  const Draft: TAIProjectAISettings; Global: TAIGlobalSettings; Scope: TAICredentialScope);
var Id, Key, Effort: string; Complete: Boolean; Choices: TStringList;
  function Lookup(const Encoded: string): string;
  begin
    if Encoded = '' then Exit('');
    Choices.CommaText := Encoded;
    Result := Choices.Values[Key];
  end;
begin
  if Scope = acsTranslation then Exit;
  Id := EffortPreferenceId(Connection, Connection.Model);
  if Id = '' then Exit;
  Choices := TStringList.Create;
  try
    // Each modality inherits independently, only for the same provider and model.
    for Complete := False to True do
    begin
      Key := EffortKey(Id, Complete);
      Effort := '';
      if (Scope = acsAssociation) and (Connection.ModelSource = asoFlow) then
        Effort := Lookup(Draft.FlowAssociationEfforts);
      if (Effort = '') and not Draft.Inherit[aisModel] then
        Effort := Lookup(Draft.ProjectAssociationEfforts);
      if Effort = '' then Effort := Global.ReadAssociationEffort(Key);
      if (Effort <> '') and SupportsAssociationEffort(Connection.Provider, Connection.Model, Effort) then
        Connection.AssociationEfforts[Complete] := Effort;
    end;
  finally
    Choices.Free;
  end;
end;

function ResolveDraftAIConnection(const Draft: TAIProjectAISettings; Global: TAIGlobalSettings;
  const FlowProvider, FlowModel, FlowKey, FlowKeyProvider: string;
  RequireModel: Boolean; Scope: TAICredentialScope): TAIResolvedConnection;
var Common: TAICommonSettings;
begin
  if not Assigned(Global) then
  begin
    Global := TAIGlobalSettings.Create;
    try
      Exit(ResolveDraftAIConnection(Draft, Global, FlowProvider, FlowModel,
        FlowKey, FlowKeyProvider, RequireModel, Scope));
    finally
      Global.Free;
    end;
  end;
  Common := ResolveCommonAISettings(Draft, Global);
  Result := Default(TAIResolvedConnection);
  Result.Model := Common.Model;
  Result.ModelSource := Common.Sources[aisModel];
  Result.Provider := Common.Provider;
  Result.ProviderSource := Common.Sources[aisProvider];
  if Trim(FlowModel) <> '' then
  begin
    Result.Model := Trim(FlowModel);
    Result.ModelSource := asoFlow;
    if (FlowProvider = '') and not UsesChatGPTPlan(Common.Provider) and
       not SameText(Result.Model, Common.Model) then
    begin
      Result.Provider := AIProviderForModel(Result.Model);
      Result.ProviderSource := asoFlow;
    end;
  end;
  if (Trim(FlowProvider) <> '') and (FlowProvider <> AI_INHERIT_PROJECT_PROVIDER) then
  begin
    Result.Provider := Trim(FlowProvider);
    Result.ProviderSource := asoFlow;
  end;
  if (RequireModel and (Result.Model = '') and not UsesChatGPTPlan(Result.Provider)) or
     (Result.Provider = '') then
    raise EAICredentialError.Create(SAIConfigurationMissing);
  if not Global.TryGetProvider(Result.Provider, Result.Definition) then
    raise EAICredentialError.Create(SAIUnsupportedProvider);
  Result.Provider := Result.Definition.Id;
  Result.OverridesChatGPTPlan := (UsesChatGPTPlan(Common.Provider) or
    UsesChatGPTPlan(Global.ReadValue(aisProvider))) and
    not UsesChatGPTPlan(Result.Provider);
  ResolveModelOptions(Result);
  if UsesChatGPTPlan(Result.Provider) then
  begin
    // Keep existing BYOK settings dormant. Only the transport reads the session.
    Result.CredentialSource := asoGlobal;
    Result.ChatGPTVersion := ChatGPTSessionVersion;
    if RequireModel then RequireChatGPTModel(Result.Model);
    ResolveAssociationEfforts(Result, Draft, Global, Scope);
    Exit;
  end;
  if FlowKey <> '' then
  begin
    if FlowKeyProvider = '' then raise EAICredentialError.Create(SAIUnboundCredential);
    if not SameText(FlowKeyProvider, Result.Provider) then
      raise EAICredentialError.CreateFmt(SAICredentialProviderMismatch, [Result.Provider]);
    Result.ApiKey := FlowKey;
    Result.CredentialSource := asoFlow;
  end
  else if not Draft.InheritApiKey and
    ((Draft.ApiKeyProvider = '') or SameText(Draft.ApiKeyProvider, Result.Provider) or
      SameText(Common.Provider, Result.Provider)) then
  begin
    if Draft.ApiKeyProvider = '' then
      raise EAICredentialError.Create(SAIUnboundCredential);
    if not SameText(Draft.ApiKeyProvider, Result.Provider) then
      raise EAICredentialError.CreateFmt(SAICredentialProviderMismatch, [Result.Provider]);
    if (Draft.ApiKeyError <> '') or (Result.Definition.IsBuiltin and (Trim(Draft.ApiKey) = '')) then
      raise EAICredentialError.Create(SAIProjectKeyMissing);
    Result.ApiKey := Trim(Draft.ApiKey);
    Result.CredentialSource := asoProject;
  end
  else
  begin
    Result.ApiKey := Global.ResolveCredential(Result.Provider);
    Result.CredentialSource := asoGlobal;
  end;
  if Result.Definition.IsBuiltin and (Result.ApiKey = '') then raise EAICredentialError.Create(SAIConfigurationMissing);
  ResolveAssociationEfforts(Result, Draft, Global, Scope);
end;

function ResolveAIConnection(const Draft: TAIProjectAISettings;
  Global: TAIGlobalSettings): TAIResolvedConnection;
var OwnGlobal: Boolean;
begin
  OwnGlobal := not Assigned(Global);
  if OwnGlobal then Global := TAIGlobalSettings.Create;
  try
    Result := ResolveDraftAIConnection(Draft, Global, '', '', '', '');
  finally
    if OwnGlobal then Global.Free;
  end;
end;

function ResolveAIConnection(Config: TProjectConfig; Global: TAIGlobalSettings;
  Flow: IAIVerseFlow; Scope: TAICredentialScope): TAIResolvedConnection;
var Draft: TAIProjectAISettings;
  OwnGlobal: Boolean; KeyProvider: string;
begin
  OwnGlobal := not Assigned(Global);
  if OwnGlobal then Global := TAIGlobalSettings.Create;
  try
    Draft := ReadProjectAISettings(Config);
    KeyProvider := '';
    if Assigned(Flow) and (Flow.ApiKeyOverride <> '') then
    begin
      KeyProvider := ProjectCredentialProvider(Config, Scope, Draft.Values[aisModel]);
    end;
    if Assigned(Flow) then
      Result := ResolveDraftAIConnection(Draft, Global, Flow.ProviderOverride,
        Flow.ModelOverride, Flow.ApiKeyOverride, KeyProvider, True, Scope)
    else Result := ResolveDraftAIConnection(Draft, Global, '', '', '', '', True, Scope);
  finally
    if OwnGlobal then Global.Free;
  end;
end;

procedure BindProjectAICredentials(Config: TProjectConfig);
var Scope: TAICredentialScope; Provider, Model: string;
begin
  if not Assigned(Config) then Exit;
  Model := ReadLocalValue(Config, aisModel);
  for Scope in TAICredentialScope do
    if Config.AICredentials.HasConfiguredCredential(Scope) and
       (Config.ReadString(AICredentialProviderKey(Scope)) = '') then
    begin
      Provider := ProjectCredentialProvider(Config, Scope, Model);
      if Provider <> '' then Config.WriteString(AICredentialProviderKey(Scope), Provider);
    end;
end;

procedure StageProjectAISettings(Config: TProjectConfig;
  const Draft: TAIProjectAISettings);
var Setting: TAICommonSetting; Values: TAISettingValues;
begin
  if not Assigned(Config) then Exit;
  Values := Draft.Values;
  for Setting in TAICommonSetting do
    if Draft.Inherit[Setting] then Values[Setting] := '';
  ValidateAISettingValues(Values);
  BindProjectAICredentials(Config);
  if (Draft.ProjectAssociationEfforts <> '') and
    (Config.ReadString(ProjectAssociationEffortsKey) <> Draft.ProjectAssociationEfforts) then
    Config.WriteString(ProjectAssociationEffortsKey, Draft.ProjectAssociationEfforts);
  if (Draft.FlowAssociationEfforts <> '') and
    (Config.ReadString(FlowAssociationEffortsKey) <> Draft.FlowAssociationEfforts) then
    Config.WriteString(FlowAssociationEffortsKey, Draft.FlowAssociationEfforts);
  for Setting in TAICommonSetting do
  begin
    if Setting = aisProvider then
    begin
      if not Draft.Inherit[aisModel] then
        Config.WriteString(AISettingConfigKey(Setting), Trim(Draft.Values[Setting]));
      Continue;
    end;
    Config.WriteString(AISettingInheritanceKey(Setting), BoolToStr(Draft.Inherit[Setting], True));
    if not Draft.Inherit[Setting] then
      Config.WriteString(AISettingConfigKey(Setting), Trim(Draft.Values[Setting]));
  end;
  Config.WriteString(AI_KEY_INHERIT_CONFIG, BoolToStr(Draft.InheritApiKey, True));
  if (Draft.ApiKeyError = '') or (Draft.ApiKey <> '') then
  begin
    Config.AICredentials.Stage(acsCommon, Draft.ApiKey);
    if Draft.ApiKeyProvider <> '' then
      Config.WriteString(AICredentialProviderKey(acsCommon), Draft.ApiKeyProvider);
  end;
end;

procedure MigrateLegacyAISettings(Config: TProjectConfig);
var Setting: TAICommonSetting; Value: string;
begin
  if not Assigned(Config) then Exit;
  for Setting in TAICommonSetting do
    if Config.ReadString(AISettingConfigKey(Setting)) = '' then
    begin
      Value := Config.ReadString(AISettingLegacyKey(Setting));
      if Value <> '' then Config.WriteString(AISettingConfigKey(Setting), Value);
    end;
  if (Config.ReadString(AI_ASSOCIATION_CONFIG_KEY_CUSTOM_INSTRUCTIONS) = '') and
     (Config.ReadString(LEGACY_PROMPT_KEY) <> '') then
  begin
    Value := CreateAIFlowContext(Config).GetProjectInfo(
      AI_ASSOCIATION_CONFIG_KEY_CUSTOM_INSTRUCTIONS);
    if Value <> '' then
      Config.WriteString(AI_ASSOCIATION_CONFIG_KEY_CUSTOM_INSTRUCTIONS, Value);
  end;
  BindProjectAICredentials(Config);
end;

end.
