unit llmclient;

{$mode objfpc}{$H+}

// This unit provides an interface to LLMs (OpenAI/DeepSeek/Google) for suggesting associations between words in two verses.

interface

uses
  Classes, SysUtils, fpjson, ai_providers;

type
  { Enum for LLM backends }
  TLLMBackend = (lbOpenAI, lbDeepSeek, lbGoogle);

  TLLMModelInfo = record
    Backend: TLLMBackend;
    SupportsStructOutput: Boolean;
  end;

  TLLMOutputFormat = (lofText, lofJSON);

  TLLMMessage = record
    Role: string;
    Content: string;
  end;

  TLLMUsage = record
    PromptTokens: Integer;
    CompletionTokens: Integer;
    TotalTokens: Integer;
    // Distinguish explicit zeros from counters omitted by the provider.
    PromptKnown, CompletionKnown, TotalKnown: Boolean;
    CachedTokens, CacheWriteTokens: Integer;
    CostKnown: Boolean;
    CostUSD: Double;
    RequestUTC: TDateTime;
  end;

  TLLMResponse = record
    Content: string;
    Reasoning: string;
    Usage: TLLMUsage;
  end;

  TLLMMessageArray = specialize TArray<TLLMMessage>;
  TReasoningEfforts = array of string;

  { Base class for LLM clients }
  TBaseLLMClient = class
  protected
    FModel: string;
    FApiKey: string;
    FProvider: string;
    FTimeout: Integer;
    FPreferFastResponse: Boolean;
    FReasoningEffort: string;
    FLastUsage: TLLMUsage;
    // Utility: Perform HTTP POST and return response as string
    function HttpPostJson(const Url, JsonBody: string; const ExtraHeaders: array of string): string; virtual; abstract;
  public
    constructor Create(const AModel, AApiKey: string; ATimeout: Integer = 60000);
    function AskChatCompletions(const Messages: array of TLLMMessage): TLLMResponse; virtual; abstract;
    function Generate(const Messages: array of TLLMMessage; Format: TLLMOutputFormat): TLLMResponse; virtual;
    property Model: string read FModel;
    property ApiKey: string read FApiKey;
    property Provider: string read FProvider;
    property Timeout: Integer read FTimeout write FTimeout;
    property PreferFastResponse: Boolean read FPreferFastResponse write FPreferFastResponse;
    // Empty follows PreferFastResponse. Explicit 'default' leaves the provider in control.
    property ReasoningEffort: string read FReasoningEffort write FReasoningEffort;
    property LastUsage: TLLMUsage read FLastUsage;
  end;

  TProviderLLMClient = class(TBaseLLMClient)
  private
    FDefinition: TAIProviderDefinition;
    FProtocol: TAIProviderProtocol;
    FNativeJSON: Boolean;
    FFastEffort: string;
    FEfforts: TReasoningEfforts;
    FChatGPTVersion: Int64;
    function RequestEffort: string;
    procedure BindProvider(const Definition: TAIProviderDefinition; UseResponses, UseNativeJSON: Boolean);
  protected
    constructor CreateBuiltin(const ProviderID, AModel, AApiKey: string; ATimeout: Integer);
    function SendChatGPTRequest(const Body: string): TJSONObject; virtual;
  public
    constructor CreateForProvider(const Definition: TAIProviderDefinition;
      const AModel, AApiKey: string; UseResponses, UseNativeJSON: Boolean; ATimeout: Integer);
    function HttpPostJson(const Url, JsonBody: string; const ExtraHeaders: array of string): string; override;
    function AskChatCompletions(const Messages: array of TLLMMessage): TLLMResponse; override;
    function Generate(const Messages: array of TLLMMessage; Format: TLLMOutputFormat): TLLMResponse; override;
  end;

  TOpenAICompatibleBackend = class(TProviderLLMClient);

  TOpenAIBackend = class(TOpenAICompatibleBackend)
  public
    constructor Create(const AModel, AApiKey: string; ATimeout: Integer = 60000);
  end;
  TDeepSeekBackend = class(TOpenAICompatibleBackend)
  public
    constructor Create(const AModel, AApiKey: string; ATimeout: Integer = 60000);
  end;
  TGoogleBackend = class(TProviderLLMClient)
  public
    constructor Create(const AModel, AApiKey: string; ATimeout: Integer = 60000);
  end;

function CreateBackend(const Definition: TAIProviderDefinition; const Model, ApiKey: string;
  UseResponses, UseNativeJSON: Boolean; Timeout: Integer = 60000): TBaseLLMClient; overload;
function CreateBackend(const Provider, Model, ApiKey: string; Timeout: Integer = 60000): TBaseLLMClient; overload;
function CreateBackend(const Model: string; const ApiKey: string; Timeout: Integer = 60000): TBaseLLMClient; overload; // Legacy support
function GetModelInfo(const Model: string): TLLMModelInfo; overload;
function GetModelInfo(const Provider, Model: string): TLLMModelInfo; overload;
function FastResponseEffort(const Provider, Model: string): string;
function AssociationEfforts(const Provider, Model: string): TReasoningEfforts;
function SupportsAssociationEffort(const Provider, Model, Effort: string): Boolean;
procedure ReloadModelRegistry;
function HasUsage(const Usage: TLLMUsage): Boolean;
// Returns the list of supported model names defined in this unit
procedure FillSupportedModelNames(List: TStrings; const FilterProvider: string = '');
// Returns the list of supported provider names
procedure FillSupportedProviders(List: TStrings);

// Utility to build a JSON array of messages
function MessagesToJSONArray(const Messages: array of TLLMMessage): TJSONArray;

// Returns True if any message content contains AWord (case-insensitive)
function MessagesContainWord(const Messages: array of TLLMMessage; const AWord: string): Boolean;

// Thread-safe SSL initialization
procedure EnsureSSLInitialized;

implementation

uses
  jsonparser, httpprotocol, tls_runtime, ai_debug, ai_provider_http, DateUtils, Math,
  ai_chatgpt_session, ai_chatgpt_responses, ai_chatgpt_http, ai_models_dev;

resourcestring
  SAIProviderUnknown = 'Unknown AI provider.';
  SChatGPTInvalidConnection = 'The ChatGPT plan requires a model and a signed-in account, without an API key.';
  SAIOutputTruncated = 'The AI response was cut short.';
  SAIOutputIncomplete = 'The AI response did not complete.';
  SAIInvalidResponse = 'The AI provider returned an invalid response.';
  SAIProviderError = 'The AI provider returned an error.';
  SAINoUsableText = 'The AI provider returned no usable text.';
  SInvalidReasoningEffort = 'The selected reasoning effort is not available for this model.';

type
  TDefaultModelEntry = record
    Name: string;
    Info: TLLMModelInfo;
  end;
  TLLMModelEntry = record
    Name: string;
    Info: TLLMModelInfo;
    HasJSONOverride: Boolean;
    FastEffort: string;
  end;
  TModelRegistry = array of TLLMModelEntry;

const
  MODEL_REGISTRY_FILE_NAME = 'iBiblia.models.json';
  BackendProvider: array[TLLMBackend] of string = ('OpenAI', 'DeepSeek', 'Google');
  DEFAULT_MODEL_INFO: array[0..20] of TDefaultModelEntry = (
    (Name: 'deepseek-flash'; Info: (Backend: lbDeepSeek; SupportsStructOutput: True)),
    (Name: 'deepseek-v4-flash'; Info: (Backend: lbDeepSeek; SupportsStructOutput: True)),
    (Name: 'deepseek-v4-pro'; Info: (Backend: lbDeepSeek; SupportsStructOutput: True)),
    (Name: 'gemini-3.1-flash-lite-preview'; Info: (Backend: lbGoogle; SupportsStructOutput: True)),
    (Name: 'gpt-6-astra';       Info: (Backend: lbOpenAI; SupportsStructOutput: False)),
    (Name: 'gpt-6.1-sol';       Info: (Backend: lbOpenAI; SupportsStructOutput: False)),
    (Name: 'gpt-6.1-terra';     Info: (Backend: lbOpenAI; SupportsStructOutput: True)),
    (Name: 'gpt-6-luna';        Info: (Backend: lbOpenAI; SupportsStructOutput: True)),
    (Name: 'gpt-6-sol';         Info: (Backend: lbOpenAI; SupportsStructOutput: False)),
    (Name: 'gpt-4o-mini';       Info: (Backend: lbOpenAI;   SupportsStructOutput: True)),
    (Name: 'o1';                Info: (Backend: lbOpenAI;   SupportsStructOutput: True)),
    (Name: 'o1-mini';           Info: (Backend: lbOpenAI;   SupportsStructOutput: False)),
    (Name: 'o3-mini';           Info: (Backend: lbOpenAI;   SupportsStructOutput: True)),
    (Name: 'deepseek-chat';     Info: (Backend: lbDeepSeek; SupportsStructOutput: False)),
    (Name: 'deepseek-coder';    Info: (Backend: lbDeepSeek; SupportsStructOutput: False)),
    (Name: 'deepseek';          Info: (Backend: lbDeepSeek; SupportsStructOutput: True)),
    (Name: 'deepseek-reasoner'; Info: (Backend: lbDeepSeek; SupportsStructOutput: True)),
    (Name: 'gemini-1.5-flash';  Info: (Backend: lbGoogle;   SupportsStructOutput: True)),
    (Name: 'gemini';            Info: (Backend: lbGoogle;   SupportsStructOutput: True)),
    (Name: 'gemini-1.5';        Info: (Backend: lbGoogle;   SupportsStructOutput: True)),
    (Name: 'gemini-2';          Info: (Backend: lbGoogle;   SupportsStructOutput: True))
  );

var
  ModelRegistry: TModelRegistry;
  ModelRegistryLoaded: Boolean = False;
  RegistryLock: TRTLCriticalSection;

function GetModelRegistryFilePath: string;
begin
  Result := ExtractFilePath(ParamStr(0));
  {$IFDEF FPCUNIT}
  Result := ExpandFileName(Result + '..' + PathDelim);
  {$ENDIF}
  Result := IncludeTrailingPathDelimiter(Result) + MODEL_REGISTRY_FILE_NAME;
end;

function TryParseBackend(const Provider: string; out Backend: TLLMBackend): Boolean;
begin
  Result := True;
  if SameText(Provider, 'OpenAI') then
    Backend := lbOpenAI
  else if SameText(Provider, 'DeepSeek') then
    Backend := lbDeepSeek
  else if SameText(Provider, 'Google') then
    Backend := lbGoogle
  else
    Result := False;
end;

procedure LoadDefaultModelRegistry;
var
  i: Integer;
begin
  ModelRegistry := nil;
  SetLength(ModelRegistry, Length(DEFAULT_MODEL_INFO));
  for i := Low(DEFAULT_MODEL_INFO) to High(DEFAULT_MODEL_INFO) do
  begin
    ModelRegistry[i].Name := DEFAULT_MODEL_INFO[i].Name;
    ModelRegistry[i].Info := DEFAULT_MODEL_INFO[i].Info;
    ModelRegistry[i].HasJSONOverride := True;
  end;
end;

function EnabledFlag(const Obj: TJSONObject; const Name: string): Boolean;
var Field: TJSONData;
begin
  Field := Obj.Find(Name);
  Result := Assigned(Field) and (Field.JSONType = jtBoolean) and Field.AsBoolean;
end;

function TryLoadModelRegistryFromJson(const Root: TJSONData): Boolean;
var
  ModelsArray: TJSONArray;
  ModelObj: TJSONObject;
  Field: TJSONData;
  EntryInfo: TLLMModelInfo;
  EntryName: string;
  ProviderName: string;
  i: Integer;
  ValidCount: Integer;
begin
  Result := False;

  if Root.JSONType = jtArray then
    ModelsArray := TJSONArray(Root)
  else if (Root.JSONType = jtObject) and (TJSONObject(Root).Find('models') <> nil) then
    ModelsArray := TJSONObject(Root).Arrays['models']
  else
  begin
    AIDebugLog('TryLoadModelRegistryFromJson - invalid root structure, expected array or object.models');
    Exit;
  end;

  SetLength(ModelRegistry, ModelsArray.Count);
  ValidCount := 0;
  for i := 0 to ModelsArray.Count - 1 do
  begin
    if ModelsArray.Items[i].JSONType <> jtObject then
    begin
      AIDebugLogFmt('TryLoadModelRegistryFromJson - ignoring non-object entry at index %d', [i]);
      Continue;
    end;

    ModelObj := ModelsArray.Objects[i];
    EntryName := Trim(ModelObj.Get('name', ''));
    ProviderName := Trim(ModelObj.Get('provider', ''));
    if (EntryName = '') or (ProviderName = '') then
    begin
      AIDebugLogFmt('TryLoadModelRegistryFromJson - ignoring entry at index %d because name/provider is empty', [i]);
      Continue;
    end;

    if not TryParseBackend(ProviderName, EntryInfo.Backend) then
    begin
      AIDebugLogFmt('TryLoadModelRegistryFromJson - ignoring model "%s" with unsupported provider "%s"', [EntryName, ProviderName]);
      Continue;
    end;

    ModelRegistry[ValidCount].HasJSONOverride := Assigned(ModelObj.Find('supports_struct_output'));
    EntryInfo.SupportsStructOutput := EnabledFlag(ModelObj, 'supports_struct_output');
    Field := ModelObj.Find('fast_effort');
    if Assigned(Field) then
    begin
      // An explicit default or invalid option disables automatic effort selection.
      ModelRegistry[ValidCount].FastEffort := 'default';
      if (Field.JSONType = jtString) and
        (((EntryInfo.Backend = lbOpenAI) and (Field.AsString = 'none')) or
         ((EntryInfo.Backend = lbDeepSeek) and (Field.AsString = 'disabled'))) then
        ModelRegistry[ValidCount].FastEffort := Field.AsString;
    end;
    ModelRegistry[ValidCount].Name := EntryName;
    ModelRegistry[ValidCount].Info := EntryInfo;
    Inc(ValidCount);
  end;

  SetLength(ModelRegistry, ValidCount);
  Result := ValidCount > 0;
end;

function TryLoadModelRegistryFromFile(const FilePath: string): Boolean;
var
  JsonText: TStringList;
  Root: TJSONData;
begin
  Result := False;
  if not FileExists(FilePath) then
    Exit;

  JsonText := TStringList.Create;
  try
    JsonText.LoadFromFile(FilePath);
    Root := GetJSON(JsonText.Text);
    try
      Result := TryLoadModelRegistryFromJson(Root);
    finally
      Root.Free;
    end;
  finally
    JsonText.Free;
  end;
end;

procedure EnsureModelRegistryLoaded;
var
  RegistryPath: string;
begin
  if ModelRegistryLoaded then
    Exit;

  RegistryPath := GetModelRegistryFilePath;
  try
    if TryLoadModelRegistryFromFile(RegistryPath) then
      AIDebugLogFmt('EnsureModelRegistryLoaded - loaded model registry from %s', [RegistryPath])
    else
    begin
      LoadDefaultModelRegistry;
      if FileExists(RegistryPath) then
        AIDebugLogFmt('EnsureModelRegistryLoaded - falling back to built-in model registry after reading %s', [RegistryPath])
      else
        AIDebugLogFmt('EnsureModelRegistryLoaded - model registry file not found, using built-in defaults (%s)', [RegistryPath]);
    end;
  except
    on E: Exception do
    begin
      LoadDefaultModelRegistry;
      AIDebugLogFmt('EnsureModelRegistryLoaded - failed to load %s: %s. Using built-in defaults.', [RegistryPath, E.Message]);
    end;
  end;

  ModelRegistryLoaded := True;
end;

procedure ReloadModelRegistry;
begin
  EnterCriticalSection(RegistryLock);
  try
    ModelRegistryLoaded := False;
    ModelRegistry := nil;
    EnsureModelRegistryLoaded;
  finally
    LeaveCriticalSection(RegistryLock);
  end;
end;

function RegistrySnapshot: TModelRegistry;
begin
  // Workers retain their immutable array if the options dialog reloads the file.
  EnterCriticalSection(RegistryLock);
  try
    EnsureModelRegistryLoaded;
    Result := ModelRegistry;
  finally
    LeaveCriticalSection(RegistryLock);
  end;
end;

function TryFindRegisteredModel(const Provider, Model: string; out Entry: TLLMModelEntry): Boolean;
var
  i: Integer;
  Registry: TModelRegistry;
begin
  Registry := RegistrySnapshot;
  for i := Low(Registry) to High(Registry) do
    if (Registry[i].Name = Model) and
      ((Provider = '') or (BackendProvider[Registry[i].Info.Backend] = Provider)) then
    begin
      Entry := Registry[i];
      Exit(True);
    end;
  Result := False;
end;

function ResolveAssociationEfforts(const Provider, Model: string; out Fast: string): TReasoningEfforts;
const
  Order: array[0..6] of string = ('none', 'minimal', 'low', 'medium', 'high', 'xhigh', 'max');
var
  Entry: TLLMModelEntry;
  Row, Capabilities, Reasoning: TJSONObject;
  Levels: TJSONData;
  Local, Level: string;

  function Listed(const Candidate: string): Boolean;
  var I: Integer;
  begin
    Result := False;
    if not (Levels is TJSONArray) then Exit;
    for I := 0 to Levels.Count - 1 do
      if Levels.Items[I].AsString = Candidate then Exit(True);
  end;

  procedure Add(const Value: string);
  begin
    SetLength(Result, Length(Result) + 1);
    Result[High(Result)] := Value;
  end;

begin
  Result := nil;
  Fast := 'default';
  if (Provider <> 'OpenAI') and (Provider <> ChatGPTProviderId) and
     (Provider <> 'Google') and (Provider <> 'DeepSeek') then
  begin
    Add('default');
    Exit;
  end;
  Local := '';
  if ((Provider = 'OpenAI') or (Provider = 'DeepSeek')) and
     TryFindRegisteredModel(Provider, Model, Entry) then Local := Entry.FastEffort;
  // Local controls also work without a catalog. No priority service tier is requested.
  if Local <> '' then
  begin
    Fast := Local;
    Add(Local);
    if Local = 'default' then Exit;
  end;
  Row := ModelsDevModel(Provider, Model);
  try
    if Row = nil then Exit;
    Capabilities := Row.Get('capabilities', TJSONObject(nil));
    if Capabilities = nil then Exit;
    Reasoning := Capabilities.Get('reasoning', TJSONObject(nil));
    if (Reasoning = nil) or not EnabledFlag(Reasoning, 'supported') then Exit;
    Levels := Reasoning.Find('effort');
    if (Provider = 'Google') and not (Levels is TJSONArray) then
    begin
      // Budget-based Gemini models have no equivalent named effort levels.
      if EnabledFlag(Reasoning, 'toggle') and (Reasoning.Find('budget') is TJSONObject) then
      begin
        Add('disabled');
        Add('auto');
      end;
      Exit;
    end;
    if (Provider = 'DeepSeek') and EnabledFlag(Reasoning, 'toggle') and (Local = '') then
    begin
      Fast := 'disabled';
      Add(Fast);
    end;
    // The provider order and unknown fields must not affect escalation or requests.
    for Level in Order do
    begin
      if (Level = Local) or not Listed(Level) then Continue;
      if (Provider = 'DeepSeek') and (Level <> 'low') and (Level <> 'high') and
         (Level <> 'max') then Continue;
      if (Provider = 'Google') and ((Level = 'none') or (Level = 'max')) then Continue;
      if (Provider = 'OpenAI') and (Level = 'none') then Fast := 'none';
      Add(Level);
    end;
  finally
    Row.Free;
    if Length(Result) = 0 then Add('default');
  end;
end;

function FastResponseEffort(const Provider, Model: string): string;
begin
  ResolveAssociationEfforts(Provider, Model, Result);
end;

function AssociationEfforts(const Provider, Model: string): TReasoningEfforts;
var Fast: string;
begin
  Result := ResolveAssociationEfforts(Provider, Model, Fast);
end;

function HasEffort(const Levels: TReasoningEfforts; const Effort: string): Boolean;
var Level: string;
begin
  if Effort = 'default' then Exit(True);
  for Level in Levels do
    if Level = Effort then Exit(True);
  Result := False;
end;

function SupportsAssociationEffort(const Provider, Model, Effort: string): Boolean;
begin
  Result := HasEffort(AssociationEfforts(Provider, Model), Effort);
end;

function HasUsage(const Usage: TLLMUsage): Boolean;
begin
  Result := (Usage.PromptTokens > 0) or (Usage.CompletionTokens > 0) or
    (Usage.TotalTokens > 0);
end;

{ TBaseLLMClient }

constructor TBaseLLMClient.Create(const AModel, AApiKey: string; ATimeout: Integer = 60000);
begin
  FModel := AModel;
  FApiKey := AApiKey;
  FTimeout := ATimeout;
end;

procedure FillSupportedModelNames(List: TStrings; const FilterProvider: string = '');
var
  i: Integer;
  backend: TLLMBackend;
  filterFound: Boolean;
  Registry: TModelRegistry;
begin
  if not Assigned(List) then Exit;
  // A subscription has its own account-specific catalog, never the API registry.
  if UsesChatGPTPlan(FilterProvider) then
  begin
    List.Clear;
    Exit;
  end;
  Registry := RegistrySnapshot;
  filterFound := False;
  if FilterProvider <> '' then
  begin
    if SameText(FilterProvider, 'OpenAI') then begin backend := lbOpenAI; filterFound := True; end
    else if SameText(FilterProvider, 'DeepSeek') then begin backend := lbDeepSeek; filterFound := True; end
    else if SameText(FilterProvider, 'Google') then begin backend := lbGoogle; filterFound := True; end;
  end;

  List.BeginUpdate;
  try
    List.Clear;
    for i := Low(Registry) to High(Registry) do
    begin
      if (not filterFound) or (Registry[i].Info.Backend = backend) then
        List.Add(Registry[i].Name);
    end;
  finally
    List.EndUpdate;
  end;
end;

procedure FillSupportedProviders(List: TStrings);
begin
  if not Assigned(List) then Exit;
  List.BeginUpdate;
  try
    List.Clear;
    List.Add('OpenAI');
    List.Add('DeepSeek');
    List.Add('Google');
  finally
    List.EndUpdate;
  end;
end;

function GetModelInfo(const Model: string): TLLMModelInfo;
begin
  Result := GetModelInfo('', Model);
end;

function GetModelInfo(const Provider, Model: string): TLLMModelInfo;
var
  Entry: TLLMModelEntry;
  Row, Capabilities: TJSONObject;
begin
  Result := Default(TLLMModelInfo);
  if TryFindRegisteredModel(Provider, Model, Entry) then
  begin
    if Entry.HasJSONOverride then Exit(Entry.Info);
    Result.Backend := Entry.Info.Backend;
  end
  else if Provider <> '' then
  begin
    if not TryParseBackend(Provider, Result.Backend) or
       (Provider <> BackendProvider[Result.Backend]) then Exit;
  end
  // Only legacy connections without a provider use name-based inference.
  else if Pos('gemini', LowerCase(Model)) = 1 then Result.Backend := lbGoogle
  else if Pos('deepseek', LowerCase(Model)) = 1 then Result.Backend := lbDeepSeek
  else Result.Backend := lbOpenAI;
  Row := ModelsDevModel(BackendProvider[Result.Backend], Model);
  if Row = nil then Exit;
  try
    Capabilities := Row.Get('capabilities', TJSONObject(nil));
    if Capabilities <> nil then
      Result.SupportsStructOutput := EnabledFlag(Capabilities, 'structured_output');
  finally
    Row.Free;
  end;
end;

function CreateBackend(const Provider, Model, ApiKey: string; Timeout: Integer = 60000): TBaseLLMClient;
var Definition: TAIProviderDefinition;
begin
  if UsesChatGPTPlan(Provider) then
  begin
    if not TryBuiltinAIProvider(Provider,Definition) then
      raise EArgumentException.Create(SAIProviderUnknown);
    Exit(CreateBackend(Definition,Model,ApiKey,True,False,Timeout));
  end;
  if SameText(Provider, 'OpenAI') then Result := TOpenAIBackend.Create(Model, ApiKey, Timeout)
  else if SameText(Provider, 'DeepSeek') then Result := TDeepSeekBackend.Create(Model, ApiKey, Timeout)
  else if SameText(Provider, 'Google') then Result := TGoogleBackend.Create(Model, ApiKey, Timeout)
  else Result := CreateBackend(Model, ApiKey, Timeout); // Fallback to inference
end;

function CreateBackend(const Model: string; const ApiKey: string; Timeout: Integer = 60000): TBaseLLMClient;
var
  Info: TLLMModelInfo;
begin
  Info := GetModelInfo(Model);
  case Info.Backend of
    lbOpenAI:    Result := TOpenAIBackend.Create(Model, ApiKey, Timeout);
    lbDeepSeek:  Result := TDeepSeekBackend.Create(Model, ApiKey, Timeout);
    lbGoogle:    Result := TGoogleBackend.Create(Model, ApiKey, Timeout);
  else
    raise Exception.Create('Unsupported backend');
  end;
end;

function MessagesToJSONArray(const Messages: array of TLLMMessage): TJSONArray;
var
  arr: TJSONArray;
  i: Integer;
  obj: TJSONObject;
begin
  arr := TJSONArray.Create;
  for i := 0 to High(Messages) do
  begin
    obj := TJSONObject.Create;
    obj.Add('role', Messages[i].Role);
    obj.Add('content', Messages[i].Content);
    arr.Add(obj); // Use Add for FPC compatibility
  end;
  Result := arr;
end;

function MessagesContainWord(const Messages: array of TLLMMessage; const AWord: string): Boolean;
var
  i: Integer;
begin
  for i := 0 to High(Messages) do
    if Pos(LowerCase(AWord), LowerCase(Messages[i].Content)) > 0 then
      Exit(True);
  Result := False;
end;

procedure EnsureSSLInitialized;
begin
  EnsureBundledTLSInitialized;
end;

function TBaseLLMClient.Generate(const Messages: array of TLLMMessage;
  Format: TLLMOutputFormat): TLLMResponse;
begin
  FLastUsage := Default(TLLMUsage);
  Result := AskChatCompletions(Messages);
  FLastUsage := Result.Usage;
end;

procedure TProviderLLMClient.BindProvider(const Definition: TAIProviderDefinition;
  UseResponses, UseNativeJSON: Boolean);
begin
  if UsesChatGPTPlan(Definition.Id) and
    (not Definition.IsBuiltin or (FApiKey <> '') or (Trim(FModel) = '')) then
    raise EArgumentException.Create(SChatGPTInvalidConnection);
  FDefinition := Definition;
  FDefinition.BaseURL := NormalizeProviderBaseURL(Definition.BaseURL);
  FProvider := Definition.Id;
  if UsesChatGPTPlan(FProvider) then FChatGPTVersion := ChatGPTSessionVersion;
  if Definition.IsBuiltin then FEfforts := ResolveAssociationEfforts(FProvider, FModel, FFastEffort);
  FProtocol := Definition.Protocol;
  if Definition.IsBuiltin and SameText(Definition.Id,'OpenAI') then
    if UseResponses then FProtocol := appOpenAIResponses else FProtocol := appOpenAIChat;
  FNativeJSON := UseNativeJSON;
end;

constructor TProviderLLMClient.CreateForProvider(const Definition: TAIProviderDefinition;
  const AModel, AApiKey: string; UseResponses, UseNativeJSON: Boolean; ATimeout: Integer);
begin
  inherited Create(AModel,AApiKey,ATimeout);
  BindProvider(Definition,UseResponses,UseNativeJSON);
end;

constructor TProviderLLMClient.CreateBuiltin(const ProviderID, AModel, AApiKey: string; ATimeout: Integer);
var Definition: TAIProviderDefinition;
begin
  inherited Create(AModel,AApiKey,ATimeout);
  if not TryBuiltinAIProvider(ProviderID,Definition) then
    raise EArgumentException.Create(SAIProviderUnknown);
  BindProvider(Definition,False,GetModelInfo(Definition.Id, AModel).SupportsStructOutput);
end;

constructor TOpenAIBackend.Create(const AModel, AApiKey: string; ATimeout: Integer);
begin inherited CreateBuiltin('OpenAI',AModel,AApiKey,ATimeout) end;

constructor TDeepSeekBackend.Create(const AModel, AApiKey: string; ATimeout: Integer);
begin inherited CreateBuiltin('DeepSeek',AModel,AApiKey,ATimeout) end;

constructor TGoogleBackend.Create(const AModel, AApiKey: string; ATimeout: Integer);
begin inherited CreateBuiltin('Google',AModel,AApiKey,ATimeout) end;

function CreateBackend(const Definition: TAIProviderDefinition; const Model, ApiKey: string;
  UseResponses, UseNativeJSON: Boolean; Timeout: Integer): TBaseLLMClient;
begin
  Result := TProviderLLMClient.CreateForProvider(Definition,Model,ApiKey,UseResponses,UseNativeJSON,Timeout);
end;

function TProviderLLMClient.HttpPostJson(const Url, JsonBody: string;
  const ExtraHeaders: array of string): string;
begin
  if UsesChatGPTPlan(FProvider) then raise EArgumentException.Create(SAIProviderUnknown);
  Result := ProviderRequest(Url,'POST',FApiKey,JsonBody,FProtocol = appGemini,FTimeout);
end;

function TProviderLLMClient.AskChatCompletions(const Messages: array of TLLMMessage): TLLMResponse;
begin
  // Callers that predate explicit output formats selected JSON through their prompt.
  if MessagesContainWord(Messages,'json') then Result := Generate(Messages,lofJSON)
  else Result := Generate(Messages,lofText);
end;

procedure BuildGeminiInput(Request: TJSONObject; const Messages: array of TLLMMessage);
var Contents, Instructions: TJSONArray; M: TLLMMessage; Role: string;
begin
  Contents := TJSONArray.Create;
  Request.Add('contents',Contents);
  Instructions := nil;
  for M in Messages do
    if SameText(M.Role,'system') or SameText(M.Role,'developer') then
    begin
      if Instructions = nil then
      begin
        Instructions := TJSONArray.Create;
        Request.Add('systemInstruction',TJSONObject.Create(['parts',Instructions]));
      end;
      Instructions.Add(TJSONObject.Create(['text',M.Content]));
    end
    else
    begin
      if SameText(M.Role,'assistant') then Role := 'model' else Role := 'user';
      Contents.Add(TJSONObject.Create(['role',Role,'parts',
        TJSONArray.Create([TJSONObject.Create(['text',M.Content])])]));
    end;
end;

function ArrayField(Obj: TJSONObject; const Name: string): TJSONArray;
var Data: TJSONData;
begin
  Result := nil;
  Data := Obj.Find(Name);
  if Data is TJSONArray then Result := TJSONArray(Data);
end;

function ObjectField(Obj: TJSONObject; const Name: string): TJSONObject;
var Data: TJSONData;
begin
  Result := nil;
  Data := Obj.Find(Name);
  if Data is TJSONObject then Result := TJSONObject(Data);
end;

function ObjectAt(Items: TJSONArray; I: Integer): TJSONObject;
begin
  Result := nil;
  if Assigned(Items) and (I < Items.Count) and (Items[I] is TJSONObject) then
    Result := TJSONObject(Items[I]);
end;

procedure ParseChat(Obj: TJSONObject; var Response: TLLMResponse);
var Choice, Message: TJSONObject;
begin
  Choice := ObjectAt(ArrayField(Obj,'choices'),0);
  if Choice = nil then Exit;
  if SameText(Choice.Get('finish_reason',''),'length') then
    raise EConvertError.Create(SAIOutputTruncated);
  Message := ObjectField(Choice,'message');
  if Message = nil then Exit;
  Response.Content := Message.Get('content','');
  Response.Reasoning := Message.Get('reasoning_content','');
end;

procedure ParseResponses(Obj: TJSONObject; var Response: TLLMResponse);
var Items, Parts: TJSONArray; Item, Part: TJSONObject; I,J: Integer; Status: string;
begin
  Status := Obj.Get('status','');
  if (Status <> '') and (Status <> 'completed') then
    raise EConvertError.Create(SAIOutputIncomplete);
  Items := ArrayField(Obj,'output');
  if Items = nil then Exit;
  for I := 0 to Items.Count-1 do
  begin
    Item := ObjectAt(Items,I);
    if (Item = nil) or (Item.Get('type','') <> 'message') or
      (Item.Get('role','assistant') <> 'assistant') or
      (Item.Get('phase','') = 'commentary') then Continue;
    Parts := ArrayField(Item,'content');
    if Parts = nil then Continue;
    for J := 0 to Parts.Count-1 do
    begin
      Part := ObjectAt(Parts,J);
      if (Part <> nil) and (Part.Get('type','') = 'output_text') then
        Response.Content := Response.Content+Part.Get('text','');
    end;
  end;
end;

procedure ParseGemini(Obj: TJSONObject; var Response: TLLMResponse);
var Candidate, Content, Part: TJSONObject; Parts: TJSONArray; I: Integer;
begin
  Candidate := ObjectAt(ArrayField(Obj,'candidates'),0);
  if Candidate = nil then Exit;
  if SameText(Candidate.Get('finishReason',''),'MAX_TOKENS') then
    raise EConvertError.Create(SAIOutputTruncated);
  Content := ObjectField(Candidate,'content');
  if Content = nil then Exit;
  Parts := ArrayField(Content,'parts');
  if Parts = nil then Exit;
  for I := 0 to Parts.Count-1 do
  begin
    Part := ObjectAt(Parts,I);
    if (Part <> nil) and not Part.Get('thought',False) then
      Response.Content := Response.Content+Part.Get('text','');
  end;
end;

function ReadCount(Obj: TJSONObject; const Name: string; out Count: Integer): Boolean;
var Field: TJSONData;
begin
  Count := 0;
  if Obj = nil then Exit(False);
  Field := Obj.Find(Name);
  Result := Assigned(Field) and (Field.JSONType = jtNumber) and
    TryStrToInt(Field.AsString, Count) and (Count >= 0);
  if not Result then Count := 0;
end;

procedure ReadUsage(Obj: TJSONObject; Protocol: TAIProviderProtocol;
  const BaseURL: string; var Counts: TLLMUsage);
var
  Usage, Details: TJSONObject;
  Field: TJSONData;
  Thoughts: Integer;
  Cost: Double;
begin
  if Protocol = appGemini then Usage := ObjectField(Obj, 'usageMetadata')
  else Usage := ObjectField(Obj, 'usage');
  if Usage = nil then Exit;
  if Protocol = appGemini then
  begin
    Counts.PromptKnown := ReadCount(Usage, 'promptTokenCount', Counts.PromptTokens);
    Counts.CompletionKnown := ReadCount(Usage, 'candidatesTokenCount', Counts.CompletionTokens);
    if Counts.CompletionKnown then
    begin
      ReadCount(Usage, 'thoughtsTokenCount', Thoughts);
      if Thoughts <= High(Integer) - Counts.CompletionTokens then
        Inc(Counts.CompletionTokens, Thoughts)
      else
      begin
        Counts.CompletionTokens := 0;
        Counts.CompletionKnown := False;
      end;
    end
    else
      Counts.CompletionKnown := ReadCount(Usage, 'outputTokenCount', Counts.CompletionTokens);
    Counts.TotalKnown := ReadCount(Usage, 'totalTokenCount', Counts.TotalTokens);
    ReadCount(Usage, 'cachedContentTokenCount', Counts.CachedTokens);
  end
  else
  begin
    if Protocol = appOpenAIChat then
    begin
      Counts.PromptKnown := ReadCount(Usage, 'prompt_tokens', Counts.PromptTokens);
      Counts.CompletionKnown := ReadCount(Usage, 'completion_tokens', Counts.CompletionTokens);
      Details := ObjectField(Usage, 'prompt_tokens_details');
    end
    else
    begin
      Counts.PromptKnown := ReadCount(Usage, 'input_tokens', Counts.PromptTokens);
      Counts.CompletionKnown := ReadCount(Usage, 'output_tokens', Counts.CompletionTokens);
      Details := ObjectField(Usage, 'input_tokens_details');
    end;
    Counts.TotalKnown := ReadCount(Usage, 'total_tokens', Counts.TotalTokens);
    if not ReadCount(Details, 'cached_tokens', Counts.CachedTokens) then
      ReadCount(Usage, 'prompt_cache_hit_tokens', Counts.CachedTokens);
    ReadCount(Details, 'cache_write_tokens', Counts.CacheWriteTokens);
    // Only this endpoint documents usage.cost in USD-denominated credits.
    Field := Usage.Find('cost');
    if (BaseURL = 'https://openrouter.ai/api/v1') and Assigned(Field) and
       (Field.JSONType = jtNumber) then
    begin
      Cost := Field.AsFloat;
      if (Cost >= 0) and not IsInfinite(Cost) and not IsNan(Cost) then
      begin
        Counts.CostKnown := True;
        Counts.CostUSD := Cost;
      end;
    end;
  end;
  if not Counts.TotalKnown and Counts.PromptKnown and Counts.CompletionKnown and
     (Counts.PromptTokens <= High(Integer) - Counts.CompletionTokens) then
  begin
    Counts.TotalTokens := Counts.PromptTokens + Counts.CompletionTokens;
    Counts.TotalKnown := True;
  end;
end;

function TProviderLLMClient.SendChatGPTRequest(const Body: string): TJSONObject;
begin
  Result := CompleteChatGPTResponse(ChatGPTAccessTokenFor(FModel,FChatGPTVersion),Body,FTimeout);
end;

function TProviderLLMClient.RequestEffort: string;
begin
  Result := '';
  if not FDefinition.IsBuiltin then Exit;
  Result := ReasoningEffort;
  if (Result = '') and PreferFastResponse then Result := FFastEffort;
  if Result = 'default' then Result := '';
  // Do not count an answer at a different effort as an approval.
  if (Result <> '') and not HasEffort(FEfforts, Result) then
    raise EArgumentException.Create(SInvalidReasoningEffort);
end;

function TProviderLLMClient.Generate(const Messages: array of TLLMMessage;
  Format: TLLMOutputFormat): TLLMResponse;
var Request, Obj, Config, Thinking: TJSONObject; Raw, ErrorField: TJSONData;
    URL, ModelName, Reply, Effort: string; NativeJSON: Boolean;
    PlanRequest: TChatGPTUsageGuard;
begin
  Result := Default(TLLMResponse);
  FLastUsage := Default(TLLMUsage);
  Effort := RequestEffort;
  if UsesChatGPTPlan(FProvider) then
  begin
    PlanRequest := TChatGPTUsageGuard.Create(FChatGPTVersion);
    try
      FLastUsage.RequestUTC := LocalTimeToUniversal(Now);
      try
        Obj := SendChatGPTRequest(ChatGPTRequestBody(FModel,MessagesToJSONArray(Messages),Effort));
      except
        on E: EChatGPTRequestError do
        begin
          if E.Kind = cfLimit then PlanRequest.Pause;
          raise;
        end;
      end;
      try
        CheckChatGPTSession(FChatGPTVersion);
        ReadUsage(Obj,appOpenAIResponses,'',FLastUsage);
        Result.Usage := FLastUsage;
        ParseResponses(Obj,Result);
        if Trim(Result.Content) = '' then raise EConvertError.Create(SAINoUsableText);
      finally
        Obj.Free;
      end;
    finally
      PlanRequest.Free;
    end;
    Exit;
  end;
  NativeJSON := (Format = lofJSON) and FNativeJSON;
  Request := TJSONObject.Create;
  try
    case FProtocol of
      appOpenAIChat:
        begin
          URL := FDefinition.BaseURL+'/chat/completions';
          Request.Add('model',FModel);
          Request.Add('messages',MessagesToJSONArray(Messages));
          Request.Add('stream',False);
          if NativeJSON then Request.Add('response_format',TJSONObject.Create(['type','json_object']));
          if Effort <> '' then
          begin
            if Effort = 'disabled' then Request.Add('thinking',TJSONObject.Create(['type','disabled']))
            else
            begin
              if FProvider = 'DeepSeek' then Request.Add('thinking',TJSONObject.Create(['type','enabled']));
              Request.Add('reasoning_effort', Effort);
            end;
          end;
        end;
      appOpenAIResponses:
        begin
          URL := FDefinition.BaseURL+'/responses';
          Request.Add('model',FModel);
          Request.Add('input',MessagesToJSONArray(Messages));
          Request.Add('store',False);
          if NativeJSON then Request.Add('text',TJSONObject.Create(['format',TJSONObject.Create(['type','json_object'])]));
          if Effort <> '' then Request.Add('reasoning', TJSONObject.Create(['effort', Effort]));
        end;
      appGemini:
        begin
          ModelName := FModel;
          if ModelName.StartsWith('models/') then Delete(ModelName,1,7);
          URL := FDefinition.BaseURL+'/models/'+HTTPEncode(ModelName)+':generateContent';
          BuildGeminiInput(Request,Messages);
          if NativeJSON or (Effort <> '') then
          begin
            Config := TJSONObject.Create;
            Request.Add('generationConfig', Config);
            if NativeJSON then Config.Add('responseMimeType', 'application/json');
            if Effort <> '' then
            begin
              Thinking := TJSONObject.Create;
              Config.Add('thinkingConfig', Thinking);
              case Effort of
                'disabled': Thinking.Add('thinkingBudget', 0);
                'auto': Thinking.Add('thinkingBudget', -1);
                else Thinking.Add('thinkingLevel', Effort);
              end;
            end;
          end;
        end;
    end;
    FLastUsage.RequestUTC := LocalTimeToUniversal(Now);
    Reply := HttpPostJson(URL,Request.AsJSON,[]);
  finally Request.Free end;

  try
    Raw := GetJSON(Reply);
  except
    on E: EJSONParser do raise EConvertError.Create(SAIInvalidResponse);
  end;
  try
    if not (Raw is TJSONObject) then raise EConvertError.Create(SAIInvalidResponse);
    Obj := TJSONObject(Raw);
    // An incomplete answer may still incur charges.
    ReadUsage(Obj, FProtocol, FDefinition.BaseURL, FLastUsage);
    Result.Usage := FLastUsage;
    ErrorField := Obj.Find('error');
    if Assigned(ErrorField) and (ErrorField.JSONType <> jtNull) then
      raise EConvertError.Create(SAIProviderError);
    case FProtocol of
      appOpenAIChat: ParseChat(Obj,Result);
      appOpenAIResponses: ParseResponses(Obj,Result);
      appGemini: ParseGemini(Obj,Result);
    end;
    if Trim(Result.Content) = '' then raise EConvertError.Create(SAINoUsableText);
  finally Raw.Free end;
end;

initialization
  InitCriticalSection(RegistryLock);
finalization
  DoneCriticalSection(RegistryLock);
end.
