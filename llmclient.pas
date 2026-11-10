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
  end;

  TLLMResponse = record
    Content: string;
    Reasoning: string;
    Usage: TLLMUsage;
  end;

  TLLMMessageArray = specialize TArray<TLLMMessage>;

  { Base class for LLM clients }
  TBaseLLMClient = class
  protected
    FModel: string;
    FApiKey: string;
    FProvider: string;
    FTimeout: Integer;
    FPreferFastResponse: Boolean;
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
  end;

  TProviderLLMClient = class(TBaseLLMClient)
  private
    FDefinition: TAIProviderDefinition;
    FProtocol: TAIProviderProtocol;
    FNativeJSON: Boolean;
    procedure BindProvider(const Definition: TAIProviderDefinition; UseResponses, UseNativeJSON: Boolean);
  protected
    constructor CreateBuiltin(const ProviderID, AModel, AApiKey: string; ATimeout: Integer);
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
function GetModelInfo(const Model: string): TLLMModelInfo;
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
  jsonparser, httpprotocol, tls_runtime, ai_debug, ai_provider_http;

resourcestring
  SAIProviderUnknown = 'Unknown AI provider.';
  SAIOutputTruncated = 'The AI response was cut short.';
  SAIOutputIncomplete = 'The AI response did not complete.';
  SAIInvalidResponse = 'The AI provider returned an invalid response.';
  SAIProviderError = 'The AI provider returned an error.';
  SAINoUsableText = 'The AI provider returned no usable text.';

type
  TLLMModelEntry = record
    Name: string;
    Info: TLLMModelInfo;
  end;

const
  MODEL_REGISTRY_FILE_NAME = 'iBiblia.models.json';
  DEFAULT_MODEL_INFO: array[0..20] of TLLMModelEntry = (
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
  ModelRegistry: array of TLLMModelEntry;
  ModelRegistryLoaded: Boolean = False;

function GetModelRegistryFilePath: string;
begin
  Result := IncludeTrailingPathDelimiter(ExtractFilePath(ParamStr(0))) + MODEL_REGISTRY_FILE_NAME;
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
  SetLength(ModelRegistry, Length(DEFAULT_MODEL_INFO));
  for i := Low(DEFAULT_MODEL_INFO) to High(DEFAULT_MODEL_INFO) do
    ModelRegistry[i] := DEFAULT_MODEL_INFO[i];
end;

function TryLoadModelRegistryFromJson(const Root: TJSONData): Boolean;
var
  ModelsArray: TJSONArray;
  ModelObj: TJSONObject;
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

    EntryInfo.SupportsStructOutput := ModelObj.Get('supports_struct_output', False);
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
  ModelRegistryLoaded := False;
  SetLength(ModelRegistry, 0);
  EnsureModelRegistryLoaded;
end;

function TryFindRegisteredModelInfo(const Model: string; out Info: TLLMModelInfo): Boolean;
var
  i: Integer;
begin
  EnsureModelRegistryLoaded;
  for i := Low(ModelRegistry) to High(ModelRegistry) do
    if SameText(ModelRegistry[i].Name, Model) then
    begin
      Info := ModelRegistry[i].Info;
      Exit(True);
    end;
  Result := False;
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
begin
  if not Assigned(List) then Exit;
  EnsureModelRegistryLoaded;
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
    for i := Low(ModelRegistry) to High(ModelRegistry) do
    begin
      if (not filterFound) or (ModelRegistry[i].Info.Backend = backend) then
        List.Add(ModelRegistry[i].Name);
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
var
  res: TLLMModelInfo;
begin
  if TryFindRegisteredModelInfo(Model, res) then
    Exit(res);
  // Fallback: try to infer backend by common prefixes and disable structured output by default
  if (Pos('gemini', LowerCase(Model)) = 1) then
  begin
    res.Backend := lbGoogle; res.SupportsStructOutput := False; Exit(res);
  end;
  if (Pos('deepseek', LowerCase(Model)) = 1) then
  begin
    res.Backend := lbDeepSeek; res.SupportsStructOutput := False; Exit(res);
  end;
  // Assume OpenAI-compatible by default (gpt-, o1, o3, etc.)
  Result.Backend := lbOpenAI;
  Result.SupportsStructOutput := False;
end;

function CreateBackend(const Provider, Model, ApiKey: string; Timeout: Integer = 60000): TBaseLLMClient;
begin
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
  Result := AskChatCompletions(Messages);
end;

procedure TProviderLLMClient.BindProvider(const Definition: TAIProviderDefinition;
  UseResponses, UseNativeJSON: Boolean);
begin
  FDefinition := Definition;
  FDefinition.BaseURL := NormalizeProviderBaseURL(Definition.BaseURL);
  FProvider := Definition.Id;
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
  BindProvider(Definition,False,GetModelInfo(AModel).SupportsStructOutput);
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

function TProviderLLMClient.Generate(const Messages: array of TLLMMessage;
  Format: TLLMOutputFormat): TLLMResponse;
var Request, Obj, Usage: TJSONObject; Raw, ErrorField: TJSONData;
    URL, ModelName, Reply: string; NativeJSON: Boolean;
begin
  Result := Default(TLLMResponse);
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
        end;
      appOpenAIResponses:
        begin
          URL := FDefinition.BaseURL+'/responses';
          Request.Add('model',FModel);
          Request.Add('input',MessagesToJSONArray(Messages));
          Request.Add('store',False);
          if NativeJSON then Request.Add('text',TJSONObject.Create(['format',TJSONObject.Create(['type','json_object'])]));
        end;
      appGemini:
        begin
          ModelName := FModel;
          if ModelName.StartsWith('models/') then Delete(ModelName,1,7);
          URL := FDefinition.BaseURL+'/models/'+HTTPEncode(ModelName)+':generateContent';
          BuildGeminiInput(Request,Messages);
          if NativeJSON then Request.Add('generationConfig',TJSONObject.Create(['responseMimeType','application/json']));
        end;
    end;
    if PreferFastResponse and FDefinition.IsBuiltin then
    begin
      if (FProvider = 'OpenAI') and
        ((FModel = 'gpt-6-luna') or (FModel = 'gpt-6.1-terra')) then
      begin
        if FProtocol = appOpenAIResponses then
          Request.Add('reasoning', TJSONObject.Create(['effort', 'none']))
        else
          Request.Add('reasoning_effort', 'none');
      end
      else if (FProvider = 'DeepSeek') and (FModel = 'deepseek-flash') then
        Request.Add('thinking', TJSONObject.Create(['type', 'disabled']));
    end;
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
    ErrorField := Obj.Find('error');
    if Assigned(ErrorField) and (ErrorField.JSONType <> jtNull) then
      raise EConvertError.Create(SAIProviderError);
    case FProtocol of
      appOpenAIChat: ParseChat(Obj,Result);
      appOpenAIResponses: ParseResponses(Obj,Result);
      appGemini: ParseGemini(Obj,Result);
    end;
    if Trim(Result.Content) = '' then raise EConvertError.Create(SAINoUsableText);
    if FProtocol = appGemini then Usage := ObjectField(Obj,'usageMetadata')
    else Usage := ObjectField(Obj,'usage');
    if Usage = nil then Exit;
    case FProtocol of
      appOpenAIChat:
        begin
          Result.Usage.PromptTokens := Usage.Get('prompt_tokens',0);
          Result.Usage.CompletionTokens := Usage.Get('completion_tokens',0);
          Result.Usage.TotalTokens := Usage.Get('total_tokens',0);
        end;
      appOpenAIResponses:
        begin
          Result.Usage.PromptTokens := Usage.Get('input_tokens',0);
          Result.Usage.CompletionTokens := Usage.Get('output_tokens',0);
          Result.Usage.TotalTokens := Usage.Get('total_tokens',0);
        end;
      appGemini:
        begin
          Result.Usage.PromptTokens := Usage.Get('promptTokenCount',0);
          Result.Usage.CompletionTokens := Usage.Get('candidatesTokenCount',0)+Usage.Get('thoughtsTokenCount',0);
          if Result.Usage.CompletionTokens = 0 then
            Result.Usage.CompletionTokens := Usage.Get('outputTokenCount',0);
          Result.Usage.TotalTokens := Usage.Get('totalTokenCount',0);
        end;
    end;
    if Result.Usage.TotalTokens = 0 then
      Result.Usage.TotalTokens := Result.Usage.PromptTokens + Result.Usage.CompletionTokens;
  finally Raw.Free end;
end;

end.
