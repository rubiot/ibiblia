unit catalog_connections;

{$mode objfpc}{$H+}

interface

uses Classes, SysUtils, ai_effective_settings, llmclient;

function ResolveCatalogConnection(const Provider: string;
  out Connection: TAIResolvedConnection; out Failure: string): Boolean;
function DiscoverCatalogModels(var Connection: TAIResolvedConnection;
  Models: TStrings; out Failure: string): Boolean;
function CreateCatalogClient(const Connection: TAIResolvedConnection;
  const Model, Effort: string): TBaseLLMClient;

implementation

uses ai_providers, ai_provider_http, ai_model_discovery, ai_chatgpt_accounts,
  ai_chatgpt_session, ai_chatgpt_http;

function ProcessKey(const Provider: string): string;
begin
  Result := '';
  case Provider of
    'OpenAI': Result := Trim(GetEnvironmentVariable('OPENAI_API_KEY'));
    'DeepSeek': Result := Trim(GetEnvironmentVariable('DEEPSEEK_API_KEY'));
    'Google':
      begin
        Result := Trim(GetEnvironmentVariable('GEMINI_API_KEY'));
        if Result = '' then Result := Trim(GetEnvironmentVariable('GOOGLE_API_KEY'));
      end;
  end;
end;

function SelectPlanAccount(out Failure: string): Boolean;
var IDs, Names, SignedOut: TStringList; ID, Selected: string;
begin
  if ChatGPTAccountID <> '' then Exit(True);
  Result := False;
  Failure := 'Sign in to ChatGPT in iBiblia and save the session first.';
  if ChatGPTSessionError <> '' then Exit;
  IDs := TStringList.Create;
  Names := TStringList.Create;
  SignedOut := TStringList.Create;
  try
    SignedOut.CaseSensitive := True;
    ListChatGPTAccounts(IDs, Names, SignedOut);
    Selected := '';
    for ID in IDs do
      if SignedOut.IndexOf(ID) < 0 then
      begin
        if Selected <> '' then
        begin
          Failure := 'Select the ChatGPT account in iBiblia first.';
          Exit;
        end;
        Selected := ID;
      end;
    if Selected = '' then Exit;
    // Load only the process snapshot. Never change the user's default account.
    LoadChatGPTAccount(Selected);
    Result := ChatGPTAccountID = Selected;
  finally
    SignedOut.Free;
    Names.Free;
    IDs.Free;
  end;
end;

function ResolveCatalogConnection(const Provider: string;
  out Connection: TAIResolvedConnection; out Failure: string): Boolean;
var Definition: TAIProviderDefinition;
begin
  Result := False;
  Connection := Default(TAIResolvedConnection);
  Failure := 'Only built-in providers are supported.';
  if not TryBuiltinAIProvider(Provider, Definition) then Exit;
  try
    if UsesChatGPTPlan(Definition.Id) then
    begin
      Failure := 'Cannot load the saved ChatGPT session.';
      if not SelectPlanAccount(Failure) then Exit;
      if ChatGPTUsagePaused then
      begin
        Failure := 'ChatGPT usage is paused. Check usage in iBiblia first.';
        Exit;
      end;
    end
    else
      Failure := 'Missing or inaccessible API credential.';
    // An explicit process key takes precedence without modifying machine settings.
    Connection := ResolveDraftAIConnection(ReadProjectAISettings(nil), nil,
      Definition.Id, '', ProcessKey(Definition.Id), Definition.Id, False);
    Connection.Model := '';
    Failure := '';
    Result := True;
  except
    on Exception do Connection := Default(TAIResolvedConnection);
  end;
end;

procedure RefreshPlanModels(var Connection: TAIResolvedConnection; Slugs: TStrings);
var AccountID, Token: string; Accounts: TChatGPTAccounts; Names: TStringList;
begin
  CheckAIConnectionSession(Connection);
  AccountID := ChatGPTAccountID;
  Token := ChatGPTAccessTokenFor('', Connection.ChatGPTVersion);
  Names := TStringList.Create;
  try
    FetchChatGPTModels(Token, Slugs, Names);
    CheckAIConnectionSession(Connection);
    Accounts := OpenChatGPTAccounts;
    try
      Accounts.SaveModels(AccountID, Token, Slugs, Names);
    finally
      Accounts.Free;
    end;
    LoadChatGPTAccount(AccountID);
    Connection.ChatGPTVersion := ChatGPTSessionVersion;
  finally
    Names.Free;
  end;
end;

function DiscoverCatalogModels(var Connection: TAIResolvedConnection;
  Models: TStrings; out Failure: string): Boolean;
begin
  Models.Clear;
  Failure := 'Model discovery failed.';
  try
    if UsesChatGPTPlan(Connection.Provider) then
      RefreshPlanModels(Connection, Models)
    else
      RefreshProviderModels(Connection.Definition, Connection.ApiKey, Models);
    if Models.Count > 0 then Failure := '';
  except
    on E: EAIProviderHTTPError do
      Failure := Format('Model discovery failed (HTTP %d).', [E.StatusCode]);
    on E: EChatGPTRequestError do
      if E.Status > 0 then Failure := Format('ChatGPT model discovery failed (HTTP %d).', [E.Status]);
    on Exception do Failure := 'Model discovery failed. Check connectivity and credentials.';
  end;
  Result := Failure = '';
  if not Result then Models.Clear;
end;

function CreateCatalogClient(const Connection: TAIResolvedConnection;
  const Model, Effort: string): TBaseLLMClient;
var Selected: TAIResolvedConnection;
begin
  try
    if UsesChatGPTPlan(Connection.Provider) then
    begin
      CheckAIConnectionSession(Connection);
      RequireChatGPTModel(Model);
      if ChatGPTUsagePaused then raise EInvalidOperation.Create('ChatGPT usage paused.');
    end;
    Selected := ConnectionForModel(Connection, Model);
    Result := CreateBackend(Selected.Definition, Selected.Model, Selected.ApiKey,
      Selected.UseResponses, Selected.UseNativeJSON);
    Result.PreferFastResponse := True;
    Result.ReasoningEffort := Effort;
  except
    on Exception do raise EInvalidOperation.Create('Model unavailable or session changed.');
  end;
end;

end.
