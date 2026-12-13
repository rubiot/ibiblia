unit ai_providers;

{$mode objfpc}{$H+}

interface

uses SysUtils;

type
  TAIProviderProtocol = (appOpenAIChat, appOpenAIResponses, appGemini);
  TAIProviderDefinition = record
    Id, DisplayName, BaseURL, KeyURL: string;
    Protocol: TAIProviderProtocol;
    IsBuiltin: Boolean;
  end;

const
  ChatGPTProviderId = 'ChatGPT';
  BuiltinProviderIds: array[0..3] of string = ('OpenAI', 'Google', 'DeepSeek', ChatGPTProviderId);

function UsesChatGPTPlan(const Id: string): Boolean;

function TryBuiltinAIProvider(const Id: string; out Definition: TAIProviderDefinition): Boolean;
procedure ValidateProviderBaseURL(const URL: string);
function NormalizeProviderBaseURL(const URL: string): string;
function CustomProviderDefinition(const Input: TAIProviderDefinition): TAIProviderDefinition;
function IsCustomProviderId(const Id: string): Boolean;

implementation

uses sha1;

resourcestring
  rsChatGPTProvider = 'ChatGPT - my plan';
  rsInvalidEndpoint = 'Enter an HTTPS base URL, or an HTTP URL on this computer (localhost, 127.0.0.1 or [::1]).';
  rsInvalidPortal = 'Enter an HTTPS address for the API key page.';
  rsInvalidProviderName = 'Enter a name for the provider.';
  rsInvalidProtocol = 'Choose Chat Completions or Responses for this provider.';

function UsesChatGPTPlan(const Id: string): Boolean;
begin
  Result := SameText(Id, ChatGPTProviderId);
end;

function TryBuiltinAIProvider(const Id: string; out Definition: TAIProviderDefinition): Boolean;
begin
  Definition := Default(TAIProviderDefinition);
  Definition.Protocol := appOpenAIChat;
  if SameText(Id, 'OpenAI') then
  begin
    Definition.Id := 'OpenAI';
    Definition.BaseURL := 'https://api.openai.com/v1';
    Definition.KeyURL := 'https://platform.openai.com/api-keys';
    Definition.Protocol := appOpenAIResponses;
  end
  else if UsesChatGPTPlan(Id) then
  begin
    Definition.Id := ChatGPTProviderId;
    Definition.BaseURL := 'https://api.openai.com/v1';
    Definition.Protocol := appOpenAIResponses;
    Definition.DisplayName := rsChatGPTProvider;
  end
  else if SameText(Id, 'Google') then
  begin
    Definition.Id := 'Google';
    Definition.BaseURL := 'https://generativelanguage.googleapis.com/v1beta';
    Definition.KeyURL := 'https://aistudio.google.com/apikey';
    Definition.Protocol := appGemini;
  end
  else if SameText(Id, 'DeepSeek') then
  begin
    Definition.Id := 'DeepSeek';
    Definition.BaseURL := 'https://api.deepseek.com';
    Definition.KeyURL := 'https://platform.deepseek.com/api_keys';
  end
  else Exit(False);
  if Definition.DisplayName = '' then Definition.DisplayName := Definition.Id;
  Definition.IsBuiltin := True;
  Result := True;
end;

function IsCustomProviderId(const Id: string): Boolean;
var I: Integer;
begin
  Result := (Length(Id) = 47) and (Copy(Id, 1, 7) = 'custom-');
  if Result then
    for I := 8 to Length(Id) do
      if not (Id[I] in ['0'..'9', 'a'..'f']) then Exit(False);
end;

function NormalizeProviderBaseURL(const URL: string): string;
var S, Scheme, Authority, Host, Port, Path: string;
  Sep, Tail, PortValue, I: Integer;
begin
  S := Trim(URL);
  for I := 1 to Length(S) do
    if (Ord(S[I]) <= 32) or (Ord(S[I]) = 127) or (S[I] in ['\','?','#']) then
      raise EConvertError.Create(rsInvalidEndpoint);
  Sep := Pos('://', S);
  if Sep = 0 then raise EConvertError.Create(rsInvalidEndpoint);
  Scheme := LowerCase(Copy(S, 1, Sep - 1));
  Delete(S, 1, Sep + 2);
  Tail := Pos('/', S);
  if Tail = 0 then Tail := Length(S) + 1;
  Path := Copy(S, Tail, MaxInt);
  Authority := LowerCase(Copy(S, 1, Tail - 1));
  if Authority = '' then raise EConvertError.Create(rsInvalidEndpoint);
  Port := '';
  if Authority[1] = '[' then
  begin
    Sep := Pos(']', Authority);
    if Sep <= 2 then raise EConvertError.Create(rsInvalidEndpoint);
    for I := 2 to Sep - 1 do
      if not (Authority[I] in ['a'..'f','0'..'9',':','.']) then
        raise EConvertError.Create(rsInvalidEndpoint);
    Host := Copy(Authority, 1, Sep);
    Port := Copy(Authority, Sep + 1, MaxInt);
  end
  else
  begin
    Sep := Pos(':', Authority);
    if Sep = 0 then Sep := Length(Authority) + 1;
    Host := Copy(Authority, 1, Sep - 1);
    Port := Copy(Authority, Sep, MaxInt);
    if Host = '' then raise EConvertError.Create(rsInvalidEndpoint);
    for I := 1 to Length(Host) do
      if not (Host[I] in ['a'..'z','0'..'9','.','-']) then
        raise EConvertError.Create(rsInvalidEndpoint);
  end;
  if Port <> '' then
  begin
    if (Port[1] <> ':') or (Length(Port) = 1) then
      raise EConvertError.Create(rsInvalidEndpoint);
    for I := 2 to Length(Port) do
      if not (Port[I] in ['0'..'9']) then raise EConvertError.Create(rsInvalidEndpoint);
    if not TryStrToInt(Copy(Port, 2, MaxInt), PortValue) or
       (PortValue < 1) or (PortValue > 65535) then raise EConvertError.Create(rsInvalidEndpoint);
  end;
  if (Scheme <> 'https') and not ((Scheme = 'http') and
     ((Host = 'localhost') or (Host = '127.0.0.1') or (Host = '[::1]'))) then
    raise EConvertError.Create(rsInvalidEndpoint);
  while (Path <> '') and (Path[Length(Path)] = '/') do Delete(Path, Length(Path), 1);
  Result := Scheme + '://' + Authority + Path;
end;

procedure ValidateProviderBaseURL(const URL: string);
begin
  NormalizeProviderBaseURL(URL);
end;

function CustomProviderDefinition(const Input: TAIProviderDefinition): TAIProviderDefinition;
var I: Integer;
begin
  Result := Input;
  Result.DisplayName := Trim(Input.DisplayName);
  if Result.DisplayName = '' then raise EConvertError.Create(rsInvalidProviderName);
  for I := 1 to Length(Result.DisplayName) do
    if Ord(Result.DisplayName[I]) < 32 then raise EConvertError.Create(rsInvalidProviderName);
  if Input.Protocol = appGemini then raise EConvertError.Create(rsInvalidProtocol);
  Result.BaseURL := NormalizeProviderBaseURL(Input.BaseURL);
  Result.KeyURL := Trim(Input.KeyURL);
  if Result.KeyURL <> '' then
  begin
    ValidateProviderBaseURL(Result.KeyURL);
    if not SameText(Copy(Result.KeyURL, 1, 8), 'https://') then
      raise EConvertError.Create(rsInvalidPortal);
  end;
  Result.IsBuiltin := False;
  { Project credentials bound to this ID cannot follow a change of endpoint. }
  Result.Id := 'custom-' + LowerCase(SHA1Print(SHA1String(Result.BaseURL)));
end;

end.
