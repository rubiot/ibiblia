unit ai_chatgpt_session;

{$mode objfpc}{$H+}

interface

uses Classes, SysUtils;

procedure ActivateChatGPTSession(const Token, Account: string; ExpiresUTC: TDateTime;
  Slugs, Names: TStrings);
procedure ClearChatGPTSession;
procedure UpdateChatGPTModels(const Token: string; Slugs, Names: TStrings);
function ChatGPTAccount: string;
procedure ChatGPTModelChoices(Choices: TStrings);
function ChatGPTModelAvailable(const Model: string): Boolean;
procedure RequireChatGPTModel(const Model: string);
function ChatGPTAccessTokenFor(const Model: string): string;

implementation

uses DateUtils, ai_credential_store;

resourcestring
  SChatGPTLoginRequired = 'Sign in to ChatGPT in AI options to use your plan.';
  SChatGPTChooseModel = 'Choose a model available to your ChatGPT account in AI options.';

var
  SessionLock: TRTLCriticalSection;
  AccessToken, AccountLabel: string;
  ValidUntil: TDateTime;
  Models, Labels: TStringList;

function Connected: Boolean;
begin
  Result := (AccessToken <> '') and (ValidUntil > LocalTimeToUniversal(Now));
end;

procedure SetModels(Slugs, Names: TStrings);
var I: Integer;
begin
  if (Slugs.Count = 0) or (Slugs.Count <> Names.Count) then
    raise EAICredentialError.Create(SChatGPTChooseModel);
  Models.Assign(Slugs);
  Models.CaseSensitive := True;
  Labels.Clear;
  for I := 0 to Slugs.Count - 1 do
    if Names[I] = Slugs[I] then Labels.Add(Slugs[I])
    else Labels.Add(Slugs[I] + '  -  ' + Names[I]);
end;

procedure UpdateChatGPTModels(const Token: string; Slugs, Names: TStrings);
begin
  EnterCriticalSection(SessionLock);
  try
    if not Connected or (Token <> AccessToken) then
      raise EAICredentialError.Create(SChatGPTLoginRequired);
    SetModels(Slugs, Names);
  finally
    LeaveCriticalSection(SessionLock);
  end;
end;

procedure ActivateChatGPTSession(const Token, Account: string; ExpiresUTC: TDateTime;
  Slugs, Names: TStrings);
begin
  if (Token = '') or (Account = '') or (ExpiresUTC <= LocalTimeToUniversal(Now)) then
    raise EAICredentialError.Create(SChatGPTLoginRequired);
  EnterCriticalSection(SessionLock);
  try
    SetModels(Slugs, Names);
    AccessToken := Token;
    AccountLabel := Account;
    ValidUntil := ExpiresUTC;
  finally
    LeaveCriticalSection(SessionLock);
  end;
end;

procedure ClearChatGPTSession;
begin
  EnterCriticalSection(SessionLock);
  try
    AccessToken := '';
    AccountLabel := '';
    ValidUntil := 0;
    Models.Clear;
    Labels.Clear;
  finally
    LeaveCriticalSection(SessionLock);
  end;
end;

function ChatGPTAccount: string;
begin
  EnterCriticalSection(SessionLock);
  try
    if Connected then Result := AccountLabel else Result := '';
  finally
    LeaveCriticalSection(SessionLock);
  end;
end;

procedure ChatGPTModelChoices(Choices: TStrings);
begin
  EnterCriticalSection(SessionLock);
  try
    if Connected then Choices.Assign(Labels) else Choices.Clear;
  finally
    LeaveCriticalSection(SessionLock);
  end;
end;

function ChatGPTModelAvailable(const Model: string): Boolean;
begin
  EnterCriticalSection(SessionLock);
  try
    Result := Connected and (Models.IndexOf(Model) >= 0);
  finally
    LeaveCriticalSection(SessionLock);
  end;
end;

procedure RequireChatGPTModel(const Model: string);
begin
  EnterCriticalSection(SessionLock);
  try
    if not Connected then raise EAICredentialError.Create(SChatGPTLoginRequired);
    if Models.IndexOf(Model) < 0 then raise EAICredentialError.Create(SChatGPTChooseModel);
  finally
    LeaveCriticalSection(SessionLock);
  end;
end;

function ChatGPTAccessTokenFor(const Model: string): string;
begin
  EnterCriticalSection(SessionLock);
  try
    if not Connected then raise EAICredentialError.Create(SChatGPTLoginRequired);
    // Catalog refresh has no selected model yet.
    if (Model <> '') and (Models.IndexOf(Model) < 0) then
      raise EAICredentialError.Create(SChatGPTChooseModel);
    Result := AccessToken;
  finally
    LeaveCriticalSection(SessionLock);
  end;
end;

initialization
  InitCriticalSection(SessionLock);
  Models := TStringList.Create;
  Labels := TStringList.Create;

finalization
  Models.Free;
  Labels.Free;
  DoneCriticalSection(SessionLock);
end.
