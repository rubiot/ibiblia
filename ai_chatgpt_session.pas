unit ai_chatgpt_session;

{$mode objfpc}{$H+}

interface

uses Classes, SysUtils, ai_chatgpt_accounts;

function OpenChatGPTAccounts: TChatGPTAccounts;
procedure ListChatGPTAccounts(IDs, Names, SignedOut: TStrings);
procedure LoadChatGPTAccount(const ID: string);
function ChatGPTAccountID: string;
function ChatGPTSessionError: string;
function ChatGPTSessionVersion: Int64;
procedure CheckChatGPTSession(Version: Int64);
{$IFDEF FPCUNIT}
procedure SetChatGPTTestDirectory(const DirectoryName: string);
{$ENDIF}
procedure ActivateChatGPTSession(const Token, Account: string; ExpiresUTC: TDateTime;
  Slugs, Names: TStrings);
procedure ClearChatGPTSession;
procedure UpdateChatGPTModels(const Token: string; Slugs, Names: TStrings);
function ChatGPTAccount: string;
procedure ChatGPTModelChoices(Choices: TStrings);
function ChatGPTModelAvailable(const Model: string): Boolean;
procedure RequireChatGPTModel(const Model: string);
function ChatGPTAccessTokenFor(const Model: string; Version: Int64 = -1): string;

implementation

uses DateUtils, ai_credential_store, ai_chatgpt_login;

resourcestring
  SChatGPTLoginRequired = 'Sign in to ChatGPT in AI options to use your plan.';
  SChatGPTChooseModel = 'Choose a model available to your ChatGPT account in AI options.';
  SChatGPTChanged = 'The ChatGPT session changed. Try again with the selected account.';

var
  SessionLock: TRTLCriticalSection;
  ActiveID, AccountLabel, RestoreError: string;
  Loaded: Boolean;
  Generation: Int64;
  // Only a grant without a refresh token uses a process-local bearer.
  AccessToken: string;
  ValidUntil: TDateTime;
  Models, Labels: TStringList;
  {$IFDEF FPCUNIT}
  TestDirectory: string;
  {$ENDIF}

function OpenChatGPTAccounts: TChatGPTAccounts;
begin
  {$IFDEF FPCUNIT}
  if TestDirectory = '' then raise EInvalidOperation.Create('No test account directory.');
  Result := TChatGPTAccounts.Create(TestDirectory);
  {$ELSE}
  Result := TChatGPTAccounts.Create;
  {$ENDIF}
end;

procedure ListChatGPTAccounts(IDs, Names, SignedOut: TStrings);
var Accounts: TChatGPTAccounts; LastID: string;
begin
  IDs.Clear;
  Names.Clear;
  SignedOut.Clear;
  {$IFDEF FPCUNIT}
  if TestDirectory = '' then Exit;
  {$ENDIF}
  Accounts := OpenChatGPTAccounts;
  try
    Accounts.List(IDs,Names,LastID,SignedOut);
  finally
    Accounts.Free;
  end;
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

procedure ResetSession;
begin
  Inc(Generation);
  Loaded := True;
  ActiveID := '';
  AccessToken := '';
  AccountLabel := '';
  RestoreError := '';
  ValidUntil := 0;
  Models.Clear;
  Labels.Clear;
end;

{$IFDEF FPCUNIT}
procedure SetChatGPTTestDirectory(const DirectoryName: string);
begin
  EnterCriticalSection(SessionLock);
  try
    ResetSession;
    TestDirectory := DirectoryName;
    Loaded := False;
  finally
    LeaveCriticalSection(SessionLock);
  end;
end;
{$ENDIF}

procedure ReadSnapshot(const ID: string);
var Accounts: TChatGPTAccounts; Login: TChatGPTLogin; Slugs, Names: TStringList;
begin
  ResetSession;
  {$IFDEF FPCUNIT}
  if TestDirectory = '' then Exit;
  {$ENDIF}
  Accounts := OpenChatGPTAccounts;
  try
    Slugs := TStringList.Create;
    Names := TStringList.Create;
    try
      Login := Accounts.Snapshot(ID,Slugs,Names);
      if Login.AccessToken = '' then
      begin
        if ID <> '' then raise EAICredentialError.Create(SChatGPTLoginRequired);
        Exit;
      end;
      SetModels(Slugs,Names);
      ActiveID := Login.ClientID;
      AccountLabel := Login.AccountLabel;
    finally
      Names.Free;
      Slugs.Free;
    end;
  finally
    Accounts.Free;
  end;
end;

procedure LoadChatGPTAccount(const ID: string);
begin
  EnterCriticalSection(SessionLock);
  try
    ReadSnapshot(ID);
  finally
    LeaveCriticalSection(SessionLock);
  end;
end;

procedure EnsureLoaded;
begin
  if Loaded then Exit;
  try
    ReadSnapshot('');
  except
    on E: Exception do RestoreError := E.Message;
  end;
end;

function Connected: Boolean;
begin
  EnsureLoaded;
  Result := (ActiveID <> '') or ((AccessToken <> '') and
    (ValidUntil > LocalTimeToUniversal(Now)));
end;

function ChatGPTAccountID: string;
begin
  EnterCriticalSection(SessionLock);
  try
    EnsureLoaded;
    Result := ActiveID;
  finally
    LeaveCriticalSection(SessionLock);
  end;
end;

function ChatGPTSessionError: string;
begin
  EnterCriticalSection(SessionLock);
  try
    EnsureLoaded;
    Result := RestoreError;
  finally
    LeaveCriticalSection(SessionLock);
  end;
end;

function ChatGPTSessionVersion: Int64;
begin
  EnterCriticalSection(SessionLock);
  try
    EnsureLoaded;
    Result := Generation;
  finally
    LeaveCriticalSection(SessionLock);
  end;
end;

procedure CheckChatGPTSession(Version: Int64);
begin
  if Version <> ChatGPTSessionVersion then
    raise EAICredentialError.Create(SChatGPTChanged);
end;

procedure UpdateChatGPTModels(const Token: string; Slugs, Names: TStrings);
begin
  EnterCriticalSection(SessionLock);
  try
    if not Connected or (Token = '') or (Token <> AccessToken) then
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
    ResetSession;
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
    ResetSession;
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

function ChatGPTAccessTokenFor(const Model: string; Version: Int64): string;
var ID: string; Accounts: TChatGPTAccounts; Login: TChatGPTLogin;
begin
  EnterCriticalSection(SessionLock);
  try
    if not Connected then raise EAICredentialError.Create(SChatGPTLoginRequired);
    if Version < 0 then Version := Generation;
    if Version <> Generation then raise EAICredentialError.Create(SChatGPTChanged);
    // Catalog refresh has no selected model yet.
    if (Model <> '') and (Models.IndexOf(Model) < 0) then
      raise EAICredentialError.Create(SChatGPTChooseModel);
    ID := ActiveID;
    if ID = '' then Exit(AccessToken);
  finally
    LeaveCriticalSection(SessionLock);
  end;
  // Only workers call this path. Never hold the UI snapshot lock during renewal.
  Accounts := OpenChatGPTAccounts;
  try
    try
      Login := Accounts.EnsureFresh(ID);
    except
      on E: EChatGPTReauthRequired do
      begin
        EnterCriticalSection(SessionLock);
        try
          if Version = Generation then ResetSession;
        finally
          LeaveCriticalSection(SessionLock);
        end;
        raise;
      end;
    end;
    CheckChatGPTSession(Version);
    Result := Login.AccessToken;
  finally
    Accounts.Free;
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
