unit ai_chatgpt_accounts;

{$mode objfpc}{$H+}

interface

uses Classes, SysUtils, ai_chatgpt_login, ai_chatgpt_vault;

type
  EChatGPTAccountError = class(Exception);

  TChatGPTAccounts = class
  private
    FVault: TChatGPTVault;
  protected
    function Renew(const Login: TChatGPTLogin): TChatGPTLogin; virtual;
    function Revoke(const Login: TChatGPTLogin): Boolean; virtual;
  public
    constructor Create(const DirectoryName: string = '');
    destructor Destroy; override;
    // These read a complete snapshot without waiting for a writer or contacting OpenAI.
    procedure List(IDs, Names: TStrings; out ActiveID: string; SignedOut: TStrings = nil);
    function Snapshot(const ID: string; Slugs, Names: TStrings): TChatGPTLogin;
    // Run mutations and renewal on a worker. ID is the exact issued client ID.
    function EnsureFresh(const ID: string): TChatGPTLogin;
    procedure SaveLogin(const Login: TChatGPTLogin; Slugs, Names: TStrings);
    procedure UseTemporaryLogin(const Login: TChatGPTLogin);
    procedure Select(const ID: string);
    procedure SaveModels(const ID, AccessToken: string; Slugs, Names: TStrings);
    function SignOut(const ID: string): Boolean;
  end;

implementation

uses DateUtils, fpjson, jsonparser;

resourcestring
  SInvalidAccounts = 'The saved ChatGPT accounts could not be read.';
  SChangedAccount = 'The ChatGPT account has changed. Select the account again.';
  SInvalidLogin = 'The ChatGPT session is no longer valid. Sign in again.';
  SInvalidModels = 'The ChatGPT model list is incomplete. Refresh the list.';

const
  Schema = 1;
  RefreshWindowSeconds = 120;

type
  // A writer always takes the cross-process lock *before* reading the current
  // refresh token. No in-memory copy survives the transaction.
  TAccountBook = class
  private
    FWriter: TChatGPTVault;
    FData: TJSONObject;
  public
    Rows: TJSONArray;
    constructor Create(Vault: TChatGPTVault; ForUpdate: Boolean = False);
    destructor Destroy; override;
    function IndexOf(const ID: string): Integer;
    function LoginAt(Index: Integer): TChatGPTLogin;
    function LabelAt(Index: Integer): string;
    procedure ClearSession(Index: Integer);
    procedure Commit;
  end;

function DirectGrant(const Scopes: string): Boolean;
begin
  Result := Pos(' chatgpt.tokens.use.direct ',' ' + Scopes + ' ') > 0;
end;

constructor TAccountBook.Create(Vault: TChatGPTVault; ForUpdate: Boolean);
var Data: string; Doc: TJSONData; I: Integer; Login: TChatGPTLogin;
begin
  inherited Create;
  if ForUpdate then
  begin
    Vault.Lock;
    FWriter := Vault;
  end;
  Data := Vault.Read;
  if Data = '' then
  begin
    Rows := TJSONArray.Create;
    FData := TJSONObject.Create(['schema',Schema,'active','','accounts',Rows]);
    Exit;
  end;
  try
    Doc := GetJSON(Data);
    if not (Doc is TJSONObject) then
    begin
      Doc.Free;
      raise EChatGPTAccountError.Create(SInvalidAccounts);
    end;
    FData := TJSONObject(Doc);
    if (FData.Get('schema',0) <> Schema) or not FData.Find('accounts',Rows) then
      raise EChatGPTAccountError.Create(SInvalidAccounts);
    for I := 0 to Rows.Count-1 do
    begin
      Login := LoginAt(I);
      if (Login.ClientID = '') or (Login.SubjectHash = '') or
         (Trim(Login.AccountLabel) = '') or (IndexOf(Login.ClientID) <> I) or
         ((Login.AccessToken <> '') and not DirectGrant(Login.GrantedScopes)) then
        raise EChatGPTAccountError.Create(SInvalidAccounts);
    end;
    if (FData.Strings['active'] <> '') and (IndexOf(FData.Strings['active']) < 0) then
      raise EChatGPTAccountError.Create(SInvalidAccounts);
  except
    // JSON parser messages may contain fragments of credentials.
    on Exception do raise EChatGPTAccountError.Create(SInvalidAccounts);
  end;
end;

destructor TAccountBook.Destroy;
begin
  FData.Free;
  if Assigned(FWriter) then FWriter.Unlock;
  inherited Destroy;
end;

function TAccountBook.IndexOf(const ID: string): Integer;
var I: Integer;
begin
  for I := 0 to Rows.Count-1 do
    if Rows.Objects[I].Strings['client_id'] = ID then Exit(I);
  Result := -1;
end;

function TAccountBook.LabelAt(Index: Integer): string;
begin
  // Registrations stay in insertion order, even after sign-out. Two workspaces
  // may have the same email and subject but different client IDs.
  Result := Rows.Objects[Index].Strings['label'] + ' (#' + IntToStr(Index+1) + ')';
end;

function TAccountBook.LoginAt(Index: Integer): TChatGPTLogin;
var Row, Session: TJSONObject;
begin
  Result := Default(TChatGPTLogin);
  Row := Rows.Objects[Index];
  Result.ClientID := Row.Strings['client_id'];
  Result.SubjectHash := Row.Strings['subject_hash'];
  Result.AccountLabel := Row.Strings['label'];
  if not Row.Find('session',Session) then Exit;
  Result.AccessToken := Session.Strings['access'];
  Result.RefreshToken := Session.Strings['refresh'];
  Result.GrantedScopes := Session.Strings['scope'];
  Result.ExpiresUTC := UnixToDateTime(Session.Int64s['expires'],True);
  if Session.Int64s['earliest'] <> 0 then
    Result.EarliestRefreshUTC := UnixToDateTime(Session.Int64s['earliest'],True);
end;

procedure TAccountBook.ClearSession(Index: Integer);
var Row: TJSONObject;
begin
  Row := Rows.Objects[Index];
  Row.Delete('session');
  Row.Delete('models');
  if FData.Strings['active'] = Row.Strings['client_id'] then FData.Strings['active'] := '';
end;

procedure TAccountBook.Commit;
begin
  FWriter.Write(FData.AsJSON);
end;

procedure SetSession(Row: TJSONObject; const Login: TChatGPTLogin);
var Earliest: Int64;
begin
  if (Login.ClientID <> Row.Strings['client_id']) or
     (Login.SubjectHash <> Row.Strings['subject_hash']) or
     (Login.AccessToken = '') or (Login.RefreshToken = '') or
     (Login.ExpiresUTC <= LocalTimeToUniversal(Now)) or
     not DirectGrant(Login.GrantedScopes) then
    raise EChatGPTReauthRequired.Create(SInvalidLogin);
  Earliest := 0;
  if Login.EarliestRefreshUTC > 0 then Earliest := DateTimeToUnix(Login.EarliestRefreshUTC,True);
  Row.Objects['session'] := TJSONObject.Create([
    'access',Login.AccessToken,'refresh',Login.RefreshToken,'scope',Login.GrantedScopes,
    'expires',DateTimeToUnix(Login.ExpiresUTC,True),'earliest',Earliest]);
end;

procedure SetModels(Row: TJSONObject; Slugs, Names: TStrings);
var Models: TJSONArray; I: Integer;
begin
  if (Slugs = nil) or (Names = nil) or (Slugs.Count = 0) or (Slugs.Count <> Names.Count) then
    raise EChatGPTAccountError.Create(SInvalidModels);
  Models := TJSONArray.Create;
  Row.Arrays['models'] := Models;
  for I := 0 to Slugs.Count-1 do
  begin
    if (Trim(Slugs[I]) = '') or (Trim(Names[I]) = '') then
      raise EChatGPTAccountError.Create(SInvalidModels);
    Models.Add(TJSONObject.Create(['slug',Slugs[I],'name',Names[I]]));
  end;
end;

constructor TChatGPTAccounts.Create(const DirectoryName: string);
begin
  inherited Create;
  FVault := TChatGPTVault.Create(DirectoryName);
end;

destructor TChatGPTAccounts.Destroy;
begin
  FVault.Free;
  inherited Destroy;
end;

procedure TChatGPTAccounts.List(IDs, Names: TStrings; out ActiveID: string; SignedOut: TStrings);
var Book: TAccountBook; I: Integer;
begin
  Book := TAccountBook.Create(FVault);
  try
    IDs.Clear;
    Names.Clear;
    if Assigned(SignedOut) then SignedOut.Clear;
    ActiveID := Book.FData.Strings['active'];
    for I := 0 to Book.Rows.Count-1 do
    begin
      IDs.Add(Book.Rows.Objects[I].Strings['client_id']);
      Names.Add(Book.LabelAt(I));
      if Assigned(SignedOut) and (Book.LoginAt(I).AccessToken = '') then
        SignedOut.Add(Book.Rows.Objects[I].Strings['client_id']);
    end;
  finally
    Book.Free;
  end;
end;

function TChatGPTAccounts.Snapshot(const ID: string; Slugs, Names: TStrings): TChatGPTLogin;
var Book: TAccountBook; Index, I: Integer; Models: TJSONArray;
begin
  Result := Default(TChatGPTLogin);
  if Assigned(Slugs) then Slugs.Clear;
  if Assigned(Names) then Names.Clear;
  Book := TAccountBook.Create(FVault);
  try
    if ID = '' then Index := Book.IndexOf(Book.FData.Strings['active'])
    else Index := Book.IndexOf(ID);
    if Index < 0 then Exit;
    Result := Book.LoginAt(Index);
    Result.AccountLabel := Book.LabelAt(Index);
    if Result.AccessToken = '' then Exit;
    if not Book.Rows.Objects[Index].Find('models',Models) then
      raise EChatGPTAccountError.Create(SInvalidModels);
    for I := 0 to Models.Count-1 do
    begin
      if Assigned(Slugs) then Slugs.Add(Models.Objects[I].Strings['slug']);
      if Assigned(Names) then Names.Add(Models.Objects[I].Strings['name']);
    end;
  finally
    Book.Free;
  end;
end;

function TChatGPTAccounts.Renew(const Login: TChatGPTLogin): TChatGPTLogin;
begin
  Result := RenewChatGPTLogin(Login);
end;

function TChatGPTAccounts.Revoke(const Login: TChatGPTLogin): Boolean;
begin
  Result := RevokeChatGPTLogin(Login);
end;

function TChatGPTAccounts.EnsureFresh(const ID: string): TChatGPTLogin;
var Book: TAccountBook; Index: Integer; UTC: TDateTime;
begin
  Book := TAccountBook.Create(FVault,True);
  try
    Index := Book.IndexOf(ID);
    if Index < 0 then raise EChatGPTReauthRequired.Create(SInvalidLogin);
    Result := Book.LoginAt(Index);
    if Result.AccessToken = '' then raise EChatGPTReauthRequired.Create(SInvalidLogin);
    UTC := LocalTimeToUniversal(Now);
    if (Result.ExpiresUTC <= IncSecond(UTC,RefreshWindowSeconds)) and
       (Result.RefreshToken <> '') and ((Result.EarliestRefreshUTC <= UTC) or
       (Result.ExpiresUTC <= UTC)) then
    begin
      try
        Result := Renew(Result);
        SetSession(Book.Rows.Objects[Index],Result);
      except
        on E: EChatGPTReauthRequired do
        begin
          Book.ClearSession(Index);
          Book.Commit;
          raise;
        end;
      end;
      // Once the server has rotated the token, persist the replacement even if
      // the requesting worker was canceled during the network operation.
      Book.Commit;
    end
    else if Result.ExpiresUTC <= UTC then
    begin
      Book.ClearSession(Index);
      Book.Commit;
      raise EChatGPTReauthRequired.Create(SInvalidLogin);
    end;
    Result.AccountLabel := Book.LabelAt(Index);
  finally
    Book.Free;
  end;
end;

procedure TChatGPTAccounts.SaveLogin(const Login: TChatGPTLogin; Slugs, Names: TStrings);
var Book: TAccountBook; Index: Integer; Row: TJSONObject;
begin
  if (Login.ClientID = '') or (Login.SubjectHash = '') or (Trim(Login.AccountLabel) = '') then
    raise EChatGPTAccountError.Create(SInvalidLogin);
  Book := TAccountBook.Create(FVault,True);
  try
    Index := Book.IndexOf(Login.ClientID);
    if Index < 0 then
    begin
      Row := TJSONObject.Create(['client_id',Login.ClientID,'subject_hash',Login.SubjectHash]);
      Book.Rows.Add(Row);
    end
    else Row := Book.Rows.Objects[Index];
    Row.Strings['label'] := Login.AccountLabel;
    SetSession(Row,Login);
    SetModels(Row,Slugs,Names);
    Book.FData.Strings['active'] := Login.ClientID;
    Book.Commit;
  finally
    Book.Free;
  end;
end;

procedure TChatGPTAccounts.UseTemporaryLogin(const Login: TChatGPTLogin);
var Book: TAccountBook; Index: Integer;
begin
  if (Login.ClientID = '') or (Login.SubjectHash = '') or (Login.AccessToken = '') or
     (Login.RefreshToken <> '') or not DirectGrant(Login.GrantedScopes) or
     (Login.ExpiresUTC <= LocalTimeToUniversal(Now)) then
    raise EChatGPTReauthRequired.Create(SInvalidLogin);
  Book := TAccountBook.Create(FVault,True);
  try
    Index := Book.IndexOf(Login.ClientID);
    if Index >= 0 then
    begin
      if Book.LoginAt(Index).SubjectHash <> Login.SubjectHash then
        raise EChatGPTReauthRequired.Create(SInvalidLogin);
      Book.ClearSession(Index);
    end;
    Book.FData.Strings['active'] := '';
    Book.Commit;
  finally
    Book.Free;
  end;
end;

procedure TChatGPTAccounts.Select(const ID: string);
var Book: TAccountBook; Index: Integer;
begin
  Book := TAccountBook.Create(FVault,True);
  try
    if ID <> '' then
    begin
      Index := Book.IndexOf(ID);
      if (Index < 0) or (Book.LoginAt(Index).AccessToken = '') then
        raise EChatGPTReauthRequired.Create(SInvalidLogin);
    end;
    Book.FData.Strings['active'] := ID;
    Book.Commit;
  finally
    Book.Free;
  end;
end;

procedure TChatGPTAccounts.SaveModels(const ID, AccessToken: string; Slugs, Names: TStrings);
var Book: TAccountBook; Index: Integer;
begin
  Book := TAccountBook.Create(FVault,True);
  try
    Index := Book.IndexOf(ID);
    if (Index < 0) or (AccessToken = '') or (AccessToken <> Book.LoginAt(Index).AccessToken) then
      raise EChatGPTAccountError.Create(SChangedAccount);
    SetModels(Book.Rows.Objects[Index],Slugs,Names);
    Book.Commit;
  finally
    Book.Free;
  end;
end;

function TChatGPTAccounts.SignOut(const ID: string): Boolean;
var Book: TAccountBook; Index: Integer; Login: TChatGPTLogin;
begin
  Book := TAccountBook.Create(FVault,True);
  try
    Index := Book.IndexOf(ID);
    if Index < 0 then raise EChatGPTAccountError.Create(SChangedAccount);
    Login := Book.LoginAt(Index);
    try
      Result := (Login.RefreshToken = '') or Revoke(Login);
    except
      on Exception do Result := False;
    end;
    Book.ClearSession(Index);
    Book.Commit;
  finally
    Book.Free;
  end;
end;

end.
