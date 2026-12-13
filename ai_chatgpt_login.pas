unit ai_chatgpt_login;

{$mode objfpc}{$H+}

interface

uses SysUtils;

type
  TChatGPTLogin = record
    AccessToken, RefreshToken, GrantedScopes, AccountLabel: string;
    ExpiresUTC, EarliestRefreshUTC: TDateTime;
    ClientID, SubjectHash: string;
  end;

  EChatGPTLogin = class(Exception);
  EChatGPTReauthRequired = class(EChatGPTLogin);
  TChatGPTBrowserAction = procedure(const URL: string) of object;

  TChatGPTAuthClient = class
  protected
    function AuthRequest(const URL, Body: string): string; virtual;
  public
    function Renew(const Login: TChatGPTLogin): TChatGPTLogin;
    function Revoke(const Login: TChatGPTLogin): Boolean;
  end;

  { One browser authorization, never shared between sign-in attempts. }
  TChatGPTAuthorization = class(TChatGPTAuthClient)
  private
    FAuthority, FRedirect, FHostID, FSavedClient, FSubjectHash: string;
    FState, FNonce, FVerifier, FCode, FClientID: string;
  protected
    procedure ValidateIdentity(const IDToken, JWKS: string;
      out Subject, Email: string); virtual;
  public
    constructor Create(Port: Word; const HostID, SavedClient, SubjectHash: string);
    {$IFDEF MSWINDOWS}
    class function Authorize(const HostID, SavedClient, SubjectHash: string;
      CancelFlag: PLongInt; OpenBrowser: TChatGPTBrowserAction = nil;
      TimeoutMS: Cardinal = 300000): TChatGPTAuthorization; static;
    {$ENDIF}
    function BrowserURL: string;
    function AcceptCallback(const Request: string): Boolean;
    function Exchange(CancelFlag: PLongInt): TChatGPTLogin;
    property ClientID: string read FClientID;
    property SubjectHash: string read FSubjectHash;
  end;

{ Call sign-in, renewal and revocation in a worker. The session owner serializes
  access to each rotating refresh token and protects the replacement on disk. }
function LoginChatGPT(CancelFlag: PLongInt; NewAccount: Boolean = False;
  const SelectedClient: string = ''): TChatGPTLogin;
function RenewChatGPTLogin(const Login: TChatGPTLogin): TChatGPTLogin;
function RevokeChatGPTLogin(const Login: TChatGPTLogin): Boolean;
function RememberChatGPTLogin(const Login: TChatGPTLogin): Boolean;

implementation

uses Classes, DateUtils, fpjson, jsonparser, httpprotocol, ai_chatgpt_crypto,
  ai_chatgpt_http
  {$IFDEF MSWINDOWS}, Windows, WinSock2, ShellApi, Registry, ActiveX{$ENDIF};

const
  AuthorizationURL = 'https://auth.openai.com/api/accounts/authorize';
  TokenURL = 'https://auth.openai.com/api/accounts/oauth/token';
  RevokeURL = 'https://auth.openai.com/api/accounts/oauth/revoke';
  JWKSURL = 'https://auth.openai.com/.well-known/jwks.json';
  Resource = 'https://api.openai.com/v1';
  InitialClient = 'dynamic_agent_client';
  DirectScope = 'chatgpt.tokens.use.direct';
  RequestedScopes = 'openid profile email offline_access resource.invoke ' + DirectScope;
  CallbackPath = '/auth/callback';

resourcestring
  SLoginLocal = 'Could not start the local ChatGPT sign-in listener.';
  SLoginBrowser = 'Could not open the browser for ChatGPT sign-in.';
  SLoginReturn = 'Return to iBiblia to finish signing in. You may close this tab.';
  SLoginInvalid = 'The ChatGPT sign-in response was invalid. Please try again.';
  SLoginDenied = 'ChatGPT sign-in was declined or canceled.';
  SLoginTimeout = 'ChatGPT sign-in timed out. Please try again.';
  SLoginPermission = 'This account did not authorize use of its ChatGPT plan. Check permissions or choose another account.';
  SLoginMismatch = 'The ChatGPT account does not match the saved registration. Use the original account or connect a different one.';
  SLoginStorage = 'Could not save the ChatGPT registration for this Windows user.';
  SLoginRenew = 'Could not renew the ChatGPT session. Try again later.';
  SLoginReauth = 'Your ChatGPT session is no longer valid. Sign in again.';
  SLoginTooEarly = 'ChatGPT is not ready to renew this session yet. Try again later.';

procedure CheckCanceled(Flag: PLongInt);
begin
  if (Flag <> nil) and (System.InterlockedCompareExchange(Flag^, 0, 0) <> 0) then
    raise EChatGPTLogin.Create(SLoginDenied);
end;

function IsOpaqueID(const Value: string): Boolean;
var C: Char;
begin
  Result := (Length(Value) > 0) and (Length(Value) <= 255);
  if Result then
    for C in Value do
      if not (C in ['a'..'z', 'A'..'Z', '0'..'9', '_', '-', '.']) then Exit(False);
end;

constructor TChatGPTAuthorization.Create(Port: Word;
  const HostID, SavedClient, SubjectHash: string);
begin
  inherited Create;
  if (Port = 0) or (HostID = '') or ((SavedClient <> '') and
     ((SavedClient = InitialClient) or not IsOpaqueID(SavedClient) or
      (SubjectHash = ''))) then raise EChatGPTLogin.Create(SLoginInvalid);
  FAuthority := '127.0.0.1:' + IntToStr(Port);
  FRedirect := 'http://' + FAuthority + CallbackPath;
  FHostID := HostID;
  FSavedClient := SavedClient;
  FSubjectHash := SubjectHash;
  FState := ChatGPTRandomURL;
  FNonce := ChatGPTRandomURL;
  FVerifier := ChatGPTRandomURL;
end;

function TChatGPTAuthorization.BrowserURL: string;
begin
  Result := AuthorizationURL + '?client_id=';
  if FSavedClient = '' then
    Result := Result + InitialClient + '&agent_name_hint=iB%C3%ADblia'
  else
    Result := Result + HTTPEncode(FSavedClient);
  Result := Result + '&ext_agent_host_id=' + HTTPEncode(FHostID) +
    '&response_type=code&redirect_uri=' + HTTPEncode(FRedirect) +
    '&resource=' + HTTPEncode(Resource) + '&scope=' + HTTPEncode(RequestedScopes) +
    '&state=' + FState + '&nonce=' + FNonce +
    '&code_challenge_method=S256&code_challenge=' + ChatGPTChallenge(FVerifier);
end;

function QueryFields(const Query: string; Fields: TStrings): Boolean;
var Pair, Name, Value: string; P, I: Integer; C: Char;
begin
  Result := False;
  for Pair in Query.Split(['&']) do
  begin
    P := Pos('=', Pair);
    if P < 2 then Exit;
    for I := 1 to Length(Pair) do
      if (Pair[I] = '%') and ((I + 2 > Length(Pair)) or
        not (Pair[I+1] in ['0'..'9', 'A'..'F', 'a'..'f']) or
        not (Pair[I+2] in ['0'..'9', 'A'..'F', 'a'..'f'])) then Exit;
    Name := HTTPDecode(Copy(Pair, 1, P-1));
    Value := HTTPDecode(Copy(Pair, P+1, MaxInt));
    if not IsOpaqueID(Name) or (Fields.IndexOfName(Name) >= 0) then Exit;
    for C in Value do
      if (C < ' ') or (C = #127) then Exit;
    Fields.Add(Name + '=' + Value);
  end;
  Result := True;
end;

function TChatGPTAuthorization.AcceptCallback(const Request: string): Boolean;
const Prefix = 'GET ' + CallbackPath + '?';
var
  Lines, Fields: TStringList;
  First, Issued, Code: string;
  I, P, Hosts: Integer;
begin
  Result := False;
  if (FClientID <> '') or (Length(Request) > 16384) or (Pos(#0, Request) <> 0) or
     (Pos(#13#10#13#10, Request) = 0) then Exit;
  Lines := TStringList.Create;
  Fields := TStringList.Create;
  try
    Lines.Text := Request;
    First := Lines[0];
    if not First.StartsWith(Prefix) then Exit;
    Delete(First, 1, Length(Prefix));
    P := Pos(' ', First);
    if (P <= 1) or (Copy(First, P+1, MaxInt) <> 'HTTP/1.1') then Exit;
    Hosts := 0;
    for I := 1 to Lines.Count-1 do
    begin
      if Lines[I] = '' then Break;
      if SameText(Copy(Lines[I], 1, 5), 'Host:') then
      begin
        if Trim(Copy(Lines[I], 6, MaxInt)) <> FAuthority then Exit;
        Inc(Hosts);
      end;
    end;
    Fields.CaseSensitive := True;
    if (Hosts <> 1) or not QueryFields(Copy(First, 1, P-1), Fields) or
       (Fields.Values['state'] <> FState) then Exit;
    if Fields.IndexOfName('error') >= 0 then
      raise EChatGPTLogin.Create(SLoginDenied);
    Issued := Fields.Values['client_id'];
    Code := Fields.Values['code'];
    if (Issued = '') and (Fields.IndexOfName('client_id') < 0) then
      Issued := FSavedClient;
    if (Code = '') or not IsOpaqueID(Issued) or (Issued = InitialClient) or
       ((FSavedClient <> '') and (Issued <> FSavedClient)) then
      raise EChatGPTLogin.Create(SLoginInvalid);
    FClientID := Issued;
    FCode := Code;
    Result := True;
  finally
    Fields.Free;
    Lines.Free;
  end;
end;

function TChatGPTAuthClient.AuthRequest(const URL, Body: string): string;
begin
  Result := ChatGPTAuthRequest(URL, Body);
end;

procedure TChatGPTAuthorization.ValidateIdentity(const IDToken, JWKS: string;
  out Subject, Email: string);
begin
  ValidateChatGPTIDToken(IDToken, JWKS, FClientID, FNonce, Subject, Email);
end;

function EarliestRefresh(Obj: TJSONObject; Expiry: TDateTime): TDateTime;
var Field: TJSONData; Stamp: Int64;
begin
  Field := Obj.Find('earliest_refresh_at');
  if (Field = nil) or (Field.JSONType = jtNull) then Exit(0);
  // Keep a successfully rotated grant even if a new timestamp format appears.
  // In that case defer renewal until expiry.
  Result := Expiry;
  if not (Field.JSONType in [jtString, jtNumber]) then Exit;
  if TryStrToInt64(Field.AsString, Stamp) then
  begin
    if Stamp = 0 then Exit(0);
    if Stamp >= 1000000000000 then Stamp := (Stamp div 1000) + Ord(Stamp mod 1000 <> 0);
    if (Stamp > 0) and (Stamp <= 253402300799) then
      Result := UnixToDateTime(Stamp, True);
  end
  else if not TryISO8601ToDate(Field.AsString, Result, True) then
    Result := Expiry;
end;

function ValidToken(const Value: string): Boolean;
var C: Char;
begin
  Result := Value <> '';
  for C in Value do
    if (Ord(C) < 33) or (Ord(C) > 126) then Exit(False);
end;

procedure ReadGrant(const Reply: string; RequestedAt: TDateTime; Refresh: Boolean;
  var Login: TChatGPTLogin; out IDToken: string);
var
  Data: TJSONData;
  Obj: TJSONObject;
  Lifetime: Int64;
  Scopes, Access, Replacement: string;
begin
  Data := nil;
  IDToken := '';
  try
    try
      Data := GetJSON(Reply);
      if not (Data is TJSONObject) then raise EChatGPTLogin.Create(SLoginInvalid);
      Obj := TJSONObject(Data);
      if not Refresh then
      begin
        IDToken := Obj.Get('id_token', '');
        if IDToken = '' then raise EChatGPTLogin.Create(SLoginInvalid);
      end;
      Scopes := Trim(Obj.Get('scope', ''));
      // OAuth can omit scope on renewal when the grant is unchanged.
      if Refresh and (Obj.Find('scope') = nil) then Scopes := Login.GrantedScopes;
      if Pos(' ' + DirectScope + ' ', ' ' + Scopes + ' ') = 0 then
      begin
        if Refresh then raise EChatGPTReauthRequired.Create(SLoginPermission);
        raise EChatGPTLogin.Create(SLoginPermission);
      end;
      Access := Obj.Get('access_token', '');
      Replacement := Obj.Get('refresh_token', '');
      if not Refresh and (Pos(' offline_access ', ' ' + Scopes + ' ') = 0) then
        Replacement := '';
      Lifetime := Obj.Get('expires_in', Int64(0));
      if not ValidToken(Access) or (Lifetime <= 0) or (Lifetime > High(Integer)) or
        not SameText(Obj.Get('token_type', ''), 'Bearer') or
        ((Replacement <> '') and not ValidToken(Replacement)) or
        (Refresh and ((Replacement = '') or (Replacement = Login.RefreshToken))) then
        raise EChatGPTLogin.Create(SLoginInvalid);
      Login.ExpiresUTC := IncSecond(RequestedAt, Lifetime);
      Login.EarliestRefreshUTC := EarliestRefresh(Obj, Login.ExpiresUTC);
      Login.GrantedScopes := Scopes;
      Login.AccessToken := Access;
      Login.RefreshToken := Replacement;
    except
      on E: EChatGPTLogin do raise;
      on Exception do raise EChatGPTLogin.Create(SLoginInvalid);
    end;
  finally
    Data.Free;
  end;
end;

function TChatGPTAuthorization.Exchange(CancelFlag: PLongInt): TChatGPTLogin;
var
  Body, Reply, IDToken, JWKS, Subject, Email, Digest: string;
  RequestedAt: TDateTime;
begin
  CheckCanceled(CancelFlag);
  if FCode = '' then raise EChatGPTLogin.Create(SLoginInvalid);
  Body := 'grant_type=authorization_code&client_id=' + HTTPEncode(FClientID) +
    '&code=' + HTTPEncode(FCode) + '&code_verifier=' + FVerifier +
    '&redirect_uri=' + HTTPEncode(FRedirect) + '&resource=' + HTTPEncode(Resource);
  FCode := '';
  RequestedAt := LocalTimeToUniversal(Now);
  Reply := AuthRequest(TokenURL, Body);
  CheckCanceled(CancelFlag);
  Result := Default(TChatGPTLogin);
  ReadGrant(Reply, RequestedAt, False, Result, IDToken);
  JWKS := AuthRequest(JWKSURL, '');
  CheckCanceled(CancelFlag);
  // ID tokens are transient. Reauthorization uses the saved client and the
  // browser's account selector, without credentials or hints in the URL.
  ValidateIdentity(IDToken, JWKS, Subject, Email);
  Digest := ChatGPTChallenge(Subject);
  if (Subject = '') or ((FSubjectHash <> '') and (FSubjectHash <> Digest)) then
    raise EChatGPTLogin.Create(SLoginMismatch);
  FSubjectHash := Digest;
  Result.ClientID := FClientID;
  Result.SubjectHash := Digest;
  Result.AccountLabel := Email;
  if Result.AccountLabel = '' then Result.AccountLabel := 'ChatGPT';
end;

function TChatGPTAuthClient.Renew(const Login: TChatGPTLogin): TChatGPTLogin;
var
  Reply, UnusedIDToken: string;
  RequestedAt: TDateTime;
  Updated: TChatGPTLogin;
begin
  if not ValidToken(Login.RefreshToken) or not IsOpaqueID(Login.ClientID) or
     (Login.ClientID = InitialClient) then
    raise EChatGPTReauthRequired.Create(SLoginReauth);
  RequestedAt := LocalTimeToUniversal(Now);
  if RequestedAt < Login.EarliestRefreshUTC then
    raise EChatGPTLogin.Create(SLoginTooEarly);
  // Do not retry a rotating credential after an ambiguous transport failure.
  try
    Reply := AuthRequest(TokenURL, 'grant_type=refresh_token&client_id=' +
      HTTPEncode(Login.ClientID) + '&refresh_token=' + HTTPEncode(Login.RefreshToken) +
      '&resource=' + HTTPEncode(Resource));
    Updated := Login;
    ReadGrant(Reply, RequestedAt, True, Updated, UnusedIDToken);
    Result := Updated;
  except
    on E: EChatGPTReauthRequired do raise;
    on E: EChatGPTRequestError do
    begin
      if E.RefreshRejected then raise EChatGPTReauthRequired.Create(SLoginReauth);
      raise EChatGPTLogin.Create(SLoginRenew);
    end;
    on E: EAbort do raise;
    on Exception do raise EChatGPTLogin.Create(SLoginRenew);
  end;
end;

function TChatGPTAuthClient.Revoke(const Login: TChatGPTLogin): Boolean;
var Body: string; Attempt: Integer;
begin
  Result := False;
  if not ValidToken(Login.RefreshToken) or not IsOpaqueID(Login.ClientID) or
     (Login.ClientID = InitialClient) then Exit;
  Body := 'token=' + HTTPEncode(Login.RefreshToken) +
    '&token_type_hint=refresh_token&client_id=' + HTTPEncode(Login.ClientID);
  for Attempt := 1 to 2 do
  begin
    if Attempt > 1 then Sleep(250);
    try
      // The revocation endpoint confirms success with an empty HTTP 200.
      Exit(Trim(AuthRequest(RevokeURL, Body)) = '');
    except
      on E: EChatGPTRequestError do
        if (E.Status <> 0) and ((E.Status < 500) or (E.Status >= 600)) then Exit;
      on E: EOSError do ; // Retry one transport failure.
      on Exception do Exit;
    end;
  end;
end;

function RenewChatGPTLogin(const Login: TChatGPTLogin): TChatGPTLogin;
var Client: TChatGPTAuthClient;
begin
  Client := TChatGPTAuthClient.Create;
  try
    Result := Client.Renew(Login);
  finally
    Client.Free;
  end;
end;

function RevokeChatGPTLogin(const Login: TChatGPTLogin): Boolean;
var Client: TChatGPTAuthClient;
begin
  Client := TChatGPTAuthClient.Create;
  try
    Result := Client.Revoke(Login);
  finally
    Client.Free;
  end;
end;

{$IFDEF MSWINDOWS}
function Readable(Socket: TSocket): Boolean;
var Readers: TFDSet; Delay: TTimeVal; N: LongInt;
begin
  FD_ZERO(Readers);
  FD_SET(Socket, Readers);
  Delay.tv_sec := 0;
  Delay.tv_usec := 100000;
  N := WinSock2.select(0, @Readers, nil, nil, @Delay);
  if N = SOCKET_ERROR then raise EChatGPTLogin.Create(SLoginLocal);
  Result := N > 0;
end;

function ReadRequest(Socket: TSocket; CancelFlag: PLongInt): string;
var
  Buffer: array[0..2047] of Byte;
  N, Size: Integer;
  Started: QWord;
begin
  Result := '';
  Started := GetTickCount64;
  while (GetTickCount64 - Started < 2000) and (Length(Result) < 16384) do
  begin
    CheckCanceled(CancelFlag);
    if not Readable(Socket) then Continue;
    N := WinSock2.recv(Socket, PChar(@Buffer[0]), SizeOf(Buffer), 0);
    if N <= 0 then Exit('');
    Size := Length(Result);
    SetLength(Result, Size + N);
    Move(Buffer[0], Result[Size+1], N);
    if Pos(#13#10#13#10, Result) <> 0 then Exit;
  end;
  Result := '';
end;

procedure AnswerBrowser(Socket: TSocket; Valid: Boolean);
var Status, Reply, Body: string;
begin
  if Valid then
  begin
    Status := '200 OK';
    Body := SLoginReturn;
  end
  else
  begin
    Status := '400 Bad Request';
    Body := SLoginInvalid;
  end;
  Reply := 'HTTP/1.1 ' + Status + #13#10 +
    'Content-Type: text/plain; charset=utf-8'#13#10 +
    'Cache-Control: no-store'#13#10'Referrer-Policy: no-referrer'#13#10 +
    'Content-Security-Policy: default-src ''none'''#13#10 +
    'Connection: close'#13#10'Content-Length: ' + IntToStr(Length(Body)) + #13#10#13#10 + Body;
  WinSock2.send(Socket, PChar(Reply), Length(Reply), 0);
end;

procedure LaunchBrowser(const URL: string);
var Initialized: Boolean;
begin
  Initialized := CoInitializeEx(nil, COINIT_APARTMENTTHREADED) >= 0;
  try
    if ShellExecuteW(0, 'open', PWideChar(UTF8Decode(URL)), nil, nil, SW_SHOWNORMAL) <= 32 then
      raise EChatGPTLogin.Create(SLoginBrowser);
  finally
    if Initialized then CoUninitialize;
  end;
end;

procedure WaitForCallback(Listener: TSocket; Attempt: TChatGPTAuthorization;
  CancelFlag: PLongInt; TimeoutMS: Cardinal);
var
  Started: QWord;
  Client: TSocket;
  Valid: Boolean;
begin
  Started := GetTickCount64;
  while GetTickCount64 - Started < TimeoutMS do
  begin
    CheckCanceled(CancelFlag);
    if not Readable(Listener) then Continue;
    Client := WinSock2.accept(Listener, nil, nil);
    if Client = INVALID_SOCKET then Continue;
    Valid := False;
    try
      Valid := Attempt.AcceptCallback(ReadRequest(Client, CancelFlag));
    finally
      AnswerBrowser(Client, Valid);
      CloseSocket(Client);
    end;
    if Valid then Exit;
  end;
  raise EChatGPTLogin.Create(SLoginTimeout);
end;

class function TChatGPTAuthorization.Authorize(const HostID, SavedClient,
  SubjectHash: string; CancelFlag: PLongInt; OpenBrowser: TChatGPTBrowserAction;
  TimeoutMS: Cardinal): TChatGPTAuthorization;
var
  WSA: TWSAData;
  Addr: TSockAddrIn;
  N, Exclusive: LongInt;
  Listener: TSocket;
begin
  CheckCanceled(CancelFlag);
  if WSAStartup($0202, WSA) <> 0 then raise EChatGPTLogin.Create(SLoginLocal);
  try
    Listener := WinSock2.socket(AF_INET, SOCK_STREAM, IPPROTO_TCP);
    if Listener = INVALID_SOCKET then raise EChatGPTLogin.Create(SLoginLocal);
    try
      FillChar(Addr, SizeOf(Addr), 0);
      Addr.sin_family := AF_INET;
      Addr.sin_addr.S_addr := htonl(INADDR_LOOPBACK);
      N := SizeOf(Addr);
      Exclusive := 1;
      if (setsockopt(Listener, SOL_SOCKET, SO_EXCLUSIVEADDRUSE, @Exclusive,
           SizeOf(Exclusive)) <> 0) or
         (WinSock2.bind(Listener, @Addr, N) <> 0) or
         (getsockname(Listener, Addr, N) <> 0) or
         (WinSock2.listen(Listener, 4) <> 0) then
        raise EChatGPTLogin.Create(SLoginLocal);
      Result := TChatGPTAuthorization.Create(ntohs(Addr.sin_port), HostID, SavedClient, SubjectHash);
      try
        CheckCanceled(CancelFlag);
        if Assigned(OpenBrowser) then OpenBrowser(Result.BrowserURL)
        else LaunchBrowser(Result.BrowserURL);
        WaitForCallback(Listener, Result, CancelFlag, TimeoutMS);
      except
        Result.Free;
        raise;
      end;
    finally
      CloseSocket(Listener);
    end;
  finally
    WSACleanup;
  end;
end;

function RegistrationKey: TRegistry;
begin
  Result := TRegistry.Create(KEY_READ or KEY_WRITE);
  try
    Result.RootKey := HKEY_CURRENT_USER;
    if not Result.OpenKey('Software\iBiblia\ChatGPT', True) then
      raise EChatGPTLogin.Create(SLoginStorage);
  except
    Result.Free;
    raise;
  end;
end;

function LoginChatGPT(CancelFlag: PLongInt; NewAccount: Boolean;
  const SelectedClient: string): TChatGPTLogin;
var
  Reg: TRegistry;
  HostID, SavedClient, SubjectHash: string;
  Id: TGUID;
  Attempt: TChatGPTAuthorization;
begin
  CheckCanceled(CancelFlag);
  if (SelectedClient <> '') and (NewAccount or not IsOpaqueID(SelectedClient) or
     (SelectedClient = InitialClient)) then raise EChatGPTLogin.Create(SLoginInvalid);
  Reg := RegistrationKey;
  try
    HostID := '';
    if Reg.ValueExists('HostID') then HostID := Reg.ReadString('HostID');
    if HostID = '' then
    begin
      if CreateGUID(Id) <> 0 then raise EChatGPTLogin.Create(SLoginStorage);
      HostID := 'urn:uuid:' + LowerCase(Copy(GUIDToString(Id), 2, 36));
      Reg.WriteString('HostID', HostID);
    end;
    SavedClient := SelectedClient;
    SubjectHash := '';
    if not NewAccount and (SavedClient = '') and Reg.ValueExists('LastClient') then
      SavedClient := Reg.ReadString('LastClient');
    if IsOpaqueID(SavedClient) and Reg.ValueExists('Account.' + SavedClient) then
      SubjectHash := Reg.ReadString('Account.' + SavedClient);
    if (SavedClient <> '') and (SubjectHash = '') then
      raise EChatGPTLogin.Create(SLoginMismatch);
  finally
    Reg.Free;
  end;
  Attempt := TChatGPTAuthorization.Authorize(HostID, SavedClient, SubjectHash, CancelFlag);
  try
    Result := Attempt.Exchange(CancelFlag);
    CheckCanceled(CancelFlag);
  finally
    Attempt.Free;
  end;
end;

function RememberChatGPTLogin(const Login: TChatGPTLogin): Boolean;
var Reg: TRegistry; Previous, Name: string;
begin
  { Commit only after model discovery, while the options task is still active.
    Distinct workspaces can have the same subject but different client IDs. }
  if not IsOpaqueID(Login.ClientID) or (Login.ClientID = InitialClient) or
     (Length(Login.SubjectHash) <> 43) or not IsOpaqueID(Login.SubjectHash) or
     (Login.ExpiresUTC <= LocalTimeToUniversal(Now)) then
    raise EChatGPTLogin.Create(SLoginInvalid);
  Reg := RegistrationKey;
  try
    Name := 'Account.' + Login.ClientID;
    Previous := '';
    if Reg.ValueExists(Name) then Previous := Reg.ReadString(Name);
    if (Previous <> '') and (Previous <> Login.SubjectHash) then
      raise EChatGPTLogin.Create(SLoginMismatch);
    Reg.WriteString(Name, Login.SubjectHash);
    Reg.WriteString('LastClient', Login.ClientID);
    Result := Previous = '';
  finally
    Reg.Free;
  end;
end;
{$ELSE}
function RememberChatGPTLogin(const Login: TChatGPTLogin): Boolean;
begin
  Result := False;
  raise EChatGPTLogin.Create(SLoginLocal);
end;

function LoginChatGPT(CancelFlag: PLongInt; NewAccount: Boolean;
  const SelectedClient: string): TChatGPTLogin;
begin
  Result := Default(TChatGPTLogin);
  raise EChatGPTLogin.Create(SLoginLocal);
end;
{$ENDIF}

end.
