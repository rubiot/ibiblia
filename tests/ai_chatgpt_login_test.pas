unit ai_chatgpt_login_test;

{$mode objfpc}{$H+}

interface

uses fpcunit, testregistry;

type
  TChatGPTLoginTests = class(TTestCase)
  {$IFDEF MSWINDOWS}
  private
    FClient: PtrUInt;
    FCancel: LongInt;
    procedure SendLocalCallback(const URL: string);
    procedure CancelBrowser(const URL: string);
  {$ENDIF}
  published
    {$IFDEF MSWINDOWS}
    procedure LocalCallbackRoundTrip;
    procedure CancelWhileListenerIsOpen;
    {$ENDIF}
    procedure DynamicRegistrationUsesBoundBrowserAndExchangeParameters;
    procedure SameSubjectKeepsSeparateWorkspaceRegistrations;
    procedure SavedRegistrationRejectsChangedClientAndIdentity;
    procedure CallbackRejectsWrongOriginStateAndDuplicateParameters;
    procedure DeclinedCallbackNeverExchangesCode;
    procedure MissingDirectGrantDoesNotAuthorizePlan;
    procedure BrokenTokenReplyDoesNotLeakCredentials;
    procedure CancelBeforeExchangeOrOpeningBrowser;
    procedure LoginRetainsGrantedScopesAndOptionalRenewal;
    procedure RefreshRotatesBothTokensAndPreservesRegistration;
    procedure RefreshHonorsEarliestTimeAndRemovedPermission;
    procedure InvalidatedRefreshRequiresNewSignIn;
    procedure FailedRenewalPreservesCredentialsAndHidesErrors;
    procedure RevocationConfirmsEmptySuccessAndRetriesServerFailure;
    procedure RevocationReportsUnconfirmedFailures;
    procedure InvalidRegistrationAndRevokeDestinationRejected;
  end;

implementation

uses SysUtils, DateUtils, httpprotocol, ai_chatgpt_login, ai_chatgpt_crypto, ai_chatgpt_http
  {$IFDEF MSWINDOWS}, WinSock2, URIParser{$ENDIF};

const
  TestHostID = 'urn:uuid:c0a8011e-0123-4567-89ab-0123456789ab';
  TestSubject = 'example_user';
  DirectScope = 'chatgpt.tokens.use.direct';

type
  TSessionClient = class(TChatGPTAuthClient)
  public
    URLSent, FormSent, Response, ErrorBody: string;
    Requests, Status, FailuresLeft: Integer;
    function AuthRequest(const URL, Body: string): string; override;
  end;

  TTestAuthorization = class(TChatGPTAuthorization)
  public
    TokenReply, TokenForm: string;
    Requests: Integer;
    constructor Start(Returning: Boolean = False);
    function Callback(const Params: string): string;
    function AuthRequest(const URL, Body: string): string; override;
    procedure ValidateIdentity(const IDToken, JWKS: string;
      out Subject, Email: string); override;
  end;

function TSessionClient.AuthRequest(const URL, Body: string): string;
begin
  Inc(Requests);
  URLSent := URL;
  FormSent := Body;
  if FailuresLeft > 0 then
  begin
    Dec(FailuresLeft);
    if Status = 0 then raise EOSError.Create('synthetic-secret');
    RaiseChatGPTHTTPFailure(ErrorBody, Status);
  end;
  Result := Response;
end;

function SavedLogin: TChatGPTLogin;
begin
  Result := Default(TChatGPTLogin);
  Result.AccessToken := 'old-access';
  Result.RefreshToken := 'old+refresh=&';
  Result.AccountLabel := 'test@example.invalid';
  Result.SubjectHash := ChatGPTChallenge(TestSubject);
  Result.ClientID := 'oaiapp_test';
  Result.GrantedScopes := 'openid offline_access ' + DirectScope;
end;

function Param(const URL, Name: string): string;
var Item, S: string;
begin
  S := Copy(URL, Pos('?', URL)+1, MaxInt);
  for Item in S.Split(['&']) do
    if Item.StartsWith(Name+'=') then Exit(HTTPDecode(Copy(Item, Length(Name)+2, MaxInt)));
  Result := '';
end;

{$IFDEF MSWINDOWS}
procedure TChatGPTLoginTests.SendLocalCallback(const URL: string);
var Redirect: TURI; Addr: TSockAddrIn; Request: string; Timeout: LongInt;
begin
  Redirect := ParseURI(Param(URL, 'redirect_uri'));
  AssertEquals('127.0.0.1', Redirect.Host);
  AssertTrue(Redirect.Port <> 0);
  FClient := WinSock2.socket(AF_INET, SOCK_STREAM, IPPROTO_TCP);
  AssertTrue(FClient <> INVALID_SOCKET);
  Timeout := 2000;
  AssertTrue(setsockopt(FClient, SOL_SOCKET, SO_RCVTIMEO, @Timeout, SizeOf(Timeout)) = 0);
  FillChar(Addr, SizeOf(Addr), 0);
  Addr.sin_family := AF_INET;
  Addr.sin_addr.S_addr := htonl(INADDR_LOOPBACK);
  Addr.sin_port := htons(Redirect.Port);
  AssertTrue(WinSock2.connect(FClient, @Addr, SizeOf(Addr)) = 0);
  Request := 'GET /auth/callback?code=synthetic&client_id=oaiapp_test&state=' +
    Param(URL, 'state') + ' HTTP/1.1'#13#10'Host: 127.0.0.1:' + IntToStr(Redirect.Port) +
    #13#10'X-Test: ' + StringOfChar('x', 2400) + #13#10#13#10;
  AssertEquals(Length(Request), WinSock2.send(FClient, PChar(Request), Length(Request), 0));
end;

procedure TChatGPTLoginTests.LocalCallbackRoundTrip;
var WSA: TWSAData; A: TChatGPTAuthorization; N: Integer;
  Reply: string; Buffer: array[0..2047] of Char;
begin
  AssertEquals(0, WSAStartup($0202, WSA));
  FClient := INVALID_SOCKET;
  A := nil;
  try
    A := TChatGPTAuthorization.Authorize(TestHostID, '', '', nil,
      @SendLocalCallback, 2000);
    AssertEquals('oaiapp_test', A.ClientID);
    N := WinSock2.recv(FClient, PChar(@Buffer[0]), SizeOf(Buffer), 0);
    AssertTrue(N > 0);
    SetString(Reply, PChar(@Buffer[0]), N);
    AssertTrue(Reply.StartsWith('HTTP/1.1 200 OK'#13#10));
    AssertTrue(Pos('Cache-Control: no-store', Reply) > 0);
    AssertTrue(Pos('synthetic', Reply) = 0);
  finally
    A.Free;
    if FClient <> INVALID_SOCKET then CloseSocket(FClient);
    WSACleanup;
  end;
end;

procedure TChatGPTLoginTests.CancelBrowser(const URL: string);
begin
  System.InterlockedExchange(FCancel, 1);
end;

procedure TChatGPTLoginTests.CancelWhileListenerIsOpen;
begin
  FCancel := 0;
  try
    TChatGPTAuthorization.Authorize(TestHostID, '', '', @FCancel,
      @CancelBrowser, 2000).Free;
    Fail('Cancellation ignored');
  except on E: EChatGPTLogin do AssertEquals(1, FCancel); end;
end;
{$ENDIF}

constructor TTestAuthorization.Start(Returning: Boolean);
begin
  if Returning then
    inherited Create(54321, TestHostID, 'oaiapp_stored', ChatGPTChallenge(TestSubject))
  else
    inherited Create(54321, TestHostID, '', '');
  TokenReply := '{"id_token":"synthetic-id","access_token":"synthetic-access",' +
    '"token_type":"Bearer","expires_in":3600,' +
    '"scope":"offline_access chatgpt.tokens.use.direct resource.invoke"}';
end;

function TTestAuthorization.Callback(const Params: string): string;
begin
  Result := 'GET /auth/callback?state=' + Param(BrowserURL, 'state') + Params +
    ' HTTP/1.1'#13#10'Host: 127.0.0.1:54321'#13#10#13#10;
end;

function TTestAuthorization.AuthRequest(const URL, Body: string): string;
begin
  Inc(Requests);
  if (URL = 'https://auth.openai.com/api/accounts/oauth/token') and (Body <> '') then
  begin
    TokenForm := Body;
    Exit(TokenReply);
  end;
  if (URL = 'https://auth.openai.com/.well-known/jwks.json') and (Body = '') then
    Exit('synthetic-keys');
  raise Exception.Create('Unexpected OAuth request');
end;

procedure TTestAuthorization.ValidateIdentity(const IDToken, JWKS: string;
  out Subject, Email: string);
begin
  if (IDToken <> 'synthetic-id') or (JWKS <> 'synthetic-keys') then
    raise Exception.Create('Unexpected validation inputs');
  Subject := TestSubject;
  Email := 'test@example.invalid';
end;

procedure TChatGPTLoginTests.DynamicRegistrationUsesBoundBrowserAndExchangeParameters;
var A, B: TTestAuthorization; URL, Verifier: string; Session: TChatGPTLogin;
begin
  A := TTestAuthorization.Start;
  B := TTestAuthorization.Start;
  try
    URL := A.BrowserURL;
    AssertTrue(URL.StartsWith('https://auth.openai.com/api/accounts/authorize?'));
    AssertEquals('dynamic_agent_client', Param(URL, 'client_id'));
    AssertTrue(Pos('agent_name_hint=iB%C3%ADblia', URL) > 0);
    AssertEquals(TestHostID, Param(URL,'ext_agent_host_id'));
    AssertEquals('http://127.0.0.1:54321/auth/callback', Param(URL,'redirect_uri'));
    AssertEquals('openid profile email offline_access resource.invoke ' + DirectScope,
      Param(URL, 'scope'));
    AssertTrue(Param(URL, 'nonce') <> Param(B.BrowserURL, 'nonce'));
    AssertTrue(Param(URL, 'state') <> Param(B.BrowserURL, 'state'));
    AssertTrue(Param(URL, 'nonce') <> Param(URL, 'state'));
    AssertEquals('S256', Param(URL,'code_challenge_method'));
    AssertTrue(A.AcceptCallback(A.Callback('&code=a%2Bb%3D%26&client_id=oaiapp_test')));
    Session := A.Exchange(nil);
    AssertEquals('synthetic-access', Session.AccessToken);
    AssertEquals('test@example.invalid', Session.AccountLabel);
    AssertTrue(Session.ExpiresUTC > IncMinute(LocalTimeToUniversal(Now), 58));
    AssertEquals('oaiapp_test', Param(A.TokenForm, 'client_id'));
    AssertEquals('a+b=&', Param(A.TokenForm, 'code'));
    AssertEquals(Param(URL,'redirect_uri'), Param(A.TokenForm, 'redirect_uri'));
    AssertEquals('https://api.openai.com/v1', Param(A.TokenForm, 'resource'));
    Verifier := Param(A.TokenForm,'code_verifier');
    AssertEquals(43, Length(Verifier));
    AssertEquals(ChatGPTChallenge(Verifier), Param(URL,'code_challenge'));
    AssertTrue(Pos(Verifier, URL) = 0);
    AssertEquals(2, A.Requests);
    AssertFalse(A.AcceptCallback(A.Callback('&code=replay&client_id=oaiapp_test')));
  finally
    A.Free;
    B.Free;
  end;
end;

procedure TChatGPTLoginTests.SameSubjectKeepsSeparateWorkspaceRegistrations;
var A, B: TTestAuthorization; First, Second: TChatGPTLogin;
begin
  A := TTestAuthorization.Start;
  B := TTestAuthorization.Start;
  try
    AssertTrue(A.AcceptCallback(A.Callback('&code=alpha&client_id=oaiapp_alpha')));
    AssertTrue(B.AcceptCallback(B.Callback('&code=beta&client_id=oaiapp_beta')));
    First := A.Exchange(nil);
    Second := B.Exchange(nil);
    AssertEquals(ChatGPTChallenge(TestSubject), First.SubjectHash);
    AssertEquals(First.SubjectHash, Second.SubjectHash);
    AssertEquals('oaiapp_alpha', First.ClientID);
    AssertEquals('oaiapp_beta', Second.ClientID);
  finally
    A.Free;
    B.Free;
  end;
end;

procedure TChatGPTLoginTests.SavedRegistrationRejectsChangedClientAndIdentity;
var A: TTestAuthorization;
begin
  A := TTestAuthorization.Start(True);
  try
    AssertEquals('oaiapp_stored', Param(A.BrowserURL, 'client_id'));
    AssertTrue(Pos('agent_name_hint', A.BrowserURL) = 0);
    try
      A.AcceptCallback(A.Callback('&code=test&client_id=oaiapp_other'));
      Fail('Changed client accepted');
    except on E: EChatGPTLogin do ; end;
    AssertEquals(0, A.Requests);
    AssertTrue(A.AcceptCallback(A.Callback('&code=test')));
    A.Exchange(nil);
    AssertEquals('oaiapp_stored', Param(A.TokenForm, 'client_id'));
  finally
    A.Free;
  end;
  A := TTestAuthorization.Create(54321, TestHostID, 'oaiapp_stored', 'other-identity');
  try
    A.TokenReply := '{"id_token":"synthetic-id","access_token":"synthetic-access",' +
      '"token_type":"Bearer","expires_in":3600,"scope":"chatgpt.tokens.use.direct"}';
    AssertTrue(A.AcceptCallback(A.Callback('&code=test')));
    try
      A.Exchange(nil);
      Fail('Different identity accepted');
    except on E: EChatGPTLogin do ; end;
    AssertEquals(2, A.Requests);
    AssertEquals('other-identity', A.SubjectHash);
  finally
    A.Free;
  end;
end;

procedure TChatGPTLoginTests.CallbackRejectsWrongOriginStateAndDuplicateParameters;
var A: TTestAuthorization; Req: string;
begin
  A := TTestAuthorization.Start;
  try
    Req := A.Callback('&code=test&client_id=oaiapp_test');
    AssertFalse(A.AcceptCallback(StringReplace(Req, '127.0.0.1', 'example.invalid', [])));
    AssertFalse(A.AcceptCallback(StringReplace(Req, '/auth/callback', '/callback', [])));
    AssertFalse(A.AcceptCallback(StringReplace(Req, 'state=', 'state=x', [])));
    AssertFalse(A.AcceptCallback(A.Callback('&state=x&code=test&client_id=oaiapp_test')));
    AssertFalse(A.AcceptCallback(A.Callback('&code=a&%63ode=b&client_id=oaiapp_test')));
    AssertFalse(A.AcceptCallback(A.Callback('&code=%0A&client_id=oaiapp_test')));
    AssertFalse(A.AcceptCallback(A.Callback('&code=%X&client_id=oaiapp_test')));
    try
      A.AcceptCallback(A.Callback('&code=test'));
      Fail('Missing client ID accepted');
    except on E: EChatGPTLogin do ; end;
    AssertEquals(0, A.Requests);
  finally
    A.Free;
  end;
end;

procedure TChatGPTLoginTests.DeclinedCallbackNeverExchangesCode;
var A: TTestAuthorization;
begin
  A := TTestAuthorization.Start;
  try
    try
      A.AcceptCallback(A.Callback('&error=access_denied&code=test&client_id=oaiapp_test'));
      Fail('Denied sign-in accepted');
    except on E: EChatGPTLogin do ; end;
    AssertEquals(0, A.Requests);
    AssertEquals('', A.ClientID);
  finally
    A.Free;
  end;
end;

procedure TChatGPTLoginTests.MissingDirectGrantDoesNotAuthorizePlan;
var A: TTestAuthorization;
begin
  A := TTestAuthorization.Start;
  try
    A.TokenReply := StringReplace(A.TokenReply, DirectScope, DirectScope+'.other', []);
    AssertTrue(A.AcceptCallback(A.Callback('&scope=' + DirectScope +
      '&code=test&client_id=oaiapp_test')));
    try
      A.Exchange(nil);
      Fail('An unauthorized plan was accepted');
    except on E: EChatGPTLogin do ; end;
    AssertEquals(1, A.Requests);
    AssertEquals('', A.SubjectHash);
  finally
    A.Free;
  end;
end;

procedure TChatGPTLoginTests.BrokenTokenReplyDoesNotLeakCredentials;
var A: TTestAuthorization;
begin
  A := TTestAuthorization.Start;
  try
    A.TokenReply := 'synthetic-secret';
    AssertTrue(A.AcceptCallback(A.Callback('&code=test&client_id=oaiapp_test')));
    try
      A.Exchange(nil);
      Fail('Invalid token reply accepted');
    except on E: EChatGPTLogin do AssertTrue(Pos('synthetic-secret', E.Message) = 0); end;
    AssertEquals(1, A.Requests);
  finally
    A.Free;
  end;
end;

procedure TChatGPTLoginTests.CancelBeforeExchangeOrOpeningBrowser;
var A: TTestAuthorization; Flag: LongInt;
begin
  Flag := 1;
  A := TTestAuthorization.Start;
  try
    AssertTrue(A.AcceptCallback(A.Callback('&code=test&client_id=oaiapp_test')));
    try
      A.Exchange(@Flag);
      Fail('Canceled sign-in exchanged a code');
    except on E: EChatGPTLogin do ; end;
    AssertEquals(0, A.Requests);
    try
      LoginChatGPT(@Flag);
      Fail('Cancellation ignored');
    except on E: EChatGPTLogin do ; end;
  finally
    A.Free;
  end;
end;

procedure TChatGPTLoginTests.LoginRetainsGrantedScopesAndOptionalRenewal;
var A: TTestAuthorization; Login: TChatGPTLogin;
begin
  A := TTestAuthorization.Start;
  try
    A.TokenReply := StringReplace(A.TokenReply, '"expires_in":3600,',
      '"expires_in":3600,"refresh_token":"renewable","earliest_refresh_at":1790036132,', []);
    AssertTrue(A.AcceptCallback(A.Callback('&code=test&client_id=oaiapp_test')));
    Login := A.Exchange(nil);
    AssertEquals('renewable', Login.RefreshToken);
    AssertEquals('offline_access chatgpt.tokens.use.direct resource.invoke', Login.GrantedScopes);
    AssertEquals(Int64(1790036132), DateTimeToUnix(Login.EarliestRefreshUTC, True));
  finally
    A.Free;
  end;
  A := TTestAuthorization.Start;
  try
    A.TokenReply := StringReplace(A.TokenReply, 'offline_access ', '', []);
    A.TokenReply := StringReplace(A.TokenReply, '"expires_in":3600,',
      '"expires_in":3600,"refresh_token":"unexpected",', []);
    AssertTrue(A.AcceptCallback(A.Callback('&code=test&client_id=oaiapp_test')));
    Login := A.Exchange(nil);
    AssertEquals('synthetic-access', Login.AccessToken);
    AssertEquals('', Login.RefreshToken);
    AssertFalse(A.Revoke(Login));
    try
      A.Renew(Login);
      Fail('Session without a refresh token was renewed');
    except on E: EChatGPTReauthRequired do ; end;
    AssertEquals(2, A.Requests);
  finally
    A.Free;
  end;
end;

procedure TChatGPTLoginTests.RefreshRotatesBothTokensAndPreservesRegistration;
var A: TSessionClient; Login, NewLogin: TChatGPTLogin;
begin
  Login := SavedLogin;
  A := TSessionClient.Create;
  try
    A.Response := '{"access_token":"new-access","refresh_token":"new-refresh",' +
      '"expires_in":3600,"token_type":"Bearer","earliest_refresh_at":"2026-11-01T15:15:17Z"}';
    NewLogin := A.Renew(Login);
    AssertEquals(1, A.Requests);
    AssertEquals('https://auth.openai.com/api/accounts/oauth/token', A.URLSent);
    AssertEquals('refresh_token', Param(A.FormSent, 'grant_type'));
    AssertEquals(Login.ClientID, Param(A.FormSent, 'client_id'));
    AssertEquals(Login.RefreshToken, Param(A.FormSent, 'refresh_token'));
    AssertEquals('https://api.openai.com/v1', Param(A.FormSent, 'resource'));
    AssertTrue(Pos('scope=', A.FormSent) = 0);
    AssertTrue(Pos(Login.AccessToken, A.FormSent) = 0);
    AssertTrue(Pos(Login.AccountLabel, A.FormSent) = 0);
    AssertEquals('new-access', NewLogin.AccessToken);
    AssertEquals('new-refresh', NewLogin.RefreshToken);
    AssertEquals(Login.GrantedScopes, NewLogin.GrantedScopes);
    AssertEquals(Login.ClientID, NewLogin.ClientID);
    AssertEquals(Login.AccountLabel, NewLogin.AccountLabel);
    AssertEquals(Login.SubjectHash, NewLogin.SubjectHash);
    AssertTrue(NewLogin.ExpiresUTC > IncMinute(LocalTimeToUniversal(Now), 58));
    AssertTrue(NewLogin.EarliestRefreshUTC = EncodeDateTime(2026, 11, 1, 15, 15, 17, 0));
    AssertEquals('old+refresh=&', Login.RefreshToken);
    A.Response := '{"access_token":"next","refresh_token":"rotated","token_type":"bearer",' +
      '"scope":"chatgpt.tokens.use.direct","expires_in":3600,"earliest_refresh_at":1790036132000}';
    NewLogin.EarliestRefreshUTC := 0;
    NewLogin := A.Renew(NewLogin);
    AssertEquals('new-refresh', Param(A.FormSent, 'refresh_token'));
    AssertEquals('rotated', NewLogin.RefreshToken);
    AssertEquals(DirectScope, NewLogin.GrantedScopes);
    AssertEquals(Int64(1790036132), DateTimeToUnix(NewLogin.EarliestRefreshUTC, True));
  finally
    A.Free;
  end;
end;

procedure TChatGPTLoginTests.RefreshHonorsEarliestTimeAndRemovedPermission;
var A: TSessionClient; Login: TChatGPTLogin;
begin
  Login := SavedLogin;
  A := TSessionClient.Create;
  try
    Login.EarliestRefreshUTC := IncMinute(LocalTimeToUniversal(Now), 10);
    try
      A.Renew(Login);
      Fail('Early renewal accepted');
    except
      on E: EChatGPTReauthRequired do Fail('Early renewal discarded a saved login');
      on E: EChatGPTLogin do ;
    end;
    AssertEquals(0, A.Requests);
    Login.EarliestRefreshUTC := 0;
    A.Response := '{"access_token":"new-access","refresh_token":"new-refresh",' +
      '"expires_in":3600,"token_type":"Bearer","scope":"openid offline_access"}';
    try
      A.Renew(Login);
      Fail('Renewal accepted a revoked scope');
    except on E: EChatGPTReauthRequired do ; end;
    AssertEquals(1, A.Requests);
  finally
    A.Free;
  end;
end;

procedure TChatGPTLoginTests.InvalidatedRefreshRequiresNewSignIn;
const Codes: array[0..5] of string = ('invalid_grant', 'invalid_refresh_token',
  'token_expired', 'refresh_token_expired', 'refresh_token_invalidated', 'refresh_token_reused');
var A: TSessionClient; I: Integer;
begin
  A := TSessionClient.Create;
  try
    for I := Low(Codes) to High(Codes) do
    begin
      A.Status := 400;
      A.FailuresLeft := 1;
      if Odd(I) then
        A.ErrorBody := '{"error":{"code":"' + Codes[I] + '","message":"synthetic-secret"}}'
      else
        A.ErrorBody := '{"error":"' + Codes[I] + '","error_description":"synthetic-secret"}';
      try
        A.Renew(SavedLogin);
        Fail('Invalidated token accepted');
      except
        on E: EChatGPTReauthRequired do AssertTrue(Pos('synthetic-secret', E.Message) = 0);
      end;
    end;
    AssertEquals(Length(Codes), A.Requests);
  finally
    A.Free;
  end;
end;

procedure TChatGPTLoginTests.FailedRenewalPreservesCredentialsAndHidesErrors;
const Statuses: array[0..4] of Integer = (503, 400, 0, 200, 200);
var A: TSessionClient; I: Integer; Login: TChatGPTLogin;
begin
  Login := SavedLogin;
  A := TSessionClient.Create;
  try
    for I := Low(Statuses) to High(Statuses) do
    begin
      A.Status := Statuses[I];
      A.FailuresLeft := Ord(A.Status <> 200);
      if A.Status = 400 then A.ErrorBody := '{"error":"invalid_client"}'
      else A.ErrorBody := '{"error":"invalid_grant"}';
      if I = High(Statuses) then
        A.Response := '{"access_token":"synthetic-secret","token_type":"Bearer","expires_in":3600}'
      else
        A.Response := 'synthetic-secret';
      try
        A.Renew(Login);
        Fail('Unexpected success');
      except
        on E: EChatGPTReauthRequired do Fail('Lost a stored session on an ambiguous error');
        on E: EChatGPTLogin do AssertTrue(Pos('synthetic-secret', E.Message) = 0);
      end;
      AssertEquals(I+1, A.Requests);
      AssertEquals('old+refresh=&', Login.RefreshToken);
    end;
  finally
    A.Free;
  end;
end;

procedure TChatGPTLoginTests.RevocationConfirmsEmptySuccessAndRetriesServerFailure;
var A: TSessionClient; Login: TChatGPTLogin;
begin
  A := TSessionClient.Create;
  try
    Login := SavedLogin;
    A.Status := 503;
    A.FailuresLeft := 1;
    AssertTrue(A.Revoke(Login));
    AssertEquals(2, A.Requests);
    AssertEquals('https://auth.openai.com/api/accounts/oauth/revoke', A.URLSent);
    AssertEquals(Login.RefreshToken, Param(A.FormSent, 'token'));
    AssertEquals('refresh_token', Param(A.FormSent, 'token_type_hint'));
    AssertEquals(Login.ClientID, Param(A.FormSent, 'client_id'));
    AssertTrue(Pos(Login.AccessToken, A.FormSent) = 0);
    AssertTrue(Pos(Login.AccountLabel, A.FormSent) = 0);
  finally
    A.Free;
  end;
end;

procedure TChatGPTLoginTests.RevocationReportsUnconfirmedFailures;
var A: TSessionClient;
begin
  A := TSessionClient.Create;
  try
    A.Status := 0;
    A.FailuresLeft := 5;
    AssertFalse(A.Revoke(SavedLogin));
    AssertEquals(2, A.Requests);
    A.Status := 403;
    AssertFalse(A.Revoke(SavedLogin));
    AssertEquals(3, A.Requests);
    A.FailuresLeft := 0;
    A.Response := '{"error":"synthetic-secret"}';
    AssertFalse(A.Revoke(SavedLogin));
    AssertEquals(4, A.Requests);
  finally
    A.Free;
  end;
end;

procedure TChatGPTLoginTests.InvalidRegistrationAndRevokeDestinationRejected;
begin
  try
    LoginChatGPT(nil, True, 'oaiapp_test');
    Fail('Simultaneous registration and account selection accepted');
  except on E: EChatGPTLogin do ; end;
  try
    LoginChatGPT(nil, False, 'dynamic_agent_client');
    Fail('Dynamic client accepted as a saved workspace');
  except on E: EChatGPTLogin do ; end;
  try
    ChatGPTAuthRequest('https://auth.openai.com/api/accounts/oauth/revoke', '');
    Fail('Revocation endpoint accepted GET');
  except on E: EArgumentException do ; end;
  try
    ChatGPTAuthRequest('https://auth.openai.com/api/accounts/oauth/revoke?unexpected=1', 'synthetic-secret');
    Fail('Unknown URL accepted');
  except on E: EArgumentException do AssertTrue(Pos('synthetic-secret', E.Message) = 0); end;
end;

initialization
  RegisterTest(TChatGPTLoginTests);

end.
