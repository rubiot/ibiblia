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
  end;

implementation

uses SysUtils, DateUtils, httpprotocol, ai_chatgpt_login, ai_chatgpt_crypto
  {$IFDEF MSWINDOWS}, WinSock2, URIParser{$ENDIF};

const
  TestHostID = 'urn:uuid:c0a8011e-0123-4567-89ab-0123456789ab';
  TestSubject = 'example_user';
  DirectScope = 'chatgpt.tokens.use.direct';

type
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

initialization
  RegisterTest(TChatGPTLoginTests);

end.
