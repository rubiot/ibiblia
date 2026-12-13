unit ai_chatgpt_http;

{$mode objfpc}{$H+}

interface

uses Classes, SysUtils;

type
  TChatGPTFailureKind = (cfLimit, cfTransient, cfSignIn, cfUnsupported, cfInterrupted, cfManual);
  EChatGPTRequestError = class(Exception)
  private
    FKind: TChatGPTFailureKind;
    FRequestID, FCode: string;
    FStatus: Integer;
    FRefreshRejected: Boolean;
  public
    constructor Create(const Detail: string; AKind: TChatGPTFailureKind = cfInterrupted;
      AStatus: Integer = 0; const ARequestID: string = ''); reintroduce;
    property Kind: TChatGPTFailureKind read FKind;
    property RequestID: string read FRequestID;
    property Code: string read FCode;
    property Status: Integer read FStatus;
    property RefreshRejected: Boolean read FRefreshRejected;
  end;
  TChatGPTStreamReader = function(const Chunk: string): Boolean of object;

function ChatGPTAuthRequest(const URL, FormBody: string): string;
procedure ParseChatGPTModels(const JSON, AccessToken: string; Slugs, DisplayNames: TStrings);
procedure FetchChatGPTModels(const AccessToken: string; Slugs, DisplayNames: TStrings);
procedure StreamChatGPTResponse(const AccessToken, JSON: string; Timeout: Integer;
  Reader: TChatGPTStreamReader);
procedure RaiseChatGPTFailure(const Code: string; Status: Integer = 0;
  const RequestID: string = '');
procedure RaiseChatGPTHTTPFailure(const Body: string; Status: Integer;
  const RequestID: string = '');
procedure RaiseChatGPTConnectionFailure(MayHaveBeenSent: Boolean;
  Status: Integer = 0; const RequestID: string = '');

implementation

uses fpjson, jsonparser
  {$IFDEF MSWINDOWS}, Windows, WinHttp{$ENDIF};

resourcestring
  SInvalidRequest = 'Invalid ChatGPT request.';
  SInvalidList = 'ChatGPT did not return a usable list of models for this account.';
  SLimit = 'ChatGPT usage limit reached. Select Manage usage in AI options.';
  SUnavailable = 'ChatGPT is temporarily unavailable. Try again later.';
  SUnsupported = 'The ChatGPT plan does not support this request or model.';
  SSignIn = 'ChatGPT could not verify this session. Sign in again.';
  SNotEligible = 'The selected account or workspace cannot use its ChatGPT plan for this request.';
  SRateLimit = 'ChatGPT is limiting requests. Check usage and try again later.';
  SRequestFailed = 'The ChatGPT request failed.';
  SInterrupted = 'The ChatGPT response was interrupted. This request may have used your plan or credits.';
  STooLarge = 'The ChatGPT response exceeds the size limit.';
  SNotWindows = 'The ChatGPT plan is only supported on Windows.';

function SafeRequestID(const Value: string): string;
var C: Char;
begin
  Result := '';
  if (Length(Value) < 5) or (Length(Value) > 128) or not Value.StartsWith('req_') or
     (Pos('sk-', LowerCase(Value)) > 0) then Exit;
  for C in Value do
    if not (C in ['a'..'z', 'A'..'Z', '0'..'9', '-', '_']) then Exit;
  Result := Value;
end;

constructor EChatGPTRequestError.Create(const Detail: string; AKind: TChatGPTFailureKind;
  AStatus: Integer; const ARequestID: string);
begin
  inherited Create(Detail);
  FKind := AKind;
  FStatus := AStatus;
  FRequestID := SafeRequestID(ARequestID);
end;

procedure RaiseChatGPTConnectionFailure(MayHaveBeenSent: Boolean; Status: Integer;
  const RequestID: string);
begin
  if MayHaveBeenSent then
    raise EChatGPTRequestError.Create(SInterrupted,cfInterrupted,Status,RequestID);
  raise EChatGPTRequestError.Create(SUnavailable,cfTransient,Status,RequestID);
end;

procedure RaiseChatGPTFailure(const Code: string; Status: Integer; const RequestID: string);
var Detail, SafeCode: string; Failure: EChatGPTRequestError; Kind: TChatGPTFailureKind;
begin
  // Only known codes can cross the transport boundary. Provider diagnostics
  // and even the code field can contain arbitrary user-supplied text.
  SafeCode := Code;
  case Code of
    'subscription_sharing_usage_limit_exceeded':
      begin Kind := cfLimit; Detail := SLimit end;
    'subscription_sharing_user_not_eligible', 'chatpass_v2_scope_not_authorized',
    'chatpass_v2_invalid_authorization_context':
      begin Kind := cfUnsupported; Detail := SNotEligible end;
    'subscription_sharing_usage_unavailable',
    'subscription_sharing_user_unavailable':
      begin Kind := cfTransient; Detail := SUnavailable end;
    'rate_limit_exceeded':
      begin Kind := cfTransient; Detail := SRateLimit end;
    'subscription_sharing_unsupported_capability',
    'subscription_sharing_route_not_supported', 'model_not_found',
    'unsupported_parameter', 'unsupported_value':
      begin Kind := cfUnsupported; Detail := SUnsupported end;
    'subscription_sharing_invalid_user':
      begin Kind := cfSignIn; Detail := SSignIn end;
  else
    SafeCode := '';
    case Status of
      401: begin Kind := cfSignIn; Detail := SSignIn end;
      403: begin Kind := cfUnsupported; Detail := SNotEligible end;
      429: begin Kind := cfTransient; Detail := SRateLimit end;
      500, 501, 503, 505..599: begin Kind := cfTransient; Detail := SUnavailable end;
      // A failed gateway cannot confirm whether the upstream model ran.
      0, 200, 408, 502, 504: begin Kind := cfInterrupted; Detail := SInterrupted end;
    else
      Kind := cfUnsupported;
      Detail := SRequestFailed;
    end;
  end;
  if (Status <> 0) and (Status <> 200) then Detail := Detail + ' (HTTP ' + IntToStr(Status) + ')';
  Failure := EChatGPTRequestError.Create(Detail,Kind,Status,RequestID);
  Failure.FCode := SafeCode;
  // Only a confirmed token-endpoint rejection is grounds to forget a session.
  if (Status = 400) or (Status = 401) or (Status = 403) then
    case Code of
      'invalid_grant', 'invalid_refresh_token', 'token_expired',
      'refresh_token_expired', 'refresh_token_invalidated', 'refresh_token_reused':
        Failure.FRefreshRejected := True;
    end;
  raise Failure;
end;

function ReadErrorCode(const Body: string): string;
var Doc, Error: TJSONData;
begin
  Result := '';
  try
    Doc := GetJSON(Body);
    try
      if not (Doc is TJSONObject) then Exit;
      Error := TJSONObject(Doc).Find('error');
      if Error is TJSONObject then Result := TJSONObject(Error).Get('code','')
      else if Assigned(Error) and (Error.JSONType = jtString) then Result := Error.AsString;
    finally
      Doc.Free;
    end;
  except
    on E: Exception do Result := '';
  end;
end;

procedure RaiseChatGPTHTTPFailure(const Body: string; Status: Integer; const RequestID: string);
begin
  RaiseChatGPTFailure(ReadErrorCode(Body), Status, RequestID);
end;

type
  TChatGPTEndpoint = (ceToken, ceRevoke, ceSigningKeys, ceModels, ceResponses);

const
  AuthHost = 'auth.openai.com';
  APIHost = 'api.openai.com';
  EndpointPaths: array[TChatGPTEndpoint] of string = (
    '/api/accounts/oauth/token', '/api/accounts/oauth/revoke',
    '/.well-known/jwks.json', '/v1/models', '/v1/responses');

{$IFDEF MSWINDOWS}
// Not declared by the WinHTTP unit shipped with FPC 3.2.2.
function WinHttpSetTimeouts(Session: HINTERNET; ResolveMS, ConnectMS, SendMS,
  ReceiveMS: Integer): BOOL; stdcall; external 'winhttp.dll';

function ResponseRequestID(Handle: HINTERNET): string;
var Buffer: array[0..128] of WideChar; Size: DWORD; Value: UnicodeString;
begin
  Result := '';
  Size := SizeOf(Buffer);
  if not WinHttpQueryHeaders(Handle, WINHTTP_QUERY_CUSTOM, 'x-request-id',
    @Buffer[0], @Size, nil) then Exit;
  // The WinHTTP result length is in bytes, excluding the terminating NUL.
  SetString(Value, PWideChar(@Buffer[0]), Size div SizeOf(WideChar));
  Result := SafeRequestID(UTF8Encode(Value));
end;
{$ENDIF}

function Request(Endpoint: TChatGPTEndpoint; const AccessToken, Body: string;
  Timeout: Integer; Reader: TChatGPTStreamReader = nil): string;
{$IFDEF MSWINDOWS}
var
  Session, Connection, Handle: HINTERNET;
  Host, Path, Headers, Verb: UnicodeString;
  Options, Status, Size, Count: DWORD;
  Chunk: array[0..8191] of AnsiChar;
  Buffer: TMemoryStream;
  Bytes, RequestID: string;
  Started, Total: QWord;
  C: Char;
  Streaming, RotationSent, MayHaveBeenSent: Boolean;

  procedure NetworkError(SendFailed: Boolean = False);
  var Error: DWORD;
  begin
    Error := GetLastError;
    if Endpoint <> ceResponses then RaiseLastOSError(Error);
    // A failed send may already have handed bytes to the service. Only
    // failures known to precede delivery can be retried automatically.
    if SendFailed and ((Error = ERROR_WINHTTP_NAME_NOT_RESOLVED) or
       (Error = ERROR_WINHTTP_CANNOT_CONNECT)) then MayHaveBeenSent := False;
    RaiseChatGPTConnectionFailure(MayHaveBeenSent,Status,RequestID);
  end;

  procedure CheckRunning;
  begin
    if not RotationSent and (GetCurrentThreadId <> MainThreadID) and
       TThread.CheckTerminated then Abort;
    if GetTickCount64 - Started > QWord(Timeout) then
      RaiseChatGPTConnectionFailure(MayHaveBeenSent,Status,RequestID);
  end;

begin
  Result := '';
  if (Timeout <= 0) or ((Endpoint in [ceToken,ceRevoke,ceResponses]) <> (Body <> '')) or
     ((Endpoint = ceResponses) <> Assigned(Reader)) then
    raise EArgumentException.Create(SInvalidRequest);
  Started := GetTickCount64;
  RotationSent := False;
  MayHaveBeenSent := False;
  Status := 0;
  RequestID := '';
  CheckRunning;
  Host := AuthHost;
  Path := UTF8Decode(EndpointPaths[Endpoint]);
  if Body = '' then Verb := 'GET' else Verb := 'POST';
  if Endpoint = ceResponses then Headers := 'Accept: text/event-stream'
  else Headers := 'Accept: application/json';
  if Endpoint in [ceModels,ceResponses] then
  begin
    Host := APIHost;
    if AccessToken = '' then raise EChatGPTRequestError.Create(SSignIn,cfSignIn);
    for C in AccessToken do
      if (Ord(C) < 33) or (Ord(C) > 126) then raise EArgumentException.Create(SInvalidRequest);
    Headers := Headers + #13#10'Authorization: Bearer ' + UTF8Decode(AccessToken);
  end;
  if Endpoint in [ceToken,ceRevoke] then
    Headers := Headers + #13#10'Content-Type: application/x-www-form-urlencoded'
  else if Endpoint = ceResponses then
    Headers := Headers + #13#10'Content-Type: application/json';
  Headers := Headers + #13#10;
  Session := WinHttpOpen('iBiblia',WINHTTP_ACCESS_TYPE_AUTOMATIC_PROXY,nil,nil,0);
  if Session = nil then NetworkError;
  Connection := nil;
  Handle := nil;
  try
    if not WinHttpSetTimeouts(Session,Timeout,Timeout,Timeout,Timeout) then NetworkError;
    Connection := WinHttpConnect(Session,PWideChar(Host),443,0);
    if Connection = nil then NetworkError;
    Handle := WinHttpOpenRequest(Connection,PWideChar(Verb),PWideChar(Path),nil,nil,nil,WINHTTP_FLAG_SECURE);
    if Handle = nil then NetworkError;
    Options := WINHTTP_DISABLE_REDIRECTS or WINHTTP_DISABLE_COOKIES or WINHTTP_DISABLE_AUTHENTICATION;
    if not WinHttpSetOption(Handle,WINHTTP_OPTION_DISABLE_FEATURE,@Options,SizeOf(Options)) then NetworkError;
    CheckRunning;
    MayHaveBeenSent := Endpoint = ceResponses;
    if not WinHttpSendRequest(Handle,PWideChar(Headers),Length(Headers),Pointer(Body),
      Length(Body),Length(Body),0) then NetworkError(True);
    // A canceled caller may discard its own result, but the account owner must
    // finish receiving and saving a refresh token already rotated by OpenAI.
    RotationSent := (Endpoint = ceToken) and Body.StartsWith('grant_type=refresh_token&');
    if not WinHttpReceiveResponse(Handle,nil) then NetworkError;
    Size := SizeOf(Status);
    if not WinHttpQueryHeaders(Handle,WINHTTP_QUERY_STATUS_CODE or WINHTTP_QUERY_FLAG_NUMBER,
      nil,@Status,@Size,nil) then NetworkError;
    RequestID := ResponseRequestID(Handle);
    Streaming := (Status = 200) and Assigned(Reader);
    Buffer := TMemoryStream.Create;
    try
      Total := 0;
      repeat
        CheckRunning;
        if not WinHttpReadData(Handle,@Chunk,SizeOf(Chunk),@Count) then NetworkError;
        CheckRunning;
        if Count = 0 then Break;
        Inc(Total,Count);
        if Total > 16 * 1024 * 1024 then
          raise EChatGPTRequestError.Create(STooLarge, cfInterrupted, Status, RequestID);
        if Streaming then
        begin
          SetString(Bytes,PAnsiChar(@Chunk),Count);
          try
            if Reader(Bytes) then Exit;
          except
            on E: EChatGPTRequestError do
            begin
              E.FStatus := Status;
              E.FRequestID := RequestID;
              raise;
            end;
          end;
        end
        else Buffer.WriteBuffer(Chunk,Count);
      until False;
      if Streaming then RaiseChatGPTConnectionFailure(True,Status,RequestID);
      if Buffer.Size > 0 then SetString(Result,PAnsiChar(Buffer.Memory),Buffer.Size);
      if Status <> 200 then RaiseChatGPTHTTPFailure(Result,Status,RequestID);
    finally
      Buffer.Free;
    end;
  finally
    if Handle <> nil then WinHttpCloseHandle(Handle);
    if Connection <> nil then WinHttpCloseHandle(Connection);
    WinHttpCloseHandle(Session);
  end;
end;
{$ELSE}
begin
  raise EChatGPTRequestError.Create(SNotWindows,cfUnsupported);
end;
{$ENDIF}

function ChatGPTAuthRequest(const URL, FormBody: string): string;
begin
  if (URL = 'https://' + AuthHost + EndpointPaths[ceToken]) and (FormBody <> '') then
    Exit(Request(ceToken,'',FormBody,15000));
  if (URL = 'https://' + AuthHost + EndpointPaths[ceRevoke]) and (FormBody <> '') then
    Exit(Request(ceRevoke,'',FormBody,5000));
  if (URL = 'https://' + AuthHost + EndpointPaths[ceSigningKeys]) and (FormBody = '') then
    Exit(Request(ceSigningKeys,'','',15000));
  raise EArgumentException.Create(SInvalidRequest);
end;

function ValidName(const Name, AccessToken: string; AllowSpaces: Boolean): Boolean;
var C: Char;
begin
  if (Trim(Name) = '') or (Length(Name) > 1024) or
     ((AccessToken <> '') and (Pos(AccessToken,Name) > 0)) then Exit(False);
  for C in Name do
    if (Ord(C) < 32) or (Ord(C) = 127) or ((C = ' ') and not AllowSpaces) then Exit(False);
  Result := True;
end;

procedure ParseChatGPTModels(const JSON, AccessToken: string; Slugs, DisplayNames: TStrings);
var
  Doc, Rows, Row: TJSONData;
  I: Integer;
  Slug, DisplayName: string;
  IDs, Labels: TStringList;
begin
  IDs := TStringList.Create;
  Labels := TStringList.Create;
  try
    try
      Doc := GetJSON(JSON);
      try
        if not (Doc is TJSONObject) then raise EChatGPTRequestError.Create(SInvalidList);
        Rows := TJSONObject(Doc).Find('models');
        if not (Rows is TJSONArray) then raise EChatGPTRequestError.Create(SInvalidList);
        for I := 0 to Rows.Count - 1 do
        begin
          Row := Rows.Items[I];
          if not (Row is TJSONObject) then Continue;
          if TJSONObject(Row).Get('visibility','') <> 'list' then Continue;
          Slug := TJSONObject(Row).Get('slug','');
          if not ValidName(Slug,AccessToken,False) or (IDs.IndexOf(Slug) >= 0) then Continue;
          DisplayName := TJSONObject(Row).Get('display_name','');
          if not ValidName(DisplayName,AccessToken,True) then DisplayName := Slug;
          IDs.Add(Slug);
          Labels.Add(DisplayName);
        end;
      finally
        Doc.Free;
      end;
    except
      on E: Exception do raise EChatGPTRequestError.Create(SInvalidList);
    end;
    if IDs.Count = 0 then raise EChatGPTRequestError.Create(SInvalidList);
    Slugs.Assign(IDs);
    DisplayNames.Assign(Labels);
  finally
    IDs.Free;
    Labels.Free;
  end;
end;

procedure FetchChatGPTModels(const AccessToken: string; Slugs, DisplayNames: TStrings);
begin
  ParseChatGPTModels(Request(ceModels,AccessToken,'',15000),AccessToken,Slugs,DisplayNames);
end;

procedure StreamChatGPTResponse(const AccessToken, JSON: string; Timeout: Integer;
  Reader: TChatGPTStreamReader);
begin
  Request(ceResponses,AccessToken,JSON,Timeout,Reader);
end;

end.
