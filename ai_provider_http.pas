unit ai_provider_http;

{$mode objfpc}{$H+}

interface

uses SysUtils;

type
  EAIProviderHTTPError = class(Exception)
  private
    FStatusCode: Integer;
  public
    constructor CreateStatus(Code: Integer; const Detail: string);
    property StatusCode: Integer read FStatusCode;
  end;

function ProviderRequest(const URL, Method, ApiKey, Body: string;
  IsGoogle: Boolean; Timeout: Integer; MaxBytes: Integer = 0): string;

implementation

uses Classes, fphttpclient, ssockets, uriparser, tls_runtime, ai_providers
  {$IFDEF WINDOWS}, Windows, WinHttp{$ENDIF};

type
  TProviderResponseStream = class(TStringStream)
    Limit: Integer;
    function Write(const Buffer; Count: LongInt): LongInt; override;
  end;

  TProviderHTTPClient = class(TIBibliaHTTPSClient)
  protected
    function GetSocketHandler(const UseSSL: Boolean): TSocketHandler; override;
    procedure SendRequest(const AMethod: string; URI: TURI); override;
  public
    AllowLoopbackHTTP: Boolean;
  end;

resourcestring
  SProviderHTTPError = 'The AI provider returned HTTP %d.';
  SProviderDenied = 'The AI provider rejected the credential or access to this resource (HTTP %d).';
  SProviderLimit = 'The AI provider rate limit or quota was reached (HTTP %d).';
  SInvalidRequest = 'Invalid HTTP request.';

function TProviderResponseStream.Write(const Buffer; Count: LongInt): LongInt;
begin
  if (Limit > 0) and (Position + Count > Limit) then
    raise EStreamError.Create(SInvalidRequest);
  Result := inherited Write(Buffer, Count);
end;

constructor EAIProviderHTTPError.CreateStatus(Code: Integer; const Detail: string);
begin
  inherited CreateFmt(Detail,[Code]);
  FStatusCode := Code;
end;

function TProviderHTTPClient.GetSocketHandler(const UseSSL: Boolean): TSocketHandler;
begin
  if not UseSSL and AllowLoopbackHTTP then Result := TSocketHandler.Create
  else Result := inherited GetSocketHandler(UseSSL);
end;

procedure TProviderHTTPClient.SendRequest(const AMethod: string; URI: TURI);
var LastSlash: Integer;
begin
  // FPC 3.2.2 treats a colon in the final segment as a directory and adds "/".
  // Gemini custom methods require the exact path ending in ":generateContent".
  if (URI.Document = '') and (URI.Path <> '') and not URI.Path.EndsWith('/') then
  begin
    LastSlash := LastDelimiter('/',URI.Path);
    URI.Document := Copy(URI.Path,LastSlash+1,MaxInt);
    URI.Path := Copy(URI.Path,1,LastSlash);
  end;
  inherited SendRequest(AMethod,URI);
end;

procedure CheckStatus(Code: Integer);
var Detail: string;
begin
  if (Code >= 200) and (Code <= 299) then Exit;
  case Code of
    401,403: Detail := SProviderDenied;
    429: Detail := SProviderLimit;
  else Detail := SProviderHTTPError;
  end;
  raise EAIProviderHTTPError.CreateStatus(Code,Detail);
end;

{$IFDEF WINDOWS}
// FPC 3.2.2 exposes the WinHTTP client but omits its timeout declaration.
function WinHttpSetTimeouts(Session: HINTERNET; ResolveMS, ConnectMS, SendMS,
  ReceiveMS: Integer): BOOL; stdcall; external 'winhttp.dll';

function IPv6LoopbackRequest(const URL, Method, Header, Body: string; Timeout: Integer): string;
var
  URI: TURI;
  Session, Connection, Request: HINTERNET;
  Path, Headers, Verb: UnicodeString;
  Options, Status, Size, Count: DWORD;
  Chunk: array[0..8191] of Byte;
  Stream: TStringStream;
begin
  // FPC's TInetSocket always creates an AF_INET socket. Restrict this fallback
  // to the literal IPv6 loopback address, which never requires a DNS or proxy lookup.
  URI := ParseURI(URL,False);
  if (URI.Host <> '[::1]') or not SameText(URI.Protocol,'http') then
    raise EArgumentException.Create(SInvalidRequest);
  if URI.Port = 0 then URI.Port := 80;
  Path := UTF8Decode(URI.Path+URI.Document);
  if Path = '' then Path := '/';
  if URI.Params <> '' then Path := Path+'?'+UTF8Decode(URI.Params);
  Verb := UTF8Decode(Method);
  Headers := 'Accept: application/json'+#13#10+UTF8Decode(Header);
  if Body <> '' then Headers := Headers+'Content-Type: application/json'+#13#10;
  Session := WinHttpOpen('iBiblia',WINHTTP_ACCESS_TYPE_NO_PROXY,nil,nil,0);
  if Session = nil then RaiseLastOSError;
  Connection := nil;
  Request := nil;
  try
    if not WinHttpSetTimeouts(Session,Timeout,Timeout,Timeout,Timeout) then RaiseLastOSError;
    Connection := WinHttpConnect(Session,'[::1]',URI.Port,0);
    if Connection = nil then RaiseLastOSError;
    Request := WinHttpOpenRequest(Connection,PWideChar(Verb),PWideChar(Path),nil,nil,nil,WINHTTP_FLAG_ESCAPE_DISABLE);
    if Request = nil then RaiseLastOSError;
    Options := WINHTTP_DISABLE_REDIRECTS or WINHTTP_DISABLE_COOKIES or WINHTTP_DISABLE_AUTHENTICATION;
    if not WinHttpSetOption(Request,WINHTTP_OPTION_DISABLE_FEATURE,@Options,SizeOf(Options)) then RaiseLastOSError;
    if not WinHttpSendRequest(Request,PWideChar(Headers),Length(Headers),Pointer(Body),
      Length(Body),Length(Body),0) then RaiseLastOSError;
    if not WinHttpReceiveResponse(Request,nil) then RaiseLastOSError;
    Size := SizeOf(Status);
    if not WinHttpQueryHeaders(Request,WINHTTP_QUERY_STATUS_CODE or WINHTTP_QUERY_FLAG_NUMBER,
      nil,@Status,@Size,nil) then RaiseLastOSError;
    CheckStatus(Status);
    Stream := TStringStream.Create('');
    try
      repeat
        if not WinHttpReadData(Request,@Chunk,SizeOf(Chunk),@Count) then RaiseLastOSError;
        if Count > 0 then Stream.WriteBuffer(Chunk,Count);
      until Count = 0;
      Result := Stream.DataString;
    finally Stream.Free end;
  finally
    if Request <> nil then WinHttpCloseHandle(Request);
    if Connection <> nil then WinHttpCloseHandle(Connection);
    WinHttpCloseHandle(Session);
  end;
end;
{$ENDIF}

function ProviderRequest(const URL, Method, ApiKey, Body: string;
  IsGoogle: Boolean; Timeout: Integer; MaxBytes: Integer): string;
var
  HTTP: TProviderHTTPClient;
  RequestStream: TStringStream;
  ResponseStream: TProviderResponseStream;
  QueryStart: Integer;
  AuthName, AuthValue: string;
begin
  QueryStart := Pos('?',URL);
  if QueryStart = 0 then ValidateProviderBaseURL(URL)
  else ValidateProviderBaseURL(Copy(URL,1,QueryStart-1));
  if (Pos(#13,ApiKey+URL) <> 0) or (Pos(#10,ApiKey+URL) <> 0) then
    raise EArgumentException.Create(SInvalidRequest);
  AuthName := '';
  AuthValue := '';
  if ApiKey <> '' then
    if IsGoogle then begin AuthName := 'x-goog-api-key'; AuthValue := ApiKey end
    else begin AuthName := 'Authorization'; AuthValue := 'Bearer '+ApiKey end;
  {$IFDEF WINDOWS}
  if SameText(Copy(URL,1,12),'http://[::1]') then
  begin
    if AuthName <> '' then AuthValue := AuthName+': '+AuthValue+#13#10;
    Exit(IPv6LoopbackRequest(URL,Method,AuthValue,Body,Timeout));
  end;
  {$ENDIF}
  HTTP := TProviderHTTPClient.Create(nil);
  HTTP.AllowLoopbackHTTP := SameText(Copy(URL,1,7),'http://');
  RequestStream := nil;
  ResponseStream := nil;
  try
    HTTP.AllowRedirect := False;
    HTTP.ConnectTimeout := Timeout;
    HTTP.IOTimeout := Timeout;
    HTTP.AddHeader('Accept','application/json');
    if AuthName <> '' then HTTP.AddHeader(AuthName,AuthValue);
    if Body <> '' then
    begin
      RequestStream := TStringStream.Create(Body);
      HTTP.AddHeader('Content-Type','application/json');
      HTTP.RequestBody := RequestStream;
    end;
    ResponseStream := TProviderResponseStream.Create('');
    ResponseStream.Limit := MaxBytes;
    HTTP.HTTPMethod(Method,URL,ResponseStream,[]);
    CheckStatus(HTTP.ResponseStatusCode);
    Result := ResponseStream.DataString;
  finally
    ResponseStream.Free;
    RequestStream.Free;
    HTTP.Free;
  end;
end;

end.
