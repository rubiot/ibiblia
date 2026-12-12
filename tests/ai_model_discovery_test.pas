unit ai_model_discovery_test;

{$mode objfpc}{$H+}

interface

uses Classes, SysUtils, fpcunit, testregistry, ai_providers;

type
  TAIModelDiscoveryTest = class(TTestCase)
  private
    FCacheDir: string;
    FNames: TStringList;
    function CachePath: string;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure OpenAIFiltersKnownFamiliesAndCachesByCredentialAndEndpoint;
    procedure CacheIdentityMatchesShortAndLongKeyVectors;
    procedure LongKeyRefreshAndRepeatedCatalogReads;
    procedure GeminiPaginatesUsingCapabilityAndEscapedCursor;
    procedure FailedRefreshPreservesStaleSnapshot;
    procedure CompatibleProviderKeepsItsOwnNamesAndUsesAnonymousRequests;
    procedure RefusesRepeatedContinuationAndRedirect;
    procedure GeminiPostPreservesFinalMethodPath;
  end;

implementation

uses sockets, dateutils, fpjson, jsonparser, ai_model_discovery, ai_provider_http;

type
  TModelServer = class(TThread)
  private
    FListener: TSocket;
    FReplies: TStringList;
    FRequests: TStringList;
    FAddress: TInetSockAddr;
  protected
    procedure Execute; override;
  public
    constructor Create(const Replies: array of string);
    destructor Destroy; override;
    function Base: string;
    property Requests: TStringList read FRequests;
  end;

const
  CRLF = #13#10;
  TestKey = 'dummy-discovery-fixture';

function Reply(const Body: string; Code: Integer = 200; const Extra: string = ''): string;
begin
  Result := 'HTTP/1.1 ' + IntToStr(Code) + ' Fixture' + CRLF +
    'Content-Type: application/json' + CRLF + 'Connection: close' + CRLF +
    'Content-Length: ' + IntToStr(Length(Body)) + CRLF + Extra + CRLF + Body;
end;

constructor TModelServer.Create(const Replies: array of string);
var
  AddrLen: TSockLen;
  Response: string;
begin
  inherited Create(True);
  FReplies := TStringList.Create;
  FRequests := TStringList.Create;
  for Response in Replies do FReplies.Add(Response);
  FAddress.sin_family := AF_INET;
  FAddress.sin_addr := StrToNetAddr('127.0.0.1');
  FListener := fpSocket(AF_INET, SOCK_STREAM, 0);
  AddrLen := SizeOf(FAddress);
  if (fpBind(FListener, @FAddress, AddrLen) <> 0) or
     (fpGetSockName(FListener, @FAddress, @AddrLen) <> 0) or
     (fpListen(FListener, 4) <> 0) then
    raise Exception.Create('Could not start the loopback fixture');
  Start;
end;

function TModelServer.Base: string;
begin
  Result := 'http://127.0.0.1:' + IntToStr(ntohs(FAddress.sin_port));
end;

procedure TModelServer.Execute;
var
  I, Received, Sent, N, HeaderEnd, BodyLength: Integer;
  Client: TSocket;
  Buffer: array[0..4095] of Char;
  Chunk, Request, Response: RawByteString;
  Headers, Header: string;
begin
  for I := 0 to FReplies.Count - 1 do
  begin
    Client := fpAccept(FListener, nil, nil);
    if Client = TSocket(-1) then Exit;
    try
      if Terminated then Exit;
      Request := '';
      repeat
        Received := fpRecv(Client, @Buffer[0], SizeOf(Buffer), 0);
        if Received <= 0 then Exit;
        SetString(Chunk, PChar(@Buffer[0]), Received);
        Request := Request + Chunk;
      until Pos(CRLF + CRLF, Request) > 0;
      // Headers and JSON may arrive in separate packets. Closing with an unread
      // POST body can reset the loopback connection before the reply is read.
      HeaderEnd := Pos(CRLF + CRLF, Request) + 3;
      BodyLength := 0;
      Headers := Copy(Request, 1, HeaderEnd);
      for Header in Headers.Split([#13, #10]) do
        if SameText(Copy(Header, 1, 15), 'Content-Length:') then
          BodyLength := StrToIntDef(Trim(Copy(Header, 16, MaxInt)), 0);
      while Length(Request) - HeaderEnd < BodyLength do
      begin
        Received := fpRecv(Client, @Buffer[0], SizeOf(Buffer), 0);
        if Received <= 0 then Exit;
        SetString(Chunk, PChar(@Buffer[0]), Received);
        Request := Request + Chunk;
      end;
      FRequests.Add(Request);
      Response := FReplies[I];
      Sent := 0;
      while Sent < Length(Response) do
      begin
        N := fpSend(Client, @Response[Sent+1], Length(Response)-Sent, 0);
        if N <= 0 then Exit;
        Inc(Sent, N);
      end;
    finally
      CloseSocket(Client);
    end;
  end;
end;

destructor TModelServer.Destroy;
var Wake: TSocket;
begin
  Terminate;
  if not Finished then
  begin
    Wake := fpSocket(AF_INET, SOCK_STREAM, 0);
    fpConnect(Wake, @FAddress, SizeOf(FAddress));
    CloseSocket(Wake);
  end;
  WaitFor;
  CloseSocket(FListener);
  FRequests.Free;
  FReplies.Free;
  inherited Destroy;
end;

procedure TAIModelDiscoveryTest.SetUp;
var Id: TGUID;
begin
  inherited SetUp;
  CreateGUID(Id);
  FCacheDir := IncludeTrailingPathDelimiter(GetTempDir) + 'ibiblia-model-test-' + GUIDToString(Id);
  FNames := TStringList.Create;
end;

procedure TAIModelDiscoveryTest.TearDown;
var Found: TSearchRec;
begin
  if FindFirst(FCacheDir + PathDelim + '*.json', faAnyFile, Found) = 0 then
  try
    repeat DeleteFile(FCacheDir + PathDelim + Found.Name) until FindNext(Found) <> 0;
  finally
    FindClose(Found);
  end;
  if DirectoryExists(FCacheDir) then RemoveDir(FCacheDir);
  FNames.Free;
  inherited TearDown;
end;

function TAIModelDiscoveryTest.CachePath: string;
var Found: TSearchRec;
begin
  AssertEquals(0, FindFirst(FCacheDir + PathDelim + '*.json', faAnyFile, Found));
  try
    AssertEquals('opaque filename', 45, Length(Found.Name));
    Result := FCacheDir + PathDelim + Found.Name;
    AssertTrue('one snapshot', FindNext(Found) <> 0);
  finally
    FindClose(Found);
  end;
end;

procedure TAIModelDiscoveryTest.OpenAIFiltersKnownFamiliesAndCachesByCredentialAndEndpoint;
var P, Other: TAIProviderDefinition; Server: TModelServer; Stamp: TDateTime;
begin
  TryBuiltinAIProvider('OpenAI', P);
  Server := TModelServer.Create([Reply('{"data":[{"id":"gpt-future"},{"id":"gpt-image-1"},' +
    '{"id":"future-model"},{"id":"text-embedding-3-small"},{"id":"gpt-future"},' +
    '{"id":"'+TestKey+'"},{"id":"contains-'+TestKey+'"},{"id":"gpt-audio-mini"},' +
    '{"id":"vision","architecture":{"output_modalities":["image"]}}]}')]);
  try
    P.BaseURL := Server.Base + '/v1/';
    RefreshProviderModels(P, TestKey, FNames, FCacheDir);
    AssertEquals(2, FNames.Count);
    AssertEquals('future-model', FNames[0]);
    AssertEquals('gpt-future', FNames[1]);
    AssertTrue(Pos('GET /v1/models HTTP/',Server.Requests[0]) = 1);
    AssertTrue(Pos('authorization: bearer '+TestKey, LowerCase(Server.Requests[0])) > 0);
    FNames.LoadFromFile(CachePath);
    AssertEquals(0, Pos(TestKey,FNames.Text));
    AssertEquals(0, Pos('127.0.0.1',FNames.Text));
    Other := P;
    Other.BaseURL := Server.Base + '/v1';
    AssertTrue(LoadCachedModels(Other, TestKey, FNames, Stamp, FCacheDir));
    AssertTrue(SecondsBetween(Now, Stamp) < 60);
    AssertEquals(2, FNames.Count);
    Other.Id := 'different';
    AssertFalse(LoadCachedModels(Other, TestKey, FNames, Stamp, FCacheDir));
    Other := P;
    Other.Protocol := appOpenAIChat;
    AssertFalse(LoadCachedModels(Other, TestKey, FNames, Stamp, FCacheDir));
    Other := P;
    Other.BaseURL := Server.Base + '/other';
    AssertFalse(LoadCachedModels(Other, TestKey, FNames, Stamp, FCacheDir));
    AssertFalse(LoadCachedModels(P, 'another-fixture', FNames, Stamp, FCacheDir));
  finally
    Server.Free;
  end;
end;

procedure TAIModelDiscoveryTest.CacheIdentityMatchesShortAndLongKeyVectors;
var P: TAIProviderDefinition;

  procedure CheckKey(Size: Integer; const ExpectedName: string);
  var Stamp: TDateTime;
  begin
    FNames.Text := '{"schema":1,"fetched_at":1700000000,"models":["fixture-' + IntToStr(Size) + '"]}';
    FNames.SaveToFile(FCacheDir + PathDelim + ExpectedName + '.json');
    FNames.Clear;
    AssertTrue('key size ' + IntToStr(Size),
      LoadCachedModels(P, StringOfChar('x',Size), FNames, Stamp, FCacheDir));
    AssertEquals(1,FNames.Count);
    AssertEquals('fixture-' + IntToStr(Size), FNames[0]);
  end;

begin
  TryBuiltinAIProvider('OpenAI', P);
  ForceDirectories(FCacheDir);
  // Independent HMAC-SHA1 vectors for the OpenAI catalog. The key used by
  // CacheFile includes one trailing byte, so 63 bytes fill the entire block.
  CheckKey(0, 'e1350509bf9b000357fd9b8da47e1506a8d3dacb');
  CheckKey(62, '0d689682b591851234b09782a9f81a7b3091bba2');
  CheckKey(63, 'ec23dec984cc23dc67dafd802183471576cedcae');
  CheckKey(64, 'e8ccabeb591df6430a6b0e11d61fca913b19bc56');
  CheckKey(160, '7413dca0f4a628039b6cc6a0197606dfb3add473');
  CheckKey(256, 'cc972c4827aff93e586e41397b9bbcc7bfb83d20');
  CheckKey(1024, 'c218a62bfb06e6f78bd4fc87b56155b42f828bc3');
end;

procedure TAIModelDiscoveryTest.LongKeyRefreshAndRepeatedCatalogReads;
var
  P: TAIProviderDefinition;
  Server: TModelServer;
  Key: string;
  Stamp: TDateTime;
  I: Integer;
begin
  TryBuiltinAIProvider('OpenAI', P);
  Server := TModelServer.Create([Reply('{"data":[{"id":"gpt-6.1-terra"}]}')]);
  try
    P.BaseURL := Server.Base + '/v1';
    Key := StringOfChar('x', 164);
    RefreshProviderModels(P, Key, FNames, FCacheDir);
    AssertTrue(Pos('authorization: bearer ' + Key + CRLF, LowerCase(Server.Requests[0])) > 0);
    for I := 1 to 50 do
    begin
      FNames.Clear;
      AssertTrue(LoadCachedModels(P, Key, FNames, Stamp, FCacheDir));
      AssertEquals('gpt-6.1-terra', FNames[0]);
    end;
    AssertFalse(LoadCachedModels(P, Key + 'a', FNames, Stamp, FCacheDir));
    FNames.LoadFromFile(CachePath);
    AssertEquals(0,Pos(Key,FNames.Text));
  finally
    Server.Free;
  end;
end;

procedure TAIModelDiscoveryTest.GeminiPaginatesUsingCapabilityAndEscapedCursor;
var P: TAIProviderDefinition; Server: TModelServer;
begin
  TryBuiltinAIProvider('Google', P);
  Server := TModelServer.Create([
    Reply('{"models":[{"name":"models/embed","supportedGenerationMethods":["embedContent"]},' +
      '{"name":"models/gem-first","supportedGenerationMethods":["generateContent"]}],"nextPageToken":"p+/=?&"}'),
    Reply('{"models":[{"name":"models/gem-second","supportedGenerationMethods":["countTokens","generateContent"]},'+
      '{"name":"models/gem-first","supportedGenerationMethods":["generateContent"]}]}')]);
  try
    P.BaseURL := Server.Base + '/v1beta';
    RefreshProviderModels(P, TestKey, FNames, FCacheDir);
    AssertEquals(2,FNames.Count);
    AssertEquals('gem-first',FNames[0]);
    AssertEquals('gem-second',FNames[1]);
    AssertTrue(Pos('GET /v1beta/models?pageSize=1000&pageToken=p%2B%2F%3D%3F%26 HTTP/',Server.Requests[1]) = 1);
    AssertTrue(Pos('x-goog-api-key: '+TestKey, LowerCase(Server.Requests[0])) > 0);
    AssertEquals(0, Pos('authorization:', LowerCase(Server.Requests[0])));
  finally
    Server.Free;
  end;
end;

procedure TAIModelDiscoveryTest.FailedRefreshPreservesStaleSnapshot;
var P: TAIProviderDefinition; Server: TModelServer; Stamp: TDateTime; Doc: TJSONObject; Path: string;
begin
  TryBuiltinAIProvider('DeepSeek', P);
  Server := TModelServer.Create([Reply('{"data":[{"id":"original"}]}'), Reply(TestKey,403),
    Reply('{"data":[]}'), Reply('bad '+TestKey)]);
  try
    P.BaseURL := Server.Base;
    RefreshProviderModels(P, TestKey, FNames, FCacheDir);
    Path := CachePath;
    FNames.LoadFromFile(Path);
    Doc := TJSONObject(GetJSON(FNames.Text));
    try
      Doc.Int64s['fetched_at'] := DateTimeToUnix(IncHour(Now,-48),False);
      FNames.Text := Doc.AsJSON;
      FNames.SaveToFile(Path);
    finally
      Doc.Free;
    end;
    AssertTrue(LoadCachedModels(P, TestKey, FNames, Stamp, FCacheDir));
    AssertTrue(HoursBetween(Now, Stamp) > AIModelCacheHours);
    try
      RefreshProviderModels(P, TestKey, FNames, FCacheDir);
      Fail('Expected access error');
    except on E: EAIProviderHTTPError do begin
      AssertEquals(403,E.StatusCode);
      AssertEquals(0, Pos(TestKey,E.Message));
    end; end;
    try
      RefreshProviderModels(P, TestKey, FNames, FCacheDir);
      Fail('Expected empty model list error');
    except on E: EConvertError do AssertTrue(E.Message <> ''); end;
    try
      RefreshProviderModels(P, TestKey, FNames, FCacheDir);
      Fail('Expected invalid JSON error');
    except on E: EConvertError do AssertEquals(0,Pos(TestKey,E.Message)); end;
    AssertEquals('original', FNames[0]);
    FNames.Clear;
    AssertTrue(LoadCachedModels(P, TestKey, FNames, Stamp, FCacheDir));
    AssertTrue(HoursBetween(Now, Stamp) > AIModelCacheHours);
    AssertEquals('original', FNames[0]);
  finally
    Server.Free;
  end;
end;

procedure TAIModelDiscoveryTest.CompatibleProviderKeepsItsOwnNamesAndUsesAnonymousRequests;
var P: TAIProviderDefinition; Server: TModelServer;
begin
  P := Default(TAIProviderDefinition);
  Server := TModelServer.Create([Reply('{"data":[{"id":"gpt-audio-locally-renamed"}],"has_more":true}'),
    Reply('{"data":[{"id":"a-text","output_modalities":["text","audio"]}]}')]);
  try
    P.DisplayName := 'Local fixture';
    P.BaseURL := Server.Base;
    P := CustomProviderDefinition(P);
    RefreshProviderModels(P, '', FNames, FCacheDir);
    AssertEquals(2,FNames.Count);
    AssertEquals('gpt-audio-locally-renamed',FNames[1]);
    AssertEquals(0, Pos('authorization:',LowerCase(Server.Requests[0])));
    AssertTrue(Pos('GET /models?after=gpt-audio-locally-renamed HTTP/',Server.Requests[1]) = 1);
  finally
    Server.Free;
  end;
end;

procedure TAIModelDiscoveryTest.RefusesRepeatedContinuationAndRedirect;
const Page = '{"models":[{"name":"models/partial","supportedGenerationMethods":["generateContent"]}],"nextPageToken":"repeat"}';
var P: TAIProviderDefinition; Server: TModelServer; Stamp: TDateTime;
begin
  TryBuiltinAIProvider('Google', P);
  Server := TModelServer.Create([Reply(Page), Reply(Page), Reply('',302,'Location: /unexpected'+CRLF)]);
  try
    P.BaseURL := Server.Base;
    FNames.Add('prior-display');
    try
      RefreshProviderModels(P, TestKey, FNames, FCacheDir);
      Fail('Expected continuation error');
    except on E: EConvertError do AssertTrue(E.Message <> ''); end;
    try
      RefreshProviderModels(P, TestKey, FNames, FCacheDir);
      Fail('Expected redirect error');
    except on E: EAIProviderHTTPError do AssertEquals(302,E.StatusCode); end;
    AssertEquals(3,Server.Requests.Count);
    AssertEquals('prior-display',FNames[0]);
    AssertFalse(LoadCachedModels(P, TestKey, FNames, Stamp, FCacheDir));
  finally
    Server.Free;
  end;
end;

procedure TAIModelDiscoveryTest.GeminiPostPreservesFinalMethodPath;
var Server: TModelServer;
begin
  Server := TModelServer.Create([Reply('{}')]);
  try
    AssertEquals('{}',ProviderRequest(Server.Base+'/models/fixture:generateContent','POST','','{}',True,5000));
    AssertTrue(Pos('POST /models/fixture:generateContent HTTP/', Server.Requests[0]) = 1);
    AssertTrue(Server.Requests[0].EndsWith(CRLF + CRLF + '{}'));
  finally
    Server.Free;
  end;
end;

initialization
  RegisterTest(TAIModelDiscoveryTest);
end.
