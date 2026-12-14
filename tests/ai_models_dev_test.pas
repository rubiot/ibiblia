unit ai_models_dev_test;

{$mode objfpc}{$H+}

interface

uses Classes, SysUtils, fpcunit, testregistry;

type
  TModelsDevFixture = class(TTestCase)
  protected
    Folder: string;
    procedure SetUp; override;
    procedure TearDown; override;
  end;

  TModelsDevTests = class(TModelsDevFixture)
  published
    procedure BundledModelsHaveSeparateProvidersAndNoRequestBodies;
    procedure ChecksIndexAndReusesCurrentShard;
    procedure InvalidUpdateKeepsPreviousCatalog;
    procedure MalformedCacheFallsBackAndAbsentDataIsSafe;
    procedure SubscriptionOnlyFetchesItsOwnPublicData;
  end;

  TModelsDevLiveTests = class(TModelsDevFixture)
  published
    procedure FetchAndReloadFourPublicCatalogs;
  end;

implementation

uses fpjson, ai_models_dev, ai_chatgpt_crypto, ai_model_pricing, llmclient,
  ai_options_worker, ai_effective_settings;

const
  Root = 'https://models.dev/experimental/v2.0/';
  Sample = '{"id":"openai","models":{"demo":{"type":"chat","id":"demo",'+
    '"modalities":{"input":["text"],"output":["text"]},"capabilities":'+
    '{"structured_output":true,"reasoning":{"supported":true,"effort":["none","low"]}},'+
    '"cost":{"text":{"input":{"price":2},"output":{"price":5}}},'+
    '"api":{"responses":{"base_url":"https://invalid.example/"}},"experimental":'+
    '{"modes":{"fast":{"service_tier":"priority"}}}}}}';

var
  Requests: TStringList;
  IndexDoc, Reply: string;

function Fetch(const URL: string): string;
begin
  Requests.Add(URL);
  if Pos(Root+'index.json', URL) = 1 then Exit(IndexDoc);
  Result := Reply;
end;

procedure Describe(const Shard, Data: string);
begin
  Reply := Data;
  IndexDoc := Format('{"version":1,"providers":{"%s":{"id":"%s","model_count":1,'+
    '"bytes":%d,"hash":"%s"}}}',[Shard, Shard, Length(Data), Copy(SHA256Hex(Data),1,16)]);
end;

procedure TModelsDevFixture.SetUp;
var ID: TGUID;
begin
  inherited SetUp;
  AssertEquals(0, CreateGUID(ID));
  Folder := ExtractFilePath(ParamStr(0)) + 'test-modelsdev-' + GUIDToString(ID);
  AssertTrue(CreateDir(Folder));
  SetModelsDevTestPaths('', Folder);
  Requests := TStringList.Create;
end;

procedure TModelsDevFixture.TearDown;
const Shards: array[0..3] of string = ('openai', 'google', 'deepseek', 'openai-chatgpt');
var Provider: string;
begin
  SetModelsDevTestPaths('', '');
  FreeAndNil(Requests);
  for Provider in Shards do
    DeleteFile(IncludeTrailingPathDelimiter(Folder) + Provider + '.json');
  AssertTrue(RemoveDir(Folder));
  inherited TearDown;
end;

procedure TModelsDevTests.BundledModelsHaveSeparateProvidersAndNoRequestBodies;
var Row: TJSONObject;
begin
  AssertFalse(ModelsDevSupported('custom-http'));
  AssertFalse(RefreshModelsDev('custom-http', @Fetch));
  AssertEquals(0, Requests.Count);
  AssertNull(ModelsDevModel('OpenAI','GPT-6-LUNA'));
  AssertNull(ModelsDevModel('Google','gpt-6-luna'));
  AssertNull(ModelsDevModel('OpenAI','text-embedding-3-small'));
  Row := ModelsDevModel('OpenAI','gpt-6-luna');
  try
    AssertNotNull(Row);
    AssertNotNull(Row.Find('cost'));
    AssertNull(Row.Find('api'));
    AssertNull(Row.Find('experimental'));
    Row.Delete('cost');
  finally Row.Free end;
  Row := ModelsDevModel('OpenAI','gpt-6-luna');
  try AssertNotNull(Row.Find('cost')) finally Row.Free end;
  Row := ModelsDevModel('ChatGPT','gpt-6-luna');
  try
    AssertNotNull(Row);
    AssertNull(Row.Find('cost'));
    AssertTrue(Row.Objects['capabilities'].Booleans['structured_output']);
  finally Row.Free end;
end;

procedure TModelsDevTests.ChecksIndexAndReusesCurrentShard;
var Usage: TLLMUsage; USD: Double;
begin
  Describe('openai', Sample);
  AssertTrue(RefreshModelsDev('OpenAI', @Fetch));
  AssertEquals(Root+'index.json', Requests[0]);
  AssertEquals(Root+'providers/openai.json', Requests[1]);
  ReloadModelsDev('OpenAI');
  AssertTrue(ModelsDevUpdatedUTC('OpenAI') > 0);
  Usage := Default(TLLMUsage);
  Usage.PromptTokens := 100;
  Usage.CompletionTokens := 50;
  AssertTrue(EstimateModelCost('OpenAI', 'demo', Usage, USD));
  AssertEquals(0.00045, USD, 1e-10);
  AssertEquals('none', FastResponseEffort('OpenAI','demo'));
  AssertTrue(GetModelInfo('OpenAI','demo').SupportsStructOutput);
  AssertFalse(GetModelInfo('DeepSeek','demo').SupportsStructOutput);
  AssertTrue(RefreshModelsDev('OpenAI', @Fetch));
  AssertEquals(3, Requests.Count);
  AssertEquals(Root+'index.json', Requests[2]);
end;

procedure TModelsDevTests.InvalidUpdateKeepsPreviousCatalog;
begin
  Describe('openai', Sample);
  AssertTrue(RefreshModelsDev('OpenAI', @Fetch));
  Describe('openai', StringReplace(Sample,'demo','test',[rfReplaceAll]));
  Reply := StringReplace(Reply,'test','bad!',[rfReplaceAll]);
  AssertFalse(RefreshModelsDev('OpenAI', @Fetch));
  Describe('openai', StringReplace(Sample,'openai','google',[]));
  AssertFalse(RefreshModelsDev('OpenAI', @Fetch));
  Describe('openai', StringReplace(Sample,'"price":2','"price":-1',[]));
  AssertFalse(RefreshModelsDev('OpenAI', @Fetch));
  Describe('openai', StringReplace(Sample,'"supported":true','"supported":"yes"',[]));
  AssertFalse(RefreshModelsDev('OpenAI', @Fetch));
  Describe('openai', StringReplace(Sample,'"effort":["none","low"]','"effort":"none"',[]));
  AssertFalse(RefreshModelsDev('OpenAI', @Fetch));
  Describe('openai', '{"broken":');
  AssertFalse(RefreshModelsDev('OpenAI', @Fetch));
  IndexDoc := '{}';
  AssertFalse(RefreshModelsDev('OpenAI', @Fetch));
  ReloadModelsDev('OpenAI');
  AssertTrue(HasModelPrice('OpenAI','demo'));
  AssertFalse(HasModelPrice('OpenAI','test'));
end;

procedure TModelsDevTests.MalformedCacheFallsBackAndAbsentDataIsSafe;
begin
  Requests.Add('{"fake":');
  Requests.SaveToFile(IncludeTrailingPathDelimiter(Folder)+'openai.json');
  AssertEquals(0.0, ModelsDevUpdatedUTC('OpenAI'), 0.001);
  AssertTrue(HasModelPrice('OpenAI','gpt-5.6'));
  SetModelsDevTestPaths(Folder, '');
  AssertNull(ModelsDevModel('OpenAI','gpt-6-luna'));
  AssertFalse(HasModelPrice('OpenAI','gpt-6-luna'));
  AssertTrue(HasModelPrice('OpenAI','gpt-5'));
  AssertEquals('default',FastResponseEffort('OpenAI','new-model'));
end;

procedure TModelsDevTests.SubscriptionOnlyFetchesItsOwnPublicData;
begin
  Describe('openai-chatgpt', StringReplace(Sample, 'openai', 'openai-chatgpt', []));
  AssertTrue(RefreshModelsDev('ChatGPT', @Fetch));
  AssertEquals(2, Requests.Count);
  AssertEquals(Root+'index.json?include=openai-chatgpt', Requests[0]);
  AssertEquals(Root+'providers/openai-chatgpt.json', Requests[1]);
  AssertFalse(HasModelPrice('ChatGPT','demo'));
end;

procedure TModelsDevLiveTests.FetchAndReloadFourPublicCatalogs;
const
  Providers: array[0..3] of string = ('OpenAI', 'DeepSeek', 'Google', 'ChatGPT');
  IDs: array[0..3] of string = ('gpt-6-luna', 'deepseek-flash', 'gemini-3.8-flash', 'gpt-6.1-terra');
var
  I: Integer; Started: QWord;
  Connection: TAIResolvedConnection;
  Task: IAIOptionsTask;
  Failure: string;
  Row: TJSONObject;
begin
  // Force the complete network path, without credentials or the packaged files.
  SetModelsDevTestPaths(Folder + PathDelim + 'empty', Folder);
  for I := Low(Providers) to High(Providers) do
  begin
    Connection := Default(TAIResolvedConnection);
    Connection.Provider := Providers[I];
    Task := StartAIOptionsTask(aoModelsDev, Connection);
    Started := GetTickCount64;
    while not Task.Finished and (GetTickCount64-Started < 60000) do Sleep(20);
    AssertTrue(Providers[I], Task.Finished);
    Task.ReadResult(nil, Failure);
    AssertEquals(Providers[I], '', Failure);
    ReloadModelsDev(Providers[I]);
    Row := ModelsDevModel(Providers[I], IDs[I]);
    try AssertNotNull(Providers[I],Row) finally Row.Free end;
  end;
end;

initialization
  RegisterTest(TModelsDevTests);
  if GetEnvironmentVariable('IBIBLIA_TEST_MODELSDEV') = '1' then
    RegisterTest(TModelsDevLiveTests);
end.
