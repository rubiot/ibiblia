unit ai_model_overrides_test;

{$mode objfpc}{$H+}

interface

uses Classes, SysUtils, fpcunit, testregistry;

type
  TModelOverridesTests = class(TTestCase)
  private
    FFolder: string;
    FChoices: TStringList;
    procedure WriteFileText(const FileName, Content: string);
    procedure SetOverrides(const OpenAIEntries: string);
    procedure CheckCatalogDefaults;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure MissingFileKeepsPublicCapabilitiesWithoutSuggestingModels;
    procedure MalformedOrUnsupportedFilesDoNotRetainStaleSettings;
    procedure ExplicitFalseAndDefaultTakePrecedenceUntilReload;
    procedure OnlyExplicitSuggestionsAppearInTheLocalList;
    procedure OverridesMatchProviderAndModelExactly;
    procedure SubscriptionAndCustomProvidersDoNotUseApiSuggestions;
    procedure BundledSuggestionsRemainSeparateFromPublicCatalog;
    procedure OlderFilesAreReadOnlyWhenTheNewFileIsAbsent;
    procedure LegacyArrayAndInvalidPricingRemainIndependent;
    procedure ReloadUpdatesCapabilitiesAndPricesTogether;
  end;

implementation

uses fpjson, ai_model_overrides, ai_models_dev, ai_providers, llmclient;

const
  OverridesFile = 'iBiblia.overrides.json';
  SampleCatalog = '{"id":"openai","models":{"demo":{"id":"demo","type":"chat",' +
    '"modalities":{"input":["text"],"output":["text"]},"capabilities":' +
    '{"structured_output":true,"reasoning":{"supported":true,"effort":["none","low"]}}}}}';
  DisableControls = '"demo":{"suggest":true,"supports_struct_output":false,"fast_effort":"default"}';

procedure TModelOverridesTests.WriteFileText(const FileName, Content: string);
var Stream: TFileStream;
begin
  Stream := TFileStream.Create(FFolder + PathDelim + FileName, fmCreate);
  try
    Stream.WriteBuffer(Content[1], Length(Content));
  finally
    Stream.Free;
  end;
end;

procedure TModelOverridesTests.SetOverrides(const OpenAIEntries: string);
begin
  WriteFileText(OverridesFile, '{"schema":1,"providers":{"OpenAI":{' + OpenAIEntries + '}}}');
  ReloadModelRegistry;
end;

procedure TModelOverridesTests.SetUp;
var ID: TGUID;
begin
  inherited SetUp;
  AssertEquals(0, CreateGUID(ID));
  FFolder := ExtractFilePath(ParamStr(0)) + 'test-overrides-' + GUIDToString(ID);
  AssertTrue(CreateDir(FFolder));
  FChoices := TStringList.Create;
  FChoices.CaseSensitive := True;
  WriteFileText('openai.json', SampleCatalog);
  SetModelsDevTestPaths(FFolder, '');
  SetModelOverridesTestDirectory(FFolder);
end;

procedure TModelOverridesTests.TearDown;
begin
  SetModelsDevTestPaths('', '');
  SetModelOverridesTestDirectory('');
  FChoices.Free;
  if FFolder <> '' then
  begin
    DeleteFile(FFolder + PathDelim + OverridesFile);
    DeleteFile(FFolder + PathDelim + 'openai.json');
    DeleteFile(FFolder + PathDelim + 'iBiblia.models.json');
    DeleteFile(FFolder + PathDelim + 'iBiblia.pricing.json');
    AssertTrue(RemoveDir(FFolder));
  end;
  inherited TearDown;
end;

procedure TModelOverridesTests.CheckCatalogDefaults;
begin
  AssertTrue(GetModelInfo('OpenAI', 'demo').SupportsStructOutput);
  AssertEquals('none', FastResponseEffort('OpenAI', 'demo'));
  AssertTrue(SupportsAssociationEffort('OpenAI', 'demo', 'low'));
  FillSupportedModelNames(FChoices, 'OpenAI');
  AssertEquals(0, FChoices.Count);
end;

procedure TModelOverridesTests.MissingFileKeepsPublicCapabilitiesWithoutSuggestingModels;
begin
  CheckCatalogDefaults;
  AssertFalse(GetModelInfo('OpenAI', 'unlisted').SupportsStructOutput);
  AssertEquals('default', FastResponseEffort('OpenAI', 'unlisted'));
  AssertFalse(FileExists(FFolder + PathDelim + OverridesFile));
end;

procedure TModelOverridesTests.MalformedOrUnsupportedFilesDoNotRetainStaleSettings;
const InvalidFiles: array[0..3] of string = (
  '{"schema":1,"providers":',
  '{"schema":2,"providers":{"OpenAI":{' + DisableControls + '}}}',
  '{"schema":1,"providers":[]}',
  '[]');
var Content: string;
begin
  for Content in InvalidFiles do
  begin
    SetOverrides(DisableControls);
    AssertFalse(GetModelInfo('OpenAI', 'demo').SupportsStructOutput);
    WriteFileText(OverridesFile, Content);
    ReloadModelRegistry;
    CheckCatalogDefaults;
  end;
end;

procedure TModelOverridesTests.ExplicitFalseAndDefaultTakePrecedenceUntilReload;
begin
  CheckCatalogDefaults;
  SetOverrides(DisableControls);
  AssertFalse(GetModelInfo('OpenAI', 'demo').SupportsStructOutput);
  AssertEquals('default', FastResponseEffort('OpenAI', 'demo'));
  AssertFalse(SupportsAssociationEffort('OpenAI', 'demo', 'low'));
  SetOverrides('"demo":{"suggest":true}');
  AssertTrue(GetModelInfo('OpenAI', 'demo').SupportsStructOutput);
  AssertEquals('none', FastResponseEffort('OpenAI', 'demo'));
  AssertTrue(DeleteFile(FFolder + PathDelim + OverridesFile));
  ReloadModelRegistry;
  CheckCatalogDefaults;
end;

procedure TModelOverridesTests.OnlyExplicitSuggestionsAppearInTheLocalList;
begin
  SetOverrides('"visible":{"suggest":true},"hidden":{"suggest":false},' +
    '"price-only":{"pricing":{"input":1,"output":2}},' +
    '"control-only":{"supports_struct_output":true,"fast_effort":"none"}');
  FillSupportedModelNames(FChoices, 'OpenAI');
  AssertEquals(1, FChoices.Count);
  AssertEquals('visible', FChoices[0]);
  AssertTrue(GetModelInfo('OpenAI', 'control-only').SupportsStructOutput);
  AssertEquals('none', FastResponseEffort('OpenAI', 'control-only'));
end;

procedure TModelOverridesTests.OverridesMatchProviderAndModelExactly;
begin
  WriteFileText(OverridesFile, '{"schema":1,"providers":{' +
    '"OpenAI":{"Fixture":{"supports_struct_output":true,"fast_effort":"none"}},' +
    '"DeepSeek":{"Fixture":{"supports_struct_output":false,"fast_effort":"disabled"}}}}');
  ReloadModelRegistry;
  AssertTrue(GetModelInfo('OpenAI', 'Fixture').SupportsStructOutput);
  AssertFalse(GetModelInfo('OpenAI', 'fixture').SupportsStructOutput);
  AssertFalse(GetModelInfo('OpenAI', 'Fixture-alias').SupportsStructOutput);
  AssertFalse(GetModelInfo('DeepSeek', 'Fixture').SupportsStructOutput);
  AssertEquals('none', FastResponseEffort('OpenAI', 'Fixture'));
  AssertEquals('default', FastResponseEffort('OpenAI', 'fixture'));
  AssertEquals('disabled', FastResponseEffort('DeepSeek', 'Fixture'));
  AssertEquals('default', FastResponseEffort('Google', 'Fixture'));
end;

procedure TModelOverridesTests.SubscriptionAndCustomProvidersDoNotUseApiSuggestions;
begin
  SetOverrides('"shared":{"supports_struct_output":true,"suggest":true}');
  FillSupportedModelNames(FChoices);
  AssertEquals(1, FChoices.Count);
  FillSupportedModelNames(FChoices, ChatGPTProviderId);
  AssertEquals(0, FChoices.Count);
  AssertFalse(GetModelInfo(ChatGPTProviderId, 'shared').SupportsStructOutput);
  FillSupportedModelNames(FChoices, 'custom-fixture');
  AssertEquals(0, FChoices.Count);
  AssertFalse(GetModelInfo('custom-fixture', 'shared').SupportsStructOutput);
end;

procedure TModelOverridesTests.BundledSuggestionsRemainSeparateFromPublicCatalog;
begin
  SetModelsDevTestPaths('', '');
  SetModelOverridesTestDirectory('');
  FillSupportedModelNames(FChoices);
  AssertEquals(21, FChoices.Count);
  FillSupportedModelNames(FChoices, 'OpenAI');
  AssertEquals(9, FChoices.Count);
  AssertTrue(FChoices.IndexOf('gpt-6-luna') >= 0);
  AssertTrue(FChoices.IndexOf('o1-mini') >= 0);
  AssertEquals(-1, FChoices.IndexOf('gpt-5.4-mini'));
  AssertEquals(-1, FChoices.IndexOf('gpt-5'));
  FillSupportedModelNames(FChoices, 'DeepSeek');
  AssertEquals(7, FChoices.Count);
  AssertTrue(FChoices.IndexOf('deepseek-flash') >= 0);
  FillSupportedModelNames(FChoices, 'Google');
  AssertEquals(5, FChoices.Count);
  AssertTrue(FChoices.IndexOf('gemini-3.1-flash-lite-preview') >= 0);
end;

procedure TModelOverridesTests.OlderFilesAreReadOnlyWhenTheNewFileIsAbsent;
var Pricing: TJSONObject;
begin
  WriteFileText('iBiblia.models.json',
    '{"models":[{"provider":"OpenAI","name":"demo","supports_struct_output":false,'+
    '"fast_effort":"default"},{"provider":"Google","name":"old","supports_struct_output":true}]}');
  WriteFileText('iBiblia.pricing.json',
    '{"providers":{"OpenAI":{"demo":{"input":5,"output":8},"only-price":{"input":2,"output":3}}}}');
  ReloadModelRegistry;
  AssertFalse(GetModelInfo('OpenAI', 'demo').SupportsStructOutput);
  AssertEquals('default', FastResponseEffort('OpenAI', 'demo'));
  AssertTrue(GetModelInfo('Google', 'old').SupportsStructOutput);
  AssertEquals(Ord(lbGoogle), Ord(GetModelInfo('old').Backend));
  FillSupportedModelNames(FChoices, 'OpenAI');
  AssertEquals(1, FChoices.Count);
  AssertEquals('demo', FChoices[0]);
  Pricing := ModelPricingOverride('OpenAI','demo');
  try
    AssertNotNull(Pricing);
    AssertEquals(5, Pricing.Integers['input']);
  finally
    Pricing.Free;
  end;
  AssertFalse(FileExists(FFolder + PathDelim + OverridesFile));
  SetOverrides('"new":{"suggest":true}');
  FillSupportedModelNames(FChoices);
  AssertEquals(1, FChoices.Count);
  AssertEquals('new', FChoices[0]);
  AssertTrue(GetModelInfo('OpenAI', 'demo').SupportsStructOutput);
  AssertNull(ModelPricingOverride('OpenAI','demo'));
  WriteFileText(OverridesFile, '{"schema":2}');
  ReloadModelRegistry;
  CheckCatalogDefaults;
  AssertTrue(FileExists(FFolder + PathDelim + 'iBiblia.models.json'));
  AssertTrue(FileExists(FFolder + PathDelim + 'iBiblia.pricing.json'));
end;

procedure TModelOverridesTests.LegacyArrayAndInvalidPricingRemainIndependent;
begin
  WriteFileText('iBiblia.models.json',
    '[{"provider":"DeepSeek","name":"older","supports_struct_output":true,"fast_effort":"disabled"}]');
  WriteFileText('iBiblia.pricing.json', '{"providers":');
  ReloadModelRegistry;
  AssertTrue(GetModelInfo('DeepSeek', 'older').SupportsStructOutput);
  AssertEquals('disabled', FastResponseEffort('DeepSeek', 'older'));
  AssertNull(ModelPricingOverride('DeepSeek','older'));
  FillSupportedModelNames(FChoices);
  AssertEquals(1, FChoices.Count);
end;

procedure TModelOverridesTests.ReloadUpdatesCapabilitiesAndPricesTogether;
var First, Second: TJSONObject;
begin
  SetOverrides('"demo":{"supports_struct_output":false,"pricing":{"input":1,"output":3}}');
  First := ModelPricingOverride('OpenAI', 'demo');
  try
    AssertNotNull(First);
    AssertFalse(GetModelInfo('OpenAI','demo').SupportsStructOutput);
    SetOverrides('"demo":{"pricing":{"input":2,"output":4}}');
    AssertTrue(GetModelInfo('OpenAI','demo').SupportsStructOutput);
    Second := ModelPricingOverride('OpenAI', 'demo');
    try
      AssertNotNull(Second);
      AssertEquals(1, First.Integers['input']);
      AssertEquals(2, Second.Integers['input']);
    finally
      Second.Free;
    end;
  finally
    First.Free;
  end;
end;

initialization
  RegisterTest(TModelOverridesTests);

end.
