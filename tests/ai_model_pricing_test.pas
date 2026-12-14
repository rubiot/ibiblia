unit ai_model_pricing_test;

{$mode objfpc}{$H+}

interface

uses SysUtils, fpcunit, testregistry, llmclient, ai_model_pricing;

type
  TAIModelPricingTests = class(TTestCase)
  published
    procedure UnknownProvidersAndAliasesDoNotInheritPrices;
    procedure DistinguishesMissingCountersFromExplicitZeros;
    procedure TotalTokensCanBeKnownWithoutTheCost;
    procedure UsesSeparateRatesForInputOutputReadsAndWrites;
    procedure RejectsImpossibleUsageAndMissingRates;
    procedure ChargeFromProviderTakesPrecedence;
    procedure AppliesDeepSeekUtcSchedule;
    procedure UsesRateAtTimeOfRequest;
    procedure PricesAdditionalModelsAndRetainsLocalFallback;
    procedure SupplementalPricesCoverAllSevenMissingModels;
    procedure ConsolidatedPricesRespectSourcePriorityAndReload;
    procedure InvalidLocalRatesCannotMakeAModelFree;
    procedure ConsolidatedPricesRetainScheduledAndCacheRates;
    procedure UsesInputContextAndScheduledCacheWrites;
    procedure PlanNeverUsesAPIPrices;
    procedure RejectsUnrecognizedOrInvalidPriceRules;
  end;

implementation

uses Classes, fpjson, jsonparser, ai_models_dev, ai_models_dev_prices, ai_providers,
  ai_model_overrides;

function NewOverridesFolder: string;
var ID: TGUID;
begin
  if CreateGUID(ID) <> 0 then raise Exception.Create('Cannot create price test id');
  Result := ExtractFilePath(ParamStr(0)) + 'price-test-' + GUIDToString(ID);
  if not CreateDir(Result) then raise Exception.Create('Cannot create price test folder');
end;

procedure UsePrices(const Folder, Model, PriceJSON: string);
var Lines: TStringList;
begin
  Lines := TStringList.Create;
  try
    Lines.Add('{"schema":1,"providers":{"OpenAI":{"' + Model +
      '":{"pricing":' + PriceJSON + '}}}}');
    Lines.SaveToFile(Folder + PathDelim + 'iBiblia.overrides.json');
  finally
    Lines.Free;
  end;
  SetModelOverridesTestDirectory(Folder);
end;

procedure ClearPrices(const Folder: string);
begin
  SetModelOverridesTestDirectory('');
  DeleteFile(Folder + PathDelim + 'iBiblia.overrides.json');
  RemoveDir(Folder);
end;

function Counts(Prompt, Completion: Integer): TLLMUsage;
begin
  Result := Default(TLLMUsage);
  Result.PromptTokens := Prompt;
  Result.CompletionTokens := Completion;
  Result.RequestUTC := EncodeDate(2026, 12, 12);
end;

procedure TAIModelPricingTests.UnknownProvidersAndAliasesDoNotInheritPrices;
var USD: Double;
begin
  AssertTrue(HasModelPrice('OpenAI', 'gpt-6-luna'));
  AssertTrue(HasModelPrice('Google', 'gemini-4-hydrogen'));
  AssertTrue(HasModelPrice('DeepSeek', 'deepseek-flash'));
  AssertFalse(HasModelPrice('custom-fixture', 'gpt-6-luna'));
  AssertFalse(HasModelPrice('Google', 'gpt-6-luna'));
  AssertFalse(HasModelPrice('OpenAI', 'gpt-6-luna-unknown'));
  AssertFalse(EstimateModelCost('custom-fixture', 'gpt-6-luna', Counts(500, 40), USD));
end;

procedure TAIModelPricingTests.DistinguishesMissingCountersFromExplicitZeros;
var Usage: TLLMUsage; Total: Int64; USD: Double;
begin
  Usage := Counts(0, 0);
  AssertFalse(CompleteTokenUsage(Usage, Total));
  AssertFalse(EstimateModelCost('OpenAI', 'gpt-6-luna', Usage, USD));
  Usage.PromptKnown := True;
  Usage.CompletionKnown := True;
  AssertTrue(CompleteTokenUsage(Usage, Total));
  AssertEquals(Int64(0), Total);
  AssertTrue(EstimateModelCost('OpenAI', 'gpt-6-luna', Usage, USD));
  AssertEquals(0.0, USD, 1e-12);
  Usage := Counts(120, 0);
  AssertFalse(CompleteTokenUsage(Usage, Total));
  AssertFalse(EstimateModelCost('OpenAI', 'gpt-6-luna', Usage, USD));
  Usage.CompletionKnown := True;
  AssertTrue(CompleteTokenUsage(Usage, Total));
  AssertEquals(Int64(120), Total);
end;

procedure TAIModelPricingTests.TotalTokensCanBeKnownWithoutTheCost;
var Usage: TLLMUsage; Total: Int64; USD: Double;
begin
  Usage := Default(TLLMUsage);
  Usage.TotalTokens := 800;
  AssertTrue(CompleteTokenUsage(Usage, Total));
  AssertEquals(Int64(800), Total);
  AssertFalse(EstimateModelCost('OpenAI', 'gpt-6-luna', Usage, USD));
  Usage := Counts(High(Integer), 2);
  AssertTrue(CompleteTokenUsage(Usage, Total));
  AssertEquals(Int64(High(Integer)) + 2, Total);
end;

procedure TAIModelPricingTests.UsesSeparateRatesForInputOutputReadsAndWrites;
var Usage: TLLMUsage; USD: Double;
begin
  Usage := Counts(4616, 304);
  AssertTrue(EstimateModelCost('OpenAI', 'gpt-6-luna', Usage, USD));
  AssertEquals(0.0006136, USD, 1e-12);
  Usage := Counts(2000, 100);
  Usage.CachedTokens := 1200;
  Usage.CacheWriteTokens := 400;
  AssertTrue(EstimateModelCost('OpenAI', 'gpt-6.1-terra', Usage, USD));
  // 400 ordinary + 60 cached + 500 written + 500 generated.
  AssertEquals(0.00146, USD, 1e-12);
end;

procedure TAIModelPricingTests.RejectsImpossibleUsageAndMissingRates;
var Usage: TLLMUsage; Total: Int64; USD: Double;
begin
  Usage := Counts(100, 10);
  Usage.CachedTokens := 101;
  AssertFalse(EstimateModelCost('OpenAI', 'gpt-6-luna', Usage, USD));
  Usage.CachedTokens := 30;
  Usage.CacheWriteTokens := 4;
  AssertFalse(EstimateModelCost('Google', 'gemini-3.1-flash-lite', Usage, USD));
  Usage.TotalTokens := 78;
  AssertFalse(CompleteTokenUsage(Usage, Total));
  AssertFalse(EstimateModelCost('OpenAI', 'gpt-6-luna', Usage, USD));
  AssertFalse(CompleteTokenUsage(Counts(-1, 2), Total));
end;

procedure TAIModelPricingTests.ChargeFromProviderTakesPrecedence;
var Usage: TLLMUsage; USD: Double;
begin
  Usage := Default(TLLMUsage);
  Usage.CostKnown := True;
  Usage.CostUSD := 0.000123;
  AssertTrue(EstimateModelCost('custom-fixture', 'fixture', Usage, USD));
  AssertEquals(0.000123, USD, 1e-12);
  Usage.CostUSD := 0;
  AssertTrue(EstimateModelCost('OpenAI', 'gpt-6-luna', Usage, USD));
  AssertEquals(0.0, USD, 1e-12);
  Usage.CostUSD := -1;
  AssertFalse(EstimateModelCost('custom-fixture', 'fixture', Usage, USD));
end;

procedure TAIModelPricingTests.AppliesDeepSeekUtcSchedule;
var Usage: TLLMUsage; USD: Double;
begin
  Usage := Counts(1000, 100);
  Usage.CachedTokens := 500;
  Usage.RequestUTC := EncodeDate(2026, 12, 11) + EncodeTime(6, 0, 0, 0);
  AssertTrue(EstimateModelCost('DeepSeek', 'deepseek-flash', Usage, USD));
  AssertEquals(0.000273, USD, 1e-12);
  Usage.RequestUTC := EncodeDate(2026, 12, 11) + EncodeTime(10, 0, 0, 0);
  AssertTrue(EstimateModelCost('DeepSeek', 'deepseek-flash', Usage, USD));
  AssertEquals(0.0001365, USD, 1e-12);
  Usage.RequestUTC := EncodeDate(2026, 12, 12) + EncodeTime(6, 0, 0, 0);
  AssertTrue(EstimateModelCost('DeepSeek', 'deepseek-flash', Usage, USD));
  AssertEquals(0.0001365, USD, 1e-12);
end;

procedure TAIModelPricingTests.UsesRateAtTimeOfRequest;
var Usage: TLLMUsage; USD: Double;
begin
  Usage := Counts(1000, 100);
  AssertTrue(EstimateModelCost('Google', 'gemini-3.8-flash', Usage, USD));
  AssertEquals(0.001125, USD, 1e-12);
  Usage.RequestUTC := EncodeDate(2027, 1, 1);
  AssertTrue(EstimateModelCost('Google', 'gemini-3.8-flash', Usage, USD));
  AssertEquals(0.00225, USD, 1e-12);
end;

procedure TAIModelPricingTests.PricesAdditionalModelsAndRetainsLocalFallback;
var Usage: TLLMUsage; USD: Double;
begin
  Usage := Counts(1000, 100);
  // These IDs exist only in the bundled provider data.
  AssertTrue(EstimateModelCost('OpenAI', 'gpt-5.6', Usage, USD));
  AssertEquals(0.008, USD, 1e-12);
  AssertTrue(EstimateModelCost('Google', 'gemini-2.5-flash', Usage, USD));
  AssertEquals(0.00055, USD, 1e-12);
  Usage.RequestUTC := EncodeDate(2026, 12, 11) + EncodeTime(3, 59, 59, 0);
  AssertTrue(EstimateModelCost('DeepSeek', 'deepseek-v4-flash-vision-exp', Usage, USD));
  AssertEquals(0.00042, USD, 1e-12);
  Usage.RequestUTC := EncodeDate(2026, 12, 11) + EncodeTime(4, 0, 0, 0);
  AssertTrue(EstimateModelCost('DeepSeek', 'deepseek-v4-flash-vision-exp', Usage, USD));
  AssertEquals(0.00021, USD, 1e-12);
  // Legacy API ID only in local overrides.
  AssertTrue(EstimateModelCost('OpenAI', 'gpt-5', Usage, USD));
  AssertEquals(0.00225, USD, 1e-12);
end;

procedure TAIModelPricingTests.SupplementalPricesCoverAllSevenMissingModels;
const
  IDs: array[0..6] of string = ('gpt-5', 'gpt-5-mini', 'gpt-5-nano', 'gpt-4.1-nano',
    'o1', 'o1-mini', 'o3-mini');
  Expected: array[0..6] of Double = (0.0021375, 0.0004275, 0.0000855, 0.0001325,
    0.02025, 0.001485, 0.001485);
var Usage: TLLMUsage; I: Integer; USD: Double; Folder: string;
begin
  Folder := NewOverridesFolder;
  try
    SetModelsDevTestPaths(Folder, '');
    Usage := Counts(1000, 100);
    Usage.CachedTokens := 100;
    for I := Low(IDs) to High(IDs) do
    begin
      AssertTrue(IDs[I], EstimateModelCost('OpenAI', IDs[I], Usage, USD));
      AssertEquals(IDs[I], Expected[I], USD, 1e-12);
      AssertFalse(HasModelPrice('Google', IDs[I]));
    end;
    AssertFalse(HasModelPrice('OpenAI', 'gpt-6-luna'));
  finally
    SetModelsDevTestPaths('', '');
    RemoveDir(Folder);
  end;
end;

procedure TAIModelPricingTests.ConsolidatedPricesRespectSourcePriorityAndReload;
const Model = 'gpt-6-luna';
var Usage: TLLMUsage; USD: Double; Folder: string;
begin
  Folder := NewOverridesFolder;
  try
    Usage := Counts(1000, 100);
    SetModelOverridesTestDirectory(Folder);
    AssertFalse(HasModelPrice('OpenAI', 'gpt-5'));
    AssertTrue(EstimateModelCost('OpenAI', Model, Usage, USD));
    AssertEquals(0.00015, USD, 1e-12);
    UsePrices(Folder, Model, '{"input":2,"output":5}');
    AssertTrue(EstimateModelCost('OpenAI', Model, Usage, USD));
    AssertEquals(0.00015, USD, 1e-12);
    UsePrices(Folder, Model, '{"input":2,"output":5,"override":true}');
    AssertTrue(EstimateModelCost('OpenAI', Model, Usage, USD));
    AssertEquals(0.0025, USD, 1e-12);
    Usage.CostKnown := True;
    Usage.CostUSD := 0.003;
    AssertTrue(EstimateModelCost('OpenAI', Model, Usage, USD));
    AssertEquals(0.003, USD, 1e-12);
    Usage.CostKnown := False;
    UsePrices(Folder, Model, '{"input":"0","output":0,"override":true}');
    AssertTrue(EstimateModelCost('OpenAI', Model, Usage, USD));
    AssertEquals(0.00015, USD, 1e-12);
    UsePrices(Folder, Model, '{"input":0,"output":0,"override":"true"}');
    AssertTrue(EstimateModelCost('OpenAI', Model, Usage, USD));
    AssertEquals(0.00015, USD, 1e-12);
  finally
    ClearPrices(Folder);
  end;
end;

procedure TAIModelPricingTests.InvalidLocalRatesCannotMakeAModelFree;
const Model = 'price-fixture';
var Folder: string; USD: Double;

  procedure Reject(const PriceJSON: string);
  begin
    UsePrices(Folder, Model, PriceJSON);
    AssertFalse(PriceJSON, HasModelPrice('OpenAI', Model));
    AssertFalse(PriceJSON, EstimateModelCost('OpenAI', Model, Counts(200, 10), USD));
  end;

begin
  Folder := NewOverridesFolder;
  try
    Reject('false');
    Reject('{"input":false,"output":0}');
    Reject('{"input":0,"output":"0"}');
    Reject('{"input":0}');
    Reject('{"input":-1,"output":1}');
    Reject('{"input":0,"output":0,"cached":null}');
    Reject('{"input":0,"output":0,"cache_write":-1}');
    Reject('{"input":0,"output":0,"next":{"from":"not-a-date"}}');
    Reject('{"input":0,"output":0,"next":false}');
    Reject('{"input":0,"output":0,"off_peak_factor":"0"}');
    UsePrices(Folder, Model, '{"input":0,"output":0}');
    AssertTrue(EstimateModelCost('OpenAI', Model, Counts(200, 10), USD));
    AssertEquals(0.0, USD, 1e-12);
  finally
    ClearPrices(Folder);
  end;
end;

procedure TAIModelPricingTests.ConsolidatedPricesRetainScheduledAndCacheRates;
const Model = 'price-fixture';
var Usage: TLLMUsage; USD: Double; Folder: string;
begin
  Folder := NewOverridesFolder;
  try
    UsePrices(Folder, Model, '{"input":2,"output":5,"cached":1,"cache_write":3,' +
      '"off_peak_factor":0.5,"next":{"from":"2027-01-01","input":4,"output":9}}');
    Usage := Counts(1000, 100);
    Usage.CachedTokens := 200;
    Usage.CacheWriteTokens := 100;
    AssertTrue(EstimateModelCost('OpenAI', Model, Usage, USD));
    AssertEquals(0.0012, USD, 1e-12);
    Usage.RequestUTC := EncodeDate(2027, 1, 1);
    AssertFalse(EstimateModelCost('OpenAI', Model, Usage, USD));
    Usage.CachedTokens := 0;
    Usage.CacheWriteTokens := 0;
    AssertTrue(EstimateModelCost('OpenAI', Model, Usage, USD));
    AssertEquals(0.0049, USD, 1e-12);
  finally
    ClearPrices(Folder);
  end;
end;

procedure TAIModelPricingTests.UsesInputContextAndScheduledCacheWrites;
var Usage: TLLMUsage; USD: Double;
begin
  Usage := Counts(200000, 100);
  AssertTrue(EstimateModelCost('Google', 'gemini-3.1-pro-preview', Usage, USD));
  AssertEquals(0.4012, USD, 1e-12);
  Usage.PromptTokens := 200001;
  Usage.CachedTokens := 100;
  AssertTrue(EstimateModelCost('Google', 'gemini-3.1-pro-preview', Usage, USD));
  AssertEquals((199901 * 4 + 100 * 0.4 + 100 * 18) / 1000000, USD, 1e-12);
  Usage := Counts(272001, 100);
  Usage.CachedTokens := 200;
  Usage.CacheWriteTokens := 100;
  AssertTrue(EstimateModelCost('OpenAI', 'gpt-6-luna', Usage, USD));
  AssertEquals((271701 * 0.2 + 200 * 0.02 + 100 * 0.25 + 100 * 0.75) / 1000000, USD, 1e-12);
  Usage := Counts(1000, 100);
  Usage.CacheWriteTokens := 100;
  AssertFalse(EstimateModelCost('Google', 'gemini-4-carbon', Usage, USD));
  Usage.RequestUTC := EncodeDate(2027, 1, 12);
  AssertTrue(EstimateModelCost('Google', 'gemini-4-carbon', Usage, USD));
  AssertEquals(0.0061, USD, 1e-12);
end;

procedure TAIModelPricingTests.PlanNeverUsesAPIPrices;
var Usage: TLLMUsage; USD: Double;
begin
  Usage := Counts(1000, 100);
  AssertFalse(HasModelPrice(ChatGPTProviderId, 'gpt-6-luna'));
  AssertFalse(EstimateModelCost(ChatGPTProviderId, 'gpt-6-luna', Usage, USD));
  Usage.CostKnown := True;
  Usage.CostUSD := 0.003;
  AssertFalse(EstimateModelCost(ChatGPTProviderId, 'gpt-6-luna', Usage, USD));
end;

procedure TAIModelPricingTests.RejectsUnrecognizedOrInvalidPriceRules;
var Rates: TModelRates;

  function Supported(const Input, Modifiers: string): Boolean;
  var Doc: TJSONData;
  begin
    Doc := GetJSON('{"cost":{"text":{"input":' + Input + ',"output":{"price":3}}' +
      Modifiers + '}}');
    try
      Result := ModelsDevTextRates(TJSONObject(Doc), EncodeDate(2026,12,14), 450, Rates);
    finally
      Doc.Free;
    end;
  end;

begin
  AssertTrue(Supported('{"price":0}', ''));
  AssertEquals(0.0, Rates.Input, 1e-12);
  AssertTrue(Rates.Cached < 0);
  AssertFalse(Supported('{"price":-2}', ''));
  AssertFalse(Supported('{"price":"2"}', ''));
  AssertFalse(Supported('{"price":2,"cache":{"read":-1}}', ''));
  AssertFalse(Supported('{"price":2,"overrides":[{"when":{"size":{"gte":200}},"price":3}]}', ''));
  AssertFalse(Supported('{"price":2}', ',"multipliers":[{"when":{"unknown":{}},"factor":2}]'));
  AssertFalse(Supported('{"price":2}', ',"multipliers":[{"when":{"date":{"gte":"bad"}},"factor":2}]'));
  AssertFalse(Supported('{"price":2}', ',"multipliers":[{"when":{"context":{"gt":20}},"factor":-2}]'));
  AssertTrue(Supported('{"price":2}', ',"multipliers":[{"when":{"batch":{"equals":true}},"factor":0.5}]'));
  AssertEquals(2.0, Rates.Input, 1e-12);
end;

initialization
  RegisterTest(TAIModelPricingTests);
end.
