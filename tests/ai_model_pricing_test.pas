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
    procedure UsesInputContextAndScheduledCacheWrites;
    procedure PlanNeverUsesAPIPrices;
    procedure RejectsUnrecognizedOrInvalidPriceRules;
  end;

implementation

uses fpjson, jsonparser, ai_models_dev_prices, ai_providers;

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
  // Legacy API ID only in the local fallback table.
  AssertTrue(EstimateModelCost('OpenAI', 'gpt-5', Usage, USD));
  AssertEquals(0.00225, USD, 1e-12);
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
