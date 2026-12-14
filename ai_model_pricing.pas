unit ai_model_pricing;

{$mode objfpc}{$H+}

interface

uses llmclient;

function EstimateModelCost(const Provider, Model: string; const Usage: TLLMUsage;
  out USD: Double): Boolean;
function HasModelPrice(const Provider, Model: string): Boolean;
function CompleteTokenUsage(const Usage: TLLMUsage; out Total: Int64): Boolean;

implementation

uses SysUtils, DateUtils, Math, fpjson, ai_providers, ai_model_overrides,
  ai_models_dev, ai_models_dev_prices;

function ValidPrice(Value: Double): Boolean;
begin
  Result := (Value >= 0) and not IsInfinite(Value) and not IsNan(Value);
end;

function ReadLocalRates(Row: TJSONObject; UTC: TDateTime; out Rates: TModelRates;
  out Preferred: Boolean): Boolean;
var
  Field, StartDate: TJSONData;
  ChangeUTC: TDateTime;
  Factor: Double;

  function ReadPrice(const Name: string; out Value: Double; Optional: Boolean = False): Boolean;
  var Item: TJSONData;
  begin
    Value := -1;
    Item := Row.Find(Name);
    if Item = nil then Exit(Optional);
    if Item.JSONType <> jtNumber then Exit(False);
    Value := Item.AsFloat;
    Result := ValidPrice(Value) and (Value < MaxDouble / High(Int64));
  end;

begin
  Result := False;
  Preferred := False;
  if Row = nil then Exit;
  Field := Row.Find('override');
  if Assigned(Field) then
  begin
    if Field.JSONType <> jtBoolean then Exit;
    Preferred := Field.AsBoolean;
  end;
  Field := Row.Find('next');
  if Assigned(Field) then
  begin
    if not (Field is TJSONObject) then Exit;
    StartDate := TJSONObject(Field).Find('from');
    if (StartDate = nil) or (StartDate.JSONType <> jtString) or
       (Length(StartDate.AsString) <> 10) or
       not TryISO8601ToDate(StartDate.AsString + 'T00:00:00Z', ChangeUTC, True) then Exit;
    if UTC >= ChangeUTC then Row := TJSONObject(Field);
  end;
  if not ReadPrice('input', Rates.Input) or not ReadPrice('output', Rates.Output) or
     not ReadPrice('cached', Rates.Cached, True) or
     not ReadPrice('cache_write', Rates.WriteRate, True) or
     not ReadPrice('off_peak_factor', Factor, True) then Exit;
  // Local prices start at peak rates. Models.dev applies its own UTC rules.
  if (Factor >= 0) and
     ((DayOfTheWeek(UTC) > 5) or not (HourOf(UTC) in [1..3, 6..9])) then
  begin
    if (Factor > 1) and (Max(Max(Rates.Input, Rates.Output), Max(Rates.Cached, Rates.WriteRate))
      >= (MaxDouble / High(Int64)) / Factor) then Exit;
    Rates.Input := Rates.Input * Factor;
    Rates.Output := Rates.Output * Factor;
    if Rates.Cached >= 0 then Rates.Cached := Rates.Cached * Factor;
    if Rates.WriteRate >= 0 then Rates.WriteRate := Rates.WriteRate * Factor;
  end;
  Result := True;
end;

function ReadRates(const Provider, Model: string; UTC: TDateTime; PromptTokens: Integer;
  out Rates: TModelRates): Boolean;
var
  Row, Remote: TJSONObject;
  Local: TModelRates;
  LocalValid, Preferred: Boolean;
begin
  if UsesChatGPTPlan(Provider) then Exit(False);
  Row := ModelPricingOverride(Provider, Model);
  try
    LocalValid := ReadLocalRates(Row, UTC, Local, Preferred);
  finally
    Row.Free;
  end;
  if not (LocalValid and Preferred) then
  begin
    Remote := ModelsDevModel(Provider, Model);
    try
      if ModelsDevTextRates(Remote, UTC, PromptTokens, Rates) then Exit(True);
    finally
      Remote.Free;
    end;
  end;
  Result := LocalValid;
  if Result then Rates := Local;
end;

function HasModelPrice(const Provider, Model: string): Boolean;
var Rates: TModelRates;
begin
  Result := ReadRates(Provider, Model, LocalTimeToUniversal(Now), 0, Rates);
end;

function HasBreakdown(const Usage: TLLMUsage): Boolean;
begin
  Result := (Usage.PromptKnown or (Usage.PromptTokens > 0)) and
    (Usage.CompletionKnown or (Usage.CompletionTokens > 0));
end;

function CompleteTokenUsage(const Usage: TLLMUsage; out Total: Int64): Boolean;
var Sum: Int64;
begin
  Total := 0;
  if (Usage.PromptTokens < 0) or (Usage.CompletionTokens < 0) or
     (Usage.TotalTokens < 0) then Exit(False);
  Sum := Int64(Usage.PromptTokens) + Usage.CompletionTokens;
  // A reported total alone suffices for ranking tokens, but not for pricing.
  if Usage.TotalKnown or (Usage.TotalTokens > 0) then
  begin
    if (Sum > Usage.TotalTokens) or (HasBreakdown(Usage) and (Sum <> Usage.TotalTokens)) then
      Exit(False);
    Total := Usage.TotalTokens;
  end
  else if HasBreakdown(Usage) then Total := Sum
  else Exit(False);
  Result := True;
end;

function EstimateModelCost(const Provider, Model: string; const Usage: TLLMUsage;
  out USD: Double): Boolean;
var
  Rates: TModelRates;
  UTC: TDateTime;
  Total, Regular: Int64;
  Amount: Double;
begin
  USD := 0;
  if UsesChatGPTPlan(Provider) then Exit(False);
  if Usage.CostKnown then
  begin
    if not ValidPrice(Usage.CostUSD) then Exit(False);
    USD := Usage.CostUSD;
    Exit(True);
  end;
  if not HasBreakdown(Usage) or not CompleteTokenUsage(Usage, Total) then Exit(False);
  UTC := Usage.RequestUTC;
  if UTC = 0 then UTC := LocalTimeToUniversal(Now);
  if not ReadRates(Provider, Model, UTC, Usage.PromptTokens, Rates) then Exit(False);
  // Cache reads and writes are subsets of the prompt, not additional tokens.
  Regular := Int64(Usage.PromptTokens) - Usage.CachedTokens - Usage.CacheWriteTokens;
  if (Regular < 0) or (Usage.CachedTokens < 0) or (Usage.CacheWriteTokens < 0) or
     ((Usage.CachedTokens > 0) and (Rates.Cached < 0)) or
     ((Usage.CacheWriteTokens > 0) and (Rates.WriteRate < 0)) then Exit(False);
  Amount := Regular * Rates.Input + Usage.CompletionTokens * Rates.Output +
    Usage.CachedTokens * Rates.Cached + Usage.CacheWriteTokens * Rates.WriteRate;
  USD := Amount / 1000000;
  Result := ValidPrice(USD);
end;

end.
