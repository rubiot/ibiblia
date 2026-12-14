unit ai_model_pricing;

{$mode objfpc}{$H+}

interface

uses llmclient;

function EstimateModelCost(const Provider, Model: string; const Usage: TLLMUsage;
  out USD: Double): Boolean;
function HasModelPrice(const Provider, Model: string): Boolean;
function CompleteTokenUsage(const Usage: TLLMUsage; out Total: Int64): Boolean;

implementation

uses Classes, SysUtils, DateUtils, Math, fpjson, jsonparser, ai_providers,
  ai_models_dev, ai_models_dev_prices;

var
  Catalog: TJSONObject;
  Loaded: Boolean;

procedure LoadCatalog;
var
  Path: string;
  Stream: TFileStream;
  Data: TJSONData;
begin
  if Loaded then Exit;
  Loaded := True;
  Path := ExtractFilePath(ParamStr(0));
  {$IFDEF FPCUNIT}
  Path := ExpandFileName(Path + '..' + PathDelim);
  {$ENDIF}
  Path := IncludeTrailingPathDelimiter(Path) + 'iBiblia.pricing.json';
  if not FileExists(Path) then Exit;
  try
    Stream := TFileStream.Create(Path, fmOpenRead or fmShareDenyWrite);
    try
      Data := GetJSON(Stream);
      if Data is TJSONObject then Catalog := TJSONObject(Data)
      else Data.Free;
    finally
      Stream.Free;
    end;
  except
    // Missing or malformed optional prices do not prevent evaluation.
    on E: Exception do Catalog := nil;
  end;
end;

function ValidPrice(Value: Double): Boolean;
begin
  Result := (Value >= 0) and not IsInfinite(Value) and not IsNan(Value);
end;

function ReadLocalRates(Row: TJSONObject; UTC: TDateTime; out Rates: TModelRates): Boolean;
var
  Change: TJSONObject;
  Factor: Double;

  function ReadPrice(const Name: string; out Value: Double): Boolean;
  var Field: TJSONData;
  begin
    Value := -1;
    Field := Row.Find(Name);
    if (Field = nil) or (Field.JSONType <> jtNumber) then Exit(False);
    Value := Field.AsFloat;
    Result := ValidPrice(Value);
  end;

begin
  Result := False;
  if Row = nil then Exit;
  Change := Row.Get('next', TJSONObject(nil));
  if (Change <> nil) and (FormatDateTime('yyyy-mm-dd', UTC) >= Change.Get('from', '9999-12-31')) then
    Row := Change;
  if not ReadPrice('input', Rates.Input) or not ReadPrice('output', Rates.Output) then Exit;
  ReadPrice('cached', Rates.Cached);
  ReadPrice('cache_write', Rates.WriteRate);
  // The legacy table starts at peak rates. Models.dev applies its own UTC rules.
  if ReadPrice('off_peak_factor', Factor) and
     ((DayOfTheWeek(UTC) > 5) or not (HourOf(UTC) in [1..3, 6..9])) then
  begin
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
begin
  if UsesChatGPTPlan(Provider) then Exit(False);
  LoadCatalog;
  Row := Catalog;
  if Assigned(Row) then Row := Row.Get('providers', TJSONObject(nil));
  if Assigned(Row) then Row := Row.Get(Provider, TJSONObject(nil));
  if Assigned(Row) then Row := Row.Get(Model, TJSONObject(nil));
  if Assigned(Row) and Row.Get('override', False) and ReadLocalRates(Row, UTC, Rates) then
    Exit(True);
  Remote := ModelsDevModel(Provider, Model);
  try
    if ModelsDevTextRates(Remote, UTC, PromptTokens, Rates) then Exit(True);
  finally
    Remote.Free;
  end;
  Result := ReadLocalRates(Row, UTC, Rates);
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

finalization
  Catalog.Free;

end.
