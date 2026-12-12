unit ai_model_pricing;

{$mode objfpc}{$H+}

interface

uses llmclient;

function EstimateModelCost(const Provider, Model: string; const Usage: TLLMUsage;
  out USD: Double): Boolean;
function HasModelPrice(const Provider, Model: string): Boolean;
function CompleteTokenUsage(const Usage: TLLMUsage; out Total: Int64): Boolean;

implementation

uses Classes, SysUtils, DateUtils, Math, fpjson, jsonparser;

type
  TModelRates = record
    Input, Output, Cached, WriteRate, OffPeak: Double;
  end;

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

function ReadRates(const Provider, Model: string; UTC: TDateTime; out Rates: TModelRates): Boolean;
var
  Row, Providers: TJSONObject;
  Change: TJSONObject;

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
  LoadCatalog;
  if Catalog = nil then Exit;
  Providers := Catalog.Get('providers', TJSONObject(nil));
  if Providers = nil then Exit;
  Row := Providers.Get(Provider, TJSONObject(nil));
  if Row = nil then Exit;
  Row := Row.Get(Model, TJSONObject(nil));
  if Row = nil then Exit;
  Change := Row.Get('next', TJSONObject(nil));
  if (Change <> nil) and (FormatDateTime('yyyy-mm-dd', UTC) >= Change.Get('from', '9999-12-31')) then
    Row := Change;
  if not ReadPrice('input', Rates.Input) or not ReadPrice('output', Rates.Output) then Exit;
  ReadPrice('cached', Rates.Cached);
  ReadPrice('cache_write', Rates.WriteRate);
  if not ReadPrice('off_peak_factor', Rates.OffPeak) then Rates.OffPeak := 1;
  Result := True;
end;

function HasModelPrice(const Provider, Model: string): Boolean;
var Rates: TModelRates;
begin
  Result := ReadRates(Provider, Model, LocalTimeToUniversal(Now), Rates);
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

function OffPeak(UTC: TDateTime): Boolean;
begin
  // Published DeepSeek UTC schedule, excluding exceptional holidays.
  Result := (DayOfTheWeek(UTC) > 5) or not (HourOf(UTC) in [1..3, 6..9]);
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
  if Usage.CostKnown then
  begin
    if not ValidPrice(Usage.CostUSD) then Exit(False);
    USD := Usage.CostUSD;
    Exit(True);
  end;
  if not HasBreakdown(Usage) or not CompleteTokenUsage(Usage, Total) then Exit(False);
  UTC := Usage.RequestUTC;
  if UTC = 0 then UTC := LocalTimeToUniversal(Now);
  if not ReadRates(Provider, Model, UTC, Rates) then Exit(False);
  // Cache reads and writes are subsets of the prompt, not additional tokens.
  Regular := Int64(Usage.PromptTokens) - Usage.CachedTokens - Usage.CacheWriteTokens;
  if (Regular < 0) or (Usage.CachedTokens < 0) or (Usage.CacheWriteTokens < 0) or
     ((Usage.CachedTokens > 0) and (Rates.Cached < 0)) or
     ((Usage.CacheWriteTokens > 0) and (Rates.WriteRate < 0)) then Exit(False);
  Amount := Regular * Rates.Input + Usage.CompletionTokens * Rates.Output +
    Usage.CachedTokens * Rates.Cached + Usage.CacheWriteTokens * Rates.WriteRate;
  if OffPeak(UTC) then Amount := Amount * Rates.OffPeak;
  USD := Amount / 1000000;
  Result := ValidPrice(USD);
end;

finalization
  Catalog.Free;

end.
