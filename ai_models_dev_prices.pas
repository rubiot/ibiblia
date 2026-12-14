unit ai_models_dev_prices;

{$mode objfpc}{$H+}

interface

uses fpjson;

type
  TModelRates = record
    Input, Output, Cached, WriteRate: Double;
  end;

// Standard text requests only. Prices are in USD per million tokens.
function ModelsDevTextRates(Model: TJSONObject; UTC: TDateTime; PromptTokens: Integer;
  out Rates: TModelRates): Boolean;

implementation

uses SysUtils, DateUtils, Math, StrUtils;

procedure Require(Valid: Boolean);
begin
  if not Valid then raise EConvertError.Create('Unsupported Models.dev rate');
end;

function Price(Field: TJSONData): Double;
begin
  Require(Assigned(Field) and (Field.JSONType = jtNumber));
  Result := Field.AsFloat;
  Require((Result >= 0) and not IsInfinite(Result) and not IsNan(Result));
end;

function Operand(Obj: TJSONObject; const Op: string; Kind: TJSONType): TJSONData;
begin
  Result := Obj.Find(Op);
  Require((Obj.Count = 1) and Assigned(Result) and (Result.JSONType = Kind));
end;

function Matches(Cond: TJSONObject; UTC: TDateTime; PromptTokens: Integer;
  Depth: Integer = 0): Boolean;
const
  Days: array[1..7] of string = ('mon', 'tue', 'wed', 'thu', 'fri', 'sat', 'sun');
var
  I, J, Count: Integer;
  Op, Value: string;
  Obj: TJSONObject;
  List: TJSONArray;
  Test: Boolean;
  Stamp: TDateTime;
begin
  // Only conditions relevant to global, non-batch text inference are supported.
  // An unknown condition invalidates the row instead of silently dropping a surcharge.
  Require((Depth < 5) and (Cond.Count > 0));
  Result := True;
  for I := 0 to Cond.Count-1 do
  begin
    Op := Cond.Names[I];
    if (Op = 'any') or (Op = 'all') then
    begin
      List := Cond.Arrays[Op];
      Require(List.Count > 0);
      Count := 0;
      for J := 0 to List.Count-1 do
        if Matches(List.Objects[J], UTC, PromptTokens, Depth+1) then Inc(Count);
      if Op = 'all' then Test := Count = List.Count else Test := Count > 0;
    end
    else
    begin
      Obj := Cond.Objects[Op];
      case Op of
        'not': Test := not Matches(Obj, UTC, PromptTokens, Depth+1);
        'batch': Test := not Operand(Obj, 'equals', jtBoolean).AsBoolean;
        'service_tier': Test := Operand(Obj, 'equals', jtString).AsString = 'standard';
        'region': Test := Operand(Obj, 'equals', jtString).AsString = 'global';
        'context': Test := PromptTokens > Price(Operand(Obj, 'gt', jtNumber));
        'date', 'utc_hours':
          begin
            Require(Obj.Count = 1);
            Require((Obj.Names[0] = 'gte') or (Obj.Names[0] = 'lt'));
            Value := Operand(Obj, Obj.Names[0], jtString).AsString;
            if Op = 'date' then
            begin
              Require((Length(Value) = 10) and TryISO8601ToDate(Value+'T00:00:00Z', Stamp, True));
              Test := UTC >= Stamp;
            end
            else
            begin
              Require((Length(Value) = 5) and TryISO8601ToDate('2000-01-01T'+Value+':00Z', Stamp, True));
              Test := TimeOf(UTC) >= TimeOf(Stamp);
            end;
            if Obj.Names[0] = 'lt' then Test := not Test;
          end;
        'utc_days':
          begin
            List := TJSONArray(Operand(Obj, 'in', jtArray));
            Require(List.Count > 0);
            Test := False;
            for J := 0 to List.Count-1 do
            begin
              Value := List.Strings[J];
              Require(IndexStr(Value, Days) >= 0);
              if Value = Days[DayOfTheWeek(UTC)] then Test := True;
            end;
          end;
        'holiday':
          begin
            // Keep the local DeepSeek estimate without a Chinese holiday calendar.
            Require(Operand(Obj, 'equals', jtString).AsString = 'CN');
            Test := False;
          end;
        else raise EConvertError.Create('Unsupported Models.dev condition');
      end;
    end;
    Result := Result and Test;
  end;
end;

function EffectiveRate(Row: TJSONObject; UTC: TDateTime; PromptTokens: Integer): TJSONObject;
var I: Integer; Options: TJSONArray;
begin
  Result := Row;
  if Row.Find('overrides') = nil then Exit;
  Options := Row.Arrays['overrides'];
  for I := 0 to Options.Count-1 do
    if Matches(Options.Objects[I].Objects['when'], UTC, PromptTokens) then
    begin
      Require(Result = Row);
      Result := Options.Objects[I];
    end;
end;

function ModelsDevTextRates(Model: TJSONObject; UTC: TDateTime; PromptTokens: Integer;
  out Rates: TModelRates): Boolean;
var
  Cost, Text, Source, Target, Cache, Rule: TJSONObject;
  Rules: TJSONArray;
  Field: TJSONData;
  Factor: Double;
  I: Integer;
begin
  Result := False;
  if (Model = nil) or (Model.Find('cost') = nil) then Exit;
  try
    Cost := Model.Objects['cost'];
    if Cost.Find('text') = nil then Exit;
    Text := Cost.Objects['text'];
    Source := EffectiveRate(Text.Objects['input'], UTC, PromptTokens);
    Target := EffectiveRate(Text.Objects['output'], UTC, PromptTokens);
    Rates.Input := Price(Source.Find('price'));
    Rates.Output := Price(Target.Find('price'));
    // The app tracks reasoning as part of the completion token count.
    if Target.Find('reasoning') <> nil then
      Require(Price(Target.Find('reasoning')) = Rates.Output);
    Rates.Cached := -1;
    Rates.WriteRate := -1;
    if Source.Find('cache') <> nil then
    begin
      Cache := Source.Objects['cache'];
      if Cache.Find('read') <> nil then Rates.Cached := Price(Cache.Find('read'));
      Field := Cache.Find('write');
      if Field is TJSONObject then Field := TJSONObject(Field).Find('30m');
      if Field <> nil then Rates.WriteRate := Price(Field);
    end;
    if Cost.Find('multipliers') <> nil then
    begin
      Rules := Cost.Arrays['multipliers'];
      for I := 0 to Rules.Count-1 do
      begin
        Rule := Rules.Objects[I];
        if not Matches(Rule.Objects['when'], UTC, PromptTokens) then Continue;
        Field := Rule.Find('factor');
        if Field is TJSONObject then Field := TJSONObject(Field).Find('text');
        Factor := Price(Field);
        Require(Factor > 0);
        Rates.Input := Rates.Input * Factor;
        Rates.Output := Rates.Output * Factor;
        if Rates.Cached >= 0 then Rates.Cached := Rates.Cached * Factor;
        if Rates.WriteRate >= 0 then Rates.WriteRate := Rates.WriteRate * Factor;
      end;
    end;
    // Leave room for the largest token count representable by TLLMUsage.
    Result := Max(Max(Rates.Input, Rates.Output), Max(Rates.Cached, Rates.WriteRate))
      < MaxDouble / High(Int64);
  except
    // The provider may change the experimental schema independently of the app.
    on E: Exception do Result := False;
  end;
end;

end.
