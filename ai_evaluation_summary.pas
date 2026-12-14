unit ai_evaluation_summary;

{$mode objfpc}{$H+}

interface

uses ai_association_ranking, ai_evaluation_runs;

// The caller owns the returned summaries. The original runs remain in file order.
function SummarizeCatalog(const Runs: TCatalogRuns; const Provider: string): TEvaluations;

implementation

uses Classes, SysUtils, DateUtils, Math, ai_model_pricing, ai_providers, llmclient;

type
  PCatalogRun = ^TCatalogRun;

function ByRun(A, B: Pointer): Integer;
begin
  Result := CompareCatalogRun(PCatalogRun(A)^, PCatalogRun(B)^);
end;

function ByMedian(A, B: Pointer): Integer;
begin
  Result := CompareValue(PCatalogRun(A)^.MedianMS, PCatalogRun(B)^.MedianMS);
end;

function MedianSeconds(Passed: TList): Double;
begin
  if Passed.Count = 0 then Exit(0);
  Passed.Sort(@ByMedian);
  Result := (PCatalogRun(Passed[(Passed.Count - 1) div 2])^.MedianMS +
    PCatalogRun(Passed[Passed.Count div 2])^.MedianMS) / 2000;
end;

function CurrentCost(const Run: TCatalogRun; UTC: TDateTime; out USD: Double): Boolean;
var Usage: TLLMUsage;
begin
  if (Run.InputTokens < 0) or (Run.OutputTokens < 0) or
    (Run.CachedTokens < 0) or (Run.CacheWriteTokens < 0) then Exit(False);
  Usage := Default(TLLMUsage);
  Usage.RequestUTC := UTC;
  Usage.PromptKnown := True;
  Usage.CompletionKnown := True;
  Usage.PromptTokens := Run.InputTokens;
  Usage.CompletionTokens := Run.OutputTokens;
  Usage.CachedTokens := Run.CachedTokens;
  Usage.CacheWriteTokens := Run.CacheWriteTokens;
  Result := EstimateModelCost(Run.Provider, Run.Model, Usage, USD);
end;

procedure AddCount(var Sum: Int64; Value: Int64);
begin
  if Value < 0 then Sum := -1
  else if Sum >= 0 then Inc(Sum, Value);
end;

function AverageCount(Sum: Int64; Count: Integer): Int64;
begin
  if (Sum < 0) or (Count = 0) then Exit(-1);
  Result := Round(Sum / Count);
end;

function Qualification(const Run: TCatalogRun; const Stats: TCatalogSummary;
  Conflict: Boolean): TEvaluationState;
begin
  if Conflict or (Stats.Runs = 0) or
    (Run.BenchmarkVersion <> CurrentBenchmarkVersion) or
    (Run.PromptVersion <> CurrentPromptVersion) or
    not SupportsAssociationEffort(Run.Provider, Run.Model, Run.Effort) then
    Exit(esInconclusive);
  if Stats.Rejected = Stats.Runs then Exit(esRejected);
  if Stats.Passed <> Stats.Runs then Exit(esUnstable);
  if Stats.Passed < RequiredCatalogRuns then Exit(esInconclusive);
  Result := esApproved;
end;

function SummarizeGroup(Sorted: TList; First, Limit: Integer; UTC: TDateTime): TModelEvaluation;
var
  Stats: TCatalogSummary;
  Run, Key: PCatalogRun;
  Passed: TList;
  Conflict, DuplicateConflict, Priced: Boolean;
  TotalTokens: Int64;
  CostSum, USD: Double;
  Latest: TDateTime;
  I: Integer;
begin
  Key := PCatalogRun(Sorted[First]);
  Latest := Key^.EvaluatedUTC;
  Stats := Default(TCatalogSummary);
  TotalTokens := 0;
  CostSum := 0;
  Priced := not UsesChatGPTPlan(Key^.Provider);
  Conflict := False;
  Passed := TList.Create;
  try
    I := First;
    while I < Limit do
    begin
      Run := PCatalogRun(Sorted[I]);
      if Run^.EvaluatedUTC > Latest then Latest := Run^.EvaluatedUTC;
      Inc(I);
      // Re-exporting a personal result must never count as an independent run.
      DuplicateConflict := False;
      while (I < Limit) and (ByRun(Run, Sorted[I]) = 0) do
      begin
        if not SameCatalogRun(Run^, PCatalogRun(Sorted[I])^) then DuplicateConflict := True;
        Inc(I);
      end;
      if DuplicateConflict then
      begin
        Conflict := True;
        Continue;
      end;
      Inc(Stats.Runs);
      case Run^.State of
        esRejected: Inc(Stats.Rejected);
        esUnstable: Inc(Stats.Unstable);
        esApproved:
          begin
            Passed.Add(Run);
            Stats.MeanPoints := Stats.MeanPoints + Run^.Points;
            AddCount(Stats.InputTokens, Run^.InputTokens);
            AddCount(Stats.OutputTokens, Run^.OutputTokens);
            AddCount(TotalTokens, Run^.TotalTokens);
            if Priced then
            begin
              Priced := CurrentCost(Run^, UTC, USD);
              if Priced then CostSum := CostSum + USD;
            end;
          end;
      end;
    end;
    Stats.Passed := Passed.Count;
    if Stats.Passed > 0 then Stats.MeanPoints := Stats.MeanPoints / Stats.Passed;
    Stats.MedianSeconds := MedianSeconds(Passed);
    Stats.InputTokens := AverageCount(Stats.InputTokens, Stats.Passed);
    Stats.OutputTokens := AverageCount(Stats.OutputTokens, Stats.Passed);
  finally
    Passed.Free;
  end;
  Result := TModelEvaluation.CreateSummary(Key^.Provider, Key^.Model, Key^.Complete, Stats);
  try
    Result.State := Qualification(Key^, Stats, Conflict);
    Result.Effort := Key^.Effort;
    Result.BenchmarkVersion := Key^.BenchmarkVersion;
    Result.PromptVersion := Key^.PromptVersion;
    Result.EvaluatedUTC := Latest;
    Result.TokensKnown := (Stats.Passed > 0) and (TotalTokens >= 0);
    if Result.TokensKnown then Result.Tokens := AverageCount(TotalTokens, Stats.Passed);
    Result.CostKnown := Priced and (Stats.Passed > 0);
    if Result.CostKnown then Result.CostUSD := CostSum / Stats.Passed;
  except
    Result.Free;
    raise;
  end;
end;

function SummarizeCatalog(const Runs: TCatalogRuns; const Provider: string): TEvaluations;
var
  Sorted: TList;
  UTC: TDateTime;
  I, First, N: Integer;
begin
  Result := nil;
  UTC := LocalTimeToUniversal(Now);
  Sorted := TList.Create;
  try
    for I := 0 to High(Runs) do
      if (Runs[I].Provider = Provider) and ValidCatalogRun(Runs[I]) then
        Sorted.Add(@Runs[I]);
    Sorted.Sort(@ByRun);
    SetLength(Result, Sorted.Count);
    N := 0;
    I := 0;
    try
      while I < Sorted.Count do
      begin
        First := I;
        Inc(I);
        while (I < Sorted.Count) and SameCatalogConfiguration(
          PCatalogRun(Sorted[First])^, PCatalogRun(Sorted[I])^) do Inc(I);
        Result[N] := SummarizeGroup(Sorted, First, I, UTC);
        Inc(N);
      end;
      SetLength(Result, N);
    except
      for I := 0 to N - 1 do Result[I].Free;
      raise;
    end;
  finally
    Sorted.Free;
  end;
end;

end.
