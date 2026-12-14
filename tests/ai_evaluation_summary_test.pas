unit ai_evaluation_summary_test;

{$mode objfpc}{$H+}

interface

uses fpcunit, testregistry, ai_association_ranking, ai_evaluation_runs;

type
  TEvaluationSummaryTests = class(TTestCase)
  private
    FItems: TEvaluations;
    procedure FreeItems;
    function Single(const Runs: TCatalogRuns; const Provider: string = 'OpenAI'): TModelEvaluation;
  protected
    procedure TearDown; override;
  published
    procedure AveragesApprovedBatteriesAndUsesMedianLatency;
    procedure SeparatesProvidersModelsEffortsModesAndVersions;
    procedure ReimportsNeverQualifyAsIndependentRuns;
    procedure RejectsInconsistentAndUnstableResults;
    procedure OutdatedOrUnavailableConfigurationsCannotQualify;
    procedure MissingUsageNeverBecomesAFreeResult;
    procedure PlanHasTokensButNeverAnAPIPrice;
  end;

implementation

uses SysUtils, ai_evaluation_summary, ai_providers;

function Sample(Sequence: Integer; State: TEvaluationState = esApproved): TCatalogRun;
begin
  Result := Default(TCatalogRun);
  Result.Provider := 'OpenAI';
  Result.Model := 'gpt-6.1-terra';
  Result.Effort := 'none';
  Result.BenchmarkVersion := CurrentBenchmarkVersion;
  Result.PromptVersion := CurrentPromptVersion;
  Result.EvaluatedUTC := EncodeDate(2026, 1, 1) + EncodeTime(0, 0, 0, Sequence);
  Result.State := State;
  case State of
    esApproved:
      begin
        Result.Calls := 10;
        Result.Points := 90;
      end;
    esRejected: Result.Calls := 1;
    esUnstable: Result.Calls := 2;
  end;
  Result.MedianMS := 1000;
  Result.DurationMS := Result.Calls * 1000;
  Result.InputTokens := 2000;
  Result.OutputTokens := 100;
  Result.TotalTokens := 2100;
  Result.CachedTokens := 1200;
  Result.CacheWriteTokens := 400;
end;

procedure TEvaluationSummaryTests.FreeItems;
var Item: TModelEvaluation;
begin
  for Item in FItems do Item.Free;
  FItems := nil;
end;

procedure TEvaluationSummaryTests.TearDown;
begin
  FreeItems;
  inherited TearDown;
end;

function TEvaluationSummaryTests.Single(const Runs: TCatalogRuns;
  const Provider: string): TModelEvaluation;
begin
  FreeItems;
  FItems := SummarizeCatalog(Runs, Provider);
  AssertEquals(1, Length(FItems));
  Result := FItems[0];
end;

procedure TEvaluationSummaryTests.AveragesApprovedBatteriesAndUsesMedianLatency;
var Runs: TCatalogRuns; Item: TModelEvaluation;
begin
  Runs := [Sample(3), Sample(1), Sample(2)];
  Runs[0].Points := 71;
  Runs[1].Points := 91;
  Runs[2].Points := 93;
  Runs[0].InputTokens := 1800;
  Runs[0].OutputTokens := 50;
  Runs[0].TotalTokens := 1850;
  Runs[1].InputTokens := 2200;
  Runs[1].OutputTokens := 150;
  Runs[1].TotalTokens := 2350;
  Runs[0].MedianMS := 400;
  Runs[0].DurationMS := 4000;
  Runs[1].MedianMS := 50000;
  Runs[1].DurationMS := 500000;
  Item := Single(Runs);
  AssertEquals(Ord(esApproved), Ord(Item.State));
  AssertEquals(3, Item.Summary.Passed);
  AssertEquals(3, Item.Summary.Runs);
  AssertEquals(85.0, Item.Points, 1e-8);
  AssertEquals(1.0, Item.RankingSeconds, 1e-8);
  AssertTrue(Item.TokensKnown and Item.CostKnown);
  AssertEquals(Int64(2000), Item.Summary.InputTokens);
  AssertEquals(Int64(100), Item.Summary.OutputTokens);
  AssertEquals(Int64(2100), Item.Tokens);
  AssertEquals(0.00146, Item.CostUSD, 1e-12);
  AssertTrue(Item.EvaluatedUTC = Runs[0].EvaluatedUTC);
  AssertTrue(Runs[0].EvaluatedUTC > Runs[1].EvaluatedUTC);
  AssertEquals(0, Length(Item.Entries));
  AssertEquals(0, Item.Calls);
  SetLength(Runs, 4);
  Runs[3] := Sample(4);
  Runs[3].MedianMS := 3000;
  Runs[3].DurationMS := 30000;
  AssertEquals(2.0, Single(Runs).RankingSeconds, 1e-8);
end;

procedure TEvaluationSummaryTests.SeparatesProvidersModelsEffortsModesAndVersions;
var Runs: TCatalogRuns; I: Integer; Item: TModelEvaluation;
begin
  SetLength(Runs, 7);
  for I := 0 to High(Runs) do Runs[I] := Sample(I + 1);
  Runs[1].Model := 'gpt-6-luna';
  Runs[2].Provider := ChatGPTProviderId;
  Runs[3].Complete := True;
  Runs[3].Calls := 7;
  Runs[3].DurationMS := 7000;
  Runs[4].Effort := 'low';
  Inc(Runs[5].BenchmarkVersion);
  Inc(Runs[6].PromptVersion);
  FItems := SummarizeCatalog(Runs, 'OpenAI');
  AssertEquals(6, Length(FItems));
  for Item in FItems do
  begin
    AssertEquals('OpenAI', Item.Provider);
    AssertEquals(Ord(esInconclusive), Ord(Item.State));
    AssertEquals(1, Item.Summary.Runs);
  end;
  FreeItems;
  FItems := SummarizeCatalog(Runs, 'openai');
  AssertEquals(0, Length(FItems));
end;

procedure TEvaluationSummaryTests.ReimportsNeverQualifyAsIndependentRuns;
var Runs: TCatalogRuns; Item: TModelEvaluation;
begin
  Runs := [Sample(2), Sample(1), Sample(2), Sample(1)];
  Item := Single(Runs);
  AssertEquals(2, Item.Summary.Runs);
  AssertEquals(Ord(esInconclusive), Ord(Item.State));
  Runs := [Sample(3), Sample(2), Sample(1), Sample(4), Sample(1, esRejected)];
  Item := Single(Runs);
  AssertEquals(3, Item.Summary.Runs);
  AssertEquals(Ord(esInconclusive), Ord(Item.State));
end;

procedure TEvaluationSummaryTests.RejectsInconsistentAndUnstableResults;
var Runs: TCatalogRuns; Item: TModelEvaluation;
begin
  Runs := [Sample(1), Sample(2), Sample(3), Sample(4, esRejected)];
  Item := Single(Runs);
  AssertEquals(Ord(esUnstable), Ord(Item.State));
  AssertEquals(1, Item.Summary.Rejected);
  AssertEquals(3, Item.Summary.Passed);
  AssertEquals(90.0, Item.Summary.MeanPoints, 1e-8);
  AssertEquals(0.0, Item.Points, 1e-8);
  Runs[3] := Sample(4, esUnstable);
  Item := Single(Runs);
  AssertEquals(1, Item.Summary.Unstable);
  AssertEquals(Ord(esUnstable), Ord(Item.State));
  Runs := [Sample(1, esRejected), Sample(2, esRejected)];
  Item := Single(Runs);
  AssertEquals(Ord(esRejected), Ord(Item.State));
  AssertFalse(Item.TokensKnown or Item.CostKnown);
  AssertEquals(Int64(-1), Item.Summary.InputTokens);
end;

procedure TEvaluationSummaryTests.OutdatedOrUnavailableConfigurationsCannotQualify;
var Runs: TCatalogRuns; I: Integer;
begin
  Runs := [Sample(1), Sample(2), Sample(3)];
  for I := 0 to High(Runs) do Inc(Runs[I].PromptVersion);
  AssertEquals(Ord(esInconclusive), Ord(Single(Runs).State));
  for I := 0 to High(Runs) do
  begin
    Runs[I].PromptVersion := CurrentPromptVersion;
    Inc(Runs[I].BenchmarkVersion);
  end;
  AssertEquals(Ord(esInconclusive), Ord(Single(Runs).State));
  for I := 0 to High(Runs) do
  begin
    Runs[I].BenchmarkVersion := CurrentBenchmarkVersion;
    Runs[I].Model := 'gpt-6-astra';
  end;
  AssertEquals(Ord(esInconclusive), Ord(Single(Runs).State));
end;

procedure TEvaluationSummaryTests.MissingUsageNeverBecomesAFreeResult;
var Runs: TCatalogRuns; Item: TModelEvaluation;
begin
  Runs := [Sample(1), Sample(2), Sample(3)];
  Runs[0].InputTokens := -1;
  Runs[0].OutputTokens := -1;
  Runs[0].CachedTokens := 0;
  Runs[0].CacheWriteTokens := 0;
  Item := Single(Runs);
  AssertEquals(Ord(esApproved), Ord(Item.State));
  AssertTrue(Item.TokensKnown);
  AssertEquals(Int64(2100), Item.Tokens);
  AssertEquals(Int64(-1), Item.Summary.OutputTokens);
  AssertFalse(Item.CostKnown);
  Runs[0].TotalTokens := -1;
  Item := Single(Runs);
  AssertFalse(Item.TokensKnown or Item.CostKnown);
end;

procedure TEvaluationSummaryTests.PlanHasTokensButNeverAnAPIPrice;
var Runs: TCatalogRuns; I: Integer; Item: TModelEvaluation;
begin
  Runs := [Sample(1), Sample(2), Sample(3)];
  for I := 0 to High(Runs) do Runs[I].Provider := ChatGPTProviderId;
  Item := Single(Runs, ChatGPTProviderId);
  AssertEquals(Ord(esApproved), Ord(Item.State));
  AssertTrue(Item.TokensKnown);
  AssertFalse(Item.CostKnown);
  AssertEquals(1.0, Item.RankingSeconds, 1e-8);
end;

initialization
  RegisterTest(TEvaluationSummaryTests);
end.
