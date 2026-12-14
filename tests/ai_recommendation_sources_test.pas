unit ai_recommendation_sources_test;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, ai_association_ranking,
  ai_evaluation_runs, ai_recommendation_profiles, ai_recommendation_sources;

type
  TFixtureOptions = set of (foComplete, foOldVersion, foMissingUsage, foProvisional);

  TRecommendationSourceTests = class(TTestCase)
  private
    FFolder, FBundled, FImported: string;
    FPlan: TEvaluationPlan;
    FRuns: TCatalogRuns;
    FData: TRecommendationData;
    procedure OpenSources(const Provider: string = 'OpenAI');
    procedure Personal(const Model: string; State: TEvaluationState = esApproved;
      Day: Integer = 10; const Effort: string = 'default'; Options: TFixtureOptions = [];
      const Provider: string = 'OpenAI');
    procedure Catalog(const Model: string; State: TEvaluationState = esApproved;
      Day: Integer = 10; const Effort: string = 'default'; Options: TFixtureOptions = []);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure PersonalWinsTiesAndNewFailuresVetoOlderApprovals;
    procedure CatalogCanSupersedePersonalUnlessProvisional;
    procedure ExcludesOutdatedAndUnsupportedResultsByMode;
    procedure AccountUsesExactIDsAndDistinguishesEmptyFromPreview;
    procedure ImportedRequiresExplicitSelectionAndSourcesAreCached;
    procedure BadFilesDoNotHideOtherResults;
    procedure RepricesEveryCallAndKeepsPersonalHistoryIntact;
    procedure CustomProvidersAndSubscriptionsStaySeparate;
  end;

implementation

uses
  ai_association_history, ai_evaluation_catalog, ai_model_pricing,
  ai_providers, llmclient;

const
  Terra = 'gpt-6.1-terra';
  Luna = 'gpt-6-luna';

procedure TRecommendationSourceTests.SetUp;
var ID: TGUID;
begin
  inherited SetUp;
  AssertEquals(0, CreateGUID(ID));
  FFolder := ExtractFilePath(ParamStr(0)) + 'rec-' + GUIDToString(ID);
  AssertTrue(CreateDir(FFolder));
  FBundled := FFolder + PathDelim + 'bundled.json';
  FImported := FFolder + PathDelim + 'imported.json';
  FPlan := BuildEvaluationPlan(False);
end;

procedure TRecommendationSourceTests.TearDown;
var Search: TSearchRec;
begin
  FreeAndNil(FData);
  if FFolder <> '' then
  begin
    if FindFirst(FFolder + PathDelim + '*.json', faAnyFile, Search) = 0 then
    try
      repeat
        DeleteFile(FFolder + PathDelim + Search.Name);
      until FindNext(Search) <> 0;
    finally
      FindClose(Search);
    end;
    AssertTrue(RemoveDir(FFolder));
  end;
  inherited TearDown;
end;

procedure TRecommendationSourceTests.OpenSources(const Provider: string);
begin
  FreeAndNil(FData);
  FData := TRecommendationData.Create(Provider, FFolder, FBundled, FImported);
end;

procedure TRecommendationSourceTests.Personal(const Model: string; State: TEvaluationState;
  Day: Integer; const Effort: string; Options: TFixtureOptions; const Provider: string);
var Item: TModelEvaluation; Reply: TLLMResponse; Elapsed: QWord; Complete: Boolean;
begin
  Complete := foComplete in Options;
  Item := TModelEvaluation.Create(Provider, Model, Complete, State = esUnstable, FPlan[Complete]);
  try
    Item.Effort := Effort;
    Item.EvaluatedUTC := EncodeDate(2026, 1, Day);
    if foOldVersion in Options then Inc(Item.PromptVersion);
    while Item.State in [esPending, esRunning] do
    begin
      Item.NextMessages;
      Reply := Default(TLLMResponse);
      if (State <> esApproved) and (Item.Calls = 0) then Reply.Content := '{"data":[]}'
      else Reply.Content := '{"data":' + Item.Entries[Item.Calls].Sample.ExpectedData + '}';
      Reply.Usage.CostKnown := True;
      Reply.Usage.CostUSD := 0.25;
      Reply.Usage.RequestUTC := Item.EvaluatedUTC;
      if not ((foMissingUsage in Options) and (Item.Calls = 1)) then
      begin
        Reply.Usage.PromptTokens := 100;
        Reply.Usage.CompletionTokens := 20;
      end;
      if Item.Calls = 0 then Elapsed := 20000 else Elapsed := 500;
      Item.RecordResponse(Reply, '', Elapsed);
    end;
    AssertEquals(Ord(State), Ord(Item.State));
    AssertTrue(SaveEvaluation(FFolder, Provider, Item));
  finally
    Item.Free;
  end;
end;

procedure TRecommendationSourceTests.Catalog(const Model: string; State: TEvaluationState;
  Day: Integer; const Effort: string; Options: TFixtureOptions);
var SampleRun: TCatalogRun; I, Count: Integer;
begin
  SampleRun := Default(TCatalogRun);
  SampleRun.Provider := 'OpenAI';
  SampleRun.Model := Model;
  SampleRun.Effort := Effort;
  SampleRun.Complete := foComplete in Options;
  SampleRun.BenchmarkVersion := CurrentBenchmarkVersion;
  SampleRun.PromptVersion := CurrentPromptVersion;
  if foOldVersion in Options then Inc(SampleRun.BenchmarkVersion);
  SampleRun.State := State;
  Count := 1;
  case State of
    esApproved:
      begin
        SampleRun.Points := 90;
        SampleRun.Calls := Length(FPlan[SampleRun.Complete]);
        if not (foProvisional in Options) then Count := RequiredCatalogRuns;
      end;
    esRejected: SampleRun.Calls := 1;
    esUnstable: SampleRun.Calls := 2;
  end;
  SampleRun.MedianMS := 1500;
  SampleRun.DurationMS := SampleRun.Calls * 1500;
  SampleRun.InputTokens := 1000;
  SampleRun.OutputTokens := 200;
  SampleRun.TotalTokens := 1200;
  for I := 1 to Count do
  begin
    SampleRun.EvaluatedUTC := EncodeDate(2026, 1, Day) - (Count - I);
    Insert(SampleRun, FRuns, Length(FRuns));
  end;
end;

procedure TRecommendationSourceTests.PersonalWinsTiesAndNewFailuresVetoOlderApprovals;
var Choices: TRecommendationCandidates;
begin
  Catalog(Terra, esApproved, 10, 'none');
  Catalog(Terra, esApproved, 10, 'low');
  Catalog(Luna);
  AssertTrue(SaveCatalog(FBundled, FRuns));
  Personal(Terra, esApproved, 10, 'none');
  Personal(Terra, esUnstable, 11, 'low');
  Personal(Luna, esRejected);
  OpenSources;
  Choices := FData.Candidates(rsCombined, False, nil);
  AssertEquals(1, Length(Choices));
  AssertEquals(Terra, Choices[0].Model);
  AssertEquals('none', Choices[0].Effort);
  AssertEquals(Ord(roPersonal), Ord(Choices[0].Origin));
  AssertEquals(1, Choices[0].Runs);
  AssertEquals(3, Length(FData.Candidates(rsBundled, False, nil)));
  AssertEquals(1, Length(FData.Candidates(rsPersonal, False, nil)));
  AssertFalse(FData.ReadError(rsCombined));
end;

procedure TRecommendationSourceTests.CatalogCanSupersedePersonalUnlessProvisional;
var Choices: TRecommendationCandidates;
begin
  Personal(Terra);
  Personal(Luna);
  Personal(Terra, esRejected, 10, 'none');
  Personal(Luna, esApproved, 10, 'default', [foComplete]);
  Catalog(Terra, esRejected, 12);
  Catalog(Luna, esUnstable, 12);
  Catalog(Terra, esApproved, 12, 'none');
  Catalog(Luna, esApproved, 12, 'default', [foComplete, foProvisional]);
  AssertTrue(SaveCatalog(FBundled, FRuns));
  OpenSources;
  Choices := FData.Candidates(rsCombined, False, nil);
  AssertEquals(1, Length(Choices));
  AssertEquals(Terra, Choices[0].Model);
  AssertEquals('none', Choices[0].Effort);
  AssertEquals(Ord(roBundled), Ord(Choices[0].Origin));
  AssertEquals(RequiredCatalogRuns, Choices[0].Runs);
  AssertEquals(90.0, Choices[0].Points, 1E-8);
  AssertEquals(1.5, Choices[0].Seconds, 1E-8);
  Choices := FData.Candidates(rsCombined, True, nil);
  AssertEquals(1, Length(Choices));
  AssertEquals(Ord(roPersonal), Ord(Choices[0].Origin));
  AssertEquals(0, Length(FData.Candidates(rsBundled, True, nil)));
end;

procedure TRecommendationSourceTests.ExcludesOutdatedAndUnsupportedResultsByMode;
begin
  Personal(Terra, esApproved, 10, 'none', [foOldVersion]);
  Personal(Luna, esApproved, 10, 'disabled');
  Catalog(Luna, esApproved, 10, 'default', [foOldVersion]);
  Catalog(Terra, esApproved, 10, 'disabled');
  AssertTrue(SaveCatalog(FBundled, FRuns));
  OpenSources;
  AssertTrue(FData.HasResults(rsPersonal, False));
  AssertTrue(FData.HasResults(rsBundled, False));
  AssertFalse(FData.HasResults(rsCombined, True));
  AssertEquals(0, Length(FData.Candidates(rsCombined, False, nil)));
  AssertFalse(FData.ReadError(rsCombined));
end;

procedure TRecommendationSourceTests.AccountUsesExactIDsAndDistinguishesEmptyFromPreview;
var Available: TStringList; Choices: TRecommendationCandidates;
begin
  Personal(Terra);
  Personal(Luna);
  OpenSources;
  Available := TStringList.Create;
  try
    AssertEquals(2, Length(FData.Candidates(rsPersonal, False, nil)));
    AssertEquals(0, Length(FData.Candidates(rsCombined, False, Available)));
    Available.Add(UpperCase(Terra));
    Available.Add(Luna + '-alias');
    AssertEquals(0, Length(FData.Candidates(rsCombined, False, Available)));
    Available.Add(Luna);
    Available.Add(Luna);
    Choices := FData.Candidates(rsCombined, False, Available);
    AssertEquals(1, Length(Choices));
    AssertEquals(Luna, Choices[0].Model);
    AssertEquals(4, Available.Count);
    AssertEquals(UpperCase(Terra), Available[0]);
  finally
    Available.Free;
  end;
end;

procedure TRecommendationSourceTests.ImportedRequiresExplicitSelectionAndSourcesAreCached;
var Choices: TRecommendationCandidates;
begin
  Personal(Terra);
  OpenSources;
  AssertFalse(FData.HasResults(rsCombined, True));
  Personal(Terra, esRejected, 12);
  Personal(Luna, esApproved, 12, 'default', [foComplete]);
  Catalog(Luna);
  AssertTrue(SaveCatalog(FImported, FRuns));
  Choices := FData.Candidates(rsImported, False, nil);
  AssertEquals(1, Length(Choices));
  AssertEquals(Ord(roImported), Ord(Choices[0].Origin));
  AssertEquals(Luna, Choices[0].Model);
  Choices := FData.Candidates(rsCombined, False, nil);
  AssertEquals(1, Length(Choices));
  AssertEquals(Terra, Choices[0].Model);
  AssertFalse(FData.HasResults(rsPersonal, True));
  OpenSources;
  AssertTrue(FData.HasResults(rsCombined, True));
  AssertTrue(FData.HasResults(rsPersonal, False));
  AssertEquals(0, Length(FData.Candidates(rsCombined, False, nil)));
end;

procedure TRecommendationSourceTests.BadFilesDoNotHideOtherResults;
begin
  Personal(Terra);
  TFileStream.Create(FBundled, fmCreate).Free;
  OpenSources;
  AssertTrue(FData.ReadError(rsBundled));
  AssertTrue(FData.ReadError(rsCombined));
  AssertFalse(FData.ReadError(rsPersonal));
  AssertFalse(FData.ReadError(rsImported));
  AssertEquals(1, Length(FData.Candidates(rsCombined, False, nil)));
end;

procedure TRecommendationSourceTests.RepricesEveryCallAndKeepsPersonalHistoryIntact;
var
  Choices: TRecommendationCandidates;
  Original: TEvaluations;
  Item: TModelEvaluation;
  Usage: TLLMUsage;
  Amount: Double;
  ReadErrors: Boolean;
begin
  Personal(Terra);
  Personal(Terra, esApproved, 10, 'default', [foComplete, foMissingUsage]);
  OpenSources;
  Choices := FData.Candidates(rsPersonal, False, nil);
  AssertEquals(1, Length(Choices));
  AssertEquals(0.5, Choices[0].Seconds, 1E-8);
  AssertTrue(Choices[0].CostKnown);
  Usage := Default(TLLMUsage);
  Usage.PromptTokens := 100;
  Usage.CompletionTokens := 20;
  AssertTrue(EstimateModelCost('OpenAI', Terra, Usage, Amount));
  AssertEquals(Amount * Length(FPlan[False]), Choices[0].CostUSD, 1E-10);
  Choices := FData.Candidates(rsPersonal, True, nil);
  AssertEquals(1, Length(Choices));
  AssertFalse(Choices[0].CostKnown);
  AssertEquals(0.0, Choices[0].CostUSD, 1E-10);
  Original := LoadEvaluations(FFolder, 'OpenAI', ReadErrors);
  try
    AssertFalse(ReadErrors);
    AssertEquals(2, Length(Original));
    for Item in Original do
    begin
      AssertTrue(Item.CostKnown);
      AssertEquals(Item.Calls * 0.25, Item.CostUSD, 1E-10);
      AssertTrue(Item.Entries[0].Usage.CostKnown);
      AssertEquals(0.25, Item.Entries[0].Usage.CostUSD, 1E-10);
    end;
  finally
    for Item in Original do Item.Free;
  end;
end;

procedure TRecommendationSourceTests.CustomProvidersAndSubscriptionsStaySeparate;
const Custom = 'custom-demo';
var Choices: TRecommendationCandidates;
begin
  Personal(Terra, esApproved, 10, 'default', [], Custom);
  Personal(Terra, esApproved, 10, 'default', [], ChatGPTProviderId);
  Catalog(Luna);
  AssertTrue(SaveCatalog(FBundled, FRuns));
  OpenSources(Custom);
  Choices := FData.Candidates(rsCombined, False, nil);
  AssertEquals(1, Length(Choices));
  AssertEquals(Terra, Choices[0].Model);
  AssertFalse(Choices[0].CostKnown);
  OpenSources(ChatGPTProviderId);
  Choices := FData.Candidates(rsCombined, False, nil);
  AssertEquals(1, Length(Choices));
  AssertEquals(Terra, Choices[0].Model);
  AssertFalse(Choices[0].CostKnown);
  OpenSources;
  AssertFalse(FData.HasResults(rsPersonal, False));
  AssertEquals(1, Length(FData.Candidates(rsCombined, False, nil)));
end;

initialization
  RegisterTest(TRecommendationSourceTests);

end.
