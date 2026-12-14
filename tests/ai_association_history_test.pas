unit ai_association_history_test;

{$mode objfpc}{$H+}
{$codepage utf8}

interface

uses
  SysUtils, fpcunit, testregistry, ai_association_ranking;

type
  TAIAssociationHistoryTests = class(TTestCase)
  private
    FDirectory: string;
    FPlan: TEvaluationPlan;
    FItems: TEvaluations;
    procedure FreeItems;
    procedure ReadBack(const Provider: string; Count: Integer; ExpectErrors: Boolean = False);
    procedure Submit(Item: TModelEvaluation; Correct: Boolean);
    procedure Store(const Provider, Model, Effort: string; Complete: Boolean;
      Outcome: TEvaluationState);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure RestoresScoreUsageAndCaseDetails;
    procedure CatalogRetainsUnknownUsageAndExcludesMismatchedCases;
    procedure CatalogKeepsRetryOutcomesWithoutPrivateResponses;
    procedure ReplacesOnlyTheSameProviderModelModeAndEffort;
    procedure InterruptedRunsPreserveLastResult;
    procedure SubscriptionKeepsInterruptionsAndOmitsAPICost;
    procedure CorruptResultDoesNotHideOtherModels;
  end;

implementation

uses
  Classes, ai_association_history, ai_providers, llmclient, ai_evaluation_runs;

const
  ModelID = 'demo/árvore:v2';
  CallCost = 0.00012345;

procedure TAIAssociationHistoryTests.SetUp;
var ID: TGUID; Path: string;
begin
  inherited SetUp;
  AssertEquals(0, CreateGUID(ID));
  Path := ExtractFilePath(ParamStr(0)) + 'test-history-' + GUIDToString(ID);
  AssertTrue(CreateDir(Path));
  FDirectory := Path;
  FPlan := BuildEvaluationPlan;
end;

procedure TAIAssociationHistoryTests.FreeItems;
var Item: TModelEvaluation;
begin
  for Item in FItems do Item.Free;
  FItems := nil;
end;

procedure TAIAssociationHistoryTests.TearDown;
var Search: TSearchRec;
begin
  FreeItems;
  if FDirectory <> '' then
  begin
    if FindFirst(FDirectory + PathDelim + '*.json', faAnyFile, Search) = 0 then
    try
      repeat
        DeleteFile(FDirectory + PathDelim + Search.Name);
      until FindNext(Search) <> 0;
    finally
      FindClose(Search);
    end;
    AssertTrue(RemoveDir(FDirectory));
  end;
  inherited TearDown;
end;

procedure TAIAssociationHistoryTests.ReadBack(const Provider: string;
  Count: Integer; ExpectErrors: Boolean);
var ReadErrors: Boolean;
begin
  FreeItems;
  FItems := LoadEvaluations(FDirectory, Provider, ReadErrors);
  AssertTrue(ReadErrors = ExpectErrors);
  AssertEquals(Count, Length(FItems));
end;

procedure TAIAssociationHistoryTests.Submit(Item: TModelEvaluation; Correct: Boolean);
var Reply: TLLMResponse; Elapsed: QWord;
begin
  Item.NextMessages;
  Reply := Default(TLLMResponse);
  if Correct then
  begin
    Reply.Content := '{"data":' + Item.Entries[Item.Calls].Sample.ExpectedData + '}';
    Reply.Usage.PromptKnown := True;
    Reply.Usage.PromptTokens := 100;
    Reply.Usage.CachedTokens := 20;
    Reply.Usage.CacheWriteTokens := 5;
    Reply.Usage.CompletionKnown := True;
    Reply.Usage.CompletionTokens := 15;
    Reply.Usage.TotalKnown := True;
    Reply.Usage.TotalTokens := 115;
    Reply.Usage.RequestUTC := EncodeDate(2026, 12, 14);
    Reply.Usage.CostKnown := True;
    Reply.Usage.CostUSD := CallCost;
  end
  else Reply.Content := '{"data":[]}';
  Elapsed := 500 + Item.Calls;
  if (Item.Interruptions > 0) and (Item.Calls = 0) then Elapsed := 20000;
  Item.RecordResponse(Reply, '', Elapsed);
end;

procedure TAIAssociationHistoryTests.Store(const Provider, Model, Effort: string;
  Complete: Boolean; Outcome: TEvaluationState);
var Item: TModelEvaluation;
begin
  Item := TModelEvaluation.Create(Provider, Model, Complete, Outcome = esUnstable,
    FPlan[Complete]);
  try
    Item.Effort := Effort;
    if UsesChatGPTPlan(Provider) then
    begin
      Item.Pause('Expired session');
      Item.Resume;
    end;
    if Outcome in [esStopped, esInconclusive] then Submit(Item, True);
    case Outcome of
      esApproved: while Item.State in [esPending, esRunning] do Submit(Item, True);
      esRejected: Submit(Item, False);
      esUnstable:
        begin
          Submit(Item, False);
          Submit(Item, True);
        end;
      esStopped: Item.Interrupt('');
      esInconclusive: Item.Interrupt('Rate limit');
    end;
    AssertEquals(Ord(Outcome), Ord(Item.State));
    if Outcome in [esApproved, esRejected, esUnstable] then
    begin
      AssertTrue(SaveEvaluation(FDirectory, Provider, Item));
      AssertTrue(Item.EvaluatedUTC > 0);
    end
    else AssertFalse(SaveEvaluation(FDirectory, Provider, Item));
  finally
    Item.Free;
  end;
end;

procedure TAIAssociationHistoryTests.CatalogRetainsUnknownUsageAndExcludesMismatchedCases;
var Runs: TCatalogRuns; Skipped: Integer;
begin
  Store('OpenAI', 'gpt-6-luna', 'none', False, esApproved);
  ReadBack('OpenAI', 1);
  Runs := ExportableRuns(FItems, Skipped);
  AssertEquals(1, Length(Runs));
  AssertEquals(Int64(200), Runs[0].CachedTokens);
  AssertEquals(Int64(50), Runs[0].CacheWriteTokens);
  AssertEquals(Int64(1150), Runs[0].TotalTokens);
  FItems[0].Entries[1].Usage.TotalTokens := 1;
  Runs := ExportableRuns(FItems, Skipped);
  AssertEquals(1, Length(Runs));
  AssertEquals(Int64(-1), Runs[0].TotalTokens);
  AssertEquals(Int64(-1), Runs[0].InputTokens);
  AssertEquals(Int64(-1), Runs[0].OutputTokens);
  FItems[0].Entries[1].Sample.SourceText := 'Different sample';
  Runs := ExportableRuns(FItems, Skipped);
  AssertEquals(0, Length(Runs));
  AssertEquals(1, Skipped);
end;

procedure TAIAssociationHistoryTests.CatalogKeepsRetryOutcomesWithoutPrivateResponses;
var Runs: TCatalogRuns; Skipped: Integer;
begin
  Store(ChatGPTProviderId, 'gpt-6-luna', 'default', True, esUnstable);
  ReadBack(ChatGPTProviderId, 1);
  Runs := ExportableRuns(FItems, Skipped);
  AssertEquals(1, Length(Runs));
  AssertEquals(Ord(esUnstable), Ord(Runs[0].State));
  AssertEquals(2, Runs[0].Calls);
  AssertEquals(Int64(-1), Runs[0].TotalTokens);
  AssertTrue(Runs[0].Complete);
  Inc(FItems[0].PromptVersion);
  Runs := ExportableRuns(FItems, Skipped);
  AssertEquals(0, Length(Runs));
  AssertEquals(1, Skipped);
end;

procedure TAIAssociationHistoryTests.RestoresScoreUsageAndCaseDetails;
var I, N: Integer;
begin
  ReadBack('OpenAI', 0);
  Store('OpenAI', ModelID, 'low', True, esApproved);
  ReadBack('OpenAI', 1);
  N := Length(FPlan[True]);
  with FItems[0] do
  begin
    AssertEquals(ModelID, Model);
    AssertTrue(Complete);
    AssertEquals('low', Effort);
    AssertTrue((EvaluatedUTC > 0) and (BenchmarkVersion > 0) and (PromptVersion > 0));
    AssertEquals(Ord(esApproved), Ord(State));
    AssertEquals(100.0, Points, 0.0001);
    AssertEquals(N, Calls);
    AssertEquals(N, Length(Entries));
    AssertTrue(CostKnown and TokensKnown);
    AssertEquals(Int64(N) * 115, Tokens);
    AssertEquals(N * CallCost, CostUSD, 0.000000001);
    AssertEquals(Int64(N) * 500 + N * (N - 1) div 2, Int64(TotalMs));
    for I := 0 to N - 1 do
    begin
      AssertEquals(FPlan[True][I].Sample.SourceText, Entries[I].Sample.SourceText);
      AssertEquals(FPlan[True][I].Sample.InitialData, Entries[I].Sample.InitialData);
      AssertEquals(2, Length(Entries[I].Messages));
      AssertEquals(FPlan[True][I].Messages[1].Content, Entries[I].Messages[1].Content);
      AssertEquals('{"data":' + FPlan[True][I].Sample.ExpectedData + '}', Entries[I].Answer);
      AssertTrue(Entries[I].Scored and Entries[I].Score.Correct and Entries[I].Score.Preserved);
      AssertEquals(Int64(500 + I), Int64(Entries[I].Milliseconds));
      AssertEquals(20, Entries[I].Usage.CachedTokens);
      AssertEquals(5, Entries[I].Usage.CacheWriteTokens);
      AssertEquals(EncodeDate(2026, 12, 14), Entries[I].Usage.RequestUTC, 0.000001);
    end;
  end;
end;

procedure TAIAssociationHistoryTests.ReplacesOnlyTheSameProviderModelModeAndEffort;
var Item: TModelEvaluation; Replaced: Integer;
begin
  Store('OpenAI', 'A', 'low', False, esApproved);
  Store('OpenAI', 'A', 'low', True, esRejected);
  Store('OpenAI', 'A', 'medium', False, esRejected);
  Store('OpenAI', 'B', 'low', False, esRejected);
  Store('DeepSeek', 'A', 'low', False, esRejected);
  Store('OpenAI', 'A', 'low', False, esUnstable);
  ReadBack('OpenAI', 4);
  Replaced := 0;
  for Item in FItems do
    if (Item.Model = 'A') and (Item.Effort = 'low') and not Item.Complete then
    begin
      Inc(Replaced);
      AssertEquals(Ord(esUnstable), Ord(Item.State));
      AssertEquals(2, Item.Calls);
      AssertTrue(Item.Entries[1].Retry and Item.Entries[1].Score.Correct);
      AssertFalse(Item.CostKnown or Item.TokensKnown);
    end
    else AssertEquals(Ord(esRejected), Ord(Item.State));
  AssertEquals(1, Replaced);
  ReadBack('DeepSeek', 1);
  AssertEquals(Ord(esRejected), Ord(FItems[0].State));
  AssertTrue(FItems[0].Reason <> '');
end;

procedure TAIAssociationHistoryTests.InterruptedRunsPreserveLastResult;
begin
  Store('Google', 'A', 'default', False, esApproved);
  Store('Google', 'A', 'default', False, esStopped);
  Store('Google', 'A', 'default', False, esInconclusive);
  ReadBack('Google', 1);
  AssertEquals(Ord(esApproved), Ord(FItems[0].State));
end;

procedure TAIAssociationHistoryTests.SubscriptionKeepsInterruptionsAndOmitsAPICost;
begin
  Store(ChatGPTProviderId, 'gpt-6-luna', 'default', False, esApproved);
  ReadBack(ChatGPTProviderId, 1);
  AssertEquals(1, FItems[0].Interruptions);
  AssertFalse(FItems[0].CostKnown or FItems[0].Entries[0].Usage.CostKnown);
  AssertEquals(0.0, FItems[0].CostUSD, 0.00000001);
  AssertTrue(FItems[0].MedianSeconds < FItems[0].MeanSeconds);
  AssertEquals(FItems[0].MedianSeconds, FItems[0].RankingSeconds, 0.00001);
  ReadBack('OpenAI', 0);
end;

procedure TAIAssociationHistoryTests.CorruptResultDoesNotHideOtherModels;
var Search: TSearchRec; Path: string;
begin
  Store('OpenAI', 'A', 'default', False, esApproved);
  AssertEquals(0, FindFirst(FDirectory + PathDelim + '*.json', faAnyFile, Search));
  try
    Path := FDirectory + PathDelim + Search.Name;
  finally
    FindClose(Search);
  end;
  TFileStream.Create(Path, fmCreate).Free;
  Store('OpenAI', 'B', 'default', False, esRejected);
  ReadBack('OpenAI', 1, True);
  AssertEquals('B', FItems[0].Model);
end;

initialization
  RegisterTest(TAIAssociationHistoryTests);
end.
