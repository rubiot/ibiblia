unit ai_association_benchmark_test;

{$mode objfpc}{$H+}
{$codepage utf8}

interface

uses
  SysUtils, fpcunit, testregistry, ai_association_benchmark, llmclient;

type
  TAssociationBenchmarkTests = class(TTestCase)
  private
    FCases: TBenchmarkCases;
    function Score(Index: Integer; const Data: string): TBenchmarkResult;
  protected
    procedure SetUp; override;
  published
    procedure AllReferenceAnswersApplyExactly;
    procedure PromptsContainOnlyTheStandardInstructionsAndInitialPairs;
    procedure StrictFormatIsSeparateFromUsablePairs;
    procedure RejectsMalformedAndOutOfRangePairsIndividually;
    procedure ScoresOccurrencesByPosition;
    procedure RecognizesOnlyReviewedGroupings;
    procedure RejectsReuseOfInitialPositionsWithoutLosingOtherPairs;
    procedure EmptyDataRequiresCorrectAbstention;
    procedure MeasuresNoncontiguousGroupsInEitherOrder;
  end;

implementation

procedure TAssociationBenchmarkTests.SetUp;
begin
  inherited SetUp;
  FCases := StandardBenchmarkCases;
end;

function TAssociationBenchmarkTests.Score(Index: Integer;
  const Data: string): TBenchmarkResult;
begin
  Result := EvaluateBenchmarkResponse(FCases[Index], '{"data":' + Data + '}');
end;

procedure TAssociationBenchmarkTests.AllReferenceAnswersApplyExactly;
var
  I, Expected, Focus, Completions: Integer;
  R: TBenchmarkResult;
begin
  AssertEquals(9, Length(FCases));
  Expected := 0;
  Focus := 0;
  Completions := 0;
  for I := 0 to High(FCases) do
  begin
    R := Score(I, FCases[I].ExpectedData);
    AssertTrue(FCases[I].Title, R.ValidJSON and R.Conformant and R.Preserved and R.Correct);
    AssertEquals(FCases[I].ExpectedData, R.ActualData);
    AssertEquals(R.ActualData, R.ExactData);
    AssertEquals('[]', R.MissingData);
    AssertEquals('[]', R.GroupedData);
    AssertEquals('[]', R.WrongData);
    AssertEquals(0, R.Rejected);
    AssertEquals(R.Expected, R.Exact);
    AssertEquals(R.FocusTotal, R.FocusHits);
    Inc(Expected, R.Expected);
    Inc(Focus, R.FocusTotal);
    if FCases[I].Complete then Inc(Completions);
  end;
  AssertEquals(26, Expected);
  AssertEquals(4, Focus);
  AssertEquals(3, Completions);
end;

procedure TAssociationBenchmarkTests.PromptsContainOnlyTheStandardInstructionsAndInitialPairs;
var
  Messages: TLLMMessageArray;
  I: Integer;
begin
  for I := 0 to High(FCases) do
  begin
    Messages := BenchmarkMessages(FCases[I]);
    AssertEquals(2, Length(Messages));
    AssertTrue(Pos('[1]', Messages[1].Content) > 0);
    AssertEquals(0, Pos('Association Examples', Messages[0].Content));
    AssertEquals(0, Pos('Additional Project-Specific Instructions', Messages[0].Content));
    if FCases[I].Complete then
    begin
      AssertTrue(Pos('Existing associations: ' + FCases[I].InitialData,
        Messages[1].Content) > 0);
      AssertTrue(Pos('Available original IDs:', Messages[1].Content) > 0);
    end
    else
      AssertEquals(0, Pos('Existing associations:', Messages[1].Content));
    if FCases[I].ExpectedData <> '[]' then
      AssertEquals(0, Pos(FCases[I].ExpectedData, Messages[1].Content));
  end;
  Messages := BenchmarkMessages(FCases[1]);
  AssertTrue(Pos('[3]κύριος', Messages[1].Content) > 0);
end;

procedure TAssociationBenchmarkTests.StrictFormatIsSeparateFromUsablePairs;
var
  R: TBenchmarkResult;
begin
  R := EvaluateBenchmarkResponse(FCases[0], 'not JSON');
  AssertFalse(R.ValidJSON or R.Conformant or R.Correct);
  AssertEquals(FCases[0].ExpectedData, R.MissingData);
  R := EvaluateBenchmarkResponse(FCases[0], '[]');
  AssertTrue(R.ValidJSON);
  AssertFalse(R.Conformant);
  R := EvaluateBenchmarkResponse(FCases[0], '{"data":{} }');
  AssertTrue(R.ValidJSON);
  AssertFalse(R.Conformant);
  R := EvaluateBenchmarkResponse(FCases[0], '{"data":[]}' + ' trailing');
  AssertFalse(R.ValidJSON);
  R := EvaluateBenchmarkResponse(FCases[0], '```json' + #10 + '{"data":' +
    FCases[0].ExpectedData + '}' + #10 + '```');
  AssertFalse(R.ValidJSON or R.Conformant or R.Correct);
  AssertEquals(3, R.Exact);
  R := EvaluateBenchmarkResponse(FCases[0], '{"extra":true,"data":' +
    FCases[0].ExpectedData + '}');
  AssertTrue(R.ValidJSON);
  AssertFalse(R.Conformant);
  AssertEquals(3, R.Applied);
end;

procedure TAssociationBenchmarkTests.RejectsMalformedAndOutOfRangePairsIndividually;
var
  R: TBenchmarkResult;
begin
  R := Score(0, '[[[1],[1]],[[2],[1]],[["2"],[2]],[[3],[4]],[[2],[]]]');
  AssertTrue(R.ValidJSON);
  AssertFalse(R.Conformant);
  AssertEquals(5, R.Received);
  AssertEquals(4, R.Rejected);
  AssertEquals(1, R.Applied);
  AssertEquals(1, R.Exact);
  AssertEquals('[[[2],[2]],[[3],[3]]]', R.MissingData);
  R := Score(0, '[[[99],[2]]]');
  AssertFalse(R.Conformant);
  AssertEquals(1, R.Rejected);
  AssertEquals(0, R.Applied);
end;

procedure TAssociationBenchmarkTests.ScoresOccurrencesByPosition;
var
  R: TBenchmarkResult;
begin
  R := Score(7, '[[[3],[2]],[[8],[8]]]');
  AssertTrue(R.Conformant and R.Preserved);
  AssertFalse(R.Correct);
  AssertEquals(2, R.FocusTotal);
  AssertEquals(0, R.FocusHits);
  AssertEquals(0, R.Exact);
  AssertEquals(R.ActualData, R.WrongData);
  R := Score(7, '[[[8],[2]],[[3],[8]]]');
  AssertTrue(R.Correct);
  AssertEquals(2, R.FocusHits);
end;

procedure TAssociationBenchmarkTests.RecognizesOnlyReviewedGroupings;
var
  R: TBenchmarkResult;
begin
  R := Score(0, '[[[1,2],[1,2]],[[3],[3]]]');
  AssertTrue(R.Conformant);
  AssertFalse(R.Correct);
  AssertEquals(1, R.Exact);
  AssertEquals(1, R.Grouped);
  AssertEquals('[[[1,2],[1,2]]]', R.GroupedData);
  AssertEquals('[]', R.WrongData);
  R := Score(0, '[[[1,2,3],[1,2,3]]]');
  AssertEquals(0, R.Exact);
  AssertEquals(0, R.Grouped);
  AssertEquals(R.ActualData, R.WrongData);
end;

procedure TAssociationBenchmarkTests.RejectsReuseOfInitialPositionsWithoutLosingOtherPairs;
var
  R: TBenchmarkResult;
begin
  R := Score(7, '[[[1],[2]],[[8],[2]],[[3],[7]],[[3],[8]]]');
  AssertTrue(R.Preserved);
  AssertFalse(R.Conformant or R.Correct);
  AssertEquals(4, R.Received);
  AssertEquals(2, R.Rejected);
  AssertEquals(2, R.Exact);
  AssertEquals(FCases[7].ExpectedData, R.ActualData);
end;

procedure TAssociationBenchmarkTests.EmptyDataRequiresCorrectAbstention;
var
  R: TBenchmarkResult;
begin
  R := Score(8, '[]');
  AssertTrue(R.Correct and R.Preserved);
  AssertEquals(0, R.Expected);
  AssertEquals(0, R.Applied);
  R := Score(8, '[[[3],[3]]]');
  AssertTrue(R.Conformant and R.Preserved);
  AssertFalse(R.Correct);
  AssertEquals(1, R.Applied);
  AssertEquals(0, R.Exact);
  R := Score(8, '[[[1],[1]]]');
  AssertFalse(R.Correct or R.Conformant);
  AssertEquals(1, R.Rejected);
  R := Score(7, '[]');
  AssertTrue(R.Conformant);
  AssertFalse(R.Correct);
  AssertEquals(2, R.Expected);
  R := Score(0, '[]');
  AssertTrue(R.ValidJSON and R.Conformant);
  AssertFalse(R.Correct);
  AssertEquals(3, R.Expected);
  AssertEquals(0, R.Exact);
  R := EvaluateBenchmarkResponse(FCases[8], '');
  AssertFalse(R.ValidJSON or R.Conformant or R.Correct);
end;

procedure TAssociationBenchmarkTests.MeasuresNoncontiguousGroupsInEitherOrder;
var
  R: TBenchmarkResult;
begin
  R := Score(4, '[[[5,2],[2]]]');
  AssertTrue(R.Conformant);
  AssertEquals(1, R.Exact);
  AssertEquals('[[[2,5],[2]]]', R.ExactData);
end;

initialization
  RegisterTest(TAssociationBenchmarkTests);
end.
