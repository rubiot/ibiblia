unit ai_benchmark_qualification_test;

{$mode objfpc}{$H+}
{$codepage utf8}

interface

uses
  fpcunit, testregistry, ai_association_benchmark, ai_benchmark_qualification;

type
  TBenchmarkQualificationTests = class(TTestCase)
  private
    function Evaluate(const Sample: TBenchmarkCase; const Data: string): TBenchmarkResult;
    procedure CheckInvalid(const Sample: TBenchmarkCase; const Score: TBenchmarkResult);
  published
    procedure BothModesUseRealPromptsAndPassTheirReferenceAnswers;
    procedure RecoveryOfUsablePairsDoesNotExcuseInvalidOutput;
    procedure CompletingMustRespectInitialAssociationsOnBothSides;
    procedure RepeatedNamesMustFollowTheirClausesInEitherMode;
    procedure EmptyAnswerIsOnlyCorrectWhenNothingMatches;
    procedure PartialAnswersFailQualificationButEarnF1WhenRanked;
  end;

implementation

uses
  llmclient;

function TBenchmarkQualificationTests.Evaluate(const Sample: TBenchmarkCase;
  const Data: string): TBenchmarkResult;
begin
  Result := EvaluateBenchmarkResponse(Sample, '{"data":' + Data + '}');
end;

procedure TBenchmarkQualificationTests.CheckInvalid(const Sample: TBenchmarkCase;
  const Score: TBenchmarkResult);
begin
  AssertTrue(Sample.Title, QualificationFailure(Sample, Score) <> '');
  AssertEquals(Sample.Title, 0.0, BenchmarkCasePoints(Score), 0.0001);
end;

procedure TBenchmarkQualificationTests.BothModesUseRealPromptsAndPassTheirReferenceAnswers;
var
  Complete: Boolean;
  Cases: TBenchmarkCases;
  Sample: TBenchmarkCase;
  Messages: TLLMMessageArray;
  R: TBenchmarkResult;
begin
  for Complete := False to True do
  begin
    Cases := QualificationCases(Complete);
    AssertEquals(4, Length(Cases));
    for Sample in Cases do
    begin
      AssertTrue(Sample.Title, Complete = Sample.Complete);
      AssertTrue(Sample.Title, Complete = (Sample.InitialData <> '[]'));
      Messages := BenchmarkMessages(Sample);
      AssertEquals(2, Length(Messages));
      AssertTrue(Pos('[1]', Messages[1].Content) > 0);
      if Complete then
      begin
        AssertTrue(Pos('Existing associations: ' + Sample.InitialData, Messages[1].Content) > 0);
        AssertTrue(Pos('Available original IDs:', Messages[1].Content) > 0);
      end
      else
        AssertEquals(0, Pos('Existing associations:', Messages[1].Content));
      if Sample.ExpectedData <> '[]' then
        AssertEquals(0, Pos(Sample.ExpectedData, Messages[1].Content));
      R := Evaluate(Sample, Sample.ExpectedData);
      AssertTrue(Sample.Title, R.Correct and R.Preserved);
      AssertEquals(Sample.ExpectedData, R.ActualData);
      AssertEquals(Sample.Title, '', QualificationFailure(Sample, R));
      AssertEquals(100.0, BenchmarkCasePoints(R), 0.0001);
    end;
  end;
end;

procedure TBenchmarkQualificationTests.RecoveryOfUsablePairsDoesNotExcuseInvalidOutput;
var
  Cases: TBenchmarkCases;
  R: TBenchmarkResult;
begin
  Cases := QualificationCases(False);
  R := EvaluateBenchmarkResponse(Cases[0], '{"data":' + Cases[0].ExpectedData +
    ',"extra":true}');
  AssertEquals(3, R.Exact);
  CheckInvalid(Cases[0], R);
  R := Evaluate(Cases[0], '[[[1],[1]],[[2],[2]],[[3],[3]],[[99],[4]]]');
  AssertEquals(3, R.Exact);
  AssertEquals(1, R.Rejected);
  CheckInvalid(Cases[0], R);
  CheckInvalid(Cases[0], Evaluate(Cases[0], '[[["1"],[1]]]'));
  CheckInvalid(Cases[0], EvaluateBenchmarkResponse(Cases[0], 'No JSON'));
end;

procedure TBenchmarkQualificationTests.CompletingMustRespectInitialAssociationsOnBothSides;
var
  Cases: TBenchmarkCases;
  R: TBenchmarkResult;
begin
  Cases := QualificationCases(True);
  R := Evaluate(Cases[0], '[[[2],[1]],[[1],[1]],[[3],[2]],[[3],[3]]]');
  AssertTrue(R.Preserved);
  AssertEquals(2, R.Exact);
  AssertEquals(2, R.Rejected);
  CheckInvalid(Cases[0], R);
  R := Evaluate(Cases[0], Cases[0].ExpectedData);
  R.Preserved := False;
  CheckInvalid(Cases[0], R);
end;

procedure TBenchmarkQualificationTests.RepeatedNamesMustFollowTheirClausesInEitherMode;
var
  Cases: TBenchmarkCases;
  R: TBenchmarkResult;
begin
  Cases := QualificationCases(False);
  R := Evaluate(Cases[3], '[[[1],[1]],[[2],[5]],[[3],[3]],[[4],[4]],[[5],[2]]]');
  AssertTrue(R.Conformant);
  AssertEquals(2, R.FocusTotal);
  AssertEquals(0, R.FocusHits);
  AssertTrue(QualificationFailure(Cases[3], R) <> '');
  Cases := QualificationCases(True);
  R := Evaluate(Cases[2], '[[[1],[1]],[[4],[4]]]');
  AssertTrue(R.Conformant and R.Preserved);
  AssertEquals(2, R.FocusTotal);
  AssertEquals(0, R.FocusHits);
  CheckInvalid(Cases[2], R);
end;

procedure TBenchmarkQualificationTests.EmptyAnswerIsOnlyCorrectWhenNothingMatches;
var
  Cases: TBenchmarkCases;
begin
  Cases := QualificationCases(True);
  CheckInvalid(Cases[0], Evaluate(Cases[0], '[]'));
  CheckInvalid(Cases[3], Evaluate(Cases[3], '[[[3],[3]]]'));
  CheckInvalid(Cases[3], Evaluate(Cases[3], '[[[1],[1]]]'));
  CheckInvalid(Cases[3], EvaluateBenchmarkResponse(Cases[3], ''));
  AssertEquals(100.0, BenchmarkCasePoints(Evaluate(Cases[3], '[]')), 0.0001);
end;

procedure TBenchmarkQualificationTests.PartialAnswersFailQualificationButEarnF1WhenRanked;
var
  Cases: TBenchmarkCases;
  R: TBenchmarkResult;
begin
  Cases := QualificationCases(False);
  R := Evaluate(Cases[0], '[[[1],[1]],[[3],[3]]]');
  AssertTrue(QualificationFailure(Cases[0], R) <> '');
  AssertEquals(80.0, BenchmarkCasePoints(R), 0.0001);
  Cases := StandardBenchmarkCases;
  R := Evaluate(Cases[0], '[[[1,2],[1,2]],[[3],[3]]]');
  AssertEquals(1, R.Grouped);
  AssertEquals(40.0, BenchmarkCasePoints(R), 0.0001);
  R := Evaluate(Cases[7], '[[[8],[2]]]');
  AssertTrue(R.Preserved);
  AssertEquals(200.0 / 3, BenchmarkCasePoints(R), 0.0001);
end;

initialization
  RegisterTest(TBenchmarkQualificationTests);
end.
