unit ai_benchmark_qualification;

{$mode objfpc}{$H+}
{$codepage utf8}

interface

uses
  ai_association_benchmark;

function QualificationCases(Complete: Boolean): TBenchmarkCases;
function QualificationFailure(const Sample: TBenchmarkCase;
  const Score: TBenchmarkResult): string;
function BenchmarkCasePoints(const Score: TBenchmarkResult): Double;

implementation

resourcestring
  SBasicDirect = 'Simple correspondence';
  SBasicExpand = 'One word to a phrase';
  SBasicContract = 'A phrase to one word';
  SBasicRepeated = 'Same name in two clauses';
  SBasicGaps = 'Fill only the gaps';
  SBasicGroups = 'Complete two phrases';
  SBasicNames = 'Complete repeated names';
  SBasicAbstain = 'Leave unrelated words unpaired';
  SInvalidJSON = 'The response was not valid JSON.';
  SInvalidStructure = 'The response did not follow the required format.';
  SInvalidPair = 'A pair was invalid or used an unavailable position.';
  SLostAssociation = 'An existing association was lost.';
  SUnexpectedPair = 'The model added an association where none was expected.';
  SWrongOccurrence = 'The model missed or confused repeated words.';
  SWrongMatch = 'A required association was missing or incorrect.';

function QualificationCases(Complete: Boolean): TBenchmarkCases;

  function Sample(const Title, SourceText, TargetText, Expected: string;
    const Initial: string = '[]'; const Focus: string = '[]'): TBenchmarkCase;
  begin
    Result.Title := Title;
    Result.SourceText := SourceText;
    Result.TargetText := TargetText;
    Result.InitialData := Initial;
    Result.ExpectedData := Expected;
    Result.FocusData := Focus;
    Result.GroupingData := '[]';
    Result.Complete := Complete;
  end;

begin
  Result := nil;
  SetLength(Result, 4);
  if not Complete then
  begin
    Result[0] := Sample(SBasicDirect, 'Peter loves Mary', 'Pedro ama Maria',
      '[[[1],[1]],[[2],[2]],[[3],[3]]]');
    Result[1] := Sample(SBasicExpand, 'Mary smiled', 'Maria deu um sorriso',
      '[[[1],[1]],[[2],[2,3,4]]]');
    Result[2] := Sample(SBasicContract, 'Paul ran away', 'Paulo fugiu',
      '[[[1],[1]],[[2,3],[2]]]');
    Result[3] := Sample(SBasicRepeated, 'Mary sings and Mary dances',
      'Maria dança e Maria canta',
      '[[[1],[4]],[[2],[5]],[[3],[3]],[[4],[1]],[[5],[2]]]',
      '[]', '[[[1],[4]],[[4],[1]]]');
  end
  else
  begin
    Result[0] := Sample(SBasicGaps, 'John helps Peter', 'João ajuda Pedro',
      '[[[1],[1]],[[3],[3]]]', '[[[2],[2]]]');
    Result[1] := Sample(SBasicGroups, 'Mary smiled and Paul ran away',
      'Maria deu um sorriso e Paulo fugiu',
      '[[[2],[2,3,4]],[[5,6],[7]]]', '[[[1],[1]],[[3],[5]],[[4],[6]]]');
    Result[2] := Sample(SBasicNames, 'Peter laughs and Peter cries',
      'Pedro chora e Pedro ri', '[[[1],[4]],[[4],[1]]]',
      '[[[2],[5]],[[3],[3]],[[5],[2]]]', '[[[1],[4]],[[4],[1]]]');
    Result[3] := Sample(SBasicAbstain, 'Mary arrived yesterday',
      'Maria chegou sozinha', '[]', '[[[1],[1]],[[2],[2]]]');
  end;
end;

function QualificationFailure(const Sample: TBenchmarkCase;
  const Score: TBenchmarkResult): string;
begin
  if not Score.ValidJSON then Exit(SInvalidJSON);
  if not Score.Preserved then Exit(SLostAssociation);
  if Score.Rejected <> 0 then Exit(SInvalidPair);
  if not Score.Conformant then Exit(SInvalidStructure);
  if Score.Correct then Exit('');
  if Sample.ExpectedData = '[]' then Exit(SUnexpectedPair);
  if Score.FocusHits < Score.FocusTotal then Exit(SWrongOccurrence);
  Result := SWrongMatch;
end;

function BenchmarkCasePoints(const Score: TBenchmarkResult): Double;
begin
  if not Score.ValidJSON or not Score.Conformant or not Score.Preserved or
     (Score.Rejected <> 0) then Exit(0);
  if (Score.Expected = 0) and (Score.Applied = 0) then Exit(100);
  // F1 over new associations only. Each case contributes equally to the mean.
  Result := 200.0 * Score.Exact / (Score.Expected + Score.Applied);
end;

end.
