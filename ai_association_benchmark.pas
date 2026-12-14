unit ai_association_benchmark;

{$mode objfpc}{$H+}
{$codepage utf8}

interface

uses
  llmclient;

type
  TBenchmarkCase = record
    Title, SourceText, TargetText: string;
    InitialData, ExpectedData, FocusData: string;
    Complete: Boolean;
    GroupingData: string;
  end;
  TBenchmarkCases = array of TBenchmarkCase;

  TBenchmarkResult = record
    ValidJSON, Conformant, Preserved, Correct: Boolean;
    Received, Rejected, Applied, Expected, Exact, Grouped, FocusHits, FocusTotal: Integer;
    ActualData, ExactData, GroupedData, WrongData, MissingData: string;
  end;

  TBenchmarkEntry = record
    PlanIndex: Integer;
    Sample: TBenchmarkCase;
    Messages: TLLMMessageArray;
    Answer, Error: string;
    Scored, Qualifier, Retry: Boolean;
    Score: TBenchmarkResult;
    Usage: TLLMUsage;
    Milliseconds: QWord;
  end;
  TBenchmarkEntries = array of TBenchmarkEntry;

function StandardBenchmarkCases: TBenchmarkCases;
function BenchmarkMessages(const Sample: TBenchmarkCase): TLLMMessageArray;
function EvaluateBenchmarkResponse(const Sample: TBenchmarkCase;
  const Raw: string): TBenchmarkResult;

implementation

uses
  SysUtils, fpjson, jsonparser, jsonscanner, ai_flows, ai_association_flow,
  ai_association_indices, verse_render_buffer;

resourcestring
  SBenchmarkDirect = 'Direct correspondence';
  SBenchmarkRepetition = 'Repeated words in reverse order';
  SBenchmarkOneToMany = 'One word to many';
  SBenchmarkManyToOne = 'Many words to one';
  SBenchmarkSeparated = 'Nonadjacent words';
  SBenchmarkOmission = 'Untranslated word';
  SBenchmarkReordered = 'Reordered clauses';
  SBenchmarkRemaining = 'Repeated words with existing associations';
  SBenchmarkAbstain = 'No further correspondence';

function StandardBenchmarkCases: TBenchmarkCases;

  function Sample(const Title, SourceText, TargetText, Expected: string;
    const Initial: string = '[]'; const Focus: string = '[]';
    const Groupings: string = '[]'): TBenchmarkCase;
  begin
    Result.Title := Title;
    Result.SourceText := SourceText;
    Result.TargetText := TargetText;
    Result.ExpectedData := Expected;
    Result.InitialData := Initial;
    Result.Complete := Initial <> '[]';
    Result.FocusData := Focus;
    Result.GroupingData := Groupings;
  end;

begin
  // IDs on each side follow verse order. Only explicitly reviewed groupings
  // qualify as alternatives. Joining an entire verse earns no exact matches.
  Result := nil;
  SetLength(Result, 9);
  Result[0] := Sample(SBenchmarkDirect, 'The light shines', 'A luz brilha',
    '[[[1],[1]],[[2],[2]],[[3],[3]]]', '[]', '[]', '[[[1,2],[1,2]]]');
  Result[1] := Sample(SBenchmarkRepetition,
    'Εἶπεν ὁ κύριος τῷ κυρίῳ μου', 'Ao meu Senhor disse o Senhor',
    '[[[1],[4]],[[2],[5]],[[3],[6]],[[4],[1]],[[5],[3]],[[6],[2]]]',
    '[]', '[[[3],[6]],[[5],[3]]]', '[[[2,3],[5,6]],[[5,6],[2,3]]]');
  Result[2] := Sample(SBenchmarkOneToMany, 'He whispered', 'Ele falou baixo',
    '[[[1],[1]],[[2],[2,3]]]');
  Result[3] := Sample(SBenchmarkManyToOne, 'The men went out', 'Os homens saíram',
    '[[[1],[1]],[[2],[2]],[[3,4],[3]]]', '[]', '[]', '[[[1,2],[1,2]]]');
  Result[4] := Sample(SBenchmarkSeparated,
    'She turned the lamp off', 'Ela apagou a lâmpada',
    '[[[1],[1]],[[2,5],[2]],[[3],[3]],[[4],[4]]]',
    '[]', '[]', '[[[3,4],[3,4]]]');
  Result[5] := Sample(SBenchmarkOmission, 'Jesus wept bitterly', 'Jesus chorou',
    '[[[1],[1]],[[2],[2]]]');
  Result[6] := Sample(SBenchmarkReordered,
    'ἡμεῖς ἀγαπῶμεν ὅτι αὐτὸς πρῶτος ἠγάπησεν ἡμᾶς',
    'Porque ele nos amou primeiro nós amamos',
    '[[[1],[6]],[[3],[1]],[[5],[5]],[[6],[4]]]',
    '[[[2],[7]],[[4],[2]],[[7],[3]]]');
  Result[7] := Sample(SBenchmarkRemaining,
    'γινώσκω τὰ ἐμὰ καὶ γινώσκουσί με τὰ ἐμά',
    'As minhas me conhecem e conheço as minhas',
    '[[[3],[8]],[[8],[2]]]',
    '[[[1],[6]],[[2],[7]],[[4],[5]],[[5],[4]],[[6],[3]],[[7],[1]]]',
    '[[[3],[8]],[[8],[2]]]');
  Result[8] := Sample(SBenchmarkAbstain, 'Jesus wept yesterday',
    'Jesus chorou sozinho', '[]', '[[[1],[1]],[[2],[2]]]');
end;

function PrepareSample(const Sample: TBenchmarkCase; Buffer: TVerseRenderBuffer): IAIVerseFlow;
var
  Initial: TAssociationResult;
begin
  Buffer.SetTokenizerVersion(1);
  Buffer.LoadTexts(Sample.SourceText, Sample.TargetText);
  if not Sample.Complete then Exit(TAIAssociationFlow.Create);

  Initial := ParseAssociationJson('{"data":' + Sample.InitialData + '}', True);
  try
    if (Initial.ParseError <> '') or (Initial.ReceivedPairCount = 0) or
       (ApplyIndexedAssociations(Initial.IndexedPairs, Buffer.SourceVerse) <>
        Initial.ReceivedPairCount) then
      raise Exception.CreateFmt('Invalid initial associations for %s', [Sample.Title]);
  finally
    Initial.Free;
  end;
  Result := CreateCompletionAssociationFlow(CreateAIFlowContext(nil));
end;

function BenchmarkMessages(const Sample: TBenchmarkCase): TLLMMessageArray;
var
  Buffer: TVerseRenderBuffer;
  Flow: IAIVerseFlow;
begin
  Buffer := TVerseRenderBuffer.Create;
  try
    Flow := PrepareSample(Sample, Buffer);
    Result := Flow.BuildMessages(Buffer.SourceVerse);
  finally
    Buffer.Free;
  end;
end;

procedure CheckEnvelope(const Raw: string; var Score: TBenchmarkResult);
var
  Parser: TJSONParser;
  Root, Data: TJSONData;
begin
  // Parse the unmodified response separately. The application can recover
  // usable associations even when the model wrapped its JSON in markdown.
  try
    Parser := TJSONParser.Create(Raw, [joStrict]);
    try
      Root := Parser.Parse;
      try
        Score.ValidJSON := Assigned(Root);
        if not (Root is TJSONObject) then Exit;
        Data := TJSONObject(Root).Find('data');
        if not (Data is TJSONArray) then Exit;
        Score.Received := Data.Count;
        Score.Conformant := Root.Count = 1;
      finally
        Root.Free;
      end;
    finally
      Parser.Free;
    end;
  except
    on E: Exception do Score.ValidJSON := False;
  end;
end;

function PairIndex(Pairs: TJSONArray; Pair: TJSONData): Integer;
var
  I: Integer;
begin
  for I := 0 to Pairs.Count - 1 do
    if Pairs.Items[I].AsJSON = Pair.AsJSON then Exit(I);
  Result := -1;
end;

function PairList(const Data: string): TJSONArray;
begin
  if Data = '' then Exit(TJSONArray.Create);
  Result := GetJSON(Data) as TJSONArray;
end;

function Compact(Pairs: TJSONArray): string;
begin
  Result := string(Pairs.AsJSON).Replace(' ', '');
end;

procedure ComparePairs(const Sample: TBenchmarkCase; const Saved: string;
  var Score: TBenchmarkResult);
var
  Actual, Initial, Missing, Focus, Groupings, Exact, Grouped, Wrong: TJSONArray;
  Pair: TJSONData;
  I, Index: Integer;
begin
  Actual := PairList(Saved);
  Initial := PairList(Sample.InitialData);
  Missing := PairList(Sample.ExpectedData);
  Focus := PairList(Sample.FocusData);
  Groupings := PairList(Sample.GroupingData);
  Exact := TJSONArray.Create;
  Grouped := TJSONArray.Create;
  Wrong := TJSONArray.Create;
  try
    Score.Preserved := True;
    for I := 0 to Initial.Count - 1 do
    begin
      Index := PairIndex(Actual, Initial.Items[I]);
      if Index < 0 then Score.Preserved := False
      else Actual.Delete(Index);
    end;
    Score.Expected := Missing.Count;
    Score.FocusTotal := Focus.Count;
    for I := 0 to Actual.Count - 1 do
    begin
      Pair := Actual.Items[I];
      Index := PairIndex(Missing, Pair);
      if Index >= 0 then
      begin
        Exact.Add(Pair.Clone);
        Missing.Delete(Index);
        if PairIndex(Focus, Pair) >= 0 then Inc(Score.FocusHits);
      end
      else if PairIndex(Groupings, Pair) >= 0 then Grouped.Add(Pair.Clone)
      else Wrong.Add(Pair.Clone);
    end;
    Score.Applied := Actual.Count;
    Score.Exact := Exact.Count;
    Score.Grouped := Grouped.Count;
    Score.Rejected := Score.Received - Score.Applied;
    Score.Conformant := Score.Conformant and Score.Preserved and (Score.Rejected = 0);
    Score.Correct := Score.Conformant and (Score.Applied = Score.Exact) and
      (Score.Expected = Score.Exact);
    Score.ActualData := Compact(Actual);
    Score.ExactData := Compact(Exact);
    Score.GroupedData := Compact(Grouped);
    Score.WrongData := Compact(Wrong);
    Score.MissingData := Compact(Missing);
  finally
    Actual.Free;
    Initial.Free;
    Missing.Free;
    Focus.Free;
    Groupings.Free;
    Exact.Free;
    Grouped.Free;
    Wrong.Free;
  end;
end;

function EvaluateBenchmarkResponse(const Sample: TBenchmarkCase;
  const Raw: string): TBenchmarkResult;
var
  Buffer: TVerseRenderBuffer;
  Flow: IAIVerseFlow;
  Parsed: TAssociationResult;
begin
  Result := Default(TBenchmarkResult);
  Buffer := TVerseRenderBuffer.Create;
  try
    Flow := PrepareSample(Sample, Buffer);
    CheckEnvelope(Raw, Result);
    try
      Parsed := Flow.ParseResponse(Raw, Buffer.SourceVerse) as TAssociationResult;
      try
        if Parsed.ReceivedPairCount > Result.Received then
          Result.Received := Parsed.ReceivedPairCount;
        if Parsed.ParseError = '' then
          Flow.ApplyResult(Parsed, Buffer.SourceVerse)
        // An empty array follows the protocol even when the application
        // refuses to apply it to an unassociated, nonempty verse.
        else if Result.Received > 0 then
          Result.Conformant := False;
      finally
        Parsed.Free;
      end;
    except
      // Applying zero usable pairs to an unassociated verse is rejected.
      on E: Exception do Result.Conformant := False;
    end;
    ComparePairs(Sample, IndexedExampleData(Buffer.SourceVerse), Result);
  finally
    Buffer.Free;
  end;
end;

end.
