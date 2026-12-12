unit ai_response_validation_test;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, Verse, Syntagm, ai_flows,
  ai_association_flow, ai_translation_flow, ai_batch_work_item,
  ai_processing_batch, PatchFile;

type
  TAIResponseValidationTests = class(TTestCase)
  private
    FSource, FDestination: TVerse;
    FThrowOnNextChange: Boolean;
    procedure RaiseOnceAfterMutation;
    procedure AddOriginalAssociation;
    procedure AssertNoAcceptedFields(Parsed: TAIFlowResult);
    procedure AssertApplicationRejected(const Flow: IAIVerseFlow;
      Parsed: TAIFlowResult; AVerse: TVerse);
    procedure AssertNoPatch(Parsed: TAIFlowResult; const OriginalPairs: string);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure AssociationParserRejectsInvalidEnvelopes;
    procedure AssociationParserKeepsValidPairsAmongMalformedEntries;
    procedure AssociationEmptyDataRequiresEmptyVersePair;
    procedure AssociationRejectedTemporaryResultCannotEraseExistingPairs;
    procedure AssociationFailureAfterMutationRestoresPairs;
    procedure AssociationMixedMatchesPublishesOnlyUsefulPairs;
    procedure TextAssociationRejectsNumericGroups;
    procedure AssociationEmptyVersePairIsNeutral;
    procedure IndexedAssociationDistinguishesRepeatedOccurrences;
    procedure IndexedAssociationAppliesDisjointGroupsWithConnectedPunctuation;
    procedure IndexedAssociationRejectsMalformedGroupsWithoutTextFallback;
    procedure IndexedAssociationSkipsWholeConflictingGroups;
    procedure CompletionProtectsRepeatedOccurrencesAndKeepsSettings;
    procedure CompletionWithoutAdditionsProducesNoPatch;
    procedure CompletionUsesRegularProtocolForUnassociatedVerses;
    procedure CompletionProtectsAssociatedPunctuation;
    procedure TranslationPlainRejectsDestructiveEmptyResponses;
    procedure TranslationApplyRejectsEmptyResultWithoutParseContext;
    procedure TranslationPlainEmptyVersePairIsNeutral;
    procedure TranslationCombinedRejectsEmptyWithExistingDestination;
    procedure TranslationCombinedFailureRestoresExistingTextAndPairs;
    procedure EmptyResponsePreservesDestinationNotesAndMetadata;
  end;

implementation

uses ai_flow_config, ai_credential_flow_test, llmclient;

procedure FreeVersePair(var Source, Destination: TVerse);
begin
  if Assigned(Source) then Source.PairedVerse := nil;
  if Assigned(Destination) then Destination.PairedVerse := nil;
  FreeAndNil(Destination);
  FreeAndNil(Source);
end;

procedure TAIResponseValidationTests.SetUp;
begin
  inherited SetUp;
  FSource := TVerse.Create;
  FDestination := TVerse.Create;
  FSource.Text := 'source next';
  FDestination.Text := 'target other';
  FSource.ReferenceID := '1,1,1';
  FSource.Reference := 'Genesis 1:1';
  FSource.PairedVerse := FDestination;
  FDestination.PairedVerse := FSource;
  FThrowOnNextChange := False;
end;

procedure TAIResponseValidationTests.TearDown;
begin
  FSource.OnVerseChanged := nil;
  FreeVersePair(FSource, FDestination);
  inherited TearDown;
end;

procedure TAIResponseValidationTests.RaiseOnceAfterMutation;
begin
  if not FThrowOnNextChange then Exit;
  FThrowOnNextChange := False;
  raise Exception.Create('Injected failure after association mutation');
end;

procedure TAIResponseValidationTests.AddOriginalAssociation;
var
  Words: TStringList;
begin
  Words := TStringList.Create;
  try
    Words.Add('source');
    FSource.FindAndSelectSyntagms(Words);
    Words[0] := 'target';
    FDestination.FindAndSelectSyntagms(Words);
    FSource.AssociateSyntagms;
    FSource.ClearSelection;
    FDestination.ClearSelection;
    AssertTrue('Fixture must contain an existing association', FSource.Pairs <> '');
  finally
    Words.Free;
  end;
end;

procedure TAIResponseValidationTests.AssertNoAcceptedFields(Parsed: TAIFlowResult);
begin
  AssertFalse('Source text must not be published', Parsed.AcceptedSourceTextSet);
  AssertFalse('Destination text must not be published', Parsed.AcceptedDestinationTextSet);
  AssertFalse('Associations must not be published', Parsed.AcceptedPairsSet);
  AssertFalse('Comments must not be published', Parsed.AcceptedCommentsSet);
  AssertFalse('Status must not be published', Parsed.AcceptedStatusSet);
end;

procedure TAIResponseValidationTests.AssertApplicationRejected(
  const Flow: IAIVerseFlow; Parsed: TAIFlowResult; AVerse: TVerse);
var
  Failed: Boolean;
begin
  Failed := False;
  try
    Flow.ApplyResult(Parsed, AVerse);
  except
    on E: Exception do Failed := True;
  end;
  AssertTrue('Invalid proposal must fail before publishing accepted fields', Failed);
  AssertNoAcceptedFields(Parsed);
end;

procedure TAIResponseValidationTests.AssertNoPatch(Parsed: TAIFlowResult;
  const OriginalPairs: string);
var
  Original, Proposal: TAIProcessingBatch;
  Patch: TPatchFile;
  AppliedCount: Integer;
begin
  Original := TAIProcessingBatch.Create;
  Proposal := TAIProcessingBatch.Create;
  Patch := nil;
  try
    Original.Add('1,1,1', FSource.Text, FDestination.Text, OriginalPairs, '', 0);
    Proposal.Add('1,1,1', FSource.Text, FDestination.Text, OriginalPairs, '', 0);
    Proposal.ApplyAcceptedResult(0, Parsed);
    Proposal.AcceptVerseProposal(Original, 0);
    Patch := Proposal.CreatePatch(Original, nil, AppliedCount);
    AssertEquals('Rejected or neutral response cannot produce a patch', 0, AppliedCount);
    AssertEquals(0, Patch.Reference.Count);
    AssertEquals(OriginalPairs, Proposal.Pairs[0]);
  finally
    Patch.Free;
    Proposal.Free;
    Original.Free;
  end;
end;

procedure TAIResponseValidationTests.AssociationParserRejectsInvalidEnvelopes;
const
  Invalid: array[0..6] of string = (
    '', '{}', '[]', 'null', '{"data":null}', '{"data":{}}',
    '{"data":[],"comments":42}');
var
  I: Integer;
  Parsed: TAssociationResult;
begin
  for I := Low(Invalid) to High(Invalid) do
  begin
    Parsed := ParseAssociationJson(Invalid[I]);
    try
      AssertTrue('Envelope must be rejected: ' + Invalid[I], Parsed.ParseError <> '');
      AssertNoAcceptedFields(Parsed);
    finally
      Parsed.Free;
    end;
  end;
end;

procedure TAIResponseValidationTests.AssociationParserKeepsValidPairsAmongMalformedEntries;
var
  Parsed: TAssociationResult;
begin
  Parsed := ParseAssociationJson('```json' + LineEnding +
    '{"data":[null,{},[],["source"],["source",42],["","target"],' +
    '["next"," "],["source","target"],["next","other"]],"comments":"review"}' +
    LineEnding + '```');
  try
    AssertEquals('', Parsed.ParseError);
    AssertEquals(2, Length(Parsed.Pairs));
    AssertEquals('source', Parsed.Pairs[0].OriginalPhrase);
    AssertEquals('target', Parsed.Pairs[0].TranslatedPhrase);
    AssertEquals('next', Parsed.Pairs[1].OriginalPhrase);
    AssertEquals('review', Parsed.Comments);
    AssertNoAcceptedFields(Parsed);
  finally
    Parsed.Free;
  end;
end;

procedure TAIResponseValidationTests.AssociationEmptyDataRequiresEmptyVersePair;
var
  Flow: IAIVerseFlow;
  Parsed: TAIFlowResult;
  I: Integer;
begin
  Flow := TAIAssociationFlow.Create;
  for I := 0 to 2 do
  begin
    case I of
      1: FSource.Text := '';
      2: begin FSource.Text := 'source'; FDestination.Text := ''; end;
    end;
    Parsed := Flow.ParseResponse('{"data":[]}', FSource);
    try
      AssertTrue('A non-empty side requires useful associations', Parsed.ParseError <> '');
      AssertApplicationRejected(Flow, Parsed, FSource);
    finally
      Parsed.Free;
    end;
  end;
end;

procedure TAIResponseValidationTests.AssociationRejectedTemporaryResultCannotEraseExistingPairs;
const
  Responses: array[0..4] of string = (
    '{}', '[]', '{"data":[]}', '{"data":[["missing","absent"]]}',
    '{"data":[[[1,3],[1]]]}');
var
  Flow: IAIVerseFlow;
  Parsed: TAIFlowResult;
  Data: TVerseData;
  Work: TAIBatchWorkItem;
  Source, Destination: TVerse;
  I: Integer;
begin
  AddOriginalAssociation;
  Data := Default(TVerseData);
  Data.ReferenceID := FSource.ReferenceID;
  Data.ReferenceName := FSource.Reference;
  Data.OriginalText := FSource.Text;
  Data.TranslatedText := FDestination.Text;
  Data.Associations := FSource.Pairs;
  Work := TAIBatchWorkItem.Create(FSource.TokenizerVersion, Data);
  Source := nil; Destination := nil;
  Flow := TAIAssociationFlow.Create;
  try
    Work.CreateTempVersePair(Source, Destination);
    AssertEquals('Batch proposal starts without original associations', '', Source.Pairs);
    for I := Low(Responses) to High(Responses) do
    begin
      Parsed := Flow.ParseResponse(Responses[I], Source);
      try
        AssertApplicationRejected(Flow, Parsed, Source);
        AssertNoPatch(Parsed, Data.Associations);
        AssertEquals(Data.Associations, FSource.Pairs);
      finally
        Parsed.Free;
      end;
    end;
  finally
    FreeVersePair(Source, Destination);
    Work.Free;
  end;
end;

procedure TAIResponseValidationTests.AssociationFailureAfterMutationRestoresPairs;
var
  Flow: IAIVerseFlow;
  Parsed: TAIFlowResult;
  OriginalPairs: string;
begin
  AddOriginalAssociation;
  OriginalPairs := FSource.Pairs;
  Flow := TAIAssociationFlow.Create(DEFAULT_ASSOCIATION_PROMPT, True);
  Parsed := Flow.ParseResponse(
    '{"data":[[[2],[2]]],"comments":"must not be published"}', FSource);
  try
    AssertEquals('', Parsed.ParseError);
    FThrowOnNextChange := True;
    FSource.OnVerseChanged := @RaiseOnceAfterMutation;
    AssertApplicationRejected(Flow, Parsed, FSource);
    AssertFalse('The injected error must occur after a real mutation', FThrowOnNextChange);
    AssertEquals('Existing associations must be restored', OriginalPairs, FSource.Pairs);
    AssertNoPatch(Parsed, OriginalPairs);
  finally
    FSource.OnVerseChanged := nil;
    Parsed.Free;
  end;
end;

procedure TAIResponseValidationTests.AssociationMixedMatchesPublishesOnlyUsefulPairs;
var
  Flow: IAIVerseFlow;
  Parsed: TAIFlowResult;
begin
  Flow := TAIAssociationFlow.Create('', True, '', '', '', False);
  Parsed := Flow.ParseResponse(
    '{"data":[["missing","absent"],["source","target"],["next",42]],"comments":"review"}',
    FSource);
  try
    AssertEquals('', Parsed.ParseError);
    Flow.ApplyResult(Parsed, FSource);
    AssertTrue(Parsed.AcceptedPairsSet);
    AssertTrue(Parsed.AcceptedPairs <> '');
    AssertEquals(FSource.Pairs, Parsed.AcceptedPairs);
    AssertTrue(Parsed.AcceptedCommentsSet);
    AssertEquals('review', Parsed.AcceptedComments);
    AssertEquals(1, Length(FSource.GetAssociationPairData(plText)));
  finally
    Parsed.Free;
  end;
end;

procedure TAIResponseValidationTests.TextAssociationRejectsNumericGroups;
var
  Flow: IAIVerseFlow;
  Parsed: TAIFlowResult;
begin
  Flow := TAIAssociationFlow.Create('', False, '', '', '', False);
  Parsed := Flow.ParseResponse('{"data":[[[1],[1]]]}', FSource);
  try
    AssertTrue(Parsed.ParseError <> '');
    AssertApplicationRejected(Flow, Parsed, FSource);
    AssertEquals('', FSource.Pairs);
  finally
    Parsed.Free;
  end;
end;

procedure TAIResponseValidationTests.AssociationEmptyVersePairIsNeutral;
var
  Flow: IAIVerseFlow;
  Parsed: TAIFlowResult;
begin
  FSource.Text := ''; FDestination.Text := '';
  Flow := TAIAssociationFlow.Create;
  Parsed := Flow.ParseResponse('{"data":[]}', FSource);
  try
    AssertEquals('', Parsed.ParseError);
    Flow.ApplyResult(Parsed, FSource);
    AssertNoAcceptedFields(Parsed);
    AssertNoPatch(Parsed, '');
  finally
    Parsed.Free;
  end;
end;

procedure TAIResponseValidationTests.IndexedAssociationDistinguishesRepeatedOccurrences;
var
  Flow: IAIVerseFlow;
  Messages: TLLMMessageArray;
  Parsed: TAIFlowResult;
begin
  FSource.Text := 'word was word';
  FDestination.Text := 'palavra era palavra';
  Flow := GetFlowConfigById('association').CreateFlowInstance(CreateAIFlowContext(nil));
  Messages := Flow.BuildMessages(FSource);
  AssertEquals(2, Length(Messages));
  AssertTrue(Pos('[1]word [2]was [3]word', Messages[1].Content) > 0);
  AssertTrue(Pos('[1]palavra [2]era [3]palavra', Messages[1].Content) > 0);
  AssertEquals(0, Pos(FSource.PlainText, Messages[1].Content));
  AssertEquals(0, Pos(FDestination.PlainText, Messages[1].Content));
  Parsed := Flow.ParseResponse(
    '{"data":[[[3],[1]],[[1],[3]]],"comments":"ignored"}', FSource);
  try
    AssertEquals('', Parsed.ParseError);
    AssertNoAcceptedFields(Parsed);
    Flow.ApplyResult(Parsed, FSource);
    AssertEquals('<par a="0" b="4"><par a="4" b="0">', Parsed.AcceptedPairs);
    AssertEquals(FSource.Pairs, Parsed.AcceptedPairs);
    AssertFalse(Parsed.AcceptedCommentsSet);
  finally
    Parsed.Free;
  end;
end;

procedure TAIResponseValidationTests.IndexedAssociationAppliesDisjointGroupsWithConnectedPunctuation;
var
  Flow: IAIVerseFlow;
  Parsed: TAIFlowResult;
begin
  FSource.Text := 'one,two three four';
  FDestination.Text := 'um dois tres quatro';
  Flow := TAIAssociationFlow.Create;
  Parsed := Flow.ParseResponse(
    '{"data":[[[1,2],[1,3]],[[4],[2,4]]]}', FSource);
  try
    AssertEquals('', Parsed.ParseError);
    Flow.ApplyResult(Parsed, FSource);
    AssertEquals('<par a="0,1,2" b="0,4"><par a="6" b="2,6">', Parsed.AcceptedPairs);
    AssertTrue(FSource.Selection.Empty);
    AssertTrue(FDestination.Selection.Empty);
  finally
    Parsed.Free;
  end;
end;

procedure TAIResponseValidationTests.IndexedAssociationRejectsMalformedGroupsWithoutTextFallback;
const
  Invalid: array[0..19] of string = (
    '["source","target"]', '[["s1"],["t1"]]', '[["source"],["target"]]',
    '[1,1]', '[[],[1]]', '[[1],[]]', '[[1]]', '[[1],[1],[2]]',
    '[["1"],[1]]', '[[1],["1"]]', '[[0],[1]]', '[[1],[-1]]',
    '[[1.0],[1]]', '[[1],[1.5]]', '[[true],[1]]', '[[1],[null]]',
    '[[2147483648],[1]]', '[[1],[4294967297]]',
    '[[1,1],[1]]', '[[1],[1,1]]');
var
  Flow: IAIVerseFlow;
  Parsed: TAIFlowResult;
  Group: string;
begin
  Flow := TAIAssociationFlow.Create;
  for Group in Invalid do
  begin
    Parsed := Flow.ParseResponse('{"data":[' + Group + ']}', FSource);
    try
      AssertTrue('Invalid association group: ' + Group, Parsed.ParseError <> '');
      AssertApplicationRejected(Flow, Parsed, FSource);
      AssertEquals('', FSource.Pairs);
    finally
      Parsed.Free;
    end;
  end;
end;

procedure TAIResponseValidationTests.IndexedAssociationSkipsWholeConflictingGroups;
var
  Flow: IAIVerseFlow;
  Parsed: TAIFlowResult;
  Batch: TAIProcessingBatch;
begin
  FSource.Text := 'source next last';
  FDestination.Text := 'target other final';
  AddOriginalAssociation;
  Flow := TAIAssociationFlow.Create(DEFAULT_ASSOCIATION_PROMPT, True);
  Parsed := Flow.ParseResponse('{"data":[' +
    '[[1,2],[3]],[[2],[3,99]],[[2],["3"]],' +
    '[[2],[2]],[[2],[3]],[[3],[2]]],"comments":"review"}',
    FSource);
  try
    AssertEquals('', Parsed.ParseError);
    Flow.ApplyResult(Parsed, FSource);
    AssertEquals('<par a="0" b="0"><par a="2" b="2">', Parsed.AcceptedPairs);
    AssertTrue(Parsed.AcceptedCommentsSet);
    AssertEquals('review', Parsed.AcceptedComments);
    Batch := TAIProcessingBatch.Create;
    try
      Batch.Add('1,1,1', FSource.Text, FDestination.Text, '', '', 0);
      Batch.ApplyAcceptedResult(0, Parsed);
      AssertEquals(5, Batch.SkippedAssociationCount[0]);
      AssertEquals('', Batch.Errors[0]);
    finally
      Batch.Free;
    end;
  finally
    Parsed.Free;
  end;
end;

procedure TAIResponseValidationTests.CompletionProtectsRepeatedOccurrencesAndKeepsSettings;
var
  Settings: TCredentialFlowContext;
  Context: IAIFlowContext;
  Flow: IAIVerseFlow;
  Messages: TLLMMessageArray;
  Parsed: TAIFlowResult;
  Examples: TAIFlowExampleArray;
begin
  Settings := TCredentialFlowContext.Create;
  Context := Settings;
  Settings.SetInfo(AI_ASSOCIATION_CONFIG_KEY_USE_INDICES, 'false');
  Settings.SetInfo(AI_ASSOCIATION_CONFIG_KEY_INCLUDE_COMMENTS, 'true');
  Settings.SetInfo(AI_ASSOCIATION_CONFIG_KEY_MODEL, 'test-model');
  Settings.SetInfo(AI_ASSOCIATION_CONFIG_KEY_CUSTOM_INSTRUCTIONS, 'Keep verbs separate.');
  SetLength(Examples, 1);
  Examples[0].ReferenceId := '1,1,2';
  Examples[0].ReferenceCaption := 'Genesis 1:2';
  Examples[0].SourceXml := 'name';
  Examples[0].TargetXml := 'nome';
  Examples[0].PairsXml := '<par a="0" b="0">';
  Settings.SetInfo(AI_ASSOCIATION_EXAMPLES_KEY, SaveFlowExamples(Examples));
  Flow := CreateCompletionAssociationFlow(Context);
  FSource.Text := 'word was word';
  FDestination.Text := 'palavra era palavra';
  FSource.Pairs := '<par a="4" b="0">';
  Messages := Flow.BuildMessages(FSource);
  AssertEquals('test-model', Flow.ModelOverride);
  AssertTrue(Pos('Keep verbs separate.', Messages[0].Content) > 0);
  AssertTrue(Pos('[1]name', Messages[0].Content) > 0);
  AssertTrue(Pos('Return only new pairs', Messages[0].Content) > 0);
  AssertTrue(Pos('[1]word [2]was [3]word', Messages[1].Content) > 0);
  AssertTrue(Pos('[1]palavra [2]era [3]palavra', Messages[1].Content) > 0);
  AssertTrue(Pos('Existing associations: [[[3],[1]]]', Messages[1].Content) > 0);
  AssertTrue(Pos('Available original IDs: [1,2]', Messages[1].Content) > 0);
  AssertTrue(Pos('Available translation IDs: [2,3]', Messages[1].Content) > 0);
  Parsed := Flow.ParseResponse('{"data":[[[1,3],[3]],[[2],[1,2]],' +
    '[[3],[1]],[[1],[3]],[[2],[2]]],"comments":"added two"}', FSource);
  try
    AssertEquals('', Parsed.ParseError);
    Flow.ApplyResult(Parsed, FSource);
    AssertEquals(3, Parsed.SkippedAssociationCount);
    AssertEquals('<par a="0" b="4"><par a="2" b="2"><par a="4" b="0">',
      Parsed.AcceptedPairs);
    AssertEquals(FSource.Pairs, Parsed.AcceptedPairs);
    AssertEquals('added two', Parsed.AcceptedComments);
  finally
    Parsed.Free;
  end;
  Flow := GetFlowConfigById('association').CreateFlowInstance(Context);
  Messages := Flow.BuildMessages(FSource);
  AssertEquals('Completion cannot change the project preference', 0,
    Pos('[1]word', Messages[1].Content));
end;

procedure TAIResponseValidationTests.CompletionWithoutAdditionsProducesNoPatch;
const
  Responses: array[0..2] of string = (
    '{"data":[],"comments":"ignored"}',
    '{"data":[[[1,2],[2]],[[2],[1]]],"comments":"ignored"}',
    '{"data":[[[2],[99]]]}');
var
  Settings: TCredentialFlowContext;
  Context: IAIFlowContext;
  Flow: IAIVerseFlow;
  Parsed: TAIFlowResult;
  Response, Original: string;
begin
  AddOriginalAssociation;
  Original := FSource.Pairs;
  Settings := TCredentialFlowContext.Create;
  Context := Settings;
  Settings.SetInfo(AI_ASSOCIATION_CONFIG_KEY_INCLUDE_COMMENTS, 'true');
  Flow := CreateCompletionAssociationFlow(Context);
  for Response in Responses do
  begin
    Parsed := Flow.ParseResponse(Response, FSource);
    try
      AssertEquals('', Parsed.ParseError);
      Flow.ApplyResult(Parsed, FSource);
      AssertEquals(Original, FSource.Pairs);
      AssertNoAcceptedFields(Parsed);
      AssertNoPatch(Parsed, Original);
    finally
      Parsed.Free;
    end;
  end;
  Parsed := Flow.ParseResponse('{"data":[["next","other"]]}', FSource);
  try
    AssertTrue(Parsed.ParseError <> '');
    AssertApplicationRejected(Flow, Parsed, FSource);
    AssertEquals(Original, FSource.Pairs);
  finally
    Parsed.Free;
  end;
end;

procedure TAIResponseValidationTests.CompletionUsesRegularProtocolForUnassociatedVerses;
var
  Flow: IAIVerseFlow;
  Messages: TLLMMessageArray;
  Parsed: TAIFlowResult;
begin
  Flow := CreateCompletionAssociationFlow(CreateAIFlowContext(nil));
  AddOriginalAssociation;
  Messages := Flow.BuildMessages(FSource);
  AssertTrue(Pos('Existing associations', Messages[1].Content) > 0);
  FSource.Pairs := '';
  Messages := Flow.BuildMessages(FSource);
  AssertEquals(DEFAULT_ASSOCIATION_PROMPT, Messages[0].Content);
  AssertEquals('Original: [1]source [2]next' + LineEnding +
    'Translated: [1]target [2]other', Messages[1].Content);
  Parsed := Flow.ParseResponse('{"data":[]}', FSource);
  try
    AssertTrue(Parsed.ParseError <> '');
    AssertApplicationRejected(Flow, Parsed, FSource);
  finally
    Parsed.Free;
  end;
end;

procedure TAIResponseValidationTests.CompletionProtectsAssociatedPunctuation;
var
  Flow: IAIVerseFlow;
  Messages: TLLMMessageArray;
  Parsed: TAIFlowResult;
begin
  Flow := CreateCompletionAssociationFlow(CreateAIFlowContext(nil));
  FSource.Text := 'one,two three';
  FDestination.Text := 'um,dois tres';
  FSource.Pairs := '<par a="1" b="1">';
  Messages := Flow.BuildMessages(FSource);
  AssertTrue(Pos('Available original IDs: [1,2,3]', Messages[1].Content) > 0);
  Parsed := Flow.ParseResponse('{"data":[[[1,2],[1,2]],[[3],[3]]]}', FSource);
  try
    AssertEquals('', Parsed.ParseError);
    Flow.ApplyResult(Parsed, FSource);
    AssertEquals(1, Parsed.SkippedAssociationCount);
    AssertEquals('<par a="1" b="1"><par a="4" b="4">', Parsed.AcceptedPairs);
  finally
    Parsed.Free;
  end;
end;

procedure TAIResponseValidationTests.TranslationPlainRejectsDestructiveEmptyResponses;
var
  Flow: IAIVerseFlow;
  Parsed: TAIFlowResult;
  I: Integer;
  OriginalText: string;
begin
  Flow := TAITranslationFlow.Create(DEFAULT_TRANSLATION_PROMPT, True, False);
  for I := 0 to 2 do
  begin
    case I of
      1: FSource.Text := '';
      2: begin FSource.Text := 'source'; FDestination.Text := ''; end;
    end;
    OriginalText := FDestination.Text;
    Parsed := Flow.ParseResponse(' ' + LineEnding, FSource);
    try
      AssertTrue('Empty translation must fail for a non-empty side', Parsed.ParseError <> '');
      AssertApplicationRejected(Flow, Parsed, FSource);
      AssertEquals(OriginalText, FDestination.Text);
      AssertNoPatch(Parsed, '');
    finally
      Parsed.Free;
    end;
  end;
end;

procedure TAIResponseValidationTests.TranslationApplyRejectsEmptyResultWithoutParseContext;
var
  Flow: IAIVerseFlow;
  Parsed: TAIFlowResult;
  Combined: Boolean;
  OriginalText: string;
begin
  OriginalText := FDestination.Text;
  for Combined := False to True do
  begin
    Flow := TAITranslationFlow.Create(DEFAULT_TRANSLATION_PROMPT, True, Combined);
    if Combined then
      Parsed := Flow.ParseResponse('{"translation":"","data":[]}', nil)
    else
      Parsed := Flow.ParseResponse('', nil);
    try
      AssertEquals('Parsing without verse context may allow a neutral empty value', '', Parsed.ParseError);
      AssertApplicationRejected(Flow, Parsed, FSource);
      AssertEquals(OriginalText, FDestination.Text);
    finally
      Parsed.Free;
    end;
  end;
end;

procedure TAIResponseValidationTests.TranslationPlainEmptyVersePairIsNeutral;
var
  Flow: IAIVerseFlow;
  Parsed: TAIFlowResult;
begin
  FSource.Text := ''; FDestination.Text := '';
  Flow := TAITranslationFlow.Create(DEFAULT_TRANSLATION_PROMPT, False, False);
  Parsed := Flow.ParseResponse('', FSource);
  try
    AssertEquals('', Parsed.ParseError);
    Flow.ApplyResult(Parsed, FSource);
    AssertNoPatch(Parsed, '');
  finally
    Parsed.Free;
  end;
end;

procedure TAIResponseValidationTests.TranslationCombinedRejectsEmptyWithExistingDestination;
var
  Flow: IAIVerseFlow;
  Parsed: TAIFlowResult;
  OriginalText: string;
begin
  FSource.Text := '';
  OriginalText := FDestination.Text;
  Flow := TAITranslationFlow.Create(DEFAULT_TRANSLATION_PROMPT, True, True);
  Parsed := Flow.ParseResponse('{"translation":"","data":[]}', FSource);
  try
    AssertTrue(Parsed.ParseError <> '');
    AssertApplicationRejected(Flow, Parsed, FSource);
    AssertEquals(OriginalText, FDestination.Text);
    AssertNoPatch(Parsed, '');
  finally
    Parsed.Free;
  end;
end;

procedure TAIResponseValidationTests.TranslationCombinedFailureRestoresExistingTextAndPairs;
var
  Flow: IAIVerseFlow;
  Parsed: TAIFlowResult;
  OriginalText, OriginalPairs: string;
begin
  AddOriginalAssociation;
  OriginalText := FDestination.Text;
  OriginalPairs := FSource.Pairs;
  Flow := TAITranslationFlow.Create(DEFAULT_TRANSLATION_PROMPT, True, True);
  Parsed := Flow.ParseResponse(
    '{"translation":"new destination","data":[["our","new"]]}', FSource);
  try
    AssertEquals('Literal substring parses but is not a selectable syntagm', '', Parsed.ParseError);
    AssertApplicationRejected(Flow, Parsed, FSource);
    AssertEquals(OriginalText, FDestination.Text);
    AssertEquals(OriginalPairs, FSource.Pairs);
    AssertNoPatch(Parsed, OriginalPairs);
  finally
    Parsed.Free;
  end;
end;

procedure TAIResponseValidationTests.EmptyResponsePreservesDestinationNotesAndMetadata;
const
  DestinationTexts: array[0..2] of string = (
    '<RF>stored note<Rf>', '<WG123>', '<FI><Fi>');
var
  Flow: IAIVerseFlow;
  Parsed: TAIFlowResult;
  TextIndex, FlowIndex: Integer;
  Response: string;
begin
  FSource.Text := '';
  for TextIndex := Low(DestinationTexts) to High(DestinationTexts) do
  begin
    FDestination.Text := DestinationTexts[TextIndex];
    for FlowIndex := 0 to 2 do
    begin
      case FlowIndex of
        0: begin
          Flow := TAIAssociationFlow.Create;
          Response := '{"data":[]}';
        end;
        1: begin
          Flow := TAITranslationFlow.Create(DEFAULT_TRANSLATION_PROMPT, True, False);
          Response := '';
        end;
        2: begin
          Flow := TAITranslationFlow.Create(DEFAULT_TRANSLATION_PROMPT, True, True);
          Response := '{"translation":"","data":[]}';
        end;
      end;
      Parsed := Flow.ParseResponse(Response, FSource);
      try
        AssertTrue('Raw notes and metadata must not qualify as an empty destination',
          Parsed.ParseError <> '');
        AssertApplicationRejected(Flow, Parsed, FSource);
        AssertEquals(DestinationTexts[TextIndex], FDestination.Text);
        AssertNoPatch(Parsed, '');
      finally
        Parsed.Free;
      end;

      Parsed := Flow.ParseResponse(Response, nil);
      try
        AssertEquals('An empty envelope can parse without verse context', '', Parsed.ParseError);
        AssertApplicationRejected(Flow, Parsed, FSource);
        AssertEquals(DestinationTexts[TextIndex], FDestination.Text);
      finally
        Parsed.Free;
      end;
    end;
  end;
end;

initialization
  RegisterTest(TAIResponseValidationTests);
end.
