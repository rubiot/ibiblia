unit ai_association_flow;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, ai_flows, Verse, Syntagm, ONTParser, ONTTokenizer,
  fpjson, jsonparser, llmclient, ai_debug, ai_credential_store, ai_association_indices;

const
  // Prompt components to keep it DRY
  ASSOCIATION_PROMPT_HEADER = 
     'You are a biblical text association expert. Your task is to identify and match corresponding words between an original biblical text and its translation.';
  
  ASSOCIATION_PROMPT_RULES = 
    'Rules:' + LineEnding +
    '1. Prioritize word-for-word correspondences whenever possible' + LineEnding +
    '2. Only use multi-word phrases or expressions when a 1:1 word match is not viable (e.g., for idiomatic translations or specific grammatical constructions)' + LineEnding +
    '3. Consider semantic equivalence, not just literal matches' + LineEnding +
    '4. Respect the grammatical and syntactic structure of both languages' + LineEnding +
    '5. Handle reordering common in translations (e.g., adjective placement)' + LineEnding +
    '6. Consider idiomatic expressions and their translated equivalents';

  ASSOCIATION_PROMPT_FORMAT_HEADER = 
    'Output Format:' + LineEnding +
    'Return a JSON object with this exact structure:';

  ASSOCIATION_ACCURACY_RULES =
    'If you cannot find a clear correspondence for a word, you may omit it from the pairs.' + LineEnding +
    'Focus on accuracy over completeness.';

  ASSOCIATION_PROMPT_FOOTER =
    'Each pair in "data" must contain exactly 2 strings.' + LineEnding +
    ASSOCIATION_ACCURACY_RULES;

  INDEXED_ASSOCIATION_RULES =
    'Each [N] labels one occurrence of the following word. Match repeated words by context, even when clauses are reordered.' + LineEnding +
    'Each pair in "data" contains two nonempty arrays of IDs: original first, translation second.' + LineEnding +
    'Return N as a JSON integer without quotes. Use each ID at most once per side. Group related IDs in one pair, even when they are not adjacent.' + LineEnding +
    ASSOCIATION_ACCURACY_RULES;

  INDEXED_DATA_EXAMPLE = '  "data": [[[1], [2]], [[2, 3], [1]]]';

  DEFAULT_ASSOCIATION_PROMPT =
    ASSOCIATION_PROMPT_HEADER + LineEnding + LineEnding +
    ASSOCIATION_PROMPT_RULES + LineEnding + LineEnding +
    ASSOCIATION_PROMPT_FORMAT_HEADER + LineEnding +
    '{' + LineEnding +
    INDEXED_DATA_EXAMPLE + LineEnding +
    '}' + LineEnding + LineEnding +
    INDEXED_ASSOCIATION_RULES;
    
  // Configuration keys for this flow
  AI_ASSOCIATION_CONFIG_KEY_CUSTOM_INSTRUCTIONS = 'ai.flow.association.custom_instructions';
  AI_ASSOCIATION_CONFIG_KEY_INCLUDE_COMMENTS = 'ai.flow.association.include_comments';
  AI_ASSOCIATION_CONFIG_KEY_USE_INDICES = 'ai.flow.association.use_indices';
  AI_ASSOCIATION_CONFIG_KEY_MODEL = 'ai.flow.association.model';
  AI_ASSOCIATION_CONFIG_KEY_API_KEY = 'ai.flow.association.api_key';
  AI_ASSOCIATION_CONFIG_KEY_PROVIDER = 'ai.flow.association.provider';
  
  // Original template saved by older versions of the options dialog.
  DEFAULT_ASSOCIATION_CUSTOM_INSTRUCTIONS =
    'Additional guidelines (optional):' + LineEnding +
    LineEnding +
    '- Add specific rules for your translation pairs' + LineEnding +
    '- Provide examples for edge cases' + LineEnding +
    '- Describe special handling for certain text types';

type
  // Structured association pair
  TAssociationPair = record
    OriginalPhrase: string;
    TranslatedPhrase: string;
  end;

  TAssociationResult = class(TAIFlowResult)
  public
    Pairs: array of TAssociationPair;
    IndexedPairs: TIndexedAssociationPairs;
    ReceivedPairCount: Integer;
    Comments: string;
    PairsXML: string;  // XML representation of pairs after associations are applied (populated by ApplyResult)
    function PairCount: Integer;
  end;
  
  { TAIAssociationFlowConfig - Configuration provider for association flow }
  TAIAssociationFlowConfig = class(TInterfacedObject, IAIFlowConfig)
  private
    function CreateConfiguredFlow(Context: IAIFlowContext;
      CompleteMissing: Boolean): IAIVerseFlow;
  public
    function GetFlowId: string;
    function GetDisplayName: string;
    function GetDescription: string;
    function GetOutputFormatInfo: string;
    function GetDefaultCustomInstructions: string;
    function GetConfigFields: TAIFlowConfigFieldArray;
    function BuildPromptFromConfig(const ConfigValues: array of const): string;
    function CreateFlowInstance(Context: IAIFlowContext): IAIVerseFlow;
  end;

  { TAIAssociationFlow }
  TAIAssociationFlow = class(TInterfacedObject, IAIVerseFlow, IAIAssociationRequest)
  private
    FPrompt: string;
    FIncludeComments: Boolean;
    FUseIndices: Boolean;
    FCompleteMissing: Boolean;
    FProviderOverride: string;
    FModelOverride: string;
    FApiKeyOverride: string;
  protected
    function UsesCompletionPrompt(Verse: TVerse): Boolean;
    function Name: string;
    function OutputFormat: TLLMOutputFormat;
    procedure PrepareRequest(Verse: TVerse; out Messages: array of TLLMMessage); overload;
    function BuildMessages(Verse: TVerse): TLLMMessageArray;
    function ParseResponse(const RawContent: string; Verse: TVerse): TAIFlowResult;
    procedure ApplyResult(ResultObj: TAIFlowResult; Verse: TVerse);
    function RequiresIndividualClient: Boolean;
    function ModelOverride: string;
    function ApiKeyOverride: string;
    function ProviderOverride: string;
  public
    constructor Create(const APrompt: string = '';
                       AIncludeComments: Boolean = False;
                       const AProvider: string = '';
                       const AModel: string = '';
                       const AApiKey: string = '';
                       AUseIndices: Boolean = True);
  end;

  function CreateCompletionAssociationFlow(Context: IAIFlowContext): IAIVerseFlow;
  // Helper to parse raw json into TAssociationResult (pure)
  function ParseAssociationJson(const RawJson: string;
    UseIndices: Boolean = False): TAssociationResult;
  function ExtractJsonFromMarkdown(const RawContent: string): string;
  function BuildAssociationPromptSection(const CustomInstructions,
    SerializedExamples, OutputObject: string;
    ExamplesAsDataValue: Boolean = False;
    MarkTargetAddedWords: Boolean = False;
    UseIndices: Boolean = False): string;
  function ApplyAssociationPairs(Association: TAssociationResult;
    Verse: TVerse): Integer; overload;
  function ApplyAssociationPairs(Association: TAssociationResult;
    Verse: TVerse;
    InterpretTargetAdditionMarkers: Boolean): Integer; overload;

resourcestring
  SDisplayNameAssociation = 'Association';
  SDescriptionAssociation = 'Matches corresponding phrases between original and translated texts';
  SOutputFormatInfoAssociation = 'This flow expects JSON output: {"data": [[original, translation], ...], "comments": "..." (optional)}';
  SOutputFormatInfoIndexed = 'JSON with numeric word positions, for example {"data":[[[1],[2,3]]]}.';
  SConfigUseIndicesDisplayName = 'Identify repeated words by position (experimental)';
  SConfigUseIndicesDescription = 'Number the words in each verse starting at 1 and apply associations by position. Clear this option to match by text.';
  SConfigAdditionalInstructionsDisplayName = 'Additional Instructions';
  SConfigAdditionalInstructionsDescription = 'Add specific guidelines for your project (e.g., handling of poetry, examples for edge cases)';
  SConfigIncludeCommentsDisplayName = 'Include AI Comments';
  SConfigIncludeCommentsDescription = 'If enabled, the AI will provide critical comments about the associations.';
  SConfigModelOverrideDisplayName = 'Model';
  SConfigModelOverrideDescription = 'Specify a different model for this flow. Leave empty to use common settings.';
  SConfigApiKeyOverrideDisplayName = 'API Key';
  SConfigApiKeyOverrideDescription = 'Specify a different API key for this flow. Leave empty to use common settings.';
  SConfigProviderOverrideDisplayName = 'Provider';
  SConfigProviderOverrideDescription = 'Specify a different provider for this flow. Leave empty to use common settings.';

implementation

uses
  ai_flow_config, ai_added_words_markup, SyntagmSelection,
  AssociationTextMatching, StrUtils, verse_render_buffer;

function FormatIndexedExample(const Example: TAIFlowExample): string;
var
  Buffer: TVerseRenderBuffer;
  Data: string;
begin
  Result := '';
  // Text-only examples cannot reliably distinguish repeated occurrences.
  if (Example.SourceXml = '') or (Example.TargetXml = '') or (Example.PairsXml = '') then
    Exit;
  Buffer := TVerseRenderBuffer.Create;
  try
    try
      Buffer.LoadPair(Example.SourceXml, Example.TargetXml, Example.PairsXml);
      Data := IndexedExampleData(Buffer.SourceVerse);
      if Data = '' then Exit;
      Result := 'Original: ' + IndexedVerseText(Buffer.SourceVerse) + LineEnding +
        'Translated: ' + IndexedVerseText(Buffer.DestinationVerse) + LineEnding +
        'Expected response: {"data":' + Data + '}';
    except
      on E: Exception do
        AIDebugLogFmt('[Association] Skipped invalid example %s: %s',
          [Example.ReferenceId, E.Message]);
    end;
  finally
    Buffer.Free;
  end;
end;

function FormatAssociationExamplesPromptSection(const Examples: TAIFlowExampleArray;
  UseIndices: Boolean): string;
var
  I, Included: Integer;
  ExampleText: string;
begin
  Result := '';
  Included := 0;
  for I := 0 to High(Examples) do
  begin
    if UseIndices then
      ExampleText := FormatIndexedExample(Examples[I])
    else
      ExampleText := Format('Original: "%s"', [Examples[I].SourceText]) + LineEnding +
        Format('Translation: "%s"', [Examples[I].TargetText]) + LineEnding +
        'Expected response: ' + Examples[I].ExpectedResponse;
    if ExampleText = '' then Continue;
    Inc(Included);
    if Included = 1 then
      Result := '=== Association Examples ===' + LineEnding +
        'Use these examples as guidance for the expected matching style and JSON output.';
    Result := Result + LineEnding + LineEnding +
      Format('Example %d - %s', [Included, Examples[I].ReferenceCaption]) +
      LineEnding + ExampleText;
  end;
end;

function AssociationExampleTargetText(const Example: TAIFlowExample;
  MarkAddedWords: Boolean): string;
var
  ExampleVerse: TVerse;
  MarkedXml: string;
begin
  Result := Example.TargetText;
  if (not MarkAddedWords) or (Trim(Example.TargetXml) = '') then
    Exit;

  MarkedXml := StringReplace(Example.TargetXml, '<FI>', '[', [rfReplaceAll]);
  MarkedXml := StringReplace(MarkedXml, '<Fi>', ']', [rfReplaceAll]);
  ExampleVerse := TVerse.Create;
  try
    try
      ExampleVerse.Text := MarkedXml;
      Result := ExampleVerse.PlainText;
    except
      Result := Example.TargetText;
    end;
  finally
    ExampleVerse.Free;
  end;
end;

function MarkedPhraseAt(const FullMarkup: TAddedWordMarkup;
  StartIndex, PhraseLength: Integer): string;
var
  I: Integer;
  InAddedSpan, IsAdded: Boolean;
begin
  Result := '';
  InAddedSpan := False;
  for I := 0 to PhraseLength - 1 do
  begin
    IsAdded := FullMarkup.AddedMask[StartIndex + I - 1];
    if IsAdded <> InAddedSpan then
    begin
      if IsAdded then
        Result := Result + '['
      else
        Result := Result + ']';
      InAddedSpan := IsAdded;
    end;
    Result := Result + FullMarkup.VisibleText[StartIndex + I];
  end;
  if InAddedSpan then
    Result := Result + ']';
end;

function TryProjectAssociationTargetPhrase(const MarkedTargetText,
  Phrase: string; out ProjectedPhrase: string): Boolean;
var
  FullMarkup, PhraseMarkup, CandidateMarkup: TAddedWordMarkup;
  ErrorMessage, CandidatePhrase, UniqueProjection: string;
  CandidateIndex, SearchFrom: Integer;
begin
  FullMarkup := Default(TAddedWordMarkup);
  PhraseMarkup := Default(TAddedWordMarkup);
  CandidateMarkup := Default(TAddedWordMarkup);
  Result := False;
  ProjectedPhrase := '';
  if (Trim(Phrase) = '') or
     (not TryParseAddedWordMarkup(MarkedTargetText, FullMarkup,
       ErrorMessage)) or
     (not TryParseAddedWordMarkup(Phrase, PhraseMarkup, ErrorMessage)) or
     (PhraseMarkup.VisibleText = '') then
    Exit;

  if (Phrase <> PhraseMarkup.VisibleText) and
     (Pos(Phrase, MarkedTargetText) > 0) and
     HasStyledOccurrence(FullMarkup, PhraseMarkup) then
  begin
    ProjectedPhrase := Phrase;
    Exit(True);
  end;

  UniqueProjection := '';
  SearchFrom := 1;
  repeat
    CandidateIndex := PosEx(PhraseMarkup.VisibleText,
      FullMarkup.VisibleText, SearchFrom);
    if CandidateIndex = 0 then
      Break;
    CandidatePhrase := MarkedPhraseAt(FullMarkup, CandidateIndex,
      Length(PhraseMarkup.VisibleText));
    if (Pos(CandidatePhrase, MarkedTargetText) = 0) or
       (not TryParseAddedWordMarkup(CandidatePhrase, CandidateMarkup,
         ErrorMessage)) or
       (not HasStyledOccurrence(FullMarkup, CandidateMarkup)) then
      Exit;
    if UniqueProjection = '' then
      UniqueProjection := CandidatePhrase
    else if UniqueProjection <> CandidatePhrase then
      Exit;
    SearchFrom := CandidateIndex + 1;
  until SearchFrom > Length(FullMarkup.VisibleText);

  if UniqueProjection <> '' then
  begin
    ProjectedPhrase := UniqueProjection;
    Result := True;
  end;
end;

function ExtractAssociationDataValue(const ExpectedResponse,
  MarkedTargetText: string; MarkTargetAddedWords: Boolean): string;
var
  Parser: TJSONParser;
  Data, DataNode, PairNode: TJSONData;
  PairArray, NewPair: TJSONArray;
  ProjectedPhrase: string;
  OutputData: TJSONArray;
  I: Integer;
begin
  Result := '[]';
  Data := nil;
  OutputData := nil;
  try
    try
      Parser := TJSONParser.Create(
        ExtractJsonFromMarkdown(ExpectedResponse), []);
      try
        Data := Parser.Parse;
      finally
        Parser.Free;
      end;
      if Data is TJSONObject then
      begin
        DataNode := TJSONObject(Data).Find('data');
        if DataNode is TJSONArray then
        begin
          if not MarkTargetAddedWords then
            Result := DataNode.AsJSON
          else
          begin
            OutputData := TJSONArray.Create;
            for I := 0 to TJSONArray(DataNode).Count - 1 do
            begin
              PairNode := TJSONArray(DataNode).Items[I];
              if not (PairNode is TJSONArray) then
                Continue;
              PairArray := TJSONArray(PairNode);
              if (PairArray.Count <> 2) or
                 not (PairArray.Items[0] is TJSONString) or
                 not (PairArray.Items[1] is TJSONString) then
                Continue;
              if not TryProjectAssociationTargetPhrase(MarkedTargetText,
                TJSONString(PairArray.Items[1]).Value,
                ProjectedPhrase) then
                Continue;

              NewPair := TJSONArray.Create;
              try
                NewPair.Add(string(TJSONString(PairArray.Items[0]).Value));
                NewPair.Add(ProjectedPhrase);
                OutputData.Add(NewPair);
                NewPair := nil;
              finally
                NewPair.Free;
              end;
            end;
            Result := OutputData.AsJSON;
          end;
        end;
      end;
    except
      on E: Exception do
        AIDebugLogFmt('[Association] Invalid configured example ignored: %s',
          [E.Message]);
    end;
  finally
    OutputData.Free;
    Data.Free;
  end;
end;

function FormatAssociationDataExamplesPromptSection(
  const Examples: TAIFlowExampleArray;
  MarkTargetAddedWords: Boolean): string;
var
  I: Integer;
  TargetText, DataValue: string;
begin
  Result := '';
  if Length(Examples) = 0 then
    Exit;

  Result := '=== Association Examples ===' + LineEnding +
    'Use these examples as guidance for the value of the "data" field.';
  for I := 0 to High(Examples) do
  begin
    TargetText := AssociationExampleTargetText(Examples[I],
      MarkTargetAddedWords);
    DataValue := ExtractAssociationDataValue(Examples[I].ExpectedResponse,
      TargetText, MarkTargetAddedWords);
    if MarkTargetAddedWords and (Trim(TargetText) <> '') and
       (DataValue = '[]') then
      Continue;
    Result := Result + LineEnding + LineEnding +
      Format('Example %d - %s', [I + 1, Examples[I].ReferenceCaption]) +
      LineEnding +
      Format('Original: "%s"', [Examples[I].SourceText]) + LineEnding +
      Format('Translation: "%s"', [TargetText]) + LineEnding +
      'Expected "data" value: ' + DataValue;
  end;
end;

function BuildAssociationPromptSection(const CustomInstructions,
  SerializedExamples, OutputObject: string;
  ExamplesAsDataValue, MarkTargetAddedWords, UseIndices: Boolean): string;
var
  ExamplesSection, Rules: string;
begin
  if UseIndices then
    Rules := INDEXED_ASSOCIATION_RULES
  else
    Rules := ASSOCIATION_PROMPT_FOOTER;
  Result :=
    ASSOCIATION_PROMPT_HEADER + LineEnding + LineEnding +
    ASSOCIATION_PROMPT_RULES + LineEnding + LineEnding +
    ASSOCIATION_PROMPT_FORMAT_HEADER + LineEnding +
    OutputObject + LineEnding + LineEnding +
    Rules;

  Result := Result + CustomInstructionsSection(CustomInstructions,
    DEFAULT_ASSOCIATION_CUSTOM_INSTRUCTIONS);

  if ExamplesAsDataValue then
    ExamplesSection := FormatAssociationDataExamplesPromptSection(
      LoadFlowExamples(SerializedExamples), MarkTargetAddedWords)
  else
    ExamplesSection := FormatAssociationExamplesPromptSection(
      LoadFlowExamples(SerializedExamples), UseIndices);
  if ExamplesSection <> '' then
    Result := Result + LineEnding + LineEnding + ExamplesSection;
end;

function ExtractJsonFromMarkdown(const RawContent: string): string;
var
  StartPos, EndPos: Integer;
  Content: string;
begin
  Content := Trim(RawContent);
  
  // Check if content starts with ```json or just ```
  if (Pos('```json', Content) = 1) or (Pos('```', Content) = 1) then
  begin
    // Find the first newline after the opening ```
    StartPos := Pos(LineEnding, Content);
    if StartPos = 0 then
      StartPos := Pos(#10, Content); // Try Unix line ending
    if StartPos = 0 then
      StartPos := Pos(#13, Content); // Try Mac line ending
      
    if StartPos > 0 then
    begin
      Inc(StartPos); // Move past the newline
      
      // Find the closing ```
      EndPos := Pos('```', Content, StartPos);
      if EndPos > StartPos then
      begin
        Result := Trim(Copy(Content, StartPos, EndPos - StartPos));
        Exit;
      end;
    end;
  end;
  
  // If no markdown tags found, return original content
  Result := Content;
end;

function TAssociationResult.PairCount: Integer;
begin
  Result := Length(Pairs) + Length(IndexedPairs);
end;

function ReadAssociationIDs(Node: TJSONData; out IDs: TAssociationIDs): Boolean;
var
  I, J, Number: Integer;
  ID: TJSONData;
begin
  Result := False;
  if not (Node is TJSONArray) or (Node.Count = 0) then Exit;
  SetLength(IDs, Node.Count);
  for I := 0 to Node.Count - 1 do
  begin
    ID := Node.Items[I];
    // Reject wider numbers before conversion so they cannot wrap to a valid position.
    if not (ID is TJSONNumber) or (TJSONNumber(ID).NumberType <> ntInteger) then Exit;
    Number := ID.AsInteger;
    if Number < 1 then Exit;
    for J := 0 to I - 1 do
      if IDs[J] = Number then Exit;
    IDs[I] := Number;
  end;
  Result := True;
end;

function ParseAssociationJson(const RawJson: string;
  UseIndices: Boolean): TAssociationResult;
var
  Parser: TJSONParser;
  Data, CommentsNode, PairsNode: TJSONData;
  Obj: TJSONObject;
  Arr, PArr: TJSONArray;
  I: Integer;
  Pair: TAssociationPair;
  Indexed: TIndexedAssociationPair;
  CleanJson: string;
begin
  Result := TAssociationResult.Create;
  Data := nil;
  try
    try
      CleanJson := ExtractJsonFromMarkdown(RawJson);
      if CleanJson <> RawJson then
        AIDebugLog('[Association] Extracted JSON from markdown code block');

      Parser := TJSONParser.Create(CleanJson, []);
      try
        Data := Parser.Parse;
      finally
        Parser.Free;
      end;
      if not (Data is TJSONObject) then
        raise Exception.Create('Expected a JSON object');
      Obj := TJSONObject(Data);
      PairsNode := Obj.Find('data');
      if not (PairsNode is TJSONArray) then
        raise Exception.Create('Required field "data" must be an array');
      CommentsNode := Obj.Find('comments');
      if Assigned(CommentsNode) then
      begin
        if not (CommentsNode is TJSONString) then
          raise Exception.Create('Optional field "comments" must be a string');
        Result.Comments := CommentsNode.AsString;
      end;

      Arr := TJSONArray(PairsNode);
      Result.ReceivedPairCount := Arr.Count;
      for I := 0 to Arr.Count - 1 do
      begin
        if not (Arr.Items[I] is TJSONArray) then
          Continue;
        PArr := TJSONArray(Arr.Items[I]);
        if PArr.Count <> 2 then Continue;
        if UseIndices then
        begin
          if ReadAssociationIDs(PArr.Items[0], Indexed.Source) and
             ReadAssociationIDs(PArr.Items[1], Indexed.Target) then
          begin
            SetLength(Result.IndexedPairs, Length(Result.IndexedPairs) + 1);
            Result.IndexedPairs[High(Result.IndexedPairs)] := Indexed;
          end;
          Continue;
        end;
        if not (PArr.Items[0] is TJSONString) or
           not (PArr.Items[1] is TJSONString) then
          Continue;
        Pair.OriginalPhrase := TJSONString(PArr.Items[0]).Value;
        Pair.TranslatedPhrase := TJSONString(PArr.Items[1]).Value;
        if (Trim(Pair.OriginalPhrase) = '') or
           (Trim(Pair.TranslatedPhrase) = '') then
          Continue;
        SetLength(Result.Pairs, Length(Result.Pairs) + 1);
        Result.Pairs[High(Result.Pairs)] := Pair;
      end;
      if UseIndices and (Arr.Count > 0) and (Result.PairCount = 0) then
        Result.ParseError := 'Expected two non-empty arrays of positive integers per association';
    except
      on E: Exception do
        Result.ParseError := E.Message;
    end;
  finally
    Data.Free;
  end;
end;

{ TAIAssociationFlowConfig }

function TAIAssociationFlowConfig.GetFlowId: string;
begin
  Result := 'association';
end;

function TAIAssociationFlowConfig.GetDisplayName: string;
begin
  Result := SDisplayNameAssociation;
end;

function TAIAssociationFlowConfig.GetDescription: string;
begin
  Result := SDescriptionAssociation;
end;

function TAIAssociationFlowConfig.GetOutputFormatInfo: string;
begin
  Result := SOutputFormatInfoIndexed;
end;

function TAIAssociationFlowConfig.GetDefaultCustomInstructions: string;
begin
  Result := '';
end;

function TAIAssociationFlowConfig.GetConfigFields: TAIFlowConfigFieldArray;
begin
  SetLength(Result, 6);
  
  // Custom instructions field
  Result[0].Key := AI_ASSOCIATION_CONFIG_KEY_CUSTOM_INSTRUCTIONS;
  Result[0].DisplayName := SConfigAdditionalInstructionsDisplayName;
  Result[0].FieldType := 'memo';
  Result[0].DefaultValue := GetDefaultCustomInstructions;
  Result[0].Description := SConfigAdditionalInstructionsDescription;
  Result[0].Required := False;

  // Include comments field
  Result[1].Key := AI_ASSOCIATION_CONFIG_KEY_INCLUDE_COMMENTS;
  Result[1].DisplayName := SConfigIncludeCommentsDisplayName;
  Result[1].FieldType := 'boolean';
  Result[1].DefaultValue := 'false';
  Result[1].Description := SConfigIncludeCommentsDescription;
  Result[1].Required := False;

  // Provider override
  Result[2].Key := AI_ASSOCIATION_CONFIG_KEY_PROVIDER;
  Result[2].DisplayName := SConfigProviderOverrideDisplayName;
  Result[2].FieldType := 'provider';
  Result[2].DefaultValue := '';
  Result[2].Description := SConfigProviderOverrideDescription;
  Result[2].Required := False;

  // Model override
  Result[3].Key := AI_ASSOCIATION_CONFIG_KEY_MODEL;
  Result[3].DisplayName := SConfigModelOverrideDisplayName;
  Result[3].FieldType := 'model';
  Result[3].DefaultValue := '';
  Result[3].Description := SConfigModelOverrideDescription;
  Result[3].Required := False;

  // API Key override
  Result[4].Key := AI_ASSOCIATION_CONFIG_KEY_API_KEY;
  Result[4].DisplayName := SConfigApiKeyOverrideDisplayName;
  Result[4].FieldType := 'password';
  Result[4].DefaultValue := '';
  Result[4].Description := SConfigApiKeyOverrideDescription;
  Result[4].Required := False;

  Result[5].Key := AI_ASSOCIATION_CONFIG_KEY_USE_INDICES;
  Result[5].DisplayName := SConfigUseIndicesDisplayName;
  Result[5].FieldType := 'boolean';
  Result[5].DefaultValue := 'true';
  Result[5].Description := SConfigUseIndicesDescription;
  Result[5].Required := False;
end;

function TAIAssociationFlowConfig.BuildPromptFromConfig(const ConfigValues: array of const): string;
var
  customInstructions: string;
  includeComments, useIndices: Boolean;
  serializedExamples: string;
  outputObject: string;
  I: Integer;
begin
  includeComments := False;
  useIndices := True;
  customInstructions := '';
  serializedExamples := '';
  
  I := 0;
  while I < Length(ConfigValues) do
  begin
    if (ConfigValues[I].VType = vtAnsiString) then
    begin
      if string(ConfigValues[I].VAnsiString) = AI_ASSOCIATION_CONFIG_KEY_CUSTOM_INSTRUCTIONS then
      begin
        if (I + 1 < Length(ConfigValues)) and (ConfigValues[I+1].VType = vtAnsiString) then
          customInstructions := Trim(string(ConfigValues[I+1].VAnsiString));
      end
      else if string(ConfigValues[I].VAnsiString) = AI_ASSOCIATION_CONFIG_KEY_INCLUDE_COMMENTS then
      begin
        if (I + 1 < Length(ConfigValues)) then
        begin
          case ConfigValues[I+1].VType of
            vtBoolean: includeComments := ConfigValues[I+1].VBoolean;
            vtAnsiString: includeComments := LowerCase(string(ConfigValues[I+1].VAnsiString)) = 'true';
          end;
        end;
      end
      else if string(ConfigValues[I].VAnsiString) = AI_ASSOCIATION_CONFIG_KEY_USE_INDICES then
      begin
        if I + 1 < Length(ConfigValues) then
          case ConfigValues[I+1].VType of
            vtBoolean: useIndices := ConfigValues[I+1].VBoolean;
            vtAnsiString: useIndices := StrToBoolDef(string(ConfigValues[I+1].VAnsiString), True);
          end;
      end
      else if string(ConfigValues[I].VAnsiString) = AI_ASSOCIATION_EXAMPLES_KEY then
      begin
        if (I + 1 < Length(ConfigValues)) and (ConfigValues[I+1].VType = vtAnsiString) then
          serializedExamples := string(ConfigValues[I+1].VAnsiString);
      end;
    end;
    Inc(I, 2);
  end;

  outputObject := '{' + LineEnding;
  if useIndices then
    outputObject := outputObject + INDEXED_DATA_EXAMPLE
  else
    outputObject := outputObject +
      '  "data": [["phrase_from_original", "phrase_from_translation"], ...]';
    
  if includeComments then
    outputObject := outputObject + ',' + LineEnding +
      '  "comments": "explanation of difficult associations"';

  outputObject := outputObject + LineEnding + '}';
  Result := BuildAssociationPromptSection(customInstructions,
    serializedExamples, outputObject, False, False, useIndices);
end;

function TAIAssociationFlowConfig.CreateFlowInstance(Context: IAIFlowContext): IAIVerseFlow;
begin
  Result := CreateConfiguredFlow(Context, False);
end;

function CreateCompletionAssociationFlow(Context: IAIFlowContext): IAIVerseFlow;
var
  Config: TAIAssociationFlowConfig;
begin
  Config := TAIAssociationFlowConfig.Create;
  try
    Result := Config.CreateConfiguredFlow(Context, True);
  finally
    Config.Free;
  end;
end;

function TAIAssociationFlowConfig.CreateConfiguredFlow(Context: IAIFlowContext;
  CompleteMissing: Boolean): IAIVerseFlow;
var
  customInstructions: string;
  includeComments, useIndices: Boolean;
  overrideEnabled: Boolean;
  overrideEnabledValue: string;
  providerOverride, modelOverride, apiKeyOverride: string;
  serializedExamples: string;
  flow: TAIAssociationFlow;
begin
  Result := nil;
  if not Assigned(Context) then
    raise Exception.Create('CreateFlowInstance: missing AI flow context');
  
  // Read configuration from project
  customInstructions := Context.GetProjectInfo(AI_ASSOCIATION_CONFIG_KEY_CUSTOM_INSTRUCTIONS);
  includeComments := LowerCase(Context.GetProjectInfo(AI_ASSOCIATION_CONFIG_KEY_INCLUDE_COMMENTS)) = 'true';
  useIndices := CompleteMissing or
    StrToBoolDef(Context.GetProjectInfo(AI_ASSOCIATION_CONFIG_KEY_USE_INDICES), True);
  providerOverride := Context.GetProjectInfo(AI_ASSOCIATION_CONFIG_KEY_PROVIDER);
  modelOverride := Context.GetProjectInfo(AI_ASSOCIATION_CONFIG_KEY_MODEL);
  apiKeyOverride := '';
  overrideEnabledValue := Trim(Context.GetProjectInfo(GetFlowOverrideEnabledConfigKey('association')));
  if overrideEnabledValue = '' then
    overrideEnabled := (Trim(providerOverride) <> '') or (Trim(modelOverride) <> '') or Context.HasCredential(acsAssociation)
  else
    overrideEnabled := SameText(overrideEnabledValue, 'true') or
      (overrideEnabledValue = '1') or SameText(overrideEnabledValue, 'yes');
  if overrideEnabled then
    apiKeyOverride := Context.ResolveCredential(acsAssociation)
  else
  begin
    providerOverride := '';
    modelOverride := '';
    apiKeyOverride := '';
  end;
  serializedExamples := Context.GetProjectInfo(AI_ASSOCIATION_EXAMPLES_KEY);
  
  // Build flow with constructed prompt
  flow := TAIAssociationFlow.Create(
    BuildPromptFromConfig([
      AI_ASSOCIATION_CONFIG_KEY_CUSTOM_INSTRUCTIONS, customInstructions,
      AI_ASSOCIATION_CONFIG_KEY_INCLUDE_COMMENTS, includeComments,
      AI_ASSOCIATION_CONFIG_KEY_USE_INDICES, useIndices,
      AI_ASSOCIATION_EXAMPLES_KEY, serializedExamples
    ]),
    includeComments,
    providerOverride,
    modelOverride,
    apiKeyOverride,
    useIndices
  );
  
  flow.FCompleteMissing := CompleteMissing;
  Result := flow;
end;

{ TAIAssociationFlow }

constructor TAIAssociationFlow.Create(const APrompt: string; AIncludeComments: Boolean;
  const AProvider, AModel, AApiKey: string; AUseIndices: Boolean);
begin
  inherited Create;
  FPrompt := APrompt;
  FUseIndices := AUseIndices;
  FIncludeComments := AIncludeComments;
  if FPrompt = '' then
    FPrompt := GetFlowConfigById('association').BuildPromptFromConfig([
      AI_ASSOCIATION_CONFIG_KEY_INCLUDE_COMMENTS, FIncludeComments,
      AI_ASSOCIATION_CONFIG_KEY_USE_INDICES, FUseIndices]);
  FProviderOverride := AProvider;
  FModelOverride := AModel;
  FApiKeyOverride := AApiKey;
end;

function TAIAssociationFlow.OutputFormat: TLLMOutputFormat;
begin
  Result := lofJSON;
end;

function TAIAssociationFlow.Name: string;
begin
  Result := 'association';
end;

function TAIAssociationFlow.ModelOverride: string;
begin
  Result := FModelOverride;
end;

function TAIAssociationFlow.ApiKeyOverride: string;
begin
  Result := FApiKeyOverride;
end;

function TAIAssociationFlow.ProviderOverride: string;
begin
  Result := FProviderOverride;
end;

function TAIAssociationFlow.UsesCompletionPrompt(Verse: TVerse): Boolean;
begin
  Result := FUseIndices and FCompleteMissing and Assigned(Verse) and Verse.HasAssociations;
end;

procedure TAIAssociationFlow.PrepareRequest(Verse: TVerse; out Messages: array of TLLMMessage);
const
  CompletionRules =
    'Keep all existing associations unchanged. Return only new pairs in "data". ' +
    'Use only the available IDs listed for each side. ' +
    'Return an empty "data" array if no further clear correspondence exists.';
begin
  // Legacy fixed-size support; expect length >=2
  if Length(Messages) >= 2 then
  begin
    Messages[0].Role := 'system';
    Messages[0].Content := FPrompt;
    Messages[1].Role := 'user';
    if FUseIndices then
    begin
      Messages[1].Content := 'Original: ' + IndexedVerseText(Verse) + LineEnding +
        'Translated: ' + IndexedVerseText(Verse.PairedVerse);
      if UsesCompletionPrompt(Verse) then
      begin
        Messages[0].Content := FPrompt + LineEnding + LineEnding + CompletionRules;
        Messages[1].Content := Messages[1].Content + LineEnding +
          IndexedCompletionContext(Verse);
      end;
    end
    else if Assigned(Verse.PairedVerse) then
      Messages[1].Content := Format('Original: "%s"\nTranslated: "%s"',[Verse.PlainText, Verse.PairedVerse.PlainText])
    else
      Messages[1].Content := Format('Original: "%s"\nTranslated: ""',[Verse.PlainText]);
    
    AIDebugLogFmt('[Association] PrepareRequest for verse: %s', [Verse.Reference]);
    AIDebugLogFmt('[Association] System prompt length: %d chars', [Length(Messages[0].Content)]);
    AIDebugLogFmt('[Association] User message: %s', [Messages[1].Content]);
  end;
end;

function TAIAssociationFlow.BuildMessages(Verse: TVerse): TLLMMessageArray;
begin
  Result := nil; // Initialize
  SetLength(Result, 2);
  PrepareRequest(Verse, Result);
end;

function TAIAssociationFlow.ParseResponse(const RawContent: string; Verse: TVerse): TAIFlowResult;
var
  AssocResult: TAssociationResult;
begin
  AIDebugLogFmt('[Association] ParseResponse - Raw content length: %d', [Length(RawContent)]);
  AIDebugLog('[Association] Raw JSON: ' + RawContent);
  
  Result := ParseAssociationJson(RawContent, FUseIndices);
  
  if Result is TAssociationResult then
  begin
    AssocResult := TAssociationResult(Result);
    if (AssocResult.ParseError = '') and (AssocResult.PairCount = 0) and
       Assigned(Verse) and not UsesCompletionPrompt(Verse) then
    begin
      if (Trim(Verse.Text) <> '') or
         (Assigned(Verse.PairedVerse) and
          (Trim(Verse.PairedVerse.Text) <> '')) then
        AssocResult.ParseError :=
          'A non-empty verse pair requires at least one valid association pair';
    end;
    
    // Explicitly clear comments if not enabled in configuration, 
    // even if the AI included them anyway
    if not FIncludeComments then
      AssocResult.Comments := '';

    AIDebugLogFmt('[Association] Parsed %d association pairs', [AssocResult.PairCount]);
    if AssocResult.Comments <> '' then
      AIDebugLogFmt('[Association] Comments: %s', [AssocResult.Comments]);
  end;
end;

function ApplyAssociationPairs(Association: TAssociationResult;
  Verse: TVerse): Integer;
begin
  Result := ApplyAssociationPairs(Association, Verse, False);
end;

function ApplyAssociationPairs(Association: TAssociationResult;
  Verse: TVerse; InterpretTargetAdditionMarkers: Boolean): Integer;
var
  I: Integer;
  OriginalTexts, TranslatedTexts: TStringList;
  Parser: TONTParser;
  ParsedSyntagms: TSyntagmList;
  OriginalSelectionCount, TranslatedSelectionCount: Integer;
  OriginalStyleRequirements, TranslatedStyleRequirements:
    TSyntagmStyleRequirementArray;
  TargetPairValid: Boolean;
  
  procedure CollectTexts(const Phrase: string; VerseOwner: TVerse;
    Texts: TStringList; InterpretAdditionMarkers: Boolean;
    out StyleRequirements: TSyntagmStyleRequirementArray;
    out PhraseValid: Boolean);
  var
    J, PreviousContentIndex, RequirementIndex: Integer;
    PhraseToParse, MarkupError: string;
    Markup: TAddedWordMarkup;
  begin
    SetLength(StyleRequirements, 0);
    PhraseValid := True;
    if Trim(Phrase) = '' then
      Exit;

    PhraseToParse := Phrase;
    if InterpretAdditionMarkers then
    begin
      if not TryParseAddedWordMarkup(Phrase, Markup, MarkupError) then
      begin
        PhraseValid := False;
        AIDebugLogFmt('[Association] Invalid target addition markers: %s',
          [MarkupError]);
        Exit;
      end;
      PhraseToParse := Markup.CanonicalText;
    end;

    Parser := TONTParser.Create(VerseOwner.TokenizerVersion);
    try
      ParsedSyntagms := Parser.ParseLine(PhraseToParse, VerseOwner);
      try
        for J := 0 to ParsedSyntagms.Count - 1 do
          case ParsedSyntagms[J].Kind of
            ONTTokenizer.skSyntagm:
            begin
              Texts.Add(ParsedSyntagms[J].Text);
              if InterpretAdditionMarkers then
              begin
                RequirementIndex := Length(StyleRequirements);
                SetLength(StyleRequirements, RequirementIndex + 1);
                if ParsedSyntagms[J].IsItalic then
                  StyleRequirements[RequirementIndex] := ssrItalic
                else
                  StyleRequirements[RequirementIndex] := ssrRegular;
              end;
            end;
            ONTTokenizer.skPunctuation:
            begin
              PreviousContentIndex := J - 1;
              while (PreviousContentIndex >= 0) and
                    (ParsedSyntagms[PreviousContentIndex].Kind in
                      [ONTTokenizer.skTag, ONTTokenizer.skMetadata]) do
                Dec(PreviousContentIndex);
              if (PreviousContentIndex >= 0) and
                 (ParsedSyntagms[PreviousContentIndex].Kind =
                   ONTTokenizer.skSyntagm) and
                 (Texts.Count > 0) and
                 AssociationApostropheCanAttach(Texts[Texts.Count - 1],
                   ParsedSyntagms[J].Text) then
                Texts[Texts.Count - 1] := Texts[Texts.Count - 1] +
                  ParsedSyntagms[J].Text;
            end;
          end;
      finally
        ParsedSyntagms.Free;
      end;
    finally
      Parser.Free;
    end;
  end;
begin
  Result := 0;
  if not Assigned(Association) then
    raise Exception.Create('ApplyAssociationPairs called with nil association result');
  if not Assigned(Verse) then
    raise Exception.Create('ApplyAssociationPairs called with nil Verse');
  if Verse.PairedVerse = nil then
    raise Exception.CreateFmt(
      'ApplyAssociationPairs: Verse has no paired verse. VerseRef=%s',
      [Verse.Reference]);

  Verse.ClearSelection;
  Verse.PairedVerse.ClearSelection;
  for I := 0 to High(Association.Pairs) do
  begin
    if (Trim(Association.Pairs[I].OriginalPhrase) = '') or
       (Trim(Association.Pairs[I].TranslatedPhrase) = '') then
      Continue;

    AIDebugLogFmt('[Association] Pair %d: "%s" <-> "%s"',
      [I, Association.Pairs[I].OriginalPhrase,
       Association.Pairs[I].TranslatedPhrase]);

    OriginalTexts := TStringList.Create;
    TranslatedTexts := TStringList.Create;
    try
      CollectTexts(Association.Pairs[I].OriginalPhrase, Verse, OriginalTexts,
        False, OriginalStyleRequirements, TargetPairValid);
      CollectTexts(Association.Pairs[I].TranslatedPhrase,
        Verse.PairedVerse, TranslatedTexts, InterpretTargetAdditionMarkers,
        TranslatedStyleRequirements, TargetPairValid);
      if not TargetPairValid then
        Continue;

      AIDebugLogVerboseFmt('[Association]   Original syntagms collected: %d',
        [OriginalTexts.Count]);
      AIDebugLogVerboseFmt('[Association]   Translated syntagms collected: %d',
        [TranslatedTexts.Count]);

      Verse.FindAndSelectSyntagms(OriginalTexts);
      Verse.PairedVerse.FindAndSelectSyntagms(TranslatedTexts,
        TranslatedStyleRequirements);

      OriginalSelectionCount := Verse.Selection.Count;
      TranslatedSelectionCount := Verse.PairedVerse.Selection.Count;

      AIDebugLogFmt(
        '[Association]   Selection counts: original=%d/%d, translated=%d/%d',
        [OriginalSelectionCount, OriginalTexts.Count,
         TranslatedSelectionCount, TranslatedTexts.Count]);

      if (OriginalSelectionCount = 0) or
         (TranslatedSelectionCount = 0) then
      begin
        AIDebugLogFmt(
          '[Association]   Skipping pair %d due to incomplete selection: "%s" <-> "%s"',
          [I, Association.Pairs[I].OriginalPhrase,
           Association.Pairs[I].TranslatedPhrase]);
        Continue;
      end;

      Verse.AssociateSyntagms;
      Inc(Result);
    finally
      OriginalTexts.Free;
      TranslatedTexts.Free;
      Verse.ClearSelection;
      Verse.PairedVerse.ClearSelection;
    end;
  end;

  Association.PairsXML := Verse.Pairs;
end;

procedure TAIAssociationFlow.ApplyResult(ResultObj: TAIFlowResult; Verse: TVerse);
var
  Assoc: TAssociationResult;
  OldPairs: string;
  AppliedPairCount: Integer;
begin
  if not (ResultObj is TAssociationResult) then
    raise Exception.Create('Association result is missing or has an unexpected type');
  if not Assigned(Verse) then
    raise Exception.Create('ApplyResult called with nil Verse');
  Assoc := TAssociationResult(ResultObj);
  if Assoc.ParseError <> '' then
    raise Exception.Create('Cannot apply an invalid association response: ' +
      Assoc.ParseError);
  if Verse.PairedVerse = nil then
    raise Exception.CreateFmt('ApplyResult: Verse has no paired verse. VerseRef=%s',
      [Verse.Reference]);

  AIDebugLogFmt('[Association] ApplyResult for verse: %s', [Verse.Reference]);
  AIDebugLogFmt('[Association] Processing %d pairs', [Assoc.PairCount]);
  OldPairs := Verse.Pairs;
  try
    if FUseIndices then
    begin
      AppliedPairCount := ApplyIndexedAssociations(Assoc.IndexedPairs, Verse);
      Assoc.PairsXML := Verse.Pairs;
      Assoc.SkippedAssociationCount := Assoc.ReceivedPairCount - AppliedPairCount;
      AIDebugLogFmt('[Association] Applied %d of %d proposed groups',
        [AppliedPairCount, Assoc.ReceivedPairCount]);
    end
    else
      AppliedPairCount := ApplyAssociationPairs(Assoc, Verse);
    if AppliedPairCount = 0 then
    begin
      if FCompleteMissing and (OldPairs <> '') then
        Exit;
      if (Trim(Verse.Text) <> '') or
         (Trim(Verse.PairedVerse.Text) <> '') or
         (Assoc.PairCount > 0) then
        raise Exception.Create('No association pair could be applied to the verse pair');
      Exit;
    end;

    Assoc.SetAcceptedPairs(Assoc.PairsXML);
    if FIncludeComments then
      Assoc.SetAcceptedComments(Assoc.Comments);
    AIDebugLogFmt('[Association] Associations complete. PairsXML length: %d chars',
      [Length(Assoc.PairsXML)]);
  except
    on E: Exception do
    begin
      Assoc.PairsXML := '';
      try
        if Verse.Pairs <> OldPairs then
          Verse.Pairs := OldPairs;
      except
        on RestoreError: Exception do
          AIDebugLogFmt('[Association] Failed to restore verse after error: %s',
            [RestoreError.Message]);
      end;
      AIDebugLogFmt('[Association] Exception in ApplyResult for verse %s: %s',
        [Verse.Reference, E.Message]);
      raise;
    end;
  end;
end;

function TAIAssociationFlow.RequiresIndividualClient: Boolean;
begin
  Result := False; // safe to share client if TBaseLLMClient is thread-safe per call
end;

end.
