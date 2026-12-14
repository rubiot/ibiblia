unit ai_generation_transport_test;

{$mode objfpc}{$H+}

interface

uses Classes, SysUtils, fpcunit, testregistry, fpjson, llmclient, ai_providers,
  ai_flows, Verse;

type
  TAIGenerationTransportTests = class(TTestCase)
  private
    procedure ApplyPlanFixture(const Flow: IAIVerseFlow; Source: TVerse;
      const PromptFragment, Reply, ExpectedPairs: string; const ExpectedText: string = '');
  published
    procedure ChatGPTAssociatesRepeatedWordsAndCompletesMissingPairs;
    procedure ChatGPTTranslatesWithAndWithoutAssociations;
    procedure ChatGPTDiscardsAResponseFromAnEarlierSession;
    procedure ResponsesReadsOnlyCompletedAssistantTextAndUsage;
    procedure ChatFormatFollowsFlowAndModelCapabilities;
    procedure FastResponseUsesOpenAIProtocolForLunaAndTerra;
    procedure FastResponseDisablesThinkingForDeepSeekFlash;
    procedure CatalogCapabilitiesHonorLocalSettingsAndProvider;
    procedure CatalogEffortUsesOnlySupportedControls;
    procedure AssociationEffortsFollowTheProviderAndCatalog;
    procedure OpenAIEffortOverridesFastResponseUntilReset;
    procedure ChatGPTEffortPreservesPlanRequest;
    procedure DeepSeekEffortRequiresThinkingAndRejectsUnsupportedValues;
    procedure GeminiEffortUsesLevelOrBudget;
    procedure GeminiPreservesRolesAndReadsVisibleParts;
    procedure CustomRoutesKeepTheirConfiguredProtocolAndHost;
    procedure IncompleteRefusedOrEmptyOutputCannotBeApplied;
    procedure UsageSurvivesRejectedOutputsAndResetsOnNextRequest;
    procedure ReadsProviderSpecificCacheAndThinkingUsage;
    procedure OnlyOpenRouterBaseURLCanReportCreditCosts;
    procedure PartialAndZeroTokenReportsAreDistinct;
    procedure FlowsDeclareExpectedFormat;
    procedure RemotePlaintextIsRejectedBeforeNetwork;
  end;

implementation

uses jsonparser, ai_provider_http, ai_translation_flow, ai_association_flow,
  ai_chatgpt_responses, ai_flow_config, ai_chatgpt_session, ai_credential_store,
  ai_effective_settings, ai_models_dev;

type
  TFixtureClient = class(TProviderLLMClient)
  protected
    function SendChatGPTRequest(const Body: string): TJSONObject; override;
  public
    URL, Reply: string;
    SignOutDuringRequest: Boolean;
    Request: TJSONObject;
    destructor Destroy; override;
    function HttpPostJson(const Target, Body: string; const ExtraHeaders: array of string): string; override;
  end;

destructor TFixtureClient.Destroy;
begin
  Request.Free;
  inherited Destroy;
end;

function TFixtureClient.HttpPostJson(const Target, Body: string; const ExtraHeaders: array of string): string;
begin
  URL := Target;
  FreeAndNil(Request);
  Request := TJSONObject(GetJSON(Body));
  Result := Reply;
end;

function TFixtureClient.SendChatGPTRequest(const Body: string): TJSONObject;
var Stream: TChatGPTResponseStream; Part: TJSONObject;
begin
  FreeAndNil(Request);
  Request := TJSONObject(GetJSON(Body));
  Stream := TChatGPTResponseStream.Create;
  Part := TJSONObject.Create(['type','output_text','text',Reply]);
  try
    Stream.Feed('data: {"type":"response.output_text.delta","delta":"partial"}'#10#10);
    Stream.Feed('event: response.completed'#10'data: {"type":"response.completed",'+
      '"response":{"status":"completed","usage":{"input_tokens":21,"output_tokens":5},'+
      '"output":[{"type":"message","role":"assistant","content":['+Part.AsJSON+']}]}}'#10#10);
    Result := Stream.TakeCompleted;
    if SignOutDuringRequest then ClearChatGPTSession;
  finally
    Part.Free;
    Stream.Free;
  end;
end;

function MakeClient(const ProviderID: string; Responses, NativeJSON: Boolean;
  const Model: string = 'fixture'): TFixtureClient;
var Def: TAIProviderDefinition;
begin
  if not TryBuiltinAIProvider(ProviderID,Def) then
    raise EArgumentException.Create('Test requires a built-in provider');
  Result := TFixtureClient.CreateForProvider(Def,Model,'',Responses,NativeJSON,30);
end;

procedure TAIGenerationTransportTests.ChatGPTDiscardsAResponseFromAnEarlierSession;
var Client: TFixtureClient; Messages: array[0..0] of TLLMMessage;
begin
  Client := MakeClient(ChatGPTProviderId,True,False);
  try
    Client.SignOutDuringRequest := True;
    Client.Reply := 'stale answer';
    Messages[0].Role := 'user';
    Messages[0].Content := 'synthetic text';
    try
      Client.Generate(Messages,lofText);
      Fail('An earlier account must not contribute a result.');
    except
      on E: EAICredentialError do AssertTrue(E.Message <> '');
    end;
  finally
    Client.Free;
  end;
end;

procedure TAIGenerationTransportTests.ApplyPlanFixture(const Flow: IAIVerseFlow;
  Source: TVerse; const PromptFragment, Reply, ExpectedPairs, ExpectedText: string);
var Client: TFixtureClient; Response: TLLMResponse; Parsed: TAIFlowResult;
    Messages: TLLMMessageArray; Inputs: TJSONArray;
begin
  Client := MakeClient(ChatGPTProviderId,True,True);
  try
    Client.Reply := Reply;
    Messages := Flow.BuildMessages(Source);
    Response := Client.Generate(Messages,Flow.OutputFormat);
    AssertEquals('',Client.URL);
    AssertTrue(Client.Request.Get('stream',False));
    AssertFalse(Client.Request.Get('store',True));
    Inputs := Client.Request.Arrays['input'];
    AssertEquals('developer',Inputs.Objects[0].Get('role',''));
    AssertTrue(Pos(PromptFragment,Inputs.Objects[1].Get('content','')) > 0);
    AssertEquals(Reply,Response.Content);
    AssertEquals(26,Response.Usage.TotalTokens);
    AssertEquals(26,Client.LastUsage.TotalTokens);
    Parsed := Flow.ParseResponse(Response.Content,Source);
    try
      AssertEquals('',Parsed.ParseError);
      Flow.ApplyResult(Parsed,Source);
      AssertEquals(ExpectedPairs,Parsed.AcceptedPairs);
      AssertEquals(ExpectedPairs,Source.Pairs);
      if ExpectedText <> '' then AssertEquals(ExpectedText,Parsed.AcceptedDestinationText);
    finally
      Parsed.Free;
    end;
  finally
    Client.Free;
  end;
end;

procedure TAIGenerationTransportTests.ChatGPTAssociatesRepeatedWordsAndCompletesMissingPairs;
var Source, Destination: TVerse;
begin
  Source := TVerse.Create;
  Destination := TVerse.Create;
  try
    Source.Text := 'word was word';
    Destination.Text := 'palavra era palavra';
    Source.PairedVerse := Destination;
    Destination.PairedVerse := Source;
    ApplyPlanFixture(TAIAssociationFlow.Create,Source,'[1]word [2]was [3]word',
      '{"data":[[[3],[1]],[[1],[3]]]}','<par a="0" b="4"><par a="4" b="0">');
    ApplyPlanFixture(CreateCompletionAssociationFlow(CreateAIFlowContext(nil)),Source,
      'Available original IDs: [2]','{"data":[[[1],[1]],[[2],[2]]]}',
      '<par a="0" b="4"><par a="2" b="2"><par a="4" b="0">');
  finally
    Source.PairedVerse := nil;
    Destination.PairedVerse := nil;
    Destination.Free;
    Source.Free;
  end;
end;

procedure TAIGenerationTransportTests.ChatGPTTranslatesWithAndWithoutAssociations;
var Source, Destination: TVerse; Prompt: string;
begin
  Source := TVerse.Create;
  Destination := TVerse.Create;
  try
    Source.Text := 'living water';
    Source.PairedVerse := Destination;
    Destination.PairedVerse := Source;
    ApplyPlanFixture(TAITranslationFlow.Create,Source,'living water','agua viva','','agua viva');
    AssertEquals('Plain translation remains a proposal','',Destination.Text);
    Prompt := GetFlowConfigById('translation').BuildPromptFromConfig([
      AI_TRANSLATION_CONFIG_KEY_INCLUDE_ASSOCIATIONS,True]);
    ApplyPlanFixture(TAITranslationFlow.Create(Prompt,False,True),Source,'living water',
      '{"translation":"agua viva","data":[["living","viva"],["water","agua"]]}',
      '<par a="0" b="2"><par a="2" b="0">','agua viva');
  finally
    Source.PairedVerse := nil;
    Destination.PairedVerse := nil;
    Destination.Free;
    Source.Free;
  end;
end;

function Input: TLLMMessageArray;
begin
  SetLength(Result,3);
  Result[0].Role := 'system'; Result[0].Content := 'Return JSON when asked.';
  Result[1].Role := 'assistant'; Result[1].Content := 'A previous answer';
  Result[2].Role := 'user'; Result[2].Content := 'Translate this verse';
end;

const
  CHAT_REPLY = '{"choices":[{"message":{"content":"rio","reasoning_content":"separate"}}],"usage":{"prompt_tokens":5,"completion_tokens":2}}';
  RESPONSES_REPLY = '{"object":"response","status":"completed","error":null,"incomplete_details":null,"output":[{"type":"reasoning"},'+
    '{"type":"message","role":"assistant","phase":"commentary","content":[{"type":"output_text","text":"I will translate."}]},'+
    '{"type":"message","role":"assistant","phase":"final_answer","content":[{"type":"output_text","text":"r"},{"type":"output_text","text":"io"}]}],'+
    '"usage":{"input_tokens":4,"output_tokens":3,"total_tokens":7}}';

procedure TAIGenerationTransportTests.ResponsesReadsOnlyCompletedAssistantTextAndUsage;
var Client: TFixtureClient; R: TLLMResponse;
begin
  Client := MakeClient('OpenAI',True,True);
  try
    Client.Reply := RESPONSES_REPLY;
    R := Client.Generate(Input,lofJSON);
    AssertEquals('https://api.openai.com/v1/responses',Client.URL);
    AssertEquals('rio',R.Content);
    AssertEquals(4,R.Usage.PromptTokens);
    AssertEquals(3,R.Usage.CompletionTokens);
    AssertEquals(7,R.Usage.TotalTokens);
    AssertFalse(Client.Request.Get('store',True));
    AssertNull(Client.Request.Find('messages'));
    AssertEquals('assistant',Client.Request.Arrays['input'].Objects[1].Get('role',''));
    AssertEquals('json_object',Client.Request.Objects['text'].Objects['format'].Get('type',''));
    Client.Generate(Input,lofText);
    AssertNull(Client.Request.Find('text'));
    Client.Reply := '{"status":"completed","output":[{"type":"message","role":"assistant",'+
      '"content":[{"type":"output_text","text":"legacy"}]}]}';
    R := Client.Generate(Input,lofText);
    AssertEquals('legacy',R.Content);
  finally Client.Free end;
end;

procedure TAIGenerationTransportTests.ChatFormatFollowsFlowAndModelCapabilities;
const Providers: array[0..1] of string = ('OpenAI','DeepSeek');
var Provider: string; Native: Boolean; Client: TFixtureClient; R: TLLMResponse;
begin
  for Provider in Providers do
    for Native := False to True do
    begin
      Client := MakeClient(Provider,False,Native);
      try
        Client.Reply := CHAT_REPLY;
        R := Client.Generate(Input,lofText);
        if Provider = 'OpenAI' then AssertEquals('https://api.openai.com/v1/chat/completions',Client.URL)
        else AssertEquals('https://api.deepseek.com/chat/completions',Client.URL);
        AssertEquals('rio',R.Content);
        AssertEquals(7,R.Usage.TotalTokens);
        AssertNull(Client.Request.Find('response_format'));
        Client.Generate(Input,lofJSON);
        AssertEquals(Native,Client.Request.Find('response_format') <> nil);
        AssertEquals('assistant',Client.Request.Arrays['messages'].Objects[1].Get('role',''));
      finally Client.Free end;
    end;
end;

procedure TAIGenerationTransportTests.FastResponseUsesOpenAIProtocolForLunaAndTerra;
const Models: array[0..1] of string = ('gpt-6-luna','gpt-6.1-terra');
var Model: string; Responses: Boolean; Client: TFixtureClient;
begin
  for Model in Models do
    for Responses := False to True do
    begin
      Client := MakeClient('OpenAI',Responses,GetModelInfo(Model).SupportsStructOutput,Model);
      try
        if Responses then Client.Reply := RESPONSES_REPLY else Client.Reply := CHAT_REPLY;
        Client.PreferFastResponse := True;
        Client.Generate(Input,lofJSON);
        if Responses then
        begin
          AssertEquals('none',Client.Request.Objects['reasoning'].Get('effort',''));
          AssertNull(Client.Request.Find('reasoning_effort'));
          AssertEquals('json_object',Client.Request.Objects['text'].Objects['format'].Get('type',''));
        end
        else
        begin
          AssertEquals('none',Client.Request.Get('reasoning_effort',''));
          AssertNull(Client.Request.Find('reasoning'));
          AssertEquals('json_object',Client.Request.Objects['response_format'].Get('type',''));
        end;
        Client.PreferFastResponse := False;
        Client.Generate(Input,lofJSON);
        AssertNull(Client.Request.Find('reasoning'));
        AssertNull(Client.Request.Find('reasoning_effort'));
      finally Client.Free end;
    end;
end;

procedure TAIGenerationTransportTests.FastResponseDisablesThinkingForDeepSeekFlash;
var Client: TFixtureClient;
begin
  Client := MakeClient('DeepSeek',False,True,'deepseek-flash');
  try
    Client.Reply := CHAT_REPLY;
    Client.PreferFastResponse := True;
    Client.Generate(Input,lofJSON);
    AssertEquals('disabled',Client.Request.Objects['thinking'].Get('type',''));
    AssertEquals('json_object',Client.Request.Objects['response_format'].Get('type',''));
    Client.PreferFastResponse := False;
    Client.Generate(Input,lofJSON);
    AssertNull(Client.Request.Find('thinking'));
  finally Client.Free end;
end;

procedure TAIGenerationTransportTests.CatalogCapabilitiesHonorLocalSettingsAndProvider;
var Base, Candidate: TAIResolvedConnection; Choices: TStringList;
begin
  Base := Default(TAIResolvedConnection);
  Base.Provider := 'OpenAI';
  AssertTrue(TryBuiltinAIProvider(Base.Provider, Base.Definition));
  Candidate := ConnectionForModel(Base, 'gpt-5.4-mini');
  AssertTrue(Candidate.UseNativeJSON);
  AssertTrue(Candidate.UseResponses);
  // The local registry explicitly disables JSON mode on these models.
  Candidate := ConnectionForModel(Base, 'gpt-6-astra');
  AssertFalse(Candidate.UseNativeJSON);
  AssertFalse(GetModelInfo('OpenAI', 'gpt-6-sol').SupportsStructOutput);
  AssertTrue(GetModelInfo('Google', 'gemini-3.8-flash').SupportsStructOutput);
  AssertFalse(GetModelInfo('OpenAI', 'gemini-3.8-flash').SupportsStructOutput);
  AssertFalse(GetModelInfo('DeepSeek', 'gpt-6-luna').SupportsStructOutput);
  AssertFalse(GetModelInfo('OpenAI', 'gpt-5.4-mini-alias').SupportsStructOutput);
  AssertFalse(GetModelInfo(ChatGPTProviderId, 'gpt-6-luna').SupportsStructOutput);
  AssertFalse(GetModelInfo('custom-fixture', 'gpt-5.4-mini').SupportsStructOutput);
  Choices := TStringList.Create;
  try
    FillSupportedModelNames(Choices, 'OpenAI');
    AssertEquals(-1, Choices.IndexOf('gpt-5.4-mini'));
  finally
    Choices.Free;
  end;
  {$IFDEF FPCUNIT}
  SetModelsDevTestPaths(ExtractFilePath(ParamStr(0)) + 'missing-modelsdev', '');
  try
    AssertFalse(GetModelInfo('OpenAI', 'gpt-5.4-mini').SupportsStructOutput);
    AssertEquals('default', FastResponseEffort('OpenAI', 'gpt-5.4-mini'));
    AssertEquals('none', FastResponseEffort('OpenAI', 'gpt-6-luna'));
    AssertEquals('none', FastResponseEffort('OpenAI', 'gpt-6.1-terra'));
    AssertEquals('disabled', FastResponseEffort('DeepSeek', 'deepseek-flash'));
    AssertFalse(SupportsAssociationEffort('OpenAI', 'gpt-6-luna', 'medium'));
    AssertFalse(SupportsAssociationEffort(ChatGPTProviderId, 'gpt-6-luna', 'none'));
    AssertTrue(SupportsAssociationEffort('OpenAI', 'gpt-6-luna', 'none'));
  finally
    SetModelsDevTestPaths('', '');
  end;
  {$ENDIF}
end;

procedure TAIGenerationTransportTests.CatalogEffortUsesOnlySupportedControls;
var Client: TFixtureClient;
begin
  AssertEquals('default', FastResponseEffort('OpenAI', 'gpt-6-astra'));
  AssertEquals('default', FastResponseEffort('OpenAI', 'gpt-5.4-mini-alias'));
  AssertEquals('default', FastResponseEffort('Google', 'gemini-3.8-flash'));
  AssertEquals('default', FastResponseEffort('DeepSeek', 'gpt-6-luna'));
  AssertEquals('default', FastResponseEffort('custom-fixture', 'gpt-5.4-mini'));
  AssertEquals('default', FastResponseEffort(ChatGPTProviderId, 'gpt-6-luna'));
  Client := MakeClient('OpenAI', True, True, 'gpt-5.4-mini');
  try
    Client.Reply := RESPONSES_REPLY;
    Client.PreferFastResponse := True;
    Client.Generate(Input, lofJSON);
    AssertEquals('none', Client.Request.Objects['reasoning'].Get('effort', ''));
    AssertNull(Client.Request.Find('service_tier'));
    AssertNull(Client.Request.Find('thinking'));
    Client.PreferFastResponse := False;
    Client.Generate(Input, lofText);
    AssertNull(Client.Request.Find('reasoning'));
  finally
    Client.Free;
  end;
  Client := MakeClient('DeepSeek', False, True, 'deepseek-v4-pro');
  try
    Client.Reply := CHAT_REPLY;
    Client.PreferFastResponse := True;
    Client.Generate(Input, lofJSON);
    AssertEquals('disabled', Client.Request.Objects['thinking'].Get('type', ''));
    AssertNull(Client.Request.Find('reasoning_effort'));
    AssertNull(Client.Request.Find('service_tier'));
  finally
    Client.Free;
  end;
end;

procedure TAIGenerationTransportTests.AssociationEffortsFollowTheProviderAndCatalog;
  procedure CheckLevels(const Provider, Model: string; const Expected: array of string);
  var Actual: TReasoningEfforts; I: Integer;
  begin
    Actual := AssociationEfforts(Provider, Model);
    AssertEquals(Model, Length(Expected), Length(Actual));
    for I := 0 to High(Expected) do AssertEquals(Model, Expected[I], Actual[I]);
    AssertTrue(SupportsAssociationEffort(Provider, Model, 'default'));
  end;
begin
  CheckLevels('OpenAI', 'gpt-6-luna', ['none','low','medium','high','xhigh','max']);
  CheckLevels(ChatGPTProviderId, 'gpt-6.1-terra', ['none','low','medium','high','xhigh','max']);
  CheckLevels('OpenAI', 'gpt-6-astra', ['low','medium','high','xhigh','max']);
  CheckLevels('DeepSeek', 'deepseek-flash', ['disabled','low','high','max']);
  CheckLevels('Google', 'gemini-3.6-flash', ['minimal','low','medium','high']);
  CheckLevels('Google', 'gemini-3.8-flash', ['low','medium','high']);
  CheckLevels('Google', 'gemini-2.5-flash-lite', ['disabled','auto']);
  CheckLevels('Google', 'gemini-2.5-pro', ['default']);
  CheckLevels('OpenAI', 'gpt-6-luna-alias', ['default']);
  CheckLevels('custom-fixture', 'gpt-6-luna', ['default']);
  AssertFalse(SupportsAssociationEffort('OpenAI', 'gpt-6-astra', 'none'));
  AssertFalse(SupportsAssociationEffort('DeepSeek', 'deepseek-flash', 'medium'));
end;

procedure TAIGenerationTransportTests.OpenAIEffortOverridesFastResponseUntilReset;
var Client: TFixtureClient; Responses: Boolean;
begin
  for Responses := False to True do
  begin
    Client := MakeClient('OpenAI', Responses, True, 'gpt-6-luna');
    try
      if Responses then Client.Reply := RESPONSES_REPLY else Client.Reply := CHAT_REPLY;
      Client.PreferFastResponse := True;
      Client.ReasoningEffort := 'high';
      Client.Generate(Input, lofJSON);
      if Responses then
      begin
        AssertEquals('high', Client.Request.Objects['reasoning'].Get('effort', ''));
        AssertNull(Client.Request.Find('reasoning_effort'));
      end
      else
      begin
        AssertEquals('high', Client.Request.Get('reasoning_effort', ''));
        AssertNull(Client.Request.Find('reasoning'));
      end;
      AssertNull(Client.Request.Find('service_tier'));
      Client.ReasoningEffort := 'default';
      Client.Generate(Input, lofJSON);
      AssertNull(Client.Request.Find('reasoning_effort'));
      AssertNull(Client.Request.Find('reasoning'));
      Client.ReasoningEffort := '';
      Client.Generate(Input, lofJSON);
      if Responses then AssertEquals('none', Client.Request.Objects['reasoning'].Get('effort', ''))
      else AssertEquals('none', Client.Request.Get('reasoning_effort', ''));
    finally Client.Free end;
  end;
end;

procedure TAIGenerationTransportTests.ChatGPTEffortPreservesPlanRequest;
var Client: TFixtureClient;
begin
  Client := MakeClient(ChatGPTProviderId, True, False, 'gpt-6.1-terra');
  try
    Client.Reply := 'ok';
    Client.ReasoningEffort := 'high';
    Client.Generate(Input, lofJSON);
    AssertEquals('high', Client.Request.Objects['reasoning'].Get('effort', ''));
    AssertNull(Client.Request.Find('service_tier'));
    AssertTrue(Client.Request.Get('stream', False));
    AssertFalse(Client.Request.Get('store', True));
    Client.ReasoningEffort := 'none';
    Client.Generate(Input, lofJSON);
    AssertEquals('none', Client.Request.Objects['reasoning'].Get('effort', ''));
    Client.ReasoningEffort := '';
    Client.PreferFastResponse := True;
    Client.Generate(Input, lofJSON);
    AssertNull(Client.Request.Find('reasoning'));
  finally Client.Free end;
end;

procedure TAIGenerationTransportTests.DeepSeekEffortRequiresThinkingAndRejectsUnsupportedValues;
var Client: TFixtureClient;
begin
  Client := MakeClient('DeepSeek', False, True, 'deepseek-flash');
  try
    Client.Reply := CHAT_REPLY;
    Client.ReasoningEffort := 'medium';
    try
      Client.Generate(Input, lofJSON);
      Fail('An unsupported effort must not silently use another level.');
    except on E: EArgumentException do AssertTrue(E.Message <> '') end;
    AssertNull(Client.Request);
    Client.PreferFastResponse := True;
    Client.ReasoningEffort := 'max';
    Client.Generate(Input, lofJSON);
    AssertEquals('enabled', Client.Request.Objects['thinking'].Get('type', ''));
    AssertEquals('max', Client.Request.Get('reasoning_effort', ''));
    AssertNull(Client.Request.Find('service_tier'));
    Client.ReasoningEffort := 'disabled';
    Client.Generate(Input, lofJSON);
    AssertEquals('disabled', Client.Request.Objects['thinking'].Get('type', ''));
    AssertNull(Client.Request.Find('reasoning_effort'));
  finally Client.Free end;
end;

procedure TAIGenerationTransportTests.GeminiEffortUsesLevelOrBudget;
const Reply = '{"candidates":[{"content":{"parts":[{"text":"ok"}]}}]}';
var Client: TFixtureClient; Config, Thinking: TJSONObject;
begin
  Client := MakeClient('Google', False, True, 'gemini-3.6-flash');
  try
    Client.Reply := Reply;
    Client.ReasoningEffort := 'high';
    Client.Generate(Input, lofJSON);
    Config := Client.Request.Objects['generationConfig'];
    AssertEquals('application/json', Config.Get('responseMimeType', ''));
    Thinking := Config.Objects['thinkingConfig'];
    AssertEquals('high', Thinking.Get('thinkingLevel', ''));
    AssertNull(Thinking.Find('thinkingBudget'));
    Client.ReasoningEffort := 'default';
    Client.Generate(Input, lofText);
    AssertNull(Client.Request.Find('generationConfig'));
  finally Client.Free end;
  Client := MakeClient('Google', False, False, 'gemini-2.5-flash-lite');
  try
    Client.Reply := Reply;
    Client.ReasoningEffort := 'disabled';
    Client.Generate(Input, lofJSON);
    Config := Client.Request.Objects['generationConfig'];
    AssertNull(Config.Find('responseMimeType'));
    Thinking := Config.Objects['thinkingConfig'];
    AssertEquals(0, Thinking.Get('thinkingBudget', 42));
    AssertNull(Thinking.Find('thinkingLevel'));
    Client.ReasoningEffort := 'auto';
    Client.Generate(Input, lofJSON);
    Thinking := Client.Request.Objects['generationConfig'].Objects['thinkingConfig'];
    AssertEquals(-1, Thinking.Get('thinkingBudget', 42));
    AssertNull(Thinking.Find('thinkingLevel'));
  finally Client.Free end;
end;

procedure TAIGenerationTransportTests.GeminiPreservesRolesAndReadsVisibleParts;
var Client: TFixtureClient; R: TLLMResponse;
begin
  Client := MakeClient('Google',False,True);
  try
    Client.Reply := '{"candidates":[{"content":{"parts":[{"thought":true,"text":"private"},'+
      '{"text":"r"},{"text":"io"}]}}],"usageMetadata":{"promptTokenCount":8,"candidatesTokenCount":3,"thoughtsTokenCount":3,"totalTokenCount":14}}';
    R := Client.Generate(Input,lofText);
    AssertEquals('https://generativelanguage.googleapis.com/v1beta/models/fixture:generateContent',Client.URL);
    AssertEquals('rio',R.Content);
    AssertEquals(6,R.Usage.CompletionTokens);
    AssertEquals(14,R.Usage.TotalTokens);
    AssertNull(Client.Request.Find('generationConfig'));
    AssertEquals('Return JSON when asked.',Client.Request.Objects['systemInstruction'].Arrays['parts'].Objects[0].Get('text',''));
    AssertEquals('model',Client.Request.Arrays['contents'].Objects[0].Get('role',''));
    AssertEquals('user',Client.Request.Arrays['contents'].Objects[1].Get('role',''));
    Client.Generate(Input,lofJSON);
    AssertEquals('application/json',Client.Request.Objects['generationConfig'].Get('responseMimeType',''));
  finally Client.Free end;
end;

procedure TAIGenerationTransportTests.CustomRoutesKeepTheirConfiguredProtocolAndHost;
var Def: TAIProviderDefinition; Client: TFixtureClient; Protocol: TAIProviderProtocol;
begin
  for Protocol := appOpenAIChat to appOpenAIResponses do
  begin
    Def := Default(TAIProviderDefinition);
    Def.Id := 'custom-fixture'; Def.BaseURL := 'http://127.0.0.1:9977/fixture/v1/';
    Def.Protocol := Protocol;
    Client := TFixtureClient.CreateForProvider(Def,'gpt-6-luna','',False,True,200);
    try
      if Protocol = appOpenAIChat then Client.Reply := CHAT_REPLY else Client.Reply := RESPONSES_REPLY;
      Client.PreferFastResponse := True;
      Client.ReasoningEffort := 'high';
      Client.Generate(Input,lofText);
      AssertNull(Client.Request.Find('reasoning'));
      AssertNull(Client.Request.Find('reasoning_effort'));
      AssertNull(Client.Request.Find('thinking'));
      if Protocol = appOpenAIChat then AssertEquals('http://127.0.0.1:9977/fixture/v1/chat/completions',Client.URL)
      else AssertEquals('http://127.0.0.1:9977/fixture/v1/responses',Client.URL);
      AssertEquals(Def.Id,Client.Provider);
    finally Client.Free end;
  end;
end;

procedure TAIGenerationTransportTests.IncompleteRefusedOrEmptyOutputCannotBeApplied;
const Replies: array[0..4] of string = (
  '{"status":"incomplete","output":[{"type":"message","content":[{"type":"output_text","text":"partial"}]}]}',
  '{"status":"completed","output":[{"type":"message","content":[{"type":"refusal","refusal":"no"}]}]}',
  '{"error":{"message":"private contents"}}','{}','invalid private contents');
var Client: TFixtureClient; Reply: string;
begin
  Client := MakeClient('OpenAI',True,True);
  try
    for Reply in Replies do
    begin
      Client.Reply := Reply;
      try
        Client.Generate(Input,lofText);
        Fail('Invalid response should fail');
      except on E: EConvertError do AssertEquals(0,Pos('private contents',E.Message)) end;
    end;
  finally Client.Free end;
end;

procedure TAIGenerationTransportTests.UsageSurvivesRejectedOutputsAndResetsOnNextRequest;
var Client: TFixtureClient; R: TLLMResponse;
begin
  Client := MakeClient('OpenAI', True, True);
  try
    Client.Reply := '{"status":"incomplete","usage":{"input_tokens":24,"output_tokens":7,' +
      '"input_tokens_details":{"cached_tokens":16,"cache_write_tokens":4},' +
      '"output_tokens_details":{"reasoning_tokens":5}}}';
    try
      Client.Generate(Input, lofText);
      Fail('Incomplete response must fail');
    except on E: EConvertError do AssertEquals(31, Client.LastUsage.TotalTokens) end;
    AssertEquals(16, Client.LastUsage.CachedTokens);
    AssertEquals(4, Client.LastUsage.CacheWriteTokens);
    AssertEquals(7, Client.LastUsage.CompletionTokens);
    AssertTrue(Client.LastUsage.RequestUTC > 0);
    Client.Reply := '{"usage":{"input_tokens":9,"output_tokens":0}}';
    try
      Client.Generate(Input, lofText);
      Fail('Empty response must fail');
    except on E: EConvertError do AssertEquals(9, Client.LastUsage.TotalTokens) end;
    AssertEquals(0, Client.LastUsage.CachedTokens);
    Client.Reply := '{"output":[{"type":"message","content":[{"type":"output_text","text":"ok"}]}]}';
    R := Client.Generate(Input, lofText);
    AssertFalse(R.Usage.TotalKnown);
    AssertEquals(0, Client.LastUsage.TotalTokens);
  finally Client.Free end;
end;

procedure TAIGenerationTransportTests.ReadsProviderSpecificCacheAndThinkingUsage;
var Client: TFixtureClient; R: TLLMResponse;
begin
  Client := MakeClient('DeepSeek', False, True);
  try
    Client.Reply := '{"choices":[{"message":{"content":"ok"}}],"usage":{"prompt_tokens":88,' +
      '"completion_tokens":12,"prompt_cache_hit_tokens":75,"prompt_cache_miss_tokens":13}}';
    R := Client.Generate(Input, lofJSON);
    AssertEquals(75, R.Usage.CachedTokens);
    AssertEquals(100, R.Usage.TotalTokens);
  finally Client.Free end;
  Client := MakeClient('Google', False, True);
  try
    Client.Reply := '{"candidates":[{"content":{"parts":[{"text":"ok"}]}}],"usageMetadata":' +
      '{"promptTokenCount":100,"cachedContentTokenCount":50,"candidatesTokenCount":2,"thoughtsTokenCount":17}}';
    R := Client.Generate(Input, lofJSON);
    AssertEquals(50, R.Usage.CachedTokens);
    AssertEquals(19, R.Usage.CompletionTokens);
    AssertEquals(119, R.Usage.TotalTokens);
  finally Client.Free end;
end;

procedure TAIGenerationTransportTests.OnlyOpenRouterBaseURLCanReportCreditCosts;
const Hosts: array[0..1] of string = ('https://openrouter.ai/api/v1/', 'https://example.invalid/openrouter.ai/api/v1');
var Def: TAIProviderDefinition; Client: TFixtureClient; R: TLLMResponse; I: Integer;
begin
  for I := Low(Hosts) to High(Hosts) do
  begin
    Def := Default(TAIProviderDefinition);
    Def.BaseURL := Hosts[I];
    Def.Protocol := appOpenAIChat;
    Client := TFixtureClient.CreateForProvider(Def, 'fixture', '', False, True, 200);
    try
      Client.Reply := '{"choices":[{"message":{"content":"ok"}}],"usage":{"cost":0.000031}}';
      R := Client.Generate(Input, lofText);
      AssertEquals(I = 0, R.Usage.CostKnown);
      if I = 0 then AssertEquals(0.000031, R.Usage.CostUSD, 1e-12);
    finally Client.Free end;
  end;
end;

procedure TAIGenerationTransportTests.PartialAndZeroTokenReportsAreDistinct;
var Client: TFixtureClient; R: TLLMResponse;
begin
  Client := MakeClient('OpenAI', False, True);
  try
    Client.Reply := '{"choices":[{"message":{"content":"ok"}}],"usage":{"prompt_tokens":33}}';
    R := Client.Generate(Input, lofJSON);
    AssertTrue(R.Usage.PromptKnown);
    AssertFalse(R.Usage.CompletionKnown);
    AssertFalse(R.Usage.TotalKnown);
    Client.Reply := '{"choices":[{"message":{"content":"ok"}}],"usage":{"prompt_tokens":0,"completion_tokens":0}}';
    R := Client.Generate(Input, lofJSON);
    AssertTrue(R.Usage.PromptKnown and R.Usage.CompletionKnown and R.Usage.TotalKnown);
    AssertEquals(0, R.Usage.TotalTokens);
  finally Client.Free end;
end;

procedure TAIGenerationTransportTests.FlowsDeclareExpectedFormat;
var Flow: IAIVerseFlow;
begin
  Flow := TAIAssociationFlow.Create;
  AssertTrue(Flow.OutputFormat = lofJSON);
  Flow := TAITranslationFlow.Create;
  AssertTrue(Flow.OutputFormat = lofText);
  Flow := TAITranslationFlow.Create('Translate',False,True);
  AssertTrue(Flow.OutputFormat = lofJSON);
end;

procedure TAIGenerationTransportTests.RemotePlaintextIsRejectedBeforeNetwork;
begin
  try
    ProviderRequest('http://example.invalid/models','GET','private-fixture','',False,20);
    Fail('Remote HTTP should be rejected');
  except on E: EConvertError do AssertEquals(0,Pos('private-fixture',E.Message)) end;
end;

initialization
  RegisterTest(TAIGenerationTransportTests);
end.
