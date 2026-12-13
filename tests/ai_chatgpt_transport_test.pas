unit ai_chatgpt_transport_test;

{$mode objfpc}{$H+}

interface

uses Classes, SysUtils, fpcunit, testregistry;

type
  TChatGPTTransportTests = class(TTestCase)
  private
    procedure ExpectFailure(const SSE: string);
    procedure RejectAuthDestination(const URL, Body: string);
  published
    procedure OnlyOfficialOAuthRoutesAcceptTheExpectedVerb;
    procedure CatalogPreservesServerOrderAndHidesIneligibleEntries;
    procedure CatalogRejectsAPIShapeAndDoesNotLeakServerDiagnostics;
    procedure PlanIsNeverResolvedAsAnAPIKeyBackend;
    procedure RequestKeepsExamplesAndUsesOnlyPlanParameters;
    procedure FragmentedUTF8StreamReadsTerminalSnapshotOnce;
    procedure InterruptedStreamNeverProducesAnAnswer;
    procedure MalformedAndIncompleteTerminalEventsCannotBeApplied;
    procedure FailedStreamReportsQuotaWithoutLeakingDiagnostics;
  end;

implementation

uses fpjson, jsonparser, ai_chatgpt_http, ai_chatgpt_responses, ai_providers,
  llmclient;

procedure TChatGPTTransportTests.RejectAuthDestination(const URL, Body: string);
begin
  try
    ChatGPTAuthRequest(URL,Body);
    Fail('Unexpected OAuth destination or verb');
  except
    on E: EArgumentException do AssertTrue(Pos('secret',E.Message) = 0);
  end;
end;

procedure TChatGPTTransportTests.OnlyOfficialOAuthRoutesAcceptTheExpectedVerb;
begin
  RejectAuthDestination('https://auth.openai.com.invalid/api/accounts/oauth/token','secret');
  RejectAuthDestination('http://auth.openai.com/api/accounts/oauth/token','secret');
  RejectAuthDestination('https://auth.openai.com/.well-known/jwks.json','secret');
  RejectAuthDestination('https://auth.openai.com/api/accounts/oauth/token','');
end;

procedure TChatGPTTransportTests.CatalogPreservesServerOrderAndHidesIneligibleEntries;
const
  Catalog = '{"models":['+
    '{"slug":"z","display_name":"Model Z","visibility":"list"},'+
    '{"slug":"x","visibility":"hide"},'+
    '{"slug":"a","visibility":"list"},'+
    '{"slug":"a","display_name":"Duplicate","visibility":"list"},'+
    '{"slug":"bad name","visibility":"list"},'+
    '{"slug":"secret","visibility":"list"},'+
    '{"slug":"b","display_name":"secret","visibility":"list"}]}';
var IDs, Names: TStringList;
begin
  IDs := TStringList.Create;
  Names := TStringList.Create;
  try
    ParseChatGPTModels(Catalog,'secret',IDs,Names);
    AssertEquals(3,IDs.Count);
    AssertEquals(IDs.Count,Names.Count);
    AssertEquals('z',IDs[0]);
    AssertEquals('Model Z',Names[0]);
    AssertEquals('a',IDs[1]);
    AssertEquals('a',Names[1]);
    AssertEquals('b',IDs[2]);
    AssertEquals('b',Names[2]);
    FillSupportedModelNames(IDs,ChatGPTProviderId);
    AssertEquals(0,IDs.Count);
  finally
    Names.Free;
    IDs.Free;
  end;
end;

procedure TChatGPTTransportTests.CatalogRejectsAPIShapeAndDoesNotLeakServerDiagnostics;
const Invalid: array[0..2] of string = ('{"data":[{"id":"api-only"}]}','{"models":[]}','{secret');
var IDs, Names: TStringList; Catalog: string;
begin
  IDs := TStringList.Create;
  Names := TStringList.Create;
  try
    IDs.Add('unchanged');
    Names.Add('unchanged');
    for Catalog in Invalid do
    begin
      try
        ParseChatGPTModels(Catalog,'secret',IDs,Names);
        Fail('Catalog was accepted');
      except
        on E: EChatGPTRequestError do AssertTrue(Pos('secret',E.Message) = 0);
      end;
      AssertEquals('unchanged',IDs[0]);
      AssertEquals('unchanged',Names[0]);
    end;
  finally
    Names.Free;
    IDs.Free;
  end;
end;

procedure TChatGPTTransportTests.PlanIsNeverResolvedAsAnAPIKeyBackend;
var Client: TBaseLLMClient; Def: TAIProviderDefinition;
begin
  AssertTrue(TryBuiltinAIProvider(ChatGPTProviderId,Def));
  Client := CreateBackend(ChatGPTProviderId,'model','');
  try
    AssertEquals(ChatGPTProviderId,Client.Provider);
    AssertEquals('',Client.ApiKey);
  finally
    Client.Free;
  end;
  try
    CreateBackend(Def,'model','secret',True,False).Free;
    Fail('Plan connection accepted an API key');
  except
    on E: EArgumentException do AssertTrue(Pos('secret',E.Message) = 0);
  end;
end;

procedure TChatGPTTransportTests.RequestKeepsExamplesAndUsesOnlyPlanParameters;
var M: array[0..3] of TLLMMessage; Req: TJSONObject; Inputs: TJSONArray;
begin
  M[0].Role := 'system'; M[0].Content := 'Return JSON';
  M[1].Role := 'user'; M[1].Content := 'Sample';
  M[2].Role := 'assistant'; M[2].Content := '{"data":[]}';
  M[3].Role := 'user'; M[3].Content := '[1] one [2] one';
  Req := TJSONObject(GetJSON(ChatGPTRequestBody('model-slug',MessagesToJSONArray(M))));
  try
    AssertEquals(4,Req.Count);
    AssertEquals('model-slug',Req.Get('model',''));
    AssertTrue(Req.Get('stream',False));
    AssertFalse(Req.Get('store',True));
    Inputs := Req.Arrays['input'];
    AssertEquals(4,Inputs.Count);
    AssertEquals('developer',Inputs.Objects[0].Get('role',''));
    AssertEquals('Return JSON',Inputs.Objects[0].Get('content',''));
    AssertEquals('Sample',Inputs.Objects[1].Get('content',''));
    AssertEquals('assistant',Inputs.Objects[2].Get('role',''));
    AssertEquals('{"data":[]}',Inputs.Objects[2].Get('content',''));
    AssertEquals('[1] one [2] one',Inputs.Objects[3].Get('content',''));
  finally
    Req.Free;
  end;
end;

const
  Delta = 'data: {"type":"response.output_text.delta","delta":"partial"}'#10#10;
  EmptyMessage = '{"type":"message","role":"assistant","content":[]}';

procedure TChatGPTTransportTests.FragmentedUTF8StreamReadsTerminalSnapshotOnce;
const
  Verse = 'rio '#$CE#$BB' '#$D7#$90' '#$C3#$A3;
  SSE = ': keepalive'#13#10#13#10 + Delta +
    'event: response.completed'#13#10 +
    'data: {"type":"response.completed",'#13#10 +
    'data: "response":{"status":"completed","error":null,"usage":{"input_tokens":5},'+
    '"output":[{"type":"message","role":"assistant","content":[{"type":"output_text","text":"'+
    Verse+'"}]}]}}'#13#10#13#10;
var Stream: TChatGPTResponseStream; I: Integer; Reply: TJSONObject;
begin
  Stream := TChatGPTResponseStream.Create;
  try
    for I := 1 to Length(SSE) do
      if Stream.Feed(Copy(SSE,I,1)) then Break;
    AssertTrue(Stream.Feed('data: [DONE]'#10#10));
    Reply := Stream.TakeCompleted;
    try
      AssertEquals(Verse,Reply.Arrays['output'].Objects[0].Arrays['content'].Objects[0].Get('text',''));
      AssertEquals(5,Reply.Objects['usage'].Get('input_tokens',0));
    finally
      Reply.Free;
    end;
  finally
    Stream.Free;
  end;
end;

procedure TChatGPTTransportTests.ExpectFailure(const SSE: string);
var Stream: TChatGPTResponseStream;
begin
  Stream := TChatGPTResponseStream.Create;
  try
    try
      Stream.Feed(SSE);
      Stream.TakeCompleted.Free;
      Fail('Accepted a partial, failed or malformed response');
    except
      on E: EChatGPTRequestError do AssertTrue(Pos('secret',E.Message) = 0);
    end;
  finally
    Stream.Free;
  end;
end;

procedure TChatGPTTransportTests.InterruptedStreamNeverProducesAnAnswer;
begin
  ExpectFailure(Delta);
  ExpectFailure(Delta+'data: [DONE]'#10#10);
  ExpectFailure(Delta+'data: {"type":"response.incomplete"}'#10#10);
  ExpectFailure(Delta+'data: {"type":"error","message":"secret"}'#10#10);
  ExpectFailure(Delta+'data: {"type":"response.completed","response":{"status":"completed","output":['+
    EmptyMessage+']}}'#10);
end;

procedure TChatGPTTransportTests.MalformedAndIncompleteTerminalEventsCannotBeApplied;
const Start = 'data: {"type":"response.completed","response":';
begin
  ExpectFailure('data: {secret'#10#10);
  ExpectFailure(Start+'{"status":"incomplete","output":[]}}'#10#10);
  ExpectFailure(Start+'{"output":[]}}'#10#10);
  ExpectFailure(Start+'{"status":"completed","error":{"code":"secret"},"output":[]}}'#10#10);
  ExpectFailure(Start+'{"status":"completed","output":[{"type":"message","status":"incomplete","content":[]}]}}'#10#10);
  ExpectFailure(Start+'{"status":"completed","output":[{"type":"message","content":[{"type":"refusal"}]}]}}'#10#10);
  ExpectFailure('event: response.failed'#10+Start+'{"status":"completed","output":[]}}'#10#10);
end;

procedure TChatGPTTransportTests.FailedStreamReportsQuotaWithoutLeakingDiagnostics;
const Error = 'subscription_sharing_usage_limit_exceeded';
var Stream: TChatGPTResponseStream; Expected: string;
begin
  try
    RaiseChatGPTFailure(Error);
  except
    on E: EChatGPTRequestError do Expected := E.Message;
  end;
  Stream := TChatGPTResponseStream.Create;
  try
    try
      Stream.Feed(Delta+'data: {"type":"response.failed","response":{"error":{"code":"'+
        Error+'","message":"secret"}}}'#10#10);
      Fail('Expected a quota failure');
    except
      on E: EChatGPTRequestError do AssertEquals(Expected,E.Message);
    end;
  finally
    Stream.Free;
  end;
end;

initialization
  RegisterTest(TChatGPTTransportTests);
end.
