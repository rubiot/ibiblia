unit catalog_runner_test;

{$mode objfpc}{$H+}

interface

uses
  fpcunit, testregistry;

type
  TCatalogRunnerTests = class(TTestCase)
  private
    procedure CancelSecondCall(const Effort: string; CallNumber: Integer);
  published
    procedure ExportsAllEffortsOnceForBothModes;
    procedure ExportsSingleCallWithExactDuration;
    procedure RetriesOnlyTransientServerFailuresWithinTheLimit;
    procedure CountsTechnicalFailureWithoutPublishingAPartialRound;
    procedure ChecksBudgetAndCancellationBeforeSending;
    procedure KeepsSubscriptionAndAPIResultsSeparate;
  end;

implementation

uses
  SysUtils, llmclient, ai_provider_http, ai_chatgpt_http, ai_providers,
  ai_association_ranking, ai_evaluation_runs, catalog_runner;

type
  TScriptedClient = class(TBaseLLMClient)
  private
    FPlan: TEvaluationPlan;
  protected
    function HttpPostJson(const Url, JsonBody: string;
      const ExtraHeaders: array of string): string; override;
  public
    Calls, FailAt, RejectAt, HTTPStatus: Integer;
    constructor Create(const ProviderID: string);
    function AskChatCompletions(const Messages: array of TLLMMessage): TLLMResponse; override;
    function Generate(const Messages: array of TLLMMessage;
      Format: TLLMOutputFormat): TLLMResponse; override;
  end;

constructor TScriptedClient.Create(const ProviderID: string);
begin
  inherited Create('gpt-6-luna', '');
  FProvider := ProviderID;
  HTTPStatus := 429;
  FPlan := BuildEvaluationPlan;
end;

function TScriptedClient.HttpPostJson(const Url, JsonBody: string;
  const ExtraHeaders: array of string): string;
begin
  raise Exception.Create('Unexpected HTTP request');
end;

function TScriptedClient.AskChatCompletions(const Messages: array of TLLMMessage): TLLMResponse;
begin
  raise Exception.Create('Expected JSON generation');
end;

function TScriptedClient.Generate(const Messages: array of TLLMMessage;
  Format: TLLMOutputFormat): TLLMResponse;
var
  Mode: Boolean;
  I: Integer;
begin
  Inc(Calls);
  if Calls = FailAt then
  begin
    if Provider = ChatGPTProviderId then
      raise EChatGPTRequestError.Create('private diagnostic', cfLimit);
    raise EAIProviderHTTPError.CreateStatus(HTTPStatus, 'private diagnostic %d');
  end;
  Result := Default(TLLMResponse);
  if (Format <> lofJSON) or not PreferFastResponse or
    (ReasoningEffort = '') or (Length(Messages) <> 2) then
    raise Exception.Create('Unexpected request');
  if Calls = RejectAt then
  begin
    Result.Content := 'malformed JSON';
    Exit;
  end;
  for Mode := False to True do
    for I := 0 to High(FPlan[Mode]) do
      if (FPlan[Mode][I].Messages[0].Content = Messages[0].Content) and
        (FPlan[Mode][I].Messages[1].Content = Messages[1].Content) then
      begin
        Result.Content := '{"data":' + FPlan[Mode][I].Sample.ExpectedData + '}';
        Result.Usage.PromptTokens := 40;
        Result.Usage.CompletionTokens := 10;
        Result.Usage.TotalTokens := 50;
        Exit;
      end;
  raise Exception.Create('Unknown benchmark case');
end;

procedure TCatalogRunnerTests.ExportsAllEffortsOnceForBothModes;
const Count: array[Boolean] of Integer = (10, 7);
var
  Mode: Boolean;
  Client: TScriptedClient;
  R: TCatalogRoundResult;
begin
  for Mode := False to True do
  begin
    Client := TScriptedClient.Create('OpenAI');
    try
      Client.RejectAt := 3;
      R := RunCatalogRound(Client, Client.Provider, Client.Model, Mode, bfMedium, 18);
      AssertEquals('', R.ErrorCode);
      AssertEquals(3 + Count[Mode], R.Calls);
      AssertEquals(Client.Calls, R.Calls);
      AssertEquals(2, Length(R.Runs));
      AssertTrue(ValidCatalogRun(R.Runs[0]) and ValidCatalogRun(R.Runs[1]));
      AssertTrue(R.Runs[0].Complete = Mode);
      AssertEquals('low', R.Runs[0].Effort);
      AssertTrue(R.Runs[0].State = esApproved);
      AssertEquals(100.0, R.Runs[0].Points, 0.001);
      AssertEquals(Count[Mode] * 50, R.Runs[0].TotalTokens);
      AssertEquals('none', R.Runs[1].Effort);
      AssertTrue(R.Runs[1].State = esRejected);
      AssertEquals(3, R.Runs[1].Calls);
    finally
      Client.Free;
    end;
  end;
end;

procedure TCatalogRunnerTests.ExportsSingleCallWithExactDuration;
var Plan: TEvaluationPlan; Items: TEvaluations; Reply: TLLMResponse;
    Runs: TCatalogRuns; Skipped: Integer;
begin
  Plan := BuildEvaluationPlan;
  SetLength(Items, 1);
  Items[0] := TModelEvaluation.CreateComparison(ChatGPTProviderId, 'gpt-6-luna',
    False, bfMedium, Plan[False]);
  try
    Items[0].NextMessages;
    Reply := Default(TLLMResponse);
    Reply.Content := '{"data":[]}';
    Items[0].RecordResponse(Reply, '', 1001);
    Items[0].EvaluatedUTC := Now;
    Runs := ExportableRuns(Items, Skipped);
    AssertEquals(0, Skipped);
    AssertEquals(1, Length(Runs));
    AssertEquals(1001.0, Runs[0].MedianMS, 0.000001);
  finally
    Items[0].Free;
  end;
end;

procedure TCatalogRunnerTests.RetriesOnlyTransientServerFailuresWithinTheLimit;
var Client: TScriptedClient; R: TCatalogRoundResult;
begin
  Client := TScriptedClient.Create('OpenAI');
  try
    Client.FailAt := 2;
    Client.HTTPStatus := 503;
    R := RunCatalogRound(Client, Client.Provider, Client.Model, True, bfMedium, 8, nil, 1);
    AssertEquals('', R.ErrorCode);
    AssertEquals(8, R.Calls);
    AssertEquals(1, Length(R.Runs));
    AssertEquals(7, R.Runs[0].Calls);
    Client.FailAt := Client.Calls + 1;
    R := RunCatalogRound(Client, Client.Provider, Client.Model, False, bfMedium, 1, nil, 1);
    AssertEquals('http_503', R.ErrorCode);
    AssertEquals(1, R.Calls);
    AssertEquals(0, Length(R.Runs));
  finally
    Client.Free;
  end;
end;

procedure TCatalogRunnerTests.CountsTechnicalFailureWithoutPublishingAPartialRound;
var Client: TScriptedClient; R: TCatalogRoundResult;
begin
  Client := TScriptedClient.Create('OpenAI');
  try
    Client.RejectAt := 1;
    Client.FailAt := 2;
    R := RunCatalogRound(Client, Client.Provider, Client.Model, False, bfMedium, 18, nil, 1);
    AssertEquals('http_429', R.ErrorCode);
    AssertEquals(2, R.Calls);
    AssertEquals(2, Client.Calls);
    AssertEquals(0, Length(R.Runs));
  finally
    Client.Free;
  end;
end;

procedure TCatalogRunnerTests.CancelSecondCall(const Effort: string; CallNumber: Integer);
begin
  if CallNumber = 2 then raise Exception.Create('private cancellation reason');
end;

procedure TCatalogRunnerTests.ChecksBudgetAndCancellationBeforeSending;
var Client: TScriptedClient; R: TCatalogRoundResult;
begin
  Client := TScriptedClient.Create('OpenAI');
  try
    R := RunCatalogRound(Client, Client.Provider, Client.Model, False, bfMedium, 0);
    AssertEquals('call_limit', R.ErrorCode);
    AssertEquals(0, Client.Calls);
    R := RunCatalogRound(Client, Client.Provider, Client.Model, False, bfMedium, 2);
    AssertEquals('call_limit', R.ErrorCode);
    AssertEquals(2, Client.Calls);
    AssertEquals(0, Length(R.Runs));
    R := RunCatalogRound(Client, Client.Provider, Client.Model, False, bfMedium,
      18, @CancelSecondCall);
    AssertEquals('cancelled', R.ErrorCode);
    AssertEquals(1, R.Calls);
    AssertEquals(3, Client.Calls);
    AssertEquals(0, Length(R.Runs));
  finally
    Client.Free;
  end;
end;

procedure TCatalogRunnerTests.KeepsSubscriptionAndAPIResultsSeparate;
var Client: TScriptedClient; R: TCatalogRoundResult;
begin
  Client := TScriptedClient.Create(ChatGPTProviderId);
  try
    R := RunCatalogRound(Client, 'OpenAI', Client.Model, False, bfStop, 10);
    AssertEquals('invalid_client', R.ErrorCode);
    AssertEquals(0, Client.Calls);
    R := RunCatalogRound(Client, Client.Provider, Client.Model, False, bfStop, 10);
    AssertEquals('', R.ErrorCode);
    AssertEquals(1, Length(R.Runs));
    AssertEquals(ChatGPTProviderId, R.Runs[0].Provider);
    Client.FailAt := Client.Calls + 1;
    R := RunCatalogRound(Client, Client.Provider, Client.Model, True, bfStop, 7);
    AssertEquals('plan_limit', R.ErrorCode);
    AssertEquals(0, Length(R.Runs));
  finally
    Client.Free;
  end;
end;

initialization
  RegisterTest(TCatalogRunnerTests);

end.
