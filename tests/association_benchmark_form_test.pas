unit association_benchmark_form_test;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, FormAssociationBenchmark, llmclient;

type
  TAssociationBenchmarkFormTests = class(TTestCase)
  private
    FForm: TFrmAssociationBenchmark;
    procedure WaitUntilStopped;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure SelectingCasesNeverCallsProvider;
    procedure UsesSelectedCustomProviderInsteadOfInferringFromModel;
    procedure MarkersDistinguishPartialResultsAndErrors;
    procedure MarkersUseOnlyAvailableEvidence;
    procedure ShowsAppliedPrecisionSeparatelyFromCoverage;
    procedure StopFinishesOnlyTheCurrentRequest;
    procedure ProviderFailureStopsRunAndHidesSecrets;
    procedure PlanFailuresKeepTheirCategoryAndHideDiagnostics;
    procedure InvalidFinalPlanAnswerStillReachesScoring;
    procedure PlanPreviewAndReviewCannotLaunchRequests;
    procedure ClosingDetachesRequestAndKeepsClientUntilWorkerExits;
  end;

implementation

uses
  Forms, ai_effective_settings, ai_association_benchmark, ai_providers,
  ai_chatgpt_http, ai_chatgpt_login, ai_credential_store;

type
  TTestClient = class(TBaseLLMClient)
  protected
    function HttpPostJson(const Url, JsonBody: string; const ExtraHeaders: array of string): string; override;
  public
    function AskChatCompletions(const Messages: array of TLLMMessage): TLLMResponse; override;
    function Generate(const Messages: array of TLLMMessage; Format: TLLMOutputFormat): TLLMResponse; override;
  end;

  TTestBenchmark = class(TFrmAssociationBenchmark)
  protected
    function CreateClient: TBaseLLMClient; override;
  end;

  TBenchmarkAccess = class(TFrmAssociationBenchmark);

  TPlanClient = class(TTestClient)
  public
    function Generate(const Messages: array of TLLMMessage; Format: TLLMOutputFormat): TLLMResponse; override;
    destructor Destroy; override;
  end;

var
  Calls: LongInt;
  FailAt: Integer;
  Samples: TBenchmarkCases;
  Entered, MayFinish, Exited, Released: LongInt;

function TPlanClient.Generate(const Messages: array of TLLMMessage;
  Format: TLLMOutputFormat): TLLMResponse;
const
  Diagnostic = '401 429 synthetic-private-key';
var
  Started: QWord;
begin
  Result := Default(TLLMResponse);
  FLastUsage.TotalTokens := 83;
  FLastUsage.TotalKnown := True;
  if Model = 'limit' then raise EChatGPTRequestError.Create(Diagnostic, cfLimit, 200);
  if Model = 'throttle' then raise EChatGPTRequestError.Create(Diagnostic, cfTransient, 429);
  if Model = 'unsupported' then raise EChatGPTRequestError.Create(Diagnostic, cfUnsupported);
  if Model = 'expired' then raise EChatGPTReauthRequired.Create(Diagnostic);
  if Model = 'account' then raise EAICredentialError.Create(Diagnostic);
  if Model = 'offline' then raise Exception.Create(Diagnostic);
  if Model = 'blocked' then
  begin
    Started := GetTickCount64;
    InterlockedExchange(Entered, 1);
    while (InterlockedCompareExchange(MayFinish, 0, 0) = 0) and
          (GetTickCount64 - Started < 3000) do Sleep(2);
    if TThread.CheckTerminated then InterlockedExchange(Exited, 1)
    else InterlockedExchange(Exited, 2);
  end;
  Result.Usage := FLastUsage;
  Result.Content := 'invalid JSON';
end;

destructor TPlanClient.Destroy;
begin
  if Model = 'blocked' then InterlockedExchange(Released, 1);
  inherited Destroy;
end;

function TTestClient.HttpPostJson(const Url, JsonBody: string;
  const ExtraHeaders: array of string): string;
begin
  Result := '';
  raise Exception.Create('Unexpected network access');
end;

function TTestClient.AskChatCompletions(const Messages: array of TLLMMessage): TLLMResponse;
begin
  Result := Default(TLLMResponse);
  raise Exception.Create('The benchmark must request structured output');
end;

function TTestClient.Generate(const Messages: array of TLLMMessage;
  Format: TLLMOutputFormat): TLLMResponse;
var I: Integer;
begin
  I := InterlockedIncrement(Calls);
  if I = FailAt then raise Exception.Create('401 synthetic-private-key');
  if (Format <> lofJSON) or (GetCurrentThreadID = MainThreadID) or not PreferFastResponse or
     (Length(Messages) <> 2) then raise Exception.Create('Unexpected request');
  Result := Default(TLLMResponse);
  Result.Usage.PromptTokens := 100;
  Result.Usage.CompletionTokens := 10;
  if I = 1 then
    Result.Content := '{"data":[[[1],[1]],[[2],[2]],[[50],[3]]]}'
  else
    Result.Content := '{"data":' + Samples[I-1].ExpectedData + '}';
end;

function TTestBenchmark.CreateClient: TBaseLLMClient;
begin
  Result := TTestClient.Create('test', '');
end;

procedure TAssociationBenchmarkFormTests.SetUp;
var Connection: TAIResolvedConnection;
begin
  inherited SetUp;
  Calls := 0;
  FailAt := 0;
  Samples := StandardBenchmarkCases;
  Connection := Default(TAIResolvedConnection);
  Connection.Provider := 'OpenAI';
  Connection.Model := 'test';
  Connection.ApiKey := 'synthetic-private-key';
  FForm := TTestBenchmark.Create(nil);
  FForm.Configure(Connection);
end;

procedure TAssociationBenchmarkFormTests.TearDown;
begin
  FForm.Free;
  Samples := nil;
  inherited TearDown;
end;

procedure TAssociationBenchmarkFormTests.WaitUntilStopped;
var Started: QWord;
begin
  Started := GetTickCount64;
  while FForm.Running and (GetTickCount64 - Started < 5000) do
  begin
    Sleep(2);
    FForm.PollTimer(nil);
  end;
  AssertFalse('Request worker must finish', FForm.Running);
  AssertFalse(FForm.Poll.Enabled);
  AssertTrue(FForm.ChkNew.Enabled and FForm.ChkComplete.Enabled);
end;

procedure TAssociationBenchmarkFormTests.SelectingCasesNeverCallsProvider;
begin
  AssertEquals(9, FForm.Progress.Max);
  AssertFalse(FForm.Legend.Visible);
  AssertTrue(Pos('The light shines', FForm.MemoCompare.Text) > 0);
  FForm.ChkNew.Checked := False;
  AssertEquals(3, FForm.Progress.Max);
  AssertTrue(Pos('Existing associations', FForm.MemoPrompt.Text) > 0);
  FForm.ChkComplete.Checked := False;
  AssertFalse(FForm.BtnStart.Enabled);
  AssertEquals('', FForm.MemoCompare.Text);
  FForm.ChkNew.Checked := True;
  AssertTrue(FForm.BtnStart.Enabled);
  AssertEquals(6, FForm.Progress.Max);
  AssertEquals(0, Calls);
end;

procedure TAssociationBenchmarkFormTests.UsesSelectedCustomProviderInsteadOfInferringFromModel;
var
  Connection: TAIResolvedConnection;
  Dialog: TBenchmarkAccess;
  Client: TBaseLLMClient;
begin
  Connection := Default(TAIResolvedConnection);
  Connection.Model := 'gpt-6-luna';
  Connection.Definition.DisplayName := 'Test provider';
  Connection.Definition.BaseURL := 'http://localhost:8976/v1';
  Connection.Definition.Protocol := appOpenAIChat;
  Connection.Definition := CustomProviderDefinition(Connection.Definition);
  Connection.Provider := Connection.Definition.Id;
  Dialog := TBenchmarkAccess.Create(nil);
  try
    Dialog.Configure(Connection);
    AssertTrue(Pos('Test provider', Dialog.LblModel.Caption) > 0);
    Client := Dialog.CreateClient;
    try
      AssertEquals(Connection.Provider, Client.Provider);
      AssertEquals(Connection.Model, Client.Model);
    finally
      Client.Free;
    end;
    AssertEquals(0, Calls);
  finally
    Dialog.Free;
  end;
end;

procedure TAssociationBenchmarkFormTests.MarkersDistinguishPartialResultsAndErrors;
var
  Entry: TBenchmarkEntry;

  procedure Check(Index: Integer; const Data: string; Expected: TBenchmarkMark);
  begin
    Entry.Score := EvaluateBenchmarkResponse(Samples[Index], '{"data":' + Data + '}');
    AssertEquals(Data, Ord(Expected), Ord(BenchmarkCaseMark(Entry)));
  end;

begin
  Entry := Default(TBenchmarkEntry);
  AssertEquals(Ord(bmPending), Ord(BenchmarkCaseMark(Entry)));
  Entry.Scored := True;
  Check(0, Samples[0].ExpectedData, bmExact);
  Check(0, '[[[1],[1]]]', bmReview);
  Check(0, '[[[1,2],[1,2]]]', bmReview);
  Check(0, '[[[1],[1]],[[80],[3]]]', bmError);
  Check(0, '[]', bmError);
  Check(8, '[[[3],[3]]]', bmError);
  Check(8, '[]', bmExact);
  Entry.Error := 'Provider failed';
  AssertEquals(Ord(bmError), Ord(BenchmarkCaseMark(Entry)));
end;

procedure TAssociationBenchmarkFormTests.MarkersUseOnlyAvailableEvidence;
begin
  AssertEquals(Ord(bmPending), Ord(BenchmarkMetricMark(0, 0)));
  AssertEquals(Ord(bmError), Ord(BenchmarkMetricMark(0, 5)));
  AssertEquals(Ord(bmReview), Ord(BenchmarkMetricMark(1, 5)));
  AssertEquals(Ord(bmReview), Ord(BenchmarkMetricMark(4, 5)));
  AssertEquals(Ord(bmExact), Ord(BenchmarkMetricMark(5, 5)));
end;

procedure TAssociationBenchmarkFormTests.ShowsAppliedPrecisionSeparatelyFromCoverage;
begin
  FForm.BtnStart.Click;
  WaitUntilStopped;
  AssertEquals(9, Calls);
  AssertTrue(FForm.Legend.Visible);
  AssertEquals('9 / 9', FForm.LblJSONValue.Caption);
  AssertEquals('8 / 9', FForm.LblFormatValue.Caption);
  AssertTrue(Pos('100%', FForm.LblPrecisionValue.Caption) > 0);
  AssertTrue(Pos('25 / 26', FForm.LblCoverageValue.Caption) > 0);
  AssertEquals('4 / 4', FForm.LblRepeatsValue.Caption);
  AssertTrue(Pos('900', FForm.LblUsage.Caption) > 0);
  AssertTrue(Pos('50', FForm.MemoRaw.Text) > 0);
  AssertTrue(Pos('shines', FForm.MemoCompare.Text) > 0);
  AssertEquals(9, FForm.Progress.Position);
  FForm.ChkComplete.Checked := False;
  AssertFalse(FForm.Legend.Visible);
  AssertEquals('—', FForm.LblCoverageValue.Caption);
end;

procedure TAssociationBenchmarkFormTests.StopFinishesOnlyTheCurrentRequest;
var CanClose: Boolean;
begin
  FForm.BtnStart.Click;
  CanClose := True;
  FForm.FormCloseQuery(nil, CanClose);
  AssertFalse(CanClose);
  AssertFalse(FForm.BtnStart.Enabled);
  WaitUntilStopped;
  AssertEquals(1, Calls);
  AssertEquals('1 / 1', FForm.LblJSONValue.Caption);
  AssertTrue(FForm.BtnStart.Enabled);
  FForm.BtnStart.Click;
  FForm.BtnStart.Click;
  WaitUntilStopped;
  AssertEquals(2, Calls);
  AssertEquals('1 / 1', FForm.LblJSONValue.Caption);
end;

procedure TAssociationBenchmarkFormTests.ProviderFailureStopsRunAndHidesSecrets;
begin
  FailAt := 2;
  FForm.BtnStart.Click;
  WaitUntilStopped;
  AssertEquals(2, Calls);
  AssertEquals('1 / 1', FForm.LblJSONValue.Caption);
  AssertEquals(0, Pos('synthetic-private-key', FForm.LblStatus.Caption +
    FForm.MemoRaw.Text + FForm.MemoCompare.Text + FForm.MemoPrompt.Text));
  AssertTrue(FForm.LblStatus.Caption <> '');
end;

procedure TAssociationBenchmarkFormTests.PlanFailuresKeepTheirCategoryAndHideDiagnostics;

  procedure CheckFailure(const Model: string; Expected: TChatGPTFailureKind);
  var
    Client: TBaseLLMClient;
    Request: TBenchmarkRequest;
  begin
    Client := TPlanClient.Create(Model, '');
    Request := TBenchmarkRequest.Create(Client, nil, True);
    try
      Request.Start;
      Request.WaitFor;
      AssertEquals(Model, Ord(Expected), Ord(Request.FailureKind));
      AssertTrue(Model, Request.Error <> '');
      AssertEquals(0, Pos('synthetic-private-key', Request.Error));
      AssertEquals('', Request.Response.Content);
      AssertEquals(83, Request.Response.Usage.TotalTokens);
    finally
      ReleaseBenchmarkRequest(Request, Client);
    end;
  end;

begin
  CheckFailure('limit', cfLimit);
  CheckFailure('throttle', cfTransient);
  CheckFailure('unsupported', cfUnsupported);
  CheckFailure('expired', cfSignIn);
  CheckFailure('account', cfSignIn);
  CheckFailure('offline', cfInterrupted);
end;

procedure TAssociationBenchmarkFormTests.InvalidFinalPlanAnswerStillReachesScoring;
var
  Client: TBaseLLMClient;
  Request: TBenchmarkRequest;
  Score: TBenchmarkResult;
begin
  Client := TPlanClient.Create('malformed', '');
  Request := TBenchmarkRequest.Create(Client, nil, True);
  try
    Request.Start;
    Request.WaitFor;
    AssertEquals('', Request.Error);
    AssertEquals('invalid JSON', Request.Response.Content);
    Score := EvaluateBenchmarkResponse(Samples[0], Request.Response.Content);
    AssertFalse(Score.ValidJSON);
    AssertFalse(Score.Correct);
  finally
    ReleaseBenchmarkRequest(Request, Client);
  end;
end;

procedure TAssociationBenchmarkFormTests.PlanPreviewAndReviewCannotLaunchRequests;
var
  Connection: TAIResolvedConnection;
  Entries: TBenchmarkEntries;
begin
  Connection := Default(TAIResolvedConnection);
  Connection.Provider := ChatGPTProviderId;
  Connection.Model := 'test';
  AssertTrue(TryBuiltinAIProvider(ChatGPTProviderId, Connection.Definition));
  FForm.Configure(Connection);
  AssertFalse(FForm.BtnStart.Enabled);
  AssertEquals(0, Pos('API', FForm.LblCalls.Caption));
  FForm.StartClick(nil);
  AssertFalse(FForm.Running);
  SetLength(Entries, 1);
  Entries[0].Sample := Samples[0];
  Entries[0].Scored := True;
  Entries[0].Usage.CostKnown := True;
  Entries[0].Usage.CostUSD := 3;
  FForm.Review(Connection, Entries, 'test', 'test');
  AssertFalse(FForm.BtnStart.Visible);
  AssertEquals(0, Pos('$', FForm.LblUsage.Caption));
  FForm.StartClick(nil);
  AssertFalse(FForm.Running);
  AssertEquals(0, Calls);
end;

procedure TAssociationBenchmarkFormTests.ClosingDetachesRequestAndKeepsClientUntilWorkerExits;
var
  Request: TBenchmarkRequest;
  Client: TBaseLLMClient;
  Started: QWord;
begin
  Entered := 0;
  MayFinish := 0;
  Exited := 0;
  Released := 0;
  Client := TPlanClient.Create('blocked', '');
  Request := TBenchmarkRequest.Create(Client, nil, True);
  try
    Request.Start;
    Started := GetTickCount64;
    while (InterlockedCompareExchange(Entered, 0, 0) = 0) and
          (GetTickCount64 - Started < 3000) do Sleep(2);
    AssertEquals(1, InterlockedCompareExchange(Entered, 0, 0));
    ReleaseBenchmarkRequest(Request, Client);
    AssertTrue((Request = nil) and (Client = nil));
    AssertEquals(0, InterlockedCompareExchange(Released, 0, 0));
    AssertEquals(0, InterlockedCompareExchange(Exited, 0, 0));
  finally
    InterlockedExchange(MayFinish, 1);
    ReleaseBenchmarkRequest(Request, Client);
  end;
  Started := GetTickCount64;
  while (InterlockedCompareExchange(Released, 0, 0) = 0) and
        (GetTickCount64 - Started < 3000) do
  begin
    Sleep(5);
    Application.ProcessMessages;
  end;
  AssertEquals(1, InterlockedCompareExchange(Exited, 0, 0));
  AssertEquals(1, InterlockedCompareExchange(Released, 0, 0));
end;

initialization
  RegisterTest(TAssociationBenchmarkFormTests);
end.
