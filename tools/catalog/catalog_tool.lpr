program catalog_tool;

{$mode objfpc}{$H+}

uses
  Interfaces, Windows, Classes, SysUtils, ai_providers, ai_effective_settings,
  llmclient, ai_association_ranking, ai_evaluation_runs, ai_evaluation_summary,
  ai_evaluation_catalog, ai_recommendation_sources, ai_recommendation_profiles,
  catalog_connections, catalog_runner;

const
  Modes: array[Boolean] of string = ('new', 'complete');
  States: array[TEvaluationState] of string = ('pending', 'running', 'approved',
    'rejected', 'unstable', 'inconclusive', 'stopped');

type
  ECatalogTool = class(Exception);
  TProgress = class
    IntervalMS: Integer;
    NextCall: QWord;
    procedure BeforeCall(const Effort: string; CallNumber: Integer);
  end;

procedure TProgress.BeforeCall(const Effort: string; CallNumber: Integer);
var Current: QWord;
begin
  // Throttle between requests, outside the response time measured by the runner.
  Current := GetTickCount64;
  if NextCall > Current then Sleep(NextCall - Current);
  NextCall := GetTickCount64 + IntervalMS;
  WriteLn('call ', CallNumber, ' effort=', Effort);
  Flush(Output);
end;

procedure Check(OK: Boolean; const Reason: string);
begin
  if not OK then raise ECatalogTool.Create(Reason);
end;

procedure Usage;
begin
  WriteLn('catalog_tool list PROVIDER');
  WriteLn('catalog_tool run PROVIDER MODEL FILE.json [--rounds=N] [--mode=both|new|complete]');
  WriteLn('                 [--effort=medium|maximum|fast] [--execute --max-calls=N]');
  WriteLn('                 [--retries=0..3] [--interval-ms=0..60000] [--timeout-seconds=1..300]');
  WriteLn('catalog_tool check FILE.json');
  WriteLn('catalog_tool profiles FILE.json');
  WriteLn('catalog_tool merge DEST.json INPUT.json [INPUT.json ...]');
  WriteLn('Providers: OpenAI, Google, DeepSeek, ChatGPT. Defaults: dry run, 3 rounds, both, medium.');
  WriteLn('Only --execute spends API credits or ChatGPT quota. One process per output file.');
end;

procedure ShowProfiles(const FileName: string);
const Names: array[TRecommendationProfile] of string = ('balanced', 'economy', 'fast', 'quality');
var Provider: string; Data: TRecommendationData; Complete: Boolean;
    Winners: TRecommendations; Winner: TRecommendation; Profile: TRecommendationProfile;
    Runs: TCatalogRuns;
begin
  Check(LoadCatalog(FileName, Runs), 'invalid_catalog');
  for Provider in BuiltinProviderIds do
  begin
    // Use the same recommendations as the UI but isolate this file from
    // personal measurements, installed models and cached official downloads.
    Data := TRecommendationData.Create(Provider, '', '', FileName);
    try
      for Complete := False to True do
      begin
        Winners := RecommendModels(Data.Candidates(rsImported, Complete, nil),
          UsesChatGPTPlan(Provider));
        if Length(Winners) = 0 then WriteLn(Provider, ' ', Modes[Complete], ' no_recommendation');
        for Winner in Winners do
        begin
          Write(Provider, ' ', Modes[Complete], ' ', Winner.Candidate.Model,
            ' ', Winner.Candidate.Effort, ' score=', Winner.Candidate.Points:0:2);
          for Profile in Winner.Profiles do Write(' ', Names[Profile]);
          WriteLn;
        end;
      end;
      Check(not Data.ReadError(rsImported), 'catalog_read_failure');
    finally
      Data.Free;
    end;
  end;
end;

function ProviderID: string;
var Def: TAIProviderDefinition;
begin
  Check(TryBuiltinAIProvider(ParamStr(2), Def), 'unknown_provider');
  Result := Def.Id;
end;

procedure Connect(const Provider: string; out Connection: TAIResolvedConnection;
  Models: TStrings);
var Failure: string;
begin
  if not ResolveCatalogConnection(Provider, Connection, Failure) then
    raise ECatalogTool.Create(Failure);
  if not DiscoverCatalogModels(Connection, Models, Failure) then
    raise ECatalogTool.Create(Failure);
end;

procedure ListModels;
var Connection: TAIResolvedConnection; Models: TStringList; ID: string;
begin
  Models := TStringList.Create;
  try
    Connect(ProviderID, Connection, Models);
    for ID in Models do
      if ValidCatalogModelID(ID) then WriteLn(ID);
  finally
    Models.Free;
  end;
end;

procedure Summarize(const Runs: TCatalogRuns);
var Provider: string; Items: TEvaluations; Item: TModelEvaluation;
begin
  WriteLn('runs=', Length(Runs));
  for Provider in BuiltinProviderIds do
  begin
    Items := SummarizeCatalog(Runs, Provider);
    try
      for Item in Items do
      begin
        Write(Provider, ' ', Item.Model, ' ', Modes[Item.Complete], ' ',
          Item.Effort, ' ', States[Item.State], ' passed=', Item.Summary.Passed,
          '/', Item.Summary.Runs);
        if Item.State = esApproved then
        begin
          Write(' score=', Item.Points:0:2, ' median_s=', Item.RankingSeconds:0:3);
          if Item.TokensKnown then Write(' tokens=', Item.Tokens);
          if Item.CostKnown then Write(' usd=', Item.CostUSD:0:6);
        end;
        WriteLn;
      end;
    finally
      for Item in Items do Item.Free;
    end;
  end;
end;

function AcquireLock(const FileName: string): THandle;
var Name: UnicodeString;
begin
  Name := UTF8Decode(FileName + '.lock');
  Result := CreateFileW(PWideChar(Name), GENERIC_WRITE, 0, nil, CREATE_NEW,
    FILE_ATTRIBUTE_TEMPORARY or FILE_FLAG_DELETE_ON_CLOSE, 0);
  Check(Result <> INVALID_HANDLE_VALUE, 'output_locked_or_unwritable');
end;

procedure LoadExisting(const FileName: string; out Runs: TCatalogRuns);
begin
  Runs := nil;
  if FileExists(FileName) then Check(LoadCatalog(FileName, Runs), 'invalid_destination');
end;

procedure SaveVerified(const FileName: string; const Runs: TCatalogRuns);
var Reloaded: TCatalogRuns; I: Integer;
begin
  Check(SaveCatalog(FileName, Runs), 'save_failed');
  Check(LoadCatalog(FileName, Reloaded), 'verification_failed');
  Check(Length(Runs) = Length(Reloaded), 'saved_count_differs');
  for I := 0 to High(Runs) do
    Check(SameCatalogRun(Runs[I], Reloaded[I]), 'saved_measurement_differs');
end;

procedure MergeFiles(const FileName: string);
var Runs, Added: TCatalogRuns; Lock: THandle; I, Count, Total: Integer;
begin
  Lock := AcquireLock(FileName);
  try
    LoadExisting(FileName, Runs);
    Total := 0;
    for I := 3 to ParamCount do
    begin
      Check(LoadCatalog(ParamStr(I), Added), 'invalid_input_' + IntToStr(I-2));
      Check(MergeCatalog(Runs, Added, Count), 'conflict_or_invalid_run');
      Inc(Total, Count);
    end;
    if Total > 0 then SaveVerified(FileName, Runs);
    WriteLn('added=', Total);
    Summarize(Runs);
  finally
    CloseHandle(Lock);
  end;
end;

procedure RunModel(const FileName: string);
var
  Provider, Model, Mode, Arg: string;
  Execute, Complete: Boolean;
  Policy: TBasicFailurePolicy;
  Rounds, Limit, I, N, Spent, MaxTotal, Added, Retries, AttemptLimit, IntervalMS,
    TimeoutSeconds: Integer;
  Done, MaxPerRound: array[Boolean] of Integer;
  Plan: TEvaluationPlan;
  Run: TCatalogRun;
  Runs: TCatalogRuns;
  Level: TModelEvaluation;
  Connection: TAIResolvedConnection;
  Client: TBaseLLMClient;
  Models: TStringList;
  Progress: TProgress;
  Outcome: TCatalogRoundResult;
  Lock: THandle;
  Cost: Double;
begin
  Provider := ProviderID;
  Model := ParamStr(3);
  Check(ValidCatalogModelID(Model), 'invalid_model');
  Rounds := RequiredCatalogRuns;
  Mode := 'both';
  Policy := bfMedium;
  Execute := False;
  Limit := 0;
  Retries := 0;
  IntervalMS := 0;
  TimeoutSeconds := 60;
  for I := 5 to ParamCount do
  begin
    Arg := ParamStr(I);
    if Arg = '--execute' then Execute := True
    else if Pos('--rounds=', Arg) = 1 then Rounds := StrToIntDef(Copy(Arg, 10), 0)
    else if Pos('--max-calls=', Arg) = 1 then Limit := StrToIntDef(Copy(Arg, 13), 0)
    else if Pos('--retries=', Arg) = 1 then Retries := StrToIntDef(Copy(Arg, 11), -1)
    else if Pos('--interval-ms=', Arg) = 1 then IntervalMS := StrToIntDef(Copy(Arg, 15), -1)
    else if Pos('--timeout-seconds=', Arg) = 1 then TimeoutSeconds := StrToIntDef(Copy(Arg, 19), -1)
    else if Pos('--mode=', Arg) = 1 then Mode := Copy(Arg, 8)
    else if Arg = '--effort=fast' then Policy := bfStop
    else if Arg = '--effort=medium' then Policy := bfMedium
    else if Arg = '--effort=maximum' then Policy := bfMaximum
    else raise ECatalogTool.Create('unknown_option');
  end;
  Check((Mode = 'both') or (Mode = 'new') or (Mode = 'complete'), 'invalid_mode');
  Check((Rounds >= 1) and (Rounds <= 1000), 'invalid_round_target');
  Check((Retries >= 0) and (Retries <= 3), 'invalid_retry_count');
  Check((IntervalMS >= 0) and (IntervalMS <= 60000), 'invalid_interval');
  Check((TimeoutSeconds > 0) and (TimeoutSeconds <= 300), 'invalid_timeout');
  Check(not Execute or (Limit > 0), 'positive_max_calls_required');
  Lock := INVALID_HANDLE_VALUE;
  Progress := TProgress.Create;
  Models := TStringList.Create;
  try
    Progress.IntervalMS := IntervalMS;
    if Execute then Lock := AcquireLock(FileName);
    LoadExisting(FileName, Runs);
    Plan := BuildEvaluationPlan(False);
    MaxTotal := 0;
    Spent := 0;
    for Complete := False to True do
    begin
      Done[Complete] := Rounds;
      if (Mode <> 'both') and (Mode <> Modes[Complete]) then Continue;
      Level := TModelEvaluation.CreateComparison(Provider, Model, Complete, Policy, Plan[Complete]);
      try
        // Count only the first attempt of a round. Additional efforts have
        // their own exported records but are part of that same round.
        Done[Complete] := 0;
        for Run in Runs do
          if (Run.Provider = Provider) and (Run.Model = Model) and
             (Run.Complete = Complete) and (Run.Effort = Level.Effort) and
             (Run.PromptVersion = CurrentPromptVersion) and
             (Run.BenchmarkVersion = CurrentBenchmarkVersion) then Inc(Done[Complete]);
        MaxPerRound[Complete] := Level.MaxCalls;
        if Done[Complete] < Rounds then Inc(MaxTotal, (Rounds-Done[Complete])*Level.MaxCalls);
        WriteLn(Provider, ' ', Model, ' ', Modes[Complete], ' first=', Level.Effort,
          ' completed=', Done[Complete], ' target=', Rounds);
      finally
        Level.Free;
      end;
    end;
    AttemptLimit := MaxTotal * (Retries + 1);
    if (Limit > 0) and (Limit < AttemptLimit) then AttemptLimit := Limit;
    Write('planned_max_calls=', MaxTotal, ' with_retries_limit=', AttemptLimit);
    if ProjectedCallCost(Provider, Model, Cost) then
      Write(' estimated_usd_at_limit=', (Cost*AttemptLimit):0:6);
    WriteLn;
    if Limit > 0 then Check(Limit >= MaxTotal, 'max_calls_below_plan');
    if not Execute or (MaxTotal = 0) then Exit;
    Models.CaseSensitive := True;
    Connect(Provider, Connection, Models);
    Check(Models.IndexOf(Model) >= 0, 'model_not_listed');
    for N := 1 to Rounds do
      for Complete := False to True do
      begin
        if Done[Complete] >= N then Continue;
        WriteLn('round=', N, ' mode=', Modes[Complete]);
        Client := CreateCatalogClient(Connection, Model, '');
        try
          Client.Timeout := TimeoutSeconds * 1000;
          Check(MaxPerRound[Complete] <= Limit-Spent, 'insufficient_budget');
          Outcome := RunCatalogRound(Client, Provider, Model, Complete, Policy,
            Limit-Spent, @Progress.BeforeCall, Retries);
        finally
          Client.Free;
        end;
        Inc(Spent, Outcome.Calls);
        WriteLn('calls_used=', Spent);
        Check(Outcome.ErrorCode = '', Outcome.ErrorCode);
        Check(MergeCatalog(Runs, Outcome.Runs, Added) and
          (Added = Length(Outcome.Runs)), 'conflict_or_duplicate_run');
        SaveVerified(FileName, Runs);
        for Run in Outcome.Runs do
          WriteLn('saved ', Run.Effort, ' ', States[Run.State], ' points=', Run.Points:0:2);
        Flush(Output);
      end;
    Summarize(Runs);
  finally
    Models.Free;
    Progress.Free;
    if Lock <> INVALID_HANDLE_VALUE then CloseHandle(Lock);
  end;
end;

function OutputPath(Index: Integer): string;
begin
  Result := ExpandFileName(ParamStr(Index));
  Check(SameText(ExtractFileExt(Result), '.json'), 'json_destination_required');
end;

procedure Main;
var Runs: TCatalogRuns;
begin
  if (ParamCount = 0) or (ParamStr(1) = '--help') then Usage
  else if (ParamStr(1) = 'list') and (ParamCount = 2) then ListModels
  else if (ParamStr(1) = 'run') and (ParamCount >= 4) then RunModel(OutputPath(4))
  else if (ParamStr(1) = 'merge') and (ParamCount >= 3) then MergeFiles(OutputPath(2))
  else if (ParamStr(1) = 'profiles') and (ParamCount = 2) then ShowProfiles(ParamStr(2))
  else if (ParamStr(1) = 'check') and (ParamCount = 2) then
  begin
    Check(LoadCatalog(ParamStr(2), Runs), 'invalid_catalog');
    Summarize(Runs);
  end
  else raise ECatalogTool.Create('invalid_arguments_use_--help');
end;

begin
  try
    Main;
  except
    on E: ECatalogTool do
    begin
      WriteLn(StdErr, 'error: ', E.Message);
      ExitCode := 1;
    end;
    on E: Exception do
    begin
      WriteLn(StdErr, 'error: unexpected_failure (', E.ClassName, ')');
      ExitCode := 1;
    end;
  end;
end.
