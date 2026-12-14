function TOfficialTask.Finished: Boolean;
begin
  Result := Ready;
end;

function TOfficialTask.Status: TCatalogUpdateStatus;
begin
  if not Ready then raise Exception.Create('Read before completion');
  Result := Outcome;
end;

function TOfflineRanking.BeginCatalogUpdate: ICatalogUpdateTask;
begin
  Inc(OfficialUpdates);
  OfficialTask := TOfficialTask.Create;
  Result := OfficialTask;
end;

procedure OpenSaved(var Form: TFrmAssociationRanking; const Provider, FileName: string);
var
  Connection: TAIResolvedConnection;
  Models: TStringList;
begin
  FreeAndNil(Form);
  Connection := Default(TAIResolvedConnection);
  Connection.Provider := Provider;
  Models := TStringList.Create;
  try
    Models.Add('gpt-6.1-terra');
    Form := TOfflineRanking.Create(nil);
    Form.Configure(Connection, Models, True);
    TOfflineRanking(Form).CatalogFile := FileName;
    TOfflineRanking(Form).AllowFiles := True;
  finally
    Models.Free;
  end;
end;

procedure SaveOfficialFixture(F: TOfflineRanking; AddBetterModel: Boolean);
var Rows: TCatalogRuns; Example: TCatalogRun; I: Integer;
begin
  Example := Default(TCatalogRun);
  Example.Provider := 'OpenAI';
  Example.Model := 'gpt-6.1-terra';
  Example.Effort := 'low';
  Example.Complete := True;
  Example.PromptVersion := CurrentPromptVersion;
  Example.BenchmarkVersion := CurrentBenchmarkVersion;
  Example.State := esApproved;
  Example.Points := 89;
  Example.Calls := Length(Plan[True]);
  Example.MedianMS := 900;
  Example.DurationMS := 900 * Example.Calls;
  Rows := nil;
  for I := 1 to RequiredCatalogRuns * (1 + Ord(AddBetterModel)) do
  begin
    if I > RequiredCatalogRuns then
    begin
      Example.Model := 'gpt-6-luna';
      Example.Effort := 'default';
      Example.Points := 98;
    end;
    Example.EvaluatedUTC := EncodeDate(2026, 8, I);
    Insert(Example, Rows, Length(Rows));
  end;
  if not ForceDirectories(TestHistory) then raise Exception.Create('Missing catalog test folder');
  if AddBetterModel then
  begin
    if not SaveCatalog(F.CatalogCachePath, Rows) then raise Exception.Create('Could not write updated catalog');
  end
  else if not SaveCatalog(F.CatalogPath(True), Rows) then
    raise Exception.Create('Could not write catalog fixture');
end;

procedure TAssociationRankingFormTests.OfficialUpdateReloadsAndPreservesSelection;
var F: TOfflineRanking;
begin
  AssertFalse(FForm.BtnUpdateOfficial.Visible);
  FForm.UpdateOfficialClick(nil);
  AssertEquals(0, TOfflineRanking(FForm).OfficialUpdates);
  OpenSaved(FForm, 'OpenAI', '');
  F := TOfflineRanking(FForm);
  AssertFalse(F.BtnUpdateOfficial.Visible);
  SaveOfficialFixture(F, False);
  F.FocusSavedResult(roBundled, True, 'gpt-6.1-terra', 'low');
  AssertTrue(F.BtnUpdateOfficial.Visible and F.BtnUpdateOfficial.Enabled);
  AssertFalse(F.BtnExport.Visible);
  AssertTrue(F.BtnImport.Left + F.BtnImport.Width < F.BtnUpdateOfficial.Left);
  AssertTrue(F.BtnUpdateOfficial.Left + F.BtnUpdateOfficial.Width < F.BtnDetails.Left);
  AssertEquals(0, F.OfficialUpdates);
  F.BtnUpdateOfficial.Click;
  AssertTrue(F.Poll.Enabled);
  AssertFalse(F.BtnUpdateOfficial.Enabled);
  AssertEquals(SCUpdatingOfficial, F.LblStatus.Caption);
  F.UpdateOfficialClick(nil);
  F.PollTimer(nil);
  AssertEquals(1, F.OfficialUpdates);
  AssertEquals(2, F.Approved.RowCount);
  SaveOfficialFixture(F, True);
  F.OfficialTask.Outcome := cusUpdated;
  F.OfficialTask.Ready := True;
  F.PollTimer(nil);
  AssertFalse(F.Poll.Enabled);
  AssertTrue(F.BtnUpdateOfficial.Enabled);
  AssertEquals(CatalogUpdateMessage(cusUpdated), F.LblStatus.Caption);
  AssertEquals(1, F.ViewMode.ItemIndex);
  AssertEquals(3, F.Approved.RowCount);
  AssertEquals('gpt-6-luna', F.Approved.Cells[1,1]);
  AssertEquals(2, F.Approved.Row);
  F.BtnUse.Click;
  AssertEquals('gpt-6.1-terra', F.ChosenModel);
  AssertEquals('low', F.ChosenEffort);
  AssertTrue(F.ChosenComplete);
  AssertEquals(0, Calls);
end;

procedure TAssociationRankingFormTests.OfficialUpdateStaysInItsSourceAndDetaches;
var F: TOfflineRanking; Previous: string; CanClose: Boolean;
begin
  OpenSaved(FForm, 'OpenAI', '');
  F := TOfflineRanking(FForm);
  SaveOfficialFixture(F, False);
  F.FocusSavedResult(roBundled, True, '', '');
  F.BtnUpdateOfficial.Click;
  F.FocusSavedResult(roImported, False, '', '');
  AssertFalse(F.BtnUpdateOfficial.Visible);
  Previous := F.LblStatus.Caption;
  F.OfficialTask.Outcome := cusCurrent;
  F.OfficialTask.Ready := True;
  F.PollTimer(nil);
  AssertEquals(Ord(roImported), Ord(F.SavedOrigin));
  AssertEquals(Previous, F.LblStatus.Caption);
  AssertFalse(F.Poll.Enabled);
  F.FocusSavedResult(roBundled, True, '', '');
  F.BtnUpdateOfficial.Click;
  F.FocusSavedResult(roPersonal, False, '', '');
  F.FocusSavedResult(roBundled, True, '', '');
  AssertFalse(F.BtnUpdateOfficial.Enabled);
  AssertEquals(SCUpdatingOfficial, F.LblStatus.Caption);
  CanClose := False;
  F.FormCloseQuery(nil, CanClose);
  AssertTrue(CanClose);
  AssertFalse(F.Poll.Enabled);
  AssertEquals(2, F.OfficialUpdates);
  AssertEquals(0, Calls);
end;

procedure TAssociationRankingFormTests.OfficialUpdateFailureKeepsCurrentResults;
var F: TOfflineRanking;
begin
  OpenSaved(FForm, 'OpenAI', '');
  F := TOfflineRanking(FForm);
  SaveOfficialFixture(F, False);
  F.FocusSavedResult(roBundled, True, 'gpt-6.1-terra', 'low');
  F.BtnUpdateOfficial.Click;
  F.OfficialTask.Outcome := cusUnavailable;
  F.OfficialTask.Ready := True;
  F.PollTimer(nil);
  AssertEquals(CatalogUpdateMessage(cusUnavailable), F.LblStatus.Caption);
  AssertTrue(F.BtnUpdateOfficial.Enabled);
  AssertTrue(F.BtnUse.Enabled);
  AssertEquals('gpt-6.1-terra', F.Approved.Cells[1,1]);
  AssertEquals(0, Calls);
end;

procedure TAssociationRankingFormTests.CatalogAccumulatesIndependentEvaluationsWithoutSharingCases;
var
  Runs: TCatalogRuns;
  F: TOfflineRanking;
  FileName: string;
  Lines: TStringList;
  I, Count: Integer;
begin
  AdaptiveFixture := True;
  FileName := TestHistory + PathDelim + 'export.json';
  for I := 1 to RequiredCatalogRuns do
  begin
    if I > 1 then
    begin
      FreeAndNil(FForm);
      ConfigureModels;
    end;
    FForm.FailurePolicy.ItemIndex := Ord(bfMedium);
    FForm.ModeChanged(nil);
    AssertFalse(FForm.BtnExport.Visible or FForm.BtnImport.Visible);
    FForm.BtnStart.Click;
    RunUntilStopped;
    Count := Calls;
    AssertTrue(FForm.BtnExport.Visible);
    AssertTrue(FForm.BtnCases.Left + FForm.BtnCases.Width < FForm.BtnExport.Left);
    AssertTrue(FForm.BtnExport.Left + FForm.BtnExport.Width < FForm.BtnDetails.Left);
    if I = 1 then
    begin
      F := TOfflineRanking(FForm);
      F.AllowFiles := True;
      F.CatalogFile := TestHistory + PathDelim + 'live.json';
      F.BtnExport.Click;
      AssertTrue(F.LblStatus.Caption, LoadCatalog(F.CatalogFile, Runs));
      AssertEquals('Live export includes every previous effort', 4, Length(Runs));
      AssertEquals(Count, Calls);
    end;
    OpenSaved(FForm, 'OpenAI', FileName);
    F := TOfflineRanking(FForm);
    AssertEquals(0, F.ResultSource.ItemIndex);
    AssertTrue(F.BtnExport.Visible and F.BtnExport.Enabled);
    AssertTrue(F.BtnImport.Visible);
    F.BtnExport.Click;
    AssertEquals('Confirm per export',1,F.Confirmations);
    AssertTrue(Pos('model IDs', F.Confirmation) > 0);
    AssertTrue(F.LblStatus.Caption, LoadCatalog(FileName, Runs));
    AssertEquals('Two rejected levels, two approvals', I * 4, Length(Runs));
    F.BtnExport.Click;
    AssertEquals(1, F.Confirmations);
    AssertTrue(Pos('already', F.LblStatus.Caption) > 0);
    AssertTrue(LoadCatalog(FileName, Runs));
    AssertEquals(I * 4, Length(Runs));
    F.BtnImport.Click;
    AssertEquals(2, F.ResultSource.ItemIndex);
    AssertFalse(F.BtnExport.Visible);
    AssertTrue(F.BtnDetails.Enabled);
    AssertEquals(I >= RequiredCatalogRuns, F.BtnUse.Enabled);
    AssertEquals(Count, Calls);
  end;
  AssertEquals('Medium', FForm.Approved.Cells[7,1]);
  AssertEquals('4345', FForm.Approved.Cells[4,1]);
  AssertTrue(Pos('3/3', FForm.LblReason.Caption) > 0);
  AssertTrue(Pos('4000', FForm.LblReason.Caption) > 0);
  AssertEquals(3, FForm.Other.RowCount);
  CaptureIfRequested('catalogo-aprovado');
  Lines := TStringList.Create;
  try
    Lines.LoadFromFile(FileName);
    AssertEquals(0, Pos('Peter', Lines.Text));
    AssertEquals(0, Pos('"messages"', Lines.Text));
    AssertEquals(0, Pos('"answer"', Lines.Text));
    AssertEquals(0, Pos('"cases"', Lines.Text));
    AssertEquals(0, Pos('"usd"', Lines.Text));
  finally
    Lines.Free;
  end;
  AssertTrue(SaveCatalog(F.CatalogPath(True), Runs));
  OpenSaved(FForm, 'OpenAI', '');
  FForm.ResultSource.ItemIndex := 1;
  FForm.SourceChanged(nil);
  AssertTrue(FForm.BtnUse.Enabled);
  AssertEquals('Medium', FForm.Approved.Cells[7,1]);
  FForm.ResultSource.ItemIndex := 2;
  FForm.SourceChanged(nil);
  FForm.ViewMode.ItemIndex := 1;
  FForm.ViewChanged(nil);
  AssertEquals('Off', FForm.Approved.Cells[7,1]);
  FForm.BtnUse.Click;
  AssertEquals('gpt-6.1-terra', FForm.ChosenModel);
  AssertEquals('none', FForm.ChosenEffort);
  AssertTrue(FForm.ChosenComplete);
  AssertEquals(Count, Calls);
end;

procedure TAssociationRankingFormTests.InvalidOrCancelledCatalogPreservesLocalResults;
var
  F: TOfflineRanking;
  Runs: TCatalogRuns;
  Lines: TStringList;
  FileName: string;
begin
  FForm.ChkComplete.Checked := False;
  FForm.BtnStart.Click;
  RunUntilStopped;
  FileName := TestHistory + PathDelim + 'export.json';
  OpenSaved(FForm, 'OpenAI', FileName);
  F := TOfflineRanking(FForm);
  F.AllowFiles := False;
  F.BtnExport.Click;
  AssertFalse(FileExists(FileName));
  F.AllowFiles := True;
  F.BtnExport.Click;
  F.BtnImport.Click;
  AssertTrue(LoadCatalog(F.CatalogPath(False), Runs));
  AssertEquals(1, Length(Runs));
  AssertFalse(F.BtnUse.Enabled);
  AssertEquals('', F.Approved.Cells[1,1]);
  AssertTrue(Pos('1 of 3', F.Other.Cells[2,1]) > 0);
  Runs[0].Effort := 'medium';
  AssertTrue(SaveCatalog(FileName, Runs));
  F.AllowFiles := False;
  F.BtnImport.Click;
  AssertTrue(Pos('replaces', F.Confirmation) > 0);
  F.AllowFiles := True;
  AssertTrue(LoadCatalog(F.CatalogPath(False), Runs));
  AssertEquals('none', Runs[0].Effort);
  AssertTrue(SaveCatalog(FileName, nil));
  F.BtnImport.Click;
  AssertTrue(Pos('no evaluations', F.LblStatus.Caption) > 0);
  Lines := TStringList.Create;
  try
    Lines.Text := '{"schema":42,"runs":[]}';
    Lines.SaveToFile(FileName);
    F.BtnImport.Click;
    AssertTrue(Pos('Invalid', F.LblStatus.Caption) > 0);
    AssertTrue(LoadCatalog(F.CatalogPath(False), Runs));
    AssertEquals('none', Runs[0].Effort);
    F.ResultSource.ItemIndex := 0;
    F.SourceChanged(nil);
    F.BtnExport.Click;
    Lines.LoadFromFile(FileName);
    AssertEquals('{"schema":42,"runs":[]}', Trim(Lines.Text));
  finally
    Lines.Free;
  end;
  AssertTrue(F.BtnUse.Enabled);
  AssertEquals('4345', F.Approved.Cells[4,1]);
  Application.QueueAsyncCall(@ReadSavedCase, 0);
  try
    F.BtnDetails.Click;
  finally
    Application.RemoveAsyncCalls(Self);
  end;
  AssertTrue(Pos('Peter', FReviewedPrompt) > 0);
  AssertEquals(10, Calls);
end;

procedure TAssociationRankingFormTests.OfflineCatalogDoesNotAddModelsToTheAccount;
var
  Rows: TCatalogRuns;
  R: TCatalogRun;
  Provider, Folder, FileName, LanguagesDir: string;
  Mode: Boolean;
  N, I: Integer;

  procedure AddSample(const Name: string; Passes: Integer; Points: Double;
    Latency, Output: Integer; Failure: Boolean);
  var J: Integer;
  begin
    R.Model := 'DEMO-' + Name;
    for J := 1 to Passes + Ord(Failure) do
    begin
      R.EvaluatedUTC := EncodeDateTime(2026,12,14,12,J,0,0);
      R.Points := Points;
      R.State := esApproved;
      if Mode then R.Calls := 7 else R.Calls := 10;
      if J > Passes then
      begin
        R.State := esRejected;
        R.Points := 0;
        R.Calls := 2;
      end;
      R.MedianMS := Latency + 25 * (J-2);
      R.DurationMS := Round(R.MedianMS * R.Calls);
      R.InputTokens := R.Calls * 405;
      R.OutputTokens := R.Calls * Output;
      R.TotalTokens := R.InputTokens + R.OutputTokens;
      N := Length(Rows);
      SetLength(Rows, N+1);
      Rows[N] := R;
    end;
  end;

begin
  R := Default(TCatalogRun);
  R.PromptVersion := CurrentPromptVersion;
  R.BenchmarkVersion := CurrentBenchmarkVersion;
  R.Effort := 'default';
  Rows := nil;
  for Provider in BuiltinProviderIds do
    for Mode := False to True do
    begin
      R.Provider := Provider;
      R.Complete := Mode;
      AddSample('Alfa', 3, 98 - 9 * Ord(Mode), 1740, 64, False);
      AddSample('Beta', 3, 93 + 3 * Ord(Mode), 920, 43, False);
      AddSample('Gama', 2, 91, 980, 48, True);
      AddSample('Delta', 1, 92, 1600, 59, False);
      AddSample('Epsilon', 0, 0, 700, 33, True);
    end;
  AssertTrue(ForceDirectories(TestHistory));
  FileName := TestHistory + PathDelim + 'demo.json';
  AssertTrue(SaveCatalog(FileName, Rows));
  Folder := GetEnvironmentVariable('IBIBLIA_RANK_CAPTURE');
  if Folder <> '' then
    AssertTrue(SaveCatalog(IncludeTrailingPathDelimiter(Folder) + 'catalogo-simulado.json', Rows));
  LanguagesDir := ExpandFileName(ExtractFilePath(ParamStr(0)) + '..\languages');
  SetDefaultLang('en', LanguagesDir, 'iBiblia', False);
  try
    SetDefaultLang('pt', LanguagesDir, 'iBiblia', False);
    for I := 0 to High(BuiltinProviderIds) do
    begin
      OpenSaved(FForm, BuiltinProviderIds[I], FileName);
      FForm.BtnImport.Click;
      AssertEquals('DEMO-Alfa', FForm.Approved.Cells[1,1]);
      AssertEquals('DEMO-Beta', FForm.Approved.Cells[1,2]);
      AssertFalse(FForm.BtnUse.Enabled);
      AssertEquals(4, FForm.Other.RowCount);
      if I = 0 then CaptureIfRequested('catalogo-simulado');
      if I = 0 then
      begin
        AssertTrue(SaveCatalog(TOfflineRanking(FForm).CatalogPath(True), Rows));
        FForm.FocusSavedResult(roBundled, False, 'DEMO-Alfa', 'default');
        CaptureIfRequested('catalogo-oficial-pt');
      end;
      FForm.FocusSavedResult(roPersonal, False, '', '');
      AssertEquals(Ord(roPersonal), Ord(FForm.SavedOrigin));
      FForm.FocusSavedResult(roImported, True, 'DEMO-Alfa', 'default');
      AssertEquals(Ord(roImported), Ord(FForm.SavedOrigin));
      AssertEquals(1, FForm.ViewMode.ItemIndex);
      AssertEquals(2, FForm.Approved.Row);
      AssertEquals('DEMO-Beta', FForm.Approved.Cells[1,1]);
      FForm.UseClick(nil);
      AssertEquals('', FForm.ChosenModel);
    end;
  finally
    SetDefaultLang('en', LanguagesDir, 'iBiblia', False);
  end;
  AssertEquals(0, Calls);
end;

procedure TAssociationRankingFormTests.CatalogNeverExportsCustomProviderOrChangesCredentials;
begin
  OpenSaved(FForm, 'custom-local', TestHistory + PathDelim + 'private.json');
  AssertFalse(FForm.ResultSource.Visible or FForm.BtnImport.Visible or FForm.BtnExport.Visible);
  AssertFalse(FForm.BtnUpdateOfficial.Visible);
  FForm.UpdateOfficialClick(nil);
  AssertEquals(0, TOfflineRanking(FForm).OfficialUpdates);
  FForm.ImportClick(nil);
  FForm.ExportClick(nil);
  AssertEquals(0, TOfflineRanking(FForm).Confirmations);
  AssertEquals('', FForm.ChosenModel);
  AssertEquals(0, Calls);
end;
