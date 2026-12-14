procedure ActivateRankingAccount(const ID: string; Models: TStrings);
begin
  ActivateChatGPTSession('fixture-access','Conta de teste',IncHour(LocalTimeToUniversal(Now)),
    Models,Models,ID);
end;

function TPlanLogin.Finished: Boolean;
begin
  Result := True;
end;

function TPlanLogin.Cancel: Boolean;
begin
  Result := True;
end;

function TPlanLogin.RevocationConfirmed: Boolean;
begin
  Result := False;
end;

function TPlanLogin.FirstRegistration: Boolean;
begin
  Result := False;
end;

procedure TPlanLogin.ReadResult(Models: TStrings; out Failure: string);
var Choices: TStringList;
begin
  Failure := '';
  Choices := TStringList.Create;
  try
    Choices.Add('gpt-6.1-terra');
    Choices.Add('modelo-c');
    ActivateRankingAccount('rank-A',Choices);
  finally
    Choices.Free;
  end;
end;

function TPlanRanking.BeginSignIn(const ClientID: string): IAIOptionsTask;
begin
  LoginID := ClientID;
  Result := TPlanLogin.Create;
end;

function TPlanRanking.CreateClient(const Connection: TAIResolvedConnection): TBaseLLMClient;
begin
  if not UsesChatGPTPlan(Connection.Provider) or (Connection.ApiKey <> '') or
    not Connection.UseResponses or Connection.UseNativeJSON or
    (Connection.ChatGPTVersion <> ChatGPTSessionVersion) then
    raise Exception.Create('Unexpected connection');
  Result := TOfflineClient.Create(Connection.Model, '');
end;

function TPlanRanking.ConfirmUsage(const Account, Cases: string; MaxCalls: Integer;
  Resuming, Interrupted: Boolean): Boolean;
begin
  if Account <> 'Conta de teste' then raise Exception.Create('Unexpected account');
  MaxRequests := MaxCalls;
  Summary := Cases;
  IsResume := Resuming;
  Warned := Interrupted;
  Result := ApprovedUsage;
end;

procedure TAssociationRankingFormTests.ConfigurePlan;
var Models: TStringList; Conn: TAIResolvedConnection;
begin
  FreeAndNil(FForm);
  Models := TStringList.Create;
  try
    Models.Add('gpt-6.1-terra');
    Models.Add('modelo-b');
    Models.Add('modelo-c');
    Models.Add('fixture-incomplete');
    ActivateRankingAccount('rank-A',Models);
    Models.Add('api-only');
    Conn := Default(TAIResolvedConnection);
    Conn.Provider := ChatGPTProviderId;
    Conn.Model := 'gpt-6.1-terra';
    Conn.ChatGPTVersion := ChatGPTSessionVersion;
    AssertTrue(TryBuiltinAIProvider(Conn.Provider,Conn.Definition));
    FForm := TPlanRanking.Create(nil);
    FForm.Configure(Conn,Models);
    FForm.FailurePolicy.ItemIndex := Ord(bfStop);
    FForm.ModeChanged(nil);
    TPlanRanking(FForm).ApprovedUsage := True;
  finally
    Models.Free;
  end;
end;

procedure SelectThreeModels(Form: TFrmAssociationRanking);
begin
  Form.Filter.Text := 'modelo-';
  Form.BtnSelect.Click;
  Form.Filter.Clear;
end;

procedure TAssociationRankingFormTests.PlanRequiresConsentAndIgnoresAPIModels;
var D: TFrmRankingUsage; F: TPlanRanking;
begin
  ConfigurePlan;
  F := TPlanRanking(FForm);
  AssertEquals(-1,F.ModelList.Items.IndexOf('api-only'));
  AssertTrue(F.BtnManage.Visible);
  AssertFalse(F.ChkComplete.Checked);
  F.ChkComplete.Checked := True;
  F.ApprovedUsage := False;
  F.BtnStart.Click;
  AssertEquals(0,Calls);
  AssertFalse(F.Running);
  AssertEquals(17,F.MaxRequests);
  AssertTrue(Pos(F.ChkNew.Caption,F.Summary)>0);
  AssertTrue(Pos(F.ChkComplete.Caption,F.Summary)>0);
  AssertEquals(0,Pos('US$',F.LblEstimate.Caption));
  D := TFrmRankingUsage.Create(nil);
  try
    D.Configure('Example',F.Summary,F.MaxRequests,False,False);
    AssertTrue(Pos('17',D.LblCalls.Caption)>0);
    AssertTrue(Pos('gpt-6.1-terra',D.MemoCases.Text)>0);
    AssertTrue(D.ActiveControl = D.BtnCancel);
  finally
    D.Free;
  end;
end;

procedure TAssociationRankingFormTests.AdaptivePlanResumesAtTheCurrentEffort;
var F: TPlanRanking;
begin
  ConfigurePlan;
  F := TPlanRanking(FForm);
  F.FailurePolicy.ItemIndex := Ord(bfMedium);
  F.ModeChanged(nil);
  AdaptiveFixture := True;
  FailAt := 5;
  FailureKind := cfLimit;
  F.BtnStart.Click;
  RunUntilStopped;
  AssertTrue(F.Paused);
  AssertEquals(18, F.MaxRequests);
  AssertEquals('none/0 none/1 none/2 low/2 medium/2 ', EffortLog);
  AssertTrue(F.BtnDetails.Enabled);
  F.BtnPause.Click;
  RunUntilStopped;
  AssertTrue(F.IsResume);
  AssertEquals(10, F.MaxRequests);
  AssertEquals(15, Calls);
  AssertTrue(Pos('medium/2 medium/2 medium/0 ', EffortLog) > 0);
  AssertEquals('Medium', F.Approved.Cells[6,1]);
  AssertEquals('4345', F.Approved.Cells[4,1]);
  AssertEquals(0, Pos('US$', F.LblStatus.Caption));
  AssertTrue(F.BtnUse.Enabled);
end;

procedure TAssociationRankingFormTests.QuotaPausesSecondModelAndResumesOnlyPendingCases;
var F: TPlanRanking; LanguagesDir, Score, Order: string; D: TFrmRankingUsage;
begin
  LanguagesDir := ExpandFileName(ExtractFilePath(ParamStr(0)) + '..\languages');
  SetDefaultLang('en',LanguagesDir,'iBiblia',False);
  try
    SetDefaultLang('pt',LanguagesDir,'iBiblia',False);
    ConfigurePlan;
    F := TPlanRanking(FForm);
    SelectThreeModels(F);
    AssertEquals(30,F.TotalProgress.Max);
    CaptureIfRequested('plano-inicial');
    FailAt := 13;
    FailureKind := cfLimit;
    F.BtnStart.Click;
    RunUntilStopped;
    AssertTrue(F.Paused);
    AssertEquals(13,Calls);
    D := TFrmRankingUsage.Create(nil);
    try
      D.Configure(ChatGPTAccount,F.Summary,F.MaxRequests,False,False);
      CaptureDialogIfRequested(D,'confirmacao');
    finally
      D.Free;
    end;
    AssertEquals(12,F.TotalProgress.Position);
    AssertEquals('gpt-6.1-terra',F.Approved.Cells[1,1]);
    AssertEquals('Plano ChatGPT',F.Approved.Cells[5,1]);
    AssertEquals('modelo-b',F.Other.Cells[0,1]);
    AssertEquals('Inconclusivo',F.Other.Cells[1,1]);
    AssertEquals('modelo-c',F.Other.Cells[0,2]);
    AssertEquals(0,Pos('modelo-c',RequestLog));
    AssertEquals(0,Pos('secret-value',F.LblStatus.Caption+F.LblEstimate.Caption+F.Other.Cells[2,1]));
    AssertTrue(F.BtnDetails.Enabled);
    Score := F.Approved.Cells[2,1];
    Order := F.Approved.Cells[2,0];
    F.SortClick(F.Approved,True,5);
    AssertEquals(Order,F.Approved.Cells[2,0]);
    CaptureIfRequested('plano-pausado');
    F.ApprovedUsage := False;
    F.BtnPause.Click;
    AssertTrue(F.IsResume);
    AssertEquals(18,F.MaxRequests);
    AssertEquals(0,Pos('terra',F.Summary));
    AssertTrue(F.Paused);
    AssertEquals(13,Calls);
    F.ApprovedUsage := True;
    F.BtnPause.Click;
    RunUntilStopped;
    AssertFalse(F.Paused);
    AssertEquals(31,Calls);
    AssertTrue(Pos('modelo-b/1 modelo-b/2 modelo-b/2 modelo-b/3 ',RequestLog)>0);
    AssertEquals(4,F.Approved.RowCount);
    AssertEquals(Score,F.Approved.Cells[2,1]);
    AssertEquals('4345',F.Approved.Cells[4,2]);
    AssertTrue(Pos('Interrupções: 1',F.LblStatus.Caption)>0);
    AssertEquals(0,Pos('US$',F.LblReason.Caption+F.LblStatus.Caption));
    CaptureIfRequested('plano-concluido');
    F.BtnUse.Click;
    AssertEquals('gpt-6.1-terra',F.ChosenModel);
  finally
    SetDefaultLang('en',LanguagesDir,'iBiblia',False);
  end;
end;

procedure TAssociationRankingFormTests.ManualPauseKeepsCasesAndBlocksOtherRegistrations;
var Models: TStringList;
begin
  ConfigurePlan;
  FForm.BtnStart.Click;
  FForm.BtnPause.Click;
  RunUntilStopped;
  AssertTrue(FForm.Paused);
  AssertEquals(1,Calls);
  FForm.BtnPause.Click;
  FForm.BtnPause.Click;
  RunUntilStopped;
  AssertEquals(2,Calls);
  AssertEquals(9,TPlanRanking(FForm).MaxRequests);
  Models := TStringList.Create;
  try
    Models.Add('gpt-6.1-terra');
    ActivateRankingAccount('rank-B',Models);
    FForm.BtnPause.Click;
    AssertTrue(FForm.Paused);
    AssertEquals(2,Calls);
    AssertEquals('',TPlanRanking(FForm).LoginID);
  finally
    Models.Free;
  end;
end;

procedure TAssociationRankingFormTests.RenewalFailureResumesWithOriginalRegistration;
begin
  ConfigurePlan;
  SelectThreeModels(FForm);
  FailAt := 2;
  FailureKind := cfSignIn;
  FForm.BtnStart.Click;
  RunUntilStopped;
  AssertEquals('',ChatGPTSessionClient);
  FForm.BtnPause.Click;
  FForm.PollTimer(nil);
  AssertEquals('rank-A',TPlanRanking(FForm).LoginID);
  AssertEquals(2,Calls);
  FForm.BtnPause.Click;
  RunUntilStopped;
  AssertFalse(FForm.Paused);
  AssertEquals(21,Calls);
  AssertEquals(0,Pos('modelo-b',RequestLog));
  AssertEquals('modelo-b',FForm.Other.Cells[0,1]);
  AssertEquals('modelo-c',FForm.Approved.Cells[1,2]);
end;

procedure TAssociationRankingFormTests.CancelPausedComparisonKeepsQualifiedModel;
begin
  ConfigurePlan;
  SelectThreeModels(FForm);
  FailAt := 11;
  FailureKind := cfInterrupted;
  FForm.BtnStart.Click;
  RunUntilStopped;
  TPlanRanking(FForm).ApprovedUsage := False;
  FForm.BtnPause.Click;
  AssertTrue(TPlanRanking(FForm).Warned);
  FForm.BtnStart.Click;
  AssertFalse(FForm.Paused);
  AssertEquals(11,Calls);
  AssertTrue(FForm.ModelList.Enabled);
  AssertTrue(FForm.BtnUse.Enabled);
  AssertTrue(FForm.Other.Cells[1,1] <> FForm.Other.Cells[1,2]);
  FForm.BtnUse.Click;
  AssertEquals('gpt-6.1-terra',FForm.ChosenModel);
end;

procedure TAssociationRankingFormTests.InvalidPlanDataFailsQualification;
begin
  ConfigurePlan;
  FForm.BtnClear.Click;
  FForm.Filter.Text := 'fixture-incomplete';
  FForm.BtnSelect.Click;
  FForm.FailurePolicy.ItemIndex := Ord(bfRetry);
  FForm.ModeChanged(nil);
  FForm.BtnStart.Click;
  RunUntilStopped;
  AssertEquals(2,Calls);
  AssertFalse(FForm.Paused);
  AssertEquals('',FForm.Approved.Cells[1,1]);
  AssertEquals('fixture-incomplete',FForm.Other.Cells[0,1]);
  AssertFalse(FForm.BtnUse.Enabled);
end;

procedure TAssociationRankingFormTests.PlanRanksTwoModelsByModeAndHonorsAccountPause;
var Guard: TChatGPTUsageGuard;
begin
  ConfigurePlan;
  FForm.Filter.Text := 'modelo-b';
  FForm.BtnSelect.Click;
  FForm.ChkComplete.Checked := True;
  AssertEquals(34,FForm.TotalProgress.Max);
  Guard := TChatGPTUsageGuard.Create(ChatGPTSessionVersion);
  try
    Guard.Pause;
  finally
    Guard.Free;
  end;
  try
    FForm.BtnStart.Click;
    AssertTrue(FForm.Paused);
    AssertTrue(ChatGPTUsagePaused);
    AssertEquals(0,Calls);
    FForm.BtnPause.Click;
    AssertFalse(ChatGPTUsagePaused);
    RunUntilStopped;
    AssertEquals(34,Calls);
    AssertEquals(3,FForm.Approved.RowCount);
    FForm.ViewMode.ItemIndex := 1;
    FForm.ViewChanged(nil);
    AssertEquals(3,FForm.Approved.RowCount);
    AssertEquals('modelo-b',FForm.Approved.Cells[1,2]);
    AssertEquals('3031',FForm.Approved.Cells[4,2]);
  finally
    ResumeChatGPTUsage;
  end;
end;

procedure TAssociationRankingFormTests.PermissionDenialHoldsTheRestOfTheQueue;
begin
  ConfigurePlan;
  SelectThreeModels(FForm);
  FailAt := 1;
  FailureKind := cfUnsupported;
  FForm.BtnStart.Click;
  RunUntilStopped;
  AssertTrue(FForm.Paused);
  AssertEquals(1,Calls);
  AssertEquals(0,Pos('modelo-b',RequestLog));
  AssertEquals(0,Pos('modelo-c',RequestLog));
end;
