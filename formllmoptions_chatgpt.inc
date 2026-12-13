resourcestring
  rsPlanHint = 'Choose a model above. Requests for one verse at a time use your ChatGPT plan or credits.';
  rsPlanReady = 'Test connection refreshes the model list without sending a verse.';
  rsPlanSession = 'Sign in again after closing iBiblia. Your API keys are kept separately.';
  rsPlanFirst = 'To use your plan, authorize iBiblia in your browser. No API key is required.';
  rsPlanLogin = 'Continue with ChatGPT';
  rsPlanOther = 'Other account...';
  rsPlanEnd = 'Disconnect locally';
  rsPlanCancel = 'Cancel request';
  rsPlanUsage = 'Manage usage';
  rsPlanInfo = 'Preview for one verse at a time. Verses, examples and instructions are sent to OpenAI and may use your ChatGPT plan or credits. The session lasts until you close iBiblia or it expires.';
  rsPlanChoose = 'Choose a model from the account list. Chapters and model ranking are unavailable in this preview.';
  rsPlanSignedOut = 'Sign in below to load the models available to your account.';
  rsPlanSignedIn = 'Using ChatGPT plan · %s';
  rsPlanOpening = 'Finish signing in with your browser. Waiting for authorization and models...';
  rsPlanSelected = 'ChatGPT plan · %s · %s';
  rsPlanWelcome = 'You are using your ChatGPT plan. Eligible requests may use your plan or credits. Select Manage usage to review your limits.';
  rsPlanChecked = 'Connected to ChatGPT. Model list updated. No verse was sent.';

function ModelID(Combo: TComboBox): string;
var P: Integer;
begin
  Result := Combo.Text;
  if Combo.Tag = 1 then
  begin
    // Plan choices show the slug followed by its friendly account-specific name.
    P := Pos('  -  ', Result);
    if P > 0 then SetLength(Result, P - 1);
  end;
end;

procedure TFrmLLMOptions.SwitchModelSource(Combo: TComboBox; const Provider: string;
  var Prior: string);
begin
  if (Combo.Tag = 1) = UsesChatGPTPlan(Provider) then Exit;
  FLoadingSettings := True;
  try
    if UsesChatGPTPlan(Provider) then
    begin
      Prior := Combo.Text;
      Combo.Text := '';
    end
    else Combo.Text := Prior;
  finally
    FLoadingSettings := False;
  end;
end;

procedure TFrmLLMOptions.ShowPlanControls;
var IsPlan, Busy, Connected: Boolean; I: Integer;

  procedure KeyOrPlan(Edit: TLabeledEdit; Info: TLabel; Plan: Boolean);
  begin
    Edit.Visible := not Plan;
    Edit.EditLabel.Visible := not Plan;
    Info.Caption := rsPlanInfo;
    Info.Visible := Plan;
  end;

begin
  Connected := ChatGPTAccount <> '';
  KeyOrPlan(leGlobalKey, lblPlanGlobal, UsesChatGPTPlan(ProviderId(cbGlobalProvider)));
  if lblPlanGlobal.Visible then lblGlobalDescription.Caption := rsPlanSession
  else lblGlobalDescription.Caption := rsGlobalDescription;
  cbGlobalModel.Enabled := not lblPlanGlobal.Visible or Connected;
  leGlobalMaxParallel.Enabled := not lblPlanGlobal.Visible;
  leGlobalMaxRetries.Enabled := not lblPlanGlobal.Visible;
  gbGlobalAdvanced.Enabled := not lblPlanGlobal.Visible;
  if Assigned(FProject) then
  begin
    IsPlan := UsesChatGPTPlan(ProviderId(cbProjectProvider));
    cbModel.Enabled := not FProjectSettings.Inherit[aisModel] and (not IsPlan or Connected);
    KeyOrPlan(leApiKey, lblPlanProject, IsPlan);
    chkInheritKey.Visible := not IsPlan;
    lblKeySource.Visible := not IsPlan;
    for I := 0 to High(FFlowTabs) do
    begin
      KeyOrPlan(FFlowTabs[I].EditApiKey, FFlowTabs[I].PlanInfo, UsesChatGPTPlan(FlowProviderId(I)));
      FFlowTabs[I].PlanInfo.Caption := rsPlanHint;
      FFlowTabs[I].CbModel.Enabled := not FFlowTabs[I].PlanInfo.Visible or Connected;
    end;
  end;
  IsPlan := UsesChatGPTPlan(CurrentProvider);
  btnTest.Visible := not IsPlan;
  btnPortal.Visible := not IsPlan;
  btnModels.Visible := not IsPlan;
  btnPlanLogin.Visible := IsPlan;
  btnPlanOther.Visible := IsPlan;
  btnPlanTest.Visible := IsPlan;
  btnPlanUsage.Visible := IsPlan;
  Busy := Assigned(FPlanTask);
  pcFlows.Enabled := not Busy;
  btnOK.Enabled := not Busy;
  if not IsPlan then Exit;
  if Busy then btnPlanLogin.Caption := rsPlanCancel
  else if Connected then btnPlanLogin.Caption := rsPlanEnd
  else btnPlanLogin.Caption := rsPlanLogin;
  btnPlanOther.Caption := rsPlanOther;
  btnPlanOther.Enabled := not Busy;
  btnPlanUsage.Caption := rsPlanUsage;
  btnPlanTest.Caption := rsConnectionTest;
  btnPlanTest.Enabled := Connected and not Busy;
end;

procedure TFrmLLMOptions.StopPlanTask;
begin
  if not Assigned(FPlanTask) then Exit;
  FPlanTask.Cancel;
  FPlanTask := nil;
end;

procedure TFrmLLMOptions.PlanAction(Sender: TObject);
begin
  if not UsesChatGPTPlan(CurrentProvider) then Exit;
  if Sender = btnPlanUsage then
  begin
    OpenURL('https://chatgpt.com/settings/usage');
    Exit;
  end;
  if Assigned(FPlanTask) then
    StopPlanTask
  else if (Sender = btnPlanLogin) and (ChatGPTAccount <> '') then
    ClearChatGPTSession
  else
  begin
    if Sender = btnPlanTest then FPlanOperation := aoChatGPTRefresh
    else if Sender = btnPlanOther then FPlanOperation := aoChatGPTSwitch
    else FPlanOperation := aoChatGPTLogin;
    FPlanTask := StartAIOptionsTask(FPlanOperation, Default(TAIResolvedConnection));
    FTimer.Enabled := True;
  end;
  FAutoPending := True;
  UpdateTestEnabled;
end;

procedure TFrmLLMOptions.PollPlanTask;
var Failure: string; Welcome: Boolean;
begin
  if not Assigned(FPlanTask) or not FPlanTask.Finished then Exit;
  try
    FPlanTask.ReadResult(nil, Failure);
    Welcome := FPlanTask.FirstRegistration;
  finally
    FPlanTask := nil;
  end;
  FAutoPending := True;
  UpdateTestEnabled;
  if Failure <> '' then
    MessageDlg(rsTestFailedTitle, Failure, mtError, [mbOK], 0)
  else if FPlanOperation = aoChatGPTRefresh then
    MessageDlg(rsTestResultTitle, rsPlanChecked, mtInformation, [mbOK], 0)
  else if Welcome then
    MessageDlg(rsPlanLogin, rsPlanWelcome, mtInformation, [mbOK], 0);
end;
