resourcestring
  rsPlanHint = 'Choose a model above. Batches use your ChatGPT plan or credits, one verse per request.';
  rsPlanReady = 'Test connection refreshes the model list without sending a verse.';
  rsPlanSession = 'Windows protects saved sessions for this user. Switching accounts takes effect immediately across projects. API keys are kept separately.';
  rsPlanFirst = 'To use your plan, authorize iBiblia in your browser. No API key is required.';
  rsPlanLogin = 'Continue with ChatGPT';
  rsPlanOther = 'Add account...';
  rsPlanEnd = 'Sign out';
  rsPlanAccount = 'ChatGPT account';
  rsPlanPick = 'Select a saved account or add another account.';
  rsPlanSelect = 'Select account...';
  rsPlanSignInAgain = '%s · Sign in again';
  rsPlanSelecting = 'Checking the selected account...';
  rsPlanSigningOut = 'Signing out of ChatGPT...';
  rsPlanTemporary = 'This session cannot be renewed. Sign in again when it expires or after closing iBiblia.';
  rsPlanRevokeWarning = 'Local credentials were removed. OpenAI did not confirm sign-out. Review connected apps in your ChatGPT account.';
  rsPlanConfirm = 'Sign out of %s on this computer? Its saved session and model list will be removed. Other accounts will stay signed in.';
  rsPlanCancel = 'Cancel request';
  rsPlanUsage = 'Manage usage';
  rsPlanInfo = 'Batches send one verse per request to OpenAI, including examples and instructions. This may use your plan or credits. Keep the review window open to resume.';
  rsPlanChoose = 'Choose a model from the account list.';
  rsPlanSignedOut = 'Sign in below to load the models available to your account.';
  rsPlanSignedIn = 'Using ChatGPT plan · %s';
  rsPlanOpening = 'Finish signing in with your browser. Waiting for authorization and models...';
  rsPlanSelected = 'ChatGPT plan · %s · %s';
  rsPlanWelcome = 'You are using your ChatGPT plan. Eligible requests may use your plan or credits. Select Manage usage to review your limits.';
  rsPlanChecked = 'Connected to ChatGPT. Model list updated. No verse was sent.';

function PlanModelID(const Choice: string): string;
var P: Integer;
begin
  // Account choices may show the friendly name after the model slug.
  P := Pos('  -  ', Choice);
  if P > 0 then Result := Copy(Choice, 1, P - 1)
  else Result := Choice;
end;

function ModelID(Combo: TComboBox): string;
begin
  Result := Combo.Text;
  if Combo.Tag = 1 then Result := PlanModelID(Result);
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

procedure TFrmLLMOptions.FillPlanAccounts;
var Names: TStringList; I: Integer; ID: string;
begin
  FPlanAccountsLoaded := True;
  FPlanReadError := ChatGPTSessionError;
  Names := TStringList.Create;
  cbPlanAccount.Items.BeginUpdate;
  try
    cbPlanAccount.Items.Clear;
    try
      ListChatGPTAccounts(FPlanIDs,Names,FSignedOutIDs);
    except
      on E: Exception do
      begin
        FPlanReadError := E.Message;
        FPlanIDs.Clear;
        Exit;
      end;
    end;
    ID := ChatGPTAccountID;
    // A second instance can sign out while this dialog is closed.
    if (ID <> '') and ((FPlanIDs.IndexOf(ID) < 0) or (FSignedOutIDs.IndexOf(ID) >= 0)) then
    begin
      ClearChatGPTSession;
      ID := '';
    end;
    if Names.Count = 0 then Exit;
    for I := 0 to Names.Count - 1 do
      if FSignedOutIDs.IndexOf(FPlanIDs[I]) >= 0 then
        Names[I] := Format(rsPlanSignInAgain,[Names[I]]);
    if ID = '' then
    begin
      FPlanIDs.Insert(0,'');
      if ChatGPTAccount = '' then Names.Insert(0,rsPlanSelect)
      else Names.Insert(0,ChatGPTAccount);
    end;
    cbPlanAccount.Items.Assign(Names);
    cbPlanAccount.ItemIndex := FPlanIDs.IndexOf(ID);
  finally
    cbPlanAccount.Items.EndUpdate;
    Names.Free;
  end;
end;

procedure TFrmLLMOptions.ShowPlanControls;
var IsPlan, Busy, Connected: Boolean; I: Integer; Recommendations: TButton;

  procedure KeyOrPlan(Edit: TLabeledEdit; Info: TLabel; Plan: Boolean);
  begin
    Edit.Visible := not Plan;
    Edit.EditLabel.Visible := not Plan;
    Info.Caption := rsPlanInfo;
    Info.Visible := Plan;
  end;

begin
  IsPlan := UsesChatGPTPlan(CurrentProvider);
  Connected := IsPlan and (ChatGPTAccount <> '');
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
  btnHistory.Visible := pcFlows.ActivePage <> tsTranslation;
  if IsPlan then btnHistory.Left := btnPlanUsage.Left - btnHistory.Width - UIScale(Self,8)
  else btnHistory.Left := lblConnection.Left + lblConnection.Width - btnHistory.Width;
  if btnHistory.Visible then lblCatalog.Width := btnHistory.Left - 2 * lblCatalog.Left
  else if IsPlan then lblCatalog.Width := btnPlanUsage.Left - 2 * lblCatalog.Left
  else lblCatalog.Width := lblConnection.Width;
  Busy := Assigned(FPlanTask);
  btnHistory.Enabled := not Busy and (CurrentProvider <> '');
  Recommendations := ActiveRecommendationsButton;
  if Assigned(Recommendations) then Recommendations.Enabled := btnHistory.Enabled;
  pcFlows.Enabled := not Busy;
  btnOK.Enabled := not Busy;
  cbPlanAccount.Visible := IsPlan and (cbPlanAccount.Items.Count > 0);
  cbPlanAccount.Enabled := not Busy;
  lblPlanAccount.Visible := cbPlanAccount.Visible;
  lblPlanAccount.Caption := rsPlanAccount;
  lblConnection.Visible := not cbPlanAccount.Visible;
  if not IsPlan then Exit;
  btnPlanLogin.Enabled := not Busy or (FPlanOperation <> aoChatGPTSignOut);
  if Busy and (FPlanOperation <> aoChatGPTSignOut) then btnPlanLogin.Caption := rsPlanCancel
  else if Connected then btnPlanLogin.Caption := rsPlanEnd
  else if cbPlanAccount.Visible then btnPlanLogin.Caption := rsPlanSelect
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
  if (FPlanOperation = aoChatGPTSignOut) or not FPlanTask.Cancel then Exit;
  FPlanTask := nil;
  FPlanAccountsLoaded := False;
end;

procedure TFrmLLMOptions.PlanCloseQuery(Sender: TObject; var CanClose: Boolean);
begin
  StopPlanTask;
  CanClose := not Assigned(FPlanTask);
end;

procedure TFrmLLMOptions.PlanAction(Sender: TObject);
var ID: string; I: Integer;
begin
  if not UsesChatGPTPlan(CurrentProvider) then Exit;
  if Sender = btnPlanUsage then
  begin
    OpenURL('https://chatgpt.com/settings/usage');
    Exit;
  end;
  if Assigned(FPlanTask) then
    StopPlanTask
  else if (Sender = btnPlanLogin) and (ChatGPTAccount <> '') and (ChatGPTAccountID = '') then
  begin
    FPlanAccountsLoaded := False;
    ClearChatGPTSession;
  end
  else
  begin
    ID := '';
    if Sender = cbPlanAccount then
    begin
      I := cbPlanAccount.ItemIndex;
      if (I < 0) or (I >= FPlanIDs.Count) then Exit;
      ID := FPlanIDs[I];
      if (ID = '') or (ID = ChatGPTAccountID) then Exit;
      if FSignedOutIDs.IndexOf(ID) >= 0 then FPlanOperation := aoChatGPTLogin
      else FPlanOperation := aoChatGPTSelect;
    end
    else if Sender = btnPlanTest then
    begin
      FPlanOperation := aoChatGPTRefresh;
      ID := ChatGPTAccountID;
    end
    else if Sender = btnPlanOther then FPlanOperation := aoChatGPTSwitch
    else if ChatGPTAccountID <> '' then
    begin
      if MessageDlg(rsPlanEnd,Format(rsPlanConfirm,[ChatGPTAccount]),
        mtConfirmation,[mbYes,mbNo],0) <> mrYes then Exit;
      ID := ChatGPTAccountID;
      FPlanOperation := aoChatGPTSignOut;
    end
    else if cbPlanAccount.Visible then
    begin
      cbPlanAccount.DroppedDown := True;
      Exit;
    end
    else FPlanOperation := aoChatGPTLogin;
    FPlanTask := StartAIOptionsTask(FPlanOperation, Default(TAIResolvedConnection),ID);
    FTimer.Enabled := True;
  end;
  FAutoPending := True;
  UpdateTestEnabled;
end;

procedure TFrmLLMOptions.PollPlanTask;
var Failure: string; Welcome, Revoked: Boolean; Combo: TComboBox;
begin
  if not Assigned(FPlanTask) or not FPlanTask.Finished then Exit;
  try
    FPlanTask.ReadResult(nil, Failure);
    Welcome := FPlanTask.FirstRegistration;
    Revoked := FPlanTask.RevocationConfirmed;
  finally
    FPlanTask := nil;
    FPlanAccountsLoaded := False;
  end;
  if (Failure = '') and (FPlanOperation in [aoChatGPTSelect,aoChatGPTSwitch,aoChatGPTLogin]) then
  begin
    Combo := ActiveModelControl;
    if (Combo.Tag = 1) and Combo.Enabled and not ChatGPTModelAvailable(ModelID(Combo)) then
    begin
      FLoadingSettings := True;
      try
        Combo.ItemIndex := -1;
        Combo.Text := '';
      finally
        FLoadingSettings := False;
      end;
    end;
  end;
  FAutoPending := True;
  UpdateTestEnabled;
  if Failure <> '' then
    MessageDlg(rsTestFailedTitle, Failure, mtError, [mbOK], 0)
  else if (FPlanOperation = aoChatGPTSignOut) and not Revoked then
    MessageDlg(rsPlanEnd, rsPlanRevokeWarning, mtWarning, [mbOK], 0)
  else if FPlanOperation = aoChatGPTRefresh then
    MessageDlg(rsTestResultTitle, rsPlanChecked, mtInformation, [mbOK], 0)
  else if Welcome then
    MessageDlg(rsPlanLogin, rsPlanWelcome, mtInformation, [mbOK], 0);
end;
