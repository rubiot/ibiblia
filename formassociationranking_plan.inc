function TFrmAssociationRanking.Consumption: string;
begin
  if FSubscription then Result := Format(SRPlanUsed,[FInterruptions])
  else Result := AmountText(FCost,FWithCost,FCalls);
end;

function TFrmAssociationRanking.ConfirmUsage(const Account, Cases: string;
  MaxCalls: Integer; Resuming, Interrupted: Boolean): Boolean;
var Dialog: TFrmRankingUsage;
begin
  Dialog := TFrmRankingUsage.Create(Self);
  try
    Dialog.PopupMode := pmExplicit;
    Dialog.PopupParent := Self;
    Dialog.Configure(Account,Cases,MaxCalls,Resuming,Interrupted);
    Result := Dialog.ShowModal = mrOK;
  finally
    Dialog.Free;
  end;
end;

function TFrmAssociationRanking.ConfirmPlan: Boolean;
var
  Lines: TStringList;
  I, N, Remaining: Integer;
  Item: TModelEvaluation;
  Mode: Boolean;
begin
  Result := False;
  if (FConnection.ChatGPTVersion <> ChatGPTSessionVersion) or
     (FAccountID <> ChatGPTSessionClient) then
  begin
    LblStatus.Caption := SRPlanSession;
    Exit;
  end;
  Lines := TStringList.Create;
  try
    N := 0;
    if FPaused then
    begin
      for I := FIndex to High(FQueue) do
      begin
        Item := FQueue[I];
        if Policy = bfRetry then Remaining := Length(Item.Entries) - Item.Calls
        else Remaining := Item.MaxCalls - Item.Calls;
        Lines.Add(Format(SRPlanRetry,[Item.Model + ' · ' + EffortText(Item.Effort),
          ViewMode.Items[Ord(Item.Complete)],Remaining]));
        Inc(N,Remaining);
      end;
    end
    else
      for I := 0 to FChecked.Count-1 do
        for Mode := False to True do
        begin
          if Mode and not ChkComplete.Checked then Continue;
          if not Mode and not ChkNew.Checked then Continue;
          Remaining := PlannedCalls(FConnection.Provider,FChecked[I],Policy,FPlan[Mode]);
          Lines.Add(Format(SRPlanCases,[FChecked[I],ViewMode.Items[Ord(Mode)],Remaining]));
          Inc(N,Remaining);
        end;
    if (N = 0) or not ConfirmUsage(ChatGPTAccount,Lines.Text,N,FPaused,
      FPaused and (FPauseKind = cfInterrupted)) then Exit;
    // A modal dialog can process an account change before we start the queue.
    Result := (FConnection.ChatGPTVersion = ChatGPTSessionVersion) and
      (FAccountID = ChatGPTSessionClient);
    if not Result then LblStatus.Caption := SRPlanSession;
  finally
    Lines.Free;
  end;
end;

procedure TFrmAssociationRanking.UpdatePlanControls;
begin
  if not FSubscription then Exit;
  BtnPause.Visible := FPaused or FRunning;
  BtnPause.Enabled := not FStopping and not FPauseRequested;
  BtnStart.Enabled := BtnStart.Enabled and not Assigned(FLogin);
  if Assigned(FLogin) then BtnPause.Caption := SRPlanCancel
  else if not FPaused then BtnPause.Caption := SRPlanPause
  else if FNeedsLogin then BtnPause.Caption := SRPlanSignIn
  else BtnPause.Caption := SRPlanResume;
end;

procedure TFrmAssociationRanking.PauseQueue(Kind: TChatGPTFailureKind; const Failure: string);
var Item: TModelEvaluation;
begin
  Poll.Enabled := False;
  FreeAndNil(FClient);
  FPauseRequested := False;
  FPaused := True;
  FPauseKind := Kind;
  FNeedsLogin := Kind = cfSignIn;
  Item := FQueue[FIndex];
  if Kind <> cfManual then
  begin
    Inc(FInterruptions);
    Item.Pause(Failure);
  end;
  ViewMode.ItemIndex := Ord(Item.Complete);
  FSelected := Item;
  SetRunning(False);
  LblStatus.Caption := Format(SRPlanPaused,[Item.Model + ' · ' + EffortText(Item.Effort),ViewMode.Text,
    Item.Calls+1,Length(Item.Entries),FCalls]);
  LblStatus.Hint := LblStatus.Caption;
  LblEstimate.Caption := SRPlanContinue;
  LblEstimate.Hint := Failure;
  UpdateResults;
end;

procedure TFrmAssociationRanking.ManageClick(Sender: TObject);
begin
  if FSubscription then OpenURL('https://chatgpt.com/settings/usage');
end;

function TFrmAssociationRanking.BeginSignIn(const ClientID: string): IAIOptionsTask;
begin
  Result := StartAIOptionsTask(aoChatGPTLogin,Default(TAIResolvedConnection),ClientID);
end;

procedure TFrmAssociationRanking.PollLogin;
var Failure: string;
begin
  if not FLogin.Finished then Exit;
  Poll.Enabled := False;
  try
    FLogin.ReadResult(nil,Failure);
    if (Failure = '') and (FAccountID = ChatGPTSessionClient) then
    begin
      FConnection.ChatGPTVersion := ChatGPTSessionVersion;
      FNeedsLogin := False;
      LblEstimate.Caption := SRPlanContinue;
    end
    else LblEstimate.Caption := SRPlanFailed;
  finally
    FLogin := nil;
    BtnStart.Enabled := True;
    LblEstimate.Hint := LblEstimate.Caption;
    UpdatePlanControls;
    SelectItem(FSelected);
  end;
end;

procedure TFrmAssociationRanking.PauseClick(Sender: TObject);
var Item: TModelEvaluation;
begin
  if not FSubscription or FStopping then Exit;
  if FRunning then
  begin
    FPauseRequested := True;
    LblStatus.Caption := SRPlanPausing;
    UpdatePlanControls;
    Exit;
  end;
  if not FPaused then Exit;
  if Assigned(FLogin) then
  begin
    if not FLogin.Cancel then Exit;
    Poll.Enabled := False;
    FLogin := nil;
    BtnStart.Enabled := True;
    LblEstimate.Caption := SRPlanFailed;
    LblEstimate.Hint := LblEstimate.Caption;
    UpdatePlanControls;
    SelectItem(FSelected);
    Exit;
  end;
  // A failed refresh clears the session. Keep the original registration
  // for sign-in, and never replace a different account that became active.
  if (ChatGPTSessionClient <> '') and (FAccountID <> ChatGPTSessionClient) then
  begin
    LblStatus.Caption := SRPlanSession;
    Exit;
  end;
  if (ChatGPTAccount = '') and not FNeedsLogin then
  begin
    FNeedsLogin := True;
    LblEstimate.Caption := SRPlanFailed;
    LblEstimate.Hint := LblEstimate.Caption;
    UpdatePlanControls;
    Exit;
  end;
  if FNeedsLogin then
  begin
    if FAccountID = '' then
    begin
      LblStatus.Caption := SRPlanSession;
      Exit;
    end;
    FLogin := BeginSignIn(FAccountID);
    LblEstimate.Caption := SRPlanBrowser;
    LblEstimate.Hint := LblEstimate.Caption;
    Poll.Enabled := True;
    UpdatePlanControls;
    SelectItem(FSelected);
    Exit;
  end;
  Item := FQueue[FIndex];
  if not ConfirmPlan then Exit;
  if (FPauseKind = cfLimit) and ChatGPTUsagePaused then ResumeChatGPTUsage;
  if Item.CanResume then Item.Resume;
  FPaused := False;
  LblEstimate.Caption := SRPlan;
  LblEstimate.Hint := SRPlanContinue;
  SetRunning(True);
  StartNext;
end;
