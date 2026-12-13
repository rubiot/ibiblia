resourcestring
  SPlanPause = 'Pause';
  SPlanPausing = 'Waiting for the current request to finish before pausing...';
  SPlanPausedHint = 'You can review the completed verses now. Keep this window open to resume the batch.';
  SPlanAPIRetry = 'Retry %d failed verses using the paid API? This may incur additional charges.';
  SPlanReported = 'Tokens reported by ChatGPT: %s';
  SPlanPaused = 'Plan usage paused. %d completed and %d pending.';
  SPlanManage = 'Manage usage';
  SPlanResume = 'Resume with ChatGPT';
  SPlanAPI = 'Continue with API key...';
  SPlanSignIn = 'Sign in again...';
  SPlanCancelLogin = 'Cancel sign-in';
  SPlanBrowser = 'Complete sign-in in your browser using the same ChatGPT account.';
  SPlanAuthorized = 'Signed in. Resume with ChatGPT when you are ready.';
  SPlanDiscard = 'Discard this batch, including all unapplied proposals and pending verses? You cannot resume it after closing this window.';
  SPlanFinish = 'Applying the accepted proposals will end this batch. The %d pending verses will not be processed.';
  SPlanInterrupted = 'The interrupted request may have used your plan or credits. Send that verse again and continue with the remaining verses?';
  SPlanChanged = '%d verses changed in the project. Their previous proposals cannot be applied. Review the changes in a new batch.';
  SPlanStale = 'The verse or its syntagm boundaries changed. Review this verse in a new batch.';
  SPlanNoPending = 'All pending verses changed. Review the available proposals or discard the batch.';
  SPlanSplit = 'Reported tokens · ChatGPT: %s    |    API: %s    |    Estimated API cost: %s';
  SPlanUnknown = 'unavailable';
  SPlanOrigin = 'ChatGPT plan · %s';
  SPlanAPIOrigin = 'API · %s · %s';

procedure TFrmAIProcessing.UpdatePauseControls;
var Paused: Boolean;
begin
  Paused := FStatus = apsPaused;
  BtnCancel.Visible := not Paused;
  BtnPausePlan.Visible := (FStatus = apsRunning) and not FUsingAPI and
    (Length(FReceived) > 1) and Assigned(FManager) and (FManager.PlanModel <> '');
  BtnPausePlan.Enabled := not FPauseRequested;
  BtnManageUsage.Visible := Paused;
  BtnResumePlan.Visible := Paused;
  BtnContinueAPI.Visible := Paused;
  if not Paused then Exit;

  BtnContinueAPI.Enabled := not Assigned(FLoginTask);
  BtnResumePlan.Enabled := FManager.PauseKind <> cfUnsupported;
  if Assigned(FLoginTask) then BtnResumePlan.Caption := SPlanCancelLogin
  else if (FManager.PauseKind = cfSignIn) and not FReauthorized then
    BtnResumePlan.Caption := SPlanSignIn
  else BtnResumePlan.Caption := SPlanResume;
end;

procedure TFrmAIProcessing.EndPausedReview;
begin
  // A paused queue has no worker or outstanding response. Only pending jobs
  // are cancelled. Existing proposals and the user's review stay intact.
  FStatus := apsCancelling;
  FManager.CancelAll;
  PumpProcessing;
end;

function TFrmAIProcessing.CheckChanges: Integer;
var ChangedItems: TStringList; I, Index: Integer;
begin
  Result := 0;
  if not Assigned(FFindChanges) or not Assigned(FManager) or
     (FManager.PlanModel = '') then Exit;
  ChangedItems := TStringList.Create;
  try
    FFindChanges(FOriginalData,FPreviewOptions.TokenizerVersion,ChangedItems);
    for I := 0 to ChangedItems.Count - 1 do
    begin
      Index := StrToInt(ChangedItems[I]);
      if FBatch.IsOutdated(Index) then Continue;
      FBatch.MarkOutdated(Index,SPlanStale);
      Inc(Result);
    end;
    if Result > 0 then
    begin
      FBibleTreeView.AIStatesEnabled := True;
      for I := 0 to ChangedItems.Count - 1 do
        FBibleTreeView.SetVerseAIState(StrToInt(ChangedItems[I]),ImgIndexAIError);
      FBibleTreeView.ClearAllAIStates;
      UpdateReviewPanel;
      MessageDlg(SConfirmation,Format(SPlanChanged,[Result]),mtWarning,[mbOK],0);
    end;
  finally
    ChangedItems.Free;
  end;
end;

procedure TFrmAIProcessing.PollLogin;
var Failure: string;
begin
  if not FLoginTask.Finished then Exit;
  TimerUpdate.Enabled := False;
  try
    FLoginTask.ReadResult(nil,Failure);
    FReauthorized := (Failure = '') and (ChatGPTSessionClient = FManager.PlanAccountID);
  finally
    FLoginTask := nil;
  end;
  UpdatePauseControls;
  UpdateProgress;
  UpdateReviewButtons;
  if Failure <> '' then MessageDlg(SPlanSignIn,Failure,mtError,[mbOK],0);
end;

procedure TFrmAIProcessing.PlanAction(Sender: TObject);
begin
  if (Sender = BtnPausePlan) and (FStatus = apsRunning) and Assigned(FManager) then
  begin
    FPauseRequested := FManager.PauseAfterCurrent;
    UpdatePauseControls;
    UpdateProgress;
    Exit;
  end;
  if (FStatus <> apsPaused) or not Assigned(FManager) or not FManager.IsPaused then Exit;
  if Sender = BtnManageUsage then
  begin
    OpenURL('https://chatgpt.com/settings/usage');
    Exit;
  end;
  try
    if Assigned(FLoginTask) then
    begin
      if (Sender <> BtnResumePlan) or not FLoginTask.Cancel then Exit;
      FLoginTask := nil;
      TimerUpdate.Enabled := False;
    end
    else if (Sender = BtnResumePlan) and (FManager.PauseKind = cfSignIn) and
      not FReauthorized then
    begin
      FLoginTask := StartAIOptionsTask(aoChatGPTLogin,Default(TAIResolvedConnection),
        FManager.PlanAccountID);
      TimerUpdate.Enabled := True;
    end
    else
      ResumePending(Sender = BtnContinueAPI);
    UpdatePauseControls;
    UpdateProgress;
    UpdateReviewButtons;
  except
    on E: Exception do MessageDlg(SAIProcessingTitle,E.Message,mtError,[mbOK],0);
  end;
end;

procedure TFrmAIProcessing.ResumePending(WithAPI: Boolean);
var
  Pending, Stale: TStringList;
  I, Index, Remaining: Integer;
  AvgInput, AvgOutput: Int64;
  Connection: TAIResolvedConnection;
begin
  CheckChanges;
  Pending := TStringList.Create;
  Stale := TStringList.Create;
  try
    FManager.PendingIndexes(Pending);
    for I := 0 to Pending.Count - 1 do
      if FBatch.IsOutdated(StrToInt(Pending[I])) then Stale.Add(Pending[I]);
    Remaining := Pending.Count - Stale.Count;
    if Remaining = 0 then
    begin
      MessageDlg(SConfirmation,SPlanNoPending,mtInformation,[mbOK],0);
      EndPausedReview;
      Exit;
    end;
    if (FManager.PauseKind = cfInterrupted) and
       (Stale.IndexOf(IntToStr(FManager.PausedIndex)) < 0) and
       (MessageDlg(SConfirmation,SPlanInterrupted,mtWarning,[mbYes,mbNo],0) <> mrYes) then Exit;
    if WithAPI then
    begin
      FManager.PlanAverages(AvgInput,AvgOutput);
      if not ConfirmBatchAPI(Self,Remaining,AvgInput,AvgOutput,Connection) then Exit;
    end;
    // Modal prompts may have processed events since the pending count was shown.
    if CheckChanges > 0 then Exit;
    if WithAPI then
    begin
      FManager.ResumeWithAPI(Connection,Stale);
      FUsingAPI := True;
    end
    else FManager.ResumeChatGPT(Stale);

    FReauthorized := False;
    FPauseRequested := False;
    FStatus := apsRunning;
    FBibleTreeView.AIStatesEnabled := True;
    for I := 0 to Pending.Count - 1 do
    begin
      Index := StrToInt(Pending[I]);
      if not FBatch.IsOutdated(Index) then
        FBibleTreeView.SetVerseAIState(Index,ImgIndexAIPending);
    end;
    BtnCancel.Enabled := True;
    BtnClose.Enabled := False;
    TimerUpdate.Enabled := True;
  finally
    Stale.Free;
    Pending.Free;
  end;
end;
