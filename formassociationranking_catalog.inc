resourcestring
  SCSourceHint = 'Select the source of the results. Each source is stored separately.';
  SCImport = 'Import catalog…';
  SCExport = 'Export results…';
  SCImportHint = 'Open a catalog from a JSON file and keep a separate local copy.';
  SCExportHint = 'Add the latest personal results for this provider to a new or existing catalog.';
  SCFilter = 'Evaluation catalog (*.json)|*.json';
  SCImportCheck = 'Import %d runs from this file (%d for %s)?';
  SCReplace = 'This replaces the previous imported catalog for all providers. Your personal results and the bundled catalog stay intact.';
  SCExportCheck = 'Add %d new runs for %s across both modes? The resulting file will contain %d runs.';
  SCDisclosure = 'The file includes model IDs, dates, settings and metrics. Prompts, responses and account details are excluded. Nothing is uploaded.';
  SCSkipped = 'Skipped %d incompatible or incomplete results.';
  SCNoRuns = 'No compatible personal results to export for this provider.';
  SCExportDone = 'Added %d runs to the catalog. Total runs in the file · %d';
  SCNoChanges = 'These results are already in the file. No changes were made.';
  SCInvalid = 'Invalid or incompatible catalog. No files were changed.';
  SCWriteFailed = 'Could not save the catalog. Check the destination and try again.';
  SCConflict = 'Conflicting runs or catalog size limit reached. The original file was preserved.';
  SCEmpty = 'No results for this provider and mode in the selected catalog.';
  SCNotImported = 'Use Import catalog to open an evaluation file on this computer.';
  SCNoBundled = 'No official evaluations are available locally. You can check for updates.';
  SCNoImportData = 'This file contains no evaluations. The previous catalog was preserved.';
  SCImportDone = 'Imported %d runs. This local copy is separate from the iBiblia catalog.';
  SCImportedNote = 'Imported from a local file. iBiblia has not verified the source of these results.';
  SCBundledNote = 'Official iBiblia evaluations. Viewing this catalog works offline.';
  SCRules = 'At least %d runs must pass with no failures at the same effort. Scores and tokens are averages. Costs use current prices.';
  SCPlanRules = 'At least %d runs must pass with no failures at the same effort. Scores and tokens are averages. Usage is charged to the plan.';
  SCOrder = 'Click a column to sort. Times are medians per call.';
  SCStats = 'Passed %d/%d · Disqualified %d · Unstable %d';
  SCTokens = 'Mean tokens per approved run · Input %s · Output %s';
  SCVersions = 'Test v%d · Prompt v%d · Last run %s';
  SCProvisional = 'Passed %d of %d required runs';
  SCStale = 'Outdated test or prompt';
  SCUnsupported = 'Unsupported effort for this model';
  SCInconsistent = 'Failed in one or more runs';
  SCRejected = 'No run passed the basic cases';

const
  PersonalSource = 0;
  BundledSource = 1;
  ImportedSource = 2;

function TFrmAssociationRanking.SavedOrigin: TRecommendationOrigin;
begin
  case ResultSource.ItemIndex of
    BundledSource: Result := roBundled;
    ImportedSource: Result := roImported;
  else
    Result := roPersonal;
  end;
end;

procedure TFrmAssociationRanking.FocusSavedResult(Origin: TRecommendationOrigin;
  Complete: Boolean; const Model, Effort: string);
const SourceIndex: array[TRecommendationOrigin] of Integer =
  (BundledSource, PersonalSource, ImportedSource);
var Item: TModelEvaluation;
begin
  if not FSavedOnly then Exit;
  if ResultSource.Visible and (SavedOrigin <> Origin) then
  begin
    ResultSource.ItemIndex := SourceIndex[Origin];
    SourceChanged(nil);
  end;
  ViewMode.ItemIndex := Ord(Complete);
  FSelected := nil;
  for Item in FQueue do
    if (Item.Complete = Complete) and (Item.Model = Model) and (Item.Effort = Effort) and
       (Item.State = esApproved) and (Item.BenchmarkVersion = CurrentBenchmarkVersion) and
       (Item.PromptVersion = CurrentPromptVersion) then
    begin
      FSelected := Item;
      Break;
    end;
  UpdateResults;
end;

function TFrmAssociationRanking.IsCatalog: Boolean;
begin
  Result := FSavedOnly and (ResultSource.ItemIndex in [BundledSource, ImportedSource]);
end;

function TFrmAssociationRanking.CatalogPath(Bundled: Boolean): string;
begin
  Result := EvaluationCatalogPath(Bundled);
end;

function TFrmAssociationRanking.CatalogCachePath: string;
begin
  Result := CachedEvaluationCatalog;
end;

procedure TFrmAssociationRanking.CatalogStatus(const MessageText: string; Warning: Boolean);
begin
  LblStatus.Caption := MessageText;
  if not FSavedOnly and (FLastSummary <> '') then
    LblStatus.Caption := MessageText + ' · ' + FLastSummary;
  LblStatus.Hint := LblStatus.Caption;
  if Warning then LblStatus.Font.Color := UIWarningColor
  else LblStatus.Font.Color := UIAccentColor;
end;

function TFrmAssociationRanking.SummaryReason(Item: TModelEvaluation): string;
begin
  Result := '';
  if (Item.BenchmarkVersion <> CurrentBenchmarkVersion) or
    (Item.PromptVersion <> CurrentPromptVersion) then Exit(SCStale);
  case Item.State of
    esInconclusive:
      if not SupportsAssociationEffort(Item.Provider, Item.Model, Item.Effort) then
        Result := SCUnsupported
      else Result := Format(SCProvisional, [Item.Summary.Passed, RequiredCatalogRuns]);
    esUnstable: Result := SCInconsistent;
    esRejected: Result := SCRejected;
  end;
end;

procedure TFrmAssociationRanking.ShowSummary(Item: TModelEvaluation);
  function CountText(Value: Int64): string;
  begin
    if Value < 0 then Result := '—' else Result := IntToStr(Value);
  end;
begin
  with Item.Summary do
  begin
    LblReason.Caption := Item.Model + ' · ' + EffortText(Item.Effort) + ' · ' +
      Format(SCStats, [Passed, Runs, Rejected, Unstable]);
    if Item.State = esApproved then
    begin
      LblReason.Font.Color := UISuccessColor;
      LblReason.Caption := LblReason.Caption + LineEnding +
        Format(SCTokens, [CountText(InputTokens), CountText(OutputTokens)]);
      if not BtnUse.Enabled then
      begin
        LblReason.Font.Color := UIMutedTextColor;
        LblReason.Caption := LblReason.Caption + ' · ' + SRHistoryUnavailable;
      end;
    end
    else
    begin
      if Item.State = esRejected then LblReason.Font.Color := UIErrorColor
      else LblReason.Font.Color := UIWarningColor;
      LblReason.Caption := LblReason.Caption + LineEnding + Item.Reason;
    end;
  end;
end;

function TFrmAssociationRanking.BeginCatalogUpdate: ICatalogUpdateTask;
begin
  Result := StartCatalogUpdate;
end;

procedure TFrmAssociationRanking.UpdateOfficialClick(Sender: TObject);
begin
  if not FSavedOnly or not BtnUpdateOfficial.Visible or (SavedOrigin <> roBundled) or
    Assigned(FOfficialUpdate) then Exit;
  try
    FOfficialUpdate := BeginCatalogUpdate;
  except
    CatalogStatus(CatalogUpdateMessage(cusNetworkError), True);
    Exit;
  end;
  BtnUpdateOfficial.Enabled := False;
  CatalogStatus(SCUpdatingOfficial);
  Poll.Enabled := True;
end;

procedure TFrmAssociationRanking.PollCatalogUpdate;
var Status: TCatalogUpdateStatus;
begin
  if not FOfficialUpdate.Finished then Exit;
  Poll.Enabled := False;
  Status := FOfficialUpdate.Status;
  FOfficialUpdate := nil;
  BtnUpdateOfficial.Enabled := True;
  // The user can continue browsing personal or imported results during the download.
  if SavedOrigin <> roBundled then Exit;
  CatalogStatus(CatalogUpdateMessage(Status), not CatalogUpdateSuccess(Status));
  if CatalogUpdateSuccess(Status) then LoadSavedSource(True);
end;

procedure TFrmAssociationRanking.SourceChanged(Sender: TObject);
begin
  LoadSavedSource(False);
end;

procedure TFrmAssociationRanking.LoadSavedSource(PreserveSelection: Boolean);
var
  Runs: TCatalogRuns;
  Item: TModelEvaluation;
  Bundled, ReadErrors, Found, LoadedOK: Boolean;
  Path, SelectedModel, SelectedEffort: string;
  TestVersion, PromptVersion: Integer;
begin
  if FUpdating or not FSavedOnly then Exit;
  FUpdating := True;
  try
    if PreserveSelection and Assigned(FSelected) then
    begin
      SelectedModel := FSelected.Model;
      SelectedEffort := FSelected.Effort;
      TestVersion := FSelected.BenchmarkVersion;
      PromptVersion := FSelected.PromptVersion;
    end;
    ClearQueue;
    BtnExport.Visible := ResultSource.Visible and not IsCatalog;
    BtnUpdateOfficial.Visible := ResultSource.Visible and (SavedOrigin = roBundled);
    if IsCatalog then
    begin
      Bundled := ResultSource.ItemIndex = BundledSource;
      LblOrder.Caption := SCOrder;
      if FSubscription then LblRules.Caption := Format(SCPlanRules, [RequiredCatalogRuns])
      else LblRules.Caption := Format(SCRules, [RequiredCatalogRuns]);
      Approved.Hint := LblRules.Caption;
      Other.Hint := LblRules.Caption;
      Path := CatalogPath(Bundled);
      if Bundled then LoadedOK := LoadOfficialCatalog(Path, CatalogCachePath, Runs) <> ''
      else LoadedOK := LoadCatalog(Path, Runs);
      if not LoadedOK then
      begin
        if not Bundled and not FileExists(Path) then CatalogStatus(SCNotImported)
        else CatalogStatus(SCInvalid, True);
      end
      else
      begin
        FQueue := SummarizeCatalog(Runs, FConnection.Provider);
        for Item in FQueue do
        begin
          Item.Reason := SummaryReason(Item);
          if (SelectedModel <> '') and (Item.Model = SelectedModel) and
            (Item.Effort = SelectedEffort) and (Ord(Item.Complete) = ViewMode.ItemIndex) and
            (Item.BenchmarkVersion = TestVersion) and (Item.PromptVersion = PromptVersion) then
            FSelected := Item;
        end;
        if not Bundled then CatalogStatus(SCImportedNote)
        else if Length(Runs) = 0 then CatalogStatus(SCNoBundled)
        else if not PreserveSelection then CatalogStatus(SCBundledNote);
      end;
      if Bundled and Assigned(FOfficialUpdate) then CatalogStatus(SCUpdatingOfficial);
    end
    else
    begin
      FQueue := LoadEvaluations(HistoryDirectory, FConnection.Provider, ReadErrors);
      if FSubscription then
      begin
        LblRules.Caption := SRHistoryPlanRules;
        LblOrder.Caption := SROrderPlan;
        Approved.Hint := SRHintPlan;
      end
      else
      begin
        LblRules.Caption := SRHistoryRules;
        LblOrder.Caption := SROrder;
        Approved.Hint := SRHint;
      end;
      Other.Hint := SRNote;
      if ReadErrors then CatalogStatus(SRHistoryReadError, True)
      else CatalogStatus(SRHistoryReady);
    end;
    BtnExport.Enabled := BtnExport.Visible and (Length(FQueue) > 0);
    Found := False;
    for Item in FQueue do
      if Ord(Item.Complete) = ViewMode.ItemIndex then
      begin
        Found := True;
        Break;
      end;
    if not PreserveSelection and not Found and (Length(FQueue) > 0) then
      ViewMode.ItemIndex := Ord(FQueue[0].Complete);
  finally
    FUpdating := False;
  end;
  UpdateResults;
end;

function TFrmAssociationRanking.PickCatalogFile(ForExport: Boolean; out Path: string): Boolean;
var Dialog: TOpenDialog;
begin
  if ForExport then Dialog := TSaveDialog.Create(Self)
  else Dialog := TOpenDialog.Create(Self);
  try
    Dialog.DefaultExt := 'json';
    Dialog.Filter := SCFilter;
    Dialog.Options := [ofPathMustExist, ofNoChangeDir];
    if ForExport then
    begin
      Dialog.Title := SCExport;
      Dialog.FileName := CatalogFileName;
    end
    else
    begin
      Dialog.Title := SCImport;
      Dialog.Options := Dialog.Options + [ofFileMustExist];
    end;
    Result := Dialog.Execute;
    if Result then Path := ExpandFileName(Dialog.FileName);
  finally
    Dialog.Free;
  end;
end;

function TFrmAssociationRanking.ConfirmCatalog(const Title, Preview: string): Boolean;
begin
  Result := MessageDlg(Title, Preview, mtConfirmation, [mbYes, mbNo], 0, mbNo) = mrYes;
end;

procedure TFrmAssociationRanking.ImportClick(Sender: TObject);
var Path, Target, Preview: string; Runs: TCatalogRuns; I, Matches: Integer;
begin
  if not FSavedOnly or not BtnImport.Visible or not PickCatalogFile(False, Path) then Exit;
  if not LoadCatalog(Path, Runs) then
  begin
    CatalogStatus(SCInvalid, True);
    Exit;
  end;
  if Length(Runs) = 0 then
  begin
    CatalogStatus(SCNoImportData, True);
    Exit;
  end;
  Matches := 0;
  for I := 0 to High(Runs) do
    if Runs[I].Provider = FConnection.Provider then Inc(Matches);
  Target := CatalogPath(False);
  Preview := Format(SCImportCheck, [Length(Runs), Matches, LblProvider.Caption]) +
    LineEnding + Path + LineEnding + LineEnding + SCImportedNote;
  if FileExists(Target) then Preview := Preview + LineEnding + SCReplace;
  if not ConfirmCatalog(SCImport, Preview) then Exit;
  if not ForceDirectories(ExtractFileDir(Target)) or not SaveCatalog(Target, Runs) then
  begin
    CatalogStatus(SCWriteFailed, True);
    Exit;
  end;
  ResultSource.ItemIndex := ImportedSource;
  SourceChanged(nil);
  CatalogStatus(Format(SCImportDone, [Length(Runs)]));
end;

procedure TFrmAssociationRanking.ExportClick(Sender: TObject);
var Path, Preview: string; Added, Existing, Original: TCatalogRuns;
    NewCount, Skipped: Integer; Existed: Boolean;

  function Unchanged: Boolean;
  var Latest: TCatalogRuns; I: Integer;
  begin
    if not Existed then Exit(not FileExists(Path));
    if not LoadCatalog(Path, Latest) then Exit(False);
    if Length(Latest) <> Length(Original) then Exit(False);
    for I := 0 to High(Original) do
      if not SameCatalogRun(Original[I], Latest[I]) then Exit(False);
    Result := True;
  end;

begin
  if FRunning or FPaused or IsCatalog or not BtnExport.Visible or not BtnExport.Enabled then Exit;
  Added := ExportableRuns(FQueue, Skipped);
  if Length(Added) = 0 then
  begin
    CatalogStatus(SCNoRuns, True);
    Exit;
  end;
  if not PickCatalogFile(True, Path) then Exit;
  Original := nil;
  Existed := FileExists(Path);
  if Existed and not LoadCatalog(Path, Original) then
  begin
    CatalogStatus(SCInvalid, True);
    Exit;
  end;
  Existing := Original;
  if not MergeCatalog(Existing, Added, NewCount) then
  begin
    CatalogStatus(SCConflict, True);
    Exit;
  end;
  if NewCount = 0 then
  begin
    CatalogStatus(SCNoChanges);
    Exit;
  end;
  Preview := Format(SCExportCheck, [NewCount, LblProvider.Caption, Length(Existing)]) +
    LineEnding + Path + LineEnding + LineEnding + SCDisclosure;
  if Skipped > 0 then Preview := Preview + LineEnding + Format(SCSkipped, [Skipped]);
  if not ConfirmCatalog(SCExport, Preview) then Exit;
  if not Unchanged then CatalogStatus(SCChanged, True)
  else if SaveCatalog(Path, Existing) then CatalogStatus(Format(SCExportDone, [NewCount, Length(Existing)]))
  else CatalogStatus(SCWriteFailed, True);
end;
