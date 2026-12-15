function TFrmLLMOptions.ReadGlobalRecommendationData(const Provider: string): TRecommendationData;
begin
  Result := TRecommendationData.Create(Provider, EvaluationHistoryDirectory,
    BundledEvaluationCatalog, '', CachedEvaluationCatalog);
end;

function BalancedNewAssociation(const Choices: TRecommendations): TRecommendationCandidate;
var Choice: TRecommendation;
begin
  for Choice in Choices do
    if rpBalanced in Choice.Profiles then Exit(Choice.Candidate);
  Result := Default(TRecommendationCandidate);
end;

procedure TFrmLLMOptions.RefreshGlobalRecommendation(Verified: Boolean);
var
  Available: TStringList;
  Data: TRecommendationData;
  Source: TRecommendationSource;
  Subscription, Complete, ReadErrors: Boolean;
  I: Integer;

  procedure PrepareBalancedSuggestion;
  var
    Choice: TRecommendationCandidate;
    C: TAIResolvedConnection;
    Fast, Effort: string;
    Index: Integer;
    WasLoading: Boolean;
  begin
    Choice := BalancedNewAssociation(FGlobalRecommendations[False]);
    if Choice.Model = '' then Exit;
    Index := Available.IndexOf(Choice.Model);
    if Index < 0 then Exit;
    if Subscription and ((FCatalogContext.ChatGPTVersion <> ChatGPTSessionVersion) or
      not ChatGPTModelAvailable(Choice.Model)) then Exit;

    // A previously used model can have its own effort even when none is selected.
    C := ConnectionForModel(FCatalogContext, Choice.Model);
    C.ModelSource := asoGlobal;
    ResolveAssociationEfforts(C, ReadProjectAISettings(nil), FGlobalSettings, acsCommon);
    Fast := FastResponseEffort(C.Provider, C.Model);
    Effort := C.AssociationEfforts[False];
    if Effort = '' then Effort := Fast;
    FGlobalBalancedHint := Format(rsGlobalSuggestedBalanced, [Choice.Model]);
    if Effort <> Choice.Effort then
    begin
      FGlobalBalancedHint := FGlobalBalancedHint +
        ' (' + SREffort + ': ' + EffortText(Choice.Effort) + ')';
      Exit;
    end;
    if ReadErrors or not FCanSuggestGlobalModel or (cbGlobalModel.Text <> '') or
      (Fast <> Choice.Effort) then Exit;
    WasLoading := FLoadingSettings;
    FLoadingSettings := True;
    try
      cbGlobalModel.ItemIndex := Index;
      FGlobalSuggestedModel := Choice.Model;
      FGlobalSettings.SetValue(aisModel, Choice.Model);
      FCatalogContext := C;
      RefreshProjectSettings;
    finally
      FLoadingSettings := WasLoading;
    end;
  end;

begin
  FGlobalRecommendations[False] := nil;
  FGlobalRecommendations[True] := nil;
  FGlobalBalancedHint := '';
  FGlobalCatalogVerified := Verified and (pcFlows.ActivePage = tsGlobal) and
    (FContextPage = tsGlobal) and (FCatalogNames.Count > 0);
  if not FGlobalCatalogVerified then
  begin
    UpdateGlobalRecommendation;
    Exit;
  end;
  Subscription := UsesChatGPTPlan(FCatalogContext.Provider);
  if FCatalogContext.Definition.IsBuiltin then Source := rsCombined
  else Source := rsPersonal;
  Available := TStringList.Create;
  try
    Available.CaseSensitive := True;
    Available.UseLocale := False;
    for I := 0 to FCatalogNames.Count - 1 do
      if Subscription then Available.Add(PlanModelID(FCatalogNames[I]))
      else Available.Add(FCatalogNames[I]);

    // Only the verified account list is eligible, never the offline preview.
    try
      Data := ReadGlobalRecommendationData(FCatalogContext.Provider);
      try
        for Complete := False to True do
          FGlobalRecommendations[Complete] := RecommendModels(
            Data.Candidates(Source, Complete, Available), Subscription);
        ReadErrors := Data.ReadError(Source);
      finally
        Data.Free;
      end;
    except
      // A missing or unreadable local history must not block manual configuration.
      on Exception do
      begin
        FGlobalRecommendations[False] := nil;
        FGlobalRecommendations[True] := nil;
        ReadErrors := True;
      end;
    end;
    PrepareBalancedSuggestion;
  finally
    Available.Free;
  end;
  UpdateGlobalRecommendation;
end;

procedure TFrmLLMOptions.UpdateGlobalRecommendation;
var
  Model, Suggestion: string;
  IsNew, IsComplete: Boolean;

  function Recommended(Complete: Boolean): Boolean;
  var Choice: TRecommendation; Effort: string;
  begin
    Effort := FCatalogContext.AssociationEfforts[Complete];
    for Choice in FGlobalRecommendations[Complete] do
      if Choice.Candidate.Model = Model then
      begin
        if Effort = '' then Effort := FastResponseEffort(FCatalogContext.Provider, Model);
        if Choice.Candidate.Effort = Effort then Exit(True);
      end;
    Result := False;
  end;

begin
  Suggestion := '';
  if FGlobalCatalogVerified and (pcFlows.ActivePage = tsGlobal) and
     not (UsesChatGPTPlan(FCatalogContext.Provider) and
       (Assigned(FPlanTask) or (FCatalogContext.ChatGPTVersion <> ChatGPTSessionVersion))) then
  begin
    Model := Trim(ModelID(cbGlobalModel));
    IsNew := Recommended(False);
    IsComplete := Recommended(True);
    if IsNew and IsComplete then Suggestion := rsGlobalRecommendedBoth
    else if IsNew then Suggestion := rsGlobalRecommendedNew
    else if IsComplete then Suggestion := rsGlobalRecommendedComplete
    else Suggestion := FGlobalBalancedHint;
  end;
  lblGlobalRecommendation.Caption := Suggestion;
  lblGlobalRecommendation.Hint := Suggestion;
  lblGlobalRecommendation.ShowHint := Suggestion <> '';
end;
