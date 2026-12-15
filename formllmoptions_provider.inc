resourcestring
  rsProvider = 'Provider';
  rsNewProvider = 'Add...';
  rsEditProvider = 'Edit...';
  rsRemoveProvider = 'Remove...';
  rsKeyPortal = 'Get API key...';
  rsRefreshModels = 'Refresh models';
  rsUseProjectProvider = 'Use project provider';
  rsUnavailableProvider = 'Unavailable provider (%s)';
  rsRemoveQuestion = 'Remove %s from this computer? Projects that use this provider will need to select or add it again. This change is saved when you click OK.';
  rsAddressChanged = 'Use this new API address and remove the previous profile? Projects using the previous address will need to select the new profile.';
  rsDuplicateProvider = 'A provider with this API address already exists. Select it and choose Edit.';
  rsMachine = 'machine defaults';
  rsProject = 'this project';
  rsFlow = 'this flow';
  rsApplication = 'application defaults';
  rsNoModel = 'no model selected';
  rsNoProvider = 'no provider selected';
  rsOptionalNoKey = 'optional, none configured';
  rsEffective = 'Provider: %s (%s)  |  Model: %s (%s)';
  rsEffectiveKey = 'API key: %s';
  rsConnectionTest = 'Test connection';
  rsFlowTest = 'Test this flow';
  rsListLocal = 'Showing built-in model suggestions. You can enter a model ID manually.';
  rsListManual = 'Enter the model ID supplied by this provider.';
  rsCachedModels = 'Models from %s, retrieved %s. You can also enter a model ID.';
  rsCatalogLoading = 'Retrieving the model list...';
  rsCatalogError = 'Could not refresh models: %s. %s';
  rsTesting = 'Testing the current connection...';
  rsTestSuccess = 'Connection successful with %s / %s.';
  rsModelHint = 'Choose a model from the list or type the exact model ID supplied by the provider.';
  rsInactiveFlowKey = 'This flow has a disabled API key. Enable the flow settings before evaluating that key, or choose the model on the project tab.';
  rsKeyBindingError = '%s: the entered API key does not belong to %s. Enter a key for this provider or use an inherited key.';

{$I formllmoptions_chatgpt.inc}
{$I formllmoptions_recommendation.inc}

function ScopeCaption(Source: TAISettingSource): string;
begin
  case Source of
    asoDefault: Result := rsApplication;
    asoGlobal: Result := rsMachine;
    asoProject: Result := rsProject;
    asoFlow: Result := rsFlow;
  end;
end;

function SameCatalog(const A, B: TAIResolvedConnection): Boolean;
begin
  Result := SameText(A.Provider, B.Provider) and (A.ApiKey = B.ApiKey) and
    (A.ChatGPTVersion = B.ChatGPTVersion) and
    (A.Definition.BaseURL = B.Definition.BaseURL) and
    (A.Definition.Protocol = B.Definition.Protocol);
end;

function TFrmLLMOptions.ProviderName(const Id: string): string;
var D: TAIProviderDefinition;
begin
  if Id = '' then Exit(rsNoProvider);
  if FGlobalSettings.TryGetProvider(Id, D) then Result := D.DisplayName
  else Result := Format(rsUnavailableProvider, [Id]);
end;

function TFrmLLMOptions.ProviderId(Combo: TComboBox): string;
var I: Integer;
begin
  Result := '';
  if Combo.ItemIndex < 0 then Exit;
  I := PtrInt(Combo.Items.Objects[Combo.ItemIndex]) - 1;
  if (I >= 0) and (I < FProviderIds.Count) then Result := FProviderIds[I];
end;

procedure TFrmLLMOptions.FillProviders(Combo: TComboBox; const Selected: string;
  InheritedChoice: Boolean);
var Ids: TStringList; I, Index, Selection: Integer; Id: string;
begin
  Ids := TStringList.Create;
  Combo.Items.BeginUpdate;
  try
    FGlobalSettings.ListProviders(Ids);
    if (Selected <> '') and (Selected <> AI_INHERIT_PROJECT_PROVIDER) and
       (Ids.IndexOf(Selected) < 0) then Ids.Add(Selected);
    Combo.Items.Clear;
    Selection := -1;
    if InheritedChoice then
    begin
      Index := FProviderIds.IndexOf(AI_INHERIT_PROJECT_PROVIDER);
      if Index < 0 then Index := FProviderIds.Add(AI_INHERIT_PROJECT_PROVIDER);
      Selection := Combo.Items.AddObject(rsUseProjectProvider, TObject(PtrInt(Index + 1)));
    end;
    for I := 0 to Ids.Count - 1 do
    begin
      Id := Ids[I];
      Index := FProviderIds.IndexOf(Id);
      if Index < 0 then Index := FProviderIds.Add(Id);
      Combo.Items.AddObject(ProviderName(Id), TObject(PtrInt(Index + 1)));
      if SameText(Id, Selected) then Selection := Combo.Items.Count - 1;
    end;
    Combo.ItemIndex := Selection;
  finally
    Combo.Items.EndUpdate;
    Ids.Free;
  end;
end;

procedure TFrmLLMOptions.LoadGlobalKey;
var D: TAIProviderDefinition; ErrorMessage: string;
begin
  FShownGlobalProvider := ProviderId(cbGlobalProvider);
  FShownGlobalKey := '';
  leGlobalKey.EditLabel.Caption := ProviderName(FShownGlobalProvider) + ' - ' + rsLabelApiKey;
  leGlobalKey.Hint := rsGlobalKeyHint;
  leGlobalKey.Enabled := FGlobalSettings.TryGetProvider(FShownGlobalProvider, D) and
    not UsesChatGPTPlan(FShownGlobalProvider);
  if leGlobalKey.Enabled and not FGlobalSettings.TryResolveCredential(
    FShownGlobalProvider, FShownGlobalKey, ErrorMessage) then
  begin
    leGlobalKey.EditLabel.Caption := D.DisplayName + ' - ' + rsMissingApiKey;
    leGlobalKey.Hint := ErrorMessage;
  end;
  leGlobalKey.Text := FShownGlobalKey;
  FEditingGlobalKey := FShownGlobalKey = '';
  btnEditProvider.Enabled := leGlobalKey.Enabled and not D.IsBuiltin;
  btnRemoveProvider.Enabled := btnEditProvider.Enabled;
end;

procedure TFrmLLMOptions.ReloadProviderChoices(const GlobalId: string);
var I: Integer; Old: Boolean;
begin
  Old := FLoadingSettings;
  FLoadingSettings := True;
  try
    FillProviders(cbGlobalProvider, GlobalId, False);
    FGlobalSettings.SetValue(aisProvider, GlobalId);
    LoadGlobalKey;
    if Assigned(FProject) then
    begin
      FillProviders(cbProjectProvider, ProviderId(cbProjectProvider), False);
      for I := 0 to High(FFlowTabs) do
        FillProviders(FFlowTabs[I].CbProvider, ProviderId(FFlowTabs[I].CbProvider), True);
      RefreshProjectSettings;
    end;
  finally
    FLoadingSettings := Old;
  end;
  FAutoPending := True;
  UpdateTestEnabled;
end;

procedure TFrmLLMOptions.ProviderChanged(Sender: TObject);
begin
  if FLoadingSettings then Exit;
  if Sender = cbGlobalProvider then
  begin
    SwitchModelSource(cbGlobalModel, ProviderId(cbGlobalProvider), FGlobalAPIModel);
    CaptureGlobalSettings;
    FLoadingSettings := True;
    try LoadGlobalKey finally FLoadingSettings := False end;
  end
  else
  begin
    EditProjectConnection(Sender);
    SwitchModelSource(cbModel, ProviderId(cbProjectProvider), FProjectAPIModel);
    CaptureProjectSettings;
  end;
  RefreshProjectSettings;
  FAutoPending := True;
  UpdateTestEnabled;
end;

procedure TFrmLLMOptions.ManageProvider(Sender: TObject);
var D, Existing: TAIProviderDefinition; OldId, NewId, Secret, ErrorMessage, OldKey: string;
begin
  CaptureGlobalSettings;
  D := Default(TAIProviderDefinition);
  OldId := '';
  Secret := '';
  try
    if Sender <> btnNewProvider then
    begin
      OldId := ProviderId(cbGlobalProvider);
      if not FGlobalSettings.TryGetProvider(OldId, D) or D.IsBuiltin then Exit;
      if Sender = btnRemoveProvider then
      begin
        if MessageDlg(rsProvider, Format(rsRemoveQuestion, [D.DisplayName]),
          mtConfirmation, [mbYes, mbNo], 0) <> mrYes then Exit;
        FGlobalSettings.RemoveProvider(OldId);
        { Keep the unresolved ID paired with its model until another provider is selected. }
        ReloadProviderChoices(OldId);
        Exit;
      end;
      FGlobalSettings.TryResolveCredential(OldId, Secret, ErrorMessage);
    end;
    OldKey := Secret;
    if not EditAIProvider(Self, D, Secret) then Exit;
    if not SameText(D.Id, OldId) and FGlobalSettings.TryGetProvider(D.Id, Existing) then
      raise EAICredentialError.Create(rsDuplicateProvider);
    if (OldId <> '') and not SameText(D.Id, OldId) and
      (MessageDlg(rsProvider, rsAddressChanged, mtConfirmation, [mbYes, mbNo], 0) <> mrYes) then Exit;
    NewId := FGlobalSettings.PutProvider(D);
    if (Secret <> OldKey) or ((NewId <> OldId) and (Secret <> '')) then
      FGlobalSettings.StageCredential(NewId, Secret);
    if (OldId <> '') and not SameText(NewId, OldId) then FGlobalSettings.RemoveProvider(OldId);
    ReloadProviderChoices(NewId);
  except
    on E: Exception do MessageDlg(rsSettingsError, E.Message, mtError, [mbOK], 0);
  end;
end;

function TFrmLLMOptions.ActiveFlowIndex: Integer;
var I: Integer;
begin
  Result := -1;
  if not Assigned(FProject) then Exit;
  for I := 0 to High(FFlowTabs) do
    if pcFlows.ActivePage = FFlowTabs[I].TabSheet then Exit(I);
end;

function TFrmLLMOptions.ActiveModelControl: TComboBox;
var I: Integer;
begin
  I := ActiveFlowIndex;
  if I >= 0 then Exit(FFlowTabs[I].CbModel);
  if not Assigned(FProject) or (pcFlows.ActivePage = tsGlobal) then Result := cbGlobalModel
  else Result := cbModel;
end;

function TFrmLLMOptions.ActiveRecommendationsButton: TButton;
var I: Integer;
begin
  if pcFlows.ActivePage = tsGlobal then Exit(btnGlobalRecommendations);
  Result := nil;
  if not Assigned(FProject) then Exit;
  if pcFlows.ActivePage = tsProject then Exit(btnProjectRecommendations);
  I := ActiveFlowIndex;
  if (I >= 0) and FFlowTabs[I].chkUseOverride.Checked then
    Result := FFlowTabs[I].BtnRecommendations;
end;

function TFrmLLMOptions.FlowProviderId(Index: Integer): string;
var FlowProvider: string;
begin
  Result := ProviderId(cbProjectProvider);
  if (Index < 0) or not FFlowTabs[Index].chkUseOverride.Checked then Exit;
  FlowProvider := ProviderId(FFlowTabs[Index].CbProvider);
  if (FlowProvider <> '') and (FlowProvider <> AI_INHERIT_PROJECT_PROVIDER) then Result := FlowProvider;
end;

function TFrmLLMOptions.CurrentProvider: string;
begin
  if not Assigned(FProject) or (pcFlows.ActivePage = tsGlobal) then Exit(ProviderId(cbGlobalProvider));
  Result := FlowProviderId(ActiveFlowIndex);
end;

procedure TFrmLLMOptions.ValidateCredentialBindings;
var I: Integer; Scope: TAICredentialScope; Provider: string;
begin
  if not Assigned(FProject) then Exit;
  Provider := ProviderId(cbProjectProvider);
  if not UsesChatGPTPlan(Provider) and not FProjectSettings.InheritApiKey and
    (FProjectSettings.ApiKey <> '') and
    not SameText(FProjectSettings.ApiKeyProvider, Provider) then
    raise EAICredentialError.CreateFmt(rsKeyBindingError, [tsProject.Caption, ProviderName(Provider)]);
  for I := 0 to High(FFlowTabs) do
  begin
    if not FFlowTabs[I].chkUseOverride.Checked or (Trim(FFlowTabs[I].EditApiKey.Text) = '') then Continue;
    if FFlowTabs[I].FlowId = 'association' then Scope := acsAssociation else Scope := acsTranslation;
    Provider := FlowProviderId(I);
    if UsesChatGPTPlan(Provider) then Continue;
    if (Provider = '') or not SameText(FFlowKeyBindings[Scope], Provider) then
      raise EAICredentialError.CreateFmt(rsKeyBindingError,
        [FFlowTabs[I].TabSheet.Caption, ProviderName(Provider)]);
  end;
end;

function TFrmLLMOptions.DraftConnection(RequireModel: Boolean): TAIResolvedConnection;
var Draft: TAIProjectAISettings; AProvider, AModel, Key, Binding: string;
  I: Integer; Scope: TAICredentialScope;
begin
  CaptureGlobalSettings;
  CaptureProjectSettings;
  if not Assigned(FProject) or (pcFlows.ActivePage = tsGlobal) then Draft := ReadProjectAISettings(nil)
  else Draft := FProjectSettings;
  AProvider := ''; AModel := ''; Key := ''; Binding := '';
  I := ActiveFlowIndex;
  Scope := acsCommon;
  if I >= 0 then
    if FFlowTabs[I].FlowId = 'association' then Scope := acsAssociation else Scope := acsTranslation;
  if (I >= 0) and FFlowTabs[I].chkUseOverride.Checked then
  begin
    AProvider := ProviderId(FFlowTabs[I].CbProvider);
    AModel := Trim(ModelID(FFlowTabs[I].CbModel));
    Key := Trim(FFlowTabs[I].EditApiKey.Text);
    if not UsesChatGPTPlan(FlowProviderId(I)) and (Key = '') and (FKeyErrors[Scope] <> '') then
      raise EAICredentialError.Create(FKeyErrors[Scope]);
    Binding := FFlowKeyBindings[Scope];
  end;
  Result := ResolveDraftAIConnection(Draft, FGlobalSettings, AProvider, AModel,
    Key, Binding, RequireModel, Scope);
end;

function TFrmLLMOptions.RankingConnection(Models: TStrings;
  IncludeManualModel: Boolean): TAIResolvedConnection;
var Model: string; I: Integer;
begin
  // Reuse the credential already validated for the visible provider and tab.
  if not FHaveCatalogContext or (FContextPage <> pcFlows.ActivePage) or
     not btnEvaluate.Enabled or not SameText(CurrentProvider, FCatalogContext.Provider) then
    raise EAICredentialError.Create(rsSettingsError);
  Result := FCatalogContext;
  // Setting a combo's text programmatically does not always trigger OnChange.
  Model := Trim(ModelID(cbGlobalModel));
  if Assigned(FProject) and (pcFlows.ActivePage <> tsGlobal) then
  begin
    if not FProjectSettings.Inherit[aisModel] then Model := Trim(ModelID(cbModel));
    I := ActiveFlowIndex;
    if (I >= 0) and FFlowTabs[I].chkUseOverride.Checked and
      (Trim(ModelID(FFlowTabs[I].CbModel)) <> '') then Model := Trim(ModelID(FFlowTabs[I].CbModel));
  end;
  if UsesChatGPTPlan(Result.Provider) then
  begin
    // The editable combo can retain an API ID or a previous account's model.
    ChatGPTModelChoices(Models);
    CheckAIConnectionSession(Result);
    if (Models.Count = 0) or Assigned(FPlanTask) then
      raise EAICredentialError.Create(rsPlanSignedOut);
    for I := 0 to Models.Count - 1 do Models[I] := PlanModelID(Models[I]);
    if ChatGPTModelAvailable(Model) then Result := ConnectionForModel(Result, Model)
    else Result.Model := '';
    Exit;
  end;
  if Model = '' then Result.Model := ''
  else if Model <> Result.Model then Result := ConnectionForModel(Result, Model);
  Models.Assign(FCatalogNames);
  if IncludeManualModel and (Result.Model <> '') and (Models.IndexOf(Result.Model) < 0) then
    Models.Insert(0, Result.Model);
end;

function TFrmLLMOptions.RecommendationConnection(Button: TObject;
  const Original: TAIResolvedConnection; const ChosenModel: string;
  Models: TStrings): TAIResolvedConnection;
begin
  // The account or its catalog may have changed while the modal was open.
  if not Assigned(Button) or (Button <> ActiveRecommendationsButton) or
     not SameCatalog(Original, FCatalogContext) or (Models.IndexOf(ChosenModel) < 0) then
    raise EAICredentialError.Create(rsSettingsError);
  Models.Clear;
  Result := RankingConnection(Models, False);
  if Models.IndexOf(ChosenModel) < 0 then
    raise EAICredentialError.Create(rsSettingsError);
end;

procedure TFrmLLMOptions.ApplyRankedModel(const Connection: TAIResolvedConnection;
  const ChosenModel: string; const PlanClient: string; const ChosenEffort: string;
  ChosenComplete: Boolean);
var
  I: Integer;
  Source: TAISettingSource;
begin
  if (ChosenModel = '') or ((ChosenModel = Connection.Model) and (ChosenEffort = '')) then Exit;
  I := ActiveFlowIndex;
  if (I >= 0) and (FFlowTabs[I].FlowId <> 'association') then Exit;
  if (ChosenEffort <> '') and not SupportsAssociationEffort(Connection.Provider, ChosenModel, ChosenEffort) then
    raise EAICredentialError.Create(rsSettingsError);
  if UsesChatGPTPlan(Connection.Provider) then
  begin
    if not UsesChatGPTPlan(CurrentProvider) or (FContextPage <> pcFlows.ActivePage) or
       Assigned(FPlanTask) then raise EAICredentialError.Create(rsSettingsError);
    // A paused comparison may have renewed this same account's registration.
    if PlanClient = '' then CheckAIConnectionSession(Connection)
    else if PlanClient <> ChatGPTSessionClient then
      raise EAICredentialError.Create(rsSettingsError);
    RequireChatGPTModel(ChosenModel);
    FAutoPending := True;
  end;
  FLoadingSettings := True;
  try
    if I >= 0 then
    begin
      Source := asoFlow;
      if not FFlowTabs[I].chkUseOverride.Checked then
      begin
        // An inactive override can still retain a credential for another endpoint.
        if (Trim(FFlowTabs[I].EditApiKey.Text) <> '') or
          (FKeyErrors[acsAssociation] <> '') then
          raise EAICredentialError.Create(rsInactiveFlowKey);
        if not UsesChatGPTPlan(Connection.Provider) then
          FillProviders(FFlowTabs[I].CbProvider, AI_INHERIT_PROJECT_PROVIDER, True);
        FFlowTabs[I].chkUseOverride.Checked := True;
      end;
      if UsesChatGPTPlan(Connection.Provider) then
        FillProviders(FFlowTabs[I].CbProvider, Connection.Provider, True);
      FFlowTabs[I].CbModel.Text := ChosenModel;
    end
    else if pcFlows.ActivePage = tsProject then
    begin
      Source := asoProject;
      FProjectSettings.Inherit[aisProvider] := False;
      FProjectSettings.Inherit[aisModel] := False;
      FProjectSettings.Values[aisProvider] := Connection.Provider;
      FProjectSettings.Values[aisModel] := ChosenModel;
    end
    else
    begin
      Source := asoGlobal;
      FCanSuggestGlobalModel := False;
      cbGlobalModel.Text := ChosenModel;
      CaptureGlobalSettings;
    end;
    StageRankedAssociationEffort(FProjectSettings, FGlobalSettings, Source,
      Connection, ChosenModel, ChosenEffort, ChosenComplete);
    RefreshProjectSettings;
  finally
    FLoadingSettings := False;
  end;
  UpdateTestEnabled;
end;

procedure TFrmLLMOptions.FlowFieldsChanged(Sender: TObject);
var I: Integer; Scope: TAICredentialScope;
begin
  if FLoadingSettings then Exit;
  I := ActiveFlowIndex;
  if (I >= 0) and (Sender = FFlowTabs[I].EditApiKey) then
  begin
    if FFlowTabs[I].FlowId = 'association' then Scope := acsAssociation else Scope := acsTranslation;
    FFlowKeyBindings[Scope] := CurrentProvider;
    FKeyErrors[Scope] := '';
  end;
  UpdateTestEnabled;
end;

procedure TFrmLLMOptions.ShowConnection;
var C: TAIResolvedConnection; D: TAIProviderDefinition; I: Integer;
  ProviderSource, KeySource, ModelName: string;

  procedure UpdateConnectionHint;
  var Summary: string;
  begin
    // LCL interprets a vertical bar as the end of the pop-up hint.
    Summary := StringReplace(lblConnection.Caption, '|', '·', [rfReplaceAll]);
    if (C.AssociationEfforts[False] <> '') or (C.AssociationEfforts[True] <> '') then
      Summary := Summary + LineEnding + LineEnding + SREffort;
    if C.AssociationEfforts[False] <> '' then
      Summary := Summary + LineEnding + SRNew + ' — ' + EffortText(C.AssociationEfforts[False]);
    if C.AssociationEfforts[True] <> '' then
      Summary := Summary + LineEnding + SRComplete + ' — ' + EffortText(C.AssociationEfforts[True]);
    lblConnection.Hint := Summary;
  end;

begin
  lblConnection.ShowHint := True;
  FConnectionError := '';
  I := ActiveFlowIndex;
  if I >= 0 then btnTest.Caption := rsFlowTest
  else btnTest.Caption := rsConnectionTest;
  FPortal := '';
  if FGlobalSettings.TryGetProvider(CurrentProvider, D) then FPortal := D.KeyURL;
  btnPortal.Enabled := FPortal <> '';
  btnPortal.Visible := btnPortal.Enabled and not UsesChatGPTPlan(CurrentProvider);
  btnEvaluate.Visible := (pcFlows.ActivePage <> tsTranslation) and
    (not UsesChatGPTPlan(CurrentProvider) or (ChatGPTAccount <> ''));
  btnEvaluate.Enabled := False;
  try
    C := DraftConnection(False);
    if UsesChatGPTPlan(C.Provider) then
    begin
      btnTest.Enabled := False;
      btnEvaluate.Enabled := btnEvaluate.Visible and not Assigned(FPlanTask) and
        (FCatalogNames.Count > 0);
      FCatalogContext := C;
      if Assigned(FPlanTask) then
      begin
        case FPlanOperation of
          aoChatGPTRefresh: lblConnection.Caption := rsCatalogLoading;
          aoChatGPTSelect: lblConnection.Caption := rsPlanSelecting;
          aoChatGPTSignOut: lblConnection.Caption := rsPlanSigningOut;
          else lblConnection.Caption := rsPlanOpening;
        end;
      end
      else if ChatGPTAccount = '' then lblConnection.Caption := rsPlanSignedOut
      else if not ChatGPTModelAvailable(C.Model) then
        lblConnection.Caption := Format(rsPlanSignedIn,[ChatGPTAccount]) + LineEnding + rsPlanChoose
      else lblConnection.Caption := Format(rsPlanSelected,[ChatGPTAccount,C.Model]);
      if not Assigned(FPlanTask) and ChatGPTModelAvailable(C.Model) then UpdateConnectionHint
      else lblConnection.Hint := lblConnection.Caption;
      if FPlanReadError <> '' then lblCatalog.Caption := FPlanReadError
      else if cbPlanAccount.Visible then
      begin
        if Assigned(FPlanTask) then lblCatalog.Caption := lblConnection.Caption
        else if ChatGPTAccount = '' then lblCatalog.Caption := rsPlanPick
        else if ChatGPTAccountID = '' then lblCatalog.Caption := rsPlanTemporary
        else if not ChatGPTModelAvailable(C.Model) then lblCatalog.Caption := rsPlanChoose
        else lblCatalog.Caption := rsPlanReady;
      end
      else if (ChatGPTAccount <> '') and (ChatGPTAccountID = '') then
        lblCatalog.Caption := rsPlanTemporary;
      Exit;
    end;
    if Assigned(FTestTask) and (not SameCatalog(C, FTestContext) or
      (C.Model <> FTestContext.Model)) then FTestTask := nil;
    btnTest.Enabled := (C.Model <> '') and not Assigned(FTestTask);
    FCatalogContext := C;
    btnEvaluate.Enabled := btnEvaluate.Visible and not Assigned(FTestTask) and
      ((C.Model <> '') or (FCatalogNames.Count > 0));
    KeySource := ScopeCaption(C.CredentialSource);
    if C.ApiKey = '' then KeySource := rsOptionalNoKey;
    ModelName := C.Model;
    if ModelName = '' then ModelName := rsNoModel;
    ProviderSource := ScopeCaption(C.ProviderSource);
    lblConnection.Caption := Format(rsEffective, [C.Definition.DisplayName, ProviderSource,
      ModelName, ScopeCaption(C.ModelSource)]) + LineEnding + Format(rsEffectiveKey, [KeySource]);
    UpdateConnectionHint;
  except
    on E: Exception do begin
      FTestTask := nil;
      btnTest.Enabled := False;
      lblConnection.Caption := ProviderName(CurrentProvider) + ' - ' + E.Message;
      lblConnection.Hint := lblConnection.Caption;
      if not ((pcFlows.ActivePage = tsGlobal) and leGlobalKey.Enabled and (leGlobalKey.Text = '') and
        (leGlobalKey.Hint = rsGlobalKeyHint) and D.IsBuiltin) then
        FConnectionError := E.Message;
    end;
  end;
end;

procedure TFrmLLMOptions.OpenPortal(Sender: TObject);
begin
  if FPortal <> '' then OpenURL(FPortal);
end;

procedure TFrmLLMOptions.ShowModelNames(Names: TStrings);
var Combo: TComboBox; Typed: string; OldLoading: Boolean; I: Integer;
begin
  FCatalogNames.Assign(Names);
  Combo := ActiveModelControl;
  Typed := ModelID(Combo);
  OldLoading := FLoadingSettings;
  FLoadingSettings := True;
  try
    Combo.Items.Assign(Names);
    Combo.Tag := Ord(UsesChatGPTPlan(CurrentProvider));
    Combo.Text := Typed;
    if Combo.Tag = 1 then
    begin
      Combo.Hint := rsPlanChoose;
      if Typed <> '' then
        for I := 0 to Names.Count-1 do
          if (Names[I] = Typed) or (Pos(Typed + '  -  ',Names[I]) = 1) then
          begin
            Combo.ItemIndex := I;
            Break;
          end;
    end
    else Combo.Hint := rsModelHint;
    Combo.ShowHint := True;
  finally
    FLoadingSettings := OldLoading;
  end;
end;

procedure TFrmLLMOptions.RefreshCatalog(Force: Boolean);
var C: TAIResolvedConnection; D: TAIProviderDefinition; Lists: TStringList;
  Fetched: TDateTime; Available, ContextChanged, Cached, Stale: Boolean;
begin
  if not Assigned(FGlobalSettings) then Exit;
  C := Default(TAIResolvedConnection);
  C.Provider := CurrentProvider;
  Available := False;
  try
    C := DraftConnection(False);
    Available := True;
  except
    on E: EAICredentialError do ;
  end;
  ContextChanged := not FHaveCatalogContext or not SameCatalog(C, FCatalogContext) or
    (FContextPage <> pcFlows.ActivePage);
  if ContextChanged then
  begin
    FCatalogTask := nil;
    FTestTask := nil;
    // A first-use suggestion belongs to the account that supplied the list.
    if (FContextPage = tsGlobal) and (pcFlows.ActivePage = tsGlobal) and
      FCanSuggestGlobalModel and (FGlobalSuggestedModel <> '') and
      (ModelID(cbGlobalModel) = FGlobalSuggestedModel) then
    begin
      FLoadingSettings := True;
      try
        cbGlobalModel.Text := '';
        FGlobalSettings.SetValue(aisModel, '');
        FGlobalSuggestedModel := '';
        RefreshProjectSettings;
      finally
        FLoadingSettings := False;
      end;
      C.Model := '';
      C.AssociationEfforts[False] := '';
      C.AssociationEfforts[True] := '';
    end;
    FCatalogContext := C;
    FContextPage := pcFlows.ActivePage;
    FHaveCatalogContext := True;
  end;
  btnModels.Enabled := Available and not Assigned(FCatalogTask);
  if not (ContextChanged or Force or FAutoPending) then Exit;
  FCatalogError := '';
  Lists := TStringList.Create;
  try
    if UsesChatGPTPlan(C.Provider) then
    begin
      ChatGPTModelChoices(Lists);
      ShowModelNames(Lists);
      RefreshGlobalRecommendation(Available and not Assigned(FPlanTask) and
        (ChatGPTAccount <> '') and (C.ChatGPTVersion = ChatGPTSessionVersion));
      if ChatGPTAccount = '' then lblCatalog.Caption := rsPlanFirst
      else lblCatalog.Caption := rsPlanReady;
      FAutoPending := False;
      Exit;
    end;
    Cached := Available and LoadCachedModels(C.Definition, C.ApiKey, Lists, Fetched);
    Stale := not Cached or (Now - Fetched >= AIModelCacheHours / 24);
    if Cached then FCatalogSource := Format(rsCachedModels, [C.Definition.DisplayName, DateTimeToStr(Fetched)])
    else if FGlobalSettings.TryGetProvider(C.Provider, D) and D.IsBuiltin then
    begin
      FillSupportedModelNames(Lists, D.Id);
      if Lists.Count = 0 then FCatalogSource := rsListManual
      else FCatalogSource := rsListLocal;
    end
    else FCatalogSource := rsListManual;
    ShowModelNames(Lists);
    RefreshGlobalRecommendation(Cached and not Stale);
    if not Assigned(FCatalogTask) then lblCatalog.Caption := FCatalogSource;
    if Available and not Assigned(FCatalogTask) and (Force or (FDialogOpen and FAutoPending and Stale)) then
    begin
      FCatalogTask := StartAIOptionsTask(aoListModels, C);
      lblCatalog.Caption := rsCatalogLoading;
      btnModels.Enabled := False;
      FTimer.Enabled := True;
    end;
    FAutoPending := False;
  finally
    Lists.Free;
  end;
end;

procedure TFrmLLMOptions.PollTasks(Sender: TObject);
var Names: TStringList; Failure: string;
begin
  PollPlanTask;
  Names := TStringList.Create;
  try
    if Assigned(FCatalogTask) and FCatalogTask.Finished then
    begin
      FCatalogTask.ReadResult(Names, Failure);
      FCatalogTask := nil;
      btnModels.Enabled := True;
      if Failure <> '' then
      begin
        FCatalogError := Trim(Format(rsCatalogError, [Failure, '']));
        lblCatalog.Caption := Format(rsCatalogError, [Failure, FCatalogSource]);
      end
      else begin
        ShowModelNames(Names);
        RefreshGlobalRecommendation(True);
        if not Assigned(FTestTask) then ShowConnection;
        FCatalogSource := Format(rsCachedModels, [FCatalogContext.Definition.DisplayName, DateTimeToStr(Now)]);
        lblCatalog.Caption := FCatalogSource;
      end;
      lblCatalog.Hint := lblCatalog.Caption;
      lblCatalog.ShowHint := True;
      ShowConnectionStatus;
    end;
    if Assigned(FTestTask) and FTestTask.Finished then
    begin
      FTestTask.ReadResult(Names, Failure);
      FTestTask := nil;
      ShowConnection;
      ShowConnectionStatus;
      if Failure = '' then
        MessageDlg(rsTestResultTitle, Format(rsTestSuccess, [FTestContext.Definition.DisplayName,
          FTestContext.Model]), mtInformation, [mbOK], 0)
      else MessageDlg(rsTestFailedTitle, Failure, mtError, [mbOK], 0);
    end;
    FTimer.Enabled := Assigned(FTestTask) or Assigned(FCatalogTask) or Assigned(FPlanTask);
  finally
    Names.Free;
  end;
end;

procedure TFrmLLMOptions.CheckModels(Sender: TObject);
begin
  RefreshCatalog(True);
  ShowConnectionStatus;
end;

procedure TFrmLLMOptions.OptionsShown(Sender: TObject);
begin
  FDialogOpen := True;
  FAutoPending := True;
  UpdateTestEnabled;
end;

procedure TFrmLLMOptions.KeyExit(Sender: TObject);
begin
  if FLoadingSettings or not Visible then Exit;
  FAutoPending := True;
  UpdateTestEnabled;
end;

procedure TFrmLLMOptions.OptionsHidden(Sender: TObject);
begin
  StopPlanTask;
  FPlanAccountsLoaded := False;
  FDialogOpen := False;
  if Assigned(FTimer) then FTimer.Enabled := False;
  FTestTask := nil;
  FCatalogTask := nil;
  FContextPage := nil;
  FHaveCatalogContext := False;
  FGlobalCatalogVerified := False;
  FGlobalRecommendations[False] := nil;
  FGlobalRecommendations[True] := nil;
  if Assigned(FCatalogNames) then FCatalogNames.Clear;
  FCatalogContext := Default(TAIResolvedConnection);
  FTestContext := Default(TAIResolvedConnection);
end;
