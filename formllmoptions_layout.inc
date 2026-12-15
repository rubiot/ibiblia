procedure TFrmLLMOptions.DoShow;
begin
  inherited DoShow;
  // The native page has its final width only after its window is created.
  if Assigned(FGlobalSettings) then LayoutConnectionControls;
end;

{ The connection commands follow the active settings scope. On the global page
  the same controls live beside the key or in the collapsible panel. }
procedure TFrmLLMOptions.LayoutConnectionControls;
var
  Global, IsPlan, Busy: Boolean;
  X, Y, Gap, I, Order: Integer;
  Tools: TPanel;

  procedure Place(Control: TWinControl; Container: TWinControl; ALeft, ATop,
    AWidth: Integer; Edges: TAnchors; Order: Integer);
  begin
    if Control.Parent <> Container then Control.Parent := Container;
    Control.Anchors := Edges;
    Control.SetBounds(ALeft, ATop, AWidth, Control.Height);
    if Control.TabOrder <> Order then Control.TabOrder := Order;
  end;

  procedure PlaceTool(Button: TButton; AWidth: Integer);
  begin
    Place(Button, Tools, X, 0, UIScale(Self, AWidth), [akLeft,akTop], Order);
    if Button.Visible then Inc(X, Button.Width + Gap);
    Inc(Order);
  end;

begin
  Global := pcFlows.ActivePage = tsGlobal;
  IsPlan := UsesChatGPTPlan(CurrentProvider);
  Busy := Assigned(FPlanTask);
  Gap := UIScale(Self, 8);
  lblCatalog.Visible := False;
  lblConnection.Visible := False;
  pcFlows.SetBounds(pcFlows.Left, pcFlows.Top, ClientWidth - 2 * pcFlows.Left,
    ClientHeight - pcFlows.Top - UIScale(Self, IfThen(IsPlan and not Global, 122, 70)));
  if Global then
  begin
    X := btnGlobalRecommendations.Left;
    Y := leGlobalKey.Top - UIScale(Self, 3);
    Place(btnPortal, sbGlobal, X, Y, btnGlobalRecommendations.Width, [akTop,akRight], 3);
    Place(btnModels, pnlGlobalAdvanced, 0, 0, UIScale(Self, 152), [akTop,akLeft], 0);
    Place(btnEvaluate, pnlGlobalAdvanced, IfThen(IsPlan, 0, btnModels.Width + Gap),
      0, UIScale(Self, 182), [akTop,akLeft], 1);
    if btnEvaluate.Visible then X := btnEvaluate.Left + btnEvaluate.Width + Gap
    else X := 0;
    Place(btnHistory, pnlGlobalAdvanced, X, 0, UIScale(Self, 166), [akTop,akLeft], 2);
    if not IsPlan then Exit;
    btnPlanTest.Visible := (ChatGPTAccount <> '') and not Busy;
    btnPlanTest.SetBounds(btnTest.Left, btnOK.Top, btnTest.Width, btnTest.Height);
    btnPlanOther.Visible := cbPlanAccount.Visible or (ChatGPTAccount <> '');
    btnPlanUsage.Visible := ChatGPTAccount <> '';
    if cbPlanAccount.Parent <> sbGlobal then
      cbPlanAccount.AnchorToNeighbour(akRight, 0, nil);
    Place(btnPlanUsage, sbGlobal, btnGlobalRecommendations.Left, btnAdvanced.Top,
      btnGlobalRecommendations.Width, [akTop,akRight], 10);
    X := cbGlobalProvider.Left + cbGlobalProvider.Width;
    if Busy then
      // The pages are disabled during login. Cancel must still be reachable.
      Place(btnPlanLogin, Self, btnTest.Left, btnTest.Top, UIScale(Self, 160), [akLeft,akBottom], 1)
    else if btnPlanOther.Visible then
    begin
      Dec(X, UIScale(Self, 160));
      Place(btnPlanLogin, sbGlobal, X, Y, UIScale(Self, 160), [akTop,akRight], 5);
      Dec(X, Gap);
    end
    else
      Place(btnPlanLogin, sbGlobal, leGlobalKey.Left, Y, UIScale(Self, 224), [akTop,akLeft], 2);
    Dec(X, UIScale(Self, 150));
    Place(btnPlanOther, sbGlobal, X, Y, UIScale(Self, 150), [akTop,akRight], 4);
    lblPlanAccount.Parent := sbGlobal;
    lblPlanAccount.Anchors := [akLeft,akTop];
    if not cbPlanAccount.Visible and (ChatGPTAccount <> '') then
    begin
      // A temporary session has no entry in the saved accounts list.
      lblPlanAccount.Caption := ChatGPTAccount;
      lblPlanAccount.Visible := True;
      lblPlanAccount.SetBounds(leGlobalKey.Left, Y + UIScale(Self, 6),
        X - Gap - leGlobalKey.Left, UIScale(Self, 22));
    end
    else
      lblPlanAccount.SetBounds(leGlobalKey.Left, leGlobalKey.Top - UIScale(Self, 23),
        X - Gap - leGlobalKey.Left, UIScale(Self, 22));
    Place(cbPlanAccount, sbGlobal, leGlobalKey.Left, leGlobalKey.Top,
      X - Gap - leGlobalKey.Left, [akLeft,akRight,akTop], 1);
    // Keep the gap when Windows recalculates the scroll box after the form opens.
    cbPlanAccount.AnchorToNeighbour(akRight, Gap, btnPlanOther);
    Exit;
  end;

  I := ActiveFlowIndex;
  if I >= 0 then Tools := FFlowTabs[I].PnlTools else Tools := pnlProjectTools;
  X := 0;
  Order := 0;
  PlaceTool(btnModels, 144);
  PlaceTool(btnPortal, 156);
  PlaceTool(btnEvaluate, 175);
  PlaceTool(btnHistory, 158);
  if not IsPlan then Exit;

  // A single account selector is shared by the three project pages.
  X := btnCancel.BoundsRect.Right;
  Y := ClientHeight - UIScale(Self, 110);
  btnPlanTest.Visible := (ChatGPTAccount <> '') and not Busy;
  btnPlanTest.SetBounds(btnTest.Left, btnOK.Top, btnTest.Width, btnTest.Height);
  btnPlanUsage.Visible := ChatGPTAccount <> '';
  btnPlanOther.Visible := cbPlanAccount.Visible or btnPlanUsage.Visible;
  if cbPlanAccount.Parent <> Self then
    cbPlanAccount.AnchorToNeighbour(akRight, 0, nil);
  Place(btnPlanUsage, Self, X - UIScale(Self, 144), Y, UIScale(Self, 144), [akRight,akBottom], 5);
  if btnPlanUsage.Visible then X := btnPlanUsage.Left - Gap;
  if btnPlanOther.Visible then
  begin
    Place(btnPlanLogin, Self, X - UIScale(Self, 160), Y, UIScale(Self, 160), [akRight,akBottom], 4);
    X := btnPlanLogin.Left - Gap;
  end
  else Place(btnPlanLogin, Self, btnTest.Left, Y, UIScale(Self, 228), [akLeft,akBottom], 4);
  Place(btnPlanOther, Self, X - UIScale(Self, 148), Y, UIScale(Self, 148), [akRight,akBottom], 3);
  X := btnPlanOther.Left - Gap - btnTest.Left;
  Place(cbPlanAccount, Self, btnTest.Left, Y + UIScale(Self, 3), X, [akLeft,akRight,akBottom], 2);
  cbPlanAccount.AnchorToNeighbour(akRight, Gap, btnPlanOther);
  lblPlanAccount.Parent := Self;
  lblPlanAccount.Anchors := [akLeft,akRight,akBottom];
  lblPlanAccount.Visible := not cbPlanAccount.Visible and (ChatGPTAccount <> '');
  if lblPlanAccount.Visible then
  begin
    lblPlanAccount.Caption := ChatGPTAccount;
    lblPlanAccount.SetBounds(btnTest.Left, Y + UIScale(Self, 6), X, UIScale(Self, 22));
  end;
end;

procedure TFrmLLMOptions.EditProjectConnection(Sender: TObject);
begin
  if not Assigned(FProject) or (pcFlows.ActivePage <> tsProject) or
    not gbCommonSettings.Visible then Exit;
  // Opening the editor keeps all inheritance flags until a field actually changes.
  if (Sender = cbProjectProvider) or (Sender = cbModel) then
  begin
    FProjectSettings.Inherit[aisProvider] := False;
    FProjectSettings.Inherit[aisModel] := False;
  end
  else if (Sender = leApiKey) and (Trim(leApiKey.Text) <> '') then
    FProjectSettings.InheritApiKey := False;
end;

procedure TFrmLLMOptions.LayoutProjectSections;
var Editing: Boolean;
begin
  Editing := gbCommonSettings.Visible;
  pnlProjectAdvanced.Width := btnCustomizeProject.BoundsRect.Right - pnlProjectAdvanced.Left;
  gbProjectProcessing.Width := pnlProjectAdvanced.Width;
  pnlProjectTools.Width := pnlProjectAdvanced.Width;
  btnCopyGlobal.Width := pnlProjectAdvanced.Width - btnCopyGlobal.Left;
  lblProjectFields.Visible := not Editing;
  lblProjectConnection.Visible := not Editing;
  lblProjectNote.Visible := not Editing;
  if Editing then
  begin
    btnCustomizeProject.Caption := rsProjectHideConnection;
    btnProjectAdvanced.Top := gbCommonSettings.BoundsRect.Bottom + UIScale(Self, 12);
  end
  else
  begin
    btnCustomizeProject.Caption := rsProjectCustomize;
    btnProjectAdvanced.Top := lblProjectNote.BoundsRect.Bottom + UIScale(Self, 12);
  end;
  if pnlProjectAdvanced.Visible then btnProjectAdvanced.Caption := rsHideAdvanced
  else btnProjectAdvanced.Caption := rsShowAdvanced;
  pnlProjectAdvanced.Top := btnProjectAdvanced.BoundsRect.Bottom + UIScale(Self, 12);
end;

procedure TFrmLLMOptions.ToggleProjectSection(Sender: TObject);
begin
  if Sender = btnCustomizeProject then
    gbCommonSettings.Visible := not gbCommonSettings.Visible
  else pnlProjectAdvanced.Visible := not pnlProjectAdvanced.Visible;
  sbProject.VertScrollBar.Position := 0;
  LayoutProjectSections;
  FitExpandedPage(pnlProjectAdvanced.Visible);
  RefreshProjectSettings;
  UpdateTestEnabled;
end;

procedure TFrmLLMOptions.RefreshScopeSummary;
var
  I: Integer;
  C: TAIResolvedConnection;
  Provider, Model, Source, Account, Overrides: string;
  IsPlan, CustomModel: Boolean;
  Summary: TLabel;

  procedure AddOverride(const Caption: string);
  begin
    if Overrides <> '' then Overrides := Overrides + '  ·  ';
    Overrides := Overrides + Caption;
  end;

begin
  if not Assigned(FProject) or (pcFlows.ActivePage = tsGlobal) then Exit;
  I := ActiveFlowIndex;
  C := FCatalogContext;
  Provider := ProviderName(CurrentProvider);
  IsPlan := UsesChatGPTPlan(CurrentProvider);
  if FConnectionError = '' then
  begin
    Model := C.Model;
    Source := ScopeCaption(C.ModelSource);
    if C.ApiKey = '' then Account := rsOptionalNoKey
    else Account := rsCredentialReady + ' (' + ScopeCaption(C.CredentialSource) + ')';
  end
  else
  begin
    // Keep the edited model visible even when the connection cannot yet be resolved.
    Model := ModelID(cbModel);
    if FProjectSettings.Inherit[aisModel] then Source := rsMachine else Source := rsProject;
    if (I >= 0) and FFlowTabs[I].chkUseOverride.Checked and
       (Trim(ModelID(FFlowTabs[I].CbModel)) <> '') then
    begin
      Model := ModelID(FFlowTabs[I].CbModel);
      Source := rsFlow;
    end;
    Account := rsCredentialUnavailable;
  end;
  if Model = '' then Model := rsNoModel;
  if IsPlan then
  begin
    Account := ChatGPTAccount;
    if Account = '' then Account := rsAccountNotConnected;
  end;
  if I >= 0 then
  begin
    Summary := FFlowTabs[I].LblConnectionSummary;
    if Model <> rsNoModel then Model := Model + ' (' + Source + ')';
    Summary.Caption := Provider + '  ·  ' + Model;
    if C.OverridesChatGPTPlan then Summary.Caption := Summary.Caption + LineEnding + rsAPIBilling
    else if FFlowTabs[I].chkUseOverride.Checked then
      Summary.Caption := Summary.Caption + LineEnding + rsScopedFlowConnection;
    Summary.Hint := lblConnection.Hint;
    Summary.ShowHint := True;
    Exit;
  end;

  Overrides := '';
  CustomModel := not FProjectSettings.Inherit[aisProvider] or not FProjectSettings.Inherit[aisModel];
  if CustomModel then AddOverride(rsProvider + ' / ' + rsLabelModel);
  if not IsPlan and not FProjectSettings.InheritApiKey then AddOverride(rsLabelApiKey);
  if not FProjectSettings.Inherit[aisMaxParallel] then AddOverride(rsLabelMaxParallel);
  if not FProjectSettings.Inherit[aisMaxRetries] then AddOverride(rsLabelMaxRetries);
  if not FProjectSettings.Inherit[aisRetryDelay] then AddOverride(rsCustomInterval);
  if not FProjectSettings.Inherit[aisAutoSaveInterval] then AddOverride(rsCustomAutosave);
  if Overrides = '' then lblProjectDescription.Caption := rsProjectDefaults
  else lblProjectDescription.Caption := rsProjectCustomized;
  lblProjectOverrides.Caption := Overrides;
  lblProjectOverrides.Hint := Overrides;
  lblProjectFields.Caption := rsProvider + LineEnding + LineEnding + rsLabelModel + LineEnding + LineEnding;
  if IsPlan then lblProjectFields.Caption := lblProjectFields.Caption + rsPlanAccount
  else lblProjectFields.Caption := lblProjectFields.Caption + rsLabelApiKey;
  lblProjectConnection.Caption := Provider + LineEnding + LineEnding + Model +
    LineEnding + LineEnding + Account;
  lblProjectConnection.Hint := lblConnection.Hint;
  if C.OverridesChatGPTPlan then lblProjectNote.Caption := rsAPIBilling
  else lblProjectNote.Caption := rsProjectPendingSave;
end;

procedure TFrmLLMOptions.ShowConnectionStatus;
var Status: string; Combo: TComboBox;
begin
  RefreshScopeSummary;
  Combo := ActiveModelControl;
  Status := FConnectionError;
  if UsesChatGPTPlan(CurrentProvider) then
  begin
    if Assigned(FPlanTask) then Status := lblConnection.Caption
    else if FPlanReadError <> '' then Status := FPlanReadError
    else if (ChatGPTAccount <> '') and (ChatGPTAccountID = '') then Status := rsPlanTemporary
    else if (ChatGPTAccount <> '') and not ChatGPTModelAvailable(FCatalogContext.Model) then
      Status := rsPlanChoose;
    Combo.Hint := rsPlanChoose;
  end
  else
  begin
    Combo.Hint := FCatalogSource;
    if Assigned(FTestTask) then Status := rsTesting
    else if Assigned(FCatalogTask) then Status := rsCatalogLoading
    else if (Status = '') and (FCatalogError <> '') then Status := FCatalogError;
  end;
  if lblConnection.Hint <> '' then
    Combo.Hint := Combo.Hint + LineEnding + lblConnection.Hint;
  if (Status <> '') and ((Status = FConnectionError) or (Status = FCatalogError) or
    (Status = FPlanReadError)) then lblGlobalStatus.Font.Color := UIErrorColor
  else lblGlobalStatus.Font.Color := UITextColor;
  lblGlobalStatus.Caption := Status;
  lblGlobalStatus.Hint := Status;
  lblGlobalStatus.Visible := Status <> '';
end;

procedure TFrmLLMOptions.ChangeGlobalKey(Sender: TObject);
begin
  FEditingGlobalKey := True;
  UpdateTestEnabled;
  if leGlobalKey.CanFocus then leGlobalKey.SetFocus;
  leGlobalKey.SelectAll;
end;

procedure TFrmLLMOptions.SizeOptionsDialog;
begin
  if Assigned(FProject) then
  begin
    Constraints.MinWidth := UIScale(Self, 780);
    Constraints.MinHeight := UIScale(Self, 544);
    ClientWidth := Constraints.MinWidth;
    ClientHeight := Constraints.MinHeight;
  end
  else
  begin
    Constraints.MinWidth := UIScale(Self, 680);
    Constraints.MinHeight := UIScale(Self, 440);
    ClientWidth := Constraints.MinWidth;
    ClientHeight := Constraints.MinHeight;
  end;
  FCompactHeight := ClientHeight;
  FExpandedPage := False;
end;

procedure TFrmLLMOptions.ToggleAdvanced(Sender: TObject);
begin
  pnlGlobalAdvanced.Visible := not pnlGlobalAdvanced.Visible;
  if pnlGlobalAdvanced.Visible then btnAdvanced.Caption := rsHideAdvanced
  else btnAdvanced.Caption := rsShowAdvanced;
  if not pnlGlobalAdvanced.Visible then sbGlobal.VertScrollBar.Position := 0;
  FitExpandedPage(pnlGlobalAdvanced.Visible);
end;

procedure TFrmLLMOptions.FitExpandedPage(Expanded: Boolean);
var Area: TRect; DesiredHeight, ContentBottom, I: Integer;
begin
  if (WindowState <> wsNormal) or (not Expanded and not FExpandedPage) then Exit;
  if Expanded then
  begin
    if not FExpandedPage then FCompactHeight := ClientHeight;
    Area := Monitor.WorkareaRect;
    I := ActiveFlowIndex;
    if I >= 0 then
    begin
      with FFlowTabs[I] do
      begin
        if AdvancedOpen then ContentBottom := LblFormatInfo.BoundsRect.Bottom
        else ContentBottom := BtnAdvanced.BoundsRect.Bottom;
        Inc(ContentBottom, ScrollBox.VertScrollBar.Position);
      end;
    end
    else if pcFlows.ActivePage = tsProject then
      ContentBottom := pnlProjectAdvanced.BoundsRect.Bottom + sbProject.VertScrollBar.Position
    else ContentBottom := pnlGlobalAdvanced.BoundsRect.Bottom + sbGlobal.VertScrollBar.Position;
    DesiredHeight := ContentBottom + UIScale(Self, IfThen(Assigned(FProject), 132, 102));
    if (pcFlows.ActivePage <> tsGlobal) and UsesChatGPTPlan(CurrentProvider) then
      Inc(DesiredHeight, UIScale(Self, 52));
    DesiredHeight := Max(FCompactHeight, Min(DesiredHeight, UIScale(Self, 810)));
    ClientHeight := Min(DesiredHeight, Area.Height - (Height - ClientHeight));
    if Visible then Top := Max(Area.Top, Min(Top, Area.Bottom - Height));
  end
  else ClientHeight := FCompactHeight;
  FExpandedPage := Expanded;
end;
