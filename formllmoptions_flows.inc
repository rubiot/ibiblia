resourcestring
  rsShowInstructions = 'Additional instructions…';
  rsHideInstructions = 'Hide instructions';
  rsCustomInstructionsActive = 'Custom instructions in use';
  rsOverwriteWarning = 'Existing translations may be overwritten.';

procedure TFrmLLMOptions.InitializeFlowTabs;
begin
  SetLength(FFlowTabs, 2);
  CreateFlowTab(0, tsAssociation, 'association');
  CreateFlowTab(1, tsTranslation, 'translation');
end;

procedure TFrmLLMOptions.CreateFlowTab(TabIdx: Integer; ATabSheet: TTabSheet;
  const AFlowId: string);
var
  C: TFlowTabControls;

  function NewLabel(Host: TWinControl; const AName: string): TLabel;
  begin
    Result := TLabel.Create(Host);
    Result.Name := AName;
    Result.Parent := Host;
    Result.AutoSize := False;
    Result.ShowAccelChar := False;
    Result.Layout := tlCenter;
    Result.WordWrap := True;
  end;

  function NewButton(Host: TWinControl; const AName: string; Handler: TNotifyEvent): TButton;
  begin
    Result := TButton.Create(Host);
    Result.Name := AName;
    Result.Parent := Host;
    Result.Tag := TabIdx;
    Result.OnClick := Handler;
  end;

  function NewCheckBox(const AName: string): TCheckBox;
  begin
    Result := TCheckBox.Create(C.ScrollBox);
    Result.Name := AName;
    Result.Parent := C.ScrollBox;
    Result.Tag := TabIdx;
    Result.AutoSize := False;
    Result.ShowHint := True;
  end;

begin
  C := Default(TFlowTabControls);
  C.FlowId := AFlowId;
  C.TabSheet := ATabSheet;
  C.ScrollBox := TScrollBox.Create(ATabSheet);
  C.ScrollBox.Parent := ATabSheet;
  C.ScrollBox.Align := alClient;
  C.ScrollBox.BorderStyle := bsNone;
  C.ScrollBox.HorzScrollBar.Visible := False;
  C.ScrollBox.Tag := TabIdx;

  C.LblDescription := NewLabel(C.ScrollBox, 'FlowDescription');
  C.LblDescription.Font.Style := [fsBold];
  C.LblConnectionSummary := NewLabel(C.ScrollBox, 'FlowConnectionSummary');
  C.LblConnectionSummary.ShowHint := True;
  C.BtnChangeConnection := NewButton(C.ScrollBox, 'BtnChangeFlowConnection', @ToggleFlowDisclosure);
  if AFlowId = 'association' then
    C.ChkIncludeComments := NewCheckBox('ChkIncludeComments')
  else
  begin
    C.EditTargetLanguage := TLabeledEdit.Create(C.ScrollBox);
    C.EditTargetLanguage.Name := 'EditTargetLanguage';
    C.EditTargetLanguage.Parent := C.ScrollBox;
    C.EditTargetLanguage.ShowHint := True;
    C.ChkIncludeAssociations := NewCheckBox('ChkIncludeAssociations');
    C.ChkMarkAddedWords := NewCheckBox('ChkMarkAddedWords');
    C.LblOverwriteWarning := NewLabel(C.ScrollBox, 'OverwriteWarning');
    C.LblOverwriteWarning.Font.Color := UIWarningColor;
    C.LblOverwriteWarning.Font.Style := [fsBold];
  end;

  C.BtnInstructions := NewButton(C.ScrollBox, 'BtnInstructions', @ToggleFlowDisclosure);
  C.LblInstructionsActive := NewLabel(C.ScrollBox, 'CustomInstructionsActive');
  C.MemoInstructions := TMemo.Create(C.ScrollBox);
  C.MemoInstructions.Parent := C.ScrollBox;
  C.MemoInstructions.Tag := TabIdx;
  C.MemoInstructions.ScrollBars := ssAutoVertical;
  C.MemoInstructions.WordWrap := True;
  C.MemoInstructions.ShowHint := True;
  C.MemoInstructions.OnChange := @FlowIndicatorsChanged;
  C.BtnManageExamples := NewButton(C.ScrollBox, 'BtnManageExamples', @OnManageExamplesClick);
  C.LblExamplesSummary := NewLabel(C.ScrollBox, 'ExamplesSummary');
  C.BtnAdvanced := NewButton(C.ScrollBox, 'BtnFlowAdvanced', @ToggleFlowDisclosure);
  C.PnlTools := TPanel.Create(C.ScrollBox);
  C.PnlTools.Name := 'FlowTools';
  C.PnlTools.Caption := '';
  C.PnlTools.Parent := C.ScrollBox;
  C.PnlTools.BevelOuter := bvNone;
  C.PnlTools.Color := UIContentColor;
  if AFlowId = 'association' then
  begin
    C.ChkUseIndices := NewCheckBox('ChkUseIndices');
    C.ChkUseIndices.Checked := True;
    C.ChkUseIndices.OnChange := @OnUseIndicesChange;
  end
  else
  begin
    C.ChkForceOverwrite := NewCheckBox('ChkForceOverwrite');
    C.ChkForceOverwrite.OnChange := @FlowIndicatorsChanged;
  end;
  C.chkUseOverride := NewCheckBox('UseFlowConnection');
  C.chkUseOverride.OnChange := @OnFlowOverrideToggle;
  C.gbOverride := TGroupBox.Create(C.ScrollBox);
  C.gbOverride.Name := 'FlowOverride';
  C.gbOverride.Parent := C.ScrollBox;
  C.LblProvider := NewLabel(C.gbOverride, 'FlowProviderLabel');
  C.CbProvider := TComboBox.Create(C.gbOverride);
  C.CbProvider.Name := 'FlowProvider';
  C.CbProvider.Parent := C.gbOverride;
  C.CbProvider.Style := csDropDownList;
  C.CbProvider.Tag := TabIdx;
  C.CbProvider.ShowHint := True;
  C.CbProvider.OnChange := @OnFlowProviderChange;
  C.LblModel := NewLabel(C.gbOverride, 'FlowModelLabel');
  C.CbModel := TComboBox.Create(C.gbOverride);
  C.CbModel.Name := 'FlowModel';
  C.CbModel.Parent := C.gbOverride;
  C.CbModel.Style := csDropDown;
  C.CbModel.ShowHint := True;
  C.CbModel.OnChange := @FlowFieldsChanged;
  if AFlowId = 'association' then
    C.BtnRecommendations := NewButton(C.gbOverride, 'FlowRecommendations', @btnEvaluateClick);
  C.EditApiKey := TLabeledEdit.Create(C.gbOverride);
  C.EditApiKey.Name := 'FlowKey';
  C.EditApiKey.Parent := C.gbOverride;
  C.EditApiKey.PasswordChar := '*';
  C.EditApiKey.ShowHint := True;
  C.EditApiKey.OnChange := @FlowFieldsChanged;
  C.EditApiKey.OnExit := @KeyExit;
  C.PlanInfo := NewLabel(C.gbOverride, 'FlowPlanInfo');
  C.PlanInfo.Visible := False;
  C.BtnViewDefault := NewButton(C.ScrollBox, 'BtnViewDefault', @OnViewDefaultClick);
  C.BtnReset := NewButton(C.ScrollBox, 'BtnReset', @OnResetClick);
  C.LblFormatInfo := NewLabel(C.ScrollBox, 'LblFormatInfo');
  C.LblFormatInfo.Layout := tlTop;
  C.LblFormatInfo.Font.Color := UIMutedTextColor;

  FFlowTabs[TabIdx] := C;
  C.ScrollBox.OnResize := @OnFlowScrollBoxResize;
  RefreshFlowDisclosure(TabIdx, True);
end;

procedure TFrmLLMOptions.FlowIndicatorsChanged(Sender: TObject);
var C: TFlowTabControls; Template: string;
begin
  C := FFlowTabs[TControl(Sender).Tag];
  if C.FlowId = 'association' then Template := DEFAULT_ASSOCIATION_CUSTOM_INSTRUCTIONS
  else Template := DEFAULT_TRANSLATION_CUSTOM_INSTRUCTIONS;
  C.LblInstructionsActive.Visible := CustomInstructionsOrEmpty(C.MemoInstructions.Text, Template) <> '';
  if Assigned(C.ChkForceOverwrite) then
    C.LblOverwriteWarning.Visible := C.ChkForceOverwrite.Checked;
end;

procedure TFrmLLMOptions.RefreshFlowDisclosure(TabIdx: Integer; Reset: Boolean);
var
  C: TFlowTabControls;
  Config: IAIFlowConfig;

  procedure CheckLabel(Box: TCheckBox; const Text, Tip: string);
  begin
    Box.Caption := Text;
    Box.Hint := Tip;
  end;

begin
  if Reset then FFlowTabs[TabIdx].AdvancedOpen := False;
  C := FFlowTabs[TabIdx];
  C.ScrollBox.DisableAlign;
  try
    if Reset then
    begin
      C.ScrollBox.VertScrollBar.Position := 0;
      C.MemoInstructions.Visible := False;
      Config := GetFlowConfigById(C.FlowId);
      C.LblDescription.Caption := Config.GetDescription;
      C.BtnChangeConnection.Caption := rsChangeKey;
      C.LblInstructionsActive.Caption := rsCustomInstructionsActive;
      C.BtnManageExamples.Caption := rsBtnManageExamples;
      C.LblProvider.Caption := ai_association_flow.SConfigProviderOverrideDisplayName;
      C.LblModel.Caption := ai_association_flow.SConfigModelOverrideDisplayName;
      C.BtnViewDefault.Caption := rsBtnViewDefault;
      C.BtnReset.Caption := rsBtnReset;
      if C.FlowId = 'association' then
      begin
        C.MemoInstructions.Hint := ai_association_flow.SConfigAdditionalInstructionsDescription;
        CheckLabel(C.ChkIncludeComments, ai_association_flow.SConfigIncludeCommentsDisplayName,
          ai_association_flow.SConfigIncludeCommentsDescription);
        OnUseIndicesChange(C.ChkUseIndices);
      end
      else
      begin
        C.MemoInstructions.Hint := ai_translation_flow.SConfigAdditionalInstructionsDescription;
        C.EditTargetLanguage.EditLabel.Caption := ai_translation_flow.SConfigTargetLanguageDisplayName;
        C.EditTargetLanguage.Hint := ai_translation_flow.SConfigTargetLanguageDescription;
        CheckLabel(C.ChkForceOverwrite, ai_translation_flow.SConfigForceOverwriteDisplayName,
          ai_translation_flow.SConfigForceOverwriteDescription);
        CheckLabel(C.ChkIncludeAssociations, ai_translation_flow.SConfigIncludeAssociationsDisplayName,
          ai_translation_flow.SConfigIncludeAssociationsDescription);
        CheckLabel(C.ChkMarkAddedWords, ai_translation_flow.SConfigMarkAddedWordsDisplayName,
          ai_translation_flow.SConfigMarkAddedWordsDescription);
        C.LblOverwriteWarning.Caption := rsOverwriteWarning;
        C.LblFormatInfo.Caption := Format(rsFormatInfoFmt, [Config.GetOutputFormatInfo]);
      end;
      C.BtnInstructions.Hint := C.MemoInstructions.Hint;
      C.BtnInstructions.ShowHint := True;
    end;

    FlowIndicatorsChanged(C.MemoInstructions);
    if C.MemoInstructions.Visible then C.BtnInstructions.Caption := rsHideInstructions
    else C.BtnInstructions.Caption := rsShowInstructions;
    if C.AdvancedOpen then C.BtnAdvanced.Caption := rsHideAdvanced
    else C.BtnAdvanced.Caption := rsShowAdvanced;
    C.PnlTools.Visible := C.AdvancedOpen and not
      ((C.FlowId = 'translation') and UsesChatGPTPlan(FlowProviderId(TabIdx)));
    if Assigned(C.ChkUseIndices) then C.ChkUseIndices.Visible := C.AdvancedOpen;
    if Assigned(C.ChkForceOverwrite) then C.ChkForceOverwrite.Visible := C.AdvancedOpen;
    C.chkUseOverride.Visible := C.AdvancedOpen;
    C.gbOverride.Enabled := C.chkUseOverride.Checked;
    C.gbOverride.Visible := C.AdvancedOpen and C.chkUseOverride.Checked;
    if Assigned(C.BtnRecommendations) then
      C.BtnRecommendations.Visible := C.chkUseOverride.Checked;
    C.BtnViewDefault.Visible := C.AdvancedOpen;
    C.BtnReset.Visible := C.AdvancedOpen;
    C.LblFormatInfo.Visible := C.AdvancedOpen;
    ResizeFlowTabControls(TabIdx);
  finally
    C.ScrollBox.EnableAlign;
  end;
end;

procedure TFrmLLMOptions.ToggleFlowDisclosure(Sender: TObject);
var
  I: Integer;
  Target: TWinControl;
begin
  I := TControl(Sender).Tag;
  with FFlowTabs[I] do
  begin
    Target := nil;
    if Sender = BtnInstructions then
    begin
      MemoInstructions.Visible := not MemoInstructions.Visible;
      if MemoInstructions.Visible then Target := MemoInstructions;
    end
    else if Sender = BtnChangeConnection then
    begin
      AdvancedOpen := True;
      // Revealing the controls must never reactivate a stored flow credential.
      if chkUseOverride.Checked then Target := CbProvider else Target := chkUseOverride;
    end
    else AdvancedOpen := not AdvancedOpen;
    RefreshFlowDisclosure(I, False);
    FitExpandedPage(AdvancedOpen or MemoInstructions.Visible);
    if not AdvancedOpen and not MemoInstructions.Visible then
      ScrollBox.VertScrollBar.Position := 0
    else if AdvancedOpen and (Sender <> BtnInstructions) and ScrollBox.HandleAllocated then
      ScrollBox.VertScrollBar.Position := BtnAdvanced.Top - UIScale(Self, 12);
    if Assigned(Target) and Target.CanFocus then
    begin
      ScrollBox.ScrollInView(Target);
      Target.SetFocus;
    end;
  end;
end;

procedure TFrmLLMOptions.OnFlowScrollBoxResize(Sender: TObject);
begin
  ResizeFlowTabControls(TScrollBox(Sender).Tag);
end;

procedure TFrmLLMOptions.ResizeFlowTabControls(TabIdx: Integer);
var
  C: TFlowTabControls;
  Margin, W, Y, ActionsWidth, StatusLeft, StatusWidth, InnerWidth, ModelWidth: Integer;

  function Px(Value: Integer): Integer;
  begin
    Result := UIScale(Self, Value);
  end;

  procedure OptionRow(Box: TCheckBox);
  begin
    Box.SetBounds(Margin, Px(Y), W, Px(24));
    Inc(Y, 28);
  end;

  procedure ActionRow(Button: TButton; Status: TLabel);
  begin
    Button.SetBounds(Margin, Px(Y), ActionsWidth, Px(34));
    if Assigned(Status) then
      Status.SetBounds(StatusLeft, Px(Y - 3), StatusWidth, Px(40));
    Inc(Y, 42);
  end;

begin
  if (TabIdx < 0) or (TabIdx > High(FFlowTabs)) then Exit;
  C := FFlowTabs[TabIdx];
  if not Assigned(C.ScrollBox) or (csDestroying in C.ScrollBox.ComponentState) then Exit;
  Margin := Px(16);
  W := Max(Px(480), C.ScrollBox.ClientWidth - 2 * Margin);
  ActionsWidth := Px(258);
  StatusLeft := Margin + ActionsWidth + Px(14);
  StatusWidth := Margin + W - StatusLeft;
  C.ScrollBox.DisableAlign;
  try
    C.LblDescription.SetBounds(Margin, Px(12), W, Px(24));
    C.LblConnectionSummary.SetBounds(Margin, Px(42), W - Px(140), Px(42));
    C.BtnChangeConnection.SetBounds(Margin + W - Px(126), Px(46), Px(126), Px(34));
    Y := 94;
    if Assigned(C.EditTargetLanguage) then
    begin
      C.EditTargetLanguage.SetBounds(Margin, Px(Y + 22), W, Px(28));
      Inc(Y, 60);
      OptionRow(C.ChkIncludeAssociations);
      OptionRow(C.ChkMarkAddedWords);
    end
    else OptionRow(C.ChkIncludeComments);

    Inc(Y, 8);
    ActionRow(C.BtnInstructions, C.LblInstructionsActive);
    if C.MemoInstructions.Visible then
    begin
      C.MemoInstructions.SetBounds(Margin, Px(Y), W, Px(120));
      Inc(Y, 130);
    end;
    ActionRow(C.BtnManageExamples, C.LblExamplesSummary);
    Inc(Y, 6);
    ActionRow(C.BtnAdvanced, C.LblOverwriteWarning);

    C.PnlTools.SetBounds(Margin, Px(Y), W, Px(34));
    if C.PnlTools.Visible then Inc(Y, 42);
    if Assigned(C.ChkUseIndices) then OptionRow(C.ChkUseIndices)
    else OptionRow(C.ChkForceOverwrite);
    OptionRow(C.chkUseOverride);
    Inc(Y, 6);
    C.gbOverride.SetBounds(Margin, Px(Y), W, Px(222));
    InnerWidth := Max(Px(240), C.gbOverride.ClientWidth - 2 * Margin);
    C.LblProvider.SetBounds(Margin, Px(4), InnerWidth, Px(20));
    C.CbProvider.SetBounds(Margin, Px(26), InnerWidth, Px(28));
    C.LblModel.SetBounds(Margin, Px(64), InnerWidth, Px(20));
    ModelWidth := InnerWidth;
    if Assigned(C.BtnRecommendations) then
    begin
      Dec(ModelWidth, Px(178));
      C.BtnRecommendations.SetBounds(Margin + InnerWidth - Px(166), Px(83), Px(166), Px(34));
    end;
    C.CbModel.SetBounds(Margin, Px(86), ModelWidth, Px(28));
    C.EditApiKey.SetBounds(Margin, Px(148), InnerWidth, Px(28));
    C.PlanInfo.SetBounds(Margin, Px(124), InnerWidth, Px(58));
    if C.gbOverride.Visible then Inc(Y, 234);
    C.BtnViewDefault.SetBounds(Margin, Px(Y), Px(224), Px(34));
    C.BtnReset.SetBounds(Margin + Px(232), Px(Y), Px(180), Px(34));
    C.LblFormatInfo.SetBounds(Margin, Px(Y + 44), W, Px(56));
  finally
    C.ScrollBox.EnableAlign;
  end;
end;
