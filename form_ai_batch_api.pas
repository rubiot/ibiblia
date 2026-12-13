unit form_ai_batch_api;

{$mode objfpc}{$H+}

interface

uses Classes, SysUtils, Forms, Controls, StdCtrls, ExtCtrls,
  ai_effective_settings, ai_global_settings, ai_providers;

type
  TFrmAIBatchAPI = class(TForm)
    LblRemaining, LblScope, LblProvider, LblEndpoint, LblModel, LblHint: TLabel;
    CostPanel: TPanel;
    LblEstimate, LblBasis: TLabel;
    CbProvider, CbModel: TComboBox;
    ChkBilling: TCheckBox;
    BtnContinue, BtnCancel: TButton;
    procedure ProviderChanged(Sender: TObject);
    procedure ModelChanged(Sender: TObject);
    procedure BillingChanged(Sender: TObject);
    procedure ContinueClick(Sender: TObject);
  private
    FSettings: TAIGlobalSettings;
    FProviderIDs: TStringList;
    FCacheDirectory: string;
    FProvider: TAIProviderDefinition;
    FRemaining: Integer;
    FAvgInput, FAvgOutput: Int64;
    FBillingModel: string;
    FApproved: TAIResolvedConnection;
    FLoading: Boolean;
    function SelectedID: string;
    function ValidSelection: Boolean;
  public
    destructor Destroy; override;
    procedure Configure(Settings: TAIGlobalSettings; Remaining: Integer;
      AvgInput, AvgOutput: Int64; const CacheDirectory: string = '');
    function EstimatedCost(out USD: Double): Boolean;
    function ApprovedConnection(out Connection: TAIResolvedConnection): Boolean;
  end;

function ConfirmBatchAPI(Owner: TComponent; Remaining: Integer;
  AvgInput, AvgOutput: Int64; out Connection: TAIResolvedConnection): Boolean;

implementation

uses Dialogs, Math, ui_style, ai_settings_types, ai_credential_store, llmclient,
  ai_model_discovery, ai_model_pricing;

{$R *.lfm}

resourcestring
  SBatchAPITitle = 'Continue with a paid API key';
  SBatchAPIRemaining = 'Pending verses: %d';
  SBatchAPIScope = 'Only pending verses will be sent to the selected provider. Completed work and your default settings will stay unchanged.';
  SBatchAPIProvider = 'Provider with a saved API key';
  SBatchAPIModel = 'Model';
  SBatchAPIHint = 'Choose a local suggestion or enter the exact model ID supplied by the provider.';
  SBatchAPIManual = 'Enter the exact model ID supplied by the provider.';
  SBatchAPINoKey = 'No API key is configured on this computer. Add a key in AI options before continuing.';
  SBatchAPIUnavailable = 'The saved API key is unavailable. Check this provider in AI options.';
  SBatchAPIEstimate = 'Estimated cost for the remaining verses: %s';
  SBatchAPIBasis = 'Average per verse so far: %d input and %d output tokens. Actual charges may vary.';
  SBatchAPIUnknown = 'Cost estimate unavailable';
  SBatchAPINoEstimate = 'The price or token averages are unavailable. The provider may still charge for these requests.';
  SBatchAPIBilling = 'I authorize API charges for these pending verses outside my ChatGPT plan.';
  SBatchAPIContinue = 'Continue with paid API';

destructor TFrmAIBatchAPI.Destroy;
begin
  FProviderIDs.Free;
  inherited Destroy;
end;

procedure TFrmAIBatchAPI.Configure(Settings: TAIGlobalSettings; Remaining: Integer;
  AvgInput, AvgOutput: Int64; const CacheDirectory: string);
var IDs: TStringList; ID: string; D: TAIProviderDefinition; Selection: Integer;
begin
  FSettings := Settings;
  FRemaining := Remaining;
  FAvgInput := AvgInput;
  FAvgOutput := AvgOutput;
  FCacheDirectory := CacheDirectory;
  ApplyDialogStyle(Self);
  StyleControl(LblRemaining, uirSectionTitle);
  StyleControl(LblEstimate, uirSectionTitle);
  StyleControl(LblEndpoint, uirHint);
  StyleControl(LblHint, uirHint);
  Caption := SBatchAPITitle;
  LblRemaining.Caption := Format(SBatchAPIRemaining, [Remaining]);
  LblScope.Caption := SBatchAPIScope;
  LblProvider.Caption := SBatchAPIProvider;
  LblModel.Caption := SBatchAPIModel;
  ChkBilling.Caption := SBatchAPIBilling;
  BtnContinue.Caption := SBatchAPIContinue;
  BtnCancel.Caption := SUICancel;
  ModalResult := mrNone;
  if FProviderIDs = nil then FProviderIDs := TStringList.Create;
  IDs := TStringList.Create;
  FLoading := True;
  try
    FProviderIDs.Clear;
    CbProvider.Clear;
    FSettings.ListProviders(IDs);
    for ID in IDs do
      if not UsesChatGPTPlan(ID) and FSettings.HasCredential(ID) and
        FSettings.TryGetProvider(ID, D) then
      begin
        FProviderIDs.Add(ID);
        CbProvider.Items.Add(D.DisplayName);
      end;
    Selection := FProviderIDs.IndexOf(FSettings.ReadValue(aisProvider));
    if (Selection < 0) and (FProviderIDs.Count > 0) then Selection := 0;
    CbProvider.ItemIndex := Selection;
    CbProvider.Enabled := Selection >= 0;
  finally
    FLoading := False;
    IDs.Free;
  end;
  ProviderChanged(nil);
end;

function TFrmAIBatchAPI.SelectedID: string;
begin
  Result := '';
  if Assigned(FProviderIDs) and (CbProvider.ItemIndex >= 0) and
    (CbProvider.ItemIndex < FProviderIDs.Count) then Result := FProviderIDs[CbProvider.ItemIndex];
end;

procedure TFrmAIBatchAPI.ProviderChanged(Sender: TObject);
var
  Models: TStringList;
  Key, ErrorText, Model: string;
  Fetched: TDateTime;
begin
  if FLoading then Exit;
  FLoading := True;
  Models := TStringList.Create;
  try
    CbModel.Clear;
    CbModel.Text := '';
    CbModel.Enabled := False;
    FProvider := Default(TAIProviderDefinition);
    LblEndpoint.Caption := '';
    LblHint.Caption := SBatchAPINoKey;
    LblHint.Font.Color := UIErrorColor;
    if FSettings.TryGetProvider(SelectedID, FProvider) then
    begin
      LblEndpoint.Caption := FProvider.BaseURL;
      LblHint.Caption := SBatchAPIUnavailable;
      if FSettings.TryResolveCredential(FProvider.Id, Key, ErrorText) and (Trim(Key) <> '') then
      begin
        // Never refresh online or use the ChatGPT plan's catalog here.
        if not LoadCachedModels(FProvider, Key, Models, Fetched, FCacheDirectory) and
          FProvider.IsBuiltin then FillSupportedModelNames(Models, FProvider.Id);
        Model := '';
        if SameText(FProvider.Id, FSettings.ReadValue(aisProvider)) then
          Model := Trim(FSettings.ReadValue(aisModel));
        if (Model <> '') and (Models.IndexOf(Model) < 0) then Models.Insert(0, Model);
        CbModel.Items.Assign(Models);
        CbModel.Enabled := True;
        CbModel.Text := Model;
        if Models.Count = 0 then LblHint.Caption := SBatchAPIManual
        else LblHint.Caption := SBatchAPIHint;
        LblHint.Font.Color := UIMutedTextColor;
      end;
    end;
    LblEndpoint.Hint := LblEndpoint.Caption;
  finally
    Models.Free;
    FLoading := False;
  end;
  ModelChanged(nil);
end;

function TFrmAIBatchAPI.ValidSelection: Boolean;
var Model: string; C: Char;
begin
  Model := Trim(CbModel.Text);
  Result := (FRemaining > 0) and CbModel.Enabled and (Model <> '') and
    (Length(Model) <= 1024) and (FProvider.Id <> '') and (FProvider.Id = SelectedID)
    and not UsesChatGPTPlan(FProvider.Id);
  if Result then
    for C in Model do
      if (Ord(C) <= 32) or (Ord(C) = 127) then Exit(False);
end;

function TFrmAIBatchAPI.EstimatedCost(out USD: Double): Boolean;
var Usage: TLLMUsage; PerVerse: Double;
begin
  USD := 0;
  Result := False;
  if not ValidSelection or (FAvgInput <= 0) or (FAvgOutput <= 0) or
    (FAvgInput > High(Integer)) or (FAvgOutput > High(Integer)) then Exit;
  Usage := Default(TLLMUsage);
  Usage.PromptTokens := FAvgInput;
  Usage.CompletionTokens := FAvgOutput;
  if not EstimateModelCost(FProvider.Id, Trim(CbModel.Text), Usage, PerVerse) then Exit;
  USD := PerVerse * FRemaining;
  Result := not IsInfinite(USD) and not IsNan(USD);
end;

procedure TFrmAIBatchAPI.ModelChanged(Sender: TObject);
var USD: Double;
begin
  if FLoading then Exit;
  ChkBilling.Checked := False;
  ChkBilling.Enabled := ValidSelection;
  BillingChanged(nil);
  if EstimatedCost(USD) then
  begin
    LblEstimate.Caption := Format(SBatchAPIEstimate, ['US$ ' + FormatFloat('0.000000##', USD)]);
    LblBasis.Caption := Format(SBatchAPIBasis, [FAvgInput, FAvgOutput]);
  end
  else
  begin
    LblEstimate.Caption := SBatchAPIUnknown;
    LblBasis.Caption := SBatchAPINoEstimate;
  end;
end;

procedure TFrmAIBatchAPI.BillingChanged(Sender: TObject);
begin
  FApproved := Default(TAIResolvedConnection);
  BtnContinue.Enabled := ChkBilling.Checked and ValidSelection;
  if BtnContinue.Enabled then FBillingModel := Trim(CbModel.Text)
  else FBillingModel := '';
end;

procedure TFrmAIBatchAPI.ContinueClick(Sender: TObject);
var Candidate: TAIResolvedConnection;
begin
  if not ChkBilling.Checked or not BtnContinue.Enabled or not ValidSelection then Exit;
  // Programmatic edits to a combo can bypass its OnChange handler.
  if FBillingModel <> Trim(CbModel.Text) then
  begin
    ModelChanged(nil);
    Exit;
  end;
  try
    Candidate := ResolveDraftAIConnection(ReadProjectAISettings(nil), FSettings,
      FProvider.Id, Trim(CbModel.Text), '', '');
    if (Trim(Candidate.ApiKey) = '') or (Candidate.Provider <> FProvider.Id) or
      (Candidate.Definition.BaseURL <> FProvider.BaseURL) then
      raise EAICredentialError.Create(SBatchAPIUnavailable);
  except
    on E: EAICredentialError do
    begin
      ChkBilling.Checked := False;
      LblHint.Font.Color := UIErrorColor;
      LblHint.Caption := E.Message;
      Exit;
    end;
  end;
  FApproved := Candidate;
  ModalResult := mrOK;
end;

function TFrmAIBatchAPI.ApprovedConnection(out Connection: TAIResolvedConnection): Boolean;
begin
  Connection := Default(TAIResolvedConnection);
  Result := (ModalResult = mrOK) and ChkBilling.Checked and ValidSelection and
    (FApproved.Provider = SelectedID) and (FApproved.Model = Trim(CbModel.Text)) and
    (FApproved.ApiKey <> '');
  if Result then Connection := FApproved;
end;

function ConfirmBatchAPI(Owner: TComponent; Remaining: Integer;
  AvgInput, AvgOutput: Int64; out Connection: TAIResolvedConnection): Boolean;
var Settings: TAIGlobalSettings; Dialog: TFrmAIBatchAPI;
begin
  Result := False;
  Connection := Default(TAIResolvedConnection);
  if Remaining <= 0 then Exit;
  try
    Settings := TAIGlobalSettings.Create;
    try
      Dialog := TFrmAIBatchAPI.Create(Owner);
      try
        Dialog.Configure(Settings, Remaining, AvgInput, AvgOutput);
        if Dialog.ShowModal = mrOK then Result := Dialog.ApprovedConnection(Connection);
      finally
        Dialog.Free;
      end;
    finally
      Settings.Free;
    end;
  except
    on E: EAICredentialError do MessageDlg(SBatchAPITitle, E.Message, mtError, [mbOK], 0);
  end;
end;

end.
