unit ai_batch_api_test;

{$mode objfpc}{$H+}

interface

uses Classes, SysUtils, fpcunit, testregistry, ai_credential_store,
  ai_global_settings, ai_effective_settings, form_ai_batch_api;

type
  TAIBatchAPITests = class(TTestCase)
  private
    FDirectory, FCustomID: string;
    FStore: IAICredentialStore;
    FSettings: TAIGlobalSettings;
    FForm: TFrmAIBatchAPI;
    procedure Configure(Remaining: Integer = 13; AvgInput: Int64 = 500; AvgOutput: Int64 = 100);
    procedure SetModel(const Value: string);
    procedure Authorize;
    procedure ChooseProvider(Index: Integer);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure ListsKeyedProvidersAndPreservesSettings;
    procedure ExplicitBillingAndConfirmationBothRequired;
    procedure ChangingProviderOrModelResetsBilling;
    procedure MissingOrRemovedCredentialsBlockContinuation;
    procedure CostsOnlyPendingVersesWhenPriceAndUsageAreKnown;
    procedure EmptyBatchOrInvalidModelCannotAuthorize;
  end;

implementation

uses Forms, Controls, ai_providers, ai_settings_types;

type
  TSyntheticStore = class(TMemoryAICredentialStore)
  public
    Unavailable: Boolean;
    function TryRead(const Reference: string; out Secret: string): Boolean; override;
  end;

function TSyntheticStore.TryRead(const Reference: string; out Secret: string): Boolean;
begin
  Secret := '';
  Result := not Unavailable and inherited TryRead(Reference, Secret);
end;

procedure TAIBatchAPITests.SetUp;
var D: TAIProviderDefinition;
begin
  inherited SetUp;
  Application.Initialize;
  FDirectory := ExtractFilePath(ParamStr(0)) + 'batch-api-' + NewAICredentialReference;
  FStore := TSyntheticStore.Create(True);
  FSettings := TAIGlobalSettings.Create(FDirectory + PathDelim + 'fixture.ini', FStore);
  FSettings.SetValue(aisProvider, ChatGPTProviderId);
  FSettings.SetValue(aisModel, 'plan-only');
  FSettings.StageCredential('OpenAI', 'fixture-openai');
  D := Default(TAIProviderDefinition);
  D.DisplayName := 'Fixture';
  D.BaseURL := 'https://fixture.invalid/v1';
  D.Protocol := appOpenAIResponses;
  FCustomID := FSettings.PutProvider(D);
  FSettings.StageCredential(FCustomID, 'fixture-custom');
  D.DisplayName := 'Without a key';
  D.BaseURL := 'https://other.invalid/v1';
  FSettings.PutProvider(D);
  FSettings.Save;
  FForm := TFrmAIBatchAPI.Create(nil);
end;

procedure TAIBatchAPITests.TearDown;
begin
  FreeAndNil(FForm);
  if Assigned(FSettings) and FileExists(FSettings.FileName) then DeleteFile(FSettings.FileName);
  FreeAndNil(FSettings);
  FStore := nil;
  if DirectoryExists(FDirectory) then RemoveDir(FDirectory);
  inherited TearDown;
end;

procedure TAIBatchAPITests.Configure(Remaining: Integer; AvgInput, AvgOutput: Int64);
begin
  FForm.Configure(FSettings, Remaining, AvgInput, AvgOutput, FDirectory);
end;

procedure TAIBatchAPITests.SetModel(const Value: string);
begin
  FForm.CbModel.Text := Value;
  FForm.ModelChanged(nil);
end;

procedure TAIBatchAPITests.Authorize;
begin
  AssertTrue(FForm.ChkBilling.Enabled);
  FForm.ChkBilling.Checked := True;
  AssertTrue(FForm.BtnContinue.Enabled);
end;

procedure TAIBatchAPITests.ChooseProvider(Index: Integer);
begin
  FForm.CbProvider.ItemIndex := Index;
  FForm.ProviderChanged(nil);
end;

procedure TAIBatchAPITests.ListsKeyedProvidersAndPreservesSettings;
var C: TAIResolvedConnection;
begin
  Configure;
  AssertEquals(2, FForm.CbProvider.Items.Count);
  AssertEquals('OpenAI', FForm.CbProvider.Items[0]);
  AssertTrue(FForm.CbModel.Items.Count > 0);
  AssertEquals('', FForm.CbModel.Text);
  AssertEquals(-1, FForm.CbModel.Items.IndexOf('plan-only'));
  AssertEquals('Fixture', FForm.CbProvider.Items[1]);
  AssertTrue(Pos('13', FForm.LblRemaining.Caption) > 0);
  AssertFalse(FForm.BtnContinue.Default);
  AssertTrue(FForm.BtnCancel.Cancel);
  SetModel('gpt-6-luna');
  Authorize;
  FForm.BtnContinue.Click;
  AssertTrue(FForm.ApprovedConnection(C));
  AssertEquals('OpenAI', C.Provider);
  AssertEquals('gpt-6-luna', C.Model);
  AssertEquals('fixture-openai', C.ApiKey);
  AssertTrue(C.UseResponses);
  AssertTrue(C.OverridesChatGPTPlan);
  AssertFalse(FSettings.HasChanges);
  AssertEquals(ChatGPTProviderId, FSettings.ReadValue(aisProvider));
  AssertEquals('plan-only', FSettings.ReadValue(aisModel));
end;

procedure TAIBatchAPITests.ExplicitBillingAndConfirmationBothRequired;
var C: TAIResolvedConnection;
begin
  Configure;
  SetModel('gpt-6-luna');
  C.ApiKey := 'previous';
  FForm.ModalResult := mrOK;
  FForm.ContinueClick(nil);
  AssertFalse(FForm.ApprovedConnection(C));
  AssertEquals('', C.ApiKey);
  Authorize;
  AssertFalse(FForm.ApprovedConnection(C));
  FForm.ModalResult := mrCancel;
  AssertFalse(FForm.ApprovedConnection(C));
  FForm.BtnContinue.Click;
  AssertTrue(FForm.ApprovedConnection(C));
  FForm.ModalResult := mrCancel;
  AssertFalse(FForm.ApprovedConnection(C));
  AssertEquals('', C.ApiKey);
end;

procedure TAIBatchAPITests.ChangingProviderOrModelResetsBilling;
var C: TAIResolvedConnection; USD: Double;
begin
  Configure;
  SetModel('gpt-6-luna');
  Authorize;
  SetModel('gpt-6.1-terra');
  AssertFalse(FForm.ChkBilling.Checked);
  AssertFalse(FForm.BtnContinue.Enabled);
  Authorize;
  FForm.CbModel.Text := 'gpt-6-luna';
  FForm.ContinueClick(nil);
  AssertFalse(FForm.ApprovedConnection(C));
  AssertFalse(FForm.ChkBilling.Checked);
  Authorize;
  ChooseProvider(1);
  AssertFalse(FForm.ChkBilling.Checked);
  AssertEquals('', FForm.CbModel.Text);
  AssertEquals(0, FForm.CbModel.Items.Count);
  AssertEquals('https://fixture.invalid/v1', FForm.LblEndpoint.Caption);
  SetModel('gpt-6-luna');
  AssertFalse(FForm.EstimatedCost(USD));
  AssertEquals(0, Pos('US$', FForm.LblEstimate.Caption));
  Authorize;
  FForm.BtnContinue.Click;
  AssertTrue(FForm.ApprovedConnection(C));
  AssertEquals(FCustomID, C.Provider);
  AssertEquals('fixture-custom', C.ApiKey);
  AssertTrue(C.UseResponses);
  AssertFalse(C.UseNativeJSON);
end;

procedure TAIBatchAPITests.MissingOrRemovedCredentialsBlockContinuation;
var C: TAIResolvedConnection;
begin
  Configure;
  SetModel('gpt-6-luna');
  Authorize;
  (FStore as TSyntheticStore).Unavailable := True;
  FForm.BtnContinue.Click;
  AssertFalse(FForm.ApprovedConnection(C));
  AssertFalse(FForm.ChkBilling.Checked);
  Configure;
  AssertFalse(FForm.CbModel.Enabled);
  AssertFalse(FForm.BtnContinue.Enabled);
  (FStore as TSyntheticStore).Unavailable := False;
  FSettings.StageCredential('OpenAI', '');
  FSettings.StageCredential(FCustomID, '');
  Configure;
  AssertEquals(0, FForm.CbProvider.Items.Count);
  AssertFalse(FForm.ChkBilling.Enabled);
  AssertFalse(FForm.BtnContinue.Enabled);
end;

procedure TAIBatchAPITests.CostsOnlyPendingVersesWhenPriceAndUsageAreKnown;
var USD: Double;
begin
  FSettings.SetValue(aisProvider, 'OpenAI');
  FSettings.SetValue(aisModel, 'gpt-6-luna');
  Configure;
  AssertEquals('gpt-6-luna', FForm.CbModel.Text);
  AssertTrue(FForm.EstimatedCost(USD));
  AssertEquals(0.0013, USD, 0.000000001);
  AssertTrue(Pos('US$', FForm.LblEstimate.Caption) > 0);
  Configure(1, 0, 0);
  AssertFalse(FForm.EstimatedCost(USD));
  AssertEquals(0, Pos('US$', FForm.LblEstimate.Caption));
  Configure(1, High(Int64), 100);
  AssertFalse(FForm.EstimatedCost(USD));
  Configure;
  SetModel('no-price');
  AssertFalse(FForm.EstimatedCost(USD));
  AssertTrue(FForm.ChkBilling.Enabled);
end;

procedure TAIBatchAPITests.EmptyBatchOrInvalidModelCannotAuthorize;
var C: TAIResolvedConnection;
begin
  Configure(0);
  SetModel('gpt-6-luna');
  AssertFalse(FForm.ChkBilling.Enabled);
  C.ApiKey := 'previous';
  AssertFalse(ConfirmBatchAPI(nil, 0, 0, 0, C));
  AssertEquals('', C.ApiKey);
  Configure;
  SetModel(' ');
  AssertFalse(FForm.ChkBilling.Enabled);
  SetModel('invalid model');
  AssertFalse(FForm.ChkBilling.Enabled);
end;

initialization
  RegisterTest(TAIBatchAPITests);
end.
