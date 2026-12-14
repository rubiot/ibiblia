unit FormAssociationRanking;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Forms, Controls, Graphics, ExtCtrls, StdCtrls, CheckLst, Grids,
  ComCtrls, llmclient, ai_effective_settings, ai_association_benchmark,
  ai_association_ranking, FormAssociationBenchmark, ai_chatgpt_http, ai_options_worker,
  ai_recommendation_profiles, ai_catalog_update;

type
  TFrmAssociationRanking = class(TForm)
    LblProvider: TLabel;
    LblChosen: TLabel;
    Filter: TEdit;
    ModelList: TCheckListBox;
    BtnSelect: TButton;
    BtnClear: TButton;
    LblModes: TLabel;
    ChkNew: TCheckBox;
    ChkComplete: TCheckBox;
    LblFailure: TLabel;
    FailurePolicy: TComboBox;
    LblRanking: TLabel;
    BtnModelsDev: TButton;
    ViewMode: TComboBox;
    ResultSource: TComboBox;
    BtnImport, BtnExport, BtnUpdateOfficial: TButton;
    LblRules: TLabel;
    LblPassed: TLabel;
    LblOrder: TLabel;
    Approved: TStringGrid;
    LblOther: TLabel;
    Other: TStringGrid;
    LblReason: TLabel;
    LblEstimate: TLabel;
    TotalProgress: TProgressBar;
    LblStatus: TLabel;
    BtnStart: TButton;
    BtnManage: TButton;
    BtnPause: TButton;
    BtnCases: TButton;
    BtnDetails: TButton;
    BtnUse: TButton;
    BtnClose: TButton;
    Poll: TTimer;
    procedure SourceChanged(Sender: TObject);
    procedure ImportClick(Sender: TObject);
    procedure ExportClick(Sender: TObject);
    procedure UpdateOfficialClick(Sender: TObject);
    procedure SelectionChanged(Sender: TObject);
    procedure SelectClick(Sender: TObject);
    procedure FilterChanged(Sender: TObject);
    procedure ModeChanged(Sender: TObject);
    procedure ViewChanged(Sender: TObject);
    procedure ResizeResults(Sender: TObject);
    procedure GridClick(Sender: TObject);
    procedure DetailsClick(Sender: TObject);
    procedure StartClick(Sender: TObject);
    procedure ModelsDevClick(Sender: TObject);
    procedure ManageClick(Sender: TObject);
    procedure PauseClick(Sender: TObject);
    procedure UseClick(Sender: TObject);
    procedure PollTimer(Sender: TObject);
    procedure FormCloseQuery(Sender: TObject; var CanClose: Boolean);
    procedure SortClick(Sender: TObject; IsColumn: Boolean; Index: Integer);
    procedure SelectResult(Sender: TObject; ACol, ARow: Integer; var CanSelect: Boolean);
    procedure DrawResult(Sender: TObject; ACol, ARow: Integer; ARect: TRect; AState: TGridDrawState);
  private
    FConnection: TAIResolvedConnection;
    FModels, FChecked: TStringList;
    FPlan: TEvaluationPlan;
    FQueue, FPassed, FOther: TEvaluations;
    FSelected: TModelEvaluation;
    FSort: TRankMetric;
    FDescending, FUpdating, FRunning, FStopping: Boolean;
    FSavedOnly, FSaveFailed: Boolean;
    FSubscription, FPaused, FPauseRequested, FNeedsLogin: Boolean;
    FAccountID: string;
    FPauseKind: TChatGPTFailureKind;
    FLogin: IAIOptionsTask;
    FModelsDevTask: IAIOptionsTask;
    FOfficialUpdate: ICatalogUpdateTask;
    FLastSummary: string;
    FInterruptions: Integer;
    FIndex, FCalls, FWithCost: Integer;
    FCost: Double;
    FClient: TBaseLLMClient;
    FSuccessIcon, FErrorIcon: TPortableNetworkGraphic;
    FRequest: TBenchmarkRequest;
    FChosen, FChosenEffort: string;
    FChosenComplete: Boolean;
    function Policy: TBasicFailurePolicy;
    procedure ClearQueue;
    procedure ShowSavedResults;
    procedure LoadSavedSource(PreserveSelection: Boolean);
    procedure PollCatalogUpdate;
    procedure CatalogStatus(const MessageText: string; Warning: Boolean = False);
    function IsCatalog: Boolean;
    function SummaryReason(Item: TModelEvaluation): string;
    procedure ShowSummary(Item: TModelEvaluation);
    function CanUse(Item: TModelEvaluation): Boolean;
    procedure UpdateBudget;
    procedure UpdateResults;
    procedure SelectItem(Item: TModelEvaluation);
    procedure SelectGridRow(Grid: TStringGrid; Row: Integer);
    procedure StartNext;
    procedure Finish;
    procedure SetRunning(Value: Boolean);
    procedure PauseQueue(Kind: TChatGPTFailureKind; const Failure: string);
    procedure UpdatePlanControls;
    procedure PollLogin;
    procedure ModelsDevStatus(const Status: string);
    procedure PollModelsDev;
    function ConfirmPlan: Boolean;
    function Consumption: string;
  protected
    function HistoryDirectory: string; virtual;
    function CatalogPath(Bundled: Boolean): string; virtual;
    function CatalogCachePath: string; virtual;
    function BeginCatalogUpdate: ICatalogUpdateTask; virtual;
    function PickCatalogFile(ForExport: Boolean; out Path: string): Boolean; virtual;
    function ConfirmCatalog(const Title, Preview: string): Boolean; virtual;
    function CreateClient(const Connection: TAIResolvedConnection): TBaseLLMClient; virtual;
    function ConfirmUsage(const Account, Cases: string; MaxCalls: Integer;
      Resuming, Interrupted: Boolean): Boolean; virtual;
    function BeginSignIn(const ClientID: string): IAIOptionsTask; virtual;
    function BeginModelsDevRefresh(const Connection: TAIResolvedConnection): IAIOptionsTask; virtual;
  public
    destructor Destroy; override;
    procedure Configure(const Connection: TAIResolvedConnection; Models: TStrings;
      SavedOnly: Boolean = False);
    procedure FocusSavedResult(Origin: TRecommendationOrigin; Complete: Boolean;
      const Model, Effort: string);
    function SavedOrigin: TRecommendationOrigin;
    property Running: Boolean read FRunning;
    property Paused: Boolean read FPaused;
    property ChosenModel: string read FChosen;
    property ChosenEffort: string read FChosenEffort;
    property ChosenComplete: Boolean read FChosenComplete;
  end;

resourcestring
  SRNew = 'Associate from scratch';
  SRComplete = 'Complete missing associations';
  SREffort = 'Effort';
  SRModel = 'Model';
  SRPoints = 'Score';
  SRTime = 'Time (s)';
  SRCost = 'Est. USD';
  SCPersonal = 'My evaluations';
  SCBundled = 'iBiblia catalog';
  SCImported = 'Imported catalog';

function EffortText(const Effort: string): string;
function ChooseRankedAssociationModel(AOwner: TComponent; const Connection: TAIResolvedConnection;
  Models: TStrings; out ChosenModel, ChosenEffort: string; out ChosenComplete: Boolean;
  SavedOnly: Boolean = False): Boolean;

implementation

uses
  Math, ui_style, ai_model_pricing, ai_providers, ai_chatgpt_session,
  DateUtils, LCLIntf, form_ranking_usage, ai_association_history, ai_models_dev,
  Dialogs, ai_evaluation_runs, ai_evaluation_catalog, ai_evaluation_summary,
  ai_recommendation_sources, ai_official_catalog;

{$R *.lfm}

resourcestring
  SCQuickExport = 'Export…';
  SCLiveExportHint = 'Export all completed levels from this comparison, including failed basic cases.';
  SCChanged = 'The destination changed during confirmation. Check the file and try again.';
  SRTitle = 'Compare association models';
  SRHistoryTitle = 'Saved association results';
  SRHistoryRules = 'Latest completed evaluation for each model and reasoning effort on this computer. Time and cost reflect the original test.';
  SRHistoryPlanRules = 'Latest completed evaluation for each model and reasoning effort on this computer. Times reflect the original test.';
  SRHistoryEmpty = 'No saved results for this mode. Run a comparison to save results here.';
  SRHistoryReady = 'Viewing saved results uses no API calls or plan credits.';
  SRHistoryReadError = 'Some saved results could not be read. Other results are still available.';
  SRHistorySaveError = 'Some results could not be saved on this computer.';
  SRHistoryOld = 'Test or prompt has changed. Run a new comparison before using this result.';
  SRHistoryUnavailable = 'This configuration is not available for the current connection.';
  SRDate = 'Tested on';
  SREffortDefault = 'Default';
  SREffortOff = 'Off';
  SRPicked = 'Filter models · Selection %d of %d';
  SRFind = 'Filter models…';
  SRSelect = 'Select visible';
  SRClear = 'Clear all';
  SRModes = 'Modes to test';
  SRFailure = 'If a basic case fails';
  SRStopModel = 'Stop testing this mode';
  SRRetrySame = 'Retry once at the same effort';
  SRUpToMedium = 'Increase effort up to medium';
  SRUpToMax = 'Increase effort up to maximum';
  SRAdaptiveHint = 'Only supported levels are tried. All basic cases must pass at the same effort. Higher effort can increase cost and response time.';
  SREffortMinimal = 'Minimal';
  SREffortLow = 'Low';
  SREffortMedium = 'Medium';
  SREffortHigh = 'High';
  SREffortXHigh = 'Very high';
  SREffortMax = 'Maximum';
  SREffortAuto = 'Dynamic';
  SRAttempts = '%d attempts. The ranking uses only the approved effort. View details to compare attempts.';
  SRFailedAt = 'Failed through %s';
  SRRecheck = 'Try the same case again. A pass on retry marks the model unstable and excludes it from the ranking.';
  SRRanking = 'Ranking by mode';
  SRRules = 'Pass all %d basic cases to qualify. The score is the average F1 for %d additional cases. Only synthetic examples are sent.';
  SRPassed = 'Qualified (%d)';
  SROther = 'Outside the ranking (%d)';
  SROrder = 'Click a column to sort. Time is the mean per call.';
  SRTokens = 'Tokens';
  SRState = 'Status';
  SRWhy = 'Reason or progress';
  SRNotStarted = 'Choose the models and modes to compare.';
  SRNoPassed = 'No qualified models yet';
  SRNoOther = 'No other results';
  SRHint = 'The score runs from 0 to 100. Time, tokens and cost include the basic cases. A dash means the total is unknown or incomplete.';
  SRDetails = 'View details';
  SRCases = 'Review cases';
  SRUse = 'Use selected model';
  SRStart = 'Start comparison';
  SRStop = 'Stop comparison';
  SRClose = 'Close';
  SRBudget = 'Up to %d calls · Reference cost %s · Higher effort may cost more.';
  SRForecast = 'Based on 450 input and 50 output tokens per call, without cache, at the maximum call count. Reasoning can add tokens. This estimate is not a spending limit.';
  SRModelsDevRefresh = 'Refresh Models.dev';
  SRModelsDevHint = 'Refresh public model data for this provider. No API key, project text or model selection is sent.';
  SRModelsDevBundled = 'Using the Models.dev catalog included with iBiblia.';
  SRModelsDevCached = 'Models.dev catalog last updated on %s.';
  SRModelsDevLoading = 'Updating the Models.dev catalog…';
  SRModelsDevDone = 'Models.dev catalog updated.';
  SRModelsDevFailed = 'Could not update Models.dev. You can continue with the current catalog.';
  SRMissing = 'unavailable';
  SRPartial = '%s (partial)';
  SRReady = 'The current settings will only change if you choose to use a model.';
  SRPreparing = 'Preparing a synthetic test…';
  SRTesting = '%s · %s · Case %d/%d · %d calls · %s';
  SREnd = '%s · %d calls · Estimated total cost %s';
  SRDone = 'Comparison complete';
  SRStopping = 'Stopping after the current request…';
  SRInterrupted = 'Comparison stopped';
  SRError = 'Could not prepare or evaluate the request.';
  SREligible = '%s · %d calls · Score %.1f/100 · %s';
  SRIncomplete = '%s · Calls %d · %s';
  SRProgress = 'Case %d of %d';
  SRQuick = 'Basic and scored cases';
  SRNote = 'A failed basic case disqualifies only the tested effort and mode. Open the details to inspect each response.';
  SRReview = 'Compare the synthetic cases before starting. A good score does not guarantee the same quality on your project.';
  SRPlan = 'ChatGPT plan';
  SRBilling = 'Billing';
  SROrderPlan = 'Sort by score, median time per case or tokens.';
  SRHintPlan = 'Scores range from 0 to 100. Time and tokens cover completed cases, including basic cases. A dash means the token count is incomplete.';
  SRPlanBudget = 'Up to %d calls · Uses your ChatGPT plan or credits.';
  SRPlanUsed = 'ChatGPT plan · Interruptions: %d';
  SRPlanEnd = '%s · %d completed calls · %s';
  SRPlanPause = 'Pause';
  SRPlanResume = 'Resume';
  SRPlanPausing = 'Pausing after the current request...';
  SRPlanPaused = 'Paused · %s · %s · Case %d/%d · %d completed calls';
  SRPlanContinue = 'Keep this window open to resume. Completed cases will be preserved.';
  SRPlanManage = 'Manage usage';
  SRPlanSignIn = 'Sign in again...';
  SRPlanCancel = 'Cancel sign-in';
  SRPlanBrowser = 'Sign in with the same ChatGPT account and workspace in your browser.';
  SRPlanSession = 'The ChatGPT session changed. Start a new comparison with the selected account.';
  SRPlanMissing = 'This model is no longer available to this account.';
  SRPlanFailed = 'Unable to verify the ChatGPT session. Sign in again and resume the comparison.';
  SRPlanRetry = '%s · %s · %d remaining';
  SRPlanCases = '%s · %s · up to %d calls';
  SRPlanLimit = 'Plan usage is paused. Check your usage before resuming.';
  SRPlanDetails = 'Interruptions: %d';

function Dollars(Amount: Double): string;
begin
  Result := 'US$ ' + FormatFloat('0.000000##', Amount);
end;

function AmountText(Amount: Double; Known, Total: Integer): string;
begin
  if Known = 0 then Exit(SRMissing);
  Result := Dollars(Amount);
  if Known < Total then Result := Format(SRPartial, [Result]);
end;

procedure TFrmAssociationRanking.Configure(const Connection: TAIResolvedConnection;
  Models: TStrings; SavedOnly: Boolean);
var I: Integer; NameText: string;
begin
  FUpdating := True;
  FSavedOnly := SavedOnly;
  FConnection := Connection;
  FSubscription := UsesChatGPTPlan(Connection.Provider);
  if FSubscription and not FSavedOnly then
  begin
    CheckAIConnectionSession(Connection);
    FAccountID := ChatGPTSessionClient;
    ChkComplete.Checked := False;
  end;
  FSuccessIcon := TPortableNetworkGraphic.Create;
  FErrorIcon := TPortableNetworkGraphic.Create;
  FModels := TStringList.Create;
  FModels.UseLocale := False;
  FModels.CaseSensitive := True;
  FModels.Sorted := True;
  FModels.Duplicates := dupIgnore;
  FChecked := TStringList.Create;
  FChecked.UseLocale := False;
  FChecked.CaseSensitive := True;
  if not FSavedOnly then FPlan := BuildEvaluationPlan(False);
  FSort := rmPoints;
  FDescending := True;
  ApplyDialogStyle(Self);
  Caption := SRTitle;
  StyleControl(LblProvider, uirSectionTitle);
  StyleControl(LblRanking, uirSectionTitle);
  StyleControl(LblPassed, uirSectionTitle);
  StyleControl(LblModes, uirSectionTitle);
  StyleControl(LblOther, uirSectionTitle);
  StyleControl(LblStatus, uirSectionTitle);
  StyleControl(LblOrder, uirHint);
  StyleControl(LblReason, uirHint);
  LblPassed.Font.Color := UISuccessColor;
  LblOther.Font.Color := UIMutedTextColor;
  LblProvider.Font.Size := 12;
  LblRanking.Font.Size := 12;
  LblProvider.Caption := Connection.Definition.DisplayName;
  if LblProvider.Caption = '' then LblProvider.Caption := Connection.Provider;
  LblRanking.Caption := SRRanking;
  BtnModelsDev.Visible := not FSavedOnly and ModelsDevSupported(FConnection.Provider);
  BtnModelsDev.Caption := SRModelsDevRefresh;
  LblModes.Caption := SRModes;
  LblOrder.Caption := SROrder;
  ChkNew.Caption := SRNew;
  ChkComplete.Caption := SRComplete;
  LblFailure.Caption := SRFailure;
  FailurePolicy.Items.Add(SRStopModel);
  FailurePolicy.Items.Add(SRRetrySame);
  FailurePolicy.Items.Add(SRUpToMedium);
  FailurePolicy.Items.Add(SRUpToMax);
  FailurePolicy.ItemIndex := Ord(bfMedium);
  BtnSelect.Caption := SRSelect;
  BtnClear.Caption := SRClear;
  BtnDetails.Caption := SRDetails;
  BtnCases.Caption := SRCases;
  BtnUse.Caption := SRUse;
  BtnClose.Caption := SRClose;
  LblEstimate.Hint := SRForecast;
  Filter.TextHint := SRFind;
  FailurePolicy.Hint := SRAdaptiveHint;
  ViewMode.Items.Add(SRNew);
  ViewMode.Items.Add(SRComplete);
  ViewMode.ItemIndex := 0;
  Approved.Hint := SRHint;
  if FSubscription then
  begin
    LblProvider.Caption := SRPlan;
    LblOrder.Caption := SROrderPlan;
    LblEstimate.Width := BtnPause.Left - LblEstimate.Left - UIScale(Self, 8);
    LblEstimate.Hint := SRPlanContinue;
    Approved.Hint := SRHintPlan;
    BtnManage.Caption := SRPlanManage;
    BtnManage.Visible := not FSavedOnly;
  end;
  Other.Hint := SRNote;
  LblStatus.Caption := SRReady;
  if BtnModelsDev.Visible then ModelsDevStatus('');
  for I := 0 to Models.Count-1 do
  begin
    NameText := Trim(Models[I]);
    if (NameText <> '') and (not FSubscription or ChatGPTModelAvailable(NameText)) then
      FModels.Add(NameText);
  end;
  if (Trim(Connection.Model) <> '') and
    (not FSubscription or (FModels.IndexOf(Connection.Model) >= 0)) then
  begin
    FModels.Add(Connection.Model);
    FChecked.Add(Connection.Model);
  end;
  FUpdating := False;
  if FSavedOnly then
  begin
    ShowSavedResults;
    Exit;
  end;
  BtnExport.Caption := SCQuickExport;
  BtnExport.Hint := SCLiveExportHint;
  BtnCases.Width := UIScale(Self, 132);
  BtnExport.Left := BtnCases.Left + BtnCases.Width + UIScale(Self, 10);
  BtnExport.Width := UIScale(Self, 98);
  FilterChanged(nil);
  ModelList.ItemIndex := ModelList.Items.IndexOf(Connection.Model);
  SetRunning(False);
  UpdateResults;
end;

function TFrmAssociationRanking.HistoryDirectory: string;
begin
  Result := EvaluationHistoryDirectory;
end;

function EffortText(const Effort: string): string;
begin
  case Effort of
    'default': Result := SREffortDefault;
    'none', 'disabled': Result := SREffortOff;
    'minimal': Result := SREffortMinimal;
    'low': Result := SREffortLow;
    'medium': Result := SREffortMedium;
    'high': Result := SREffortHigh;
    'xhigh': Result := SREffortXHigh;
    'max': Result := SREffortMax;
    'auto': Result := SREffortAuto;
    else Result := Effort;
  end;
end;

function TestedOn(Item: TModelEvaluation): string;
begin
  Result := FormatDateTime('ddddd hh:nn', UniversalTimeToLocal(Item.EvaluatedUTC));
end;

{$I formassociationranking_catalog.inc}

procedure TFrmAssociationRanking.ShowSavedResults;
var
  Definition: TAIProviderDefinition;
  ExtraHeight: Integer;

  procedure Widen(Control: TControl);
  begin
    Control.SetBounds(LblProvider.Left, Control.Top,
      Control.Width + Control.Left - LblProvider.Left, Control.Height);
  end;

begin
  Caption := SRHistoryTitle;
  FUpdating := True;
  try
    // Use the entire comparison area for results, without any live test controls.
    LblChosen.Hide;
    Filter.Hide;
    ModelList.Hide;
    BtnSelect.Hide;
    BtnClear.Hide;
    LblModes.Hide;
    ChkNew.Hide;
    ChkComplete.Hide;
    LblFailure.Hide;
    FailurePolicy.Hide;
    BtnCases.Hide;
    BtnStart.Hide;
    TotalProgress.Hide;
    LblEstimate.Hide;
    ExtraHeight := LblStatus.Top - LblReason.Top - LblReason.Height - UIScale(Self, 8);
    LblReason.Top := LblReason.Top + ExtraHeight;
    Other.Top := Other.Top + ExtraHeight;
    LblOther.Top := LblOther.Top + ExtraHeight;
    Approved.Height := Approved.Height + ExtraHeight;
    Widen(LblRules);
    Widen(LblPassed);
    Widen(Approved);
    Widen(LblOther);
    Widen(Other);
    Widen(LblReason);
    Approved.ColCount := 8;
    Other.ColCount := 5;
    ResultSource.Items.Add(SCPersonal);
    ResultSource.Items.Add(SCBundled);
    ResultSource.Items.Add(SCImported);
    ResultSource.ItemIndex := PersonalSource;
    ResultSource.Hint := SCSourceHint;
    ResultSource.Visible := TryBuiltinAIProvider(FConnection.Provider, Definition);
    LblRanking.Visible := not ResultSource.Visible;
    BtnImport.Visible := ResultSource.Visible;
    BtnImport.Caption := SCImport;
    BtnImport.Hint := SCImportHint;
    BtnExport.Caption := SCExport;
    BtnExport.Hint := SCExportHint;
    BtnUpdateOfficial.Caption := SCUpdateOfficial;
    BtnUpdateOfficial.Hint := SCUpdateOfficialHint;
  finally
    FUpdating := False;
  end;
  SourceChanged(nil);
end;

procedure TFrmAssociationRanking.FilterChanged(Sender: TObject);
var I, Idx: Integer; Query: string;
begin
  if FUpdating or not Assigned(FModels) then Exit;
  FUpdating := True;
  ModelList.Items.BeginUpdate;
  try
    ModelList.Items.Clear;
    Query := LowerCase(Trim(Filter.Text));
    for I := 0 to FModels.Count-1 do
      if (Query = '') or (Pos(Query, LowerCase(FModels[I])) > 0) then
      begin
        Idx := ModelList.Items.Add(FModels[I]);
        ModelList.Checked[Idx] := FChecked.IndexOf(FModels[I]) >= 0;
      end;
  finally
    ModelList.Items.EndUpdate;
    FUpdating := False;
  end;
end;

procedure TFrmAssociationRanking.SelectionChanged(Sender: TObject);
var I, Index: Integer;
begin
  if FUpdating or FRunning or FPaused then Exit;
  for I := 0 to ModelList.Count-1 do
  begin
    Index := FChecked.IndexOf(ModelList.Items[I]);
    if ModelList.Checked[I] then
    begin
      if Index < 0 then FChecked.Add(ModelList.Items[I]);
    end
    else if Index >= 0 then FChecked.Delete(Index);
  end;
  UpdateBudget;
end;

procedure TFrmAssociationRanking.SelectClick(Sender: TObject);
var I: Integer;
begin
  if FRunning or FPaused then Exit;
  FUpdating := True;
  try
    if Sender = BtnClear then FChecked.Clear;
    for I := 0 to ModelList.Count-1 do ModelList.Checked[I] := Sender = BtnSelect;
  finally
    FUpdating := False;
  end;
  SelectionChanged(nil);
end;

procedure TFrmAssociationRanking.ModeChanged(Sender: TObject);
begin
  if FUpdating or FRunning or FPaused or not Assigned(FModels) then Exit;
  if Policy = bfRetry then FailurePolicy.Hint := SRRecheck
  else if Policy = bfStop then FailurePolicy.Hint := SRNote
  else FailurePolicy.Hint := SRAdaptiveHint;
  if ChkNew.Checked <> ChkComplete.Checked then
  begin
    ViewMode.ItemIndex := Ord(ChkComplete.Checked);
    ViewChanged(nil);
  end;
  UpdateBudget;
end;

function TFrmAssociationRanking.Policy: TBasicFailurePolicy;
begin
  if FailurePolicy.ItemIndex < 0 then Exit(bfStop);
  Result := TBasicFailurePolicy(FailurePolicy.ItemIndex);
end;

procedure TFrmAssociationRanking.UpdateBudget;
var N, I, Known, PerModel: Integer; Amount, Sum: Double;
begin
  if FSavedOnly or FRunning or FPaused then Exit;
  N := 0;
  LblChosen.Caption := Format(SRPicked, [FChecked.Count, FModels.Count]);
  if FSubscription then LblEstimate.Hint := SRPlanContinue;
  Sum := 0;
  Known := 0;
  for I := 0 to FChecked.Count-1 do
  begin
    PerModel := 0;
    if ChkNew.Checked then Inc(PerModel, PlannedCalls(FConnection.Provider, FChecked[I], Policy, FPlan[False]));
    if ChkComplete.Checked then Inc(PerModel, PlannedCalls(FConnection.Provider, FChecked[I], Policy, FPlan[True]));
    Inc(N, PerModel);
    if not FSubscription and ProjectedCallCost(FConnection.Provider, FChecked[I], Amount) then
    begin
      Inc(Known);
      Sum := Sum + PerModel * Amount;
    end;
  end;
  BtnStart.Enabled := (N > 0) and (FChecked.Count > 0) and not Assigned(FModelsDevTask);
  if (N = 0) or (FChecked.Count = 0) then LblEstimate.Caption := SRNotStarted
  else if FSubscription then
    LblEstimate.Caption := Format(SRPlanBudget, [N])
  else
    LblEstimate.Caption := Format(SRBudget, [N, AmountText(Sum, Known, FChecked.Count)]);
  if Length(FQueue) = 0 then TotalProgress.Max := Max(1, N);
end;

procedure TFrmAssociationRanking.ViewChanged(Sender: TObject);
begin
  if FUpdating then Exit;
  FSelected := nil;
  UpdateResults;
end;

procedure TFrmAssociationRanking.ResizeResults(Sender: TObject);
var W: Integer;
begin
  if FUpdating or not Assigned(FModels) then Exit;
  W := Approved.ClientWidth - UIScale(Self, 3);
  Approved.ColWidths[Approved.ColCount-1] := UIScale(Self, 100);
  W := W - Approved.ColWidths[Approved.ColCount-1];
  if FSavedOnly then
  begin
    Approved.ColWidths[6] := UIScale(Self, 156);
    W := W - Approved.ColWidths[6];
  end;
  Approved.ColWidths[0] := UIScale(Self, 32);
  Approved.ColWidths[2] := UIScale(Self, 66);
  Approved.ColWidths[3] := UIScale(Self, 90);
  Approved.ColWidths[4] := UIScale(Self, 75);
  Approved.ColWidths[5] := UIScale(Self, 114);
  Approved.ColWidths[1] := Max(40, W - Approved.ColWidths[0] - Approved.ColWidths[2] -
    Approved.ColWidths[3] - Approved.ColWidths[4] - Approved.ColWidths[5]);
  W := Other.ClientWidth - UIScale(Self, 3);
  Other.ColWidths[Other.ColCount-1] := Approved.ColWidths[Approved.ColCount-1];
  W := W - Other.ColWidths[Other.ColCount-1];
  if FSavedOnly then
  begin
    Other.ColWidths[3] := Approved.ColWidths[6];
    W := W - Other.ColWidths[3];
  end;
  Other.ColWidths[0] := W div 3;
  Other.ColWidths[1] := UIScale(Self, 132);
  Other.ColWidths[2] := Max(40, W - Other.ColWidths[0] - Other.ColWidths[1]);
end;

procedure TFrmAssociationRanking.SortClick(Sender: TObject; IsColumn: Boolean; Index: Integer);
var Metric: TRankMetric;
begin
  if not IsColumn or (Index < 1) or (Index >= Approved.ColCount) then Exit;
  if Index = Approved.ColCount-1 then Metric := rmEffort
  else Metric := TRankMetric(Index-1);
  if FSubscription and (Metric = rmCost) then Exit;
  if FSort = Metric then FDescending := not FDescending
  else FDescending := Metric in [rmPoints, rmDate];
  FSort := Metric;
  UpdateResults;
end;

procedure TFrmAssociationRanking.UpdateResults;
var
  Mode: Boolean;
  I, Basic, Col: Integer;
  Item: TModelEvaluation;
  Arrow: string;
begin
  if FUpdating or not Assigned(FModels) then Exit;
  Mode := ViewMode.ItemIndex = 1;
  Basic := 0;
  for I := 0 to High(FPlan[Mode]) do
    if FPlan[Mode][I].Qualifier then Inc(Basic);
  if not FSavedOnly then
    LblRules.Caption := Format(SRRules, [Basic, Length(FPlan[Mode])-Basic]);
  FUpdating := True;
  Approved.BeginUpdate;
  Other.BeginUpdate;
  try
    FPassed := nil;
    FOther := nil;
    for Item in FQueue do
      if Item.Complete = Mode then
      begin
        if Item.State = esApproved then Insert(Item, FPassed, Length(FPassed))
        else Insert(Item, FOther, Length(FOther));
      end;
    SortApproved(FPassed, FSort, FDescending);
    if not Assigned(FSelected) and (Length(FPassed) > 0) then FSelected := FPassed[0];
    if not Assigned(FSelected) and not FRunning and (Length(FOther) > 0) then FSelected := FOther[0];
    LblPassed.Caption := Format(SRPassed, [Length(FPassed)]);
    LblOther.Caption := Format(SROther, [Length(FOther)]);
    Approved.RowCount := Max(2, 1+Length(FPassed));
    Approved.Rows[1].Clear;
    Approved.Cells[0,0] := '#';
    Approved.Cells[1,0] := SRModel;
    Approved.Cells[2,0] := SRPoints;
    Approved.Cells[3,0] := SRTime;
    Approved.Cells[4,0] := SRTokens;
    if FSubscription then Approved.Cells[5,0] := SRBilling
    else Approved.Cells[5,0] := SRCost;
    if FSavedOnly then Approved.Cells[6,0] := SRDate;
    Approved.Cells[Approved.ColCount-1,0] := SREffort;
    if FSort = rmEffort then Col := Approved.ColCount-1 else Col := Ord(FSort)+1;
    if FDescending then Arrow := ' ↓' else Arrow := ' ↑';
    Approved.Cells[Col,0] := Approved.Cells[Col,0]+Arrow;
    for I := 0 to High(FPassed) do
    begin
      Item := FPassed[I];
      Approved.Cells[0,I+1] := IntToStr(I+1);
      Approved.Cells[1,I+1] := Item.Model;
      Approved.Cells[2,I+1] := FormatFloat('0.0',Item.Points);
      Approved.Cells[3,I+1] := FormatFloat('0.00',Item.RankingSeconds);
      if Item.TokensKnown then Approved.Cells[4,I+1] := IntToStr(Item.Tokens)
      else Approved.Cells[4,I+1] := '—';
      if FSubscription then Approved.Cells[5,I+1] := SRPlan
      else if Item.CostKnown then Approved.Cells[5,I+1] := FormatFloat('0.000000##',Item.CostUSD)
      else Approved.Cells[5,I+1] := '—';
      if FSavedOnly then Approved.Cells[6,I+1] := TestedOn(Item);
      Approved.Cells[Approved.ColCount-1,I+1] := EffortText(Item.Effort);
      if Item = FSelected then Approved.Row := I+1;
    end;
    Other.RowCount := Max(2, 1+Length(FOther));
    Other.Rows[1].Clear;
    Other.Cells[0,0] := SRModel;
    Other.Cells[1,0] := SRState;
    Other.Cells[2,0] := SRWhy;
    if FSavedOnly then Other.Cells[3,0] := SRDate;
    Other.Cells[Other.ColCount-1,0] := SREffort;
    for I := 0 to High(FOther) do
    begin
      Item := FOther[I];
      Other.Cells[0,I+1] := Item.Model;
      Other.Cells[1,I+1] := Item.StatusText;
      if (Item.State = esRunning) or (FPaused and (Item = FQueue[FIndex]) and
         (FPauseKind = cfManual)) then
        Other.Cells[2,I+1] := Format(SRProgress, [Item.Calls+1, Length(Item.Entries)])
      else Other.Cells[2,I+1] := Item.Reason;
      if FSavedOnly then Other.Cells[3,I+1] := TestedOn(Item);
      Other.Cells[Other.ColCount-1,I+1] := EffortText(Item.Effort);
      if Item = FSelected then Other.Row := I+1;
    end;
  finally
    Approved.EndUpdate;
    Other.EndUpdate;
    FUpdating := False;
  end;
  ResizeResults(nil);
  SelectItem(FSelected);
end;

function TFrmAssociationRanking.CanUse(Item: TModelEvaluation): Boolean;
begin
  Result := Assigned(Item) and (Item.State = esApproved) and not FRunning and not Assigned(FLogin);
  if Result and FSavedOnly then
    Result := (FModels.IndexOf(Item.Model) >= 0) and
      (Item.BenchmarkVersion = CurrentBenchmarkVersion) and
      (Item.PromptVersion = CurrentPromptVersion) and
      SupportsAssociationEffort(FConnection.Provider, Item.Model, Item.Effort) and
      (not FSubscription or ChatGPTModelAvailable(Item.Model));
end;

procedure TFrmAssociationRanking.SelectItem(Item: TModelEvaluation);
var CostText: string; Attempt: TModelEvaluation; N: Integer;
begin
  FSelected := Item;
  Approved.Invalidate;
  Other.Invalidate;
  BtnDetails.Enabled := Assigned(Item) and ((Item.Calls > 0) or Assigned(Item.Previous)
    or (Item.Summary.Runs > 0)) and not FRunning;
  BtnUse.Enabled := CanUse(Item);
  LblReason.Font.Color := UIMutedTextColor;
  if not Assigned(Item) and IsCatalog then LblReason.Caption := SCEmpty
  else if not Assigned(Item) and FSavedOnly then LblReason.Caption := SRHistoryEmpty
  else if not Assigned(Item) then LblReason.Caption := SRReview
  else if Item.Summary.Runs > 0 then ShowSummary(Item)
  else
  begin
    if FSubscription then CostText := Format(SRPlanUsed,[Item.Interruptions])
    else if (Item.Calls = 0) or not Item.CostKnown then CostText := '—'
    else CostText := Dollars(Item.CostUSD);
    if Item.State = esApproved then
    begin
      LblReason.Font.Color := UISuccessColor;
      LblReason.Caption := Format(SREligible, [Item.Model, Item.Calls, Item.Points, CostText]);
      if Assigned(Item.Previous) then
      begin
        N := 1;
        Attempt := Item.Previous;
        while Assigned(Attempt) do
        begin
          Inc(N);
          Attempt := Attempt.Previous;
        end;
        LblReason.Caption := LblReason.Caption + LineEnding + Format(SRAttempts,[N]);
      end;
      if FSavedOnly and not BtnUse.Enabled then
      begin
        LblReason.Font.Color := UIMutedTextColor;
        if (Item.BenchmarkVersion <> CurrentBenchmarkVersion) or
          (Item.PromptVersion <> CurrentPromptVersion) then
          LblReason.Caption := LblReason.Caption + LineEnding + SRHistoryOld
        else LblReason.Caption := LblReason.Caption + LineEnding + SRHistoryUnavailable;
      end;
    end
    else
    begin
      if Item.State = esRejected then LblReason.Font.Color := UIErrorColor;
      LblReason.Caption := Format(SRIncomplete, [Item.Model, Item.Calls, CostText]) +
        LineEnding + Item.Reason;
      if (Item.State = esRejected) and Assigned(Item.Previous) then
        LblReason.Caption := Format(SRFailedAt, [EffortText(Item.Effort)]) +
          ' · ' + Item.Model + LineEnding + Item.Reason;
    end;
  end;
  LblReason.Hint := LblReason.Caption;
end;

procedure TFrmAssociationRanking.SelectGridRow(Grid: TStringGrid; Row: Integer);
begin
  if FUpdating or (Row < 1) then Exit;
  if (Grid = Approved) and (Row <= Length(FPassed)) then SelectItem(FPassed[Row-1])
  else if (Grid = Other) and (Row <= Length(FOther)) then SelectItem(FOther[Row-1]);
end;

procedure TFrmAssociationRanking.SelectResult(Sender: TObject; ACol, ARow: Integer; var CanSelect: Boolean);
begin
  // Both grids select their first cell while creating handles. Keep the best result selected.
  if CanSelect and TStringGrid(Sender).Focused then SelectGridRow(TStringGrid(Sender), ARow);
end;

procedure TFrmAssociationRanking.GridClick(Sender: TObject);
begin
  SelectGridRow(TStringGrid(Sender), TStringGrid(Sender).Row);
end;

procedure TFrmAssociationRanking.DrawResult(Sender: TObject; ACol, ARow: Integer;
  ARect: TRect; AState: TGridDrawState);
var
  Grid: TStringGrid;
  Item: TModelEvaluation;
  Value: string;
  Style: TTextStyle;
  Mark: TBenchmarkMark;
  Pad: Integer;
begin
  if FUpdating or not Assigned(FModels) then Exit;
  Grid := TStringGrid(Sender);
  Item := nil;
  if ARow > 0 then
  begin
    if (Grid = Approved) and (ARow <= Length(FPassed)) then Item := FPassed[ARow-1]
    else if (Grid = Other) and (ARow <= Length(FOther)) then Item := FOther[ARow-1];
  end;
  Value := Grid.Cells[ACol,ARow];
  Pad := UIScale(Self, 6);
  with Grid.Canvas do
  begin
    Font.Assign(Grid.Font);
    Font.Color := UITextColor;
    Brush.Style := bsSolid;
    Brush.Color := clWhite;
    if ARow = 0 then
    begin
      Brush.Color := $00F5EFE9;
      Font.Style := [fsBold];
      if (Grid = Approved) and (((FSort = rmEffort) and (ACol = Approved.ColCount-1)) or
        ((FSort <> rmEffort) and (ACol = Ord(FSort)+1))) then Font.Color := UIAccentColor;
    end
    else if not Assigned(Item) then
    begin
      Font.Color := UIMutedTextColor;
      Value := '';
      if (Grid = Approved) and (ACol = 1) then Value := SRNoPassed;
      if (Grid = Other) and (ACol = 0) then Value := SRNoOther;
    end
    else
    begin
      if FSelected = Item then Brush.Color := $00FCEEDF;
      if ((Grid = Approved) and (ACol = 2)) or ((Grid = Other) and (ACol = 1)) then
      begin
        Font.Style := [fsBold];
        case Item.State of
          esApproved: Font.Color := UISuccessColor;
          esRejected: Font.Color := UIErrorColor;
          esUnstable, esInconclusive: Font.Color := UIWarningColor;
          esRunning: Font.Color := UIAccentColor;
        end;
      end;
    end;
    FillRect(ARect);
    Inc(ARect.Left, Pad);
    Dec(ARect.Right, Pad);
    if Assigned(Item) and (ACol = 1) then
    begin
      case Item.State of
        esApproved: Mark := bmExact;
        esRejected: Mark := bmError;
        esUnstable, esInconclusive: Mark := bmReview;
        else Mark := bmPending;
      end;
      if Mark <> bmPending then
      begin
        DrawBenchmarkMark(Self, Grid.Canvas, Mark, ARect.Left, (ARect.Top+ARect.Bottom) div 2,
          FSuccessIcon, FErrorIcon);
        Inc(ARect.Left, UIScale(Self, 24));
      end;
    end;
    Style := TextStyle;
    Style.SingleLine := True;
    Style.EndEllipsis := True;
    Style.ShowPrefix := False;
    Style.Layout := tlCenter;
    Style.Alignment := taLeftJustify;
    if (Grid = Approved) and (ACol >= 2) then Style.Alignment := taRightJustify;
    TextRect(ARect, ARect.Left, ARect.Top, Value, Style);
  end;
end;

procedure TFrmAssociationRanking.DetailsClick(Sender: TObject);
var
  Dialog: TFrmAssociationBenchmark;
  Conn: TAIResolvedConnection;

  procedure AddResults(Item: TModelEvaluation);
  var Summary: string;
  begin
    if Assigned(Item.Previous) then AddResults(Item.Previous);
    if Item.Calls = 0 then Exit;
    Summary := SREffort + ' · ' + EffortText(Item.Effort) + ' · ' + Item.StatusText;
    if FSavedOnly then Summary := Summary + ' · ' + TestedOn(Item);
    if FSubscription then Summary := Summary + ' · ' + Format(SRPlanDetails,[Item.Interruptions])
    else if Item.CostKnown then Summary := Summary + ' · ' + Dollars(Item.CostUSD);
    if Item.Reason <> '' then Summary := Summary + ' · ' + Item.Reason;
    if not Assigned(Item.Previous) then
      Dialog.Review(Conn, Copy(Item.Entries, 0, Item.Calls), ViewMode.Text, Summary)
    else
      Dialog.AddAttempt(Copy(Item.Entries, 0, Item.Calls), Summary);
  end;

begin
  if FRunning then Exit;
  Conn := FConnection;
  if Sender = BtnCases then
  begin
    if FSavedOnly then Exit;
    try
      PrepareEvaluationMessages(FPlan[ViewMode.ItemIndex = 1]);
    except
      LblStatus.Caption := SRError;
      Exit;
    end;
  end
  else
  begin
    if Assigned(FSelected) and (FSelected.Summary.Runs > 0) then
    begin
      MessageDlg(FSelected.Model + ' · ' + EffortText(FSelected.Effort),
        LblReason.Caption + LineEnding + Format(SCVersions, [FSelected.BenchmarkVersion,
        FSelected.PromptVersion, TestedOn(FSelected)]) + LineEnding + LblRules.Caption,
        mtInformation, [mbOK], 0);
      Exit;
    end;
    if not Assigned(FSelected) or ((FSelected.Calls = 0) and not Assigned(FSelected.Previous)) then Exit;
    Conn.Model := FSelected.Model;
  end;
  Dialog := TFrmAssociationBenchmark.Create(Self);
  try
    Dialog.PopupMode := pmExplicit;
    Dialog.PopupParent := Self;
    if Sender = BtnCases then
      Dialog.Review(Conn, FPlan[ViewMode.ItemIndex = 1], ViewMode.Text, SRQuick)
    else
      AddResults(FSelected);
    Dialog.ShowModal;
  finally
    Dialog.Free;
  end;
end;

procedure TFrmAssociationRanking.UseClick(Sender: TObject);
begin
  if not CanUse(FSelected) then Exit;
  FChosen := FSelected.Model;
  FChosenEffort := FSelected.Effort;
  FChosenComplete := FSelected.Complete;
  ModalResult := mrOK;
end;

procedure TFrmAssociationRanking.ClearQueue;
var Item: TModelEvaluation;
begin
  FSelected := nil;
  FPassed := nil;
  FOther := nil;
  for Item in FQueue do Item.Free;
  FQueue := nil;
end;

{$I formassociationranking_plan.inc}

procedure TFrmAssociationRanking.SetRunning(Value: Boolean);
var Editable: Boolean; Item: TModelEvaluation; Definition: TAIProviderDefinition;
begin
  FRunning := Value;
  FStopping := False;
  Editable := not Value and not FPaused;
  Filter.Enabled := Editable;
  ModelList.Enabled := Editable;
  BtnClear.Enabled := Editable;
  BtnSelect.Enabled := Editable;
  ChkNew.Enabled := Editable;
  ChkComplete.Enabled := Editable;
  FailurePolicy.Enabled := Editable;
  BtnModelsDev.Enabled := Editable and not Assigned(FModelsDevTask);
  BtnCases.Enabled := not Value;
  BtnExport.Visible := False;
  if Editable and TryBuiltinAIProvider(FConnection.Provider, Definition) then
    for Item in FQueue do
      if (Item.State in [esApproved, esRejected, esUnstable]) or Assigned(Item.Previous) then
      begin
        BtnExport.Visible := True;
        Break;
      end;
  if not Editable then BtnStart.Caption := SRStop
  else
  begin
    BtnStart.Caption := SRStart;
    UpdateBudget;
  end;
  UpdatePlanControls;
end;

procedure TFrmAssociationRanking.ModelsDevStatus(const Status: string);
var UpdatedUTC: TDateTime; Source: string;
begin
  if not Assigned(FModelsDevTask) then
  begin
    UpdatedUTC := ModelsDevUpdatedUTC(FConnection.Provider);
    if UpdatedUTC > 0 then
      Source := Format(SRModelsDevCached, [DateTimeToStr(UniversalTimeToLocal(UpdatedUTC))])
    else Source := SRModelsDevBundled;
    BtnModelsDev.Hint := Source + LineEnding + SRModelsDevHint;
  end;
  if Status = '' then Exit;
  LblStatus.Caption := Status;
  if FLastSummary <> '' then LblStatus.Caption := Status + '  ·  ' + FLastSummary;
  LblStatus.Hint := LblStatus.Caption;
end;

function TFrmAssociationRanking.BeginModelsDevRefresh(
  const Connection: TAIResolvedConnection): IAIOptionsTask;
begin
  Result := StartAIOptionsTask(aoModelsDev, Connection);
end;

procedure TFrmAssociationRanking.ModelsDevClick(Sender: TObject);
var PublicRequest: TAIResolvedConnection;
begin
  if FSavedOnly or FRunning or FPaused or Assigned(FModelsDevTask) or
    not ModelsDevSupported(FConnection.Provider) then Exit;
  // Public catalog downloads must never receive the user's connection or credentials.
  PublicRequest := Default(TAIResolvedConnection);
  PublicRequest.Provider := FConnection.Provider;
  try
    FModelsDevTask := BeginModelsDevRefresh(PublicRequest);
  except
    ModelsDevStatus(SRModelsDevFailed);
    Exit;
  end;
  BtnModelsDev.Enabled := False;
  BtnStart.Enabled := False;
  ModelsDevStatus(SRModelsDevLoading);
  Poll.Enabled := True;
end;

procedure TFrmAssociationRanking.PollModelsDev;
var Failure: string;
begin
  if not FModelsDevTask.Finished then Exit;
  Poll.Enabled := False;
  try
    FModelsDevTask.ReadResult(nil, Failure);
    if Failure = '' then ReloadModelsDev(FConnection.Provider);
  except
    Failure := SRModelsDevFailed;
  end;
  FModelsDevTask := nil;
  BtnModelsDev.Enabled := True;
  if Failure = '' then ModelsDevStatus(SRModelsDevDone)
  else ModelsDevStatus(SRModelsDevFailed);
  UpdateBudget;
end;

procedure TFrmAssociationRanking.StartClick(Sender: TObject);
var
  I, J, N: Integer;
  Mode: Boolean;
  Prices: array of Double;
  Price: Double;
  Item: TModelEvaluation;
begin
  if FSavedOnly or Assigned(FLogin) or Assigned(FModelsDevTask) then Exit;
  if FPaused then
  begin
    FStopping := True;
    Finish;
    Exit;
  end;
  if FRunning then
  begin
    FStopping := True;
    UpdatePlanControls;
    BtnStart.Enabled := False;
    LblStatus.Caption := SRStopping;
    Exit;
  end;
  if (FChecked.Count = 0) or not (ChkNew.Checked or ChkComplete.Checked) then Exit;
  if FSubscription and not ConfirmPlan then Exit;
  try
    if ChkNew.Checked then PrepareEvaluationMessages(FPlan[False]);
    if ChkComplete.Checked then PrepareEvaluationMessages(FPlan[True]);
  except
    LblStatus.Caption := SRError;
    Exit;
  end;
  ClearQueue;
  FChosen := '';
  FChosenEffort := '';
  FChosenComplete := False;
  FLastSummary := '';
  FSaveFailed := False;
  FIndex := 0;
  FCalls := 0;
  FInterruptions := 0;
  FCost := 0;
  FWithCost := 0;
  N := 0;
  TotalProgress.Position := 0;
  // Stable price order, keeping both modes together and unknown prices last.
  SetLength(Prices, FChecked.Count*2);
  for I := 0 to FChecked.Count-1 do
  begin
    if FSubscription or not ProjectedCallCost(FConnection.Provider, FChecked[I], Price) then
      Price := MaxDouble;
    for Mode := False to True do
    begin
      if Mode and not ChkComplete.Checked then Continue;
      if not Mode and not ChkNew.Checked then Continue;
      Item := TModelEvaluation.CreateComparison(FConnection.Provider, FChecked[I], Mode,
        Policy, FPlan[Mode]);
      J := Length(FQueue);
      while (J > 0) and (Prices[J-1] > Price) do
      begin
        Prices[J] := Prices[J-1];
        Dec(J);
      end;
      Prices[J] := Price;
      Insert(Item, FQueue, J);
      Inc(N, Item.MaxCalls);
    end;
  end;
  if ChkNew.Checked <> ChkComplete.Checked then ViewMode.ItemIndex := Ord(ChkComplete.Checked);
  TotalProgress.Max := N;
  SetRunning(True);
  LblStatus.Caption := SRPreparing;
  StartNext;
end;

function TFrmAssociationRanking.CreateClient(const Connection: TAIResolvedConnection): TBaseLLMClient;
begin
  Result := CreateBackend(Connection.Definition, Connection.Model, Connection.ApiKey,
    Connection.UseResponses, Connection.UseNativeJSON);
end;

procedure TFrmAssociationRanking.StartNext;
var Item: TModelEvaluation;
begin
  while not FStopping and (FIndex < Length(FQueue)) do
  begin
    Item := FQueue[FIndex];
    if Item.State in [esPending, esRunning] then
    begin
      if FPauseRequested then
      begin
        PauseQueue(cfManual,'');
        Exit;
      end;
      try
        if FSubscription then
        begin
          CheckAIConnectionSession(FConnection);
          if ChatGPTUsagePaused then
          begin
            PauseQueue(cfLimit,SRPlanLimit);
            Exit;
          end;
          if (ChatGPTAccount <> '') and not ChatGPTModelAvailable(Item.Model) then
          begin
            // Reauthorization can return a smaller account catalog.
            Item.Interrupt(SRPlanMissing);
            Continue;
          end;
          RequireChatGPTModel(Item.Model);
        end;
        if not Assigned(FClient) then
        begin
          FClient := CreateClient(ConnectionForModel(FConnection, Item.Model));
          FClient.PreferFastResponse := True;
          FClient.ReasoningEffort := Item.Effort;
        end;
        FRequest := TBenchmarkRequest.Create(FClient, Item.NextMessages, FSubscription);
        FRequest.Start;
      except
        FreeAndNil(FRequest);
        if FSubscription then
        begin
          PauseQueue(cfSignIn,SRPlanFailed);
          Exit;
        end;
        Item.Interrupt(SRError);
      end;
      if Assigned(FRequest) then
      begin
        Poll.Enabled := True;
        LblStatus.Caption := Format(SRTesting, [Item.Model + ' · ' + EffortText(Item.Effort), ViewMode.Items[Ord(Item.Complete)],
          Item.Calls+1, Length(Item.Entries), FCalls, Consumption]);
        LblStatus.Hint := LblStatus.Caption;
        UpdateResults;
        Exit;
      end;
    end;
    // Skip unused calls after an early exit; they are never counted as paid calls.
    TotalProgress.Position := TotalProgress.Position + Item.MaxCalls - Item.Calls;
    FreeAndNil(FClient);
    Inc(FIndex);
  end;
  Finish;
end;

procedure TFrmAssociationRanking.PollTimer(Sender: TObject);
var
  Item: TModelEvaluation;
  Amount: Double;
begin
  if Assigned(FOfficialUpdate) then
  begin
    PollCatalogUpdate;
    Exit;
  end;
  if Assigned(FModelsDevTask) then
  begin
    PollModelsDev;
    Exit;
  end;
  if Assigned(FLogin) then
  begin
    PollLogin;
    Exit;
  end;
  if not Assigned(FRequest) or not FRequest.Finished then Exit;
  Poll.Enabled := False;
  FRequest.WaitFor;
  Item := FQueue[FIndex];
  try
    if FSubscription and (FRequest.Error <> '') then
    begin
      if not FStopping and not FRequest.ModelUnavailable then
      begin
        PauseQueue(FRequest.FailureKind,FRequest.Error);
        Exit;
      end;
      Inc(FInterruptions);
      Item.Pause(FRequest.Error);
      Item.Interrupt('');
    end
    else
    try
      Inc(FCalls);
      TotalProgress.Position := TotalProgress.Position + 1;
      if not FSubscription and
        EstimateModelCost(FConnection.Provider, Item.Model, FRequest.Response.Usage, Amount) then
      begin
        Inc(FWithCost);
        FCost := FCost + Amount;
      end;
      Item.RecordResponse(FRequest.Response, FRequest.Error, FRequest.Milliseconds);
      // Save each finished model and mode immediately, even if the queue later stops.
      if (Item.State in [esApproved, esRejected, esUnstable]) and
        not SaveEvaluation(HistoryDirectory, FConnection.Provider, Item) then
        FSaveFailed := True;
      if not FStopping and AdvanceEffort(FQueue[FIndex], FPlan[Item.Complete]) then
      begin
        TotalProgress.Position := TotalProgress.Position + Item.MaxCalls - Item.Calls -
          FQueue[FIndex].MaxCalls;
        if FSelected = Item then FSelected := FQueue[FIndex];
        FreeAndNil(FClient);
      end;
    except
      Item.Interrupt(SRError);
    end;
  finally
    FreeAndNil(FRequest);
  end;
  StartNext;
end;

procedure TFrmAssociationRanking.Finish;
var Item: TModelEvaluation; Summary: string;
begin
  FreeAndNil(FClient);
  FPaused := False;
  FPauseRequested := False;
  if FStopping then
  begin
    for Item in FQueue do Item.Interrupt('');
    Summary := SRInterrupted;
  end
  else Summary := SRDone;
  if FSubscription then LblStatus.Caption := Format(SRPlanEnd,[Summary,FCalls,Consumption])
  else LblStatus.Caption := Format(SREnd,[Summary, FCalls, Consumption]);
  if FSaveFailed then LblStatus.Caption := SRHistorySaveError + '  ' + LblStatus.Caption;
  FLastSummary := LblStatus.Caption;
  LblStatus.Hint := LblStatus.Caption;
  SetRunning(False);
  FSelected := nil;
  UpdateResults;
end;

procedure TFrmAssociationRanking.FormCloseQuery(Sender: TObject; var CanClose: Boolean);
begin
  if Assigned(FOfficialUpdate) then
  begin
    Poll.Enabled := False;
    FOfficialUpdate := nil;
  end;
  if Assigned(FModelsDevTask) then
  begin
    Poll.Enabled := False;
    FModelsDevTask.Cancel;
    FModelsDevTask := nil;
  end;
  if Assigned(FLogin) then
  begin
    CanClose := FLogin.Cancel;
    if CanClose then FLogin := nil;
    Exit;
  end;
  if FRunning and FSubscription then
  begin
    Poll.Enabled := False;
    ReleaseBenchmarkRequest(FRequest,FClient);
    FStopping := True;
    Finish;
  end;
  CanClose := not FRunning;
  if FRunning then StartClick(nil);
end;

destructor TFrmAssociationRanking.Destroy;
begin
  FUpdating := True;
  if Assigned(Poll) then Poll.Enabled := False;
  if Assigned(FModelsDevTask) then FModelsDevTask.Cancel;
  if Assigned(FLogin) then FLogin.Cancel;
  ReleaseBenchmarkRequest(FRequest,FClient);
  FSuccessIcon.Free;
  FErrorIcon.Free;
  ClearQueue;
  FChecked.Free;
  FreeAndNil(FModels);
  inherited Destroy;
end;

function ChooseRankedAssociationModel(AOwner: TComponent; const Connection: TAIResolvedConnection;
  Models: TStrings; out ChosenModel, ChosenEffort: string; out ChosenComplete: Boolean;
  SavedOnly: Boolean): Boolean;
var Dialog: TFrmAssociationRanking;
begin
  ChosenModel := '';
  ChosenEffort := '';
  ChosenComplete := False;
  Dialog := TFrmAssociationRanking.Create(AOwner);
  try
    // Make the owner explicit before allocating control handles. LCL otherwise
    // destroys and recreates the entire form when entering and leaving ShowModal.
    if AOwner is TCustomForm then
    begin
      Dialog.PopupMode := pmExplicit;
      Dialog.PopupParent := TCustomForm(AOwner);
    end;
    Dialog.Configure(Connection, Models, SavedOnly);
    Result := Dialog.ShowModal = mrOK;
    if Result then
    begin
      ChosenModel := Dialog.ChosenModel;
      ChosenEffort := Dialog.ChosenEffort;
      ChosenComplete := Dialog.ChosenComplete;
    end;
  finally
    Dialog.Free;
  end;
end;

end.
