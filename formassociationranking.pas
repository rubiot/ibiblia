unit FormAssociationRanking;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Forms, Controls, Graphics, ExtCtrls, StdCtrls, CheckLst, Grids,
  ComCtrls, llmclient, ai_effective_settings, ai_association_benchmark,
  ai_association_ranking, FormAssociationBenchmark, ai_chatgpt_http, ai_options_worker;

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
    ChkConfirm: TCheckBox;
    LblRanking: TLabel;
    ViewMode: TComboBox;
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
    procedure SelectionChanged(Sender: TObject);
    procedure SelectClick(Sender: TObject);
    procedure FilterChanged(Sender: TObject);
    procedure ModeChanged(Sender: TObject);
    procedure ViewChanged(Sender: TObject);
    procedure ResizeResults(Sender: TObject);
    procedure GridClick(Sender: TObject);
    procedure DetailsClick(Sender: TObject);
    procedure StartClick(Sender: TObject);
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
    FSubscription, FPaused, FPauseRequested, FNeedsLogin: Boolean;
    FAccountID: string;
    FPauseKind: TChatGPTFailureKind;
    FLogin: IAIOptionsTask;
    FInterruptions: Integer;
    FIndex, FCalls, FWithCost: Integer;
    FCost: Double;
    FClient: TBaseLLMClient;
    FSuccessIcon, FErrorIcon: TPortableNetworkGraphic;
    FRequest: TBenchmarkRequest;
    FChosen: string;
    procedure ClearQueue;
    procedure UpdateBudget;
    procedure UpdateResults;
    procedure SelectItem(Item: TModelEvaluation);
    procedure StartNext;
    procedure Finish;
    procedure SetRunning(Value: Boolean);
    procedure PauseQueue(Kind: TChatGPTFailureKind; const Failure: string);
    procedure UpdatePlanControls;
    procedure PollLogin;
    function ConfirmPlan: Boolean;
    function Consumption: string;
  protected
    function CreateClient(const Connection: TAIResolvedConnection): TBaseLLMClient; virtual;
    function ConfirmUsage(const Account, Cases: string; MaxCalls: Integer;
      Resuming, Interrupted: Boolean): Boolean; virtual;
    function BeginSignIn(const ClientID: string): IAIOptionsTask; virtual;
  public
    destructor Destroy; override;
    procedure Configure(const Connection: TAIResolvedConnection; Models: TStrings);
    property Running: Boolean read FRunning;
    property Paused: Boolean read FPaused;
    property ChosenModel: string read FChosen;
  end;

function ChooseRankedAssociationModel(AOwner: TComponent; const Connection: TAIResolvedConnection;
  Models: TStrings; out ChosenModel: string): Boolean;

implementation

uses
  Math, ui_style, ai_model_pricing, ai_providers, ai_chatgpt_session,
  LCLIntf, form_ranking_usage;

{$R *.lfm}

resourcestring
  SRTitle = 'Compare association models';
  SRPicked = 'Filter models · Selection %d of %d';
  SRFind = 'Filter models…';
  SRSelect = 'Select visible';
  SRClear = 'Clear all';
  SRModes = 'Modes to test';
  SRNew = 'Associate from scratch';
  SRComplete = 'Complete missing associations';
  SRConfirm = 'Recheck a failed basic case';
  SRRetryHint = 'Repeat only the first failed basic case. A pass on retry marks the model unstable and excludes it from the ranking.';
  SRRanking = 'Ranking by mode';
  SRRules = 'Pass all %d basic cases to qualify. The score is the average F1 for %d additional cases. Only synthetic examples are sent.';
  SRPassed = 'Qualified (%d)';
  SROther = 'Outside the ranking (%d)';
  SROrder = 'Click a column to sort. Time is the mean per call.';
  SRModel = 'Model';
  SRPoints = 'Score';
  SRTime = 'Time (s)';
  SRTokens = 'Tokens';
  SRCost = 'Est. USD';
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
  SRBudget = 'Up to %d calls · Projected cost without early exits %s · Charges may apply.';
  SRForecast = 'Reference of 450 input and 50 output tokens per call, without cache. This is not a cap. Prices are estimates from iBiblia.pricing.json.';
  SRMissing = 'unavailable';
  SRPartial = '%s (partial)';
  SRReady = 'The current settings will only change if you choose to use a model.';
  SRPreparing = 'Preparing a synthetic test…';
  SRTesting = '%s · %s · Case %d/%d · %d calls · %s';
  SREnd = '%s · %d calls · Estimated cost %s';
  SRDone = 'Comparison complete';
  SRStopping = 'Stopping after the current request…';
  SRInterrupted = 'Comparison stopped';
  SRError = 'Could not prepare or evaluate the request.';
  SREligible = '%s · %d calls · Score %.1f/100 · %s';
  SRIncomplete = '%s · Calls %d · %s';
  SRProgress = 'Case %d of %d';
  SRQuick = 'Basic and scored cases';
  SRNote = 'A failed basic case eliminates the model only in this mode. Open the details to inspect each response.';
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
  Models: TStrings);
var I: Integer; NameText: string;
begin
  FUpdating := True;
  FConnection := Connection;
  FSubscription := UsesChatGPTPlan(Connection.Provider);
  if FSubscription then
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
  FPlan := BuildEvaluationPlan(False);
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
  LblModes.Caption := SRModes;
  LblOrder.Caption := SROrder;
  ChkNew.Caption := SRNew;
  ChkComplete.Caption := SRComplete;
  ChkConfirm.Caption := SRConfirm;
  BtnSelect.Caption := SRSelect;
  BtnClear.Caption := SRClear;
  BtnDetails.Caption := SRDetails;
  BtnCases.Caption := SRCases;
  BtnUse.Caption := SRUse;
  BtnClose.Caption := SRClose;
  LblEstimate.Hint := SRForecast;
  Filter.TextHint := SRFind;
  ChkConfirm.Hint := SRRetryHint;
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
    BtnManage.Visible := True;
  end;
  Other.Hint := SRNote;
  LblStatus.Caption := SRReady;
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
  FilterChanged(nil);
  ModelList.ItemIndex := ModelList.Items.IndexOf(Connection.Model);
  SetRunning(False);
  UpdateResults;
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
  if ChkNew.Checked <> ChkComplete.Checked then
  begin
    ViewMode.ItemIndex := Ord(ChkComplete.Checked);
    ViewChanged(nil);
  end;
  UpdateBudget;
end;

procedure TFrmAssociationRanking.UpdateBudget;
var N, I, Known: Integer; Amount, Sum: Double;
begin
  if FRunning or FPaused then Exit;
  N := 0;
  if ChkNew.Checked then Inc(N, Length(FPlan[False]));
  if ChkComplete.Checked then Inc(N, Length(FPlan[True]));
  LblChosen.Caption := Format(SRPicked, [FChecked.Count, FModels.Count]);
  if FSubscription then LblEstimate.Hint := SRPlanContinue;
  Sum := 0;
  Known := 0;
  if not FSubscription then
    for I := 0 to FChecked.Count-1 do
      if ProjectedCallCost(FConnection.Provider, FChecked[I], Amount) then
      begin
        Inc(Known);
        Sum := Sum + N * Amount;
      end;
  BtnStart.Enabled := (N > 0) and (FChecked.Count > 0);
  if not BtnStart.Enabled then LblEstimate.Caption := SRNotStarted
  else if FSubscription then
    LblEstimate.Caption := Format(SRPlanBudget, [N * FChecked.Count])
  else
    LblEstimate.Caption := Format(SRBudget, [N * FChecked.Count, AmountText(Sum, Known, FChecked.Count)]);
  if Length(FQueue) = 0 then TotalProgress.Max := Max(1, N * FChecked.Count);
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
  Approved.ColWidths[0] := UIScale(Self, 36);
  Approved.ColWidths[2] := UIScale(Self, 72);
  Approved.ColWidths[3] := UIScale(Self, 96);
  Approved.ColWidths[4] := UIScale(Self, 90);
  Approved.ColWidths[5] := UIScale(Self, 125);
  Approved.ColWidths[1] := Max(40, W - Approved.ColWidths[0] - Approved.ColWidths[2] -
    Approved.ColWidths[3] - Approved.ColWidths[4] - Approved.ColWidths[5]);
  W := Other.ClientWidth - UIScale(Self, 3);
  Other.ColWidths[0] := W div 3;
  Other.ColWidths[1] := UIScale(Self, 132);
  Other.ColWidths[2] := Max(40, W - Other.ColWidths[0] - Other.ColWidths[1]);
end;

procedure TFrmAssociationRanking.SortClick(Sender: TObject; IsColumn: Boolean; Index: Integer);
var Metric: TRankMetric;
begin
  if not IsColumn or (Index < 1) or (Index > 5) then Exit;
  Metric := TRankMetric(Index-1);
  if FSubscription and (Metric = rmCost) then Exit;
  if FSort = Metric then FDescending := not FDescending
  else FDescending := Metric = rmPoints;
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
    Col := Ord(FSort)+1;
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
      if Item = FSelected then Approved.Row := I+1;
    end;
    Other.RowCount := Max(2, 1+Length(FOther));
    Other.Rows[1].Clear;
    Other.Cells[0,0] := SRModel;
    Other.Cells[1,0] := SRState;
    Other.Cells[2,0] := SRWhy;
    for I := 0 to High(FOther) do
    begin
      Item := FOther[I];
      Other.Cells[0,I+1] := Item.Model;
      Other.Cells[1,I+1] := Item.StatusText;
      if (Item.State = esRunning) or (FPaused and (Item = FQueue[FIndex]) and
         (FPauseKind = cfManual)) then
        Other.Cells[2,I+1] := Format(SRProgress, [Item.Calls+1, Length(Item.Entries)])
      else Other.Cells[2,I+1] := Item.Reason;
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

procedure TFrmAssociationRanking.SelectItem(Item: TModelEvaluation);
var CostText: string;
begin
  FSelected := Item;
  Approved.Invalidate;
  Other.Invalidate;
  BtnDetails.Enabled := Assigned(Item) and (Item.Calls > 0) and not FRunning;
  BtnUse.Enabled := Assigned(Item) and (Item.State = esApproved) and not FRunning and not Assigned(FLogin);
  LblReason.Font.Color := UIMutedTextColor;
  if not Assigned(Item) then LblReason.Caption := SRReview
  else
  begin
    if FSubscription then CostText := Format(SRPlanUsed,[Item.Interruptions])
    else if (Item.Calls = 0) or not Item.CostKnown then CostText := '—'
    else CostText := Dollars(Item.CostUSD);
    if Item.State = esApproved then
    begin
      LblReason.Font.Color := UISuccessColor;
      LblReason.Caption := Format(SREligible, [Item.Model, Item.Calls, Item.Points, CostText]);
    end
    else
    begin
      if Item.State = esRejected then LblReason.Font.Color := UIErrorColor;
      LblReason.Caption := Format(SRIncomplete, [Item.Model, Item.Calls, CostText]) +
        LineEnding + Item.Reason;
    end;
  end;
  LblReason.Hint := LblReason.Caption;
end;

procedure TFrmAssociationRanking.SelectResult(Sender: TObject; ACol, ARow: Integer; var CanSelect: Boolean);
begin
  if FUpdating or (ARow < 1) or not CanSelect then Exit;
  if (Sender = Approved) and (ARow <= Length(FPassed)) then SelectItem(FPassed[ARow-1])
  else if (Sender = Other) and (ARow <= Length(FOther)) then SelectItem(FOther[ARow-1]);
end;

procedure TFrmAssociationRanking.GridClick(Sender: TObject);
var CanSelect: Boolean;
begin
  CanSelect := True;
  SelectResult(Sender, 0, TStringGrid(Sender).Row, CanSelect);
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
      if (Grid = Approved) and (ACol = Ord(FSort)+1) then Font.Color := UIAccentColor;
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
  Entries: TBenchmarkEntries;
  Summary: string;
begin
  if FRunning then Exit;
  Conn := FConnection;
  if Sender = BtnCases then
  begin
    try
      PrepareEvaluationMessages(FPlan[ViewMode.ItemIndex = 1]);
    except
      LblStatus.Caption := SRError;
      Exit;
    end;
    Entries := FPlan[ViewMode.ItemIndex = 1];
    Summary := SRQuick;
  end
  else
  begin
    if not Assigned(FSelected) or (FSelected.Calls = 0) then Exit;
    Conn := ConnectionForModel(FConnection, FSelected.Model);
    Entries := Copy(FSelected.Entries, 0, FSelected.Calls);
    Summary := FSelected.StatusText;
    if FSubscription then Summary := Summary + ' · ' + Format(SRPlanDetails,[FSelected.Interruptions]);
    if FSelected.Reason <> '' then Summary := Summary + ' · ' + FSelected.Reason;
  end;
  Dialog := TFrmAssociationBenchmark.Create(Self);
  try
    Dialog.PopupMode := pmExplicit;
    Dialog.PopupParent := Self;
    Dialog.Review(Conn, Entries, ViewMode.Text, Summary);
    Dialog.ShowModal;
  finally
    Dialog.Free;
  end;
end;

procedure TFrmAssociationRanking.UseClick(Sender: TObject);
begin
  if FRunning or Assigned(FLogin) or not Assigned(FSelected) or (FSelected.State <> esApproved) then Exit;
  FChosen := FSelected.Model;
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
var Editable: Boolean;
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
  ChkConfirm.Enabled := Editable;
  BtnCases.Enabled := not Value;
  if not Editable then BtnStart.Caption := SRStop
  else
  begin
    BtnStart.Caption := SRStart;
    UpdateBudget;
  end;
  UpdatePlanControls;
end;

procedure TFrmAssociationRanking.StartClick(Sender: TObject);
var
  I, J, N: Integer;
  Mode: Boolean;
  Prices: array of Double;
  Price: Double;
  Item: TModelEvaluation;
begin
  if Assigned(FLogin) then Exit;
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
      Item := TModelEvaluation.Create(FConnection.Provider, FChecked[I], Mode,
        ChkConfirm.Checked, FPlan[Mode]);
      J := Length(FQueue);
      while (J > 0) and (Prices[J-1] > Price) do
      begin
        Prices[J] := Prices[J-1];
        Dec(J);
      end;
      Prices[J] := Price;
      Insert(Item, FQueue, J);
      Inc(N, Length(Item.Entries));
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
        LblStatus.Caption := Format(SRTesting, [Item.Model, ViewMode.Items[Ord(Item.Complete)],
          Item.Calls+1, Length(Item.Entries), FCalls, Consumption]);
        LblStatus.Hint := LblStatus.Caption;
        UpdateResults;
        Exit;
      end;
    end;
    // Skip unused calls after an early exit; they are never counted as paid calls.
    TotalProgress.Position := TotalProgress.Position + Length(FPlan[Item.Complete]) - Item.Calls;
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
  LblStatus.Hint := LblStatus.Caption;
  SetRunning(False);
  FSelected := nil;
  UpdateResults;
end;

procedure TFrmAssociationRanking.FormCloseQuery(Sender: TObject; var CanClose: Boolean);
begin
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
  Models: TStrings; out ChosenModel: string): Boolean;
var Dialog: TFrmAssociationRanking;
begin
  ChosenModel := '';
  Dialog := TFrmAssociationRanking.Create(AOwner);
  try
    // Make the owner explicit before allocating control handles. LCL otherwise
    // destroys and recreates the entire form when entering and leaving ShowModal.
    if AOwner is TCustomForm then
    begin
      Dialog.PopupMode := pmExplicit;
      Dialog.PopupParent := TCustomForm(AOwner);
    end;
    Dialog.Configure(Connection, Models);
    Result := Dialog.ShowModal = mrOK;
    if Result then ChosenModel := Dialog.ChosenModel;
  finally
    Dialog.Free;
  end;
end;

end.
