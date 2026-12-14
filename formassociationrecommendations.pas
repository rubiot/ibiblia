unit FormAssociationRecommendations;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Forms, Controls, Graphics, StdCtrls, ExtCtrls, Grids, ai_effective_settings,
  ai_recommendation_profiles, ai_recommendation_sources, ai_catalog_update;

type
  TFrmAssociationRecommendations = class(TForm)
    LblProvider, LblOffline, LblMode, LblSource, LblRules, LblEmpty, LblDetail, LblStatus: TLabel;
    ModeList, SourceList: TComboBox;
    Profiles: TListBox;
    Comparison: TStringGrid;
    BtnCompare, BtnHistory, BtnUse, BtnClose, BtnUpdateOfficial: TButton;
    LblUpdate: TLabel;
    UpdateTimer: TTimer;
    procedure UpdateOfficialClick(Sender: TObject);
    procedure UpdateTimerTimer(Sender: TObject);
    procedure FilterChanged(Sender: TObject);
    procedure DrawProfile(Control: TWinControl; Index: Integer; ARect: TRect; State: TOwnerDrawState);
    procedure ProfileClick(Sender: TObject);
    procedure CompareClick(Sender: TObject);
    procedure CompareCells(Sender: TObject; ACol, ARow, BCol, BRow: Integer; var Order: Integer);
    procedure SortClick(Sender: TObject; IsColumn: Boolean; Index: Integer);
    procedure SelectCell(Sender: TObject; ACol, ARow: Integer; var CanSelect: Boolean);
    procedure GridResize(Sender: TObject);
    procedure HistoryClick(Sender: TObject);
    procedure UseClick(Sender: TObject);
  private
    FData: TRecommendationData;
    FCatalogTask: ICatalogUpdateTask;
    FConnection: TAIResolvedConnection;
    FModels: TStringList;
    FCandidates: TRecommendationCandidates;
    FProfiles: TRecommendations;
    FSelected: TRecommendationCandidate;
    FUpdating, FSubscription, FPreview, FCompare, FDescending: Boolean;
    FSort: Integer;
    FChosenModel, FChosenEffort: string;
    FChosenComplete: Boolean;
    function Source: TRecommendationSource;
    function CanUse(const Model, Effort: string): Boolean;
    function GridItem(Row: Integer): TRecommendationCandidate;
    procedure ReloadData;
    procedure RefreshCandidates;
    procedure UpdateSelection(const Candidate: TRecommendationCandidate);
    procedure UpdateView;
    procedure FillGrid;
    procedure SortGrid;
  protected
    function ReadData: TRecommendationData; virtual;
    function BeginCatalogUpdate: ICatalogUpdateTask; virtual;
  public
    destructor Destroy; override;
    procedure Configure(const Connection: TAIResolvedConnection; Models: TStrings);
    property ChosenModel: string read FChosenModel;
    property ChosenEffort: string read FChosenEffort;
    property ChosenComplete: Boolean read FChosenComplete;
  end;

function ChooseRecommendedAssociationModel(AOwner: TComponent; const Connection: TAIResolvedConnection;
  Models: TStrings; out ChosenModel, ChosenEffort: string; out ChosenComplete: Boolean): Boolean;

implementation

uses
  Math, DateUtils, LCLType, ui_style, ai_chatgpt_session, ai_association_history,
  ai_association_ranking, FormAssociationRanking, ai_providers, llmclient, ai_official_catalog;

{$R *.lfm}

resourcestring
  SRecTitle = 'Association recommendations';
  SRecHeading = 'Models for %s';
  SRecMode = 'Association mode';
  SRecSource = 'Source';
  SRecCombined = 'iBiblia and my evaluations';
  SRecOffline = 'Offline comparison · No credits used';
  SRecBalanced = 'Balanced';
  SRecEconomy = 'Economical';
  SRecFast = 'Fast';
  SRecQuality = 'Highest accuracy';
  SRecUse = 'Use this model';
  SRecCompare = 'View comparison';
  SRecBack = 'Recommendations';
  SRecHistory = 'Saved results…';
  SRecProfiles = 'Recommendations require a score of at least %d/100 and a gap of at most %d points from the best result.';
  SRecGrid = 'All qualified configurations. Click a heading to sort. Times are medians per call.';
  SRecPricing = 'Estimated cost per test at current prices.';
  SRecSeconds = '%s s per call';
  SRecUSD = 'US$ %s per test';
  SRecDate = 'Tests · %d    Last run · %s';
  SRecSave = 'Use this model to apply its effort to the selected mode. Confirm with OK in the options to save.';
  SRecPreview = 'Preview only. None of the qualified models are on the current model list.';
  SRecBlocked = 'This configuration is unavailable. Check the connection and model list in the options.';
  SRecReadError = 'Some results could not be read. Check Saved results before choosing.';
  SRecImported = 'iBiblia has not verified the source of this file. Check the results before using them.';
  SRecEmpty = 'No evaluations for this provider and mode yet.';
  SRecImport = 'To open a local file, choose Saved results and then Import catalog.';
  SRecEvaluate = 'You can test models in Advanced evaluation in the AI options.';
  SRecIneligible = 'No configuration qualified with the current test and prompt. See Saved results for details.';
  SRecWeak = 'No qualified model reached the minimum score. View the comparison to review the results.';
  SRecPersonal = 'Personal';
  SRecLocalFile = 'Imported';

const
  ModelCol = 0;
  EffortCol = 1;
  PointsCol = 2;
  TimeCol = 3;
  SourceCol = 4;
  CostCol = 5;

function OriginText(Origin: TRecommendationOrigin): string;
begin
  Result := '';
  case Origin of
    roBundled: Result := 'iBíblia';
    roPersonal: Result := SRecPersonal;
    roImported: Result := SRecLocalFile;
  end;
end;

function ProfileText(Profile: TRecommendationProfile): string;
begin
  Result := '';
  case Profile of
    rpBalanced: Result := SRecBalanced;
    rpEconomy: Result := SRecEconomy;
    rpFast: Result := SRecFast;
    rpQuality: Result := SRecQuality;
  end;
end;

function SecondsText(const Candidate: TRecommendationCandidate): string;
begin
  if Candidate.Seconds > 0 then Result := FormatFloat('0.00#', Candidate.Seconds)
  else Result := '—';
end;

function CostText(const Candidate: TRecommendationCandidate): string;
begin
  if Candidate.CostKnown then Result := FormatFloat('0.0000####', Candidate.CostUSD)
  else Result := '—';
end;

destructor TFrmAssociationRecommendations.Destroy;
begin
  FUpdating := True;
  if Assigned(UpdateTimer) then UpdateTimer.Enabled := False;
  FCatalogTask := nil;
  FData.Free;
  FModels.Free;
  inherited Destroy;
end;

function TFrmAssociationRecommendations.ReadData: TRecommendationData;
begin
  Result := TRecommendationData.Create(FConnection.Provider, EvaluationHistoryDirectory,
    BundledEvaluationCatalog, EvaluationCatalogPath(False), CachedEvaluationCatalog);
end;

function TFrmAssociationRecommendations.Source: TRecommendationSource;
begin
  if SourceList.Enabled then Result := TRecommendationSource(SourceList.ItemIndex)
  else Result := rsPersonal;
end;

procedure TFrmAssociationRecommendations.Configure(const Connection: TAIResolvedConnection;
  Models: TStrings);
var ProviderName, Model: string; Definition: TAIProviderDefinition;
begin
  FUpdating := True;
  FConnection.Provider := Connection.Provider;
  FConnection.Definition := Connection.Definition;
  FConnection.ChatGPTVersion := Connection.ChatGPTVersion;
  FSubscription := UsesChatGPTPlan(Connection.Provider);
  FModels := TStringList.Create;
  FModels.UseLocale := False;
  FModels.CaseSensitive := True;
  FModels.Sorted := True;
  FModels.Duplicates := dupIgnore;
  if Assigned(Models) then
    for Model in Models do
      if (Trim(Model) <> '') and (not FSubscription or ChatGPTModelAvailable(Model)) then
        FModels.Add(Model);

  ApplyDialogStyle(Self);
  Caption := SRecTitle;
  StyleControl(LblProvider, uirSectionTitle);
  LblProvider.Font.Size := 13;
  ProviderName := Connection.Definition.DisplayName;
  if ProviderName = '' then ProviderName := Connection.Provider;
  LblProvider.Caption := Format(SRecHeading, [ProviderName]);
  StyleControl(LblOffline, uirHint);
  LblOffline.Caption := SRecOffline;
  StyleControl(LblRules, uirHint);
  StyleControl(LblDetail, uirSectionTitle);
  StyleControl(LblStatus, uirHint);
  LblMode.Caption := SRecMode;
  LblSource.Caption := SRecSource;
  ModeList.Items.Add(SRNew);
  ModeList.Items.Add(SRComplete);
  ModeList.ItemIndex := 0;
  SourceList.Enabled := TryBuiltinAIProvider(Connection.Provider, Definition);
  if SourceList.Enabled then
  begin
    SourceList.Items.Add(SRecCombined);
    SourceList.Items.Add(SCBundled);
    SourceList.Items.Add(SCPersonal);
    SourceList.Items.Add(SCImported);
  end
  else SourceList.Items.Add(SCPersonal);
  SourceList.ItemIndex := 0;
  BtnUpdateOfficial.Caption := SCUpdateOfficial;
  BtnUpdateOfficial.Hint := SCUpdateOfficialHint;
  BtnUpdateOfficial.Visible := SourceList.Enabled;
  if not BtnUpdateOfficial.Visible then
    SourceList.Width := BtnUpdateOfficial.Left + BtnUpdateOfficial.Width - SourceList.Left;
  StyleControl(LblUpdate, uirHint);
  BtnHistory.Caption := SRecHistory;
  BtnUse.Caption := SRecUse;
  BtnClose.Caption := SUICancel;
  Profiles.ItemHeight := UIScale(Self, 66);
  Comparison.ColCount := 6 - Ord(FSubscription);
  Comparison.DefaultRowHeight := UIScale(Self, 29);
  FSort := PointsCol;
  FDescending := True;
  FData := ReadData;
  FUpdating := False;
  FilterChanged(nil);
end;

function TFrmAssociationRecommendations.CanUse(const Model, Effort: string): Boolean;
begin
  Result := (Model <> '') and (FModels.IndexOf(Model) >= 0) and
    SupportsAssociationEffort(FConnection.Provider, Model, Effort) and
    (not FSubscription or (ChatGPTModelAvailable(Model) and
      ((FConnection.ChatGPTVersion = 0) or (FConnection.ChatGPTVersion = ChatGPTSessionVersion))));
end;

function TFrmAssociationRecommendations.BeginCatalogUpdate: ICatalogUpdateTask;
begin
  Result := StartCatalogUpdate;
end;

procedure TFrmAssociationRecommendations.UpdateOfficialClick(Sender: TObject);
begin
  if Assigned(FCatalogTask) or not BtnUpdateOfficial.Visible or
    not (Source in [rsCombined, rsBundled]) then Exit;
  try
    FCatalogTask := BeginCatalogUpdate;
  except
    on Exception do
    begin
      LblUpdate.Font.Color := UIWarningColor;
      LblUpdate.Caption := CatalogUpdateMessage(cusNetworkError);
      Exit;
    end;
  end;
  BtnUpdateOfficial.Enabled := False;
  BtnHistory.Enabled := False;
  BtnUse.Enabled := False;
  LblUpdate.Caption := '';
  LblOffline.Caption := SCUpdatingOfficial;
  UpdateTimer.Enabled := True;
end;

procedure TFrmAssociationRecommendations.UpdateTimerTimer(Sender: TObject);
var Status: TCatalogUpdateStatus;
begin
  if not Assigned(FCatalogTask) or not FCatalogTask.Finished then Exit;
  UpdateTimer.Enabled := False;
  Status := FCatalogTask.Status;
  FCatalogTask := nil;
  LblOffline.Caption := SRecOffline;
  BtnHistory.Enabled := True;
  BtnUpdateOfficial.Enabled := Source in [rsCombined, rsBundled];
  if CatalogUpdateSuccess(Status) then
  begin
    ReloadData;
    LblUpdate.Font.Color := UISuccessColor;
  end
  else
  begin
    UpdateSelection(FSelected);
    LblUpdate.Font.Color := UIWarningColor;
  end;
  LblUpdate.Caption := CatalogUpdateMessage(Status);
end;

procedure TFrmAssociationRecommendations.ReloadData;
var NewData: TRecommendationData;
begin
  NewData := ReadData;
  FData.Free;
  FData := NewData;
  RefreshCandidates;
end;

procedure TFrmAssociationRecommendations.FilterChanged(Sender: TObject);
begin
  if FUpdating or not Assigned(FData) then Exit;
  FSelected := Default(TRecommendationCandidate);
  LblUpdate.Caption := '';
  BtnUpdateOfficial.Enabled := not Assigned(FCatalogTask) and (Source in [rsCombined, rsBundled]);
  RefreshCandidates;
end;

procedure TFrmAssociationRecommendations.RefreshCandidates;
var Complete: Boolean; I: Integer;
begin
  FUpdating := True;
  try
    Complete := ModeList.ItemIndex = 1;
    FCandidates := FData.Candidates(Source, Complete, FModels);
    FPreview := Length(FCandidates) = 0;
    if FPreview then FCandidates := FData.Candidates(Source, Complete, nil);
    FProfiles := RecommendModels(FCandidates, FSubscription);
    Profiles.Clear;
    for I := 0 to High(FProfiles) do
      Profiles.Items.Add(FProfiles[I].Candidate.Model);
    if Length(FCandidates) = 0 then
    begin
      FCompare := False;
      if FData.HasResults(Source, Complete) then LblEmpty.Caption := SRecIneligible
      else
      begin
        LblEmpty.Caption := SRecEmpty + LineEnding + LineEnding;
        if Source <> rsImported then LblEmpty.Caption := LblEmpty.Caption + SRecEvaluate;
        if SourceList.Enabled then LblEmpty.Caption := LblEmpty.Caption + LineEnding + SRecImport;
      end;
    end
    else LblEmpty.Caption := SRecWeak;
  finally
    FUpdating := False;
  end;
  UpdateView;
end;

procedure TFrmAssociationRecommendations.UpdateView;
var I: Integer;
begin
  FUpdating := True;
  try
    BtnCompare.Enabled := Length(FCandidates) > 0;
    Profiles.Visible := not FCompare and (Length(FProfiles) > 0);
    Comparison.Visible := FCompare;
    LblEmpty.Visible := not Profiles.Visible and not FCompare;
    if FCompare then
    begin
      BtnCompare.Caption := SRecBack;
      LblRules.Caption := SRecGrid;
      if not FSubscription then LblRules.Caption := LblRules.Caption + ' ' + SRecPricing;
      FillGrid;
      SortGrid;
    end
    else
    begin
      BtnCompare.Caption := SRecCompare;
      LblRules.Caption := Format(SRecProfiles, [MinRecommendationPoints, MaxRecommendationGap]);
      if Profiles.Visible then
      begin
        Profiles.ItemIndex := 0;
        for I := 0 to High(FProfiles) do
          if (FProfiles[I].Candidate.Model = FSelected.Model) and
            (FProfiles[I].Candidate.Effort = FSelected.Effort) then Profiles.ItemIndex := I;
      end;
    end;
  finally
    FUpdating := False;
  end;
  if FCompare then UpdateSelection(GridItem(Comparison.Row))
  else if Profiles.Visible then ProfileClick(nil)
  else UpdateSelection(Default(TRecommendationCandidate));
end;

procedure TFrmAssociationRecommendations.UpdateSelection(const Candidate: TRecommendationCandidate);
begin
  FSelected := Candidate;
  BtnUse.Enabled := not Assigned(FCatalogTask) and not FPreview and CanUse(Candidate.Model, Candidate.Effort);
  if Candidate.Model <> '' then
    LblDetail.Caption := Format('%s   ·   %s   ·   %s', [Candidate.Model, EffortText(Candidate.Effort),
      Format(SRecDate, [Candidate.Runs, DateToStr(UniversalTimeToLocal(Candidate.EvaluatedUTC))])])
  else LblDetail.Caption := '';
  LblDetail.Hint := LblDetail.Caption;
  LblStatus.Font.Color := UIWarningColor;
  if FData.ReadError(Source) then LblStatus.Caption := SRecReadError
  else if FPreview and (Length(FCandidates) > 0) then LblStatus.Caption := SRecPreview
  else if (Candidate.Model <> '') and not BtnUse.Enabled and not Assigned(FCatalogTask) then
    LblStatus.Caption := SRecBlocked
  else if Source = rsImported then LblStatus.Caption := SRecImported
  else
  begin
    LblStatus.Font.Color := UIMutedTextColor;
    if BtnUse.Enabled then LblStatus.Caption := SRecSave else LblStatus.Caption := '';
  end;
end;

procedure TFrmAssociationRecommendations.ProfileClick(Sender: TObject);
begin
  if not FUpdating and (Profiles.ItemIndex >= 0) then
    UpdateSelection(FProfiles[Profiles.ItemIndex].Candidate);
end;

procedure TFrmAssociationRecommendations.CompareClick(Sender: TObject);
begin
  if not BtnCompare.Enabled then Exit;
  FCompare := not FCompare;
  UpdateView;
end;

procedure TFrmAssociationRecommendations.DrawProfile(Control: TWinControl; Index: Integer;
  ARect: TRect; State: TOwnerDrawState);
const
  Ink: array[TRecommendationProfile] of TColor = (UIAccentColor, UISuccessColor, $00804476, $00065B92);
  Tint: array[TRecommendationProfile] of TColor = ($00FFE9DA, $00E5F6DF, $00F8E8F5, $00D8F3FE);
var
  C: TCanvas;
  Profile: TRecommendationProfile;
  Candidate: TRecommendationCandidate;
  X, Y, Pad, W, H: Integer;
  Badge, Detail: string;
  Style: TTextStyle;
  R: TRect;
begin
  if (Index < 0) or (Index > High(FProfiles)) then Exit;
  C := Profiles.Canvas;
  Candidate := FProfiles[Index].Candidate;
  Pad := UIScale(Self, 8);
  if odSelected in State then C.Brush.Color := $00FFF6EE else C.Brush.Color := UIContentColor;
  C.FillRect(ARect);
  if odSelected in State then
  begin
    C.Brush.Color := UIAccentColor;
    C.FillRect(Rect(ARect.Left, ARect.Top, ARect.Left + Pad div 2, ARect.Bottom));
  end;
  C.Pen.Color := UIBorderColor;
  C.Line(ARect.Left, ARect.Bottom-1, ARect.Right, ARect.Bottom-1);
  C.Font.Assign(Profiles.Font);
  C.Font.Style := [fsBold];
  C.Font.Size := 9;
  X := ARect.Right - 2 * Pad;
  Y := ARect.Top + Pad;
  H := UIScale(Self, 23);
  for Profile := High(TRecommendationProfile) downto Low(TRecommendationProfile) do
    if Profile in FProfiles[Index].Profiles then
    begin
      Badge := ProfileText(Profile);
      W := C.TextWidth(Badge) + 2 * Pad;
      C.Brush.Color := Tint[Profile];
      C.Pen.Color := Tint[Profile];
      C.RoundRect(X-W, Y, X, Y+H, Pad, Pad);
      C.Font.Color := Ink[Profile];
      C.TextOut(X-W+Pad, Y+(H-C.TextHeight(Badge)) div 2, Badge);
      Dec(X, W+Pad);
    end;
  C.Brush.Style := bsClear;
  Style := C.TextStyle;
  Style.EndEllipsis := True;
  Style.SingleLine := True;
  Style.Layout := tlCenter;
  Style.ShowPrefix := False;
  R := Rect(ARect.Left+2*Pad, Y, X, Y+H);
  C.Font.Size := 11;
  C.Font.Color := UITextColor;
  C.TextRect(R, R.Left, R.Top, Candidate.Model, Style);
  C.Font.Assign(Profiles.Font);
  C.Font.Color := UIMutedTextColor;
  Detail := Format('%s · %s     |     %s/100', [SREffort, EffortText(Candidate.Effort),
    FormatFloat('0.#', Candidate.Points)]);
  if Candidate.Seconds > 0 then
    Detail := Detail + '     |     ' + Format(SRecSeconds, [SecondsText(Candidate)]);
  if Candidate.CostKnown and not FSubscription then
    Detail := Detail + '     |     ' + Format(SRecUSD, [CostText(Candidate)]);
  Detail := Detail + '     |     ' + OriginText(Candidate.Origin);
  R := Rect(R.Left, R.Bottom + Pad div 2, ARect.Right-Pad, ARect.Bottom-Pad);
  C.TextRect(R, R.Left, R.Top, Detail, Style);
  C.Brush.Style := bsSolid;
end;

procedure TFrmAssociationRecommendations.GridResize(Sender: TObject);
var I, Space: Integer;
const Widths: array[EffortCol..CostCol] of Integer = (113, 98, 106, 112, 142);
begin
  if not Assigned(Comparison) or (Comparison.ColCount < SourceCol+1) then Exit;
  Space := Comparison.ClientWidth - UIScale(Self, 6);
  for I := EffortCol to Comparison.ColCount-1 do
  begin
    Comparison.ColWidths[I] := UIScale(Self, Widths[I]);
    Dec(Space, Comparison.ColWidths[I]);
  end;
  Comparison.ColWidths[ModelCol] := Max(UIScale(Self, 155), Space);
end;

procedure TFrmAssociationRecommendations.FillGrid;
var I: Integer; C: TRecommendationCandidate;
begin
  Comparison.BeginUpdate;
  try
    Comparison.RowCount := Length(FCandidates)+1;
    for I := 0 to High(FCandidates) do
    begin
      C := FCandidates[I];
      Comparison.Objects[ModelCol,I+1] := TObject(PtrInt(I+1));
      Comparison.Cells[ModelCol,I+1] := C.Model;
      Comparison.Cells[EffortCol,I+1] := EffortText(C.Effort);
      Comparison.Cells[PointsCol,I+1] := FormatFloat('0.0', C.Points);
      Comparison.Cells[TimeCol,I+1] := SecondsText(C);
      Comparison.Cells[SourceCol,I+1] := OriginText(C.Origin);
      if not FSubscription then Comparison.Cells[CostCol,I+1] := CostText(C);
    end;
    GridResize(nil);
  finally
    Comparison.EndUpdate;
  end;
end;

function TFrmAssociationRecommendations.GridItem(Row: Integer): TRecommendationCandidate;
var I: PtrInt;
begin
  Result := Default(TRecommendationCandidate);
  if (Row < 1) or (Row >= Comparison.RowCount) then Exit;
  I := PtrInt(Comparison.Objects[ModelCol, Row]) - 1;
  if (I >= 0) and (I <= High(FCandidates)) then Result := FCandidates[I];
end;

procedure TFrmAssociationRecommendations.CompareCells(Sender: TObject;
  ACol, ARow, BCol, BRow: Integer; var Order: Integer);
var A, B: TRecommendationCandidate;
begin
  A := GridItem(ARow);
  B := GridItem(BRow);
  case ACol of
    EffortCol: Order := EffortOrder(A.Effort) - EffortOrder(B.Effort);
    PointsCol: Order := CompareValue(A.Points, B.Points);
    TimeCol:
      begin
        if (A.Seconds > 0) <> (B.Seconds > 0) then
          begin Order := Ord(B.Seconds > 0) - Ord(A.Seconds > 0); Exit; end;
        Order := CompareValue(A.Seconds, B.Seconds);
      end;
    CostCol:
      begin
        if A.CostKnown <> B.CostKnown then
          begin Order := Ord(B.CostKnown) - Ord(A.CostKnown); Exit; end;
        Order := CompareValue(A.CostUSD, B.CostUSD);
      end;
    SourceCol: Order := CompareStr(OriginText(A.Origin), OriginText(B.Origin));
    else Order := CompareStr(A.Model, B.Model);
  end;
  if FDescending then Order := -Order;
  if Order = 0 then Order := CompareValue(B.Points, A.Points);
  if Order = 0 then Order := CompareStr(A.Model, B.Model);
  if Order = 0 then Order := CompareStr(A.Effort, B.Effort);
end;

procedure TFrmAssociationRecommendations.SortGrid;
var I: Integer; C: TRecommendationCandidate; Arrow: string;
begin
  Comparison.BeginUpdate;
  try
    Comparison.Cells[ModelCol,0] := SRModel;
    Comparison.Cells[EffortCol,0] := SREffort;
    Comparison.Cells[PointsCol,0] := SRPoints;
    Comparison.Cells[TimeCol,0] := SRTime;
    Comparison.Cells[SourceCol,0] := SRecSource;
    if not FSubscription then Comparison.Cells[CostCol,0] := SRCost;
    if FDescending then Arrow := ' ↓' else Arrow := ' ↑';
    Comparison.Cells[FSort,0] := Comparison.Cells[FSort,0] + Arrow;
    Comparison.SortColRow(True, FSort);
    Comparison.Row := 1;
    for I := 1 to Comparison.RowCount-1 do
    begin
      C := GridItem(I);
      if (C.Model = FSelected.Model) and (C.Effort = FSelected.Effort) then
      begin
        Comparison.Row := I;
        Break;
      end;
    end;
  finally
    Comparison.EndUpdate;
  end;
end;

procedure TFrmAssociationRecommendations.SortClick(Sender: TObject; IsColumn: Boolean; Index: Integer);
begin
  if not IsColumn or not FCompare or (Index < 0) or (Index >= Comparison.ColCount) then Exit;
  if FSort = Index then FDescending := not FDescending
  else FDescending := Index = PointsCol;
  FSort := Index;
  FUpdating := True;
  try
    SortGrid;
  finally
    FUpdating := False;
  end;
  UpdateSelection(GridItem(Comparison.Row));
end;

procedure TFrmAssociationRecommendations.SelectCell(Sender: TObject; ACol, ARow: Integer;
  var CanSelect: Boolean);
begin
  if FCompare and not FUpdating and (ARow > 0) then UpdateSelection(GridItem(ARow));
end;

procedure TFrmAssociationRecommendations.HistoryClick(Sender: TObject);
var Dialog: TFrmAssociationRanking; Origin: TRecommendationOrigin;
begin
  if Assigned(FCatalogTask) then Exit;
  Origin := FSelected.Origin;
  if FSelected.Model = '' then
    case Source of
      rsBundled: Origin := roBundled;
      rsImported: Origin := roImported;
      else Origin := roPersonal;
    end;
  Dialog := TFrmAssociationRanking.Create(Self);
  try
    Dialog.PopupMode := pmExplicit;
    Dialog.PopupParent := Self;
    Dialog.Configure(FConnection, FModels, True);
    Dialog.FocusSavedResult(Origin, ModeList.ItemIndex = 1, FSelected.Model, FSelected.Effort);
    if (Dialog.ShowModal = mrOK) and CanUse(Dialog.ChosenModel, Dialog.ChosenEffort) then
    begin
      FChosenModel := Dialog.ChosenModel;
      FChosenEffort := Dialog.ChosenEffort;
      FChosenComplete := Dialog.ChosenComplete;
      ModalResult := mrOK;
      Exit;
    end;
    // A catalog may have been imported even if the user made no model choice.
    if SourceList.Enabled and (Dialog.SavedOrigin = roImported) then
    begin
      SourceList.ItemIndex := Ord(rsImported);
      ModeList.ItemIndex := Dialog.ViewMode.ItemIndex;
    end;
    LblUpdate.Caption := '';
    BtnUpdateOfficial.Enabled := Source in [rsCombined, rsBundled];
    ReloadData;
  finally
    Dialog.Free;
  end;
end;

procedure TFrmAssociationRecommendations.UseClick(Sender: TObject);
begin
  UpdateSelection(FSelected);
  if not BtnUse.Enabled then Exit;
  FChosenModel := FSelected.Model;
  FChosenEffort := FSelected.Effort;
  FChosenComplete := ModeList.ItemIndex = 1;
  ModalResult := mrOK;
end;

function ChooseRecommendedAssociationModel(AOwner: TComponent; const Connection: TAIResolvedConnection;
  Models: TStrings; out ChosenModel, ChosenEffort: string; out ChosenComplete: Boolean): Boolean;
var Dialog: TFrmAssociationRecommendations;
begin
  ChosenModel := '';
  ChosenEffort := '';
  ChosenComplete := False;
  Dialog := TFrmAssociationRecommendations.Create(AOwner);
  try
    if AOwner is TCustomForm then
    begin
      Dialog.PopupMode := pmExplicit;
      Dialog.PopupParent := TCustomForm(AOwner);
    end;
    Dialog.Configure(Connection, Models);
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
