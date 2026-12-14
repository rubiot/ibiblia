unit formaiprocessing;

{$mode objfpc}{$H+}

interface

uses
  ui_style, Classes, SysUtils, StrUtils, Forms, Controls, Graphics, Dialogs, StdCtrls,
  ComCtrls, ExtCtrls, BibleTreeView, Verse, CommentsView,
  ai_processing_manager, ai_flows, ai_processing_batch, ai_batch_work_item,
  ai_options_worker, ai_global_settings;

type
  TAIProcessingStatus = (apsIdle, apsRunning, apsPaused, apsCancelling, apsCompleted, apsCancelled);

  TFindChangedBatchVerses = procedure(OriginalData: TAIProcessingBatch;
    OriginalTokenizer: Integer; Changed: TStrings) of object;

  TAIProcessingApplyBatchFunc = function(Batch, OriginalData: TAIProcessingBatch;
    SelectedIndexes: TAIBatchIndexList): Integer of object;

  TAIProcessingPreviewOptions = record
    AssociationMode: TAssociationBatchMode;
    TokenizerVersion: Integer;
    SourceFont: TFont;
    DestinationFont: TFont;
    BoldStrongs: Boolean;
    StrongsCountMode: TStrongsCountMode;
  end;

  { TFrmAIProcessing }

  TFrmAIProcessing = class(TForm)
    BtnCancel: TButton;
    BtnManageUsage, BtnPausePlan, BtnResumePlan, BtnContinueAPI: TButton;
    BtnApply: TButton;
    BtnClose: TButton;
    BtnDeselectAll: TButton;
    BtnSelectAll: TButton;
    GroupBoxVerses: TGroupBox;
    LabelProgress: TLabel;
    LabelETA: TLabel;
    LabelSrcText: TLabel;
    LabelDstText: TLabel;
    LabelAssociations: TLabel;
    LabelComments: TLabel;
    LabelStatus: TLabel;
    LabelTokens: TLabel;
    MemoComments: TMemo;
    PanelTop: TPanel;
    PanelBottom: TPanel;
    ProgressBar1: TProgressBar;
    ScrollBoxSrcText: TScrollBox;
    ScrollBoxDstText: TScrollBox;
    Splitter1: TSplitter;
    Splitter2: TSplitter;
    Splitter3: TSplitter;
    TabControlPreview: TTabControl;
    TimerUpdate: TTimer;
    procedure BtnApplyClick(Sender: TObject);
    procedure BtnCancelClick(Sender: TObject);
    procedure BtnCloseClick(Sender: TObject);
    procedure BtnDeselectAllClick(Sender: TObject);
    procedure BtnSelectAllClick(Sender: TObject);
    procedure FormCreate(Sender: TObject);
    procedure FormCloseQuery(Sender: TObject; var CanClose: Boolean);
    procedure FormDestroy(Sender: TObject);
    procedure FormShow(Sender: TObject);
    procedure TabControlPreviewChange(Sender: TObject);
    procedure TimerUpdateTimer(Sender: TObject);
    procedure PlanAction(Sender: TObject);
  private
    FBibleTreeView: TBibleTreeView;
    FBatch: TAIProcessingBatch;
    FManager: TAIProcessingManager;
    FFlow: IAIVerseFlow;
    FApplyAcceptedBatch: TAIProcessingApplyBatchFunc;
    FFindChanges: TFindChangedBatchVerses;
    FLoginTask: IAIOptionsTask;
    FReauthorized, FUsingAPI, FPauseRequested: Boolean;
    FRememberApply: Boolean;
    FConfirmedVerses: Integer;
    FReceived: array of Boolean;
    FPreviewOptions: TAIProcessingPreviewOptions;
    FIndex: integer;
    FSrcVerse: TVerse;
    FDstVerse: TVerse;
    FActualCommentsMemo: TCommentsView;
    FStatus: TAIProcessingStatus;
    FOriginalData: TAIProcessingBatch; // Store original project data for comparison
    FLastTotalTokens: Int64;
    FPanelTexts: TPanel;
    FPanelReview: TPanel;
    FPanelReviewButtons: TPanel;
    FLabelReviewSummary: TLabel;
    FMemoVerseReview: TMemo;
    FBtnAcceptVerse: TButton;
    FBtnRejectVerse: TButton;
    FBtnRetryErrors: TButton;
    FPanelCommentsReview: TPanel;
    FPanelCommentsHeader: TPanel;
    FPanelCommentsDetails: TPanel;
    FBtnToggleComments: TButton;
    FLabelCommentsReviewSummary: TLabel;
    FRadioCommentsDecision: TRadioGroup;
    FGroupCurrentComments: TGroupBox;
    FGroupAppliedComments: TGroupBox;
    FCurrentCommentsView: TCommentsView;
    FAppliedCommentsView: TCommentsView;
    FCommentsExpanded: Boolean;
    
    procedure OnVerseChange(index: integer);
      procedure EnsureVersesCreated;
    procedure CreateReviewControls;
    procedure SizePreviewTexts(Sender: TObject);
    procedure CreateCommentsReviewControls;
    procedure ApplyLocalizedCaptions;
    procedure LoadControlsFromBatch;
    procedure LoadControlsFromOriginal;
    procedure UpdateProgress;
    procedure UpdateTokenUsageLabel;
    procedure UpdateReviewPanel;
    procedure UpdateReviewButtons;
    procedure UpdateApplySummary;
    procedure UpdateTreeNodeStates;
    procedure PumpProcessing;
    procedure UpdatePauseControls;
    procedure PollLogin;
    function CheckChanges: Integer;
    procedure ResumePending(WithAPI: Boolean);
    procedure EndPausedReview;
    procedure OnJobStateChanged(Sender: TObject; JobIndex: Integer; NewState: TAIJobState; ErrorMsg: string);
    procedure OnJobCompletedEvent(Sender: TObject; JobIndex: Integer; Result: TAIFlowResult);
    procedure OnTreeSelectionChanged(Sender: TObject);
    procedure BtnAcceptVerseClick(Sender: TObject);
    procedure BtnRejectVerseClick(Sender: TObject);
    procedure BtnRetryErrorsClick(Sender: TObject);
    procedure BtnToggleCommentsClick(Sender: TObject);
    procedure RadioCommentsDecisionClick(Sender: TObject);
    procedure SyncBatchAcceptanceFromTree;
    procedure SetControlHint(AControl: TControl; const AHint: string);
    procedure UpdateCommentsReviewPanel;
    procedure UpdateReviewPanelLayout;
    procedure ApplyCurrentCommentsDecision;
    function CountAssociations(const PairsXml: string): Integer;
    function CurrentVerseHasCommentProposal: Boolean;
    function CommentsDecisionToItemIndex(Decision: TAICommentsDecision): Integer;
    function ItemIndexToCommentsDecision(ItemIndex: Integer): TAICommentsDecision;
    function CommentsDecisionDisplayName(Decision: TAICommentsDecision): string;
    function FlowDisplayName(const Flow: IAIVerseFlow): string;
    function BuildSelectedIndexes: TAIBatchIndexList;
    function CountFailedVerses: Integer;
    function ConfirmApply(const Summary: string; AcceptedCount, FailedCount: Integer): Boolean;
    procedure RememberApplyChoice;
    function CanRetryVerse(Index: Integer): Boolean;
    function BuildApplySummary(out SelectedVerseCount, AcceptedVerseCount,
      AcceptedChangeCount, FailedCount: Integer): string;
  protected
    function OpenGlobalSettings: TAIGlobalSettings; virtual;
    function CanRememberApply: Boolean;
  public
    constructor Create(AOwner: TComponent); override;
    function StartProcessing(Manager: TAIProcessingManager; Flow: IAIVerseFlow; 
                             WorkItems: TAIBatchWorkItemList;
                             const PreviewOptions: TAIProcessingPreviewOptions;
                             ApplyAcceptedBatch: TAIProcessingApplyBatchFunc;
                             FindChanges: TFindChangedBatchVerses = nil): boolean;
    function Apply: string;
    procedure RequestCancellation(Manager: TAIProcessingManager = nil);
    procedure DetachManager(Manager: TAIProcessingManager);
    property Batch: TAIProcessingBatch read FBatch;
  public
    procedure AfterConstruction; override;
  end;

var
  FrmAIProcessing: TFrmAIProcessing;

resourcestring
  SAIProcessingTitle = 'AI Processing';
  SAIProcessingInProgress = 'Processing: %d of %d verses (%d%%)';
  SAIProcessingCompleted = 'Processing completed: %d successful, %d failed';
  SAIProcessingCancelling = 'Cancelling...';
  SAIProcessingCancelled = 'Processing cancelled';
  SEstimatedTimeRemaining = 'Estimated time remaining: %s';
  STokensConsumed = 'Tokens consumed: prompt %s, completion %s, total %s';
  STokensConsumedLastIncrement = 'Tokens consumed: prompt %s, completion %s, total %s (last +%s)';
  STokensConsumedUnavailable = 'Tokens consumed: unavailable';
  STokensConsumedNone = 'Tokens consumed: 0';
  SApplySuccessful = 'Changes applied successfully';
  SApplySuccessfulFmt = 'Changes applied successfully (%d verses)';
  SApplyPartialFmt = 'Changes applied to %d of %d verses. Review the project before continuing.';
  SApplyPreferenceFailed = 'Changes were applied, but the confirmation preference could not be saved.';
  SCancelConfirmation = 'Are you sure you want to cancel the AI processing?';
  SConfirmation = 'Confirmation';
  SDiscardConfirmation = 'Are you sure you want to discard the AI results?';
  SAIProcessingErrorSeeLogs = 'Error during AI processing (see logs)';
  SAIReviewGroupCaption = 'Verses to apply';
  SAIReviewAIResultsTab = 'AI results';
  SAIReviewCurrentProjectTab = 'Current project';
  SAIReviewSelectAll = 'Accept all';
  SAIReviewDeselectAll = 'Reject all';
  SAIReviewApplyAccepted = 'Apply accepted';
  SAIReviewDiscard = 'Discard';
  SAIReviewCancel = 'Cancel';
  SAIReviewErrorPrefix = 'Error: %s';
  SAIReviewSummaryFmt = 'Selected: %d verses; ready to apply: %d verses; failed: %d.';
  SAIReviewReadySummaryFmt = 'Ready to apply %d accepted verses.';
  SAIReviewApplyQuestion = 'Apply the accepted AI changes now?';
  SAIReviewNoAcceptedChanges = 'There are no accepted AI changes selected to apply.';
  SAIReviewFailedWarningFmt = '%d verses failed. They will not be applied unless you retry them successfully.';
  SAIReviewAcceptVerse = 'Accept verse';
  SAIReviewRejectVerse = 'Reject verse';
  SAIReviewRetryFailed = 'Retry failed';
  SAIReviewSelectAllHint = 'Mark all completed verses to apply their accepted AI proposals.';
  SAIReviewDeselectAllHint = 'Unmark all verses. Nothing will be applied until verses are accepted again.';
  SAIReviewAcceptVerseHint = 'Mark the current verse for application. Comments follow the selected comment option.';
  SAIReviewRejectVerseHint = 'Unmark the current verse so the project stays unchanged for this verse.';
  SAIReviewRetryFailedHint = 'Run the AI again only for verses that failed.';
  SAIReviewApplyAcceptedHint = 'Apply only the marked verses.';
  SAIReviewDiscardHint = 'Close this review without applying AI results.';
  SAIReviewCancelHint = 'Stop the AI processing that is currently running.';
  SAIReviewNoFailedVerses = 'There are no failed verses to retry.';
  SAIReviewRetryStartedFmt = 'Retrying %d failed verses.';
  SAIReviewVerseAccepted = 'This verse is accepted and will be applied.';
  SAIReviewVerseRejected = 'This verse is rejected and will not be applied.';
  SAIReviewVerseNoChanges = 'The AI did not propose changes for this verse.';
  SAIReviewVersePending = 'Waiting for AI result.';
  SAIReviewVerseProcessing = 'Processing this verse...';
  SAIReviewAssociationSummaryFmt = 'Associations proposed: %d (current project: %d).';
  SAIReviewSkippedAssociationsFmt = 'Skipped %d groups with invalid or reused word IDs.';
  SAIReviewAssociationProgressFmt = 'Association coverage in displayed preview: %.0f%%.';
  SAIReviewTranslationSummary = 'Review the proposed destination text above.';
  SAIReviewCommentsAvailable = 'AI comments are shown below.';
  SAIReviewNoComments = 'No AI comments for this verse.';
  SAIReviewCommentsChangedFmt = 'AI proposed comments. Current choice: %s.';
  SAIReviewCommentsSectionSummaryFmt = 'Comments: %s';
  SAIReviewShowComments = 'Review comments';
  SAIReviewHideComments = 'Hide comments';
  SAIReviewCurrentComments = 'Current comment';
  SAIReviewAppliedComments = 'After applying';
  SAIReviewCommentsDecisionCaption = 'Comment choice';
  SAIReviewKeepCurrentComments = 'Keep current comment';
  SAIReviewUseAIComments = 'Use AI comment';
  SAIReviewMergeComments = 'Keep both comments';
  SAIFlowAssociation = 'Association';
  SAIFlowTranslation = 'Translation';

implementation

{$R *.lfm}

uses ai_debug, FormAssociationBatch, LCLIntf, ai_chatgpt_http, ai_effective_settings,
  ai_chatgpt_session, ai_providers, form_ai_batch_api, form_confirm_associations,
  ai_credential_store;

{$I formaiprocessing_plan.inc}

{ TFrmAIProcessing }

constructor TFrmAIProcessing.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  
  // Initialize batch objects immediately
  FBatch := TAIProcessingBatch.Create;
  FOriginalData := TAIProcessingBatch.Create;
  
  FStatus := apsIdle;
  FIndex := 0;
  FApplyAcceptedBatch := nil;
  FillChar(FPreviewOptions, SizeOf(FPreviewOptions), 0);
  FLastTotalTokens := 0;
  
  // Note: child visual controls are created in FormCreate after .lfm is loaded
end;

procedure TFrmAIProcessing.FormCreate(Sender: TObject);
var
  SelectionPanel: TPanel;
begin
  ApplyFormStyle(Self);
  SelectionPanel := TPanel.Create(Self);
  SelectionPanel.Parent := GroupBoxVerses;
  SelectionPanel.Align := alTop;
  SelectionPanel.Height := 48;
  SelectionPanel.BevelOuter := bvNone;
  BtnSelectAll.Parent := SelectionPanel;
  BtnDeselectAll.Parent := SelectionPanel;
  // Create child controls now that .lfm components exist
  FBibleTreeView := TBibleTreeView.Create(Self);
  FBibleTreeView.Parent := GroupBoxVerses;
  FBibleTreeView.Align := alClient;
  FBibleTreeView.OnVerseChange := @OnVerseChange;
  FBibleTreeView.OnSelectionChanged := @OnTreeSelectionChanged;

  // Keep the adjustable text panes inside the space left by the review controls.
  FPanelTexts := TPanel.Create(Self);
  FPanelTexts.Parent := TabControlPreview;
  FPanelTexts.BevelOuter := bvNone;
  FPanelTexts.Align := alClient;
  FPanelTexts.DisableAlign;
  try
    ScrollBoxSrcText.Parent := FPanelTexts;
    Splitter1.Parent := FPanelTexts;
    ScrollBoxDstText.Parent := FPanelTexts;
    Splitter2.Parent := FPanelTexts;
    MemoComments.Visible := False;
    ScrollBoxSrcText.Constraints.MinHeight := 48;
    ScrollBoxDstText.Constraints.MinHeight := 48;
  finally
    FPanelTexts.EnableAlign;
  end;

  // Do not create TVerse here; create them in FormShow with the project

  FActualCommentsMemo := TCommentsView.Create(Self);
  FActualCommentsMemo.ReadOnly := True;
  FActualCommentsMemo.Parent := FPanelTexts;
  FActualCommentsMemo.Align := alClient;
  FPanelTexts.OnResize := @SizePreviewTexts;

  CreateReviewControls;
  ApplyLocalizedCaptions;
  LabelSrcText.Visible := False;
  LabelDstText.Visible := False;
  LabelAssociations.Visible := False;
  LabelComments.Visible := False;
  LabelStatus.Visible := False;
  BtnApply.Width := 176;
  BtnClose.Width := 128;
  BtnClose.Left := PanelBottom.ClientWidth - BtnClose.Width - 16;
  BtnApply.Left := BtnClose.Left - BtnApply.Width - 8;
  BtnApply.ModalResult := mrNone;
end;

procedure TFrmAIProcessing.SizePreviewTexts(Sender: TObject);
var Space, TextHeight: Integer;
begin
  if (csDestroying in ComponentState) or (FPanelTexts.ClientHeight <= 0) then Exit;
  Space := FPanelTexts.ClientHeight - Splitter1.Height - Splitter2.Height;
  TextHeight := Space * 42 div 100;
  FPanelTexts.DisableAlign;
  try
    ScrollBoxSrcText.Height := TextHeight;
    ScrollBoxDstText.Height := TextHeight;
  finally
    FPanelTexts.EnableAlign;
  end;
end;

procedure TFrmAIProcessing.BtnSelectAllClick(Sender: TObject);
var
  I: Integer;
begin
  FBibleTreeView.SelectAll;
  for I := 0 to FBatch.Count - 1 do
    FBatch.AcceptVerseProposal(FOriginalData, I);
  UpdateReviewPanel;
end;

procedure TFrmAIProcessing.BtnDeselectAllClick(Sender: TObject);
var
  I: Integer;
begin
  FBibleTreeView.SelectNone;
  for I := 0 to FBatch.Count - 1 do
    FBatch.RejectVerseProposal(I);
  UpdateReviewPanel;
end;

procedure TFrmAIProcessing.CreateReviewControls;
var
  VerseButtonsPanel: TPanel;
begin
  FPanelReview := TPanel.Create(Self);
  FPanelReview.Parent := TabControlPreview;
  FPanelReview.Align := alBottom;
  FPanelReview.Height := 176;
  FPanelReview.BevelOuter := bvNone;

  FPanelReviewButtons := TPanel.Create(Self);
  FPanelReviewButtons.Parent := FPanelReview;
  FPanelReviewButtons.Align := alTop;
  FPanelReviewButtons.Height := 96;
  FPanelReviewButtons.BevelOuter := bvNone;

  FLabelReviewSummary := TLabel.Create(Self);
  FLabelReviewSummary.Parent := FPanelReviewButtons;
  FLabelReviewSummary.Align := alTop;
  FLabelReviewSummary.Height := 48;
  FLabelReviewSummary.Layout := tlCenter;
  FLabelReviewSummary.AutoSize := False;
  FLabelReviewSummary.WordWrap := True;

  VerseButtonsPanel := TPanel.Create(Self);
  VerseButtonsPanel.Parent := FPanelReviewButtons;
  VerseButtonsPanel.Align := alClient;
  VerseButtonsPanel.BevelOuter := bvNone;

  FBtnRetryErrors := TButton.Create(Self);
  FBtnRetryErrors.Parent := VerseButtonsPanel;
  FBtnRetryErrors.Align := alRight;
  FBtnRetryErrors.Width := 200;
  FBtnRetryErrors.BorderSpacing.Left := 8;
  FBtnRetryErrors.BorderSpacing.Bottom := 8;
  FBtnRetryErrors.OnClick := @BtnRetryErrorsClick;

  FBtnRejectVerse := TButton.Create(Self);
  FBtnRejectVerse.Parent := VerseButtonsPanel;
  FBtnRejectVerse.Align := alRight;
  FBtnRejectVerse.Width := 176;
  FBtnRejectVerse.BorderSpacing.Left := 8;
  FBtnRejectVerse.BorderSpacing.Bottom := 8;
  FBtnRejectVerse.OnClick := @BtnRejectVerseClick;

  FBtnAcceptVerse := TButton.Create(Self);
  FBtnAcceptVerse.Parent := VerseButtonsPanel;
  FBtnAcceptVerse.Align := alRight;
  FBtnAcceptVerse.Width := 176;
  FBtnAcceptVerse.BorderSpacing.Bottom := 8;
  FBtnAcceptVerse.OnClick := @BtnAcceptVerseClick;

  CreateCommentsReviewControls;

  FMemoVerseReview := TMemo.Create(Self);
  FMemoVerseReview.Parent := FPanelReview;
  FMemoVerseReview.Align := alClient;
  FMemoVerseReview.ReadOnly := True;
  FMemoVerseReview.ScrollBars := ssAutoVertical;
  FMemoVerseReview.BorderStyle := bsSingle;
end;

procedure TFrmAIProcessing.CreateCommentsReviewControls;
var
  PreviewPanel: TPanel;
begin
  FCommentsExpanded := False;

  FPanelCommentsReview := TPanel.Create(Self);
  FPanelCommentsReview.Parent := FPanelReview;
  FPanelCommentsReview.Align := alBottom;
  FPanelCommentsReview.Height := 40;
  FPanelCommentsReview.BevelOuter := bvNone;
  FPanelCommentsReview.Visible := False;

  FPanelCommentsHeader := TPanel.Create(Self);
  FPanelCommentsHeader.Parent := FPanelCommentsReview;
  FPanelCommentsHeader.Align := alTop;
  FPanelCommentsHeader.Height := 40;
  FPanelCommentsHeader.BevelOuter := bvNone;

  FBtnToggleComments := TButton.Create(Self);
  FBtnToggleComments.Parent := FPanelCommentsHeader;
  FBtnToggleComments.Align := alLeft;
  FBtnToggleComments.Width := 176;
  FBtnToggleComments.BorderSpacing.Right := 8;
  FBtnToggleComments.BorderSpacing.Bottom := 8;
  FBtnToggleComments.OnClick := @BtnToggleCommentsClick;

  FLabelCommentsReviewSummary := TLabel.Create(Self);
  FLabelCommentsReviewSummary.Parent := FPanelCommentsHeader;
  FLabelCommentsReviewSummary.Align := alClient;
  FLabelCommentsReviewSummary.AutoSize := False;
  FLabelCommentsReviewSummary.Layout := tlCenter;
  FLabelCommentsReviewSummary.WordWrap := True;

  FPanelCommentsDetails := TPanel.Create(Self);
  FPanelCommentsDetails.Parent := FPanelCommentsReview;
  FPanelCommentsDetails.Align := alClient;
  FPanelCommentsDetails.BevelOuter := bvNone;
  FPanelCommentsDetails.Visible := False;

  FRadioCommentsDecision := TRadioGroup.Create(Self);
  FRadioCommentsDecision.Parent := FPanelCommentsDetails;
  FRadioCommentsDecision.Align := alTop;
  FRadioCommentsDecision.Height := 56;
  FRadioCommentsDecision.Columns := 3;
  FRadioCommentsDecision.OnClick := @RadioCommentsDecisionClick;

  PreviewPanel := TPanel.Create(Self);
  PreviewPanel.Parent := FPanelCommentsDetails;
  PreviewPanel.Align := alClient;
  PreviewPanel.BevelOuter := bvNone;

  FGroupCurrentComments := TGroupBox.Create(Self);
  FGroupCurrentComments.Parent := PreviewPanel;
  FGroupCurrentComments.Align := alLeft;
  FGroupCurrentComments.Width := 260;

  FCurrentCommentsView := TCommentsView.Create(Self);
  FCurrentCommentsView.Parent := FGroupCurrentComments;
  FCurrentCommentsView.Align := alClient;
  FCurrentCommentsView.ReadOnly := True;
  FCurrentCommentsView.FontName := 'default';
  FCurrentCommentsView.FontSize := 10;

  FGroupAppliedComments := TGroupBox.Create(Self);
  FGroupAppliedComments.Parent := PreviewPanel;
  FGroupAppliedComments.Align := alClient;

  FAppliedCommentsView := TCommentsView.Create(Self);
  FAppliedCommentsView.Parent := FGroupAppliedComments;
  FAppliedCommentsView.Align := alClient;
  FAppliedCommentsView.ReadOnly := True;
  FAppliedCommentsView.FontName := 'default';
  FAppliedCommentsView.FontSize := 10;
end;

procedure TFrmAIProcessing.ApplyLocalizedCaptions;
begin
  BtnManageUsage.Caption := SPlanManage;
  BtnPausePlan.Caption := SPlanPause;
  BtnResumePlan.Caption := SPlanResume;
  BtnContinueAPI.Caption := SPlanAPI;
  Caption := SAIProcessingTitle;
  GroupBoxVerses.Caption := SAIReviewGroupCaption;
  BtnSelectAll.Caption := SAIReviewSelectAll;
  BtnDeselectAll.Caption := SAIReviewDeselectAll;
  BtnCancel.Caption := SAIReviewCancel;
  BtnApply.Caption := SAIReviewApplyAccepted;
  BtnClose.Caption := SAIReviewDiscard;
  TabControlPreview.Tabs[0] := SAIReviewAIResultsTab;
  TabControlPreview.Tabs[1] := SAIReviewCurrentProjectTab;

  FBtnAcceptVerse.Caption := SAIReviewAcceptVerse;
  FBtnRejectVerse.Caption := SAIReviewRejectVerse;
  FBtnRetryErrors.Caption := SAIReviewRetryFailed;
  FBtnToggleComments.Caption := SAIReviewShowComments;
  FGroupCurrentComments.Caption := SAIReviewCurrentComments;
  FGroupAppliedComments.Caption := SAIReviewAppliedComments;
  FRadioCommentsDecision.Caption := SAIReviewCommentsDecisionCaption;
  FRadioCommentsDecision.Items.Clear;
  FRadioCommentsDecision.Items.Add(SAIReviewKeepCurrentComments);
  FRadioCommentsDecision.Items.Add(SAIReviewUseAIComments);
  FRadioCommentsDecision.Items.Add(SAIReviewMergeComments);

  SetControlHint(BtnSelectAll, SAIReviewSelectAllHint);
  SetControlHint(BtnDeselectAll, SAIReviewDeselectAllHint);
  SetControlHint(FBtnAcceptVerse, SAIReviewAcceptVerseHint);
  SetControlHint(FBtnRejectVerse, SAIReviewRejectVerseHint);
  SetControlHint(FBtnRetryErrors, SAIReviewRetryFailedHint);
  SetControlHint(BtnApply, SAIReviewApplyAcceptedHint);
  SetControlHint(BtnClose, SAIReviewDiscardHint);
  SetControlHint(BtnCancel, SAIReviewCancelHint);
end;

procedure TFrmAIProcessing.SetControlHint(AControl: TControl; const AHint: string);
begin
  if not Assigned(AControl) then
    Exit;

  AControl.Hint := AHint;
  AControl.ShowHint := True;
end;

procedure TFrmAIProcessing.RequestCancellation(Manager: TAIProcessingManager);
begin
  if not Assigned(FManager) then Exit;
  if Assigned(Manager) and (Manager <> FManager) then Exit;
  FStatus := apsCancelling;
  FManager.CancelAll;
  UpdatePauseControls;
  BtnCancel.Enabled := False;
  BtnApply.Enabled := False;
  BtnClose.Enabled := False;
  TimerUpdate.Enabled := True;
  UpdateProgress;
  UpdateReviewPanel;
end;

procedure TFrmAIProcessing.BtnCancelClick(Sender: TObject);
begin
  if (FStatus = apsRunning) and
     (MessageDlg(SConfirmation, SCancelConfirmation, mtConfirmation,
       [mbYes, mbNo], 0) = mrYes) then
    RequestCancellation;
end;

procedure TFrmAIProcessing.FormCloseQuery(Sender: TObject; var CanClose: Boolean);
begin
  if FStatus = apsPaused then
  begin
    CanClose := False;
    if Assigned(FLoginTask) then
    begin
      if not FLoginTask.Cancel then Exit;
      FLoginTask := nil;
      TimerUpdate.Enabled := False;
      UpdatePauseControls;
      UpdateProgress;
      UpdateReviewButtons;
    end;
    if MessageDlg(SConfirmation,SPlanDiscard,mtWarning,[mbYes,mbNo],0) <> mrYes then
    begin
      ModalResult := mrNone;
      Exit;
    end;
    EndPausedReview;
    CanClose := FManager.IsStopped;
    Exit;
  end;
  CanClose := not Assigned(FManager) or FManager.IsStopped;
  if not CanClose then
  begin
    ModalResult := mrNone;
    if FStatus = apsRunning then
      BtnCancelClick(Sender);
    Exit;
  end;
  if (ModalResult <> mrOK) and (FStatus in [apsCompleted, apsCancelled]) then
    CanClose := MessageDlg(SConfirmation, SDiscardConfirmation,
      mtConfirmation, [mbYes, mbNo], 0) = mrYes;
end;

procedure TFrmAIProcessing.DetachManager(Manager: TAIProcessingManager);
begin
  if FManager <> Manager then Exit;
  if Assigned(FLoginTask) then FLoginTask.Cancel;
  FLoginTask := nil;
  FFindChanges := nil;
  FStatus := apsIdle;
  TimerUpdate.Enabled := False;
  if Assigned(FManager) then
  begin
    FManager.OnJobStateChange := nil;
    FManager.OnJobCompleted := nil;
  end;
  FManager := nil;
  FFlow := nil;
  FApplyAcceptedBatch := nil;
end;

function TFrmAIProcessing.OpenGlobalSettings: TAIGlobalSettings;
begin
  Result := TAIGlobalSettings.Create;
end;

function TFrmAIProcessing.CanRememberApply: Boolean;
var I: Integer;
begin
  Result := False;
  if (FStatus <> apsCompleted) or not Assigned(FFlow) or
     not SameText(FFlow.Name,'association') or
     not (FPreviewOptions.AssociationMode in [abmUnassociated,abmComplete]) or
     not Assigned(FManager) or (FBatch.Count = 0) or
     (FManager.CompletedJobs <> FBatch.Count) then Exit;
  for I := 0 to FBatch.Count - 1 do
  begin
    if not FReceived[I] or FBatch.IsOutdated(I) or (FBatch.Errors[I] <> '') or
       (FBatch.ProcessingState[I] <> 'success') then Exit;
    if (FPreviewOptions.AssociationMode = abmUnassociated) and
       (FOriginalData.Pairs[I] <> '') then Exit;
    // A reviewer can independently opt to replace an existing comment.
    if (FOriginalData.Comments[I] <> '') and FBatch.IsFieldAccepted(I,arfComments) and
       (FBatch.CommentsDecision[I] = acdUseAI) and
       FBatch.FieldChanged(FOriginalData,I,arfComments) then Exit;
  end;
  Result := True;
end;

function TFrmAIProcessing.ConfirmApply(const Summary: string;
  AcceptedCount, FailedCount: Integer): Boolean;
var Settings: TAIGlobalSettings;
begin
  if (FailedCount = 0) and CanRememberApply then
  begin
    try
      Settings := OpenGlobalSettings;
      try
        if Settings.SkipSafeAssociationConfirmation then Exit(True);
      finally
        Settings.Free;
      end;
    except
      on EAICredentialError do
        Exit(MessageDlg(SConfirmation,Summary,mtConfirmation,[mbYes,mbNo],0) = mrYes);
    end;
    Exit(ConfirmAcceptedAssociations(Self,AcceptedCount,FRememberApply));
  end;
  Result := MessageDlg(SConfirmation,Summary,mtConfirmation,[mbYes,mbNo],0) = mrYes;
end;

procedure TFrmAIProcessing.RememberApplyChoice;
var Settings: TAIGlobalSettings;
begin
  try
    Settings := OpenGlobalSettings;
    try
      Settings.SkipSafeAssociationConfirmation := True;
      Settings.Save;
    finally
      Settings.Free;
    end;
  except
    on EAICredentialError do
      MessageDlg(SConfirmation,SApplyPreferenceFailed,mtWarning,[mbOK],0);
  end;
end;

procedure TFrmAIProcessing.BtnApplyClick(Sender: TObject);
var
  selectedVerseCount, acceptedVerseCount, acceptedChangeCount, failedCount: Integer;
  msg: string;
begin
  FRememberApply := False;
  FConfirmedVerses := 0;
  ModalResult := mrNone;
  if not Assigned(FManager) or Assigned(FLoginTask) or
    ((FStatus <> apsPaused) and not FManager.IsStopped) then
  begin
    ModalResult := mrNone;
    Exit;
  end;
  if CheckChanges > 0 then Exit;
  msg := BuildApplySummary(selectedVerseCount, acceptedVerseCount,
    acceptedChangeCount, failedCount);
  if acceptedVerseCount = 0 then
  begin
    MessageDlg(SConfirmation, SAIReviewNoAcceptedChanges, mtInformation, [mbOK], 0);
    ModalResult := mrNone;
    Exit;
  end;

  msg := msg + LineEnding + LineEnding + Format(SAIReviewReadySummaryFmt,
    [acceptedVerseCount]);
  if failedCount > 0 then
    msg := msg + LineEnding + Format(SAIReviewFailedWarningFmt, [failedCount]);
  if FPreviewOptions.AssociationMode = abmRedo then
    msg := msg + LineEnding + LineEnding + SRedoAllWarning;
  if FStatus = apsPaused then
    msg := msg + LineEnding + LineEnding + Format(SPlanFinish,[FManager.PendingJobs]);
  msg := msg + LineEnding + LineEnding + SAIReviewApplyQuestion;

  if not ConfirmApply(msg,acceptedVerseCount,failedCount) then Exit;

  if CheckChanges > 0 then Exit;
  FConfirmedVerses := acceptedVerseCount;
  if FStatus = apsPaused then EndPausedReview;
  ModalResult := mrOK;
end;

procedure TFrmAIProcessing.BtnCloseClick(Sender: TObject);
begin
  ModalResult := mrCancel;
end;

procedure TFrmAIProcessing.FormDestroy(Sender: TObject);
begin
  FPanelTexts.OnResize := nil;
  if Assigned(FManager) then
    FManager.CancelAll;
  DetachManager(FManager);
  if Assigned(FSrcVerse) then FSrcVerse.PairedVerse := nil;
  if Assigned(FDstVerse) then FDstVerse.PairedVerse := nil;
  FSrcVerse.Free;
  FDstVerse.Free;
  if Assigned(FBibleTreeView) then FBibleTreeView.Free;
  if Assigned(FActualCommentsMemo) then FActualCommentsMemo.Free;
  if Assigned(FBatch) then FBatch.Free;
  if Assigned(FOriginalData) then FOriginalData.Free;
  if FrmAIProcessing = Self then FrmAIProcessing := nil;
end;

procedure TFrmAIProcessing.FormShow(Sender: TObject);
begin
  SizePreviewTexts(nil);
  EnsureVersesCreated;
  
  FActualCommentsMemo.FontName := 'default';
  FActualCommentsMemo.FontSize := 10;

  FBibleTreeView.FullExpand;
  if FStatus = apsRunning then
    TimerUpdate.Enabled := True;
end;

procedure TFrmAIProcessing.TabControlPreviewChange(Sender: TObject);
begin
  if FBatch.Count = 0 then Exit;
  
  case TabControlPreview.TabIndex of
    0: LoadControlsFromBatch;
    1: LoadControlsFromOriginal;
  end;
  
  UpdateReviewPanel;
end;

procedure TFrmAIProcessing.TimerUpdateTimer(Sender: TObject);
begin
  if Assigned(FLoginTask) then
  begin
    PollLogin;
    Exit;
  end;
  PumpProcessing;
end;

procedure TFrmAIProcessing.OnVerseChange(index: integer);
begin
  if not Assigned(TabControlPreview) then Exit;
  if index = FIndex then Exit;
  FIndex := index;
  FCommentsExpanded := False;
  TabControlPreviewChange(TabControlPreview);
end;

procedure TFrmAIProcessing.OnTreeSelectionChanged(Sender: TObject);
begin
  if not (FStatus in [apsRunning, apsCancelling]) then
    SyncBatchAcceptanceFromTree;
  UpdateReviewPanel;
end;

procedure TFrmAIProcessing.BtnAcceptVerseClick(Sender: TObject);
begin
  if (FIndex < 0) or (FIndex >= FBatch.Count) then
    Exit;

  FBatch.AcceptVerseProposal(FOriginalData, FIndex);
  FBibleTreeView.SetVerseChecked(FIndex, True);
  UpdateReviewPanel;
end;

procedure TFrmAIProcessing.BtnRejectVerseClick(Sender: TObject);
begin
  if (FIndex < 0) or (FIndex >= FBatch.Count) then
    Exit;

  FBatch.RejectVerseProposal(FIndex);
  FBibleTreeView.SetVerseChecked(FIndex, False);
  UpdateReviewPanel;
end;

procedure TFrmAIProcessing.BtnRetryErrorsClick(Sender: TObject);
var
  Retried, I: Integer;
  Eligible: TStringList;
begin
  if not Assigned(FManager) then
    Exit;

  if not FManager.IsStopped or (FStatus = apsPaused) then Exit;
  if CheckChanges > 0 then Exit;
  Eligible := TStringList.Create;
  try
    for I := 0 to FBatch.Count-1 do
      if CanRetryVerse(I) then Eligible.Add(IntToStr(I));
    if FUsingAPI and (Eligible.Count > 0) and
       (MessageDlg(SConfirmation,Format(SPlanAPIRetry,[Eligible.Count]),
         mtWarning,[mbYes,mbNo],0) <> mrYes) then Exit;
    if Eligible.Count = 0 then Retried := 0
    else Retried := FManager.RetryFailedJobs(Eligible);
  finally
    Eligible.Free;
  end;
  if Retried = 0 then
  begin
    MessageDlg(SConfirmation, SAIReviewNoFailedVerses, mtInformation, [mbOK], 0);
    Exit;
  end;

  FStatus := apsRunning;
  FPauseRequested := False;
  UpdatePauseControls;
  TimerUpdate.Enabled := True;
  BtnCancel.Enabled := True;
  BtnApply.Enabled := False;
  BtnClose.Enabled := False;
  MessageDlg(SConfirmation, Format(SAIReviewRetryStartedFmt, [Retried]), mtInformation, [mbOK], 0);
  UpdateProgress;
  UpdateReviewPanel;
end;

procedure TFrmAIProcessing.BtnToggleCommentsClick(Sender: TObject);
begin
  FCommentsExpanded := not FCommentsExpanded;
  UpdateCommentsReviewPanel;
end;

procedure TFrmAIProcessing.RadioCommentsDecisionClick(Sender: TObject);
begin
  ApplyCurrentCommentsDecision;
  UpdateReviewPanel;
end;

procedure TFrmAIProcessing.ApplyCurrentCommentsDecision;
begin
  if (FIndex < 0) or (FIndex >= FBatch.Count) then
    Exit;

  FBatch.SetCommentsDecision(FIndex,
    ItemIndexToCommentsDecision(FRadioCommentsDecision.ItemIndex));

  if FBibleTreeView.IsVerseChecked(FIndex) then
    FBatch.AcceptVerseProposal(FOriginalData, FIndex);
end;

procedure TFrmAIProcessing.SyncBatchAcceptanceFromTree;
var
  I: Integer;
begin
  if not Assigned(FBibleTreeView) then
    Exit;

  for I := 0 to FBatch.Count - 1 do
    if FBatch.IsOutdated(I) then Continue
    else if FBibleTreeView.IsVerseChecked(I) then
      FBatch.AcceptVerseProposal(FOriginalData, I)
    else
      FBatch.RejectVerseProposal(I);
end;

procedure TFrmAIProcessing.UpdateReviewPanelLayout;
begin
  if not Assigned(FPanelReview) then
    Exit;

  if Assigned(FPanelCommentsDetails) then
    FPanelCommentsDetails.Visible := FCommentsExpanded and
      Assigned(FPanelCommentsReview) and FPanelCommentsReview.Visible;

  if Assigned(FBtnToggleComments) then
  begin
    if FCommentsExpanded then
      FBtnToggleComments.Caption := SAIReviewHideComments
    else
      FBtnToggleComments.Caption := SAIReviewShowComments;
  end;

  if not Assigned(FPanelCommentsReview) or not FPanelCommentsReview.Visible then
    FPanelReview.Height := UIScale(Self, 176)
  else if FCommentsExpanded then
  begin
    FPanelReview.Height := UIScale(Self, 376);
    FPanelCommentsReview.Height := UIScale(Self, 200);
  end
  else
  begin
    FPanelCommentsReview.Height := UIScale(Self, 40);
    FPanelReview.Height := UIScale(Self, 216);
  end;
end;

function TFrmAIProcessing.CurrentVerseHasCommentProposal: Boolean;
begin
  Result := (FIndex >= 0) and (FIndex < FBatch.Count) and
    (FIndex < FOriginalData.Count) and
    (FBatch.Errors[FIndex] = '') and
    not SameText(FBatch.ProcessingState[FIndex], 'pending') and
    not SameText(FBatch.ProcessingState[FIndex], 'processing') and
    (Trim(FBatch.Comments[FIndex]) <> '') and
    (FBatch.Comments[FIndex] <> FOriginalData.Comments[FIndex]);
end;

function TFrmAIProcessing.CommentsDecisionToItemIndex(
  Decision: TAICommentsDecision): Integer;
begin
  case Decision of
    acdUseAI:
      Result := 1;
    acdMerge:
      Result := 2;
  else
    Result := 0;
  end;
end;

function TFrmAIProcessing.ItemIndexToCommentsDecision(
  ItemIndex: Integer): TAICommentsDecision;
begin
  case ItemIndex of
    1:
      Result := acdUseAI;
    2:
      Result := acdMerge;
  else
    Result := acdKeepCurrent;
  end;
end;

function TFrmAIProcessing.CommentsDecisionDisplayName(
  Decision: TAICommentsDecision): string;
begin
  case Decision of
    acdUseAI:
      Result := SAIReviewUseAIComments;
    acdMerge:
      Result := SAIReviewMergeComments;
  else
    Result := SAIReviewKeepCurrentComments;
  end;
end;

function TFrmAIProcessing.CountAssociations(const PairsXml: string): Integer;
var
  SearchStart: SizeInt;
  FoundAt: SizeInt;
  PairText: string;
begin
  Result := 0;
  PairText := LowerCase(PairsXml);
  SearchStart := 1;
  repeat
    FoundAt := PosEx('<par ', PairText, SearchStart);
    if FoundAt <= 0 then
      Break;
    Inc(Result);
    SearchStart := FoundAt + 5;
  until SearchStart > Length(PairText);
end;

function TFrmAIProcessing.FlowDisplayName(const Flow: IAIVerseFlow): string;
var
  FlowName: string;
begin
  if Flow = nil then
    Exit('');

  FlowName := LowerCase(Flow.Name);
  if FlowName = 'association' then
    case FPreviewOptions.AssociationMode of
      abmComplete: Result := SCompleteMissing;
      abmRedo: Result := SRedoAll;
      else Result := SAIFlowAssociation;
    end
  else if FlowName = 'translation' then
    Result := SAIFlowTranslation
  else
    Result := Flow.Name;
end;

function TFrmAIProcessing.BuildSelectedIndexes: TAIBatchIndexList;
var
  TreeIndexes: BibleTreeView.TIntegerList;
  I: Integer;
begin
  Result := TAIBatchIndexList.Create;
  TreeIndexes := nil;
  try
    TreeIndexes := FBibleTreeView.IndexesList;
    for I := 0 to TreeIndexes.Count - 1 do
      Result.Add(IntToStr(TreeIndexes[I]));
  finally
    if Assigned(TreeIndexes) then
      TreeIndexes.Free;
  end;
end;

function TFrmAIProcessing.CanRetryVerse(Index: Integer): Boolean;
begin
  Result := (FBatch.ProcessingState[Index] = 'error') and not FBatch.IsOutdated(Index);
  if Result and FUsingAPI then
    Result := not UsesChatGPTPlan(FManager.JobUsage(Index).Provider);
end;

function TFrmAIProcessing.CountFailedVerses: Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to FBatch.Count - 1 do
    if SameText(FBatch.ProcessingState[I], 'error') or (FBatch.Errors[I] <> '') then
      Inc(Result);
end;

function TFrmAIProcessing.BuildApplySummary(out SelectedVerseCount,
  AcceptedVerseCount, AcceptedChangeCount, FailedCount: Integer): string;
var
  SelectedIndexes: TAIBatchIndexList;
  I, Index: Integer;
begin
  SelectedVerseCount := 0;
  AcceptedVerseCount := 0;
  AcceptedChangeCount := 0;
  FailedCount := CountFailedVerses;

  SelectedIndexes := BuildSelectedIndexes;
  try
    SelectedVerseCount := SelectedIndexes.Count;
    for I := 0 to SelectedIndexes.Count - 1 do
    begin
      Index := StrToIntDef(SelectedIndexes[I], -1);
      if (Index < 0) or (Index >= FBatch.Count) then
        Continue;

      if FBatch.HasAcceptedChanges(FOriginalData, Index) then
      begin
        Inc(AcceptedVerseCount);
        Inc(AcceptedChangeCount, FBatch.AcceptedFieldChanges(FOriginalData, Index));
      end;
    end;
  finally
    SelectedIndexes.Free;
  end;

  Result := Format(SAIReviewSummaryFmt, [
    SelectedVerseCount,
    AcceptedVerseCount,
    FailedCount
  ]);
end;

procedure TFrmAIProcessing.EnsureVersesCreated;
begin
  // If verses already created, nothing to do
  if Assigned(FSrcVerse) and Assigned(FDstVerse) then Exit;

  if not Assigned(FSrcVerse) then
    FSrcVerse := TVerse.Create(ScrollBoxSrcText);
  if not Assigned(FDstVerse) then
    FDstVerse := TVerse.Create(ScrollBoxDstText);

  FSrcVerse.PairedVerse := FDstVerse;
  FSrcVerse.ReadOnly := true;
  FDstVerse.ReadOnly := true;

  if Assigned(FPreviewOptions.SourceFont) then
    FSrcVerse.Font := FPreviewOptions.SourceFont;
  if Assigned(FPreviewOptions.DestinationFont) then
    FDstVerse.Font := FPreviewOptions.DestinationFont;

  FSrcVerse.BoldWordsWithStrong := FPreviewOptions.BoldStrongs;
  FSrcVerse.StrongsCountMode := FPreviewOptions.StrongsCountMode;
  FDstVerse.StrongsCountMode := FPreviewOptions.StrongsCountMode;
  FSrcVerse.Active := true;
  FDstVerse.Active := true;
end;

procedure TFrmAIProcessing.LoadControlsFromBatch;
begin
  EnsureVersesCreated;
  if (FIndex < 0) or (FIndex >= FBatch.Count) then Exit;
  
  // Set text first, then pairs so SetPares can properly select syntagms
  FSrcVerse.Text := FBatch.SourceText[FIndex];
  FDstVerse.Text := FBatch.DestinationText[FIndex];
  
  // Set pairs AFTER text so syntagms exist and can be selected
  if FBatch.Pairs[FIndex] <> '' then
  begin
    FSrcVerse.Pairs := FBatch.Pairs[FIndex];
    AIDebugLogFmt('[LoadControlsFromBatch] Pairs loaded and rendered for index %d', [FIndex]);
  end
  else
  begin
    // Clear any previous selections if no pairs
    FSrcVerse.ClearSelection;
    FDstVerse.ClearSelection;
    AIDebugLogFmt('[LoadControlsFromBatch] No pairs for index %d, cleared selections', [FIndex]);
  end;
  
  FActualCommentsMemo.SetCommentsText(FBatch.EffectiveComments(FOriginalData, FIndex));
end;

procedure TFrmAIProcessing.LoadControlsFromOriginal;
begin
  EnsureVersesCreated;
  if (FIndex < 0) or (FIndex >= FOriginalData.Count) then Exit;
  
  FSrcVerse.Text := FOriginalData.SourceText[FIndex];
  FDstVerse.Text := FOriginalData.DestinationText[FIndex];
  FSrcVerse.Pairs := FOriginalData.Pairs[FIndex];
  FActualCommentsMemo.SetCommentsText(FOriginalData.Comments[FIndex]);
end;

procedure TFrmAIProcessing.UpdateProgress;
var
  total, completed, failed, processed: Integer;
  percent: Integer;
begin
  if not Assigned(FManager) then Exit;
  
  total := FManager.TotalJobs;
  completed := FManager.CompletedJobs;
  failed := FManager.FailedJobs;
  processed := completed + failed + FManager.CancelledJobs;
  
  if total > 0 then
    percent := (processed * 100) div total
  else
    percent := 0;
    
  ProgressBar1.Max := total;
  ProgressBar1.Position := processed;
  
  case FStatus of
    apsPaused:
      LabelProgress.Caption := Format(SPlanPaused,[completed,FManager.PendingJobs]);
    apsRunning:
      LabelProgress.Caption := Format(SAIProcessingInProgress, [processed, total, percent]);
    apsCompleted:
      LabelProgress.Caption := Format(SAIProcessingCompleted, [completed, failed]);
    apsCancelling:
      LabelProgress.Caption := SAIProcessingCancelling;
    apsCancelled:
      LabelProgress.Caption := SAIProcessingCancelled;
  end;
  
  if FStatus = apsPaused then
  begin
    if Assigned(FLoginTask) then LabelETA.Caption := SPlanBrowser
    else if FReauthorized then LabelETA.Caption := SPlanAuthorized
    else if FManager.PauseKind = cfManual then LabelETA.Caption := SPlanPausedHint
    else LabelETA.Caption := FManager.PauseMessage;
    SetControlHint(LabelETA,LabelETA.Caption);
    LabelETA.Visible := True;
  end
  else if (FStatus = apsRunning) and FPauseRequested then
  begin
    LabelETA.Caption := SPlanPausing;
    LabelETA.Visible := True;
  end
  else if FStatus = apsRunning then
  begin
    LabelETA.ShowHint := False;
    if (total > 0) and not FManager.IsIdle then
    begin
      LabelETA.Caption := Format(SEstimatedTimeRemaining, [FManager.GetETAFormatted]);
      LabelETA.Visible := True;
    end
    else
      LabelETA.Visible := False;
  end
  else
    LabelETA.Visible := False;

  UpdateTokenUsageLabel;
    
end;

procedure TFrmAIProcessing.UpdateTokenUsageLabel;
var
  promptTokens, completionTokens, totalTokens: Int64;
  processed: Integer;
  lastIncrement: Int64;
  USD: Double;
  Cost: string;

  function Reported(Tokens: Int64): string;
  begin
    if Tokens > 0 then Result := IntToStr(Tokens) else Result := SPlanUnknown;
  end;
begin
  if not Assigned(LabelTokens) then Exit;

  if not Assigned(FManager) then
  begin
    LabelTokens.Caption := STokensConsumedNone;
    Exit;
  end;

  if FUsingAPI then
  begin
    if FManager.APIEstimatedCost(USD) then Cost := 'US$ ' + FormatFloat('0.000000',USD)
    else Cost := SPlanUnknown;
    LabelTokens.Caption := Format(SPlanSplit,[Reported(FManager.PlanTokens),
      Reported(FManager.APITokens),Cost]);
    Exit;
  end;
  if FManager.PlanModel <> '' then
  begin
    LabelTokens.Caption := Format(SPlanReported,[Reported(FManager.PlanTokens)]);
    Exit;
  end;
  promptTokens := FManager.PromptTokens;
  completionTokens := FManager.CompletionTokens;
  totalTokens := FManager.TotalTokens;
  processed := FManager.CompletedJobs + FManager.FailedJobs;
  lastIncrement := totalTokens - FLastTotalTokens;

  if (promptTokens > 0) or (completionTokens > 0) or (totalTokens > 0) then
  begin
    if lastIncrement > 0 then
      LabelTokens.Caption := Format(STokensConsumedLastIncrement, [
        IntToStr(promptTokens),
        IntToStr(completionTokens),
        IntToStr(totalTokens),
        IntToStr(lastIncrement)
      ])
    else
      LabelTokens.Caption := Format(STokensConsumed, [
        IntToStr(promptTokens),
        IntToStr(completionTokens),
        IntToStr(totalTokens)
      ]);
  end
  else if processed > 0 then
    LabelTokens.Caption := STokensConsumedUnavailable
  else
    LabelTokens.Caption := STokensConsumedNone;

  FLastTotalTokens := totalTokens;
end;

procedure TFrmAIProcessing.UpdateReviewButtons;
var
  CanReview: Boolean;
  HasProposal: Boolean;
  I: Integer;
begin
  CanReview := (not (FStatus in [apsRunning, apsCancelling])) and (FIndex >= 0) and (FIndex < FBatch.Count);
  HasProposal := CanReview and FBatch.HasProposalChanges(FOriginalData, FIndex) and
    (FBatch.Errors[FIndex] = '');

  FBtnAcceptVerse.Enabled := HasProposal;
  FBtnRejectVerse.Enabled := HasProposal;
  FBtnRetryErrors.Enabled := False;
  if FStatus in [apsCompleted,apsCancelled] then
    for I := 0 to FBatch.Count-1 do
      if CanRetryVerse(I) then
      begin
        FBtnRetryErrors.Enabled := True;
        Break;
      end;
  BtnSelectAll.Enabled := not (FStatus in [apsRunning,apsCancelling]);
  BtnDeselectAll.Enabled := BtnSelectAll.Enabled;
  BtnApply.Enabled := Assigned(FManager) and not Assigned(FLoginTask) and
    ((FStatus = apsPaused) or FManager.IsStopped) and
    (FBatch.CountAcceptedVerses(FOriginalData, nil) > 0);
end;

procedure TFrmAIProcessing.UpdateApplySummary;
var
  selectedVerseCount, acceptedVerseCount, acceptedChangeCount, failedCount: Integer;
begin
  if not Assigned(FLabelReviewSummary) then
    Exit;

  FLabelReviewSummary.Caption := BuildApplySummary(selectedVerseCount,
    acceptedVerseCount, acceptedChangeCount, failedCount);
end;

procedure TFrmAIProcessing.UpdateCommentsReviewPanel;
var
  Decision: TAICommentsDecision;
  Effective: string;
begin
  if not Assigned(FPanelCommentsReview) then
    Exit;

  FPanelCommentsReview.Visible := CurrentVerseHasCommentProposal;
  if not FPanelCommentsReview.Visible then
  begin
    FCommentsExpanded := False;
    if Assigned(FCurrentCommentsView) then
      FCurrentCommentsView.SetCommentsText('');
    if Assigned(FAppliedCommentsView) then
      FAppliedCommentsView.SetCommentsText('');
    UpdateReviewPanelLayout;
    Exit;
  end;

  Effective := FBatch.EffectiveComments(FOriginalData, FIndex);
  Decision := FBatch.CommentsDecision[FIndex];

  FLabelCommentsReviewSummary.Caption := Format(SAIReviewCommentsSectionSummaryFmt,
    [CommentsDecisionDisplayName(Decision)]);

  FRadioCommentsDecision.OnClick := nil;
  try
    FRadioCommentsDecision.ItemIndex := CommentsDecisionToItemIndex(Decision);
    FRadioCommentsDecision.Enabled := not (FStatus in [apsRunning, apsCancelling]) and
      not FBatch.IsOutdated(FIndex);
  finally
    FRadioCommentsDecision.OnClick := @RadioCommentsDecisionClick;
  end;

  FCurrentCommentsView.SetCommentsText(FOriginalData.Comments[FIndex]);
  FAppliedCommentsView.SetCommentsText(Effective);
  UpdateReviewPanelLayout;
end;

procedure TFrmAIProcessing.UpdateReviewPanel;
var
  Lines: TStringList;
  AcceptedChanges: Integer;
  ProposedAssociations: Integer;
  CurrentAssociations: Integer;
  FlowName: string;
  Usage: TAIJobUsage;
begin
  if not Assigned(FMemoVerseReview) then
    Exit;

  Lines := TStringList.Create;
  try
    if (FIndex < 0) or (FIndex >= FBatch.Count) then
    begin
      FMemoVerseReview.Clear;
      UpdateApplySummary;
      UpdateReviewButtons;
      UpdateCommentsReviewPanel;
      Exit;
    end;

    if FBatch.Errors[FIndex] <> '' then
      Lines.Add(Format(SAIReviewErrorPrefix, [FBatch.Errors[FIndex]]))
    else if SameText(FBatch.ProcessingState[FIndex], 'pending') then
      Lines.Add(SAIReviewVersePending)
    else if SameText(FBatch.ProcessingState[FIndex], 'processing') then
      Lines.Add(SAIReviewVerseProcessing)
    else
    begin
      AcceptedChanges := FBatch.AcceptedFieldChanges(FOriginalData, FIndex);
      if not FBatch.HasProposalChanges(FOriginalData, FIndex) then
        Lines.Add(SAIReviewVerseNoChanges)
      else if (AcceptedChanges > 0) and FBibleTreeView.IsVerseChecked(FIndex) then
        Lines.Add(SAIReviewVerseAccepted)
      else
        Lines.Add(SAIReviewVerseRejected);

      FlowName := '';
      if Assigned(FFlow) then
        FlowName := LowerCase(FFlow.Name);

      if FlowName = 'association' then
      begin
        ProposedAssociations := CountAssociations(FBatch.Pairs[FIndex]);
        CurrentAssociations := CountAssociations(FOriginalData.Pairs[FIndex]);
        if FPreviewOptions.AssociationMode = abmComplete then
          Lines.Add(Format(SNewAssociationsFmt,
            [ProposedAssociations - CurrentAssociations, CurrentAssociations]))
        else
          Lines.Add(Format(SAIReviewAssociationSummaryFmt,
            [ProposedAssociations, CurrentAssociations]));
        if FBatch.SkippedAssociationCount[FIndex] > 0 then
          Lines.Add(Format(SAIReviewSkippedAssociationsFmt,
            [FBatch.SkippedAssociationCount[FIndex]]));
        Lines.Add(Format(SAIReviewAssociationProgressFmt,
          [FSrcVerse.AssociationProgress * 100]));
      end
      else if FlowName = 'translation' then
      begin
        Lines.Add(SAIReviewTranslationSummary);
        if (Trim(FBatch.Pairs[FIndex]) <> '') or
           (FBatch.Pairs[FIndex] <> FOriginalData.Pairs[FIndex]) then
        begin
          ProposedAssociations := CountAssociations(FBatch.Pairs[FIndex]);
          CurrentAssociations := CountAssociations(FOriginalData.Pairs[FIndex]);
          Lines.Add(Format(SAIReviewAssociationSummaryFmt,
            [ProposedAssociations, CurrentAssociations]));
          Lines.Add(Format(SAIReviewAssociationProgressFmt,
            [FSrcVerse.AssociationProgress * 100]));
        end;
      end;

      if CurrentVerseHasCommentProposal then
      begin
        FBatch.EffectiveComments(FOriginalData, FIndex);
        Lines.Add(Format(SAIReviewCommentsChangedFmt,
          [CommentsDecisionDisplayName(FBatch.CommentsDecision[FIndex])]));
      end
      else if Trim(FBatch.Comments[FIndex]) <> '' then
        Lines.Add(SAIReviewCommentsAvailable)
      else
        Lines.Add(SAIReviewNoComments);
    end;

    if Assigned(FManager) and (FManager.PlanModel <> '') then
    begin
      Usage := FManager.JobUsage(FIndex);
      if Usage.Provider <> '' then
      begin
        if UsesChatGPTPlan(Usage.Provider) then Lines.Add(Format(SPlanOrigin,[Usage.Model]))
        else Lines.Add(Format(SPlanAPIOrigin,[Usage.Provider,Usage.Model]));
      end;
    end;
    FMemoVerseReview.Lines.Assign(Lines);
  finally
    Lines.Free;
  end;

  UpdateApplySummary;
  UpdateReviewButtons;
  UpdateCommentsReviewPanel;
end;

procedure TFrmAIProcessing.UpdateTreeNodeStates;
var
  i: Integer;
begin
  // Update tree node icons based on processing state
  for i := 0 to FBatch.Count - 1 do
  begin
    // The tree nodes will be updated based on state
    // This requires extending TBibleTreeView with AI state icons
    // For now, we just ensure the ProcessingState entry exists
    // (no UI update performed here yet)
  end;
end;

procedure TFrmAIProcessing.PumpProcessing;
begin
  if not Assigned(FManager) then Exit;
  // Let manager process completed jobs
  try
    FManager.PumpApply;
  except
    on E: Exception do
    begin
      AIDebugLogFmt('[PumpProcessing] Exception from FManager.PumpApply: %s - %s', [E.ClassName, E.Message]);
      RequestCancellation;
      LabelProgress.Caption := SAIProcessingErrorSeeLogs;
      Exit;
    end;
  end;

  UpdateProgress;

  if (FStatus = apsRunning) and FManager.IsPaused then
  begin
    FStatus := apsPaused;
    TimerUpdate.Enabled := False;
    BtnClose.Enabled := True;
    FBibleTreeView.ClearAllAIStates;
    UpdatePauseControls;
    UpdateProgress;
    UpdateReviewPanel;
  end
  else if FManager.IsStopped then
  begin
    if FStatus = apsCancelling then
      FStatus := apsCancelled
    else if FStatus = apsRunning then
      FStatus := apsCompleted;

    TimerUpdate.Enabled := False;
    BtnCancel.Enabled := False;
    BtnApply.Enabled := FBatch.CountAcceptedVerses(FOriginalData, nil) > 0;
    BtnClose.Enabled := True;
    
    // Convert AI state icons back to checkboxes for user review
    // Success (green) becomes checked, Error (red) becomes unchecked
    FBibleTreeView.ClearAllAIStates;
    UpdatePauseControls;
    UpdateProgress;
    UpdateReviewPanel;
  end;

end;

procedure TFrmAIProcessing.OnJobStateChanged(Sender: TObject; JobIndex: Integer; 
  NewState: TAIJobState; ErrorMsg: string);
var
  iconIndex: Integer;
  stateName: string;
begin
  if (JobIndex < 0) or (JobIndex >= FBatch.Count) then Exit;
  
  // Map job state to icon index
  case NewState of
    ajsPending: 
      begin
        iconIndex := ImgIndexAIPending;
        stateName := 'pending';
      end;
    ajsFetching: 
      begin
        iconIndex := ImgIndexAIProcessing;
        stateName := 'processing';
      end;
    ajsCompleted: 
      begin
        iconIndex := ImgIndexAISuccess;
        stateName := 'success';
      end;
    ajsFailed: 
      begin
        iconIndex := ImgIndexAIError;
        stateName := 'error';
      end;
    ajsCancelled:
      begin
        iconIndex := ImgIndexUnchecked;
        stateName := 'cancelled';
      end;
  else
    Exit;
  end;
  
  AIDebugLogFmt('[OnJobStateChanged] JobIndex=%d, NewState=%d (%s), IconIndex=%d', 
    [JobIndex, Ord(NewState), stateName, iconIndex]);
  
  // Update tree node icon
  FBibleTreeView.AIStatesEnabled := True;
  FBibleTreeView.SetVerseAIState(JobIndex, iconIndex);
  
  // Update batch state
  FBatch.SetState(JobIndex, stateName);
  
  // Store error message if failed
  if NewState = ajsFailed then
    FBatch.SetError(JobIndex, ErrorMsg);
  if NewState in [ajsPending, ajsFetching, ajsCancelled] then
  begin
    FBatch.SetError(JobIndex, '');
    FBatch.RejectVerseProposal(JobIndex);
  end;

  if JobIndex = FIndex then
    UpdateReviewPanel
  else
    UpdateApplySummary;
end;

procedure TFrmAIProcessing.OnJobCompletedEvent(Sender: TObject; JobIndex: Integer;
  Result: TAIFlowResult);
begin
  if (JobIndex < 0) or (JobIndex >= FBatch.Count) then Exit;
  if not Assigned(Result) or (Sender <> FManager) or FReceived[JobIndex] or
     FBatch.IsOutdated(JobIndex) then Exit;
  FReceived[JobIndex] := True;

  FBatch.ApplyAcceptedResult(JobIndex, Result);
  FBatch.AcceptVerseProposal(FOriginalData, JobIndex);
  FBatch.SetError(JobIndex, '');

  UpdateTokenUsageLabel;

  // If this is the currently displayed verse, refresh the view
  if JobIndex = FIndex then
    TabControlPreviewChange(TabControlPreview)
  else
    UpdateApplySummary;
end;

function TFrmAIProcessing.StartProcessing(Manager: TAIProcessingManager;
  Flow: IAIVerseFlow; WorkItems: TAIBatchWorkItemList;
  const PreviewOptions: TAIProcessingPreviewOptions;
  ApplyAcceptedBatch: TAIProcessingApplyBatchFunc; FindChanges: TFindChangedBatchVerses): boolean;
var
  i: Integer;
  workItem: TAIBatchWorkItem;
  verseData: TVerseData;
  ref: string;
  refList: TStringList;
begin
  Result := False;
  
  if Assigned(FManager) and not FManager.IsStopped then Exit;
  DetachManager(FManager);
  FManager := Manager;
  FFlow := Flow;
  FPreviewOptions := PreviewOptions;
  FApplyAcceptedBatch := ApplyAcceptedBatch;
  FFindChanges := FindChanges;
  FRememberApply := False;
  FConfirmedVerses := 0;
  FReceived := nil;
  SetLength(FReceived,WorkItems.Count);
  FPauseRequested := False;
  FUsingAPI := False;
  FReauthorized := False;
  FStatus := apsRunning;
  UpdatePauseControls;
  FLastTotalTokens := 0;
  EnsureVersesCreated;
  FSrcVerse.TokenizerVersion := PreviewOptions.TokenizerVersion;
  FDstVerse.TokenizerVersion := PreviewOptions.TokenizerVersion;
  
  // Initialize batch with verse data
  FBatch.Clear;
  FOriginalData.Clear;
  
  // Load original data and initialize batch
  // Note: verse data is already collected by caller, no dataset navigation needed
  for i := 0 to WorkItems.Count - 1 do
  begin
    workItem := WorkItems[i];
    verseData := workItem.VerseData;
    ref := verseData.ReferenceID;
    
    // Store original data
    FOriginalData.Add(
      ref,
      verseData.OriginalText,
      verseData.TranslatedText,
      verseData.Associations,
      verseData.Comments,
      verseData.Status
    );
    
    // Initialize batch with same data (will be updated as processing completes)
    FBatch.Add(
      ref,
      verseData.OriginalText,
      verseData.TranslatedText,
      verseData.Associations,
      verseData.Comments,
      verseData.Status
    );
  end;
  
  // Setup tree view
  refList := FBatch.BuildReferenceList;
  try
    FBibleTreeView.VerseList := refList;
  finally
    refList.Free;
  end;
  FIndex := 0;
  TabControlPreview.TabIndex := 0;
  TabControlPreviewChange(TabControlPreview);
  
  // Setup callbacks BEFORE starting batch processing
  FManager.OnJobStateChange := @OnJobStateChanged;
  FManager.OnJobCompleted := @OnJobCompletedEvent;
  
  // Setup UI
  Caption := SAIProcessingTitle + ' - ' + FlowDisplayName(Flow);
  BtnApply.Enabled := False;
  BtnClose.Enabled := False;
  BtnCancel.Enabled := True;
  ProgressBar1.Max := FBatch.Count;
  ProgressBar1.Position := 0;
  UpdateTokenUsageLabel;
  UpdateReviewPanel;
  
  // Start the timer for updates
  TimerUpdate.Enabled := True;
  
  // Note: Manager.StartBatch will be called by the caller after StartProcessing
  
  Result := True;
end;

function TFrmAIProcessing.Apply: string;
var
  selectedIndexes: TAIBatchIndexList;
  appliedCount: Integer;
begin
  Result := '';
  if not Assigned(FApplyAcceptedBatch) or (FConfirmedVerses = 0) then Exit;
  // Any last-minute conflict is excluded by BuildPatchEntry. The remaining
  // checked proposals were already confirmed before the modal window closed.
  CheckChanges;
  
  // Disable verse change callbacks during Apply to prevent UI refresh while DB is locked
  FBibleTreeView.OnVerseChange := nil;
  
  AIDebugLogFmt('[Apply] Starting batch apply. FBatch.Count=%d', [FBatch.Count]);
  
  // Try to get selected verses from tree view
  selectedIndexes := BuildSelectedIndexes;
  AIDebugLogFmt('[Apply] Applying %d selected verses from tree', [selectedIndexes.Count]);
  
  try
    appliedCount := FApplyAcceptedBatch(FBatch, FOriginalData, selectedIndexes);
    AIDebugLogFmt('[Apply] ApplyAcceptedBatch completed successfully: %d verses', [appliedCount]);
  finally
    if Assigned(selectedIndexes) then
      selectedIndexes.Free;
      
    // Re-enable verse change callbacks after Apply completes
    // Add a small delay to ensure DB lock is released
    Sleep(100);
    FBibleTreeView.OnVerseChange := @OnVerseChange;
  end;
  
  AIDebugLogFmt('[Apply] Batch apply complete. Applied %d verses', [appliedCount]);
  if appliedCount <> FConfirmedVerses then
    MessageDlg(SConfirmation,Format(SApplyPartialFmt,[appliedCount,FConfirmedVerses]),
      mtWarning,[mbOK],0)
  else
  begin
    Result := Format(SApplySuccessfulFmt,[appliedCount]);
    if FRememberApply then RememberApplyChoice;
  end;
  FConfirmedVerses := 0;
  FRememberApply := False;
end;

procedure TFrmAIProcessing.AfterConstruction;
begin
  inherited AfterConstruction;
  ApplyDialogStyle(Self);
  StyleControl(PanelBottom, uirFooter);
  StyleControl(LabelETA, uirHint);
  StyleControl(LabelTokens, uirHint);
  StyleControl(FLabelReviewSummary, uirSectionTitle);
end;


initialization

end.
