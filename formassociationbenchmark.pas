unit FormAssociationBenchmark;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Forms, Controls, Graphics, StdCtrls, ExtCtrls, ComCtrls, Grids,
  ai_effective_settings, ai_association_benchmark, llmclient, ai_chatgpt_http;

type
  TBenchmarkMark = (bmPending, bmExact, bmReview, bmError);
  TBenchmarkMetric = (mtJSON, mtFormat, mtPrecision, mtCoverage, mtRepeated);

  TBenchmarkEntry = ai_association_benchmark.TBenchmarkEntry;

  TBenchmarkRequest = class(TThread)
  private
    FClient: TBaseLLMClient;
    FMessages: TLLMMessageArray;
    FIsPlan: Boolean;
    procedure RecordPlanFailure(E: Exception);
  protected
    procedure Execute; override;
  public
    Response: TLLMResponse;
    Error: string;
    FailureKind: TChatGPTFailureKind;
    ModelUnavailable: Boolean;
    Milliseconds: QWord;
    constructor Create(Client: TBaseLLMClient; const Messages: TLLMMessageArray;
      IsPlan: Boolean = False);
  end;

  TFrmAssociationBenchmark = class(TForm)
    LblModel, LblVersion, LblDescription, LblCalls: TLabel;
    ChkNew, ChkComplete: TCheckBox;
    AttemptList: TComboBox;
    PanelStats: TPanel;
    LblJSON, LblFormat, LblPrecision, LblCoverage, LblRepeats: TLabel;
    LblJSONValue, LblFormatValue, LblPrecisionValue, LblCoverageValue,
      LblRepeatsValue: TLabel;
    GridCases: TStringGrid;
    Pages: TPageControl;
    TabCompare, TabRaw, TabPrompt: TTabSheet;
    MemoCompare, MemoRaw, MemoPrompt: TMemo;
    Progress: TProgressBar;
    Legend: TPaintBox;
    LblStatus, LblTiming, LblUsage, LblNote: TLabel;
    BtnStart, BtnClose: TButton;
    Poll: TTimer;
    procedure ModeChanged(Sender: TObject);
    procedure AttemptChanged(Sender: TObject);
    procedure StartClick(Sender: TObject);
    procedure PollTimer(Sender: TObject);
    procedure FormCloseQuery(Sender: TObject; var CanClose: Boolean);
    procedure ResizeStats(Sender: TObject);
    procedure ResizeCases(Sender: TObject);
    procedure PaintMetrics(Sender: TObject);
    procedure PaintLegend(Sender: TObject);
    procedure DrawCase(Sender: TObject; ACol, ARow: Integer; ARect: TRect;
      AState: TGridDrawState);
    procedure SelectCase(Sender: TObject; ACol, ARow: Integer; var CanSelect: Boolean);
  private
    FConnection: TAIResolvedConnection;
    FEntries: TBenchmarkEntries;
    FReviews: array of record
      Entries: TBenchmarkEntries;
      Summary: string;
    end;
    FClient: TBaseLLMClient;
    FRequest: TBenchmarkRequest;
    FConfigured, FRunning, FStopping, FReadOnly: Boolean;
    FCurrent, FCorrect: Integer;
    FMetricMarks: array[TBenchmarkMetric] of TBenchmarkMark;
    FMetricValues: array[TBenchmarkMetric] of TLabel;
    FSuccessIcon, FErrorIcon: TPortableNetworkGraphic;
    procedure DrawMark(Surface: TCanvas; Mark: TBenchmarkMark; X, CenterY: Integer);
    procedure SetRunning(Value: Boolean);
    procedure RequestStop;
    procedure StartNext;
    procedure StopWithError(const MessageText: string);
    procedure UpdateSummary;
    procedure ShowCase(Index: Integer);
    procedure ShowReview(const Entries: TBenchmarkEntries; const Summary: string);
  protected
    function CreateClient: TBaseLLMClient; virtual;
  public
    procedure Configure(const Connection: TAIResolvedConnection; ForReview: Boolean = False);
    procedure Review(const Connection: TAIResolvedConnection; const Entries: TBenchmarkEntries;
      const Mode, Summary: string);
    procedure AddAttempt(const Entries: TBenchmarkEntries; const Summary: string);
    destructor Destroy; override;
    property Running: Boolean read FRunning;
  end;

// UI thread only. Transfer the active request together with its client on close.
procedure ReleaseBenchmarkRequest(var Request: TBenchmarkRequest; var Client: TBaseLLMClient);
function BenchmarkCaseMark(const Entry: TBenchmarkEntry): TBenchmarkMark;
procedure DrawBenchmarkMark(Host: TControl; Surface: TCanvas; Mark: TBenchmarkMark;
  X, CenterY: Integer; SuccessIcon, ErrorIcon: TPortableNetworkGraphic);
function BenchmarkMetricMark(Hits, Total: Integer): TBenchmarkMark;
procedure ShowAssociationBenchmark(AOwner: TComponent; const Connection: TAIResolvedConnection);

implementation

uses
  ui_style, ui_icons, ai_association_flow, ai_association_indices, ai_providers,
  ai_chatgpt_login, ai_chatgpt_vault, ai_credential_store;

{$R *.lfm}

resourcestring
  SBenchmarkTitle = 'Evaluate associations';
  SStandardVersion = 'Standard test · v1';
  SStandardDescription = 'English and Greek to Portuguese. Uses numeric positions and the default prompt. No project texts or settings are sent.';
  SFromScratch = 'Associate from scratch';
  SCompleteGaps = 'Complete missing associations';
  SCallLimit = 'Up to %d API calls. Charges may apply.';
  SChooseMode = 'Select at least one mode.';
  SBeginEvaluation = 'Start evaluation';
  SStopEvaluation = 'Stop evaluation';
  SCloseEvaluation = 'Close';
  SBenchmarkReady = 'Select a case to inspect the answer key before starting.';
  SBenchmarkRunning = 'Request %d of %d  ·  %s';
  SBenchmarkStopping = 'Stopping after the current request.';
  SBenchmarkStopped = 'Stopped after %d of %d cases.';
  SBenchmarkDone = 'Completed  ·  %d of %d cases fully correct.';
  SBenchmarkFailed = 'Request failed. Check the connection, provider and model.';
  SBenchmarkAuth = 'The provider denied access. Check the API key and model.';
  SBenchmarkQuota = 'Provider limit reached. Check your quota or try again later.';
  SBenchmarkInternal = 'Could not prepare or evaluate this case.';
  SPlanCompare = 'Use Compare association models to start a ChatGPT plan evaluation.';
  SPlanLimit = 'ChatGPT usage limit reached. Check your plan or credits.';
  SPlanTransient = 'ChatGPT is temporarily unavailable. Try again later.';
  SPlanSignIn = 'ChatGPT could not verify this session. Sign in again.';
  SPlanUnsupported = 'This ChatGPT account cannot use the requested model or feature.';
  SPlanInterrupted = 'The ChatGPT response was interrupted. This request may have used your plan or credits.';
  SCaseName = 'Test case';
  SCaseResult = 'Result';
  SCaseWorking = 'Sending…';
  SCaseFailed = 'Failed';
  SCaseInvalid = 'Invalid';
  SCaseReview = 'Review';
  SCaseError = 'Error';
  SCaseCorrect = 'Exact';
  SCompareTab = 'Comparison';
  SRawTab = 'Model response';
  SPromptTab = 'Sent prompt';
  SValidJSON = 'Valid JSON';
  SValidFormat = 'Format and IDs';
  SExactPrecision = 'Precision';
  SExactCoverage = 'Coverage';
  SWordRepeats = 'Repeated words';
  SValidJSONHint = 'Responses containing only valid JSON, without Markdown or extra text.';
  SFormatHint = 'Responses with the requested structure and no rejected positions.';
  SPrecisionHint = 'Exact new associations divided by all new associations the application could apply.';
  SCoverageHint = 'Exact new associations divided by all new associations in the answer key.';
  SRepeatsHint = 'Exact matches for the selected occurrences of repeated words.';
  SNewKey = 'Expected new associations';
  SInitial = 'Existing associations';
  SExactMatches = 'Exact matches';
  SGroupedMatches = 'Alternative groups (not counted as exact)';
  SWrongMatches = 'Other associations';
  SMissingMatches = 'Missing exact matches';
  SExpectedEmpty = 'Do not add any association.';
  SNoneAdded = 'No new associations.';
  SNotPreserved = 'Existing associations were changed.';
  SCaseStats = 'New %d  ·  Exact %d  ·  Rejected %d  ·  %.2f s';
  SNotJSON = 'The response was not pure JSON.';
  SNotConformant = 'Invalid structure or unavailable positions.';
  SNoReply = 'No response yet.';
  SEmptyReply = 'Empty response.';
  SBenchmarkInfo = 'Responses %d  ·  Mean %.2f s  ·  Rejected pairs %d';
  SBenchmarkUsage = 'Tokens  ·  %d in  /  %d out';
  SBenchmarkMissingUsage = 'Token usage unavailable';
  SBenchmarkPartialUsage = 'Partial count · %d in / %d out';
  SBenchmarkFootnote = 'Exact matches use the same groups of words as the answer key. This sample does not measure quality in your project.';
  SBasicPrefix = 'Basic';
  SRetryPrefix = 'Retry';
  SRankPrefix = 'Scored';
  SReviewIntro = 'Basic cases determine eligibility. Only scored cases count toward the final score. Select a case to inspect its answer key, response and prompt.';

function BenchmarkCaseMark(const Entry: TBenchmarkEntry): TBenchmarkMark;
begin
  if Entry.Error <> '' then Exit(bmError);
  if not Entry.Scored then Exit(bmPending);
  with Entry.Score do
  begin
    if Correct then Exit(bmExact);
    if not Conformant or not Preserved or ((Exact = 0) and (Grouped = 0)) then
      Exit(bmError);
  end;
  Result := bmReview;
end;

function BenchmarkMetricMark(Hits, Total: Integer): TBenchmarkMark;
begin
  if Total = 0 then Exit(bmPending);
  if Hits = Total then Exit(bmExact);
  if Hits = 0 then Exit(bmError);
  Result := bmReview;
end;

type
  // Detached requests never touch controls. Keep the client alive until the
  // worker returns, including during shutdown before session finalization.
  TBenchmarkCleanup = class(TTimer)
  private
    FPending: array of TBenchmarkRequest;
    procedure Collect(Sender: TObject);
  public
    procedure Add(Request: TBenchmarkRequest);
    destructor Destroy; override;
  end;

var
  Cleanup: TBenchmarkCleanup;

procedure TBenchmarkCleanup.Add(Request: TBenchmarkRequest);
begin
  Insert(Request, FPending, Length(FPending));
  Enabled := True;
end;

procedure TBenchmarkCleanup.Collect(Sender: TObject);
var
  I: Integer;
  Request: TBenchmarkRequest;
  Client: TBaseLLMClient;
begin
  Enabled := False;
  for I := High(FPending) downto 0 do
  begin
    Request := FPending[I];
    if Assigned(Sender) and not Request.Finished then Continue;
    Delete(FPending, I, 1);
    Client := Request.FClient;
    Request.WaitFor;
    Request.Free;
    Client.Free;
  end;
  Enabled := Length(FPending) > 0;
end;

destructor TBenchmarkCleanup.Destroy;
begin
  Collect(nil);
  inherited Destroy;
end;

procedure ReleaseBenchmarkRequest(var Request: TBenchmarkRequest; var Client: TBaseLLMClient);
begin
  if Assigned(Request) and not Request.Finished then
  begin
    Request.Terminate;
    if not Assigned(Cleanup) then
    begin
      Cleanup := TBenchmarkCleanup.Create(nil);
      Cleanup.Interval := 100;
      Cleanup.OnTimer := @Cleanup.Collect;
    end;
    Cleanup.Add(Request);
    Request := nil;
    Client := nil;
    Exit;
  end;
  FreeAndNil(Request);
  FreeAndNil(Client);
end;

constructor TBenchmarkRequest.Create(Client: TBaseLLMClient;
  const Messages: TLLMMessageArray; IsPlan: Boolean);
begin
  inherited Create(True);
  FreeOnTerminate := False;
  FClient := Client;
  FMessages := Messages;
  FIsPlan := IsPlan or UsesChatGPTPlan(Client.Provider);
  FailureKind := cfInterrupted;
end;

procedure TBenchmarkRequest.RecordPlanFailure(E: Exception);
begin
  if E is EChatGPTRequestError then
  begin
    FailureKind := EChatGPTRequestError(E).Kind;
    ModelUnavailable := EChatGPTRequestError(E).Code = 'model_not_found';
  end
  else if (E is EChatGPTReauthRequired) or (E is EAICredentialError) then
    FailureKind := cfSignIn
  else if (E is EChatGPTLogin) or (E is EChatGPTVault) then
    FailureKind := cfTransient
  else
    FailureKind := cfInterrupted;
  case FailureKind of
    cfLimit: Error := SPlanLimit;
    cfTransient: Error := SPlanTransient;
    cfSignIn: Error := SPlanSignIn;
    cfUnsupported: Error := SPlanUnsupported;
    else Error := SPlanInterrupted;
  end;
end;

procedure TBenchmarkRequest.Execute;
var
  Started: QWord;
begin
  Started := GetTickCount64;
  try
    // Only a completed reply reaches scoring, including malformed JSON.
    Response := FClient.Generate(FMessages, lofJSON);
  except
    // HTTP errors can contain a key, a URL or part of the provider response.
    on E: Exception do
    begin
      Response := Default(TLLMResponse);
      Response.Usage := FClient.LastUsage;
      if FIsPlan then
        RecordPlanFailure(E)
      else if (Pos('401', E.Message) > 0) or (Pos('403', E.Message) > 0) or
         (Pos('invalid_api_key', E.Message) > 0) then
        Error := SBenchmarkAuth
      else if Pos('429', E.Message) > 0 then
        Error := SBenchmarkQuota
      else
        Error := SBenchmarkFailed;
    end;
  end;
  Milliseconds := GetTickCount64 - Started;
end;

function TFrmAssociationBenchmark.CreateClient: TBaseLLMClient;
begin
  Result := CreateBackend(FConnection.Definition, FConnection.Model,
    FConnection.ApiKey, FConnection.UseResponses, FConnection.UseNativeJSON);
end;

procedure TFrmAssociationBenchmark.Configure(const Connection: TAIResolvedConnection; ForReview: Boolean);

  procedure SetMetric(Metric: TBenchmarkMetric; LabelControl, Value: TLabel;
    const Title, HintText: string);
  begin
    FMetricValues[Metric] := Value;
    LabelControl.Caption := Title;
    LabelControl.Hint := HintText;
    Value.Hint := HintText;
    StyleControl(LabelControl, uirHint);
    StyleControl(Value, uirSectionTitle);
    Value.Font.Size := 12;
    Value.Font.Color := UITextColor;
    Value.Transparent := True;
  end;

begin
  FConnection := Connection;
  // Plan usage requires the ranking dialog's selection and confirmation.
  FReadOnly := ForReview or UsesChatGPTPlan(Connection.Provider) or UsesChatGPTPlan(Connection.Definition.Id);
  ApplyDialogStyle(Self);
  Caption := SBenchmarkTitle;
  StyleControl(LblModel, uirSectionTitle);
  LblModel.Font.Size := 12;
  StyleControl(LblVersion, uirHint);
  StyleControl(LblNote, uirHint);
  StyleControl(LblStatus, uirSectionTitle);
  if Connection.Definition.DisplayName <> '' then
    LblModel.Caption := Connection.Definition.DisplayName + '  /  ' + Connection.Model
  else
    LblModel.Caption := Connection.Provider + '  /  ' + Connection.Model;
  LblVersion.Caption := SStandardVersion;
  LblDescription.Caption := SStandardDescription;
  LblNote.Caption := SBenchmarkFootnote;
  ChkNew.Caption := SFromScratch;
  ChkComplete.Caption := SCompleteGaps;
  SetMetric(mtJSON, LblJSON, LblJSONValue, SValidJSON, SValidJSONHint);
  SetMetric(mtFormat, LblFormat, LblFormatValue, SValidFormat, SFormatHint);
  SetMetric(mtPrecision, LblPrecision, LblPrecisionValue, SExactPrecision, SPrecisionHint);
  SetMetric(mtCoverage, LblCoverage, LblCoverageValue, SExactCoverage, SCoverageHint);
  SetMetric(mtRepeated, LblRepeats, LblRepeatsValue, SWordRepeats, SRepeatsHint);
  if not Assigned(FSuccessIcon) then FSuccessIcon := TPortableNetworkGraphic.Create;
  if not Assigned(FErrorIcon) then FErrorIcon := TPortableNetworkGraphic.Create;
  GridCases.Cells[0, 0] := SCaseName;
  GridCases.Cells[1, 0] := SCaseResult;
  TabCompare.Caption := SCompareTab;
  TabRaw.Caption := SRawTab;
  TabPrompt.Caption := SPromptTab;
  BtnClose.Caption := SCloseEvaluation;
  FConfigured := True;
  ResizeCases(nil);
  ResizeStats(nil);
  if not ForReview then ModeChanged(nil);
end;

procedure TFrmAssociationBenchmark.Review(const Connection: TAIResolvedConnection;
  const Entries: TBenchmarkEntries; const Mode, Summary: string);
begin
  Configure(Connection, True);
  BtnStart.Enabled := False;
  LblVersion.Caption := Mode;
  LblDescription.Caption := SReviewIntro;
  ChkNew.Visible := False;
  ChkComplete.Visible := False;
  LblCalls.Visible := False;
  BtnStart.Visible := False;
  Progress.Visible := False;
  AttemptList.Visible := False;
  AttemptList.Clear;
  FReviews := nil;
  AddAttempt(Entries, Summary);
end;

procedure TFrmAssociationBenchmark.AddAttempt(const Entries: TBenchmarkEntries;
  const Summary: string);
var N: Integer;
begin
  N := Length(FReviews);
  SetLength(FReviews, N+1);
  FReviews[N].Entries := Entries;
  FReviews[N].Summary := Summary;
  AttemptList.Items.Add(Summary);
  AttemptList.Visible := N > 0;
  AttemptList.ItemIndex := N;
  AttemptChanged(nil);
end;

procedure TFrmAssociationBenchmark.AttemptChanged(Sender: TObject);
var N: Integer;
begin
  N := AttemptList.ItemIndex;
  if (N < 0) or (N > High(FReviews)) then Exit;
  ShowReview(FReviews[N].Entries, FReviews[N].Summary);
end;

procedure TFrmAssociationBenchmark.ShowReview(const Entries: TBenchmarkEntries;
  const Summary: string);
var
  I, Selected: Integer;
  Prefix, Value: string;
begin
  FEntries := Entries;
  LblStatus.Caption := Summary;
  LblStatus.Hint := Summary;
  LblStatus.ShowHint := True;
  GridCases.RowCount := 1 + Length(FEntries);
  Selected := 0;
  for I := 0 to High(FEntries) do
    with FEntries[I] do
    begin
      if Retry then Prefix := SRetryPrefix
      else if Qualifier then Prefix := SBasicPrefix
      else Prefix := SRankPrefix;
      GridCases.Cells[0, I+1] := Prefix + ' · ' + Sample.Title;
      if Error <> '' then Value := SCaseFailed
      else if not Scored then Value := '—'
      else if Score.Correct then Value := SCaseCorrect
      else if not Score.Conformant then Value := SCaseInvalid
      else if Score.Expected = 0 then Value := SCaseError
      else Value := Format('%d / %d', [Score.Exact, Score.Expected]);
      GridCases.Cells[1, I+1] := Value;
      if (Error <> '') or (Qualifier and Scored and not Score.Correct) then Selected := I;
    end;
  ResizeCases(nil);
  UpdateSummary;
  GridCases.Row := Selected+1;
  ShowCase(Selected);
end;

procedure TFrmAssociationBenchmark.ResizeStats(Sender: TObject);
var
  Headers: array of TLabel;
  Metric: TBenchmarkMetric;
  I, W, Offset: Integer;
begin
  if not FConfigured then Exit;
  Headers := [LblJSON, LblFormat, LblPrecision, LblCoverage, LblRepeats];
  W := PanelStats.ClientWidth div Length(Headers);
  for Metric in TBenchmarkMetric do
  begin
    I := Ord(Metric);
    Headers[I].Left := I * W;
    Headers[I].Width := W;
    if FMetricMarks[Metric] = bmPending then Offset := 0
    else Offset := UIScale(Self, 24);
    FMetricValues[Metric].Left := I * W + Offset;
    FMetricValues[Metric].Width := W - Offset;
  end;
  PanelStats.Invalidate;
end;

procedure TFrmAssociationBenchmark.ResizeCases(Sender: TObject);
begin
  if not FConfigured then Exit;
  // The grid can resize before the form has adopted its new monitor DPI.
  GridCases.ColWidths[1] := GridCases.ClientWidth * 28 div 100;
  GridCases.ColWidths[0] := GridCases.ClientWidth - GridCases.ColWidths[1] - UIScale(Self, 4);
end;

procedure TFrmAssociationBenchmark.DrawMark(Surface: TCanvas; Mark: TBenchmarkMark;
  X, CenterY: Integer);
begin
  DrawBenchmarkMark(Self, Surface, Mark, X, CenterY, FSuccessIcon, FErrorIcon);
end;

procedure DrawBenchmarkMark(Host: TControl; Surface: TCanvas; Mark: TBenchmarkMark;
  X, CenterY: Integer; SuccessIcon, ErrorIcon: TPortableNetworkGraphic);
var
  Size, Y, CX, Radius: Integer;
  OldPen, OldBrush: TColor;
begin
  if Mark = bmPending then Exit;
  Size := UIScale(Host, 20);
  Y := CenterY - Size div 2;
  if SuccessIcon.Width <> Size then
  begin
    LoadAppIcon(aiAiSuccess, Size, SuccessIcon);
    LoadAppIcon(aiAiError, Size, ErrorIcon);
  end;
  case Mark of
    bmExact: Surface.StretchDraw(Rect(X, Y, X + Size, Y + Size), SuccessIcon);
    bmError: Surface.StretchDraw(Rect(X, Y, X + Size, Y + Size), ErrorIcon);
    bmReview:
      begin
        OldPen := Surface.Pen.Color;
        OldBrush := Surface.Brush.Color;
        CX := X + Size div 2;
        Radius := UIScale(Host, 1);
        Surface.Pen.Color := UIGoldColor;
        Surface.Brush.Color := $004BC9FA;
        Surface.Polygon([Point(CX, Y + Size div 10),
          Point(X + Size - 1, Y + Size * 9 div 10),
          Point(X + 1, Y + Size * 9 div 10)]);
        Surface.Brush.Color := $00143B61;
        Surface.FillRect(CX - Radius, Y + Size * 7 div 20, CX + Radius, Y + Size * 12 div 20);
        Surface.FillRect(CX - Radius, Y + Size * 14 div 20, CX + Radius, Y + Size * 16 div 20);
        Surface.Brush.Color := OldBrush;
        Surface.Pen.Color := OldPen;
      end;
  end;
end;

procedure TFrmAssociationBenchmark.PaintMetrics(Sender: TObject);
var
  Metric: TBenchmarkMetric;
  Value: TLabel;
  X, Y: Integer;
begin
  if not FConfigured then Exit;
  for Metric in TBenchmarkMetric do
  begin
    if FMetricMarks[Metric] = bmPending then Continue;
    Value := FMetricValues[Metric];
    PanelStats.Canvas.Font.Assign(Value.Font);
    X := Value.Left + (Value.Width - PanelStats.Canvas.TextWidth(Value.Caption)) div 2;
    Y := Value.Top + PanelStats.Canvas.TextHeight(Value.Caption) div 2;
    DrawMark(PanelStats.Canvas, FMetricMarks[Metric], X - UIScale(Self, 24), Y);
  end;
end;

procedure TFrmAssociationBenchmark.PaintLegend(Sender: TObject);
var
  X, Y: Integer;

  procedure Item(Mark: TBenchmarkMark; const Title: string);
  begin
    Dec(X, Legend.Canvas.TextWidth(Title));
    Legend.Canvas.TextOut(X, Y - Legend.Canvas.TextHeight(Title) div 2, Title);
    Dec(X, UIScale(Self, 24));
    DrawMark(Legend.Canvas, Mark, X, Y);
    Dec(X, UIScale(Self, 18));
  end;

begin
  if not FConfigured then Exit;
  X := Legend.Width;
  Y := Legend.Height div 2;
  Legend.Canvas.Font.Assign(Self.Font);
  Legend.Canvas.Font.Color := UITextColor;
  Legend.Canvas.Brush.Color := Self.Color;
  Item(bmError, SCaseError);
  Item(bmReview, SCaseReview);
  Item(bmExact, SCaseCorrect);
end;

procedure TFrmAssociationBenchmark.DrawCase(Sender: TObject; ACol, ARow: Integer;
  ARect: TRect; AState: TGridDrawState);
var
  Mark: TBenchmarkMark;
  Surface: TCanvas;
  ValueText: string;
  CX, CY: Integer;
begin
  if not FConfigured or (ACol <> 1) or (ARow < 1) or (ARow > Length(FEntries)) then Exit;
  Mark := BenchmarkCaseMark(FEntries[ARow - 1]);
  if Mark = bmPending then Exit;
  Surface := GridCases.Canvas;
  ValueText := GridCases.Cells[ACol, ARow];
  CX := ARect.Left + UIScale(Self, 6);
  CY := (ARect.Top + ARect.Bottom) div 2;
  Surface.Brush.Style := bsSolid;
  if gdSelected in AState then
    Surface.Brush.Color := $00FCEEDF
  else
    Surface.Brush.Color := clWindow;
  Surface.FillRect(ARect);
  DrawMark(Surface, Mark, CX, CY);
  Surface.Font.Color := UITextColor;
  Surface.TextRect(ARect, CX + UIScale(Self, 25),
    CY - Surface.TextHeight(ValueText) div 2, ValueText);
end;

procedure TFrmAssociationBenchmark.ModeChanged(Sender: TObject);
var
  Sample: TBenchmarkCase;
  I: Integer;
begin
  if not FConfigured or FRunning then Exit;
  FEntries := nil;
  for Sample in StandardBenchmarkCases do
  begin
    if (Sample.Complete and not ChkComplete.Checked) or
       (not Sample.Complete and not ChkNew.Checked) then Continue;
    I := Length(FEntries);
    SetLength(FEntries, I + 1);
    FEntries[I].Sample := Sample;
    FEntries[I].Messages := BenchmarkMessages(Sample);
  end;
  if Length(FEntries) = 0 then
    GridCases.RowCount := 2
  else
    GridCases.RowCount := 1 + Length(FEntries);
  GridCases.Cells[0, 1] := '';
  GridCases.Cells[1, 1] := '';
  for I := 0 to High(FEntries) do
  begin
    GridCases.Cells[0, I + 1] := FEntries[I].Sample.Title;
    GridCases.Cells[1, I + 1] := '—';
  end;
  GridCases.Row := 1;
  ResizeCases(nil);
  Pages.ActivePage := TabCompare;
  if FReadOnly then LblCalls.Caption := SPlanCompare
  else LblCalls.Caption := Format(SCallLimit, [Length(FEntries)]);
  Progress.Position := 0;
  Progress.Max := GridCases.RowCount - 1;
  LblStatus.Font.Color := UIAccentColor;
  if Length(FEntries) = 0 then LblStatus.Caption := SChooseMode
  else LblStatus.Caption := SBenchmarkReady;
  SetRunning(False);
  UpdateSummary;
  ShowCase(0);
end;

procedure TFrmAssociationBenchmark.SetRunning(Value: Boolean);
begin
  FRunning := Value;
  FStopping := False;
  ChkNew.Enabled := not Value;
  ChkComplete.Enabled := not Value;
  BtnStart.Enabled := not FReadOnly and (Length(FEntries) > 0);
  if Value then
    BtnStart.Caption := SStopEvaluation
  else
  begin
    BtnStart.Caption := SBeginEvaluation;
    FreeAndNil(FClient);
  end;
end;

procedure TFrmAssociationBenchmark.StartClick(Sender: TObject);
begin
  if FReadOnly then Exit;
  if FRunning then
  begin
    RequestStop;
    Exit;
  end;
  if Length(FEntries) = 0 then Exit;
  ModeChanged(nil);
  FCurrent := 0;
  SetRunning(True);
  try
    FClient := CreateClient;
    FClient.PreferFastResponse := True;
    StartNext;
  except
    on E: Exception do StopWithError(SBenchmarkInternal);
  end;
end;

procedure TFrmAssociationBenchmark.StartNext;
begin
  LblStatus.Caption := Format(SBenchmarkRunning,
    [FCurrent + 1, Length(FEntries), FEntries[FCurrent].Sample.Title]);
  GridCases.Cells[1, FCurrent + 1] := SCaseWorking;
  FRequest := TBenchmarkRequest.Create(FClient, FEntries[FCurrent].Messages);
  FRequest.Start;
  Poll.Enabled := True;
end;

procedure TFrmAssociationBenchmark.RequestStop;
begin
  FStopping := True;
  BtnStart.Enabled := False;
  LblStatus.Caption := SBenchmarkStopping;
end;

procedure TFrmAssociationBenchmark.FormCloseQuery(Sender: TObject; var CanClose: Boolean);
begin
  CanClose := not FRunning;
  if FRunning then RequestStop;
end;

procedure TFrmAssociationBenchmark.StopWithError(const MessageText: string);
begin
  SetRunning(False);
  LblStatus.Font.Color := UIErrorColor;
  LblStatus.Caption := MessageText;
  FEntries[FCurrent].Error := MessageText;
  Legend.Visible := True;
  GridCases.Cells[1, FCurrent + 1] := SCaseFailed;
  GridCases.Row := FCurrent + 1;
  ShowCase(FCurrent);
end;

procedure TFrmAssociationBenchmark.PollTimer(Sender: TObject);
var
  ResultText, Failure: string;
begin
  if not Assigned(FRequest) or not FRequest.Finished then Exit;
  Poll.Enabled := False;
  FRequest.WaitFor;
  Failure := FRequest.Error;
  with FEntries[FCurrent] do
  begin
    Answer := FRequest.Response.Content;
    Usage := FRequest.Response.Usage;
    Milliseconds := FRequest.Milliseconds;
  end;
  FreeAndNil(FRequest);
  if Failure <> '' then
  begin
    StopWithError(Failure);
    Exit;
  end;
  try
    with FEntries[FCurrent] do
    begin
      Score := EvaluateBenchmarkResponse(Sample, Answer);
      Scored := True;
      if Score.Correct then ResultText := SCaseCorrect
      else if not Score.Conformant then ResultText := SCaseInvalid
      else if Score.Expected = 0 then ResultText := SCaseError
      else if (Score.Exact = 0) and (Score.Grouped > 0) then ResultText := SCaseReview
      else ResultText := Format('%d / %d', [Score.Exact, Score.Expected]);
    end;
    GridCases.Cells[1, FCurrent + 1] := ResultText;
    if GridCases.Row = FCurrent + 1 then ShowCase(FCurrent);
    Progress.Position := FCurrent + 1;
    UpdateSummary;
    if FCurrent = High(FEntries) then
    begin
      LblStatus.Caption := Format(SBenchmarkDone, [FCorrect, Length(FEntries)]);
      SetRunning(False);
    end
    else if FStopping then
    begin
      LblStatus.Caption := Format(SBenchmarkStopped, [FCurrent + 1, Length(FEntries)]);
      SetRunning(False);
    end
    else
    begin
      Inc(FCurrent);
      StartNext;
    end;
  except
    on E: Exception do StopWithError(SBenchmarkInternal);
  end;
end;

destructor TFrmAssociationBenchmark.Destroy;
begin
  FConfigured := False;
  if Assigned(Poll) then Poll.Enabled := False;
  ReleaseBenchmarkRequest(FRequest, FClient);
  FSuccessIcon.Free;
  FErrorIcon.Free;
  inherited Destroy;
end;

procedure TFrmAssociationBenchmark.UpdateSummary;
var
  Entry: TBenchmarkEntry;
  Count, JSONCount, FormatCount, Exact, Applied, Expected, FocusHits,
    FocusTotal, Discarded, WithUsage: Integer;
  TotalMs, InputTokens, OutputTokens: Int64;

  procedure UpdateMetric(Metric: TBenchmarkMetric; Hits, Total: Integer);
  var
    ValueText: string;
  begin
    FMetricMarks[Metric] := BenchmarkMetricMark(Hits, Total);
    ValueText := '—';
    if Total > 0 then
    begin
      ValueText := Format('%d / %d', [Hits, Total]);
      if Metric in [mtPrecision, mtCoverage] then
        ValueText := Format('%.0f%%  ·  ', [100.0 * Hits / Total]) + ValueText;
    end;
    FMetricValues[Metric].Caption := ValueText;
  end;

begin
  FCorrect := 0;
  Count := 0;
  JSONCount := 0;
  FormatCount := 0;
  Exact := 0;
  Applied := 0;
  Expected := 0;
  FocusHits := 0;
  FocusTotal := 0;
  Discarded := 0;
  WithUsage := 0;
  InputTokens := 0;
  OutputTokens := 0;
  TotalMs := 0;
  for Entry in FEntries do
    if Entry.Scored then
    begin
      Inc(Count);
      if Entry.Score.ValidJSON then Inc(JSONCount);
      if Entry.Score.Conformant then Inc(FormatCount);
      if Entry.Score.Correct then Inc(FCorrect);
      Inc(Exact, Entry.Score.Exact);
      Inc(Applied, Entry.Score.Applied);
      Inc(Expected, Entry.Score.Expected);
      Inc(FocusHits, Entry.Score.FocusHits);
      Inc(FocusTotal, Entry.Score.FocusTotal);
      Inc(Discarded, Entry.Score.Rejected);
      Inc(TotalMs, Entry.Milliseconds);
      if (Entry.Usage.PromptTokens > 0) or (Entry.Usage.CompletionTokens > 0) then
      begin
        Inc(WithUsage);
        Inc(InputTokens, Entry.Usage.PromptTokens);
        Inc(OutputTokens, Entry.Usage.CompletionTokens);
      end;
    end;
  UpdateMetric(mtJSON, JSONCount, Count);
  UpdateMetric(mtFormat, FormatCount, Count);
  UpdateMetric(mtPrecision, Exact, Applied);
  UpdateMetric(mtCoverage, Exact, Expected);
  UpdateMetric(mtRepeated, FocusHits, FocusTotal);
  ResizeStats(nil);
  Legend.Visible := Count > 0;
  LblTiming.Caption := '';
  LblUsage.Caption := '';
  if Count = 0 then Exit;
  LblTiming.Caption := Format(SBenchmarkInfo, [Count, TotalMs / (1000.0 * Count), Discarded]);
  if WithUsage = 0 then LblUsage.Caption := SBenchmarkMissingUsage
  else if WithUsage < Count then
    LblUsage.Caption := Format(SBenchmarkPartialUsage, [InputTokens, OutputTokens])
  else
    LblUsage.Caption := Format(SBenchmarkUsage, [InputTokens, OutputTokens]);
end;

function DescribeCase(const Entry: TBenchmarkEntry): string;
var
  Lines: TStringList;
  Source, Target: TStringArray;

  function Words(const Text: TStringArray; const IDs: TAssociationIDs): string;
  var
    ID: Integer;
  begin
    Result := '';
    for ID in IDs do
    begin
      if Result <> '' then Result := Result + ' ';
      Result := Result + '[' + IntToStr(ID) + ']';
      if (ID > 0) and (ID <= Length(Text)) then Result := Result + Text[ID - 1];
    end;
  end;

  procedure Section(const Title, Data: string);
  var
    Pairs: TAssociationResult;
    Pair: TIndexedAssociationPair;
  begin
    if (Data = '') or (Data = '[]') then Exit;
    Pairs := ParseAssociationJson('{"data":' + Data + '}', True);
    try
      Lines.Add('');
      Lines.Add(Title);
      for Pair in Pairs.IndexedPairs do
        Lines.Add('  ' + Words(Source, Pair.Source) + '  →  ' + Words(Target, Pair.Target));
    finally
      Pairs.Free;
    end;
  end;

begin
  Lines := TStringList.Create;
  try
    // Standard samples contain plain words separated by single spaces.
    Source := Entry.Sample.SourceText.Split([' ']);
    Target := Entry.Sample.TargetText.Split([' ']);
    Lines.Add(Entry.Sample.SourceText);
    Lines.Add(Entry.Sample.TargetText);
    if Entry.Error <> '' then Lines.Add(Entry.Error);
    if Entry.Scored then
      with Entry.Score do
      begin
        Lines.Add('');
        Lines.Add(Format(SCaseStats, [Applied, Exact, Rejected, Entry.Milliseconds / 1000.0]));
        if not ValidJSON then Lines.Add(SNotJSON)
        else if not Conformant then Lines.Add(SNotConformant);
        if not Preserved then Lines.Add(SNotPreserved);
        if Applied = 0 then Lines.Add(SNoneAdded);
        Section(SExactMatches, ExactData);
        Section(SGroupedMatches, GroupedData);
        Section(SWrongMatches, WrongData);
        Section(SMissingMatches, MissingData);
      end;
    Section(SNewKey, Entry.Sample.ExpectedData);
    if Entry.Sample.ExpectedData = '[]' then Lines.Add(SExpectedEmpty);
    Section(SInitial, Entry.Sample.InitialData);
    Result := TrimRight(Lines.Text);
  finally
    Lines.Free;
  end;
end;

procedure TFrmAssociationBenchmark.ShowCase(Index: Integer);
begin
  if (Index < 0) or (Index > High(FEntries)) then
  begin
    MemoCompare.Clear;
    MemoRaw.Clear;
    MemoPrompt.Clear;
    Exit;
  end;
  MemoCompare.Text := DescribeCase(FEntries[Index]);
  with FEntries[Index] do
  begin
    if Error <> '' then MemoRaw.Text := Error
    else if not Scored then MemoRaw.Text := SNoReply
    else if Answer = '' then MemoRaw.Text := SEmptyReply
    else MemoRaw.Text := Answer;
    if Length(Messages) >= 2 then
      MemoPrompt.Text := Messages[0].Content + LineEnding + LineEnding + Messages[1].Content
    else MemoPrompt.Clear;
  end;
end;

procedure TFrmAssociationBenchmark.SelectCase(Sender: TObject; ACol, ARow: Integer;
  var CanSelect: Boolean);
begin
  if FConfigured and CanSelect then ShowCase(ARow - 1);
end;

procedure ShowAssociationBenchmark(AOwner: TComponent; const Connection: TAIResolvedConnection);
var
  Dialog: TFrmAssociationBenchmark;
begin
  Dialog := TFrmAssociationBenchmark.Create(AOwner);
  try
    Dialog.Configure(Connection);
    Dialog.ShowModal;
  finally
    Dialog.Free;
  end;
end;

finalization
  Cleanup.Free;
end.
