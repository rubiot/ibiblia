unit FormAssociationBatch;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Forms, Controls, StdCtrls, ExtCtrls, ai_batch_work_item,
  ai_batch_orchestrator;

type
  TFrmAssociationBatch = class(TForm)
    BtnCancel: TButton;
    BtnProcess: TButton;
    LblScope: TLabel;
    LblTotal: TLabel;
    SummaryPanel: TPanel;
    LblUnassociatedCount: TLabel;
    LblPartialCount: TLabel;
    LblCompleteCount: TLabel;
    LblUnassociated: TLabel;
    LblPartial: TLabel;
    LblComplete: TLabel;
    LblUnavailable: TLabel;
    RadioUnassociated: TRadioButton;
    RadioComplete: TRadioButton;
    RadioRedo: TRadioButton;
    LblSending: TLabel;
    LblEffect: TLabel;
    UsagePanel: TPanel;
    LblConnection: TLabel;
    LblAccount: TLabel;
    LblNotice: TLabel;
    procedure ModeChanged(Sender: TObject);
  private
    FSummary: TAssociationBatchSummary;
    function GetMode: TAssociationBatchMode;
  public
    procedure Configure(const Scope: string; const Summary: TAssociationBatchSummary;
      const Usage: TAssociationBatchUsage);
    property Mode: TAssociationBatchMode read GetMode;
  end;

function ConfirmAssociationBatch(const Scope: string; Items: TAIBatchWorkItemList;
  const Usage: TAssociationBatchUsage; out Mode: TAssociationBatchMode): Boolean;

resourcestring
  SAssociationBatchTitle = 'Associate verses with AI';
  SBatchSelection = 'Selected verses';
  SBatchTotalFmt = '%d verses';
  SWithoutAssociations = 'No associations';
  SPartialAssociations = 'Partially associated';
  SCompleteAssociations = 'Fully associated';
  SUnavailableFmt = 'Excluded due to missing text or invalid associations (%d).';
  SOnlyUnassociated = 'Only associate verses without associations';
  SCompleteMissing = 'Complete missing associations';
  SRedoAll = 'Redo all associations';
  SSendOne = 'One verse will be sent to the AI.';
  SSendManyFmt = '%d verses will be sent to the AI.';
  SSendNone = 'No verses to process in this mode.';
  SOnlyUnassociatedHint = 'Verses that already have any associations will be skipped.';
  SCompleteMissingHint = 'Existing associations will be preserved. This batch uses numeric positions to link only words that are still free.';
  SRedoAllWarning = 'Applying the accepted proposals will replace all previous associations in those verses.';
  SProcessBatch = 'Process';
  SBatchPlanModel = 'ChatGPT plan · %s';
  SBatchAPIModel = 'API · %s · %s';
  SBatchPlanNotice = 'Processing sends each verse to OpenAI with examples and instructions. This may use your ChatGPT plan or credits.';
  SNewAssociationsFmt = '%d new associations proposed. Existing associations preserved (%d).';

implementation

uses ui_style;

{$R *.lfm}

function TFrmAssociationBatch.GetMode: TAssociationBatchMode;
begin
  if RadioComplete.Checked then Exit(abmComplete);
  if RadioRedo.Checked then Exit(abmRedo);
  Result := abmUnassociated;
end;

procedure TFrmAssociationBatch.ModeChanged(Sender: TObject);
var
  Count: Integer;
begin
  Count := EligibleAssociationCount(FSummary, Mode);
  BtnProcess.Enabled := Count > 0;
  case Count of
    0: LblSending.Caption := SSendNone;
    1: LblSending.Caption := SSendOne;
    else LblSending.Caption := Format(SSendManyFmt, [Count]);
  end;
  LblEffect.Font.Color := UITextColor;
  case Mode of
    abmUnassociated: LblEffect.Caption := SOnlyUnassociatedHint;
    abmComplete: LblEffect.Caption := SCompleteMissingHint;
    abmRedo:
      begin
        LblEffect.Caption := SRedoAllWarning;
        LblEffect.Font.Color := UIErrorColor;
      end;
  end;
end;

procedure TFrmAssociationBatch.Configure(const Scope: string;
  const Summary: TAssociationBatchSummary; const Usage: TAssociationBatchUsage);
var
  Total: Integer;
begin
  FSummary := Summary;
  ApplyDialogStyle(Self);
  StyleControl(LblScope, uirSectionTitle);
  StyleControl(LblSending, uirSectionTitle);
  StyleControl(LblTotal, uirHint);
  StyleControl(LblUnavailable, uirHint);
  StyleControl(LblConnection, uirSectionTitle);
  StyleControl(LblAccount, uirHint);
  Caption := SAssociationBatchTitle;
  LblScope.Caption := Scope;
  if Scope = '' then LblScope.Caption := SBatchSelection;
  Total := Summary.Unassociated + Summary.Partial + Summary.Complete + Summary.Unavailable;
  LblTotal.Visible := Total > 1;
  LblTotal.Caption := Format(SBatchTotalFmt, [Total]);
  LblUnassociatedCount.Caption := IntToStr(Summary.Unassociated);
  LblPartialCount.Caption := IntToStr(Summary.Partial);
  LblCompleteCount.Caption := IntToStr(Summary.Complete);
  LblUnassociated.Caption := SWithoutAssociations;
  LblPartial.Caption := SPartialAssociations;
  LblComplete.Caption := SCompleteAssociations;
  LblUnavailable.Visible := Summary.Unavailable > 0;
  LblUnavailable.Caption := Format(SUnavailableFmt, [Summary.Unavailable]);
  RadioUnassociated.Caption := SOnlyUnassociated;
  RadioComplete.Caption := SCompleteMissing;
  RadioRedo.Caption := SRedoAll;
  LblAccount.Visible := Usage.IsPlan;
  LblNotice.Visible := Usage.IsPlan;
  if Usage.IsPlan then
  begin
    LblConnection.Caption := Format(SBatchPlanModel, [Usage.Model]);
    LblAccount.Caption := Usage.Account;
    LblNotice.Caption := SBatchPlanNotice;
    UsagePanel.Height := LblNotice.Top + LblNotice.Height + UIScale(Self, 8);
  end
  else
  begin
    LblConnection.Caption := Format(SBatchAPIModel, [Usage.Provider, Usage.Model]);
    LblAccount.Caption := '';
    LblNotice.Caption := '';
    UsagePanel.Height := LblConnection.Top + LblConnection.Height + UIScale(Self, 8);
  end;
  LblConnection.Hint := LblConnection.Caption;
  LblAccount.Hint := LblAccount.Caption;
  ClientHeight := UsagePanel.Top + UsagePanel.Height + UIScale(Self, 28) + BtnProcess.Height;
  BtnProcess.Caption := SProcessBatch;
  BtnCancel.Caption := SUICancel;
  RadioUnassociated.Checked := True;
  ModeChanged(nil);
end;

function ConfirmAssociationBatch(const Scope: string; Items: TAIBatchWorkItemList;
  const Usage: TAssociationBatchUsage; out Mode: TAssociationBatchMode): Boolean;
var
  Dialog: TFrmAssociationBatch;
  Summary: TAssociationBatchSummary;
  PreviousCursor: TCursor;
begin
  Mode := abmUnassociated;
  Result := False;
  if not Assigned(Items) or (Items.Count = 0) then Exit;
  PreviousCursor := Screen.Cursor;
  Screen.Cursor := crHourGlass;
  try
    Summary := CountAssociationVerses(Items);
  finally
    Screen.Cursor := PreviousCursor;
  end;
  Dialog := TFrmAssociationBatch.Create(nil);
  try
    Dialog.Configure(Scope, Summary, Usage);
    if (Dialog.ShowModal = mrOK) and Dialog.BtnProcess.Enabled then
    begin
      Mode := Dialog.Mode;
      Result := True;
    end;
  finally
    Dialog.Free;
  end;
end;

end.
