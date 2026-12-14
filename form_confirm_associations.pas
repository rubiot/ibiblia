unit form_confirm_associations;

{$mode objfpc}{$H+}

interface

uses Forms, Controls, StdCtrls;

type
  TFrmConfirmAssociations = class(TForm)
    LblQuestion, LblEffect, LblRestore: TLabel;
    ChkSkip: TCheckBox;
    BtnApply, BtnCancel: TButton;
  public
    procedure Configure(VerseCount: Integer);
  end;

function ConfirmAcceptedAssociations(Owner: TCustomForm; VerseCount: Integer;
  out Remember: Boolean): Boolean;

implementation

uses SysUtils, ui_style;

{$R *.lfm}

resourcestring
  SConfirmTitle = 'Apply associations';
  SConfirmOne = 'Apply the accepted changes to one verse?';
  SConfirmMany = 'Apply the accepted changes to %d verses?';
  SConfirmEffect = 'Existing associations will be preserved.';
  SConfirmSkip = 'Do not ask again when applying changes that preserve existing associations.';
  SConfirmRestore = 'To turn this prompt back on, select Restore confirmations in LLM Options.';
  SConfirmApply = 'Apply';

procedure TFrmConfirmAssociations.Configure(VerseCount: Integer);
begin
  ApplyDialogStyle(Self);
  Caption := SConfirmTitle;
  StyleControl(LblQuestion,uirSectionTitle);
  StyleControl(LblRestore,uirHint);
  if VerseCount = 1 then LblQuestion.Caption := SConfirmOne
  else LblQuestion.Caption := Format(SConfirmMany,[VerseCount]);
  LblEffect.Caption := SConfirmEffect;
  ChkSkip.Caption := SConfirmSkip;
  ChkSkip.Checked := False;
  LblRestore.Caption := SConfirmRestore;
  BtnApply.Caption := SConfirmApply;
  BtnCancel.Caption := SUICancel;
  ActiveControl := BtnCancel;
end;

function ConfirmAcceptedAssociations(Owner: TCustomForm; VerseCount: Integer;
  out Remember: Boolean): Boolean;
var Dialog: TFrmConfirmAssociations;
begin
  Dialog := TFrmConfirmAssociations.Create(Owner);
  try
    Dialog.PopupMode := pmExplicit;
    Dialog.PopupParent := Owner;
    Dialog.Configure(VerseCount);
    Result := Dialog.ShowModal = mrOK;
    Remember := Result and Dialog.ChkSkip.Checked;
  finally
    Dialog.Free;
  end;
end;

end.
