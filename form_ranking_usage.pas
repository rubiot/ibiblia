unit form_ranking_usage;

{$mode objfpc}{$H+}

interface

uses Forms, Controls, StdCtrls;

type
  TFrmRankingUsage = class(TForm)
    LblAccount, LblCalls, LblNote: TLabel;
    MemoCases: TMemo;
    BtnOK, BtnCancel: TButton;
  public
    procedure Configure(const Account, Cases: string; MaxCalls: Integer;
      Resuming, Interrupted: Boolean);
  end;

implementation

uses SysUtils, ui_style;

{$R *.lfm}

resourcestring
  SRUConfirm = 'Confirm ChatGPT usage';
  SRUAccount = 'ChatGPT plan · %s';
  SRUCalls = 'Up to %d calls to OpenAI. This comparison may use your ChatGPT plan or credits.';
  SRUNote = 'Only synthetic examples are sent. To compare models using an API key, start a separate comparison in AI options.';
  SRURetry = 'The interrupted call may have used your plan or credits. Resume from that case? Completed cases will not be sent again.';
  SRUContinue = 'Only pending cases will be sent. Completed cases and scores will be preserved.';
  SRUStart = 'Start comparison';
  SRUResume = 'Resume comparison';
  SRUCancel = 'Cancel';

procedure TFrmRankingUsage.Configure(const Account, Cases: string; MaxCalls: Integer;
  Resuming, Interrupted: Boolean);
begin
  ApplyDialogStyle(Self);
  Caption := SRUConfirm;
  StyleControl(LblAccount, uirSectionTitle);
  LblAccount.Caption := Format(SRUAccount,[Account]);
  LblAccount.Hint := LblAccount.Caption;
  LblCalls.Caption := Format(SRUCalls,[MaxCalls]);
  MemoCases.Text := Cases;
  MemoCases.SelStart := 0;
  if Resuming then
  begin
    BtnOK.Caption := SRUResume;
    if Interrupted then LblNote.Caption := SRURetry
    else LblNote.Caption := SRUContinue;
  end
  else
  begin
    BtnOK.Caption := SRUStart;
    LblNote.Caption := SRUNote;
  end;
  BtnCancel.Caption := SRUCancel;
  ActiveControl := BtnCancel;
end;

end.
