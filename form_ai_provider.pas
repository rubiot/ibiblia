unit form_ai_provider;

{$mode objfpc}{$H+}

interface

uses Classes, SysUtils, Forms, Controls, StdCtrls, Dialogs, ai_providers;

type
  TAIProviderForm = class(TForm)
    NameLabel, AddressLabel, PortalLabel, ProtocolLabel, KeyLabel: TLabel;
    ProviderName, Address, Portal, ApiKey: TEdit;
    Protocol: TComboBox;
    Confirm, CancelBtn: TButton;
    procedure AddressChanged(Sender: TObject);
    procedure AcceptClick(Sender: TObject);
  private
    FDefinition: TAIProviderDefinition;
    FInitialAddress: string;
    FReady: Boolean;
  public
    procedure LoadDefinition(const Definition: TAIProviderDefinition; const Secret: string);
  end;

function EditAIProvider(AOwner: TComponent; var Definition: TAIProviderDefinition;
  var Secret: string): Boolean;

implementation

uses ui_style;

{$R *.lfm}

resourcestring
  rsConfirm = 'OK';
  rsProviderTitle = 'Custom AI provider';
  rsProviderName = 'Name in iBiblia';
  rsBaseAddress = 'API base URL';
  rsPortal = 'API key portal URL (optional)';
  rsProtocol = 'API protocol';
  rsOptionalKey = 'API key (optional)';
  rsNameRequired = 'Enter a name for the provider.';
  rsAddressRequired = 'Enter the API base URL, including the version path if required.';
  rsNewAddressHint = 'Changing the API address requires a separate credential for the new address.';

function EditAIProvider(AOwner: TComponent; var Definition: TAIProviderDefinition;
  var Secret: string): Boolean;
var Form: TAIProviderForm;
begin
  Form := TAIProviderForm.Create(AOwner);
  try
    ApplyDialogStyle(Form);
    Form.Caption := rsProviderTitle;
    Form.NameLabel.Caption := rsProviderName;
    Form.AddressLabel.Caption := rsBaseAddress;
    Form.PortalLabel.Caption := rsPortal;
    Form.ProtocolLabel.Caption := rsProtocol;
    Form.KeyLabel.Caption := rsOptionalKey;
    Form.Address.Hint := rsNewAddressHint;
    Form.Confirm.Caption := rsConfirm;
    Form.CancelBtn.Caption := SUICancel;
    Form.LoadDefinition(Definition, Secret);
    Result := Form.ShowModal = mrOK;
    if Result then begin Definition := Form.FDefinition; Secret := Trim(Form.ApiKey.Text); end;
  finally
    Form.Free;
  end;
end;

procedure TAIProviderForm.LoadDefinition(const Definition: TAIProviderDefinition; const Secret: string);
begin
  FReady := False;
  FDefinition := Definition;
  ProviderName.Text := Definition.DisplayName;
  Address.Text := Definition.BaseURL;
  FInitialAddress := Definition.BaseURL;
  Portal.Text := Definition.KeyURL;
  ApiKey.Text := Secret;
  Protocol.Items.Clear;
  Protocol.Items.Add('Chat Completions');
  Protocol.Items.Add('Responses');
  Protocol.ItemIndex := Ord(Definition.Protocol = appOpenAIResponses);
  FReady := True;
end;

procedure TAIProviderForm.AddressChanged(Sender: TObject);
begin
  if FReady and (Trim(Address.Text) <> FInitialAddress) then
  begin
    ApiKey.Clear;
    FInitialAddress := Trim(Address.Text);
  end;
end;

procedure TAIProviderForm.AcceptClick(Sender: TObject);
begin
  if Trim(ProviderName.Text) = '' then
  begin ShowMessage(rsNameRequired); ProviderName.SetFocus; Exit end;
  if Trim(Address.Text) = '' then
  begin ShowMessage(rsAddressRequired); Address.SetFocus; Exit end;
  FDefinition.DisplayName := Trim(ProviderName.Text);
  FDefinition.BaseURL := Trim(Address.Text);
  FDefinition.KeyURL := Trim(Portal.Text);
  if Protocol.ItemIndex = 1 then FDefinition.Protocol := appOpenAIResponses
  else FDefinition.Protocol := appOpenAIChat;
  try
    FDefinition := CustomProviderDefinition(FDefinition);
  except
    on E: Exception do begin ShowMessage(E.Message); Exit end;
  end;
  ModalResult := mrOK;
end;

end.
