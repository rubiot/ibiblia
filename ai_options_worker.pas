unit ai_options_worker;

{$mode objfpc}{$H+}

interface

uses Classes, SysUtils, ai_effective_settings;

type
  TAIOptionsOperation = (aoListModels, aoTestConnection, aoModelsDev, aoChatGPTLogin,
    aoChatGPTSwitch, aoChatGPTRefresh, aoChatGPTSelect, aoChatGPTSignOut);
  IAIOptionsTask = interface
    ['{BBA934C8-7FF2-4444-9D17-420711DE2776}']
    function Finished: Boolean;
    function Cancel: Boolean;
    function RevocationConfirmed: Boolean;
    function FirstRegistration: Boolean;
    procedure ReadResult(Models: TStrings; out Failure: string);
  end;

function StartAIOptionsTask(Operation: TAIOptionsOperation;
  const Connection: TAIResolvedConnection; const ClientID: string = ''): IAIOptionsTask;

implementation

uses llmclient, ai_model_discovery, ai_chatgpt_session, ai_chatgpt_login,
  ai_chatgpt_http, ai_chatgpt_accounts, ai_providers, ai_models_dev;

resourcestring
  rsEmptyReply = 'The provider returned an empty response.';

type
  TTaskResult = class(TInterfacedObject, IAIOptionsTask)
  private
    FDone, FCancelled: LongInt;
    FTemporary: TChatGPTLogin;
    FFirstRegistration, FRevoked: Boolean;
    FClientID: string;
    FVersion: Int64;
    FSlugs: TStringList;
    FOperation: TAIOptionsOperation;
  public
    Names: TStringList;
    ErrorMessage: string;
    constructor Create;
    destructor Destroy; override;
    function Finished: Boolean;
    function Cancel: Boolean;
    function RevocationConfirmed: Boolean;
    function BeginCommit: Boolean;
    function FirstRegistration: Boolean;
    procedure ReadResult(Models: TStrings; out Failure: string);
  end;

  TOptionsWorker = class(TThread)
  private
    FOperation: TAIOptionsOperation;
    FConnection: TAIResolvedConnection;
    FResult: TTaskResult;
    FLifetime: IAIOptionsTask;
    procedure ExecutePlan;
  protected
    procedure Execute; override;
  end;

constructor TTaskResult.Create;
begin
  inherited Create;
  Names := TStringList.Create;
  FSlugs := TStringList.Create;
end;

destructor TTaskResult.Destroy;
begin
  Names.Free;
  FSlugs.Free;
  inherited Destroy;
end;

function TTaskResult.Finished: Boolean;
begin
  Result := InterlockedCompareExchange(FDone, 0, 0) <> 0;
end;

function TTaskResult.Cancel: Boolean;
begin
  // Do not detach a task after it has begun committing a change of account.
  Result := InterlockedCompareExchange(FCancelled, 1, 0) <> 2;
end;

function TTaskResult.BeginCommit: Boolean;
begin
  Result := InterlockedCompareExchange(FCancelled, 2, 0) = 0;
  if Result then CheckChatGPTSession(FVersion);
end;

function TTaskResult.RevocationConfirmed: Boolean;
begin
  Result := FRevoked;
end;

function TTaskResult.FirstRegistration: Boolean;
begin
  Result := FFirstRegistration;
end;

procedure TTaskResult.ReadResult(Models: TStrings; out Failure: string);
begin
  if not Finished then raise EInvalidOperation.Create('The request is still running.');
  Failure := ErrorMessage;
  if (Failure <> '') or (InterlockedCompareExchange(FCancelled, 0, 0) = 1) then Exit;
  try
    if FOperation >= aoChatGPTLogin then CheckChatGPTSession(FVersion);
    case FOperation of
      aoModelsDev: Exit;
      aoChatGPTSignOut: ClearChatGPTSession;
      aoChatGPTLogin, aoChatGPTSwitch, aoChatGPTSelect, aoChatGPTRefresh:
        if FClientID <> '' then LoadChatGPTAccount(FClientID)
        else if FOperation = aoChatGPTRefresh then
          UpdateChatGPTModels(FTemporary.AccessToken,FSlugs,Names)
        else
          ActivateChatGPTSession(FTemporary.AccessToken,FTemporary.AccountLabel,
            FTemporary.ExpiresUTC,FSlugs,Names,FTemporary.ClientID);
      else Models.Assign(Names);
    end;
  except
    on E: Exception do Failure := E.Message;
  end;
end;

procedure TOptionsWorker.ExecutePlan;
var Accounts: TChatGPTAccounts; Login: TChatGPTLogin; ID: string;
begin
  ID := FResult.FClientID;
  CheckChatGPTSession(FResult.FVersion);
  if (FOperation = aoChatGPTRefresh) and (ID = '') then
  begin
    FResult.FTemporary.AccessToken := ChatGPTAccessTokenFor('',FResult.FVersion);
    FetchChatGPTModels(FResult.FTemporary.AccessToken,FResult.FSlugs,FResult.Names);
    Exit;
  end;
  Accounts := OpenChatGPTAccounts;
  try
    case FOperation of
      aoChatGPTSignOut:
        if FResult.BeginCommit then
          FResult.FRevoked := Accounts.SignOut(ID);
      aoChatGPTSelect:
        begin
          // A saved account already has its own model list. Check its grant
          // before selecting it without sending a verse or fetching models.
          Accounts.EnsureFresh(ID);
          if FResult.BeginCommit then Accounts.Select(ID);
        end;
      aoChatGPTRefresh:
        begin
          Login.AccessToken := ChatGPTAccessTokenFor('',FResult.FVersion);
          if InterlockedCompareExchange(FResult.FCancelled,0,0) <> 0 then Exit;
          FetchChatGPTModels(Login.AccessToken,FResult.FSlugs,FResult.Names);
          if FResult.BeginCommit then
            Accounts.SaveModels(ID,Login.AccessToken,FResult.FSlugs,FResult.Names);
        end;
      aoChatGPTLogin, aoChatGPTSwitch:
        begin
          Login := LoginChatGPT(@FResult.FCancelled,FOperation = aoChatGPTSwitch,ID);
          if InterlockedCompareExchange(FResult.FCancelled,0,0) <> 0 then Exit;
          FetchChatGPTModels(Login.AccessToken,FResult.FSlugs,FResult.Names);
          if not FResult.BeginCommit then Exit;
          FResult.FFirstRegistration := RememberChatGPTLogin(Login);
          if Login.RefreshToken <> '' then
          begin
            Accounts.SaveLogin(Login,FResult.FSlugs,FResult.Names);
            FResult.FClientID := Login.ClientID;
          end
          else
          begin
            Accounts.UseTemporaryLogin(Login);
            FResult.FTemporary := Login;
            FResult.FClientID := '';
          end;
        end;
    end;
  finally
    Accounts.Free;
  end;
end;

procedure TOptionsWorker.Execute;
var Client: TBaseLLMClient; Messages: array[0..0] of TLLMMessage; Reply: TLLMResponse;
begin
  try
    try
      if FOperation >= aoChatGPTLogin then
        ExecutePlan
      else if FOperation = aoModelsDev then
      begin
        if not RefreshModelsDev(FConnection.Provider) then
          FResult.ErrorMessage := 'Models.dev';
      end
      else if UsesChatGPTPlan(FConnection.Provider) then
        raise EInvalidOperation.Create(rsEmptyReply)
      else if FOperation = aoListModels then
        RefreshProviderModels(FConnection.Definition, FConnection.ApiKey, FResult.Names)
      else
      begin
        Client := CreateBackend(FConnection.Definition, FConnection.Model,
          FConnection.ApiKey, FConnection.UseResponses, FConnection.UseNativeJSON);
        try
          Messages[0].Role := 'user';
          Messages[0].Content := 'Reply only with OK.';
          Reply := Client.Generate(Messages, lofText);
          if Trim(Reply.Content) = '' then raise EConvertError.Create(rsEmptyReply);
        finally
          Client.Free;
        end;
      end;
    except
      on E: Exception do
      begin
        FResult.ErrorMessage := E.Message;
        if FConnection.ApiKey <> '' then
          FResult.ErrorMessage := StringReplace(FResult.ErrorMessage,
            FConnection.ApiKey, '********', [rfReplaceAll]);
      end;
    end;
  finally
    InterlockedExchange(FResult.FDone, 1);
  end;
end;

function StartAIOptionsTask(Operation: TAIOptionsOperation;
  const Connection: TAIResolvedConnection; const ClientID: string): IAIOptionsTask;
var Worker: TOptionsWorker; State: TTaskResult;
begin
  State := TTaskResult.Create;
  State.FOperation := Operation;
  Result := State;
  State.FClientID := ClientID;
  if Operation >= aoChatGPTLogin then State.FVersion := ChatGPTSessionVersion;
  Worker := TOptionsWorker.Create(True);
  try
    Worker.FOperation := Operation;
    if Operation = aoModelsDev then Worker.FConnection.Provider := Connection.Provider
    else Worker.FConnection := Connection;
    Worker.FResult := State;
    Worker.FLifetime := Result;
    Worker.FreeOnTerminate := True;
    Worker.Start;
  except
    Worker.Free;
    raise;
  end;
end;

end.
