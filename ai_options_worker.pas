unit ai_options_worker;

{$mode objfpc}{$H+}

interface

uses Classes, SysUtils, ai_effective_settings;

type
  TAIOptionsOperation = (aoListModels, aoTestConnection, aoChatGPTLogin,
    aoChatGPTSwitch, aoChatGPTRefresh);
  IAIOptionsTask = interface
    ['{BBA934C8-7FF2-4444-9D17-420711DE2776}']
    function Finished: Boolean;
    procedure Cancel;
    function FirstRegistration: Boolean;
    procedure ReadResult(Models: TStrings; out Failure: string);
  end;

function StartAIOptionsTask(Operation: TAIOptionsOperation;
  const Connection: TAIResolvedConnection): IAIOptionsTask;

implementation

uses llmclient, ai_model_discovery, ai_chatgpt_session, ai_chatgpt_login,
  ai_chatgpt_http, ai_providers;

resourcestring
  rsEmptyReply = 'The provider returned an empty response.';

type
  TTaskResult = class(TInterfacedObject, IAIOptionsTask)
  private
    FDone, FCancelled: LongInt;
    FLogin: TChatGPTLogin;
    FFirstRegistration: Boolean;
    FSlugs: TStringList;
    FOperation: TAIOptionsOperation;
  public
    Names: TStringList;
    ErrorMessage: string;
    constructor Create;
    destructor Destroy; override;
    function Finished: Boolean;
    procedure Cancel;
    function FirstRegistration: Boolean;
    procedure ReadResult(Models: TStrings; out Failure: string);
  end;

  TOptionsWorker = class(TThread)
  private
    FOperation: TAIOptionsOperation;
    FConnection: TAIResolvedConnection;
    FResult: TTaskResult;
    FLifetime: IAIOptionsTask;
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

procedure TTaskResult.Cancel;
begin
  InterlockedExchange(FCancelled, 1);
end;

function TTaskResult.FirstRegistration: Boolean;
begin
  Result := FFirstRegistration;
end;

procedure TTaskResult.ReadResult(Models: TStrings; out Failure: string);
begin
  if not Finished then raise EInvalidOperation.Create('The request is still running.');
  Failure := ErrorMessage;
  if (Failure <> '') or (InterlockedCompareExchange(FCancelled, 0, 0) <> 0) then Exit;
  // Only an options dialog still holding this task can publish a new session.
  try
    case FOperation of
      aoChatGPTLogin, aoChatGPTSwitch:
        begin
          FFirstRegistration := RememberChatGPTLogin(FLogin);
          ActivateChatGPTSession(FLogin.AccessToken,FLogin.AccountLabel,FLogin.ExpiresUTC,FSlugs,Names);
        end;
      aoChatGPTRefresh: UpdateChatGPTModels(FLogin.AccessToken,FSlugs,Names);
      else Models.Assign(Names);
    end;
  except
    on E: Exception do Failure := E.Message;
  end;
end;

procedure TOptionsWorker.Execute;
var Client: TBaseLLMClient; Messages: array[0..0] of TLLMMessage; Reply: TLLMResponse;
begin
  try
    try
      if FOperation in [aoChatGPTLogin, aoChatGPTSwitch, aoChatGPTRefresh] then
      begin
        if FOperation = aoChatGPTRefresh then
          FResult.FLogin.AccessToken := ChatGPTAccessTokenFor('')
        else
          FResult.FLogin := LoginChatGPT(@FResult.FCancelled, FOperation = aoChatGPTSwitch);
        if InterlockedCompareExchange(FResult.FCancelled, 0, 0) = 0 then
          FetchChatGPTModels(FResult.FLogin.AccessToken, FResult.FSlugs, FResult.Names);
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
  const Connection: TAIResolvedConnection): IAIOptionsTask;
var Worker: TOptionsWorker; State: TTaskResult;
begin
  State := TTaskResult.Create;
  State.FOperation := Operation;
  Result := State;
  Worker := TOptionsWorker.Create(True);
  try
    Worker.FOperation := Operation;
    Worker.FConnection := Connection;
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
