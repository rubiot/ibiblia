unit ai_options_worker;

{$mode objfpc}{$H+}

interface

uses Classes, SysUtils, ai_effective_settings;

type
  TAIOptionsOperation = (aoListModels, aoTestConnection);
  IAIOptionsTask = interface
    ['{BBA934C8-7FF2-4444-9D17-420711DE2776}']
    function Finished: Boolean;
    procedure ReadResult(Models: TStrings; out Failure: string);
  end;

function StartAIOptionsTask(Operation: TAIOptionsOperation;
  const Connection: TAIResolvedConnection): IAIOptionsTask;

implementation

uses llmclient, ai_model_discovery;

resourcestring
  rsEmptyReply = 'The provider returned an empty response.';

type
  TTaskResult = class(TInterfacedObject, IAIOptionsTask)
  private
    FDone: LongInt;
  public
    Names: TStringList;
    ErrorMessage: string;
    constructor Create;
    destructor Destroy; override;
    function Finished: Boolean;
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
end;

destructor TTaskResult.Destroy;
begin
  Names.Free;
  inherited Destroy;
end;

function TTaskResult.Finished: Boolean;
begin
  Result := InterlockedCompareExchange(FDone, 0, 0) <> 0;
end;

procedure TTaskResult.ReadResult(Models: TStrings; out Failure: string);
begin
  if not Finished then raise EInvalidOperation.Create('The request is still running.');
  Models.Assign(Names);
  Failure := ErrorMessage;
end;

procedure TOptionsWorker.Execute;
var Client: TBaseLLMClient; Messages: array[0..0] of TLLMMessage; Reply: TLLMResponse;
begin
  try
    try
      if FOperation = aoListModels then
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
