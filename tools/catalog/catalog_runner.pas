unit catalog_runner;

{$mode objfpc}{$H+}

interface

uses
  llmclient, ai_association_ranking, ai_evaluation_runs;

type
  TCatalogCallEvent = procedure(const Effort: string; CallNumber: Integer) of object;
  TCatalogRoundResult = record
    Runs: TCatalogRuns;
    Calls: Integer;
    ErrorCode: string;
  end;

// The caller owns Client. The budget covers every Generate attempt across all
// levels, including a request that fails after it may have reached the provider.
function RunCatalogRound(Client: TBaseLLMClient; const Provider, Model: string;
  Complete: Boolean; Policy: TBasicFailurePolicy; MaxCalls: Integer;
  BeforeCall: TCatalogCallEvent = nil; Retries: Integer = 0): TCatalogRoundResult;

implementation

uses
  SysUtils, DateUtils, ai_providers, ai_provider_http, ai_chatgpt_http,
  ai_chatgpt_login, ai_chatgpt_vault, ai_credential_store;

function RequestErrorCode(E: Exception): string;
begin
  // Never return provider text, URLs, credentials or request IDs to the CLI.
  if E is EAIProviderHTTPError then
    Exit('http_' + IntToStr(EAIProviderHTTPError(E).StatusCode));
  if E is EChatGPTRequestError then
  begin
    if EChatGPTRequestError(E).Code = 'model_not_found' then Exit('model_unavailable');
    case EChatGPTRequestError(E).Kind of
      cfLimit: Exit('plan_limit');
      cfSignIn: Exit('plan_sign_in');
      cfUnsupported: Exit('plan_unsupported');
      cfTransient: Exit('plan_transient');
      else Exit('plan_interrupted');
    end;
  end;
  if (E is EChatGPTReauthRequired) or (E is EAICredentialError) then Exit('plan_sign_in');
  if (E is EChatGPTLogin) or (E is EChatGPTVault) then Exit('plan_transient');
  if E is EConvertError then Exit('invalid_response');
  Result := 'request_failed';
end;

function RunCatalogRound(Client: TBaseLLMClient; const Provider, Model: string;
  Complete: Boolean; Policy: TBasicFailurePolicy; MaxCalls: Integer;
  BeforeCall: TCatalogCallEvent; Retries: Integer): TCatalogRoundResult;
var
  Definition: TAIProviderDefinition;
  Plan: TEvaluationPlan;
  Item: TModelEvaluation;
  Items: TEvaluations;
  Messages: TLLMMessageArray;
  Reply: TLLMResponse;
  Started: QWord;
  Skipped, Attempt: Integer;
begin
  Result := Default(TCatalogRoundResult);
  if (Client = nil) or (Client.Provider <> Provider) or (Client.Model <> Model) or
    (Model = '') or not TryBuiltinAIProvider(Provider, Definition) or
    (Definition.Id <> Provider) then
  begin
    Result.ErrorCode := 'invalid_client';
    Exit;
  end;
  Item := nil;
  try
    try
      Plan := BuildEvaluationPlan(False);
      PrepareEvaluationMessages(Plan[Complete]);
      Item := TModelEvaluation.CreateComparison(Provider, Model, Complete, Policy,
        Plan[Complete]);
      Client.PreferFastResponse := True;
      repeat
        Client.ReasoningEffort := Item.Effort;
        while Item.State in [esPending, esRunning] do
        begin
          Messages := Item.NextMessages;
          Attempt := 0;
          repeat
            if Result.Calls >= MaxCalls then
            begin
              Result.ErrorCode := 'call_limit';
              Exit;
            end;
            if Assigned(BeforeCall) then
              try
                BeforeCall(Item.Effort, Result.Calls + 1);
              except
                Result.ErrorCode := 'cancelled';
                Exit;
              end;
            Inc(Result.Calls);
            Started := GetTickCount64;
            try
              Reply := Client.Generate(Messages, lofJSON);
              Break;
            except
              on E: Exception do
              begin
                // Only retry a server-side outage. A quota failure, a malformed
                // answer or a failed qualifier must not get a free second try.
                if (E is EAIProviderHTTPError) and (Attempt < Retries) and
                   (Result.Calls < MaxCalls) then
                  case EAIProviderHTTPError(E).StatusCode of
                    500, 502, 503, 504:
                      begin
                        Inc(Attempt);
                        Sleep(2000 * Attempt);
                        Continue;
                      end;
                  end;
                Result.ErrorCode := RequestErrorCode(E);
                Exit;
              end;
            end;
          until False;
          Item.RecordResponse(Reply, '', GetTickCount64 - Started);
        end;
        // The GUI timestamps each finished level when saving personal history.
        // Catalog maintenance never writes that history.
        Item.EvaluatedUTC := LocalTimeToUniversal(Now);
      until not AdvanceEffort(Item, Plan[Complete]);

      // The last item owns all previous levels. Export the chain exactly once.
      SetLength(Items, 1);
      Items[0] := Item;
      Result.Runs := ExportableRuns(Items, Skipped);
      if (Skipped <> 0) or (Length(Result.Runs) = 0) then
      begin
        Result.Runs := nil;
        Result.ErrorCode := 'invalid_run';
      end;
    except
      Result.Runs := nil;
      Result.ErrorCode := 'evaluation_failed';
    end;
  finally
    Item.Free;
  end;
end;

end.
