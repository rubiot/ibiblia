unit ai_catalog_update;

{$mode objfpc}{$H+}

interface

uses ai_official_catalog;

type
  ICatalogUpdateTask = interface
    ['{9FA9CE03-D8B4-47B0-AD1F-20CE8CBE8A15}']
    function Finished: Boolean;
    function Status: TCatalogUpdateStatus;
  end;

resourcestring
  SCUpdateOfficial = 'Update catalog';
  SCUpdateOfficialHint = 'Check the public iBiblia repository for all providers. No API key, account details or personal results are sent.';
  SCUpdatingOfficial = 'Checking the official catalog on GitHub…';
  SCUpdatedOfficial = 'Official catalog updated. Personal and imported results are unchanged.';
  SCCurrentOfficial = 'The official catalog is up to date.';
  SCUnavailableOfficial = 'No official evaluations have been published yet. Local results are unchanged.';
  SCIncompatibleOfficial = 'The published catalog has no results for this test and prompt version. Local results are unchanged.';
  SCInvalidOfficial = 'The downloaded catalog is invalid. Local results are unchanged.';
  SCOlderOfficial = 'The local catalog contains more recent evaluations. The local copy was kept.';
  SCFailedOfficial = 'Could not reach the catalog on GitHub. Check your connection and try again. Local results are unchanged.';
  SCWriteOfficial = 'Could not save the catalog. Check disk space and permissions. Local results are unchanged.';

function CatalogUpdateMessage(Status: TCatalogUpdateStatus): string;
function CatalogUpdateSuccess(Status: TCatalogUpdateStatus): Boolean;
// Main thread only. Closing a dialog detaches it without cancelling the user request.
function StartCatalogUpdate: ICatalogUpdateTask;
{$IFDEF FPCUNIT}
function StartTestCatalogUpdate(const BundledFile, CacheFile: string;
  Fetch: TCatalogFetch): ICatalogUpdateTask;
{$ENDIF}

implementation

uses Classes, SysUtils, ai_recommendation_sources;

type
  TUpdateResult = class(TInterfacedObject, ICatalogUpdateTask)
  private
    FDone: LongInt;
    FStatus: TCatalogUpdateStatus;
  public
    function Finished: Boolean;
    function Status: TCatalogUpdateStatus;
  end;

  TUpdateWorker = class(TThread)
  private
    FBundled, FCache: string;
    FFetch: TCatalogFetch;
    FResult: TUpdateResult;
    FLifetime: ICatalogUpdateTask;
  protected
    procedure Execute; override;
  end;

var
  ActiveUpdate: ICatalogUpdateTask;

function CatalogUpdateMessage(Status: TCatalogUpdateStatus): string;
begin
  case Status of
    cusUpdated: Result := SCUpdatedOfficial;
    cusCurrent: Result := SCCurrentOfficial;
    cusUnavailable: Result := SCUnavailableOfficial;
    cusIncompatible: Result := SCIncompatibleOfficial;
    cusInvalid: Result := SCInvalidOfficial;
    cusOlder: Result := SCOlderOfficial;
    cusWriteError: Result := SCWriteOfficial;
    else Result := SCFailedOfficial;
  end;
end;

function CatalogUpdateSuccess(Status: TCatalogUpdateStatus): Boolean;
begin
  Result := Status in [cusUpdated, cusCurrent];
end;

function TUpdateResult.Finished: Boolean;
begin
  Result := InterlockedCompareExchange(FDone, 0, 0) <> 0;
end;

function TUpdateResult.Status: TCatalogUpdateStatus;
begin
  if not Finished then raise EInvalidOperation.Create('Catalog request is still running');
  Result := FStatus;
end;

procedure TUpdateWorker.Execute;
begin
  try
    FResult.FStatus := RefreshOfficialCatalog(FBundled, FCache, FFetch);
  except
    on Exception do FResult.FStatus := cusNetworkError;
  end;
  InterlockedExchange(FResult.FDone, 1);
end;

function BeginUpdate(const BundledFile, CacheFile: string; Fetch: TCatalogFetch): ICatalogUpdateTask;
var Worker: TUpdateWorker;
begin
  if Assigned(ActiveUpdate) and not ActiveUpdate.Finished then Exit(ActiveUpdate);
  Worker := TUpdateWorker.Create(True);
  try
    Worker.FBundled := BundledFile;
    Worker.FCache := CacheFile;
    Worker.FFetch := Fetch;
    Worker.FResult := TUpdateResult.Create;
    Worker.FLifetime := Worker.FResult;
    Result := Worker.FLifetime;
    Worker.FreeOnTerminate := True;
    Worker.Start;
    ActiveUpdate := Result;
  except
    Worker.Free;
    raise;
  end;
end;

function StartCatalogUpdate: ICatalogUpdateTask;
begin
  Result := BeginUpdate(BundledEvaluationCatalog, CachedEvaluationCatalog, nil);
end;

{$IFDEF FPCUNIT}
function StartTestCatalogUpdate(const BundledFile, CacheFile: string;
  Fetch: TCatalogFetch): ICatalogUpdateTask;
begin
  Result := BeginUpdate(BundledFile, CacheFile, Fetch);
end;
{$ENDIF}

end.
