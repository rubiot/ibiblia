unit ai_official_catalog;

{$mode objfpc}{$H+}

interface

uses ai_evaluation_runs;

const
  OfficialCatalogURL = 'https://raw.githubusercontent.com/rubiot/ibiblia/master/iBiblia.evaluations.json';

type
  TCatalogUpdateStatus = (cusUpdated, cusCurrent, cusUnavailable, cusIncompatible,
    cusInvalid, cusOlder, cusNetworkError, cusWriteError);
  TCatalogFetch = function(const URL: string): string;

// Returns the selected path and its validated snapshot, or an empty path on failure.
function LoadOfficialCatalog(const BundledFile, CacheFile: string;
  out Runs: TCatalogRuns): string;
// Run on a worker. A public catalog request never uses provider credentials.
function RefreshOfficialCatalog(const BundledFile, CacheFile: string;
  Fetch: TCatalogFetch = nil): TCatalogUpdateStatus;

implementation

uses
  Classes, SysUtils, ai_provider_http, ai_association_ranking,
  ai_evaluation_catalog, export_file_staging;

const
  MaxCatalogBytes = 8 * 1024 * 1024;

var
  PublishLock: TRTLCriticalSection;

function LatestCompatibleRun(const Runs: TCatalogRuns): TDateTime;
var I: Integer;
begin
  Result := 0;
  for I := 0 to High(Runs) do
    if (Runs[I].BenchmarkVersion = CurrentBenchmarkVersion) and
       (Runs[I].PromptVersion = CurrentPromptVersion) and
       (Runs[I].EvaluatedUTC > Result) then Result := Runs[I].EvaluatedUTC;
end;

function SelectCatalog(const BundledFile, CacheFile: string;
  out Current: TCatalogRuns; out Latest: TDateTime): string;
var Cached: TCatalogRuns; CachedDate: TDateTime;
begin
  Result := '';
  Latest := 0;
  Current := nil;
  if FileExists(BundledFile) and LoadCatalog(BundledFile, Current) then
  begin
    Result := BundledFile;
    Latest := LatestCompatibleRun(Current);
  end;
  if (CacheFile = '') or not FileExists(CacheFile) or not LoadCatalog(CacheFile, Cached) then Exit;
  CachedDate := LatestCompatibleRun(Cached);
  // A corrected publication can have the same evaluation dates as the bundle.
  if (CachedDate > 0) and (CachedDate >= Latest) then
  begin
    Result := CacheFile;
    Latest := CachedDate;
    Current := Cached;
  end;
end;

function LoadOfficialCatalog(const BundledFile, CacheFile: string;
  out Runs: TCatalogRuns): string;
var Latest: TDateTime;
begin
  Result := SelectCatalog(BundledFile, CacheFile, Runs, Latest);
end;

function SameContents(const A, B: TCatalogRuns): Boolean;
var I: Integer;
begin
  // LoadCatalog orders and deduplicates the runs independently of JSON formatting.
  if Length(A) <> Length(B) then Exit(False);
  for I := 0 to High(A) do
    if not SameCatalogRun(A[I], B[I]) then Exit(False);
  Result := True;
end;

function RefreshOfficialCatalog(const BundledFile, CacheFile: string;
  Fetch: TCatalogFetch): TCatalogUpdateStatus;
var
  Data, Folder: string;
  Stage: TExportFileStaging;
  Stream: TFileStream;
  Incoming, Current: TCatalogRuns;
  Newest, Latest: TDateTime;
begin
  try
    if Assigned(Fetch) then Data := Fetch(OfficialCatalogURL)
    else Data := ProviderRequest(OfficialCatalogURL, 'GET', '', '', False, 15000, MaxCatalogBytes);
  except
    on E: EAIProviderHTTPError do
      if E.StatusCode = 404 then Exit(cusUnavailable) else Exit(cusNetworkError);
    on EStreamError do Exit(cusInvalid);
    on Exception do Exit(cusNetworkError);
  end;
  if (Length(Data) < 2) or (Length(Data) > MaxCatalogBytes) then Exit(cusInvalid);

  try
    if (Trim(CacheFile) = '') or
       SameFileName(ExpandFileName(BundledFile), ExpandFileName(CacheFile)) then Exit(cusWriteError);
    Folder := ExtractFileDir(ExpandFileName(CacheFile));
    if not ForceDirectories(Folder) then Exit(cusWriteError);
    Stage := TExportFileStaging.Create(CacheFile);
    try
      Stream := TFileStream.Create(Stage.StagingFileName, fmCreate);
      try
        Stream.WriteBuffer(Data[1], Length(Data));
      finally
        Stream.Free;
      end;
      if not LoadCatalog(Stage.StagingFileName, Incoming) then Exit(cusInvalid);
      if Length(Incoming) = 0 then Exit(cusUnavailable);
      Newest := LatestCompatibleRun(Incoming);
      if Newest = 0 then Exit(cusIncompatible);

      // A previous dialog's request may finish after a newer one. Recheck the
      // active file immediately before publishing, without locking during HTTP.
      EnterCriticalSection(PublishLock);
      try
        SelectCatalog(BundledFile, CacheFile, Current, Latest);
        if Newest < Latest then Exit(cusOlder);
        if SameContents(Incoming, Current) then Exit(cusCurrent);
        Stage.Publish;
        Result := cusUpdated;
      finally
        LeaveCriticalSection(PublishLock);
      end;
    finally
      Stage.Free;
    end;
  except
    on Exception do Result := cusWriteError;
  end;
end;

initialization
  InitCriticalSection(PublishLock);
finalization
  DoneCriticalSection(PublishLock);
end.
