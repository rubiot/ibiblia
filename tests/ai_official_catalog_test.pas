unit ai_official_catalog_test;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, ai_evaluation_runs, ai_official_catalog;

type
  TOfficialCatalogTests = class(TTestCase)
  private
    FFolder, FBundled, FCache, FRemote: string;
    function Sample(Day: Integer; Score: Integer = 90): TCatalogRun;
    procedure WriteSample(const Path: string; const Samples: array of TCatalogRun);
    procedure ExpectRefresh(Status: TCatalogUpdateStatus);
    procedure ExpectPreserved(Status: TCatalogUpdateStatus);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure InstallsPublicCatalogAndSkipsEquivalentUpdates;
    procedure LoadsMaximumRunCountWithoutTruncation;
    procedure PrefersNewestCompatibleLocalPublication;
    procedure IgnoresBrokenEmptyAndIncompatibleCache;
    procedure AcceptsCorrectionsAtSameTimestamp;
    procedure RejectsDowngradeAgainstEitherLocalFile;
    procedure ChecksVersionsBeforeComparingDates;
    procedure InvalidDownloadsLeaveGoodCopyIntact;
    procedure UnpublishedCatalogAndNetworkFailuresPreserveCache;
    procedure PublishFailureDoesNotDamageExistingFiles;
  end;

implementation

uses
  ai_association_ranking, ai_evaluation_catalog, ai_provider_http;

var
  RequestURL, Response: string;
  RequestCount, ErrorCode: Integer;

function FakeFetch(const URL: string): string;
begin
  Inc(RequestCount);
  RequestURL := URL;
  case ErrorCode of
    -1: raise Exception.Create('Offline');
    -2: raise EStreamError.Create('Response exceeds limit');
  end;
  if ErrorCode > 0 then raise EAIProviderHTTPError.CreateStatus(ErrorCode, 'HTTP %d');
  Result := Response;
end;

function OfficialCatalogPath(const BundledFile, CacheFile: string): string;
var Runs: TCatalogRuns;
begin
  Result := LoadOfficialCatalog(BundledFile, CacheFile, Runs);
end;

function Bytes(const Path: string): string;
var Stream: TFileStream;
begin
  Result := '';
  Stream := TFileStream.Create(Path, fmOpenRead or fmShareDenyWrite);
  try
    SetLength(Result, Stream.Size);
    if Result <> '' then Stream.ReadBuffer(Result[1], Length(Result));
  finally
    Stream.Free;
  end;
end;

procedure TOfficialCatalogTests.SetUp;
var ID: TGUID;
begin
  inherited SetUp;
  AssertEquals(0, CreateGUID(ID));
  FFolder := ExtractFilePath(ParamStr(0)) + 'official-' + GUIDToString(ID);
  AssertTrue(CreateDir(FFolder));
  FBundled := FFolder + PathDelim + 'bundle.json';
  FCache := FFolder + PathDelim + 'cache' + PathDelim + 'official.json';
  FRemote := FFolder + PathDelim + 'repository.json';
  ErrorCode := 0;
  Response := '';
end;

procedure TOfficialCatalogTests.TearDown;
begin
  Response := '';
  if FFolder <> '' then
  begin
    DeleteFile(FCache);
    DeleteFile(FBundled);
    DeleteFile(FRemote);
    if DirectoryExists(ExtractFileDir(FCache)) then
      AssertTrue('No staging files left', RemoveDir(ExtractFileDir(FCache)));
    AssertTrue(RemoveDir(FFolder));
  end;
  inherited TearDown;
end;

function TOfficialCatalogTests.Sample(Day: Integer; Score: Integer): TCatalogRun;
begin
  Result := Default(TCatalogRun);
  Result.Provider := 'OpenAI';
  Result.Model := 'fixture';
  Result.Effort := 'default';
  Result.BenchmarkVersion := CurrentBenchmarkVersion;
  Result.PromptVersion := CurrentPromptVersion;
  Result.EvaluatedUTC := EncodeDate(2026, 10, Day);
  Result.State := esApproved;
  Result.Points := Score;
  Result.Calls := 10;
  Result.DurationMS := 6000;
  Result.MedianMS := 600;
  Result.InputTokens := 4000;
  Result.OutputTokens := 200;
  Result.TotalTokens := 4200;
end;

procedure TOfficialCatalogTests.WriteSample(const Path: string;
  const Samples: array of TCatalogRun);
var Rows: TCatalogRuns; I: Integer;
begin
  AssertTrue(ForceDirectories(ExtractFileDir(Path)));
  Rows := nil;
  SetLength(Rows, Length(Samples));
  for I := 0 to High(Samples) do Rows[I] := Samples[I];
  AssertTrue(SaveCatalog(Path, Rows));
  if Path = FRemote then Response := Bytes(Path);
end;

procedure TOfficialCatalogTests.ExpectRefresh(Status: TCatalogUpdateStatus);
begin
  RequestCount := 0;
  RequestURL := '';
  AssertEquals(Ord(Status), Ord(RefreshOfficialCatalog(FBundled, FCache, @FakeFetch)));
  AssertEquals(1, RequestCount);
  AssertEquals('https://raw.githubusercontent.com/rubiot/ibiblia/master/iBiblia.evaluations.json',
    RequestURL);
end;

procedure TOfficialCatalogTests.ExpectPreserved(Status: TCatalogUpdateStatus);
var Original: string;
begin
  Original := Bytes(FCache);
  ExpectRefresh(Status);
  AssertEquals(Original, Bytes(FCache));
end;

procedure TOfficialCatalogTests.InstallsPublicCatalogAndSkipsEquivalentUpdates;
var Original: string;
begin
  WriteSample(FBundled, [Sample(1)]);
  Original := Bytes(FBundled);
  AssertEquals(FBundled, OfficialCatalogPath(FBundled, FCache));
  WriteSample(FRemote, [Sample(1)]);
  ExpectRefresh(cusCurrent);
  AssertFalse(FileExists(FCache));
  WriteSample(FRemote, [Sample(1), Sample(2)]);
  ExpectRefresh(cusUpdated);
  AssertEquals(Response, Bytes(FCache));
  AssertEquals(FCache, OfficialCatalogPath(FBundled, FCache));
  Response := Response + #10;
  ExpectPreserved(cusCurrent);
  AssertEquals(Original, Bytes(FBundled));
end;

procedure TOfficialCatalogTests.LoadsMaximumRunCountWithoutTruncation;
var Rows, Snapshot: TCatalogRuns; I: Integer;
begin
  Rows := nil;
  SetLength(Rows, 10000);
  for I := 0 to High(Rows) do
  begin
    Rows[I] := Sample(2);
    Rows[I].EvaluatedUTC := Rows[I].EvaluatedUTC + I / SecsPerDay;
  end;
  WriteSample(FBundled, [Sample(1)]);
  WriteSample(FRemote, Rows);
  ExpectRefresh(cusUpdated);
  AssertEquals(FCache, LoadOfficialCatalog(FBundled, FCache, Snapshot));
  AssertEquals(Length(Rows), Length(Snapshot));
  AssertTrue(SameCatalogRun(Rows[0], Snapshot[0]));
  AssertTrue(SameCatalogRun(Rows[High(Rows)], Snapshot[High(Snapshot)]));
end;

procedure TOfficialCatalogTests.PrefersNewestCompatibleLocalPublication;
var OldVersion: TCatalogRun;
begin
  WriteSample(FCache, [Sample(4)]);
  AssertEquals(FCache, OfficialCatalogPath(FBundled, FCache));
  WriteSample(FBundled, [Sample(5)]);
  AssertEquals(FBundled, OfficialCatalogPath(FBundled, FCache));
  OldVersion := Sample(20);
  Inc(OldVersion.PromptVersion);
  WriteSample(FCache, [Sample(4), OldVersion]);
  AssertEquals(FBundled, OfficialCatalogPath(FBundled, FCache));
  WriteSample(FCache, [Sample(6), OldVersion]);
  AssertEquals(FCache, OfficialCatalogPath(FBundled, FCache));
end;

procedure TOfficialCatalogTests.IgnoresBrokenEmptyAndIncompatibleCache;
var OldVersion: TCatalogRun; Stream: TFileStream;
begin
  WriteSample(FBundled, [Sample(5)]);
  WriteSample(FCache, []);
  AssertEquals(FBundled, OfficialCatalogPath(FBundled, FCache));
  OldVersion := Sample(9);
  Inc(OldVersion.BenchmarkVersion);
  WriteSample(FCache, [OldVersion]);
  AssertEquals(FBundled, OfficialCatalogPath(FBundled, FCache));
  Stream := TFileStream.Create(FCache, fmCreate);
  Stream.Free;
  AssertEquals(FBundled, OfficialCatalogPath(FBundled, FCache));
  WriteSample(FRemote, [Sample(6)]);
  ExpectRefresh(cusUpdated);
  AssertEquals(FCache, OfficialCatalogPath(FBundled, FCache));
end;

procedure TOfficialCatalogTests.AcceptsCorrectionsAtSameTimestamp;
begin
  WriteSample(FBundled, [Sample(7)]);
  WriteSample(FRemote, [Sample(7, 95)]);
  ExpectRefresh(cusUpdated);
  AssertEquals(FCache, OfficialCatalogPath(FBundled, FCache));
  AssertEquals(Response, Bytes(FCache));
  WriteSample(FRemote, [Sample(7, 88)]);
  ExpectRefresh(cusUpdated);
  AssertEquals(Response, Bytes(FCache));
end;

procedure TOfficialCatalogTests.RejectsDowngradeAgainstEitherLocalFile;
begin
  WriteSample(FBundled, [Sample(4)]);
  WriteSample(FCache, [Sample(9)]);
  WriteSample(FRemote, [Sample(8)]);
  ExpectPreserved(cusOlder);
  WriteSample(FBundled, [Sample(11)]);
  WriteSample(FRemote, [Sample(10)]);
  ExpectPreserved(cusOlder);
  AssertEquals(FBundled, OfficialCatalogPath(FBundled, FCache));
end;

procedure TOfficialCatalogTests.ChecksVersionsBeforeComparingDates;
var DifferentTest, DifferentPrompt: TCatalogRun;
begin
  WriteSample(FCache, [Sample(8)]);
  DifferentTest := Sample(11);
  Inc(DifferentTest.BenchmarkVersion);
  DifferentPrompt := Sample(12);
  Inc(DifferentPrompt.PromptVersion);
  WriteSample(FRemote, [DifferentTest, DifferentPrompt]);
  ExpectPreserved(cusIncompatible);
  WriteSample(FRemote, [Sample(7), DifferentTest, DifferentPrompt]);
  ExpectPreserved(cusOlder);
  WriteSample(FRemote, [Sample(9), DifferentTest, DifferentPrompt]);
  ExpectRefresh(cusUpdated);
  AssertEquals(Response, Bytes(FCache));
end;

procedure TOfficialCatalogTests.InvalidDownloadsLeaveGoodCopyIntact;
begin
  WriteSample(FCache, [Sample(1)]);
  Response := '<html>Unexpected response</html>';
  ExpectPreserved(cusInvalid);
  WriteSample(FRemote, [Sample(2)]);
  Response := Copy(Response, 1, Length(Response) - 3);
  ExpectPreserved(cusInvalid);
  Response := '{"schema":1,"runs":[],"credentials":"unexpected"}';
  ExpectPreserved(cusInvalid);
  Response := StringOfChar(' ', 8 * 1024 * 1024 + 1);
  ExpectPreserved(cusInvalid);
  ErrorCode := -2;
  ExpectPreserved(cusInvalid);
end;

procedure TOfficialCatalogTests.UnpublishedCatalogAndNetworkFailuresPreserveCache;
begin
  WriteSample(FCache, [Sample(1)]);
  WriteSample(FRemote, []);
  ExpectPreserved(cusUnavailable);
  ErrorCode := 404;
  ExpectPreserved(cusUnavailable);
  ErrorCode := 503;
  ExpectPreserved(cusNetworkError);
  ErrorCode := -1;
  ExpectPreserved(cusNetworkError);
end;

procedure TOfficialCatalogTests.PublishFailureDoesNotDamageExistingFiles;
var Original: string;
  {$IFDEF WINDOWS}Lock: TFileStream;{$ENDIF}
begin
  WriteSample(FBundled, [Sample(1)]);
  WriteSample(FCache, [Sample(2)]);
  WriteSample(FRemote, [Sample(3)]);
  Original := Bytes(FBundled);
  AssertEquals(Ord(cusWriteError), Ord(RefreshOfficialCatalog(FBundled, FBundled, @FakeFetch)));
  AssertEquals(Original, Bytes(FBundled));
  AssertEquals(Ord(cusWriteError), Ord(RefreshOfficialCatalog(FBundled, FFolder, @FakeFetch)));
  {$IFDEF WINDOWS}
  Lock := TFileStream.Create(FCache, fmOpenRead or fmShareDenyWrite);
  try
    ExpectPreserved(cusWriteError);
  finally
    Lock.Free;
  end;
  {$ENDIF}
  ExpectRefresh(cusUpdated);
end;

initialization
  RegisterTest(TOfficialCatalogTests);

end.
