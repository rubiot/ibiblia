unit ai_chatgpt_vault_test;

{$mode objfpc}{$H+}

interface

uses Classes, SysUtils, fpcunit, testregistry, ai_chatgpt_vault;

type
  TChatGPTVaultTests = class(TTestCase)
  private
    FDirectory: string;
    FVault: TChatGPTVault;
    procedure ExpectInvalidSnapshot;
    procedure ExpectWriteFailure(const Data: string);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure MissingSnapshotIsEmptyAndWritesRequireLock;
    procedure ProtectedRoundTripSupportsLongAndBinaryData;
    procedure CorruptAndUnprotectedSnapshotsAreRejected;
    procedure LockTimeoutDoesNotBlockSnapshotReaders;
    procedure SharedVaultSerializesWorkerThreads;
    procedure DistinctDirectoriesAndDestructorRelease;
    procedure FailedRotationPreservesOldData;
    procedure RotationWhileOldSnapshotIsOpen;
  end;

implementation

uses ai_chatgpt_crypto{$IFDEF MSWINDOWS}, Windows{$ENDIF};

function TestDirectory: string;
var Base, Parent: string; ID: TGUID;
begin
  Base := ExtractFileDir(ExpandFileName(ParamStr(0)));
  while not FileExists(IncludeTrailingPathDelimiter(Base) + 'iBiblia.lpi') do
  begin
    Parent := ExtractFileDir(Base);
    if (Parent = Base) or (Parent = '') then raise Exception.Create('Run vault tests from the source tree.');
    Base := Parent;
  end;
  if CreateGUID(ID) <> 0 then raise Exception.Create('Test GUID not available');
  Result := IncludeTrailingPathDelimiter(Base) + 'outputs' + PathDelim +
    'byos2-vault' + PathDelim + 'vault-' + GUIDToString(ID);
end;

procedure TChatGPTVaultTests.SetUp;
begin
  inherited SetUp;
  FDirectory := TestDirectory;
  FVault := TChatGPTVault.Create(FDirectory);
end;

procedure TChatGPTVaultTests.TearDown;
var Path: string;
begin
  Path := FVault.FileName;
  FreeAndNil(FVault);
  if FileExists(Path) then SysUtils.DeleteFile(Path);
  if FileExists(Path+'.lock') then SysUtils.DeleteFile(Path+'.lock');
  if DirectoryExists(FDirectory) then RemoveDir(FDirectory);
  inherited TearDown;
end;

function RawFile(const Path: string): string;
var Stream: TFileStream;
begin
  Stream := TFileStream.Create(Path, fmOpenRead or fmShareDenyNone);
  try
    SetLength(Result, Stream.Size);
    if Result <> '' then Stream.ReadBuffer(Result[1], Length(Result));
  finally
    Stream.Free;
  end;
end;

procedure SetRawFile(const Path, Data: string);
var Stream: TFileStream;
begin
  Stream := TFileStream.Create(Path, fmCreate);
  try
    if Data <> '' then Stream.WriteBuffer(Data[1], Length(Data));
  finally
    Stream.Free;
  end;
end;

procedure TChatGPTVaultTests.ExpectInvalidSnapshot;
begin
  try
    FVault.Read;
    Fail('Invalid snapshot accepted');
  except
    on E: EChatGPTVault do AssertEquals(0, Pos('sensitive-test-data', E.Message));
  end;
end;

procedure TChatGPTVaultTests.ExpectWriteFailure(const Data: string);
begin
  try
    FVault.Write(Data);
    Fail('Unexpected vault write');
  except
    on E: EChatGPTVault do AssertEquals(0, Pos('sensitive-test-data', E.Message));
  end;
end;

procedure TChatGPTVaultTests.MissingSnapshotIsEmptyAndWritesRequireLock;
begin
  AssertEquals('', FVault.Read);
  AssertFalse(DirectoryExists(FDirectory));
  ExpectWriteFailure('sensitive-test-data');
  FVault.Lock;
  try
    ExpectWriteFailure('');
    AssertEquals('', FVault.Read);
    FVault.Write('first');
  finally
    FVault.Unlock;
  end;
  ExpectWriteFailure('sensitive-test-data');
  AssertEquals('first', FVault.Read);
end;

procedure TChatGPTVaultTests.ProtectedRoundTripSupportsLongAndBinaryData;
var Data, OldFile: string;
begin
  Data := 'sensitive-test-data' + #0#128#255 + StringOfChar('Q', 65536);
  FVault.Lock;
  try
    FVault.Write(Data);
    OldFile := RawFile(FVault.FileName);
    AssertEquals(0, Pos('sensitive-test-data', OldFile));
    AssertTrue(Data = FVault.Read);
    FVault.Write(Data);
    AssertTrue(OldFile <> RawFile(FVault.FileName));
  finally
    FVault.Unlock;
  end;
  AssertTrue(Data = FVault.Read);
end;

procedure TChatGPTVaultTests.CorruptAndUnprotectedSnapshotsAreRejected;
var Raw: string;
begin
  FVault.Lock;
  try
    FVault.Write('sensitive-test-data');
    Raw := RawFile(FVault.FileName);
    SetRawFile(FVault.FileName, Raw + 'x');
    ExpectInvalidSnapshot;
    SetRawFile(FVault.FileName, Copy(Raw, 1, Length(Raw)-1));
    ExpectInvalidSnapshot;
    Raw := StringOfChar('x', 180);
    SetRawFile(FVault.FileName, ChatGPTChallenge(Raw) + Raw);
    ExpectInvalidSnapshot;
    SetRawFile(FVault.FileName, '');
    ExpectInvalidSnapshot;
  finally
    FVault.Unlock;
  end;
end;

procedure TChatGPTVaultTests.LockTimeoutDoesNotBlockSnapshotReaders;
var Second: TChatGPTVault;
begin
  Second := TChatGPTVault.Create(FDirectory);
  try
    FVault.Lock;
    try
      FVault.Write('original');
      try
        Second.Lock(50);
        Fail('Competing writers acquired the same lock');
      except
        on E: EChatGPTVaultBusy do ;
      end;
      AssertEquals('original', Second.Read);
      FVault.Write('renewed');
      AssertEquals('renewed', Second.Read);
    finally
      FVault.Unlock;
    end;
    Second.Lock(0);
    Second.Write('next');
    Second.Unlock;
    AssertEquals('next', FVault.Read);
  finally
    Second.Free;
  end;
end;

type
  TVaultWriter = class(TThread)
  public
    Vault: TChatGPTVault;
    Waiting: LongInt;
    ForeignWriteDenied, Written: Boolean;
    procedure Execute; override;
  end;

procedure TVaultWriter.Execute;
begin
  try
    Vault.Write('unauthorized');
  except
    on E: EChatGPTVault do ForeignWriteDenied := True;
  end;
  InterlockedExchange(Waiting, 1);
  Vault.Lock(2000);
  try
    if Vault.Read = 'first' then
    begin
      Vault.Write('second');
      Written := True;
    end;
  finally
    Vault.Unlock;
  end;
end;

procedure TChatGPTVaultTests.SharedVaultSerializesWorkerThreads;
var Worker: TVaultWriter; StartTime: QWord;
begin
  Worker := TVaultWriter.Create(True);
  try
    Worker.Vault := FVault;
    FVault.Lock;
    try
      FVault.Write('first');
      Worker.Start;
      StartTime := GetTickCount64;
      while (InterlockedCompareExchange(Worker.Waiting, 0, 0) = 0) and
        (GetTickCount64 - StartTime < 2000) do Sleep(1);
      AssertEquals(1, Worker.Waiting);
      Sleep(30);
    finally
      FVault.Unlock;
    end;
    Worker.WaitFor;
    AssertTrue(Worker.ForeignWriteDenied);
    AssertTrue(Worker.Written);
    AssertEquals('second', FVault.Read);
  finally
    Worker.Free;
  end;
end;

procedure TChatGPTVaultTests.DistinctDirectoriesAndDestructorRelease;
var Other: TChatGPTVault; Path: string;
begin
  Other := TChatGPTVault.Create(FDirectory + PathDelim + 'another');
  Path := Other.FileName;
  try
    FVault.Lock;
    Other.Lock(0);
    FreeAndNil(Other);
    Other := TChatGPTVault.Create(ExtractFileDir(Path));
    Other.Lock(0);
  finally
    Other.Free;
    FVault.Unlock;
    SysUtils.DeleteFile(Path+'.lock');
    RemoveDir(ExtractFileDir(Path));
  end;
end;

procedure TChatGPTVaultTests.FailedRotationPreservesOldData;
var Stream: TFileStream; Search: TSearchRec;
begin
  FVault.Lock;
  try
    FVault.Write('original');
    Stream := TFileStream.Create(FVault.FileName, fmOpenRead or fmShareExclusive);
    try
      ExpectWriteFailure('sensitive-test-data');
    finally
      Stream.Free;
    end;
    AssertEquals('original', FVault.Read);
    if FindFirst(FVault.FileName + '.*.tmp', faAnyFile, Search) = 0 then
    begin
      SysUtils.FindClose(Search);
      Fail('A failed rotation left a temporary file behind');
    end;
  finally
    FVault.Unlock;
  end;
end;

procedure TChatGPTVaultTests.RotationWhileOldSnapshotIsOpen;
{$IFDEF MSWINDOWS}
var Handle: THandle; OldFile, Snapshot: string; N: DWORD;
begin
  FVault.Lock;
  try
    FVault.Write('original');
    OldFile := RawFile(FVault.FileName);
    Handle := CreateFileW(PWideChar(UTF8Decode(FVault.FileName)), GENERIC_READ,
      FILE_SHARE_READ or FILE_SHARE_DELETE, nil, OPEN_EXISTING, FILE_ATTRIBUTE_NORMAL, 0);
    AssertTrue(Handle <> INVALID_HANDLE_VALUE);
    try
      FVault.Write('renewed');
      AssertEquals('renewed', FVault.Read);
      SetLength(Snapshot, Length(OldFile));
      AssertTrue(ReadFile(Handle, Snapshot[1], Length(Snapshot), N, nil));
      AssertTrue(N = Length(Snapshot));
      AssertTrue(OldFile = Snapshot);
    finally
      CloseHandle(Handle);
    end;
  finally
    FVault.Unlock;
  end;
{$ELSE}
begin
{$ENDIF}
end;

initialization
  {$IFDEF MSWINDOWS}
  RegisterTest(TChatGPTVaultTests);
  {$ENDIF}
end.
