unit ai_chatgpt_vault;

{$mode objfpc}{$H+}

interface

uses SysUtils;

type
  EChatGPTVault = class(Exception);
  EChatGPTVaultBusy = class(EChatGPTVault);

  TChatGPTVault = class
  private
    FFileName: string;
    FLock: THandle;
    FLockOwner: TThreadID;
  public
    constructor Create(const DirectoryName: string = '');
    destructor Destroy; override;
    procedure Lock; overload;
    procedure Lock(TimeoutMS: Cardinal); overload;
    procedure Unlock;
    function Read: string;
    procedure Write(const Data: string);
    property FileName: string read FFileName;
  end;

implementation

{$IFDEF MSWINDOWS}
uses Windows, ai_chatgpt_crypto;
{$ENDIF}

resourcestring
  SVaultUnavailable = 'The protected ChatGPT session storage is unavailable for this Windows user.';
  SVaultBusy = 'Another operation is updating the ChatGPT session. Try again shortly.';
  SVaultRead = 'Could not verify the saved ChatGPT session. Sign in again.';
  SVaultWrite = 'Could not save the protected ChatGPT session.';
  SVaultLock = 'ChatGPT session changes require an exclusive lock.';

{$IFDEF MSWINDOWS}
const
  LocalAppDataID: TGUID = '{F1B32785-6FBA-4FCF-9D55-7B8E7F157091}';
  CRYPTPROTECT_UI_FORBIDDEN = 1;
  FILE_FLAG_OPEN_REPARSE_POINT = $00200000;
  MOVEFILE_WRITE_THROUGH = $8;
  FileRenameInfoEx = 22;
  FILE_RENAME_REPLACE_IF_EXISTS = 1;
  FILE_RENAME_POSIX_SEMANTICS = 2;
  DELETE_ACCESS = $10000;
  MaxBlobBytes = 16 * 1024 * 1024;
  DigestBytes = 43; // SHA-256, unpadded base64url

{$push}
{$packrecords c}
type
  TDataBlob = record
    Size: DWORD;
    Bytes: PByte;
  end;
  PRenameInfo = ^TRenameInfo;
  TRenameInfo = record
    Flags: DWORD;
    RootDirectory: THandle;
    FileNameLength: DWORD;
    FileName: array[0..0] of WideChar;
  end;
{$pop}

function SHGetKnownFolderPath(const FolderID: TGUID; Flags: DWORD; Token: THandle;
  out Path: PWideChar): HRESULT; stdcall; external 'shell32.dll';
procedure CoTaskMemFree(Data: Pointer); stdcall; external 'ole32.dll';
function SetFileInformationByHandle(Handle: THandle; InfoClass: DWORD; Info: Pointer;
  Size: DWORD): BOOL; stdcall; external 'kernel32.dll';
function CryptProtectData(var Input: TDataBlob; Description: PWideChar;
  var Entropy: TDataBlob; Reserved, Prompt: Pointer; Flags: DWORD;
  out Output: TDataBlob): BOOL; stdcall; external 'crypt32.dll';
function CryptUnprotectData(var Input: TDataBlob; Description: PPWideChar;
  var Entropy: TDataBlob; Reserved, Prompt: Pointer; Flags: DWORD;
  out Output: TDataBlob): BOOL; stdcall; external 'crypt32.dll';

function LocalVaultPath: string;
var Path: PWideChar;
begin
  Path := nil;
  try
    if (SHGetKnownFolderPath(LocalAppDataID, 0, 0, Path) < 0) or
      (Path = nil) or (Path^ = #0) then raise EChatGPTVault.Create(SVaultUnavailable);
    Result := UTF8Encode(UnicodeString(Path)) + '\iBiblia\ChatGPT';
  finally
    CoTaskMemFree(Path);
  end;
end;

// Refuse links or redirection, including in parent directories. Reading a
// missing snapshot must not create files or require write access.
function CheckDirectory(const Directory: string; CreateMissing: Boolean): Boolean;
var
  Path, Part: UnicodeString;
  Attr, Err: DWORD;
  I: Integer;
begin
  Path := UTF8Decode(Directory);
  if (Length(Path) < 4) or (Copy(Path, 2, 2) <> ':\') or (Pos(#0, Path) <> 0) or
    (GetDriveTypeW(PWideChar(Copy(Path, 1, 3))) <> DRIVE_FIXED) then
    raise EChatGPTVault.Create(SVaultUnavailable);
  for I := 4 to Length(Path)+1 do
    if (I > Length(Path)) or (Path[I] = '\') then
    begin
      Part := Copy(Path, 1, I-1);
      Attr := GetFileAttributesW(PWideChar(Part));
      if Attr = INVALID_FILE_ATTRIBUTES then
      begin
        Err := GetLastError;
        if not (Err in [ERROR_PATH_NOT_FOUND, ERROR_FILE_NOT_FOUND]) then
          raise EChatGPTVault.Create(SVaultUnavailable);
        if not CreateMissing then Exit(False);
        if not CreateDirectoryW(PWideChar(Part), nil) and
          (GetLastError <> ERROR_ALREADY_EXISTS) then raise EChatGPTVault.Create(SVaultUnavailable);
        Attr := GetFileAttributesW(PWideChar(Part));
      end;
      if (Attr and (FILE_ATTRIBUTE_REPARSE_POINT or FILE_ATTRIBUTE_DIRECTORY)) <>
        FILE_ATTRIBUTE_DIRECTORY then raise EChatGPTVault.Create(SVaultUnavailable);
    end;
  Result := True;
end;

function Transform(const Data: string; Protect: Boolean): string;
const
  Purpose: string = 'iBiblia.ChatGPT.Vault.v1';
var
  Input, Output, Entropy: TDataBlob;
  Success: BOOL;
begin
  Input.Size := Length(Data);
  Input.Bytes := PByte(Pointer(Data));
  Entropy.Size := Length(Purpose);
  Entropy.Bytes := PByte(Pointer(Purpose));
  Output := Default(TDataBlob);
  try
    // DPAPI defaults to the calling Windows user. Never request machine scope.
    if Protect then
      Success := CryptProtectData(Input, nil, Entropy, nil, nil, CRYPTPROTECT_UI_FORBIDDEN, Output)
    else
      Success := CryptUnprotectData(Input, nil, Entropy, nil, nil, CRYPTPROTECT_UI_FORBIDDEN, Output);
    if not Success or (Output.Bytes = nil) or (Output.Size = 0) or (Output.Size > MaxBlobBytes) then
    begin
      if Protect then raise EChatGPTVault.Create(SVaultWrite);
      raise EChatGPTVault.Create(SVaultRead);
    end;
    SetString(Result, PChar(Output.Bytes), Output.Size);
  finally
    if Output.Bytes <> nil then
    begin
      FillChar(Output.Bytes^, Output.Size, 0);
      LocalFree(HLOCAL(Output.Bytes));
    end;
  end;
end;

function ReadSnapshot(const FileName: string): string;
var
  Handle: THandle;
  Info: TByHandleFileInformation;
  N, Err: DWORD;
begin
  Handle := CreateFileW(PWideChar(UTF8Decode(FileName)), GENERIC_READ,
    FILE_SHARE_READ or FILE_SHARE_DELETE, nil, OPEN_EXISTING, FILE_FLAG_OPEN_REPARSE_POINT, 0);
  if Handle = INVALID_HANDLE_VALUE then
  begin
    Err := GetLastError;
    if Err in [ERROR_FILE_NOT_FOUND, ERROR_PATH_NOT_FOUND] then Exit('');
    raise EChatGPTVault.Create(SVaultRead);
  end;
  try
    if not GetFileInformationByHandle(Handle, Info) or
      ((Info.dwFileAttributes and FILE_ATTRIBUTE_REPARSE_POINT) <> 0) or
      (Info.nFileSizeHigh <> 0) or (Info.nFileSizeLow <= DigestBytes) or
      (Info.nFileSizeLow > MaxBlobBytes + DigestBytes) then raise EChatGPTVault.Create(SVaultRead);
    SetLength(Result, Info.nFileSizeLow);
    if not ReadFile(Handle, Result[1], Info.nFileSizeLow, N, nil) or
      (N <> Info.nFileSizeLow) then raise EChatGPTVault.Create(SVaultRead);
  finally
    CloseHandle(Handle);
  end;
end;

// MoveFileExW can fail while an earlier snapshot is still being read, even
// with FILE_SHARE_DELETE. Win10 supports keeping the old reader's handle live.
function ReplaceOpenSnapshot(const Temp, Target: UnicodeString): Boolean;
var
  Handle: THandle;
  Info: PRenameInfo;
  Bytes, Size: DWORD;
begin
  Result := False;
  Handle := CreateFileW(PWideChar(Temp), DELETE_ACCESS, FILE_SHARE_READ or FILE_SHARE_DELETE,
    nil, OPEN_EXISTING, FILE_FLAG_OPEN_REPARSE_POINT, 0);
  if Handle = INVALID_HANDLE_VALUE then Exit;
  try
    Bytes := Length(Target) * SizeOf(WideChar);
    Size := SizeOf(TRenameInfo) + Bytes;
    Info := AllocMem(Size);
    try
      Info^.Flags := FILE_RENAME_REPLACE_IF_EXISTS or FILE_RENAME_POSIX_SEMANTICS;
      Info^.FileNameLength := Bytes;
      Move(Target[1], Info^.FileName[0], Bytes);
      Result := SetFileInformationByHandle(Handle, FileRenameInfoEx, Info, Size);
    finally
      FreeMem(Info);
    end;
  finally
    CloseHandle(Handle);
  end;
end;

procedure ReplaceSnapshot(const FileName, Snapshot: string);
var
  Target, Temp: UnicodeString;
  ID: TGUID;
  Handle: THandle;
  N: DWORD;
begin
  Target := UTF8Decode(FileName);
  if CreateGUID(ID) <> 0 then raise EChatGPTVault.Create(SVaultWrite);
  Temp := Target + '.' + UTF8Decode(GUIDToString(ID)) + '.tmp';
  Handle := CreateFileW(PWideChar(Temp), GENERIC_WRITE, 0, nil,
    CREATE_NEW, FILE_ATTRIBUTE_NORMAL, 0);
  if Handle = INVALID_HANDLE_VALUE then raise EChatGPTVault.Create(SVaultWrite);
  try
    try
      if not WriteFile(Handle, Snapshot[1], Length(Snapshot), N, nil) or
        (N <> Length(Snapshot)) or not FlushFileBuffers(Handle) then
        raise EChatGPTVault.Create(SVaultWrite);
    finally
      CloseHandle(Handle);
    end;
    // The temporary file is a sibling. Never delete the working session first.
    if not MoveFileExW(PWideChar(Temp), PWideChar(Target),
      MOVEFILE_REPLACE_EXISTING or MOVEFILE_WRITE_THROUGH) and
      not ReplaceOpenSnapshot(Temp, Target) then raise EChatGPTVault.Create(SVaultWrite);
  except
    DeleteFileW(PWideChar(Temp));
    raise;
  end;
end;
{$ENDIF}

constructor TChatGPTVault.Create(const DirectoryName: string);
{$IFDEF MSWINDOWS}
var Path: string;
{$ENDIF}
begin
  inherited Create;
  {$IFDEF MSWINDOWS}
  if DirectoryName = '' then Path := LocalVaultPath
  else Path := ExpandFileName(DirectoryName);
  FFileName := IncludeTrailingPathDelimiter(Path) + 'session.dat';
  {$ELSE}
  raise EChatGPTVault.Create(SVaultUnavailable);
  {$ENDIF}
end;

destructor TChatGPTVault.Destroy;
begin
  {$IFDEF MSWINDOWS}
  if FLock <> 0 then CloseHandle(FLock);
  {$ENDIF}
  inherited Destroy;
end;

procedure TChatGPTVault.Lock;
begin
  Lock(15000);
end;

procedure TChatGPTVault.Lock(TimeoutMS: Cardinal);
{$IFDEF MSWINDOWS}
var
  Started, Elapsed: QWord;
  Handle: THandle;
  LockName: UnicodeString;
{$ENDIF}
begin
  {$IFDEF MSWINDOWS}
  if FLockOwner = GetCurrentThreadId then raise EChatGPTVaultBusy.Create(SVaultBusy);
  CheckDirectory(ExtractFileDir(FFileName), True);
  // A stable sibling serializes writers even while the snapshot is replaced.
  LockName := UTF8Decode(FFileName + '.lock');
  Started := GetTickCount64;
  repeat
    Handle := CreateFileW(PWideChar(LockName), GENERIC_WRITE, 0, nil, OPEN_ALWAYS,
      FILE_FLAG_OPEN_REPARSE_POINT, 0);
    if Handle <> INVALID_HANDLE_VALUE then
    begin
      FLock := Handle;
      FLockOwner := GetCurrentThreadId;
      Exit;
    end;
    if GetLastError <> ERROR_SHARING_VIOLATION then raise EChatGPTVault.Create(SVaultUnavailable);
    Elapsed := GetTickCount64 - Started;
    if Elapsed >= TimeoutMS then raise EChatGPTVaultBusy.Create(SVaultBusy);
    if TimeoutMS - Elapsed < 25 then Sleep(TimeoutMS - Elapsed) else Sleep(25);
  until False;
  {$ELSE}
  raise EChatGPTVault.Create(SVaultUnavailable);
  {$ENDIF}
end;

procedure TChatGPTVault.Unlock;
{$IFDEF MSWINDOWS}
var Handle: THandle;
{$ENDIF}
begin
  {$IFDEF MSWINDOWS}
  if FLock <> 0 then
  begin
    if FLockOwner <> GetCurrentThreadId then raise EChatGPTVault.Create(SVaultLock);
    Handle := FLock;
    FLockOwner := 0;
    FLock := 0;
    CloseHandle(Handle);
  end;
  {$ENDIF}
end;

function TChatGPTVault.Read: string;
{$IFDEF MSWINDOWS}
var Snapshot, Blob: string;
{$ENDIF}
begin
  {$IFDEF MSWINDOWS}
  if not CheckDirectory(ExtractFileDir(FFileName), False) then Exit('');
  Snapshot := ReadSnapshot(FFileName);
  if Snapshot = '' then Exit('');
  Blob := Copy(Snapshot, DigestBytes+1, MaxInt);
  // Catch truncation and trailing bytes as well as DPAPI's own integrity check.
  if Copy(Snapshot, 1, DigestBytes) <> ChatGPTChallenge(Blob) then raise EChatGPTVault.Create(SVaultRead);
  Result := Transform(Blob, False);
  {$ELSE}
  raise EChatGPTVault.Create(SVaultUnavailable);
  {$ENDIF}
end;

procedure TChatGPTVault.Write(const Data: string);
{$IFDEF MSWINDOWS}
var Blob: string;
{$ENDIF}
begin
  {$IFDEF MSWINDOWS}
  if (FLock = 0) or (FLockOwner <> GetCurrentThreadId) then raise EChatGPTVault.Create(SVaultLock);
  if (Data = '') or (Length(Data) > MaxBlobBytes) then raise EChatGPTVault.Create(SVaultWrite);
  CheckDirectory(ExtractFileDir(FFileName), False);
  Blob := Transform(Data, True);
  ReplaceSnapshot(FFileName, ChatGPTChallenge(Blob) + Blob);
  {$ELSE}
  raise EChatGPTVault.Create(SVaultUnavailable);
  {$ENDIF}
end;

end.
