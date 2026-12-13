unit ai_chatgpt_accounts_test;

{$mode objfpc}{$H+}

interface

uses Classes, SysUtils, fpcunit, testregistry;

{$IFDEF MSWINDOWS}
type
  TChatGPTAccountsTests = class(TTestCase)
  private
    FDirectory: string;
    FSlugs, FNames: TStringList;
    FControl, FAccounts: TObject;
    procedure AddLogin(const ID, Model: string; Lifetime: Integer = 3600);
    procedure ConcurrentRequests(SignOutFirst: Boolean);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure SameEmailWorkspacesStayDistinctAcrossRestart;
    procedure InvalidLoginDoesNotReplaceSelectionOrCredentials;
    procedure TemporaryLoginErasesOnlyMatchingCredentials;
    procedure OfflineSignOutPreservesOnlyRegistrationAndOtherAccounts;
    procedure RotatedTokenRejectsStaleCatalog;
    procedure RefreshRespectsEarliestAllowedTime;
    procedure TemporaryFailuresKeepGrantAndTerminalFailuresClearIt;
    procedure ConcurrentWorkersRotateOnlyOnce;
    procedure PendingRefreshCannotResurrectSignedOutAccount;
  end;
{$ENDIF}

implementation

{$IFDEF MSWINDOWS}
uses DateUtils, SyncObjs, ai_chatgpt_login, ai_chatgpt_accounts;

type
  TGateway = class
    Calls: LongInt;
    TemporaryError, PermanentError, Offline: Boolean;
    Revoked: string;
    Entered, ContinueRequest: TEvent;
    constructor Create;
    destructor Destroy; override;
  end;

  TFakeAccounts = class(TChatGPTAccounts)
  protected
    function Renew(const Login: TChatGPTLogin): TChatGPTLogin; override;
    function Revoke(const Login: TChatGPTLogin): Boolean; override;
  public
    Gateway: TGateway;
  end;

  TAccountWorker = class(TThread)
  public
    DirectoryName, Outcome: string;
    Gateway: TGateway;
    Logout: Boolean;
    Started: TEvent;
    constructor Create(const Dir: string; Control: TGateway; SignOut: Boolean);
    destructor Destroy; override;
    procedure Execute; override;
  end;

constructor TGateway.Create;
begin
  inherited Create;
  Entered := TEvent.Create(nil,True,False,'');
  ContinueRequest := TEvent.Create(nil,True,True,'');
end;

destructor TGateway.Destroy;
begin
  Entered.Free;
  ContinueRequest.Free;
  inherited Destroy;
end;

function TFakeAccounts.Renew(const Login: TChatGPTLogin): TChatGPTLogin;
begin
  InterlockedIncrement(Gateway.Calls);
  Gateway.Entered.SetEvent;
  if Gateway.ContinueRequest.WaitFor(5000) <> wrSignaled then
    raise Exception.Create('Renewal fixture timed out');
  if Gateway.TemporaryError then raise EChatGPTLogin.Create('Offline');
  if Gateway.PermanentError then raise EChatGPTReauthRequired.Create('Revoked');
  Result := Login;
  Result.AccessToken := 'new-' + Login.AccessToken;
  Result.RefreshToken := 'rotated-' + Login.RefreshToken;
  Result.ExpiresUTC := IncHour(LocalTimeToUniversal(Now));
end;

function TFakeAccounts.Revoke(const Login: TChatGPTLogin): Boolean;
begin
  Gateway.Revoked := Login.RefreshToken;
  Gateway.Entered.SetEvent;
  if Gateway.ContinueRequest.WaitFor(5000) <> wrSignaled then
    raise Exception.Create('Revocation fixture timed out');
  if Gateway.Offline then raise EChatGPTLogin.Create('Offline');
  Result := True;
end;

constructor TAccountWorker.Create(const Dir: string; Control: TGateway; SignOut: Boolean);
begin
  inherited Create(True);
  DirectoryName := Dir;
  Gateway := Control;
  Logout := SignOut;
  Started := TEvent.Create(nil,True,False,'');
end;

destructor TAccountWorker.Destroy;
begin
  inherited Destroy;
  Started.Free;
end;

procedure TAccountWorker.Execute;
var A: TFakeAccounts;
begin
  A := TFakeAccounts.Create(DirectoryName);
  try
    A.Gateway := Gateway;
    Started.SetEvent;
    try
      if Logout then
      begin
        if A.SignOut('one') then Outcome := 'signed-out';
      end
      else Outcome := A.EnsureFresh('one').AccessToken;
    except
      on E: EChatGPTReauthRequired do Outcome := 'reauth';
      on E: Exception do Outcome := E.ClassName;
    end;
  finally
    A.Free;
  end;
end;

function Fixture(const ID: string; Lifetime: Integer = 3600): TChatGPTLogin;
begin
  Result := Default(TChatGPTLogin);
  Result.ClientID := ID;
  Result.SubjectHash := 'same-fixture-subject';
  Result.AccountLabel := 'example@example.invalid';
  Result.GrantedScopes := 'openid offline_access chatgpt.tokens.use.direct';
  Result.AccessToken := 'token-' + ID;
  Result.RefreshToken := 'refresh-' + ID;
  Result.ExpiresUTC := IncSecond(LocalTimeToUniversal(Now),Lifetime);
end;

procedure TChatGPTAccountsTests.SetUp;
var GUID: TGUID; Directory: string;
begin
  inherited SetUp;
  AssertEquals(0,CreateGUID(GUID));
  Directory := ExtractFilePath(ParamStr(0)) + 'test-chatgpt-' + GUIDToString(GUID);
  AssertTrue(CreateDir(Directory));
  FDirectory := Directory;
  FSlugs := TStringList.Create;
  FNames := TStringList.Create;
  FControl := TGateway.Create;
  FAccounts := TFakeAccounts.Create(FDirectory);
  TFakeAccounts(FAccounts).Gateway := TGateway(FControl);
end;

procedure TChatGPTAccountsTests.TearDown;
begin
  FreeAndNil(FAccounts);
  FreeAndNil(FControl);
  FreeAndNil(FSlugs);
  FreeAndNil(FNames);
  if FDirectory <> '' then
  begin
    DeleteFile(FDirectory + '\session.dat');
    DeleteFile(FDirectory + '\session.dat.lock');
    AssertTrue(RemoveDir(FDirectory));
  end;
  inherited TearDown;
end;

procedure TChatGPTAccountsTests.AddLogin(const ID, Model: string; Lifetime: Integer);
begin
  FSlugs.Text := Model;
  FNames.Text := 'Name ' + Model;
  TFakeAccounts(FAccounts).SaveLogin(Fixture(ID,Lifetime),FSlugs,FNames);
end;

procedure TChatGPTAccountsTests.SameEmailWorkspacesStayDistinctAcrossRestart;
var A: TFakeAccounts; Active, First, Second: string; Login: TChatGPTLogin;
begin
  AddLogin('one','first');
  AddLogin('two','second');
  A := TFakeAccounts.Create(FDirectory);
  try
    A.Gateway := TGateway(FControl);
    A.List(FSlugs,FNames,Active);
    AssertEquals('two',Active);
    AssertEquals(2,FNames.Count);
    First := FNames[0];
    Second := FNames[1];
    AssertTrue(First <> Second);
    Login := A.Snapshot('',FSlugs,FNames);
    AssertEquals(Second,Login.AccountLabel);
    AssertEquals('second',FSlugs[0]);
    A.Select('one');
    Login := TFakeAccounts(FAccounts).Snapshot('',FSlugs,FNames);
    AssertEquals(First,Login.AccountLabel);
    AssertEquals('refresh-one',Login.RefreshToken);
    AssertEquals('first',FSlugs[0]);
    AssertEquals('Name first',FNames[0]);
    AssertEquals(First,A.EnsureFresh('one').AccountLabel);
    A.Select('');
    AssertEquals('',A.Snapshot('',nil,nil).ClientID);
    AssertEquals('token-two',A.Snapshot('two',nil,nil).AccessToken);
    AssertEquals(0,A.Gateway.Calls);
  finally
    A.Free;
  end;
end;

procedure TChatGPTAccountsTests.InvalidLoginDoesNotReplaceSelectionOrCredentials;
var A: TFakeAccounts; Login: TChatGPTLogin;
begin
  A := TFakeAccounts(FAccounts);
  AddLogin('one','first');
  AddLogin('two','second');
  Login := Fixture('one');
  Login.SubjectHash := 'different-subject';
  Login.AccessToken := 'unexpected';
  try
    A.SaveLogin(Login,FSlugs,FNames);
    Fail('A different identity replaced the issued client');
  except on E: EChatGPTReauthRequired do ; end;
  Login := Fixture('three');
  Login.GrantedScopes := 'openid';
  try
    A.SaveLogin(Login,FSlugs,FNames);
    Fail('Missing permission');
  except on E: EChatGPTReauthRequired do ; end;
  FNames.Clear;
  try
    A.SaveLogin(Fixture('three'),FSlugs,FNames);
    Fail('An invalid catalog replaced the active account');
  except on E: EChatGPTAccountError do ; end;
  AssertEquals('two',A.Snapshot('',nil,nil).ClientID);
  AssertEquals('token-one',A.Snapshot('one',nil,nil).AccessToken);
  AssertEquals('',A.Snapshot('three',nil,nil).ClientID);
end;

procedure TChatGPTAccountsTests.TemporaryLoginErasesOnlyMatchingCredentials;
var A: TFakeAccounts; Login: TChatGPTLogin; SignedOut: TStringList; Active: string;
begin
  A := TFakeAccounts(FAccounts);
  AddLogin('one','first');
  AddLogin('two','second');
  Login := Fixture('one');
  Login.RefreshToken := '';
  Login.AccessToken := 'temporary';
  try
    A.SaveLogin(Login,FSlugs,FNames);
    Fail('Temporary access cannot be persisted');
  except on E: EChatGPTReauthRequired do ; end;
  Login.SubjectHash := 'different-subject';
  try
    A.UseTemporaryLogin(Login);
    Fail('Mismatched account replaced a saved session');
  except on E: EChatGPTReauthRequired do ; end;
  AssertEquals('two',A.Snapshot('',nil,nil).ClientID);
  AssertEquals('token-one',A.Snapshot('one',nil,nil).AccessToken);
  Login.SubjectHash := 'same-fixture-subject';
  A.UseTemporaryLogin(Login);
  AssertEquals('',A.Snapshot('one',nil,nil).AccessToken);
  AssertEquals('token-two',A.Snapshot('two',nil,nil).AccessToken);
  SignedOut := TStringList.Create;
  try
    A.List(FSlugs,FNames,Active,SignedOut);
    AssertEquals('',Active);
    AssertEquals(2,FSlugs.Count);
    AssertEquals(1,SignedOut.Count);
    AssertEquals('one',SignedOut[0]);
  finally
    SignedOut.Free;
  end;
end;

procedure TChatGPTAccountsTests.OfflineSignOutPreservesOnlyRegistrationAndOtherAccounts;
var A: TFakeAccounts; Login: TChatGPTLogin;
begin
  A := TFakeAccounts(FAccounts);
  AddLogin('one','first');
  AddLogin('two','second');
  A.Gateway.Offline := True;
  AssertFalse(A.SignOut('two'));
  AssertEquals('refresh-two',A.Gateway.Revoked);
  AssertEquals('',A.Snapshot('',nil,nil).ClientID);
  Login := A.Snapshot('two',FSlugs,FNames);
  AssertEquals('two',Login.ClientID);
  AssertEquals('same-fixture-subject',Login.SubjectHash);
  AssertEquals('',Login.AccessToken);
  AssertEquals('',Login.RefreshToken);
  AssertEquals(0,FSlugs.Count);
  AssertEquals('token-one',A.Snapshot('one',nil,nil).AccessToken);
  try
    A.SaveModels('two','token-two',FSlugs,FNames);
    Fail('A stale result restored a signed-out account');
  except on E: EChatGPTAccountError do ; end;
  AddLogin('two','new');
  AssertEquals(Login.AccountLabel,A.Snapshot('two',nil,nil).AccountLabel);
end;

procedure TChatGPTAccountsTests.RotatedTokenRejectsStaleCatalog;
var A: TFakeAccounts;
begin
  A := TFakeAccounts(FAccounts);
  AddLogin('one','first',45);
  AddLogin('two','second');
  AssertEquals('new-token-one',A.EnsureFresh('one').AccessToken);
  AssertEquals('rotated-refresh-one',A.Snapshot('one',nil,nil).RefreshToken);
  try
    A.SaveModels('one','token-one',FSlugs,FNames);
    Fail('A stale result overwrote the catalog');
  except on E: EChatGPTAccountError do ; end;
  A.Snapshot('one',FSlugs,FNames);
  AssertEquals('first',FSlugs[0]);
  FSlugs[0] := 'updated';
  A.SaveModels('one','new-token-one',FSlugs,FNames);
  A.Snapshot('one',FSlugs,FNames);
  AssertEquals('updated',FSlugs[0]);
  AssertTrue(A.SignOut('one'));
  AssertEquals('rotated-refresh-one',A.Gateway.Revoked);
  AssertEquals('two',A.Snapshot('',nil,nil).ClientID);
end;

procedure TChatGPTAccountsTests.RefreshRespectsEarliestAllowedTime;
var A: TFakeAccounts; Login: TChatGPTLogin;
begin
  A := TFakeAccounts(FAccounts);
  Login := Fixture('one',60);
  Login.EarliestRefreshUTC := IncSecond(Login.ExpiresUTC,-20);
  FSlugs.Add('model');
  FNames.Add('Name');
  A.SaveLogin(Login,FSlugs,FNames);
  AssertEquals('token-one',A.EnsureFresh('one').AccessToken);
  AssertEquals(0,A.Gateway.Calls);
end;

procedure TChatGPTAccountsTests.TemporaryFailuresKeepGrantAndTerminalFailuresClearIt;
var A: TFakeAccounts;
begin
  A := TFakeAccounts(FAccounts);
  AddLogin('one','first',60);
  A.Gateway.TemporaryError := True;
  try
    A.EnsureFresh('one');
    Fail('Expected an offline error');
  except on E: EChatGPTLogin do ; end;
  AssertEquals('refresh-one',A.Snapshot('',nil,nil).RefreshToken);
  A.Gateway.TemporaryError := False;
  A.Gateway.PermanentError := True;
  try
    A.EnsureFresh('one');
    Fail('Expected terminal grant error');
  except on E: EChatGPTReauthRequired do ; end;
  AssertEquals('',A.Snapshot('',nil,nil).ClientID);
  AssertEquals('',A.Snapshot('one',nil,nil).RefreshToken);
end;

procedure TChatGPTAccountsTests.ConcurrentRequests(SignOutFirst: Boolean);
var First, Second: TAccountWorker; Control: TGateway; Previous: string;
begin
  AddLogin('one','first',60);
  Control := TGateway(FControl);
  Control.ContinueRequest.ResetEvent;
  First := TAccountWorker.Create(FDirectory,Control,SignOutFirst);
  Second := TAccountWorker.Create(FDirectory,Control,False);
  try
    try
      First.Start;
      AssertTrue(Control.Entered.WaitFor(5000) = wrSignaled);
      Second.Start;
      AssertTrue(Second.Started.WaitFor(5000) = wrSignaled);
      Previous := TFakeAccounts(FAccounts).Snapshot('',nil,nil).AccessToken;
      AssertEquals('token-one',Previous);
    finally
      Control.ContinueRequest.SetEvent;
    end;
    First.WaitFor;
    Second.WaitFor;
    if SignOutFirst then
    begin
      AssertEquals('signed-out',First.Outcome);
      AssertEquals('reauth',Second.Outcome);
      AssertEquals(0,Control.Calls);
    end
    else
    begin
      AssertEquals('new-token-one',First.Outcome);
      AssertEquals(First.Outcome,Second.Outcome);
      AssertEquals(1,Control.Calls);
    end;
  finally
    First.Free;
    Second.Free;
  end;
end;

procedure TChatGPTAccountsTests.ConcurrentWorkersRotateOnlyOnce;
begin
  ConcurrentRequests(False);
end;

procedure TChatGPTAccountsTests.PendingRefreshCannotResurrectSignedOutAccount;
begin
  ConcurrentRequests(True);
end;

initialization
  RegisterTest(TChatGPTAccountsTests);
{$ENDIF}
end.
