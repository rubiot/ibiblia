unit ai_global_settings;

{$mode objfpc}{$H+}

interface

uses Classes, SysUtils, ai_settings_types, ai_credential_store, ai_providers;

type
  TProviderState = record
    Definition: TAIProviderDefinition;
    Reference, Secret, PreparedReference: string;
    Pending, DefinitionChanged, Removed: Boolean;
  end;

  TAIGlobalSettings = class
  private
    FFileName: string;
    FStore: IAICredentialStore;
    FValues, FOriginalValues: TAISettingValues;
    FSkipSafeAssociationConfirmation, FOriginalSkipSafeAssociationConfirmation: Boolean;
    FAssociationEfforts, FPendingEfforts: TStringList;
    FProviders: array of TProviderState;
    function FindProvider(const Provider: string): Integer;
    function ProviderIndex(const Provider: string): Integer;
    procedure Load;
  public
    constructor Create(const AFileName: string = '';
      const AStore: IAICredentialStore = nil);
    destructor Destroy; override;
    procedure ListProviders(List: TStrings);
    function TryGetProvider(const Id: string; out Definition: TAIProviderDefinition): Boolean;
    function PutProvider(const Definition: TAIProviderDefinition): string;
    procedure RemoveProvider(const Id: string);
    function ReadValue(Setting: TAICommonSetting): string;
    procedure SetValue(Setting: TAICommonSetting; const Value: string);
    function ReadAssociationEffort(const Id: string): string;
    procedure StageAssociationEffort(const Id, Effort: string);
    function HasCredential(const Provider: string): Boolean;
    function ResolveCredential(const Provider: string): string;
    function TryResolveCredential(const Provider: string; out Secret,
      ErrorMessage: string): Boolean;
    procedure StageCredential(const Provider, Secret: string);
    procedure Save;
    function HasChanges: Boolean;
    property SkipSafeAssociationConfirmation: Boolean read FSkipSafeAssociationConfirmation
      write FSkipSafeAssociationConfirmation;
    property FileName: string read FFileName;
  end;

implementation

uses IniFiles
  {$IFDEF MSWINDOWS}, Windows{$ENDIF};

const
  ProviderSection = 'provider.';
  OptionsSection = 'options';
  CredentialsSection = 'credentials';
  AssociationEffortsSection = 'association_efforts';
  SkipSafeAssociationKey = 'skip_safe_association_confirmation';

resourcestring
  SGlobalProviderInvalid = 'The AI credential provider is not supported.';
  SGlobalCredentialUnavailable = 'The global AI key is unavailable for this user on this computer. Configure the key in LLM Options.';
  SGlobalLoadFailed = 'The global LLM settings could not be read. Check access to the local configuration file.';
  SGlobalSaveFailed = 'The global LLM settings could not be saved. The previous settings and credentials have been preserved.';
  SGlobalStoreUnavailable = 'Persistent local credential storage is unavailable. The previous global LLM settings and credentials have been preserved.';
  SGlobalCredentialVerificationFailed = 'The new global AI key could not be verified in local credential storage. The previous global LLM settings and credentials have been preserved.';

function TAIGlobalSettings.FindProvider(const Provider: string): Integer;
var I: Integer;
begin
  for I := 0 to High(FProviders) do
    if SameText(FProviders[I].Definition.Id, Provider) then Exit(I);
  Result := -1;
end;

function TAIGlobalSettings.ProviderIndex(const Provider: string): Integer;
begin
  Result := FindProvider(Provider);
  if (Result < 0) or FProviders[Result].Removed then
    raise EAICredentialError.Create(SGlobalProviderInvalid);
end;

procedure TAIGlobalSettings.ListProviders(List: TStrings);
var I: Integer;
begin
  List.Clear;
  for I := 0 to High(FProviders) do
    if not FProviders[I].Removed then List.Add(FProviders[I].Definition.Id);
end;

function TAIGlobalSettings.TryGetProvider(const Id: string;
  out Definition: TAIProviderDefinition): Boolean;
var I: Integer;
begin
  Definition := Default(TAIProviderDefinition);
  I := FindProvider(Id);
  Result := (I >= 0) and not FProviders[I].Removed;
  if Result then Definition := FProviders[I].Definition;
end;

function TAIGlobalSettings.PutProvider(const Definition: TAIProviderDefinition): string;
var D: TAIProviderDefinition; I: Integer;
begin
  if Definition.IsBuiltin then raise EAICredentialError.Create(SGlobalProviderInvalid);
  D := CustomProviderDefinition(Definition);
  Result := D.Id;
  I := FindProvider(D.Id);
  if I < 0 then
  begin
    I := Length(FProviders);
    SetLength(FProviders, I + 1);
  end;
  FProviders[I].Definition := D;
  FProviders[I].DefinitionChanged := True;
  FProviders[I].Removed := False;
end;

procedure TAIGlobalSettings.RemoveProvider(const Id: string);
var I: Integer;
begin
  I := ProviderIndex(Id);
  if FProviders[I].Definition.IsBuiltin then raise EAICredentialError.Create(SGlobalProviderInvalid);
  FProviders[I].Removed := True;
  FProviders[I].Pending := True;
  FProviders[I].Secret := '';
  FProviders[I].DefinitionChanged := True;
end;

function DefaultSettingsFileName: string;
var DirectoryName: string;
begin
  {$IFDEF MSWINDOWS}
  DirectoryName := SysUtils.GetEnvironmentVariable('LOCALAPPDATA');
  if DirectoryName = '' then
    DirectoryName := SysUtils.GetEnvironmentVariable('APPDATA');
  {$ELSE}
  DirectoryName := SysUtils.GetEnvironmentVariable('XDG_CONFIG_HOME');
  if DirectoryName = '' then
    DirectoryName := IncludeTrailingPathDelimiter(GetUserDir) + '.config';
  {$ENDIF}
  if DirectoryName = '' then DirectoryName := GetAppConfigDir(False);
  Result := IncludeTrailingPathDelimiter(DirectoryName) + 'iBiblia' +
    PathDelim + 'llm.ini';
end;

constructor TAIGlobalSettings.Create(const AFileName: string;
  const AStore: IAICredentialStore);
begin
  inherited Create;
  if AFileName = '' then FFileName := DefaultSettingsFileName
  else FFileName := ExpandFileName(AFileName);
  FStore := AStore;
  if not Assigned(FStore) then FStore := CreateAICredentialStore;
  FAssociationEfforts := TStringList.Create;
  FPendingEfforts := TStringList.Create;
  Load;
end;

destructor TAIGlobalSettings.Destroy;
begin
  FPendingEfforts.Free;
  FAssociationEfforts.Free;
  inherited Destroy;
end;

procedure TAIGlobalSettings.Load;
var Ini: TMemIniFile; Setting: TAICommonSetting; I, Count: Integer;
  Sections: TStringList; Sect, Id: string; D: TAIProviderDefinition;
begin
  SetLength(FProviders, Length(BuiltinProviderIds));
  for I := 0 to High(BuiltinProviderIds) do
    TryBuiltinAIProvider(BuiltinProviderIds[I], FProviders[I].Definition);
  if not FileExists(FFileName) then Exit;
  try
    Ini := TMemIniFile.Create(FFileName);
    try
      for Setting in TAICommonSetting do
        FValues[Setting] := Ini.ReadString(OptionsSection,
          AISettingConfigKey(Setting), '');
      FOriginalValues := FValues;
      Ini.ReadSectionValues(AssociationEffortsSection, FAssociationEfforts);
      FSkipSafeAssociationConfirmation := Ini.ReadBool(OptionsSection, SkipSafeAssociationKey, False);
      FOriginalSkipSafeAssociationConfirmation := FSkipSafeAssociationConfirmation;
      Sections := TStringList.Create;
      try
        Ini.ReadSections(Sections);
        for Sect in Sections do
        begin
          if Copy(Sect, 1, Length(ProviderSection)) <> ProviderSection then Continue;
          Id := Copy(Sect, Length(ProviderSection) + 1, MaxInt);
          D := Default(TAIProviderDefinition);
          D.DisplayName := Ini.ReadString(Sect, 'name', '');
          D.BaseURL := Ini.ReadString(Sect, 'base_url', '');
          D.KeyURL := Ini.ReadString(Sect, 'key_url', '');
          if Ini.ReadString(Sect, 'protocol', '') = 'responses' then D.Protocol := appOpenAIResponses;
          try
            D := CustomProviderDefinition(D);
          except
            on E: EConvertError do Continue;
          end;
          if Id <> D.Id then Continue;
          Count := Length(FProviders);
          SetLength(FProviders, Count + 1);
          FProviders[Count].Definition := D;
        end;
      finally
        Sections.Free;
      end;
      for I := 0 to High(FProviders) do
        if not UsesChatGPTPlan(FProviders[I].Definition.Id) then
          FProviders[I].Reference := Ini.ReadString(CredentialsSection, FProviders[I].Definition.Id, '');
    finally
      Ini.Free;
    end;
  except
    raise EAICredentialError.Create(SGlobalLoadFailed);
  end;
end;

function TAIGlobalSettings.ReadValue(Setting: TAICommonSetting): string;
begin
  Result := FValues[Setting];
end;

procedure TAIGlobalSettings.SetValue(Setting: TAICommonSetting;
  const Value: string);
begin
  FValues[Setting] := Trim(Value);
end;

function TAIGlobalSettings.ReadAssociationEffort(const Id: string): string;
begin
  Result := FPendingEfforts.Values[Id];
  if Result = '' then Result := FAssociationEfforts.Values[Id];
end;

procedure TAIGlobalSettings.StageAssociationEffort(const Id, Effort: string);
var Pending: Integer;
begin
  if (Id = '') or (Effort = '') then Exit;
  if FAssociationEfforts.Values[Id] = Effort then
  begin
    Pending := FPendingEfforts.IndexOfName(Id);
    if Pending >= 0 then FPendingEfforts.Delete(Pending);
  end
  else FPendingEfforts.Values[Id] := Effort;
end;

function TAIGlobalSettings.HasCredential(const Provider: string): Boolean;
var I: Integer;
begin
  I := ProviderIndex(Provider);
  if FProviders[I].Pending then Result := FProviders[I].Secret <> ''
  else Result := FProviders[I].Reference <> '';
end;

function TAIGlobalSettings.ResolveCredential(const Provider: string): string;
var I: Integer;
begin
  I := ProviderIndex(Provider);
  if FProviders[I].Pending then Exit(FProviders[I].Secret);
  Result := '';
  if FProviders[I].Reference = '' then Exit;
  try
    if not FStore.TryRead(FProviders[I].Reference, Result) or (Result = '') then
      raise EAICredentialError.Create(SGlobalCredentialUnavailable);
  except
    raise EAICredentialError.Create(SGlobalCredentialUnavailable);
  end;
end;

function TAIGlobalSettings.TryResolveCredential(const Provider: string;
  out Secret, ErrorMessage: string): Boolean;
begin
  Secret := '';
  ErrorMessage := '';
  try
    Secret := ResolveCredential(Provider);
    Result := True;
  except
    on E: EAICredentialError do
    begin
      Secret := '';
      ErrorMessage := E.Message;
      Result := False;
    end;
    on E: Exception do
    begin
      Secret := '';
      ErrorMessage := SGlobalCredentialUnavailable;
      Result := False;
    end;
  end;
end;

procedure TAIGlobalSettings.StageCredential(const Provider, Secret: string);
var I: Integer; Previous, ErrorMessage, NewSecret: string;
begin
  if UsesChatGPTPlan(Provider) then raise EAICredentialError.Create(SGlobalProviderInvalid);
  I := ProviderIndex(Provider);
  NewSecret := Trim(Secret);
  if TryResolveCredential(Provider, Previous, ErrorMessage) and
    (Previous = NewSecret) then Exit;
  FProviders[I].Secret := NewSecret;
  FProviders[I].Pending := True;
  FProviders[I].PreparedReference := '';
end;

function TAIGlobalSettings.HasChanges: Boolean;
var Setting: TAICommonSetting; I: Integer;
begin
  Result := True;
  if FPendingEfforts.Count > 0 then Exit;
  if FSkipSafeAssociationConfirmation <> FOriginalSkipSafeAssociationConfirmation then Exit;
  for Setting in TAICommonSetting do
    if FValues[Setting] <> FOriginalValues[Setting] then Exit;
  for I := 0 to High(FProviders) do
    if FProviders[I].Pending or FProviders[I].DefinitionChanged then Exit;
  Result := False;
end;

procedure PublishSettingsFile(const TemporaryFile, FinalFile: string);
{$IFDEF MSWINDOWS}
var TemporaryWide, FinalWide: UnicodeString; FileHandle: THandle;
{$ENDIF}
begin
  {$IFDEF MSWINDOWS}
  TemporaryWide := UTF8Decode(TemporaryFile);
  FinalWide := UTF8Decode(FinalFile);
  FileHandle := CreateFileW(PWideChar(TemporaryWide), GENERIC_WRITE,
    FILE_SHARE_READ, nil, OPEN_EXISTING, FILE_ATTRIBUTE_NORMAL, 0);
  if FileHandle = INVALID_HANDLE_VALUE then RaiseLastOSError;
  try
    if not FlushFileBuffers(FileHandle) then RaiseLastOSError;
  finally
    CloseHandle(FileHandle);
  end;
  if not MoveFileExW(PWideChar(TemporaryWide), PWideChar(FinalWide),
    MOVEFILE_REPLACE_EXISTING or $00000008 { MOVEFILE_WRITE_THROUGH }) then
    RaiseLastOSError;
  {$ELSE}
  if not RenameFile(TemporaryFile, FinalFile) then RaiseLastOSError;
  {$ENDIF}
end;

procedure TAIGlobalSettings.Save;
var
  Ini: TMemIniFile;
  Lines: TStringList;
  Setting: TAICommonSetting;
  I: Integer;
  Reference, Verified, TemporaryFile, DirectoryName: string;
  References: array of string;
  Sect, Id: string;
  SavedValues: TAISettingValues;
  SavedEfforts: TStringList;
  SavedSkipSafeAssociationConfirmation: Boolean;
begin
  if not HasChanges then Exit;
  TemporaryFile := '';
  SavedEfforts := TStringList.Create;
  try
    try
      { Prepare every credential before publishing any configuration. Existing
        references are never overwritten or deleted: copied projects may use them. }
      SetLength(References, Length(FProviders));
      for I := 0 to High(FProviders) do References[I] := FProviders[I].Reference;
      for I := 0 to High(FProviders) do
      begin
        if not FProviders[I].Pending then Continue;
        if FProviders[I].Secret = '' then
        begin
          References[I] := '';
          Continue;
        end;
        if not FStore.IsPersistent then
          raise EAICredentialError.Create(SGlobalStoreUnavailable);
        if FProviders[I].PreparedReference = '' then
          FProviders[I].PreparedReference := NewAICredentialReference;
        Reference := FProviders[I].PreparedReference;
        FStore.Write(Reference, FProviders[I].Secret);
        Verified := '';
        if not FStore.TryRead(Reference, Verified) or
          (Verified <> FProviders[I].Secret) then
          raise EAICredentialError.Create(SGlobalCredentialVerificationFailed);
        References[I] := Reference;
      end;

      DirectoryName := ExtractFileDir(FFileName);
      if not ForceDirectories(DirectoryName) then
        raise EAICredentialError.Create(SGlobalSaveFailed);
      TemporaryFile := FFileName + '.saving-' + NewAICredentialReference;
      Ini := TMemIniFile.Create(FFileName);
      try
        { Merge untouched fields with the current file so another dialog's
          independent changes are not reverted by this draft. }
        for Setting in TAICommonSetting do
        begin
          if FValues[Setting] <> FOriginalValues[Setting] then
            Ini.WriteString(OptionsSection, AISettingConfigKey(Setting),
              FValues[Setting]);
          SavedValues[Setting] := Ini.ReadString(OptionsSection,
            AISettingConfigKey(Setting), '');
        end;
        if FSkipSafeAssociationConfirmation <> FOriginalSkipSafeAssociationConfirmation then
          Ini.WriteBool(OptionsSection, SkipSafeAssociationKey, FSkipSafeAssociationConfirmation);
        SavedSkipSafeAssociationConfirmation := Ini.ReadBool(OptionsSection, SkipSafeAssociationKey, False);
        for I := 0 to FPendingEfforts.Count - 1 do
          Ini.WriteString(AssociationEffortsSection, FPendingEfforts.Names[I],
            FPendingEfforts.ValueFromIndex[I]);
        Ini.ReadSectionValues(AssociationEffortsSection, SavedEfforts);
        for I := 0 to High(FProviders) do
        begin
          Id := FProviders[I].Definition.Id;
          Sect := ProviderSection + Id;
          if FProviders[I].Removed then
          begin
            if FProviders[I].DefinitionChanged then
            begin
              Ini.EraseSection(Sect);
              Ini.DeleteKey(CredentialsSection, Id);
            end;
            Continue;
          end;
          if FProviders[I].DefinitionChanged then
          begin
            Ini.WriteString(Sect, 'name', FProviders[I].Definition.DisplayName);
            Ini.WriteString(Sect, 'base_url', FProviders[I].Definition.BaseURL);
            Ini.WriteString(Sect, 'key_url', FProviders[I].Definition.KeyURL);
            if FProviders[I].Definition.Protocol = appOpenAIResponses then
              Ini.WriteString(Sect, 'protocol', 'responses')
            else Ini.WriteString(Sect, 'protocol', 'chat');
          end;
          if FProviders[I].Pending then
            Ini.WriteString(CredentialsSection, Id, References[I]);
          References[I] := Ini.ReadString(CredentialsSection, Id, '');
        end;
        Lines := TStringList.Create;
        try
          Ini.GetStrings(Lines);
          Lines.SaveToFile(TemporaryFile);
        finally
          Lines.Free;
        end;
      finally
        Ini.Free;
      end;
      PublishSettingsFile(TemporaryFile, FFileName);
      TemporaryFile := '';
      FValues := SavedValues;
      FOriginalValues := FValues;
      FAssociationEfforts.Assign(SavedEfforts);
      FPendingEfforts.Clear;
      FSkipSafeAssociationConfirmation := SavedSkipSafeAssociationConfirmation;
      FOriginalSkipSafeAssociationConfirmation := FSkipSafeAssociationConfirmation;
      for I := 0 to High(FProviders) do
      begin
        FProviders[I].Reference := References[I];
        FProviders[I].DefinitionChanged := False;
        FProviders[I].Pending := False;
        FProviders[I].Secret := '';
        FProviders[I].PreparedReference := '';
      end;
    except
      { Store and filesystem exceptions may contain sensitive data. }
      raise EAICredentialError.Create(SGlobalSaveFailed);
    end;
  finally
    SavedEfforts.Free;
    if TemporaryFile <> '' then SysUtils.DeleteFile(TemporaryFile);
  end;
end;

end.
