unit ai_model_overrides;

{$mode objfpc}{$H+}

interface

uses Classes, fpjson;

type
  TModelOverride = record
    Provider, FastEffort: string;
    HasJSONOverride, SupportsStructOutput: Boolean;
  end;

procedure ReloadModelOverrides;
procedure FillSuggestedModels(List: TStrings; const Provider: string);
function TryModelOverride(const Provider, Model: string; out Entry: TModelOverride): Boolean;
// Pricing data may outlive an options dialog reload. The caller owns this copy.
function ModelPricingOverride(const Provider, Model: string): TJSONObject;
{$IFDEF FPCUNIT}
procedure SetModelOverridesTestDirectory(const Folder: string);
{$ENDIF}

implementation

uses SysUtils, jsonparser, jsonscanner, ai_providers, ai_debug;

const
  OverridesFileName = 'iBiblia.overrides.json';
  OverridesSchema = 1;

var
  Providers: TJSONObject;
  Loaded: Boolean;
  OverridesLock: TRTLCriticalSection;
  {$IFDEF FPCUNIT}
  TestFolder: string;
  {$ENDIF}

function OverridesDirectory: string;
begin
  Result := ExtractFilePath(ParamStr(0));
  {$IFDEF FPCUNIT}
  if TestFolder <> '' then Result := IncludeTrailingPathDelimiter(TestFolder)
  else Result := ExpandFileName(Result + '..' + PathDelim);
  {$ENDIF}
end;

function ReadDocument(const Path: string): TJSONData;
var Stream: TFileStream; Text: RawByteString; Parser: TJSONParser;
begin
  Result := nil;
  if not FileExists(Path) then Exit;
  try
    Stream := TFileStream.Create(Path, fmOpenRead or fmShareDenyWrite);
    try
      if (Stream.Size < 2) or (Stream.Size > 4 * 1024 * 1024) then Exit;
      SetLength(Text, Stream.Size);
      Stream.ReadBuffer(Text[1], Length(Text));
    finally
      Stream.Free;
    end;
    if Copy(Text, 1, 3) = #$EF#$BB#$BF then Delete(Text, 1, 3);
    Parser := TJSONParser.Create(Text, [joStrict, joUTF8]);
    try
      Result := Parser.Parse;
    finally
      Parser.Free;
    end;
  except
    on Exception do AIDebugLog('Cannot read ' + ExtractFileName(Path));
  end;
end;

function Child(Obj: TJSONObject; const Name: string): TJSONObject;
var Value: TJSONData;
begin
  Result := nil;
  if Obj = nil then Exit;
  Value := Obj.Find(Name);
  if Value is TJSONObject then Result := TJSONObject(Value);
end;

function StringField(Obj: TJSONObject; const Name: string): string;
var Value: TJSONData;
begin
  Value := Obj.Find(Name);
  if Assigned(Value) and (Value.JSONType = jtString) then Result := Value.AsString
  else Result := '';
end;

function Suggested(Obj: TJSONObject): Boolean;
var Value: TJSONData;
begin
  if Obj = nil then Exit(False);
  Value := Obj.Find('suggest');
  Result := Assigned(Value) and (Value.JSONType = jtBoolean) and Value.AsBoolean;
end;

// Read older installations into the same in-memory format. Never write back
// or merge a stale pair of files into an existing consolidated configuration.
procedure ReadLegacyFiles(const Folder: string; Dest: TJSONObject);
var
  Doc, Rows, Field: TJSONData;
  Row, Models, Prices: TJSONObject;
  I, J: Integer;
  ID, Key: string;
  Definition: TAIProviderDefinition;

  function GetOrCreate(Parent: TJSONObject; const Name: string): TJSONObject;
  begin
    Result := Child(Parent, Name);
    if Result = nil then
    begin
      Result := TJSONObject.Create;
      Parent.Add(Name, Result);
    end;
  end;

begin
  Doc := ReadDocument(Folder + 'iBiblia.models.json');
  try
    Rows := Doc;
    if Doc is TJSONObject then Rows := TJSONObject(Doc).Find('models');
    if Rows is TJSONArray then
      for I := 0 to Rows.Count-1 do
      begin
        if not (Rows.Items[I] is TJSONObject) then Continue;
        Row := TJSONObject(Rows.Items[I]);
        ID := Trim(StringField(Row, 'name'));
        if (ID = '') or not TryBuiltinAIProvider(Trim(StringField(Row, 'provider')), Definition)
          or UsesChatGPTPlan(Definition.Id) then Continue;
        Models := GetOrCreate(Dest, Definition.Id);
        if Models.Find(ID) <> nil then Continue;
        Models := GetOrCreate(Models, ID);
        Models.Add('suggest', True);
        for Key in ['supports_struct_output', 'fast_effort'] do
        begin
          Field := Row.Find(Key);
          if Assigned(Field) then Models.Add(Key, Field.Clone);
        end;
      end;
  finally
    Doc.Free;
  end;
  Doc := ReadDocument(Folder + 'iBiblia.pricing.json');
  try
    if not (Doc is TJSONObject) then Exit;
    Prices := Child(TJSONObject(Doc), 'providers');
    if Prices = nil then Exit;
    for I := 0 to Prices.Count-1 do
    begin
      if not (Prices.Items[I] is TJSONObject) then Continue;
      Models := TJSONObject(Prices.Items[I]);
      for J := 0 to Models.Count-1 do
        if Models.Items[J] is TJSONObject then
        begin
          Row := GetOrCreate(GetOrCreate(Dest, Prices.Names[I]), Models.Names[J]);
          Row.Add('pricing', Models.Items[J].Clone);
        end;
    end;
  finally
    Doc.Free;
  end;
end;

procedure EnsureLoaded;
var Folder, Path: string; Doc, Version: TJSONData; Data: TJSONObject;
begin
  if Loaded then Exit;
  Loaded := True;
  Folder := OverridesDirectory;
  Path := Folder + OverridesFileName;
  if not FileExists(Path) then
  begin
    Providers := TJSONObject.Create;
    ReadLegacyFiles(Folder, Providers);
    Exit;
  end;
  Doc := ReadDocument(Path);
  try
    if not (Doc is TJSONObject) then Exit;
    Version := TJSONObject(Doc).Find('schema');
    if not (Version is TJSONNumber) or (TJSONNumber(Version).NumberType <> ntInteger) or
       (Version.AsInteger <> OverridesSchema) then Exit;
    Data := Child(TJSONObject(Doc), 'providers');
    if Data <> nil then Providers := TJSONObject(Data.Clone);
  finally
    Doc.Free;
  end;
end;

procedure ReloadModelOverrides;
begin
  EnterCriticalSection(OverridesLock);
  try
    FreeAndNil(Providers);
    Loaded := False;
    EnsureLoaded;
  finally
    LeaveCriticalSection(OverridesLock);
  end;
end;

{$IFDEF FPCUNIT}
procedure SetModelOverridesTestDirectory(const Folder: string);
begin
  TestFolder := Folder;
  ReloadModelOverrides;
end;
{$ENDIF}

procedure FillSuggestedModels(List: TStrings; const Provider: string);
var Names: TStringList; ProviderID: string; Models: TJSONObject; I: Integer;
begin
  if List = nil then Exit;
  Names := TStringList.Create;
  try
    EnterCriticalSection(OverridesLock);
    try
      EnsureLoaded;
      for ProviderID in BuiltinProviderIds do
      begin
        if UsesChatGPTPlan(ProviderID) or
          ((Provider <> '') and not SameText(Provider, ProviderID)) then Continue;
        Models := Child(Providers, ProviderID);
        if Models = nil then Continue;
        for I := 0 to Models.Count-1 do
          if (Models.Items[I] is TJSONObject) and Suggested(TJSONObject(Models.Items[I]))
            and (Trim(Models.Names[I]) <> '') then Names.Add(Models.Names[I]);
      end;
    finally
      LeaveCriticalSection(OverridesLock);
    end;
    // A UI list may trigger callbacks. Release the registry lock first.
    List.Assign(Names);
  finally
    Names.Free;
  end;
end;

function TryModelOverride(const Provider, Model: string; out Entry: TModelOverride): Boolean;
var ID, Effort: string; Row: TJSONObject; Flag: TJSONData;
begin
  Entry := Default(TModelOverride);
  Result := False;
  if Model = '' then Exit;
  EnterCriticalSection(OverridesLock);
  try
    EnsureLoaded;
    for ID in BuiltinProviderIds do
    begin
      if UsesChatGPTPlan(ID) or ((Provider <> '') and (ID <> Provider)) then Continue;
      Row := Child(Child(Providers, ID), Model);
      if Row = nil then Continue;
      Flag := Row.Find('supports_struct_output');
      Entry.HasJSONOverride := Assigned(Flag) and (Flag.JSONType = jtBoolean);
      if Entry.HasJSONOverride then Entry.SupportsStructOutput := Flag.AsBoolean;
      Effort := StringField(Row, 'fast_effort');
      if (Effort = 'default') or ((ID = 'OpenAI') and (Effort = 'none')) or
         ((ID = 'DeepSeek') and (Effort = 'disabled')) then Entry.FastEffort := Effort;
      if not Entry.HasJSONOverride and (Entry.FastEffort = '') and not Suggested(Row) then Continue;
      Entry.Provider := ID;
      Exit(True);
    end;
  finally
    LeaveCriticalSection(OverridesLock);
  end;
end;

function ModelPricingOverride(const Provider, Model: string): TJSONObject;
var Prices: TJSONObject;
begin
  Result := nil;
  if (Provider = '') or (Model = '') or UsesChatGPTPlan(Provider) then Exit;
  EnterCriticalSection(OverridesLock);
  try
    EnsureLoaded;
    Prices := Child(Child(Child(Providers, Provider), Model), 'pricing');
    if Assigned(Prices) then Result := TJSONObject(Prices.Clone);
  finally
    LeaveCriticalSection(OverridesLock);
  end;
end;

initialization
  InitCriticalSection(OverridesLock);
finalization
  Providers.Free;
  DoneCriticalSection(OverridesLock);
end.
