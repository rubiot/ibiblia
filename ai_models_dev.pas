unit ai_models_dev;

{$mode objfpc}{$H+}

interface

uses
  SysUtils, fpjson;

type
  TModelsDevFetch = function(const URL: string): string;

function ModelsDevSupported(const Provider: string): Boolean;
// Returns a caller-owned copy, never a reference into a replaceable catalog.
function ModelsDevModel(const Provider, Model: string): TJSONObject;
function ModelsDevUpdatedUTC(const Provider: string): TDateTime;
procedure ReloadModelsDev(const Provider: string);
// Worker only. Fetches public metadata, using no account, model ID or API key.
function RefreshModelsDev(const Provider: string; Fetch: TModelsDevFetch = nil): Boolean;
{$IFDEF FPCUNIT}
procedure SetModelsDevTestPaths(const BundledPath, CachePath: string);
{$ENDIF}

implementation

uses
  Classes, DateUtils, Math, jsonparser, ai_provider_http, ai_chatgpt_crypto,
  export_file_staging;

const
  BaseURL = 'https://models.dev/experimental/v2.0/';
  MaxBytes = 4 * 1024 * 1024;
  MaxModels = 5000;
  Providers: array[0..3] of string = ('OpenAI', 'Google', 'DeepSeek', 'ChatGPT');
  Shards: array[0..3] of string = ('openai', 'google', 'deepseek', 'openai-chatgpt');

type
  TCatalog = record
    Loaded: Boolean;
    UpdatedUTC: TDateTime;
    Models: TJSONObject;
  end;

var
  Catalogs: array[0..3] of TCatalog;
  CatalogLock: TRTLCriticalSection;
  {$IFDEF FPCUNIT}
  TestBundle, TestCache: string;
  {$ENDIF}

function ProviderIndex(const Provider: string): Integer;
var I: Integer;
begin
  for I := Low(Providers) to High(Providers) do
    if Provider = Providers[I] then Exit(I);
  Result := -1;
end;

function ModelsDevSupported(const Provider: string): Boolean;
begin
  Result := ProviderIndex(Provider) >= 0;
end;

function CatalogPath(Index: Integer; Cache: Boolean): string;
var Folder: string;
begin
  if Cache then
  begin
    {$IFDEF FPCUNIT}
    Folder := TestCache;
    if Folder = '' then Exit('');
    {$ELSE}
    {$IFDEF MSWINDOWS}
    Folder := GetEnvironmentVariable('LOCALAPPDATA');
    if Folder = '' then Folder := GetAppConfigDir(False);
    {$ELSE}
    Folder := GetEnvironmentVariable('XDG_CACHE_HOME');
    if Folder = '' then Folder := IncludeTrailingPathDelimiter(GetUserDir) + '.cache';
    {$ENDIF}
    Folder := IncludeTrailingPathDelimiter(Folder) + 'iBiblia' + PathDelim + 'modelsdev';
    {$ENDIF}
  end
  else
  begin
    Folder := ExtractFilePath(ParamStr(0)) + 'modelsdev';
    {$IFDEF FPCUNIT}
    Folder := ExpandFileName(ExtractFilePath(ParamStr(0)) + '..' + PathDelim + 'modelsdev');
    if TestBundle <> '' then Folder := TestBundle;
    {$ENDIF}
  end;
  Result := IncludeTrailingPathDelimiter(Folder) + Shards[Index] + '.json';
end;

function ReadFileBytes(const Path: string): string;
var Stream: TFileStream;
begin
  Result := '';
  if (Path = '') or not FileExists(Path) then Exit;
  try
    Stream := TFileStream.Create(Path, fmOpenRead or fmShareDenyNone);
    try
      if (Stream.Size < 2) or (Stream.Size > MaxBytes) then Exit;
      SetLength(Result, Stream.Size);
      Stream.ReadBuffer(Result[1], Length(Result));
    finally
      Stream.Free;
    end;
  except
    on Exception do Result := '';
  end;
end;

function HasText(Values: TJSONArray): Boolean;
var I: Integer;
begin
  Result := False;
  if Values = nil then Exit;
  for I := 0 to Values.Count-1 do
    if (Values[I].JSONType = jtString) and (Values.Strings[I] = 'text') then Exit(True);
end;

function ValidBaseRate(Rate: TJSONObject): Boolean;
var Price: TJSONData;
begin
  Result := False;
  if Rate = nil then Exit;
  Price := Rate.Find('price');
  Result := Assigned(Price) and (Price.JSONType = jtNumber) and
    (Price.AsFloat >= 0) and not IsInfinite(Price.AsFloat) and not IsNan(Price.AsFloat);
end;

function ValidReasoning(Field: TJSONData): Boolean;
var Controls: TJSONObject; Value: TJSONData; I: Integer;
begin
  Result := False;
  if not (Field is TJSONObject) then Exit;
  Controls := TJSONObject(Field);
  Value := Controls.Find('supported');
  if (Value = nil) or (Value.JSONType <> jtBoolean) then Exit;
  Value := Controls.Find('toggle');
  if Assigned(Value) and (Value.JSONType <> jtBoolean) then Exit;
  Value := Controls.Find('effort');
  if Assigned(Value) then
  begin
    if not (Value is TJSONArray) then Exit;
    for I := 0 to Value.Count-1 do
      if Value.Items[I].JSONType <> jtString then Exit;
  end;
  Result := True;
end;

function ParseCatalog(const Data, Shard: string; ExpectedCount: Integer = -1): TJSONObject;
var
  Doc, Flag: TJSONData;
  Rows, Row, Modalities, Caps, Fields, TextRates, Cost, Details, Allowed: TJSONObject;
  I: Integer;
  ID: string;
begin
  Result := nil;
  if (Length(Data) < 2) or (Length(Data) > MaxBytes) then Exit;
  Doc := nil;
  Allowed := nil;
  try
    try
      Doc := GetJSON(Data);
      if not (Doc is TJSONObject) or (TJSONObject(Doc).Get('id', '') <> Shard) then Exit;
      Rows := TJSONObject(Doc).Objects['models'];
      if (Rows.Count < 1) or (Rows.Count > MaxModels) or
         ((ExpectedCount >= 0) and (Rows.Count <> ExpectedCount)) then Exit;
      Allowed := TJSONObject.Create;
      for I := 0 to Rows.Count-1 do
      begin
        ID := Rows.Names[I];
        if not (Rows.Items[I] is TJSONObject) then Exit;
        Row := TJSONObject(Rows.Items[I]);
        if (ID = '') or (Length(ID) > 1024) or (Row.Get('id', '') <> ID) then Exit;
        if Row.Get('type', '') <> 'chat' then Continue;
        Modalities := Row.Objects['modalities'];
        if not HasText(Modalities.Arrays['input']) or not HasText(Modalities.Arrays['output']) then Continue;
        Caps := Row.Objects['capabilities'];
        // Only copy the fields consumed by the app. No provider URLs, headers,
        // experimental modes or request bodies from the public catalog.
        Details := TJSONObject.Create(['id', ID]);
        Allowed.Add(ID, Details);
        Fields := TJSONObject.Create;
        Details.Add('capabilities', Fields);
        Flag := Caps.Find('structured_output');
        if Assigned(Flag) then
        begin
          if Flag.JSONType <> jtBoolean then Exit;
          Fields.Add('structured_output', Flag.AsBoolean);
        end;
        Flag := Caps.Find('reasoning');
        if Assigned(Flag) then
        begin
          if not ValidReasoning(Flag) then Exit;
          Fields.Add('reasoning', Flag.Clone);
        end;
        if (Shard = 'openai-chatgpt') or (Row.Find('cost') = nil) then Continue;
        Cost := Row.Objects['cost'];
        TextRates := Cost.Objects['text'];
        if not ValidBaseRate(TextRates.Objects['input']) or
           not ValidBaseRate(TextRates.Objects['output']) then Exit;
        Fields := TJSONObject.Create;
        Details.Add('cost', Fields);
        Fields.Add('text', TextRates.Clone);
        Flag := Cost.Find('multipliers');
        if Assigned(Flag) then
        begin
          if not (Flag is TJSONArray) then Exit;
          Fields.Add('multipliers', Flag.Clone);
        end;
      end;
      if Allowed.Count = 0 then Exit;
      Result := Allowed;
      Allowed := nil;
    except
      on Exception do Result := nil;
    end;
  finally
    Allowed.Free;
    Doc.Free;
  end;
end;

procedure EnsureLoaded(Index: Integer);
var Path: string; Stamp: TDateTime;
begin
  if Catalogs[Index].Loaded then Exit;
  Catalogs[Index].Loaded := True;
  Path := CatalogPath(Index, True);
  Catalogs[Index].Models := ParseCatalog(ReadFileBytes(Path), Shards[Index]);
  if Catalogs[Index].Models = nil then
    Catalogs[Index].Models := ParseCatalog(ReadFileBytes(CatalogPath(Index,False)), Shards[Index])
  else if FileAge(Path, Stamp) then
    Catalogs[Index].UpdatedUTC := LocalTimeToUniversal(Stamp);
end;

function ModelsDevModel(const Provider, Model: string): TJSONObject;
var Index: Integer; Row: TJSONData;
begin
  Result := nil;
  Index := ProviderIndex(Provider);
  if (Index < 0) or (Model = '') then Exit;
  EnterCriticalSection(CatalogLock);
  try
    EnsureLoaded(Index);
    if Catalogs[Index].Models = nil then Exit;
    Row := Catalogs[Index].Models.Find(Model);
    if (Row is TJSONObject) and (TJSONObject(Row).Strings['id'] = Model) then
      Result := TJSONObject(Row.Clone);
  finally
    LeaveCriticalSection(CatalogLock);
  end;
end;

function ModelsDevUpdatedUTC(const Provider: string): TDateTime;
var Index: Integer;
begin
  Result := 0;
  Index := ProviderIndex(Provider);
  if Index < 0 then Exit;
  EnterCriticalSection(CatalogLock);
  try
    EnsureLoaded(Index);
    Result := Catalogs[Index].UpdatedUTC;
  finally
    LeaveCriticalSection(CatalogLock);
  end;
end;

procedure ReloadModelsDev(const Provider: string);
var Index: Integer;
begin
  Index := ProviderIndex(Provider);
  if Index < 0 then Exit;
  EnterCriticalSection(CatalogLock);
  try
    Catalogs[Index].Models.Free;
    Catalogs[Index] := Default(TCatalog);
  finally
    LeaveCriticalSection(CatalogLock);
  end;
end;

function PublicGET(const URL: string): string;
begin
  Result := ProviderRequest(URL, 'GET', '', '', False, 15000, MaxBytes);
end;

function RefreshModelsDev(const Provider: string; Fetch: TModelsDevFetch): Boolean;
var
  Index, Size, Count: Integer;
  Shard, Path, Data, Hash, URL: string;
  Manifest: TJSONData;
  Entry, Models: TJSONObject;
  Stage: TExportFileStaging;
  Stream: TFileStream;

  function Matches(const Bytes: string): Boolean;
  begin
    Result := (Length(Bytes) = Size) and (Copy(SHA256Hex(Bytes), 1, 16) = Hash);
  end;

begin
  Result := False;
  Index := ProviderIndex(Provider);
  if Index < 0 then Exit;
  if not Assigned(Fetch) then Fetch := @PublicGET;
  try
    Path := CatalogPath(Index, True);
    if Path = '' then Exit;
    Shard := Shards[Index];
    URL := BaseURL + 'index.json';
    if Shard = 'openai-chatgpt' then URL := URL + '?include=openai-chatgpt';
    Data := Fetch(URL);
    if (Length(Data) < 2) or (Length(Data) > MaxBytes) then Exit;
    Manifest := GetJSON(Data);
    try
      if not (Manifest is TJSONObject) or (TJSONObject(Manifest).Integers['version'] <> 1) then Exit;
      Entry := TJSONObject(Manifest).Objects['providers'].Objects[Shard];
      if Entry.Strings['id'] <> Shard then Exit;
      Hash := Entry.Strings['hash'];
      Size := Entry.Integers['bytes'];
      Count := Entry.Integers['model_count'];
      if (Length(Hash) <> 16) or (Size < 2) or (Size > MaxBytes) or
         (Count < 1) or (Count > MaxModels) then Exit;
    finally
      Manifest.Free;
    end;
    Data := ReadFileBytes(Path);
    if not Matches(Data) then Data := ReadFileBytes(CatalogPath(Index, False));
    if not Matches(Data) then Data := Fetch(BaseURL + 'providers/' + Shard + '.json');
    if not Matches(Data) then Exit;
    Models := ParseCatalog(Data, Shard, Count);
    if Models = nil then Exit;
    Models.Free;
    if not ForceDirectories(ExtractFileDir(Path)) then Exit;
    Stage := TExportFileStaging.Create(Path);
    try
      Stream := TFileStream.Create(Stage.StagingFileName, fmCreate);
      try
        Stream.WriteBuffer(Data[1], Length(Data));
      finally
        Stream.Free;
      end;
      Stage.Publish;
      Result := True;
    finally
      Stage.Free;
    end;
  except
    // A failed download or write must not replace the previous working file.
    on Exception do Result := False;
  end;
end;

{$IFDEF FPCUNIT}
procedure SetModelsDevTestPaths(const BundledPath, CachePath: string);
var Provider: string;
begin
  TestBundle := BundledPath;
  TestCache := CachePath;
  for Provider in Providers do ReloadModelsDev(Provider);
end;
{$ENDIF}

procedure FreeCatalogs;
var Provider: string;
begin
  for Provider in Providers do ReloadModelsDev(Provider);
end;

initialization
  InitCriticalSection(CatalogLock);
finalization
  FreeCatalogs;
  DoneCriticalSection(CatalogLock);
end.
