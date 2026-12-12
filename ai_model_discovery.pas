unit ai_model_discovery;

{$mode objfpc}{$H+}

interface

uses Classes, SysUtils, ai_providers;

const
  AIModelCacheHours = 24;

function LoadCachedModels(const Provider: TAIProviderDefinition; const ApiKey: string;
  Names: TStrings; out FetchedAt: TDateTime; const CacheDirectory: string = ''): Boolean;
procedure RefreshProviderModels(const Provider: TAIProviderDefinition; const ApiKey: string;
  Names: TStrings; const CacheDirectory: string = '');

implementation

uses DateUtils, StrUtils, fpjson, jsonparser, hmac, sha1, export_file_staging, ai_provider_http;

resourcestring
  SInvalidList = 'The provider returned an invalid model list.';
  SInvalidPage = 'The provider returned an invalid model-list continuation.';
  SNoTextModels = 'The provider returned no compatible text-generation models.';

function NewModelList: TStringList;
begin
  Result := TStringList.Create;
  Result.UseLocale := False;
  Result.CaseSensitive := True;
  Result.Sorted := True;
  Result.Duplicates := dupIgnore;
end;

function CacheFile(const Provider: TAIProviderDefinition; const Base, ApiKey, Directory: string): string;
const
  SHA1BlockBytes = 64;
var
  Folder, Identity, CacheKey: string;
  Digest: TSHA1Digest;
begin
  Folder := Directory;
  if Folder = '' then
  begin
    {$IFDEF MSWINDOWS}
    Folder := GetEnvironmentVariable('LOCALAPPDATA');
    if Folder = '' then Folder := GetAppConfigDir(False);
    {$ELSE}
    Folder := GetEnvironmentVariable('XDG_CACHE_HOME');
    if Folder = '' then Folder := IncludeTrailingPathDelimiter(GetUserDir) + '.cache';
    {$ENDIF}
    Folder := IncludeTrailingPathDelimiter(Folder) + 'iBiblia' + PathDelim + 'model-cache';
  end;
  // The credential keys an opaque name scoped to this provider and endpoint.
  // Neither the credential, a standalone key fingerprint nor the endpoint enters the file.
  CacheKey := ApiKey + #1;
  // FPC 3.2.2 uses the original length even after reducing a long HMAC key.
  // Perform the standard reduction here so the RTL never overruns its pads.
  if Length(CacheKey) > SHA1BlockBytes then
  begin
    Digest := SHA1String(CacheKey);
    SetString(CacheKey, PAnsiChar(@Digest[0]), SizeOf(Digest));
  end;
  Identity := HMACSHA1(CacheKey, LowerCase(Provider.Id) + #0 + Base + #0 + IntToStr(Ord(Provider.Protocol)));
  Result := IncludeTrailingPathDelimiter(Folder) + Identity + '.json';
end;

function UsableName(const Value, ApiKey: string): Boolean;
var C: Char;
begin
  Result := (Value <> '') and (Length(Value) <= 1024) and (Value <> ApiKey) and
    ((Length(ApiKey) < 8) or (Pos(ApiKey, Value) = 0));
  if Result then
    for C in Value do
      if (Ord(C) <= 32) or (Ord(C) = 127) then Exit(False);
end;

function LoadCachedModels(const Provider: TAIProviderDefinition; const ApiKey: string;
  Names: TStrings; out FetchedAt: TDateTime; const CacheDirectory: string): Boolean;
var
  Path, Value: string;
  Stamp: Int64;
  I: Integer;
  Stream: TFileStream;
  Doc, Rows, Row: TJSONData;
  Cached: TStringList;
begin
  Result := False;
  FetchedAt := 0;
  Path := CacheFile(Provider, NormalizeProviderBaseURL(Provider.BaseURL), ApiKey, CacheDirectory);
  if not FileExists(Path) then Exit;
  Doc := nil;
  Cached := NewModelList;
  try
    try
      Stream := TFileStream.Create(Path, fmOpenRead or fmShareDenyNone);
      try
        if Stream.Size > 16 * 1024 * 1024 then Exit;
        Doc := GetJSON(Stream);
      finally
        Stream.Free;
      end;
      if not (Doc is TJSONObject) or (TJSONObject(Doc).Get('schema', 0) <> 1) then Exit;
      Stamp := TJSONObject(Doc).Get('fetched_at', Int64(0));
      if Stamp <= 0 then Exit;
      Rows := TJSONObject(Doc).Find('models');
      if not (Rows is TJSONArray) then Exit;
      for I := 0 to Rows.Count - 1 do
      begin
        Row := Rows.Items[I];
        if Row.JSONType <> jtString then Exit;
        Value := Row.AsString;
        if not UsableName(Value, ApiKey) then Exit;
        Cached.Add(Value);
      end;
      if Cached.Count = 0 then Exit;
      FetchedAt := UnixToDateTime(Stamp, False);
      Names.Assign(Cached);
      Result := True;
    except
      // An unavailable or interrupted old cache does not prevent live discovery.
      on E: Exception do FetchedAt := 0;
    end;
  finally
    Cached.Free;
    Doc.Free;
  end;
end;

procedure SaveCache(const Path: string; Names: TStrings);
var
  Stage: TExportFileStaging;
  Stream: TFileStream;
  Doc: TJSONObject;
  Rows: TJSONArray;
  Encoded, Model: string;
begin
  if not ForceDirectories(ExtractFileDir(Path)) then RaiseLastOSError;
  Stage := TExportFileStaging.Create(Path);
  try
    Doc := TJSONObject.Create(['schema', 1, 'fetched_at', DateTimeToUnix(Now, False)]);
    try
      Rows := TJSONArray.Create;
      Doc.Add('models', Rows);
      for Model in Names do Rows.Add(Model);
      Encoded := Doc.AsJSON;
    finally
      Doc.Free;
    end;
    Stream := TFileStream.Create(Stage.StagingFileName, fmCreate);
    try
      Stream.WriteBuffer(Encoded[1], Length(Encoded));
    finally
      Stream.Free;
    end;
    Stage.Publish;
  finally
    Stage.Free;
  end;
end;

function KnownNonChatModel(const Id: string): Boolean;
const
  Families: array[0..16] of string = ('text-embedding-', 'text-moderation-',
    'omni-moderation-', 'whisper-', 'tts-', 'dall-e-', 'gpt-image-', 'chatgpt-image-',
    'sora-', 'gpt-realtime', 'gpt-audio', 'gpt-4o-realtime-', 'gpt-4o-mini-realtime-',
    'gpt-4o-audio-', 'gpt-4o-mini-audio-', 'gpt-4o-transcribe', 'gpt-4o-mini-transcribe');
var Prefix: string;
begin
  for Prefix in Families do
    if AnsiStartsText(Prefix, Id) then Exit(True);
  Result := AnsiStartsText('gpt-4o-mini-tts', Id) or AnsiStartsText('gpt-3.5-turbo-instruct', Id) or
    SameText(Id, 'babbage-002') or SameText(Id, 'davinci-002');
end;

function ArrayContains(Items: TJSONData; const Wanted: string): Boolean;
var I: Integer;
begin
  if Items is TJSONArray then
    for I := 0 to Items.Count - 1 do
      if (Items.Items[I].JSONType = jtString) and (Items.Items[I].AsString = Wanted) then Exit(True);
  Result := False;
end;

function ReadPage(const Response, ApiKey: string; const Provider: TAIProviderDefinition;
  Names: TStringList): string;
var
  Doc, Rows, Row, Field: TJSONData;
  Obj, Model, Metadata: TJSONObject;
  Id, LastId: string;
  I: Integer;
begin
  Result := '';
  try
    Doc := GetJSON(Response);
  except
    raise EConvertError.Create(SInvalidList);
  end;
  try
    if not (Doc is TJSONObject) then raise EConvertError.Create(SInvalidList);
    Obj := TJSONObject(Doc);
    if Provider.Protocol = appGemini then Rows := Obj.Find('models') else Rows := Obj.Find('data');
    if not (Rows is TJSONArray) then raise EConvertError.Create(SInvalidList);
    LastId := '';
    for I := 0 to Rows.Count - 1 do
    begin
      Row := Rows.Items[I];
      if not (Row is TJSONObject) then raise EConvertError.Create(SInvalidList);
      Model := TJSONObject(Row);
      if Provider.Protocol = appGemini then
      begin
        if not ArrayContains(Model.Find('supportedGenerationMethods'), 'generateContent') then Continue;
        Id := Model.Get('name', '');
        if not AnsiStartsStr('models/', Id) then Continue;
        Delete(Id, 1, Length('models/'));
      end
      else
      begin
        Id := Model.Get('id', '');
        LastId := Id;
        Field := Model.Find('output_modalities');
        Metadata := Model.Get('architecture', TJSONObject(nil));
        if (Field = nil) and (Metadata <> nil) then Field := Metadata.Find('output_modalities');
        if (Field <> nil) and not ArrayContains(Field, 'text') then Continue;
        if Provider.IsBuiltin and SameText(Provider.Id, 'OpenAI') and KnownNonChatModel(Id) then Continue;
      end;
      if UsableName(Id, ApiKey) then Names.Add(Id);
    end;
    if Provider.Protocol = appGemini then Result := Obj.Get('nextPageToken', '')
    else if Obj.Get('has_more', False) then
    begin
      Result := Obj.Get('last_id', LastId);
      if Result = '' then raise EConvertError.Create(SInvalidPage);
    end;
  finally
    Doc.Free;
  end;
end;

function EncodeQueryValue(const Value: string): string;
var C: Char;
begin
  Result := '';
  for C in Value do
    if C in ['a'..'z','A'..'Z','0'..'9','-','_','.','~'] then Result := Result + C
    else Result := Result + '%' + IntToHex(Ord(C), 2);
end;

procedure RefreshProviderModels(const Provider: TAIProviderDefinition; const ApiKey: string;
  Names: TStrings; const CacheDirectory: string);
const
  DiscoveryTimeoutMs = 15000;
var
  Base, URL, Next, Response: string;
  SeenPages, Found: TStringList;
begin
  Base := NormalizeProviderBaseURL(Provider.BaseURL);
  URL := Base + '/models';
  if Provider.Protocol = appGemini then URL := URL + '?pageSize=1000';
  SeenPages := NewModelList;
  Found := NewModelList;
  try
    repeat
      Response := ProviderRequest(URL, 'GET', ApiKey, '', Provider.Protocol = appGemini, DiscoveryTimeoutMs);
      Next := ReadPage(Response, ApiKey, Provider, Found);
      if Next = '' then Break;
      if (Length(Next) > 8192) or (SeenPages.Count >= 500) or (SeenPages.IndexOf(Next) >= 0) or
         (Next = ApiKey) or ((Length(ApiKey) >= 8) and (Pos(ApiKey, Next) > 0)) then
        raise EConvertError.Create(SInvalidPage);
      SeenPages.Add(Next);
      if Provider.Protocol = appGemini then URL := Base + '/models?pageSize=1000&pageToken='
      else URL := Base + '/models?after=';
      URL := URL + EncodeQueryValue(Next);
    until False;
    if Found.Count = 0 then raise EConvertError.Create(SNoTextModels);
    Names.Assign(Found);
    try
      SaveCache(CacheFile(Provider, Base, ApiKey, CacheDirectory), Found);
    except
      // Keep fresh remote results usable on machines with a read-only cache directory.
      on E: Exception do ;
    end;
  finally
    Found.Free;
    SeenPages.Free;
  end;
end;

end.
