unit ai_chatgpt_responses;

{$mode objfpc}{$H+}

interface

uses SysUtils, fpjson;

type
  TChatGPTResponseStream = class
  private
    FLine, FEvent, FData: string;
    FSkipLF: Boolean;
    FCompleted: TJSONObject;
    procedure ProcessLine;
    procedure ProcessEvent;
  public
    destructor Destroy; override;
    function Feed(const Chunk: string): Boolean;
    function TakeCompleted: TJSONObject;
  end;

// Takes ownership of the input messages.
function ChatGPTRequestBody(const Model: string; Input: TJSONArray): string;
function CompleteChatGPTResponse(const AccessToken, Body: string; Timeout: Integer): TJSONObject;

implementation

uses jsonparser, jsonscanner, ai_chatgpt_http;

resourcestring
  SInvalidEvent = 'ChatGPT returned an invalid response event.';
  SIncomplete = 'The ChatGPT response did not complete. No suggestion was applied.';

function ChatGPTRequestBody(const Model: string; Input: TJSONArray): string;
var Request, Message: TJSONObject; I: Integer;
begin
  Request := TJSONObject.Create;
  try
    Request.Add('input',Input);
    for I := 0 to Input.Count-1 do
    begin
      Message := Input.Objects[I];
      if SameText(Message.Get('role',''),'system') then Message.Strings['role'] := 'developer';
    end;
    Request.Add('model',Model);
    Request.Add('store',False);
    Request.Add('stream',True);
    Result := Request.AsJSON;
  finally
    Request.Free;
  end;
end;

destructor TChatGPTResponseStream.Destroy;
begin
  FCompleted.Free;
  inherited Destroy;
end;

function HasValue(Obj: TJSONObject; const Name: string): Boolean;
var Value: TJSONData;
begin
  Value := Obj.Find(Name);
  Result := (Value <> nil) and (Value.JSONType <> jtNull);
end;

procedure RequireCompleted(Reply: TJSONObject);
var Items, Parts: TJSONArray; Item, Part: TJSONObject; I, J: Integer;
begin
  if (Reply.Get('status','') <> 'completed') or HasValue(Reply,'error') or
    HasValue(Reply,'incomplete_details') or not Reply.Find('output',Items) then
    raise EChatGPTRequestError.Create(SIncomplete);
  for I := 0 to Items.Count-1 do
  begin
    if not (Items[I] is TJSONObject) then raise EChatGPTRequestError.Create(SInvalidEvent);
    Item := Items.Objects[I];
    if Item.Get('type','') <> 'message' then Continue;
    if (Item.Get('status','completed') <> 'completed') or not Item.Find('content',Parts) then
      raise EChatGPTRequestError.Create(SIncomplete);
    for J := 0 to Parts.Count-1 do
    begin
      if not (Parts[J] is TJSONObject) then raise EChatGPTRequestError.Create(SInvalidEvent);
      Part := Parts.Objects[J];
      if (Part.Get('type','') <> 'output_text') or (Part.Find('text',jtString) = nil) then
        raise EChatGPTRequestError.Create(SIncomplete);
    end;
  end;
end;

procedure TChatGPTResponseStream.ProcessEvent;
var Doc: TJSONData; Parser: TJSONParser; Event, Reply, Error: TJSONObject; Kind, Code: string;
begin
  if FData = '' then Exit;
  if FData = '[DONE]' then raise EChatGPTRequestError.Create(SIncomplete);
  try
    Parser := TJSONParser.Create(FData,[joUTF8,joStrict]);
    try
      Doc := Parser.Parse;
    finally
      Parser.Free;
    end;
  except
    on E: Exception do raise EChatGPTRequestError.Create(SInvalidEvent);
  end;
  try
    if not (Doc is TJSONObject) then raise EChatGPTRequestError.Create(SInvalidEvent);
    Event := TJSONObject(Doc);
    Kind := Event.Get('type','');
    if (Kind = '') or ((FEvent <> '') and (FEvent <> Kind)) then
      raise EChatGPTRequestError.Create(SInvalidEvent);
    case Kind of
      'response.failed','error':
        begin
          Code := Event.Get('code','');
          if Event.Find('response',Reply) then Event := Reply;
          if Event.Find('error',Error) then Code := Error.Get('code','');
          RaiseChatGPTFailure(Code);
        end;
      'response.incomplete','response.cancelled':
        raise EChatGPTRequestError.Create(SIncomplete);
      'response.completed':
        begin
          if not Event.Find('response',Reply) then raise EChatGPTRequestError.Create(SInvalidEvent);
          RequireCompleted(Reply);
          // The terminal snapshot already contains the assembled text and usage.
          // Earlier deltas must never be applied or appended a second time.
          FCompleted := TJSONObject(Event.Extract('response'));
        end;
    end;
  finally
    Doc.Free;
  end;
end;

procedure TChatGPTResponseStream.ProcessLine;
var P, Start: Integer; Field: string;
begin
  if FLine = '' then
  begin
    ProcessEvent;
    FEvent := '';
    FData := '';
    Exit;
  end;
  P := Pos(':',FLine);
  if P <= 1 then Exit;
  Field := Copy(FLine,1,P-1);
  Start := P+1;
  if (Start <= Length(FLine)) and (FLine[Start] = ' ') then Inc(Start);
  if Field = 'event' then FEvent := Copy(FLine,Start,MaxInt)
  else if Field = 'data' then
  begin
    if FData <> '' then FData := FData + #10;
    FData := FData + Copy(FLine,Start,MaxInt);
  end;
end;

function TChatGPTResponseStream.Feed(const Chunk: string): Boolean;
var I, Start: Integer;
begin
  if Assigned(FCompleted) then Exit(True);
  // Work on raw bytes until a complete event, including across CR/LF and UTF-8 splits.
  Start := 1;
  for I := 1 to Length(Chunk) do
  begin
    if FSkipLF then
    begin
      FSkipLF := False;
      if Chunk[I] = #10 then
      begin
        Start := I+1;
        Continue;
      end;
    end;
    if not (Chunk[I] in [#10,#13]) then Continue;
    FLine := FLine + Copy(Chunk,Start,I-Start);
    ProcessLine;
    if Assigned(FCompleted) then Exit(True);
    FLine := '';
    FSkipLF := Chunk[I] = #13;
    Start := I+1;
  end;
  FLine := FLine + Copy(Chunk,Start,MaxInt);
  Result := False;
end;

function TChatGPTResponseStream.TakeCompleted: TJSONObject;
begin
  if FCompleted = nil then raise EChatGPTRequestError.Create(SIncomplete);
  Result := FCompleted;
  FCompleted := nil;
end;

function CompleteChatGPTResponse(const AccessToken, Body: string; Timeout: Integer): TJSONObject;
var Decoder: TChatGPTResponseStream;
begin
  Decoder := TChatGPTResponseStream.Create;
  try
    StreamChatGPTResponse(AccessToken,Body,Timeout,@Decoder.Feed);
    Result := Decoder.TakeCompleted;
  finally
    Decoder.Free;
  end;
end;

end.
