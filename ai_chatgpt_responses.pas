unit ai_chatgpt_responses;

{$mode objfpc}{$H+}

interface

uses SysUtils, fpjson;

type
  TChatGPTResponseStream = class
  private
    FLine, FEvent, FData: string;
    FSkipLF, FClosed: Boolean;
    FCompleted: TJSONObject;
    function ReadChunk(const Chunk: string): Boolean;
    procedure ProcessLine;
    procedure ProcessEvent;
  public
    destructor Destroy; override;
    function Feed(const Chunk: string): Boolean;
    function TakeCompleted: TJSONObject;
  end;

// Takes ownership of the input messages.
function ChatGPTRequestBody(const Model: string; Input: TJSONArray; const Effort: string = ''): string;
function CompleteChatGPTResponse(const AccessToken, Body: string; Timeout: Integer): TJSONObject;

implementation

uses jsonparser, jsonscanner, ai_chatgpt_http;

resourcestring
  SInvalidEvent = 'ChatGPT returned an invalid response event.';
  SIncomplete = 'The ChatGPT response did not complete. No suggestion was applied.';

function ChatGPTRequestBody(const Model: string; Input: TJSONArray; const Effort: string): string;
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
    if Effort <> '' then Request.Add('reasoning', TJSONObject.Create(['effort', Effort]));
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
var Items, Parts: TJSONArray; Item, Part, Error: TJSONObject; I, J: Integer;
  HasAnswer: Boolean;
begin
  if Reply.Find('error',Error) then RaiseChatGPTFailure(Error.Get('code',''),200);
  if (Reply.Get('status','') <> 'completed') or HasValue(Reply,'error') or
    HasValue(Reply,'incomplete_details') or not Reply.Find('output',Items) then
    raise EChatGPTRequestError.Create(SIncomplete,cfInterrupted,200);
  HasAnswer := False;
  for I := 0 to Items.Count-1 do
  begin
    if not (Items[I] is TJSONObject) then raise EChatGPTRequestError.Create(SInvalidEvent,cfInterrupted,200);
    Item := Items.Objects[I];
    if Item.Get('type','') <> 'message' then Continue;
    if (Item.Get('status','completed') <> 'completed') or not Item.Find('content',Parts) then
      raise EChatGPTRequestError.Create(SIncomplete,cfInterrupted,200);
    for J := 0 to Parts.Count-1 do
    begin
      if not (Parts[J] is TJSONObject) then raise EChatGPTRequestError.Create(SInvalidEvent,cfInterrupted,200);
      Part := Parts.Objects[J];
      if Part.Get('type','') = 'refusal' then
        raise EChatGPTRequestError.Create(SIncomplete,cfUnsupported,200);
      if (Part.Get('type','') <> 'output_text') or (Part.Find('text',jtString) = nil) then
        raise EChatGPTRequestError.Create(SIncomplete,cfInterrupted,200);
      if (Item.Get('role','assistant') = 'assistant') and (Item.Get('phase','') <> 'commentary')
        and (Trim(Part.Strings['text']) <> '') then HasAnswer := True;
    end;
  end;
  if not HasAnswer then raise EChatGPTRequestError.Create(SIncomplete,cfInterrupted,200);
end;

procedure TChatGPTResponseStream.ProcessEvent;
var Doc: TJSONData; Parser: TJSONParser; Event, Reply, Error: TJSONObject; Kind, Code: string;
begin
  if FData = '' then Exit;
  if FData = '[DONE]' then raise EChatGPTRequestError.Create(SIncomplete,cfInterrupted,200);
  Parser := TJSONParser.Create(FData,[joUTF8,joStrict]);
  try
    Doc := Parser.Parse;
  finally
    Parser.Free;
  end;
  try
    if not (Doc is TJSONObject) then raise EChatGPTRequestError.Create(SInvalidEvent,cfInterrupted,200);
    Event := TJSONObject(Doc);
    Kind := Event.Get('type','');
    if (Kind = '') or ((FEvent <> '') and (FEvent <> Kind)) then
      raise EChatGPTRequestError.Create(SInvalidEvent,cfInterrupted,200);
    case Kind of
      'response.failed','error','response.incomplete','response.cancelled':
        begin
          Code := Event.Get('code','');
          if Event.Find('response',Reply) then Event := Reply;
          if Event.Find('error',Error) then Code := Error.Get('code',Code);
          RaiseChatGPTFailure(Code,200);
        end;
      'response.completed':
        begin
          if not Event.Find('response',Reply) then raise EChatGPTRequestError.Create(SInvalidEvent,cfInterrupted,200);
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

function TChatGPTResponseStream.ReadChunk(const Chunk: string): Boolean;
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

function TChatGPTResponseStream.Feed(const Chunk: string): Boolean;
begin
  if FClosed then raise EChatGPTRequestError.Create(SIncomplete,cfInterrupted,200);
  try
    Result := ReadChunk(Chunk);
  except
    // Once any event failed, no subsequent bytes may produce a suggestion.
    // Parser diagnostics can contain the user's text.
    FClosed := True;
    FLine := '';
    FData := '';
    FEvent := '';
    FreeAndNil(FCompleted);
    if ExceptObject is EChatGPTRequestError then raise;
    raise EChatGPTRequestError.Create(SInvalidEvent,cfInterrupted,200);
  end;
end;

function TChatGPTResponseStream.TakeCompleted: TJSONObject;
begin
  FClosed := True;
  if FCompleted = nil then raise EChatGPTRequestError.Create(SIncomplete,cfInterrupted,200);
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
