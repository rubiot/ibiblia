unit ai_batch_work_item;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Verse;

type
  TAssociationBatchMode = (abmUnassociated, abmComplete, abmRedo);
  TAssociationBatchSummary = record
    Unassociated, Partial, Complete, Unavailable: Integer;
  end;
  TAssociationVerseState = (avsUnknown, avsUnassociated, avsPartial, avsComplete,
    avsUnavailable);

  TVerseData = record
    ReferenceID: string;
    ReferenceName: string;
    OriginalText: string;
    TranslatedText: string;
    Associations: string;
    Comments: string;
    Status: Integer;
  end;

  TAIBatchWorkItem = class
  private
    FTokenizerVersion: Integer;
    FVerseData: TVerseData;
    FAssociationMode: TAssociationBatchMode;
    FAssociationState: TAssociationVerseState;
    FValidatedPairs: string;
  public
    constructor Create(ATokenizerVersion: Integer; const AVerseData: TVerseData);
    procedure CreateTempVersePair(out Verse: TVerse; out VersePair: TVerse);
    property VerseData: TVerseData read FVerseData;
  end;

  TAIBatchWorkItemList = class(TList)
  private
    function GetItem(Index: Integer): TAIBatchWorkItem;
  public
    destructor Destroy; override;
    procedure AddItem(Item: TAIBatchWorkItem);
    function ExtractItem(Index: Integer): TAIBatchWorkItem;
    property Items[Index: Integer]: TAIBatchWorkItem read GetItem; default;
  end;

function CountAssociationVerses(Items: TAIBatchWorkItemList): TAssociationBatchSummary;
function EligibleAssociationCount(const Summary: TAssociationBatchSummary;
  Mode: TAssociationBatchMode): Integer;
function FilterAssociationItems(Items: TAIBatchWorkItemList;
  Mode: TAssociationBatchMode): Integer;

implementation

uses
  ONTTokenizer, Syntagm, verse_render_buffer;

function InspectWords(AVerse: TVerse; out HasFreeWord: Boolean): Boolean;
var
  Word: TSyntagm;
begin
  Result := False;
  HasFreeWord := False;
  for Word in AVerse.Syntagms do
    if Word.Kind = skSyntagm then
    begin
      Result := True;
      // IsAssociated also checks whether the verse is attached to a UI panel.
      if Word.Pairs.Empty then
      begin
        HasFreeWord := True;
        Exit;
      end;
    end;
end;

function ClassifyAssociationVerse(Item: TAIBatchWorkItem;
  Buffer: TVerseRenderBuffer): TAssociationVerseState;
var
  SourceFree, TargetFree: Boolean;
  Member, Other: TSyntagm;
begin
  Result := avsUnavailable;
  Buffer.SetTokenizerVersion(Item.FTokenizerVersion);
  with Item.FVerseData do
    if Associations.IsEmpty then
      Buffer.LoadTexts(OriginalText, TranslatedText)
    else
      Buffer.LoadPair(OriginalText, TranslatedText, Associations);
  if not InspectWords(Buffer.SourceVerse, SourceFree) or
     not InspectWords(Buffer.DestinationVerse, TargetFree) then
    Exit;
  if Item.FVerseData.Associations.IsEmpty then
    Exit(avsUnassociated);
  if not Buffer.SourceVerse.HasAssociations then
    Exit;

  // Reusing a destination in two groups can leave a one-way link on the source.
  for Member in Buffer.SourceVerse.Syntagms do
    for Other in Member.Pairs do
      if Other.Pairs.IndexOf(Member) < 0 then
        Exit;
  if not SourceFree or not TargetFree then
    Exit(avsComplete);

  // LoadPair validated the groups independently of their serialized order.
  Item.FValidatedPairs := Buffer.SourceVerse.Pairs;
  Result := avsPartial;
end;

function AssociationState(Item: TAIBatchWorkItem;
  var Buffer: TVerseRenderBuffer): TAssociationVerseState;
begin
  if not Assigned(Item) then
    Exit(avsUnavailable);
  if Item.FAssociationState = avsUnknown then
  begin
    if not Assigned(Buffer) then
      Buffer := TVerseRenderBuffer.Create;
    try
      Item.FAssociationState := ClassifyAssociationVerse(Item, Buffer);
    except
      // Malformed stored associations must never turn into a blank verse pair.
      on E: Exception do
      begin
        FreeAndNil(Buffer);
        Item.FAssociationState := avsUnavailable;
      end;
    end;
  end;
  Result := Item.FAssociationState;
end;

function CountAssociationVerses(Items: TAIBatchWorkItemList): TAssociationBatchSummary;
var
  Buffer: TVerseRenderBuffer;
  I: Integer;
begin
  Result := Default(TAssociationBatchSummary);
  if not Assigned(Items) then Exit;
  Buffer := nil;
  try
    for I := 0 to Items.Count - 1 do
      case AssociationState(Items[I], Buffer) of
        avsUnassociated: Inc(Result.Unassociated);
        avsPartial: Inc(Result.Partial);
        avsComplete: Inc(Result.Complete);
      else
        Inc(Result.Unavailable);
      end;
  finally
    Buffer.Free;
  end;
end;

function EligibleAssociationCount(const Summary: TAssociationBatchSummary;
  Mode: TAssociationBatchMode): Integer;
begin
  Result := Summary.Unassociated;
  if Mode in [abmComplete, abmRedo] then
    Inc(Result, Summary.Partial);
  if Mode = abmRedo then
    Inc(Result, Summary.Complete);
end;

function FilterAssociationItems(Items: TAIBatchWorkItemList;
  Mode: TAssociationBatchMode): Integer;
const
  Eligible: array[TAssociationBatchMode] of set of TAssociationVerseState = (
    [avsUnassociated],
    [avsUnassociated, avsPartial],
    [avsUnassociated, avsPartial, avsComplete]);
var
  Buffer: TVerseRenderBuffer;
  I: Integer;
begin
  Result := 0;
  if not Assigned(Items) then Exit;
  Buffer := nil;
  try
    for I := Items.Count - 1 downto 0 do
      if AssociationState(Items[I], Buffer) in Eligible[Mode] then
        Items[I].FAssociationMode := Mode
      else
      begin
        Items.ExtractItem(I).Free;
        Inc(Result);
      end;
  finally
    Buffer.Free;
  end;
end;

constructor TAIBatchWorkItem.Create(ATokenizerVersion: Integer; const AVerseData: TVerseData);
begin
  inherited Create;
  FTokenizerVersion := ATokenizerVersion;
  FVerseData := AVerseData;
end;

procedure TAIBatchWorkItem.CreateTempVersePair(out Verse: TVerse; out VersePair: TVerse);
begin
  Verse := nil;
  VersePair := nil;
  try
    Verse := TVerse.Create();
    VersePair := TVerse.Create();
    Verse.TokenizerVersion := FTokenizerVersion;
    VersePair.TokenizerVersion := FTokenizerVersion;
    Verse.Text := FVerseData.OriginalText;
    VersePair.Text := FVerseData.TranslatedText;
    Verse.Reference := FVerseData.ReferenceName;
    Verse.ReferenceID := FVerseData.ReferenceID;
    Verse.PairedVerse := VersePair;
    if (FAssociationMode = abmComplete) and not FVerseData.Associations.IsEmpty then
    begin
      Verse.Pairs := FVerseData.Associations;
      if FValidatedPairs.IsEmpty or (Verse.Pairs <> FValidatedPairs) then
        raise Exception.Create('Failed to restore existing associations in the verse pair');
    end;
  except
    if Assigned(Verse) then Verse.PairedVerse := nil;
    if Assigned(VersePair) then VersePair.PairedVerse := nil;
    FreeAndNil(VersePair);
    FreeAndNil(Verse);
    raise;
  end;
end;

function TAIBatchWorkItemList.GetItem(Index: Integer): TAIBatchWorkItem;
begin
  Result := TAIBatchWorkItem(Get(Index));
end;

destructor TAIBatchWorkItemList.Destroy;
var
  I: Integer;
begin
  for I := 0 to Count - 1 do
    TAIBatchWorkItem(Get(I)).Free;
  inherited Destroy;
end;

procedure TAIBatchWorkItemList.AddItem(Item: TAIBatchWorkItem);
begin
  Add(Item);
end;

function TAIBatchWorkItemList.ExtractItem(Index: Integer): TAIBatchWorkItem;
begin
  Result := GetItem(Index);
  Delete(Index);
end;

end.
