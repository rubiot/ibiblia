unit ai_association_indices;

{$mode objfpc}{$H+}

interface

uses
  Verse;

type
  TAssociationIDs = array of Integer;
  TIndexedAssociationPair = record
    Source, Target: TAssociationIDs;
  end;
  TIndexedAssociationPairs = array of TIndexedAssociationPair;

function IndexedVerseText(Verse: TVerse): string;
function ApplyIndexedAssociations(const Pairs: TIndexedAssociationPairs;
  Verse: TVerse): Integer;
function IndexedExampleData(Verse: TVerse): string;
function IndexedCompletionContext(Verse: TVerse): string;

implementation

uses
  Classes, SysUtils, fpjson, ONTTokenizer, Syntagm, SyntagmSelection;

function IndexedVerseText(Verse: TVerse): string;
var
  Text: TStringStream;
  Item: TSyntagm;
  ID: Integer;
begin
  if not Assigned(Verse) or not Assigned(Verse.Syntagms) then
    Exit('');
  Text := TStringStream.Create('');
  try
    ID := 0;
    for Item in Verse.Syntagms do
    begin
      if Item.Kind = skSyntagm then
      begin
        Inc(ID);
        Text.WriteString('[' + IntToStr(ID) + ']');
      end;
      if Item.Kind in [skSyntagm, skWhitespace, skPunctuation] then
        Text.WriteString(Item.Text);
    end;
    Result := Text.DataString;
  finally
    Text.Free;
  end;
end;

// The model counts words from 1. Stored associations also count spaces and punctuation.
function WordIndexes(Syntagms: TSyntagmList): TSyntagmIndexArray;
var
  I, Count: Integer;
begin
  Result := nil;
  if not Assigned(Syntagms) then
    Exit;
  SetLength(Result, Syntagms.Count);
  Count := 0;
  for I := 0 to Syntagms.Count - 1 do
    if Syntagms[I].Kind = skSyntagm then
    begin
      Result[Count] := I;
      Inc(Count);
    end;
  SetLength(Result, Count);
end;

function ResolveGroup(const IDs: TAssociationIDs; const Words: TSyntagmIndexArray;
  Syntagms: TSyntagmList; out Selection: TSyntagmIndexArray): Boolean;
var
  Requested: TBooleanArray;
  ID, I, Count: Integer;
begin
  Result := False;
  if (Length(IDs) = 0) or (Length(IDs) > Length(Words)) then
    Exit;
  SetLength(Requested, Length(Words));
  for ID in IDs do
  begin
    if (ID < 1) or (ID > Length(Words)) or Requested[ID - 1] then
      Exit;
    Requested[ID - 1] := True;
  end;

  // Apply connected punctuation in verse order, even for reordered IDs.
  SetLength(Selection, Length(IDs));
  Count := 0;
  for I := 0 to High(Words) do
    if Requested[I] then
    begin
      Selection[Count] := Words[I];
      Inc(Count);
    end;
  Selection := ExpandConnectedSyntagms(Syntagms, Selection);
  for I in Selection do
    if not Syntagms[I].Pairs.Empty then
      Exit;
  Result := True;
end;

function ApplyIndexedAssociations(const Pairs: TIndexedAssociationPairs;
  Verse: TVerse): Integer;
var
  TargetVerse: TVerse;
  SourceWords, TargetWords, SourceSelection, TargetSelection: TSyntagmIndexArray;
  Pair: TIndexedAssociationPair;
  I: Integer;
begin
  Result := 0;
  if not Assigned(Verse) or not Assigned(Verse.PairedVerse) then
    Exit;
  TargetVerse := Verse.PairedVerse;
  Verse.ClearSelection;
  TargetVerse.ClearSelection;
  SourceWords := WordIndexes(Verse.Syntagms);
  TargetWords := WordIndexes(TargetVerse.Syntagms);
  for Pair in Pairs do
  begin
    if not ResolveGroup(Pair.Source, SourceWords, Verse.Syntagms, SourceSelection) or
       not ResolveGroup(Pair.Target, TargetWords, TargetVerse.Syntagms, TargetSelection) then
      Continue;
    try
      for I in SourceSelection do
        Verse.Syntagms[I].AddToSelection;
      for I in TargetSelection do
        TargetVerse.Syntagms[I].AddToSelection;
      Verse.AssociateSyntagms;
      Inc(Result);
    finally
      Verse.ClearSelection;
      TargetVerse.ClearSelection;
    end;
  end;
end;

function AddIndexedSide(Pair: TJSONArray; Syntagms: TSyntagmList;
  const Words: TSyntagmIndexArray; Members, OtherSide: TSyntagmList;
  RequireExact: Boolean): Boolean;
var
  IDs: TJSONArray;
  Selected: TSyntagmIndexArray;
  I, J: Integer;
  Item: TSyntagm;
begin
  Result := False;
  IDs := TJSONArray.Create;
  Pair.Add(IDs);
  SetLength(Selected, Members.Count);
  for I := 0 to High(Words) do
    if Members.IndexOf(Syntagms[Words[I]]) >= 0 then
    begin
      Selected[IDs.Count] := Words[I];
      IDs.Add(I + 1);
    end;
  if IDs.Count = 0 then
    Exit;
  if not RequireExact then
    Exit(True);

  // Only teach examples whose exact selection can be reconstructed from word IDs.
  SetLength(Selected, IDs.Count);
  Selected := ExpandConnectedSyntagms(Syntagms, Selected);
  if Length(Selected) <> Members.Count then
    Exit;
  for I := 0 to High(Selected) do
  begin
    Item := Syntagms[Selected[I]];
    if (Item <> Members[I]) or (Item.Pairs.Count <> OtherSide.Count) then
      Exit;
    for J := 0 to OtherSide.Count - 1 do
      if Item.Pairs[J] <> OtherSide[J] then
        Exit;
  end;
  Result := True;
end;

function IndexedAssociationData(Verse: TVerse; RequireExact: Boolean): string;
var
  TargetVerse: TVerse;
  SourceWords, TargetWords: TSyntagmIndexArray;
  Data, Pair: TJSONArray;
  Item: TSyntagm;
  SourceGroup, TargetGroup: TSyntagmList;
begin
  Result := '';
  if not Assigned(Verse) or not Assigned(Verse.PairedVerse) then
    Exit;
  TargetVerse := Verse.PairedVerse;
  SourceWords := WordIndexes(Verse.Syntagms);
  TargetWords := WordIndexes(TargetVerse.Syntagms);
  if (Length(SourceWords) = 0) or (Length(TargetWords) = 0) then
    Exit;
  Data := TJSONArray.Create;
  try
    for Item in Verse.Syntagms do
    begin
      if Item.Pairs.Empty then
        Continue;
      TargetGroup := Item.Pairs;
      SourceGroup := TargetGroup.First.Pairs;
      if SourceGroup.IndexOf(Item) < 0 then
        Exit;
      if SourceGroup.First <> Item then
        Continue;
      Pair := TJSONArray.Create;
      Data.Add(Pair);
      if not AddIndexedSide(Pair, Verse.Syntagms, SourceWords, SourceGroup,
           TargetGroup, RequireExact) or
         not AddIndexedSide(Pair, TargetVerse.Syntagms, TargetWords, TargetGroup,
           SourceGroup, RequireExact) then
      begin
        if RequireExact then Exit;
        // Punctuation-only sides have no word IDs. Their members stay reserved.
        Data.Delete(Data.Count - 1);
      end;
    end;
    if RequireExact and (Data.Count = 0) then
      Exit;
    for Item in TargetVerse.Syntagms do
      if not Item.Pairs.Empty and (Item.Pairs.First.Pairs.IndexOf(Item) < 0) then
        Exit;
    Result := Data.AsJSON;
  finally
    Data.Free;
  end;
end;

function IndexedExampleData(Verse: TVerse): string;
begin
  Result := IndexedAssociationData(Verse, True);
end;

function AvailableWordIDs(Verse: TVerse): string;
var
  IDs: TJSONArray;
  Item: TSyntagm;
  ID: Integer;
begin
  IDs := TJSONArray.Create;
  try
    ID := 0;
    for Item in Verse.Syntagms do
      if Item.Kind = skSyntagm then
      begin
        Inc(ID);
        if Item.Pairs.Empty then IDs.Add(ID);
      end;
    Result := string(IDs.AsJSON).Replace(' ', '');
  finally
    IDs.Free;
  end;
end;

function IndexedCompletionContext(Verse: TVerse): string;
var
  Existing: string;
begin
  Existing := IndexedAssociationData(Verse, False);
  if Existing = '' then
    raise Exception.Create('Cannot read existing associations for this verse pair');
  Result := 'Existing associations: ' + Existing.Replace(' ', '') + LineEnding +
    'Available original IDs: ' + AvailableWordIDs(Verse) + LineEnding +
    'Available translation IDs: ' + AvailableWordIDs(Verse.PairedVerse);
end;

end.
