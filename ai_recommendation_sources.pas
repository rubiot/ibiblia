unit ai_recommendation_sources;

{$mode objfpc}{$H+}

interface

uses Classes, ai_recommendation_profiles;

type
  TRecommendationSource = (rsCombined, rsBundled, rsPersonal, rsImported);

  TRecommendationData = class
  private
    type
      TMeasurement = record
        Candidate: TRecommendationCandidate;
        Complete, Approved: Boolean;
      end;
      PMeasurement = ^TMeasurement;
    var
      FProvider: string;
      FCacheFile: string;
      FPaths: array[TRecommendationOrigin] of string;
      FLoaded, FReadErrors: array[TRecommendationOrigin] of Boolean;
      FHasResults: array[TRecommendationOrigin, Boolean] of Boolean;
      FMeasurements: array[TRecommendationOrigin] of array of TMeasurement;
    procedure LoadOrigin(Origin: TRecommendationOrigin);
  public
    constructor Create(const Provider, HistoryDir, BundledFile, ImportedFile: string;
      const CacheFile: string = '');
    // nil allows an offline preview. An empty account list matches no model.
    function Candidates(Source: TRecommendationSource; Complete: Boolean;
      Available: TStrings): TRecommendationCandidates;
    function ReadError(Source: TRecommendationSource): Boolean;
    function HasResults(Source: TRecommendationSource; Complete: Boolean): Boolean;
  end;

function BundledEvaluationCatalog: string;
function CachedEvaluationCatalog: string;
function EvaluationCatalogPath(Bundled: Boolean): string;

implementation

uses
  SysUtils, DateUtils, ai_association_ranking, ai_association_history,
  ai_evaluation_catalog, ai_evaluation_runs, ai_evaluation_summary,
  ai_model_pricing, ai_providers, llmclient, ai_official_catalog;

const
  Origins: array[TRecommendationSource] of set of TRecommendationOrigin =
    ([roBundled, roPersonal], [roBundled], [roPersonal], [roImported]);

function BundledEvaluationCatalog: string;
var Folder: string;
begin
  Folder := ExtractFilePath(ParamStr(0));
  {$IFDEF FPCUNIT}
  Folder := ExpandFileName(Folder + '..' + PathDelim);
  {$ENDIF}
  Result := Folder + CatalogFileName;
end;

function LocalCatalogDirectory: string;
begin
  Result := ExtractFilePath(ExcludeTrailingPathDelimiter(EvaluationHistoryDirectory)) +
    'association-catalog' + PathDelim;
end;

function CachedEvaluationCatalog: string;
begin
  // Different app versions may share a Windows profile but use different tests.
  Result := LocalCatalogDirectory + Format('official-b%d-p%d.json',
    [CurrentBenchmarkVersion, CurrentPromptVersion]);
end;

function EvaluationCatalogPath(Bundled: Boolean): string;
begin
  if Bundled then Result := BundledEvaluationCatalog
  else Result := LocalCatalogDirectory + 'imported.json';
end;

constructor TRecommendationData.Create(const Provider, HistoryDir, BundledFile,
  ImportedFile, CacheFile: string);
begin
  inherited Create;
  FProvider := Provider;
  FCacheFile := CacheFile;
  FPaths[roPersonal] := HistoryDir;
  FPaths[roBundled] := BundledFile;
  FPaths[roImported] := ImportedFile;
end;

function CurrentPersonalCost(Item: TModelEvaluation; out USD: Double): Boolean;
var I: Integer; Usage: TLLMUsage; Amount, Sum: Double;
begin
  USD := 0;
  if UsesChatGPTPlan(Item.Provider) or (Item.Calls = 0) then Exit(False);
  Sum := 0;
  for I := 0 to Item.Calls - 1 do
  begin
    // Keep the original bill intact. Current rates may depend on each prompt's size.
    Usage := Item.Entries[I].Usage;
    Usage.RequestUTC := 0;
    Usage.CostKnown := False;
    Usage.CostUSD := 0;
    if not EstimateModelCost(Item.Provider, Item.Model, Usage, Amount) then Exit(False);
    Sum := Sum + Amount;
  end;
  USD := Sum;
  Result := True;
end;

procedure TRecommendationData.LoadOrigin(Origin: TRecommendationOrigin);
var
  Runs: TCatalogRuns;
  Items: TEvaluations;
  Item: TModelEvaluation;
  Plan: TEvaluationPlan;
  N: Integer;
begin
  if FLoaded[Origin] then Exit;
  FLoaded[Origin] := True;
  if (FProvider = '') or (FPaths[Origin] = '') then Exit;
  Items := nil;
  try
    if Origin = roPersonal then
    begin
      Items := LoadEvaluations(FPaths[Origin], FProvider, FReadErrors[Origin]);
      if Length(Items) > 0 then Plan := BuildEvaluationPlan(False);
    end
    else
    begin
      if Origin = roBundled then
      begin
        if not FileExists(FPaths[Origin]) and not FileExists(FCacheFile) then Exit;
        FReadErrors[Origin] := LoadOfficialCatalog(FPaths[Origin], FCacheFile, Runs) = '';
      end
      else if FileExists(FPaths[Origin]) then FReadErrors[Origin] := not LoadCatalog(FPaths[Origin], Runs)
      else Exit;
      if FReadErrors[Origin] then Exit;
      Items := SummarizeCatalog(Runs, FProvider);
    end;
    SetLength(FMeasurements[Origin], Length(Items));
    N := 0;
    for Item in Items do
    begin
      FHasResults[Origin, Item.Complete] := True;
      // The catalog already marks stale, unsupported and provisional results inconclusive.
      if not (Item.State in [esApproved, esRejected, esUnstable]) then Continue;
      if Origin = roPersonal then
      begin
        if (Item.BenchmarkVersion <> CurrentBenchmarkVersion) or
          (Item.PromptVersion <> CurrentPromptVersion) or
          not SupportsAssociationEffort(Item.Provider, Item.Model, Item.Effort) then Continue;
        if (Item.State = esApproved) and (Item.Calls <> Length(Plan[Item.Complete])) then
        begin
          FReadErrors[Origin] := True;
          Continue;
        end;
      end;
      with FMeasurements[Origin][N] do
      begin
        Complete := Item.Complete;
        Approved := Item.State = esApproved;
        Candidate.Model := Item.Model;
        Candidate.Effort := Item.Effort;
        Candidate.Origin := Origin;
        Candidate.EvaluatedUTC := Item.EvaluatedUTC;
        Candidate.Points := Item.Points;
        if Origin = roPersonal then
        begin
          Candidate.Runs := 1;
          Candidate.Seconds := Item.MedianSeconds;
          if Approved then Candidate.CostKnown := CurrentPersonalCost(Item, Candidate.CostUSD);
        end
        else
        begin
          Candidate.Runs := Item.Summary.Runs;
          Candidate.Seconds := Item.Summary.MedianSeconds;
          Candidate.CostKnown := Item.CostKnown;
          Candidate.CostUSD := Item.CostUSD;
        end;
      end;
      Inc(N);
    end;
    SetLength(FMeasurements[Origin], N);
  finally
    for Item in Items do Item.Free;
  end;
end;

function TRecommendationData.ReadError(Source: TRecommendationSource): Boolean;
var Origin: TRecommendationOrigin;
begin
  Result := False;
  for Origin in Origins[Source] do
  begin
    LoadOrigin(Origin);
    if FReadErrors[Origin] then Result := True;
  end;
end;

function TRecommendationData.HasResults(Source: TRecommendationSource;
  Complete: Boolean): Boolean;
var Origin: TRecommendationOrigin;
begin
  Result := False;
  for Origin in Origins[Source] do
  begin
    LoadOrigin(Origin);
    if FHasResults[Origin, Complete] then Result := True;
  end;
end;

function ByConfigurationAndDate(A, B: Pointer): Integer;
var Left, Right: TRecommendationData.PMeasurement;
begin
  Left := A;
  Right := B;
  Result := CompareStr(Left^.Candidate.Model, Right^.Candidate.Model);
  if Result = 0 then Result := CompareStr(Left^.Candidate.Effort, Right^.Candidate.Effort);
  if Result = 0 then Result := CompareDateTime(Right^.Candidate.EvaluatedUTC, Left^.Candidate.EvaluatedUTC);
  if Result = 0 then
    Result := Ord(Right^.Candidate.Origin = roPersonal) - Ord(Left^.Candidate.Origin = roPersonal);
end;

function TRecommendationData.Candidates(Source: TRecommendationSource;
  Complete: Boolean; Available: TStrings): TRecommendationCandidates;
var
  Origin: TRecommendationOrigin;
  Account: TStringList;
  Sorted: TList;
  Measurement, Previous: PMeasurement;
  I, N: Integer;
begin
  Result := nil;
  Account := nil;
  Sorted := TList.Create;
  try
    if Assigned(Available) then
    begin
      Account := TStringList.Create;
      Account.UseLocale := False;
      Account.CaseSensitive := True;
      Account.AddStrings(Available);
      Account.Sorted := True;
    end;
    for Origin in Origins[Source] do
    begin
      LoadOrigin(Origin);
      for I := 0 to High(FMeasurements[Origin]) do
      begin
        Measurement := @FMeasurements[Origin][I];
        if (Measurement^.Complete = Complete) and
          ((Account = nil) or (Account.IndexOf(Measurement^.Candidate.Model) >= 0)) then
          Sorted.Add(Measurement);
      end;
    end;
    // Resolve conflicts before excluding failures so an older success cannot win.
    Sorted.Sort(@ByConfigurationAndDate);
    Previous := nil;
    N := 0;
    SetLength(Result, Sorted.Count);
    for I := 0 to Sorted.Count - 1 do
    begin
      Measurement := Sorted[I];
      if Assigned(Previous) and (Previous^.Candidate.Model = Measurement^.Candidate.Model)
        and (Previous^.Candidate.Effort = Measurement^.Candidate.Effort) then Continue;
      Previous := Measurement;
      if not Measurement^.Approved then Continue;
      Result[N] := Measurement^.Candidate;
      Inc(N);
    end;
    SetLength(Result, N);
  finally
    Sorted.Free;
    Account.Free;
  end;
end;

end.
