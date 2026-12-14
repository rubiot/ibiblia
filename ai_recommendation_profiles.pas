unit ai_recommendation_profiles;

{$mode objfpc}{$H+}

interface

uses SysUtils;

const
  MinRecommendationPoints = 80;
  MaxRecommendationGap = 5;

type
  TRecommendationOrigin = (roBundled, roPersonal, roImported);
  TRecommendationProfile = (rpBalanced, rpEconomy, rpFast, rpQuality);
  TRecommendationProfiles = set of TRecommendationProfile;

  TRecommendationCandidate = record
    Model, Effort: string;
    Origin: TRecommendationOrigin;
    Points, Seconds, CostUSD: Double;
    CostKnown: Boolean;
    Runs: Integer;
    EvaluatedUTC: TDateTime;
  end;
  TRecommendationCandidates = array of TRecommendationCandidate;

  TRecommendation = record
    Candidate: TRecommendationCandidate;
    Profiles: TRecommendationProfiles;
  end;
  TRecommendations = array of TRecommendation;

// One approved measurement per model and effort, for a single provider and mode.
function RecommendModels(const Candidates: TRecommendationCandidates;
  Subscription: Boolean): TRecommendations;

implementation

uses Math, ai_association_ranking;

function FiniteValue(Value: Double): Boolean;
begin
  Result := not IsNan(Value) and not IsInfinite(Value);
end;

function HasEvidence(const C: TRecommendationCandidate): Boolean;
begin
  Result := (C.Runs > 0) and (Trim(C.Model) <> '') and (Trim(C.Effort) <> '') and
    FiniteValue(C.Points) and (C.Points >= MinRecommendationPoints) and
    (C.Points <= 100) and FiniteValue(C.EvaluatedUTC);
end;

function PreferOnTie(const A, B: TRecommendationCandidate): Boolean;
var EffortA, EffortB: Integer;
begin
  if A.Points <> B.Points then Exit(A.Points > B.Points);
  if A.Runs <> B.Runs then Exit(A.Runs > B.Runs);
  EffortA := EffortOrder(A.Effort);
  EffortB := EffortOrder(B.Effort);
  if EffortA <> EffortB then Exit(EffortA < EffortB);
  if A.EvaluatedUTC <> B.EvaluatedUTC then Exit(A.EvaluatedUTC > B.EvaluatedUTC);
  if A.Model <> B.Model then Exit(CompareStr(A.Model, B.Model) < 0);
  if A.Effort <> B.Effort then Exit(CompareStr(A.Effort, B.Effort) < 0);
  Result := A.Origin < B.Origin;
end;

procedure AddWinner(var Winners: TRecommendations; const C: TRecommendationCandidate;
  Profile: TRecommendationProfile);
var I: Integer;
begin
  for I := 0 to High(Winners) do
    if (Winners[I].Candidate.Model = C.Model) and (Winners[I].Candidate.Effort = C.Effort) then
    begin
      Include(Winners[I].Profiles, Profile);
      Exit;
    end;
  SetLength(Winners, Length(Winners)+1);
  Winners[High(Winners)].Candidate := C;
  Winners[High(Winners)].Profiles := [Profile];
end;

function RecommendModels(const Candidates: TRecommendationCandidates;
  Subscription: Boolean): TRecommendations;
var
  C: TRecommendationCandidate;
  Eligible: TRecommendationCandidates;
  Profile: TRecommendationProfile;
  I, N, Winner: Integer;
  BestPoints, MinSeconds, MinCost, Value, BestValue: Double;
  UseTime, UseCost: Boolean;

  function Balanced(const Item: TRecommendationCandidate): Double;
  begin
    Result := 60 * (Item.Points / 100);
    if UseTime then Result := Result + 20 * (MinSeconds / Item.Seconds);
    if UseCost then
    begin
      // An explicitly free API earns all cost points. Missing prices never enter this term.
      if Item.CostUSD = 0 then Result := Result + 20
      else Result := Result + 20 * (MinCost / Item.CostUSD);
    end;
  end;

begin
  Result := nil;
  BestPoints := 0;
  for C in Candidates do
    if HasEvidence(C) and (C.Points > BestPoints) then BestPoints := C.Points;
  if BestPoints = 0 then Exit;

  // A comparison can only use a dimension shared by all quality-qualified models.
  // Individual economy and speed picks still use the known measurements.
  UseTime := True;
  UseCost := not Subscription;
  MinSeconds := MaxDouble;
  MinCost := MaxDouble;
  N := 0;
  Eligible := nil;
  SetLength(Eligible, Length(Candidates));
  for I := 0 to High(Candidates) do
  begin
    C := Candidates[I];
    if not HasEvidence(C) or (C.Points < BestPoints - MaxRecommendationGap) then Continue;
    if not FiniteValue(C.Seconds) or (C.Seconds <= 0) then
    begin
      C.Seconds := 0;
      UseTime := False;
    end
    else if C.Seconds < MinSeconds then MinSeconds := C.Seconds;
    if Subscription or not C.CostKnown or not FiniteValue(C.CostUSD) or (C.CostUSD < 0) then
    begin
      C.CostKnown := False;
      C.CostUSD := 0;
      UseCost := False;
    end
    else if C.CostUSD < MinCost then MinCost := C.CostUSD;
    Eligible[N] := C;
    Inc(N);
  end;

  for Profile := Low(TRecommendationProfile) to High(TRecommendationProfile) do
  begin
    Winner := -1;
    BestValue := 0;
    for I := 0 to N-1 do
    begin
      C := Eligible[I];
      case Profile of
        rpBalanced: Value := Balanced(C);
        rpEconomy:
          if C.CostKnown then Value := -C.CostUSD else Continue;
        rpFast:
          if C.Seconds > 0 then Value := -C.Seconds else Continue;
        rpQuality: Value := C.Points;
      end;
      if (Winner < 0) or (Value > BestValue) or
        ((Value = BestValue) and PreferOnTie(C, Eligible[Winner])) then
      begin
        Winner := I;
        BestValue := Value;
      end;
    end;
    if Winner >= 0 then AddWinner(Result, Eligible[Winner], Profile);
  end;
end;

end.
