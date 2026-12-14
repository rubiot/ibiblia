unit ai_recommendation_profiles_test;

{$mode objfpc}{$H+}

interface

uses
  fpcunit, testregistry, ai_recommendation_profiles;

type
  TRecommendationProfileTests = class(TTestCase)
  private
    procedure CheckWinner(const Items: TRecommendations; Index: Integer;
      const Model: string; Profiles: TRecommendationProfiles);
  published
    procedure RequiresEvidenceAndRejectsInvalidScores;
    procedure IncludesExactQualityBoundaries;
    procedure DistinctWinnersFollowProfileOrder;
    procedure BalancedUsesAbsolutePointsAndRelativeTime;
    procedure CoalescesProfilesButKeepsDifferentEfforts;
    procedure SubscriptionIgnoresPricesWithoutChangingInputs;
    procedure ExplicitFreePriceIsDifferentFromMissingUsage;
    procedure MissingDimensionsDoNotFavorPartialMeasurements;
    procedure NonfiniteAndNegativeMeasurementsAreUnavailable;
    procedure TiesPreferEvidenceThenEffortAndAreOrderIndependent;
  end;

implementation

uses
  SysUtils, Math;

const
  AllProfiles = [rpBalanced, rpEconomy, rpFast, rpQuality];

function Sample(const Model: string; Points, Seconds, Cost: Double): TRecommendationCandidate;
begin
  Result := Default(TRecommendationCandidate);
  Result.Model := Model;
  Result.Effort := 'low';
  Result.Origin := roBundled;
  Result.Points := Points;
  Result.Seconds := Seconds;
  Result.CostKnown := True;
  Result.CostUSD := Cost;
  Result.Runs := 3;
  Result.EvaluatedUTC := EncodeDate(2026, 12, 1);
end;

procedure TRecommendationProfileTests.CheckWinner(const Items: TRecommendations;
  Index: Integer; const Model: string; Profiles: TRecommendationProfiles);
begin
  AssertTrue('Missing recommendation for ' + Model, Index < Length(Items));
  AssertEquals(Model, Items[Index].Candidate.Model);
  AssertTrue('Unexpected profiles for ' + Model, Profiles = Items[Index].Profiles);
end;

procedure TRecommendationProfileTests.RequiresEvidenceAndRejectsInvalidScores;
var Data: TRecommendationCandidates;
begin
  AssertEquals(0, Length(RecommendModels(nil, False)));
  Data := [Sample('low-score',79.999,1,0), Sample('impossible',100.001,1,0),
    Sample('no-score',NaN,1,0), Sample('invalid',Infinity,1,0),
    Sample('  ',100,1,0), Sample('no-effort',100,1,0), Sample('no-run',100,1,0)];
  Data[5].Effort := '';
  Data[6].Runs := 0;
  AssertEquals(0, Length(RecommendModels(Data, False)));
end;

procedure TRecommendationProfileTests.IncludesExactQualityBoundaries;
var Data: TRecommendationCandidates; Picks: TRecommendations;
begin
  Data := [Sample('best',85,3,0.5), Sample('enough',80,1,0.2),
    Sample('rejected',79.99,0.01,0)];
  Picks := RecommendModels(Data, False);
  AssertEquals(2, Length(Picks));
  CheckWinner(Picks, 0, 'enough', [rpBalanced,rpEconomy,rpFast]);
  CheckWinner(Picks, 1, 'best', [rpQuality]);
  Data[0].Points := 85.001;
  Picks := RecommendModels(Data, False);
  AssertEquals(1, Length(Picks));
  CheckWinner(Picks, 0, 'best', AllProfiles);
end;

procedure TRecommendationProfileTests.DistinctWinnersFollowProfileOrder;
var Data: TRecommendationCandidates; Picks: TRecommendations;
begin
  Data := [Sample('accurate',100,10,0.01), Sample('quick',96,1,0.01),
    Sample('cheap',95,10,0.001), Sample('balanced',98,1.2,0.0012),
    Sample('below-band',94.99,0,0)];
  Data[4].CostKnown := False;
  Picks := RecommendModels(Data, False);
  AssertEquals(4, Length(Picks));
  CheckWinner(Picks, 0, 'balanced', [rpBalanced]);
  CheckWinner(Picks, 1, 'cheap', [rpEconomy]);
  CheckWinner(Picks, 2, 'quick', [rpFast]);
  CheckWinner(Picks, 3, 'accurate', [rpQuality]);
end;

procedure TRecommendationProfileTests.BalancedUsesAbsolutePointsAndRelativeTime;
var Data: TRecommendationCandidates; Picks: TRecommendations;
begin
  // 51 + 16.8 + 20 versus 48 + 20 + 20.
  Data := [Sample('more-accurate',85,10,1), Sample('quicker',80,8.4,1)];
  Picks := RecommendModels(Data, False);
  AssertEquals(2, Length(Picks));
  CheckWinner(Picks, 0, 'quicker', [rpBalanced,rpFast]);
  CheckWinner(Picks, 1, 'more-accurate', [rpEconomy,rpQuality]);
end;

procedure TRecommendationProfileTests.CoalescesProfilesButKeepsDifferentEfforts;
var Data: TRecommendationCandidates; Picks: TRecommendations;
begin
  Data := [Sample('same',95,1,1), Sample('same',100,10,10)];
  Data[0].Effort := 'none';
  Data[0].Origin := roPersonal;
  Data[1].Effort := 'medium';
  Picks := RecommendModels(Data, False);
  AssertEquals(2, Length(Picks));
  CheckWinner(Picks, 0, 'same', [rpBalanced,rpEconomy,rpFast]);
  AssertEquals('none', Picks[0].Candidate.Effort);
  AssertEquals(Ord(roPersonal), Ord(Picks[0].Candidate.Origin));
  CheckWinner(Picks, 1, 'same', [rpQuality]);
  AssertEquals('medium', Picks[1].Candidate.Effort);
end;

procedure TRecommendationProfileTests.SubscriptionIgnoresPricesWithoutChangingInputs;
var Data: TRecommendationCandidates; Picks: TRecommendations;
begin
  Data := [Sample('precise',100,4,0.01), Sample('quick',98,1,1)];
  Picks := RecommendModels(Data, True);
  AssertEquals(2, Length(Picks));
  CheckWinner(Picks, 0, 'quick', [rpBalanced,rpFast]);
  CheckWinner(Picks, 1, 'precise', [rpQuality]);
  AssertFalse(Picks[0].Candidate.CostKnown or Picks[1].Candidate.CostKnown);
  AssertTrue(Data[0].CostKnown and Data[1].CostKnown);
  AssertEquals(0.01, Data[0].CostUSD, 1e-12);
  Picks := RecommendModels(Data, False);
  CheckWinner(Picks, 0, 'precise', [rpBalanced,rpEconomy,rpQuality]);
  CheckWinner(Picks, 1, 'quick', [rpFast]);
end;

procedure TRecommendationProfileTests.ExplicitFreePriceIsDifferentFromMissingUsage;
var Data: TRecommendationCandidates; Picks: TRecommendations;
begin
  Data := [Sample('free',95,4,0), Sample('paid',100,1,0.01)];
  Picks := RecommendModels(Data, False);
  CheckWinner(Picks, 0, 'free', [rpBalanced,rpEconomy]);
  CheckWinner(Picks, 1, 'paid', [rpFast,rpQuality]);
  Data[0].CostKnown := False;
  Picks := RecommendModels(Data, False);
  AssertEquals(1, Length(Picks));
  CheckWinner(Picks, 0, 'paid', AllProfiles);
end;

procedure TRecommendationProfileTests.MissingDimensionsDoNotFavorPartialMeasurements;
var Data: TRecommendationCandidates; Picks: TRecommendations;
begin
  Data := [Sample('best',100,1,0.3), Sample('unpriced',99,0.8,0),
    Sample('low-cost',98,3,0.01)];
  Data[1].CostKnown := False;
  Picks := RecommendModels(Data, False);
  CheckWinner(Picks, 0, 'unpriced', [rpBalanced,rpFast]);
  CheckWinner(Picks, 1, 'low-cost', [rpEconomy]);
  CheckWinner(Picks, 2, 'best', [rpQuality]);
  Data[1].Seconds := 0;
  Picks := RecommendModels(Data, False);
  CheckWinner(Picks, 0, 'best', [rpBalanced,rpFast,rpQuality]);
  CheckWinner(Picks, 1, 'low-cost', [rpEconomy]);
end;

procedure TRecommendationProfileTests.NonfiniteAndNegativeMeasurementsAreUnavailable;
var Data: TRecommendationCandidates; Picks: TRecommendations;
begin
  Data := [Sample('best',95,NaN,Infinity), Sample('other',94,Infinity,-1),
    Sample('another',93,-1,NaN)];
  Picks := RecommendModels(Data, False);
  AssertEquals(1, Length(Picks));
  CheckWinner(Picks, 0, 'best', [rpBalanced,rpQuality]);
  AssertFalse(Picks[0].Candidate.CostKnown);
  AssertEquals(0.0, Picks[0].Candidate.Seconds, 1e-12);
  Data := [Sample('zero',95,0,0)];
  Picks := RecommendModels(Data, False);
  CheckWinner(Picks, 0, 'zero', [rpBalanced,rpEconomy,rpQuality]);
end;

procedure TRecommendationProfileTests.TiesPreferEvidenceThenEffortAndAreOrderIndependent;
var A, B: TRecommendationCandidate; Data: TRecommendationCandidates;

  procedure CheckBothOrders(const Expected: string);
  var Picks: TRecommendations;
  begin
    Data := [A,B];
    Picks := RecommendModels(Data, False);
    AssertEquals(1, Length(Picks));
    CheckWinner(Picks, 0, Expected, AllProfiles);
    Data := [B,A];
    Picks := RecommendModels(Data, False);
    AssertEquals(1, Length(Picks));
    CheckWinner(Picks, 0, Expected, AllProfiles);
  end;

begin
  A := Sample('alpha',95,2,1);
  B := Sample('beta',95,2,1);
  A.Runs := 5;
  A.Effort := 'high';
  CheckBothOrders('alpha');
  B.Runs := 5;
  CheckBothOrders('beta');
  B.Effort := 'high';
  B.EvaluatedUTC := B.EvaluatedUTC + 1;
  CheckBothOrders('beta');
  A.EvaluatedUTC := B.EvaluatedUTC;
  CheckBothOrders('alpha');
end;

initialization
  RegisterTest(TRecommendationProfileTests);
end.
