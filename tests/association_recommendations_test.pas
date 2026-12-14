unit association_recommendations_test;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, FormAssociationRecommendations,
  ai_evaluation_runs, ai_recommendation_sources;

type
  TOfflineRecommendations = class(TFrmAssociationRecommendations)
  public
    Provider, Folder: string;
    function ReadData: TRecommendationData; override;
  end;

  TAssociationRecommendationsTests = class(TTestCase)
  private
    FFolder: string;
    FModels: TStringList;
    FRuns: TCatalogRuns;
    FForm: TOfflineRecommendations;
    procedure AddModel(const Model, Effort: string; Score: Double;
      TimeMS: Integer; Complete: Boolean = False; const Provider: string = 'OpenAI');
    procedure Open(const Provider: string = 'OpenAI'; Imported: Boolean = False);
    procedure Capture(const Name: string);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure AppliesEffortForChosenModeOnly;
    procedure RespectsAvailableModelsAndManualComparison;
    procedure SortKeepsMissingCostsLastAndSelectedEffort;
    procedure ImportedPreviewCannotApply;
    procedure NoEvidenceAndCustomProvider;
    procedure SubscriptionRechecksSessionWithoutCost;
    procedure PortugueseLabelsAndComparison;
  end;

implementation

uses
  Forms, Controls, Graphics, LCLTranslator, DateUtils, ai_effective_settings,
  ai_providers, ai_association_ranking, ai_evaluation_catalog, ai_chatgpt_session;

const
  Luna = 'gpt-6-luna';
  Terra = 'gpt-6.1-terra';

function TOfflineRecommendations.ReadData: TRecommendationData;
begin
  Result := TRecommendationData.Create(Provider, Folder, Folder + 'bundled.json',
    Folder + 'imported.json');
end;

procedure TAssociationRecommendationsTests.SetUp;
var ID: TGUID;
begin
  inherited SetUp;
  Forms.Application.Initialize;
  AssertEquals(0, CreateGUID(ID));
  FFolder := ExtractFilePath(ParamStr(0)) + 'rec-ui-' + GUIDToString(ID) + PathDelim;
  AssertTrue(CreateDir(ExcludeTrailingPathDelimiter(FFolder)));
  FModels := TStringList.Create;
  FModels.Add(Terra);
  FModels.Add(Luna);
end;

procedure TAssociationRecommendationsTests.TearDown;
begin
  FForm.Free;
  FModels.Free;
  if FFolder <> '' then
  begin
    DeleteFile(FFolder + 'bundled.json');
    DeleteFile(FFolder + 'imported.json');
    AssertTrue(RemoveDir(ExcludeTrailingPathDelimiter(FFolder)));
  end;
  inherited TearDown;
end;

procedure TAssociationRecommendationsTests.AddModel(const Model, Effort: string;
  Score: Double; TimeMS: Integer; Complete: Boolean; const Provider: string);
var SampleRun: TCatalogRun; I: Integer;
begin
  SampleRun := Default(TCatalogRun);
  SampleRun.Provider := Provider;
  SampleRun.Model := Model;
  SampleRun.Effort := Effort;
  SampleRun.Complete := Complete;
  SampleRun.BenchmarkVersion := CurrentBenchmarkVersion;
  SampleRun.PromptVersion := CurrentPromptVersion;
  SampleRun.State := esApproved;
  SampleRun.Points := Score;
  SampleRun.Calls := Length(BuildEvaluationPlan(False)[Complete]);
  SampleRun.MedianMS := TimeMS;
  SampleRun.DurationMS := TimeMS * SampleRun.Calls;
  SampleRun.InputTokens := 3500;
  SampleRun.OutputTokens := 600;
  SampleRun.TotalTokens := 4100;
  for I := 1 to RequiredCatalogRuns do
  begin
    SampleRun.EvaluatedUTC := EncodeDate(2026, 7, I);
    Insert(SampleRun, FRuns, Length(FRuns));
  end;
end;

procedure TAssociationRecommendationsTests.Open(const Provider: string; Imported: Boolean);
var Connection: TAIResolvedConnection;
begin
  if Length(FRuns) > 0 then
    if Imported then AssertTrue(SaveCatalog(FFolder + 'imported.json', FRuns))
    else AssertTrue(SaveCatalog(FFolder + 'bundled.json', FRuns));
  Connection := Default(TAIResolvedConnection);
  Connection.Provider := Provider;
  TryBuiltinAIProvider(Provider, Connection.Definition);
  if UsesChatGPTPlan(Provider) then Connection.ChatGPTVersion := ChatGPTSessionVersion;
  FForm := TOfflineRecommendations.Create(nil);
  FForm.Folder := FFolder;
  FForm.Provider := Provider;
  FForm.Configure(Connection, FModels);
end;

procedure TAssociationRecommendationsTests.Capture(const Name: string);
var Bitmap: TBitmap; Picture: TPortableNetworkGraphic; Folder: string;
begin
  Folder := GetEnvironmentVariable('IBIBLIA_RANK_CAPTURE');
  if Folder = '' then Exit;
  FForm.Show;
  FForm.Repaint;
  Application.ProcessMessages;
  Bitmap := FForm.GetFormImage;
  Picture := TPortableNetworkGraphic.Create;
  try
    Picture.Assign(Bitmap);
    Picture.SaveToFile(IncludeTrailingPathDelimiter(Folder) + Name + '.png');
  finally
    Picture.Free;
    Bitmap.Free;
    FForm.Hide;
  end;
end;

procedure TAssociationRecommendationsTests.AppliesEffortForChosenModeOnly;
begin
  AddModel(Terra, 'none', 97, 450);
  AddModel(Terra, 'low', 99, 1200, True);
  Open;
  AssertEquals(1, FForm.Profiles.Items.Count);
  AssertTrue(FForm.BtnUse.Enabled);
  AssertEquals('', FForm.ChosenModel);
  FForm.ModeList.ItemIndex := 1;
  FForm.FilterChanged(nil);
  AssertEquals(1, FForm.Profiles.Items.Count);
  FForm.BtnUse.Click;
  AssertEquals(mrOK, FForm.ModalResult);
  AssertEquals(Terra, FForm.ChosenModel);
  AssertEquals('low', FForm.ChosenEffort);
  AssertTrue(FForm.ChosenComplete);
end;

procedure TAssociationRecommendationsTests.RespectsAvailableModelsAndManualComparison;
begin
  AddModel('unavailable', 'default', 100, 100);
  AddModel(Terra, 'low', 75, 700);
  AddModel(Luna, 'default', 79, 1100);
  Open;
  AssertFalse(FForm.BtnUse.Enabled);
  AssertTrue(FForm.LblEmpty.Visible);
  AssertTrue(FForm.BtnCompare.Enabled);
  FForm.BtnCompare.Click;
  AssertEquals(3, FForm.Comparison.RowCount);
  AssertEquals(Luna, FForm.Comparison.Cells[0,1]);
  FForm.SortClick(nil, True, 3);
  AssertEquals(Terra, FForm.Comparison.Cells[0,1]);
  AssertEquals(2, FForm.Comparison.Row);
  FForm.Comparison.Row := 1;
  FForm.SortClick(nil, True, 3);
  AssertEquals(2, FForm.Comparison.Row);
  FForm.BtnUse.Click;
  AssertEquals(Terra, FForm.ChosenModel);
  AssertEquals('low', FForm.ChosenEffort);
  AssertFalse(FForm.ChosenComplete);
end;

procedure TAssociationRecommendationsTests.SortKeepsMissingCostsLastAndSelectedEffort;
begin
  FModels.Add('fixture-no-price');
  AddModel(Terra, 'none', 98, 630);
  AddModel(Terra, 'low', 99, 1450);
  AddModel('fixture-no-price', 'default', 96, 910);
  Open;
  AssertEquals(2, FForm.Profiles.Items.Count);
  FForm.Profiles.ItemIndex := 1;
  FForm.ProfileClick(nil);
  FForm.BtnCompare.Click;
  FForm.SortClick(nil, True, 5);
  AssertEquals('fixture-no-price', FForm.Comparison.Cells[0,3]);
  FForm.SortClick(nil, True, 5);
  AssertEquals('fixture-no-price', FForm.Comparison.Cells[0,3]);
  FForm.BtnCompare.Click;
  AssertEquals(1, FForm.Profiles.ItemIndex);
  FForm.BtnUse.Click;
  AssertEquals(Terra, FForm.ChosenModel);
  AssertEquals('low', FForm.ChosenEffort);
end;

procedure TAssociationRecommendationsTests.ImportedPreviewCannotApply;
begin
  AddModel('DEMO-Alfa', 'default', 100, 2500);
  AddModel('DEMO-Beta', 'default', 98, 780);
  Open('OpenAI', True);
  AssertFalse(FForm.BtnCompare.Enabled);
  AssertFalse(FForm.BtnUse.Enabled);
  FForm.SourceList.ItemIndex := Ord(rsImported);
  FForm.FilterChanged(nil);
  AssertEquals(2, FForm.Profiles.Items.Count);
  AssertFalse(FForm.BtnUse.Enabled);
  Capture('rec-preview');
  FForm.BtnCompare.Click;
  FForm.Comparison.Row := 2;
  AssertFalse(FForm.BtnUse.Enabled);
  FForm.UseClick(nil);
  AssertEquals('', FForm.ChosenModel);
  FForm.SourceList.ItemIndex := Ord(rsCombined);
  FForm.FilterChanged(nil);
  AssertFalse(FForm.Comparison.Visible);
  AssertTrue(FForm.LblEmpty.Visible);
end;

procedure TAssociationRecommendationsTests.NoEvidenceAndCustomProvider;
begin
  Open('custom-local');
  AssertFalse(FForm.SourceList.Enabled);
  AssertEquals(1, FForm.SourceList.Items.Count);
  AssertTrue(FForm.LblEmpty.Visible);
  AssertFalse(FForm.BtnCompare.Enabled);
  AssertFalse(FForm.BtnUse.Enabled);
end;

procedure TAssociationRecommendationsTests.SubscriptionRechecksSessionWithoutCost;
begin
  ActivateChatGPTSession('fixture-access', 'Test', IncHour(LocalTimeToUniversal(Now)),
    FModels, FModels, 'test-session');
  try
    AddModel(Terra, 'default', 94, 650, False, ChatGPTProviderId);
    Open(ChatGPTProviderId);
    AssertTrue(FForm.BtnUse.Enabled);
    FForm.BtnCompare.Click;
    AssertEquals(5, FForm.Comparison.ColCount);
    Capture('rec-plan');
    ActivateChatGPTSession('fixture-b', 'Other', IncHour(LocalTimeToUniversal(Now)),
      FModels, FModels, 'other-session');
    FForm.UseClick(nil);
    AssertFalse(FForm.BtnUse.Enabled);
    AssertEquals('', FForm.ChosenModel);
  finally
    ClearChatGPTSession;
  end;
end;

procedure TAssociationRecommendationsTests.PortugueseLabelsAndComparison;
var LanguagesDir: string;
begin
  LanguagesDir := ExpandFileName(ExtractFilePath(ParamStr(0)) + '..' + PathDelim + 'languages');
  SetDefaultLang('en', LanguagesDir, 'iBiblia', False);
  try
    SetDefaultLang('pt', LanguagesDir, 'iBiblia', False);
    AddModel(Terra, 'low', 99.6, 1450);
    AddModel(Terra, 'none', 96, 490);
    AddModel(Luna, 'default', 95, 850);
    AddModel(Luna, 'default', 95, 850, True);
    Open;
    AssertEquals('Recomendações para associação', FForm.Caption);
    AssertEquals('Usar este modelo', FForm.BtnUse.Caption);
    AssertTrue(FForm.Profiles.Items.Count >= 2);
    Capture('rec-pt');
    FForm.BtnCompare.Click;
    AssertEquals(4, FForm.Comparison.RowCount);
    AssertEquals(6, FForm.Comparison.ColCount);
    Capture('rec-grid-pt');
    FForm.BtnCompare.Click;
    FForm.ModeList.ItemIndex := 1;
    FForm.FilterChanged(nil);
    AssertEquals(1, FForm.Profiles.Items.Count);
    Capture('rec-single-pt');
    FForm.SourceList.ItemIndex := Ord(rsPersonal);
    FForm.FilterChanged(nil);
    AssertFalse(FForm.BtnUse.Enabled);
    Capture('rec-empty-pt');
  finally
    SetDefaultLang('en', LanguagesDir, 'iBiblia', False);
  end;
end;

initialization
  RegisterTest(TAssociationRecommendationsTests);

end.
