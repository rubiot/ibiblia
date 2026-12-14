unit association_recommendations_test;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, FormAssociationRecommendations,
  ai_evaluation_runs, ai_recommendation_sources, ai_catalog_update;

type
  TOfflineRecommendations = class(TFrmAssociationRecommendations)
  public
    Provider, Folder: string;
    Starts: Integer;
    Task: ICatalogUpdateTask;
    function ReadData: TRecommendationData; override;
    function BeginCatalogUpdate: ICatalogUpdateTask; override;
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
    procedure CompleteUpdate;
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
    procedure OfficialUpdateReloadsTheSelectedMode;
    procedure FailedUpdatePreservesChoiceAndImportedSource;
    procedure CloseDuringRefreshDoesNotStartAnotherDownload;
  end;

  TOfficialCatalogLiveTests = class(TTestCase)
  published
    procedure QueryPublicRepositoryWithoutCredentials;
  end;

implementation

uses
  Forms, Controls, Graphics, LCLTranslator, DateUtils, ai_effective_settings,
  ai_providers, ai_association_ranking, ai_evaluation_catalog, ai_chatgpt_session,
  ai_official_catalog;

const
  Luna = 'gpt-6-luna';
  Terra = 'gpt-6.1-terra';

var
  FetchCount, HoldRequest: LongInt;
  Response: string;
  RequestThread: TThreadID;

function FetchCatalog(const URL: string): string;
var Started: QWord;
begin
  RequestThread := GetCurrentThreadID;
  InterlockedIncrement(FetchCount);
  if URL <> OfficialCatalogURL then raise Exception.Create('Unexpected request');
  Started := GetTickCount64;
  while (InterlockedCompareExchange(HoldRequest, 0, 0) <> 0) and
        (GetTickCount64-Started < 5000) do Sleep(5);
  Result := Response;
end;

procedure WaitForDownload(const Task: ICatalogUpdateTask; TimeoutMS: QWord);
var Started: QWord;
begin
  Started := GetTickCount64;
  while not Task.Finished and (GetTickCount64-Started < TimeoutMS) do Sleep(5);
  if not Task.Finished then raise Exception.Create('Catalog request did not finish');
end;

function TOfflineRecommendations.BeginCatalogUpdate: ICatalogUpdateTask;
begin
  Inc(Starts);
  Task := StartTestCatalogUpdate(Folder + 'bundled.json', Folder + 'cache.json', @FetchCatalog);
  Result := Task;
end;

function TOfflineRecommendations.ReadData: TRecommendationData;
begin
  Result := TRecommendationData.Create(Provider, Folder, Folder + 'bundled.json',
    Folder + 'imported.json', Folder + 'cache.json');
end;

procedure TAssociationRecommendationsTests.SetUp;
var ID: TGUID;
begin
  inherited SetUp;
  Forms.Application.Initialize;
  FetchCount := 0;
  HoldRequest := 0;
  Response := '';
  AssertEquals(0, CreateGUID(ID));
  FFolder := ExtractFilePath(ParamStr(0)) + 'rec-ui-' + GUIDToString(ID) + PathDelim;
  AssertTrue(CreateDir(ExcludeTrailingPathDelimiter(FFolder)));
  FModels := TStringList.Create;
  FModels.Add(Terra);
  FModels.Add(Luna);
end;

procedure TAssociationRecommendationsTests.TearDown;
begin
  InterlockedExchange(HoldRequest, 0);
  if Assigned(FForm) and Assigned(FForm.Task) then WaitForDownload(FForm.Task, 6000);
  FForm.Free;
  FModels.Free;
  if FFolder <> '' then
  begin
    DeleteFile(FFolder + 'bundled.json');
    DeleteFile(FFolder + 'imported.json');
    DeleteFile(FFolder + 'cache.json');
    DeleteFile(FFolder + 'remote.json');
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
  AssertFalse(FForm.BtnUpdateOfficial.Visible);
  FForm.UpdateOfficialClick(nil);
  AssertEquals(0, FForm.Starts);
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
    AssertEquals('Atualizar catálogo', FForm.BtnUpdateOfficial.Caption);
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
    Response := '{"schema":1,"runs":[]}';
    FForm.BtnUpdateOfficial.Click;
    CompleteUpdate;
    AssertTrue(Pos('Ainda não há avaliações oficiais', FForm.LblUpdate.Caption) > 0);
    Capture('rec-unpublished-pt');
    FForm.SourceList.ItemIndex := Ord(rsPersonal);
    FForm.FilterChanged(nil);
    AssertFalse(FForm.BtnUse.Enabled);
    Capture('rec-empty-pt');
  finally
    SetDefaultLang('en', LanguagesDir, 'iBiblia', False);
  end;
end;

procedure TAssociationRecommendationsTests.CompleteUpdate;
begin
  InterlockedExchange(HoldRequest, 0);
  WaitForDownload(FForm.Task, 6000);
  FForm.UpdateTimerTimer(nil);
  AssertFalse(FForm.UpdateTimer.Enabled);
  AssertTrue(FForm.BtnHistory.Enabled);
end;

procedure TAssociationRecommendationsTests.OfficialUpdateReloadsTheSelectedMode;
var Contents: TStringList;
begin
  Open;
  FForm.ModeList.ItemIndex := 1;
  FForm.FilterChanged(nil);
  AssertEquals(0, FetchCount);
  AssertTrue(FForm.BtnUpdateOfficial.Visible and FForm.BtnUpdateOfficial.Enabled);
  AssertTrue(FForm.SourceList.Left + FForm.SourceList.Width < FForm.BtnUpdateOfficial.Left);
  AddModel(Terra, 'low', 96, 880, True);
  AssertTrue(SaveCatalog(FFolder + 'remote.json', FRuns));
  Contents := TStringList.Create;
  try
    Contents.LoadFromFile(FFolder + 'remote.json');
    Response := Contents.Text;
  finally
    Contents.Free;
  end;
  InterlockedExchange(HoldRequest, 1);
  FForm.BtnUpdateOfficial.Click;
  AssertTrue(FForm.UpdateTimer.Enabled);
  FForm.UpdateTimerTimer(nil);
  AssertFalse(FForm.BtnUse.Enabled or FForm.BtnUpdateOfficial.Enabled);
  AssertEquals(SCUpdatingOfficial, FForm.LblOffline.Caption);
  FForm.UpdateOfficialClick(nil);
  AssertEquals(1, FForm.Starts);
  CompleteUpdate;
  AssertTrue(RequestThread <> GetCurrentThreadID);
  AssertEquals(1, FetchCount);
  AssertEquals(Ord(cusUpdated), Ord(FForm.Task.Status));
  AssertEquals(CatalogUpdateMessage(cusUpdated), FForm.LblUpdate.Caption);
  AssertEquals(1, FForm.ModeList.ItemIndex);
  AssertEquals(Terra, FForm.Profiles.Items[0]);
  AssertTrue(FForm.BtnUse.Enabled);
  FForm.BtnUpdateOfficial.Click;
  CompleteUpdate;
  AssertEquals(Ord(cusCurrent), Ord(FForm.Task.Status));
  AssertEquals(2, FetchCount);
  FForm.BtnUse.Click;
  AssertEquals('low', FForm.ChosenEffort);
  AssertTrue(FForm.ChosenComplete);
end;

procedure TAssociationRecommendationsTests.FailedUpdatePreservesChoiceAndImportedSource;
begin
  AddModel(Luna, 'default', 97, 930);
  Open;
  FForm.BtnCompare.Click;
  Response := 'not a catalog';
  FForm.BtnUpdateOfficial.Click;
  CompleteUpdate;
  AssertEquals(CatalogUpdateMessage(cusInvalid), FForm.LblUpdate.Caption);
  AssertEquals(Luna, FForm.Comparison.Cells[0, FForm.Comparison.Row]);
  AssertTrue(FForm.BtnUse.Enabled);
  InterlockedExchange(HoldRequest, 1);
  FForm.BtnUpdateOfficial.Click;
  FForm.SourceList.ItemIndex := Ord(rsImported);
  FForm.FilterChanged(nil);
  CompleteUpdate;
  AssertEquals(Ord(rsImported), FForm.SourceList.ItemIndex);
  AssertFalse(FForm.BtnUpdateOfficial.Enabled or FForm.BtnUse.Enabled);
  FForm.UpdateOfficialClick(nil);
  AssertEquals(2, FetchCount);
  AssertFalse(FileExists(FFolder + 'imported.json'));
end;

procedure TAssociationRecommendationsTests.CloseDuringRefreshDoesNotStartAnotherDownload;
var First, Second: ICatalogUpdateTask;
begin
  Open;
  Response := '{"schema":1,"runs":[]}';
  InterlockedExchange(HoldRequest, 1);
  FForm.BtnUpdateOfficial.Click;
  First := FForm.Task;
  FreeAndNil(FForm);
  try
    Second := StartTestCatalogUpdate(FFolder + 'bundled.json', FFolder + 'cache.json', @FetchCatalog);
    AssertTrue(First = Second);
  finally
    InterlockedExchange(HoldRequest, 0);
    WaitForDownload(First, 6000);
  end;
  AssertEquals(Ord(cusUnavailable), Ord(First.Status));
  AssertEquals(1, FetchCount);
  AssertFalse(FileExists(FFolder + 'cache.json'));
end;

procedure TOfficialCatalogLiveTests.QueryPublicRepositoryWithoutCredentials;
var ID: TGUID; Folder, Cache: string; Task: ICatalogUpdateTask; Runs: TCatalogRuns;
begin
  AssertEquals(0, CreateGUID(ID));
  Folder := ExtractFilePath(ParamStr(0)) + 'catalog-live-' + GUIDToString(ID);
  AssertTrue(CreateDir(Folder));
  Cache := Folder + PathDelim + 'official.json';
  try
    Task := StartTestCatalogUpdate(Folder + PathDelim + 'missing.json', Cache, nil);
    WaitForDownload(Task, 60000);
    WriteLn('GitHub catalog update: ', Task.Status);
    AssertTrue(CatalogUpdateMessage(Task.Status), Task.Status in [cusUpdated, cusUnavailable]);
    if Task.Status = cusUpdated then AssertTrue(LoadCatalog(Cache, Runs) and (Length(Runs) > 0))
    else AssertFalse(FileExists(Cache));
  finally
    DeleteFile(Cache);
    RemoveDir(Folder);
  end;
end;

initialization
  RegisterTest(TAssociationRecommendationsTests);
  if GetEnvironmentVariable('IBIBLIA_TEST_OFFICIAL_CATALOG') = '1' then
    RegisterTest(TOfficialCatalogLiveTests);

end.
