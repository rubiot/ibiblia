unit ai_processing_batch_test;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, ai_flows, ai_processing_batch,
  PatchFile, ai_batch_orchestrator, ai_batch_work_item, project_config,
  project_persistence, ai_credential_store, sqlite3conn, sqldb,
  Forms, Project, BibleScope, project_database_bootstrap, association_memory_service;

type
  TAIProcessingBatchTests = class(TTestCase)
  published
    procedure CreatePatchAppliesOnlyAcceptedFields;
    procedure CreatePatchSkipsRejectedChanges;
    procedure ApplyAcceptedResultKeepsUnownedFieldsUnchanged;
    procedure AcceptVerseProposalIncludesChangesInPatch;
    procedure RejectVerseProposalExcludesChangesFromPatch;
    procedure SelectedIndexesLimitAcceptedVerseApplication;
    procedure AssociationProposalAppliesOnlyPairsAndComments;
    procedure AssociationCountsMatchEachModeFilter;
    procedure DefaultAssociationPreparationSkipsProtectedVersesWithoutCredentials;
    procedure AssociationPreparationCompletesOrReplacesSavedPairs;
    procedure TranslationProposalAppliesOnlyDestinationText;
    procedure TranslationWithAssociationsProposalAppliesAtomically;
    procedure RejectedTranslationWithAssociationsProposalAppliesNothing;
    procedure TranslationOverwriteCanClearStaleAssociations;
    procedure TranslationPreparationFiltersFilledDestinations;
    procedure CommentsDefaultDecisionMergesCurrentAndAI;
    procedure KeepCurrentCommentsStillAppliesOtherChanges;
    procedure UseAICommentsReplacesCurrentComments;
    procedure EmptyAICommentsDoNotCreateCommentChange;
    procedure RejectedVerseDoesNotApplyCommentsDecision;
    procedure ApplyingAcceptedAssociationsCommitsBeforeRefresh;
  end;

  TAssociationBatchDialogTests = class(TTestCase)
  private
    FHadDialog, FDefaultSafe: Boolean;
    procedure CancelDialog(Data: PtrInt);
  published
    procedure ShowsEligibleCountsAndResetsTheSelection;
    procedure PresentsEffectiveConnectionForEachUsageType;
    procedure CancellingKeepsAllWorkItems;
  end;

implementation

uses
  Verse, llmclient, ai_settings_types, ai_global_settings,
  FormAssociationBatch, LCLTranslator, Controls, Graphics, ui_style, ONTTokenizer;

const
  FirstPair = '<par a="0" b="0">';
  BothPairs = FirstPair + '<par a="2" b="2">';

function AssociationItem(const Reference, Source, Destination, Pairs: string): TAIBatchWorkItem;
var
  Data: TVerseData;
begin
  Data := Default(TVerseData);
  Data.ReferenceID := Reference;
  Data.ReferenceName := Reference;
  Data.OriginalText := Source;
  Data.TranslatedText := Destination;
  Data.Associations := Pairs;
  Data.Comments := 'saved comments';
  Result := TAIBatchWorkItem.Create(1, Data);
end;

function IsolatedAISettings: TAIGlobalSettings;
var
  ID: TGUID;
begin
  CreateGUID(ID);
  Result := TAIGlobalSettings.Create(IncludeTrailingPathDelimiter(GetTempDir(False)) +
    GUIDToString(ID) + '.ini', TMemoryAICredentialStore.Create);
end;

procedure TAIProcessingBatchTests.CreatePatchAppliesOnlyAcceptedFields;
var
  OriginalData: TAIProcessingBatch;
  Batch: TAIProcessingBatch;
  Patch: TPatchFile;
  AppliedCount: Integer;
begin
  OriginalData := TAIProcessingBatch.Create;
  Batch := TAIProcessingBatch.Create;
  try
    OriginalData.Add('40,1,1', 'source old', 'destination old', 'pairs old', 'comments old', 1);
    Batch.Add('40,1,1', 'source new', 'destination new', 'pairs new', 'comments new', 2);
    Batch.SetFieldAccepted(0, arfDestinationText, True);
    Batch.SetFieldAccepted(0, arfComments, True);

    Patch := Batch.CreatePatch(OriginalData, nil, AppliedCount);
    try
      AssertEquals(1, AppliedCount);
      AssertEquals('source old', Patch.SourceText[0]);
      AssertEquals('destination new', Patch.DestinationText[0]);
      AssertEquals('pairs old', Patch.Pairs[0]);
      AssertEquals('comments old<br/><br/>comments new', Patch.Comments[0]);
      AssertEquals('1', Patch.Status[0]);
    finally
      Patch.Free;
    end;
  finally
    Batch.Free;
    OriginalData.Free;
  end;
end;

procedure TAIProcessingBatchTests.CreatePatchSkipsRejectedChanges;
var
  OriginalData: TAIProcessingBatch;
  Batch: TAIProcessingBatch;
  Patch: TPatchFile;
  AppliedCount: Integer;
begin
  OriginalData := TAIProcessingBatch.Create;
  Batch := TAIProcessingBatch.Create;
  try
    OriginalData.Add('40,1,1', 'source old', 'destination old', 'pairs old', 'comments old', 1);
    Batch.Add('40,1,1', 'source new', 'destination new', 'pairs new', 'comments new', 2);

    Patch := Batch.CreatePatch(OriginalData, nil, AppliedCount);
    try
      AssertEquals(0, AppliedCount);
      AssertEquals(0, Patch.Reference.Count);
    finally
      Patch.Free;
    end;
  finally
    Batch.Free;
    OriginalData.Free;
  end;
end;

procedure TAIProcessingBatchTests.ApplyAcceptedResultKeepsUnownedFieldsUnchanged;
var
  OriginalData: TAIProcessingBatch;
  Batch: TAIProcessingBatch;
  FlowResult: TAIFlowResult;
begin
  OriginalData := TAIProcessingBatch.Create;
  Batch := TAIProcessingBatch.Create;
  FlowResult := TAIFlowResult.Create;
  try
    OriginalData.Add('40,1,1', 'source original', 'destination original',
      'pairs old', 'comments old', 1);
    Batch.Add('40,1,1', 'source original', 'destination original',
      'pairs old', 'comments old', 1);

    FlowResult.SetAcceptedPairs('pairs new');
    Batch.ApplyAcceptedResult(0, FlowResult);
    Batch.AcceptAllChangedFields(OriginalData, 0);

    AssertFalse(Batch.FieldChanged(OriginalData, 0, arfSourceText));
    AssertFalse(Batch.FieldChanged(OriginalData, 0, arfDestinationText));
    AssertTrue(Batch.FieldChanged(OriginalData, 0, arfAssociations));
    AssertFalse(Batch.FieldChanged(OriginalData, 0, arfComments));
    AssertFalse(Batch.IsFieldAccepted(0, arfSourceText));
    AssertFalse(Batch.IsFieldAccepted(0, arfDestinationText));
    AssertTrue(Batch.IsFieldAccepted(0, arfAssociations));
    AssertFalse(Batch.IsFieldAccepted(0, arfComments));
    AssertEquals(1, Batch.AcceptedFieldChanges(OriginalData, 0));
  finally
    FlowResult.Free;
    Batch.Free;
    OriginalData.Free;
  end;
end;

procedure TAIProcessingBatchTests.AcceptVerseProposalIncludesChangesInPatch;
var
  OriginalData: TAIProcessingBatch;
  Batch: TAIProcessingBatch;
  Patch: TPatchFile;
  AppliedCount: Integer;
begin
  OriginalData := TAIProcessingBatch.Create;
  Batch := TAIProcessingBatch.Create;
  try
    OriginalData.Add('40,1,1', 'source old', 'destination old',
      'pairs old', 'comments old', 1);
    Batch.Add('40,1,1', 'source old', 'destination new',
      'pairs old', 'comments old', 1);

    Batch.AcceptVerseProposal(OriginalData, 0);

    Patch := Batch.CreatePatch(OriginalData, nil, AppliedCount);
    try
      AssertEquals(1, AppliedCount);
      AssertEquals('destination new', Patch.DestinationText[0]);
    finally
      Patch.Free;
    end;
  finally
    Batch.Free;
    OriginalData.Free;
  end;
end;

procedure TAIProcessingBatchTests.RejectVerseProposalExcludesChangesFromPatch;
var
  OriginalData: TAIProcessingBatch;
  Batch: TAIProcessingBatch;
  Patch: TPatchFile;
  AppliedCount: Integer;
begin
  OriginalData := TAIProcessingBatch.Create;
  Batch := TAIProcessingBatch.Create;
  try
    OriginalData.Add('40,1,1', 'source old', 'destination old',
      'pairs old', 'comments old', 1);
    Batch.Add('40,1,1', 'source old', 'destination new',
      'pairs old', 'comments old', 1);

    Batch.AcceptVerseProposal(OriginalData, 0);
    Batch.RejectVerseProposal(0);

    Patch := Batch.CreatePatch(OriginalData, nil, AppliedCount);
    try
      AssertEquals(0, AppliedCount);
      AssertEquals(0, Patch.Reference.Count);
    finally
      Patch.Free;
    end;
  finally
    Batch.Free;
    OriginalData.Free;
  end;
end;

procedure TAIProcessingBatchTests.SelectedIndexesLimitAcceptedVerseApplication;
var
  OriginalData: TAIProcessingBatch;
  Batch: TAIProcessingBatch;
  SelectedIndexes: TAIBatchIndexList;
  Patch: TPatchFile;
  AppliedCount: Integer;
begin
  OriginalData := TAIProcessingBatch.Create;
  Batch := TAIProcessingBatch.Create;
  SelectedIndexes := TAIBatchIndexList.Create;
  try
    OriginalData.Add('40,1,1', 'source 1', 'destination 1',
      'pairs old 1', 'comments old 1', 1);
    OriginalData.Add('40,1,2', 'source 2', 'destination 2',
      'pairs old 2', 'comments old 2', 1);
    Batch.Add('40,1,1', 'source 1', 'destination new 1',
      'pairs old 1', 'comments old 1', 1);
    Batch.Add('40,1,2', 'source 2', 'destination new 2',
      'pairs old 2', 'comments old 2', 1);

    Batch.AcceptVerseProposal(OriginalData, 0);
    Batch.AcceptVerseProposal(OriginalData, 1);
    SelectedIndexes.Add('1');

    Patch := Batch.CreatePatch(OriginalData, SelectedIndexes, AppliedCount);
    try
      AssertEquals(1, AppliedCount);
      AssertEquals('40,1,2', Patch.Reference[0]);
      AssertEquals('destination new 2', Patch.DestinationText[0]);
      AssertEquals(1, Batch.CountAcceptedVerses(OriginalData, SelectedIndexes));
    finally
      Patch.Free;
    end;
  finally
    SelectedIndexes.Free;
    Batch.Free;
    OriginalData.Free;
  end;
end;

procedure TAIProcessingBatchTests.AssociationProposalAppliesOnlyPairsAndComments;
var
  OriginalData: TAIProcessingBatch;
  Batch: TAIProcessingBatch;
  FlowResult: TAIFlowResult;
  Patch: TPatchFile;
  AppliedCount: Integer;
begin
  OriginalData := TAIProcessingBatch.Create;
  Batch := TAIProcessingBatch.Create;
  FlowResult := TAIFlowResult.Create;
  try
    OriginalData.Add('40,1,1', 'source old', 'destination old',
      'pairs old', 'comments old', 1);
    Batch.Add('40,1,1', 'source old', 'destination old',
      'pairs old', 'comments old', 1);

    FlowResult.SetAcceptedPairs('pairs new');
    FlowResult.SetAcceptedComments('comments new');
    Batch.ApplyAcceptedResult(0, FlowResult);
    Batch.AcceptVerseProposal(OriginalData, 0);

    Patch := Batch.CreatePatch(OriginalData, nil, AppliedCount);
    try
      AssertEquals(1, AppliedCount);
      AssertEquals('source old', Patch.SourceText[0]);
      AssertEquals('destination old', Patch.DestinationText[0]);
      AssertEquals('pairs new', Patch.Pairs[0]);
      AssertEquals('comments old<br/><br/>comments new', Patch.Comments[0]);
      AssertEquals('1', Patch.Status[0]);
      AssertFalse(Batch.IsFieldAccepted(0, arfSourceText));
      AssertFalse(Batch.IsFieldAccepted(0, arfDestinationText));
      AssertTrue(Batch.IsFieldAccepted(0, arfAssociations));
      AssertTrue(Batch.IsFieldAccepted(0, arfComments));
    finally
      Patch.Free;
    end;
  finally
    FlowResult.Free;
    Batch.Free;
    OriginalData.Free;
  end;
end;

procedure TAssociationBatchDialogTests.ShowsEligibleCountsAndResetsTheSelection;
var
  Dialog: TFrmAssociationBatch;
  Summary: TAssociationBatchSummary;
  Usage: TAssociationBatchUsage;
  LanguagesDir: string;

  procedure Capture(const Name: string);
  var
    Directory: string;
    Bitmap: TBitmap;
    Picture: TPortableNetworkGraphic;
  begin
    Directory := GetEnvironmentVariable('IBIBLIA_BATCH_UI_CAPTURE');
    if Directory = '' then Exit;
    Dialog.Repaint;
    Forms.Application.ProcessMessages;
    Bitmap := Dialog.GetFormImage;
    Picture := TPortableNetworkGraphic.Create;
    try
      Picture.Assign(Bitmap);
      Picture.SaveToFile(IncludeTrailingPathDelimiter(Directory) + Name + '.png');
    finally
      Picture.Free;
      Bitmap.Free;
    end;
  end;

begin
  Forms.Application.Initialize;
  LanguagesDir := ExpandFileName(ExtractFilePath(ParamStr(0)) + '..\languages');
  SetDefaultLang('pt', LanguagesDir, 'iBiblia', False);
  Dialog := nil;
  try
    Dialog := TFrmAssociationBatch.Create(nil);
    Summary := Default(TAssociationBatchSummary);
    Summary.Unassociated := 30;
    Summary.Partial := 12;
    Summary.Complete := 6;
    Usage := Default(TAssociationBatchUsage);
    Usage.IsPlan := True;
    Usage.Account := 'Conta de teste · Projeto A';
    Usage.Model := 'modelo-teste';
    Dialog.Configure('Mateus 5', Summary, Usage);
    Dialog.Show;
    AssertEquals('Associar versículos com IA', Dialog.Caption);
    AssertEquals('Plano ChatGPT · modelo-teste', Dialog.LblConnection.Caption);
    AssertEquals(Usage.Account, Dialog.LblAccount.Caption);
    AssertTrue(Pos('OpenAI', Dialog.LblNotice.Caption) > 0);
    AssertTrue(Pos('créditos', Dialog.LblNotice.Caption) > 0);
    AssertEquals('48 versículos', Dialog.LblTotal.Caption);
    AssertTrue(Dialog.RadioUnassociated.Checked);
    AssertEquals('30 versículos serão enviados à IA.', Dialog.LblSending.Caption);
    AssertTrue(Dialog.BtnProcess.Enabled);
    Capture('apenas-sem-associacoes');
    Dialog.RadioComplete.Checked := True;
    AssertEquals(Ord(abmComplete), Ord(Dialog.Mode));
    AssertEquals('42 versículos serão enviados à IA.', Dialog.LblSending.Caption);
    AssertEquals(SCompleteMissingHint, Dialog.LblEffect.Caption);
    AssertTrue(Dialog.LblNotice.Visible);
    AssertEquals(SBatchPlanNotice, Dialog.LblNotice.Caption);
    Capture('completar');
    Dialog.RadioRedo.Checked := True;
    AssertEquals(Ord(abmRedo), Ord(Dialog.Mode));
    AssertEquals('48 versículos serão enviados à IA.', Dialog.LblSending.Caption);
    AssertEquals(SRedoAllWarning, Dialog.LblEffect.Caption);
    AssertEquals(UIErrorColor, Dialog.LblEffect.Font.Color);
    Capture('refazer');
    Usage.IsPlan := False;
    Usage.Provider := 'Servidor local';
    Dialog.Configure('Mateus 5', Summary, Usage);
    Capture('provedor-api');
    Summary.Unassociated := 0;
    Summary.Partial := 0;
    Summary.Complete := 1;
    Dialog.Configure('Mateus 5:14', Summary, Usage);
    AssertEquals(Ord(abmUnassociated), Ord(Dialog.Mode));
    AssertFalse(Dialog.BtnProcess.Enabled);
    AssertEquals(SSendNone, Dialog.LblSending.Caption);
    Dialog.RadioComplete.Checked := True;
    AssertFalse(Dialog.BtnProcess.Enabled);
    Dialog.RadioRedo.Checked := True;
    AssertTrue(Dialog.BtnProcess.Enabled);
    AssertEquals(SSendOne, Dialog.LblSending.Caption);
    Summary.Complete := 0;
    Summary.Unavailable := 1;
    Dialog.Configure('Mateus 5:14', Summary, Usage);
    AssertTrue(Dialog.LblUnavailable.Visible);
    Dialog.RadioRedo.Checked := True;
    AssertFalse(Dialog.BtnProcess.Enabled);
  finally
    Dialog.Free;
    SetDefaultLang('en', LanguagesDir, 'iBiblia', False);
  end;
end;

procedure TAssociationBatchDialogTests.PresentsEffectiveConnectionForEachUsageType;
var
  Dialog: TFrmAssociationBatch;
  Summary: TAssociationBatchSummary;
  Usage: TAssociationBatchUsage;
  PlanHeight: Integer;

  procedure CheckLayout;
  begin
    AssertTrue(Dialog.LblEffect.Top + Dialog.LblEffect.Height <= Dialog.UsagePanel.Top);
    AssertTrue(Dialog.UsagePanel.Top + Dialog.UsagePanel.Height < Dialog.BtnProcess.Top);
    AssertTrue(Dialog.BtnProcess.Top + Dialog.BtnProcess.Height <= Dialog.ClientHeight);
    AssertEquals(Dialog.BtnCancel.Top, Dialog.BtnProcess.Top);
  end;

begin
  Forms.Application.Initialize;
  SetDefaultLang('en', ExpandFileName(ExtractFilePath(ParamStr(0)) + '..\languages'),
    'iBiblia', False);
  Summary := Default(TAssociationBatchSummary);
  Summary.Unassociated := 1;
  Usage := Default(TAssociationBatchUsage);
  Usage.Provider := 'Example & Co.';
  Usage.Model := 'model-1';
  Usage.Account := 'test@example.invalid';
  Dialog := TFrmAssociationBatch.Create(nil);
  try
    Dialog.Configure('Matthew 1', Summary, Usage);
    Dialog.Show;
    CheckLayout;
    AssertEquals('API · Example & Co. · model-1', Dialog.LblConnection.Caption);
    AssertFalse(Dialog.LblAccount.Visible or Dialog.LblNotice.Visible);
    AssertEquals('', Dialog.LblAccount.Caption);
    Usage.IsPlan := True;
    Dialog.Configure('Matthew 1', Summary, Usage);
    CheckLayout;
    PlanHeight := Dialog.ClientHeight;
    AssertEquals('ChatGPT plan · model-1', Dialog.LblConnection.Caption);
    AssertTrue(Dialog.LblAccount.Visible and Dialog.LblNotice.Visible);
    AssertEquals(Usage.Account, Dialog.LblAccount.Caption);
    AssertTrue(Pos('credits', Dialog.LblNotice.Caption) > 0);
    AssertTrue(Dialog.LblNotice.Top + Dialog.LblNotice.Height <= Dialog.UsagePanel.Height);
    Usage.IsPlan := False;
    Dialog.Configure('Matthew 1', Summary, Usage);
    CheckLayout;
    AssertTrue(Dialog.ClientHeight < PlanHeight);
    AssertEquals('', Dialog.LblNotice.Caption);
    AssertEquals('', Dialog.LblAccount.Hint);
  finally
    Dialog.Free;
  end;
end;

procedure TAssociationBatchDialogTests.CancelDialog(Data: PtrInt);
var
  Dialog: TFrmAssociationBatch;
begin
  if Screen.ActiveCustomForm is TFrmAssociationBatch then
  begin
    Dialog := TFrmAssociationBatch(Screen.ActiveCustomForm);
    FHadDialog := True;
    FDefaultSafe := Dialog.RadioUnassociated.Checked;
    Dialog.RadioRedo.Checked := True;
    Dialog.BtnCancel.Click;
  end
  else if Assigned(Screen.ActiveCustomForm) then
    Screen.ActiveCustomForm.ModalResult := mrCancel;
end;

procedure TAssociationBatchDialogTests.CancellingKeepsAllWorkItems;
var
  Items: TAIBatchWorkItemList;
  Mode: TAssociationBatchMode;
begin
  Forms.Application.Initialize;
  Items := TAIBatchWorkItemList.Create;
  try
    Items.AddItem(AssociationItem('40,1,1', 'one two', 'um dois', FirstPair));
    Items.AddItem(AssociationItem('40,1,2', 'one two', 'um dois', ''));
    Mode := abmRedo;
    Forms.Application.QueueAsyncCall(@CancelDialog, 0);
    AssertFalse(ConfirmAssociationBatch('Matthew 1', Items,
      Default(TAssociationBatchUsage), Mode));
    AssertTrue(FHadDialog and FDefaultSafe);
    AssertEquals(Ord(abmUnassociated), Ord(Mode));
    AssertEquals(2, Items.Count);
    AssertEquals(FirstPair, Items[0].VerseData.Associations);
  finally
    Forms.Application.RemoveAsyncCalls(Self);
    Items.Free;
  end;
end;

procedure TAIProcessingBatchTests.AssociationCountsMatchEachModeFilter;
const
  Expected: array[TAssociationBatchMode] of Integer = (1, 2, 5);
var
  Mode: TAssociationBatchMode;
  Items: TAIBatchWorkItemList;
  Summary: TAssociationBatchSummary;
begin
  for Mode in TAssociationBatchMode do
  begin
    Items := TAIBatchWorkItemList.Create;
    try
      Items.AddItem(AssociationItem('partial', 'one two', 'um dois', FirstPair));
      Items.AddItem(AssociationItem('corrupt', 'a b', 'c d', FirstPair + '<par a="2" b="99">'));
      Items.AddItem(AssociationItem('fresh', 'one two', 'um dois', ''));
      Items.AddItem(AssociationItem('no-source', ' ', 'um', ''));
      Items.AddItem(AssociationItem('source-full', 'one', 'um dois', FirstPair));
      Items.AddItem(AssociationItem('target-full', 'one two', 'um', FirstPair));
      Items.AddItem(AssociationItem('no-target', 'one', '...', ''));
      Items.AddItem(AssociationItem('malformed', 'a', 'b', 'broken'));
      Items.AddItem(AssociationItem('full', 'one two', 'um dois', BothPairs));

      Summary := CountAssociationVerses(Items);
      AssertEquals('Counting must leave the selection intact', 9, Items.Count);
      AssertEquals(1, Summary.Unassociated);
      AssertEquals(1, Summary.Partial);
      AssertEquals(3, Summary.Complete);
      AssertEquals(4, Summary.Unavailable);
      AssertEquals(Expected[Mode], EligibleAssociationCount(Summary, Mode));
      AssertEquals(9 - Expected[Mode], FilterAssociationItems(Items, Mode));
      AssertEquals(Expected[Mode], Items.Count);
      if Mode = abmUnassociated then
        AssertEquals('fresh', Items[0].VerseData.ReferenceID)
      else
      begin
        AssertEquals('partial', Items[0].VerseData.ReferenceID);
        AssertEquals('fresh', Items[1].VerseData.ReferenceID);
      end;
      if Mode = abmRedo then
      begin
        AssertEquals('source-full', Items[2].VerseData.ReferenceID);
        AssertEquals('target-full', Items[3].VerseData.ReferenceID);
        AssertEquals('full', Items[4].VerseData.ReferenceID);
      end;
    finally
      Items.Free;
    end;
  end;
end;

procedure TAIProcessingBatchTests.DefaultAssociationPreparationSkipsProtectedVersesWithoutCredentials;
var
  Settings: TAIGlobalSettings;
  Orchestrator: TAIBatchOrchestrator;
  Items: TAIBatchWorkItemList;
  Preparation: TAIBatchPreparation;
begin
  Settings := IsolatedAISettings;
  Orchestrator := TAIBatchOrchestrator.Create(nil, nil, Settings);
  Items := TAIBatchWorkItemList.Create;
  Preparation := Default(TAIBatchPreparation);
  try
    Items.AddItem(AssociationItem('40,1,1', 'one two', 'um dois', FirstPair));
    Items.AddItem(AssociationItem('40,1,2', 'one two', 'um dois', BothPairs));
    Preparation := Orchestrator.PrepareBatch('association', Items, 2);
    AssertEquals(2, Preparation.SkippedCount);
    AssertEquals(0, Items.Count);
    AssertFalse(Assigned(Preparation.Flow));
    AssertFalse(Assigned(Preparation.Manager));
  finally
    Preparation.Manager.Free;
    Items.Free;
    Orchestrator.Free;
    Settings.Free;
  end;
end;

procedure TAIProcessingBatchTests.AssociationPreparationCompletesOrReplacesSavedPairs;
const
  SwappedPairs = '<par a="0" b="2"><par a="2" b="0">';
var
  Settings: TAIGlobalSettings;
  Orchestrator: TAIBatchOrchestrator;

  procedure CheckMode(Mode: TAssociationBatchMode; const Reply, ExpectedPairs: string);
  var
    Items: TAIBatchWorkItemList;
    Preparation: TAIBatchPreparation;
    Data: TVerseData;
    Source, Target: TVerse;
    Messages: TLLMMessageArray;
    Parsed: TAIFlowResult;
    Original, Proposed: TAIProcessingBatch;
    Patch: TPatchFile;
    AppliedCount: Integer;
  begin
    Items := TAIBatchWorkItemList.Create;
    Preparation := Default(TAIBatchPreparation);
    Original := TAIProcessingBatch.Create;
    Proposed := TAIProcessingBatch.Create;
    try
      Items.AddItem(AssociationItem('40,1,1', 'word word', 'palavra palavra', FirstPair));
      Items.AddItem(AssociationItem('40,1,2', 'one two', 'um dois', BothPairs));
      Items.AddItem(AssociationItem('40,1,3', 'one two', 'um dois', ''));
      Preparation := Orchestrator.PrepareBatch('association', Items, 2, Mode);
      AssertEquals(Ord(Mode = abmComplete), Preparation.SkippedCount);
      AssertEquals(3 - Preparation.SkippedCount, Items.Count);
      AssertEquals('40,1,3', Items[Items.Count - 1].VerseData.ReferenceID);
      AssertTrue(Assigned(Preparation.Flow));
      AssertTrue(Assigned(Preparation.Manager));
      AssertEquals(0, Preparation.Manager.TotalJobs);
      Data := Items[0].VerseData;
      AssertEquals('Review must retain the original XML', FirstPair, Data.Associations);
      Original.Add(Data.ReferenceID, Data.OriginalText, Data.TranslatedText,
        Data.Associations, Data.Comments, Data.Status);
      Proposed.Add(Data.ReferenceID, Data.OriginalText, Data.TranslatedText,
        Data.Associations, Data.Comments, Data.Status);

      Items[0].CreateTempVersePair(Source, Target);
      try
        if Mode = abmComplete then AssertEquals(FirstPair, Source.Pairs)
        else AssertEquals('Redo starts with no associations', '', Source.Pairs);
        Messages := Preparation.Flow.BuildMessages(Source);
        AssertEquals(2, Length(Messages));
        AssertTrue(Pos('[1]word [2]word', Messages[1].Content) > 0);
        AssertEquals(Mode = abmComplete, Pos('[[[1],[1]]]', Messages[1].Content) > 0);
        Parsed := Preparation.Flow.ParseResponse(Reply, Source);
        try
          AssertEquals('', Parsed.ParseError);
          Preparation.Flow.ApplyResult(Parsed, Source);
          AssertEquals(ExpectedPairs, Parsed.AcceptedPairs);
          Proposed.ApplyAcceptedResult(0, Parsed);
        finally
          Parsed.Free;
        end;
      finally
        Source.PairedVerse := nil;
        Target.PairedVerse := nil;
        Target.Free;
        Source.Free;
      end;

      AssertEquals(FirstPair, Original.Pairs[0]);
      Proposed.AcceptVerseProposal(Original, 0);
      Patch := Proposed.CreatePatch(Original, nil, AppliedCount);
      try
        AssertEquals(1, AppliedCount);
        AssertEquals(ExpectedPairs, Patch.Pairs[0]);
        AssertEquals('saved comments', Patch.Comments[0]);
      finally
        Patch.Free;
      end;
    finally
      Proposed.Free;
      Original.Free;
      Preparation.Manager.Free;
      Items.Free;
    end;
  end;

begin
  Settings := IsolatedAISettings;
  Orchestrator := TAIBatchOrchestrator.Create(nil, nil, Settings);
  try
    Settings.SetValue(aisModel, 'gpt-4o-mini');
    Settings.StageCredential('OpenAI', 'synthetic-batch-key');
    // The first proposal conflicts with a saved association in completion mode.
    CheckMode(abmComplete, '{"data":[[[1],[2]],[[2],[2]]]}', BothPairs);
    CheckMode(abmRedo, '{"data":[[[1],[2]],[[2],[1]]]}', SwappedPairs);
  finally
    Orchestrator.Free;
    Settings.Free;
  end;
end;

procedure TAIProcessingBatchTests.TranslationProposalAppliesOnlyDestinationText;
var
  OriginalData: TAIProcessingBatch;
  Batch: TAIProcessingBatch;
  FlowResult: TAIFlowResult;
  Patch: TPatchFile;
  AppliedCount: Integer;
begin
  OriginalData := TAIProcessingBatch.Create;
  Batch := TAIProcessingBatch.Create;
  FlowResult := TAIFlowResult.Create;
  try
    OriginalData.Add('40,1,1', 'source old', 'destination old',
      'pairs old', 'comments old', 1);
    Batch.Add('40,1,1', 'source old', 'destination old',
      'pairs old', 'comments old', 1);

    FlowResult.SetAcceptedDestinationText('destination new');
    Batch.ApplyAcceptedResult(0, FlowResult);
    Batch.AcceptVerseProposal(OriginalData, 0);

    Patch := Batch.CreatePatch(OriginalData, nil, AppliedCount);
    try
      AssertEquals(1, AppliedCount);
      AssertEquals('source old', Patch.SourceText[0]);
      AssertEquals('destination new', Patch.DestinationText[0]);
      AssertEquals('pairs old', Patch.Pairs[0]);
      AssertEquals('comments old', Patch.Comments[0]);
      AssertEquals('1', Patch.Status[0]);
      AssertFalse(Batch.IsFieldAccepted(0, arfSourceText));
      AssertTrue(Batch.IsFieldAccepted(0, arfDestinationText));
      AssertFalse(Batch.IsFieldAccepted(0, arfAssociations));
      AssertFalse(Batch.IsFieldAccepted(0, arfComments));
    finally
      Patch.Free;
    end;
  finally
    FlowResult.Free;
    Batch.Free;
    OriginalData.Free;
  end;
end;


procedure TAIProcessingBatchTests.TranslationWithAssociationsProposalAppliesAtomically;
var
  OriginalData: TAIProcessingBatch;
  Batch: TAIProcessingBatch;
  FlowResult: TAIFlowResult;
  Patch: TPatchFile;
  AppliedCount: Integer;
begin
  OriginalData := TAIProcessingBatch.Create;
  Batch := TAIProcessingBatch.Create;
  FlowResult := TAIFlowResult.Create;
  try
    OriginalData.Add('40,1,1', 'source old', 'destination old',
      'pairs old', 'comments old', 1);
    Batch.Add('40,1,1', 'source old', 'destination old',
      'pairs old', 'comments old', 1);

    FlowResult.SetAcceptedDestinationText('destination new');
    FlowResult.SetAcceptedPairs('pairs new');
    Batch.ApplyAcceptedResult(0, FlowResult);
    Batch.AcceptVerseProposal(OriginalData, 0);

    AssertTrue(Batch.IsFieldAccepted(0, arfDestinationText));
    AssertTrue(Batch.IsFieldAccepted(0, arfAssociations));
    AssertEquals(2, Batch.AcceptedFieldChanges(OriginalData, 0));

    Patch := Batch.CreatePatch(OriginalData, nil, AppliedCount);
    try
      AssertEquals(1, AppliedCount);
      AssertEquals('source old', Patch.SourceText[0]);
      AssertEquals('destination new', Patch.DestinationText[0]);
      AssertEquals('pairs new', Patch.Pairs[0]);
      AssertEquals('comments old', Patch.Comments[0]);
      AssertEquals('1', Patch.Status[0]);
    finally
      Patch.Free;
    end;
  finally
    FlowResult.Free;
    Batch.Free;
    OriginalData.Free;
  end;
end;

procedure TAIProcessingBatchTests.RejectedTranslationWithAssociationsProposalAppliesNothing;
var
  OriginalData: TAIProcessingBatch;
  Batch: TAIProcessingBatch;
  FlowResult: TAIFlowResult;
  Patch: TPatchFile;
  AppliedCount: Integer;
begin
  OriginalData := TAIProcessingBatch.Create;
  Batch := TAIProcessingBatch.Create;
  FlowResult := TAIFlowResult.Create;
  try
    OriginalData.Add('40,1,1', 'source old', 'destination old',
      'pairs old', 'comments old', 1);
    Batch.Add('40,1,1', 'source old', 'destination old',
      'pairs old', 'comments old', 1);

    FlowResult.SetAcceptedDestinationText('destination new');
    FlowResult.SetAcceptedPairs('pairs new');
    Batch.ApplyAcceptedResult(0, FlowResult);
    Batch.AcceptVerseProposal(OriginalData, 0);
    Batch.RejectVerseProposal(0);

    AssertFalse(Batch.IsFieldAccepted(0, arfDestinationText));
    AssertFalse(Batch.IsFieldAccepted(0, arfAssociations));

    Patch := Batch.CreatePatch(OriginalData, nil, AppliedCount);
    try
      AssertEquals(0, AppliedCount);
      AssertEquals(0, Patch.Reference.Count);
    finally
      Patch.Free;
    end;
  finally
    FlowResult.Free;
    Batch.Free;
    OriginalData.Free;
  end;
end;

procedure TAIProcessingBatchTests.TranslationOverwriteCanClearStaleAssociations;
var
  OriginalData: TAIProcessingBatch;
  Batch: TAIProcessingBatch;
  FlowResult: TAIFlowResult;
  Patch: TPatchFile;
  AppliedCount: Integer;
begin
  OriginalData := TAIProcessingBatch.Create;
  Batch := TAIProcessingBatch.Create;
  FlowResult := TAIFlowResult.Create;
  try
    OriginalData.Add('40,1,1', 'source old', 'destination old',
      'pairs old', 'comments old', 1);
    Batch.Add('40,1,1', 'source old', 'destination old',
      'pairs old', 'comments old', 1);

    FlowResult.SetAcceptedDestinationText('destination new');
    FlowResult.SetAcceptedPairs('');
    Batch.ApplyAcceptedResult(0, FlowResult);
    Batch.AcceptVerseProposal(OriginalData, 0);

    AssertTrue(Batch.IsFieldAccepted(0, arfDestinationText));
    AssertTrue(Batch.IsFieldAccepted(0, arfAssociations));

    Patch := Batch.CreatePatch(OriginalData, nil, AppliedCount);
    try
      AssertEquals(1, AppliedCount);
      AssertEquals('source old', Patch.SourceText[0]);
      AssertEquals('destination new', Patch.DestinationText[0]);
      AssertEquals('', Patch.Pairs[0]);
      AssertEquals('comments old', Patch.Comments[0]);
      AssertEquals('1', Patch.Status[0]);
    finally
      Patch.Free;
    end;
  finally
    FlowResult.Free;
    Batch.Free;
    OriginalData.Free;
  end;
end;

procedure TAIProcessingBatchTests.TranslationPreparationFiltersFilledDestinations;

  function NewWorkItem(const ReferenceId, DestinationText: string): TAIBatchWorkItem;
  var
    VerseData: TVerseData;
  begin
    VerseData := Default(TVerseData);
    VerseData.ReferenceID := ReferenceId;
    VerseData.ReferenceName := ReferenceId;
    VerseData.OriginalText := 'source ' + ReferenceId;
    VerseData.TranslatedText := DestinationText;
    Result := TAIBatchWorkItem.Create(1, VerseData);
  end;

  procedure ReleasePreparation(var Preparation: TAIBatchPreparation);
  begin
    Preparation.Flow := nil;
    FreeAndNil(Preparation.Manager);
  end;

var
  Config: TProjectConfig;
  Persistence: TProjectPersistence;
  Connection: TSQLite3Connection;
  Transaction: TSQLTransaction;
  FileName: string;
  Orchestrator: TAIBatchOrchestrator;
  Items: TAIBatchWorkItemList;
  Preparation: TAIBatchPreparation;
begin
  FileName := GetTempFileName(GetTempDir(False), 'aib');
  Persistence := nil;
  Config := nil;
  Orchestrator := nil;
  Preparation := Default(TAIBatchPreparation);
  try
    Connection := TSQLite3Connection.Create(nil);
    Transaction := TSQLTransaction.Create(Connection);
    try
      Connection.DatabaseName := FileName;
      Connection.Transaction := Transaction;
      Connection.Open;
      Transaction.StartTransaction;
      Connection.ExecuteDirect('create table info (id text primary key, valor text)');
      Connection.ExecuteDirect('create table pares (' +
        'pare_id text primary key, pare_ref text, pare_texto_origem text, ' +
        'pare_texto_destino text, pare_texto_consulta1 text, ' +
        'pare_texto_consulta2 text, pare_pares text, pare_situacao integer, ' +
        'pare_comentarios text)');
      Connection.ExecuteDirect('insert into info values (' +
        '''ai.common.model'', ''test-only-model'')');
      Transaction.Commit;
    finally
      Connection.Free;
    end;
    Persistence := TProjectPersistence.Create;
    Persistence.Open(FileName);
    Config := TProjectConfig.Create(Persistence);
    Config.AICredentials.Stage(acsCommon, 'fake-key');
    Orchestrator := TAIBatchOrchestrator.Create(Config, nil);
    Items := TAIBatchWorkItemList.Create;
    try
      Items.AddItem(NewWorkItem('filled-1', 'translation one'));
      Items.AddItem(NewWorkItem('filled-2', 'translation two'));

      Preparation := Orchestrator.PrepareBatch('translation', Items, 2);

      AssertEquals(2, Preparation.SkippedCount);
      AssertEquals(0, Items.Count);
      AssertFalse(Assigned(Preparation.Flow));
      AssertFalse(Assigned(Preparation.Manager));
    finally
      ReleasePreparation(Preparation);
      Items.Free;
    end;

    Items := TAIBatchWorkItemList.Create;
    try
      Items.AddItem(NewWorkItem('filled', 'existing translation'));
      Items.AddItem(NewWorkItem('empty', ''));

      Preparation := Orchestrator.PrepareBatch('translation', Items, 2);

      AssertEquals(1, Preparation.SkippedCount);
      AssertEquals(1, Items.Count);
      AssertEquals('empty', Items[0].VerseData.ReferenceID);
      AssertTrue(Assigned(Preparation.Flow));
      AssertTrue(Assigned(Preparation.Manager));
      AssertEquals('Preparation must not queue or start worker jobs', 0,
        Preparation.Manager.TotalJobs);
    finally
      ReleasePreparation(Preparation);
      Items.Free;
    end;

    Items := TAIBatchWorkItemList.Create;
    try
      Items.AddItem(NewWorkItem('empty-1', ''));
      Items.AddItem(NewWorkItem('empty-2', '   '));

      Preparation := Orchestrator.PrepareBatch('translation', Items, 2);

      AssertEquals(0, Preparation.SkippedCount);
      AssertEquals(2, Items.Count);
      AssertTrue(Assigned(Preparation.Flow));
      AssertTrue(Assigned(Preparation.Manager));
      AssertEquals('Preparation must not queue or start worker jobs', 0,
        Preparation.Manager.TotalJobs);
    finally
      ReleasePreparation(Preparation);
      Items.Free;
    end;
  finally
    Orchestrator.Free;
    Config.Free;
    Persistence.Free;
    DeleteFile(FileName);
  end;
end;

procedure TAIProcessingBatchTests.CommentsDefaultDecisionMergesCurrentAndAI;
var
  OriginalData: TAIProcessingBatch;
  Batch: TAIProcessingBatch;
  FlowResult: TAIFlowResult;
  Patch: TPatchFile;
  AppliedCount: Integer;
begin
  OriginalData := TAIProcessingBatch.Create;
  Batch := TAIProcessingBatch.Create;
  FlowResult := TAIFlowResult.Create;
  try
    OriginalData.Add('40,1,1', 'source', 'destination',
      'pairs old', 'current comments', 1);
    Batch.Add('40,1,1', 'source', 'destination',
      'pairs old', 'current comments', 1);

    FlowResult.SetAcceptedComments('AI comments');
    Batch.ApplyAcceptedResult(0, FlowResult);
    Batch.AcceptVerseProposal(OriginalData, 0);

    AssertEquals(Ord(acdMerge), Ord(Batch.CommentsDecision[0]));
    AssertEquals('current comments<br/><br/>AI comments',
      Batch.EffectiveComments(OriginalData, 0));

    Patch := Batch.CreatePatch(OriginalData, nil, AppliedCount);
    try
      AssertEquals(1, AppliedCount);
      AssertEquals('current comments<br/><br/>AI comments', Patch.Comments[0]);
    finally
      Patch.Free;
    end;
  finally
    FlowResult.Free;
    Batch.Free;
    OriginalData.Free;
  end;
end;

procedure TAIProcessingBatchTests.KeepCurrentCommentsStillAppliesOtherChanges;
var
  OriginalData: TAIProcessingBatch;
  Batch: TAIProcessingBatch;
  FlowResult: TAIFlowResult;
  Patch: TPatchFile;
  AppliedCount: Integer;
begin
  OriginalData := TAIProcessingBatch.Create;
  Batch := TAIProcessingBatch.Create;
  FlowResult := TAIFlowResult.Create;
  try
    OriginalData.Add('40,1,1', 'source', 'destination',
      'pairs old', 'current comments', 1);
    Batch.Add('40,1,1', 'source', 'destination',
      'pairs old', 'current comments', 1);

    FlowResult.SetAcceptedPairs('pairs new');
    FlowResult.SetAcceptedComments('AI comments');
    Batch.ApplyAcceptedResult(0, FlowResult);
    Batch.SetCommentsDecision(0, acdKeepCurrent);
    Batch.AcceptVerseProposal(OriginalData, 0);

    Patch := Batch.CreatePatch(OriginalData, nil, AppliedCount);
    try
      AssertEquals(1, AppliedCount);
      AssertEquals('pairs new', Patch.Pairs[0]);
      AssertEquals('current comments', Patch.Comments[0]);
      AssertFalse(Batch.IsFieldAccepted(0, arfComments));
    finally
      Patch.Free;
    end;
  finally
    FlowResult.Free;
    Batch.Free;
    OriginalData.Free;
  end;
end;

procedure TAIProcessingBatchTests.UseAICommentsReplacesCurrentComments;
var
  OriginalData: TAIProcessingBatch;
  Batch: TAIProcessingBatch;
  FlowResult: TAIFlowResult;
  Patch: TPatchFile;
  AppliedCount: Integer;
begin
  OriginalData := TAIProcessingBatch.Create;
  Batch := TAIProcessingBatch.Create;
  FlowResult := TAIFlowResult.Create;
  try
    OriginalData.Add('40,1,1', 'source', 'destination',
      'pairs old', 'current comments', 1);
    Batch.Add('40,1,1', 'source', 'destination',
      'pairs old', 'current comments', 1);

    FlowResult.SetAcceptedComments('AI comments');
    Batch.ApplyAcceptedResult(0, FlowResult);
    Batch.SetCommentsDecision(0, acdUseAI);
    Batch.AcceptVerseProposal(OriginalData, 0);

    Patch := Batch.CreatePatch(OriginalData, nil, AppliedCount);
    try
      AssertEquals(1, AppliedCount);
      AssertEquals('AI comments', Patch.Comments[0]);
      AssertTrue(Batch.IsFieldAccepted(0, arfComments));
    finally
      Patch.Free;
    end;
  finally
    FlowResult.Free;
    Batch.Free;
    OriginalData.Free;
  end;
end;

procedure TAIProcessingBatchTests.EmptyAICommentsDoNotCreateCommentChange;
var
  OriginalData: TAIProcessingBatch;
  Batch: TAIProcessingBatch;
  FlowResult: TAIFlowResult;
  Patch: TPatchFile;
  AppliedCount: Integer;
begin
  OriginalData := TAIProcessingBatch.Create;
  Batch := TAIProcessingBatch.Create;
  FlowResult := TAIFlowResult.Create;
  try
    OriginalData.Add('40,1,1', 'source', 'destination',
      'pairs old', 'current comments', 1);
    Batch.Add('40,1,1', 'source', 'destination',
      'pairs old', 'current comments', 1);

    FlowResult.SetAcceptedComments('');
    Batch.ApplyAcceptedResult(0, FlowResult);
    Batch.AcceptVerseProposal(OriginalData, 0);

    Patch := Batch.CreatePatch(OriginalData, nil, AppliedCount);
    try
      AssertEquals(0, AppliedCount);
      AssertEquals('current comments', Batch.EffectiveComments(OriginalData, 0));
      AssertFalse(Batch.IsFieldAccepted(0, arfComments));
    finally
      Patch.Free;
    end;
  finally
    FlowResult.Free;
    Batch.Free;
    OriginalData.Free;
  end;
end;

procedure TAIProcessingBatchTests.RejectedVerseDoesNotApplyCommentsDecision;
var
  OriginalData: TAIProcessingBatch;
  Batch: TAIProcessingBatch;
  SelectedIndexes: TAIBatchIndexList;
  FlowResult: TAIFlowResult;
  Patch: TPatchFile;
  AppliedCount: Integer;
begin
  OriginalData := TAIProcessingBatch.Create;
  Batch := TAIProcessingBatch.Create;
  SelectedIndexes := TAIBatchIndexList.Create;
  FlowResult := TAIFlowResult.Create;
  try
    OriginalData.Add('40,1,1', 'source', 'destination',
      'pairs old', 'current comments', 1);
    Batch.Add('40,1,1', 'source', 'destination',
      'pairs old', 'current comments', 1);

    FlowResult.SetAcceptedComments('AI comments');
    Batch.ApplyAcceptedResult(0, FlowResult);
    Batch.SetCommentsDecision(0, acdUseAI);
    Batch.AcceptVerseProposal(OriginalData, 0);
    Batch.RejectVerseProposal(0);

    Patch := Batch.CreatePatch(OriginalData, SelectedIndexes, AppliedCount);
    try
      AssertEquals(0, AppliedCount);
      AssertEquals(0, Patch.Reference.Count);
    finally
      Patch.Free;
    end;
  finally
    FlowResult.Free;
    SelectedIndexes.Free;
    Batch.Free;
    OriginalData.Free;
  end;
end;

procedure TAIProcessingBatchTests.ApplyingAcceptedAssociationsCommitsBeforeRefresh;
const
  Reference = '40,1,1';
  AcceptedPairs = '<par a="0" b="0">';
var
  FixtureId: TGUID;
  FileName, FirstDestination, SourceRevision, BuiltRevision: string;
  Conn: TSQLite3Connection;
  Tx: TSQLTransaction;
  Query: TSQLQuery;
  I: Integer;
  Host: TForm;
  SourcePane, DestinationPane: TScrollBox;
  ProjectInstance: TProject;
  OriginalTokenizer: Integer;
  Original, Accepted: TAIProcessingBatch;

  function Destination(Row: Integer): string;
  begin
    Result := StringOfChar('x', 128) + Chr(Ord('a') + Row mod 26) +
      Chr(Ord('a') + (Row div 26) mod 26);
  end;

  function ReadCommittedInfo(const Key: string): string;
  begin
    Query.Close;
    Query.SQL.Text := 'select valor from info where id = :key';
    Query.ParamByName('key').AsString := Key;
    Query.Open;
    Result := Query.Fields[0].AsString;
  end;

begin
  Forms.Application.Initialize;
  CreateGUID(FixtureId);
  FileName := IncludeTrailingPathDelimiter(GetTempDir(False)) +
    'ibiblia-ai-batch-' + GUIDToString(FixtureId) + '.bib';
  FirstDestination := Destination(1);
  OriginalTokenizer := TTokenizerFactory.PreferredVersion;
  Host := nil;
  ProjectInstance := nil;
  Original := nil;
  Accepted := nil;
  Conn := nil;
  try
    TProjectDatabaseBootstrap.CreateProjectDatabaseFixture(FileName, etNT, 500);
    Conn := TSQLite3Connection.Create(nil);
    Tx := TSQLTransaction.Create(Conn);
    Query := TSQLQuery.Create(Conn);
    Conn.DatabaseName := FileName;
    Conn.Transaction := Tx;
    Query.Database := Conn;
    Query.Transaction := Tx;
    // Force a large rebuild to spill dirty pages and hold a writer lock
    // until the outer transaction (not just the savepoint) is committed.
    Conn.ExecuteDirect('pragma default_cache_size=20');
    Query.SQL.Text := 'update pares set pare_texto_origem=''alpha'', ' +
      'pare_texto_destino=:destination, pare_pares=:pairs, pare_situacao=2 ' +
      'where rowid=:row';
    for I := 1 to 500 do
    begin
      Query.ParamByName('destination').AsString := Destination(I);
      if I = 1 then
        Query.ParamByName('pairs').AsString := ''
      else
        Query.ParamByName('pairs').AsString := AcceptedPairs;
      Query.ParamByName('row').AsInteger := I;
      Query.ExecSQL;
    end;
    Tx.Commit;
    Conn.Close;

    Host := TForm.CreateNew(nil);
    ProjectInstance := TProject.Create;
    SourcePane := TScrollBox.Create(Host);
    SourcePane.Parent := Host;
    DestinationPane := TScrollBox.Create(Host);
    DestinationPane.Parent := Host;
    ProjectInstance.Escopo := etNT;
    ProjectInstance.CreateVerseObject(SourcePane, tbOrigem);
    ProjectInstance.CreateVerseObject(DestinationPane, tbDestino);
    ProjectInstance.OpenProject(FileName);
    AssertTrue('initial chapter is visible', Assigned(ProjectInstance.GetChapterSnapshot));
    ProjectInstance.AutoSave := False;

    Original := TAIProcessingBatch.Create;
    Accepted := TAIProcessingBatch.Create;
    Original.Add(Reference, 'alpha', FirstDestination, '', '', 2);
    Accepted.Add(Reference, 'alpha', FirstDestination, AcceptedPairs, '', 2);
    Accepted.SetFieldAccepted(0, arfAssociations, True);

    AssertEquals(1, ProjectInstance.ApplyAcceptedBatch(Accepted, Original));
    AssertEquals(Reference, ProjectInstance.ID);
    AssertFalse('batch must preserve the autosave preference', ProjectInstance.AutoSave);
    AssertEquals(AcceptedPairs, ProjectInstance.VerseObjects[tbOrigem].Pairs);

    // Another connection must see the data and the matching memory revision
    // immediately, without a user save or closing the project.
    Query.SQL.Text := 'select pare_pares from pares where pare_id = :ref';
    Query.ParamByName('ref').AsString := Reference;
    Query.Open;
    AssertEquals(AcceptedPairs, Query.Fields[0].AsString);
    SourceRevision := ReadCommittedInfo(ASSOCIATION_MEMORY_SOURCE_REVISION_KEY);
    BuiltRevision := ReadCommittedInfo(ASSOCIATION_MEMORY_BUILT_REVISION_KEY);
    AssertTrue('source revision was persisted', SourceRevision <> '');
    AssertEquals(SourceRevision, BuiltRevision);
    Query.Close;
    Tx.Rollback;
  finally
    Conn.Free;
    Accepted.Free;
    Original.Free;
    ProjectInstance.Free;
    TTokenizerFactory.PreferredVersion := OriginalTokenizer;
    Host.Free;
    DeleteFile(FileName);
  end;
end;


initialization
  RegisterTest(TAIProcessingBatchTests);
  RegisterTest(TAssociationBatchDialogTests);

end.
