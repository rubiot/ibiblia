program fpcunitibiblia;

{$mode objfpc}{$H+}

uses
  Interfaces, Forms, GuiTestRunner, ibibliatest, versiculotest,
  syntagmselectiontest, statuscatalogtest, project_setup_validation_test,
  ai_processing_batch_test, ai_flow_config_test, suggestionmanagertest,
  ai_generation_transport_test, ai_model_discovery_test,
  ai_chatgpt_crypto_test, ai_chatgpt_login_test, ai_chatgpt_transport_test,
  ai_chatgpt_vault_test, ai_chatgpt_accounts_test,
  ai_batch_api_test, ai_plan_review_test,
  ai_association_benchmark_test,
  association_benchmark_form_test,
  ai_model_pricing_test,
  ai_model_overrides_test,
  catalog_runner in '../tools/catalog/catalog_runner.pas',
  catalog_runner_test,
  ai_models_dev_test,
  ai_benchmark_qualification_test,
  ai_association_ranking_test,
  ai_association_history_test,
  ai_evaluation_catalog_test, ai_evaluation_summary_test,
  ai_official_catalog_test,
  ai_recommendation_profiles_test, ai_recommendation_sources_test,
  association_recommendations_test,
  association_ranking_test,
  associationmemoryservicetest, concordanceexporttest,
  association_highlight_projection_test, project_persistence_test,
  navigation_history_test, verse_visual_adapter_test, verse_visual_document_test,
  text_direction_test, translation_memory_focus_controller_test,
  translation_memory_preview_test;

{$R *.res}

begin
  Application.Initialize;
  Application.CreateForm(TGuiTestRunner, TestRunner);
  Application.Run;
end.

