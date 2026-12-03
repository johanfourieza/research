# Parse every R file and check every exhibit and execution-stage reference. Fail before
# regeneration if a script, public result or required table is missing from the package.
# Paper exhibits: Shared analytical or rendering support; see EXHIBIT_MAP.csv.
# Paths below are relative to revision/; ../ is the package root.
# Inputs (including sourced code; optional/resume inputs are marked):
#   - ../EXHIBIT_MAP.csv
#   - config/run_order.csv
#   - scripts/03_stage_and_audit.R
#   - scripts/05_cricsheet_pilot.R
#   - scripts/06_county_register.R
#   - scripts/08_make_pilot_crosswalk.R
#   - scripts/09_apply_verified_corrections.R
#   - scripts/10_rebuild_components.R
#   - scripts/11_registry_identity_audit.R
#   - scripts/12_implementation_pilots.R
#   - scripts/13_source_adjudication_diagnostics.R
#   - scripts/14_field_dictionary.R
#   - scripts/15_pilot_adjudications.R
#   - scripts/16_identity_timing_queries.R
#   - scripts/20_resolve_identities.R
#   - scripts/21_open_scoped_gate.R
#   - scripts/22_construct_analysis.R
#   - scripts/23_dual_output.R
#   - scripts/24_promotion_audit.R
#   - scripts/25_prospective_comparisons.R
#   - scripts/26_mortality_overlay.R
#   - scripts/27_promotion_analysis.R
#   - scripts/28_additional_checks.R
#   - scripts/30_whiteball_reference_checks.R
#   - scripts/31_make_exhibits.R
#   - scripts/33_transition_linkage_checks.R
#   - scripts/35_supplement_exhibits.R
#   - scripts/36_test_output_map.R
#   - scripts/38_prior_and_transition_checks.R
#   - scripts/39_exposure_and_threshold_checks.R
#   - scripts/40_share_by_role.R
#   - scripts/41_sensitivity_exhibits.R
#   - scripts/42_calibration.R
#   - scripts/43_marginal_model_sensitivity.R
#   - scripts/44_rarity_reference.R
#   - scripts/45_prospective_inference.R
#   - scripts/46_number_audit.R
#   - scripts/47_whiteball_currency.R
#   - scripts/48_promotion_descriptions.R
#   - scripts/49_marginal_model_validation.R
#   - scripts/50_aggregate_figures.R
#   - scripts/51_aggregate_tables.R
#   - scripts/52_conceptual_tables.R
#   - scripts/53_release_checks.R
#   - scripts/54_private_tables.R
#   - scripts/analysis_common.R
#   - scripts/baseline_tables.R
#   - scripts/classification_helpers.R
#   - scripts/classification_tables.R
#   - scripts/marginal_summaries.R
#   - scripts/marginal_tables.R
#   - scripts/numerical_checks.R
#   - scripts/promotion_helpers.R
#   - scripts/revision_common.R
#   - scripts/run_replication.R
#   - scripts/simulation_tables.R
#   - scripts/table_style.R
#   - results/sample.csv
#   - results/reference_prices.csv
#   - results/dual_counts.csv
#   - results/native_wicket_sensitivity.csv
#   - results/extended/table2_exhibit_data.csv
#   - results/extended/rarity_reference.csv
#   - results/extended/fig_floor_quantile.csv
#   - results/extended/marginal_envelope.csv
#   - results/extended/fig_threshold_grid.csv
#   - results/extended/forecast_inference.csv
#   - results/extended/role_contrasts.csv
#   - results/extended/fig_wicket_decomposition.csv
#   - results/extended/promotion_landmark_risks.csv
#   - results/extended/promotion_landmark_differences.csv
#   - results/extended/promotion_period_hazards.csv
#   - results/share_algebra.csv
#   - results/sensitivity_extras_convention.csv
#   - results/sensitivity_odi_extras_harmonised.csv
#   - results/output_distributions.csv
#   - results/dual_bootstrap.csv
#   - results/bootstrap_summary.csv
#   - results/extended/split_calibration_summary.csv
#   - results/extended/marginal_counts.csv
#   - results/extended/autocorrelation_summary.csv
#   - results/extended/npmle_stability.csv
#   - results/extended/npmle_selected.csv
#   - results/extended/hurdle_observed_comparison.csv
#   - results/extended/simulation_balanced_summary.csv
#   - results/threshold_grid.csv
#   - results/extended/threshold_grid_summary.csv
#   - results/whiteball_reference_sensitivity.csv
#   - results/role_prior_sensitivity.csv
#   - results/sensitivity_classification_sensitivity.csv
#   - results/extended/rarity_rate_floors.csv
#   - results/extended/whiteball_category_counts.csv
#   - results/extended/whiteball_currency_reference.csv
#   - results/alternative_definition_outputs.csv
#   - results/sensitivity_forecast_exposure.csv
#   - results/extended/appearance_margins.csv
#   - results/extended/matched_decomposition.csv
#   - results/additive_output_index.csv
#   - results/sensitivity_additive_index_weighting.csv
#   - results/eb_future_calibration.csv
#   - results/extended/promotion_cox_diagnostic.csv
#   - results/extended/promotion_adjustment_diagnostic.csv
#   - results/extended/promotion_overlap.csv
#   - results/extended/promotion_overlap_limits.csv
#   - results/extended/promotion_support_diagnostic.csv
#   - results/extended/promotion_ph_diagnostic.csv
#   - results/promotion_era_risks.csv
#   - supplement/analysis_scope.csv
#   - results/extended/fig_reliability.csv
#   - results/extended/fig_forecast_differences.csv
# Outputs (private intermediate records are produced only in licensed execution):
#   - Console assertions only; no files are written.
# Run order: run_replication.R aggregate; position and arguments are fixed in config/run_order.csv.
# Run time: Under a minute from prepared inputs.
# Timing machine: Windows x86-64, Intel Core i9-10900X at 3.70 GHz, R 4.5.2.
# Licence: CC BY 4.0 code; separately licensed DAFT records are not distributed.

args <- commandArgs(FALSE)
revision_dir <- dirname(dirname(normalizePath(sub('^--file=', '', args[grepl('^--file=', args)]))))
suppressPackageStartupMessages(library(data.table))
release_dir <- dirname(revision_dir)
map <- fread(file.path(release_dir,'EXHIBIT_MAP.csv'));stopifnot(nrow(map)==74L,!anyDuplicated(map$label))
scripts <- list.files(file.path(revision_dir,'scripts'),pattern='[.]R$',full.names=TRUE)
# Parse every analytical module before using any outputs, catching broken syntax without
# executing licensed analyses.
for(p in scripts)invisible(parse(p))
steps <- fread(file.path(revision_dir,'config/run_order.csv'));stopifnot(all(file.exists(file.path(revision_dir,steps$script))))
for(p in scripts) {
 text <- paste(readLines(p,warn=FALSE),collapse='\n')
 paths <- regmatches(text,gregexpr('[A-Za-z0-9_]+[.]R',text))[[1]]
 paths <- setdiff(unique(paths),c('R.R'))
 for(s in paths)if(!file.exists(file.path(revision_dir,'scripts',s))&&!file.exists(file.path(revision_dir,'supplement',s)))stop('Missing script reference: ',s,' in ',basename(p))
}
inputs <- unique(unlist(strsplit(map$result_files,';',fixed=TRUE)))
inputs <- inputs[!startsWith(inputs,'PRIVATE:')]
stopifnot(all(file.exists(file.path(release_dir,inputs))))
cat(length(scripts),'R scripts parse; driver and exhibit dependencies exist.\n')
