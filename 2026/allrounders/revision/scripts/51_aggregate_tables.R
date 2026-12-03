# Regenerate the numerical table bodies from public aggregate summaries. Reuse the analytical
# scripts' rendering expressions without executing their private-data estimation blocks,
# preserving the paper's formatting and display precision.
# Paper exhibits: Main Table 3; Main Table 4; Main Table 5; Main Table 6; Main Table 7; Main Table 8; Appendix Table A3; Appendix Table A4; Appendix Table A7; Appendix Table A9; Appendix Table A10; Appendix Table A11; Appendix Table A12; Appendix Table A13; Appendix Table A14; Appendix Table A15; Appendix Table A16; Appendix Table A17; Appendix Table A18; Appendix Table A19; Appendix Table A20; Appendix Table A21; Appendix Table A22; Appendix Table A23; Appendix Table A24; Appendix Table A25; Appendix Table A31; Appendix Table A32; Appendix Table A34; Appendix Table A35; Appendix Table A36; Appendix Table A37; Appendix Table A38; Appendix Table A39; Appendix Table A40; Appendix Table A41; Appendix Table A42; Appendix Table A43; Appendix Table A44; Appendix Table A45; Appendix Table A46; Appendix Table A47; Appendix Table A48; Appendix Table A49; Appendix Table A50; Appendix Table A54
# Paths below are relative to revision/; ../ is the package root.
# Inputs (including sourced code; optional/resume inputs are marked):
#   - config/data_gate.json
#   - results/additive_output_index.csv
#   - results/alternative_definition_outputs.csv
#   - results/bootstrap_summary.csv
#   - results/dual_bootstrap.csv
#   - results/dual_counts.csv
#   - results/eb_future_calibration.csv
#   - results/extended/appearance_margins.csv
#   - results/extended/autocorrelation_summary.csv
#   - results/extended/forecast_inference.csv
#   - results/extended/hurdle_observed_comparison.csv
#   - results/extended/marginal_counts.csv
#   - results/extended/marginal_envelope.csv
#   - results/extended/matched_decomposition.csv
#   - results/extended/npmle_selected.csv
#   - results/extended/npmle_stability.csv
#   - results/extended/promotion_adjustment_diagnostic.csv
#   - results/extended/promotion_cox_diagnostic.csv
#   - results/extended/promotion_landmark_differences.csv
#   - results/extended/promotion_landmark_risks.csv
#   - results/extended/promotion_overlap.csv
#   - results/extended/promotion_overlap_limits.csv
#   - results/extended/promotion_period_hazards.csv
#   - results/extended/promotion_ph_diagnostic.csv
#   - results/extended/promotion_support_diagnostic.csv
#   - results/extended/rarity_rate_floors.csv
#   - results/extended/rarity_reference.csv
#   - results/extended/role_contrasts.csv
#   - results/extended/simulation_balanced_summary.csv
#   - results/extended/split_calibration_summary.csv
#   - results/extended/threshold_grid_summary.csv
#   - results/extended/whiteball_category_counts.csv
#   - results/extended/whiteball_currency_reference.csv
#   - results/native_wicket_sensitivity.csv
#   - results/output_distributions.csv
#   - results/promotion_era_risks.csv
#   - results/role_prior_sensitivity.csv
#   - results/sensitivity_additive_index_weighting.csv
#   - results/sensitivity_classification_sensitivity.csv
#   - results/sensitivity_extras_convention.csv
#   - results/sensitivity_forecast_exposure.csv
#   - results/sensitivity_odi_extras_harmonised.csv
#   - results/threshold_grid.csv
#   - results/whiteball_reference_sensitivity.csv
#   - scripts/42_calibration.R
#   - scripts/44_rarity_reference.R
#   - scripts/45_prospective_inference.R
#   - scripts/47_whiteball_currency.R
#   - scripts/48_promotion_descriptions.R
#   - scripts/baseline_tables.R
#   - scripts/classification_helpers.R
#   - scripts/classification_tables.R
#   - scripts/marginal_tables.R
#   - scripts/simulation_tables.R
#   - results/extended/table2_exhibit_data.csv
#   - results/sample.csv
#   - In memory: counts, env and stability supplied by 51_aggregate_tables.R from the CSVs above.
#   - In memory: paired supplied by 51_aggregate_tables.R from the CSV above.
# Outputs (private intermediate records are produced only in licensed execution):
#   - paper/tables/alternative_definitions.tex
#   - paper/tables/appearance_margins.tex
#   - paper/tables/bootstrap.tex
#   - paper/tables/calibration.tex
#   - paper/tables/classification_sensitivity.tex
#   - paper/tables/decomposition.tex
#   - paper/tables/decomposition_all.tex
#   - paper/tables/entry_era.tex
#   - paper/tables/extras.tex
#   - paper/tables/forecast_alternative.tex
#   - paper/tables/forecast_baseline.tex
#   - paper/tables/forecast_exposure.tex
#   - paper/tables/forecast_inference.tex
#   - paper/tables/grid.tex
#   - paper/tables/hurdle_diagnosis.tex
#   - paper/tables/index.tex
#   - paper/tables/marginal_envelope.tex
#   - paper/tables/marginal_models.tex
#   - paper/tables/matched_wicket_ratios.tex
#   - paper/tables/matched_wicket_ratios_all.tex
#   - paper/tables/material_sensitivity.tex
#   - paper/tables/npmle_resolution.tex
#   - paper/tables/predictive_brier.tex
#   - paper/tables/promotion_adjustment.tex
#   - paper/tables/promotion_cox_diagnostic.tex
#   - paper/tables/promotion_descriptive.tex
#   - paper/tables/promotion_overlap.tex
#   - paper/tables/promotion_overlap_limits.tex
#   - paper/tables/promotion_periods.tex
#   - paper/tables/promotion_ph.tex
#   - paper/tables/promotion_support.tex
#   - paper/tables/rarity.tex
#   - paper/tables/rate_floors.tex
#   - paper/tables/role_contrasts.tex
#   - paper/tables/serial_diagnostics.tex
#   - paper/tables/signed_distribution.tex
#   - paper/tables/simulation.tex
#   - paper/tables/simulation_county.tex
#   - paper/tables/simulation_expected_bias.tex
#   - paper/tables/simulation_false_count.tex
#   - paper/tables/simulation_missed_count.tex
#   - paper/tables/simulation_odis.tex
#   - paper/tables/simulation_sheffield.tex
#   - paper/tables/simulation_t20is.tex
#   - paper/tables/split_calibration.tex
#   - paper/tables/whiteball.tex
#   - paper/tables/whiteball_currency.tex
#   - paper/tables/dual.tex
#   - paper/tables/sample.tex
#   - paper/tables/simulation_other_competitions.tex
#   - paper/tables/simulation_tests.tex
# Run order: run_replication.R aggregate / licensed; position and arguments are fixed in config/run_order.csv.
# Run time: Under a minute from prepared inputs.
# Timing machine: Windows x86-64, Intel Core i9-10900X at 3.70 GHz, R 4.5.2.
# Licence: CC BY 4.0 code; separately licensed DAFT records are not distributed.

source(file.path(dirname(sub('^--file=', '', grep('^--file=', commandArgs(FALSE), value=TRUE)[1])), 'classification_helpers.R'))
# Read the named CSV in results/extended/ and return its table; the name excludes the extension.
read_extended <- function(n)fread(file.path(classification_dir,paste0(n,'.csv')))
# Evaluate the rendering section between unique textual anchors in a supplied script; estimation
# blocks outside it are not run.
section <- function(file,start,end) {
  lines <- readLines(file.path(revision_dir,'scripts',file))
  a <- grep(start,lines);stopifnot(length(a)==1L)
  b <- if(is.null(end))length(lines)+1L else {z <- grep(end,lines);z[z>a][1]};stopifnot(is.finite(b))
  eval(parse(text=lines[a:(b-1L)]),envir=.GlobalEnv)
}
# Find individual calls without evaluating enclosing estimation blocks.
# Find and evaluate only table-writer calls whose literal output names match the requested table
# identifiers.
table_calls <- function(file, ids) {
  # Traverse parsed expressions recursively and evaluate matching table calls without executing
  # their enclosing estimation code.
  walk <- function(e) {
    if(missing(e))return(invisible(NULL))
    if(!is.call(e) && !is.expression(e))return(invisible(NULL))
    if(is.call(e) && identical(e[[1]],as.name('tex_table'))) {
      if(is.character(e[[3]]) && e[[3]] %in% ids)eval(e,envir=.GlobalEnv)
    } else for(child in as.list(e))walk(child)
  }
  walk(parse(file.path(revision_dir,'scripts',file)))
}
# Read calibration aggregates and reuse only their rendering call, so the public route never
# accesses withheld career rows.
summary <- read_extended('split_calibration_summary')
table_calls('42_calibration.R','split_calibration')
ac <- read_extended('autocorrelation_summary')
table_calls('classification_tables.R','serial_diagnostics')
s <- read_extended('rarity_reference');rates <- read_extended('rarity_rate_floors')
section('44_rarity_reference.R',"^tab <- s\\[variant",'^mac <- list')
cross <- read_extended('whiteball_category_counts')
section('47_whiteball_currency.R','^tab <- dcast','^mac <- list')
loss <- read_extended('forecast_inference');gap <- read_extended('role_contrasts')
dc <- read_extended('matched_decomposition');mr <- read_extended('appearance_margins')
dn <- c('gap','participation_contribution','balls_contribution','rate_contribution','workload_share')
section('45_prospective_inference.R','^fmt<-function',NULL)
rr <- read_extended('promotion_landmark_risks');df <- read_extended('promotion_landmark_differences')
periods <- read_extended('promotion_period_hazards');cox <- read_extended('promotion_cox_diagnostic')
adj <- read_extended('promotion_adjustment_diagnostic');ov <- read_extended('promotion_overlap')
bx <- read_extended('promotion_overlap_limits');support <- read_extended('promotion_support_diagnostic')
ph <- read_extended('promotion_ph_diagnostic')
section('48_promotion_descriptions.R','^fmt<-function',NULL)
# Read the retained model summaries for the common count/bounds display without estimating any
# new probabilities.
counts <- read_extended('marginal_counts');env <- read_extended('marginal_envelope');stability <- read_extended('npmle_stability')
source(file.path(revision_dir,'scripts/marginal_tables.R'))
paired <- read_extended('simulation_balanced_summary')

source(file.path(revision_dir,'scripts/simulation_tables.R'))
cat('Aggregate classification, prospective and promotion tables rendered.\n')
source(file.path(revision_dir,'scripts/baseline_tables.R'))
