# Run the selected sequence of source reconstruction, licensed estimation or public aggregate
# checks. Each subprocess must succeed before the next starts, so a failed prerequisite cannot
# silently leave later displays based on incomplete results.
# Paper exhibits: Shared analytical or rendering support; see EXHIBIT_MAP.csv.
# Paths below are relative to revision/; ../ is the package root.
# Inputs (including sourced code; optional/resume inputs are marked):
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
#   - scripts/36_test_output_map.R
#   - scripts/38_prior_and_transition_checks.R
#   - scripts/39_exposure_and_threshold_checks.R
#   - scripts/40_share_by_role.R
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
#   - scripts/53_release_checks.R
#   - scripts/54_private_tables.R
#   - scripts/numerical_checks.R
#   - scripts/synthetic_checks.R
#   - supplement/synthetic_checks.R
#   - scripts/55_classification_checks.R
#   - scripts/56_transition_checks.R
#   - scripts/57_classification_transition_figures.R
#   - scripts/58_checks_tables.R
# Outputs (private intermediate records are produced only in licensed execution):
#   - No direct file writes; the selected subprocesses write the files listed in their headers.
# Run order: Entry point; choose aggregate, source or licensed. Executes config/run_order.csv in row order.
# Run time: Aggregate route: 13.87 seconds in the recorded package verification. Licensed route: hours, dominated by the matched simulations. Source reconstruction depends on archive size and cached downloads.
# Timing machine: Windows x86-64, Intel Core i9-10900X at 3.70 GHz, R 4.5.2.
# Licence: CC BY 4.0 code; separately licensed DAFT records are not distributed.

args <- commandArgs(FALSE)
revision_dir <- dirname(dirname(normalizePath(sub('^--file=', '', args[grepl('^--file=', args)]))))
suppressPackageStartupMessages(library(data.table))
rscript <- file.path(R.home('bin'),if(.Platform$OS.type=='windows')'Rscript.exe' else 'Rscript')
mode <- commandArgs(TRUE);mode <- if(length(mode))mode[1] else 'aggregate'
steps <- fread(file.path(revision_dir,'config/run_order.csv'))
stopifnot(mode %in% c('aggregate','licensed','source'))
if(mode!='aggregate') {
 ids <- if(mode=='source') c('08','09','15','20','26') else c('36','41')
 lookups <- paste0('config/lookup_',ids,'.rds')
 missing <- lookups[!file.exists(file.path(revision_dir,lookups))]
 if(length(missing))stop('Supply private adjudication or display inputs in PRIVATE_INPUTS.md: ',paste(missing,collapse=', '))
}
if(mode=='licensed') {
 competitions <- c('tests','odis','t20is','county','sheffield')
 required <- c(paste0('data/analysis/analysis_',competitions,'.rds'),paste0('data/analysis/forecast_',competitions,'.rds'),'data/analysis/promotion.rds','data/analysis/player_match_tests.rds',paste0('data/corrected/source_',c('county','sheffield'),'.rds'))
 required <- c(required,'data/analysis/player_match_county.rds','data/analysis/player_match_sheffield.rds','data/corrected/source_odis.rds')
 missing <- required[!file.exists(file.path(revision_dir,required))]
 if(length(missing))stop('Supply separately licensed prepared inputs listed in PRIVATE_INPUTS.md: ',paste(missing,collapse=', '))
}
# Execute the declared dependency order and stop immediately on a nonzero subprocess exit status.
for(i in which(steps$stage==mode)) {
 s <- steps[i];p <- file.path(revision_dir,s$script);stopifnot(file.exists(p))
 cat('Running',s$script,s$arguments,'\n');flush.console()
 status <- system2(rscript,c(shQuote(p),if(nzchar(s$arguments))strsplit(s$arguments,' ',fixed=TRUE)[[1]] else character()),env=if(nzchar(s$environment))s$environment else character())
 if(status!=0)stop('Failed: ',s$script)
}
cat(mode,'execution completed.\n')
