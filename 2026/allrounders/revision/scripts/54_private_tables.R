# Render the candidate and zero-mass displays that need separately held career-level inputs.
# Refresh their associated sensitivity displays using the same table functions as the aggregate
# workflow.
# Paper exhibits: Appendix Tables A3, A5 and A23 from licensed inputs; also refreshes the associated aggregate sensitivity tables.
# Paths below are relative to revision/; ../ is the package root.
# Inputs (including sourced code; optional/resume inputs are marked):
#   - config/data_gate.json
#   - results/extended/autocorrelation_summary.csv
#   - results/extended/candidate_decomposition.csv
#   - scripts/35_supplement_exhibits.R
#   - scripts/41_sensitivity_exhibits.R
#   - scripts/classification_helpers.R
#   - scripts/classification_tables.R
#   - In memory: dd and ac supplied by 54_private_tables.R or 51_aggregate_tables.R from the CSVs above.
#   - data/analysis/analysis_county.rds
#   - data/analysis/analysis_odis.rds
#   - data/analysis/analysis_sheffield.rds
#   - data/analysis/analysis_t20is.rds
#   - data/analysis/analysis_tests.rds
#   - results/alternative_definition_outputs.csv
#   - results/output_distributions.csv
#   - scripts/analysis_common.R
#   - results/sensitivity_classification_sensitivity.csv
#   - results/sensitivity_extras_convention.csv
#   - results/sensitivity_forecast_exposure.csv
#   - results/sensitivity_odi_extras_harmonised.csv
#   - results/sensitivity_probability_examples.csv
#   - results/sensitivity_transition_overlap.csv
#   - results/sensitivity_transition_support_refit.csv
#   - results/sensitivity_wicket_ratio_intervals.csv
# Outputs (private intermediate records are produced only in licensed execution):
#   - paper/tables/candidate_decomposition.tex
#   - paper/tables/serial_diagnostics.tex
#   - paper/tables/alternative_definitions.tex
#   - paper/tables/signed_distribution.tex
#   - paper/tables/zero_mass.tex
#   - paper/tables/classification_sensitivity.tex
#   - paper/tables/extras.tex
#   - paper/tables/forecast_exposure.tex
#   - paper/tables/test_candidates.tex
#   - paper/tables/transition_overlap.tex
#   - paper/tables/wicket_ratios.tex
# Run order: run_replication.R licensed; position and arguments are fixed in config/run_order.csv.
# Run time: Under a minute from prepared inputs.
# Timing machine: Windows x86-64, Intel Core i9-10900X at 3.70 GHz, R 4.5.2.
# Licence: CC BY 4.0 code; separately licensed DAFT records are not distributed.

source(file.path(dirname(sub('^--file=', '', grep('^--file=', commandArgs(FALSE), value=TRUE)[1])), 'classification_helpers.R'))
dd <- fread(file.path(classification_dir,'candidate_decomposition.csv'));ac <- fread(file.path(classification_dir,'autocorrelation_summary.csv'))
source(file.path(revision_dir,'scripts/classification_tables.R'))
source(file.path(revision_dir,'scripts/35_supplement_exhibits.R'))
source(file.path(revision_dir,'scripts/41_sensitivity_exhibits.R'))
