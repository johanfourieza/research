# Display how observed candidate means, sampling error and shrinkage produce the reported
# posterior estimates. Summarise within-career serial correlation separately as a diagnostic of
# the independence assumption.
# Paper exhibits: Licensed candidate display (Appendix Table A5) and serial diagnostics (Appendix Table A8).
# Paths below are relative to revision/; ../ is the package root.
# Inputs (including sourced code; optional/resume inputs are marked):
#   - results/extended/autocorrelation_summary.csv
#   - results/extended/candidate_decomposition.csv
#   - In memory: dd and ac supplied by 54_private_tables.R or 51_aggregate_tables.R from the CSVs above.
# Outputs (private intermediate records are produced only in licensed execution):
#   - paper/tables/candidate_decomposition.tex
#   - paper/tables/serial_diagnostics.tex
# Run order: Sourced by the analytical or rendering module named in the code; no independent estimation stage.
# Run time: Under a minute from prepared inputs.
# Timing machine: Windows x86-64, Intel Core i9-10900X at 3.70 GHz, R 4.5.2.
# Licence: CC BY 4.0 code; separately licensed DAFT records are not distributed.

tex_table(dd[, .(Player = sub(" \\{.*", "", player), Discipline = discipline, Mean = classification_fmt(observed_mean, 3), SE = classification_fmt(model_SE, 
    3), Weight = classification_fmt(shrinkage_weight, 3), Posterior = classification_fmt(posterior_mean, 3), SD = classification_fmt(posterior_SD, 3), Floor = classification_fmt(floor, 
    3))], "candidate_decomposition", "Test candidates: observed and posterior output", "tab:extendedcandidates", "Top eight eligible Test players by baseline joint probability. All outputs are era-standardised per appearance. The weight is the coefficient on the observed career mean, not the prior weight. Both model-based and empirical standard errors are supplied in the CSV.")
tex_table(ac[, .(Competition = unname(comp_labels[comp]), Discipline = discipline, Players = players, `Median lag one` = classification_fmt(median_rho, 
    3), `Mean lag one` = classification_fmt(mean_rho, 3), `Median VIF` = classification_fmt(median_vif, 3))], "serial_diagnostics", "Within-player serial association", 
    "tab:extendedserial", "Lag-one correlations require at least five appearances and nonzero variance in both lagged series. The finite-career AR(1) variance-inflation diagnostic truncates correlations to [-0.95,0.95]. It is not a fitted covariance correction.")
