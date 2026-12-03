# Identifying all-rounders in cricket: replication materials

This package contains code, aggregate results and exhibit bodies for the current paper. The five competitions cover 17,507 men's records: Tests (1877-2025), ODIs (1971-2025), T20Is (2005-2025), English county first-class cricket (1946-2025), and the Sheffield Shield (1892-2025).

In Tests, 154 players hold a dual workload. Only 1 of 677 evaluable players exceeds both median specialist floors in raw career means, against 45.6 under stratified re-pairing. Within the dual role, the comparison is 1 against 5.0. Across four probabilistic models and three resampling schemes, 0-3 qualify at probability cutoff 0.5; probabilistic expected counts range from 2.37 to 4.83. The Test envelope permits 0-5 qualifiers and sums from 1.04 to 8.77; it is not a confidence interval. Limited-overs posterior counts depend on bowling currency: 10 ODI and 22 T20I qualifiers on containment, against 3 and 4 on wickets. Raw Test counts rise from 1 to 6 using batting innings, to 13 using bowling balls, and to 17 using both, against re-pairing means 45.6, 49.8, 49.7 and 53.3.

Early dual-role players later take fewer wickets per match than specialist bowlers, mainly through lower bowling volume in first-class cricket. Labels and shares improve baseline annual forecasts over early playing frequency and output by at most about 2.5 per cent, and not robustly across refits. Among domestic entrants uncapped after two years, the estimated three-year risk of a Test debut is 15.9 per cent (county) and 35.0 per cent (Shield) for dual-role entrants, against 7.0 and 19.8 per cent for batters; the differences are imprecisely estimated. The role cannot be separated from the bowling record that defines it. Volume-only transition intervals include zero for both comparators in both domestic competitions. Output-stratified Shield intervals condition on resamples with support (91.4 per cent against batters and 98.6 per cent against bowlers). The pooled late-to-early hazard-ratio estimate is 0.565 (95 per cent interval 0.211-1.514), which does not establish attenuation.

## Citation

Fourie, J. (2026). Identifying all-rounders in cricket. Manuscript, Journal of Sports Analytics.

## Repository layout

- `revision/scripts/`: analytical modules, shared estimators, table and figure renderers, and the replication driver.
- `revision/results/`: baseline aggregate results; `revision/results/extended/`: calibration, marginal sensitivity, rarity, prospective inference and promotion aggregates.
- `revision/paper/tables/`: supplied LaTeX exhibit bodies. `revision/paper/figures/` is created when figures are regenerated.
- `revision/paper/macros_classification.tex` and `revision/paper/macros_prospective.tex`: formatted numerical commands.
- `revision/config/` and `revision/audit/`: execution order, input-field definitions, admissibility settings and selected source manifests.
- `revision/supplement/`: synthetic checks, evidence scope and the independent-source notice.
- Root documentation: `EXHIBIT_MAP.csv`, `FILE_CATALOG.csv`, `MANIFEST.csv`, `PRIVATE_INPUTS.md`, `VERIFICATION.md`, `SESSION_INFO.txt`, `PACKAGE_VERSIONS.csv` and `LICENSE.txt`.

## Run from this directory

Use R 4.5.2 or a compatible version. The public aggregate route uses data.table, ggplot2, patchwork, jsonlite and survival. Licensed stages additionally use digest, xml2, clubSandwich, mvtnorm, lme4, nlme, glmmTMB and ggrepel. See SESSION_INFO.txt for the verification environment. No installation is performed.

```text
Rscript revision/scripts/run_replication.R aggregate
```

This parses every released R file, checks the exhibit map, regenerates aggregate tables and eight aggregate figures, audits headline numbers, and runs synthetic mathematical and numerical checks. It preserves Appendix Tables A5, A8 and A26, whose underlying records are private, and the two conceptual tables. Figure files are generated under `revision/paper/figures/`.

```text
Rscript revision/scripts/run_replication.R source
Rscript revision/scripts/run_replication.R licensed
```

These commands need the separately licensed inputs in PRIVATE_INPUTS.md. The source stage prepares the scorecards; the licensed stage runs classification, calibration, marginal sensitivity, prospective comparisons and promotion descriptions. The executable order is explicit in `revision/config/run_order.csv`; script numbers identify analytical modules and the driver resolves their dependencies. Long simulations can take hours.

## Scope and provenance

EXHIBIT_MAP.csv maps all 74 main-text and appendix tables and figures using their compiled labels and numbers. FILE_CATALOG.csv records the purpose of every released script and result, including supporting diagnostics. Named display tables contain career aggregates only. Provider keys, underlying player records, prediction rows, weights, checkpoints, logs and manuscripts are excluded. Tables 9 and A55 are conceptual definitions rather than estimated outputs.

The copied macro files are `revision/paper/macros_classification.tex` and `macros_prospective.tex`. Their LaTeX macro command names are fixed interfaces used by the manuscript source. The package does not compile manuscript documents.

MANIFEST.csv records paths, byte lengths and SHA-256 hashes of all other package files. Hashes refer to the supplied package, before regeneration. VERIFICATION.md records which commands were actually run and what was compared. CC BY 4.0 applies to the released material; it does not grant rights to the separately licensed provider inputs.

The classification and transition checks use `revision/results/checks/`. The current scalar interfaces also include `revision/paper/macros_classification_checks.tex` and `revision/paper/macros_transition_checks.tex`.

The licensed sequence runs classification checks, transition checks and their figures after the existing aggregate figures. The final figure module replaces the rarity plot and adds the transition plot.

## Exhibit map

| Exhibit | Analysis | Renderer | Results / private-input requirement |
|---|---|---|---|
| Main Table 1 | scripts/22_construct_analysis.R | scripts/31_make_exhibits.R | results/sample.csv |
| Main Figure 1 | scripts/22_construct_analysis.R | scripts/50_aggregate_figures.R | results/reference_prices.csv |
| Main Table 2 | scripts/23_dual_output.R;revision/scripts/30_whiteball_reference_checks.R | scripts/31_make_exhibits.R | results/dual_counts.csv;results/native_wicket_sensitivity.csv;results/extended/table2_exhibit_data.csv |
| Main Figure 2 | scripts/23_dual_output.R | scripts/36_test_output_map.R | PRIVATE:data/analysis/dual_tests.rds |
| Main Figure 3 | scripts/23_dual_output.R | scripts/40_share_by_role.R | PRIVATE:data/analysis/dual_{competition}.rds |
| Main Table 3 | scripts/44_rarity_reference.R | scripts/51_aggregate_tables.R | results/extended/rarity_reference.csv |
| Main Figure 4 | scripts/44_rarity_reference.R;revision/scripts/55_classification_checks.R | scripts/57_classification_transition_figures.R | results/extended/fig_floor_quantile.csv;results/checks/fig_rarity_populations.csv |
| Main Table 4 | scripts/43_marginal_model_sensitivity.R;revision/scripts/49_marginal_model_validation.R | scripts/51_aggregate_tables.R | results/extended/marginal_envelope.csv |
| Main Figure 5 | scripts/23_dual_output.R | scripts/50_aggregate_figures.R | results/extended/fig_threshold_grid.csv |
| Main Table 5 | scripts/45_prospective_inference.R | scripts/51_aggregate_tables.R | results/extended/forecast_inference.csv |
| Main Table 6 | scripts/45_prospective_inference.R | scripts/51_aggregate_tables.R | results/extended/role_contrasts.csv |
| Main Figure 6 | scripts/45_prospective_inference.R | scripts/50_aggregate_figures.R | results/extended/role_contrasts.csv |
| Main Figure 7 | scripts/45_prospective_inference.R | scripts/50_aggregate_figures.R | results/extended/fig_wicket_decomposition.csv |
| Main Table 7 | scripts/48_promotion_descriptions.R | scripts/51_aggregate_tables.R | results/extended/promotion_landmark_risks.csv;results/extended/promotion_landmark_differences.csv |
| Main Table 8 | scripts/48_promotion_descriptions.R | scripts/51_aggregate_tables.R | results/extended/promotion_period_hazards.csv |
| Main Table 9 | Conceptual synthesis | scripts/52_conceptual_tables.R | results/extended/rarity_reference.csv;results/extended/marginal_envelope.csv;results/sample.csv;results/share_algebra.csv |
| Appendix Table A1 | scripts/55_classification_checks.R | scripts/58_checks_tables.R | results/checks/validation_coverage.csv;results/checks/validation_discrepancies.csv;results/checks/validation_fields.csv |
| Appendix Table A2 | scripts/55_classification_checks.R | scripts/58_checks_tables.R | results/checks/identity_exclusions.csv |
| Appendix Table A3 | scripts/39_exposure_and_threshold_checks.R | scripts/51_aggregate_tables.R | results/sensitivity_extras_convention.csv;results/sensitivity_odi_extras_harmonised.csv |
| Appendix Table A4 | scripts/28_additional_checks.R | scripts/51_aggregate_tables.R | results/output_distributions.csv |
| Appendix Table A5 | scripts/22_construct_analysis.R | scripts/54_private_tables.R | PRIVATE:data/analysis/analysis_{competition}.rds |
| Appendix Table A6 | scripts/55_classification_checks.R | scripts/58_checks_tables.R | results/checks/share_scale.csv |
| Appendix Table A7 | scripts/23_dual_output.R | scripts/51_aggregate_tables.R | results/dual_bootstrap.csv;results/bootstrap_summary.csv |
| Appendix Table A8 | scripts/42_calibration.R | scripts/54_private_tables.R | PRIVATE:results/extended/candidate_decomposition.csv |
| Appendix Table A9 | scripts/42_calibration.R | scripts/51_aggregate_tables.R | results/extended/split_calibration_summary.csv |
| Appendix Figure A1 | scripts/42_calibration.R | scripts/50_aggregate_figures.R | results/extended/fig_reliability.csv |
| Appendix Table A10 | scripts/43_marginal_model_sensitivity.R;revision/scripts/49_marginal_model_validation.R | scripts/51_aggregate_tables.R | results/extended/marginal_counts.csv |
| Appendix Table A11 | scripts/43_marginal_model_sensitivity.R | scripts/51_aggregate_tables.R | results/extended/autocorrelation_summary.csv |
| Appendix Table A12 | scripts/49_marginal_model_validation.R | scripts/51_aggregate_tables.R | results/extended/npmle_stability.csv;results/extended/npmle_selected.csv |
| Appendix Table A13 | scripts/49_marginal_model_validation.R | scripts/51_aggregate_tables.R | results/extended/hurdle_observed_comparison.csv |
| Appendix Table A14 | scripts/49_marginal_model_validation.R | scripts/51_aggregate_tables.R | results/extended/simulation_balanced_summary.csv |
| Appendix Table A15 | scripts/49_marginal_model_validation.R | scripts/51_aggregate_tables.R | results/extended/simulation_balanced_summary.csv |
| Appendix Table A16 | scripts/49_marginal_model_validation.R | scripts/51_aggregate_tables.R | results/extended/simulation_balanced_summary.csv |
| Appendix Table A17 | scripts/49_marginal_model_validation.R | scripts/51_aggregate_tables.R | results/extended/simulation_balanced_summary.csv |
| Appendix Table A18 | scripts/49_marginal_model_validation.R | scripts/51_aggregate_tables.R | results/extended/simulation_balanced_summary.csv |
| Appendix Table A19 | scripts/49_marginal_model_validation.R | scripts/51_aggregate_tables.R | results/extended/simulation_balanced_summary.csv |
| Appendix Table A20 | scripts/49_marginal_model_validation.R | scripts/51_aggregate_tables.R | results/extended/simulation_balanced_summary.csv |
| Appendix Table A21 | scripts/49_marginal_model_validation.R | scripts/51_aggregate_tables.R | results/extended/simulation_balanced_summary.csv |
| Appendix Table A22 | scripts/23_dual_output.R | scripts/51_aggregate_tables.R | results/threshold_grid.csv;results/extended/threshold_grid_summary.csv |
| Appendix Table A23 | scripts/30_whiteball_reference_checks.R | scripts/51_aggregate_tables.R | results/whiteball_reference_sensitivity.csv |
| Appendix Table A24 | scripts/28_additional_checks.R | scripts/51_aggregate_tables.R | results/role_prior_sensitivity.csv;results/native_wicket_sensitivity.csv;results/dual_counts.csv |
| Appendix Table A25 | scripts/39_exposure_and_threshold_checks.R | scripts/51_aggregate_tables.R | results/sensitivity_classification_sensitivity.csv |
| Appendix Table A26 | scripts/39_exposure_and_threshold_checks.R | scripts/54_private_tables.R | PRIVATE:results/sensitivity_probability_examples.csv |
| Appendix Table A27 | scripts/55_classification_checks.R | scripts/58_checks_tables.R | results/checks/workload_benchmark.csv |
| Appendix Table A28 | scripts/55_classification_checks.R | scripts/58_checks_tables.R | results/checks/rarity_references.csv |
| Appendix Table A29 | scripts/55_classification_checks.R | scripts/58_checks_tables.R | results/checks/rate_floors.csv |
| Appendix Table A30 | scripts/55_classification_checks.R | scripts/58_checks_tables.R | results/checks/eligibility_gates.csv |
| Appendix Table A31 | scripts/47_whiteball_currency.R | scripts/51_aggregate_tables.R | results/extended/whiteball_category_counts.csv;results/extended/whiteball_currency_reference.csv |
| Appendix Table A32 | scripts/33_transition_linkage_checks.R | scripts/51_aggregate_tables.R | results/alternative_definition_outputs.csv |
| Appendix Table A33 | scripts/55_classification_checks.R | scripts/58_checks_tables.R | results/checks/forecast_entry_teams.csv |
| Appendix Table A34 | scripts/39_exposure_and_threshold_checks.R | scripts/51_aggregate_tables.R | results/sensitivity_forecast_exposure.csv |
| Appendix Table A35 | scripts/45_prospective_inference.R | scripts/51_aggregate_tables.R | results/extended/forecast_inference.csv |
| Appendix Table A36 | scripts/45_prospective_inference.R | scripts/51_aggregate_tables.R | results/extended/forecast_inference.csv |
| Appendix Table A37 | scripts/45_prospective_inference.R | scripts/51_aggregate_tables.R | results/extended/forecast_inference.csv |
| Appendix Figure A2 | scripts/45_prospective_inference.R | scripts/50_aggregate_figures.R | results/extended/fig_forecast_differences.csv |
| Appendix Table A38 | scripts/45_prospective_inference.R | scripts/51_aggregate_tables.R | results/extended/appearance_margins.csv |
| Appendix Table A39 | scripts/45_prospective_inference.R | scripts/51_aggregate_tables.R | results/extended/matched_decomposition.csv |
| Appendix Table A40 | scripts/45_prospective_inference.R | scripts/51_aggregate_tables.R | results/extended/matched_decomposition.csv |
| Appendix Table A41 | scripts/28_additional_checks.R;revision/scripts/39_exposure_and_threshold_checks.R | scripts/51_aggregate_tables.R | results/additive_output_index.csv;results/sensitivity_additive_index_weighting.csv |
| Appendix Table A42 | scripts/28_additional_checks.R | scripts/51_aggregate_tables.R | results/eb_future_calibration.csv |
| Appendix Table A43 | scripts/45_prospective_inference.R | scripts/51_aggregate_tables.R | results/extended/matched_decomposition.csv |
| Appendix Table A44 | scripts/45_prospective_inference.R | scripts/51_aggregate_tables.R | results/extended/matched_decomposition.csv |
| Appendix Table A45 | scripts/48_promotion_descriptions.R | scripts/51_aggregate_tables.R | results/extended/promotion_cox_diagnostic.csv |
| Appendix Table A46 | scripts/48_promotion_descriptions.R | scripts/51_aggregate_tables.R | results/extended/promotion_adjustment_diagnostic.csv |
| Appendix Table A47 | scripts/48_promotion_descriptions.R | scripts/51_aggregate_tables.R | results/extended/promotion_overlap.csv |
| Appendix Table A48 | scripts/48_promotion_descriptions.R | scripts/51_aggregate_tables.R | results/extended/promotion_overlap_limits.csv |
| Appendix Table A49 | scripts/48_promotion_descriptions.R | scripts/51_aggregate_tables.R | results/extended/promotion_support_diagnostic.csv |
| Appendix Table A50 | scripts/48_promotion_descriptions.R | scripts/51_aggregate_tables.R | results/extended/promotion_ph_diagnostic.csv |
| Appendix Table A51 | scripts/56_transition_checks.R | scripts/58_checks_tables.R | results/checks/fig_transition_comparisons.csv |
| Appendix Table A52 | scripts/56_transition_checks.R | scripts/58_checks_tables.R | results/checks/fig_transition_comparisons.csv |
| Appendix Table A53 | scripts/56_transition_checks.R | scripts/58_checks_tables.R | results/checks/transition_period_ratio.csv |
| Appendix Figure A3 | scripts/56_transition_checks.R | scripts/57_classification_transition_figures.R | results/checks/fig_transition_comparisons.csv |
| Appendix Table A54 | scripts/27_promotion_analysis.R | scripts/51_aggregate_tables.R | results/promotion_era_risks.csv |
| Appendix Table A55 | Protocol definitions | scripts/52_conceptual_tables.R | supplement/analysis_scope.csv |
