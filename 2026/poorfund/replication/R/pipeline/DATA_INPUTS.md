# Inputs to the historical build

The table lists paths read in the original build environment. Generated intermediates and restricted input files appear together so that readers can trace dependencies. To repeat that build with the authors’ inputs, restore its directory layout under this pipeline directory. Set CHURCH_CREDIT_PROBATE to the processed probate project and CHURCH_CREDIT_PRICES to the Cape price data directory. See the public package README for access arrangements. Use run_all_v3.R from this directory. The public exhibit runner is one directory above.

| path | role | regenerated_by_run |
| --- | --- | --- |
| @PROBATE/data/processed/stellenbosch_volumes_20260926/line_record_membership.csv | External frozen input | FALSE |
| @PROBATE/data/processed/stellenbosch_volumes_20260926/validated_record_register.csv | External frozen input | FALSE |
| @PROBATE/data/processed/v3_r07/rds/canonical_document_facts.rds | External frozen input | FALSE |
| @PROBATE/data/processed/v3_r07/rds/document_places.rds | External frozen input | FALSE |
| @PROBATE/data/processed/v3_r07/rds/estate_parties.rds | External frozen input | FALSE |
| @PROBATE/data/processed/v3_r07/rds/estate_subjects.rds | External frozen input | FALSE |
| @PROBATE/data/processed/v3_r07/rds/event_membership.rds | External frozen input | FALSE |
| @PROBATE/data/processed/v3_r07/rds/native_amounts.rds | External frozen input | FALSE |
| @PROBATE/data/processed/v3_r07/rds/source_cells.rds | External frozen input | FALSE |
| @PROBATE/data/processed/v3_r07/rds/source_documents.rds | External frozen input | FALSE |
| @PROBATE/data/processed/v3_r07/rds/source_lines.rds | External frozen input | FALSE |
| Loans.xlsx | Source input | FALSE |
| config/outcome_harmonization_v1.yml | Code or configuration | FALSE |
| output/data/archive_v2/church_archive_document_inventory_v2.csv | Frozen input | FALSE |
| output/data/archive_v2/church_archive_docx_rows_v2.csv.gz | Frozen input | FALSE |
| output/data/archive_v2/church_archive_event_audit_v2.csv | Frozen input | FALSE |
| output/data/archive_v2/church_archive_event_candidates_v2.csv | Frozen input | FALSE |
| output/data/archive_v2/church_archive_year_coverage_v2.csv | Frozen input | FALSE |
| output/data/v0/compiled_borrower_linkage_status_summary_v0.csv | Frozen input | FALSE |
| output/data/v0/loan_events_with_panel_linkage_v0.csv | Frozen input | FALSE |
| output/data/v0/structural_missingness_v0.csv.gz | Frozen input | FALSE |
| output/data/v1/econometric_harmonized_panel_v1.csv.gz | Frozen input | FALSE |
| output/data/v1/econometric_preliminary_design_weights_v1.csv.gz | Frozen input | FALSE |
| output/data/v1/econometric_risk_sets_v1.csv.gz | Frozen input | FALSE |
| output/data/v2/archive_verified_events_v2.csv | Frozen input | FALSE |
| output/data/v3/LEDGER_BUILD_REPORT.md | Generated intermediate | TRUE |
| output/data/v3/carried_balances_booked_as_new_advances.csv | Frozen input | FALSE |
| output/data/v3/collection_before_panel_v3.rds | Frozen input | FALSE |
| output/data/v3/debtor_account_years_v3.csv | Generated intermediate | TRUE |
| output/data/v3/debtor_arrears_by_period_v3.csv | Generated intermediate | TRUE |
| output/data/v3/debtor_arrears_run_summary_v3.csv | Generated intermediate | TRUE |
| output/data/v3/debtor_arrears_runs_v3.csv | Generated intermediate | TRUE |
| output/data/v3/debtor_continuity_links_v3.csv | Generated intermediate | TRUE |
| output/data/v3/debtor_debt_chains_v3.csv | Generated intermediate | TRUE |
| output/data/v3/debtor_duration_by_decade_v3.csv | Generated intermediate | TRUE |
| output/data/v3/debtor_exits_by_period_v3.csv | Generated intermediate | TRUE |
| output/data/v3/debtor_repaired_panel_cache_v3.rds | Generated intermediate | TRUE |
| output/data/v3/debtor_spells_v3.csv | Generated intermediate | TRUE |
| output/data/v3/debtor_takeover_events_v3.csv | Generated intermediate | TRUE |
| output/data/v3/debtor_transfers_v3.csv | Generated intermediate | TRUE |
| output/data/v3/duration_baseline_spells_v3.csv | Frozen input | FALSE |
| output/data/v3/fund_1770s_advance_audit_v3.csv | Generated intermediate | TRUE |
| output/data/v3/fund_25_carried_balances_before_after_v3.csv | Generated intermediate | TRUE |
| output/data/v3/fund_capital_controls_v3.csv | Generated intermediate | TRUE |
| output/data/v3/fund_concentration_v3.csv | Generated intermediate | TRUE |
| output/data/v3/fund_deaconry_loans_v3.csv | Generated intermediate | TRUE |
| output/data/v3/fund_loss_rates_v3.csv | Generated intermediate | TRUE |
| output/data/v3/fund_new_lending_by_decade_v3.csv | Generated intermediate | TRUE |
| output/data/v3/fund_new_lending_by_year_v3.csv | Generated intermediate | TRUE |
| output/data/v3/fund_overdue_before_exit_detail_v3.csv | Generated intermediate | TRUE |
| output/data/v3/fund_real_change_draws_v3.csv | Generated intermediate | TRUE |
| output/data/v3/fund_series_annual_v3.csv | Generated intermediate | TRUE |
| output/data/v3/fund_series_real_v3.csv | Generated intermediate | TRUE |
| output/data/v3/fund_writeoffs_v3.csv | Generated intermediate | TRUE |
| output/data/v3/fund_yield_decomposition_by_decade_v3.csv | Generated intermediate | TRUE |
| output/data/v3/ledger_1770_openings_v3.csv | Generated intermediate | TRUE |
| output/data/v3/ledger_1770_schedule_controls_v3.csv | Generated intermediate | TRUE |
| output/data/v3/ledger_all_rounds_regression_summary_v3.csv | Generated intermediate | TRUE |
| output/data/v3/ledger_build_cache_v3.rds | Generated intermediate | TRUE |
| output/data/v3/ledger_parse_log_v3.csv | Generated intermediate | TRUE |
| output/data/v3/ledger_parsed_cache_v3.rds | Generated intermediate | TRUE |
| output/data/v3/ledger_pilot_changes_v3.csv | Frozen input | FALSE |
| output/data/v3/ledger_pilot_comparisons_v3.csv | Frozen input | FALSE |
| output/data/v3/ledger_register_counts_by_period_v3.csv | Generated intermediate | TRUE |
| output/data/v3/ledger_remaining_arithmetic_failures_v3.csv | Generated intermediate | TRUE |
| output/data/v3/ledger_remaining_balance_breaks_v3.csv | Generated intermediate | TRUE |
| output/data/v3/ledger_review_queue_v3.csv | Generated intermediate | TRUE |
| output/data/v3/ledger_round2_account_recheck_v3.csv | Generated intermediate | TRUE |
| output/data/v3/ledger_round2_spell_recheck_v3.csv | Generated intermediate | TRUE |
| output/data/v3/ledger_round3_requested_checks_v3.csv | Generated intermediate | TRUE |
| output/data/v3/ledger_round4_before_panel_v3.rds | Frozen input | FALSE |
| output/data/v3/ledger_verifier_account_recheck_v3.csv | Generated intermediate | TRUE |
| output/data/v3/ledger_verifier_sample_summary_v3.csv | Generated intermediate | TRUE |
| output/data/v3/ledger_verifier_spell_recheck_v3.csv | Generated intermediate | TRUE |
| output/data/v3/loans_real_v3.csv | Generated intermediate | TRUE |
| output/data/v3/pilot_debtor_accounts_v3.csv | Frozen input | FALSE |
| output/data/v3/pilot_fund_accounts_v3.csv | Frozen input | FALSE |
| output/data/v3/probate_accepted_link_comparison_v3.csv | Generated intermediate | TRUE |
| output/data/v3/probate_adjudication_counterfactual_v3.csv | Generated intermediate | TRUE |
| output/data/v3/probate_adjudication_effects_v3.csv | Generated intermediate | TRUE |
| output/data/v3/probate_adjudication_reliance_v3.csv | Generated intermediate | TRUE |
| output/data/v3/probate_arrears_estates_v3.csv | Generated intermediate | TRUE |
| output/data/v3/probate_audit_sample_v3.csv | Generated intermediate | TRUE |
| output/data/v3/probate_church_name_search_v3.csv | Generated intermediate | TRUE |
| output/data/v3/probate_claims_v3.csv | Generated intermediate | TRUE |
| output/data/v3/probate_creditor_incidence_v3.csv | Generated intermediate | TRUE |
| output/data/v3/probate_deaconry_confirmation_v3.csv | Generated intermediate | TRUE |
| output/data/v3/probate_deaconry_counts_v3.csv | Generated intermediate | TRUE |
| output/data/v3/probate_deaconry_debts_v3.csv | Generated intermediate | TRUE |
| output/data/v3/probate_fresh_validation_sample_v3.csv | Generated intermediate | TRUE |
| output/data/v3/probate_hand_adjudication_v3.csv | Frozen input | FALSE |
| output/data/v3/probate_interest_owing_v3.csv | Generated intermediate | TRUE |
| output/data/v3/probate_ledger_coverage_v3.csv | Generated intermediate | TRUE |
| output/data/v3/probate_liability_coverage_v3.csv | Generated intermediate | TRUE |
| output/data/v3/probate_liability_lines_v3.csv | Generated intermediate | TRUE |
| output/data/v3/probate_prior_assessed_line_ids_v3.csv | Frozen input | FALSE |
| output/data/v3/probate_probable_deaconry_debts_v3.csv | Generated intermediate | TRUE |
| output/data/v3/probate_register_links_v3.csv | Generated intermediate | TRUE |
| output/data/v3/probate_security_comparison_v3.csv | Generated intermediate | TRUE |
| output/data/v3/probate_share_ranges_v3.csv | Generated intermediate | TRUE |
| output/data/v3/probate_share_scenarios_v3.csv | Generated intermediate | TRUE |
| output/data/v3/register_entry_classification_v3.csv | Generated intermediate | TRUE |
| output/data/v3/verification/round2/r2_sample_account_years_verdicts.csv | Optional verifier | FALSE |
| output/data/v3/verification/round2/r2_sample_spells_verdicts.csv | Optional verifier | FALSE |
| output/data/v3/verification/round2/r2_sample_unclear_exits_verdicts.csv | Optional verifier | FALSE |
| output/data/v3/verification/round2_probate/r2p_count_incidence_by_decade_cleaned.csv | Optional verifier | FALSE |
| output/data/v3/verification/round2_probate/r2p_register_probate_rd_comparison.csv | Optional verifier | FALSE |
| output/data/v3/verification/round2_probate/r2p_share_ranges_cleaned.csv | Optional verifier | FALSE |
| output/data/v3/verification/round2_probate/r2p_share_scenarios_cleaned.csv | Optional verifier | FALSE |
| output/data/v3/verification/round3/r3_arrears_long_runs.csv | Optional verifier | FALSE |
| output/data/v3/verification/round3/r3_arrears_year_check.csv | Optional verifier | FALSE |
| output/data/v3/verification/round3/r3_concentration.csv | Optional verifier | FALSE |
| output/data/v3/verification/round3/r3_deaconry_check.csv | Optional verifier | FALSE |
| output/data/v3/verification/round3/r3_exit_sample_verdicts.csv | Optional verifier | FALSE |
| output/data/v3/verification/round3/r3_loan_size_check.csv | Optional verifier | FALSE |
| output/data/v3/verification/round3/r3_register_sample_verdicts.csv | Optional verifier | FALSE |
| output/data/v3/verification/round3/r3_relinks.csv | Optional verifier | FALSE |
| output/data/v3/verification/round3_probate/PROBATE_VERIFICATION_ROUND3.md | Optional verifier | FALSE |
| output/data/v3/verification/round3_probate/r3p_deaconry_estates_final.csv | Optional verifier | FALSE |
| output/data/v3/verification/round3_probate/r3p_instruments_by_class_block.csv | Optional verifier | FALSE |
| output/data/v3/verification/round3_probate/r3p_share_ranges_final.csv | Optional verifier | FALSE |
| output/data/v3/verification/round3_probate/r3p_stellenbosch_records_lost_to_dedup.csv | Optional verifier | FALSE |
| output/data/v3/verification/round4_collection/accrued_interest_stock_by_year.csv | Optional verifier | FALSE |
| output/data/v3/verification/round4_collection/irr_bound_all_cash_origin_spells.csv | Optional verifier | FALSE |
| output/data/v3/verification/round4_collection/sample60_verdicts.csv | Optional verifier | FALSE |
| output/data/v3/verification/round4_collection/trace25_classified.csv | Optional verifier | FALSE |
| output/data/v3/verification/round4_collection/unknown_exit_balance_matches.csv | Optional verifier | FALSE |
| output/data/v3/verification/round4_collection/unknown_exit_fuzzy_matches.csv | Optional verifier | FALSE |
| output/data/v3/verification/sample_debtor_account_years_verdicts.csv | Optional verifier | FALSE |
| output/data/v3/verification/sample_spells_verdicts.csv | Optional verifier | FALSE |
| src/R/33_build_risk_set_outcomes.R | Code or configuration | FALSE |
| src/R/43_describe_recipient_selection.R | Code or configuration | FALSE |
| src/R/57_build_harmonized_outcomes_v2.R | Code or configuration | FALSE |
| src/R/59_build_risk_set_outcomes_v2.R | Code or configuration | FALSE |
| src/R/71_inventory_ledger_geometry_v3.R | Code or configuration | FALSE |
| src/R/72_build_fund_series_v3.R | Code or configuration | FALSE |
| src/R/72_repair_controls_v3.R | Code or configuration | FALSE |
| src/R/73_build_debtor_panel_v3.R | Code or configuration | FALSE |
| src/R/73_checked_postings_v3.R | Code or configuration | FALSE |
| src/R/73_repair_panel_v3.R | Code or configuration | FALSE |
| src/R/73_revision_report_v3.R | Code or configuration | FALSE |
| src/R/73_round2_products_v3.R | Code or configuration | FALSE |
| src/R/73_round3_products_v3.R | Code or configuration | FALSE |
| src/R/74_build_probate_credit_v3.R | Code or configuration | FALSE |
| src/R/76_build_real_series_v3.R | Code or configuration | FALSE |
| src/R/76_diagnose_ledger_v3.R | Code or configuration | FALSE |
| src/R/76_round2_validation_v3.R | Code or configuration | FALSE |
| src/R/76_round3_assertions_v3.R | Code or configuration | FALSE |
| src/R/76_round3_validation_v3.R | Code or configuration | FALSE |
| src/R/76_round4_validation_v3.R | Code or configuration | FALSE |
| src/R/77_interest_tracing_v3.R | Code or configuration | FALSE |
| src/R/77_lifetime_collection_v3.R | Code or configuration | FALSE |
| src/R/config_v3.R | Code or configuration | FALSE |
| src/R/duration_products_v3.R | Code or configuration | FALSE |
| src/R/expectation_audit_v3.R | Code or configuration | FALSE |
| src/R/rebuilt_trace_decomposition_v3.R | Code or configuration | FALSE |
| src/R/report_defect_impact_v3.R | Code or configuration | FALSE |
| src/R/text_keys_v3.R | Code or configuration | FALSE |
| src/R/utils.R | Code or configuration | FALSE |
| src/R/v2_design_utils.R | Code or configuration | FALSE |
| @PRICES/paper/v2/data/annual_index_joint_draws.csv.gz | External frozen input | FALSE |
| @PRICES/paper/v2/data/annual_inflation_1700_1834.csv | External frozen input | FALSE |
| @PRICES/paper/v2/data/commodity_price_summaries.csv | External frozen input | FALSE |
