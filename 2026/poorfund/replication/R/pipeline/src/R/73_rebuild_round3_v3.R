local({
 a<-grep('^--file=',commandArgs(FALSE),value=TRUE)
 p<-if(length(a))dirname(normalizePath(sub('^--file=','',a[1]),winslash='/',mustWork=FALSE)) else getwd()
 candidates<-c(file.path(Sys.getenv('CHURCH_CREDIT_ROOT'),'src/R/config_v3.R'),file.path(p,'config_v3.R'),file.path(p,'src/R/config_v3.R'),file.path(getwd(),'src/R/config_v3.R'))
 hit<-candidates[file.exists(candidates)];if(!length(hit))stop('Cannot find config_v3.R; set CHURCH_CREDIT_ROOT.')
 source(hit[1],local=.GlobalEnv)
})
# =========================================================================================
# 73_rebuild_round3_v3.R -- rebuild the debtor panel and every downstream ledger product
# =========================================================================================
# Purpose: re-derive the checked debtor postings, the borrower (spell) links, the
#   classification of the 800 loan-register entries and all round-two/round-three
#   products (arrears, exits, durations, debt chains, new lending, concentration, real
#   series, verifier comparisons, build acceptance checks) from the parsed ledger. It is
#   the stage whose outputs are final for the debtor panel: stage 3
#   (73_build_debtor_panel_v3.R) runs the same panel code, and this stage overwrites it.
# Pipeline position: run order 5 of 76_run_ledger_pipeline_v3.R, after
#   71 (geometry), 72 (fund series), 73_build_debtor_panel (stage 3) and
#   76_build_real_series (stage 4); before 76_round2_validation (stage 6).
#   It needs output/data/v3/fund_capital_controls_v3.csv and the other stage-2/3 outputs.
# Run (from the project root): Rscript src/R/73_rebuild_round3_v3.R --overwrite
#   --overwrite  allow write_new_v3() to replace existing outputs (otherwise it stops);
#   --check      recompute without writing CSVs (but see the note at the saveRDS line).
# Inputs: output/data/archive_v2/church_archive_docx_rows_v2.csv.gz and
#   church_archive_document_inventory_v2.csv (transcribed deaconry account books,
#   GEM-K 1341-1365, DRC Archive, Stellenbosch), Loans.xlsx (the loan register), the
#   parse cache output/data/v3/ledger_parsed_cache_v3.rds, and the files read by the
#   sourced scripts (verifier samples under output/data/v3/verification/, price series
#   in the external Fourie_Households project, read by 76_build_real_series_v3.R).
# Outputs: output/data/v3/debtor_repaired_panel_cache_v3.rds and, through the sourced
#   scripts, the debtor_*, fund_*, loans_real_*, ledger_round3_* and real-series files
#   listed under run_order 5 in PIPELINE_MANIFEST_v3.csv, plus LEDGER_BUILD_REPORT.md.
# Conventions: ledger amounts are guilders:stuivers:penningen (g + s/20 + p/320); the
#   ledger guilder is 1/3 rixdollar before 1 January 1744 and 1/2.4 from then (proven
#   from debtor/probate pairs). Transcribed amounts are never altered; corrections live
#   in *_checked columns and debtor_posting_corrections_v3.csv with evidence. Missing
#   ledger years are never interpolated.
# Note for re-runs: build_funds_v3() reuses ledger_parsed_cache_v3.rds only if the MD5 of
#   71_inventory_ledger_geometry_v3.R and 72_build_fund_series_v3.R (and the two source
#   files) still match; any edit to those scripts, comments included, forces a full parse.
# =========================================================================================
# Run after script 73 has produced fund controls and the historical regressions.
# Reuses only a source-signature-checked parse cache; all debtor rules rerun.
# Defines classify_register_v3(), read_entries_v3(), rates_v3(), jv3() and, through 72,
# build_funds_v3(); its own main block does not run because the file is sourced.
source('src/R/73_build_debtor_panel_v3.R')
source('src/R/73_repair_panel_v3.R')
b<-build_funds_v3()
# Parsed ledger (fund accounts, debtor account-years, postings) with capital controls.
message('Round-three: rebuilding checked postings and borrower links')
# Checked postings, receipt allocation and first-pass spell links (73_repair_panel).
p<-repair_panel_v3(b)
# NOTE: unlike the other writes this saveRDS() is not guarded by --check, so the panel
# cache is rewritten even in a --check run.
saveRDS(p,file.path(ledger_out,'debtor_repaired_panel_cache_v3.rds'))
# Register entries classified as new advance / takeover / carried balance from ledger
# postings only; hand-verified events are read later, for validation only.
reg<-classify_register_v3(p,b)
# Round-two products: relinked spells, exits, debt chains, arrears, new lending etc.
source('src/R/73_round2_products_v3.R')
final<-round2_products_v3(p,reg)
# Round-three products, real series, verifier comparisons and acceptance assertions.
# Each of these files is also executed for its side effects (CSV and report writes).
source('src/R/73_round3_products_v3.R')
source('src/R/76_build_real_series_v3.R')
source('src/R/76_round3_validation_v3.R')
source('src/R/76_round3_assertions_v3.R')
