local({
 a<-grep('^--file=',commandArgs(FALSE),value=TRUE)
 p<-if(length(a))dirname(normalizePath(sub('^--file=','',a[1]),winslash='/',mustWork=FALSE)) else getwd()
 candidates<-c(file.path(Sys.getenv('CHURCH_CREDIT_ROOT'),'src/R/config_v3.R'),file.path(p,'config_v3.R'),file.path(p,'src/R/config_v3.R'),file.path(getwd(),'src/R/config_v3.R'))
 hit<-candidates[file.exists(candidates)];if(!length(hit))stop('Cannot find config_v3.R; set CHURCH_CREDIT_ROOT.')
 source(hit[1],local=.GlobalEnv)
})
# =====================================================================================
# 76_round4_inspect_v3.R -- diagnostic printout AND one-off snapshot; not in run order
# =====================================================================================
# Purpose. (1) Side effect that matters: if output/data/v3/ledger_round4_before_panel
# _v3.rds does not exist, save the current debtor panel and spells as the frozen
# "before round-4" snapshot (ledger_round4_before_panel_v3.rds,
# ledger_round4_before_spells_v3.rds). 76_round4_validation_v3.R (sourced in stage 11
# of 76_run_ledger_pipeline_v3.R) reads that snapshot to show what the round-4
# collection corrections changed, so stage 11 fails without it. The snapshot in the
# project was written on 19 November 2026, before the round-4 changes. If it were
# deleted, rerunning this script would save the current (post-round-4) panel instead,
# so the before/after audit could not be reproduced. Bundle the snapshot.
# (2) Prints raw rows 110-118 of kas_doc_0082, candidate institutional names
# and the round-4 verifier's unknown-exit balance matches, for reading by hand.
# Run: Rscript src/R/76_round4_inspect_v3.R
# Inputs: output/data/v3/debtor_account_years_v3.csv, debtor_spells_v3.csv,
# output/data/archive_v2/church_archive_docx_rows_v2.csv.gz,
# verification/round4_collection/unknown_exit_{balance,fuzzy}_matches.csv.
# =====================================================================================
suppressPackageStartupMessages(library(tidyverse))
out <- 'output/data/v3'
rd <- function(n) read_csv(file.path(out,n),show_col_types=FALSE,guess_max=Inf)
d <- rd('debtor_account_years_v3.csv')
if(!file.exists(file.path(out,'ledger_round4_before_panel_v3.rds'))) {
 saveRDS(d,file.path(out,'ledger_round4_before_panel_v3.rds'))
 saveRDS(rd('debtor_spells_v3.csv'),file.path(out,'ledger_round4_before_spells_v3.rds'))
}
# Raw rows read by hand for the round-4 posting defects.
r <- read_csv('output/data/archive_v2/church_archive_docx_rows_v2.csv.gz',show_col_types=FALSE)
print(r |> filter(document_id=='kas_doc_0082',between(row_index,110,118)) |> select(row_index,cells_json),width=200)
# Institutional accounts the round-4 verifier found in the private sample: Burgerraden,
# Bijbel en School Commissie, the Amsterdam predikanten, kleine Munt, Boetens.
print(d |> filter(str_detect(str_to_lower(raw_debtor_name),'burgerr|commissie|predikant|munt|boeten')) |> distinct(raw_debtor_name,institutional_debtor),n=100)
# The verifier's 61 positive-balance unknown exits and their candidate successors.
u <- rd('verification/round4_collection/unknown_exit_balance_matches.csv')
f <- rd('verification/round4_collection/unknown_exit_fuzzy_matches.csv')
print(u |> filter(exit_mode=='unknown',closing_rd>.5) |> left_join(f |> select(spell_id,nf,fuzzy),by='spell_id') |> select(spell_id,year,name,closing_rd,matches,match,nf,fuzzy),n=70,width=240)
