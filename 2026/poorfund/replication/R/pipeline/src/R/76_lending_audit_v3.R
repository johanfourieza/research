local({
 a<-grep('^--file=',commandArgs(FALSE),value=TRUE)
 p<-if(length(a))dirname(normalizePath(sub('^--file=','',a[1]),winslash='/',mustWork=FALSE)) else getwd()
 candidates<-c(file.path(Sys.getenv('CHURCH_CREDIT_ROOT'),'src/R/config_v3.R'),file.path(p,'config_v3.R'),file.path(p,'src/R/config_v3.R'),file.path(getwd(),'src/R/config_v3.R'))
 hit<-candidates[file.exists(candidates)];if(!length(hit))stop('Cannot find config_v3.R; set CHURCH_CREDIT_ROOT.')
 source(hit[1],local=.GlobalEnv)
})
# =====================================================================================
# 76_lending_audit_v3.R -- audit of the postings classed as new cash advances
#
# Purpose. Compares, posting by posting, which debtor-account postings were classed as
# new cash advances before and after the round-four rebuild of the debtor panel, and
# records why each changed (carried balance, transfer, institutional borrower, restored
# cash advance). It reconciles the corrected 1770s new-lending total (61,366.81 rd over
# nine surviving annual ledgers) with the earlier reading, and checks the 25 carried
# balances that the paper's exhibit code had found booked as new advances. These are
# audit tables: the new-lending figures in the paper come from
# fund_new_lending_by_decade_v3.csv (debtor-panel scripts 73), and
# 77_collection_and_loss_v3.R reads two of these files for its acceptance checks.
#
# Pipeline position. Run order 10 in PIPELINE_MANIFEST_v3.csv, after
# 76_validate_revision_v3.R and before 77_collection_and_loss_v3.R. The driver
# (76_run_ledger_pipeline_v3.R) does not stop when this script fails: a failed
# stopifnot() here is recorded in ledger_pipeline_run_status_v3.csv and fails the driver at finalisation.
#
# Modes.
#   Rscript src/R/76_lending_audit_v3.R --snapshot
#     one-off: freezes the current debtor panel as collection_before_panel_v3.rds (the
#     'before' reference). Refuses to run if the snapshot already exists.
#   Rscript src/R/76_lending_audit_v3.R
#     audit mode. The driver adds --overwrite, which this script ignores: it always
#     overwrites its own outputs.
#
# Inputs:
#   output/data/v3/collection_before_panel_v3.rds  frozen copy of the debtor panel taken
#     before the round-four rebuild. The current code cannot regenerate it; a release
#     must ship it.
#   output/data/v3/debtor_account_years_v3.csv     current debtor panel (scripts 73)
#   updates/fhr_revision/exhibits/code/values/carried_balances_booked_as_new_advances.csv
#     25 account-years flagged by the paper's exhibit code (outside output/).
# Outputs (output/data/v3/): fund_advance_posting_audit_v3.csv,
#   fund_1770s_advance_audit_v3.csv, fund_1770s_reconciliation_v3.csv,
#   fund_25_carried_balances_before_after_v3.csv, fund_advance_audit_by_decade_v3.csv.
# Amounts: ledger guilders / 3 before 1 January 1744 and / 2.4 from then = rixdollars.
# Packages: tidyverse (readr, dplyr, purrr, stringr, tibble), jsonlite. No seed.
#
# LIMITATION: 1700s new-lending estimates are not to be used pending independent
#   clearance (LEDGER_BUILD_REPORT.md); the decade table below includes them as audit.
# =====================================================================================
suppressPackageStartupMessages(library(tidyverse))
# Relative path: run from the project root.
out <- 'output/data/v3'
rd <- function(n) read_csv(file.path(out,n),show_col_types=FALSE,guess_max=Inf)
# --snapshot: freeze the 'before' panel once; an existing snapshot is never replaced.
if('--snapshot' %in% commandArgs(TRUE)) {
 if(file.exists(file.path(out,'collection_before_panel_v3.rds')))stop('Baseline snapshot already exists; preserved for reproducibility')
 d<-rd('debtor_account_years_v3.csv')
 saveRDS(d,file.path(out,'collection_before_panel_v3.rds'))
} else {
# Audit mode: compare the frozen 'before' panel with the current panel.
 before<-readRDS(file.path(out,'collection_before_panel_v3.rds'));after<-rd('debtor_account_years_v3.csv')
# postings(): expands each account-year's checked_lines_json (a JSON array of checked
# postings: source_row_id, side, category, amount, folio_raw, description_raw, ...)
# into one row per posting, carrying account_id, year, name and institutional flag.
 postings<-function(d) map_dfr(seq_len(nrow(d)),function(i) {
  e<-as_tibble(jsonlite::fromJSON(d$checked_lines_json[i])); e |> mutate(account_id=d$account_id[i],year=d$year[i],raw_debtor_name=d$raw_debtor_name[i],institutional_debtor=d$institutional_debtor[i])
 })
 a<-postings(before);b<-postings(after)
# Start from every posting classed new_advance in the 'before' panel and find the same
# posting (account_id, source_row_id, side) in the current panel. Current categories:
# 'opening' = balance carried from an earlier book, not cash lent;
# 'ambiguous_opening_or_advance' = January capital opening that conflicts with a
# part-year interest charge (excluded); 'transfer_in' = debt taken over from another
# debtor. A description containing 'cassa' ('aan cassa' = paid out of the cash
# account) marks a cash-funded advance. after_rd is 0 unless the posting is still a
# new advance; genuine_cash_advance separately flags private borrowers.
 audit<-a |> filter(category=='new_advance') |> rename(before_category=category,before_amount=amount) |>
  left_join(b |> select(account_id,source_row_id,side,category,amount),by=c('account_id','source_row_id','side')) |>
  mutate(before_rd=before_amount/if_else(year<1744,3,2.4),after_rd=if_else(category=='new_advance',amount/if_else(year<1744,3,2.4),0),
   verdict=case_when(category=='opening'~'Carried balance; not cash lending',category=='ambiguous_opening_or_advance'~'Unresolved: January capital opening conflicts with partial-year charge; excluded from cash lending',category=='transfer_in'~'Transfer; not cash lending',str_detect(description_raw,regex('cassa',ignore_case=TRUE))~'Cash-labelled advance; check dated funding and interest evidence',TRUE~'Unresolved non-cash wording'),
   account_evidence=after$checked_lines_json[match(account_id,after$account_id)],
   institutional_debtor_after=after$institutional_debtor[match(account_id,after$account_id)],
   genuine_cash_advance=category=='new_advance' & !institutional_debtor_after,
   review_basis=case_when(category=='opening'~'Opening wording or unique prior closing/name match overrides contra folio',institutional_debtor_after~'Institutional account excluded from private book',str_detect(description_raw,regex('cassa',ignore_case=TRUE))~'Dated cash funding; opening and transfer postings separately retained',TRUE~'Folio-2 funding supported by partial-year charge or separate opening; cash interpretation qualified'))
# (Written here and again below, once the restored advances are appended.)
 write_csv(audit,file.path(out,'fund_advance_posting_audit_v3.csv'))
# Restored advances are current private new_advance postings that the 'before' panel
# did not class as advances; e.g. the Serteijn (1772) and Persoon (1776) cash advances
# that the round-four verifier found booked as openings.
 # Include newly restored advances absent from the frozen advance-only list.
 restored<-b |> filter(category=='new_advance',!institutional_debtor) |>
  anti_join(audit,by=c('account_id','source_row_id','side')) |>
  mutate(before_rd=0,after_rd=amount/if_else(year<1744,3,2.4),genuine_cash_advance=TRUE,
   institutional_debtor_after=FALSE,verdict='Restored cash funding previously treated as opening',
   review_basis='Cash-labelled debit with no live prior balance and supporting interest charge')
 audit<-bind_rows(audit,restored)
 write_csv(audit,file.path(out,'fund_advance_posting_audit_v3.csv'))
 write_csv(filter(audit,year>=1770,year<=1779),file.path(out,'fund_1770s_advance_audit_v3.csv'))
 z<-filter(audit,year>=1770,year<=1779,!institutional_debtor_after)
# 1770s bridge from the old numerator to the corrected one, over the nine surviving
# annual ledgers; the 1 January 1770 opening journal holds balances, not flows, and is
# excluded. folio_raw is the contra folio written beside the posting; the build reads
# folio 2 as the cash book and folio 1 as the capital account, with wording taking
# precedence (see 73_checked_postings_v3.R).
 bridge<-tibble(component=c('Retained folio-2 cash advances','Retained cash advances without folio','Cash-labelled carryover retained by old reading','Old numerator reconstructed','Newly recognised folio-1 advances','Remove cash-labelled carryover','Corrected numerator'),
  rd=c(sum(z$after_rd[z$folio_raw=='2'],na.rm=TRUE),sum(z$after_rd[is.na(z$folio_raw)|z$folio_raw=='']),sum(z$before_rd[z$category=='opening' & str_detect(z$description_raw,'cassa')]),NA_real_,sum(z$after_rd[z$folio_raw=='1'],na.rm=TRUE),-sum(z$before_rd[z$category=='opening' & str_detect(z$description_raw,'cassa')]),sum(z$after_rd)))
 bridge$rd[4]<-sum(bridge$rd[1:3]);bridge$coverage<-'Nine surviving annual ledgers; 1770 opening journal excluded'
# Checks: the reconstructed old numerator equals the earlier build's 1770s figure
# (2,922.347 rd per ledger year x 9 ledgers, a value carried over from the
# pre-revision build, not derived here), and the bridge adds up.
 stopifnot(abs(bridge$rd[4]-2922.347*9)<.01,abs(bridge$rd[4]+bridge$rd[5]+bridge$rd[6]-bridge$rd[7])<.001)
 write_csv(bridge,file.path(out,'fund_1770s_reconciliation_v3.csv'))
# The 25 account-years that the paper's exhibit code flagged as carried balances
# booked as new advances: each must now carry a zero new advance (asserted below).
 flagged<-read_csv('output/data/v3/carried_balances_booked_as_new_advances.csv',show_col_types=FALSE)
 comparison<-flagged |> select(year,account_id,raw_debtor_name,reported_before_rd=new_advance_rixdollars) |>
  left_join(before |> select(account_id,before_rd=new_advance_rixdollars),by='account_id') |>
  left_join(after |> select(account_id,after_rd=new_advance_rixdollars,opening_after_rd=opening_balance_checked_rixdollars,checked_lines_json),by='account_id')
 write_csv(comparison,file.path(out,'fund_25_carried_balances_before_after_v3.csv'))
# Decade summary of the audit, all decades (the 1700s included as audit only).
 write_csv(audit |> mutate(decade=10*floor(year/10)) |> group_by(decade) |> summarise(postings=n(),carried_postings=sum(category=='opening'),carried_rd=sum(before_rd[category=='opening']),ambiguous_postings=sum(category=='ambiguous_opening_or_advance'),ambiguous_rd=sum(before_rd[category=='ambiguous_opening_or_advance']),private_cash_postings=sum(genuine_cash_advance),private_cash_rd=sum(after_rd[genuine_cash_advance]),.groups='drop'),file.path(out,'fund_advance_audit_by_decade_v3.csv'))
 stopifnot(nrow(comparison)==25,all(comparison$after_rd==0))
}

