local({
 a<-grep('^--file=',commandArgs(FALSE),value=TRUE)
 p<-if(length(a))dirname(normalizePath(sub('^--file=','',a[1]),winslash='/',mustWork=FALSE)) else getwd()
 candidates<-c(file.path(Sys.getenv('CHURCH_CREDIT_ROOT'),'src/R/config_v3.R'),file.path(p,'config_v3.R'),file.path(p,'src/R/config_v3.R'),file.path(getwd(),'src/R/config_v3.R'))
 hit<-candidates[file.exists(candidates)];if(!length(hit))stop('Cannot find config_v3.R; set CHURCH_CREDIT_ROOT.')
 source(hit[1],local=.GlobalEnv)
})
# =====================================================================================
# 76_round3_concentration_audit_v3.R -- DIAGNOSTIC ONLY, not part of the run order
# =====================================================================================
# Purpose. Console check used while answering the round-3 concentration comparison
# (only 2 of 6 years agree): for private (non-institutional) debtors in 1750, 1775, 1795
# and 1825, recompute each closing from the credit lines whose wording is a year-end
# closing and print the 1775 accounts where that differs from closing_balance_checked
# or no such line exists. Writes nothing; no output of the paper depends on it.
# Run: Rscript src/R/76_round3_concentration_audit_v3.R (after a full build).
# Input: output/data/v3/debtor_account_years_v3.csv.
# =====================================================================================
source('src/R/73_build_debtor_panel_v3.R')
d<-read_csv_v3(file.path(ledger_out,'debtor_account_years_v3.csv'))
z<-d |> filter(year %in% c(1750,1775,1795,1825),!institutional_debtor)
# Closing wording, matched on the normalised description (key_v3): 'cap.*slu' catches
# "p:r 't capitaal omme te sluijten" ("to capital, to close": the carry-forward of the
# balance into the next year's book, not cash); 'balan' catches "per balans" and its
# spelling variants.
z$raw_label_closing<-vapply(z$parsed_lines_transcribed_json,function(js){e<-read_entries_v3(js);q<-e$side=='credit' & grepl('cap.*slu|balan',key_v3(e$description_raw));if(!any(q))NA_real_ else sum(e$amount[q])},numeric(1))
z$delta<-z$closing_balance_checked-z$raw_label_closing
zz<-z |> filter(year==1775,abs(delta)>.01 | is.na(raw_label_closing))
cat(paste(zz$account_id,zz$raw_debtor_name,zz$raw_label_closing,zz$closing_balance_checked,zz$checked_lines_json,collapse='\n'))
