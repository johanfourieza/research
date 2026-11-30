local({
 a<-grep('^--file=',commandArgs(FALSE),value=TRUE)
 p<-if(length(a))dirname(normalizePath(sub('^--file=','',a[1]),winslash='/',mustWork=FALSE)) else getwd()
 candidates<-c(file.path(Sys.getenv('CHURCH_CREDIT_ROOT'),'src/R/config_v3.R'),file.path(p,'config_v3.R'),file.path(p,'src/R/config_v3.R'),file.path(getwd(),'src/R/config_v3.R'))
 hit<-candidates[file.exists(candidates)];if(!length(hit))stop('Cannot find config_v3.R; set CHURCH_CREDIT_ROOT.')
 source(hit[1],local=.GlobalEnv)
})
# =====================================================================================
# 76_round3_assertions_v3.R -- build acceptance checks for the ledger panel
# =====================================================================================
# Purpose. Hard pass/fail checks on the final debtor panel: that every transcribed
# posting amount is preserved exactly, that keys are unique, and that the specific
# corrections requested by the round-3 verifier are present. Writes the checks, appends
# a "Build acceptance checks" section to LEDGER_BUILD_REPORT.md and stops the build if
# any check fails. These are build invariants, separate from sample agreement.
#
# Pipeline position. Sourced by 73_rebuild_round3_v3.R (stage 5) and run again as stage
# 8 of 76_run_ledger_pipeline_v3.R, after 76_round3_validation_v3.R has written the
# report. Run: Rscript src/R/76_round3_assertions_v3.R [--overwrite | --check]
# Sourcing 73_build_debtor_panel_v3.R only loads its functions (its main block runs
# only when it is the top-level script).
#
# Inputs: archive_v2 transcribed rows (via load_rows_v3, script 71); output/data/v3/
# debtor_account_years_v3.csv, debtor_spells_v3.csv, debtor_transfers_v3.csv,
# debtor_takeover_events_v3.csv, register_entry_classification_v3.csv,
# ledger_1770_openings_v3.csv, ledger_1770_schedule_controls_v3.csv,
# ledger_round3_requested_checks_v3.csv, debtor_duration_by_decade_v3.csv,
# fund_concentration_v3.csv, LEDGER_BUILD_REPORT.md.
# Outputs: ledger_raw_preservation_disagreements_v3.csv (empty when all pass),
# ledger_round3_acceptance_checks_v3.csv, LEDGER_BUILD_REPORT.md (section appended).
# =====================================================================================
suppressPackageStartupMessages(library(tidyverse))
source('src/R/73_build_debtor_panel_v3.R')
rd<-function(n)read_csv_v3(file.path(ledger_out,n))
d<-rd('debtor_account_years_v3.csv');s<-rd('debtor_spells_v3.csv');tr<-rd('debtor_transfers_v3.csv');ev<-rd('debtor_takeover_events_v3.csv')
# Raw-preservation check: every posting side stored in the panel's transcribed JSON
# must equal, character for character, the amount cell of its source row. In the
# transcription tables cell 6 of cells_json is the debit amount and cell 10 the credit
# amount (an assumption about the docx table layout, fixed here by position).
raw<-load_rows_v3()
entries<-map_dfr(d$parsed_lines_transcribed_json,read_entries_v3) |> select(source_row_id,side,amount_raw)
ix<-match(entries$source_row_id,raw$source_row_id)
cells<-map(raw$cells_json[unique(ix)],jsonlite::fromJSON)
expected<-map2_chr(match(ix,unique(ix)),entries$side,function(i,side){v<-cells[[i]];j<-if(side=='debit')6 else 10;if(length(v)<j)NA_character_ else v[j]})
rawfail<-entries |> mutate(source_amount_raw=expected) |> filter(is.na(source_amount_raw)|amount_raw!=source_amount_raw)
write_new_v3(rawfail,'ledger_raw_preservation_disagreements_v3.csv')
checks<-list()
# add(): record one named check; a check passes only if its expression is exactly TRUE.
add<-function(name,pass,detail='')checks[[length(checks)+1]]<<-tibble(check=name,pass=isTRUE(pass),detail=as.character(detail))
add('Every transcribed debtor posting amount matches raw cells_json',nrow(rawfail)==0,paste(nrow(entries),'posting sides checked'))
add('Unique debtor account IDs',!anyDuplicated(d$account_id),nrow(d))
reg<-rd('register_entry_classification_v3.csv');add('800 unique register rows',nrow(reg)==800&&!anyDuplicated(reg$raw_loan_row_id))
# The 1 January 1770 journal (kas_doc_0088) lists 51 debtor openings; with cash and
# ornaments they must reconcile to the journal's stated total within 0.01.
jo<-rd('ledger_1770_openings_v3.csv');jc<-rd('ledger_1770_schedule_controls_v3.csv')
add('1770 opening schedule reconciles',nrow(jo)==51&&all(!is.na(jo$opening_balance_checked))&&abs(jc$difference)<.01)
# Named cases from the round-3 verifier's fix list (LEDGER_VERIFICATION_ROUND3.md,
# section 10), each the verifier's reading of the source:
#  - Maria Oelofse 1808 and 1809 accounts are one continuing spell (a false break);
#  - Wege 1825 account is kept although its opening is posted as a January capital
#    credit;
#  - Steijdler's debt passes to Wolff (accepted chain link, although the source
#    spell's closing was misread);
#  - Graaf's malformed amounts written "1258:3-:-" parse as 1258 g 3 st = 1258.15.
getspell<-function(id)d$spell_id[match(id,d$account_id)]
add('Maria Oelofse 1808-09 continued',identical(getspell('kas_doc_0121:1:307'),getspell('kas_doc_0122:1:200')))
add('Wege 1825 retained','kas_doc_0138:1:272' %in% d$account_id)
add('Steijdler to Wolff accepted',any(ev$from_account=='kas_doc_0131:1:217' & ev$to_account=='kas_doc_0131:1:356' & ev$chain_link_accepted,na.rm=TRUE))
add('Graaf malformed dash amounts parsed',sum(tr$source_row_id %in% c('kas_doc_0112:1:106','kas_doc_0112:1:107') & abs(tr$amount-1258.15)<.01,na.rm=TRUE)>=2)
# The seven point readings of 76_round3_validation_v3.R (section a9) must all agree.
if(v3_has_verifiers('ledger')) {requested<-rd('ledger_round3_requested_checks_v3.csv');add('All requested numeric examples pass',all(requested$agreement),paste(sum(requested$agreement),'of',nrow(requested)))}
km<-rd('debtor_duration_by_decade_v3.csv');add('No chain median with undefined upper bound',!any(km$unit=='debt chain' & !is.na(km$median)&is.na(km$median_upper95)))
# Note: 'carried' is computed but not used by any check below.
carried<-reg$matched_spell_id[reg$classification=='opening balance carried from an earlier book']
add('Carried register records never supply origin basis',!any(grepl('carried entry need not',s$origin_basis),na.rm=TRUE))
# Arrears eligibility rules introduced after round 3: a debtor's first observed year
# (part-year charge, payment due next year) and accounts with no interest charge in the
# current or previous year are never assessed for arrears.
add('First observations excluded from arrears',!any(d$arrears_assessable & d$first_observation))
add('No-charge accounts excluded from arrears',!any(d$arrears_assessable & (d$interest_charged<=0|d$previous_interest_charge<=0)))
# Concentration covers every full ledger year; 1687 is a fragment, not a ledger year.
conc<-rd('fund_concentration_v3.csv');add('Concentration covers all full-ledger panel years',setequal(conc$year,setdiff(unique(d$year),1687)))
ans<-bind_rows(checks);write_new_v3(ans,'ledger_round3_acceptance_checks_v3.csv');print(ans,n=Inf,width=180)
# Replace any earlier acceptance section of the report, then stop on any failure.
report_path<-file.path(ledger_out,'LEDGER_BUILD_REPORT.md')
report<-readLines(report_path,encoding='UTF-8');marker<-which(report=='## Build acceptance checks')
if(length(marker))report<-head(report,marker[1]-1)
report<-c(report,'','## Build acceptance checks','',paste(sum(ans$pass),'of',nrow(ans),'checks pass; see ledger_round3_acceptance_checks_v3.csv. The raw-preservation check compares',nrow(entries),'transcribed posting sides directly with cells_json. These build checks are separate from independent sample agreement.'))
if(!'--check' %in% commandArgs(TRUE))writeLines(enc2utf8(report),report_path,useBytes=TRUE)
if(any(!ans$pass))stop('Acceptance checks failed; see ledger_round3_acceptance_checks_v3.csv')
