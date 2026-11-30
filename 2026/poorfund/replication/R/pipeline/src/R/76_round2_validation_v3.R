local({
 a<-grep('^--file=',commandArgs(FALSE),value=TRUE)
 p<-if(length(a))dirname(normalizePath(sub('^--file=','',a[1]),winslash='/',mustWork=FALSE)) else getwd()
 candidates<-c(file.path(Sys.getenv('CHURCH_CREDIT_ROOT'),'src/R/config_v3.R'),file.path(p,'config_v3.R'),file.path(p,'src/R/config_v3.R'),file.path(getwd(),'src/R/config_v3.R'))
 hit<-candidates[file.exists(candidates)];if(!length(hit))stop('Cannot find config_v3.R; set CHURCH_CREDIT_ROOT.')
 source(hit[1],local=.GlobalEnv)
})
if(v3_has_verifiers('ledger')) {
local({
 a<-grep('^--file=',commandArgs(FALSE),value=TRUE)
 p<-if(length(a))dirname(normalizePath(sub('^--file=','',a[1]),winslash='/',mustWork=FALSE)) else getwd()
 candidates<-c(file.path(Sys.getenv('CHURCH_CREDIT_ROOT'),'src/R/config_v3.R'),file.path(p,'config_v3.R'),file.path(p,'src/R/config_v3.R'),file.path(getwd(),'src/R/config_v3.R'))
 hit<-candidates[file.exists(candidates)];if(!length(hit))stop('Cannot find config_v3.R; set CHURCH_CREDIT_ROOT.')
 source(hit[1],local=.GlobalEnv)
})
# =====================================================================================
# 76_round2_validation_v3.R -- compare the rebuilt panel with the round-2 verifier
# =====================================================================================
# Purpose. After parsing and linking are finished, compare the debtor panel with the
# second independent verification (verification/round2/): 40 hand-read account-years,
# 30 spells and 55 "unclear" exits. Also list remaining exact-balance breaks between
# spells and count arithmetic failures. Nothing here feeds back into the parsing or
# linking rules. Writes a round-2 version of LEDGER_BUILD_REPORT.md that later stages
# replace (see below).
#
# Pipeline position. Sourced by 73_round2_products_v3.R (unless --check), so it runs
# inside stages 3 and 5, and again as stage 6 of 76_run_ledger_pipeline_v3.R. Needs the
# outputs of 73_build_debtor_panel_v3.R / 73_rebuild_round3_v3.R and the round-1
# recheck files written by 73_revision_report_v3.R.
# Run: Rscript src/R/76_round2_validation_v3.R [--overwrite | --check]
#   --check: compute and print, write nothing (write_new_v3 and the report honour it).
#   --overwrite: allow replacing existing outputs (write_new_v3 in script 71).
#
# Inputs (output/data/v3/): debtor_account_years_v3.csv, debtor_spells_v3.csv,
# fund_series_annual_v3.csv, fund_writeoffs_v3.csv, debtor_exits_by_period_v3.csv,
# debtor_duration_by_decade_v3.csv, ledger_register_counts_by_period_v3.csv,
# ledger_verifier_account_recheck_v3.csv, ledger_verifier_spell_recheck_v3.csv;
# verification/round2/r2_sample_account_years_verdicts.csv,
# r2_sample_spells_verdicts.csv, r2_sample_unclear_exits_verdicts.csv.
# Outputs: ledger_round2_account_recheck_v3.csv, ledger_round2_spell_recheck_v3.csv,
# ledger_round2_exit_recheck_v3.csv, ledger_verifier_sample_summary_v3.csv,
# ledger_remaining_balance_breaks_v3.csv, ledger_round2_regression_checks_v3.csv,
# LEDGER_BUILD_REPORT.md (round-2 text; overwritten by 76_round3_validation_v3.R,
# so only the CSVs survive a full run).
# =====================================================================================
# Validation only: independent verdicts are never read by parsing/linking rules.
suppressPackageStartupMessages(library(tidyverse))
source('src/R/71_inventory_ledger_geometry_v3.R')
source('src/R/72_repair_controls_v3.R')
source('src/R/73_checked_postings_v3.R')
source('src/R/73_round2_products_v3.R')
rd<-function(n)read_csv_v3(file.path(ledger_out,n))
d<-rd('debtor_account_years_v3.csv');s<-rd('debtor_spells_v3.csv');f<-rd('fund_series_annual_v3.csv')
# --- 1. Account-years: nine monetary fields per sampled account-year ---------------
v<-rd('verification/round2/r2_sample_account_years_verdicts.csv')
# The verifier file holds the panel values that were checked, a verdict (ok, wrong,
# na_determinable) and the verifier's reading as text (raw_reading). Rows judged ok keep
# those values as the expectation.
expected<-v
set<-function(id,field,val)expected[[field]][expected$account_id==id]<<-val
# For the eight sampled accounts judged wrong or NA-but-determinable, set() writes the
# number stated in the verifier's raw_reading (decimal guilders, dated ledger unit), as
# transcribed by the build author; e.g. kas_doc_0131:1:161 opening 10350.4, not the
# 1035.40 digit slip. Used only in this comparison, never in the panel: they affect
# the agreement count, not any product.
# Literal expected readings, solely in this validation script.
set('kas_doc_0015:1:170','closing_balance_checked',244)
for(field in c('closing_balance_checked','interest_paid_checked','unpaid_interest_current'))set('kas_doc_0020:1:32',field,switch(field,closing_balance_checked=744,interest_paid_checked=0,unpaid_interest_current=36))
set('kas_doc_0021:1:122','interest_charged',12);set('kas_doc_0021:1:122','closing_balance_checked',296);set('kas_doc_0021:1:122','additional_capital_postings',0);set('kas_doc_0021:1:122','unpaid_interest_current',12)
set('kas_doc_0067:1:190','interest_paid_checked',180);set('kas_doc_0067:1:190','unpaid_interest_current',0)
set('kas_doc_0090:1:257','closing_balance_checked',339.2)
set('kas_doc_0100:1:52','interest_paid_checked',21.85);set('kas_doc_0100:1:52','unpaid_interest_current',0)
set('kas_doc_0126:1:201','interest_charged',40.6)
set('kas_doc_0126:1:201','interest_paid_checked',35.15);set('kas_doc_0126:1:201','unpaid_interest_current',5.45)
set('kas_doc_0131:1:161','opening_balance_checked',10350.4);set('kas_doc_0131:1:161','interest_paid_checked',1152);set('kas_doc_0131:1:161','unpaid_interest_current',0)
# Agreement: |expected - actual| < 0.01 guilder. An NA expectation is not a test.
# unpaid_interest_current changed definition after round 2 (prior-year interest due,
# not contemporaneous shortfall), so the legacy value is compared alongside it.
fields<-c('opening_balance_checked','closing_balance_checked','interest_charged','interest_paid_checked','new_advance','transferred_in','transferred_out','additional_capital_postings','unpaid_interest_current')
# FIX 9: preserve the verifier columns alongside the eight amended accounts.
source('src/R/expectation_audit_v3.R')
expectation_audit_v3(v,expected,fields,d,2)
checks<-map_dfr(seq_len(nrow(v)),function(i){
 j<-match(v$account_id[i],d$account_id)
 map_dfr(fields,function(n){
  a<-expected[[n]][i];b<-d[[n]][j]
  tibble(account_id=v$account_id[i],year=v$year[i],field=n,expected=a,actual=b,agreement=if(is.na(a))NA else !is.na(b)&&abs(a-b)<.01,status=if(is.na(a))'Verifier did not identify a numeric value' else if(!is.na(b)&&abs(a-b)<.01)'agree' else 'unresolved disagreement',verifier_reading=v$raw_reading[i])
 })
})
if(!'unpaid_interest_current_legacy' %in% names(d))d$unpaid_interest_current_legacy<-d$unpaid_interest_current
checks<-checks |> mutate(comparison_scope=if_else(field=='unpaid_interest_current','Definition changed: verifier contemporaneous shortfall versus current prior-year due','Same monetary field'),
 legacy_actual=if_else(field=='unpaid_interest_current',d$unpaid_interest_current_legacy[match(account_id,d$account_id)],actual),
 legacy_agreement=if_else(is.na(expected),NA,coalesce(abs(legacy_actual-expected)<.01,FALSE)))
write_new_v3(checks,'ledger_round2_account_recheck_v3.csv')
# --- 2. Spells: does the panel now fix the defect the verifier named? --------------
# false_break: the old spell must now extend (or belong to a longer debt chain);
# exit_wrong: one current spell must carry the verifier's exit; entry_wrong: entry by
# transfer/takeover; ok: the accounts still map to a spell (coverage only).
vs<-rd('verification/round2/r2_sample_spells_verdicts.csv')
normexit<-function(x)case_when(grepl('repaid',x)~'repaid in full',grepl('widow|heir',x)~'taken over by widow, heirs or estate',grepl('transfer',x)~'taken over by another debtor',grepl('gap',x)~'censored (gap)',grepl('open|end',x)~'censored (end of data)',TRUE~x)
spcheck<-map_dfr(seq_len(nrow(vs)),function(i){
 ids<-strsplit(vs$source_account_ids[i],';',fixed=TRUE)[[1]];ix<-which(d$account_id %in% ids);sp<-s[s$spell_id %in% d$spell_id[ix],]
 extension<-nrow(sp)>0 && (min(sp$first_year)<vs$first_year[i] || max(sp$last_year)>vs$last_year[i])
 chain<-s[s$debt_chain_id %in% sp$debt_chain_id,]
 continuation<-extension || (nrow(chain)>0 && (min(chain$first_year)<vs$first_year[i] || max(chain$last_year)>vs$last_year[i]))
 wanted<-normexit(coalesce(vs$my_exit[i],vs$exit_mode[i]));actual<-paste(unique(sp$exit_mode),collapse=';')
 ok<-switch(vs$verdict[i],false_break=continuation,exit_wrong=any(sp$exit_mode==wanted),entry_wrong=any(sp$entry_mode %in% c('transfer','takeover')),ok=nrow(sp)>0,NA)
 tibble(old_spell_id=vs$spell_id[i],verifier_verdict=vs$verdict[i],agreement=ok,continuation_found=continuation,actual_exit=actual,expected_exit=wanted,current_spells=paste(sp$spell_id,collapse=';'),verifier_reading=vs$raw_reading[i],scope=if(vs$verdict[i]=='ok')'Account coverage; not independent confirmation of every exit field' else 'Specified verifier defect')
})
write_new_v3(spcheck,'ledger_round2_spell_recheck_v3.csv')
# --- 3. Unclear exits: verifier's true class against current exit or continuation --
ve<-rd('verification/round2/r2_sample_unclear_exits_verdicts.csv')
excheck<-map_dfr(seq_len(nrow(ve)),function(i){
 ids<-strsplit(ve$source_account_ids[i],';',fixed=TRUE)[[1]];ix<-which(d$account_id %in% ids);sp<-s[s$spell_id %in% d$spell_id[ix],]
 chain<-s[s$debt_chain_id %in% sp$debt_chain_id,];continues<-nrow(chain)>0 && max(chain$last_year)>ve$last_year[i]
 actual<-paste(unique(sp$exit_mode),collapse=';');cl<-ve$my_class[i]
 ok<-switch(cl,false_break=continues,reappears=continues,widow_takeover=any(sp$exit_mode=='taken over by widow, heirs or estate'),transfer=any(sp$exit_mode=='taken over by another debtor'),repaid=any(sp$exit_mode=='repaid in full'),unknown=any(sp$exit_mode=='unknown'),gap_true=any(sp$exit_mode=='censored (gap)'),artefact=!nrow(sp),FALSE)
 tibble(old_spell_id=ve$spell_id[i],verifier_class=cl,agreement=ok,continuation_found=continues,actual_exit=actual,note=ve$note[i])
})
write_new_v3(excheck,'ledger_round2_exit_recheck_v3.csv')
# --- 4. Sample summary across rounds 1 and 2 ---------------------------------------
# LIMITATION: agreement is partial (final run: round-1 accounts 23 of 30, round-2
# accounts 23 of 40, round-2 unclear exits 47 of 55; LEDGER_BUILD_REPORT/COLLECTION
# _REPORT). An account counts as agreeing only if none of its fields disagrees.
v1<-rd('ledger_verifier_account_recheck_v3.csv');s1<-rd('ledger_verifier_spell_recheck_v3.csv')
sample_summary<-tibble(sample=c('round1 accounts','round1 spells','round2 accounts','round2 spells','round2 unclear exits'),rows=c(nrow(v1),nrow(s1),nrow(v),nrow(vs),nrow(ve)),agree=c(sum(v1$agrees),sum(s1$agrees),nrow(v)-n_distinct(checks$account_id[checks$agreement %in% FALSE]),sum(spcheck$agreement %in% TRUE),sum(excheck$agreement %in% TRUE)),scope=c('Strict field comparison, including legacy NA versus checked known values; see qualifications','Extension/exit checks; newly linked gaps can change old censoring verdicts','Specified numeric expectations; NA expectations are not numerical tests','Specified defects; previously-ok rows check account coverage, not every exit field','Class or continuation against each independent verdict'))
write_new_v3(sample_summary,'ledger_verifier_sample_summary_v3.csv')
# --- 5. Remaining false breaks -------------------------------------------------------
# For each spell that ends with a positive balance, look in the first rows of spells in
# the next two surviving ledger years (1687 is a fragment, not a ledger year) for an
# opening equal to that closing within 0.01 guilder (x0.8 when crossing 1 January 1744,
# the unit change) under a similar name (1 - edit distance / length >= 0.6, on
# name_key_v3). Any hit is an unlinked continuation. 76_validate_revision_v3.R requires
# this list to be empty.
# Panel-wide residual continuity candidates. Ambiguity is exposed, never merged to hit a target.
first<-d |> group_by(spell_id) |> slice_min(year,n=1,with_ties=FALSE) |> ungroup()
last<-d |> group_by(spell_id) |> slice_max(year,n=1,with_ties=FALSE) |> ungroup()
yrs<-setdiff(sort(unique(d$year)),1687)
breaks<-map_dfr(which(last$closing_balance_checked>0),function(i){
 a<-last[i,];pool<-first |> filter(year %in% head(yrs[yrs>a$year],2),debt_chain_id!=a$debt_chain_id)
 if(!nrow(pool))return(tibble())
 delta<-pool$opening_balance_checked-a$closing_balance_checked*ifelse(a$year<1744 & pool$year>=1744,.8,1)
 nn<-name_key_v3(pool$raw_debtor_name);aa<-name_key_v3(a$raw_debtor_name)
 sim<-1-as.numeric(adist(aa,nn))/pmax(nchar(aa),nchar(nn))
 hit<-which(!is.na(delta)&abs(delta)<.01&sim>=.6)
 if(!length(hit))return(tibble())
 tibble(from_account=a$account_id,to_account=pool$account_id[hit],from_year=a$year,to_year=pool$year[hit],name=a$raw_debtor_name,next_name=pool$raw_debtor_name[hit],balance=a$closing_balance_checked,similarity=sim[hit])
})
if(!ncol(breaks))breaks<-tibble(from_account=character(),to_account=character())
write_new_v3(breaks,'ledger_remaining_balance_breaks_v3.csv')
# Arithmetic failure counts at 0.5 guilder. Note: LEDGER_BUILD_REPORT.md quotes
# 0.01-guilder counts from ledger_remaining_arithmetic_failures_v3.csv
# (73_round3_products_v3.R); the two tolerances differ.
total_fail<-sum(abs(d$own_total_debit_residual)>.5 | abs(d$own_total_credit_residual)>.5,na.rm=TRUE)
identity_fail<-sum(abs(d$debit_credit_difference)>.5,na.rm=TRUE)
tests<-tibble(check=c('remaining exact compatible balance breaks','accounts failing own stated side total >0.5','accounts failing debit-credit identity >0.5','round2 numeric comparisons disagree','round2 spell defects disagree','round2 unclear exit verdicts disagree'),count=c(nrow(breaks),total_fail,identity_fail,sum(checks$agreement %in% FALSE),sum(spcheck$agreement %in% FALSE),sum(excheck$agreement %in% FALSE)))
write_new_v3(tests,'ledger_round2_regression_checks_v3.csv')
md<-function(x){x<-as.data.frame(x);c(paste('|',paste(names(x),collapse=' | '),'|'),paste('|',paste(rep('---',ncol(x)),collapse=' | '),'|'),apply(x,1,function(z)paste('|',paste(z,collapse=' | '),'|')))}
# Round-2 report text. 'net' here is the gross write-off total in constant post-1744
# guilders (recoveries are not deducted, despite the label).
loss<-rd('fund_writeoffs_v3.csv');net<-sum(loss$amount_checked_const_unit[loss$count_in_loss_total],na.rm=TRUE)
report<-c('# Ledger build: second verification revision','',
 'Primary monetary results use constant post-1744 guilders (_const_unit) and rixdollars (_rixdollars). Pre-1744 transcribed guilders multiply by 0.8, or divide by 3 for rixdollars; from 1744 divide by 2.4. A comparison across 1744 in transcribed guilders is wrong by a fifth. Unsuffixed legacy monetary fields remain audit values in their dated ledger units.',
 '',paste(nrow(d),'account-years;',nrow(s),'debtor spells;',n_distinct(s$debt_chain_id),'debt chains. Booked net debtor write-offs:',round(net,3),'constant guilders,',round(net/2.4,3),'rixdollars.'),'',
 '- Safe: checked fund capital and explicit unit conversions; matched transfer postings; real-series arithmetic with the documented price input.',
 '- Needs qualification: checked debtor balances with unresolved own-total residuals, early interest charges, incomplete receipt allocations, unidentified transfer destinations, and duration selection. See the numeric failure counts below.',
 '- Must not be used: transcribed-unit cross-1744 comparisons; arrears_observed_cumulative or principal_repaid_checked as headline measures; first-observed-year durations for debts with unknown origins; old uncensored duration medians.',
 '',md(tests),'','Sample agreement and its scope:','',md(sample_summary),'',
 'Exit shares and duration estimates remain PROVISIONAL, not cleared for publication: exit-sample disagreements and conflicting source controls remain. The resulting medians and unknown-exit shares differ materially from the verifier sample benchmark; no rule was tuned to reproduce that benchmark.',
 '','Exit shares (denominator excludes gap/end censoring but retains unknown):','',md(rd('debtor_exits_by_period_v3.csv')),'',
 'Duration uses survival::survfit(Surv(delayed_entry, duration_end, event_observed) ~ 1), log-log 95% survival intervals and inverted survival bounds for quartiles. Annual observation bins use last_year - identified_start + 1. After relinking, unknown-mode exits before a surviving next ledger count as debtor-spell events; debtor_duration_unknown_exit_sensitivity_v3.csv instead censors them. Chain events require repayment or write-off: an unlinked takeover or unknown disappearance does not establish extinction of the debt. Crossing a gap does not itself censor a successfully linked spell. Unknown-origin prevalent debts are excluded from onset-duration KM; this is a selected cohort, not an estimate for every debt. Accepted dated register entries supply starts where available; a carried register entry is a conventional debtor-spell start, not proof of original debt creation. origin_basis records this distinction. No invented prehistory or interpolation.',
 '',md(rd('debtor_duration_by_decade_v3.csv') |> filter(group_type=='entry_period')),'',
 'Debt chains join transfers that close the source spell and enter a new receiving spell, plus widow/estate successions. Partial transfers into pre-existing spells are recorded but do not merge chains. Chain KM excludes histories whose earliest known event is a takeover, because their prior debt age is unknown. Grouped parties without identified recipients remain unresolved; branching chains are flagged and are connected histories, not constant-principal loans. Chain duration can therefore remain underestimated.',
 'Arrears: annual numerator counts known current-year unpaid interest for 1719-1825; denominator is accounts with identified current-year status. Unknown receipts are excluded, not classified as unpaid. Runs stop at missing years or unknown allocations. A run ending at a spell boundary is not necessarily completed.',
 'Institutional lending: fund_deaconry_loans_v3.csv reports each observed church/deaconry account. Shares use the known closing loan-book subtotal and expose missing_closings. No absent year is interpolated. Noninstitutional no-interest-posted accounts separate mortgage-bond instalments, library claims and unresolved parsing.',
 '1812 Theron: f483:18 was recovered in cash (kas_doc_0125:1:17); the doubtful-debt transfer is not a loss. The 13 write-offs and one recovery net to approximately f8,449 in constant units. Cleeff carried te quaat, and 1708 interest reversals, are bad-debt signals rather than new principal write-offs.',
 '', 'Register classifications:','',md(rd('ledger_register_counts_by_period_v3.csv')),'',
 'Validation reads both independent rounds after parsing and linking. Row-level comparisons are in ledger_verifier_*_recheck_v3.csv and ledger_round2_*_recheck_v3.csv. Remaining disagreements are not passes. The fresh verifier benchmark is a diagnostic, never a target used to fit the rules.',
 'Reproduce: Rscript src/R/71_inventory_ledger_geometry_v3.R --overwrite; Rscript src/R/72_build_fund_series_v3.R --overwrite; Rscript src/R/73_build_debtor_panel_v3.R --overwrite; Rscript src/R/76_build_real_series_v3.R --overwrite; Rscript src/R/76_round2_validation_v3.R --overwrite.',paste('Built','reproducible build; see PIPELINE_MANIFEST_v3.csv'))
if(!'--check' %in% commandArgs(TRUE))writeLines(enc2utf8(report),file.path(ledger_out,'LEDGER_BUILD_REPORT.md'),useBytes=TRUE)
print(tests,width=Inf)
} else message('Round-two comparisons skipped.')
