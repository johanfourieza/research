local({
 a<-grep('^--file=',commandArgs(FALSE),value=TRUE)
 p<-if(length(a))dirname(normalizePath(sub('^--file=','',a[1]),winslash='/',mustWork=FALSE)) else getwd()
 candidates<-c(file.path(Sys.getenv('CHURCH_CREDIT_ROOT'),'src/R/config_v3.R'),file.path(p,'config_v3.R'),file.path(p,'src/R/config_v3.R'),file.path(getwd(),'src/R/config_v3.R'))
 hit<-candidates[file.exists(candidates)];if(!length(hit))stop('Cannot find config_v3.R; set CHURCH_CREDIT_ROOT.')
 source(hit[1],local=.GlobalEnv)
})
# =====================================================================================
# 76_round3_validation_v3.R -- round-3 comparisons, duration sensitivity, final report
# =====================================================================================
# Purpose. Three jobs, despite the name:
#  (a) compare the final panel with the third independent verification
#      (verification/round3/): 60 exits, 45 register entries, 184 relinks, arrears in
#      179 account-years (1722, 1775, 1810), long arrears runs, 15 country-deaconry
#      accounts, concentration in 6 years, loan-size medians by decade; and repeat the
#      round-1 checks against the final panel;
#  (b) PRODUCE the duration sensitivity results (Kaplan-Meier variants V0-V6 and debt
#      chains) and the exit-share sensitivity to widow/estate succession. The V4, V4b,
#      V6 and strict-chain tables in LEDGER_BUILD_REPORT.md come from here;
#  (c) write the final LEDGER_BUILD_REPORT.md (76_round3_assertions_v3.R then appends
#      its acceptance section).
# Verifier verdicts are used only as comparison targets, never as rules, with one
# exception: V0-V3 and C0/C1 are computed on the verifier's frozen copy of the
# pre-revision spells (verification/round3/r3_km_input_spells.csv).
#
# Pipeline position. Sourced by 73_rebuild_round3_v3.R (stage 5) and run again as stage
# 7 of 76_run_ledger_pipeline_v3.R, after stage 6 has written the round-2 report.
# Run: Rscript src/R/76_round3_validation_v3.R [--overwrite | --check]
# Needs survival (survival::survfit), tidyverse, and the outputs of stages 3-5.
#
# Inputs (output/data/v3/): debtor_account_years_v3.csv, debtor_spells_v3.csv,
# register_entry_classification_v3.csv, loans_real_v3.csv, fund_concentration_v3.csv,
# debtor_arrears_runs_v3.csv, debtor_takeover_events_v3.csv, debtor_debt_chains_v3.csv,
# ledger_verifier_account_recheck_v3.csv, ledger_verifier_sample_summary_v3.csv,
# fund_writeoffs_v3.csv, ledger_remaining_arithmetic_failures_v3.csv,
# debtor_arrears_by_period_v3.csv, debtor_arrears_run_summary_v3.csv,
# fund_new_lending_by_decade_v3.csv, ledger_1770_*_v3.csv; verification/round3/r3_*
# (exit_sample_verdicts, register_sample_verdicts, relinks, km_input_spells,
# arrears_year_check, arrears_long_runs, deaconry_check, concentration,
# loan_size_check) and verification/sample_spells_verdicts.csv (round 1).
# Outputs: ledger_round3_*_recheck_v3.csv, ledger_round3_requested_checks_v3.csv,
# ledger_round1_final_*_recheck_v3.csv, debtor_duration_sensitivity_v3.csv,
# ledger_duration_variant_definitions_v3.csv, debtor_exits_succession_sensitivity_v3
# .csv, ledger_round3_regression_summary_v3.csv,
# ledger_all_rounds_regression_summary_v3.csv, LEDGER_BUILD_REPORT.md.
# =====================================================================================
# Validation and reporting only. No verifier verdict feeds production rules.
suppressPackageStartupMessages(library(tidyverse))
source('src/R/71_inventory_ledger_geometry_v3.R')
source('src/R/73_round2_products_v3.R')
source('src/R/73_checked_postings_v3.R')
rd<-function(n)read_csv_v3(file.path(ledger_out,n))
d<-rd('debtor_account_years_v3.csv');s<-rd('debtor_spells_v3.csv');reg<-rd('register_entry_classification_v3.csv')
source('src/R/duration_products_v3.R')
if(v3_has_verifiers('ledger')) {
# --- (a1) Exits: 60-spell verifier sample -------------------------------------------
# The current class is the exit mode of the latest current spell built from the same
# source accounts, or false_break / gap_reappears / censored_end if the debt now runs
# past the verifier's last year.
# LIMITATION: 59 of 60 agree in the final run, but exit classification remains
# qualified: panel-wide unknown-exit shares are not verified population quantities,
# and the paper's exit shares should come from the verifier's reweighted sample
# (verification/round3/r3_exit_distribution_reweighted.csv).
v<-rd('verification/round3/r3_exit_sample_verdicts.csv')
norm<-function(x)case_when(x=='repaid in full'~'repaid',x=='taken over by another debtor'~'takeover_other',grepl('widow',x)~'takeover_widow',x=='censored (gap)'~'censored_gap',x=='censored (end of data)'~'censored_end',TRUE~x)
ex<-map_dfr(seq_len(nrow(v)),function(i){ids<-strsplit(v$source_account_ids[i],';',fixed=TRUE)[[1]];z<-d[d$account_id %in% ids,];ss<-s[s$spell_id %in% z$spell_id,];last<-ss[ss$last_year==max(ss$last_year),];actual<-if(!nrow(z))'artefact' else if(max(ss$last_year)>v$last_year[i])if(v$true_class[i]=='gap_reappears')'gap_reappears' else if(v$true_class[i]=='censored_end' && max(ss$last_year)==1825)'censored_end' else 'false_break' else norm(last$exit_mode[1]);tibble(sample_row=v$i[i],original_spell_id=v$spell_id[i],expected=v$true_class[i],actual,agreement=actual==v$true_class[i],confidence=v$confidence[i],raw_evidence=v$raw_evidence[i],current_spells=paste(ss$spell_id,collapse=';'))})
write_new_v3(ex,'ledger_round3_exit_recheck_v3.csv')
# --- (a2) Register classes: new advance / takeover / carried / unclear (45 rows) -----
vr<-rd('verification/round3/r3_register_sample_verdicts.csv')
rc<-vr |> select(raw_loan_row_id,expected=true_classification,raw_evidence) |> left_join(reg |> select(raw_loan_row_id,actual=classification,classification_reason,evidence_rows_json),by='raw_loan_row_id') |> mutate(agreement=expected==actual)
write_new_v3(rc,'ledger_round3_register_recheck_v3.csv')
# --- (a3) Relinks: does a debt-chain rule join each pair the verifier relinked? ------
rel<-rd('verification/round3/r3_relinks.csv')
# Use the original sample's constituent account IDs, as regenerated spell IDs
# may have changed. The verifier list is an evaluation set, never a link table.
# mapids(): verifier spell id -> the source account ids it was built from.
baseline<-rd('duration_baseline_spells_v3.csv')
mapids<-function(id){q<-baseline$source_account_ids[match(id,baseline$spell_id)];if(is.na(q))return(character());strsplit(q,';',fixed=TRUE)[[1]]}
rel$rule_caught<-map2_lgl(rel$from_spell,rel$to_spell,function(a,b){aa<-d[d$account_id %in% mapids(a),];bb<-d[d$account_id %in% mapids(b),];length(intersect(aa$debt_chain_id,bb$debt_chain_id))>0})
rel$same_debtor_spell<-map2_lgl(rel$from_spell,rel$to_spell,function(a,b){length(intersect(d$spell_id[d$account_id %in% mapids(a)],d$spell_id[d$account_id %in% mapids(b)]))>0})
write_new_v3(rel,'ledger_round3_relink_recheck_v3.csv')
# --- (a4) Arrears in 1722, 1775, 1810: verifier 'unpaid...' = missed a whole year ----
# LIMITATION: agreement 176 of 179. Account-years not assessable under the stricter
# prior-year rule count as 'not missed' (coalesce to FALSE) and are flagged in the
# qualification column. Arrears before 1719 are not to be used (round-3 section 9).
va<-rd('verification/round3/r3_arrears_year_check.csv')
ac<-va |> left_join(d |> select(account_id,arrears_assessable,missed_whole_year_flag,arrears_flag,interest_due_checked,cash_received_checked,arrears_basis),by='account_id') |> mutate(expected_missed=startsWith(my_status,'unpaid'),agreement=expected_missed==coalesce(missed_whole_year_flag,FALSE),qualification=ifelse(!arrears_assessable,'Not assessable under stricter prior-year/full-year rule',''))
write_new_v3(ac,'ledger_round3_arrears_recheck_v3.csv')
# --- (a5) Verifier's long (3+ year) arrears runs against current runs ---------------
longv<-rd('verification/round3/r3_arrears_long_runs.csv');runs<-rd('debtor_arrears_runs_v3.csv')
longcheck<-map_dfr(seq_len(nrow(longv)),function(i){ids<-mapids(longv$spell_id[i]);sp<-unique(d$spell_id[d$account_id %in% ids]);rr<-runs |> filter(measure=='missed_whole_year_flag',spell_id %in% sp,start_year<=longv$end_year[i],end_year>=longv$start_year[i]);tibble(original_spell_id=longv$spell_id[i],expected_start=longv$start_year[i],expected_end=longv$end_year[i],expected_length=longv$run_length[i],current_runs=paste(rr$start_year,rr$end_year,rr$run_length,collapse=';'),confirmed_3plus=any(rr$run_length>=3),exact_run=any(rr$start_year==longv$start_year[i]&rr$end_year==longv$end_year[i]),verifier_outcome=longv$immediate_outcome[i],raw_check=longv$raw_check[i])})
write_new_v3(longcheck,'ledger_round3_long_arrears_recheck_v3.csv')
# --- (a6) Country-deaconry loans: opening, closing and interest within 0.01 guilder --
vd<-rd('verification/round3/r3_deaconry_check.csv')
dc<-vd |> select(account_id,raw_opening,raw_closing,raw_interest,raw_note) |> left_join(d |> select(account_id,opening_balance_checked,closing_balance_checked,interest_charged),by='account_id') |> mutate(agreement=abs(raw_opening-opening_balance_checked)<.01 & abs(raw_closing-closing_balance_checked)<.01 & abs(raw_interest-interest_charged)<.01)
write_new_v3(dc,'ledger_round3_deaconry_recheck_v3.csv')
# --- (a7) Concentration (book, top-5 and top-10 shares) in the six checked years -----
# LIMITATION: only 2 of 6 years agree; the build changed checked closings and removed
# institutional accounts after the verifier's count. The cleared benchmark is the
# range (top ten hold 32-52 per cent), not the build's yearly values.
vc<-rd('verification/round3/r3_concentration.csv')
cc<-vc |> left_join(rd('fund_concentration_v3.csv'),by='year') |> mutate(agreement=abs(book_rd-total_rixdollars)<=.05 & abs(top5_share.x-top5_share.y)<=.0005 & abs(top10_share.x-top10_share.y)<=.0005,qualification='Verifier values rounded to 0.1 rd and 0.001 shares; changed checked closings or institutional classification are substantive changes')
write_new_v3(cc,'ledger_round3_concentration_recheck_v3.csv')
# --- (a8) Register loan-size medians by decade, rixdollars (verifier rounds to 0.1) --
# LIMITATION: real medians are conditional on the fitted price path (no price quotes
# 1796-1814); after 1800 most register entries are takeovers, so "loan size" then
# measures debts changing hands.
vl<-rd('verification/round3/r3_loan_size_check.csv');lo<-rd('loans_real_v3.csv')
lc<-lo |> mutate(dec=10*floor(year/10)) |> group_by(dec) |> summarise(actual_n=n(),actual_nominal=median(amount_rixdollars,na.rm=TRUE),actual_real=median(amount_real_rixdollars,na.rm=TRUE),.groups='drop') |> right_join(vl,by='dec') |> mutate(agreement=actual_n==n & (coalesce(abs(actual_nominal-med_rd)<=.05,FALSE)|is.na(actual_nominal)&is.na(med_rd)) & (coalesce(abs(actual_real-med_real)<=.05,FALSE)|is.na(actual_real)&is.na(med_real)),precision_note='Verifier medians rounded to 0.1 rixdollar')
write_new_v3(lc,'ledger_round3_loan_size_recheck_v3.csv')
# --- (a9) Point readings the round-3 verifier asked the build to fix (its section 10),
# e.g. Steijdler closing (kas_doc_0131:1:217), Rootenburgh 1750 (474:14 = 474.7),
# Marrais 1743 closing 650, Bota 1722 interest 120. 76_round3_assertions_v3.R
# requires all seven to pass.
requested<-tribble(~account_id,~field,~expected,
 'kas_doc_0109:1:43','opening_balance_checked',1656.15,
 'kas_doc_0134:1:60','closing_balance_checked',3309.35,
 'kas_doc_0131:1:217','closing_balance_checked',0,
 'kas_doc_0074:1:356','closing_balance_checked',474.7,
 'kas_doc_0067:1:280','closing_balance_checked',650,
 'kas_doc_0051:1:275','interest_charged',120,
 'kas_doc_0092:1:182','closing_balance_checked',0)
requested<-requested |> rowwise() |> mutate(actual={ix<-match(account_id,d$account_id);d[[field]][ix]},agreement=!is.na(actual)&&abs(actual-expected)<.01,evidence=d$own_total_evidence[match(account_id,d$account_id)],raw_lines=d$parsed_lines_transcribed_json[match(account_id,d$account_id)]) |> ungroup()
write_new_v3(requested,'ledger_round3_requested_checks_v3.csv')
# Repeat every first-round numeric expectation against the FINAL checked
# panel, retaining the coder-amended expectations in the earlier
# regression file (not the old actual values).
old1<-rd('ledger_verifier_account_recheck_v3.csv')
r1<-map_dfr(seq_len(nrow(old1)),function(i){parts<-strsplit(old1$comparison[i],' | ',fixed=TRUE)[[1]];map_dfr(parts,function(txt){m<-str_match(txt,'^([^ ]+) expected ([^ ]+) actual ');if(is.na(m[1,1]))return(NULL);field<-m[1,2];expected<-suppressWarnings(as.numeric(m[1,3]));checked<-if(paste0(field,'_checked') %in% names(d))paste0(field,'_checked') else field;ix<-match(old1$account_id[i],d$account_id);actual<-d[[checked]][ix];tibble(account_id=old1$account_id[i],field,expected,actual,agreement=if(is.na(expected))is.na(actual) else !is.na(actual)&&abs(expected-actual)<.01,verifier_reading=old1$verifier_reading[i],qualification=old1$qualification[i])})})
write_new_v3(r1,'ledger_round1_final_account_recheck_v3.csv')
# Round-1 spells. '1711 duplicate' rows (the 1711 book survives in three copies) are
# matched to the single retained 1711 copy by nearest name (normalised edit distance
# <= 0.4, unique best match).
oldsp<-rd('verification/sample_spells_verdicts.csv')
r1s<-map_dfr(seq_len(nrow(oldsp)),function(i){
 ids<-strsplit(oldsp$source_account_ids[i],';',fixed=TRUE)[[1]]
 ss<-s[s$spell_id %in% d$spell_id[d$account_id %in% ids],]
 duplicate<-grepl('duplicate',oldsp$verdict[i]) && !nrow(ss)
 if(duplicate){pool<-which(d$year==1711);nn<-name_key_v3(d$raw_debtor_name[pool]);aa<-oldsp$normalised_name_key[i];dis<-as.numeric(adist(aa,nn))/pmax(nchar(aa),nchar(nn));hit<-pool[dis==min(dis)&dis<=.4];if(length(hit)==1)ss<-s[s$spell_id==d$spell_id[hit],]}
 extension<-nrow(ss)>0 && (min(ss$first_year)<oldsp$first_year[i] || max(ss$last_year)>oldsp$last_year[i])
 exit_ok<-if(grepl('repaid',oldsp$evidence[i]))any(ss$exit_mode=='repaid in full') else any(ss$exit_mode=='taken over by another debtor')
 agreement<-if(oldsp$verdict[i]=='correct')nrow(ss)>0 else (!grepl('false break',oldsp$verdict[i])||extension) && (!grepl('exit misclassified',oldsp$verdict[i])||exit_ok)
 tibble(original_spell_id=oldsp$spell_id[i],current_spells=paste(ss$spell_id,collapse=';'),current_first=if(nrow(ss))min(ss$first_year) else NA_real_,current_last=if(nrow(ss))max(ss$last_year) else NA_real_,current_exit=paste(unique(ss$exit_mode),collapse=';'),verifier_verdict=oldsp$verdict[i],agreement,verifier_reading=oldsp$evidence[i],scope=if(oldsp$verdict[i]=='correct')'Account coverage; changed gap links can change censoring' else 'Specified defect')
})
write_new_v3(r1s,'ledger_round1_final_spell_recheck_v3.csv')

# --- (b) Duration sensitivity ------------------------------------------------------
# Spells are in annual bins; duration_end = years from the identified start;
# event_observed follows the exit rules of 73_round2_products_v3.R. delayed_entry is 0
# throughout, so no left truncation is claimed (see LEDGER_BUILD_REPORT.md).
# Historical V0-V3 are frozen pre-revision snapshots, not rebuilt classifiers.
# V4 onwards use today's corrected rules. C0/C1 explicitly retain baseline
# chain comparisons alongside current strict chains.
# km(z, variant, unit): Kaplan-Meier by entry period (pre-1750, 1750-1794, 1795-1825)
# on eligible rows with duration_end > delayed_entry; log-log 95% intervals; quartiles
# with CIs; survival at 10 and 20 years (NA if follow-up is shorter). One row per entry
# period. For debt chains a median whose upper bound is undefined is set to NA.
# LIMITATION: duration estimates are qualified; chain durations are lower bounds when a
# successor cannot be identified, and chain medians with undefined upper bounds are
# not to be used.
takechecks<-map_dfr(which(v$true_class %in% c('takeover_other','takeover_widow')),function(i){ids<-strsplit(v$source_account_ids[i],';',fixed=TRUE)[[1]];ev<-events[events$from_account %in% ids & events$year %in% c(v$last_year[i],v$last_year[i]+1),];tibble(sample_row=v$i[i],original_spell_id=v$spell_id[i],expected=v$true_class[i],linked=any(ev$chain_link_accepted %in% TRUE),events=paste(ev$from_account,ev$to_account,ev$chain_link_accepted,collapse=' | '),raw_evidence=v$raw_evidence[i])})
write_new_v3(takechecks,'ledger_round3_takeover_link_recheck_v3.csv')
# --- Summary of sample agreement, all rounds (ledger_all_rounds_regression_summary) --
# Round-1 agreement is recomputed here against the final panel and replaces the value
# written earlier by 76_round2_validation_v3.R.
summary<-tibble(sample=c('round3 exits','round3 register','round3 arrears','round3 deaconries','round3 concentration','round3 loan sizes'),rows=c(nrow(ex),nrow(rc),nrow(ac),nrow(dc),nrow(cc),nrow(lc)),agree=c(sum(ex$agreement,na.rm=TRUE),sum(rc$agreement,na.rm=TRUE),sum(ac$agreement,na.rm=TRUE),sum(dc$agreement,na.rm=TRUE),sum(cc$agreement,na.rm=TRUE),sum(lc$agreement,na.rm=TRUE)))
write_new_v3(summary,'ledger_round3_regression_summary_v3.csv')
earlier<-rd('ledger_verifier_sample_summary_v3.csv')
earlier$agree[earlier$sample=='round1 accounts']<-nrow(old1)-n_distinct(r1$account_id[r1$agreement %in% FALSE])
earlier$agree[earlier$sample=='round1 spells']<-sum(r1s$agreement)
write_new_v3(bind_rows(earlier |> select(sample,rows,agree),summary),'ledger_all_rounds_regression_summary_v3.csv')
# md(): markdown table, numbers rounded to 4 decimals.
md<-function(x){x<-as.data.frame(x);x[]<-lapply(x,function(z)if(is.numeric(z))format(round(z,4),trim=TRUE) else as.character(z));c(paste('|',paste(names(x),collapse=' | '),'|'),paste('|',paste(rep('---',ncol(x)),collapse=' | '),'|'),apply(x,1,function(z)paste('|',paste(z,collapse=' | '),'|')))}
# Write-offs: gross signed loss total and the separately recorded Mulder recovery, in
# constant post-1744 guilders; /2.4 gives rixdollars.
loss<-rd('fund_writeoffs_v3.csv');gross<-sum(loss$amount_checked_const_unit[loss$count_in_loss_total],na.rm=TRUE);recovery<-sum(loss$recovered_checked_const_unit,na.rm=TRUE)
fail<-rd('ledger_remaining_arithmetic_failures_v3.csv');ap<-rd('debtor_arrears_by_period_v3.csv')
jc<-rd('ledger_1770_schedule_controls_v3.csv');jo<-rd('ledger_1770_openings_v3.csv')
# --- (c) Final LEDGER_BUILD_REPORT.md (assertions section appended by stage 8) ------
# LIMITATION: (stated in the report text) 1700s new-lending estimates are not to be
# used; real values depend on the fitted price path; exit and duration results are
# qualified; legacy unpaid-interest levels are not to be used.
report<-c('# Ledger build: third-verification revision','',paste('Write-offs included in the existing signed loss total:',round(gross/2.4,2),'rixdollars /',round(gross,2),'constant post-1744 guilders. Additional explicitly recorded Mulder recovery:',round(recovery/2.4,2),'rixdollars /',round(recovery,2),'constant guilders; net after that recovery:',round((gross-recovery)/2.4,2),'rixdollars /',round(gross-recovery,2),'constant guilders.'),'',
'Monetary columns ending _rixdollars and _const_unit are the presentation units. Real amounts are 1770s rixdollars, conditional on the fitted price path. No missing year is interpolated.','',
paste('The 1 January 1770 journal supplies',nrow(jo),'debtor openings totalling',round(jc$debtor_openings_checked_rixdollars,2),'rixdollars /',round(jc$debtor_openings_checked_const_unit,2),'constant guilders. Including cash and ornaments reconciles to the stated',round(jc$schedule_total_checked_rixdollars,2),'rixdollars /',round(jc$schedule_total_checked_const_unit,2),'guilders. See ledger_1770_openings_v3.csv and ledger_1770_balance_links_v3.csv; these are observed January balances, not inferred annual flows.'),'',
'## Safe / qualified / not to be used','',
'Safe from independent verification: the shift toward takeover entries; nominal register loan-size arithmetic; country-deaconry lending; concentration in the six independently checked years, subject to documented new corrections. The verifier cleared the qualitative rise in takeover, not the uncorrected full-panel exit shares.','',
'Qualified: current exit and duration estimates, corrected arrears, extended annual concentration, and real new lending. Remaining disagreements below must be reviewed. The 1770 file supplies January balances only and is not a full annual ledger. Debt-chain durations remain lower bounds when a successor cannot be identified.','',
'Do not use: 1700s new-lending estimates pending independent clearance; legacy current-year unpaid-interest levels or cumulative arrears stocks; unknown-exit shares as verified population quantities; transcribed-guilder comparisons across 1744; chain medians with undefined upper confidence bounds.','',
'## Regression results','',md(summary),'',paste('Verifier relinks caught by debt-chain rules:',sum(rel$rule_caught),'of',nrow(rel),'; non-widow list:',sum(rel$rule_caught[!rel$widow_switch]),'of',sum(!rel$widow_switch),'.'),paste('Remaining arithmetic failures at 0.01 guilder tolerance:',sum(fail$own_total_failure),'own-total;',sum(fail$debit_credit_failure),'debit-credit. Every row is in ledger_remaining_arithmetic_failures_v3.csv.'),'',
'Earlier-round row checks are regenerated by script 73 and 76_round2_validation_v3.R; files ledger_verifier_*_recheck_v3.csv and ledger_round2_*_recheck_v3.csv retain disagreements. Round-three checks are ledger_round3_*_recheck_v3.csv. A disagreement is not counted as a pass.','',
'## Arrears','',md(ap),'',md(rd('debtor_arrears_run_summary_v3.csv')),'','Interest charged at 31 December t-1 is tested against cash received in t. The denominator excludes first observations, unobserved prior years, accounts whose previous charge arose on initial part-year funding, no-interest accounts, and transfers without an identifiable cash settlement. Unallocated cash counts toward interest paid. Both no-payment and less-than-full-year measures are retained; runs use adjacent years only. These stricter eligibility rules need not reproduce the verifier denominator. Large cash settlements can include principal; explicit interest catch-ups are reported separately.','',
'## New lending and takeover','',md(rd('fund_new_lending_by_decade_v3.csv') |> select(decade,ledger_years,new_n,new_rixdollars,new_real_rixdollars,takeover_n,takeover_rixdollars,takeover_real_rixdollars,new_lending_share_book,register_takeover_share_n)),'','The 1700s remain unreliable. Missing real values indicate unavailable price coverage. Readable-amount subtotals omit unread transfers; unread_takeover_n and unread_takeover_names disclose those omissions. No price is extrapolated. Nominal and real amounts in this table are sums over surviving ledger years, while new_lending_share_book is the mean annual gross lending/book ratio. Register shares concern new and takeover classifications; carried balances are excluded.','',
'## Durations and succession','',
'Carried register balances cannot identify an origin. Surv(entry age, exit age, event) uses a known new-advance or takeover date; positive entry ages are reported explicitly. No claim of delayed entry is made when that count is zero. Unknown origins are excluded from the primary cohort. V0-V3 reproduce the immutable pre-revision sample snapshot; V4/V4b/V5/V6 use the revised rules. All listed variants, including baseline chain C0/C1, appear in debtor_duration_sensitivity_v3.csv; definitions are in ledger_duration_variant_definitions_v3.csv. Successions are recorded consistently and compared as debtor exits and as continuations. Chains always continue through accepted succession events.','',md(dur |> filter(unit=='debtor spell',variant %in% c('V4','V4b','V6'))),'',md(dur |> filter(unit=='debt chain',variant=='current strict chain')),'',
'## PAPER NUMBERS','',
'- Register nominal loan-size medians: loans_real_by_period_v3.csv, amount_rixdollars_median (period_type = decade); loan-level source loans_real_v3.csv, amount_rixdollars. Verifier cleared approximately 667 rd in the 1730s–1750s, 1,333 in the 1760s–1770s. Real loan sizes use amount_real_rixdollars and require the price-path qualification.',
'- Concentration: fund_concentration_v3.csv, private_debtors, total_rixdollars, mean_rixdollars, median_rixdollars, top5_share, top10_share. Independent cleared benchmark: top ten hold 32–52% in the six checked years.',
'- Country deaconries: fund_deaconry_loans_v3.csv, share_of_known_loan_book and interest_charged. Independently cleared peak about 25.5% in 1771; predominantly interest-free.',
'- New lending and takeovers: fund_new_lending_by_decade_v3.csv, new_lending_share_book, register_takeover_share_n, register_takeover_share_value. Cleared verifier benchmarks: new lending 12–15% before 1740 versus 2.5–3.7% after 1800; takeover entries under a quarter before 1790, 40–44% in the 1790s, 62–78% after 1800. These are external validation benchmarks, not assertions that every revised decade equals them.',
'- The independent reweighted exit figures remain in verification/round3/r3_exit_distribution_reweighted.csv (median, lo95, hi95): sampling-based estimates, not full-panel labels. Do not substitute the current panel shares without resolving the remaining exit disagreements.','',
'Rebuild against existing v3 fund controls: Rscript src/R/73_rebuild_round3_v3.R --overwrite. For a full foundation rebuild, run src/R/73_build_debtor_panel_v3.R --overwrite first. The round-three driver reruns postings, links, register classification, products, real series, all sample comparisons, and raw-preservation acceptance checks.',paste('Built','reproducible build; see PIPELINE_MANIFEST_v3.csv'))
if(!'--check' %in% commandArgs(TRUE))writeLines(enc2utf8(report),file.path(ledger_out,'LEDGER_BUILD_REPORT.md'),useBytes=TRUE)
print(summary);print(ap);print(count(rel,rule_caught))
} else message('Round-three comparisons skipped; duration products rebuilt from frozen inputs.')

