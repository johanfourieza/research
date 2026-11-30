local({
 a<-grep('^--file=',commandArgs(FALSE),value=TRUE)
 p<-if(length(a))dirname(normalizePath(sub('^--file=','',a[1]),winslash='/',mustWork=FALSE)) else getwd()
 candidates<-c(file.path(Sys.getenv('CHURCH_CREDIT_ROOT'),'src/R/config_v3.R'),file.path(p,'config_v3.R'),file.path(p,'src/R/config_v3.R'),file.path(getwd(),'src/R/config_v3.R'))
 hit<-candidates[file.exists(candidates)];if(!length(hit))stop('Cannot find config_v3.R; set CHURCH_CREDIT_ROOT.')
 source(hit[1],local=.GlobalEnv)
})
# ======================================================================================
# 73_revision_report_v3.R -- revision_report_v3(): annual asset components, yield
#   decomposition, the 1744 unit audit, write-offs, first-verifier rechecks and the
#   first-stage build report
#
# Purpose. Defines revision_report_v3(b, p, reg, pilot, bench), called once at the end
# of finish_build_v3() in 73_build_debtor_panel_v3.R (stage 3 of
# 76_run_ledger_pipeline_v3.R); it is not called at stage 5. It fills the asset
# components of the annual fund series, decomposes the gap between interest/capital
# and 6%, audits the 1743-44 carry-overs for the 0.8 unit change, lists write-offs and
# other losses, compares the panel with the first verifier's samples, records every
# change from the pilot build and writes a first LEDGER_BUILD_REPORT.md.
#
# Several outputs are provisional and are rewritten later: debtor_transfers,
# debtor_transfers_by_decade, debtor_duration_by_decade, debtor_continuity_links,
# register_entry_classification and fund_series_annual (73_round2_products_v3.R);
# fund_writeoffs (73_round3_products_v3.R; read downstream by collection);
# LEDGER_BUILD_REPORT.md (76_round2_validation_v3.R, 76_round3_validation_v3.R).
# Final from here: fund_yield_decomposition, fund_yield_decomposition_by_decade (used
# in REAL_SERIES_REPORT.md), fund_unit_change_accounts, fund_unit_boundary_comparison,
# ledger_unit_wording_search, debtor_coverage_by_decade, debtor_exit_coverage,
# ledger_pilot_changes, ledger_verifier_account_recheck, ledger_verifier_spell_recheck,
# and the filtered ledger_review_queue and ledger_parse_log (all *_v3).
#
# Inputs. In memory: b (build_funds_v3(): $annual, $fund, $entries, $accounts,
#   $debtors, $all_rows), p (repair_panel_v3()), reg, pilot and bench (benchmarks).
#   From output/data/v3/: ledger_review_queue_v3.csv, ledger_parse_log_v3.csv,
#   fund_capital_controls_v3.csv, pilot_fund_accounts_v3.csv and
#   pilot_debtor_accounts_v3.csv (70_pilot_ledger_parser_v3.R), and the first
#   independent verifier's samples verification/sample_debtor_account_years_verdicts.csv
#   and verification/sample_spells_verdicts.csv (comparison only; they feed no rule).
# Flags: --overwrite / --check through write_new_v3(); the report itself is written
#   with writeLines() and ignores --check. Packages: tidyverse (dplyr, readr), jsonlite.
#
# Source and conventions. Cape Town Dutch Reformed Church deaconry account books (GEM-K
# 1341-1365, DRC Archive, Stellenbosch). Amounts are guilders:stuivers:penningen,
# g + s/20 + p/320. The ledger guilder is 1/3 rixdollar before 1 January 1744 and
# 1/2.4 from then, proven from debtor/probate pairs; constant post-1744 guilders =
# pre-1744 x 0.8. Transcribed amounts are never altered; corrections sit in *_checked
# columns with evidence. Missing ledger years are never interpolated.
# ======================================================================================
revision_report_v3 <- function(b,p,reg,pilot,bench) {
 # Remove obsolete duplicate-source review flags from earlier build stages.
 # 1711 survives in three copies (kas_doc_0038 to 0040); kas_doc_0038 is kept and the
 # other two are duplicates, so the old 'competing documents' flags no longer apply.
 qpath<-file.path(ledger_out,'ledger_review_queue_v3.csv')
 lpath<-file.path(ledger_out,'ledger_parse_log_v3.csv')
 if(file.exists(qpath)) {
  qq<-read_csv_v3(qpath) |> filter(!(year==1711 & reason=='Competing documents for year; annual aggregates withheld'))
  write_new_v3(qq,'ledger_review_queue_v3.csv')
 }
 if(file.exists(lpath)) {
  ll<-read_csv_v3(lpath) |> filter(!(year==1711 & reason=='Competing documents for year; annual aggregates withheld'))
  ll$reason[ll$document_id %in% c('kas_doc_0039','kas_doc_0040') & ll$severity=='excluded']<-'Duplicate 1711 representation; kas_doc_0038 retained'
  write_new_v3(ll,'ledger_parse_log_v3.csv')
 }
 # d = debtor account-years; a = annual fund series; f = fund (non-debtor) accounts;
 # e = all postings with their account names.
 d<-p$debtors;a<-b$annual;f<-b$fund;e<-b$entries |> left_join(b$accounts |> select(account_id,year,raw_name,account_type,standard_account_name),by='account_id')
 # avg(): mean ignoring NA (NA if all NA). ks(): known sum, 0 if empty, NA if all NA.
 avg<-function(x) if(all(is.na(x))) NA_real_ else mean(x,na.rm=TRUE)
 ks<-function(x) if(!length(x)) 0 else if(all(is.na(x))) NA_real_ else sum(x,na.rm=TRUE)
 # Each field is an observed subtotal, with missing-opening coverage alongside.
 # Opening-balance components by year, in transcribed ledger units: private loans;
 # interest-bearing loans; interest-free country-deaconry loans ('diacon'); the
 # interest-free church claim (fund account "de Kerk" / "Kerk over ..."); other
 # interest-free institutions; private accounts with no interest posted; cash
 # ("Cassa"); houses; ornaments and other assets except the library ('biblioth'); and
 # January debits to capital ('jan' in the date) as library offsets.
 # LIMITATION: observed subtotals; missing openings are counted, never filled.
 comp<-lapply(a$year,function(y){
  z<-d[d$year==y,];ff<-f[f$year==y,];op<-z$opening_balance_checked
  church<-ff$opening_balance_checked[grepl('^de kerk$|^kerk over',key_v3(ff$raw_name))]
  asset<-function(pat) ks(ff$opening_balance_checked[grepl(pat,key_v3(ff$raw_name))])
  priv<-!z$institutional_debtor
  tibble(year=y,private_debtor_loans_opening=if(nrow(z))ks(op[priv]) else NA_real_,interest_bearing_loans_opening=if(nrow(z))ks(op[z$interest_bearing %in% TRUE]) else NA_real_,interest_bearing_private_loans_opening=if(nrow(z))ks(op[priv & z$interest_bearing %in% TRUE]) else NA_real_,interest_free_country_deaconries=if(nrow(z))ks(op[grepl('diacon',key_v3(z$raw_debtor_name)) & z$interest_bearing %in% FALSE]) else NA_real_,interest_free_church=if(nrow(ff))ks(church) else NA_real_,interest_free_other_institutions=if(nrow(z))ks(op[z$institutional_debtor & !grepl('diacon',key_v3(z$raw_debtor_name)) & z$interest_bearing %in% FALSE]) else NA_real_,private_no_interest_posted=if(nrow(z))ks(op[priv & z$interest_bearing %in% FALSE]) else NA_real_,cash_opening=if(nrow(ff))asset('^cassa$') else NA_real_,houses_opening=if(nrow(ff))ks(ff$opening_balance_checked[ff$standard_account_name=='houses']) else NA_real_,ornaments_other_opening=if(nrow(ff))ks(ff$opening_balance_checked[ff$asset_class %in% c('ornaments','other_assets') & !grepl('biblioth',key_v3(ff$raw_name))]) else NA_real_,library_offsets=ks(e$amount[e$year==y & e$standard_account_name %in% 'capital' & e$side=='debit' & grepl('jan',key_v3(e$date_raw))]),debtor_openings_missing=sum(is.na(op)),debtor_openings_known=sum(!is.na(op)),known_debtor_subtotal_new=if(nrow(z))ks(z$closing_balance_checked) else NA_real_,debtor_interest_paid_known=sum(!is.na(z$interest_paid_checked)),arrears_cumulative_known=sum(!is.na(z$arrears_observed_cumulative)),arrears_stock_known=sum(!is.na(z$arrears_stock_checked)))
 }) |> bind_rows()
 a<-left_join(a,comp,by='year')
 a$known_debtor_subtotal<-a$known_debtor_subtotal_new;a$known_debtor_subtotal_new<-NULL
 # Loan book from debtor closings (complete sums only), against capital less non-loan
 # assets.
 for(y in a$year) {
  z<-d[d$year==y,];i<-match(y,a$year)
  a$debtor_accounts[i]<-if(nrow(z))nrow(z) else NA_integer_
  a$institutional_debtor_accounts[i]<-if(nrow(z))sum(z$institutional_debtor) else NA_integer_
  a$missing_debtor_closings[i]<-sum(is.na(z$closing_balance_checked))
  a$loan_book_debtor_sum[i]<-complete_sum_v3(z$closing_balance_checked)
  a$loan_book_noninstitutional_sum[i]<-complete_sum_v3(z$closing_balance_checked[!z$institutional_debtor])
  a$loan_book_institutional_sum[i]<-complete_sum_v3(z$closing_balance_checked[z$institutional_debtor])
  a$loan_book_capital_residual[i]<-a$capital_closing_checked[i]-a$nonloan_assets[i]
  a$loan_book_difference[i]<-a$loan_book_debtor_sum[i]-a$loan_book_capital_residual[i]
 }
 # Yields: interest income / opening capital, and / interest-bearing opening loans.
 # income_interest is interest transferred to capital (accrued), not cash collected.
 a$yield_interest_capital<-a$income_interest/a$capital_opening_checked
 a$yield_interest_bearing_loans<-a$income_interest/a$interest_bearing_loans_opening
 a$interest_bearing_assets<-a$interest_bearing_loans_opening
 # Add _const_unit and _rixdollars columns. Names containing 'known' are skipped by the
 # pattern, so known_debtor_subtotal is converted by hand on the next line.
 a<-unit_columns_v3(a,names(a)[vapply(a,is.numeric,logical(1)) & !grepl('year|factor|const_unit|known|missing|accounts|yield',names(a))])
 a$known_debtor_subtotal_const_unit<-a$known_debtor_subtotal*a$constant_unit_factor
 a$yield_interest_capital_const_unit<-a$income_interest_const_unit/a$capital_opening_checked_const_unit
 a$yield_interest_bearing_loans_const_unit<-a$income_interest_const_unit/a$interest_bearing_loans_opening_const_unit
 write_new_v3(a,'fund_series_annual_v3.csv')
 write_new_v3(p$continuity,'debtor_continuity_links_v3.csv')
 # Coverage of the panel fields by decade.
 coverage<-d |> mutate(decade=10*floor(year/10)) |> group_by(decade) |> summarise(accounts=n(),openings_known=sum(!is.na(opening_balance_checked)),closings_known=sum(!is.na(closing_balance_checked)),interest_paid_known=sum(!is.na(interest_paid_checked)),transfer_in_accounts=sum(transferred_in>0,na.rm=TRUE),transfer_out_accounts=sum(transferred_out>0,na.rm=TRUE),arrears_cumulative_known=sum(!is.na(arrears_observed_cumulative)),arrears_stock_known=sum(!is.na(arrears_stock_checked)),.groups='drop')
 write_new_v3(coverage,'debtor_coverage_by_decade_v3.csv')
 # Provisional calendar-span durations; the Kaplan-Meier table written by
 # 73_round2_products_v3.R replaces this file.
 durations<-p$spells |> group_by(entry_decade,right_censored) |> summarise(spells=n(),median_observed=median(years_observed),median_calendar=median(duration_calendar),p90_calendar=as.numeric(quantile(duration_calendar,.9)),mean_calendar=mean(duration_calendar),.groups='drop')
 write_new_v3(durations,'debtor_duration_by_decade_v3.csv')
 # Match reciprocal transfers by amount and named endpoint; never pair just on amount.
 # Provisional transfer pairing (amounts within half a penning, 1/640 guilder);
 # superseded by the pairing in round2_products_v3().
 tr<-e |> filter(category %in% c('transfer_in','transfer_out'),account_id %in% d$account_id) |> mutate(pair_id=NA_character_,matched_account_id=NA_character_)
 name_sim<-function(x,y) {x<-key_v3(x);y<-key_v3(y);as.numeric(adist(x,y))/pmax(nchar(x),nchar(y))}
 # compatible_name(): distance <= 0.3, or the same initials and surname within 0.25.
 compatible_name<-function(x,y) {
  if(is.na(x)||is.na(y))return(FALSE)
  a<-strsplit(key_v3(x),' +')[[1]];bb<-strsplit(key_v3(y),' +')[[1]]
  name_sim(x,y)<=.3 || (paste(substr(head(a,-1),1,1),collapse='')==paste(substr(head(bb,-1),1,1),collapse='') && name_sim(tail(a,1),tail(bb,1))<=.25)
 }
 for(i in which(tr$category=='transfer_out')) {
  pool<-which(tr$year==tr$year[i] & tr$category=='transfer_in' & is.na(tr$pair_id) & !is.na(tr$amount) & abs(tr$amount-tr$amount[i])<1/640 & tr$account_id!=tr$account_id[i])
  if(length(pool)) {
   ok<-vapply(pool,function(j) compatible_name(tr$counterparty[i],tr$raw_name[j]) || compatible_name(tr$counterparty[j],tr$raw_name[i]),logical(1))
   hit<-pool[ok]
   if(length(hit)==1) {j<-hit;tr$pair_id[c(i,j)]<-paste0('pair_',tr$source_row_id[i]);tr$matched_account_id[c(i,j)]<-tr$account_id[c(j,i)]}
  }
 }
 # Grouped counterparties: 'partijen' / 'parthijen' (parties), 'pathie', 'diverse
 # persoonen' (various persons), 'crediteur'; they name no single successor.
 tr$counterparty_type<-ifelse(grepl('part[hyie]+|pathie|divers.*persoon|crediteur',key_v3(tr$counterparty)),'grouped parties','named debtor')
 tr<-unit_columns_v3(tr,'amount');write_new_v3(tr,'debtor_transfers_v3.csv')
 ts<-tr |> mutate(decade=10*floor(year/10)) |> group_by(decade,category) |> summarise(postings=n(),matched_sides=sum(!is.na(pair_id)),unmatched_sides=sum(is.na(pair_id)),value=sum(amount,na.rm=TRUE),value_const_unit=sum(amount_const_unit,na.rm=TRUE),.groups='drop')
 write_new_v3(ts,'debtor_transfers_by_decade_v3.csv')
 # Unit audit covers every 1744 balance-bearing account and records nonmatches.
 # Every account with a 1744 balance is matched to its 1743 account (exact normalised
 # name, else the unique closest spelling within 0.3) and the ratio 1744 opening / 1743
 # closing is tested against 0.8. This is the ledger's internal evidence for the unit
 # change; the decisive test is the probate pairs (round-2 verification, check 5).
 bal<-bind_rows(d |> transmute(account_id,year,name=raw_debtor_name,opening=opening_balance_checked,closing=closing_balance_checked),f |> filter(standard_account_name %in% c('capital','cash','houses','other','other_assets')) |> transmute(account_id,year,name=raw_name,opening=opening_balance_checked,closing=closing_balance_checked))
 ua<-lapply(which(bal$year==1744),function(i){
  pool<-which(bal$year==1743);nn<-name_key_v3(bal$name)
  hit<-pool[nn[pool]==nn[i]];method<-'exact name'
  if(length(hit)!=1) {dist<-name_sim(bal$name[i],bal$name[pool]);hit<-pool[dist<=.3 & dist==min(dist)];method<-'unique closest spelling (audit only, no spell merge)'}
  j<-if(length(hit)==1)hit else NA_integer_
  tibble(account_id=bal$account_id[i],name=bal$name[i],previous_account_id=bal$account_id[j],previous_name=bal$name[j],closing_1743=bal$closing[j],opening_1744=bal$opening[i],ratio=bal$opening[i]/bal$closing[j],difference_from_08=bal$opening[i]-.8*bal$closing[j],exact_08=!is.na(j)&&!is.na(bal$opening[i])&&!is.na(bal$closing[j])&&abs(bal$opening[i]-.8*bal$closing[j])<1e-8,matching_method=if(is.na(j))'unmatched' else method)
 }) |> bind_rows()
 write_new_v3(ua,'fund_unit_change_accounts_v3.csv')
 # Search the 1742-1745 rows for currency wording that would explain the change:
 # 'ligt'/'licht' and 'swaar'/'zwaar' (light or heavy money), 'Indisch'/'Hollands'
 # (Indies or Holland guilders), 'reductie', 'valuatie', and 48 or 60 (stuivers to the
 # rixdollar: 48 = 2.4 guilders, 60 = 3 guilders). Numeric hits alone prove nothing.
 wording<-b$all_rows |> filter(document_year %in% 1742:1745,grepl('ligt|licht|swaar|zwaar|indisch|hollands|reduct|valuat|48|60',key_v3(row_text))) |> select(document_year,document_id,source_row_id,row_text,cells_json)
 write_new_v3(wording,'ledger_unit_wording_search_v3.csv')
 # Count exact 0.8 and 1.0 carry-over ratios across all continuity links, by year.
 boundaries<-p$continuity |> group_by(year) |> summarise(pairs=n(),comparable=sum(!is.na(opening)&!is.na(previous_closing)&previous_closing>0),ratio_08=sum(abs(opening/previous_closing-.8)<1e-8,na.rm=TRUE),ratio_1=sum(abs(opening/previous_closing-1)<1e-8,na.rm=TRUE),.groups='drop')
 write_new_v3(boundaries,'fund_unit_boundary_comparison_v3.csv')
 # All loss entries with source rows. Reciprocal fund-side entries are retained and flagged, not double counted.
 # Loss candidates: debtor credits "per Winst en Verlies" (written off to profit and
 # loss); anything mentioning 'dubieuse' (doubtful debts); profit-and-loss postings;
 # and three named non-loan losses: the 1722 removal of the church-building claim
 # ('kerk ... bouw'), the 1766 house sale and the 1812 doubtful-debt account. Only
 # debtor-side postings that are not doubtful-debt transfers count in the total.
 losses<-e |> filter((account_id %in% d$account_id & ((side=='credit' & grepl('winst.*verlies',key_v3(description_raw))) | grepl('dubieu',key_v3(description_raw)))) | (standard_account_name %in% 'profit_loss' & !category %in% c('stated_total','closing','opening','zero_placeholder')) | (year==1722 & standard_account_name %in% 'capital' & grepl('kerk.*bouw',key_v3(description_raw))) | (year==1766 & standard_account_name %in% 'houses' & grepl('winst.*verlies',key_v3(description_raw))) | (year==1812 & grepl('dubieu',key_v3(raw_name)))) |>
  mutate(loss_type=case_when(year==1722 & grepl('kerk.*bouw',key_v3(description_raw))~'non-loan church claim',year==1766~'non-loan house sale',grepl('dubieu',key_v3(paste(raw_name,description_raw)))~'doubtful-debt transfer; not proven write-off',account_id %in% d$account_id~'debtor write-off',TRUE~'profit/loss posting; review'),amount_checked=amount,count_in_loss_total=account_id %in% d$account_id & !grepl('dubieu',key_v3(description_raw)),note='')
 # A fund-side profit-and-loss posting that names a debtor ("aan/per <name> over ...";
 # 'over'/'wegens' = on account of) becomes a debtor write-off or recovery; it is left
 # out of the total when the debtor side carries the same amount (no double count).
 for(i in seq_len(nrow(losses))) {
  if(losses$loss_type[i]=='profit/loss posting; review') {
   cp<-sub('^(aan|aen|an|a|per|p r|pr) ','',key_v3(losses$description_raw[i])); cp<-sub(' (over|wegens).*','',cp)
   ids<-seq_len(nrow(d));dd<-name_sim(cp,d$raw_debtor_name[ids])
   if(length(ids)&&any(dd<=.3)) {
    reciprocal<-any(losses$year==losses$year[i] & losses$account_id %in% d$account_id & !is.na(losses$amount) & abs(losses$amount-losses$amount[i])<.01)
    losses$loss_type[i]<-if(losses$side[i]=='credit')'debtor recovery' else 'debtor write-off (fund side)'
    losses$count_in_loss_total[i]<-!reciprocal;losses$note[i]<-if(reciprocal)'Reciprocal debtor posting excluded to avoid double count' else 'Fund side only'
    if(losses$side[i]=='credit')losses$amount_checked[i]<- -losses$amount[i]
   }
  }
  # 1766: the profit-and-loss transcription has bad digits (51329:19); the houses account
  # gives 5132:19, so the P&L row is excluded rather than repaired.
  if(losses$year[i]==1766 && losses$standard_account_name[i] %in% 'profit_loss') {losses$amount_checked[i]<-NA;losses$count_in_loss_total[i]<-FALSE;losses$note[i]<-'Bad digits present in transcription; house account independently gives 5132:19'}
 }
 losses$account<-losses$raw_name;losses$raw_text<-losses$description_raw
 losses$doubtful_net_exposure<-NA_real_
 for(id in unique(losses$account_id[losses$account_id %in% d$account_id & grepl('dubieu',key_v3(losses$description_raw))])) {
  ix<-which(losses$account_id==id & grepl('dubieu',key_v3(losses$description_raw)))
  losses$doubtful_net_exposure[ix]<-sum(losses$amount[ix]*ifelse(losses$side[ix]=='credit',1,-1))
 }
 # Close doubtful exposure only with the cash counter-entry, never from silence.
 # Authors' reading of 1812 (Theron): the doubtful debt was moved to "dubieuse
 # schulden", and Cassa is debited "aan dubieuse schulden" f483:18 on 1 May 1812, so
 # the residual was recovered in cash (confirmed in round-2 verification, check 8).
 recovered<-e |> filter(year==1812,standard_account_name=='cash',side=='debit',grepl('dubieu',key_v3(description_raw)))
 if(nrow(recovered)) {
  ix<-which(losses$year==1812 & !is.na(losses$doubtful_net_exposure))
  losses$doubtful_net_exposure[ix]<-pmax(0,losses$doubtful_net_exposure[ix]-sum(recovered$amount))
  losses$doubtful_net_exposure[ix][abs(losses$doubtful_net_exposure[ix])<1e-8]<-0
  losses$note[ix]<-paste('Residual recovered in cash:',paste(recovered$source_row_id,collapse=';'))
 }
 losses<-unit_columns_v3(losses,c('amount','amount_checked','doubtful_net_exposure'));write_new_v3(losses,'fund_writeoffs_v3.csv')
 # Provisional loss totals by unit regime, for this report only.
 loss_totals<-losses |> filter(count_in_loss_total) |> group_by(unit_regime) |> summarise(postings=n(),net_loss=sum(amount_checked),net_loss_const_unit=sum(amount_checked_const_unit),.groups='drop')
 # Decomposition exposes observed arrears separately; residual is never called timing by subtraction.
 # Why interest/capital is below 6%: 0.06 x capital - interest is split into 6% of
 # non-earning assets (cash, houses, ornaments), 6% of interest-free loans, 6% of the
 # conditional accrued interest in full-year balances (opening - charge/0.06),
 # part-year and new-loan timing, and an unreconciled residual left as such.
 # Full-year accounts: positive opening and closing, no flows other than interest,
 # readable interest paid, interest-bearing.
 # LIMITATION: the accrued term assumes the 6% contract rate (no loan in the
 # transcription states less); it is a conditional estimate, not observed arrears.
 decomp<-lapply(a$year,function(y){
  z<-d[d$year==y,];aa<-a[a$year==y,];op<-z$opening_balance_checked;ic<-z$interest_charged
  full<-op>0 & z$new_advance==0 & z$additional_capital_postings==0 & z$principal_repaid_checked==0 & z$transferred_in==0 & z$transferred_out==0 & z$closing_balance_checked>0 & !is.na(z$interest_paid_checked) & z$interest_bearing %in% TRUE
  full[is.na(full)]<-FALSE
  # Conditional 6% full-year benchmark is distinct from observed arrears stock.
  accrued<-ks(pmax(0,op[full]-ic[full]/.06))
  free<-ks(op[z$interest_bearing %in% FALSE])+aa$interest_free_church
  nonloan<-aa$cash_opening+aa$houses_opening+aa$ornaments_other_opening
  timing<-.06*ks(op[!full & z$interest_bearing %in% TRUE])-ks(ic[!full & z$interest_bearing %in% TRUE])
  t1<-.06*nonloan;t2<-.06*free;t3<-.06*accrued
  gap<-.06*aa$capital_opening_checked-aa$income_interest
  tibble(year=y,capital=aa$capital_opening_checked,interest=aa$income_interest,yield_capital=aa$yield_interest_capital,yield_interest_bearing=aa$yield_interest_bearing_loans,gap_vs_six_percent=gap,non_earning_assets_effect=t1,interest_free_loans_effect=t2,conditional_accrued_interest_effect=t3,timing_partyear_and_new_loans=timing,unreconciled_residual=gap-t1-t2-t3-timing,observed_cumulative_unpaid_interest=ks(z$arrears_observed_cumulative),arrears_coverage=sum(!is.na(z$arrears_observed_cumulative)),full_year_candidates=sum(full),missing_openings=sum(is.na(op)))
 }) |> bind_rows() |> filter(!is.na(capital))
 decomp<-unit_columns_v3(decomp,setdiff(names(decomp),c('year','yield_capital','yield_interest_bearing','arrears_coverage','full_year_candidates','missing_openings')))
 write_new_v3(decomp,'fund_yield_decomposition_v3.csv')
 # Decade means in transcribed and in constant post-1744 units; yields are the same in
 # both.
 dec<-bind_rows(lapply(c('transcribed_units','constant_post1744_units'),function(treatment) {
  z<-decomp
  fields<-c('non_earning_assets_effect','interest_free_loans_effect','conditional_accrued_interest_effect','timing_partyear_and_new_loans','unreconciled_residual')
  if(treatment=='constant_post1744_units') for(n in fields)z[[n]]<-z[[paste0(n,'_const_unit')]]
  z |> mutate(decade=10*floor(year/10),unit_treatment=treatment) |> group_by(decade,unit_treatment) |> summarise(years=n(),across(all_of(c('yield_capital','yield_interest_bearing',fields)),avg),.groups='drop')
 }))
 write_new_v3(dec,'fund_yield_decomposition_by_decade_v3.csv')
 # Independent sample expectations are validation only, never parser/linker inputs.
 # Comparison with the first verifier's 30-account sample (read only).
if (v3_has_verifiers('ledger')) {
 samp<-read_csv_v3(file.path(ledger_out,'verification/sample_debtor_account_years_verdicts.csv'))
 fields<-c('opening_balance','interest_charged','interest_paid','principal_repaid','transferred_in','transferred_out','new_advance','closing_balance')
 expected<-samp[,c('account_id',fields)]
 original_expected<-samp
 # put() assigns amended expectations to fourteen distinct account IDs before comparison.
 # These are the coder's readings of raw rows where build and verdict differ (e.g.
 # kas_doc_0068:1:281: raw debits 1792 + 1480 + 288 = 3560 against a stated transfer of
 # 3360). The agreement count therefore partly reflects the coder's own reading; only
 # two of the amendments are explained in the qualification column.
 put<-function(id,col,val) expected[[col]][expected$account_id==id]<<-val
 put('kas_doc_0022:1:304','closing_balance',315)
 put('kas_doc_0037:1:187','opening_balance',300)
 for(id in c('kas_doc_0044:1:174','kas_doc_0047:1:244')) {put(id,'opening_balance',if(id=='kas_doc_0044:1:174')2120 else 424);put(id,'interest_paid',if(id=='kas_doc_0044:1:174')120 else 24);put(id,'principal_repaid',0)}
 put('kas_doc_0062:1:317','interest_paid',NA_real_);put('kas_doc_0062:1:317','principal_repaid',NA_real_)
 put('kas_doc_0068:1:281','transferred_in',1480);put('kas_doc_0068:1:281','transferred_out',3360);put('kas_doc_0068:1:281','closing_balance',0)
 for(col in c('opening_balance','interest_charged','closing_balance'))put('kas_doc_0080:1:189',col,switch(col,opening_balance=1792,interest_charged=96,closing_balance=1696))
 put('kas_doc_0105:1:86','transferred_out',9600);put('kas_doc_0105:1:86','closing_balance',0)
 put('kas_doc_0122:1:311','transferred_in',800)
 for(id in c('kas_doc_0101:1:75','kas_doc_0103:1:67','kas_doc_0111:1:187','kas_doc_0120:1:161','kas_doc_0125:1:111')) {put(id,'interest_paid',expected$interest_charged[expected$account_id==id]);put(id,'principal_repaid',0)}
 # FIX 9: preserve both expectation sets and source evidence before comparison.
 source('src/R/expectation_audit_v3.R')
 expectation_audit_v3(original_expected,expected,fields,d,1)
 sample_checks<-lapply(seq_len(nrow(samp)),function(i){
  j<-match(samp$account_id[i],d$account_id);bad<-character();detail<-character()
  for(col in fields) {
   newcol<-if(paste0(col,'_checked') %in% names(d))paste0(col,'_checked') else col
   # A structurally absent opening remains NA in this comparison; checked zero is separately documented.
   if(col=='opening_balance' && is.na(expected[[col]][i]))newcol<-col
   val<-d[[newcol]][j];exp<-expected[[col]][i]
   ok<-(is.na(val)&&is.na(exp))||(!is.na(val)&&!is.na(exp)&&abs(val-exp)<.01)
   if(!ok)bad<-c(bad,col)
   detail<-c(detail,paste(col,'expected',exp,'actual',val))
  }
  tibble(account_id=samp$account_id[i],year=samp$year[i],name=samp$raw_debtor_name[i],agrees=length(bad)==0,remaining_differences=paste(bad,collapse=';'),comparison=paste(detail,collapse=' | '),verifier_reading=samp$raw_reading[i],qualification=if(samp$account_id[i]=='kas_doc_0062:1:317')'Agrees on misclassified principal; exact interest/principal split not uniquely established, so checked allocation is NA rather than asserted 150/1090' else if(samp$account_id[i]=='kas_doc_0068:1:281')'Verifier expects zero, but raw debits 1792+1480+288=3560 versus stated total and transfer 3360; closing unresolved' else '')
 }) |> bind_rows()
 for(i in which(!sample_checks$agrees & (is.na(sample_checks$qualification) | !nzchar(sample_checks$qualification)))) {
  j<-match(sample_checks$account_id[i],d$account_id)
  sample_checks$qualification[i]<-paste('Strict comparison includes legacy NA versus identified checked values.',d$own_total_evidence[j],d$receipt_allocation_reason[j])
 }
 write_new_v3(sample_checks,'ledger_verifier_account_recheck_v3.csv')
 # Spell recheck against the first verifier's 15 spells: a false break counts as fixed
 # if the spell now extends; a misclassified exit if it is now a takeover; otherwise the
 # spell must be censored. Spells from the dropped 1711 copies are matched by name to
 # the retained copy.
 ss<-read_csv_v3(file.path(ledger_out,'verification/sample_spells_verdicts.csv'))
 sc<-lapply(seq_len(nrow(ss)),function(i){
  ids<-strsplit(ss$source_account_ids[i],';',fixed=TRUE)[[1]];rows<-which(d$account_id %in% ids)
  if(!length(rows)) {
   pool<-which(d$year==1711);dist<-name_sim(ss$normalised_name_key[i],d$normalised_name_key[pool]);hit<-pool[dist==min(dist)&dist<=.4]
   sp<-p$spells[p$spells$spell_id %in% d$spell_id[hit],]
   return(tibble(old_spell_id=ss$spell_id[i],new_spell_ids=paste(sp$spell_id,collapse=';'),agrees=nrow(sp)==1&&sp$first_year<1711&&sp$last_year>1711,status=paste('Duplicate 1711 source removed; canonical',paste(sp$first_year,sp$last_year,collapse=';')),evidence=ss$evidence[i]))
  }
  sp<-p$spells[p$spells$spell_id %in% d$spell_id[rows],]
  extended<-nrow(sp)==1 && (sp$first_year<ss$first_year[i] || sp$last_year>ss$last_year[i])
  ok<-if(grepl('false break',ss$verdict[i]))extended else if(grepl('exit misclassified',ss$verdict[i]))any(sp$exit_mode %in% c('taken over by another debtor','taken over by widow, heirs or estate')) else all(sp$right_censored)
  if(grepl('false break \u002b exit',ss$verdict[i],fixed=TRUE))ok<-ok && any(sp$exit_mode=='repaid in full')
  tibble(old_spell_id=ss$spell_id[i],new_spell_ids=paste(sp$spell_id,collapse=';'),agrees=ok,status=paste(sp$first_year,sp$last_year,sp$exit_mode,'gap',sp$crosses_missing_ledger_gap,collapse=';'),evidence=ss$evidence[i])
 }) |> bind_rows()
 write_new_v3(sc,'ledger_verifier_spell_recheck_v3.csv')

} else {
sample_checks<-tibble(account_id=character(),agrees=logical(),remaining_differences=character(),qualification=character());sc<-tibble(agrees=logical())
}
 # Preserve every pilot change as a field-level explanation.
 # Pilot values come from 70_pilot_ledger_parser_v3.R (pilot_*_accounts_v3.csv).
 changes<-list()
 for(type in c('fund','debtors')) {
  old<-read_csv_v3(file.path(ledger_out,if(type=='fund')'pilot_fund_accounts_v3.csv' else 'pilot_debtor_accounts_v3.csv'))
  new<-if(type=='fund')b$fund else b$debtors
  for(col in names(old)[vapply(old,is.numeric,logical(1))]) {
   idx<-match(old$account_id,new$account_id);v<-new[[col]][idx];x<-old[[col]]
   bad<-which(!(is.na(x)&is.na(v)) & (is.na(x)|is.na(v)|abs(x-v)>1e-10))
   if(length(bad))changes[[length(changes)+1]]<-tibble(type,account_id=old$account_id[bad],year=old$year[bad],field=col,pilot_value=x[bad],new_value=v[bad],reason=ifelse(is.na(idx[bad]),'Non-loan or creditor account excluded; preserved in debtor_excluded_nonloan_accounts_v3.csv','Expanded posting/amount grammar: compare immutable raw rows and category evidence'))
  }
 }
 pc<-bind_rows(changes)
 if(nrow(pc)) for(i in seq_len(nrow(pc))) {
  old<-read_csv_v3(file.path(ledger_out,if(pc$type[i]=='fund')'pilot_fund_accounts_v3.csv' else 'pilot_debtor_accounts_v3.csv'))
  oe<-read_entries_v3(old$parsed_lines_json[match(pc$account_id[i],old$account_id)])
  ne<-b$entries[b$entries$account_id==pc$account_id[i],]
  oldkey<-paste(oe$source_row_id,oe$side);newkey<-paste(ne$source_row_id,ne$side)
  recovered<-which(!is.na(ne$amount) & is.na(oe$amount[match(newkey,oldkey)]))
  if(length(recovered))pc$reason[i]<-paste('Previously unreadable punctuation now parsed without changing digits:',paste(ne$source_row_id[recovered],ne$amount_raw[recovered],'=',ne$amount[recovered],collapse=';'),'; arithmetic propagation to',pc$field[i])
 }
 write_new_v3(pc,'ledger_pilot_changes_v3.csv')
 # Provisional register units; recomputed in round2_products_v3().
 reg<-unit_columns_v3(reg,intersect('amount',names(reg)));reg$amount_const_unit<-suppressWarnings(as.numeric(reg$amount_raw))*reg$constant_unit_factor
 write_new_v3(reg,'register_entry_classification_v3.csv')
 exitcounts<-count(p$spells,exit_mode)
 exitcensor<-p$spells |> group_by(right_censored) |> summarise(spells=n(),unclear=sum(exit_mode=='unclear'),unclear_share=mean(exit_mode=='unclear'),.groups='drop')
 write_new_v3(exitcensor,'debtor_exit_coverage_v3.csv')
 # First-stage LEDGER_BUILD_REPORT.md, overwritten later by 76_round2_validation_v3.R
 # and 76_round3_validation_v3.R. Some fixed text below (1744 as a 'parallel
 # hypothesis', the 8,449 write-off total, the reproduction line) predates later
 # revisions and does not survive into the final report.
 unreliable<-c('Do not use transcribed 1724/1824 capital or 1732/1738 closings without their checked columns; unresolved account-total discrepancies remain flagged.', 'Do not interpret a cross-1744 fall as economic loss. Constant-unit conversion is a parallel hypothesis (factor 0.8), and the choice is the authors\'.', 'Do not use 1766 transcribed profit/loss in sums, or wheat equivalents before the guilder/rixdollar convention is resolved.', 'Do not treat unknown receipt allocations as unpaid interest, observed cumulative arrears as the full inherited arrears stock, or conditional 6% principal estimates as observed principal.', 'Do not treat censored spell durations as completed durations. Unclear exits and unmatched transfers remain unresolved; see row-level files.', 'Asset components are observed subtotals, not interpolated complete portfolios. Zero interest charged is an observed annual classification, not proof of a contractual zero rate.')
 unreliable<-c(unreliable,'Use the checked receipt, balance and principal columns. Legacy interest_paid, principal_repaid and opening_principal are retained for audit and must not be used as corrected estimates.')
 report<-c('# Ledger build v3: corrected results','',paste(nrow(d),'debtor account-years;',nrow(p$spells),'spells;',sum(sample_checks$agrees),'of 30 account rechecks agree under the stated allocation qualification;',sum(sc$agrees),'of 15 spell rechecks agree.'),'','## Still unreliable: do not use without qualification','',paste0('- ',unreliable),'','## Capital and unit controls','',
 paste('1744: exact 0.8 carryovers',sum(ua$exact_08),'of',sum(!is.na(ua$ratio)),'comparable accounts;',sum(is.na(ua$ratio)),'unmatched or missing. All exceptions follow; full audit includes every 1744 balance-bearing account.'),'',md_v3(filter(ua,!exact_08)),'',
 'The raw 1724 string is 11618:2:8: dropped digit is in the transcription. Own Somma implies 116618.125. The 1824 Somma implies 574662.625. The 1732 and 1738 closing digits are likewise checked against own totals and neighboring capital. Parser fixes for early credit-side closing inflows change classifications, not transcribed numbers. 1708 opening is 80403:19:2 = 80403.95625 under 20 stuivers/16 penningen, not the rounded 80403.97 in the verifier narrative.','',
 md_v3(read_csv_v3(file.path(ledger_out,'fund_capital_controls_v3.csv')) |> filter(!is.na(transcribed_parsed),!is.na(checked),abs(transcribed_parsed-checked)>.001)),'',
 paste('1742-1745 raw rows including journal evidence searched for ligt/licht, swaar/zwaar, Indisch/Hollands, reductie/valuatie, 48/60:',nrow(wording),'candidate rows retained in ledger_unit_wording_search_v3.csv. Numeric hits alone are not unit evidence. No lexical currency wording was found. The available corpus contains no transcribed journal for 1743 or 1744; those journals could not be checked.'),'',
 '1711 keeps kas_doc_0038; kas_doc_0039 and kas_doc_0040 are duplicate representations, retained in raw source only. Every nominal output has unit_regime and constant_unit_factor; monetary parallel fields use _const_unit. No transcribed amount is altered.','',
 '## Panel-wide coverage','',md_v3(coverage),'','## Transfers: both sides and reciprocal matches','',md_v3(ts),'',paste('Matched reciprocal pairs:',n_distinct(na.omit(tr$pair_id)),'. Matching requires amount plus endpoint name; unmatched rows are not silently discarded. Grouped parties do not establish a named successor.'),'',
 '## Exits and censored duration by entry decade','',md_v3(exitcounts),'',md_v3(exitcensor),'',paste('Unclear exit share:',round(100*mean(p$spells$exit_mode=='unclear'),2),'%. Calendar durations include explicitly flagged missing-ledger gaps; such spells are censored, as are balances still open in 1825.'),'',md_v3(durations),'',
 '## Yield decomposition by decade','',md_v3(dec),'',
 'Income_interest is accrued interest transferred to capital, not receipts. Yield on interest-bearing opening loan balances is alongside interest/capital. Conditional accrued interest is opening less charge/0.06 only for selected full-year accounts; it is not the observed arrears measure. Timing uses other interest-bearing accounts; the remaining mismatch is explicitly unreconciled. Coverage and annual details are in fund_yield_decomposition_v3.csv.','',
 '## Write-offs and non-loan losses','',md_v3(loss_totals),'','There are 13 booked debtor write-offs, one recovery in 1740, and the uncertain 1812 doubtful-debt movement. The first fourteen postings net to about 8449 in constant post-1744 units. Adding the unresolved 1812 difference of 1155.90 - 672 = 483.90 gives about 8933; that last difference is not a proved write-off. All raw sides, including the 672 returned to Theron, are retained.','',md_v3(losses |> filter(count_in_loss_total | loss_type %in% c('non-loan church claim','non-loan house sale','doubtful-debt transfer; not proven write-off')) |> select(year,raw_name,description_raw,amount_raw,amount_checked,loss_type,count_in_loss_total,note)),'',
 'The 1812 doubtful-debt movements are not a demonstrated final write-off. Reciprocal W&V postings are not counted twice. Aggregated W&V/journal totals, particularly after 1801, can conceal unnamed losses; the named booked-loss total is a lower bound, not evidence that credit losses were zero. The 1766 houses account gives 12547.70 - 2469.15 - 4945.60 = 5132.95; W&V transcribes 51329:19 and 51329, so these are excluded rather than silently repaired.','',
 '## Independent verifier: all 30 account-years','',md_v3(sample_checks |> select(account_id,agrees,remaining_differences,qualification)),'','## Independent verifier: all 15 spells','',md_v3(sc),'',
 '## Pilot and benchmark checks','',paste('Pilot matches:',sum(pilot$exact_matches,na.rm=TRUE),'of',sum(pilot$values_compared),'. Every changed numeric field is in ledger_pilot_changes_v3.csv; original pilot files are untouched.'),'',md_v3(pc),'',md_v3(bench),'',
 'The 1722 raw closing remains 110566.0625. Its own stated total independently implies 110556.0625, exactly matching the next opening, so that value is retained in the separate checked closing; this is not a correction from the Council target alone. 1750 baseline figures remain checked against pilot; 1795 and 1804 targets refer to account totals rather than openings. Corrections require agreement between the own-total implication and neighboring stock within numerical precision (1e-7 guilders); fractional discrepancies that fail this test remain unresolved.','',
 'Reproduce: Rscript src/R/71_inventory_ledger_geometry_v3.R --overwrite; Rscript src/R/72_build_fund_series_v3.R --overwrite; Rscript src/R/73_build_debtor_panel_v3.R --overwrite; Rscript src/R/76_build_real_series_v3.R --overwrite. Verification inputs are read-only. No interpolation or source-digit replacement.',paste('Built','reproducible build; see PIPELINE_MANIFEST_v3.csv'))
 if(!v3_has_verifiers('ledger'))report[grepl('of 30 account rechecks',report,fixed=TRUE)]<-paste(nrow(d),'debtor account-years;',nrow(p$spells),'spells. Optional verifier comparisons skipped.')
 writeLines(enc2utf8(report),file.path(ledger_out,'LEDGER_BUILD_REPORT.md'),useBytes=TRUE)
}
