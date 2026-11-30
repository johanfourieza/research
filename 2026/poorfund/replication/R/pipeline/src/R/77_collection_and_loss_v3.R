local({
 a<-grep('^--file=',commandArgs(FALSE),value=TRUE)
 p<-if(length(a))dirname(normalizePath(sub('^--file=','',a[1]),winslash='/',mustWork=FALSE)) else getwd()
 candidates<-c(file.path(Sys.getenv('CHURCH_CREDIT_ROOT'),'src/R/config_v3.R'),file.path(p,'config_v3.R'),file.path(p,'src/R/config_v3.R'),file.path(getwd(),'src/R/config_v3.R'))
 hit<-candidates[file.exists(candidates)];if(!length(hit))stop('Cannot find config_v3.R; set CHURCH_CREDIT_ROOT.')
 source(hit[1],local=.GlobalEnv)
})
# =====================================================================================
# 77_collection_and_loss_v3.R -- interest collection, losses, arrears and returns
# =====================================================================================
# Purpose. Measures how far the Cape Town deaconry collected the interest it charged
# its private debtors, and how much principal it lost, 1719-1825 (with a pre-1719
# residual group). Builds annual payment measures, a spell-level lifetime audit,
# recognised loss rates, arrears episodes, the arrears-versus-takeover test, realised
# cash IRRs and turnover tables. It then sources 77_lifetime_collection_v3.R
# (accrued stock, lifetime audits, loss bounds, stock-flow envelope), which sources
# 77_interest_tracing_v3.R (FIFO tracing) and 76_round4_validation_v3.R (comparison
# with the round-4 verifier, acceptance checks, COLLECTION_REPORT.md).
#
# Pipeline position. Stage 11 (last) of 76_run_ledger_pipeline_v3.R, which calls
#   Rscript src/R/77_collection_and_loss_v3.R --overwrite      (from the project root)
# The script ignores command-line flags: it always overwrites its outputs and has no
# --check mode. It needs the finished debtor panel and fund products of stages 1-10.
# Afterwards the driver sources 76_finalize_pipeline_manifest_v3.R.
#
# Source. Debtor accounts in the account books of the Cape Town Dutch Reformed Church
# deaconry (GEM-K 1341-1365, DRC Archive, Stellenbosch), transcribed and parsed
# upstream (scripts 71-73).
# Inputs (output/data/v3/): debtor_account_years_v3.csv (one row per account-year;
# checked postings in checked_lines_json), debtor_spells_v3.csv,
# fund_writeoffs_v3.csv, fund_new_lending_by_decade_v3.csv, and two audit files read
# but not used (original line 190). External, read only: annual_inflation_1700_1834.csv
# from the Fourie_Households price project (absolute path, original line 152).
# Outputs: fund_* CSVs in output/data/v3/, named in each wr() call.
#
# Conventions. Ledger amounts are guilders:stuivers:penningen (g + s/20 + p/320),
# parsed upstream to decimal guilders. The ledger guilder is 1/3 rixdollar before
# 1 January 1744 and 1/2.4 from then, a unit-of-account change proven upstream from
# debtor/probate pairs (ledger principal = probate guilders before 1744, = 2.4 x
# probate rixdollars after). All *_rixdollars columns already apply it; `unit` below
# repeats it for raw postings. Transcribed amounts are never altered; corrections live
# in the upstream *_checked columns with their evidence. Missing ledger years are not
# interpolated here (the one labelled exception is the stock-flow sensitivity in
# 77_lifetime_collection_v3.R). Institutional debtors (country deaconries, church
# bodies, committees) are excluded, so all results describe the private loan book.
# 1687 is a fragment, not a ledger year, and is dropped. "rd" = rixdollars.
#
# LIMITATION: interest charges before 1719 are unreliable (systematically wrong in
# 1687-1701 and 1708-1711, round-2 verifier). Period tables start in 1719, but the
# spell files, IRR summary and cohort table keep a 'before 1719' group.
#
# Run from project root. Read-only inputs; all products stay in output/data/v3.
suppressPackageStartupMessages(library(tidyverse))
out <- 'output/data/v3'
# Helpers. rd()/wr(): read/write CSVs in output/data/v3 (NA written as 'NA').
# period(): the three periods used in the paper (1719-49, 1750-94, 1795-1825) plus a
# pre-1719 residual. ratio(): a/b, NA unless b > 0. safe_sum(): NA if any element is
# NA, so an incomplete history is never summed as if complete.
rd <- function(n) read_csv(file.path(out,n),show_col_types=FALSE,guess_max=Inf)
wr <- function(x,n) write_csv(x,file.path(out,n),na='NA')
period <- function(y) case_when(y<1719~'before 1719',y<=1749~'1719-1749',y<=1794~'1750-1794',TRUE~'1795-1825')
ratio <- function(a,b) ifelse(b>0,a/b,NA_real_)
safe_sum <- function(x) if(anyNA(x)) NA_real_ else sum(x)
# Private account-year panel. unit = ledger guilders per rixdollar (3 before 1744, 2.4
# from 1744). charge = interest charged (debited) in the year; interest = checked
# allocation of receipts to interest; cash = all cash received (checked guilders /
# unit); advance = new cash lending; book = checked closing balance. All in rd.
d <- rd('debtor_account_years_v3.csv') |> filter(!institutional_debtor,year!=1687) |> arrange(spell_id,year) |>
 mutate(unit=if_else(year<1744,3,2.4),period=period(year),decade=as.character(10*floor(year/10)),
 charge=interest_charged_checked_rixdollars,interest=interest_paid_checked_rixdollars,
 cash=cash_received_checked/unit,advance=new_advance_rixdollars,book=closing_balance_checked_rixdollars)
s <- rd('debtor_spells_v3.csv') |> semi_join(d,by='spell_id')
# One row per checked posting (JSON array per account-year), amount also in rd.
post <- map_dfr(seq_len(nrow(d)),function(i) as_tibble(jsonlite::fromJSON(d$checked_lines_json[i])) |>
 mutate(account_id=d$account_id[i],spell_id=d$spell_id[i],year=d$year[i],rd=amount/d$unit[i]))
# Account-year quality flags: any non-zero posting left unclassified or ambiguous, any
# posting with an unreadable amount, and the explicitly worded interest receipts.
qa <- post |> group_by(account_id) |> summarise(
 unknown_posting=any(category %in% c('unclassified','ambiguous_opening_or_advance','amount_only') & (is.na(amount)|amount!=0)),
 missing_posting=any(is.na(amount) & !category %in% c('zero_placeholder','stated_total')),
 explicit_interest=sum(rd[side=='credit' & category=='interest_paid'],na.rm=TRUE),.groups='drop')
# The upstream interest allocation is distrusted (set NA) when its stated reason says
# the opening includes inherited arrears, receipts remain unallocated or the split is
# not unique, or when any posting is unclassified or unreadable. 'identified' years
# have a trusted allocation and a known charge. balanced: the account's debits and
# credits agree within 0.01 (upstream tolerance). interest_lower = trusted allocation,
# else explicit interest receipts only; interest_upper adds all unidentified cash.
d <- d |> left_join(qa,by='account_id') |>
 mutate(balanced=coalesce(abs(debit_credit_difference)<.01,FALSE),
 # The legacy full-settlement split assigns inherited arrears to principal.
 allocation_unsafe=str_detect(receipt_allocation_reason,'opening includes any inherited arrears|other receipts remain unallocated|not uniquely identified'),
 interest=if_else(allocation_unsafe|unknown_posting|missing_posting,NA_real_,interest),
 identified=!is.na(interest)&!is.na(charge),
 interest_lower=if_else(identified,interest,explicit_interest),
 unidentified_cash=if_else(identified,0,pmax(0,cash-explicit_interest)),
 interest_upper=interest_lower+unidentified_cash)
# Annual identified cash/charge ratios by period and decade, 1719 onwards.
# LIMITATION: this is the old 78-84% measure, a same-year timing ratio over identified
# years only; dropping settlement and catch-up years biases it down. It is written
# with measure = 'NOT lifetime collection' and must not be cited as the collection
# rate (round-4 verifier, sections 1-2). The lifetime estimand is the stock-flow
# envelope in 77_lifetime_collection_v3.R.
# Interest receipts are same-year cash flows, not payments allocated to that year's charge.
groups <- bind_rows(d |> filter(year>=1719) |> mutate(group_type='period',group=period),
                    d |> filter(year>=1719) |> mutate(group_type='decade',group=decade))
rates <- groups |> group_by(group_type,group) |> summarise(
 debtor_years=n(),identified_years=sum(identified),year_coverage=identified_years/debtor_years,
 charge_known_years=sum(!is.na(charge)),all_known_charge_rd=sum(charge,na.rm=TRUE),
 interest_received_rd=sum(interest[identified]),interest_charged_rd=sum(charge[identified]),
 collection_rate=ratio(interest_received_rd,interest_charged_rd),charge_coverage=ratio(interest_charged_rd,all_known_charge_rd),
 lower_receipts_rd=sum(interest_lower,na.rm=TRUE),upper_receipts_rd=safe_sum(interest_upper),
 upper_known_cash_receipts_rd=sum(interest_upper,na.rm=TRUE),known_cash_years=sum(!is.na(cash)),known_cash_year_coverage=known_cash_years/debtor_years,
 unidentified_cash_rd=safe_sum(unidentified_cash),unknown_cash_years=sum(is.na(cash)),
 none_interest_bound=ratio(lower_receipts_rd,all_known_charge_rd),all_interest_bound=ratio(upper_receipts_rd,all_known_charge_rd),.groups='drop')
wr(rates |> rename(annual_cash_charge_ratio=collection_rate) |> select(-none_interest_bound,-all_interest_bound) |>
 mutate(measure='Annual identified cash/charge timing ratio; NOT lifetime collection'),'fund_annual_identified_cash_charge_ratios_v3.csv')
# Year-level audit; 77_lifetime_collection_v3.R later overwrites this file with more
# columns (the manifest hash is that of the final version).
wr(d |> select(account_id,spell_id,year,period,charge,interest,cash,identified,allocation_unsafe,unknown_posting,missing_posting,interest_lower,interest_upper,receipt_allocation_reason),'fund_collection_year_audit_v3.csv')

# Each observed spell is listed, including reasons why a lifetime cannot be measured.
# Spell-level lifetime audit (a spell is one debtor's continuous tenure of a debt).
# continuous = no unobserved calendar year; carry_consistent = every opening equals
# the previous closing within 0.01 rd; all_cash_known = every posting read and the
# account balanced. origin_cash = the spell starts from a zero opening with a cash
# advance and no incoming transfer, so its origin is observed. known_exit = repaid,
# written off or taken over (including by widow or heirs) before 1825, the last
# ledger year; 'unknown' and gap-censored exits are not known exits.
# complete_cash = known exit + cash origin + complete, consistent history, with no
# transfer out and no additional capital.
# lifetime_cash_identity: interest was simple, so for a complete cash spell repaid in
# full, total cash = principal + total charges. When that holds within 0.5 rd, the
# interest received is cash minus advance whatever the annual split.
# lifetime_explicit: every year's allocation is identified instead.
# principal_cash_rd uses the same identity.
sp <- d |> group_by(spell_id) |> summarise(first_year=min(year),last_year=max(year),n_years=n(),
 first_opening=first(opening_balance_checked_rixdollars),last_closing=last(book),
 first_funding=first(advance+transferred_in_rixdollars),
 continuous=n_distinct(year)==max(year)-min(year)+1,all_cash_known=all(!is.na(cash)&!unknown_posting&!missing_posting&balanced),
 carry_consistent=all(coalesce(abs(opening_balance_checked_rixdollars[-1]-head(book,-1))<.01,FALSE)),
 all_interest_known=all(identified),advance_rd=safe_sum(advance),additional_funding_rd=safe_sum(additional_capital_postings_rixdollars),
 cash_rd=safe_sum(cash),charge_rd=safe_sum(charge),interest_rd=safe_sum(interest),
 transfer_in_rd=safe_sum(transferred_in_rixdollars),transfer_out_rd=safe_sum(transferred_out_rixdollars),
 explicit_principal_rd=sum(principal_repaid_checked_rixdollars[!allocation_unsafe],na.rm=TRUE),
 entry_book_rd=first(opening_balance_checked_rixdollars)+first(advance)+first(transferred_in_rixdollars),
 exit_book_rd=last(opening_balance_checked_rixdollars),.groups='drop') |>
 left_join(s |> select(spell_id,debt_chain_id,exit_mode,entry_mode,raw_names,exit_evidence),by='spell_id') |>
 mutate(entry_period=period(first_year),known_exit=last_year<1825 & (exit_mode %in% c('repaid in full','written off') | str_detect(exit_mode,'^taken over')),
 origin_cash=coalesce(first_opening==0 & advance_rd>0 & transfer_in_rd==0,FALSE),
 complete_cash=known_exit & origin_cash & continuous & carry_consistent & all_cash_known & transfer_out_rd==0 & additional_funding_rd==0,
 lifetime_cash_identity=coalesce(complete_cash & exit_mode=='repaid in full' & charge_rd>0 & last_closing==0 & cash_rd>=advance_rd & abs(cash_rd-advance_rd-charge_rd)<.5,FALSE),
 lifetime_explicit=coalesce(known_exit & first_opening==0 & first_funding>0 & continuous & carry_consistent & all_cash_known & all_interest_known & charge_rd>0 & additional_funding_rd==0,FALSE),
 lifetime_interest_eligible=lifetime_cash_identity|lifetime_explicit,
 lifetime_interest_received_rd=case_when(lifetime_cash_identity~cash_rd-advance_rd,lifetime_explicit~interest_rd,TRUE~NA_real_),
 lifetime_interest_rate=if_else(lifetime_interest_eligible,lifetime_interest_received_rd/charge_rd,NA_real_),
 interest_bin=case_when(!lifetime_interest_eligible~'not identified',abs(lifetime_interest_received_rd-charge_rd)<.01~'100%',lifetime_interest_rate>1~'over 100%',lifetime_interest_rate>=.9~'90-100%',lifetime_interest_rate>=.5~'50-90%',TRUE~'under 50%'),
 # Cash repayment identity needs an origin and complete charges; no write-off assumed principal.
 principal_cash_rd=if_else(complete_cash & exit_mode=='repaid in full' & !is.na(charge_rd) & abs(cash_rd-charge_rd-advance_rd)<.5,cash_rd-charge_rd,NA_real_),
 principal_recovery_rate=principal_cash_rd/advance_rd,
 qualification=case_when(!known_exit~'No known exit before 1825',!origin_cash~'Unknown origin or incoming transfer',!continuous~'Unobserved calendar years',!all_cash_known~'Missing/unclassified flows or unbalanced account',transfer_out_rd>0~'Noncash transfer; principal and arrears split unresolved',additional_funding_rd>0~'Additional capital funding not identified as cash',TRUE~'Complete observed cash spell; annual timing approximation'))
# Booked write-offs per spell (rows counted in the loss total, with an account link).
spell_losses<-rd('fund_writeoffs_v3.csv') |> filter(count_in_loss_total,!is.na(account_id)) |>
 inner_join(d |> select(account_id,spell_id),by='account_id') |> group_by(spell_id) |>
 summarise(booked_loss_rd=sum(amount_checked_rixdollars),.groups='drop')
# Principal split for spells ending in a transfer or write-off: identified only when
# cash + transfer out + loss = advance + charges within 0.5 rd on a complete history.
# Transferred principal counts as recovered at face value.
# LIMITATION: a transfer is a surviving claim, not demonstrated payment by the
# successor.
sp<-sp |> left_join(spell_losses,by='spell_id') |> mutate(booked_loss_rd=coalesce(booked_loss_rd,0),
 principal_split_identified=coalesce(known_exit & origin_cash & continuous & carry_consistent & all_cash_known & all_interest_known & additional_funding_rd==0 & last_closing==0 &
  cash_rd-interest_rd>=-.5 & advance_rd-(cash_rd-interest_rd)>=-.5 & charge_rd-interest_rd>=-.5 &
  abs(cash_rd+transfer_out_rd+booked_loss_rd-advance_rd-charge_rd)<.5 & !(transfer_out_rd>0 & booked_loss_rd>0),FALSE),
 principal_cash_rd=if_else(principal_split_identified,pmax(0,cash_rd-interest_rd),principal_cash_rd),
 principal_transferred_full_value_rd=if_else(principal_split_identified & transfer_out_rd>0,pmax(0,advance_rd-principal_cash_rd),if_else(!is.na(principal_cash_rd)&transfer_out_rd==0,0,NA_real_)),
 principal_written_off_rd=if_else(principal_split_identified & booked_loss_rd>0,pmax(0,advance_rd-principal_cash_rd),if_else(!is.na(principal_cash_rd)&booked_loss_rd==0,0,NA_real_)),
 principal_recovery_rate=(principal_cash_rd+principal_transferred_full_value_rd)/advance_rd,
 qualification=if_else(!carry_consistent,'Adjacent checked closing/opening balances do not reconcile; excluded from complete cash histories',qualification))
wr(sp,'fund_collection_spell_audit_v3.csv')
wr(filter(sp,known_exit),'fund_principal_recovery_spells_v3.csv')
# Spells by lifetime share of charged interest received (entry 1719 or later).
dist <- sp |> filter(first_year>=1719) |> count(entry_period,interest_bin,name='spells') |>
 complete(entry_period,interest_bin=c('100%','90-100%','50-90%','under 50%','over 100%','not identified'),fill=list(spells=0L)) |>
 group_by(entry_period) |> mutate(all_spells=sum(spells),eligible_spells=sum(spells[interest_bin!='not identified']),share_all=spells/all_spells,share_identified=if_else(interest_bin=='not identified',NA_real_,spells/eligible_spells)) |> ungroup()
wr(dist,'fund_interest_lifetime_distribution_v3.csv')

# Losses are dated as booked; separate recoveries are dated as recovered.
# Recognised losses: count_in_loss_total rows of fund_writeoffs_v3.csv. Write-offs are
# dated in the booking year; recoveries (e.g. Mulder, recovered through a court
# ranking of the insolvent estate) enter negatively in the recovery year.
# The check for exactly 16 positive entries is a regression guard taken from the
# round-4 verifier: its 15 confirmed write-offs plus Debits' 55.33 rd of interest
# written off through the interest account in 1758. The script stops if it fails.
loss <- rd('fund_writeoffs_v3.csv') |> filter(count_in_loss_total)
stopifnot(sum(loss$amount_checked_rixdollars>0,na.rm=TRUE)==16)
lossflows <- bind_rows(loss |> transmute(year,source_row_id,loss_rd=amount_checked_rixdollars),
 loss |> filter(!is.na(recovery_year),recovered_checked_rixdollars>0) |> transmute(year=recovery_year,source_row_id,loss_rd=-recovered_checked_rixdollars)) |> mutate(period=period(year))
wr(lossflows,'fund_loss_cash_timing_v3.csv')
# Loss rates by period: net loss over the summed observed private book (book-years),
# over observed new advances, and per calendar year over the average book.
# calendar_years are the spans 1719-49 (31), 1750-94 (45), 1795-1825 (31) and
# 1686-1718 (33). Missing ledger years add no book exposure; dated journal losses remain in the numerator.
annual <- d |> group_by(year,period,decade) |> summarise(book_rd=sum(book,na.rm=TRUE),missing_closings=sum(is.na(book)),debtors=n(),advances_rd=sum(advance,na.rm=TRUE),.groups='drop')
lossperiod <- lossflows |> group_by(period) |> summarise(net_loss_rd=sum(loss_rd),loss_postings=n(),.groups='drop')
lossrates <- annual |> group_by(period) |> summarise(observed_years=n(),book_years_rd=sum(book_rd),average_private_book_rd=mean(book_rd),principal_advanced_rd=sum(advances_rd),missing_closings=sum(missing_closings),.groups='drop') |>
 left_join(lossperiod,by='period') |> mutate(net_loss_rd=coalesce(net_loss_rd,0),calendar_years=case_when(period=='1719-1749'~31L,period=='1750-1794'~45L,period=='1795-1825'~31L,TRUE~33L),
 observed_year_coverage=observed_years/calendar_years,loss_per_observed_book_year=net_loss_rd/book_years_rd,
 annual_loss_over_average_book=(net_loss_rd/calendar_years)/average_private_book_rd,loss_over_advances=net_loss_rd/principal_advanced_rd)
wr(lossrates,'fund_loss_rates_v3.csv')

# Corrected arrears flag identifies annual payment shortfalls, NOT a dated arrears stock.
# Adjacent TRUE years are observed shortfall runs. Unknown years censor a run.
# Episode loop. A run of adjacent years with arrears_flag TRUE is one episode. When it
# ends, its outcome is: 'gap' if the next year is unobserved; 'lump catch-up' if the
# next year's interest received exceeds that year's due by more than 0.5 rd; 'paid
# annual due' otherwise (a return to paying, not proof the stock was cleared). If the
# next year is the spell's exit year the exit mode decides (widow/heirs, takeover,
# write-off, cash settlement). Runs open at the spell's end take its exit mode.
# arrears_flag is the upstream corrected measure: interest due at 31 December t-1
# tested against cash in t; first and part-year charges and no-charge accounts are
# not assessed (NA).
# LIMITATION: returns to paying are not complete cures (COLLECTION_REPORT).
d$run_length <- 0L
episodes <- list()
for(ix in split(seq_len(nrow(d)),d$spell_id)) {
 run<-0L;start<-NA_integer_
 for(k in seq_along(ix)) {
  i<-ix[k];adj<-k>1 && d$year[i]==d$year[ix[k-1]]+1
  if(run>0 && (!adj || !isTRUE(d$arrears_flag[i]))) {
   z<-ix[k-1];cured<-adj && identical(d$arrears_flag[i],FALSE)
   outcome<-if(!adj)'gap; unresolved' else if(cured && isTRUE(d$interest[i]>d$interest_due_checked[i]/d$unit[i]+.5))'lump catch-up' else if(cured)'paid annual due in cash; stock cure unproved' else 'unassessable; unresolved'
   terminal<-sp[match(d$spell_id[i],sp$spell_id),]
   if(adj && isTRUE(terminal$known_exit) && d$year[i]==terminal$last_year) {
    if(str_detect(terminal$exit_mode,'widow|heir'))outcome<-'widow/heirs'
    else if(str_detect(terminal$exit_mode,'taken over'))outcome<-'debt taken over by new debtor'
    else if(terminal$exit_mode=='written off')outcome<-'written off'
    else if(terminal$exit_mode=='repaid in full' && !cured)outcome<-'cash settlement; stock split unresolved'
   }
   episodes[[length(episodes)+1]]<-tibble(spell_id=d$spell_id[z],start_year=start,end_year=d$year[z],run_length=run,time_to_current=if(cured)d$year[i]-start else NA_real_,outcome=outcome)
   run<-0L
  }
  if(isTRUE(d$arrears_flag[i])) {if(run==0)start<-d$year[i];run<-run+1L;d$run_length[i]<-run}
 }
 if(run>0) {
  z<-tail(ix,1);mode<-sp$exit_mode[match(d$spell_id[z],sp$spell_id)]
  outcome<-case_when(str_detect(mode,'widow|heir')~'widow/heirs',str_detect(mode,'taken over')~'debt taken over by new debtor',mode=='written off'~'written off',mode=='repaid in full'~'cash settlement; stock split unresolved',d$year[z]==1825~'still open',TRUE~'gap or unknown exit')
  episodes[[length(episodes)+1]]<-tibble(spell_id=d$spell_id[z],start_year=start,end_year=d$year[z],run_length=run,time_to_current=NA_real_,outcome=outcome)
 }
}
ep<-bind_rows(episodes) |> mutate(period=period(start_year))
wr(ep,'fund_arrears_episode_outcomes_v3.csv')
eps<-ep |> group_by(period,outcome) |> summarise(episodes=n(),observed_returns_to_current=sum(!is.na(time_to_current)),total_years_to_current=sum(time_to_current,na.rm=TRUE),median_time_to_current=if(all(is.na(time_to_current)))NA_real_ else median(time_to_current,na.rm=TRUE),.groups='drop') |>
 group_by(period) |> mutate(period_episodes=sum(episodes),share=episodes/period_episodes) |> ungroup()
wr(eps,'fund_arrears_episode_summary_v3.csv')
# Book at risk: private book in its first, second or third-plus consecutive arrears
# year, by year and by decade.
risk<-d |> filter(year>=1719) |> group_by(year,decade) |> summarise(book_rd=sum(book,na.rm=TRUE),missing_closings=sum(is.na(book)),
 assessed_book_rd=sum(book[!is.na(arrears_flag)],na.rm=TRUE),one_year_rd=sum(book[run_length==1],na.rm=TRUE),two_year_rd=sum(book[run_length==2],na.rm=TRUE),three_plus_rd=sum(book[run_length>=3],na.rm=TRUE),.groups='drop') |>
 mutate(coverage=assessed_book_rd/book_rd,one_year_share=one_year_rd/book_rd,two_year_share=two_year_rd/book_rd,three_plus_share=three_plus_rd/book_rd)
wr(risk,'fund_at_risk_by_year_v3.csv')
wr(risk |> group_by(decade) |> summarise(years=n(),across(ends_with('_rd'),sum),missing_closings=sum(missing_closings),.groups='drop') |> mutate(coverage=assessed_book_rd/book_rd,one_year_share=one_year_rd/book_rd,two_year_share=two_year_rd/book_rd,three_plus_share=three_plus_rd/book_rd),'fund_at_risk_by_decade_v3.csv')
# Compare next-year known exits, not concurrent transfer years excluded by the flag.
# Arrears-versus-takeover test: for spells with a known exit, status in the year
# before exit (arrears or current) against whether the debt was taken over; Fisher's
# exact test by period. The round-4 verifier replicated the null result.
cross <- d |> filter(!is.na(arrears_flag),year>=1719) |> left_join(sp |> select(spell_id,last_year,exit_mode,known_exit),by='spell_id') |>
 filter(known_exit,year==last_year-1) |> mutate(takeover=str_detect(exit_mode,'taken over'),status=if_else(arrears_flag,'arrears','current'))
ct<-cross |> count(period,status,takeover,name='exits') |> group_by(period,status) |> mutate(denominator=sum(exits),share=exits/denominator) |> ungroup()
wr(ct,'fund_arrears_takeover_crosstab_v3.csv')
tests<-map_dfr(split(cross,cross$period),function(x){tab<-table(factor(x$status,levels=c('current','arrears')),factor(x$takeover,levels=c(FALSE,TRUE)));test<-tryCatch(fisher.test(tab),error=function(e)NULL);tibble(period=x$period[1],n=nrow(x),arrears_takeovers=tab[2,2],arrears_exits=sum(tab[2,]),current_takeovers=tab[1,2],current_exits=sum(tab[1,]),p_value=if(is.null(test))NA_real_ else test$p.value,odds_ratio=if(is.null(test))NA_real_ else unname(test$estimate))})
wr(tests,'fund_arrears_takeover_test_v3.csv')

# Annual cash-flow IRR: no notional cash payment on a noncash takeover.
# Price index: point estimate (index_point) of variant v2_nominal_basic9_1795_offsets
# from the Fourie_Households price project; about 100 in the 1770s, so real values
# are in 1770s rixdollars. No index before 1701. Absolute path: must be bundled or
# documented for a public release.
# LIMITATION: real IRRs are conditional on this fitted price path, which has no price
# quotes 1796-1814; the round-4 verifier did not verify them.
price<-read_csv(file.path(v3_price_data(),'annual_inflation_1700_1834.csv'),show_col_types=FALSE) |>
 filter(variant_id=='v2_nominal_basic9_1795_offsets',year>=1701) |> select(year,index_point)
stopifnot(!anyDuplicated(price$year))
cf<-d |> left_join(price,by='year') |> mutate(net_cash_rd=cash-advance,real_cash_rd=net_cash_rd/index_point*100)
# irr(y, v): internal rate of return of annual net flows v (rd; advances negative,
# receipts positive) dated by calendar year y. Searches 1,000 continuously compounded
# rates z on [log 0.01, log 11], i.e. about -4.6 to 2.4 (annual rates from -99% to
# about +1000%), for one sign change of the net present value, refines it with
# uniroot and returns exp(z) - 1. NA when a flow is missing, there is no sign change,
# or there is more than one root on the grid. Cash is dated to the year only.
irr<-function(y,v) {
 if(anyNA(v)||length(v)<2||!any(v<0)||!any(v>0))return(NA_real_)
 t<-y-min(y);f<-function(z)sum(v*exp(-z*t));grid<-seq(log(.01),log(11),length.out=1000);vv<-vapply(grid,f,numeric(1));hit<-which(head(vv,-1)*tail(vv,-1)<0)
 if(length(hit)!=1)return(NA_real_)
 exp(uniroot(f,c(grid[hit],grid[hit+1]))$root)-1
}
# Realised cash IRRs only for complete cash spells repaid in full to a zero balance.
# below_contract counts IRRs under the contractual 6%: no loan in the transcription
# states a lower rate (round-1 verifier, check 4).
# LIMITATION: the eligible sample is highly selected (fund_irr_selection_v3.csv); the
# medians describe complete cash histories, not the whole book.
irrs<-map_dfr(split(cf,cf$spell_id),function(x){q<-sp[match(x$spell_id[1],sp$spell_id),];eligible<-isTRUE(q$complete_cash) && q$exit_mode=='repaid in full' && isTRUE(q$last_closing==0)
 tibble(spell_id=x$spell_id[1],entry_period=q$entry_period,eligible=eligible,years=nrow(x),cash_out_rd=sum(x$advance),cash_in_rd=safe_sum(x$cash),nominal_irr=if(eligible)irr(x$year,x$net_cash_rd) else NA_real_,real_irr=if(eligible)irr(x$year,x$real_cash_rd) else NA_real_,reason=q$qualification)
})
wr(irrs,'fund_realised_irr_spells_v3.csv');wr(cf |> semi_join(filter(irrs,eligible),by='spell_id') |> select(spell_id,year,advance,cash,net_cash_rd,index_point,real_cash_rd),'fund_realised_irr_cashflows_v3.csv')
irrsum<-irrs |> group_by(entry_period) |> summarise(all_spells=n(),qualified=sum(eligible),nominal_identified=sum(!is.na(nominal_irr)),real_identified=sum(!is.na(real_irr)),qualification_share=qualified/all_spells,nominal_median=median(nominal_irr,na.rm=TRUE),real_median=median(real_irr,na.rm=TRUE),nominal_q25=quantile(nominal_irr,.25,na.rm=TRUE),nominal_q75=quantile(nominal_irr,.75,na.rm=TRUE),real_q25=quantile(real_irr,.25,na.rm=TRUE),real_q75=quantile(real_irr,.75,na.rm=TRUE),below_contract=sum(nominal_irr<.06,na.rm=TRUE),contractual_rate=.06,.groups='drop')
wr(irrsum,'fund_realised_irr_summary_v3.csv')
wr(sp |> left_join(irrs |> select(spell_id,eligible),by='spell_id') |> group_by(entry_period,eligible) |> summarise(spells=n(),median_duration=median(n_years),median_advance=median(advance_rd),known_exits=sum(known_exit),gap_spells=sum(!continuous),.groups='drop'),'fund_irr_selection_v3.csv')

# Turnover by year and decade: new cash entries, takeover entries (incoming transfer
# or accepted takeover event, valued at the transferred claim or opening balance),
# exits, and the book held by debtors of 10+ and 20+ years' tenure.
turn<-d |> left_join(sp |> select(spell_id,first_year,last_year,known_exit,exit_mode),by='spell_id') |>
 mutate(tenure=year-first_year,new_entry=year==first_year & advance>0,takeover_entry=year==first_year & (transferred_in>0|takeover_event),
 takeover_claim_rd=transferred_in_rixdollars+if_else(takeover_event & transferred_in==0,opening_balance_checked_rixdollars,0),
 exit=year==last_year & (exit_mode %in% c('repaid in full','written off')|str_detect(exit_mode,'^taken over'))) |>
 group_by(year,period,decade) |> summarise(debtors=n(),book_rd=sum(book,na.rm=TRUE),missing_closings=sum(is.na(book)),new_advance_accounts=sum(advance>0),new_entries=sum(new_entry),takeover_entries=sum(takeover_entry),exits=sum(exit),
 new_advance_rd=sum(advance,na.rm=TRUE),takeover_in_rd=sum(takeover_claim_rd,na.rm=TRUE),takeover_missing_value=sum(is.na(takeover_claim_rd)),
 exit_opening_book_rd=sum(opening_balance_checked_rixdollars[exit],na.rm=TRUE),exit_missing_openings=sum(is.na(opening_balance_checked_rixdollars[exit])),
 tenure10_book_rd=sum(book[tenure>=10],na.rm=TRUE),tenure20_book_rd=sum(book[tenure>=20],na.rm=TRUE),.groups='drop') |>
 mutate(new_entry_share=new_entries/debtors,takeover_entry_share=takeover_entries/debtors,exit_share=exits/debtors,new_value_share=new_advance_rd/book_rd,takeover_value_share=takeover_in_rd/book_rd,exit_value_share=exit_opening_book_rd/book_rd,tenure10_share=tenure10_book_rd/book_rd,tenure20_share=tenure20_book_rd/book_rd)
wr(turn,'fund_turnover_by_year_v3.csv')
turndec<-turn |> group_by(decade) |> summarise(observed_years=n(),across(c(debtors,book_rd,missing_closings,new_advance_accounts,new_entries,takeover_entries,exits,new_advance_rd,takeover_in_rd,takeover_missing_value,exit_opening_book_rd,exit_missing_openings,tenure10_book_rd,tenure20_book_rd),sum),.groups='drop') |>
 mutate(new_entry_share=new_entries/debtors,takeover_entry_share=takeover_entries/debtors,exit_share=exits/debtors,new_value_share=new_advance_rd/book_rd,takeover_value_share=takeover_in_rd/book_rd,exit_value_share=exit_opening_book_rd/book_rd,tenure10_share=tenure10_book_rd/book_rd,tenure20_share=tenure20_book_rd/book_rd)
wr(turndec,'fund_turnover_by_decade_v3.csv')
# Cohort summary by entry period: lifetime interest received over charges on
# identified spells; principal recovered in cash or transferred at face value.
cohort<-sp |> group_by(entry_period) |> summarise(spells=n(),known_exits=sum(known_exit),lifetime_interest_spells=sum(lifetime_interest_eligible),lifetime_interest_rd=sum(lifetime_interest_received_rd[lifetime_interest_eligible]),lifetime_charge_rd=sum(charge_rd[lifetime_interest_eligible]),
 principal_identified_spells=sum(!is.na(principal_cash_rd)),principal_advanced_identified_rd=sum(advance_rd[!is.na(principal_cash_rd)]),principal_cash_recovered_rd=sum(principal_cash_rd,na.rm=TRUE),principal_transferred_full_value_rd=sum(principal_transferred_full_value_rd,na.rm=TRUE),principal_written_off_rd=sum(principal_written_off_rd,na.rm=TRUE),
 known_exit_advance_rd=sum(advance_rd[known_exit],na.rm=TRUE),known_exit_transferred_claim_rd=sum(transfer_out_rd[known_exit],na.rm=TRUE),.groups='drop') |>
 mutate(lifetime_interest_rate=ratio(lifetime_interest_rd,lifetime_charge_rd),principal_cash_recovery_rate=ratio(principal_cash_recovered_rd,principal_advanced_identified_rd),principal_recovery_rate=ratio(principal_cash_recovered_rd+principal_transferred_full_value_rd,principal_advanced_identified_rd),principal_spell_coverage=ratio(principal_identified_spells,known_exits),principal_amount_coverage=ratio(principal_advanced_identified_rd,known_exit_advance_rd))
wr(cohort,'fund_collection_by_cohort_v3.csv')

# md(): render a data frame as a Markdown table (numbers to 4 decimals).
md<-function(x) {x<-as.data.frame(x);for(j in seq_along(x))if(is.numeric(x[[j]]))x[[j]]<-round(x[[j]],4);c(paste('|',paste(names(x),collapse=' | '),'|'),paste('|',paste(rep('---',ncol(x)),collapse=' | '),'|'),apply(x,1,function(r)paste('|',paste(r,collapse=' | '),'|')))}
# lending supplies the 1770s new-lending row of COLLECTION_REPORT. adv and a1770 are
# read but used nowhere in this script or the files it sources (dead reads that still
# appear as inputs in the manifest).
adv<-rd('fund_25_carried_balances_before_after_v3.csv');a1770<-rd('fund_1770s_advance_audit_v3.csv');lending<-rd('fund_new_lending_by_decade_v3.csv')
# Continue in the same session: the sourced files use d, s, sp, post, loss,
# lossflows, annual, ep, cf, irr, irrs, irrsum and md defined above.
source('src/R/77_lifetime_collection_v3.R')
