local({
 a<-grep('^--file=',commandArgs(FALSE),value=TRUE)
 p<-if(length(a))dirname(normalizePath(sub('^--file=','',a[1]),winslash='/',mustWork=FALSE)) else getwd()
 candidates<-c(file.path(Sys.getenv('CHURCH_CREDIT_ROOT'),'src/R/config_v3.R'),file.path(p,'config_v3.R'),file.path(p,'src/R/config_v3.R'),file.path(getwd(),'src/R/config_v3.R'))
 hit<-candidates[file.exists(candidates)];if(!length(hit))stop('Cannot find config_v3.R; set CHURCH_CREDIT_ROOT.')
 source(hit[1],local=.GlobalEnv)
})
source('src/R/text_keys_v3.R')
# =====================================================================================
# 77_lifetime_collection_v3.R -- lifetime collection, accrued stock and loss bounds
# =====================================================================================
# Not run on its own: sourced at the end of 77_collection_and_loss_v3.R (pipeline
# stage 11) and uses its objects (d, s, sp, post, loss, lossflows, annual, ep, cf,
# irr, irrs, md, rd, wr, period, safe_sum). It sources 77_interest_tracing_v3.R and
# 76_round4_validation_v3.R in turn.
# Purpose: (1) infer principal and the accrued-interest stock in each account-year
# from the 6% simple-interest identity; (2) reconstruct the interest share of cash in
# years the upstream allocation left unidentified; (3) lifetime audits per spell and
# per debt chain; (4) annual payment measures, overdue interest before exit and
# face-value IRRs; (5) a screen of vanished balances and loss upper bounds A and B;
# (6) the fund-wide stock-flow envelope of lifetime collection, the headline estimand
# (COLLECTION_REPORT: 96.89 to 99.34 per cent, 1719-1825).
# Extra inputs: output/data/v3/debtor_transfers_v3.csv and debtor_account_years_v3.csv
# (re-read in full for the later-balance screen). Outputs: the fund_* CSVs named in
# the wr() calls. fund_collection_year_audit_v3.csv overwrites the version written by
# 77_collection_and_loss_v3.R; fund_collection_rates_v3.csv is an exact copy of
# fund_lifetime_stockflow_bounds_v3.csv kept under an older file name.
#
# Sourced by 77_collection_and_loss_v3.R. Production inference never reads a
# verification verdict. Annual allocations are conditional on simple 6% interest.
# Unobserved gap payments and face-value transfers are never labelled cash.
# Principal and accrued interest per account-year. Interest was simple, at 6% a year,
# charged (debited) at the year end and left in the balance until paid. In a year with
# no advance or transfer whose charge equals (within 0.01 rd) the previous or next
# observed row's charge in that spell (even across a gap), principal is inferred as P = charge / 0.06
# and accrued unpaid interest A = closing balance - P (discarded if below -0.5 rd,
# i.e. the identity fails). overdue = A beyond the current year's charge, which is not
# yet due. Pprev/Pnext carry P from the adjacent calendar year only.
# LIMITATION: the stable-6% principal is an inference, not a reading; accounts with
# changing or part-year charges stay uncovered (see coverage below).
d <- d |> group_by(spell_id) |> mutate(first_year=min(year),last_year=max(year),
 prev_year=lag(year),next_year=lead(year),pch=lag(charge),nch=lead(charge),
 stable=advance==0 & transferred_in_rixdollars==0 & transferred_out_rixdollars==0,
 full=charge>0 & (coalesce(abs(charge-pch)<.01,FALSE)|coalesce(abs(charge-nch)<.01,FALSE)) & stable,
 P=if_else(full,charge/.06,NA_real_),A=book-P,
 P=if_else(coalesce(A>=-.5,FALSE),P,NA_real_),A=if_else(coalesce(A>=-.5,FALSE),pmax(0,A),NA_real_),
 overdue=pmax(0,A-charge),Pprev=if_else(prev_year==year-1,lag(P),NA_real_),
 Pnext=if_else(next_year==year+1,lead(P),NA_real_),
 Popen=Pprev,Pclose=if_else(abs(book)<.01,0,coalesce(P,Pnext))) |> ungroup()
# Accrued and overdue stock as shares of the covered private book, by year. The
# implied_*_whole_book columns scale the covered share to the full book.
stock <- d |> filter(book>0) |> group_by(year) |> summarise(accounts=n(),book_rd=sum(book),
 covered_accounts=sum(!is.na(A)),covered_book_rd=sum(book[!is.na(A)]),
 accrued_rd=sum(A,na.rm=TRUE),overdue_rd=sum(overdue,na.rm=TRUE),.groups='drop') |>
 mutate(coverage=covered_book_rd/book_rd,accrued_share=accrued_rd/covered_book_rd,
 overdue_share=overdue_rd/covered_book_rd,implied_accrued_whole_book=accrued_share*book_rd,
 implied_overdue_whole_book=overdue_share*book_rd)
wr(stock,'fund_accrued_interest_stock_v3.csv')

# Literal term lengths in settlement descriptions; 30-day months/360-day year.
# duration(txt): length of an interest term stated in a posting, in years. Dutch
# number words (een ... derthien, with old spellings vyf, ses, neegen, thien, elff)
# become digits; then 'N jaar/jaren' (years), 'N maand' or 'N /m' (months) and
# 'N dag/daag' or 'N /d' (days) are added. E.g. 'intrest over een jaar en ses
# maanden' (interest for one year and six months) gives 1.5. Only the first match of
# each unit counts; NA when no term is stated.
source('src/R/wording_rules_v3.R')
duration <- duration_v3
# Explicit transfers out with an identified receiving account (upstream transfer
# classification), used to infer the principal passed to successors.
transfer_evidence<-rd('debtor_transfers_v3.csv') |> filter(category=='transfer_out',!is.na(matched_account_id))
# Interest reconstruction per account-year, rule by rule (descriptions in the
# allocation_basis column):
#  1. Literal wording of each cash credit. A posting classed interest_paid, or a
#     receipt 'per cassa' (by cash) stating a term without mentioning capital, is
#     interest. A principal_repaid posting, or capital 'afgelegd'/'afgekort' (paid
#     down) without interest wording, is principal. A line naming capital, interest and
#     a term takes its interest from the principal written in the text ('van 2000:' =
#     on 2000 [guilders]) at 6% x term, else from the settlement identity cash =
#     P x (1 + 0.06 x term), else from the adjacent year's principal. Used only if
#     every cash line is read and the total does not exceed cash.
#  2. No cash at all: interest received is zero (book transfers are not cash). This
#     overrides rule 1.
#  3. Otherwise, if still unset, the upstream identified allocation.
#  4. If no earlier allocation is set, a single dated part-year charge in a closing year
#     (e.g. dated 'ult. Junij', end of June) implies principal = charge /
#     (0.06 x elapsed); used only if that is a round multiple of 10 ledger guilders.
#     FIX 5: zero cash and previously identified allocations take precedence.
#  5-10 apply only while no value is set: cash less the change in principal
#     inferred from adjacent stable 6% charges; same-year advance and full settlement
#     (cash - advance); at a takeover, all cash is interest if the transferred claim
#     equals the inferred principal (own, or the matched successors' first full-year
#     principal), or, interest-first, if cash is at most one year's 6% plus 0.025 rd;
#     unchanged principal with charges stable within 1%.
# If every rule fails: lower bound = explicit interest receipts, upper bound = all cash.
# Tolerances: 0.01 rd for identities, 0.5 rd for balance reconciliation, 0.025 rd
# (about one post-1744 stuiver, 1/48 rd) for cash against one year's interest.
# LIMITATION: rules 4-10 are conditional allocations under the 6% simple-interest
# assumption, listed as qualified in COLLECTION_REPORT.
posting_allocations_v3<-list()
allocation <- map_dfr(seq_len(nrow(d)),function(i){
 z<-d[i,];e<-post[post$account_id==z$account_id,];k<-tolower(ascii_v3(e$description_raw))
 cashrows<-which(e$side=='credit' & e$category %in% c('interest_paid','principal_repaid','unallocated_receipt','mixed_repayment'))
 values<-rep(NA_real_,length(cashrows));basis<-rep('',length(cashrows))
 for(h in seq_along(cashrows)) {
  j<-cashrows[h];txt<-k[j];term<-duration(txt)
  # An unread abbreviated year component must not disappear merely because a
  # month component is readable (e.g. "7 j: 5 m:"). Leave the literal term
  # unallocated; independent principal/balance reconstruction can still apply.
  if(grepl('[0-9]\\s*j:',txt,perl=TRUE))term<-NA_real_
  # FIX 5: recognise capital words and cap:l, cap:t, capit:l and capt: abbreviations.
  cap<-capital_wording_v3(txt);int<-grepl('intrest|interest|interess|rent',txt)
  if(e$category[j]=='interest_paid' || (!cap && !is.na(term) && grepl('cassa',txt))) {values[h]<-e$rd[j];basis[h]<-'Explicit interest or cash for stated interest term'}
  if(e$category[j]=='principal_repaid' || (cap && !int && grepl('af[f]?legg|af[f]?kort',txt))) {values[h]<-0;basis[h]<-'Explicit principal reduction'}
  if(cap && int && !is.na(term)) {
   values[h]<-NA_real_
   principal<-str_match(txt,'van\\s*[^0-9]*([0-9]+):')[,2]
   repaid<-principal_reduction_v3(txt)
   if(is.finite(repaid) && repaid/z$unit<=e$rd[j]){values[h]<-e$rd[j]-repaid/z$unit;basis[h]<-'Cash less explicitly stated capital repaid; stated term is not on repaid principal'}
   if(is.na(values[h]) && !is.na(principal)){values[h]<-as.numeric(principal)/z$unit*.06*term;basis[h]<-'Explicit principal and paid interest term'}
   # A complete same-year cash origin identifies the repayment directly. A
   # receipt can settle two advances while its term applies to only one (e.g.
   # an interest-bearing loan plus a custing); do not apply that term to both.
   if(is.na(values[h]) && length(cashrows)==1 && isTRUE(z$opening_balance_checked_rixdollars==0 && z$advance>0 && z$book==0 && z$transferred_in_rixdollars==0 && z$transferred_out_rixdollars==0 && abs(z$cash-z$advance-z$charge)<.01)){values[h]<-z$cash-z$advance;basis[h]<-'Same-year cash origin and settlement identity'}
   if(is.na(values[h]) && isTRUE(z$book==0) && length(cashrows)==1 && z$transferred_out_rixdollars==0){values[h]<-e$rd[j]*(.06*term)/(1+.06*term);basis[h]<-'Settlement = principal times (1 + 6% times stated term)'}
   if(is.na(values[h]) && is.finite(z$Pprev)){values[h]<-z$Pprev*.06*term;basis[h]<-'Stated term at adjacent full-year principal'}
  }
  separate_reduction<-principal_reduction_v3(txt)
  if(int && is.finite(separate_reduction) && separate_reduction/z$unit<=e$rd[j]){values[h]<-e$rd[j]-separate_reduction/z$unit;basis[h]<-'Cash less explicitly stated capital repaid; stated term is not on repaid principal'}
 }
 literal<-isTRUE(length(values)>0 && all(is.finite(values)) && all(values>=-.01) && sum(values)<=z$cash+.01)
 if(length(cashrows))posting_allocations_v3[[length(posting_allocations_v3)+1L]]<<-tibble(account_id=z$account_id,year=z$year,raw_debtor_name=z$raw_debtor_name,source_row_id=e$source_row_id[cashrows],side=e$side[cashrows],description_raw=e$description_raw[cashrows],amount_raw=e$amount_raw[cashrows],cash_rd=e$rd[cashrows],interest_literal_rd=values,principal_literal_rd=e$rd[cashrows]-values,basis=basis,annual_literal_accepted=literal)
 val<-if(literal)sum(values) else NA_real_;why<-if(literal)paste(unique(basis),collapse='; ') else ''
 if(isTRUE(z$cash==0)){val<-0;why<-'No cash receipt; noncash credits do not count'}
 if(is.na(val) && z$identified){val<-z$interest;why<-'Previously identified explicit/checked allocation'}
 # A final charge dated within the year can identify that year's principal.
 # Tests one dated charge, zero closing book, no new advance or incoming transfer and a
 # complete cash/transfer settlement. Explicit term wording takes precedence.
 ci<-which(e$side=='debit' & e$category=='interest_charged')
 if(is.na(val) && isTRUE(z$book==0 && z$advance==0 && z$transferred_in_rixdollars==0) && length(ci)==1) {
  date<-tolower(e$date_raw[ci]);months<-c('jan','feb','maa','apr','mei|meij|maij','jun','jul','aug','sep|7ber','oct|8ber','nov|9ber','dec|xber')
  mo<-which(vapply(months,function(m)grepl(m,date),logical(1)))
  day<-suppressWarnings(as.numeric(str_extract(date,'[0-9]+')))
  elapsed<-duration(k[ci]);if(is.na(elapsed) && length(mo)==1) {
   if(grepl('ult',date))day<-30
   if(!is.na(day))elapsed<-(mo-1+pmin(day,30)/30)/12
  }
  if(is.finite(elapsed) && elapsed>0 && elapsed<1) {
   pp<-z$charge/(.06*elapsed)
   # Require a round historical principal, rather than force arbitrary timing.
   round_principal<-abs(pp*z$unit/10-round(pp*z$unit/10))<.001
   if(round_principal && z$transferred_out_rixdollars==0 && z$cash>=pp){val<-z$cash-pp;why<-'Final dated part-year charge implies round principal at 6%; cash less principal'}
   if(round_principal && abs(z$transferred_out_rixdollars-pp)<.01){val<-z$cash;why<-'Final dated charge identifies principal equal to transferred claim; cash is interest'}
  }
 }
 reco<-z$cash-(z$Popen+z$advance-z$Pclose)
 if(is.na(val) && isTRUE(z$transferred_in_rixdollars==0 && z$transferred_out_rixdollars==0 && reco>=-.5 && reco<=z$cash+.5 && reco<=pmax(0,z$opening_balance_checked_rixdollars-z$Popen)+z$charge+.5)){
  val<-pmax(0,reco);why<-'Cash less change in principal inferred from adjacent stable full-year 6% charges'
 }
 if(is.na(val) && isTRUE(z$opening_balance_checked_rixdollars==0 && z$advance>0 && z$book==0 && z$transferred_in_rixdollars==0 && z$transferred_out_rixdollars==0 && abs(z$cash-z$advance-z$charge)<.01)){
  val<-z$cash-z$advance;why<-'Same-year cash origin and settlement identity'
 }
 # Transfer at independently inferred principal: all residual cash is interest.
 if(is.na(val) && isTRUE(z$Pprev>0 && z$book==0 && abs(z$transferred_out_rixdollars-z$Pprev)<.01 && z$transferred_in_rixdollars==0 && z$advance==0)){
  val<-z$cash;why<-'Transfer equals independently inferred principal; residual cash is interest'
 }
 if(is.na(val) && isTRUE(z$book==0 && z$transferred_out_rixdollars>0 && z$advance==0)) {
  ee<-transfer_evidence |> filter(account_id==z$account_id)
  ids<-d$spell_id[match(ee$matched_account_id,d$account_id)]
  pp<-map_dbl(ids,function(id){a<-d |> filter(spell_id==id,year>=z$year,year<=z$year+2,!is.na(P)) |> arrange(year);if(nrow(a))a$P[1] else NA_real_})
  if(length(pp)>0 && all(is.finite(pp)) && abs(sum(pp)-z$transferred_out_rixdollars)<.01) {
   val<-z$cash;why<-'Matched successor full-year charges identify transferred principal; residual cash is interest'
  }
 }
 if(is.na(val) && isTRUE(z$Pprev>0 && z$book==0 && z$transferred_out_rixdollars>=z$Pprev && z$cash<=z$Pprev*.06+.025 && z$transferred_in_rixdollars==0 && z$advance==0)){
  val<-z$cash;why<-'Conditional interest-first cash allocation at takeover; transferred claim retains full inferred principal'
 }
 if(is.na(val) && isTRUE(z$P>0 && z$prev_year==z$year-1 && abs(z$charge-z$pch)<=.01*z$charge && z$stable && z$cash<=pmax(0,z$opening_balance_checked_rixdollars-z$P)+z$charge+.025)){
  val<-z$cash;why<-'Conditional unchanged principal: adjacent full-year charges differ by under 1%, with no funding/transfer; cash within accrued interest'
 }
 tibble(account_id=z$account_id,interest_reconstructed=val,allocation_basis=why,
  interest_cash_lower=if(is.na(val))z$explicit_interest else val,
  interest_cash_upper=if(is.na(val))z$cash else val)
})
wr(bind_rows(posting_allocations_v3),'fund_posting_interest_allocations_v3.csv')
# Attach the reconstruction; account_id is unique per account-year.
d<-d |> left_join(allocation,by='account_id')
wr(d |> select(account_id,spell_id,debt_chain_id,year,raw_debtor_name,charge,cash,identified,interest,interest_reconstructed,allocation_basis,interest_cash_lower,interest_cash_upper,P,A,overdue,Popen,Pclose,checked_lines_json),'fund_collection_year_audit_v3.csv')
wr(d |> filter(!identified,!is.na(interest_reconstructed)) |> select(account_id,year,raw_debtor_name,charge,cash,interest_reconstructed,allocation_basis),'fund_recovered_interest_years_v3.csv')

# All spells and all existing strictly matched chains, including unresolved ones.
# Cash-minus-principal identity is used only for complete balanced cash histories.
# life(key): lifetime audit grouped by 'spell_id' or 'debt_chain_id' (a strict chain
# follows one debt through accepted takeovers and successions). Per unit: observed
# charges; cash interest lower/upper (summed annual bounds, replaced by the exact
# identity value for a single complete cash spell); interest inherited in the first
# opening (0 for a zero opening, opening - P when P is known, else unknown); own
# charges collected net of inherited interest; terminal claim and accrued stock;
# transfers out; booked losses.
# LIMITATION: debt-chain links are lower bounds (a successor cannot always be
# identified), so chain lifetimes can be cut short; an unknown inherited stock sets
# the lower own-charge figure to zero.
life <- function(key) {
 d |> group_by(across(all_of(key))) |> group_modify(~{
  x<-.x |> arrange(year,account_id);if(key=='spell_id')x$spell_id<-.y$spell_id
  ss<-s[s$spell_id %in% unique(x$spell_id),]
  a<-x |> filter(year==min(year));z<-x |> filter(year==max(year))
  q<-sp[sp$spell_id %in% unique(x$spell_id),]
  exact<-nrow(q)==1 && isTRUE(q$lifetime_cash_identity)
  c0<-sum(x$charge,na.rm=TRUE);lo<-sum(x$interest_cash_lower,na.rm=TRUE);hi<-safe_sum(x$interest_cash_upper)
  if(exact)lo<-hi<-q$cash_rd-q$advance_rd
  inherited<-if(isTRUE(all(a$opening_balance_checked_rixdollars==0)))0 else NA_real_
  if(is.na(inherited) && nrow(a)==1 && is.finite(a$P))inherited<-pmax(0,a$opening_balance_checked_rixdollars-a$P)
  tibble(first_year=min(x$year),last_year=max(x$year),entry_period=period(min(x$year)),spells=n_distinct(x$spell_id),
   charge_observed_rd=c0,charge_missing_years=sum(is.na(x$charge)),calendar_gaps=max(x$year)-min(x$year)+1-n_distinct(x$year),
   cash_interest_lower_rd=lo,cash_interest_upper_rd=hi,initial_inherited_interest_rd=inherited,
   collected_own_charge_lower_rd=if(is.na(inherited))0 else pmin(c0,pmax(0,lo-inherited)),
   collected_own_charge_upper_rd=pmin(c0,hi),
   closing_claim_rd=safe_sum(z$book),closing_accrued_estimate_rd=safe_sum(z$A),
   transfer_claim_out_rd=sum(x$transferred_out_rixdollars,na.rm=TRUE),
   booked_claim_loss_rd=sum(q$booked_loss_rd,na.rm=TRUE),
   exact_cash_identity=exact,unresolved_allocations=sum(is.na(x$interest_reconstructed)),
   exit_modes=paste(unique(ss$exit_mode),collapse=';'),
   qualification=if(exact)'Complete cash identity' else 'Conditional annual allocations; inherited interest, unmatched transfers and missing years remain explicit; terminal claims are not cash')
 }) |> ungroup()
}
lifesp<-life('spell_id');lifech<-life('debt_chain_id')
wr(lifesp,'fund_lifetime_spells_v3.csv');wr(lifech,'fund_lifetime_chains_v3.csv')
lifeperiod<-lifesp |> group_by(entry_period) |> summarise(spells=n(),charges_rd=sum(charge_observed_rd),
 cash_interest_lower_rd=sum(cash_interest_lower_rd),cash_interest_upper_rd=safe_sum(cash_interest_upper_rd),
 exact_spells=sum(exact_cash_identity),unknown_inherited_spells=sum(is.na(initial_inherited_interest_rd)),
 gap_spells=sum(calendar_gaps>0),.groups='drop')
wr(lifeperiod,'fund_lifetime_by_entry_period_v3.csv')

# Annual statistics retain the original eligibility definition for comparison.
# shortfall_share: assessed account-years with an annual shortfall (arrears_flag).
# The cash/charge ratios here are timing measures, not collection rates.
# aligned: charge in t-1 against interest received in t over consecutive identified
# years (round-4 verifier: 87 / 91 / 95 per cent).
annual_measures<-d |> filter(year>=1719) |> group_by(period) |> summarise(
 assessed_years=sum(!is.na(arrears_flag)),shortfall_years=sum(arrears_flag,na.rm=TRUE),
 shortfall_share=shortfall_years/assessed_years,
 original_identified_cash_charge_ratio=sum(interest[identified])/sum(charge[identified]),
 reconstructed_cash_charge_ratio=sum(interest_reconstructed,na.rm=TRUE)/sum(charge[!is.na(interest_reconstructed)],na.rm=TRUE),
 reconstructed_excluding_entry=sum(interest_reconstructed[year>first_year],na.rm=TRUE)/sum(charge[year>first_year & !is.na(interest_reconstructed)],na.rm=TRUE),.groups='drop')
aligned<-d |> group_by(spell_id) |> mutate(due=lag(charge),both=identified & lag(identified) & year==lag(year)+1,
 due_not_initial=lag(year)>first_year) |> ungroup() |> filter(year>=1719,both) |>
 group_by(period) |> summarise(aligned_years=n(),cash_t1=sum(interest),charge_t=sum(due),
 aligned_ratio=cash_t1/charge_t,aligned_excluding_initial=sum(interest[due_not_initial])/sum(due[due_not_initial]),.groups='drop')
annual_measures<-annual_measures |> left_join(aligned,by='period')
wr(annual_measures,'fund_annual_payment_measures_v3.csv')
# Return-to-paying rates of arrears episodes that start in 1719 or later.
episode_rates<-ep |> filter(start_year>=1719) |> group_by(period) |> summarise(episodes=n(),
 returned=sum(!is.na(time_to_current)),within_one=sum(time_to_current<=1,na.rm=TRUE),
 return_share=returned/episodes,within_one_share=within_one/episodes,median_years=median(time_to_current,na.rm=TRUE),.groups='drop')
wr(episode_rates,'fund_annual_shortfall_return_rates_v3.csv')

# Overdue interest, in years of charge, in the last observed pre-exit year, by exit
# mode, for exits before 1825. Tests whether takeovers passed on arrears
# (evergreening); the verifier found takeovers carried less overdue interest.
pre<-d |> inner_join(sp |> select(spell_id,exit_mode,exit_year=last_year),by='spell_id') |>
 filter(year<exit_year,year>=1719,exit_year<1825,exit_mode=='repaid in full'|exit_mode=='written off'|str_detect(exit_mode,'taken over')) |>
 group_by(spell_id) |> slice_max(year,n=1,with_ties=FALSE) |> ungroup() |> filter(charge>0) |>
 mutate(mode=case_when(exit_mode=='repaid in full'~'repaid in cash',exit_mode=='written off'~'written off',TRUE~'taken over'),overdue_years=overdue/charge)
wr(pre |> select(account_id,spell_id,year,mode,A,overdue,charge,overdue_years),'fund_overdue_before_exit_detail_v3.csv')
overdue_exit<-pre |> group_by(mode) |> summarise(spells=n(),assessed=sum(!is.na(overdue_years)),mean_years_overdue=mean(overdue_years,na.rm=TRUE),share_over_one=mean(overdue_years>1,na.rm=TRUE),.groups='drop')
wr(overdue_exit,'fund_overdue_before_exit_v3.csv')
# The same comparison using any arrears flag in the three years before exit.
cross3<-d |> inner_join(sp |> select(spell_id,exit_mode,exit_year=last_year,known_exit),by='spell_id') |>
 filter(known_exit,year>=1719,year>=exit_year-3,year<exit_year) |> group_by(spell_id) |>
 summarise(year=max(year),assessed=any(!is.na(arrears_flag)),arrears=any(arrears_flag,na.rm=TRUE),takeover=any(str_detect(exit_mode,'taken over')),.groups='drop') |> filter(assessed) |> mutate(period=period(year))
wr(cross3 |> count(period,arrears,takeover),'fund_arrears_takeover_three_year_crosstab_v3.csv')

# Face-value IRRs for continuous spells with an observed cash origin from 1701 that
# end in repayment, write-off, takeover or end of data. Transfers out count as
# receipts at face value; a claim open in 1825, or a takeover with no recorded
# transfer amount, is valued at its closing balance.
# LIMITATION: face value is not realised cash; real IRRs depend on the price path.
face<-map_dfr(split(cf,cf$spell_id),function(x){q<-sp[match(x$spell_id[1],sp$spell_id),]
 eligible<-isTRUE(q$first_opening==0 && first(x$advance)>0 && q$transfer_in_rd==0 && q$continuous && q$first_year>=1701) &&
  (q$exit_mode %in% c('repaid in full','written off','censored (end of data)') || str_detect(q$exit_mode,'taken over'))
 if(!eligible)return(NULL)
 v<-x$net_cash_rd+x$transferred_out_rixdollars
 if(q$last_year==1825 || (str_detect(q$exit_mode,'taken over') && sum(x$transferred_out_rixdollars)==0))v[length(v)]<-v[length(v)]+last(x$book)
 tibble(spell_id=x$spell_id[1],entry_period=q$entry_period,exit_mode=q$exit_mode,
 qualified_cash=irrs$eligible[match(x$spell_id[1],irrs$spell_id)],nominal_irr=irr(x$year,v),real_irr=irr(x$year,v/x$index_point*100),
 qualification='Takeover/terminal claim valued at face, not realised cash. Real IRR depends on fitted price path.')
})
wr(face,'fund_irr_face_value_spells_v3.csv')
facesum<-face |> group_by(entry_period,qualified_cash) |> summarise(spells=n(),identified=sum(!is.na(nominal_irr)),nominal_median=median(nominal_irr,na.rm=TRUE),real_median=median(real_irr,na.rm=TRUE),.groups='drop')
wr(facesum,'fund_irr_face_value_summary_v3.csv')

# Screen vanished positive balances in the final panel, not the verifier's list.
# Suspected-loss screen: endpoints of spells with an 'unknown' or gap-censored exit,
# 1719-1824, still owing more than 0.5 rd. Bound A flags those at least two years'
# charge overdue at the last assessment, or with poverty wording anywhere in the
# account ('armoede', poverty, as in 'wegens desselfs armoede', on account of his
# poverty: interest stopped as a concession); bound B adds endpoints where the charge
# had stopped (charge 0).
historyP<-d |> group_by(spell_id) |> summarise(last_P=if(any(!is.na(P)))tail(na.omit(P),1) else NA_real_,
 last_assessed_accrued=if(any(!is.na(A)))tail(na.omit(A),1) else NA_real_,
 last_assessed_overdue=if(any(!is.na(overdue)))tail(na.omit(overdue),1) else NA_real_,
 stock_assessment_year=if(any(!is.na(A)))tail(year[!is.na(A)],1) else NA_real_,
 poverty_history=any(str_detect(str_to_lower(checked_lines_json),'armoede')),.groups='drop')
lastobs<-d |> group_by(spell_id) |> slice_max(year,n=1,with_ties=FALSE) |> ungroup() |>
 left_join(historyP,by='spell_id') |>
 left_join(s |> select(spell_id,exit_mode),by='spell_id') |>
 filter(year>=1719,year<1825,exit_mode %in% c('unknown','censored (gap)'),book>.5) |>
 mutate(poverty=poverty_history,
  accrued_estimate=coalesce(A,last_assessed_accrued),overdue_years=if_else(charge>0,last_assessed_overdue/charge,NA_real_),
  bound_A=coalesce(overdue_years>=2,FALSE)|poverty,
  bound_B=bound_A|coalesce(charge==0,FALSE),
  evidence='Unmatched endpoint; last assessable accrued/overdue stock retained with its assessment year; overdue/current charge is a screening proxy, not a dated arrears age')
# Match the verifier's sensitivity scope: possible later balances are listed
# separately, not asserted to be identity links or genuine repayment.
# possible_later_balance: within the next three ledger years another spell opens at
# the same balance (within 0.02 rd), or under a shared name token (4+ letters; common
# first names and 'weduwe', 'wijlen', 'jonge', 'oude', 'huisvrouw' ignored) at
# 0.8-1.6 times the balance. recognised_later_loss: a booked write-off within five
# years under a similar name (edit distance at most 25% of the longer name). Either
# removes the endpoint from bounds A and B; poverty overrides only the later-balance screen in the
# verifier's screen.
# LIMITATION: these are screening matches, not proven identities; bounds A and B are
# sensitivity scenarios, not findings that the debts were lost.
allpanel<-rd('debtor_account_years_v3.csv')
token<-function(n)setdiff(str_extract_all(tolower(ascii_v3(n)),'[a-z]{4,}')[[1]],c('johannes','jacobus','pieter','hendrik','wijlen','weduwe','jonge','oude','huisvrouw','huijsvrouw'))
lastobs$possible_later_balance<-map_lgl(seq_len(nrow(lastobs)),function(i){z<-lastobs[i,];yy<-head(sort(unique(allpanel$year[allpanel$year>z$year])),3);a<-allpanel |> filter(year %in% yy,spell_id!=z$spell_id)
 any(abs(a$opening_balance_checked_rixdollars-z$book)<.02,na.rm=TRUE) || any(map_lgl(a$raw_debtor_name,~length(intersect(token(.x),token(z$raw_debtor_name)))>0) & a$opening_balance_checked_rixdollars>=.8*z$book & a$opening_balance_checked_rixdollars<=1.6*z$book,na.rm=TRUE)
})
normal_loss_name<-function(x)trimws(gsub(' +',' ',gsub('estate|boedel|[^a-z ]',' ',tolower(ascii_v3(x)))))
lastobs$recognised_later_loss<-map_lgl(seq_len(nrow(lastobs)),function(i){
 z<-lastobs[i,];ll<-loss |> filter(year>=z$year,year<=z$year+5,amount_checked_rixdollars>0)
 if(!nrow(ll))return(FALSE)
 aa<-normal_loss_name(z$raw_debtor_name);bb<-normal_loss_name(ll$raw_name)
 any(as.numeric(adist(aa,bb))/pmax(nchar(aa),nchar(bb))<=.25,na.rm=TRUE)
})
lastobs<-lastobs |> mutate(bound_A=bound_A & (!possible_later_balance|poverty) & !recognised_later_loss,
 bound_B=bound_B & (!possible_later_balance|poverty) & !recognised_later_loss)
wr(lastobs,'fund_suspected_losses_v3.csv')
# Loss bounds: recognised net losses from 1719 plus, for A and B, the full closing
# balance of each screened endpoint, over book-years and over observed advances.
lossbounds<-map_dfr(c('recognised','A','B'),function(bound){
 extra<-if(bound=='recognised')lastobs[0,] else lastobs[lastobs[[paste0('bound_',bound)]],]
 l<-bind_rows(lossflows |> filter(year>=1719) |> select(year,loss_rd),extra |> transmute(year,loss_rd=book)) |> mutate(period=period(year))
 bind_rows(l,l |> mutate(period='1719-1825')) |> group_by(period) |> summarise(loss_rd=sum(loss_rd),.groups='drop') |>
 left_join(bind_rows(annual |> filter(year>=1719),annual |> filter(year>=1719) |> mutate(period='1719-1825')) |> group_by(period) |> summarise(book_years_rd=sum(book_rd),advances_rd=sum(advances_rd),.groups='drop'),by='period') |>
 mutate(bound,loss_per_book_year=loss_rd/book_years_rd,loss_per_advance=loss_rd/advances_rd)
})
wr(lossbounds,'fund_loss_upper_bounds_v3.csv')

# Fund stock-flow reconciliation: imputation is explicit, not an observed cash
# collection measure. Each period has its own opening/terminal accrued stock.
# Gap-charge imputation: total observed charges per year, 1719-1825, linearly
# interpolated across missing ledger years (rule = 1: no extrapolation).
# LIMITATION: interpolated gap charges are a sensitivity assumption, never observed
# postings. The project rule that missing years are never interpolated holds in
# every other product; this envelope is the one labelled exception.
charges<-d |> filter(year>=1719) |> group_by(year) |> summarise(charge=sum(charge,na.rm=TRUE),.groups='drop')
grid<-tibble(year=1719:1825) |> left_join(charges,by='year') |>
 mutate(charge_imputed=approx(charges$year,charges$charge,xout=year,rule=1)$y,missing_ledger=is.na(charge),period=period(year))
wr(grid,'fund_gap_charge_imputation_v3.csv')
# Stock-flow envelope per period, as shares of total (observed + imputed) charges:
#   lower = 1 - (closing accrued + vanished accrued + all losses - opening accrued)
#               / total charges
#   upper = 1 - all losses / total charges        (live claims counted at face)
# Opening accrued = opening balances less estimated principal on covered accounts,
# scaled to the whole opening book. Closing accrued is the whole-book extrapolation.
# All losses, principal included, are charged against interest, which makes the
# lower endpoint conservative. lower_if_unread_gap_claims_all_interest also counts
# vanished balances without a stock estimate as unpaid interest.
# LIMITATION: a conditional envelope (6% principal, coverage scaling, interpolated gap
# charges), not a sharp identified cash-collection interval; the upper endpoint
# credits surviving claims, not cash received.
reconciliation<-map_dfr(c('1719-1749','1750-1794','1795-1825','1719-1825'),function(p){
 g<-if(p=='1719-1825')grid else filter(grid,period==p);start<-min(g$year);end<-max(g$year)
 # ast (accrued stock at or before the start year) is computed but never used.
 ast<-stock |> filter(year<=start) |> slice_tail(n=1);aend<-stock |> filter(year<=end) |> slice_tail(n=1)
 # Beginning stock uses opening
 # claims less estimated principal, scaled only over covered book.
 op<-d |> filter(year==start);cover<-!is.na(op$P)
 openingA<-sum(pmax(0,op$opening_balance_checked_rixdollars[cover]-op$P[cover]),na.rm=TRUE)/sum(op$opening_balance_checked_rixdollars[cover],na.rm=TRUE)*sum(op$opening_balance_checked_rixdollars,na.rm=TRUE)
  vanish<-lastobs |> filter(year>=start,year<=end,!possible_later_balance|poverty,!recognised_later_loss)
 lossrd<-sum(lossflows$loss_rd[lossflows$year>=start & lossflows$year<=end])
 total<-sum(g$charge_imputed)
 vanishedA<-sum(vanish$accrued_estimate,na.rm=TRUE)
  unread_gap_claims<-sum(vanish$book[is.na(vanish$accrued_estimate)],na.rm=TRUE)
 tibble(period=p,observed_charge_rd=sum(g$charge,na.rm=TRUE),imputed_gap_charge_rd=sum(g$charge_imputed[g$missing_ledger]),
  total_charge_rd=total,opening_accrued_estimate_rd=openingA,closing_accrued_estimate_rd=aend$implied_accrued_whole_book,
  closing_overdue_estimate_rd=aend$implied_overdue_whole_book,vanished_accrued_estimate_rd=vanishedA,all_claim_losses_as_interest_rd=lossrd,
  unread_gap_claims_rd=unread_gap_claims,
  lower_if_unread_gap_claims_all_interest=1-(aend$implied_accrued_whole_book+vanishedA+unread_gap_claims+lossrd-openingA)/total,
  conditional_cash_lower=1-(aend$implied_accrued_whole_book+vanishedA+lossrd-openingA)/total,
  conditional_eventual_upper=1-lossrd/total,
  qualification='Conditional stock-flow envelope; 6% principal, coverage scaling and interpolated gap charges. Upper credits live claims at face; it is not cash already received. Unknown principal and gap flows prevent a sharp population bound.')
})
wr(reconciliation,'fund_lifetime_stockflow_bounds_v3.csv')
wr(reconciliation,'fund_collection_rates_v3.csv')
# Continue: FIFO tracing, then the verifier comparison and COLLECTION_REPORT.md.
source('src/R/77_interest_tracing_v3.R')
source('src/R/76_round4_validation_v3.R')
