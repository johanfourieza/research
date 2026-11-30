local({
 a<-grep('^--file=',commandArgs(FALSE),value=TRUE)
 p<-if(length(a))dirname(normalizePath(sub('^--file=','',a[1]),winslash='/',mustWork=FALSE)) else getwd()
 candidates<-c(file.path(Sys.getenv('CHURCH_CREDIT_ROOT'),'src/R/config_v3.R'),file.path(p,'config_v3.R'),file.path(p,'src/R/config_v3.R'),file.path(getwd(),'src/R/config_v3.R'))
 hit<-candidates[file.exists(candidates)];if(!length(hit))stop('Cannot find config_v3.R; set CHURCH_CREDIT_ROOT.')
 source(hit[1],local=.GlobalEnv)
})
# ======================================================================================
# 73_round2_products_v3.R -- relinked spells, successions, transfers, debt chains,
#   durations, exits, register classes and deaconry loans
#
# Purpose. Defines period_v3() and round2_products_v3(p, reg). The function takes the
# repaired debtor panel p (repair_panel_v3() in 73_repair_panel_v3.R) and the register
# classification reg (classify_register_v3() in 73_build_debtor_panel_v3.R). It closes
# remaining false breaks between spells, splits spells at widow/heir/estate
# successions, pairs transfer postings into takeover events and debt chains, estimates
# Kaplan-Meier durations, tabulates exits, resolves 'unclear' register entries and
# writes the deaconry-loan, no-interest and audit tables.
#
# Pipeline position. Sourced, never run alone. round2_products_v3() is called at the
# end of 73_build_debtor_panel_v3.R (stage 3 of 76_run_ledger_pipeline_v3.R) and again
# by 73_rebuild_round3_v3.R (stage 5); the stage-5 call writes the files used
# downstream. 73_round3_products_v3.R then overwrites the three arrears files written
# here with its checked measure. 73_round3_products, 76_round2_validation and
# 76_round3_validation source this file for period_v3(). Unless --check is given, the
# function ends by sourcing 76_round2_validation_v3.R.
#
# Inputs: p and reg in memory; output/data/v3/fund_series_annual_v3.csv. Helpers come
#   from 73_checked_postings_v3.R (name_key_v3), 73_build_debtor_panel_v3.R
#   (read_entries_v3, jv3), 72_repair_controls_v3.R (key_v3, unit_columns_v3) and
#   71_inventory_ledger_geometry_v3.R (write_new_v3, ledger_out). Verifier files are
#   read only by the final validation source, after production products are written.
# Outputs (output/data/v3/, all *_v3.csv): debtor_empty_headings, debtor_transfers,
#   debtor_transfers_by_decade, debtor_duration_unknown_exit_sensitivity,
#   debtor_duration_by_decade, debtor_debt_chains, debtor_takeover_events,
#   debtor_exits_by_period, debtor_arrears_by_year, debtor_arrears_runs,
#   debtor_arrears_run_distribution, fund_no_interest_posted_components,
#   fund_deaconry_loans, debtor_account_years, debtor_spells,
#   register_entry_classification, debtor_continuity_links,
#   ledger_register_counts_by_period, debtor_own_total_checks,
#   debtor_interest_checks_by_year, fund_series_annual.
# Flags: --overwrite and --check, through write_new_v3(). Packages: tidyverse,
#   survival. Deterministic: no random numbers are drawn.
#
# Source and conventions. Cape Town Dutch Reformed Church deaconry account books (GEM-K
# 1341-1365, DRC Archive, Stellenbosch); the loan register is Loans.xlsx. Amounts are
# guilders:stuivers:penningen, g + s/20 + p/320. The ledger guilder is 1/3 rixdollar
# before 1 January 1744 and 1/2.4 from then, proven from debtor/probate pairs, so a
# 1743 closing reappears in 1744 multiplied by 0.8; cross-1744 matching below
# uses the explicit factors shown below; some tolerance bounds use unscaled balances. Missing ledger years are
# never interpolated.
# ======================================================================================
# Final products from checked rows; verifier data used only in validation.
suppressPackageStartupMessages(library(tidyverse))
# period_v3(): the three periods used throughout (pre-1750, 1750-1794, 1795-1825);
# years outside 1686-1825 are labelled as outside the ledger period.
period_v3<-function(y) ifelse(y<1686|y>1825,'outside ledger period',ifelse(y<1750,'pre-1750',ifelse(y<1795,'1750-1794','1795-1825')))
#' round2_products_v3(p, reg)
#' @param p list from repair_panel_v3(): $debtors (one row per debtor account-year,
#'   ordered by year), $spells and $continuity.
#' @param reg register entries (Loans.xlsx) with a preliminary classification.
#' @return invisibly, list(debtors, spells, register, durations, exits); all are also
#'   written to output/data/v3/.
#' The succession loop relies on p$debtors being ordered by year, as repair_panel_v3()
#' leaves it, so that a predecessor's spell id is final before its successor is seen.
round2_products_v3<-function(p,reg) {
 source('src/R/73_checked_postings_v3.R')
 d<-p$debtors;s<-p$spells
 # Account headings without postings are set aside in debtor_empty_headings_v3.csv.
 empty<-d$parsed_lines_json=='[]'
 write_new_v3(d[empty,],'debtor_empty_headings_v3.csv')
 d<-d[!empty,]
 # 1687 survives only as a near-empty fragment; it is never used as a linking year.
 d$ledger_fragment<-d$year==1687
 d$normalised_name_key<-name_key_v3(d$raw_debtor_name)
 # Close residual endpoint breaks to a fixed point. This is independent of the
 # verifier's candidate list: exact checked balance, compatible names and a
 # unique candidate in both directions are required throughout the panel.
 # compatible(a, bb): is name a compatible with each heading in bb? TRUE if any of:
 #   (i) edit distance (substitutions cost 2) / combined length <= 0.4, after 'ij' ->
 #       'y' (interchangeable in period spelling, e.g. "Rijk" / "Ryk");
 #   (ii) bb names joint debtors "X en Y" ("X and Y") and a matches one (<= 0.25);
 #   (iii) the same name tokens in another order;
 #   (iv) one name (8+ characters) appears whole inside the other, e.g. a heading
 #        "de wed: Jan Smit" (the widow of Jan Smit) contains "jan smit".
 # The thresholds are the coder's choices, not derived from the source.
 compatible<-function(a,bb) {
  parts<-strsplit(bb,' en ',fixed=TRUE)
  a<-name_key_v3(a);bb<-name_key_v3(bb)
  a<-gsub('ij','y',a,fixed=TRUE);bb<-gsub('ij','y',bb,fixed=TRUE)
  dis<-as.numeric(adist(a,bb,costs=c(insertions=1,deletions=1,substitutions=2)))
  ordinary<-dis/pmax(1,nchar(a)+nchar(bb))<=.4
  joint<-vapply(parts,function(pp)length(pp)>1 && any(vapply(pp,function(z){z<-name_key_v3(z);as.numeric(adist(a,z))/max(1,nchar(a)+nchar(z))<=.25},logical(1))),logical(1))
  # Explicit married/estate aliases can name the old debtor inside a longer
  # heading. Also accept reordered given names with exactly the same tokens.
  sorted<-function(x)paste(sort(strsplit(x,' +')[[1]]),collapse=' ')
  reordered<-vapply(bb,function(x)sorted(x)==sorted(a),logical(1))
  embedded<-vapply(bb,function(x)(nchar(a)>=8 && grepl(paste0('(^| )',a,'($| )'),x)) || (nchar(x)>=8 && grepl(paste0('(^| )',x,'($| )'),a)),logical(1))
  ordinary | joint | reordered | embedded
 }
 # Surviving ledger years without the 1687 fragment; used to recognise gaps.
 years<-setdiff(sort(unique(d$year)),1687)
 # Endpoint relinking, iterated to a fixed point (at most 10 passes). For each spell
 # that ends with a positive balance (la = its last row), look for a spell that starts
 # in one of the next three surviving ledger years (fi = its first row) and continues
 # it. A candidate must meet one of the rules below, have a compatible name and be
 # unique; ties go to the earliest year, then to the closest name.
 # LIMITATION: identity rests on names and balances only. A debtor whose spelling
 # changes beyond these tolerances while the balance moves stays split (a false break),
 # which shortens spell durations; the residual false-break rate after these rules has
 # not been measured independently (round-3 verification, item 3).
 for(pass in 1:10) {
  fi<-d |> mutate(ix=row_number()) |> group_by(spell_id) |> slice_min(year,n=1,with_ties=FALSE) |> ungroup()
  la<-d |> mutate(ix=row_number()) |> group_by(spell_id) |> slice_max(year,n=1,with_ties=FALSE) |> ungroup()
  fi_names<-name_key_v3(fi$raw_debtor_name);la_names<-name_key_v3(la$raw_debtor_name)
  message('Endpoint relink pass ',pass,': ',nrow(fi),' spells')
  edges<-list()
  for(i in which(la$closing_balance_checked>0)) {
   yy<-head(years[years>la$year[i]],3)
   #   delta = candidate opening - this closing (x 0.8 when the link crosses 1744).
   delta<-fi$opening_balance_checked-la$closing_balance_checked[i]*ifelse(la$year[i]<1744 & fi$year>=1744,.8,1)
   from_name<-la_names[i];to_names<-fi_names
   #   strong_name: normalised edit distance <= 0.15, or the same tokens reordered.
   strong_name<-rep(FALSE,nrow(fi));near_year<-which(fi$year %in% yy)
   strong_name[near_year]<-as.numeric(adist(from_name,to_names[near_year]))/pmax(nchar(from_name),nchar(to_names[near_year]))<=.15
   sorted_name<-function(x)paste(sort(strsplit(x,' +')[[1]]),collapse=' ')
   strong_name[near_year]<-strong_name[near_year] | vapply(to_names[near_year],function(x)sorted_name(x)==sorted_name(from_name),logical(1))
   #   Rule A (across a lost book, interest accrued): the next ledger year is missing,
   #   the candidate is in the first surviving year, strong name, and the balance rose by
   #   0 to 6.5% a year of the gap (the 6% contract rate plus slack): unpaid interest.
   gapconsistent<-!(la$year[i]+1) %in% years & fi$year==head(yy,1) & strong_name & delta>=0 & delta<=la$closing_balance_checked[i]*.065*(fi$year-la$year[i])
   # Same borrower and unchanged observed annual charge can also bridge a gap
   # in which whole years of accumulated interest have been paid. This is an
   # identity link, not an imputation of cash receipts in the missing years.
   #   Rule B (across a lost book, interest paid off): same annual charge (0.01 guilder),
   #   the balance fell by a whole number of annual charges, and the opening is at least
   #   the principal implied by 6% (charge / 0.06).
   charge<-la$interest_charged[i]*ifelse(la$year[i]<1744 & fi$year>=1744,.8,1)
   paidgap<-!(la$year[i]+1) %in% years & fi$year==head(yy,1) & strong_name & charge>0 & abs(fi$interest_charged-charge)<.01 & delta<0 & abs(delta/charge-round(delta/charge))<.0001 & abs(delta)<=charge*(fi$year-la$year[i]+1) & fi$opening_balance_checked>=charge/.06
   gapconsistent<-gapconsistent | coalesce(paidgap,FALSE)
   #   Rule C (across a lost book, partly repaid):
   # Across missing books, same-name debts may have been partly repaid.
   # Require a positive, bounded balance and no evidence of a fresh advance.
   gapconsistent<-gapconsistent | coalesce(!(la$year[i]+1) %in% years & fi$year==head(yy,1) & strong_name &
     fi$opening_balance_checked>0 & fi$opening_balance_checked<=la$closing_balance_checked[i]*(1+.065*(fi$year-la$year[i])) & fi$new_advance==0 & fi$transferred_in==0,FALSE)
   #   Rule D (opening unread): strong name, next surviving year, no new funding, and the
   #   closing within twice max(1 guilder, annual charge) of this closing.
   missing_open<-is.na(fi$opening_balance_checked) & strong_name & fi$year==head(yy,1) & fi$new_advance==0 & fi$transferred_in==0 &
     fi$closing_balance_checked>0 & abs(fi$closing_balance_checked-la$closing_balance_checked[i])<=pmax(1,la$interest_charged[i])*2
   #   Rule E (rounded carry-over): the very next year, the same normalised name, balances
   #   within 1 guilder, and both own totals balance (or the candidate has no new funding).
   rounded<-fi$year==la$year[i]+1 & fi_names==la_names[i] & abs(delta)<=1 & !is.na(fi$own_total_debit_residual) & abs(fi$own_total_debit_residual)<.01 & !is.na(la$own_total_credit_residual[i]) & abs(la$own_total_credit_residual[i])<.01
   rounded<-rounded | coalesce(fi$year==la$year[i]+1 & fi_names==la_names[i] & abs(delta)<=1 & fi$new_advance==0 & fi$transferred_in==0,FALSE)
   #   Rule F (reappearing name):
   # Reappearing same-name account: admit bounded balance changes when the
   # intervening closing/opening differs, without manufacturing gap cash.
   # Restrict to strong names and no new cash or incoming transfer. Matching
   # balances alone (common round principals) never establish identity.
   #   within two surviving years, the balance may fall by up to 20% or rise by up to one
   #   year's charge (or 6% of the closing) times (elapsed years + 1).
   continued<-strong_name & fi$year %in% head(yy,2) & fi$new_advance==0 & fi$transferred_in==0 &
     fi$opening_balance_checked>0 & delta>=-.2*la$closing_balance_checked[i] &
     delta<=pmax(la$interest_charged[i],.06*la$closing_balance_checked[i])*(fi$year-la$year[i]+1)
   gapconsistent<-gapconsistent | coalesce(continued,FALSE)
   #   Candidate pool: exact balance (0.01 guilder) or any rule above, in another spell.
   pool<-which(fi$year %in% yy & (coalesce(abs(delta)<.01 | gapconsistent | rounded,FALSE) | coalesce(missing_open,FALSE)) & fi$spell_id!=la$spell_id[i])
   if(!length(pool))next
   pool<-pool[compatible(la$raw_debtor_name[i],fi$raw_debtor_name[pool])]
   if(length(pool))pool<-pool[fi$year[pool]==min(fi$year[pool])]
   if(length(pool)>1) {
    scores<-as.numeric(adist(name_key_v3(la$raw_debtor_name[i]),name_key_v3(fi$raw_debtor_name[pool])))/pmax(nchar(name_key_v3(la$raw_debtor_name[i])),nchar(name_key_v3(fi$raw_debtor_name[pool])))
    pool<-pool[scores==min(scores)]
   }
   if(length(pool)==1)edges[[length(edges)+1]]<-tibble(from=la$ix[i],to=fi$ix[pool])
  }
  # Keep an edge only if its target has a single best source (latest source year, then
  # smallest name distance); then merge the spells and record the basis of each link.
  ed<-bind_rows(edges);if(!nrow(ed))break
  ed<-ed |> mutate(from_year=d$year[from],name_distance=map2_dbl(from,to,~as.numeric(adist(name_key_v3(d$raw_debtor_name[.x]),name_key_v3(d$raw_debtor_name[.y])))/max(nchar(name_key_v3(d$raw_debtor_name[c(.x,.y)]))))) |> group_by(to) |> filter(from_year==max(from_year)) |> filter(name_distance==min(name_distance)) |> filter(n()==1) |> ungroup()
  if(!nrow(ed))break
  for(k in seq_len(nrow(ed))) {
   a<-ed$from[k];bb<-ed$to[k]
   d$spell_id[d$spell_id==d$spell_id[bb]]<-d$spell_id[a]
   d$previous_account_id[bb]<-d$account_id[a]
   factor<-if(d$year[a]<1744 && d$year[bb]>=1744).8 else 1
   delta<-d$opening_balance_checked[bb]-d$closing_balance_checked[a]*factor
   d$link_basis[bb]<-if(is.na(d$opening_balance_checked[bb]))'unique strong name; missing opening and compatible closing' else if(abs(delta)<.01)'unique compatible endpoint plus exact balance' else if(d$year[bb]==d$year[a]+1 && abs(delta)<=1)'unique normalized name; carryover differs by at most one guilder' else 'unique strong normalized name; positive balance within bounded interest/repayment tolerance; intervening flows unresolved'
   d$crosses_missing_ledger_gap[bb]<-d$year[bb]-d$year[a]>1
  }
 }
 # Cumulative arrears and legacy principal-repaid columns are flagged as audit only.
 d$arrears_observed_cumulative_use<-'Audit only; not for use'
 d$principal_repaid_checked_use<-'Audit only; not for use'
 d$interest_charged_checked<-d$interest_charged
 d$interest_charged_checked_const_unit<-d$interest_charged_const_unit
 d$interest_charged_checked_rixdollars<-d$interest_charged_rixdollars
 # Explicit succession within a continuity link creates a new debtor spell,
 # while retaining the same debt chain.
 d$debt_chain_id<-d$spell_id;d$takeover_event<-FALSE
 # estate() detects widow, heir or estate wording in a heading (after key_v3()):
 #   'wed' / 'weed' = weduwe, wed:e (widow), e.g. "de wed: Pieter Rossouw";
 #   'w e' = the abbreviation "w:e" for weduwe; 'erfgen' = erfgenamen (heirs);
 #   'boedel' = estate; 'executeur' = executor.
 # A linked account whose heading first acquires such wording starts a new debtor
 # spell in the same debt chain; the old spell exits 'taken over by widow, heirs or
 # estate'. The rule is the same in every period.
 # FIX 7: estate terms have word boundaries; a surname containing "wed" does not
 # match; successions recorded without a change of heading are not caught.
 estate<-function(x)grepl('(^| )(wed e|weed e|weduwe|weduw|wed|weed|w e|erven|erfgen[a-z]*|boedels?|executeur[a-z]*)( |$)',key_v3(x))
 # Financial spells can continue while personal identity is unresolved. Keep
 # the debt history, but give changed junior/senior headings distinct identity
 # segments. Annual counts remain counts of observed account headings.
 d$identity_link_status<-'No unresolved junior/senior identity link'
 d$identity_segment_id<-paste0('identity_',d$account_id)
 age_status<-function(x){k<-key_v3(x);ifelse(grepl(' (de |d )?jonge$',k),'junior',ifelse(grepl(' (de |d )?oude$',k),'senior',''))}
 events<-list()
 for(i in seq_len(nrow(d))) {
  j<-match(d$previous_account_id[i],d$account_id)
  if(is.na(j))next
  age_i<-age_status(d$raw_debtor_name[i]);age_j<-age_status(d$raw_debtor_name[j])
  identity_unresolved<-nzchar(age_i) && nzchar(age_j) && age_i!=age_j
  if(identity_unresolved) {
   d$identity_link_status[i]<-'Same debt, identity unresolved'
   d$link_basis[i]<-paste(d$link_basis[i],'; same debt, identity unresolved: junior/senior headings differ')
  } else d$identity_segment_id[i]<-d$identity_segment_id[j]
  earlier_same<-which(d$debt_chain_id==d$debt_chain_id[i] & d$year<d$year[i])
  takeover<-estate(d$raw_debtor_name[i]) && !any(estate(d$raw_debtor_name[earlier_same]))
  if(takeover)d$identity_segment_id[i]<-paste0('identity_',d$account_id[i])
  d$takeover_event[i]<-takeover
  d$spell_id[i]<-if(takeover)paste0('spell_',d$account_id[i]) else d$spell_id[j]
  if(takeover) events[[length(events)+1]]<-tibble(from_account=d$account_id[j],to_account=d$account_id[i],from_spell=d$spell_id[j],to_spell=d$spell_id[i],year=d$year[i],type='taken over by widow, heirs or estate',evidence='Compatible name and balance continuity with changed estate/widow status')
 }
 # Recreate spell endpoints after splitting succession; retain prior endpoint evidence.
 # Rebuild one row per final spell. Exit fields are copied from the original spell that
 # held the spell's last account-year; years, names, entry mode and start censoring are
 # recomputed. entry_mode: 'takeover' (succession), 'new cash advance', 'transfer', or
 # 'opening balance' (carried from an earlier book, origin unknown).
 ss<-lapply(split(d,d$spell_id),function(x){
  a<-head(x,1);z<-tail(x,1);original<-s[s$spell_id==p$debtors$spell_id[match(z$account_id,p$debtors$account_id)],][1,]
  original$spell_id<-a$spell_id;original$raw_names<-paste(unique(x$raw_debtor_name),collapse=';');original$first_year<-a$year;original$last_year<-z$year
  original$years_observed<-nrow(x);original$duration_calendar<-z$year-a$year+1;original$entry_decade<-10*floor(a$year/10)
  original$source_account_ids<-paste(x$account_id,collapse=';');original$source_row_ids<-paste(x$source_row_ids,collapse=';')
  ee<-read_entries_v3(z$checked_lines_json)
  original$exit_evidence<-paste(ee$source_row_id[ee$side=='credit'],ee$description_raw[ee$side=='credit'],ee$amount_raw[ee$side=='credit'],collapse=' | ')
  original$debt_chain_id<-a$debt_chain_id
  original$identity_unresolved<-any(x$identity_link_status=='Same debt, identity unresolved')
  original$identity_segments<-n_distinct(x$identity_segment_id)
  original$person_count_lower<-1L
  original$person_count_upper<-original$identity_segments
  original$spell_interpretation<-if(original$identity_unresolved)'Financial continuity spell; personal identity unresolved' else 'Debtor continuity spell'
  original$start_at_corpus_boundary<-a$year==1686
  original$entry_mode<-if(a$takeover_event)'takeover' else if(isTRUE(a$new_advance>0))'new cash advance' else if(isTRUE(a$transferred_in>0))'transfer' else 'opening balance'
  original$start_censored_missing_ledger<-a$year==1686 || !(a$year-1) %in% setdiff(d$year,1687)
  original
 }) |> bind_rows()
 ev<-bind_rows(events)
 # A spell that ends in a succession is an exit, not censored.
 if(nrow(ev))for(i in seq_len(nrow(ev))) {
  j<-match(ev$from_spell[i],ss$spell_id);ss$exit_mode[j]<-ev$type[i];ss$right_censored[j]<-FALSE;ss$exit_counterparty[j]<-d$raw_debtor_name[match(ev$to_account[i],d$account_id)]
 }
 # Reciprocal transfers are identified in the report using amount and endpoint name.
 # Transfer postings (categories transfer_in / transfer_out of the checked postings),
 # with the transcribed amount beside the checked one. An outgoing transfer is paired
 # with an incoming one of the same year and amount (0.01 guilder) in another account
 # when either side names the other compatibly; only a unique match is accepted.
 tr<-bind_rows(lapply(seq_len(nrow(d)),function(i){
  ee<-read_entries_v3(d$checked_lines_json[i]);ee<-ee[ee$category %in% c('transfer_in','transfer_out'),]
  if(!nrow(ee))return(NULL)
  original<-read_entries_v3(d$parsed_lines_transcribed_json[i])
  ix<-match(paste(ee$source_row_id,ee$side),paste(original$source_row_id,original$side))
  ee$amount_transcribed<-original$amount[ix];ee$amount_checked<-ee$amount
  ee$account_id<-d$account_id[i];ee$year<-d$year[i];ee$raw_name<-d$raw_debtor_name[i];ee
 })) |> mutate(pair_id=NA_character_,matched_account_id=NA_character_)
 for(i in which(tr$category=='transfer_out')) {
  pool<-which(tr$category=='transfer_in' & tr$year==tr$year[i] & is.na(tr$pair_id) & !is.na(tr$amount) & abs(tr$amount-tr$amount[i])<.01 & tr$account_id!=tr$account_id[i])
  if(!length(pool))next
  ok<-vapply(pool,function(j){
   (!is.na(tr$counterparty[i]) && compatible(tr$counterparty[i],tr$raw_name[j])) || (!is.na(tr$counterparty[j]) && compatible(tr$counterparty[j],tr$raw_name[i]))
  },logical(1))
  hit<-pool[ok]
  if(length(hit)==1){j<-hit;tr$pair_id[c(i,j)]<-paste0('pair_',tr$source_row_id[i]);tr$matched_account_id[c(i,j)]<-tr$account_id[c(j,i)]}
 }
 # Grouped counterparties: 'partijen' / 'parthijen' (parties, as in "per twee
 # partijen", to two parties), 'pathie' (a spelling of partij), 'diverse persoonen'
 # (various persons) and 'crediteur'. None of these names a single successor.
 tr$counterparty_type<-ifelse(grepl('part[hyie]+|pathie|divers.*persoon|crediteur',key_v3(tr$counterparty)),'grouped parties','named debtor')
 tr$pair_basis<-ifelse(is.na(tr$pair_id),'','Equal amount and named reciprocal endpoint')
 # A named outgoing transfer can identify its component in a grouped
 # receipt at the identical journal reference; retain the unmatched residual.
 # The journal reference "pag: 12" (page 12) in the two descriptions must be the same.
 page<-str_match(key_v3(tr$description_raw),'pag[a-z]* ([0-9]+)')[,2]
 for(i in which(tr$category=='transfer_out' & is.na(tr$pair_id) & !is.na(page))) {
  pool<-which(tr$category=='transfer_in' & tr$counterparty_type=='grouped parties' & tr$year==tr$year[i] & page==page[i] & !is.na(tr$amount) & tr$amount>=tr$amount[i])
  pool<-pool[vapply(pool,function(j)!is.na(tr$counterparty[i]) && compatible(tr$counterparty[i],tr$raw_name[j]),logical(1))]
  if(length(pool)==1) {j<-pool;tr$pair_id[i]<-paste0('component_',tr$source_row_id[i]);tr$matched_account_id[i]<-tr$account_id[j];tr$pair_basis[i]<-paste('Named source credit and grouped receiver at same journal page;',tr$amount[i],'of',tr$amount[j],'; residual not attributed')}
 }
 # Grouped receiving postings: accept only a unique subset of same-year
 # named transfers whose amounts sum exactly to the receiving posting.
 # At most 12 candidates are searched (4,095 subsets); larger pools stay unpaired.
 for(j in which(tr$category=='transfer_in' & tr$counterparty_type=='grouped parties' & is.na(tr$pair_id))) {
  pool<-which(tr$category=='transfer_out' & tr$year==tr$year[j] & is.na(tr$pair_id) & !is.na(tr$amount) & tr$amount>0 & tr$amount<=tr$amount[j])
  pool<-pool[vapply(pool,function(i)!is.na(tr$counterparty[i]) && compatible(tr$counterparty[i],tr$raw_name[j]),logical(1))]
  if(!length(pool)||length(pool)>12)next
  subsets<-unlist(lapply(seq_len(length(pool)),function(n)combn(pool,n,simplify=FALSE)),recursive=FALSE)
  hit<-subsets[vapply(subsets,function(ix)isTRUE(abs(sum(tr$amount[ix])-tr$amount[j])<.01),logical(1))]
  if(length(hit)==1){ii<-hit[[1]];tr$pair_id[c(ii,j)]<-paste0('group_',tr$source_row_id[j]);tr$matched_account_id[ii]<-tr$account_id[j];tr$matched_account_id[j]<-paste(tr$account_id[ii],collapse=';')}
 }
 tr<-unit_columns_v3(tr,c('amount','amount_checked'));write_new_v3(tr,'debtor_transfers_v3.csv')
 write_new_v3(tr |> mutate(decade=10*floor(year/10)) |> group_by(decade,category) |> summarise(postings=n(),matched_sides=sum(!is.na(pair_id)),unmatched_sides=sum(is.na(pair_id)),value=sum(amount,na.rm=TRUE),value_const_unit=sum(amount_const_unit,na.rm=TRUE),value_rixdollars=sum(amount_rixdollars,na.rm=TRUE),.groups='drop'),'debtor_transfers_by_decade_v3.csv')
 # Takeover events from paired transfers. chain_link_accepted requires that the source
 # closes at zero and its spell ends that year, and that the recipient's spell starts
 # that year; a partial transfer to an existing debtor is an event but not a link.
 for(i in which(tr$category=='transfer_out' & !is.na(tr$matched_account_id))) {
  a<-match(tr$account_id[i],d$account_id);z<-match(tr$matched_account_id[i],d$account_id)
  if(anyNA(c(a,z)))next
  accepted<-isTRUE(d$closing_balance_checked[a]==0) && isTRUE(ss$last_year[match(d$spell_id[a],ss$spell_id)]==d$year[a]) && isTRUE(ss$first_year[match(d$spell_id[z],ss$spell_id)]==d$year[z])
  events[[length(events)+1]]<-tibble(from_account=d$account_id[a],to_account=d$account_id[z],from_spell=d$spell_id[a],to_spell=d$spell_id[z],year=d$year[a],type='taken over by another debtor',chain_link_accepted=accepted,evidence=paste(tr$pair_basis[i],tr$source_row_id[i],if(!accepted)'Partial transfer or pre-existing receiving spell: separate debt cannot be identified' else 'closing source and new receiving spell'))
 }
 # Grouped closing transfers ("per n partijen"): recipients in the same year whose
 # incoming transfer names the source debtor (distance <= 0.2) are linked, provided
 # their amounts sum to no more than the outgoing amount; the rest stays unassigned.
 for(i in which(tr$category=='transfer_out' & tr$counterparty_type=='grouped parties')) {
  a<-match(tr$account_id[i],d$account_id);if(is.na(a)||!isTRUE(d$closing_balance_checked[a]==0))next
  pool<-which(tr$category=='transfer_in' & tr$year==tr$year[i] & !is.na(tr$amount) & !is.na(tr$counterparty))
  if(!length(pool))next
  aa<-name_key_v3(d$raw_debtor_name[a]);nn<-name_key_v3(tr$counterparty[pool])
  dist<-as.numeric(adist(aa,nn))/pmax(nchar(aa),nchar(nn));pool<-pool[dist<=.2]
  if(!length(pool)||!isTRUE(sum(tr$amount[pool])<=tr$amount[i]+.01))next
  for(j in pool) {
   z<-match(tr$account_id[j],d$account_id);if(is.na(z))next
   accepted<-isTRUE(ss$first_year[match(d$spell_id[z],ss$spell_id)]==d$year[z])
   events[[length(events)+1]]<-tibble(from_account=d$account_id[a],to_account=d$account_id[z],from_spell=d$spell_id[a],to_spell=d$spell_id[z],year=d$year[a],type='taken over by another debtor',chain_link_accepted=accepted,evidence=paste('Grouped closing transfer; recipient explicitly names source debtor:',tr$source_row_id[j],'; identified recipient subtotal',sum(tr$amount[pool]),'of',tr$amount[i]))
  }
  sid<-match(d$spell_id[a],ss$spell_id)
  ss$exit_counterparty[sid]<-paste(unique(tr$raw_name[pool]),collapse=';')
 }
 ev<-bind_rows(events)
 if(nrow(ev))ev$chain_link_accepted<-coalesce(ev$chain_link_accepted,TRUE)
 # A chain may branch when debts are split among parties. Components identify
 # connected debt histories, not a claim that the principal is unchanged.
 # Debt chains are the connected components of spells joined by accepted links (union-
 # find, repeated until stable); each takes the smallest spell id in it.
 # LIMITATION: chain durations are lower bounds. Where a successor cannot be
 # identified (the round-3 verifier found 6 of 21 sampled takeovers unlinked), the
 # chain ends early, and chain medians with an undefined upper bound are not usable.
 parent<-setNames(ss$debt_chain_id,ss$spell_id)
 if(nrow(ev))for(pass in seq_len(nrow(ss))) {
  old<-parent
  for(i in seq_len(nrow(ev))) {
   if(!ev$chain_link_accepted[i])next
   ids<-c(ev$from_spell[i],ev$to_spell[i]);vals<-parent[ids]
   if(anyNA(vals))next
   parent[parent %in% vals]<-sort(vals)[1]
  }
  if(identical(parent,old))break
 }
 ss$debt_chain_id<-unname(parent[ss$spell_id]);d$debt_chain_id<-unname(parent[d$spell_id])
 # Remap register matches to final spells and enforce the four requested classes.
 # Map the preliminary register classes onto the four reported ones: new advance;
 # takeover of an existing debt; opening balance carried from an earlier book; unclear.
 reg$matched_spell_id<-d$spell_id[match(reg$matched_account_id,d$account_id)]
 reg$classification_legacy<-reg$classification
 reg$classification<-case_when(reg$classification=='new advance'~'new advance',reg$classification=='takeover-transfer'~'takeover of an existing debt',reg$classification=='opening balance'~'opening balance carried from an earlier book',TRUE~'unclear')
 # Resolve 'unclear' register entries. In the ledger of the entry's year (or, if that
 # book is lost, the next surviving one within six years) find a compatible heading
 # with exactly one opening, new-advance or transfer-in posting equal to the register
 # amount (x 0.8 across 1744), or equal in whole guilders (the register usually omits
 # stuivers). The category of that posting sets the class.
 for(i in which(reg$classification=='unclear')) {
  amount<-suppressWarnings(readr::parse_number(reg$amount_raw[i]));y<-reg$year[i]
  if(is.na(amount)||is.na(y))next
  pool<-which(d$year==y)
  if(!length(pool)) {
   nextyear<-head(years[years>y],1)
   if(!length(nextyear)||nextyear-y>6)next
   pool<-which(d$year==nextyear)
  }
  pool<-pool[compatible(reg$raw_name[i],d$raw_debtor_name[pool])]
  hits<-list()
  for(j in pool) {
   ee<-read_entries_v3(d$checked_lines_json[j]);factor<-if(y<1744 && d$year[j]>=1744).8 else 1
   ii<-which(ee$category %in% c('opening','new_advance','transfer_in') & !is.na(ee$amount) & (abs(ee$amount-amount*factor)<.01 | (factor==1 & amount==floor(amount) & floor(ee$amount)==amount)))
   if(length(ii)==1)hits[[length(hits)+1]]<-list(j=j,e=ee[ii,])
  }
  if(!length(hits)) {
   # A uniquely matching initialled heading may carry principal plus old
   # interest, so a register principal need not equal the opening balance.
   # Fallback: same first and last name token, opening >= the register amount, and no
   # new funding: a carried principal with old interest added.
   rn<-strsplit(name_key_v3(reg$raw_name[i]),' +')[[1]]
   candidates<-pool[vapply(pool,function(j){nn<-strsplit(name_key_v3(d$raw_debtor_name[j]),' +')[[1]];length(nn)>=2 && head(nn,1)==head(rn,1) && tail(nn,1)==tail(rn,1) && isTRUE(d$opening_balance_checked[j]>=amount && d$new_advance[j]==0 && d$transferred_in[j]==0)},logical(1))]
   if(length(candidates)==1){j<-candidates;ee<-read_entries_v3(d$checked_lines_json[j]);ii<-which(ee$category=='opening');if(length(ii)==1)hits<-list(list(j=j,e=ee[ii,]))}
  }
  if(length(hits)!=1)next
  j<-hits[[1]]$j;ee<-hits[[1]]$e
  reg$matched_account_id[i]<-d$account_id[j];reg$matched_spell_id[i]<-d$spell_id[j]
  reg$classification[i]<-switch(ee$category,new_advance='new advance',transfer_in='takeover of an existing debt',opening='opening balance carried from an earlier book')
  reg$classification_reason[i]<-paste('Unique compatible heading and posting: exact amount, whole-guilder register precision, or identified carried principal plus interest;',if(d$year[j]!=y)'first ledger after missing register year' else 'same year')
  reg$evidence_rows_json[i]<-jv3(ee)
 }
 # Register amounts: readr::parse_number() of the raw cell, which keeps the leading
 # number and drops notes such as "3600 (Jun.)" (they stay in amount_raw). Rixdollars
 # = ledger guilders / 3 before 1744 and / 2.4 from 1744; constant units = rd x 2.4.
 reg$register_amount_checked<-suppressWarnings(readr::parse_number(reg$amount_raw))
 reg$register_amount_evidence<-ifelse(is.na(reg$register_amount_checked),'No numeric amount identifiable','Numeric register amount; raw annotations retained in amount_raw')
 reg$amount_rixdollars<-reg$register_amount_checked/ifelse(reg$year<1744,3,2.4)
 reg$amount_const_unit<-reg$amount_rixdollars*2.4
 # Delayed entry requires an identified origin, not just a first observed row.
 # Duration origin. A spell has an identified start only if it opens with a new cash
 # advance, a transfer or a succession, or if a dated register new advance or takeover
 # on or before its first ledger year matches it. Carried balances give no origin and
 # are excluded from the onset-duration Kaplan-Meier estimates.
 ss$start_year_identified<-ifelse(ss$entry_mode %in% c('new cash advance','transfer','takeover'),ss$first_year,NA_real_)
 ss$debt_origin_identified<-ss$entry_mode=='new cash advance'
 ss$origin_basis<-ifelse(is.na(ss$start_year_identified),'unknown original onset',paste('observed',ss$entry_mode))
 for(i in seq_len(nrow(ss))) {
  rr<-reg[reg$matched_spell_id %in% ss$spell_id[i] & reg$classification %in% c('new advance','takeover of an existing debt'),]
  yy<-rr$year[rr$year<=ss$first_year[i]]
  if(length(yy)) {
   ss$start_year_identified[i]<-min(yy)
   ss$origin_basis[i]<-'Dated register new advance or takeover; carried balances excluded'
   if(any(rr$classification=='new advance' & rr$year==min(yy)))ss$debt_origin_identified[i]<-TRUE
  }
 }
 # delayed_entry = years from the identified start to the first ledger year (left
 # truncation); duration_end counts calendar years inclusively.
 ss$delayed_entry<-ss$first_year-ss$start_year_identified
 ss$duration_end<-ss$last_year-ss$start_year_identified+1
 ss$duration_eligible<-!is.na(ss$start_year_identified)
 ss$duration_eligible[ss$first_year==1687 & ss$last_year==1687]<-FALSE
 ss$duration_exclusion<-ifelse(ss$duration_eligible,'','Origin unknown: left-censored debt, excluded from onset-duration KM')
 # After relinking, disappearance before a surviving next ledger ends the
 # debtor's spell even if the exit mechanism is unknown. Publish censoring
 # those unknown-mode exits as a sensitivity, not as the primary estimate.
 # Primary rule: every exit not labelled 'censored ...' is an event, including exits
 # of unknown mode; debtor_duration_unknown_exit_sensitivity_v3.csv censors those.
 # LIMITATION: exit modes, above all the 'unknown' share, are not verified population
 # quantities; for exit shares use the verifier's reweighted distribution
 # (verification/round3/r3_exit_distribution_reweighted.csv).
 ss$event_observed<-!grepl('^censored',ss$exit_mode)
 ss$right_censored<-!ss$event_observed
 ss$entry_period<-period_v3(ss$first_year)
 # One row per debt chain, from its earliest spell to its latest.
 chains<-lapply(split(ss,ss$debt_chain_id),function(x){
  a<-x[which.min(x$first_year),];z<-x[which.max(x$last_year),]
  tibble(debt_chain_id=a$debt_chain_id,first_year=min(x$first_year),last_year=max(x$last_year),start_year_identified=a$start_year_identified,delayed_entry=a$delayed_entry,duration_end=max(x$last_year)-a$start_year_identified+1,duration_eligible=a$duration_eligible,event_observed=z$event_observed && !any(x$right_censored & x$last_year==max(x$last_year)),entry_decade=a$entry_decade,entry_period=a$entry_period,spells=nrow(x),branching=if(nrow(ev))any(table(ev$from_spell[ev$from_spell %in% x$spell_id])>1) else FALSE)
 }) |> bind_rows()
 # A chain is duration-eligible only if its earliest spell has an identified cash origin, including register evidence.
 # Its event is observed only if its last spell was repaid in full or written off and
 # no spell in it is censored or of unknown exit; this replaces the event_observed set
 # in the previous statement.
 chains$duration_eligible<-chains$duration_eligible & vapply(chains$debt_chain_id,function(id){x<-ss[ss$debt_chain_id==id,];isTRUE(x$debt_origin_identified[which.min(x$first_year)])},logical(1))
 chains$event_observed<-vapply(chains$debt_chain_id,function(id){x<-ss[ss$debt_chain_id==id,];z<-x[x$last_year==max(x$last_year),];all(z$exit_mode %in% c('repaid in full','written off')) && !any(x$right_censored | x$exit_mode=='unknown')},logical(1))
 # km(x, label, group): Kaplan-Meier by group with left truncation,
 #   Surv(delayed_entry, duration_end, event_observed), log-log 95% intervals.
 # Returns quartiles with intervals and survival at 10, 20 and 30 years (NA beyond the
 # longest observed duration). A chain median with an undefined upper bound is NA.
 km<-function(x,label,group) {
  bind_rows(lapply(split(x,x[[group]]),function(z){
   eligible<-z[z$duration_eligible & !is.na(z$duration_end),]
   n_eligible<-nrow(eligible)
   base<-tibble(unit=label,group_type=group,entry_group=as.character(z[[group]][1]),total=nrow(z),eligible=n_eligible,unknown_origin_excluded=nrow(z)-n_eligible)
   if(!nrow(eligible))return(base)
   fit<-survival::survfit(survival::Surv(delayed_entry,duration_end,event_observed)~1,data=eligible,conf.type='log-log')
   quant<-quantile(fit,probs=c(.25,.5,.75),conf.int=TRUE)
   for(j in 1:3) {nm<-c('q25','median','q75')[j];base[[nm]]<-unname(quant$quantile[j]);base[[paste0(nm,'_lower95')]]<-unname(quant$lower[j]);base[[paste0(nm,'_upper95')]]<-unname(quant$upper[j])}
   if(grepl('chain',label) && is.na(base$median_upper95))base$median<-NA_real_
   for(t in c(10,20,30)) {
    # No extrapolation beyond the last observed duration.
    val<-if(max(eligible$duration_end)>=t)summary(fit,times=t) else NULL
    base[[paste0('share_over_',t)]]<-if(!is.null(val)&&length(val$surv))val$surv else NA_real_
    base[[paste0('share_over_',t,'_lower95')]]<-if(!is.null(val)&&length(val$lower))val$lower else NA_real_
    base[[paste0('share_over_',t,'_upper95')]]<-if(!is.null(val)&&length(val$upper))val$upper else NA_real_
   };base
  }))
 }
 durations<-bind_rows(km(ss,'debtor spell','entry_decade'),km(ss,'debtor spell','entry_period'),km(chains,'debt chain','entry_decade'),km(chains,'debt chain','entry_period'))
 # Sensitivity: unknown-mode exits treated as censored.
 sensitivity<-ss;sensitivity$event_observed[sensitivity$exit_mode=='unknown']<-FALSE
 write_new_v3(bind_rows(km(sensitivity,'debtor spell; unknown exits censored','entry_decade'),km(sensitivity,'debtor spell; unknown exits censored','entry_period')),'debtor_duration_unknown_exit_sensitivity_v3.csv')
 write_new_v3(durations,'debtor_duration_by_decade_v3.csv');write_new_v3(chains,'debtor_debt_chains_v3.csv');write_new_v3(ev,'debtor_takeover_events_v3.csv')
 # Exit shares by period of exit, with and without censored spells.
 # LIMITATION: not to be cited as printed (see the note on exit modes above).
 exits<-ss |> mutate(period=period_v3(last_year)) |> count(period,exit_mode,name='spells') |> group_by(period) |> mutate(share_all=spells/sum(spells),share_excluding_censored=ifelse(grepl('^censored',exit_mode),NA_real_,spells/sum(spells[!grepl('^censored',exit_mode)]))) |> ungroup()
 write_new_v3(exits,'debtor_exits_by_period_v3.csv')
 # Arrears on the earlier contemporaneous-shortfall measure (unpaid_interest_current
 # above half a penning, 1/640 guilder). 73_round3_products_v3.R overwrites these three
 # files at stage 5 with the checked measure (charge of t-1 against cash in t).
 ar<-d |> filter(year>=1719) |> group_by(year) |> summarise(accounts=n(),accounts_assessable=sum(!is.na(unpaid_interest_current)),accounts_unpaid=sum(unpaid_interest_current>1/640,na.rm=TRUE),share_unpaid=accounts_unpaid/accounts_assessable,charge_assessable=sum(interest_charged[!is.na(unpaid_interest_current)],na.rm=TRUE),unpaid_amount=sum(unpaid_interest_current,na.rm=TRUE),unpaid_relative_to_charge=unpaid_amount/charge_assessable,.groups='drop') |> unit_columns_v3(c('charge_assessable','unpaid_amount'))
 runs<-list()
 for(x in split(d[d$year>=1719,],d$spell_id[d$year>=1719])) {
  x<-arrange(x,year);run<-0;start<-NA_integer_
  for(i in seq_len(nrow(x))) {
   good<-isTRUE(x$unpaid_interest_current[i]>1/640)
   if(run>0 && (!good || (i>1 && x$year[i]!=x$year[i-1]+1))) {runs[[length(runs)+1]]<-tibble(spell_id=x$spell_id[1],start_year=start,end_year=x$year[i-1],run_length=run,ended_by=if(is.na(x$unpaid_interest_current[i]))'unknown receipt' else if(!good)'paid current charge' else 'gap');run<-0}
   if(good){if(run==0)start<-x$year[i];run<-run+1}
  }
  if(run>0)runs[[length(runs)+1]]<-tibble(spell_id=x$spell_id[1],start_year=start,end_year=tail(x$year,1),run_length=run,ended_by='spell boundary')
 }
 runs<-bind_rows(runs);write_new_v3(ar,'debtor_arrears_by_year_v3.csv');write_new_v3(runs,'debtor_arrears_runs_v3.csv');write_new_v3(count(runs,run_length,ended_by),'debtor_arrears_run_distribution_v3.csv')
 # Why an account carries no interest: 'biblioth' = library claim; 'kusting' /
 # 'custing' (kustingbrief, a bond for the unpaid price of land), 'paaij' (payment) or
 # 'termijn' (instalment) = mortgage-bond instalment; institutional; unresolved parse.
 text<-vapply(d$checked_lines_json,function(x)paste(read_entries_v3(x)$description_raw,collapse=' '),character(1))
 d$no_interest_posted_category<-case_when(d$interest_charged>0~'interest posted',grepl('biblioth',key_v3(text))~'library claim',grepl('kusting|custing|paaij|termijn',key_v3(text))~'mortgage-bond instalment',d$institutional_debtor~'institutional claim',is.na(d$interest_charged)~'unresolved parsing',TRUE~'other account with no interest posted')
 nointerest<-d |> filter(!institutional_debtor,no_interest_posted_category!='interest posted') |> group_by(year,no_interest_posted_category) |> summarise(accounts=n(),opening_balance_known=sum(opening_balance_checked,na.rm=TRUE),closing_balance_known=sum(closing_balance_checked,na.rm=TRUE),missing_openings=sum(is.na(opening_balance_checked)),missing_closings=sum(is.na(closing_balance_checked)),.groups='drop') |> unit_columns_v3(c('opening_balance_known','closing_balance_known'))
 write_new_v3(nointerest,'fund_no_interest_posted_components_v3.csv')
 # Country deaconries and churches among institutional debtors: Drakenstein / Land van
 # Waveren, Stellenbosch, Zwartland, Zwellendam. Share of the known loan book = closing
 # / sum of the known closings that year. Lending to them was mostly interest-free.
 # LIMITATION: the book includes custing and library claims, and a missing closing
 # (1-2 in 22 years) raises the share slightly.
 inst<-d |> filter(institutional_debtor,grepl('diacon|kerk',key_v3(raw_debtor_name))) |> mutate(institution=case_when(grepl('draken|waveren',key_v3(raw_debtor_name))~'Drakenstein / Land van Waveren',grepl('stellen',key_v3(raw_debtor_name))~'Stellenbosch',grepl('swart|zwart',key_v3(raw_debtor_name))~'Zwartland',grepl('swell|zwell',key_v3(raw_debtor_name))~'Zwellendam',TRUE~raw_debtor_name)) |> select(year,institution,account_id,opening_balance_checked,closing_balance_checked,interest_charged,new_advance,principal_repaid_checked,transferred_in,transferred_out,receipt_allocation_reason)
 totals<-d |> group_by(year) |> summarise(known_loan_book=sum(closing_balance_checked,na.rm=TRUE),missing_closings=sum(is.na(closing_balance_checked)),.groups='drop')
 inst<-inst |> left_join(totals,by='year') |> mutate(share_of_known_loan_book=closing_balance_checked/known_loan_book,share_complete_book=if_else(missing_closings==0,share_of_known_loan_book,NA_real_),share_bound=if_else(missing_closings==0,'complete denominator','upper bound conditional on nonnegative missing closings'),interest_was_charged=interest_charged>0) |> unit_columns_v3(c('opening_balance_checked','closing_balance_checked','interest_charged','new_advance','principal_repaid_checked','transferred_in','transferred_out'))
 # FIX 8: decade means use only years with complete closing stocks.
 write_new_v3(inst,'fund_deaconry_loans_v3.csv')
 write_new_v3(inst |> group_by(year) |> summarise(share_complete_book=if(anyNA(share_complete_book))NA_real_ else sum(share_complete_book),share_known_book=sum(share_of_known_loan_book,na.rm=TRUE),missing_closings=max(missing_closings),.groups='drop') |> mutate(decade=10*floor(year/10)) |> group_by(decade) |> summarise(years=n(),complete_years=sum(!is.na(share_complete_book)),mean_complete_share=if(all(is.na(share_complete_book)))NA_real_ else mean(share_complete_book,na.rm=TRUE),mean_annual_known_book_share=mean(share_known_book),.groups='drop'),'fund_deaconry_share_by_decade_v3.csv')
 write_new_v3(d,'debtor_account_years_v3.csv');write_new_v3(ss,'debtor_spells_v3.csv');write_new_v3(reg,'register_entry_classification_v3.csv')
 # Continuity links with the carry-over difference (x 0.8 across 1744).
 links<-d |> filter(!is.na(previous_account_id)) |> transmute(year,account_id,previous_account_id,raw_name=raw_debtor_name,previous_closing=d$closing_balance_checked[match(previous_account_id,d$account_id)],opening=opening_balance_checked,unit_factor=ifelse(d$year[match(previous_account_id,d$account_id)]<1744 & year>=1744,.8,1),difference=opening-previous_closing*unit_factor,link_basis,missing_ledger_gap=crosses_missing_ledger_gap)
 write_new_v3(links,'debtor_continuity_links_v3.csv')
 rc<-reg |> mutate(period=period_v3(year)) |> count(period,classification);write_new_v3(rc,'ledger_register_counts_by_period_v3.csv')
 # Keep an explicit audit of every own-side total, including unresolved cases.
 audit<-d |> select(account_id,year,raw_debtor_name,own_total_debit_residual,own_total_credit_residual,own_total_evidence,debit_credit_difference)
 write_new_v3(audit,'debtor_own_total_checks_v3.csv')
 write_new_v3(d |> group_by(year) |> summarise(interest_checked=sum(interest_charged),interest_transcribed=sum(interest_charged_transcribed),accounts=n(),.groups='drop'),'debtor_interest_checks_by_year_v3.csv')
 # Add debtor-account counts to the annual fund series; mark 1687 as missing.
 fund<-read_csv_v3(file.path(ledger_out,'fund_series_annual_v3.csv'))
 for(y in unique(d$year)) {
  ix<-which(fund$year==y);z<-d[d$year==y,]
  fund$debtor_accounts[ix]<-nrow(z);fund$institutional_debtor_accounts[ix]<-sum(z$institutional_debtor)
  fund$missing_debtor_closings[ix]<-sum(is.na(z$closing_balance_checked))
 }
 fund$quality[fund$year==1687]<-'missing'
 fund$quality_reason[fund$year==1687]<-'Near-empty ledger fragment; excluded as a coverage year for linking and duration'
 write_new_v3(fund,'fund_series_annual_v3.csv')
 # Unless --check: run second-round comparisons and reuse the earlier first-round checks.
 if(!'--check' %in% commandArgs(TRUE))source('src/R/76_round2_validation_v3.R')
 invisible(list(debtors=d,spells=ss,register=reg,durations=durations,exits=exits))
}
