local({
 a<-grep('^--file=',commandArgs(FALSE),value=TRUE)
 p<-if(length(a))dirname(normalizePath(sub('^--file=','',a[1]),winslash='/',mustWork=FALSE)) else getwd()
 candidates<-c(file.path(Sys.getenv('CHURCH_CREDIT_ROOT'),'src/R/config_v3.R'),file.path(p,'config_v3.R'),file.path(p,'src/R/config_v3.R'),file.path(getwd(),'src/R/config_v3.R'))
 hit<-candidates[file.exists(candidates)];if(!length(hit))stop('Cannot find config_v3.R; set CHURCH_CREDIT_ROOT.')
 source(hit[1],local=.GlobalEnv)
})
# =========================================================================================
# 73_repair_panel_v3.R -- receipt allocation, arrears and first-pass borrower spells
# =========================================================================================
# Purpose: from the checked postings (73_checked_postings_v3.R), split each year's cash
#   receipts into interest and principal where the ledger identifies the split, mark
#   interest-bearing accounts, link account-years of the same borrower across years into
#   spells, accumulate observed unpaid interest within a spell, and give each spell an
#   entry and exit mode. Defines one function, repair_panel_v3(b).
# Pipeline position: sourced by 73_build_debtor_panel_v3.R (stage 3) and
#   73_rebuild_round3_v3.R (stage 5). Its spells and links are a first pass:
#   73_round2_products_v3.R relinks spelling variants, gap resumptions, widow successions
#   and takeovers, and the published spells, exits and durations come from there.
# Input: build list b from build_funds_v3(). Needs read_entries_v3(), rates_v3(), jv3()
#   (73_build_debtor_panel), key_v3() and unit_columns_v3() (72_repair_controls).
# Output: list(debtors = checked account-year panel, spells, continuity = links,
#   review = empty table). Writes nothing itself (checked_postings_v3() writes three CSVs).
# Conventions: *_checked columns hold the allocation; transcribed amounts are untouched.
#   1743 balances are multiplied by 0.8 when compared with 1744 (unit change of the
#   ledger guilder from 1/3 to 1/2.4 rixdollar). 1/640 guilder (half a penning) and 0.01
#   guilder are the equality tolerances. 1687 is a fragment, not a full ledger year.
# =========================================================================================
# Receipts, continuity links and censored account spells. No sample IDs in rules.
repair_panel_v3 <- function(b) {
 source('src/R/73_checked_postings_v3.R')
 b<-checked_postings_v3(b)
 d<-b$debtors |> arrange(year,document_id,header_row_index)
 d$normalised_name_key<-name_key_v3(d$raw_debtor_name)
 d$interest_paid_checked<-d$interest_paid; d$principal_repaid_checked<-d$principal_repaid
 d$receipt_allocation_reason<-ifelse(is.na(d$interest_paid),'Receipt does not identify principal versus interest','Explicit interest receipt or no cash receipt')
 d$opening_balance_checked<-d$opening_balance; d$closing_balance_checked<-d$closing_balance
 d$balance_check_note<-''
 d$additional_capital_postings<-0
 d$checked_lines_json<-d$parsed_lines_json
 d$interest_bearing<-NA; d$explicit_rate_percent<-''
 d$sonder_intrest<-FALSE; d$explicit_arrears_wording<-FALSE; d$doubtful_debt_wording<-FALSE
 # ---- receipt allocation, per account-year ----------------------------------------------
 # Each rule below may overwrite an earlier one; the last applicable rule decides.
 for(i in seq_len(nrow(d))) {
  e<-read_entries_v3(d$parsed_lines_json[i]); k<-key_v3(e$description_raw); txt<-paste(k,collapse=' ')
  d$explicit_rate_percent[i]<-paste(rates_v3(paste(e$description_raw,collapse=' ')),collapse=';')
  d$sonder_intrest[i]<-grepl('[sz]onder (intrest|interest|rente)',txt)
  d$explicit_arrears_wording[i]<-grepl('agterstall|achterstall',txt)
  d$doubtful_debt_wording[i]<-grepl('dubieu',txt)
  charge<-d$interest_charged[i]
  # Cash-labelled opening of a first account (no live same-name balance last year) is a
  # new advance if the year's interest is part-year ("maanden", "dagen") or exactly 6% of
  # it (a full year's interest on new money). Example from the round-four verifier:
  # Serteijn 1772, "p:mo Jannuarij aan cassa" 4,000 gl with a full year's interest.
  # A first account with an explicitly partial-year charge and a cash-labelled
  # debit records new funding even if capital is the contra folio.
  prior_name<-which(d$year==d$year[i]-1 & d$normalised_name_key==d$normalised_name_key[i])
  partial<-any(e$category=='interest_charged' & grepl('maand|dagen|daage|[0-9] m ',k) & !grepl('jaar',k))
  firstcash<-which(e$side=='debit' & e$category=='opening' & grepl('cassa',k))
  prior_live<-prior_name[!is.na(d$closing_balance[prior_name]) & d$closing_balance[prior_name]>.01]
  full_cash_charge<-length(firstcash)==1 && isTRUE(abs(charge-.06*e$amount[firstcash])<.01)
  if(!length(prior_live) && (partial || full_cash_charge) && length(firstcash)==1) {
   e$category[firstcash]<-'new_advance';d$new_advance[i]<-d$new_advance[i]+e$amount[firstcash]
   d$opening_balance_checked[i]<-0;d$checked_lines_json[i]<-jv3(e)
   d$balance_check_note[i]<-'Cash-labelled funding with partial-year or exactly 6% full-year interest and no live prior-year same-name balance; new advance despite capital contra folio'
  }
  # A January opening plus separately dated capital debits: the later debits are
  # additional funding within the year ("capital_funding"), not opening stock.
  oi<-which(e$category=='opening' & e$side=='debit')
  jan<-oi[grepl('jan',key_v3(e$date_raw[oi]))]
  funding<-setdiff(oi,jan)
  funding<-funding[nzchar(e$date_raw[funding]) & !grepl('jan',key_v3(e$date_raw[funding]))]
  if(length(oi)>1 && length(jan)==1 && length(funding)) {
   d$opening_balance_checked[i]<-sum(e$amount[setdiff(oi,funding)])
   d$additional_capital_postings[i]<-sum(e$amount[funding])
   d$balance_check_note[i]<-'January posting is opening; separately dated capital postings are additional funding, not opening stock'
   ee<-e;ee$category[funding]<-'capital_funding'
   d$checked_lines_json[i]<-jv3(ee)
  }
  # interest_bearing: any charge > 0; "sonder intrest/rente" (without interest) with a
  # zero charge marks an interest-free loan (e.g. to the country deaconries).
  # receipt_wording: "cassa" (cash), "afleggen/afkorten" (paying off), "voldoening"
  # (settlement), or interest wording with "jaar/maand/paaij" (year/month/instalment).
  if(!is.na(charge)) d$interest_bearing[i]<-charge>0
  if(d$sonder_intrest[i] && isTRUE(charge==0)) d$interest_bearing[i]<-FALSE
  receipt_wording<-grepl('cassa|^p r assa|af[f]?legg|af[f]?kort|voldoen',k) | (grepl('intrest|interest|renten',k) & grepl('jaar|maand|paaij',k))
  cash<-which(e$side=='credit' & receipt_wording & !e$category %in% c('stated_total','amount_only','closing'))
  unknown<-which(e$category %in% c('unclassified','amount_only'))
  # A balanced account with no closing whose unexplained credits are all receipts:
  # settled in the year (closing 0).
  if(is.na(d$closing_balance_checked[i]) && isTRUE(abs(d$debit_credit_difference[i])<1/640) && length(unknown)>0 && all(unknown %in% cash)) {
   d$closing_balance_checked[i]<-0
   d$balance_check_note[i]<-paste(d$balance_check_note[i],'Balanced settlement: remaining credits explicitly describe repayment or interest')
  }
  total<-sum(e$amount[cash]); op<-d$opening_balance_checked[i]; cl<-d$closing_balance_checked[i]
  # Institutional no-interest account: all cash is principal when the balance identity
  # opening + advances + transfers in - cash - transfers out = closing holds.
  if(d$institutional_debtor[i] && isTRUE(charge==0) && isTRUE(abs(op+d$new_advance[i]+d$transferred_in[i]-total-d$transferred_out[i]-cl)<.01)) {
   d$interest_paid_checked[i]<-0;d$principal_repaid_checked[i]<-total
   d$receipt_allocation_reason[i]<-'Institutional no-interest account: cash and balance identity identify principal repayment'
  }
  if(is.na(op) && !any(e$category %in% c('opening','unclassified','ambiguous_opening_or_advance')) &&
     (isTRUE(d$new_advance[i]>0) || isTRUE(d$transferred_in[i]>0))) {d$opening_balance_checked[i]<-0;d$balance_check_note[i]<-'New account: no opening posting; first funding identified'}
  # Allocation rules, from weakest to strongest evidence:
  #  - one cash receipt in a year with a new advance, equal to opening + same-date
  #    charge: old loan settled and new loan made;
  #  - explicit interest receipts at least the year's charge: interest paid = their sum;
  #  - closing 0 and cash = opening + charge: full settlement;
  #  - each receipt equals the annual charge and the balance identity holds: interest;
  #  - all receipts worded as interest: interest, unless the account is extinguished
  #    (closing 0, receipts >= opening), when the split is left unidentified (NA);
  #  - cash = charge and balance unchanged, no advances or transfers: interest.
  # Receipts not covered by any rule stay NA (unallocated), never imputed.
  explicit<-cash[grepl('intrest|interest|renten|interess',k[cash]) & !capital_wording_v3(e$description_raw[cash]) & !grepl('af[f]?legg|af[f]?kort',k[cash])]
  if(length(cash)==1 && isTRUE(d$new_advance[i]>0)) {
   dated_charge<-sum(e$amount[e$category=='interest_charged' & key_v3(e$date_raw)==key_v3(e$date_raw[cash])])
   if(isTRUE(abs(total-op-dated_charge)<.01) && isTRUE(abs(cl-d$new_advance[i]-(charge-dated_charge))<.01) && isTRUE(d$transferred_in[i]==0) && isTRUE(d$transferred_out[i]==0)) {
    d$interest_paid_checked[i]<-dated_charge;d$principal_repaid_checked[i]<-op
    d$receipt_allocation_reason[i]<-'Dated cash settles opening plus same-date interest; later advance plus later charge equals closing'
   }
  }
  if(length(explicit) && !anyNA(e$amount[explicit]) && isTRUE(sum(e$amount[explicit])>=charge)) {
   d$interest_paid_checked[i]<-sum(e$amount[explicit]);d$receipt_allocation_reason[i]<-'Explicit interest receipts cover current charge; other receipts remain unallocated'
  }
  if(length(cash) && isTRUE(cl==0) && isTRUE(abs(total-op-charge)<.01) && isTRUE(d$new_advance[i]==0) && isTRUE(d$transferred_in[i]==0)) {
   d$interest_paid_checked[i]<-charge;d$principal_repaid_checked[i]<-op;d$receipt_allocation_reason[i]<-'Full settlement of opening balance plus current charge; opening includes any inherited arrears'
  }
  if(length(cash) && isTRUE(charge>0) && all(!is.na(e$amount[cash])) && all(abs(e$amount[cash]-charge)<.01) && isTRUE(abs(op+charge-total-cl)<.01)) {
   d$interest_paid_checked[i]<-total;d$receipt_allocation_reason[i]<-'Each receipt equals annual interest; balance identity confirms allocation'
  }
  if(length(cash) && length(explicit)==length(cash) && !anyNA(e$amount[cash])) {
   # Literal receipts exceeding an entire closing principal balance contradict interest-only allocation.
   if(!is.na(op) && !is.na(cl) && cl==0 && total>=op && isTRUE(charge>0)) {
    d$interest_paid_checked[i]<-NA_real_;d$principal_repaid_checked[i]<-NA_real_
    d$receipt_allocation_reason[i]<-'Interest-only wording contradicted by full principal extinction; split is not uniquely identified'
   } else {d$interest_paid_checked[i]<-total;d$principal_repaid_checked[i]<-0;d$receipt_allocation_reason[i]<-'Explicit interest/renten wording'}
  }
  if(length(cash) && !anyNA(c(total,charge,op,cl,d$new_advance[i],d$transferred_in[i],d$transferred_out[i])) &&
     abs(total-charge)<1/640 && abs(op-cl)<1/640 && d$new_advance[i]==0 && d$transferred_in[i]==0 && d$transferred_out[i]==0 && d$additional_capital_postings[i]==0) {
   d$interest_paid_checked[i]<-charge;d$principal_repaid_checked[i]<-0
   d$receipt_allocation_reason[i]<-'Cash equals annual charge and balance unchanged, with no advances/transfers'
  }
  # Read mixed receipts separately. A stated capital reduction is subtracted
  # from cash, never used as the interest base. Without a stated reduction,
  # accept the settlement split only when a debit charge independently agrees.
  mixed<-cash[(capital_wording_v3(e$description_raw[cash]) & grepl('af[f]?legg|afgele|af[f]?kort|afdoen|voldoen',k[cash])) | is.finite(principal_reduction_v3(e$description_raw[cash]))]
  # Solitary complete settlements retain the conservative eligibility treatment
  # (including inherited arrears) and reconstruction in stage 77.
  # A full settlement with separately explicit interest receipts can also be
  # split when every mixed component independently matches a debit charge.
  # This preserves paid inherited interest rather than counting only the final
  # current-year charge as interest (the opening can include inherited arrears).
  if(length(mixed) && (isTRUE(cl>0) || (isTRUE(cl==0) && length(explicit)>0))) {
   parts<-rep(NA_real_,length(cash))
   for(h in seq_along(cash)) {
    j<-cash[h];raw<-e$description_raw[j]
    if(j %in% explicit)parts[h]<-e$amount[j]
    if(j %in% mixed) {
     repaid<-principal_reduction_v3(raw)
     if(is.finite(repaid) && repaid<=e$amount[j])parts[h]<-e$amount[j]-repaid
     term<-duration_v3(raw)
     if(is.na(parts[h]) && is.finite(term)) {
      implied<-e$amount[j]*(.06*term)/(1+.06*term)
      charges<-e$amount[e$category=='interest_charged']
      if(any(abs(charges-implied)<1/640,na.rm=TRUE))parts[h]<-implied
     }
    }
   }
   if(all(is.finite(parts)) && all(parts>=0)) {
    d$interest_paid_checked[i]<-sum(parts);d$principal_repaid_checked[i]<-total-sum(parts)
    d$receipt_allocation_reason[i]<-'Posting-level mixed receipt: cash less stated capital repaid, or term split independently matched to debit charge'
    e$interest_component_checked<-NA_real_;e$principal_component_checked<-NA_real_
    e$interest_component_checked[cash]<-parts;e$principal_component_checked[cash]<-e$amount[cash]-parts
    d$checked_lines_json[i]<-jv3(e)
   }
  }
 }
 # ---- first-pass spell links ------------------------------------------------------------
 # Pool for each year: accounts in the last two ledger years before it (so one missing
 # year can be bridged) not yet linked forward. 1687 (a fragment) is left out of the
 # year list used for "previous year", but its own accounts are still linked.
 # Rules: (1) a unique exact name key in both years whose closing x factor equals the
 #   new opening (0.01 guilder), or, across a gap, an opening between the old closing and
 #   the closing grown by 6.5% a year (6% contract interest plus margin); (2) otherwise a
 #   unique spelling variant (normalised edit distance <= 0.40, or same initials and
 #   surname distance <= 0.25) with exact balance continuity, unique in both directions.
 # normal(): "ae" -> "aa", "ij" -> "y" and spaces removed, for spelling comparison only.
 # LIMITATION: first pass only; the round-two relinking in 73_round2_products_v3.R adds
 #   the remaining false breaks, gap resumptions and successions. Its exit labels below
 #   are therefore not the published exit classification.
 # Exact links first. Approximate spelling links require positive balance continuity and uniqueness both ways.
 d$spell_id<-NA_character_;d$previous_account_id<-NA_character_;d$link_basis<-'';d$crosses_missing_ledger_gap<-FALSE
 years<-setdiff(sort(unique(d$year)),1687); links<-list(); used<-integer()
 normal<-function(x) gsub(' ','',gsub('ij','y',gsub('ae','aa',x,fixed=TRUE),fixed=TRUE),fixed=TRUE)
 nk<-normal(d$normalised_name_key)
 initials<-function(x) vapply(strsplit(x,' +'),function(t)paste(substr(head(t,-1),1,1),collapse=''),character(1))
 surnames<-function(x) vapply(strsplit(x,' +'),function(t)tail(t,1),character(1))
 ini<-initials(d$normalised_name_key);sur<-surnames(d$normalised_name_key)
 for(y in sort(unique(d$year))) {
  now<-which(d$year==y); py<-max(c(-Inf,years[years<y])); prior<-tail(years[years<y],2); pool<-which(d$year %in% prior & !d$account_id %in% d$previous_account_id)
  for(i in now) {
   py<-max(c(-Inf,years[years<y]))
   exact<-pool[d$normalised_name_key[pool]==d$normalised_name_key[i]]
   factor<-ifelse(d$year[pool]<1744 & y>=1744,.8,1)
   cont<-!is.na(d$closing_balance_checked[pool]) & !is.na(d$opening_balance_checked[i]) & d$closing_balance_checked[pool]>0 &
    abs(d$closing_balance_checked[pool]*factor-d$opening_balance_checked[i])<.01
   j<-integer();basis<-''
   gapok<-!is.na(d$closing_balance_checked[pool]) & !is.na(d$opening_balance_checked[i]) & d$closing_balance_checked[pool]>0 & d$year[pool]==py & y-py>1 & d$opening_balance_checked[i]>=d$closing_balance_checked[pool]*factor & d$opening_balance_checked[i]<=d$closing_balance_checked[pool]*factor*(1+.065*(y-py))
   if(length(exact)==1 && sum(d$normalised_name_key[now]==d$normalised_name_key[i])==1 && !exact %in% used && (isTRUE(cont[match(exact,pool)]) || isTRUE(gapok[match(exact,pool)]))) {
    # A closed earlier account followed by a fresh advance is a new spell.
    if(is.na(d$closing_balance_checked[exact]) || d$closing_balance_checked[exact]>0) {j<-exact;basis<-'unique exact name'}
   }
   if(!length(j) && length(pool)) {
    dist<-as.numeric(adist(nk[i],nk[pool]))/pmax(nchar(nk[i]),nchar(nk[pool]))
    surname_dist<-as.numeric(adist(sur[i],sur[pool]))/pmax(nchar(sur[i]),nchar(sur[pool]))
    compatible<-dist<=.40 | (ini[i]==ini[pool] & surname_dist<=.25)
    cand<-pool[cont & compatible & !pool %in% used]
    if(length(cand)==1) {
     backdist<-as.numeric(adist(nk[cand],nk[now]))/pmax(nchar(nk[cand]),nchar(nk[now]))
     backsur<-as.numeric(adist(sur[cand],sur[now]))/pmax(nchar(sur[cand]),nchar(sur[now]))
     cf<-if(d$year[cand]<1744 && y>=1744).8 else 1
     back<-now[!is.na(d$opening_balance_checked[now]) & abs(d$opening_balance_checked[now]-d$closing_balance_checked[cand]*cf)<.01 & (backdist<=.40 | (ini[cand]==ini[now] & backsur<=.25))]
     if(length(back)==1) {j<-cand;basis<-'unique spelling variant plus balance continuity'}
    }
   }
   if(length(j)) {
    factor<-if(d$year[j]<1744 && y>=1744).8 else 1;py<-d$year[j]
    used<-c(used,j); d$spell_id[i]<-d$spell_id[j];d$previous_account_id[i]<-d$account_id[j]
    d$link_basis[i]<-basis;d$crosses_missing_ledger_gap[i]<-y-py>1
    links[[length(links)+1]]<-tibble(year=y,account_id=d$account_id[i],previous_account_id=d$account_id[j],raw_name=d$raw_debtor_name[i],previous_closing=d$closing_balance_checked[j],opening=d$opening_balance_checked[i],unit_factor=factor,difference=d$opening_balance_checked[i]-factor*d$closing_balance_checked[j],link_basis=basis,missing_ledger_gap=y-py>1)
   } else d$spell_id[i]<-paste0('spell_',d$account_id[i])
  }
 }
 # ---- observed unpaid interest ----------------------------------------------------------
 # unpaid_interest_current = max(0, charge - interest paid) in the same year;
 # arrears_flag = that exceeds half a penning. The cumulative stock is tracked only while
 # every year remains observed and allocated; only the stock variant requires a start
 # with a fresh advance (opening 0), where the initial arrears stock is known to be 0.
 # Transfers, extra capital, gaps and broken balance continuity end coverage.
 # The stock is multiplied by 0.8 in 1744 (unit change).
 # LIMITATION: this same-year measure is superseded by the prior-year-due arrears measure
 #   of 73_round3_products; LEDGER_BUILD_REPORT.md says legacy current-year unpaid-
 #   interest levels and cumulative arrears stocks are not to be used.
 # Observed unpaid-interest accumulation: unknown starting stock stays unknown.
 d$unpaid_interest_current<-ifelse(!is.na(d$interest_charged)&!is.na(d$interest_paid_checked),pmax(0,d$interest_charged-d$interest_paid_checked),NA_real_)
 d$arrears_observed_cumulative<-NA_real_;d$arrears_stock_checked<-NA_real_;d$opening_arrears_stock_checked<-NA_real_
 d$arrears_flag<-ifelse(is.na(d$unpaid_interest_current),NA,d$unpaid_interest_current>1/640)
 d$arrears_basis<-'Cumulative identified unpaid interest; unknown allocation or ledger gap breaks coverage; initial inherited arrears unknown'
 for(ix in split(seq_len(nrow(d)),d$spell_id)) {
  accum<-0; known<-TRUE; startzero<-isTRUE(d$opening_balance_checked[ix[1]]==0 && d$new_advance[ix[1]]>0 && d$transferred_in[ix[1]]==0)
  for(i in ix) {
   if(d$year[i]==1744) accum<-accum*.8
   if(d$crosses_missing_ledger_gap[i] || is.na(d$unpaid_interest_current[i])) known<-FALSE
   prev<-match(d$previous_account_id[i],d$account_id)
   if(!is.na(prev) && !isTRUE(abs(d$opening_balance_checked[i]-d$closing_balance_checked[prev]*if(d$year[prev]<1744 && d$year[i]>=1744).8 else 1)<.01))known<-FALSE
   if(isTRUE(d$transferred_in[i]>0) || isTRUE(d$transferred_out[i]>0) || d$additional_capital_postings[i]>0)known<-FALSE
   if(known) {
    if(startzero)d$opening_arrears_stock_checked[i]<-accum
    accum<-max(0,accum+d$interest_charged[i]-d$interest_paid_checked[i]);d$arrears_observed_cumulative[i]<-accum
    if(startzero && !isTRUE(d$closing_balance_checked[i]==0 && accum>0))d$arrears_stock_checked[i]<-accum
   }
  }
 }
 # Principal = balance less the observed arrears stock (NA where the stock is unknown).
 d$opening_principal_checked<-d$opening_balance_checked-d$opening_arrears_stock_checked
 d$closing_principal_checked<-d$closing_balance_checked-d$arrears_stock_checked
 # ---- spell table -----------------------------------------------------------------------
 # Exit mode from the last account-year: closing 0 with a "winst en verlies" (profit and
 # loss) credit = written off; transfer out with closing 0/NA = taken over by another
 # debtor; closing 0 (or NA with "voldoening/afleggen ... capitaal") with a receipt and no
 # "dubieus" (doubtful) wording = repaid in full; last data year = censored (end of
 # data); next year missing = censored (gap); otherwise unknown. Unknown is counted as
 # right-censored here.
 # LIMITATION: exit classification is qualified; the verifiers found most "unknown" exits
 #   to be false breaks or takeovers. Use the round-two/round-three relinked exits and
 #   the verifier's reweighted shares (verification/round3), not these labels.
 spells<-lapply(split(d,d$spell_id),function(x){
  z<-tail(x,1);a<-head(x,1);e<-read_entries_v3(z$checked_lines_json);k<-key_v3(e$description_raw)
  cl<-z$closing_balance_checked;zero<-!is.na(cl)&&abs(cl)<1/640
  loss<-any(e$side=='credit' & grepl('winst.*verlies',k))
  doubt<-any(e$side=='credit' & grepl('dubieu',k))
  receipt<-any(e$side=='credit' & grepl('cassa|af[f]?legg|af[f]?kort|voldoen',k))
  exit<-'unknown'
  if(zero && loss) exit<-'written off'
  else if((zero || is.na(cl)) && isTRUE(z$transferred_out>0)) exit<-'taken over by another debtor'
  else if((zero || (is.na(cl) && any(grepl('voldoening.*capit|aflegg.*capit|cap.*afle',k)))) && receipt && !doubt) exit<-'repaid in full'
  else if(z$year==max(years) && !zero) exit<-'censored (end of data)'
  endgap<-z$year<max(years) && !(z$year+1) %in% years && !zero
  if(endgap && exit=='unknown')exit<-'censored (gap)'
  cross<-any(x$crosses_missing_ledger_gap)
  tibble(spell_id=a$spell_id,normalised_name_key=a$normalised_name_key,raw_names=paste(unique(x$raw_debtor_name),collapse=';'),first_year=a$year,last_year=z$year,years_observed=nrow(x),duration_calendar=z$year-a$year+1,entry_decade=10*floor(a$year/10),start_censored_missing_ledger=!(a$year-1) %in% years,end_censored_missing_ledger=endgap,crosses_missing_ledger_gap=cross,right_censored=exit %in% c('censored (gap)','censored (end of data)','unknown'),start_at_corpus_boundary=a$year==min(years),end_at_corpus_boundary=z$year==max(years),entry_mode=if(isTRUE(a$new_advance>0))'new cash advance' else if(isTRUE(a$transferred_in>0))'transfer' else 'opening balance',exit_mode=exit,exit_evidence=paste(e$source_row_id[e$side=='credit'],e$description_raw[e$side=='credit'],e$amount_raw[e$side=='credit'],collapse=' | '),entry_counterparty=a$transfer_counterparties,exit_counterparty=z$transfer_counterparties,source_account_ids=paste(x$account_id,collapse=';'),source_row_ids=paste(x$source_row_ids,collapse=';'))
 }) |> bind_rows()
 # Add rixdollar (_rixdollars) and constant post-1744 guilder (_const_unit) columns.
 d<-unit_columns_v3(d,c('opening_balance','opening_balance_checked','closing_balance','closing_balance_checked','interest_charged','interest_paid_checked','principal_repaid_checked','transferred_in','transferred_out','new_advance','additional_capital_postings','arrears_observed_cumulative','arrears_stock_checked','opening_arrears_stock_checked','opening_principal_checked','closing_principal_checked'))
 list(debtors=d,spells=spells,continuity=bind_rows(links),review=tibble(year=integer(),source_row_id=character(),reason=character(),candidate_ids=character(),impact_amount=numeric(),priority_class=character()))
}

