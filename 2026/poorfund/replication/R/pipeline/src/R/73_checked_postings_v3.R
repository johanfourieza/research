local({
 a<-grep('^--file=',commandArgs(FALSE),value=TRUE)
 p<-if(length(a))dirname(normalizePath(sub('^--file=','',a[1]),winslash='/',mustWork=FALSE)) else getwd()
 candidates<-c(file.path(Sys.getenv('CHURCH_CREDIT_ROOT'),'src/R/config_v3.R'),file.path(p,'config_v3.R'),file.path(p,'src/R/config_v3.R'),file.path(getwd(),'src/R/config_v3.R'))
 hit<-candidates[file.exists(candidates)];if(!length(hit))stop('Cannot find config_v3.R; set CHURCH_CREDIT_ROOT.')
 source(hit[1],local=.GlobalEnv)
})
# =========================================================================================
# 73_checked_postings_v3.R -- reclassify and check individual debtor postings
# =========================================================================================
# Purpose: read every debtor account-year of the deaconry account books (GEM-K
#   1341-1365, DRC Archive, Stellenbosch) posting by posting and assign each line its
#   accounting meaning (opening balance, new cash advance, interest charged, interest
#   paid, principal repaid, transfer to or from another debtor, closing carry-forward)
#   from the Dutch wording, the date and the folio of the contra account. Where the
#   account's own stated totals ("Somma") and a neighbouring year's balance identify a
#   misread or missing amount, the checked amount is used and the evidence recorded.
#   Also removes institutional accounts and single-year alms beneficiaries from the
#   private loan book.
# Pipeline position: a function library. Sourced by 73_repair_panel_v3.R (inside
#   repair_panel_v3()), by 73_round2_products_v3.R, 73_round3_products_v3.R and the 76_*
#   validation scripts. Requires key_v3(), read_entries_v3(), jv3() and write_new_v3()
#   from 71/72/73_build_debtor_panel. Not run on its own.
# Input: build list b from build_funds_v3() (b$debtors, b$entries, b$nonloan_accounts).
# Outputs (output/data/v3/, via write_new_v3, so --check suppresses them):
#   ledger_round4_institutional_exclusions_v3.csv, debtor_posting_corrections_v3.csv
#   (every changed category or amount, with transcribed and checked values and the
#   evidence text), debtor_excluded_nonloan_accounts_v3.csv.
# Conventions: amount_raw (the transcribed g:s:p string) and *_transcribed columns are
#   never changed. Tolerance 0.01 guilder is used for "equal" (about three penningen;
#   one penning is 1/320 guilder). In comparisons across 1 January 1744 a 1743 balance
#   is multiplied by 0.8 (3 ledger guilders per rixdollar before, 2.4 after).
# Folio convention (authors' reading, confirmed by the verifiers): the contra folio of a
#   debtor posting points to the account on the other side. Folio 1 is the capital
#   account (capitaal der armen), so folio-1 debits are openings brought from capital
#   and folio-1 credits are closings carried back to capital; folio 2 is the cash book
#   (cassa), so folio-2 debits are cash advances and folio-2 credits cash receipts.
#   Ordered wording and folio assignments can overwrite earlier classifications (rules below).
# LIMITATION: rules are corpus-wide and were developed against verifier samples (rounds
#   1-4); 48 own-total and 75 debit-credit failures at 0.01 guilder remain
#   (ledger_remaining_arithmetic_failures_v3.csv). Loop order matters: a correction can
#   use the already-checked value of an earlier row and the transcribed value of a
#   later one, because d is updated in place.
# =========================================================================================
# Corpus-wide rules. Verification samples are never inputs to these rules.
# name_key_v3(): name key used for linking a debtor across years. It removes:
#   "wijlen" (the late), widow forms ("wed:e", "weduwe", "de w:e" -> "wed"),
#   "predikant te ..." (minister at ...), "de jonge"/"de oude" (junior/senior),
#   "nu/thans ..." (now/currently ...), "get:t/getrouwd/gehuwd ..." (married to ...),
#   "huisvrouw van" (wife of), and a trailing "de".
#   Example: "de wed:e Jan Smit nu getrouwd met P. Roux" -> "jan smit".
# This deliberately lets a widow's account continue her husband's debt.
# LIMITATION: stripping "de jonge/de oude" can merge father and son with the same name;
#   such homonyms are separated only by the balance-continuity rules downstream.
# Overrides the plain name_key_v3() of 73_build_debtor_panel_v3.R once sourced.
source('src/R/wording_rules_v3.R')
source('src/R/colon_amount_rules_v3.R')
name_key_v3 <- function(x) {
 x<-key_v3(x)
 x<-gsub('\\bwijlen\\b','',x)
 x<-gsub('\\b(de w e|w e|weed e|weed we|weed|wed w|wed we|wed e|weduwe|weduw)\\b','wed',x)
 x<-gsub(' predikant te .*| de jonge$| de oude$| d oude$| d jonge$','',x)
 x<-gsub('^(de |d )?(weed we|wed we|weed e|wed e|weduwe|weduw|wed) (van )?','',x)
 x<-sub(' (nu|thans|get t|getrouwd|gehuwd) .*','',x)
 x<-sub(' (weed we|weed e|wed e|weduwe) .*','',x)
 x<-sub(' wed .*','',x)
 x<-sub(' (weduwe|wed e|weed e|wed)$','',x)
 x<-gsub('^(de )?(huisvrouw|huijsvrouw) van | (de )?(huisvrouw|huijsvrouw) van$','',x)
 x<-sub(' de$','',x)
 trimws(gsub(' +',' ',x))
}
# -----------------------------------------------------------------------------------------
# checked_postings_v3(b): returns b with b$debtors replaced by the checked panel. For each
# account-year it rewrites parsed_lines_json (categories and checked amounts), recomputes
# opening/closing balances, interest charged/paid, advances, repayments and transfers,
# and keeps the transcribed versions in *_transcribed and parsed_lines_transcribed_json.
# -----------------------------------------------------------------------------------------
checked_postings_v3 <- function(b) {
 # FIX 8: neighbour controls always visit account-years in chronological source order.
 d<-b$debtors |> arrange(year,document_id,table_index,header_row_index); audit<-list()
 # Institutional accounts that are not private households, matched on the key of the
 # account heading: "Caabse Kerck" (the Cape church), "kerkelijke ornamenten" (church
 # ornaments), "d:e Comp:e" (the VOC), the Burgerraden (burgher councillors), the Bijbel
 # en School Commissie, the Amsterdam predikanten and Meijboom (a library claim), the
 # "gedrukte kleine munt" (printed small coin) and "Boetens van wijk-meesteren" (fines of
 # the ward masters). The list follows the round-four verifier's reading of these
 # headings (verification/round4_collection/COLLECTION_VERIFICATION.md, section 2).
 # Historical church spelling and the Company's account are not households.
 institution_name<-key_v3(d$raw_debtor_name)
 corporate<-grepl('^(caabse kerck|kerkelijke ornam|d e comp)|burgerrad|burgerraad|bijbel.*school.*comm|predikant.*amsterdam|amsterdam.*predikant|meijboom.*amsterdam|hubert.*meijboom.*e[iy]ken|gedrukte.*kleine.*munt|boetens.*wijk',institution_name)
 write_new_v3(d[corporate & !d$institutional_debtor,] |> select(account_id,year,raw_debtor_name), 'ledger_round4_institutional_exclusions_v3.csv')
 d$institutional_debtor<-d$institutional_debtor | corporate
 # nk: linking key for every account-year; intfolio_year: the folios on which interest
 # charges are posted in each year (used to classify blank debits below).
 nk<-name_key_v3(d$raw_debtor_name)
 charge_entries<-b$entries[b$entries$category=='interest_charged',]
 charge_entries$year<-d$year[match(charge_entries$account_id,d$account_id)]
 intfolio_year<-split(charge_entries$folio_raw,charge_entries$year)
 fields<-c('opening_balance','closing_balance','interest_charged','interest_paid','principal_repaid','new_advance','transferred_in','transferred_out','debit_credit_difference')
 for(n in fields)d[[paste0(n,'_transcribed')]]<-d[[n]]
 d$parsed_lines_transcribed_json<-d$parsed_lines_json
 d$own_total_evidence<-'';d$own_total_debit_residual<-NA_real_;d$own_total_credit_residual<-NA_real_
 # ---- per account-year loop -------------------------------------------------------------
 for(i in seq_len(nrow(d))) {
  e<-read_entries_v3(d$parsed_lines_json[i]); old<-e
  # Unlabelled bottom totals are identifiable when the other side explicitly
  # states the same total, even when a missing posting prevents a sum match.
  stated<-unique(na.omit(e$amount[e$category=='stated_total']))
  for(side in c('debit','credit')) {
   tailrow<-tail(which(e$side==side),1)
   if(length(tailrow) && e$category[tailrow]=='amount_only' && !is.na(e$amount[tailrow]) && e$amount[tailrow] %in% stated)e$category[tailrow]<-'stated_total'
  }
  # Word flags. key_v3() turns "p:r 't capitaal" into "p r t capitaal", "int:t" into
  # "int t", "cap:l" into "cap l". Dates: "jan" = January; "dec", "xb"/"x b" (Xber,
  # i.e. December) = December.
  k<-key_v3(e$description_raw); dates<-key_v3(e$date_raw)
  interest<-grepl('intrest|interest|int t|interess|renten?',k)
  jan<-grepl('jan',dates); dec<-grepl('dec|xb|x b',dates)
  cap<-capital_wording_v3(e$description_raw)
  debt<-e$side=='debit'; credit<-!debt
  # Debit, interest wording, January and capital, or arrears wording ("aan 't capitaal
  # over veragterde interesten", to capital for overdue interest): inherited interest
  # carried in the opening, not a new charge. Not if paid through cash ("cassa").
  # "idem" interest lines in January are likewise part of the opening.
  # A December interest debit not via cash is the year's charge ("interest_charged").
  # A cash debit with receipt wording ("ontfangen", "opgenomen", "geleend", "gereijkt",
  # "uijt gereijkt": received, taken up, lent, handed out) is a new cash advance.
  e$category[debt & interest & ((jan & cap) | grepl('veragter|agterstall|achterstall',k)) & !grepl('cassa',k)]<-'opening'
  e$category[debt & interest & jan & grepl('idem|ijdem',k)]<-'opening'
  e$category[debt & interest & dec & !grepl('cassa',k)]<-'interest_charged'
  e$category[debt & grepl('cassa',k) & grepl('ontf|ontvang|opgen|op gen|leen|heeft ont|gereijk|uijt gere',k)]<-'new_advance'
  # Contra-folio rules (see header): folio 1 = capital account, folio 2 = cash book.
  # Folio-1 capital debit = opening; folio-1 capital credit = closing carry-forward;
  # folio-2 capital or cash debit = new advance, revisited in the next loop.
  e$category[credit & cap & e$folio_raw=='1' & !interest]<-'closing'
  e$category[debt & e$folio_raw=='1' & (cap | grepl('cassa',k))]<-'opening'
  e$category[credit & e$folio_raw=='1' & (cap | grepl('cassa',k))]<-'closing'
  e$category[debt & e$folio_raw=='2' & (cap | grepl('cassa',k))]<-'new_advance'
  # A contra folio is not proof of a cash advance. Opening capital and
  # a uniquely matched preceding closing take precedence, including cash-
  # labelled openings and a misdated June opening. Amounts are untouched.
  # A folio-2 "advance" is re-read as an opening when it is dated the first of January
  # ("p:mo" / "primo Januarij", "1 Jan") on capital without loan wording, or when it
  # equals a unique prior-year closing of a similar name (edit distance <= 0.25 of the
  # longer key; 1743 closings x 0.8 when the account is in 1744). If the January
  # capital line has no prior closing but a part-year interest charge exists ("7
  # maanden", "dagen": months, days, not "jaar"), it is left ambiguous.
  prior_pool<-which(d$year==d$year[i]-1)
  prior_dist<-as.numeric(adist(nk[i],nk[prior_pool]))/pmax(nchar(nk[i]),nchar(nk[prior_pool]))
  for(j in which(debt & e$category=='new_advance')) {
   match_prior<-prior_pool[prior_dist<=.25 & !is.na(d$closing_balance[prior_pool]) &
    abs(d$closing_balance[prior_pool]*ifelse(d$year[i]==1744,.8,1)-e$amount[j])<.01]
   opening_date<-jan[j] && grepl('p mo|primo|pm o|pmo|^1 ',dates[j])
   partial_charge<-any(debt & interest & grepl('maand|dagen|daage|[0-9] m ',k) & !grepl('jaar',k))
   if(opening_date && cap[j] && !length(match_prior) && partial_charge) {
    e$category[j]<-'ambiguous_opening_or_advance'
   } else if((opening_date && cap[j] && !grepl('ontf|leen|opgen',k[j])) ||
      (length(match_prior)==1 && !any(debt & e$category=='opening') &&
       (opening_date || cap[j])))e$category[j]<-'opening'
  }
  # Folio-2 capital credits are first treated as unallocated cash receipts.
  e$category[credit & e$folio_raw=='2' & cap]<-'unallocated_receipt'
  # Explicit December closing is a balance carried forward, including at gaps.
  # Folio 2 alone is not cash evidence. Nonclosing capital receipts remain cash.
  # Closing wording overrides the cash folio: "p:r 't capitaal omme te sluijten" (to
  # capital, to close [the account]) posted in December is the carry-forward to next
  # year's book, not cash, unless it also says "afleggen"/"voldoening" (repayment).
  # Authors' reading confirmed by the round-four verifier: e.g. Rijkvoet 1759
  # (kas_doc_0083:1:144) and Wijffenbagh 1767 had been read as cash.
  closing_wording<-credit & cap & dec & grepl('om.*slu',k) & !grepl('aflegg|voldoen',k)
  e$category[closing_wording]<-'closing'
  # Explicit interest-only receipts and explicit discharge wording supply
  # stronger checked evidence when a contra folio itself is inconsistent.
  # Explicit interest receipts via cash ("per cassa ... intrest"), not closings.
  # "in afleggen/voldoening van zijn capitaal" (in discharge/settlement of his capital)
  # is a mixed repayment (principal plus interest, split decided in 73_repair_panel).
  # Cash credits "in afkorting/afleggen" of a "kustingbrief", "termijn" or "paaij"
  # (instalment of a mortgage bond) without interest wording are principal repayments.
  e$category[credit & interest & grepl('cassa',k) & !cap & !grepl('slu|balan',k)]<-'interest_paid'
  explicit_discharge<-credit & grepl('af[f]?legg|voldoen',k) & cap
  e$category[explicit_discharge]<-'mixed_repayment'
  e$category[credit & interest & is.finite(principal_reduction_v3(e$description_raw))]<-'mixed_repayment'
  instalment<-credit & grepl('cassa',k) & grepl('af[f]?legg|af[f]?kort',k) & grepl('custing|kusting|terme?ijn|paaij',k) & !interest
  e$category[instalment]<-'principal_repaid'
  # Reapply the shared cash rule after contra-folio overrides. Match the nearest
  # later same-name account, allowing a unique spelling variant only with balance
  # corroboration; the posting amounts are never changed by this rule.
  later_pool<-which(d$year>d$year[i] & nk==nk[i])
  if(!length(later_pool)) {
   candidates<-which(d$year>d$year[i] & d$year<=d$year[i]+2)
   dist<-as.numeric(adist(nk[i],nk[candidates]))/pmax(nchar(nk[i]),nchar(nk[candidates]))
   later_pool<-candidates[dist<=.25]
  }
  if(length(later_pool))later_pool<-later_pool[d$year[later_pool]==min(d$year[later_pool])]
  later_openings<-if(length(later_pool)==1)d$opening_balance[later_pool]/ifelse(d$year[i]<1744 && d$year[later_pool]>=1744,.8,1) else numeric()
  e<-cassa_categories_v3(e,later_openings)
  # Undated "idem" or arrears interest lines after a January opening = inherited stock.
  # Early books put inherited interest on an undated idem line immediately
  # after the January capital opening; the dated December charge is separate.
  oi<-which(debt & e$category=='opening' & jan)
  if(length(oi)) {
   inherited<-debt & interest & !nzchar(dates) & grepl('^idem|veragter|agterstall|achterstall',k)
   e$category[inherited]<-'opening'
  }
  # Closing candidates below follow the earlier ordered wording and contra-folio assignments.
  # Debit "aan J. H. Smit" (two or more initials then a surname, no capital/interest/cash
  # wording) = transfer of a debt in from that person; counterparty kept. Single-initial
  # names are not caught by this pattern.
  # Credits "per 2 partijen", "parthijen", "diverse persoonen" (to two parties, several
  # persons) = transfer out to grouped successors, not a repayment.
  # Initialled personal counterparties must not be mistaken for abbreviated capital.
  personal<-grepl('^(aan|a|an|aen) [a-z] [a-z] [a-z]+',k) & !cap & !interest & !grepl('cassa|journal|journa',k)
  e$category[debt & personal & e$category %in% c('unclassified','opening')]<-'transfer_in'
  e$counterparty[debt & personal]<-sub('^(aan|a|an|aen) ','',k[debt & personal])
  grouped<-credit & grepl('part[hyie]+|pathie|divers.*persoon',k) & !cap & !e$category %in% c('stated_total','closing')
  e$category[grouped]<-'transfer_out';e$counterparty[grouped]<-e$description_raw[grouped]
  # A blank-description debit posted on the folio used for that year's interest
  # charges is read as an interest charge.
  # One blank debit, posted against the interest folio, is an interest posting.
  intfolios<-unique(intfolio_year[[as.character(d$year[i])]])
  blank<-debt & !nzchar(k) & e$category=='amount_only' & nzchar(e$folio_raw) & e$folio_raw %in% intfolios
  e$category[blank]<-'interest_charged'
  notes<-if(any(explicit_discharge))paste(e$source_row_id[explicit_discharge],'Explicit discharge of capital; checked as settlement receipt, subject to account balance reconciliation') else character()
  # Single explicit full repayment during the year ("per cassa in afleggen ... capitaal",
  # not in December) equal to the complete debit side: a settlement receipt.
  settle<-which(credit & grepl('cassa',k) & grepl('af[f]?leggen|voldoening',k) & cap & !dec)
  ds0<-sum(e$amount[debt & !e$category %in% c('stated_total','amount_only','zero_placeholder')])
  if(length(settle)==1 && isTRUE(abs(e$amount[settle]-ds0)<.01)) {
   e$category[settle]<-'mixed_repayment'
   notes<-c(notes,paste(e$source_row_id[settle],'Explicit full repayment during year equals complete debit balance; checked settlement overrides contradictory capital folio'))
  }
  # Misread annual charge: if both stated side totals agree, the credit postings sum to
  # them, and either the next year's charge (1744 charge / 0.8 for a 1743 account) or a
  # confirmed opening corroborates the implied charge, use the implied amount.
  # A single annual charge can be checked against two independent side
  # totals and the next observed annual charge. Preserve the raw digit.
  ii<-which(debt & e$category=='interest_charged')
  dt<-unique(na.omit(e$amount[debt & e$category=='stated_total']))
  ct<-unique(na.omit(e$amount[credit & e$category=='stated_total']))
  others<-which(debt & !e$category %in% c('interest_charged','stated_total','amount_only','zero_placeholder'))
  neighbor<-which(d$year==d$year[i]+1 & nk==nk[i])
  if(length(ii)==1 && length(dt)==1 && length(ct)==1 && abs(dt-ct)<.01) {
   implied<-dt-sum(e$amount[others]);next_charge<-if(length(neighbor)==1)d$interest_charged[neighbor]/ifelse(d$year[i]==1743,.8,1) else NA_real_
   prior<-which(d$year==d$year[i]-1 & nk==nk[i])
   opening_confirmed<-length(prior)==1 && all(e$category[others]=='opening') && isTRUE(abs(sum(e$amount[others])-d$closing_balance[prior]*ifelse(d$year[i]==1744,.8,1))<.01)
   credit_sum<-sum(e$amount[credit & !e$category %in% c('stated_total','amount_only','zero_placeholder')])
   if(isTRUE(implied>0 && (isTRUE(abs(implied-next_charge)<.01) || opening_confirmed) && abs(credit_sum-ct)<.01) && !isTRUE(abs(e$amount[ii]-implied)<.01)) {
    e$amount[ii]<-implied;notes<-c(notes,paste(e$source_row_id[ii],'Annual charge checked from matching side totals, credit postings and independently confirmed opening or next-year charge:',implied))
   }
  }
  # Undescribed December debit with no other charge, at most 6% of identified funding:
  # read as a part-year interest charge (6% is the contract rate on every loan in the
  # transcription; verification/LEDGER_VERIFICATION.md, check 4).
  blank_dec<-which(debt & !nzchar(k) & dec & e$category=='unclassified' & !is.na(e$amount))
  funding<-sum(e$amount[debt & e$category %in% c('opening','transfer_in','new_advance')])
  if(length(blank_dec)==1 && !any(e$category=='interest_charged') && isTRUE(e$amount[blank_dec]>0 && e$amount[blank_dec]<=.06*funding)) {
   e$category[blank_dec]<-'interest_charged';notes<-c(notes,paste(e$source_row_id[blank_dec],'Undescribed December debit consistent with part-year charge, at most 6% of identified funding; classification inferred'))
  }
  # Restore missing separators only where one unique one/two-posting digit-run
  # solution reconciles the account's own stated total. Interest rates and later
  # openings are diagnostics, never sufficient authority to change an amount.
  for(side in c('debit','credit')) {
   fix<-colon_side_v3(e,side)
   if(length(fix$solutions)==1) {
    e$category[fix$terminal_total]<-'stated_total'
    z<-fix$solutions[[1]]
    for(q in seq_len(nrow(z))) {
     j<-z$j[q]
     notes<-c(notes,paste(e$source_row_id[j],side,'Missing guilder-stuiver colon: transcribed',e$amount[j],
      'checked',z$value[q],'; unique digit-run solution to own stated total',fix$total,
      '; jointly solved rows',paste(e$source_row_id[z$j],collapse=',')))
     e$amount[j]<-z$value[q]
    }
   }
  }
  # Round 9: independently reread source-specific errors. Guards deliberately
  # fail if the underlying transcription changes. Only checked postings change;
  # the standard audit below retains raw values and this arithmetic evidence.
  if(d$account_id[i]=='kas_doc_0015:1:121') {
   oo<-which(debt & e$category=='opening');cc<-which(credit & e$category=='closing')
   totals<-which(e$source_row_id=='kas_doc_0015:1:123')
   nn<-which(d$year==1688 & nk==nk[i])
   stopifnot(length(oo)==1,length(cc)==1,length(totals)==2,
    e$amount[oo]==152,is.na(e$amount[cc]),
    e$amount[totals[e$side[totals]=='credit']]==1613.5,
    grepl('1613:\\[10\\]',e$amount_raw[totals[e$side[totals]=='debit']]),
    length(nn)==1,d$opening_balance[nn]==1613,
    sum(e$amount[e$category=='interest_charged'])==90)
   e$category[totals]<-'stated_total';e$amount[totals]<-1613.5
   e$amount[oo]<-1523.5;e$amount[cc]<-1613.5
   notes<-c(notes,'Round 9 Victor: row 123 both totals f1613:10 (debit stuivers bracketed); no cash credit; opening = 1613.5 - 90 = 1523.5; blank closing = 1613.5. 1688 opening numeral 1613 omits stuivers, but its wording explicitly gives capital 1500 plus arrears 113:10, independently confirmed by 1688 capital-account credit row 264. Restricted to this proven source case; not an exact numeral-only next-opening rule.')
  }
  fixes9<-list(
   'kas_doc_0024:1:329'=list(row='kas_doc_0024:1:330',side='debit',old=40.75,new=4.75,total=110.75,evidence='Round 9 Bengalen: 100 + 4.75 + 6 = both totals 110.75; credit 4.75 + 106 = 110.75; 9.5 months at 6 percent on 100 = 4.75.'),
   'kas_doc_0065:1:202'=list(row='kas_doc_0065:1:203',side='debit',old=4440,new=1440,total=4800,evidence='Round 9 Wijdenaar: 3180 + 1440 + 180 = both totals 4800 = credit 180 + 4620; Elisabeth Smit reciprocal transfer row 206 explicitly 1440.'),
   'kas_doc_0124:1:185'=list(row='kas_doc_0124:1:186',side='credit',old=814.7,new=14.7,total=814.7,evidence='Round 9 Tichij: opening 806.7 + charge 8 = both totals 814.7; transfer to Vos 800 leaves cash 14.7.'))
  f9<-fixes9[[d$account_id[i]]]
  if(!is.null(f9)) {
   jj<-which(e$source_row_id==f9$row & e$side==f9$side)
   tt9<-e$amount[e$category=='stated_total']
   stopifnot(length(jj)==1,e$amount[jj]==f9$old,length(tt9)==2,all(abs(tt9-f9$total)<1e-8))
   e$amount[jj]<-f9$new
   for(ss9 in c('debit','credit'))stopifnot(abs(sum(e$amount[e$side==ss9 & !e$category %in% c('stated_total','zero_placeholder','amount_only')])-f9$total)<1e-8)
   notes<-c(notes,f9$evidence)
  }
  # Own-total checks (two passes, each side). (1) One missing or malformed posting
  # (e.g. "34:23", "1258:3-:-") = stated side total less the other postings. (2) A
  # balance line (opening on the debit side, closing on the credit side) is corrected
  # only if the implied value agrees with the neighbouring year's balance or the other
  # side balances independently; if the neighbour confirms the transcribed digit, the
  # transcription is kept and the conflict noted.
  # Solve one unknown posting from its own stated side total. Never replace raw strings.
  for(pass in 1:2) for(side in c('debit','credit')) {
   ids<-which(e$side==side & !e$category %in% c('stated_total','zero_placeholder','amount_only'))
   tt<-e$amount[e$side==side & e$category=='stated_total'];tt<-unique(tt[!is.na(tt)])
   unknown<-ids[is.na(e$amount[ids])]
   if(length(tt)==1 && length(unknown)==1) {
    v<-tt-sum(e$amount[setdiff(ids,unknown)])
    if(v>=0) {e$amount[unknown]<-v;notes<-c(notes,paste(e$source_row_id[unknown],side,'one missing/malformed amount = own total less other postings:',v))}
   }
   # A balance-digit correction needs own total plus a neighbouring balance or a balanced opposite side.
   target<-ids[e$category[ids]==if(side=='debit')'opening' else 'closing']
   if(side=='debit' && !length(target))target<-ids[e$category[ids] %in% c('new_advance','transfer_in')]
   if(length(target)==1 && length(tt)==1 && !anyNA(e$amount[setdiff(ids,target)])) {
    v<-tt-sum(e$amount[setdiff(ids,target)])
    pool<-which(d$year==d$year[i]+if(side=='debit')-1 else 1)
    same<-pool[nk[pool]==nk[i]]
    neighbor<-if(side=='debit')d$closing_balance[same] else d$opening_balance[same]
    if(side=='debit' && d$year[i]==1744)neighbor<-neighbor*.8
    if(side=='credit' && d$year[i]==1743)neighbor<-neighbor/.8
    other<-which(e$side!=side & !e$category %in% c('stated_total','zero_placeholder','amount_only'))
    supports_raw<-length(same)==1 && isTRUE(abs(neighbor-e$amount[target])<.01)
    if(supports_raw && !isTRUE(abs(e$amount[target]-v)<.01))notes<-c(notes,paste(e$source_row_id[target],'Own-total implication',v,'conflicts with adjacent balance confirming transcribed',e$amount[target],'; unresolved, balance retained'))
    other_agrees<-length(other)>0 && isTRUE(abs(sum(e$amount[other])-tt)<.01) && !supports_raw
    neighbor_agrees<-length(same)==1 && isTRUE(abs(neighbor-v)<.01)
    if((neighbor_agrees || other_agrees) && v>=0 && !isTRUE(abs(e$amount[target]-v)<.001)) {
     e$amount[target]<-v;notes<-c(notes,paste(e$source_row_id[target],side,if(neighbor_agrees)'own total and adjacent balance agree:' else 'sole balance residual from own total, independently balanced opposite side; conditional on other postings:',v))
    }
   }
  }
  # Correct a stated total only if BOTH independently summed posting sides
  # agree, and the opposite stated total confirms that common sum.
  di0<-which(debt & !e$category %in% c('stated_total','zero_placeholder','amount_only'))
  cr0<-which(credit & !e$category %in% c('stated_total','zero_placeholder','amount_only'))
  ds<-sum(e$amount[di0]);cs<-sum(e$amount[cr0])
  if(isTRUE(abs(ds-cs)<.01))for(side in c('debit','credit')) {
   tt<-which(e$side==side & e$category=='stated_total')
   ot<-e$amount[e$side!=side & e$category=='stated_total']
   if(length(tt)==1 && any(abs(ot-ds)<.01,na.rm=TRUE) && !isTRUE(abs(e$amount[tt]-ds)<.01)) {
    e$amount[tt]<-ds;notes<-c(notes,paste(e$source_row_id[tt],side,'stated total corrected: both posting sums and opposite stated total agree:',ds))
   }
  }
  # A wrong stated total is not a reason to force a wrong closing: require
  # independently balanced debit postings and next-year opening as corroboration.
  ci<-which(credit & e$category=='closing');di<-which(debt & !e$category %in% c('stated_total','zero_placeholder','amount_only'))
  cr<-which(credit & !e$category %in% c('stated_total','zero_placeholder','amount_only','closing'))
  pool<-which(d$year==d$year[i]+1 & nk==nk[i])
  # A folio-1 December credit labelled "per cassa" is a capital closing only if it equals
  # next year's opening and the complete debit side, and no closing line exists.
  # A cash-labelled folio-1 credit is a capital closing only when it equals
  # the next opening and the complete debit side, with no existing closing posting.
  cashclose<-which(credit & grepl('cassa',k) & !interest & e$folio_raw=='1' & dec)
  if(length(cashclose)==1 && length(pool)==1 && !length(ci) && isTRUE(abs(e$amount[cashclose]-d$opening_balance[pool])<.01) && isTRUE(abs(sum(e$amount[di])-e$amount[cashclose])<.01)) {
   e$category[cashclose]<-'closing';ci<-cashclose;cr<-setdiff(cr,ci)
   notes<-c(notes,paste(e$source_row_id[ci],'Cash label conflicts with folio 1, complete debit total and next opening; checked as capital closing'))
  }
  # Closing = debits less other credits when that equals next year's opening (x 0.8 for
  # a 1743 account). A malformed sole closing is filled from the residual if it is within
  # one guilder of the stated debit total.
  v<-sum(e$amount[di])-sum(e$amount[cr])
  if(length(ci)==1 && length(pool)==1 && isTRUE(v>=0) && isTRUE(abs(v*ifelse(d$year[i]==1743,.8,1)-d$opening_balance[pool])<.01) && !isTRUE(abs(e$amount[ci]-v)<.001)) {
   e$amount[ci]<-v;notes<-c(notes,paste(e$source_row_id[ci],'debit postings less other credits and next opening agree:',v))
  }
  if(length(ci)==1 && is.na(e$amount[ci]) && isTRUE(v>=0) && !anyNA(e$amount[di])) {
   totals<-unique(na.omit(e$amount[debt & e$category=='stated_total']))
   if(length(totals)==1 && abs(v-totals)<=1) {
    e$amount[ci]<-v;notes<-c(notes,paste(e$source_row_id[ci],'Malformed sole closing: checked posting residual',v,'; debit stated total differs by',totals-v,'; conditional on intact debit postings'))
   }
  }
  # Recompute account-year fields from the checked categories. interest_paid is NA when
  # any receipt is unallocated or mixed: the ledger does not split principal from
  # interest in those years (allocation is attempted in 73_repair_panel_v3.R).
  # A balanced account with credits but no closing line is closed (closing = 0).
  sm<-function(cats) {v<-e$amount[e$category %in% cats];if(!length(v))0 else sum(v)}
  d$opening_balance[i]<-if(any(e$category=='opening'))sm('opening') else if(any(e$category %in% c('new_advance','transfer_in')))0 else NA_real_
  d$closing_balance[i]<-if(any(e$category=='closing'))sm('closing') else NA_real_
  for(n in c('interest_charged','interest_paid','principal_repaid','new_advance'))d[[n]][i]<-sm(n)
  d$transferred_in[i]<-sm('transfer_in');d$transferred_out[i]<-sm('transfer_out')
  cash<-which(credit & e$category %in% c('interest_paid','principal_repaid','unallocated_receipt','mixed_repayment'))
  d$interest_paid[i]<-if(any(e$category %in% c('unallocated_receipt','mixed_repayment')))NA_real_ else sm('interest_paid')
  if(!length(ci) && !anyNA(e$amount[c(di,cr)]) && abs(sum(e$amount[di])-sum(e$amount[cr]))<.01 && length(cr))d$closing_balance[i]<-0
  for(side in c('debit','credit')) {
   ids<-which(e$side==side & !e$category %in% c('stated_total','zero_placeholder','amount_only'))
   tt<-unique(na.omit(e$amount[e$side==side & e$category=='stated_total']))
   d[[paste0('own_total_',side,'_residual')]][i]<-if(length(tt)==1)sum(e$amount[ids])-tt else NA_real_
  }
  d$debit_credit_difference[i]<-sum(e$amount[di])-sum(e$amount[c(cr,ci)])
  d$own_total_evidence[i]<-paste(notes,collapse=' | ')
  # Audit trail: every changed category or amount, with transcribed and checked values.
  changed<-which(e$category!=old$category | is.na(e$amount)!=is.na(old$amount) | (!is.na(e$amount)&!is.na(old$amount)&abs(e$amount-old$amount)>.001))
  if(length(changed))audit[[length(audit)+1]]<-tibble(account_id=d$account_id[i],year=d$year[i],source_row_id=e$source_row_id[changed],side=e$side[changed],description_raw=e$description_raw[changed],amount_raw=e$amount_raw[changed],amount_transcribed=old$amount[changed],amount_checked=e$amount[changed],category_transcribed=old$category[changed],category_checked=e$category[changed],evidence=paste(notes,collapse=' | '))
  d$parsed_lines_json[i]<-jv3(e)
 }
 write_new_v3(bind_rows(audit),'debtor_posting_corrections_v3.csv')
 # Single-year beneficiary accounts: an account with no interest charge, no loan
 # instrument wording (obligatie, kusting, leen, schepenkennis), no cash debit, one debit
 # posting, and a named alms payment "aalmoes ... voor <name>" at least as large is a
 # relief beneficiary, not a borrower; moved to the non-loan file.
 alms<-b$entries[grepl('aalm.*voor',key_v3(b$entries$description_raw)),]
 operational<-rep(FALSE,nrow(d))
 if(nrow(alms))for(i in which(d$interest_charged==0)) {
  nm<-name_key_v3(d$raw_debtor_name[i]);ee<-read_entries_v3(d$parsed_lines_json[i])
  if(grepl('oblig|custing|kusting|leen|schepen',key_v3(paste(ee$description_raw,collapse=' '))))next
  if(any(ee$side=='debit' & grepl('cassa',key_v3(ee$description_raw))))next
  hit<-grepl(paste0('voor ',nm,'($| )'),key_v3(alms$description_raw))
  vals<-ee$amount[ee$side=='debit' & !ee$category %in% c('stated_total','amount_only','zero_placeholder')]
  operational[i]<-sum(nk==nm)==1 && length(vals)==1 && isTRUE(vals>0) && any(hit & alms$amount>=vals,na.rm=TRUE)
 }
 if(any(operational)) {
  b$nonloan_accounts<-bind_rows(b$nonloan_accounts,mutate(d[operational,],exclusion_reason='Single-year beneficiary account covered by a named alms receipt; no loan funding, interest or loan instrument'))
  write_new_v3(b$nonloan_accounts,'debtor_excluded_nonloan_accounts_v3.csv')
  d<-d[!operational,]
 }
 b$debtors<-d;b
}
