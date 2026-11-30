local({
 a<-grep('^--file=',commandArgs(FALSE),value=TRUE)
 p<-if(length(a))dirname(normalizePath(sub('^--file=','',a[1]),winslash='/',mustWork=FALSE)) else getwd()
 candidates<-c(file.path(Sys.getenv('CHURCH_CREDIT_ROOT'),'src/R/config_v3.R'),file.path(p,'config_v3.R'),file.path(p,'src/R/config_v3.R'),file.path(getwd(),'src/R/config_v3.R'))
 hit<-candidates[file.exists(candidates)];if(!length(hit))stop('Cannot find config_v3.R; set CHURCH_CREDIT_ROOT.')
 source(hit[1],local=.GlobalEnv)
})
source('src/R/text_keys_v3.R')
# =======================================================================================
# 72_repair_controls_v3.R
# Church Credit (Fourie and Theron), deaconry ledger build v3: evidence-based controls.
#
# PURPOSE
#   Helper file, never run on its own. Defines repair_controls_v3(), applied to the parse
#   produced by 72_build_fund_series_v3.R, and unit_columns_v3(), which adds the
#   presentation-unit columns used by every later stage. The controls fill or correct
#   *_checked columns using stated totals, neighbouring stocks, candidate closings and
#   sole explicit postings under the separate rules below; transcribed amounts and parsed postings are
#   never changed. It also removes non-loan and creditor accounts from the debtor panel.
#
# POSITION IN THE PIPELINE
#   Sourced by 72_build_fund_series_v3.R (inside build_funds_v3), 73_build_debtor_panel,
#   73_round3_products, 76_build_real_series and 76_round2_validation. Not a manifest
#   entrypoint; its writes are logged under the calling stage.
#
# OUTPUTS (written through write_new_v3, so --check and --overwrite apply)
#   output/data/v3/fund_capital_controls_v3.csv   one row per capital account and side
#   output/data/v3/debtor_excluded_nonloan_accounts_v3.csv  (extended again by
#     73_checked_postings_v3.R)
#
# CONVENTIONS
#   Amounts are ledger guilders: g + s/20 + p/320 (guilders:stuivers:penningen).
#   The ledger guilder is 1/3 rixdollar before 1 January 1744 and 1/2.4 from then on.
#   Transcribed amounts are never altered; corrections live in *_checked columns, each
#   with its evidence (control_note, source_row_id). Missing years are never
#   interpolated; NA means not observed, never zero.
#
# CACHE NOTE
#   The MD5 of this file is part of ledger_signature_v3() in script 72; any edit,
#   including a comment, invalidates ledger_build_cache_v3.rds. Results are unaffected.
# =======================================================================================
# Original header line:
# Evidence-based controls; transcribed amounts and parsed postings remain intact.
# Same normalisation as key_v3() in script 71 (redefined here, with as.character(), so
# that this file can be sourced on its own). See the fixed ICU transliteration rule there.
key_v3 <- function(x) {
 x<-ascii_v3(x)
 trimws(gsub(' +',' ',tolower(gsub('[^a-zA-Z0-9]+',' ',x))))
}
#' Add presentation-unit columns for the 1744 unit-of-account change.
#' @param x data frame with a numeric year column. @param cols monetary columns.
#' For each column n adds n_const_unit (constant post-1744 ledger guilders: x 0.8
#' before 1744, x 1 from 1744) and n_rixdollars (/3 before 1744, /2.4 from 1744).
#' Provenance of the factors: on 1 January 1744, 73 of 76 name-matched balances are
#' carried forward at exactly 0.8 of the 1743 closing, and 64 of 71 interest charges
#' fall to 0.8 of the 1743 charge. Debtor/probate pairs settle the direction: in 20
#' pre-1744 pairs ledger principal equals the probate guilder amount (3 guilders per
#' rixdollar); in 12 post-1744 pairs it is 0.8 x the probate guilders = 2.4 x the
#' probate rixdollars (verification/round2/LEDGER_VERIFICATION_ROUND2.md, check 5).
#' Columns already carrying a unit suffix are skipped; a row with year NA gets NA.
unit_columns_v3 <- function(x, cols) {
 x$unit_regime<-ifelse(x$year<1744,'pre1744','from1744')
 x$constant_unit_factor<-ifelse(x$year<1744,.8,1)
 cols<-cols[!grepl('_const_unit|_rixdollars|_transcribed$',cols)]
 for(n in intersect(cols,names(x))) {
  x[[paste0(n,'_const_unit')]]<-x[[n]]*x$constant_unit_factor
  x[[paste0(n,'_rixdollars')]]<-x[[n]]/ifelse(x$year<1744,3,2.4)
 }
 x$primary_monetary_columns<-'_const_unit (post-1744 guilders); _rixdollars; unsuffixed legacy amounts are transcribed-unit audit'
 x
}
#' Apply the evidence-based controls to a parsed build.
#' @param b list from parse_ledgers_v3()/build_funds_v3(): fund, annual, entries,
#'   debtors, ...
#' @return b with fund and annual carrying *_checked columns and unit columns, debtors
#'   reduced to loan accounts, and b$nonloan_accounts listing what was removed.
#' Writes fund_capital_controls_v3.csv and debtor_excluded_nonloan_accounts_v3.csv.
repair_controls_v3 <- function(b) {
 f<-b$fund; a<-b$annual
 # House-rent accounts ("Huijshuur", "Huurpenningen") were caught by the "houses" asset
 # pattern; reclassify them as an income account and recompute the asset aggregates.
 rent<-grepl('^hu[ijy]+[sz].*(huur|huer)|^huur',key_v3(f$raw_name))
 f$standard_account_name[rent]<-'house_rent';f$asset_class[rent]<-NA_character_
 for(y in a$year) {
  i<-match(y,a$year);z<-f[f$year==y,]
  a$houses[i]<-complete_sum_v3(z$closing_balance[z$standard_account_name=='houses'])
  a$income_house_rent[i]<-complete_sum_v3(z$closing_balance[z$standard_account_name=='house_rent'])
  a$nonloan_assets[i]<-complete_sum_v3(z$closing_balance[!is.na(z$asset_class) & z$asset_class!='doubtful_debts'])
 }
 # Checked stocks start equal to the transcription. A closing the parser could only
 # identify as a candidate (an unnamed December transfer) fills a missing closing here.
 f$opening_balance_checked<-f$opening_balance
 f$closing_balance_checked<-coalesce(f$closing_balance,f$closing_candidate)
 f$control_note<-''; audit<-list()
 # Missing opening stock of a cash/house/other asset account: take the single January
 # debit worded as a capital reference ("aan 't capitaal", "a: cap:l", "an 't capitael").
 for(i in which(f$standard_account_name %in% c('cash','houses','other','other_assets') & is.na(f$opening_balance_checked))) {
  ee<-b$entries[b$entries$account_id==f$account_id[i],]
  ix<-which(ee$side=='debit' & grepl('^((aan|aen|an|a) )?(t ?)?cap(it| l)',key_v3(ee$description_raw)) & (grepl('jan',key_v3(ee$date_raw)) | !nzchar(ee$date_raw)))
  if(length(ix)==1) {f$opening_balance_checked[i]<-ee$amount[ix];f$control_note[i]<-paste('Opening stock recovered from capital-reference debit',ee$source_row_id[ix])}
 }
 # Capital account controls. On each side the target posting (credit side: the opening;
 # debit side: the closing, or failing that the last "aan diverse parthijen" debit) is
 # replaced by the stated Somma minus all other postings on that side, but only when
 # that implied value also equals the neighbouring stock: the previous year's capital
 # control for an opening, next year's transcribed opening for a closing (agreement to
 # 1e-7, i.e. exact). This settles transcription slips such as the 1724 opening
 # (transcribed 11,618 for 116,618) and the 1824 opening (3,000 short); every case is
 # listed in fund_capital_controls_v3.csv with its source row.
 for(i in which(f$standard_account_name=='capital')) {
  e<-b$entries[b$entries$account_id==f$account_id[i],]
  for(side in c('credit','debit')) {
   ids<-which(e$side==side & !e$category %in% c('stated_total','amount_only','zero_placeholder') & nzchar(e$amount_raw))
   target<-if(side=='credit') ids[e$category[ids]=='opening'] else ids[e$category[ids] %in% c('closing','closing_inferred')]
   if(side=='debit' && !length(target)) target<-tail(ids[grepl('divers|dievers',key_v3(e$description_raw[ids]))],1)
   totals<-e$amount[e$side==side & e$category=='stated_total']
   total<-if(length(totals)==1) totals else NA_real_
   implied<-if(length(target)==1 && !is.na(total)) total-complete_sum_v3(e$amount[setdiff(ids,target)]) else NA_real_
   col<-if(side=='credit') 'opening_balance_checked' else 'closing_balance_checked'
   raw<-if(length(target)==1) e$amount[target] else NA_real_
   y<-f$year[i]; neighbor<-if(side=='credit') a$capital_control[match(y-1,a$year)] else a$capital_opening[match(y+1,a$year)]
   # Correction requires both own total and independently carried neighboring stock.
   settled<-length(target)==1 && !is.na(implied) && !is.na(neighbor) && abs(implied-neighbor)<1e-7
   if(settled && (is.na(raw)||abs(implied-raw)>.001)) {
    f[[col]][i]<-implied
    f$control_note[i]<-paste(f$control_note[i],side,'stock corrected: own stated total less other postings agrees with neighboring capital; source',e$source_row_id[target])
   }
   audit[[length(audit)+1]]<-tibble(year=y,account_id=f$account_id[i],side,source_row_id=if(length(target)==1)e$source_row_id[target] else NA_character_,amount_raw=if(length(target)==1)e$amount_raw[target] else NA_character_,transcribed_parsed=raw,stated_total=total,implied_by_total=implied,neighbor_stock=neighbor,checked=f[[col]][i],settled_by_total=settled,note=f$control_note[i])
  }
 }
 # (This first assignment of ca is unused: it is recomputed below after the closings.)
 ca<-f |> filter(standard_account_name=='capital')
 # An explicit sole capital closing remains a closing even if its date is absent.
 # Wording: "aan diverse/dievershe parthijen" (to sundry parties), "verscheijde
 # parthijen" (several parties) or "om te sluijten" (to close).
 for(i in which(f$standard_account_name=='capital' & is.na(f$closing_balance_checked))) {
  ee<-b$entries[b$entries$account_id==f$account_id[i],]
  hit<-which(ee$side=='debit' & grepl('divers|dievers|verscheij|sluij|sluijt',key_v3(ee$description_raw)) & !is.na(ee$amount))
  if(length(hit)==1) {f$closing_balance_checked[i]<-ee$amount[hit];f$control_note[i]<-paste('Sole explicit closing debit',ee$source_row_id[hit])}
 }
 ca<-f |> filter(standard_account_name=='capital')
 # Annual checked capital stock = checked opening/closing of the capital account.
 a$capital_opening_checked<-ca$opening_balance_checked[match(a$year,ca$year)]
 a$capital_closing_checked<-ca$closing_balance_checked[match(a$year,ca$year)]
 a$capital_check_note<-ca$control_note[match(a$year,ca$year)]
 # Authors' reading of two source problems:
 #  - The legacy income_other account is the church ornaments stock ("Kerkelijke
 #    ornamenten"), not income; the transcribed value is kept as income_other_transcribed.
 #  - 1766 profit and loss: the transcription gives 51329:19 (debit) and 51329 (closing),
 #    contradicting the house account (5132:19), i.e. a probable extra digit. The checked
 #    value is set to NA (excluded from sums); the non-loan loss is 5132.95 guilders.
 a$income_profit_loss_checked<-a$income_profit_loss
 a$income_other_transcribed<-a$income_other
 a$income_other<-NA_real_
 a$income_other_note<-'Legacy other account is church ornaments stock, not income; see ornaments'
 a$income_profit_loss_checked[a$year==1766]<-NA_real_
 a$profit_loss_note<-ifelse(a$year==1766,'Transcribed 51329:19 (debit) / 51329 (closing) contradict house account 5132:19; exclude from sums; non-loan loss is 5132.95','')
 # Remove non-loan headings from the debtor panel. Regex on the normalised heading:
 #  "Balance"/"Ballans", "Kapitaal", "Onkosten"/"Oncosten" (expense accounts),
 #  "Aalmoesen"/"Almoes penningen" (alms money), "Pupillen" (wards' deposits),
 #  "Bibliotheecq" (library), "Kussens" (cushions), "Silverwerk" (silver),
 #  "Gereetschap" (implements), "Vendutie" (auction), "Condemnatien" (fines),
 #  "Trouw-gelden" (marriage fees), "Reekening der armen".
 # FIX 1: only anchored marriage-fee headings are excluded; married debtor names remain loans.
 d<-b$debtors
 k<-key_v3(d$raw_debtor_name)
 excluded<-grepl('balan|ballan|^kapitaal|^capit|onkost|on kost|oncost|a[ae]lmoes|a[ae]lmis|pupill|biblioth|kussen|silver|silwer|gereetschap|vendutie|condemnat|^trouw ?(geld|penning)|^ree.*armen',k)
 # FIX 2: capital credit/closing wording is a liability signal, not sufficient exclusion.
 # Debit-side charged interest or an explicit obligation retains the account as a loan.
 creditor<-vapply(d$parsed_lines_json,function(s) {e<-jsonlite::fromJSON(s);any(e$side=='credit' & e$folio_raw=='1' & grepl('jan',key_v3(e$date_raw)) & grepl('^(per|p r|pr) (t )?cap',key_v3(e$description_raw))) || any(e$side=='debit' & grepl('cap.*slu',key_v3(e$description_raw)))},logical(1))
 # FIX 1-2: fee headings are anchored; debtor-side interest or an obligation establishes a loan.
 creditor_signal<-creditor
 loan_evidence<-vapply(d$parsed_lines_json,function(s){e<-jsonlite::fromJSON(s);k<-key_v3(e$description_raw);any(e$side=='debit' & !is.na(e$amount) & e$amount>0 & (e$category=='interest_charged' | grepl('obligatie',k)))},logical(1))
 creditor<-creditor_signal & !loan_evidence
 write_new_v3(d |> mutate(creditor_signal=creditor_signal,loan_evidence=loan_evidence,excluded=excluded|creditor,reason=ifelse(excluded,'Anchored non-loan heading',ifelse(creditor,'Capital liability signal without debit-side loan evidence','Retained: debtor-side loan evidence or no liability signal'))) |> filter(creditor_signal|excluded|grepl('trouw',k)), 'ledger_exclusion_rule_audit_v3.csv')
 b$nonloan_accounts<-d[excluded|creditor,] |> mutate(exclusion_reason=ifelse(creditor[excluded|creditor],'January capital credit: creditor/liability account','non-loan heading'))
 b$debtors<-d[!excluded & !creditor,]
 # Institutional debtors: country deaconries ("Diaconie van Stellenbosch"), the VOC
 # ("d' E: Compagnie"), the burgher councillors ("Burgerraden") and churches ("Kerk aen
 # Stellenbosch"). They stay in the panel but are flagged, so that private-lending
 # measures can exclude them.
 b$debtors$institutional_debtor<-b$debtors$institutional_debtor | grepl('diacon|compagnie|burger.*raad|(^| )kerk( |$)',key_v3(b$debtors$raw_debtor_name))
 # Presentation units for every monetary fund and annual column (counts excluded).
 b$fund<-unit_columns_v3(f,c('opening_balance','closing_balance','opening_balance_checked','closing_balance_checked','operating_debits','operating_credits'))
 b$annual<-unit_columns_v3(a,names(a)[vapply(a,is.numeric,logical(1)) & !names(a) %in% c('year','debtor_accounts','institutional_debtor_accounts','missing_debtor_closings')])
 write_new_v3(bind_rows(audit),'fund_capital_controls_v3.csv')
 write_new_v3(b$nonloan_accounts,'debtor_excluded_nonloan_accounts_v3.csv')
 b
}
