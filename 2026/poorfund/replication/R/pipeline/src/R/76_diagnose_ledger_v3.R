local({
 a<-grep('^--file=',commandArgs(FALSE),value=TRUE)
 p<-if(length(a))dirname(normalizePath(sub('^--file=','',a[1]),winslash='/',mustWork=FALSE)) else getwd()
 candidates<-c(file.path(Sys.getenv('CHURCH_CREDIT_ROOT'),'src/R/config_v3.R'),file.path(p,'config_v3.R'),file.path(p,'src/R/config_v3.R'),file.path(getwd(),'src/R/config_v3.R'))
 hit<-candidates[file.exists(candidates)];if(!length(hit))stop('Cannot find config_v3.R; set CHURCH_CREDIT_ROOT.')
 source(hit[1],local=.GlobalEnv)
})
# =======================================================================================
# 76_diagnose_ledger_v3.R
# Church Credit (Fourie and Theron), deaconry ledger build v3: annual gap audit.
#
# PURPOSE
#   Helper file. gap_diagnosis_v3() explains, for every year 1685-1829 of the Cape Town
#   deaconry account books (GEM-K 1341-1365, DRC Archive, Stellenbosch), why each
#   expected fund account was or was not recovered: volume not transcribed, journal
#   only, heading variant, parse failure, or genuinely no separate heading. It is an
#   audit file; no analytical series is computed from it.
#
# POSITION IN THE PIPELINE
#   Sourced and called by 72_build_fund_series_v3.R (script mode) and sourced by
#   73_build_debtor_panel_v3.R. Not a manifest entrypoint.
#
# OUTPUT
#   output/data/v3/fund_series_gap_diagnosis_v3.csv   one row per year (write_new_v3,
#   so --check and --overwrite apply)
#
# DEAD CODE
#   final_report_v3() below is defined but called by no script in the v3 pipeline. Its
#   LEDGER_BUILD_REPORT.md text (including the hard-coded runtimes 604.30 s and
#   178.24 s) is not the published report, which is written by
#   76_round2_validation_v3.R and 76_round3_validation_v3.R.
#
# CONVENTIONS
#   Amounts are ledger guilders (g + s/20 + p/320); NA means not observed, never zero;
#   missing years are reported as missing, never interpolated.
# =======================================================================================
# Original header line:
# Annual gap audit and concise final report; called by 72 and 73.
#' Diagnose fund-account coverage year by year.
#' @param b build list from build_funds_v3() (needs fund, annual, all_rows, geometry,
#'   accounts, parse_log). @return the diagnosis table, also written to CSV.
#' "Not found" means absent from this transcription as a separate heading, not proof
#' that the activity did not take place.
gap_diagnosis_v3 <- function(b) {
 expected<-c('capital','cash','interest','alms','graves','poor_boxes','legacies','seat_rent','fines','house_rent','manumission_fees','profit_loss','relief_spending','church_spending')
 out<-lapply(b$annual$year,function(y){
  f<-filter(b$fund,year==y);a<-filter(b$annual,year==y)
  r<-filter(b$all_rows,document_year==y,substantive_word_document,canonical_status!='superseded_not_used_for_matching')
  g<-filter(b$geometry,year==y,canonical_status!='superseded_not_used_for_matching')
  allh<-filter(b$accounts,year==y)
  details<-lapply(expected,function(n){
   z<-filter(f,standard_account_name==n)
   # Unmatched headings that look like a variant of the expected account:
   #   relief "Reekening der armen", "Onkosten"/"Oncosten"; poor boxes "Arm-bossen";
   #   manumission fees "Lijf-eigenen"/"Leijf Eijgenen" (the reversed 1811 heading).
   # '^$' (default) matches no non-empty heading.
   candidate_pattern<-switch(n,relief_spending='^(ree.*armen|onkost|oncost)',poor_boxes='^arm.?hoss',manumission_fees='lij[fv]|leij[fv]', '^$')
   candidates<-allh$raw_name[is.na(allh$standard_account_name) & grepl(candidate_pattern,key_v3(allh$raw_name))]
   status<-if(!nrow(r)) 'volume not transcribed' else if(!nrow(z)) {
    if(length(candidates)) 'heading variant: candidate heading requires interpretation' else
    if(any(g$document_type=='journal')&&!any(g$document_type=='ledger')) 'layout variant: journal only; no ledger adapter' else 'account genuinely absent from the transcription as a separate heading (not proof of absent activity)'
   } else if(all(is.na(z$closing_balance))) 'parse failure: heading found; no identifiable numeric closing transfer' else 'recovered'
   tibble(account=n,headings=paste(unique(z$raw_name),collapse=';'),candidate_headings=paste(candidates,collapse=';'),status=status,
    closing=complete_sum_v3(z$closing_balance),opening=complete_sum_v3(z$opening_balance))
  }) |> bind_rows()
  tibble(year=y,documents=paste(unique(r$document_id),collapse=';'),
   accounts_found=paste(details$account[nzchar(details$headings)],collapse=';'),
   heading_spellings=paste(paste0(details$account[nzchar(details$headings)],'=',details$headings[nzchar(details$headings)]),collapse=' | '),
   all_account_headings=paste(unique(allh$raw_name),collapse=' | '),
   accounts_not_found=paste(details$account[!nzchar(details$headings)],collapse=';'),
   reason=paste(unique(details$status[details$status!='recovered']),collapse=' | '),
   account_diagnosis_json=as.character(jsonlite::toJSON(details,na='null',auto_unbox=TRUE)),
   recovered_variants=if(y>1750 && nrow(f)) paste('Later-book transfer rules applied; actual headings:',paste(unique(f$raw_name),collapse=';')) else '',
   layout=paste(unique(na.omit(g$table_layout)),collapse=';'),
   capital_closing_reason=if(!is.na(a$capital_closing)) 'explicit/independently checked closing' else if(!is.na(a$capital_closing_candidate)) 'unnamed December diverse-parties transfer retained as candidate, not explicit closing' else 'no uniquely identifiable numeric closing',
   unresolved_source_rows=sum(b$parse_log$year==y),
   doubtful_heading=paste(f$raw_name[grepl('dubieu',key_v3(f$raw_name))],collapse=';'))
 }) |> bind_rows()
 write_new_v3(out,'fund_series_gap_diagnosis_v3.csv');out
}
#' DEAD CODE: never called (see header). Kept unchanged for the record.
#' Would write LEDGER_BUILD_REPORT.md with coverage by decade and benchmark checks.
#' Benchmarks: 1722 values from the Council of Policy resolution of 9 February 1723
#' (C 57; sources/Transcriptions. Council of Policy.docx); 1750 targets as supplied to
#' the pilot (provenance not stated in the code); 1795 and 1804 stated capital debit
#' totals; presence of the 1812 "Dubieuse Schulden" heading.
final_report_v3 <- function(b,p,q,logs,pilot) {
 a<-b$annual
 other<-grep('^income_',names(a),value=TRUE);other<-setdiff(other,c('income_interest','income_profit_loss','income_other'))
 cov<-a |> mutate(decade=10*floor(year/10), capital=!is.na(capital_opening)|!is.na(capital_closing),
  loan_book=!is.na(loan_book_debtor_sum),cash_ok=!is.na(cash),interest=!is.na(income_interest),
  other_income=rowSums(!is.na(as.data.frame(a[,other])))>0,relief=!is.na(relief_spending)) |>
  group_by(decade) |> summarise(years=n(),across(c(capital,loan_book,cash_ok,interest,other_income,relief),sum),.groups='drop')
 vals<-tibble(year=c(1722,1722,1722,1722,1750,1750,1795,1804,1812),
  measure=c('Opening capital','Interest transfer','Net relief','Noninstitutional debtor closings','Opening capital','Interest transfer','Stated debit total','Stated debit total','Dubieuse Schulden heading'),
  target=c(151637,4411.50,4933.44,80750.75,221283.60,9726.20,357660,386008,1),
  parsed=c(a$capital_opening[a$year==1722],a$income_interest[a$year==1722],a$relief_spending[a$year==1722],
   complete_sum_v3(p$debtors$closing_balance[p$debtors$year==1722 & !p$debtors$institutional_debtor]),
   a$capital_opening[a$year==1750],a$income_interest[a$year==1750],a$capital_stated_debit_total[a$year==1795],a$capital_stated_debit_total[a$year==1804],
   as.numeric(any(b$fund$year==1812 & grepl('dubieu',key_v3(b$fund$raw_name)))))) |> mutate(difference=parsed-target)
 panel<-p$debtors |> group_by(year) |> summarise(debtor_accounts=n(),known_openings=sum(!is.na(opening_balance)),known_closings=sum(!is.na(closing_balance)),flagged_accounts=sum(has_parse_or_check_issue),.groups='drop')
 later<-a |> filter(year>=1795) |> select(year,capital_opening,capital_closing,capital_closing_candidate,income_interest) |> left_join(panel,by='year')
 reasons<-gap_diagnosis_v3(b)
 report<-c('# Ledger build v3','',
  'Run from the project root: Rscript src/R/71_inventory_ledger_geometry_v3.R --overwrite; Rscript src/R/72_build_fund_series_v3.R --overwrite; Rscript src/R/73_build_debtor_panel_v3.R --overwrite. No packages installed. Pilot files are unchanged. The build covers 1685-1829, including explicit missing-year rows. All amounts are transcribed guilders + stuivers/20 + penningen/320; explicit fractional stuivers are read literally. No interpolation or amount balancing repairs.',
  '', '## Coverage by decade','',md_v3(cov),'',
  'Counts are years with a numeric observation, not years certified reliable. Capital means opening or explicit closing; unnamed closing candidates are excluded. Loan book requires every named debtor closing. Other income means at least one separately named non-interest revenue account, excluding profit/loss and generic other; absent components are not zero. Cash is closing cash. Interest and relief are net transfers to capital or profit/loss, not necessarily cash receipts or gross spending. Manumission fee transfers to relief are separately reported: relief is already net of that offset, so do not add these columns into a gross budget without accounting for the offset.',
  '', '## Validation','',md_v3(vals),'',
  'The 1722 opening is transcribed as 151637:13:8: the supplied whole-guilder target omits 0.675. Relief 4933:8:12 is 4933.4375, rounding to 4933.44. The 1795 total is 357660:9 (357660.45); 1804 is 386007:11 (386007.55), rounding to 386008. These are account totals, not closing capital.',
  '', 'All numeric pilot fields are compared including NA positions. Matching fields:',paste(sum(pilot$exact_matches),'of',sum(pilot$values_compared)),
  '', 'The 1722 full build does not disagree with the pilot. The pilot internal-check table itself has the -14797 capital-residual gap. Its debtor subtotal includes institutional loans: 92750.75; excluding those loans gives 80750.75, exactly Council bonds 76300 plus overdue interest 4450.75. Capital/cash discrepancies remain: ledger closing capital 110566.0625 versus Council 110556.0625, ledger cash 1643.9375 versus Council 16430.9375. No digit has been changed. Principal and accrued interest cannot be split from the combined debtor balances.',
  '', '## Later volumes: usable observations by year','',md_v3(later),'',
  'Numeric opening capital is usable as a transcribed opening observation; a closing candidate is a separate, conditional interpretation of an unnamed December diverse-parties transfer. Interest is the stated net year-end transfer, even when independent postings fail arithmetic checks. A debtor panel exists when debtor_accounts is numeric; known_openings and known_closings show its usable balance observations. Flagged accounts need review, so panel presence does not certify a complete or error-free panel. NA means unavailable, never zero.',
  '', '## Diagnosis and remaining gaps','',
  'fund_series_gap_diagnosis_v3.csv has one row per year, raw heading spellings, absent separate headings, layout evidence, account-level diagnoses in JSON, and closing-capital interpretation. Later books retain ten-column geometry but change posting semantics: December transfers to capital often omit sluit/balans; nominal accounts close to Winst en Verlies. Opening capital references add journal citations. The old parser missed these transfers. Armbussen, Vonissen, Vreijtegevene, the reversed 1811 Leijf Eijgenen heading and Reekening van Interest are recognized. Named fund headings without reference numbers (including 1791 Aalmoesen) and bracketed references (two 1820 debtors) are retained and logged. Kleedingstukken is treated as a non-loan asset account, not a person. Dubieuse Schulden is a pooled account, excluded from named debtor totals; its heading is present in 1812, but is not a recurring separate heading in subsequent supplied ledgers. Its appearance does not imply an annual surviving balance. Closing-capital candidate extraction also fixes an index-shadowing bug: the entries table column i previously replaced the intended account loop index inside a filter.',
  '',paste('Years without a parsed ledger:',paste(a$year[a$quality=='missing'],collapse=', ')),
  '', 'The supplied transcription has no standard ledger beyond 1825. Missing source years remain missing. Journal-only years require a journal-specific semantic parser; their rows remain logged. Nonempty extra-cell tails remain unresolved rather than assigned to an invented account. Malformed amounts and out-of-range subunits remain NA, with source evidence in the parse log. A missing separate heading means absent from this transcription as a separate account, not proof that the activity did not occur. Unnamed capital closings are not promoted to explicit capital balances. Some institutional/pupil accounts and offsets require further historical interpretation.',
  '', 'The 1808 and 1809 capital accounts use om te sluiten on credit-side transfers as well as on a closing stock. Capital credit transfers are now treated as inflows, not added to closing capital. The 1808 unnamed debit is a closing candidate; the 1809 explicit debit closing is 388879:8 (388879.40). These classifications preserve every amount and are logged for review.',
  '', '## Review queue and checks','',paste('Review items:',nrow(q),'; parse-log records:',nrow(logs),'; debtor account-years:',nrow(p$debtors),'; spells:',nrow(p$spells),'.'),'',md_v3(count(q,priority_class)),
  '', 'The empty-posting JSON crash was fixed by handling empty arrays explicitly. Exact-name consecutive-year links are retained; approximate name links are review candidates only. An all-missing debtor closing set now yields NA rather than a misleading zero known subtotal. Discrepancies are logged, not repaired. The cache used by 73 is accepted only if the parser scripts and source archive MD5 hashes match; 72 writes it after a successful parse.',
  '', 'The first instrumented full fund parse took 604.30 seconds. Profiling identified repeated single-row tibble construction, table mutation and repeated issue-row scans. Records are now accumulated as lists and bound in batches; category vectors and issue membership are computed without repeatedly copying tables. The final full fund build took 178.24 seconds on this machine. Profiling output is retained in ledger_build_profile_v3.out and ledger_build_profile_summary_v3.txt. Script 73 reuses the completed, hash-verified parse rather than repeating it.',
  '',paste('R:',R.version.string),'',paste('Built:','reproducible build; see PIPELINE_MANIFEST_v3.csv'))
 path<-file.path(ledger_out,'LEDGER_BUILD_REPORT.md')
 if(!'--check' %in% commandArgs(TRUE)) writeLines(enc2utf8(report),path,useBytes=TRUE)
 print(vals,width=Inf);print(later,width=Inf)
}


