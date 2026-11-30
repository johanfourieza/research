local({
 a<-grep('^--file=',commandArgs(FALSE),value=TRUE)
 p<-if(length(a))dirname(normalizePath(sub('^--file=','',a[1]),winslash='/',mustWork=FALSE)) else getwd()
 candidates<-c(file.path(Sys.getenv('CHURCH_CREDIT_ROOT'),'src/R/config_v3.R'),file.path(p,'config_v3.R'),file.path(p,'src/R/config_v3.R'),file.path(getwd(),'src/R/config_v3.R'))
 hit<-candidates[file.exists(candidates)];if(!length(hit))stop('Cannot find config_v3.R; set CHURCH_CREDIT_ROOT.')
 source(hit[1],local=.GlobalEnv)
})
source('src/R/text_keys_v3.R')
# 74_build_probate_credit_v3.R -- no package installation, read-only source.
#
# PURPOSE
# Builds every probate-side result of the paper: which deceased estates at the Cape
# owed money to a church deaconry (diaconie), what share of recorded estate debt each
# class of creditor held, how often estates owed each class, which credit instruments
# and interest arrears the inventories record, and how the church loan register
# (Loans.xlsx) compares with the debts found at death. It also re-runs itself with the
# hand-adjudication table emptied, to show how far results depend on that table.
#
# POSITION IN THE PIPELINE
# Stand-alone. Not called by 76_run_ledger_pipeline_v3.R and not listed in
# PIPELINE_MANIFEST_v3.csv (the ledger driver protects probate_* outputs and this
# script as read-only). It does not read any output of scripts 71-73/76/77; it parses
# the raw ledger rows itself (section "Extracting ledger accounts" below).
#
# HISTORICAL SOURCES
# - MOOC8: estate inventories of the Orphan Chamber (Master of the Orphan Chamber,
#   series MOOC 8, Western Cape Archives), as transcribed and structured by the
#   separate probate project (FourieMcCantsWalters_Probates, build v3_r07).
# - Stellenbosch compilation volumes (validated record register of 2026-09-26): typeset
#   copies of inventories; only copies not matched to a MOOC8 original are added.
# - Cape Town Dutch Reformed Church deaconry account books (GEM-K 1341-1365, DRC
#   Archive, Stellenbosch), read from output/data/archive_v2 rows, used only to
#   confirm church-named debts and to measure ledger-debtor coverage.
# - Loans.xlsx: the deaconry loan register, sheet 'Loans to Individuals (Alph.)',
#   including the authors' hand references from register rows to MOOC8 inventories.
#
# INPUTS (all read-only)
#   <probate project>/data/processed/v3_r07/rds/{source_documents, event_membership,
#     canonical_document_facts, estate_subjects, estate_parties, document_places,
#     source_lines, native_amounts, source_cells}.rds
#   <probate project>/data/processed/stellenbosch_volumes_20260926/
#     validated_record_register.csv, line_record_membership.csv
#   <probate project>/data/interim/stellenbosch_volumes_20260926/logical_lines.json
#   Loans.xlsx (project root)
#   output/data/archive_v2/church_archive_docx_rows_v2.csv.gz
#   output/data/v3/probate_hand_adjudication_v3.csv  (hand adjudications; an INPUT
#     that lives in the output folder)
#   output/data/v3/verification/... (independent verifier files; used only for
#     comparison tables and to keep previously assessed lines out of the new
#     validation sample, never to set a classification)
# OUTPUTS
#   output/data/v3/probate_*_v3.csv and output/data/v3/PROBATE_CREDIT_REPORT.md.
#   The overridden write_csv()/writeLines() below refuse any other path.
#
# HOW TO RUN (from the project root)
#   Rscript src/R/74_build_probate_credit_v3.R                 full build + counterfactual
#   Rscript src/R/74_build_probate_credit_v3.R --resume-report  rebuild only the
#     reconciliation files and the report from existing probate_* outputs
#   There is no --overwrite guard: a full run overwrites all probate_* outputs.
#   Runtime is not recorded in the reports; the second rule pass reuses parsed inputs.
#
# CONVENTIONS
# - Amounts are reported in rixdollars (rd). Probate guilders are always divided by 3.
#   Ledger and register guilders are divided by 3 before 1 January 1744 and by 2.4 from
#   then (the ledger unit changed; probate inventories did not). Both conventions were
#   established from matched ledger/probate pairs (round-two ledger verification, s.6).
# - rd:schellingen:stuivers = rd + s/8 + st/48; guilders:stuivers:penningen =
#   g + s/20 + p/320; pounds:shillings:pence = L + s/20 + d/240.
# - Transcribed text (text, cells_text, raw_amounts) is never altered. Parsed and
#   corrected values sit in separate columns (amount_rd_rule, amount_rd_checked,
#   original_* and *_before_* columns) with the rule or adjudication recorded.
# - Unresolved amounts stay missing; explicit amount recovery, year adjudication and duration inference are labelled.
# - Regimes: to_1794 (VOC), 1795_1805 (first British occupation and Batavian rule),
#   1806_1834 (second British period).
#
options(stringsAsFactors = FALSE)
# Locale-independent keys use the shared ICU transliteration.
# RELEASE: config_v3 resolves this project and the separate
# probate project, which a public release must bundle or document.
root <- v3_root
src <- v3_external('probate')
out <- file.path(root, 'output/data/v3')
suppressPackageStartupMessages(library(tidyverse))
# Counterfactual switch. At the end of a full run the script sys.source()s itself
# into an environment holding no_adj = TRUE; that copy empties the adjudication table,
# reuses the already-parsed source objects, and writes nothing.
without_adjudication <- exists('no_adj', inherits=FALSE) && isTRUE(no_adj)
# Counterfactual runs use the same complete pipeline, but never write files.
# write_csv() and writeLines() are masked so that this script can only write
# output/data/v3/probate_* files and the report, and writes nothing in the
# counterfactual copy.
write_csv <- function(x,file,...) {
  stopifnot(dirname(file)==out,startsWith(basename(file),'probate_'))
  if(!without_adjudication) readr::write_csv(x,file,...)
  invisible(x)
}
writeLines <- function(text,con,...) {
  stopifnot(identical(con,report_path))
  if(!without_adjudication) base::writeLines(text,con,...)
}
# duckdb, DBI and arrow are probed but never used; only readxl is required.
# jsonlite is also used (via ::) but not checked here.
packages <- sapply(c('duckdb','DBI','arrow','readxl'), requireNamespace, quietly=TRUE)
stopifnot(packages[['readxl']])
# rd(): read one table of the probate project's v3_r07 build; the string
# '__PROBATE_NULL_V3__' is that build's missing-value marker.
# rc(): read a CSV from the probate project with the same marker.
report_path <- file.path(out,'PROBATE_CREDIT_REPORT.md')
rd <- function(n) as_tibble(readRDS(file.path(src,'data/processed/v3_r07/rds',paste0(n,'.rds')))) |>
  mutate(across(where(is.character), ~na_if(.x,'__PROBATE_NULL_V3__')))
rc <- function(p) read_csv(file.path(src,p),na=c('__PROBATE_NULL_V3__',''),show_col_types=FALSE)
# norm()/has(): case-insensitive, whitespace-squished regex test used throughout.
norm <- function(x) str_squish(str_to_lower(coalesce(x,'')))
has <- function(x,p) str_detect(norm(x),p)
# Registered bond acknowledged before the schepenen (Council of Justice), the
# 'schepenkennis'. Matches spelling variants such as 'schepenkennis',
# 'scheepenkennisse', 'schepen kennis', 'schep: kenn'. The first alternative is the
# widened pattern recommended by the round-three probate verifier.
schepen_pattern <- 'sch[ea]+p[ea]*n?[en]*\\s*-?\\s*k[ea]nn?|schep:?\\s?kenn|schepenk|scheepenk'
# Church creditors named without the word diaconie, e.g. 'Gereformeerde Kerk'
# (Reformed Church), 'kerkenraad'/'Collegie van Kerkenraden' (church council; the
# Wium 1780 kustingbrief), 'kerk van Drakenstein', 'Paerel kerk' (Paarl), 'kerk
# alhier' (the church here), 'Kaapsche/Caabse kerk' (Cape church).
church_pattern <- 'gereformeer[dt]e? (kerk|gemeente)|her[vf]ormde (kerk|gemeente)|kerke?n?raad|kerkenraden|kerk van drakenst|paerel.*kerk|kerk.*paarl|reformed church|dutch church|kerk alhier|kaapsche kerk|caabse kerk'
collapse <- function(x) paste(sort(unique(x[!is.na(x)&nzchar(x)])),collapse=' | ')
sum_known <- function(x) if(all(is.na(x))) NA_real_ else sum(x,na.rm=TRUE)
ratio <- function(a,b) ifelse(!is.na(b)&b>0,a/b,NA_real_)
# Hand adjudications: one row per (line_id, decision), each with source evidence and
# source == "authors' reading of the source, 2026-11". Emptied in the counterfactual.
adjudication_path<-file.path(out,'probate_hand_adjudication_v3.csv')
adj<-read_csv(adjudication_path,show_col_types=FALSE)
if(without_adjudication) adj<-adj[0,]
# refkey(): normalise an archive reference to 'MOOC8/<volume>.<item>' so that MOOC8,
# Stellenbosch and register references can be joined.
refkey <- function(x) {
  x<-str_replace_all(str_to_upper(str_squish(coalesce(x,''))),'\\s*\\.\\s*','.')
  # Fractions and unnumbered references are meaningful archive identifiers.
  m<-str_extract(x,'MOOC\\s*8\\s*[/ ]\\s*[0-9]+(?:_NO NUMBER [0-9]+|[. /][0-9]+[A-Z]?(?: [0-9]+/[0-9]+)?)')
  str_replace(m,'^MOOC\\s*8\\s*[/ ]\\s*','MOOC8/')
}
# liab_head(): a heading that opens the estate's liabilities. Matches 'lasten'
# (charges), 'uitschulden' (debts owed by the estate), 'schulden', 'schuldig', 'debet',
# English 'debts'/'liabilities'. Excludes receivable or asset headings: 'inschulden'/
# 'inkomende schulden' (debts owed to the estate), 'baten' (assets), 'boekschulden'/
# 'kladschulden' (book debts), 'dubieuse/desperate' (doubtful debts), 'uitstaande'
# (outstanding, i.e. owed to the estate).
liab_head <- function(x) has(x,'\\b(laa?sten?|laste|laeste|u[ijy]*tschulden|schulden?|schult|schuldig|debet|debit|debts|liabilities)\\b|claims (against|on)') &
  !has(x,'inne|in\\s+schuld|inkom|inkoom|inschuld|credit|baten|boek|klad|dubieu|desper|u[ijy]*tstaande|outstanding|due to|debts to|debtors|in favou?r')
# credit_head(): receivable headings ('inkomende schulden', 'baten', 'credieten').
credit_head <- function(x) has(x,'inne|inkom|inkoom|credieten|crediten|baten|claims in fav|due to the estate|debtors to')
# Resume only reporting from the completed owned outputs; normal runs rebuild all inputs.
#' Final reconciliation and report stage
#'
#' Runs last in a full build, or alone with --resume-report. Reads the probate_*
#' outputs back from disk, recomputes the claim-level instrument and interest
#' classification, writes the reconciliation files against the round-two and
#' round-three verifiers, and writes PROBATE_CREDIT_REPORT.md.
#' The probate_claims, probate_security_comparison, probate_interest_owing,
#' probate_liability_lines and probate_amount_correction_audit files written here
#' REPLACE the versions written by the main body: the published versions are these.
#' Inputs: probate_* CSVs in output/data/v3 and verifier files (comparison only).
#' Failure cases: stops if the round-three report's section-9 table no longer has
#' 22 numbered rows, or if a required output is missing or empty.
finish_probate_reports <- function() {
  load_output <- function(stem) {
    p<-file.path(out,paste0('probate_',stem,'_v3.csv'))
    fields<-names(readr::read_csv(p,n_max=0,show_col_types=FALSE))
    cc<-intersect(fields,c('period','decade','regime','archive_ref_raw','line_id','document_id'))
    spec<-do.call(cols,c(setNames(rep(list(col_character()),length(cc)),cc),list(.default=col_guess())))
    readr::read_csv(p,col_types=spec,guess_max=100000,show_col_types=FALSE)
  }
  md<-function(x) {
    x<-as.data.frame(x);if(!nrow(x))return('(No observations.)')
    x[]<-lapply(x,function(v)if(is.numeric(v))ifelse(is.na(v),'NA',format(round(v,4),trim=TRUE,scientific=FALSE))else ifelse(is.na(v),'NA',as.character(v)))
    x[]<-lapply(x,function(v)str_squish(gsub('|',' / ',v,fixed=TRUE)))
    c(paste0('| ',paste(names(x),collapse=' | '),' |'),paste0('| ',paste(rep('---',ncol(x)),collapse=' | '),' |'),apply(x,1,function(v)paste0('| ',paste(v,collapse=' | '),' |')))
  }
  lines<-load_output('liability_lines')
  deacons<-load_output('deaconry_debts')
  deacon_counts<-load_output('deaconry_counts')
  confirmation_summary<-load_output('deaconry_confirmation')
  church_search<-load_output('church_name_search')
  ranges<-load_output('share_ranges')
  scenarios<-load_output('share_scenarios')
  incidence<-load_output('creditor_incidence')
  ledger_coverage<-load_output('ledger_coverage')
  reliance<-load_output('adjudication_reliance')
  cf_all<-load_output('adjudication_counterfactual')
  cf_summary<-cf_all |> filter(row_type=='overall') |> select(run,estates,arrears_estates,usable_links)
  cf_counts<-cf_all |> filter(row_type=='congregation') |> select(run,creditor_class,estates,amount_rd,last_year)
  cf_links<-cf_all |> filter(row_type=='links') |> select(run,principal_comparison,n)
  security<-load_output('security_comparison')
  interest<-load_output('interest_owing')
  all_arrears<-load_output('arrears_estates')
  arrears_estates<-all_arrears |> filter(series=='stated_date_or_separately_priced_interest')
  implied_estates<-all_arrears |> filter(series=='implied_capital_plus_interest')
  arrears_summary<-all_arrears |> group_by(series) |> summarise(estates=n(),median_months=median(months),q25=quantile(months,.25),q75=quantile(months,.75),maximum=max(months),.groups='drop')
  link_reconciliation<-load_output('accepted_link_comparison')
  usable_links<-link_reconciliation |> filter(link_status=='accepted_hand_link',!is.na(principal_rd),years_loan_to_inventory>=0)
  link_summary<-usable_links |> count(principal_comparison)
  for(stem in c('liability_lines','audit_sample','fresh_validation_sample','deaconry_debts')) {
    z<-load_output(stem)
    if('administrative_passthrough' %in% names(z)) {
      z$administrative_passthrough<-z$creditor_class=='administrative_passthrough'
      write_csv(z,file.path(out,paste0('probate_',stem,'_v3.csv')),na='')
    }
  }
  # Flag lines whose ORIGINAL parsed amount exceeded the estate's printed debt total
  # (1/48 rd = one stuiver tolerance) and lines whose amount an adjudication withheld.
  lines<-load_output('liability_lines') |>
    mutate(original_amount_exceeds_printed_total=coalesce(original_amount_rd>printed_debt_limit_rd+1/48,FALSE),
      hand_amount_withheld=line_id %in% adj$line_id[adj$decision=='amount_rd' & (is.na(adj$value)|adj$value=='NA')])
  write_csv(lines,file.path(out,'probate_liability_lines_v3.csv'),na='')
  write_csv(lines |> filter(amount_exceeds_printed_total|original_amount_exceeds_printed_total|hand_amount_withheld|repeated_principal|date_as_amount|pound_slot_is_rd),file.path(out,'probate_amount_correction_audit_v3.csv'))
  claims<-load_output('claims')
  property_ids<-lines$line_id[coalesce(lines$security_property,FALSE)]
  claims$security_wording<-claims$security_wording | map_lgl(str_split(claims$source_line_ids,' \\| '),~any(.x %in% property_ids))
  # Verifier's interest pattern (round three), kept beside the build's plural-aware
  # pattern so the two can be reconciled; 'zonder/sonder interest' (interest-free)
  # excludes a claim from both.
  verifier_interest<-'(?<![a-z])(int[e]?r[e]?s+[te]*|intrest|intres|interessen|renten?|rente)(?![a-z])'
  claims<-claims |> mutate(interest_verifier_pattern=has(claim_text,verifier_interest) & !has(claim_text,'zonder (beding van )?(int|rent)|sonder (int|rent)|without interest'),
    interest_owing=has(claim_text,'(?<![a-z])(int[e]?r[e]?s+[te]*n?|intrest|intres|interessen|renten?)(?![a-z])') & !has(claim_text,'zonder (beding van )?(int|rent)|sonder (int|rent)|without interest'))
  # Claim instrument, mutually exclusive, first match wins:
  #   kustingbrief      bond for unpaid purchase price, registered on the land ('kusting')
  #   schepenkennis     bond acknowledged before the schepenen (see schepen_pattern)
  #   weesmeesterkennis bond acknowledged before the Orphan Masters
  #   bankkennis        Lombard Bank bond
  #   obligatie         ordinary bond: 'obligatie', 'verbandschrift', 'schuldbrief'
  #   note              'briefje', 'handschrift' (note of hand)
  # 'bondlike' = any instrument or interest wording; blocks follow the round-three
  # verifier (1730-1789, 1790-1807).
  claims<-claims |> mutate(
    instrument=case_when(has(claim_text,'kusting|custing')~'kustingbrief',has(claim_text,schepen_pattern)~'schepenkennis',
      has(claim_text,'wee?s(meester|m:?r?e?n?)[a-z:]*\\s*-?\\s*kenn|weesk:? ?kenn')~'weesmeesterkennis',
      has(claim_text,'bank\\s*-?\\s*kenn')~'bankkennis',
      has(claim_text,'oblig|\\bobl[.:]|verbandschrift|verband ?brief|schuldbrief|schuldbew|bond\\b|mortgage')~'obligatie',
      has(claim_text,'briefje|handschrift|note of hand|promissory')~'note',TRUE~'none_stated'),
    bondlike=instrument!='none_stated' | (has(claim_text,'int[e]?r[e]?s|intrest|renten?\\b|interest') & !has(claim_text,'zonder (beding van )?(int|rent)|sonder (int|rent)|without interest')),
    block=case_when(between(year,1730,1789)~'1730-1789',between(year,1790,1807)~'1790-1807'))
  instrument_blocks<-bind_rows(
    claims |> filter(!is.na(block)) |> mutate(subset='all claims'),
    claims |> filter(!is.na(block),bondlike,amount_rd>=300) |> mutate(subset='bond-like and >= 300 rd')) |>
    group_by(group,block,subset) |> summarise(claims=n(),schepenkennis=sum(instrument=='schepenkennis'),
      registered=sum(instrument %in% c('schepenkennis','weesmeesterkennis','kustingbrief')),interest=sum(interest_owing),.groups='drop') |>
    mutate(schepen_share=schepenkennis/claims,registered_share=registered/claims,interest_share=interest/claims)
  write_csv(instrument_blocks,file.path(out,'probate_instruments_comparable_v3.csv'))
  write_csv(claims,file.path(out,'probate_claims_v3.csv'))
  interest_reconciliation<-claims |> filter(group=='deaconry') |> group_by(document_id,archive_ref_raw) |>
    summarise(current=any(interest_owing),verifier_pattern=any(interest_verifier_pattern),claim_text=paste(claim_text,collapse=' || '),.groups='drop') |>
    mutate(change_reason=if_else(current & !verifier_pattern,'Plural interest wording; date-paid clauses imply accrued interest to inventory, not necessarily default','No pattern difference'))
  write_csv(interest_reconciliation,file.path(out,'probate_interest_reconciliation_v3.csv'))
  interest<-map_dfr(c('claim','inventory'),function(level) {
    z<-if(level=='claim')claims else claims |> group_by(group,regime,document_id) |> summarise(interest_owing=any(interest_owing),.groups='drop')
    bind_rows(z |> group_by(group,regime) |> summarise(denominator=n(),with_interest=sum(interest_owing),.groups='drop'),
      z |> group_by(group) |> summarise(regime='all',denominator=n(),with_interest=sum(interest_owing),.groups='drop')) |> mutate(level,share=with_interest/denominator)
  })
  write_csv(interest,file.path(out,'probate_interest_owing_v3.csv'))
  # NOTE: complete() below still lists the main body's category 'other', which this
  # rule never produces (rows are zero), and does not complete weesmeesterkennis,
  # bankkennis or note. Shares are unaffected because 'claims' sums all categories.
  security<-map_dfr(c('decade','regime'),function(p) {
    z<-claims |> mutate(period=.data[[p]])
    instruments<-z |> count(group,period,instrument,name='with_wording') |> group_by(group,period) |>
      complete(instrument=c('obligatie','schepenkennis','kustingbrief','other','none_stated'),fill=list(with_wording=0L)) |>
      mutate(claims=sum(with_wording)) |> ungroup() |> rename(term=instrument) |> mutate(measure='instrument')
    bind_rows(instruments,map_dfr(c('security_wording','surety_wording'),function(f)z |> group_by(group,period) |>
      summarise(claims=n(),with_wording=sum(.data[[f]]),.groups='drop') |> mutate(term=f,measure='wording'))) |>
      mutate(period_type=p,share=with_wording/claims)
  })
  write_csv(security,file.path(out,'probate_security_comparison_v3.csv'))
  effects<-load_output('adjudication_effects')
  extra_reliance<-tibble(measure=c('Estates with changed line amounts','Estates with changed deaconry congregation/class'),
    n=c(n_distinct(coalesce(effects$document_id_with,effects$document_id_without)[effects$amount_changed]),
      n_distinct(coalesce(effects$document_id_with,effects$document_id_without)[effects$class_changed &
        (str_starts(coalesce(effects$creditor_class_with,''),'deaconry')|str_starts(coalesce(effects$creditor_class_without,''),'deaconry'))])))
  reliance<-bind_rows(reliance |> filter(!measure %in% extra_reliance$measure),extra_reliance)
  write_csv(reliance,file.path(out,'probate_adjudication_reliance_v3.csv'))
  # Comparisons with the round-two verifier (read-only benchmark files).
  if(!v3_has_verifiers('probate')) {
   write_csv(lines |> group_by(regime,unit,sterling_converted,excluded_non_debt) |> summarise(lines=n(),parsed=sum(!is.na(amount_rd)),sum_checked_rd=sum(amount_rd,na.rm=TRUE),.groups='drop'),file.path(out,'probate_currency_coverage_v3.csv'))
   writeLines(c('# Probate credit results','','Optional verifier comparisons skipped. Independent sample agreement is not claimed.','',md(incidence),'',md(ranges),'',md(reliance)),report_path)
   return(invisible(NULL))
  }
  benchmark<-read_csv(file.path(out,'verification/round2_probate/r2p_count_incidence_by_decade_cleaned.csv'),col_types=cols(decade=col_character()),show_col_types=FALSE)
  reconcile_incidence<-incidence |> filter(period_type=='decade',denominator=='priced_named',creditor_group=='deaconry') |>
    left_join(benchmark,by=c('period'='decade'),suffix=c('_rebuilt','_round2')) |> mutate(numerator_change=owing-n_deaconry,denominator_change=indebted_inventories-n,
      explanation='Rebuilt boundaries, amount rejection and repeat detection change denominator; ledger-confirmed church aliases change numerator. Counts use unique estate/event witnesses.')
  write_csv(reconcile_incidence,file.path(out,'probate_incidence_reconciliation_v3.csv'))
  baseline_ranges<-read_csv(file.path(out,'verification/round2_probate/r2p_share_ranges_cleaned.csv'),show_col_types=FALSE) |>
    mutate(group=recode(group,poor_fund='deaconry'))
  range_reconciliation<-ranges |> left_join(baseline_ranges |> select(regime,group,min_nopass,max_nopass),by=c('regime','group')) |>
    mutate(min_change_pp=100*share_min-min_nopass,max_change_pp=100*share_max-max_nopass)
  write_csv(range_reconciliation,file.path(out,'probate_share_reconciliation_v3.csv'))
  old_components<-read_csv(file.path(out,'verification/round2_probate/r2p_share_scenarios_cleaned.csv'),show_col_types=FALSE) |>
    filter(!passthrough,!sterling,ualloc=='own_class') |> mutate(group=recode(group,poor_fund='deaconry')) |>
    select(regime,group,round2_amount_rd=rd,round2_denominator_rd=T)
  component_reconciliation<-scenarios |> filter(!include_sterling,unclear_allocation=='own_class') |>
    left_join(old_components,by=c('regime','group')) |> mutate(amount_difference_rd=amount_rd-round2_amount_rd,denominator_difference_rd=denominator_rd-round2_denominator_rd)
  write_csv(component_reconciliation,file.path(out,'probate_share_component_reconciliation_v3.csv'))
  # Development-stage regression files are overwritten with a 'superseded' marker.
  # Superseded development scores must not remain as apparently current outputs.
  for(f in c('probate_deaconry_regression_v3.csv','probate_classification_regression_v3.csv','probate_estate_regression_v3.csv','probate_sterling_attrition_v3.csv'))
    write_csv(tibble(status='superseded',replacement='Use current line/claim data, amount-correction audit, adjudication counterfactual and fresh unscored validation sample; no development-sample precision is endorsed.'),file.path(out,f))
  write_csv(link_reconciliation,file.path(out,'probate_register_regression_v3.csv'))
  write_csv(range_reconciliation,file.path(out,'probate_share_reference_comparison_v3.csv'))
  write_csv(lines |> group_by(regime,unit,sterling_converted,excluded_non_debt) |> summarise(lines=n(),parsed=sum(!is.na(amount_rd)),sum_checked_rd=sum(amount_rd,na.rm=TRUE),.groups='drop'),file.path(out,'probate_currency_coverage_v3.csv'))
  probable_deacons<-load_output('probable_deaconry_debts')
  unclear_ranges<-ranges |> filter(group=='unclear') |> transmute(regime,unclear_min_pct=100*share_min,unclear_max_pct=100*share_max)
  display_ranges<-ranges |> filter(!(regime=='1795_1805' & group %in% c('deaconry','cape_town_subset'))) |>
    mutate(across(starts_with('share'),~100*.x)) |> left_join(unclear_ranges,by='regime')
  # Report text. NOTE: several sentences carry numbers typed into the string rather
  # than computed (e.g. '1806-34 rests on three inventories', '12 of the 42 ...',
  # '17 links await ... review', the earlier '55-link' median, the frozen verifier
  # precision). They describe the November 2026 build and will not update if inputs
  # change.
  report<-c('# Probate credit: rebuilt source inputs','',
    sprintf('Results: %s estates record a deaconry debt. The latest dated record is %s. Ledger-confirmed church-name loans and probable identifications are reported separately below. This is not evidence that deaconry lending ended.',n_distinct(deacons$document_id),max(deacons$year,na.rm=TRUE)),
    sprintf('There are %s additional probable estates (Drakenstein/Paarl church loans, 1771 and 1773; no surviving ledger confirmation).',n_distinct(probable_deacons$document_id)),
    '', 'Amount ranges and unclear shares below are percentages of recorded liabilities.',md(display_ranges),
    # LIMITATION: MOOC8/46.28 (Ronnenkamp post-death administration) is excluded from all
    # share and incidence headlines; one Lombard Bank pass-through line in it doubled
    # the pre-1795 bank share. The 1795-1805 deaconry share rests on one inventory.
    'All of MOOC8/46.28 is excluded from every headline. The earlier pre-1795 bank share was roughly doubled by one Lombard line in the Ronnenkamp post-death administration. The 1795-1805 deaconry amount comes from one inventory and is not a period estimate; 1806-34 rests on three inventories. Unclear is not a creditor. Company/government amounts after 1806 remain unreliable (verifier money-weighted precision 0.70).',
    '', 'Safe: source transcriptions are unchanged; unit conversions, denominators, accepted-link exclusions and each adjudication are inspectable. The post-1807 gap concerns coverage and creditor naming, not cessation of lending.',
    'Qualified: these are nominal shares of recorded probate liabilities, not market shares or confidence intervals. Missing amounts and unclear creditors remain; the ranges retain unclear as a separate class or drop it, and vary inclusion of sterling converted at 13.6 rd/GBP. Probable church-name loans remain identified as probable. Raw-ledger name matches are screening matches, not independently established identities.',
    'Not to be used: unclear-to-private scenarios; the Ronnenkamp office pass-through in any headline; precision-after estimates from development samples; absence of security wording as proof of unsecured lending; pooled guilder medians across 1744.','',
    '## Estates, church aliases and congregation','',md(confirmation_summary),md(deacon_counts),
    'Maria Isabella Wium (1780) owes the Collegie van Kerkenraden at the Cape 2,000 rd on a kustingbrief plus 120 rd interest. Her husband Philip Wouter de Vos carries that principal at 120 rd annual interest in the church ledger, 1771-80. Magdalena Cillie (1771) and Wederholt (1773) each record a probable Drakenstein/Paarl church principal of 1,000 probate guilders (333 1/3 rd); Wederholt also records 120 guilders (40 rd) of interest. These two probable estates are separate from the confirmed count.',
    'All-period church-name search includes alternate source witnesses and non-credit mentions. Confirmed means a matched ledger principal/balance or an evidenced authors reading. The two probable Drakenstein/Paarl church loans have explicit loan wording but no surviving ledger to test. Other-kind claims include legacies, rent and burial charges. Unresolved church claims are not forced into confirmed deaconry debt.',
    md(church_search |> count(classification)),
    md(church_search |> filter(classification %in% c('confirmed_by_ledger','probable','probable_deaconry_loan')) |> select(archive_ref_raw,year,classification,probate_rd,ledger_accounts,register_rows)),
    '## Incidence and coverage','',
    'Headline incidence denominator: inventories with a priced named debt. Incidence is under 2% by the 1780s. Named (including unpriced) and any-priced (including unclear) are sensitivity definitions only. Pass-through and estate-internal items are excluded from every definition.',
    md(incidence |> filter(period_type=='regime')),
    md(incidence |> filter(period_type=='decade',denominator=='priced_named',creditor_group=='deaconry',period>='1690s',period<='1820s')),
    'All creditor classes, all denominator definitions and decade liability coverage are in probate_creditor_incidence_v3.csv.',
    'The final independent benchmark is verification/round3_probate/PROBATE_VERIFICATION_ROUND3.md. Every section-9 headline is compared row by row below; earlier round-two comparisons remain in the audit CSVs.',
    'Raw-ledger debtor coverage uses first-name and surname normalization, inventory years from account opening minus one to account end plus six, and the period of the last account appearance. Surname variants, widow transfers and asset-only inventories limit coverage. Low coverage does not imply loans stopped. This search also retains pre-1700 histories: excluding pre-1700 inventory matches reproduces the verifier\'s first two match counts (30 and 22); the three additions are Hercules du Pree, Willem van de Wereld, and Adriaan van Brakel.',md(ledger_coverage),
    '## Amount-share reconciliation','',
    'The final round-three comparison below shows every range, the unclear share beside it, and signed differences in percentage points. Both builds remove duplicate priced witnesses and summary lines. The verifier additionally applied individual sampled class/amount readings and varied inclusion of the probable church loans; the rebuilt headline ranges exclude probable loans. Source transcriptions are unchanged.',
    '## Adjudication dependence','',md(reliance),md(cf_summary),md(cf_counts),md(cf_links),
    'The counterfactual reruns the complete script with an empty adjudication file, including compilation deduplication, year assignment, principal extraction and register links. Rows are signed as authors\' reading of the source, 2026-11. Approximate volume-based years remain imputations. Detailed changed source lines are in probate_adjudication_effects_v3.csv.',
    '## Claim-level instruments, security and interest','',
    'A claim is an anchor plus its continuation lines. Denominators are claims by creditor class and decade/period. The instrument categories are mutually exclusive; security and surety wording are separate overlapping indicators. Debts incurred by acting as surety for somebody else are excluded from the surety indicator.',
    md(security |> filter(period_type=='decade',group=='deaconry',term=='schepenkennis')),
    'Like-for-like comparison: bond-like claims (instrument or interest wording) of at least 300 rd. Orphan Chamber registered bonds include weesmeesterkennis, schepenkennis and kustingbrief; their denominator is all Orphan Chamber claims.',
    md(instrument_blocks |> filter((group %in% c('private','deaconry') & subset=='bond-like and >= 300 rd') | (group=='orphan_chamber' & subset=='all claims'))),
    'The first dated deaconry schepenkennis in the reviewed source is 9 June 1732 (MOOC8/6.18a). The inventory date and instrument date are different variables. Rare security wording does not establish unsecured lending; absence of surety wording does not establish absence of sureties.',
    md(interest |> filter(regime=='all')),md(arrears_summary),
    'Interest wording is not a default rate. The section-9 reconciliation below applies the verifier paid-to-date exclusion and shows both estate-level and like-for-like claim denominators. The intervals overlap; these figures do not establish a sharp difference between lenders.',
    sprintf('The separate duration series contain %s estates in total; maximum %s months. The first series retains dates and separately priced interest as well as literal stated durations; the additional series uses assumed 6%% and capital-plus-interest decomposition. MOOC8/8.10 concerns slave-purchase debt. MOOC8/2.120 gives eight months by date but six by amount.',nrow(arrears_estates)+nrow(implied_estates),max(c(arrears_estates$months,implied_estates$months))),
    '## Register comparison in rixdollars','',md(link_summary),
    '12 of the 42 principal-unchanged links rest on hand-adjudicated interest separation; 17 links await household identity review. These are provisional links, not 53 independently verified identities.',
    sprintf('Usable links: %s; median loan-to-inventory interval %.1f years, IQR %.1f–%.1f, maximum %.1f. Register guilders divide by 3 before 1744 and 2.4 from 1744; probate guilders always divide by 3. Unchanged tolerance: 0.5 rd.',nrow(usable_links),median(usable_links$years_loan_to_inventory),quantile(usable_links$years_loan_to_inventory,.25),quantile(usable_links$years_loan_to_inventory,.75),max(usable_links$years_loan_to_inventory)),
    'The earlier 55-link interval median was 9 years. Removing the misidentified Mostert (34 years) and Plooij (12 years) links lowers the median to 8; the IQR remains 3-15 and maximum 34. The 39/10/6 round-two split used corrected units only. Engela separates 180 rd interest from 1000 rd principal; Hoeffer and Schuts separate register interest; Mostert and Plooij are rejected identities. The full case-by-case reconciliation retains rejected and ambiguous links, and any remaining differences from 42/8/3 of 53.',
    md(link_reconciliation |> filter(!is.na(round2_comparison),change_reason!='No change to round-two unit-corrected result') |> select(register_row,archive_ref_raw,link_status,round2_comparison,principal_comparison,change_reason)),
    '## Validation and reproducibility','',
    'The 200-line sample output uses set.seed(20261122), with sampling probabilities and source context; its assessment columns are blank. The independent round-three assessment remains frozen under verification and is the reference for row 22 below. It is not a new post-patch precision estimate, and the regenerated sample is not claimed to be independent of that round-three assessment.',
    sprintf('Printed-total rejections: %s lines. Repeated-list exclusions: %s lines. Raw text, source cells and original parsed amounts are preserved; checked columns contain corrections.',sum(lines$amount_exceeds_printed_total),sum(lines$repeated_list)),
    'Run Rscript src/R/74_build_probate_credit_v3.R. Only probate_* outputs and this report are written in output/data/v3. Raw probates, verification files, Loans.xlsx and archive_v2 rows are read-only. No dependency on scripts 71–73/76 or their rebuilt outputs. No packages installed.')
  # Frozen round-three reference is read only, never sourced (its scripts write
  # verification caches). Compare current calculations, not copied target values.
  # Parse the numbered rows ('| 1 |' ... '| 22 |') of section 9 of the round-three
  # probate verification report into a comparison table.
  r3<-file.path(out,'verification/round3_probate')
  ref_lines<-readLines(file.path(r3,'PROBATE_VERIFICATION_ROUND3.md'),encoding='UTF-8',warn=FALSE)
  ref_rows<-ref_lines[str_detect(ref_lines,'^\\| [0-9]+ \\|')]
  ref_cells<-str_split(ref_rows,'\\|')
  comparison<-tibble(section9=map_int(ref_cells,~as.integer(str_trim(.x[2]))),
    figure=map_chr(ref_cells,~str_trim(.x[3])),verifier=map_chr(ref_cells,~str_trim(.x[4])),
    verifier_qualification=map_chr(ref_cells,~str_trim(.x[6])))
  fmt_inc<-function(z) paste(sprintf('%s %s: %s/%s = %.1f%%',z$period,z$creditor_group,z$owing,z$indebted_inventories,100*z$incidence),collapse='; ')
  pi<-incidence |> filter(denominator=='priced_named')
  congregations<-deacons |> group_by(creditor_class) |> summarise(estates=n_distinct(document_id),.groups='drop')
  aliases_now<-deacons |> filter(deaconry_confirmation=='confirmed_by_ledger') |> distinct(document_id,year)
  fmt_block<-function(z,field='schepenkennis') paste(sprintf('%s %s %s: %s/%s = %.1f%%',z$group,z$block,z$subset,z[[field]],z$claims,100*z[[field]]/z$claims),collapse='; ')
  dur<-function(z) sprintf('n=%s; median %.1f; IQR %.1f-%.1f; max %.1f months',nrow(z),median(z$months),quantile(z$months,.25),quantile(z$months,.75),max(z$months))
  ic<-claims |> mutate(int_any=has(claim_text,'int[e]?r[e]?s|intrest|renten?\\b|interest') & !has(claim_text,'zonder (beding van )?(int|rent)|sonder (int|rent)|without interest'),
    int_paid_only=has(claim_text,'(int[e]?r[e]?s+[te]*|intrest|renten?)\\s*(is |zijn |zyn )?(voldaan|betaal|vereffent|vereffend)|interest paid|voldaan tot') &
      !has(claim_text,'verl[o]+pen|agterst|achterst|ten a[cg]hter|onbetaald|unpaid|verscheen|met \\d|met (de|den) (renten|intrest)|daarop|daar op|lopende|loopende|sedert|zedert|zeedert|since'),
    int_owing=int_any & !int_paid_only,instr=has(claim_text,'kusting|custing|kenn|oblig|\\bobl[.:]|verband|schuldbrief|bond\\b|mortgage'))
  ie<-ic |> filter(group=='deaconry') |> group_by(document_id) |> summarise(any=any(int_any),owing=any(int_owing),.groups='drop')
  ii<-bind_rows(ic |> filter(group=='deaconry') |> mutate(set='deaconry all'),
    ic |> filter(group=='deaconry',instr) |> mutate(set='deaconry instrument'),
    ic |> filter(group=='private',instr,amount_rd>=300) |> mutate(set='private bonds >=300'),
    ic |> filter(group=='orphan_chamber',instr) |> mutate(set='Orphan Chamber bonds')) |>
    group_by(set) |> summarise(n=sum(int_owing),N=n(),share=n/N,.groups='drop')
  write_csv(ii,file.path(out,'probate_interest_comparable_v3.csv'))
  cv<-load_output('liability_coverage') |> filter(decade>='1720s',decade<='1830s')
  own<-usable_links |> filter(identity=='own_inventory')
  # Rebuilt values, in the same order as the 22 section-9 rows.
  values<-c(
    sprintf('%s confirmed; %s including probable; %s-%s; %s before 1760',n_distinct(deacons$document_id),n_distinct(c(deacons$document_id,probable_deacons$document_id)),min(deacons$year),max(deacons$year),n_distinct(deacons$document_id[deacons$year<1760])),
    paste(congregations$creditor_class,congregations$estates,collapse='; '),
    as.character(max(deacons$year)),
    sprintf('%s confirmed (%s); %s probable (%s)',nrow(aliases_now),paste(sort(aliases_now$year),collapse=', '),n_distinct(probable_deacons$document_id),paste(sort(unique(probable_deacons$year)),collapse=', ')),
    fmt_inc(pi |> filter(period_type=='decade',creditor_group=='deaconry',period %in% c('1690s','1720s','1750s','1780s','1800s'))),
    fmt_inc(pi |> filter(period_type=='regime',creditor_group=='deaconry')),
    fmt_inc(pi |> filter(period_type=='regime',creditor_group=='orphan_chamber')),
    fmt_inc(pi |> filter(period_type=='decade',creditor_group=='banks',period %in% c('1790s','1820s'))),
    'Every class/period range and unclear share compared in the next table; 1795-1805 deaconry is a single-inventory diagnostic only.',
    fmt_block(instrument_blocks |> filter(group=='deaconry',subset=='all claims')),
    sprintf('9 June 1732, MOOC8/6.18a (inventory 1738); %s of %s deaconry claims in the 1720s name schepenkennis.',
      sum(claims$group=='deaconry' & claims$decade=='1720s' & claims$instrument=='schepenkennis'),
      sum(claims$group=='deaconry' & claims$decade=='1720s')),
    fmt_block(instrument_blocks |> filter(group %in% c('private','deaconry'),subset=='bond-like and >= 300 rd')),
    fmt_block(instrument_blocks |> filter(group=='orphan_chamber',subset=='all claims'),'registered'),
    dur(arrears_estates),paste(dur(implied_estates),'Combined:',dur(all_arrears)),
    sprintf('%s-%s/%s = %.1f-%.1f%%',sum(ie$owing),sum(interest_reconciliation$current),nrow(ie),100*mean(ie$owing),100*mean(interest_reconciliation$current)),
    paste(sprintf('%s %s/%s = %.1f%%',ii$set,ii$n,ii$N,100*ii$share),collapse='; '),
    paste(paste(link_summary$principal_comparison,link_summary$n,collapse='; '),'of',nrow(usable_links),'links; 12 unchanged depend on adjudicated interest separation; 17 identities await review'),
    sprintf('n=%s; median %.1f; IQR %.1f-%.1f; max %.1f years',nrow(usable_links),median(usable_links$years_loan_to_inventory),quantile(usable_links$years_loan_to_inventory,.25),quantile(usable_links$years_loan_to_inventory,.75),max(usable_links$years_loan_to_inventory)),
    paste(sprintf('%s %.1f%% (%s/%s)',ledger_coverage$period,ledger_coverage$percent_matched,ledger_coverage$matched_inventories,ledger_coverage$accounts),collapse='; '),
    sprintf('%.1f-%.1f%%, 1720s-1830s',100*min(cv$with_liabilities_section/cv$inventories),100*max(cv$with_liabilities_section/cv$inventories)),
    'Frozen independent 200-line audit: named-class precision 0.78-1.00; private/Orphan Chamber/bank money-weighted precision 0.94-1.00; 15/112 named-class lines non-debts (13.4%).')
  # Explanations for each of the 22 rows. NOTE: these strings quote counts from the
  # November 2026 build (e.g. '16/25 (64%)', '49-53/111'); they are not computed.
  reasons<-c(
    'Event-level compilation deduplication and source-block church/ledger rule; compare estate identities in probate_round3_estate_comparison_v3.csv.',
    'An estate may owe two congregations; restored compilation debts include explicit ditto congregation wording.',
    'Same latest year; does not date cessation of lending.',
    'Confirmed requires principal/balance or implied 6% interest match; Drakenstein church loans remain probable.',
    'Priced named debts only; excludes 46.28 as requested. Small cells require n/N; under 2% by the 1780s.',
    'Excluding the whole 46.28 document can remove one denominator inventory versus the verifier incidence table, which excluded only pass-through lines.',
    'Verifier note/receivable and Orphan-Chamber-administered-estate rules; whole-document 46.28 exclusion also applies.',
    'Whole-document 46.28 exclusion may remove one 1790s bank inventory; the verifier incidence table retained it.',
    'Both use duplicate-witness and summary filters. Remaining differences are verifier sampled-line class/amount adjudications and its probable-loan switches; rebuilt headline ranges exclude probable loans. Signed percentage-point differences below. No transcription changes.',
    'Widened spelling pattern; restored Zorn/Wium compilation claims change the earlier 48-claim universe. See claim comparison file.',
    'Same reviewed instrument date; not inferred from inventory date. The two restored Marais claims expand the 1720s denominator from 19 to 21 without adding a schepenkennis.',
    'Private 101/301 is unchanged. Wium adds one qualifying kustingbrief, making the deaconry 16/25 (64%) rather than 16/24 (67%). The 1790-1807 comparison remains 44/192 versus 8/8. Same instrument-or-interest and >=300 rd definition.',
    'Restored compilation records add three Orphan Chamber claims in 1730-89 and one in 1790-1807. Registered numerators remain 45 and 25; denominators become 107 and 50, versus 104 and 49. These additional claim texts are exported separately.',
    'Wium adds one stated 12-month duration: 35 estates rather than 34, with median, IQR and maximum unchanged. Slave purchase 8.10 remains flagged.',
    'The nine implied durations are unchanged (6% assumed; four adjudicated decompositions). Wium makes the combined series 44 estates rather than 43; its new quartiles are computed here.',
    'Lower bound uses the verifier paid-to-date exclusion; upper bound uses the original plural-aware build pattern. Filion, Marais and Wium add three interest-owing estates to each numerator; Zorn adds a fourth estate to the denominator: 49-53/111 versus 46-50/107.',
    'Same verifier interest regex and formal-bond restriction; restored claims and 46.28 exclusion change the universe. These are not default rates.',
    sprintf('Existing principal adjudications retained; own inventories only: %s unchanged of %s. Identity review and interest-separation qualifications remain mandatory.',sum(own$principal_comparison=='unchanged'),nrow(own)),
    'Existing accepted-link eligibility and rd divisors retained.',
    'Same raw-ledger name matching; account-level coverage is a lower bound.',
    'Matches the detailed coverage table in verifier section 8. Its 53% cell is the 1690s (25/47), not a decade from the 1720s; for 1720-1834 the actual range is 55.9-71.3%. The section-9 lower bound comes from an earlier decade. No inference about lending cessation.',
    'Independent verifier result retained as a frozen audit of its input build; not rescored or claimed as precision of the revised build.')
  stopifnot(nrow(comparison)==22,length(values)==22,length(reasons)==22)
  comparison<-comparison |> mutate(rebuilt=values,explanation=reasons)
  write_csv(comparison,file.path(out,'probate_round3_headline_comparison_v3.csv'))
  sr<-read_csv(file.path(r3,'r3p_share_ranges_final.csv'),show_col_types=FALSE) |>
    transmute(regime,group=recode(group,deaconry_cape_town='cape_town_subset'),verifier_min_pct=min,verifier_max_pct=max)
  share_cmp<-ranges |> mutate(rebuilt_min_pct=100*share_min,rebuilt_max_pct=100*share_max) |>
    left_join(sr,by=c('regime','group')) |> left_join(unclear_ranges,by='regime') |>
    mutate(delta_min_pp=rebuilt_min_pct-verifier_min_pct,delta_max_pp=rebuilt_max_pct-verifier_max_pct,
      scope=if_else(regime=='1795_1805' & group %in% c('deaconry','cape_town_subset'),'Single inventory diagnostic, NOT a period estimate','Nominal recorded liabilities')) |> select(-share_min,-share_max)
  write_csv(share_cmp,file.path(out,'probate_round3_share_comparison_v3.csv'))
  # Estate-by-estate comparison with the verifier's confirmed deaconry estates. In the
  # November 2026 build all 115 estate-congregation pairs agree (111 estates).
  er<-read_csv(file.path(r3,'r3p_deaconry_estates_final.csv'),show_col_types=FALSE) |> filter(str_starts(status,'confirmed')) |>
    distinct(document_id,creditor_class) |> mutate(verifier=TRUE)
  ec<-deacons |> distinct(document_id,creditor_class) |> mutate(rebuilt=TRUE) |> full_join(er,by=c('document_id','creditor_class')) |>
    mutate(across(c(rebuilt,verifier),~coalesce(.x,FALSE)),matches=rebuilt==verifier)
  write_csv(ec,file.path(out,'probate_round3_estate_comparison_v3.csv'))
  ir<-read_csv(file.path(r3,'r3p_instruments_by_class_block.csv'),show_col_types=FALSE) |>
    filter(sub %in% c('all','bond-like and >= 300 rd')) |>
    transmute(group,block,subset=if_else(sub=='all','all claims',sub),verifier_claims=claims,
      verifier_schepenkennis=schepenkennis,verifier_registered=schepenkennis+weesmeesterkennis+kustingbrief)
  instrument_cmp<-instrument_blocks |> filter(group %in% c('deaconry','private','orphan_chamber')) |>
    left_join(ir,by=c('group','block','subset')) |>
    mutate(delta_claims=claims-verifier_claims,delta_schepenkennis=schepenkennis-verifier_schepenkennis,
      delta_registered=registered-verifier_registered) |> select(-interest,-interest_share)
  write_csv(instrument_cmp,file.path(out,'probate_round3_instrument_comparison_v3.csv'))
  # Stellenbosch records that the verifier found had been lost to de-duplication; used
  # only to export the claims they contribute, not to change any classification.
  restored_ids<-read_csv(file.path(r3,'r3p_stellenbosch_records_lost_to_dedup.csv'),show_col_types=FALSE)$record_id
  restored_claims<-claims |> filter(document_id %in% restored_ids,!is.na(block),group %in% c('private','deaconry','orphan_chamber'))
  write_csv(restored_claims,file.path(out,'probate_round3_restored_claims_v3.csv'))
  report<-c(report,'','## Row-by-row reconciliation with round-three section 9','',md(comparison),
    '', '### Amount-share details (percentage points)','',md(share_cmp),
    '', '### Instrument comparison: identical definitions, revised source coverage','',md(instrument_cmp),
    'Restored compilation claims underlying the changed denominators are in probate_round3_restored_claims_v3.csv.',
    md(restored_claims |> count(group,block,instrument)))
  writeLines(report,report_path,useBytes=TRUE)
  required<-c('probate_liability_lines_v3.csv','probate_deaconry_debts_v3.csv','probate_church_name_search_v3.csv','probate_creditor_incidence_v3.csv','probate_security_comparison_v3.csv','probate_accepted_link_comparison_v3.csv','probate_fresh_validation_sample_v3.csv','probate_adjudication_counterfactual_v3.csv','PROBATE_CREDIT_REPORT.md')
  stopifnot(all(file.exists(file.path(out,required))),all(file.info(file.path(out,required))$size>0))
  print(cf_summary);print(link_summary);print(arrears_summary);message('Completed probate build and rule-only counterfactual')
}
# --resume-report: skip parsing; rebuild reconciliation files and report only.
if('--resume-report' %in% commandArgs(trailingOnly=TRUE)) { finish_probate_reports(); quit(status=0) }

# ------------------------------------------------------------------------------
# 1. MOOC8 inventories, their lines and their liability sections
# ------------------------------------------------------------------------------
# d0: one row per MOOC8 source document (some estates have several witnesses).
message('Reading source documents and lines')
d0 <- rd('source_documents') |> filter(str_detect(archive_ref_raw,'^MOOC8/')) |>
  rename(document_id=source_document_id) |> mutate(archive_key=refkey(archive_ref_raw))
ev<-rd('event_membership') |> select(document_id,event_id,component_conflict)
facts<-rd('canonical_document_facts') |> select(document_id,document_type,trigger) |> distinct(document_id,.keep_all=TRUE)
subjects<-rd('estate_subjects') |> filter(subject_status %in% c('deceased_estate_subject','joint_stock_subject')) |>
  group_by(document_id) |> summarise(deceased_names=collapse(name_raw),.groups='drop')
parties<-rd('estate_parties')
spouses<-parties |> filter(has(role,'spouse|widow|widower')) |> group_by(document_id) |> summarise(spouse_names=collapse(name_raw),.groups='drop')
places<-rd('document_places') |> filter(place_role=='inventory') |> group_by(document_id) |> summarise(inventory_place=collapse(raw),.groups='drop')
# l0: every transcribed line of every MOOC8 document. liability_context is a small
# state machine filled downwards within each document: a liability heading opens a
# liability section; a receivable heading, a total ('somma', 'summa', 'totaal'), a
# closing formula ('aldus', 'actum', 'gedaan' = thus done; 'onderteken' = signed) or
# an asset list ('meubelen', 'huisraad' = furniture, household goods) closes it.
# named_start: lines opening 'aan/aen' (to [creditor]), 'voldaan' (paid), 'vide'.
# In the counterfactual the parent run's l0 is reused unchanged.
l0<-if(without_adjudication && exists('l0',envir=parent.env(environment()),inherits=FALSE)) {
  get('l0',envir=parent.env(environment()))
} else {
rd('source_lines') |> rename(document_id=source_document_id,line_id=source_line_id,text=text_diplomatic,section=section_head_diplomatic) |>
  filter(document_id %in% d0$document_id) |> arrange(document_id,line_order) |>
  mutate(text_liab=liab_head(text),section_liab=liab_head(section),text_credit=credit_head(text),
    source_stop=has(text,'^(somma|summa|totaal|aldus|actum|gedaan|onderteken|thus inventoried|en getu|als getu|was gete|/:was gete|inventaris van|meubelen|huisraad)'),
    named_start=has(text,'^(aan |aen |voldaan|vide |to )')) |>
  group_by(document_id) |> mutate(
    # Some genuine headings are table rows and have no section metadata.
    liability_context=case_when(
      (text_credit&nchar(text)<120&!named_start)|source_stop~'other',
      text_liab&nchar(text)<100~'liability',
      section_liab&section!=lag(section,default='')~'liability',
      !is.na(section)&nzchar(section)&!section_liab~'other',
      text_liab&nchar(text)<220~'liability',TRUE~NA_character_)) |>
  fill(liability_context) |> ungroup() |>
  mutate(liability_section=coalesce(liability_context=='liability',FALSE),
    liability_heading_inferred=liability_section & !liab_head(section))
}
coverage<-l0 |> group_by(document_id) |> summarise(has_liabilities_section=any(liability_section),n_liability_source_lines=sum(liability_section),.groups='drop')
# LIMITATION: the estate year is the source's first_year, not a verified date of
# death; regime and decade follow it.
d0<-d0 |> left_join(ev,by='document_id') |> left_join(facts,by='document_id') |> left_join(subjects,by='document_id') |>
  left_join(spouses,by='document_id') |> left_join(places,by='document_id') |> left_join(coverage,by='document_id') |>
  mutate(year=as.integer(first_year),year_basis='source first_year; not verified death date',source='MOOC8',
    deceased_names=ifelse(is.na(deceased_names)|deceased_names=='',head_person_names_json,deceased_names))
# Witnesses of one estate (e.g. 13.70a and 13.70b) share an event_id; a base reference
# whose witnesses are more than two years apart is split by year.
# Event identity preserves fractional and unnumbered references; a/b witnesses share a base.
d0 <- d0 |> mutate(source_event_id=event_id,
  base_reference=coalesce(str_remove(archive_key,'(?<=[0-9])[A-Z]$'),event_id,document_id)) |>
  group_by(base_reference) |> mutate(event_id=if(sum(!is.na(year))>1 && diff(range(year,na.rm=TRUE))>2)
    paste(base_reference,year,sep='@') else base_reference) |> ungroup()
# Hand adjudication 'duplicate_inventory': move a document into another event.
for(i in which(adj$decision=='duplicate_inventory')) {
  from<-l0$document_id[match(adj$line_id[i],l0$line_id)]
  target<-d0$event_id[match(refkey(adj$value[i]),d0$archive_key)]
  if(!is.na(from)&&!is.na(target)) d0$event_id[d0$document_id==from]<-target
}
# One canonical witness per event: primary inventory first, then the one with most
# liability lines and rows. aliases maps every witness to its canonical document.
d<-d0 |> arrange(desc(document_type=='primary_inventory'),desc(n_liability_source_lines),desc(n_rows),document_id) |>
  distinct(event_id,.keep_all=TRUE)
aliases<-d0 |> select(original_document_id=document_id,archive_key,event_id) |>
  left_join(d |> select(document_id,event_id),by='event_id') |>
  left_join(d |> select(document_id_by_ref=document_id,archive_key),by='archive_key') |>
  mutate(document_id=coalesce(document_id,document_id_by_ref))
basecols<-c('document_id','event_id','archive_ref_raw','archive_key','year','year_basis','source','deceased_names','spouse_names','inventory_place','document_type','trigger','has_liabilities_section','component_conflict')
docs<-d |> select(all_of(basecols))
# Keep liability-section lines of canonical documents plus any line that mentions a
# deacon or deaconry ('diaconie', 'diakonie', 'diaken', 'deacon') or follows such a
# mention within three lines, whichever witness it is in.
lines<-l0 |> group_by(document_id) |> mutate(deacon_context=has(text,'diacon|diakon|diaken|deacon|deaken') |
  lag(has(text,'diacon|diakon|diaken|deacon|deaken'),default=FALSE) | lag(has(text,'diacon|diakon|diaken|deacon|deaken'),2,default=FALSE) | lag(has(text,'diacon|diakon|diaken|deacon|deaken'),3,default=FALSE)) |> ungroup() |>
  filter((document_id %in% d$document_id & liability_section) | deacon_context) |>
  # Drop totals ('somma', 'saldo'), bare number rows and bare headings.
  filter(!has(text,'^(somma|tota[al]|summa|sum total|balance|saldo|rd:?s?\\s*[0-9]|[0-9 :.,/\u2014-]+$)'),
    !liab_head(text)|has(text,'[0-9]')|nchar(text)>220|has(text,'diacon|diakon|diaken|deacon|deaken')) |>
  select(document_id,line_id,line_order,text,section,source_table_id,row_role,liability_heading_inferred) |>
  filter(!coalesce(row_role,'') %in% c('total','header') | has(text,'diacon|diakon|diaken|deacon|deaken'))
message('Reading native amount slots')
# Do not let total/header filters remove any deaconry mention from the independent audit.
lines <- bind_rows(lines,l0 |> filter(document_id %in% d$document_id,has(text,paste('diacon|diakon|diaken|deacon|deaken',church_pattern,sep='|')),!line_id %in% lines$line_id) |>
  select(document_id,line_id,line_order,text,section,source_table_id,row_role,liability_heading_inferred))
native_all<-if(without_adjudication && exists('native_all',envir=parent.env(environment()),inherits=FALSE))
  get('native_all',envir=parent.env(environment())) else rd('native_amounts')
a<-native_all |> filter(source_line_id %in% lines$line_id)
cells<-rd('source_cells') |> filter(source_line_id %in% lines$line_id) |>
  arrange(source_line_id,cell_order) |> group_by(source_line_id) |>
  summarise(cells_text=paste(text_diplomatic,collapse=' | '),.groups='drop')
# num(): parse '333 1/3', '1/2', '12,5' and Unicode fractions into numbers.
num <- function(s) {
  s<-str_squish(s); if(is.na(s)||s=='') return(NA_real_)
  s<-str_replace_all(s,c('\u00bd'=' 1/2','\u00bc'=' 1/4','\u00be'=' 3/4','\u2153'=' 1/3','\u2154'=' 2/3'))
  m<-str_match(s,'^([0-9]+)[ ,]+([0-9]+)/([0-9]+)$')
  if(!is.na(m[1,1])) return(as.numeric(m[1,2])+as.numeric(m[1,3])/as.numeric(m[1,4]))
  m<-str_match(s,'^([0-9]+)/([0-9]+)$'); if(!is.na(m[1,1])) return(as.numeric(m[1,2])/as.numeric(m[1,3]))
  if(str_detect(s,'^[0-9]+([.,][0-9]+)?$')) return(as.numeric(str_replace(s,',','.')))
  NA_real_
}
# money(): convert one native amount slot to a number in its own unit.
# Three parts: rd:schellingen:stuivers (8 and 6, i.e. /8 and /48),
# guilders:stuivers:penningen (/20 and /320), pounds:shillings:pence (/20 and /240).
# Two parts: the minor unit is stuivers (/48 for rd, /20 for guilders).
# A dash in a minor column means zero. Out-of-range minor units return NA.
money <- function(s,fam) {
  if(is.na(s)||!fam %in% c('rd','guilder','pound')) return(NA_real_)
  s<-str_trim(s); s<-str_replace(s,'^(?:Rd[.:]*s?[.:]*|rd[.:]*s?[.:]*|\u0192|\u00c6\u2019|\u00a3)\\s*','')
  s<-str_replace_all(s,'(?<=[0-9]) (?=[0-9]{3}(?:$|:))','')
  s<-str_replace_all(s,'\\s*\\|\\s*',':')
  p<-str_split(s,':')[[1]]
  if(length(p)==1) return(num(p))
  # Zero subordinate columns are unambiguous regardless of their historical radix.
  if(length(p)==3) {
    v<-map_dbl(p,~if(str_detect(str_trim(.x),'^[-\u2014\u2013]+$')) 0 else num(.x))
    if(anyNA(v)) return(NA_real_)
    if(fam=='rd' && v[2]<8 && v[3]<6) return(v[1]+v[2]/8+v[3]/48)
    if(fam=='guilder' && v[2]<20 && v[3]<16) return(v[1]+v[2]/20+v[3]/320)
    if(fam=='pound' && v[2]<20 && v[3]<12) return(v[1]+v[2]/20+v[3]/240)
    return(NA_real_)
  }
  if(length(p)!=2) return(NA_real_)
  major<-num(p[1]); minor<-if(str_detect(str_trim(p[2]),'^[-\u2014\u2013]+$')) 0 else num(p[2])
  radix<-if(fam=='rd') 48 else 20
  if(is.na(major)||is.na(minor)||minor>=radix) return(NA_real_)
  major+minor/radix
}
# Self-tests of the parsers on known source forms.
stopifnot(abs(num('333 1/3')-1000/3)<1e-9,money('812:32','rd')==812+32/48,is.na(money('12:99','rd')))
stopifnot(abs(money('3333:2:4','rd')-(3333+1/3))<1e-9,
  money('600:--:--','guilder')==600,money('1:10:6','pound')==1+10/20+6/240,
  refkey('MOOC8/2.18 1/2')!=refkey('MOOC8/2.18'),!is.na(refkey('MOOC8/6_no number 04')))
# one_amount(): scalar reference parser for one line's native slots. Returns rd: the
# rd column if present, else guilders / 3. Lines with several distinct values in one
# currency, or slots the probate build marks as shared, are withheld (NA).
one_amount <- function(z) {
  values<-map2_dbl(z$raw_components,z$currency_family,money)
  bad<-coalesce(z$shared_component,FALSE)|coalesce(z$observed_components>z$expected_components,FALSE)
  values[bad]<-NA_real_
  rr<-unique(values[z$currency_family=='rd'&!is.na(values)])
  gg<-unique(values[z$currency_family=='guilder'&!is.na(values)])
  r<-if(length(rr)==1) rr else NA_real_; g<-if(length(gg)==1) gg else NA_real_
  multi<-length(rr)>1|length(gg)>1|any(bad)
  tibble(line_id=z$source_line_id[1],raw_amounts=paste(paste(z$currency_family,z$raw_components,sep='='),collapse=' || '),
    amount_rd_native=r,amount_guilders=g,amount_rd=if(multi) NA_real_ else coalesce(r,g/3),
    amount_basis=if(multi) 'ambiguous_slots_withheld' else if(!is.na(r)) 'rd_column' else if(!is.na(g)) 'guilder_column_divided_by_3' else 'unparsed',
    amount_slot_count=nrow(z),concatenated_slots_flag=multi|any(str_count(coalesce(z$raw_components,''),':')>1),
    parse_flags=paste(c(if(multi) 'multiple_or_shared_slots',if(any(has(z$raw_components,':'))) 'minor_unit_convention_assumed',if(any(has(z$raw_components,'[-\u2014\u2013]'))) 'minor_dash_assumed_zero',if(all(is.na(values))) 'no_parseable_amount',if(any(z$currency_family=='pound')) 'sterling_not_converted'),collapse=';'))
}
# batch_amounts(): vectorised version of one_amount(), checked against it on the
# first 100 lines below. The counterfactual copy reuses the parent run's amounts.
cached_amounts<-if(without_adjudication && exists('amounts',envir=parent.env(environment()),inherits=FALSE))
  get('amounts',envir=parent.env(environment())) else tibble(line_id=character())
amount_input<-a |> filter(!source_line_id %in% cached_amounts$line_id)
batch_amounts<-function(z) {
  if(!nrow(z)) return(tibble(line_id=character()))
  z |> mutate(v=map2_dbl(raw_components,currency_family,money),
      bad=coalesce(shared_component,FALSE)|coalesce(observed_components>expected_components,FALSE),
      v=if_else(bad,NA_real_,v),colon=has(raw_components,':'),dash=has(raw_components,'[-\u2014\u2013]'),
      many_colons=str_count(coalesce(raw_components,''),':')>1) |>
    group_by(line_id=source_line_id) |> summarise(
      raw_amounts=paste(paste(currency_family,raw_components,sep='='),collapse=' || '),
      rr=list(unique(v[currency_family=='rd'&!is.na(v)])),gg=list(unique(v[currency_family=='guilder'&!is.na(v)])),
      bad=any(bad),amount_slot_count=n(),colon=any(colon),dash=any(dash),many_colons=any(many_colons),
      no_value=all(is.na(v)),pound=any(currency_family=='pound'),.groups='drop') |>
    mutate(amount_rd_native=map_dbl(rr,~if(length(.x)==1).x else NA_real_),
      amount_guilders=map_dbl(gg,~if(length(.x)==1).x else NA_real_),
      multi=lengths(rr)>1|lengths(gg)>1|bad,
      amount_rd=if_else(multi,NA_real_,coalesce(amount_rd_native,amount_guilders/3)),
      amount_basis=case_when(multi~'ambiguous_slots_withheld',!is.na(amount_rd_native)~'rd_column',!is.na(amount_guilders)~'guilder_column_divided_by_3',TRUE~'unparsed'),
      concatenated_slots_flag=multi|many_colons,
      parse_flags=pmap_chr(list(multi,colon,dash,no_value,pound),function(m,c,d,n,p) paste(c(if(m)'multiple_or_shared_slots',if(c)'minor_unit_convention_assumed',if(d)'minor_dash_assumed_zero',if(n)'no_parseable_amount',if(p)'sterling_not_converted'),collapse=';'))) |>
    select(line_id,raw_amounts,amount_rd_native,amount_guilders,amount_rd,amount_basis,amount_slot_count,concatenated_slots_flag,parse_flags)
}
amounts<-bind_rows(cached_amounts |> filter(line_id %in% a$source_line_id),batch_amounts(amount_input))
# Arithmetic equivalence to the scalar parser, not an accuracy/validation score.
parser_check<-amount_input |> filter(source_line_id %in% head(unique(source_line_id),100))
if(nrow(parser_check)) stopifnot(isTRUE(all.equal(
  batch_amounts(parser_check) |> arrange(line_id),
  parser_check |> split(parser_check$source_line_id) |> map_dfr(one_amount) |> arrange(line_id),check.attributes=FALSE)))
lines<-lines |> left_join(amounts,by='line_id') |> left_join(cells,by=c('line_id'='source_line_id'))
# ------------------------------------------------------------------------------
# 2. Stellenbosch compilation copies not already present in MOOC8
# ------------------------------------------------------------------------------
# A copy is dropped if its archive key is a MOOC8 key, and de-duplicated on event_id.
# (The round-three verifier found that de-duplicating on coalesce(archive_key, ...)
# discarded three explicit deaconry debts; event_id is the key it recommended.)
message('Adding non-duplicate Stellenbosch inventories')
st0<-rc('data/processed/stellenbosch_volumes_20260926/validated_record_register.csv') |> filter(document_kind=='inventory') |>
  mutate(archive_key=refkey(archive_ref_raw))
st<-st0 |> filter(is.na(archive_key)|!archive_key %in% d0$archive_key) |>
  arrange(record_id) |> distinct(event_id,.keep_all=TRUE) |>
  mutate(dedup_key=event_id) |> distinct(dedup_key,.keep_all=TRUE)
# Compare both spouses across compilations, within a one-year transcription tolerance.
# person_tokens(): name tokens for fuzzy matching: transliterate, fold Dutch spelling
# variants (ij->y, ee->e, oo->o, dt->t), drop particles ('van', 'der', 'de') and
# 'weduwe'/'wed' (widow), 'wijlen' (the late).
person_tokens <- function(x) {
  x<-str_to_lower(ascii_v3(coalesce(x,'')))
  x<-str_replace_all(x,c(':'='','ij'='y','ee'='e','oo'='o','dt'='t','tz'='ts'))
  setdiff(unique(str_split(x,'[^a-z]+')[[1]]),c('','van','der','den','de','du','weduwe','wed','wylen','null'))
}
# A copy matches a MOOC8 inventory within one year if at least two name tokens of
# subject plus spouse agree (edit distance <= 1 for tokens of six letters or more);
# tied best candidates are left unmatched.
st_matches <- map_dfr(seq_len(nrow(st)),function(i) {
  z<-d |> filter(!is.na(year),!is.na(st$inventory_year[i]),abs(year-st$inventory_year[i])<=1)
  if(!nrow(z)) return(tibble())
  a<-person_tokens(paste(st$subject[i],st$spouse[i])); a<-a[nchar(a)>=4]
  z$overlap<-map_int(paste(z$deceased_names,z$spouse_names,z$head_text_diplomatic),function(b) {
    b<-person_tokens(b); sum(vapply(a,function(t) any(adist(t,b)<=ifelse(nchar(t)>=6,1,0)),logical(1))) })
  z<-z |> filter(overlap>=2) |> arrange(desc(overlap))
  if(nrow(z)==0 || (nrow(z)>1 && z$overlap[1]==z$overlap[2])) return(tibble())
  tibble(record_id=st$record_id[i],matched_document_id=z$document_id[1],matched_reference=z$archive_ref_raw[1],
    subject=st$subject[i],spouse=st$spouse[i],year=st$inventory_year[i],matching_tokens=z$overlap[1])
})
write_csv(st_matches,file.path(out,'probate_compilation_matches_v3.csv'))
st<-st |> filter(!record_id %in% st_matches$record_id)
# Logical lines of the compilation; 'duplicate_estate' adjudications remove copies.
sl<-jsonlite::fromJSON(file.path(src,'data/interim/stellenbosch_volumes_20260926/logical_lines.json')) |> as_tibble()
membership<-rc('data/processed/stellenbosch_volumes_20260926/line_record_membership.csv')
manual_duplicate_records<-membership |> filter(source_line_id %in% adj$line_id[adj$decision=='duplicate_estate']) |> pull(record_id)
st<-st |> filter(!record_id %in% manual_duplicate_records)
# head_kind: same liability-section state machine for compilation text;
# 'ten lasten' (charged against someone else) is not a liability heading.
sl<-sl |> inner_join(membership,by='source_line_id',suffix=c('','_membership')) |> filter(record_id %in% st$record_id) |>
  group_by(record_id) |> mutate(line_order=row_number(),
    head_kind=case_when(nchar(text)<180&credit_head(text)~'credit',
      nchar(text)<180&liab_head(text)&!has(text,'ten lasten|^een |^aan |^aen ')~'liability',
      has(text,'^(aldus|actum|gedaan|onderteken|signed|done at|somma|totaal|summa)')~'end',TRUE~NA_character_)) |>
  fill(head_kind) |> ungroup()
scov<-sl |> group_by(record_id) |> summarise(has_liabilities_section=any(head_kind=='liability',na.rm=TRUE),.groups='drop')
sd<-st |> left_join(scov,by='record_id') |> transmute(document_id=record_id,event_id,archive_ref_raw,archive_key,
  year=as.integer(inventory_year),year_basis='validated register inventory_year; missing retained',source='Stellenbosch_nonduplicate',
  deceased_names=subject,spouse_names=spouse,inventory_place,document_type=document_kind,trigger,has_liabilities_section,component_conflict=FALSE)
# Compilation liability lines start 'aan/aen/to/a:' or mention the deaconry.
# LIMITATION: compilation amounts have no currency columns. A trailing number is read
# as guilders only if the line shows 'f', 'gulden' or the florin sign; otherwise the
# amount stays missing ('Stellenbosch_currency_unresolved').
ss<-sl |> group_by(record_id) |> mutate(deacon_context=has(text,'diacon|diakon|diaken|deacon|deaken') | lag(has(text,'diacon|diakon|diaken|deacon|deaken'),default=FALSE) | lag(has(text,'diacon|diakon|diaken|deacon|deaken'),2,default=FALSE)) |> ungroup() |>
  filter((head_kind=='liability' & !liab_head(text) & has(text,'^(aan|aen|an |to |a:|[0-9]+[ .]+aan)')) | deacon_context) |>
  transmute(document_id=record_id,line_id=source_line_id,line_order,text,section=case_when(head_kind=='liability'~'Liabilities',head_kind=='credit'~'Inkomende schulden',TRUE~'Unresolved Stellenbosch context'),
    cells_text=text,raw_amounts=str_extract(text,'[0-9]+(?: [0-9]+/[0-9]+)?(?::[0-9\u2014\u2013-]+)?\\s*$'),
    amount_guilders=if_else(has(text,'(?:\\bf\\s*[0-9]|gulden|guldens|\u0192)'),map_dbl(raw_amounts,num),NA_real_),
    amount_rd=amount_guilders/3,amount_basis=if_else(!is.na(amount_rd),'Stellenbosch_explicit_guilder_heuristic','Stellenbosch_currency_unresolved'),
    amount_slot_count=NA_integer_,concatenated_slots_flag=FALSE,parse_flags='Stellenbosch_heading_and_currency_require_review')
docs<-bind_rows(docs,sd)
# Preserve alternate-witness deaconry clauses within the same estate, rather than
# losing a creditor omitted in the longest liability schedule. Other liabilities
# use the richest canonical witness. Raw line IDs and source order remain explicit.
# Lines keep their original witness and order; line_order is offset by witness so
# lines from different witnesses never interleave.
lines<-lines |> rename(original_document_id=document_id,original_line_order=line_order) |>
  left_join(aliases |> distinct(original_document_id,document_id),by='original_document_id') |>
  mutate(line_order=original_line_order+100000*match(original_document_id,unique(original_document_id)))
lines<-bind_rows(lines,ss) |> left_join(docs,by='document_id')
# ------------------------------------------------------------------------------
# 3. First-pass creditor and contract coding (refined in later passes)
# ------------------------------------------------------------------------------
# Words used: 'legaat/vermaakt/bemaakt' (legacy, bequeathed), 'onderstand/aalmoes'
# (poor relief, alms); 'weeskamer/weesmeesteren' (Orphan Chamber); 'bank van leening'
# (Lombard Bank, from 1793); 'Comp.' (VOC); 'lands kas' (colonial treasury);
# 'alhier'/'deser plaats' (here, of this place) plus a Cape inventory place implies
# the Cape Town deaconry.
message('Coding creditors and contract terms')
lines<-lines |> mutate(
  t=norm(coalesce(cells_text,text)),
  excluded_non_debt=has(t,'legaat|lega[at]+|vermaakt|bemaak|bequest|bequeath|testament.*armen|onderstand|aalmoes|relief received|op kosten.*diacon|diacon.*kosten.*begr'),
  deaconry_word=has(t,'diacon[ijyea]|diakon[ijye]|deaconij|deaconry|deaconate'),
  local_reference=has(t,'de[sz]+er? (ste[ed]+e?|plaats)|deeser steede|alhier|deser plaats'),
  cape_place=has(inventory_place,'kaap|caap|ca[ae]b|cabo|cape town|cape of good hope'),
  cape_town_inferred=deaconry_word&local_reference&cape_place&!has(t,'stell[e]?n?bos|drak|dra[ae]ken|paarl|paerl|swartland|tulbag'),
  creditor_class=case_when(
    has(text,'^(den |de |het )?(somma|summa|totaal|som der|som van)')~'excluded_accounting_summary',
    excluded_non_debt&has(t,'diacon|diakon|armen|poor')~'excluded_poor_bequest_relief_burial',
    has(t,'luther|luthers|kerkeraad|kerkenraad|kerk|church|pew')&!deaconry_word~'church_other',
    has(t,'luther|luthers')~'church_other',
    deaconry_word&has(t,'stell[e]?n?bos')~'deaconry_stellenbosch',
    deaconry_word&has(t,'drak|dra[ae]ken')~'deaconry_drakenstein',
    deaconry_word&(has(t,'kaap|caap|ca[ae]b|cabo|cape town')|cape_town_inferred)~'deaconry_cape_town',
    deaconry_word~'deaconry_other_or_unnamed',
    has(t,'wees[kc]amer|weesmeest|orphan chamber')~'orphan_chamber',
    has(t,'bank van lee?ning|bank van leening|lombard.*bank|lombardbank|bankkennis|bank van lening')~'lombard_bank',
    has(t,'\\bcomp[.: ]|compagn|company|government|gouvernement|colonial|kolonia|lands kas|lands cassa')~'company_government',
    has(t,'^(aan|aen|to)\\s+(den? |d[\u2019\u0027] ?|the |mr[.:]? |messrs[.:]? )?[a-z]')~'private_individual',TRUE~'unclear'),
  excluded_non_debt=creditor_class=='excluded_poor_bequest_relief_burial',
  instrument=case_when(has(t,schepen_pattern)~'schepenkennis',has(t,'kusting|custing')~'kusting',
    has(t,'oblig|\\bobl[.:]')~'obligatie',has(t,'mortgage|verbandbrief|hypothe')~'mortgage_or_verbandbrief',
    has(t,'bond')~'bond',has(t,'bankkennis')~'bankkennis',TRUE~'none_named'),
  # Interest and arrears: 'interest/rente/renten'; 'verlopen' (elapsed), 'agterstallig/
  # achterstallig' (in arrears), 'ten agteren' (behind), 'onbetaald' (unpaid).
  # Security: 'verband' (mortgage bond), 'hypotheek', 'onderpand' (pledge) followed
  # within 90 characters by house, erf, farm or slaves; 'borg' (surety).
  # Non-credit debts: 'erfdeel/erfportie' (inheritance portion), 'begrafenis' (burial),
  # 'loon' (wage), 'huur' (rent), purchases and fees.
  interest_mentioned=has(t,'int[er]+[es]+t|interest|rente|renten'),
  stated_rate_text=str_extract(t,'[0-9]+(?:[.,][0-9]+| [0-9]+/[0-9]+)?\\s*(?:%|pro[ .]*cent|per[ .]*cent|p[.: ]*c[.:])'),
  stated_rate=map_dbl(str_extract(stated_rate_text,'[0-9]+(?:[.,][0-9]+| [0-9]+/[0-9]+)?'),num),
  arrears=has(t,'verloo?pen|verloopene|agterstall|achterstall|veragter|ten agteren|ten achteren|arrear|overdue|onbetaald|unpaid|restant.*int'),
  arrears_length_text=if_else(arrears|interest_mentioned,str_extract(t,'(?:[0-9]+(?: [0-9]+/[0-9]+)?|een|twee|drie|vier|vijf|vyf|zes|ses|zeven|seven|acht|agt|negen|tien|elf|twaalf|one|two|three)\\s*(?:jaar|jaaren|jaren|maand[a-z]*|years?|months?)'),NA_character_),
  security_verband=has(t,'verband'),security_mortgage=has(t,'hypothe|mortgage'),
  security_property=has(t,'(?:verband|hypothe|mortgage|secur|onderpand).{0,90}(?:hu[ijy]s|huis|erf|erven|plaats|plaas|farm|house|land)'),
  security_slaves=has(t,'(?:verband|hypothe|mortgage|secur|onderpand).{0,90}(?:slaa?f|sla[av]+en|slave)'),
  security_wording=str_extract(t,'.{0,35}(?:verband|hypothe[a-z]*|mortgage|onderpand|security).{0,100}'),
  surety=has(t,'\\bborg|surety|guarant'),
  noncredit_type=case_when(has(t,'erfdeel|erfport|erffenis|erfenis|inherit|portion|moeders|vaders')~'inheritance_portion',
    has(t,'begra|begr[ae]f|burial|funeral|pew|kerkregt|kerk recht')~'church_or_burial_fee',
    has(t,'loon|wage|salaris|salary|huur|rent of|school|doctor|chirurg|medic|smit|smith|kleerma|tailor|geleverd|gelevert|koop|coop|purchase|rekening|account|kost|fee|dienst|service')~'trade_service_fee_wage',TRUE~NA_character_),
  credit_proper=!excluded_non_debt&(instrument!='none_named'|interest_mentioned|has(t,'capitaal|kapitaal|capital|geleend|geleent|loan|lent|geleende')),
  debt_type=case_when(excluded_non_debt~'excluded_non_debt',credit_proper~'credit_proper',!is.na(noncredit_type)~noncredit_type,TRUE~'unspecified_debt'),
  creditor_identity=str_remove(str_remove(t,'^(aan|aen|to)\\s+'),'\\s+(volgens|volg[.:]|wegens|weegens|over|voor|for|by|per)\\b.*$'),
  inline_guilder_raw=str_match(t,'(?:\u0192|\\bf\\s*)([0-9]+(?: [0-9]+/[0-9]+)?)')[,2],
  inline_guilders=map_dbl(inline_guilder_raw,num),
  # Lines with both a guilder and an rd figure: check guilders / 3 = rd within one
  # stuiver (1/48 rd).
  paired_3to1_error_rd=coalesce(amount_guilders,inline_guilders)/3-amount_rd_native,
  paired_3to1_ok=if_else(is.na(paired_3to1_error_rd),NA,abs(paired_3to1_error_rd)<=1/48),
  parse_flags=coalesce(parse_flags,'no_native_amount_slot'),
  decade=if_else(is.na(year),'unknown',paste0(year%/%10*10,'s')),
  regime=case_when(is.na(year)~'unknown',year<=1794~'to_1794',year<=1805~'1795_1805',year<=1834~'1806_1834',TRUE~'after_1834'),
  hand_validated=FALSE) |> select(-t)
# Duration words for 'twee jaar' (two years), 'zes maanden' (six months).
wordnum<-c(een=1,twee=2,drie=3,vier=4,vijf=5,vyf=5,zes=6,ses=6,zeven=7,seven=7,acht=8,agt=8,negen=9,tien=10,elf=11,twaalf=12,one=1,two=2,three=3)
lines$arrears_months<-map_dbl(lines$arrears_length_text,function(x) {
  if(is.na(x)) return(NA_real_); s<-str_remove(x,'\\s*(jaar[a-z]*|maand[a-z]*|years?|months?)$'); n<-num(s)
  if(is.na(n)) n<-unname(wordnum[s]); if(!length(n)) return(NA_real_)
  n*ifelse(has(x,'jaar|year'),12,1)
})
# Refinements preserve diplomatic text and all original amount slots.
lines <- lines |> mutate(original_creditor_class=creditor_class, original_amount_rd=amount_rd)
# Diagnostic list of the largest unclear/church/company/bank creditor strings.
other_diagnosis <- lines |> filter(source=='MOOC8', original_creditor_class %in% c('unclear','church_other','company_government','lombard_bank')) |>
  group_by(regime, creditor_string=text, original_creditor_class) |>
  summarise(count=n(), amount_rd=sum_known(amount_rd), .groups='drop') |> group_by(regime) |>
  arrange(desc(amount_rd),creditor_string,.by_group=TRUE) |> mutate(rank_amount=rank(-amount_rd,ties.method='first',na.last='keep'),rank_count=rank(-count,ties.method='first')) |> ungroup() |>
  filter(rank_amount<=200 | rank_count<=200)
write_csv(other_diagnosis,file.path(out,'probate_other_class_diagnosis_v3.csv'),na='')
# Second pass for deaconry mentions. A mention is a debt only with directional wording:
# 'debet aan' (owing to), 'schuldig' (indebted), 'obligatie bij de diaconie' (bond held
# by the deaconry), '... tot mynen laste overgenomen' (debt taken over by me), or a
# liability heading. 'oud diacon', 'den diacon s:r X' (former deacon, Deacon Mr X) are
# persons, not the institution. Bequest, relief, education or burial wording is not
# credit.
lines <- lines |> mutate(
  deaconry_word=has(text,'diacon|diakon|diaken|deacon|deaken'),
  mention_category=case_when(!deaconry_word~NA_character_,
    has(text,'oud diacon|den diacon s:r|diacon der |diacon s:r') & !has(text,'diacon[ijy]|diakon[ijy]')~'other',
    has(paste(section,text),'legaat|legaten|legateer|testament.*erfgen|onderhoud|opvoeding|onderstand|aalmoes|van de diacon.*begraven|diacon.*ontvangen|diacon.*genooten|diacon.*genooden|vrij.*gee[vf]')~'bequest_relief_burial',
    credit_head(section)&!has(text,'^(aan|aen|an |deb)|debet aan')~'estate_claim_on_deaconry',
    has(text,'deb[ei]t aan|obligatie bij de diacon|diacon.*mynen laste overgenoomen')~'debt_to_deaconry',
    has(text,'^(aan|aen|an |deb)|debet aan|schuldig|schulde bij|boedel.*debet')~'debt_to_deaconry',
    liab_head(section)~'debt_to_deaconry',TRUE~'other'),
  mention_reason=case_when(is.na(mention_category)~NA_character_,mention_category=='bequest_relief_burial'~'Explicit bequest, relief, education, emancipation or burial wording',
    mention_category=='estate_claim_on_deaconry'~'Receivable heading without contrary debt wording',
    mention_category=='debt_to_deaconry'~'Explicit aan/debet/debit/schuldig, bond held by deaconry, assumed debt, or liability heading',TRUE~'No sufficient directional debt evidence; may be historical payment or a deacon as person'),
  # 'Comp. en Diaconie': a joint claim whose deaconry part cannot be priced.
  joint_deaconry_claim=deaconry_word & has(text,'comp.*diacon|diacon.*etc'),
  # accounting_summary: 'dus', 'de lasten groot' (liabilities amounting to), 'zuivere
  # overschot' (net surplus), 'afgetrokken' (deducted) and English equivalents.
  # internal_type: estate-internal items, e.g. 'kindsgedeelte'/'erfdeel' (child's or heir's
  # portion), 'gerechte helft' (spouse's lawful half under community of property),
  # legacies, funeral and administration costs.
  accounting_summary=has(text,'^(dus |deese afgetrokken|de lasten groot|leaving a balance|bij de vorige taxatie|makende te|the half|bedraagd het nette|zulks|rest[^a-z]|ofte |amount of goods)|zu[iyj]+vere? (overschot|bedragen)|afgetrokken.*nette') | has(text,'^(h en o|teld|maakt|maakende|making as|as above|aan capitale schulden|rest |reste|resteerd|blij[fv]|bly[fv]|rende|zul[xs]|sommee|somme|schulden des boedels|de lasten des boedels|waar van|balan|net |zuiver|zuyver|welke lasten|over ?zul|het zuyver)|als boven|^(?:[\\u0192]|rd[.:s ]*|f )[0-9 :.,/-]+$') | has(text,'^(dewelke afgetrokken|over zulx|overzulx|oversulx|waarvan|resteer|all[0-9]|ofte[0-9]|sulx|sulks|baten des|baaten des|het rendement|het zuijver|het zuiver|invoegen|te zamen|te samen|komt|dus het|de zuivere|de suyvere|in welk|waarin teegen)|zu[yij]+ver.*(te voor|rende|staat)|suyvre staat|^\\[somma\\]|^somma|^totaal|^summa'),
  internal_type=case_when(has(paste(section,text),'kind[sz]?\\s*gedeelt|erfdeel|erfport|erffen|erfen|inherit|filiaal|moederl|vaderl|vaders bew|moeders bew|gere[chgt]+te hel[fv]|geregte hel|nett balance|gemeenschap van goederen|kinds gedeelte|erfgenamen|aan haare kinderen|aan de.*nagelatene kinderen|half.*children|voor.*helfte|vadersbew|moedersbew|kinderen.*bew|minor children.*marriage|(?:major |minor )?children of the (?:deceased|survivor)|aan hare kinderen voor de portie|voor de.*kinderen|wederhelft.*verdeeld')~'inheritance_or_marital_portion',
    has(paste(section,text),'legaat|legaten|legateer|bequest|bequeath')~'legacy',
    has(text,'begra|begr[ae]f|burial|funeral')~'funeral',
    has(text,'administrat.*kost|boedel.*kost|redder.*loon|executeur.*loon|taxatie.*kost|tauxatie.*kost|salaris|salaries|wages|\\bloon|arbeidsloon|dienstloon')~'administration_or_wages',TRUE~NA_character_),
  creditor_label=str_trim(str_split_fixed(coalesce(cells_text,text),'\\|',2)[,1]),
  # Second-pass creditor class, first match wins. 'obligatie ... ten lasten van X' with a
  # named third party is a bond owed TO the estate (receivable), not a liability.
  creditor_class=case_when(deaconry_word & mention_category=='bequest_relief_burial' & internal_type=='legacy'~'estate_internal_noncredit',
    has(text,'^(?:rd[.:s ]*|[\\u0192]|[£]|f )+$')~'excluded_currency_header',
    deaconry_word & mention_category!='debt_to_deaconry'~'excluded_deaconry_mention',
    accounting_summary~'excluded_accounting_summary',
    has(text,'^(een |eene |ses |[0-9]+ )(hu[iyj]+s|plat hu|plaats|plaets)|^schult in de boedel')~'excluded_asset_or_receivable',
    str_detect(text,'private bond due by|(?:obligatie|schultbekentenis|schep: kennis|schepenen ?kennis|custing).{0,70}ten lasten (?:van )?(?!de overledene|den overledene)[A-Z]')~'excluded_receivable',!is.na(internal_type)~'estate_internal_noncredit',
    deaconry_word~'deaconry_unassigned',
    has(text,'wees[kc]amer|weesmeest|orphan chamber')~'orphan_chamber',
    has(text,'lombard|bank van lee?ning|bankkennis|discount bank|discont|discant|diskont')~'lombard_discount_bank',
    has(text,'comp[.:]|compagn|company|gouvernement|government|fiscus|fiskaal|fiscaal|taxes|belasting|lands kas|lands cassa|landsgeld|recognitie')~'company_government',
    has(text,'kerkenraad|kerkeraad|luther|luters|kerk|church')~'church_other',
    str_detect(text,'(?:aan|aen|to) (?:den? |the |he[e]*r |burger |sieur |mr[.:]? |mejuffrouw |d. E: )*[A-Z][a-z]')~'private_individual',
    str_detect(text,'(?:aan|aen|to) (?:[a-z:]+ ){0,6}[A-Z][A-Za-z:]*[ :.]')~'private_individual',
    has(text,'aan (diverse|verschyde|verschillende|verscheide) per[sz]o')~'private_individual',
    str_detect(text,'(?:aan|aen|to) .{0,80}[A-Z][a-zA-Z:]+ .{0,12}[A-Z][a-z]')~'private_individual',
    str_detect(creditor_label,'^(?:[a-z0-9]+[).] ?)?(?:[A-Z][A-Za-z:]+[ .]+){1,5}[A-Z][a-z]+') & !has(creditor_label,'^(een|het|den|de |nota|nb |in |op |van |voor|aan cap|nog|aldus|deze|des |item|uit |over|memorie)')~'private_individual',
    has(text,'widow|weed:|weduwe|wed:|w:w|heirs of|erven van|erfgenamen van|boedel van|boedel wijlen|estate of|messrs|firma|koopman')~'private_individual',TRUE~'unclear'),
  excluded_non_debt=str_starts(creditor_class,'excluded_'),
  credit_proper=credit_proper & !excluded_non_debt & is.na(internal_type))
# Congregation from a place name: Stellenbosch, Drakenstein, other named congregations,
# or the Cape ('Kaap', 'Cabo', 'Tafelvallei').
place_class <- function(x) case_when(has(x,'stell[e]?n?bos')~'deaconry_stellenbosch',has(x,'drak|dra[ae]ken|drastein')~'deaconry_drakenstein',
  has(x,'luther|luters|swartland|swellendam|waveren|tulbag|lengerich|paarl')~'deaconry_other_named',
  has(x,'kaap|caap|ca[ae]b|cabo|cape town|tafelval')~'deaconry_cape_town',TRUE~NA_character_)
# Inventories hand-referenced from the loan register are Cape Town deaconry debtors:
# the register is the Cape Town deaconry's own.
hand_places <- readxl::read_excel(file.path(root,'Loans.xlsx'),sheet='Loans to Individuals (Alph.)',.name_repair='unique')
hand_refs <- unlist(str_extract_all(str_to_upper(coalesce(hand_places$`MOOC 8`,'')),'MOOC\\s*8\\s*[/ ]\\s*[0-9]+\\s*[. /]\\s*[0-9]+[A-Z]?'))
lines <- lines |> mutate(line_place=place_class(text),document_place=place_class(inventory_place),
  congregation_basis=case_when(!deaconry_word~NA_character_,!is.na(line_place)~'explicit_line_place',!is.na(document_place)~'inventory_place',document_id %in% aliases$document_id[aliases$archive_key %in% refkey(hand_refs)]~'accepted_Cape_Town_register_link',TRUE~'unassigned'),
  creditor_class=if_else(creditor_class=='deaconry_unassigned',coalesce(line_place,document_place,if_else(document_id %in% aliases$document_id[aliases$archive_key %in% refkey(hand_refs)],'deaconry_cape_town',NA_character_),'deaconry_unassigned'),creditor_class))
# Explicit distribution introductions carry only to enumerated beneficiary rows.
lines <- lines |> arrange(document_id,line_order) |> group_by(document_id) |>
  mutate(distribution_anchor=case_when(has(text,'kinderen.*(erffen|erfdeel)|verdeeling.*boedel|voor vaderlyke erffenisse')~line_order,
    liab_head(text)&nchar(text)<100~0,TRUE~NA_real_)) |> fill(distribution_anchor) |>
  mutate(distribution_continuation=coalesce(distribution_anchor>0 & line_order-distribution_anchor<=20 & has(text,'^[a-z0-9]+[)]'),FALSE),
    creditor_class=if_else(distribution_continuation,'estate_internal_noncredit',creditor_class),
    internal_type=if_else(distribution_continuation,'inheritance_distribution_continuation',internal_type),
    creditor_class_before_continuation=creditor_class,
    continuation_of_line=if_else(creditor_class=='unclear' & has(text,'^(met |almede met |en |mitsgaders ).*(renten|intrest|interest)') &
      line_order-lag(line_order)<=3 & !lag(excluded_non_debt) & lag(creditor_class)!='unclear',lag(line_id),NA_character_),
    creditor_class=if_else(!is.na(continuation_of_line),lag(creditor_class),creditor_class),
    congregation_basis=if_else(!is.na(continuation_of_line)&str_starts(creditor_class,'deaconry_'),paste0('continuation_of_',lag(congregation_basis)),congregation_basis)) |> ungroup()
# Safe fallback uses explicit currency only. Multiple native slots remain withheld.
# parse_fallback(): inline amount when no native slot was parsed. Accepts one explicit
# currency figure that ends the clause ('aan de Diaconie alhier f682:10'). A fused pair
# such as 'Diaconij1000333:16' (f1000 printed against rd 333:16) is accepted only when
# guilders / 3 equals the rd figure exactly. Rates ('ieder', 'per annum'), several
# figures, or long bare integers are withheld.
parse_fallback <- function(txt) {
  # The multi-creditor Van Brakel paragraph has a distinct deaconry clause.
  scoped<-str_extract(txt,'(?:aan|aen) de Diacon[^,]*(?:, over[^,]*)?')
  if(!is.na(scoped) && has(scoped,'[0-9]')) txt<-scoped
  # A unit rate, per-beneficiary allocation or amount embedded in a settlement
  # narrative is not a line total. Require the amount to terminate the clause.
  if(has(txt,'\\beach\\b|\\bieder\\b|maands|per month|per annum|p:s|per stuk') ||
     !str_detect(str_trim(txt),'[0-9-]$'))
    return(tibble(fallback_rd=NA_real_,fallback_flag='inline_rate_allocation_or_narrative_withheld'))
  token<-'((?:[0-9]{1,3}(?:[ ,][0-9]{3})+|[0-9]+)(?::[0-9-]+){0,2}(?: [0-9]+/[0-9]+)?)'
  currency<-'(?:\u0192|\u00c6\u2019|\\bf\\s*|[Rr][DdXx][.:]*[sS]?[.:]*\\s*)'
  if(str_count(txt,paste0(currency,'[0-9]'))>1 || has(txt,'[0-9]\\s*(schel|sch:|stuiv)'))
    return(tibble(fallback_rd=NA_real_,fallback_flag='multiple_inline_values_or_named_minor_units_withheld'))
  m<-str_match(txt,paste0('(?:\u0192|\u00c6\u2019|\\bf\\s*)',token))
  r<-str_match(txt,paste0('(?:[Rr][DdXx][.:]*[sS]?[.:]*\\s*)',token))
  raw<-m[1,2]; fam<-'guilder'; if(is.na(raw)){raw<-r[1,2];fam<-'rd'}
  raw<-str_replace_all(raw,'(?<=[0-9])[ ,](?=[0-9]{3}(?:$|:))','')
  if(is.na(raw)) {raw<-str_extract(txt,'[0-9]{5,}:[0-9]+$');fam<-'paired_only'}
  flag<-'no_safe_currency_amount'; value<-NA_real_
  if(!is.na(raw)) {
    parts<-str_match(raw,'^([0-9]{5,}):([0-9]+)$')
    if(!is.na(parts[1,1])) {
      digits<-parts[1,2]; candidates<-map_dbl(seq_len(nchar(digits)-1),function(k){
        g<-as.numeric(substr(digits,1,k)); rr<-money(paste0(substr(digits,k+1,nchar(digits)),':',parts[1,3]),'rd')
        if(!is.na(rr)&&abs(g/3-rr)<1e-8) rr else NA_real_})
      candidates<-unique(na.omit(candidates)); if(length(candidates)==1){value<-candidates;flag<-'fused_pair_verified_3to1'} else flag<-'ambiguous_fused_pair_withheld'
    } else if(str_detect(raw,'^[0-9]{5,}(?::|$)')) flag<-'long_inline_integer_requires_review'
    else if(fam!='paired_only') {value<-money(raw,fam)/ifelse(fam=='guilder',3,1);flag<-'explicit_inline_currency'}
  }
  tibble(fallback_rd=value,fallback_flag=flag)
}
fallback<-tibble(fallback_rd=rep(NA_real_,nrow(lines)),fallback_flag='native_slot_preferred_or_withheld')
fallback_rows<-which(is.na(lines$amount_rd)&is.na(lines$raw_amounts))
fallback[fallback_rows,]<-map_dfr(lines$text[fallback_rows],parse_fallback)
stopifnot(abs(parse_fallback('aan de Diaconie alhier \u0192682:10')$fallback_rd-682.5/3)<1e-8,
  abs(parse_fallback('aan de Diaconij1000333:16')$fallback_rd-1000/3)<1e-8,
  is.na(parse_fallback('aan de Diaconij1000334:16')$fallback_rd),
  is.na(parse_fallback('aan de Diaconie500')$fallback_rd),
  is.na(parse_fallback('aan de Diaconie drie jaar veragterde intrest \u019254354:--:--')$fallback_rd))
lines<-bind_cols(lines,fallback) |> mutate(amount_rd=if_else(is.na(amount_rd)&is.na(raw_amounts)&!has(parse_flags,'multiple_or_shared|sterling'),fallback_rd,amount_rd),
  amount_basis=if_else(is.na(original_amount_rd)&!is.na(amount_rd),fallback_flag,amount_basis),
  parse_flags=paste(parse_flags,fallback_flag,sep=';'),
  amount_rd=if_else(joint_deaconry_claim,NA_real_,amount_rd),
  parse_flags=if_else(joint_deaconry_claim,paste0(parse_flags,';joint_creditors_amount_unattributable'),parse_flags))
unparsed<-bind_rows(lines |> filter(is.na(original_amount_rd)) |> mutate(stage='before_inline_recovery'),lines |> filter(is.na(amount_rd)) |> mutate(stage='after')) |>
  mutate(pattern=case_when(joint_deaconry_claim~'joint_creditors_unattributable',has(parse_flags,'multiple_or_shared')~'multiple_or_shared_native_slots',
    has(raw_amounts,':[0-9-]+:')~'three_or_more_currency_components',has(parse_flags,'sterling')~'sterling_not_converted',
    has(text,'[0-9]{5,}:[0-9]')~'potential_fused_amounts',!has(text,'[0-9]')~'no_numeric_amount_in_text',
    !is.na(fallback_rd)~'explicit_inline_currency_recovered',has(text,'[0-9][0-9 :/-]*$')~'trailing_number_currency_or_role_unresolved',TRUE~'narrative_or_other')) |>
  group_by(stage,regime,pattern) |> summarise(count=n(),examples=paste(head(text,5),collapse=' || '),.groups='drop')
write_csv(unparsed,file.path(out,'probate_unparsed_diagnosis_v3.csv'),na='')
# debt_type after the second pass; creditor_identity is the creditor name stripped of
# 'aan/aen' and of trailing 'volgens/wegens/over/voor' (according to, because of).
lines <- lines |> mutate(original_debt_type=debt_type,
  credit_proper=credit_proper & !excluded_non_debt & creditor_class!='estate_internal_noncredit',
  debt_type=case_when(excluded_non_debt~'excluded_non_debt',!is.na(internal_type)~internal_type,credit_proper~'credit_proper',TRUE~'unspecified_debt'),
  creditor_identity=norm(str_remove(str_remove(creditor_label,'^.*?(?:aan|aen|to) '),'(?:[0-9]|\\bvolgens\\b|\\bwegens\\b|\\bover\\b|\\bvoor\\b|\\baccording\\b|\\bby a\\b).*$'))) |>
  group_by(document_id) |> mutate(creditor_identity=if_else(!is.na(continuation_of_line),lag(creditor_identity),creditor_identity)) |> ungroup()
# Every deaconry mention in a canonical MOOC8 document must still be present.
stopifnot(all((l0 |> filter(document_id %in% d$document_id,has(text,'diacon|diakon|diaken|deacon|deaken')))$line_id %in% lines$line_id))
# Post-verification rules. No assessment CSV is used to set classifications.
# fee_pattern: church and burial fees: 'kerkengerecht/kerkregt' (church dues),
# 'aanspreker' (funeral announcer), 'doodkist' (coffin), 'graft' (grave).
fee_pattern <- 'kerk(en|e)? ?ge?re[cg]?h?t|kerkengerecht|kerken regte|kerkregt|kerkgeregt|aanspreeker|begraf|begrav|doodkist|dood.?kle|baar en|huur graft|coffin|burial|funeral'
interest_pattern <- 'int[e]?r[e]?s[st]+|interes|renten'
# Resolve ties where canonical spouse metadata is empty but the inventory's
# opening paragraph names the spouse. Require at least three name tokens.
intro_matches<-map_dfr(seq_len(nrow(sd)),function(k) {
  z<-d |> filter(!is.na(year),!is.na(sd$year[k]),abs(year-sd$year[k])<=1)
  aa<-person_tokens(paste(sd$deceased_names[k],sd$spouse_names[k]));aa<-aa[nchar(aa)>=4]
  if(!nrow(z)||length(aa)<3) return(tibble())
  z$score<-map_int(paste(z$deceased_names,z$spouse_names,str_sub(z$document_text_diplomatic,1,1500)),function(b) {
    bb<-person_tokens(b);sum(vapply(aa,function(w) any(adist(w,bb)<=ifelse(nchar(w)>=6,1,0)),logical(1))) })
  z<-z |> filter(score>=3)
  if(!nrow(z)) return(tibble())
  clause_tokens<-person_tokens(paste(tail(sl$text[sl$record_id==sd$document_id[k]],35),collapse=' '))
  clause_tokens<-clause_tokens[nchar(clause_tokens)>=5]
  z$clause_overlap<-map_dbl(z$document_text_diplomatic,~if(length(clause_tokens)) mean(clause_tokens %in% person_tokens(.x)) else 0)
  z<-z |> arrange(desc(score),desc(clause_overlap))
  if(nrow(z)>1&&z$score[1]==z$score[2]&&z$clause_overlap[1]==z$clause_overlap[2]) return(tibble())
  tibble(record_id=sd$document_id[k],matched_document_id=z$document_id[1],matched_reference=z$archive_ref_raw[1],
    subject=sd$deceased_names[k],spouse=sd$spouse_names[k],year=sd$year[k],matching_tokens=z$score[1])
})
# Short two-token subjects and undated copies cannot use the three-token
# spouse/intro rule. Require every subject token and a unique MOOC8 candidate;
# dated copies still require a one-year match. No volume reference is an identity.
subject_tokens<-map(d$deceased_names,person_tokens)
subject_matches<-map_dfr(which(!sd$document_id %in% intro_matches$record_id),function(k) {
  aa<-person_tokens(sd$deceased_names[k]);aa<-aa[nchar(aa)>=3]
  if(length(aa)<2 || !any(nchar(aa)>=5)) return(tibble())
  eligible<-which(is.na(sd$year[k]) | (!is.na(d$year) & abs(d$year-sd$year[k])<=1))
  hit<-eligible[vapply(subject_tokens[eligible],function(bb) all(vapply(aa,function(w)
    any(adist(w,bb)<=ifelse(nchar(w)>=6,1,0)),logical(1))),logical(1))]
  if(length(hit)!=1) return(tibble())
  j<-hit[1]
  tibble(record_id=sd$document_id[k],matched_document_id=d$document_id[j],matched_reference=d$archive_ref_raw[j],
    subject=sd$deceased_names[k],spouse=sd$spouse_names[k],year=sd$year[k],matching_tokens=length(aa))
})
intro_matches<-bind_rows(intro_matches,subject_matches)
st_matches<-bind_rows(st_matches,intro_matches) |> distinct(record_id,.keep_all=TRUE)
write_csv(st_matches,file.path(out,'probate_compilation_matches_v3.csv'))
# Drop compilation copies matched to a MOOC8 original by either rule above.
lines<-lines |> filter(!document_id %in% intro_matches$record_id)
docs<-docs |> filter(!document_id %in% intro_matches$record_id)
# Legacy blocks: lines within 35 lines after 'bij wege van legaat' (by way of legacy)
# are estate-internal; 'lasten des boedels' (charges on the estate) ends the block.
# closing_context: after the signature formula ('aldus', 'actum', 'als getuigen').
legacy_context<-l0 |> group_by(document_id) |> mutate(legacy_anchor=case_when(
  has(text,'bij wege van legaat|legaa?ten.*vermaakt|testament.*legaten|legaten.*besproken')~line_order,
  has(text,'lasten des boedels|schulden des boedels')~0,TRUE~NA_real_),
  closing_context=case_when(has(text,'^(aldus|actum|dus gedaan|as witnesses|en getu|als getu|was gete|/:was gete|did hebbe|dit is hit gene)|eijgen handig onderteeken')~TRUE,
    liab_head(text)&nchar(text)<100~FALSE,TRUE~NA)) |> fill(legacy_anchor,closing_context) |> ungroup() |>
  transmute(line_id,closing_context,legacy_context=coalesce(legacy_anchor>0 & line_order-legacy_anchor<=35,FALSE))
lines<-lines |> left_join(legacy_context,by='line_id')
lines<-lines |> arrange(document_id,line_order) |> group_by(document_id) |>
  mutate(classification_context=if_else(deaconry_word & is.na(amount_rd) & (source=='Stellenbosch_nonduplicate'|has(text,'als volgt')),
    paste(text,lead(text),lead(text,2),lead(text,3)),paste(section,text))) |> ungroup()
# ------------------------------------------------------------------------------
# 4. Revised creditor rules (post-verification), first match wins
# ------------------------------------------------------------------------------
# Each rule encodes the authors' reading of recurring inventory wording, e.g.
# 'vervallen uit hoofde', 'komen te cesseeren' (lapsed, cancelled), 'uitstaande gelt'
# (money outstanding: an asset), 'secretaris/bode der weeskamer' (an Orphan Chamber
# official as private creditor), 'van Niekerk' (a surname, not a church), unpaid
# wages ('arbeidsloon', 'dienstloon') as private credit.
lines <- lines |> mutate(amount_rd_before_revision=amount_rd,creditor_class_before_revision=creditor_class,
  section_exclusion=has(classification_context,'legaat|legaten|lega[at]+en|legateerd|testamentair|vermaakt|bemaakt|bequest|bequeath') | has(classification_context,fee_pattern) | coalesce(legacy_context,FALSE),
  creditor_class=case_when(
    has(text,'^(den |de |het )?(somma|summa|totaal|som der|som van)')~'excluded_accounting_summary',
    coalesce(closing_context,FALSE)&!deaconry_word&!has(text,'^(a[ae]n|to |vold|met |afgelost)|oblig|kennis|intrest|renten')~'excluded_closing_or_summary',
    section_exclusion~'estate_internal_noncredit',
    has(text,'^(als gecomm|as witnesses|did hebbe|dit is hit gene|vergadering den|cabo de goede hoop den|zou dus te verdeelen|nihil$)|eijgen handig onderteeken|[0-9]+ jaar$')~'excluded_closing_or_summary',
    has(text,'^uitstaande gelt|^van .*wegens restant cooppenn|^een schepen kennis tot lasten')~'excluded_asset_or_receivable',
    has(text,'aan de .*kinderen.*overleedene|ter wees[kc]amer beweezen|^is de he[l]?ft|voorm.*slaaf.*declaratie')~'estate_internal_noncredit',
    has(text,'vervallen uit hoovde|komen te cesseeren|bestaat niet meer|vernietigd')~'excluded_cancelled',
    has(text,'^(aldus|thus |en getu|als getu|/:was gete|was gete|gedaan|actum|signed|ten overstaan|pro memorie|werdende voorts|the said|lyst van|in my presence|we the undersigned|ik onderget|ter weeskamer|word door)|dit.*(merk|handteeken)|agent to the orphan chamber|\\[secret:s van de wees|nett? balance|gerechte helfte|geregte helfte')~'excluded_closing_or_summary',
    has(text,'^(een |eene |[0-9]+ |twaalf |ses |twee |drie ).*(kast|stoel|paard|beest|schaap|kist|goude haak)|debet aan de[sz]en boedel|aan de[ezs]+en boedel schuldig|ten lasten.*comp.*te goed')~'excluded_asset_or_receivable',
    has(text,'(secretaris|bode) der wees|notaris') & creditor_class=='orphan_chamber'~'private_individual',
    creditor_class=='orphan_chamber' & has(text,'bewijs|bewys|erfport|erfdeel|erffenis|wegens mijn kind|onkosten der commissie')~'estate_internal_noncredit',
    creditor_class=='lombard_discount_bank' & !has(text,'bank|discont|discount|discant')~'private_individual',
    creditor_class=='church_other' & has(text,'niekerk|nieuwkerk|nukerk|nieukerk|kerkhof|kerkhoven') & !has(text,'gemeente|kerk van|kerk alhier|gereformeerde kerk|the church')~'private_individual',
    creditor_class=='company_government' & has(text,'accompany|^to [a-z ]+, district')~'private_individual',
    creditor_class=='estate_internal_noncredit' & !section_exclusion & has(text,'aan .*wed.*over van|woonagtig onder')~'private_individual',
    creditor_class=='estate_internal_noncredit' & !section_exclusion & has(text,'arbeidsloon|dienstloon|wages|\\bloon|helfte.*ree?kening courant') & !has(text,'executeur|redder|administrat|debet aan de[sz]en boedel')~'private_individual',
    creditor_class=='unclear' & has(text,'aan juffrouw|paruykemaaker|particulire schulde|^voldaan.*obligatie|^vold:n |^wegens.*genezen')~'private_individual',TRUE~creditor_class),
  administrative_passthrough=FALSE,
  creditor_class=if_else(administrative_passthrough,'administrative_passthrough',creditor_class),
  excluded_non_debt=str_starts(creditor_class,'excluded_'),
  deaconry_word=has(text,'diacon|diakon|diaken|deacon|deaken'),
  # Final deaconry assignment. Congregation: place named in the line; else Cape Town if
  # the estate predates 1686 (before the Stellenbosch congregation existed) or is
  # hand-linked from the register; else Cape Town if 'deser plaats' (of this place)
  # appears with 'weeskamer deser plaats' in the same estate, or the inventory place is
  # the Cape; else unassigned.
  creditor_class=if_else(deaconry_word & !excluded_non_debt & !section_exclusion &
    !has(text,'oud diacon|den diacon s:r|diacon der |diacon s:r') & !credit_head(section) &
    (has(paste(section,text),'schuldig|schulde|debet|lasten|^aan |^aen |voor een jaar.*intres') | mention_category=='debt_to_deaconry'),
    coalesce(place_class(text),if_else(year<1686 | document_id %in% aliases$document_id[aliases$archive_key %in% refkey(hand_refs)],'deaconry_cape_town',NA_character_),
      if_else(has(text,'de[sz]+er? plaats') & document_id %in% lines$document_id[has(lines$text,'wees[kc]amer de[sz]+er? plaats')],'deaconry_cape_town',NA_character_),
      if_else(place_class(inventory_place)=='deaconry_cape_town','deaconry_cape_town',NA_character_),'deaconry_unassigned'),creditor_class))
# Repeated equal beneficiary portions need a distribution context, not merely
# coincidentally equal loan amounts. Wages and partnership balances remain credit.
# Three or more equal amounts of at least 100 rd in an estate with heirs or children
# are treated as heirs' portions unless the line has loan words.
equal_portions<-lines |> filter(creditor_class %in% c('private_individual','unclear'),!is.na(amount_rd),amount_rd>=100,
  document_id %in% l0$document_id[has(l0$text,'erfgenaam|erfgenamen|kinderen')]) |>
  count(document_id,amount_rd) |> filter(n>=3) |> transmute(document_id,amount_rd,equal_portion=TRUE)
lines<-lines |> left_join(equal_portions,by=c('document_id','amount_rd')) |>
  mutate(creditor_class=if_else(coalesce(equal_portion,FALSE)&!has(text,'oblig|kennis|geleen|capitaal|intrest|renten|rekening|wages|loon'),
    'estate_internal_noncredit',creditor_class))
# LIMITATION: sterling is converted at 13.6 rd per pound, the rate implied by one
# inventory (MOOC8/74.7). Share ranges are reported with and without these lines.
# Currency provenance and sterling conversion: MOOC8/74.7 implies approximately 13.6 rd/GBP.
sterling <- a |> filter(currency_family=='pound') |> group_by(source_line_id) |>
  summarise(amount_sterling={v<-unique(na.omit(map2_dbl(raw_components,currency_family,money)));if(length(v)==1) v else NA_real_},.groups='drop')
# Test the nominal pound slot as rixdollars BEFORE using any sterling conversion.
# A guilder/rd pair identifies the column convention for its whole source table.
paired_candidates <- a |> filter(currency_family=='pound') |>
  mutate(candidate_rd=map_dbl(raw_components,~money(.x,'rd'))) |>
  group_by(source_line_id) |> summarise(candidate_rd=if(n_distinct(candidate_rd,na.rm=TRUE)==1) first(na.omit(candidate_rd)) else NA_real_,.groups='drop')
paired_tables <- lines |> left_join(paired_candidates,by=c('line_id'='source_line_id')) |>
  filter(!is.na(source_table_id),abs(coalesce(amount_guilders,inline_guilders)/3-candidate_rd)<=1/48) |> pull(source_table_id) |> unique()
lines <- lines |> left_join(paired_candidates,by=c('line_id'='source_line_id')) |>
  mutate(pound_slot_is_rd=source_table_id %in% paired_tables & !is.na(candidate_rd),
    amount_rd=if_else(pound_slot_is_rd,candidate_rd,amount_rd),
    amount_rd_native=if_else(pound_slot_is_rd,candidate_rd,amount_rd_native),
    amount_basis=if_else(pound_slot_is_rd,'3to1_pair_identifies_rd_column_before_sterling',amount_basis))
lines<-lines |> left_join(sterling,by=c('line_id'='source_line_id')) |> mutate(
  unit=case_when(!is.na(amount_rd_native)~'rd',!is.na(amount_guilders)|!is.na(inline_guilders)~'guilder',!is.na(amount_sterling)~'sterling',TRUE~NA_character_),
  sterling_converted=is.na(amount_rd)&!is.na(amount_sterling),sterling_rd_rate=if_else(sterling_converted,13.6,NA_real_),
  unit=if_else(sterling_converted,'sterling',unit),
  amount_rd=coalesce(amount_rd,amount_sterling*13.6),
  parse_flags=str_replace(parse_flags,'sterling_not_converted',if_else(sterling_converted,'sterling_converted_13.6_rd_per_GBP','sterling_dual_rd_preferred_or_unparsed')))
# Recover explicit inline currency and simple native slots; first of two same-currency
# columns is interest, second a running total, for deaconry or interest lines.
# Recover amounts for deaconry and interest lines with withheld multiple slots: the
# first slot is taken as the amount, a last slot as a running total.
recovery_ids<-lines$line_id[(str_starts(lines$creditor_class,'deaconry_')|has(lines$text,interest_pattern)) &
  (is.na(lines$amount_rd)|has(lines$parse_flags,'multiple_or_shared'))]
slot_recovery <- a |> filter(source_line_id %in% recovery_ids) |> mutate(parsed_native=map2_dbl(raw_components,currency_family,money)) |>
  filter(!is.na(parsed_native),currency_family %in% c('rd','guilder')) |> group_by(source_line_id) |>
  summarise(slot_values=paste(parsed_native,collapse='|'),slot_unit=first(currency_family),
    first_slot=first(parsed_native)/if_else(first(currency_family)=='guilder',3,1),
    running_total=if(n()>1) last(parsed_native)/if_else(last(currency_family)=='guilder',3,1) else NA_real_,.groups='drop')
lines<-lines |> left_join(slot_recovery,by=c('line_id'='source_line_id')) |>
  mutate(amount_rd=coalesce(amount_rd,inline_guilders/3,if_else(str_starts(creditor_class,'deaconry_')|has(text,interest_pattern),first_slot,NA_real_)),
    unit=coalesce(unit,slot_unit),amount_basis=if_else(sterling_converted,'sterling_times_13.6',amount_basis)) |>
  arrange(document_id,line_order)
# Carry creditor only across adjacent continuation rows, not into a new named claim.
lines$heading_over_currency<-FALSE
# Three passes let a creditor propagate along up to three successive interest
# continuation rows ('met de renten', 'almede', 'en' = with the interest, also, and).
for (pass in 1:3) {
  lines<-lines |> mutate(same_previous=coalesce(document_id==lag(document_id),FALSE),
    is_interest_continuation=same_previous & has(text,interest_pattern)&
      ((!deaconry_word & has(text,'^(met |nevens |afgelostmet |zijnde den int|waarvan de int|waarvan de rent|almede |en |mitsgaders |op int|verloop|daar|desel|een |[0-9]|voor .*int|aen vervallen|a[ae]n verlo|a[ae]n int|tegens |alles behalven|renten|intrest)')) |
        (deaconry_word & str_starts(lag(creditor_class,default=''),'deaconry_') &
          (is.na(place_class(text))|place_class(text)==lag(creditor_class)) & !has(text,'capit|cap:l|scheep|oblig'))) &
    !has(text,'^(aan|aen|to) .*(heer|wed|wees|bank|comp)') &
    !has(text,'^een obligatie|^een schepen|^van |capit|cap:l|scheep|oblig') & line_order-lag(line_order)<=3,
    is_heading_continuation=FALSE,is_ditto_continuation=FALSE,is_security_continuation=FALSE,
    inherit=coalesce((is_interest_continuation|is_heading_continuation|is_ditto_continuation|is_security_continuation) &
      !lag(excluded_non_debt,default=TRUE) & !lag(creditor_class,default='unclear') %in% c('unclear','estate_internal_noncredit'),FALSE),
    continuation_of_line=if_else(inherit,coalesce(lag(continuation_of_line),lag(line_id)),continuation_of_line),
    creditor_class=if_else(inherit,if_else(is_ditto_continuation,'deaconry_drakenstein',lag(creditor_class)),creditor_class),
    creditor_identity=if_else(inherit,lag(creditor_identity),creditor_identity),
    unit=if_else(inherit,coalesce(unit,lag(unit)),unit),
    amount_rd=if_else(inherit & !is.na(running_total),first_slot,amount_rd))
}
# Heading-plus-next-line and explicit compilation amounts inherit the column unit.
lines<-lines |> mutate(
  trailing_raw=str_extract(text,'[0-9]+(?::[0-9-]+){0,2}\\s*$'),
  unit_inferred_from_compilation=source=='Stellenbosch_nonduplicate' & str_starts(creditor_class,'deaconry_') & is.na(unit) & has(text,'op intrest|dito'),
  unit=if_else(source=='Stellenbosch_nonduplicate' & str_starts(creditor_class,'deaconry_') & is.na(unit) & has(text,'op intrest|dito'),'guilder',unit),
  amount_rd=if_else((!is.na(continuation_of_line)|source=='Stellenbosch_nonduplicate')&is.na(amount_rd)&!is.na(unit)&
    !has(text,'[sz]eedert|[sz]edert|sedert|tot.*[0-9]{4}|voldaan.*[0-9]{4}'),
    map2_dbl(trailing_raw,unit,money)/if_else(unit=='guilder',3,1),amount_rd),
  amount_rd=if_else(joint_deaconry_claim,NA_real_,amount_rd),
  amount_basis=case_when(unit_inferred_from_compilation~'compilation_ditto_guilder_context_inferred',
    is.na(amount_rd_before_revision)&!is.na(amount_rd)~'recovered_native_inline_or_continuation',TRUE~amount_basis))
# Recover separated numeric cells using actual table currency evidence. In a
# rd/gl dual header, an empty rd cell and populated final gl cell mean guilders.
needed_tables<-unique(lines$source_table_id[is.na(lines$amount_rd)&(lines$deaconry_word|!is.na(lines$continuation_of_line))])
table_units<-native_all |> filter(table_id %in% needed_tables,currency_family %in% c('rd','guilder')) |>
  group_by(source_table_id=table_id) |> summarise(native_table_unit=if(n_distinct(currency_family)==1) first(currency_family) else NA_character_,.groups='drop')
table_text<-l0 |> filter(source_table_id %in% needed_tables) |> group_by(source_table_id) |>
  summarise(dual_header=any(nchar(text)<40 & has(text,'rd.*gl[.:]')),
    guilder_marker=any(has(text,'\u0192\\s*[0-9]|^\u0192$|^gl[.:]$')), .groups='drop') |>
  left_join(table_units,by='source_table_id')
lines<-lines |> left_join(table_text,by='source_table_id')
cell_recovery<-function(cells_text,native_table_unit,dual_header,guilder_marker) {
  cells<-cells_text;table_unit<-native_table_unit;dual<-dual_header
  if(is.na(cells)) return(NA_real_)
  cc<-str_trim(str_split(cells,'\\|')[[1]]);ii<-which(str_detect(cc,'^[0-9]+(?::[0-9-]+){0,2}$'))
  if(length(ii)!=1) return(NA_real_)
  fam<-if(isTRUE(dual) && ii==length(cc) && length(cc)>=3 && cc[length(cc)-1]=='') 'guilder' else table_unit
  if(is.na(fam)&&isTRUE(guilder_marker)) fam<-'guilder'
  if(is.na(fam)) return(NA_real_)
  money(cc[ii],fam)/ifelse(fam=='guilder',3,1)
}
cell_values<-rep(NA_real_,nrow(lines));cell_ix<-which(is.na(lines$amount_rd)&(lines$deaconry_word|!is.na(lines$continuation_of_line)))
cell_values[cell_ix]<-pmap_dbl(lines[cell_ix,c('cells_text','native_table_unit','dual_header','guilder_marker')],cell_recovery)
lines<-lines |> mutate(amount_rd=coalesce(amount_rd,cell_values),
  unit=if_else(!is.na(cell_values),if_else(coalesce(dual_header,FALSE),'guilder',coalesce(native_table_unit,'guilder')),unit),
  amount_basis=if_else(!is.na(cell_values),'numeric_cell_with_table_currency_evidence',amount_basis))
# Spelled-out sums are parsed only inside an explicit monetary clause.
# dutch_number(): spelled-out numbers, e.g. 'drie duizend vijf honderd' = 3500.
dutch_number<-function(x) {
  if(is.na(x)) return(NA_real_)
  dict<-c(een=1,twee=2,drie=3,vier=4,vijf=5,vyf=5,zes=6,ses=6,zeven=7,seven=7,agt=8,acht=8,negen=9,
    tien=10,thien=10,elf=11,twaalf=12,twintig=20,dertig=30,veertig=40,vijftig=50,vyftig=50,zestig=60,sestig=60,
    zeeven=7,zeventig=70,seventig=70,tachtig=80,tagtig=80,negentig=90,neegentig=90,honderd=100,hondert=100,duizend=1000,duijsend=1000,duijzend=1000,duysent=1000,duijsent=1000)
  w<-str_split(norm(x),'[^a-z]+')[[1]]; w<-w[!w %in% c('','en','eene')]
  if(!length(w)||any(!w %in% names(dict))) return(NA_real_)
  total<-0;part<-0
  for(v in unname(dict[w])) {if(v==100) part<-max(1,part)*100 else if(v==1000) {total<-total+max(1,part)*1000;part<-0} else part<-part+v}
  total+part
}
# 'de somme van ... guldens' (the sum of ... guilders), spelled out; divided by 3.
lines<-lines |> mutate(spelled_guilder_clause=str_match(norm(text),'(?:summe|somme|somma|soma) van ([a-z ]{2,90}?) guldens')[,2],
  spelled_guilders=map_dbl(spelled_guilder_clause,dutch_number),
  amount_rd=coalesce(amount_rd,spelled_guilders/3),unit=if_else(is.na(unit)&!is.na(spelled_guilders),'guilder',unit))
explicit_guilders<-function(x) {
  x<-norm(x)
  digit<-str_match(x,'([0-9]+)\\s+guld(?:ens|en|:s)')[,2]
  if(!is.na(digit)) return(as.numeric(digit))
  x<-str_replace_all(x,'(een|twee|drie|vier|vijf|vyf|ses|zes|seven|zeven|agt|acht|negen)(honder[dt])','\\1 \\2')
  before<-str_match(x,'([a-z ]{1,100}?)\\s+guld(?:ens|en|:s)')[,2]
  if(is.na(before)) return(NA_real_)
  ww<-str_split(str_remove_all(before,'caabse|kaapse'),' +')[[1]]
  vv<-map_dbl(seq_along(ww),~dutch_number(paste(ww[.x:length(ww)],collapse=' ')))
  first(vv[!is.na(vv)],default=NA_real_)
}
explicit_values<-rep(NA_real_,nrow(lines));explicit_ix<-which(is.na(lines$amount_rd)&lines$deaconry_word&has(lines$text,'guld'))
explicit_values[explicit_ix]<-map_dbl(lines$text[explicit_ix],explicit_guilders)
lines<-lines |> mutate(amount_rd=coalesce(amount_rd,explicit_values/3),unit=if_else(!is.na(explicit_values),'guilder',unit),
  amount_basis=if_else(!is.na(explicit_values),'explicit_guilder_words_or_suffix',amount_basis))
# Lines 1-3 after a spelled-out total that begin 'als op', 'op den' (namely, on) are
# its components and are excluded to avoid double counting.
lines<-lines |> group_by(document_id) |> mutate(
  spelled_summary_anchor=if_else(!is.na(spelled_guilders),line_order,NA_real_),
  duration_context=if_else(!is.na(spelled_guilders),paste(text,lead(text),lead(text,2),lead(text,3)),text)) |>
  fill(spelled_summary_anchor) |> mutate(
    creditor_class=if_else(!is.na(spelled_summary_anchor)&between(line_order-spelled_summary_anchor,1,3)&
      has(text,'^als op|^op den|^op de[nr]? [0-9]|^deese alhoewel'),'excluded_components_of_spelled_total',creditor_class)) |> ungroup()
# Liability boundaries are evaluated on the full source sequence, never on the
# thinned creditor frame. A new explicit liability heading can reopen a section.
# receivable(): 'ten laste van [someone other than the deceased]' = owed to the estate.
# boundary: liability section ends at 'over zulks'/'het zuiver' (consequently, the net
# balance), at a signature, a receivable heading, a bond owed to the estate or an
# asset list; a new liability heading reopens it. A 'boundary_start' adjudication can
# override the stop reason for one line.
receivable <- function(x) has(x,'ten lasten? (van )?(de |den )?[a-z]') &
  !has(x,'overledene|overleedene|deezen boedel|desen boedel|den boedel|inventarient')
boundary <- l0 |> group_by(document_id) |> mutate(
  stop_reason=coalesce(adj$value[match(line_id,ifelse(adj$decision=='boundary_start',adj$line_id,NA_character_))],case_when(
    has(text,'^(over ?zul|overzulx|oversulx|sulx|sulks|zulks|leaving a balance|het zu[iyj]+ver|de zu[iyj]+vere|bedragen des boedels|massa des boedels)|boedel.*zu[iyj]+ver.*rende')~'net_balance',
    has(text,'^(aldus|actum|signed|as witnesses|en getu|als getu|was gete|/:was gete|ik onderget|in my presence|we the undersigned)|eijgen handig onderteeken|^debts.*none')~'closing_or_signature',
    credit_head(text)&nchar(text)<120~'receivables_heading',
    receivable(text)&has(text,'oblig|kennis|custing|kusting')~'bond_owed_to_estate',
    has(text,'^(meubelen|huisraad|slaven|vee$|beesten$|kleederen|linnen|silver plate|household furniture)')~'asset_list',
    TRUE~NA_character_)),
  boundary_state=case_when(!is.na(stop_reason)~stop_reason,
    liab_head(text)&nchar(text)<100&!has(text,'^(aan|aen|to |met |een oblig)')~'open',TRUE~NA_character_)) |>
  fill(boundary_state) |> ungroup() |> select(line_id,boundary_state,stop_reason)
lines <- lines |> left_join(boundary,by='line_id') |> mutate(
  creditor_class=case_when(
    !is.na(boundary_state)&boundary_state!='open'&!deaconry_word~'excluded_after_section_boundary',
    receivable(text)&!deaconry_word~'excluded_receivable',
    creditor_class=='company_government'&has(text,'fiscaal|fiskaal|opperkoopman|ondercoopman|onderkoopman|secunde|boekhouder|heer|h:r|burger')&
      !has(text,'recognitie|recog|belasting|lands? kas|lands? cassa|comptoir|gouvernement wee')~'private_individual',
    creditor_class=='church_other'&has(paste(section,text),'testament|legaat|legacy|dispositie|tombe|tomb|liberale gift|bibliothe|grafstee')~'estate_internal_noncredit',
    creditor_class=='church_other'&has(text,'van kerken|van niekerk|van nieuwkerk')~'private_individual',
    creditor_class %in% c('orphan_chamber','private_individual')&has(text,'wees[kc]amer')&
      has(text,'bewijs|bewys|ongelden|inventariseeren|minderjarige kinderen|gepa[s]+eerde acte')~'estate_internal_noncredit',
    creditor_class=='orphan_chamber'&has(text,'^(p:r memorie|pro memorie|wordende|ontfangen by|verclaarende|so en indiervoegen|naarvolgens)')~'excluded_note_or_receipt',
    creditor_class=='unclear'&has(text,'kladschuld|boekschuld|aan juff[:.]|aan den? meester|aan den chirurg|differente per[sz]onen|onderhands schuldbew')~'private_individual',
    TRUE~creditor_class))
# Suppress dates and inherited principals on interest-only continuation rows.
# date_as_amount: an integer 1650-1834 next to a date word ('sedert' = since, 'primo',
# 'dato') is a year, not money. NOTE: tested on the rd value, so a year read from a
# guilder column (divided by 3) would escape this test.
lines <- lines |> arrange(document_id,line_order) |> group_by(document_id) |> mutate(
  interest_only=has(text,'renten|intrest|interest')&!has(text,'capit|cap:l|captaal|oblig|kennis')&
    has(text,'^(met |nevens |almede |insgelijks |de renten|renten|interest|with |behalve|[0-9]+ maanden)'),
  repeated_principal=coalesce(interest_only&amount_rd>0&abs(amount_rd-lag(amount_rd))<1e-6,FALSE),
  date_as_amount=coalesce(between(amount_rd,1650,1834)&amount_rd==round(amount_rd)&
    has(text,'zed|sedert|seedert|zeedert|since|primo|ultimo|den [0-9]|dato|dated')&
    str_detect(text,paste0(as.integer(amount_rd),'[^0-9]*$')),FALSE),
  amount_rd=if_else(repeated_principal|date_as_amount,NA_real_,amount_rd),
  parse_flags=paste0(parse_flags,if_else(repeated_principal,';interest_not_principal',''),if_else(date_as_amount,';date_not_money',''))) |> ungroup()
# Repeated schedules require creditor-name AND amount agreement for at least
# three distinct claims. Coincidentally equal monetary values alone do not suffice.
repeat_frame <- lines |> filter(!str_starts(creditor_class,'excluded'),
    !creditor_class %in% c('estate_internal_noncredit','administrative_passthrough'),amount_rd>0,is.na(continuation_of_line)) |>
  mutate(repeat_name=str_remove_all(norm(creditor_identity),'[^a-z]'),repeat_amount=round(amount_rd,2)) |>
  filter(nchar(repeat_name)>=5) |> group_by(document_id,repeat_name,repeat_amount) |>
  mutate(repeat_n=n(),repeat_rank=row_number()) |> ungroup()
repeat_docs<-repeat_frame |> filter(repeat_n>1) |> distinct(document_id,repeat_name,repeat_amount) |> count(document_id) |> filter(n>=3)
repeat_ids<-repeat_frame |> filter(document_id %in% repeat_docs$document_id,repeat_rank>1) |> pull(line_id)
lines<-lines |> mutate(repeated_list=line_id %in% repeat_ids,
  creditor_class=if_else(repeated_list,'excluded_repeated_list',creditor_class))
write_csv(repeat_frame |> filter(document_id %in% repeat_docs$document_id),file.path(out,'probate_repeated_list_audit_v3.csv'))

# ------------------------------------------------------------------------------
# 5. Deaconry ledger accounts (raw archive rows) and church-name search
# ------------------------------------------------------------------------------
# Reads the transcribed deaconry account books directly. Assumes the table geometry
# of those books: cell 2 account name, 4 debit text, 6 debit amount, 8 credit text,
# 10 credit amount. Institutional accounts (capital, cash, interest, alms, school,
# orphans, bank, legacies, burial, church officers, journal) are dropped by name.
# Ledger guilders / 3 before 1744 and / 2.4 from 1744.
# LIMITATION: implied_principal_rd = interest credit / 0.06 assumes the 6% contract
# rate; used only to confirm a probate amount against the ledger.
message('Extracting ledger accounts from raw rows; checking church aliases')
if(without_adjudication && exists('ledger_rows',envir=parent.env(environment()),inherits=FALSE)) {
  ledger_rows<-get('ledger_rows',envir=parent.env(environment()))
} else {
ledger_raw<-read_csv(file.path(root,'output/data/archive_v2/church_archive_docx_rows_v2.csv.gz'),show_col_types=FALSE,guess_max=Inf) |>
  filter(canonical_status!='superseded_not_used_for_matching',document_role %in% c('annual_account','ledger'),between(document_year,1670,1829),cell_count>=6)
lc<-map(ledger_raw$cells_json,jsonlite::fromJSON)
getcell<-function(k) map_chr(lc,~if(length(.x)>=k) coalesce(.x[k],'') else '')
ledger_rows<-ledger_raw |> transmute(ledger_source_id=paste(document_id,table_index,row_index,sep=':'),ledger_year=document_year,
  account=getcell(2),description=getcell(4),balance_raw=getcell(6),credit_description=getcell(8),credit_raw=getcell(10),row_text) |>
  filter(nzchar(account),str_detect(account,'[A-Z][a-z]'),str_count(account,' ')>=1,
    !has(account,'capitaal|cassa|kas\\b|ornament|interest|intrest|onkosten|bibliothe|kleeding|winst|bijbel|school|armen|diverse|balans|kerk|gebouw|huis|erf|slaven|wees|bank|fonds|commissie|legaat|collecte|zakje|lombard|grafste|begraf|predik|koster|voorlezer|krank|ziek|graf|reekening|rekening|journaal|transport')) |>
  mutate(ledger_divisor=if_else(ledger_year<1744,3,2.4),
    balance_guilders=map_dbl(balance_raw,~money(str_replace_all(.x,'[ƒf ]',''),'guilder')),
    balance_rd=balance_guilders/ledger_divisor,
    credit_guilders=map_dbl(credit_raw,~money(str_replace_all(.x,'[ƒf ]',''),'guilder')),
    implied_principal_rd=if_else(has(credit_description,'interest|intrest|renten'),credit_guilders/.06/ledger_divisor,NA_real_))
}
# Ledger debtor accounts: first and last year with a capital or interest posting.
ledger_accounts<-ledger_rows |> filter(has(description,'capita|balans|slot van|restant|obligatie|interest|intrest')) |>
  group_by(account) |> summarise(first=min(ledger_year),last=max(ledger_year),years=n_distinct(ledger_year),.groups='drop')
# coverage_key()/account_person()/ctokens(): fold spelling and strip ledger suffixes
# ('wed:e' = widow, 'sen:r/jun:r', patronymics such as 'Janz:') before matching.
coverage_key<-function(x) str_squish(str_replace_all(str_to_lower(ascii_v3(coalesce(x,''))),
  c('ij'='y','[^a-z ]'=' ','ss'='s','tz'='ts','dt'='t','ck'='k','th'='t','ou'='o','ee'='e','oo'='o','uy'='ui')))
account_person<-function(x) str_squish(str_remove_all(x,',? ?(de w:e|wed:e.*|weduwe.*|geh:d met.*|[A-Z]:? ?[zZ]:?$|Janz:|sen:?r?|jun:?r?|Hansz:|Nicolaasz:|Evertz:|D:z:|N: Z:|N:z:|H: Z:|H:z:|E:z:)'))
ctokens<-function(x) setdiff(str_split(coverage_key(x),' ')[[1]],c('','van','der','den','de','du','la','le'))
ledger_rows<-ledger_rows |> mutate(match_tokens=map(account,~ctokens(account_person(.x))),
  match_first=map_chr(match_tokens,~if(length(.x)>=2).x[1] else ''),
  match_last=map_chr(match_tokens,~if(length(.x)>=2)tail(.x,1) else '')) |> select(-match_tokens)
subj<-rd('estate_subjects') |> filter(subject_status %in% c('deceased_estate_subject','joint_stock_subject')) |>
  inner_join(d0 |> select(document_id,archive_ref_raw,year),by='document_id') |> mutate(k=coverage_key(name_raw))
# A ledger account matches an inventory if first and last name tokens appear in a
# deceased subject's name and the inventory falls between the account's first year
# minus one and last year plus six.
# LIMITATION: coverage is a lower bound (surname variants, widow transfers and
# asset-only inventories are missed); low coverage does not imply lending stopped.
ledger_matches<-map_dfr(seq_len(nrow(ledger_accounts)),function(i) {
  ac<-ledger_accounts[i,]; tt<-ctokens(account_person(ac$account));if(length(tt)<2)return(tibble())
  subj |> filter(str_detect(k,paste0('\\b',tail(tt,1),'\\b')),str_detect(k,paste0('\\b',tt[1],'\\b')),
    year>=ac$first-1,year<=ac$last+6) |> transmute(account=ac$account,first=ac$first,last=ac$last,document_id,archive_ref_raw,year,name_raw)
})
write_csv(ledger_matches,file.path(out,'probate_ledger_inventory_matches_v3.csv'))
ledger_coverage<-ledger_accounts |> filter(last>=1700) |> mutate(period=cut(last,c(1699,1744,1794,1807,1829),labels=c('1700-1744','1745-1794','1795-1807','1808-1829')),
  matched=account %in% ledger_matches$account) |> group_by(period) |>
  summarise(accounts=n(),matched_inventories=sum(matched),percent_matched=100*mean(matched),.groups='drop')
write_csv(ledger_coverage,file.path(out,'probate_ledger_coverage_v3.csv'))
# All-period search, including non-debt mentions and alternate witnesses.
# All-period church-name search, including non-debt mentions and alternate witnesses.
# Register amounts: guilders / 3 before 1744, / 2.4 from 1744.
church_hits<-bind_rows(
  l0 |> filter(has(text,church_pattern)) |> left_join(d0 |> select(document_id,archive_ref_raw,year,deceased_names,spouse_names),by='document_id'),
  lines |> filter(source=='Stellenbosch_nonduplicate',has(text,church_pattern)) |> select(line_id,document_id,text,section,archive_ref_raw,year,deceased_names,spouse_names)) |> distinct(line_id,.keep_all=TRUE)
church_register<-hand_places |> transmute(register_row=row_number()+1L,
  borrower=paste(`FRIST NAMES`,`SURNAME (PATRONYM)`),loan_year=suppressWarnings(as.integer(str_extract(YEAR,'[12][0-9]{3}'))),
  register_rd=map_dbl(`AMOUNT (f)`,num)/if_else(loan_year<1744,3,2.4)) |>
  mutate(match_tokens=map(borrower,ctokens),match_first=map_chr(match_tokens,~if(length(.x)>=2).x[1] else ''),
    match_last=map_chr(match_tokens,~if(length(.x)>=2)tail(.x,1) else '')) |> select(-match_tokens)
church_search<-map_dfr(seq_len(nrow(church_hits)),function(i) {
  h<-church_hits[i,];tt<-ctokens(paste(h$deceased_names,h$spouse_names));
  # Compilation typesetting splits a church's kustingbrief over four lines.
  # Use the source block as evidence; preserve every diplomatic line unchanged.
  block<-sl |> filter(record_id==h$document_id)
  pos<-match(h$line_id,block$source_line_id)
  church_block<-if(!is.na(pos)) paste(block$text[seq.int(pos,min(pos+4,nrow(block)))],collapse=' ') else h$text
  lr<-ledger_rows |> filter(ledger_year<=h$year+6,ledger_year>=h$year-35) |>
    filter(match_first %in% tt,match_last %in% tt)
  rr<-church_register |> filter(loan_year<=h$year,loan_year>=h$year-50) |>
    filter(match_first %in% tt,match_last %in% tt)
  amt<-lines$amount_rd[match(h$line_id,lines$line_id)]
  prior_class<-lines$creditor_class[match(h$line_id,lines$line_id)]
  if(is.na(amt) && has(church_block,'kerkenraden|kerke?n?raad') && has(church_block,'kusting|custing')) {
    principal_text<-str_extract(church_block,'[^\t]*\t[0-9]+')
    amt<-suppressWarnings(as.numeric(str_extract(principal_text,'[0-9]+$')))
  }
  # Classification of a church-named line:
  #   not_a_creditor_claim    no debt wording ('aan', 'schuldig', 'debet', 'voldaan')
  #   church_claim_other_kind legacy, grave, pew, rent, gift, library
  #   confirmed_by_ledger     same-name ledger account within [year-35, year+6] whose
  #                           balance or 6%-implied principal is within 0.5 rd
  #   probable_deaconry_loan  Drakenstein/Paarl church loan wording, or a same-name ledger
  #                           or register match without amount agreement
  # LIMITATION: the two probable Drakenstein/Paarl loans (1771, 1773) cannot be tested:
  # no Drakenstein ledger survives.
  debtlike<-has(h$text,'^(aan|aen|to |vold|paid|betaald|verhipoteect)|schuldig|debet') & !credit_head(h$section)
  internal<-has(paste(h$section,h$text),'legaat|legaten|legacy|testament|tombe|tomb|bequest|graf|kerkreg|kerkengere|huur|pew|begra|gift|bibliothe') |
    coalesce(prior_class=='estate_internal_noncredit',FALSE)
  matched_balance<-any(abs(lr$balance_rd-amt)<=.5,na.rm=TRUE)
  matched_interest<-any(abs(lr$implied_principal_rd-amt)<=.5,na.rm=TRUE)
  # A ledger balance containing interest is not an exact principal match.
  status<-case_when(!debtlike~'not_a_creditor_claim',internal~'church_claim_other_kind',
    nrow(lr)>0&(matched_balance|matched_interest)~'confirmed_by_ledger',
    has(h$text,'kerk.*drakenst|paerel.*kerk|kerk.*paarl') & has(h$text,'1000|capitaal|kapitaal|hypothe|verban')~'probable_deaconry_loan',
    nrow(lr)>0|nrow(rr)>0~'probable_deaconry_loan',TRUE~'church_claim_unresolved')
  tibble(line_id=h$line_id,document_id=h$document_id,archive_ref_raw=h$archive_ref_raw,year=h$year,text=h$text,probate_rd=amt,
    classification=status,ledger_accounts=collapse(lr$account),ledger_row_ids=collapse(lr$ledger_source_id),
    ledger_balances_rd=collapse(as.character(lr$balance_rd)),ledger_interest_implied_principals_rd=collapse(as.character(lr$implied_principal_rd)),
    register_rows=collapse(as.character(rr$register_row)),register_amounts_rd=collapse(as.character(rr$register_rd)),
    exact_balance_match=matched_balance,interest_principal_match=matched_interest)
})
write_csv(church_search,file.path(out,'probate_church_name_search_v3.csv'))
lines<-lines |> left_join(church_search |> select(line_id,church_match=classification),by='line_id') |>
  mutate(deaconry_confirmation=case_when(str_starts(creditor_class,'deaconry_')~'explicit_deaconry_wording',
    church_match=='confirmed_by_ledger'~'confirmed_by_ledger',church_match=='probable_deaconry_loan'~'probable',TRUE~NA_character_),
    creditor_class=if_else(!deaconry_word & church_match %in% c('confirmed_by_ledger','probable_deaconry_loan'),
      if_else(has(text,'drakenst|paerel|paarl'),'deaconry_drakenstein','deaconry_cape_town'),creditor_class))
# Confirmed church-council kustingbrief (Wium 1780): set the amount from the source
# block and attach the following interest rows to the same claim.
for(i in which(church_search$classification %in% c('confirmed_by_ledger','probable_deaconry_loan'))) {
  h<-church_search[i,];j<-match(h$line_id,lines$line_id)
  if(is.na(j)) next
  if(has(h$text,'kerkenraden|kerke?n?raad') && is.na(lines$amount_rd[j])) {
    lines$amount_rd[j]<-h$probate_rd
    lines$amount_basis[j]<-'church_kustingbrief_source_block_ledger_confirmed_rd'
    # The separate interest row belongs to this anchor, not to a private claim.
    ix<-which(lines$document_id==h$document_id & lines$line_order>lines$line_order[j] & lines$line_order<=lines$line_order[j]+4)
    lines$creditor_class[ix]<-lines$creditor_class[j]
    lines$deaconry_confirmation[ix]<-lines$deaconry_confirmation[j]
    lines$continuation_of_line[ix]<-h$line_id
  }
  if(h$classification=='probable_deaconry_loan' && !lines$deaconry_word[j]) {
    ix<-which(lines$document_id==h$document_id & lines$line_order==lines$line_order[j]+1 & has(lines$text,'intres|interest|intrest'))
    lines$creditor_class[ix]<-lines$creditor_class[j]
    lines$deaconry_confirmation[ix]<-'probable'
    lines$continuation_of_line[ix]<-h$line_id
  }
}

# Recover the separate interest amount from the confirmed kustingbrief's native
# numeric cell; this changes a parsed field, never its transcription.
lines<-lines |> mutate(amount_rd=if_else(coalesce(deaconry_confirmation=='confirmed_by_ledger' &
  source=='Stellenbosch_nonduplicate' & has(text,'intrest|interest') & is.na(amount_rd),FALSE),
  suppressWarnings(as.numeric(str_extract(text,'(?<=\t)[0-9]+$'))),amount_rd))
# Explicit ditto to another congregation is a separate creditor claim.
lines<-lines |> arrange(document_id,line_order) |> group_by(document_id) |>
  mutate(creditor_class=case_when(
    source=='Stellenbosch_nonduplicate' & has(text,'^a[ae]n dito aan drakenst') &
      str_starts(lag(creditor_class,default=''),'deaconry_')~'deaconry_drakenstein',
    source=='Stellenbosch_nonduplicate' & has(text,'ten kosten.*diacon.*ter aarde|ten kosten.*diacon.*bestelt')~'estate_internal_noncredit',
    source=='Stellenbosch_nonduplicate' & has(text,'den diacon s[r:]')~'private_individual',
    source=='Stellenbosch_nonduplicate' & credit_head(section)~'excluded_asset_or_receivable',TRUE~creditor_class),
    deaconry_confirmation=if_else(str_starts(creditor_class,'deaconry_') & is.na(deaconry_confirmation),'explicit_deaconry_wording',deaconry_confirmation),
    amount_rd=if_else(source=='Stellenbosch_nonduplicate' & has(text,'^a[ae]n dito aan drakenst') &
      creditor_class=='deaconry_drakenstein' & is.na(amount_rd),
      suppressWarnings(as.numeric(str_extract(text,'[0-9]+$')))/3,amount_rd)) |> ungroup()

# Small source-specific adjudications, maintained separately from rule-based results.
# Hand adjudications applied here (counts in the November 2026 file, 232 rows):
# creditor_class 178, identity 10, implied_months 9, principal_guilders 6, amount_rd 4,
# continuation_of_line 4, duplicate_estate 4, register_principal_guilders 4, year 3,
# and single rows of other types. Each records its source evidence and is the
# authors' reading of the source. The originals survive as *_rule columns, and the
# counterfactual run measures their effect (probate_adjudication_*_v3.csv).
# NOTE: a 'year' adjudication changes lines$year only, not docs$year; register-link
# intervals use docs$year (no adjudicated year affects a link in the 2026-11 build).
# NOTE: this re-reads the same file already read at the top of the script.
adjudication_path<-file.path(out,'probate_hand_adjudication_v3.csv')
adj<-read_csv(adjudication_path,show_col_types=FALSE)
if(without_adjudication) adj<-adj[0,]
stopifnot(all(adj$source=="authors' reading of the source, 2026-11"),!anyDuplicated(paste(adj$line_id,adj$decision)))
lines<-lines |> mutate(amount_rd_rule=amount_rd,creditor_class_rule=creditor_class,year_rule=year)
for(i in seq_len(nrow(adj))) {
  j<-which(lines$line_id==adj$line_id[i]); if(!length(j)) next
  field<-adj$decision[i]
  if(field=='year') j<-which(lines$document_id %in% lines$document_id[j])
  if(field %in% c('amount_rd','year','arrears_months')) lines[[field]][j]<-as.numeric(adj$value[i])
  if(field %in% c('creditor_class','continuation_of_line','deaconry_confirmation')) lines[[field]][j]<-adj$value[i]
  if(field=='security_property') lines[[field]][j]<-as.logical(adj$value[i])
  lines$hand_validated[j]<-TRUE
}
# Parse duration expressions without treating 1/2 jaar as two years.
# duration_months(): 'een jaar en 6 maanden' = 18; '1/2 jaar' = 6; 'loopende jaar'
# (current year) = 12.
duration_months <- function(x) {
  x<-norm(x)
  if(has(x,'loopende jaar|lopende jaar|current year')) return(12)
  words<-c(een=1,twee=2,drie=3,vier=4,vyf=5,vijf=5,zes=6,ses=6,seven=7,zeven=7,agt=8,acht=8,negen=9,tien=10,thien=10,elf=11,twaalf=12)
  for(w in names(words)) x<-str_replace_all(x,paste0('\\b',w,'\\b'),as.character(words[w]))
  x<-str_replace_all(x,'half','1/2')
  m<-str_match_all(x,'([0-9]+(?:\\s+[0-9]+/[0-9]+|/[0-9]+)?)\\s*(j(?:aa|ae|a)r[a-z]*|maand[a-z]*|/?m(?:aanden)?\\b)')[[1]]
  if(!nrow(m)) return(NA_real_)
  sum(map_dbl(m[,2],num)*if_else(str_starts(m[,3],'ja'),12,1))
}
stopifnot(duration_months('1/2 jaar interest')==6,duration_months('4jaer intrest')==48,
  duration_months('3/m intrest')==3,duration_months('een jaar en 6 maanden interest')==18)
duration_values<-rep(NA_real_,nrow(lines));duration_rows<-which(has(lines$duration_context,interest_pattern))
duration_values[duration_rows]<-map_dbl(lines$duration_context[duration_rows],duration_months)
lines<-lines |> mutate(arrears_months=coalesce(duration_values,arrears_months),
  amount_rd=if_else(joint_deaconry_claim,NA_real_,amount_rd),
  excluded_non_debt=str_starts(creditor_class,'excluded_'),
  amount_rd_checked=amount_rd,year_checked=year,
  credit_proper=credit_proper & !excluded_non_debt & !creditor_class %in% c('estate_internal_noncredit','administrative_passthrough'),
  debt_type=case_when(excluded_non_debt~'excluded_non_debt',creditor_class=='estate_internal_noncredit'~'estate_internal_noncredit',
    creditor_class=='administrative_passthrough'~'administrative_passthrough',
    creditor_class=='private_individual' & !is.na(internal_type)~'third_party_claim_reclassified',TRUE~debt_type),
  amount_interpretation=if_else(deaconry_word & has(text,'^voor .*intres') & is.na(continuation_of_line),
    'Source calls this interest; principal is not identified and amount interpretation remains ambiguous','recorded claim or continuation'),
  security_verband=has(text,'verban[dt]'),security_mortgage=has(text,'hypot|ypote|ipote'),
  security_property=has(text,'onderpand.*(huis|erf|plaats)'),
  surety=has(text,'(?<![a-z])borg(e|en|tocht|togt|togte|stelling|s)?(?![a-z])'),
  regime=case_when(is.na(year)~'unknown',year<=1794~'to_1794',year<=1805~'1795_1805',year<=1834~'1806_1834',TRUE~'after_1834'),
  decade=if_else(is.na(year),'unknown',paste0(year%/%10*10,'s')))
# Dates are evaluated in months against the inventory date, retaining the text
# and a separate derivation flag. Day differences are not rounded into extra months.
# months_since(): months from a date in the text ('sedert/zedert' = since, 'voldaan
# den' = paid on, 'p:mo' = primo, 'ult:o' = ultimo) to the inventory date; only
# 0-120 months are accepted.
months_since <- function(txt,inventory_date) {
  z<-str_extract(norm(txt),'(?:[sz]eedert|[sz]edert|zeedert|sedert|sints|voldaan den|van p:mo|tot|ultimo|ult:o).{0,160}')
  if(is.na(z)||is.na(inventory_date)) return(NA_real_)
  y<-suppressWarnings(as.integer(str_extract(z,'1[678][0-9]{2}')))
  mons<-c('jan','feb','maa|mrt|mar','apr','me[ijy]|may','jun','jul','aug','sep','oct|okt','nov','dec')
  m<-which(vapply(mons,function(p) has(z,p),logical(1)))
  if(is.na(y)&&length(m)==1) {
    year_words<-str_match(z,paste0('(?:',mons[m],')[a-z]*[, ]+([a-z ]+)'))[,2]
    if(!is.na(year_words)) {
      ww<-str_split(year_words,' +')[[1]]
      candidates<-map_dbl(seq_along(ww),~dutch_number(paste(ww[seq_len(.x)],collapse=' ')))
      y<-first(rev(candidates[!is.na(candidates)&candidates>=1600&candidates<=1834]),default=NA_real_)
    }
  }
  end<-suppressWarnings(as.Date(inventory_date,format=ifelse(str_detect(inventory_date,'^[0-9]{8}$'),'%Y%m%d','%Y-%m-%d')))
  if(is.na(y)||length(m)!=1||is.na(end)) return(NA_real_)
  n<-(as.integer(format(end,'%Y'))-y)*12+as.integer(format(end,'%m'))-m
  if(n<0||n>120) NA_real_ else as.numeric(n)
}
lines<-lines |> left_join(d0 |> distinct(document_id,.keep_all=TRUE) |> select(document_id,inventory_date_raw=first_date_value),by='document_id') |>
  mutate(arrears_from_date=if_else(has(text,interest_pattern),map2_dbl(text,inventory_date_raw,months_since),NA_real_),
    arrears_months=coalesce(arrears_months,arrears_from_date),arrears_basis=case_when(!is.na(arrears_from_date)~'duration or inventory-minus-interest-date in calendar months',
      !is.na(arrears_months)~'explicit duration',TRUE~NA_character_))
# Infer duration only for a separately priced interest continuation at the stated
# rate (or the explicitly documented deaconry 6% convention). No amount is altered.
# LIMITATION: implied arrears = interest / (principal x rate), with the deaconry's 6%
# when no rate is stated; kept only if within 60 months and within 0.1 of a whole
# month. This is an inference, reported as a separate series.
lines<-lines |> group_by(document_id) |> mutate(implied_arrears=if_else(!is.na(continuation_of_line) &
  str_starts(creditor_class,'deaconry_') & lag(amount_rd)>0 & amount_rd>0 & !is.na(amount_rd),
  12*amount_rd/(lag(amount_rd)*coalesce(stated_rate,6)/100),NA_real_),
  implied_arrears=if_else(implied_arrears<=60 & abs(implied_arrears-round(implied_arrears))<.1,round(implied_arrears),NA_real_),
  arrears_basis=if_else(is.na(arrears_months)&!is.na(implied_arrears),'interest/principal at 6% assumption (unless stated rate)',arrears_basis),
  arrears_months=coalesce(arrears_months,implied_arrears)) |> ungroup()
# Separated interest clauses may refer to the sole principal of that congregation.
sole_principals<-lines |> filter(str_starts(creditor_class,'deaconry_'),!has(text,interest_pattern),amount_rd>0) |>
  group_by(document_id,creditor_class) |> summarise(n_principals=n(),sole_principal=first(amount_rd),.groups='drop') |> filter(n_principals==1)
lines<-lines |> left_join(sole_principals,by=c('document_id','creditor_class')) |> mutate(
  separated_months=if_else(has(text,interest_pattern)&is.na(arrears_months)&is.na(continuation_of_line)&amount_rd>0,
    12*amount_rd/(sole_principal*coalesce(stated_rate,6)/100),NA_real_),
  separated_months=if_else(separated_months<=60&abs(separated_months-round(separated_months))<.1,round(separated_months),NA_real_),
  arrears_basis=if_else(!is.na(separated_months),'separate interest / sole congregation principal at stated or assumed 6%',arrears_basis),
  arrears_months=coalesce(arrears_months,separated_months))
lines<-lines |> mutate(inline_principal_rd=map_dbl(str_match(norm(text),'capitaal\\s*rd:s\\s*([0-9]+(?::[0-9]+)?)')[,2],~money(.x,'rd')),
  total_implied_months=if_else(str_starts(creditor_class,'deaconry_')&has(text,'renten|intrest|interest')&amount_rd>inline_principal_rd,
    12*(amount_rd-inline_principal_rd)/(inline_principal_rd*coalesce(stated_rate,6)/100),NA_real_),
  total_implied_months=if_else(total_implied_months<=60&abs(total_implied_months-round(total_implied_months))<.1,round(total_implied_months),NA_real_),
  arrears_basis=if_else(is.na(arrears_months)&!is.na(total_implied_months),'(total minus explicit principal) / principal at stated or assumed 6%',arrears_basis),
  arrears_months=coalesce(arrears_months,total_implied_months))
# Re-apply duration and security adjudications, which the parsing above could
# otherwise have overwritten.
lines$arrears_months<-coalesce(suppressWarnings(as.numeric(adj$value[match(lines$line_id,ifelse(adj$decision=='arrears_months',adj$line_id,NA_character_))])),lines$arrears_months)
lines$implied_additional_months<-suppressWarnings(as.numeric(adj$value[match(lines$line_id,ifelse(adj$decision=='implied_months',adj$line_id,NA_character_))]))
lines$security_property<-lines$security_property | lines$line_id %in% adj$line_id[adj$decision=='security_property'&adj$value=='TRUE']
lines$debt_context_text<-lines$text
# Count each congregation's claim once per estate. Prefer the witness with the
# most parsed claim components, retaining every rejected witness as audit evidence.
deacon_witnesses<-lines |> filter(str_starts(creditor_class,'deaconry_'),!excluded_non_debt) |>
  mutate(witness_id=coalesce(original_document_id,document_id)) |>
  group_by(document_id,creditor_class,witness_id) |> summarise(parsed=sum(!is.na(amount_rd)),
    amount=sum(amount_rd,na.rm=TRUE),.groups='drop') |>
  arrange(document_id,creditor_class,desc(parsed),desc(amount),desc(witness_id==document_id),witness_id) |>
  group_by(document_id,creditor_class) |> slice_head(n=1) |> ungroup() |> select(document_id,creditor_class,chosen_witness=witness_id)
lines<-lines |> left_join(deacon_witnesses,by=c('document_id','creditor_class')) |> mutate(
  duplicate_witness=!is.na(chosen_witness)&coalesce(original_document_id,document_id)!=chosen_witness,
  creditor_class=if_else(duplicate_witness,'excluded_duplicate_estate_witness',creditor_class),
  excluded_non_debt=excluded_non_debt|duplicate_witness)
# Standalone sterling totals are amounts, but are not a new creditor. A priced
# preceding claim distinguishes them from an unpriced heading-plus-amount pair.
currency_only_values<-map_dbl(str_extract(lines$text,'^\u00a3[0-9 :/.-]+$'),~money(.x,'pound'))*13.6
lines<-lines |> mutate(amount_rd=coalesce(amount_rd,currency_only_values),
  amount_rd_rule=coalesce(amount_rd_rule,currency_only_values),amount_rd_checked=amount_rd,
  unit=if_else(!is.na(currency_only_values),'sterling',unit),
  sterling_converted=sterling_converted|!is.na(currency_only_values),
  sterling_rd_rate=if_else(!is.na(currency_only_values),13.6,sterling_rd_rate),
  amount_basis=if_else(!is.na(currency_only_values),'sterling_times_13.6',amount_basis),
  currency_subtotal=coalesce(!is.na(currency_only_values)&document_id==lag(document_id)&!is.na(lag(amount_rd))&line_order-lag(line_order)<=2,FALSE),
  creditor_class=if_else(currency_subtotal,'excluded_accounting_summary',creditor_class),
  excluded_non_debt=excluded_non_debt|currency_subtotal,
  credit_proper=credit_proper&!excluded_non_debt,
  debt_type=if_else(currency_subtotal,'excluded_non_debt',debt_type))
# Unpaid wages and a partner's current-account balance are third-party credit.
lines$credit_proper<-lines$credit_proper | (lines$creditor_class=='private_individual' &
  has(lines$text,'arbeidsloon|dienstloon|wages|\\bloon|helfte.*ree?kening courant') & !lines$excluded_non_debt)
# Reconcile parsed liability columns to their printed totals, without forcing balance.
# Printed totals ('somma', 'totaal', 'lasten bedragen') of the liability section: a
# parsed line larger than the estate's largest printed total (plus one stuiver) is
# withheld as a misparse. No line is adjusted to make the section balance.
printed_totals<-l0 |> group_by(document_id) |> mutate(total_in_liability_context=
  liability_section|lag(liability_section,default=FALSE)) |> ungroup() |>
  filter(document_id %in% d$document_id,total_in_liability_context,
  has(text,'^(somma|summa|totaal|total debts|total liabilities|amount of debts|schulden.*bedrag|lasten.*bedrag|bedrag.*(lasten|schulden))') |
    (row_role=='total' & has(text,'^(rd[.:s ]*|[\u0192]|f |[0-9])[0-9 :.,/\u2014\u2013-]*$')),
  !has(text,'zu[iyj]+ver|rendeert|net balance|overzul|sulx|baten|baaten')) |>
  inner_join(native_all |> select(source_line_id,raw_components,currency_family),by=c('line_id'='source_line_id')) |>
  mutate(total_rd=map2_dbl(raw_components,currency_family,money)/if_else(currency_family=='guilder',3,1)) |>
  filter(currency_family %in% c('rd','guilder'),!is.na(total_rd)) |>
  group_by(document_id,source_table_id) |> slice_max(total_rd,n=1,with_ties=FALSE) |> ungroup() |>
  select(document_id,source_table_id,total_line_id=line_id,total_line_order=line_order,printed_total_rd=total_rd)
adjudicated_totals<-adj |> filter(decision=='printed_debt_total_rd') |>
  inner_join(lines |> select(line_id,document_id,source_table_id,line_order),by='line_id') |>
  transmute(document_id,source_table_id,total_line_id=line_id,total_line_order=line_order,printed_total_rd=as.numeric(value))
printed_totals<-bind_rows(printed_totals,adjudicated_totals) |> distinct(document_id,total_line_id,.keep_all=TRUE)
limits<-printed_totals |> group_by(document_id) |> summarise(printed_debt_limit_rd=max(printed_total_rd),.groups='drop')
lines<-lines |> left_join(limits,by='document_id') |> mutate(
  amount_exceeds_printed_total=coalesce(amount_rd>printed_debt_limit_rd+1/48,FALSE),
  amount_before_total_check_rd=amount_rd,
  amount_rd=if_else(amount_exceeds_printed_total,NA_real_,amount_rd),amount_rd_checked=amount_rd,
  parse_flags=paste0(parse_flags,if_else(amount_exceeds_printed_total,';exceeds_printed_debts_withheld','')))
write_csv(lines |> filter(amount_exceeds_printed_total|repeated_principal|date_as_amount|pound_slot_is_rd),file.path(out,'probate_amount_correction_audit_v3.csv'))
column_checks<-lines |> filter(!excluded_non_debt,creditor_class!='administrative_passthrough') |>
  group_by(document_id,source_table_id) |> summarise(parsed_checked_rd=sum(amount_rd,na.rm=TRUE),
    parsed_rule_rd=sum(amount_rd_rule,na.rm=TRUE),unparsed=sum(is.na(amount_rd)),.groups='drop') |>
  inner_join(printed_totals,by=c('document_id','source_table_id')) |>
  left_join(docs |> select(document_id,archive_ref_raw),by='document_id') |>
  mutate(checked_minus_total=parsed_checked_rd-printed_total_rd,rule_minus_total=parsed_rule_rd-printed_total_rd,
    disagreement=abs(checked_minus_total)>1/48,scope='Partial parsed liability table; nested or mixed totals require inspection')
write_csv(column_checks,file.path(out,'probate_column_total_checks_v3.csv'),na='')
write_csv(lines |> filter(deaconry_word),file.path(out,'probate_deaconry_mentions_v3.csv'),na='')
# Estate recorded sums are partial sums of parsed lines, never imputed complete debts.
debt<-lines |> filter(!excluded_non_debt)
final_unparsed<-debt |> filter(is.na(amount_rd)) |> mutate(stage='final_checked',
  pattern=case_when(joint_deaconry_claim~'joint_creditors_amount_unattributable',
    !is.na(continuation_of_line)~'unpriced_continuation',!has(text,'[0-9]')~'no_numeric_amount_in_text',
    TRUE~'numeric_amount_still_unresolved')) |> group_by(stage,regime,pattern) |>
  summarise(count=n(),examples=paste(head(text,5),collapse=' || '),.groups='drop')
write_csv(bind_rows(unparsed |> filter(stage!='final_checked'),final_unparsed),file.path(out,'probate_unparsed_diagnosis_v3.csv'),na='')
totals<-debt |> group_by(document_id) |> summarise(total_recorded_liabilities_rd=sum_known(amount_rd),
  total_credit_proper_rd=if(any(credit_proper)) sum_known(amount_rd[credit_proper]) else 0,
  n_liability_lines=n(),n_unparsed_amounts=sum(is.na(amount_rd)),
  deaconry_amount_rd=if(any(str_starts(creditor_class,'deaconry_'))) sum_known(amount_rd[str_starts(creditor_class,'deaconry_')]) else 0,
  deaconry_credit_rd=if(any(str_starts(creditor_class,'deaconry_')&credit_proper)) sum_known(amount_rd[str_starts(creditor_class,'deaconry_')&credit_proper]) else 0,
  n_other_creditor_lines=sum(!str_starts(creditor_class,'deaconry_')),
  n_other_creditor_names=n_distinct(creditor_identity[!str_starts(creditor_class,'deaconry_') & creditor_class!='estate_internal_noncredit' & nzchar(creditor_identity)]),
  other_creditor_classes=collapse(creditor_class[!str_starts(creditor_class,'deaconry_')]),
  orphan_chamber_cocreditor=any(creditor_class=='orphan_chamber'),lombard_bank_cocreditor=any(creditor_class=='lombard_bank'),.groups='drop') |>
  mutate(deaconry_share_liabilities=ratio(deaconry_amount_rd,total_recorded_liabilities_rd),deaconry_share_credit=ratio(deaconry_credit_rd,total_credit_proper_rd))
# Headline deaconry estates exclude 'probable' identifications.
probable_deacons<-debt |> filter(deaconry_confirmation=='probable')
write_csv(probable_deacons,file.path(out,'probate_probable_deaconry_debts_v3.csv'))
deacons<-debt |> filter(str_starts(creditor_class,'deaconry_'),coalesce(deaconry_confirmation!='probable',TRUE)) |> left_join(totals,by='document_id')
message('Linking the church register')
# ------------------------------------------------------------------------------
# 6. Register links (Loans.xlsx -> MOOC8)
# ------------------------------------------------------------------------------
# Hand links: the register's 'MOOC 8' column, entered by the authors, accepted as
# given. Proposals: exact normalised name of borrower, husband or alternate spelling
# equal to a Cape Town deaconry debtor's subject or spouse, 0-50 years after the loan;
# exported for review, never accepted. ('FRIST NAMES' is the workbook's own spelling.)
register_raw<-readxl::read_excel(file.path(root,'Loans.xlsx'),sheet='Loans to Individuals (Alph.)',.name_repair='unique')
# Actual workbook includes a harmless unnamed first column; hand references live in MOOC 8.
stopifnot(all(c('FRIST NAMES','SURNAME (PATRONYM)',"HUSBAND'S NAME",'ALT. SPELLING/NAMES',
  'YEAR','AMOUNT (f)','MOOC 8','REF') %in% names(register_raw)))
register<-register_raw |>
  transmute(register_row=row_number()+1L,first_names=`FRIST NAMES`,surname=`SURNAME (PATRONYM)`,husband=`HUSBAND'S NAME`,
    alternate_names=`ALT. SPELLING/NAMES`,loan_year_raw=YEAR,register_amount_raw=`AMOUNT (f)`,hand_reference=`MOOC 8`,register_ref=REF,
    borrower_name=str_squish(paste(coalesce(first_names,''),coalesce(surname,''))),loan_year=as.integer(str_extract(loan_year_raw,'[12][0-9]{3}')),
    register_amount_guilders=map_dbl(register_amount_raw,num),register_unit_divisor=if_else(loan_year<1744,3,2.4),register_amount_rd=register_amount_guilders/register_unit_divisor)
hand<-register |> filter(!is.na(hand_reference)) |> mutate(refs=str_extract_all(str_to_upper(hand_reference),'MOOC\\s*8\\s*[/ ]\\s*[0-9]+\\s*[. /]\\s*[0-9]+[A-Z]?')) |>
  unnest_longer(refs,keep_empty=TRUE) |> mutate(
    refs=if_else(has(hand_reference,'mooc8 1-5'),paste0('MOOC8/',str_extract(hand_reference,'[0-9]+\\.[0-9]+[a-z]?')),refs),
    refs=coalesce(adj$value[match(paste0('register:',register_row),ifelse(adj$decision=='link_reference',adj$line_id,NA_character_))],refs),
    archive_key=refkey(refs)) |>
  left_join(aliases |> filter(!is.na(archive_key)) |> distinct(archive_key,document_id),by='archive_key',relationship='many-to-many') |>
  mutate(link_status='accepted_hand_link',confidence='user_supplied_hand_link',link_evidence=paste0('Accepted as instructed: ',hand_reference))
namekey<-function(x) str_squish(str_replace_all(str_to_lower(ascii_v3(coalesce(x,''))),'[^a-z ]',' '))
nameset<-bind_rows(
  rd('estate_subjects') |> filter(subject_status %in% c('deceased_estate_subject','joint_stock_subject')) |> transmute(original_document_id=document_id,person_name=name_raw,name_role=subject_status),
  parties |> filter(has(role,'spouse|widow|widower')) |> transmute(original_document_id=document_id,person_name=name_raw,name_role=role)) |>
  left_join(aliases |> select(original_document_id,document_id),by='original_document_id') |>
  filter(document_id %in% (deacons |> filter(creditor_class=='deaconry_cape_town'))$document_id) |>
  mutate(name_key=namekey(person_name)) |> filter(str_count(name_key,' ')>=1) |> distinct(document_id,name_key,.keep_all=TRUE)
borrowernames<-bind_rows(register |> transmute(register_row,borrower_alias=borrower_name),
  register |> transmute(register_row,borrower_alias=husband),register |> transmute(register_row,borrower_alias=alternate_names)) |>
  mutate(name_key=namekey(borrower_alias)) |> filter(str_count(name_key,' ')>=1) |> distinct(register_row,name_key,.keep_all=TRUE)
proposals<-borrowernames |> inner_join(nameset,by='name_key',relationship='many-to-many') |>
  left_join(register,by='register_row') |> left_join(docs |> select(document_id,year),by='document_id') |>
  filter(!is.na(loan_year),year>=loan_year,year-loan_year<=50) |>
  anti_join(hand |> filter(!is.na(document_id)) |> select(register_row,document_id),by=c('register_row','document_id')) |>
  mutate(link_status='proposed_not_accepted',confidence='conservative_exact_name_plus_debt_and_time',
    link_evidence=paste0('Exact normalized ',name_role,': ',person_name,' = ',borrower_alias,'; Cape Town deaconry liability; 0-50 year interval')) |>
  # Unlike hand links, this name-based branch never acquires archive_key.
  select(-year) |> distinct(register_row,document_id,.keep_all=TRUE)
death_amounts<-deacons |> group_by(document_id) |> summarise(amount_owed_all_deaconries_rd=sum_known(amount_rd),
  amount_still_owed_cape_town_rd=if(any(creditor_class=='deaconry_cape_town')) sum_known(amount_rd[creditor_class=='deaconry_cape_town']) else NA_real_,
  deaconry_classes=collapse(creditor_class),debt_line_ids=collapse(line_id),.groups='drop')
links<-bind_rows(hand,proposals) |> select(-any_of(c('archive_key','document_id_by_ref','event_id','original_document_id'))) |>
  left_join(docs,by='document_id') |> left_join(death_amounts,by='document_id') |>
  mutate(years_loan_to_inventory=year-loan_year,inventory_recovered=!is.na(document_id),
    any_deaconry_debt=!is.na(deaconry_classes),cape_town_debt=has(deaconry_classes,'deaconry_cape_town'),
    balance_matches_specific_loan=FALSE,hand_validated_by_this_analysis=FALSE)
# A household inventory is not necessarily the borrower's death. Preserve uncertain identity.
# Probate principal for each linked estate: an explicit 'capitaal' figure if given;
# otherwise simple interest is stripped at the stated rate, or 6%, when the line says
# 'met de interest' and a duration is known; adjudicated principals override.
principal <- deacons |> filter(creditor_class=='deaconry_cape_town',is.na(continuation_of_line)|!has(text,interest_pattern),
  !interest_only,
  !has(text,'over.*(intrest|interest|intres)') | has(text,'capit|cap:l|captaal')) |>
  mutate(principal_line_rd=if_else(!is.na(inline_guilders)&has(text,'capit|cap:l|captaal|met.*int'),inline_guilders/3,
      if_else(has(text,'met.*int')&!is.na(arrears_months),amount_rd/(1+coalesce(stated_rate,6)/100*arrears_months/12),amount_rd)),
    principal_basis=if_else(has(text,'met.*int')&is.na(inline_guilders)&!is.na(arrears_months),'simple interest stripped at stated rate or 6% assumption','explicit principal or unsplit balance'),
    explicit_rd=str_match(norm(text),'capitaal\\s*rd:s\\s*([0-9]+(?::[0-9]+)?)')[,2],
    principal_line_rd=coalesce(map_chr(explicit_rd,~.x) |> map_dbl(~money(.x,'rd')),principal_line_rd),
    principal_line_rd=coalesce(suppressWarnings(as.numeric(adj$value[match(line_id,ifelse(adj$decision=='principal_guilders',adj$line_id,NA_character_))]))/3,principal_line_rd)) |>
  group_by(document_id) |> summarise(principal_rd=sum_known(principal_line_rd),principal_line_ids=collapse(line_id),principal_basis=collapse(principal_basis),.groups='drop')
name_overlap <- function(a,b) {
  aa<-person_tokens(a);bb<-person_tokens(b);aa<-aa[nchar(aa)>=3];bb<-bb[nchar(bb)>=3]
  if(!length(aa)||!length(bb)) return(FALSE)
  sum(vapply(aa,function(w) any(adist(w,bb)<=ifelse(nchar(w)>=6,1,0)),logical(1)))>=2
}
# identity: own inventory, spouse's inventory, or household inventory needing review.
# principal_comparison: unchanged if within 0.5 rd of the register principal.
# LIMITATION: 17 identities still need household review and 12 'unchanged' links
# depend on adjudicated interest separation; these are provisional links.
links<-links |> left_join(principal,by='document_id') |> mutate(
  register_principal_rd=coalesce(suppressWarnings(as.numeric(adj$value[match(paste0('register:',register_row),ifelse(adj$decision=='register_principal_guilders',adj$line_id,NA_character_))]))/register_unit_divisor,register_amount_rd),
  identity=case_when(map2_lgl(borrower_name,deceased_names,name_overlap)~'own_inventory',
    map2_lgl(borrower_name,spouse_names,name_overlap)~'spouse_inventory',TRUE~'household_inventory_identity_requires_review'),
  link_status=case_when(years_loan_to_inventory<0~'invalid_inventory_before_loan',
    inventory_recovered & !any_deaconry_debt~'invalid_no_deaconry_debt',TRUE~link_status),
  identity=coalesce(adj$value[match(paste0('register:',register_row,'@',archive_ref_raw),ifelse(adj$decision=='identity',adj$line_id,NA_character_))],identity),
  principal_comparison=case_when(is.na(principal_rd)~'unresolved',abs(principal_rd-register_principal_rd)<=0.5~'unchanged',
    principal_rd<register_principal_rd~'lower',TRUE~'higher')) |>
  group_by(document_id) |> mutate(shared_debt_assignment=sum(link_status=='accepted_hand_link')>1,
    link_status=if_else(shared_debt_assignment & link_status=='accepted_hand_link','ambiguous_shared_debt_not_allocated',link_status)) |> ungroup()
links$link_status<-coalesce(adj$value[match(paste0('register:',links$register_row,'@',links$archive_ref_raw),ifelse(adj$decision=='link_status',adj$line_id,NA_character_))],links$link_status)
# ------------------------------------------------------------------------------
# 7. Shares, development audit sample and unused diagnostics
# ------------------------------------------------------------------------------
# NOTE: 'shares' is written to probate_creditor_shares_v3.csv below, but that file is
# overwritten with the share ranges later in this script; the sharetab() results
# are not kept on disk.
message('Calculating shares and audit sample')
docs<-docs |> mutate(decade=if_else(is.na(year),'unknown',paste0(year%/%10*10,'s')),
  regime=case_when(is.na(year)~'unknown',year<=1794~'to_1794',year<=1805~'1795_1805',year<=1834~'1806_1834',TRUE~'after_1834'))
classes<-c('estate_internal_noncredit','deaconry_unassigned','deaconry_other_named','lombard_discount_bank','deaconry_cape_town','deaconry_stellenbosch','deaconry_drakenstein','deaconry_other_or_unnamed','church_other','orphan_chamber','company_government','lombard_bank','private_individual','unclear')
sharetab<-function(frame,version,periodvar) {
  map_dfr(unique(frame[[periodvar]]),function(p) {
    f<-frame[frame[[periodvar]]==p,]; eligible<-f$document_id[f$has_liabilities_section %in% TRUE | f$document_id %in% debt$document_id]
    dl<-debt |> filter(document_id %in% eligible)
    den<-sum_known(dl$amount_rd); netden<-sum_known(dl$amount_rd[dl$creditor_class!="estate_internal_noncredit"]); cd<-if(any(dl$credit_proper)) sum_known(dl$amount_rd[dl$credit_proper]) else NA_real_
    map_dfr(classes,function(cl) {
      z<-dl |> filter(creditor_class==cl)
      v<-if(nrow(z)) sum_known(z$amount_rd) else 0
      cv<-if(any(z$credit_proper)) sum_known(z$amount_rd[z$credit_proper]) else 0
      tibble(version,period_type=periodvar,period=p,creditor_class=cl,n_inventories=nrow(f),
        n_with_liabilities_section=length(eligible),n_without_liabilities_section=sum(!f$has_liabilities_section),
        n_estates_owing=n_distinct(z$document_id),n_liability_lines=nrow(dl),n_unparsed_amounts=sum(is.na(dl$amount_rd)),
        class_amount_rd=v,total_liabilities_rd=den,share_total_liabilities=ratio(v,den),denominator_excluding_internal_rd=netden,share_excluding_internal=if(cl=="estate_internal_noncredit") NA_real_ else ratio(v,netden),
        class_credit_rd=cv,total_credit_proper_rd=cd,share_credit_proper=ratio(cv,cd))
    })
  })
}
mooc<-docs |> filter(source=='MOOC8')
accepted<-unique(links$document_id[links$link_status=='accepted_hand_link'&links$inventory_recovered])
candidate_ids<-unique(links$document_id[links$inventory_recovered])
shares<-map_dfr(c('decade','regime'),function(p) bind_rows(sharetab(mooc,'all_MOOC8',p),
  sharetab(mooc |> filter(document_id %in% accepted),'register_accepted_hand_links',p),
  sharetab(mooc |> filter(document_id %in% candidate_ids),'register_accepted_plus_proposed_sensitivity',p)))
# Development audit sample (seed 741118): every deaconry-word line plus a
# class-balanced random draw up to 250 lines; assessment columns are blank.
set.seed(741118)
mandatory<-lines |> filter(deaconry_word)
rest<-lines |> filter(!line_id %in% mandatory$line_id) |> group_by(creditor_class) |> mutate(random=runif(n()),class_rank=rank(random)) |> ungroup() |>
  arrange(class_rank,random) |> slice_head(n=max(0,250-nrow(mandatory))) |> select(-random,-class_rank)
audit<-bind_rows(mandatory,rest) |> mutate(audit_sampling=if_else(deaconry_word,'all_deaconry_word_lines','random_within_class_balanced_allocation'),
  checker_creditor_class=NA_character_,checker_amount_rd=NA_real_,checker_debt_type=NA_character_,checker_notes=NA_character_)
stopifnot(!anyDuplicated(lines$line_id),!anyDuplicated(docs$document_id),all(deacons$line_id %in% lines$line_id),
  all(is.na(lines$amount_rd)|lines$amount_rd>=0),nrow(audit)==max(250,nrow(mandatory)))
write_csv(lines,file.path(out,'probate_liability_lines_v3.csv'),na='')
write_csv(deacons,file.path(out,'probate_deaconry_debts_v3.csv'),na='')
write_csv(shares,file.path(out,'probate_creditor_shares_v3.csv'),na='')
write_csv(links,file.path(out,'probate_register_links_v3.csv'),na='')
write_csv(audit,file.path(out,'probate_audit_sample_v3.csv'),na='')
md<-function(x) {
  x<-as.data.frame(x); if(!nrow(x)) return('(No observations.)')
  x[]<-lapply(x,function(v) if(is.numeric(v)) ifelse(is.na(v),'NA',format(round(v,4),trim=TRUE,scientific=FALSE)) else ifelse(is.na(v),'NA',as.character(v)))
  x[]<-lapply(x,function(v) str_squish(gsub('|',' / ',v,fixed=TRUE)))
  c(paste0('| ',paste(names(x),collapse=' | '),' |'),paste0('| ',paste(rep('---',ncol(x)),collapse=' | '),' |'),apply(x,1,function(v) paste0('| ',paste(v,collapse=' | '),' |')))
}
# NOTE: the objects from here to the Cleeff test (validation, counts, late, sens,
# distribution, co, inst, rates, arr, coverage_report, flags, period_shares,
# period_results, parse_coverage, wording, roles, omitted_mentions) are computed but
# never written or reported: unused diagnostics.
handcheck<-links |> filter(link_status=='accepted_hand_link') |> group_by(register_row) |> summarise(parseable=any(!is.na(refs)),recovered=any(inventory_recovered),deaconry=any(any_deaconry_debt),cape=any(cape_town_debt),.groups='drop')
est<-deacons |> distinct(document_id,.keep_all=TRUE)
validation<-tibble(measure=c('Hand-linked register rows','Parseable hand-linked register rows','Hand-linked rows recovered as inventories','Hand-linked rows with any deaconry debt','Hand-linked rows with Cape Town deaconry debt','Proposed additional register-inventory pairs','Latest year of any deaconry debt','Deaconry debt estates','Deaconry debt lines','Audit rows'),
  value=c(nrow(handcheck),sum(handcheck$parseable),sum(handcheck$recovered),sum(handcheck$deaconry),sum(handcheck$cape),nrow(proposals),max(deacons$year,na.rm=TRUE),nrow(est),nrow(deacons),nrow(audit)))
counts<-deacons |> distinct(document_id,decade,creditor_class) |> count(decade,creditor_class,name='estates') |> complete(decade,creditor_class=c('deaconry_cape_town','deaconry_stellenbosch','deaconry_drakenstein','deaconry_other_named','deaconry_unassigned'),fill=list(estates=0)) |> pivot_wider(names_from=creditor_class,values_from=estates,values_fill=0) |> arrange(decade)
late<-docs |> filter(is.na(year)|year<=1834) |> group_by(source,decade) |> summarise(inventories=n(),with_liabilities_section=sum(has_liabilities_section),without_liabilities_section=sum(!has_liabilities_section),.groups='drop')
sens<-map_dfr(c('all_recorded','exclude_explicit_trade_service_fees_and_inheritance','credit_proper_only'),function(k) {
  z<-debt |> filter(source=='MOOC8'); if(k=='credit_proper_only') z<-z |> filter(credit_proper)
  if(k=='exclude_explicit_trade_service_fees_and_inheritance') z<-z |> filter(is.na(noncredit_type))
  tibble(scope=k,parsed_lines=sum(!is.na(z$amount_rd)),unparsed_lines=sum(is.na(z$amount_rd)),total_rd=sum_known(z$amount_rd),
    all_deaconries_rd=sum_known(z$amount_rd[str_starts(z$creditor_class,'deaconry_')]),
    cape_town_rd=sum_known(z$amount_rd[z$creditor_class=='deaconry_cape_town']))
}) |> mutate(all_deaconries_share=ratio(all_deaconries_rd,total_rd),cape_town_share=ratio(cape_town_rd,total_rd))
distribution<-map_dfr(c('n_other_creditor_names','deaconry_share_liabilities','deaconry_share_credit'),function(v) {
  q<-quantile(est[[v]],c(0,.25,.5,.75,1),na.rm=TRUE)
  tibble(measure=v,n_available=sum(!is.na(est[[v]])),minimum=q[1],p25=q[2],median=q[3],p75=q[4],maximum=q[5])
})
co<-tibble(cocreditor=c('orphan_chamber','lombard_bank'),estates=c(sum(est$orphan_chamber_cocreditor),sum(est$lombard_bank_cocreditor)),denominator=nrow(est))
inst<-deacons |> count(regime,instrument,name='lines')
rates<-deacons |> group_by(regime) |> summarise(lines=n(),interest_mentions=sum(interest_mentioned),stated_rates=sum(!is.na(stated_rate)),rates=collapse(as.character(stated_rate)),.groups='drop')
arr<-deacons |> group_by(regime) |> summarise(lines=n(),arrears_lines=sum(arrears),duration_known=sum(!is.na(arrears_months)),median_months=if(all(is.na(arrears_months))) NA_real_ else median(arrears_months,na.rm=TRUE),maximum_months=if(all(is.na(arrears_months))) NA_real_ else max(arrears_months,na.rm=TRUE),.groups='drop')
coverage_report<-docs |> group_by(source) |> summarise(inventories=n(),with_liabilities_section=sum(has_liabilities_section),without_liabilities_section=sum(!has_liabilities_section),missing_year=sum(is.na(year)),.groups='drop')
flags<-lines |> count(source,amount_basis,parse_flags,sort=TRUE)
period_shares<-shares |> filter(version=='all_MOOC8',period_type=='regime') |>
  mutate(lender_group=case_when(str_starts(creditor_class,'deaconry_')~'poor_fund',
    creditor_class=='orphan_chamber'~'orphan_chamber',creditor_class=='private_individual'~'private',TRUE~'other')) |>
  group_by(period,lender_group) |> summarise(parsed_amount_rd=sum_known(class_amount_rd),
    denominator_rd=first(total_liabilities_rd),unparsed_lines=first(n_unparsed_amounts),.groups='drop') |>
  mutate(share=ratio(parsed_amount_rd,denominator_rd))
# Regression test from the authors' reading: Nicolaas Cleev, MOOC8/2.15 (1708), owes
# the Cape Town deaconry f200 and Stellenbosch f400, and is hand-linked to the
# register.
cleeff<-deacons |> filter(archive_key=='MOOC8/2.15') |>
  select(archive_ref_raw,year,deceased_names,creditor_class,text,raw_amounts,amount_guilders,amount_rd)
cleeff_links<-links |> filter(archive_key=='MOOC8/2.15') |>
  select(register_row,borrower_name,loan_year,register_amount_raw,hand_reference,link_status,inventory_recovered)
stopifnot(any(cleeff$creditor_class=='deaconry_cape_town' & cleeff$amount_guilders==200,na.rm=TRUE),
  any(cleeff$creditor_class=='deaconry_stellenbosch' & cleeff$amount_guilders==400,na.rm=TRUE),
  any(cleeff_links$inventory_recovered & cleeff_links$link_status=='accepted_hand_link'))
omitted_mentions<-l0 |> filter(document_id %in% d$document_id,
  has(text,'diacon[ijyea]|diakon[ijye]|deaconij'),!line_id %in% lines$line_id) |>
  left_join(docs |> select(document_id,archive_ref_raw),by='document_id')
period_results<-shares |> filter(version=='all_MOOC8',period_type=='regime',n_estates_owing>0) |>
  select(period,creditor_class,class_amount_rd,share_total_liabilities,share_excluding_internal)
parse_coverage<-debt |> group_by(source,regime) |> summarise(lines=n(),unparsed=sum(is.na(amount_rd)),unparsed_share=mean(is.na(amount_rd)),
  deaconry_lines=sum(str_starts(creditor_class,'deaconry_')),deaconry_unparsed=sum(str_starts(creditor_class,'deaconry_') & is.na(amount_rd)),
  deaconry_unparsed_share=ratio(deaconry_unparsed,deaconry_lines),.groups='drop')
wording<-map_dfr(c(obligatie='oblig|\\bobl[.:]',schepenkennis=schepen_pattern,verband='verband',kusting='kusting|custing',borg='\\bborg|surety|guarant',
  capital_and_interest='(?:capitaal|kapitaal).{0,15}(?:intrest|interest|renten)',interest='intrest|interest|rente',elapsed_interest='verloo?pen|agterstall|achterstall|veragter|ten agteren|ten achteren|onbetaald|unpaid|restant.*int'),function(p) {
    z<-deacons |> filter(has(text,p)); tibble(pattern=p,lines=nrow(z),estates=n_distinct(z$document_id),examples=paste(head(z$text,3),collapse=' || '))
  },.id='wording')
# NOTE: this file is overwritten by link_reconciliation further below.
link_detail<-links |> filter(link_status=='accepted_hand_link') |> select(register_row,borrower_name,archive_ref_raw,loan_year,register_amount_guilders,register_amount_rd,year,amount_still_owed_cape_town_rd,amount_owed_all_deaconries_rd,years_loan_to_inventory)
write_csv(link_detail,file.path(out,'probate_accepted_link_comparison_v3.csv'),na='')
roles<-est |> mutate(recorded_role=case_when(is.na(deaconry_share_liabilities)~'amount_unknown',n_other_creditor_names==0~'sole_recorded_creditor',deaconry_share_liabilities>=0.5~'main_at_least_half',TRUE~'minor_under_half')) |> count(recorded_role)
# Final outputs use claim units, explicit denominators and an untouched holdout.
# ------------------------------------------------------------------------------
# 8. Headline shares, incidence and claims
# ------------------------------------------------------------------------------
# credit: debt lines for headlines, excluding MOOC8/46.28 (exact reference match),
# probable deaconry identifications, excluded and estate-internal lines.
group_class<-function(x) case_when(str_starts(x,'deaconry_')~'deaconry',x=='private_individual'~'private',x %in% c('lombard_bank','lombard_discount_bank')~'banks',TRUE~x)
credit<-lines |> filter(coalesce(archive_ref_raw!='MOOC8/46.28',TRUE),coalesce(deaconry_confirmation!='probable',TRUE),!excluded_non_debt,!creditor_class %in% c('estate_internal_noncredit','administrative_passthrough'),
  regime %in% c('to_1794','1795_1805','1806_1834')) |> mutate(group=group_class(creditor_class))
# Share cleaning is separate from incidence/claim units: repeated priced lines
# across witnesses must not count twice, but do not delete an estate event.
share_credit<-credit |> filter(source=='MOOC8') |>
  mutate(base=str_remove(archive_ref_raw,'(\\s*1/2)?[a-z]?$'),amt=round(amount_rd,1))
duplicate_witness<-share_credit |> filter(amount_rd>0) |> group_by(base,amt) |>
  filter(n_distinct(document_id)>1) |> arrange(archive_ref_raw,.by_group=TRUE) |>
  filter(document_id!=first(document_id)) |> ungroup()
write_csv(duplicate_witness,file.path(out,'probate_duplicate_witness_lines_v3.csv'))
# share_drop: memoranda ('p.m.', 'pro memorie', 'nota bene'), signature formulae,
# receivables ('ten laste van' a third party, 'te goed hebbende' = having to its
# credit, 'uitstaande' = outstanding), net or carried totals ('zuiver', 'saldo',
# 'transport', 'te zamen'), and duplicate witnesses of the same priced line.
share_credit<-share_credit |> mutate(
  share_drop=has(text,'^\\s*(p:?\\s?m[:.]|pro memori|nota\\b|n:?b[:.]|aldus|wij onderge|wy onderge|ik onderge|compareerde|op heden|en dewijl|bovenstaande somma|erfgenamen|staat en inventaris|inventaris)') |
    has(text,'(ten|ter) lasten? (?!van (de|den) (overl|boedel))|debet aan den boedel|te goed hebbende|u[iy]j?tstaande|\\bdebet over|op de weeskamer te goed') |
    (group=='private' & has(text,'^\\s*van ')) |
    (group %in% c('unclear','private') & has(text,'zuiver|suiver|suijver|zuijver|suyver|saldo|rendeer|transport|^\\s*somma|bedraag|^\\s*te ?zamen|^\\s*tesamen|totaal|^\\s*total|blijft|blyft|makende|amount of debts|massa') &
      !has(text,'^\\s*(vold[a-z:]*\\s*)?(aan|to |an |betaald|paid|settled|over zo)')) | line_id %in% .env$duplicate_witness$line_id,
  group=if_else(group=='orphan_chamber' & has(text,'boedel van|aan de boedel'),'private',group))
write_csv(share_credit |> filter(share_drop),file.path(out,'probate_share_cleaning_drops_v3.csv'))
share_credit<-share_credit |> filter(!share_drop)
# Four scenarios: sterling lines in or out x unclear creditors as own class or
# dropped. ranges are the min and max across them.
# LIMITATION: nominal shares of recorded liabilities, not market shares and not
# confidence intervals; the unclear class is 8-14% of recorded debt.
scenarios<-crossing(include_sterling=c(FALSE,TRUE),unclear_allocation=c('own_class','dropped')) |>
  pmap_dfr(function(include_sterling,unclear_allocation) {
    z<-share_credit |> filter(include_sterling|!sterling_converted,unclear_allocation=='own_class'|group!='unclear')
    den<-z |> group_by(regime) |> summarise(denominator_rd=sum(amount_rd,na.rm=TRUE),.groups='drop')
    bind_rows(z |> group_by(regime,group) |> summarise(amount_rd=sum(amount_rd,na.rm=TRUE),.groups='drop'),
      z |> filter(creditor_class=='deaconry_cape_town') |> group_by(regime) |> summarise(group='cape_town_subset',amount_rd=sum(amount_rd,na.rm=TRUE),.groups='drop')) |>
      left_join(den,by='regime') |> mutate(share=amount_rd/denominator_rd,include_sterling,unclear_allocation,include_passthrough=FALSE,include_internal=FALSE)
  })
ranges<-scenarios |> group_by(regime,group) |> summarise(share_min=min(share),share_max=max(share),.groups='drop')
write_csv(scenarios,file.path(out,'probate_share_scenarios_v3.csv'))
write_csv(ranges,file.path(out,'probate_share_ranges_v3.csv'))
# NOTE: overwrites the sharetab() output written to this file above.
write_csv(ranges,file.path(out,'probate_creditor_shares_v3.csv'))
# Count incidence: any recorded named debt, with priced-only and unclear-inclusive
# denominator sensitivities. Each estate counts once for each creditor class.
# LIMITATION: incidence = estates owing a class / inventories with a priced named debt
# (headline); 'named' and 'any_priced' are sensitivity denominators. Company and
# government amounts after 1806 are unreliable (verifier money-weighted precision 0.70).
inc_base<-credit |> filter(source=='MOOC8',
    !has(text,'^\\s*(p:?\\s?m[:.]|pro memori|nota\\b|n:?b[:.]|aldus|wij onderge|wy onderge|ik onderge|compareerde|op heden|en dewijl|bovenstaande somma|erfgenamen|staat en inventaris|inventaris)'),
    !has(text,'(ten|ter) lasten? (?!van (de|den) (overl|boedel))|debet aan den boedel|te goed hebbende|u[iy]j?tstaande|\\bdebet over|op de weeskamer te goed'),
    !(group=='private' & has(text,'^\\s*van '))) |>
  mutate(group=if_else(group=='orphan_chamber' & has(text,'boedel van|aan de boedel'),'private',group)) |>
  group_by(document_id,regime,decade) |>
  summarise(named=any(group!='unclear'),priced_named=any(group!='unclear'&coalesce(amount_rd>0,FALSE)),
    any_priced=any(coalesce(amount_rd>0,FALSE)),
    private=any(group=='private'),orphan_chamber=any(group=='orphan_chamber'),deaconry=any(group=='deaconry'),banks=any(group=='banks'),
    private_priced=any(group=='private'&coalesce(amount_rd>0,FALSE)),orphan_chamber_priced=any(group=='orphan_chamber'&coalesce(amount_rd>0,FALSE)),
    deaconry_priced=any(group=='deaconry'&coalesce(amount_rd>0,FALSE)),banks_priced=any(group=='banks'&coalesce(amount_rd>0,FALSE)),.groups='drop')
incidence<-map_dfr(c('regime','decade'),function(p) map_dfr(c('named','priced_named','any_priced'),function(den) {
  z<-inc_base |> filter(.data[[den]])
  map_dfr(c('private','orphan_chamber','deaconry','banks'),function(cl) z |> group_by(period=.data[[p]]) |>
    summarise(indebted_inventories=n(),owing=sum(.data[[if(den=='named')cl else paste0(cl,'_priced')]]),.groups='drop') |>
    mutate(creditor_group=cl,period_type=p,denominator=den,incidence=owing/indebted_inventories))
}))
coverage_decade<-docs |> filter(source=='MOOC8',year<=1834) |> group_by(decade) |>
  summarise(inventories=n(),with_liabilities_section=sum(has_liabilities_section,na.rm=TRUE),.groups='drop')
incidence<-incidence |> left_join(coverage_decade,by=c('period'='decade'))
write_csv(incidence,file.path(out,'probate_creditor_incidence_v3.csv'))
write_csv(coverage_decade,file.path(out,'probate_liability_coverage_v3.csv'))
# Anchor IDs are followed recursively so multi-line interest/security clauses
# belong to one claim. Neither notes nor excluded rows enter denominators.
# Claims (anchor line plus continuation lines). The instrument, interest and security
# tables written here are replaced by finish_probate_reports().
# LIMITATION: absence of security or surety wording does not show a loan was unsecured.
claims_lines<-credit |> filter(group!='unclear') |> mutate(anchor=coalesce(continuation_of_line,line_id))
for(k in 1:5) claims_lines$anchor<-coalesce(claims_lines$anchor[match(claims_lines$anchor,claims_lines$line_id)],claims_lines$anchor)
claims<-claims_lines |> group_by(document_id,anchor) |> summarise(source=first(source),archive_ref_raw=first(archive_ref_raw),year=first(year),decade=first(decade),regime=first(regime),
  group=first(group),creditor_class=first(creditor_class),source_line_ids=collapse(line_id),claim_text=paste(text,collapse=' || '),amount_rd=sum_known(amount_rd),.groups='drop') |>
  mutate(instrument=case_when(has(claim_text,'kusting|custing')~'kustingbrief',
    has(claim_text,schepen_pattern)~'schepenkennis',
    has(claim_text,'oblig|\\bobl[.:]')~'obligatie',has(claim_text,'wees.*kenni|bank.*kenni|bond|mortgage|briefje|handschrift|schuldbew')~'other',TRUE~'none_stated'),
    security_wording=has(claim_text,'verban[dt]|hypot|ypote|ipote|mortgage|onderpand|verpand'),
    surety_wording=has(claim_text,'(?<![a-z])borg(e|en|tocht|togt|togte|stelling|s)?(?![a-z])|surety|sureties') & !has(claim_text,'over borgtogt voor|over borgtocht voor'),
    interest_owing=has(claim_text,'int[e]?r[e]?s+[te]*|intrest|interessen|renten?|interest') & !has(claim_text,'zonder (beding van )?(int|rent)|sonder (int|rent)|without interest'))
write_csv(claims,file.path(out,'probate_claims_v3.csv'))
security<-map_dfr(c('decade','regime'),function(p) {
  z<-claims |> mutate(period=.data[[p]])
  bind_rows(z |> count(group,period,instrument,name='with_wording') |> group_by(group,period) |> mutate(claims=sum(with_wording)) |> ungroup() |> rename(term=instrument) |> mutate(measure='instrument'),
    map_dfr(c('security_wording','surety_wording'),function(f) z |> group_by(group,period) |> summarise(claims=n(),with_wording=sum(.data[[f]]),.groups='drop') |> mutate(term=f,measure='wording'))) |>
    mutate(period_type=p,share=with_wording/claims)
})
write_csv(security,file.path(out,'probate_security_comparison_v3.csv'))
interest<-map_dfr(c('claim','inventory'),function(level) {
  z<-if(level=='claim') claims else claims |> group_by(group,regime,document_id) |> summarise(interest_owing=any(interest_owing),.groups='drop')
  bind_rows(z |> group_by(group,regime) |> summarise(denominator=n(),with_interest=sum(interest_owing),.groups='drop'),
    z |> group_by(group) |> summarise(regime='all',denominator=n(),with_interest=sum(interest_owing),.groups='drop')) |> mutate(level,share=with_interest/denominator)
})
write_csv(interest,file.path(out,'probate_interest_owing_v3.csv'))
# Arrears durations: stated or date-derived months (first series); adjudicated
# capital-plus-interest decompositions at an assumed 6% (second series).
arrears_estates<-deacons |> filter(!is.na(arrears_months)) |> group_by(document_id,archive_ref_raw) |>
  summarise(months=max(arrears_months),source_line_ids=collapse(line_id),basis=collapse(arrears_basis),.groups='drop') |> mutate(series='stated_date_or_separately_priced_interest')
implied_estates<-deacons |> filter(!is.na(implied_additional_months),!document_id %in% arrears_estates$document_id) |>
  group_by(document_id,archive_ref_raw) |> summarise(months=max(implied_additional_months),source_line_ids=collapse(line_id),.groups='drop') |>
  mutate(series='implied_capital_plus_interest',basis='Adjudicated principal/interest decomposition at assumed 6%; see hand-adjudication evidence')
write_csv(bind_rows(arrears_estates,implied_estates),file.path(out,'probate_arrears_estates_v3.csv'))
arrears_summary<-bind_rows(arrears_estates,implied_estates) |> group_by(series) |> summarise(estates=n(),median_months=median(months),q25=quantile(months,.25),q75=quantile(months,.75),maximum=max(months),.groups='drop')
# Reconcile every corrected link to the round-two unit-only baseline.
reference<-if(v3_has_verifiers('probate'))read_csv(file.path(out,'verification/round2_probate/r2p_register_probate_rd_comparison.csv'),show_col_types=FALSE) else tibble(register_row=double(),archive_ref_raw=character(),cmp_correct=character(),principal_rd=double(),reg_rd_correct=double())
link_reconciliation<-links |> left_join(reference |> select(register_row,archive_ref_raw,round2_comparison=cmp_correct,round2_principal_rd=principal_rd,round2_register_rd=reg_rd_correct),by=c('register_row','archive_ref_raw')) |>
  mutate(change_reason=case_when(link_status=='rejected_identity'~'Adjudicated household/debt misidentification',
    coalesce(abs(register_principal_rd-round2_register_rd)>.5,FALSE)~'Register principal separated from accrued interest; adjudication evidence',
    coalesce(abs(principal_rd-round2_principal_rd)>.5,FALSE)~'Probate principal separated from interest or source amount revised',
    principal_comparison!=round2_comparison~'Changed eligibility or amount parsing',TRUE~'No change to round-two unit-corrected result'))
write_csv(link_reconciliation,file.path(out,'probate_accepted_link_comparison_v3.csv'))
write_csv(link_reconciliation,file.path(out,'probate_register_reconciliation_v3.csv'))
usable_links<-links |> filter(link_status=='accepted_hand_link',!is.na(principal_rd),years_loan_to_inventory>=0)
link_summary<-usable_links |> count(principal_comparison)
# Confirmed ledger aliases and probable aliases are separate from explicit wording.
deacon_counts<-deacons |> mutate(deaconry_confirmation=coalesce(deaconry_confirmation,'explicit_deaconry_wording')) |>
  distinct(document_id,decade,year,creditor_class,deaconry_confirmation) |> group_by(decade,creditor_class,deaconry_confirmation) |>
  summarise(estates=n_distinct(document_id),last_year=max(year,na.rm=TRUE),.groups='drop')
write_csv(deacon_counts,file.path(out,'probate_deaconry_counts_v3.csv'))
confirmation_summary<-bind_rows(deacons,probable_deacons) |> mutate(confirmation=coalesce(deaconry_confirmation,'explicit_deaconry_wording')) |>
  distinct(document_id,confirmation) |> count(confirmation,name='estates') |>
  complete(confirmation=c('explicit_deaconry_wording','confirmed_by_ledger','probable'),fill=list(estates=0L))
write_csv(confirmation_summary,file.path(out,'probate_deaconry_confirmation_v3.csv'))
church_search<-church_search |> mutate(classification=coalesce(lines$deaconry_confirmation[match(line_id,lines$line_id)],classification))
write_csv(church_search,file.path(out,'probate_church_name_search_v3.csv'))
# Fresh seed and unused lines only. Earlier assessed and adjudicated source lines
# cannot enter the new holdout; all assessment fields remain blank.
# Previously assessed line IDs (verifier samples) and adjudicated lines are excluded
# from the new holdout. Seed 20261122; stratified by class x regime.
prior_paths<-c(file.path(out,'verification',c('fresh_sample_200_assessment.csv','audit_sample_250_assessment.csv','deaconry_debt_line_assessment.csv')),
  file.path(out,'verification/round2_probate/r2p_sample300_assessment.csv'))
previous_ids<-unique(c(read_csv(file.path(out,'probate_prior_assessed_line_ids_v3.csv'),show_col_types=FALSE)$line_id,adj$line_id))
pop<-lines |> filter(source=='MOOC8',regime %in% c('to_1794','1795_1805','1806_1834'),!line_id %in% previous_ids) |>
  mutate(stratum_class=case_when(str_starts(creditor_class,'excluded')~'excluded',str_starts(creditor_class,'deaconry')~'deaconry',TRUE~creditor_class))
set.seed(20261122)
sample<-pop |> group_by(stratum_class,regime) |> mutate(random=runif(n()),stratum_N=n()) |> arrange(random,.by_group=TRUE) |>
  mutate(within_stratum_rank=row_number()) |> ungroup() |> arrange(within_stratum_rank,random) |> slice_head(n=200) |>
  group_by(stratum_class,regime) |> mutate(stratum_n=n(),inclusion_probability=stratum_n/stratum_N) |> ungroup() |>
  mutate(context=map_chr(line_id,function(id) {j<-match(id,l0$line_id);if(is.na(j))return('');d<-l0$document_id[j];k<-l0$line_order[j];z<-l0 |> filter(document_id==d,between(line_order,k-3,k+3));paste(z$line_order,z$text,collapse=' || ')}),
    assessment_is_debt=NA_character_,assessment_creditor_class=NA_character_,assessment_amount_rd=NA_real_,assessment_notes=NA_character_) |> select(-random)
stopifnot(nrow(sample)==200,!any(sample$line_id %in% previous_ids))
write_csv(sample,file.path(out,'probate_fresh_validation_sample_v3.csv'),na='')
# Withdraw old in-sample precision claims explicitly, without scoring the holdout.
write_csv(tibble(status='withdrawn_in_sample',reason='Development samples shaped rules; no precision-after estimate is valid. Fresh seed 20261122 sample awaits independent assessment.'),file.path(out,'probate_classification_precision_v3.csv'))

# Rule-only counterfactual: re-source this file into environment cf with no_adj = TRUE.
# It reuses l0, native_all, amounts and ledger_rows from this run (found in the
# global environment), applies no adjudication, and writes nothing. The differences
# are written as probate_adjudication_effects/_counterfactual/_reliance_v3.csv.
# NOTE: root is an absolute path, so the copy sourced is always the one at that path.
if(!without_adjudication) {
  message('Running complete rule-only counterfactual in memory (no writes)')
  cf<-new.env(parent=globalenv());cf$no_adj<-TRUE
  sys.source(file.path(root,'src/R/74_build_probate_credit_v3.R'),envir=cf)
  cf_counts<-bind_rows(deacons |> mutate(run='with_adjudication'),cf$deacons |> mutate(run='without_adjudication')) |>
    group_by(run,creditor_class) |> summarise(estates=n_distinct(document_id),amount_rd=sum(amount_rd,na.rm=TRUE),last_year=max(year,na.rm=TRUE),.groups='drop')
  cf_summary<-bind_rows(tibble(run='with_adjudication',estates=n_distinct(deacons$document_id),arrears_estates=nrow(arrears_estates),usable_links=nrow(usable_links)),
    tibble(run='without_adjudication',estates=n_distinct(cf$deacons$document_id),arrears_estates=nrow(cf$arrears_estates),usable_links=nrow(cf$usable_links)))
  cf_links<-bind_rows(usable_links |> mutate(run='with_adjudication'),cf$usable_links |> mutate(run='without_adjudication')) |> count(run,principal_comparison)
  effects<-full_join(lines |> select(line_id,document_id,creditor_class,amount_rd,year),cf$lines |> select(line_id,document_id,creditor_class,amount_rd,year),by='line_id',suffix=c('_with','_without')) |>
    mutate(class_changed=coalesce(creditor_class_with,'absent')!=coalesce(creditor_class_without,'absent'),
      amount_changed=coalesce(abs(amount_rd_with-amount_rd_without)>1/48,is.na(amount_rd_with)!=is.na(amount_rd_without)),
      year_changed=coalesce(year_with!=year_without,is.na(year_with)!=is.na(year_without)),
      presence_changed=is.na(document_id_with)!=is.na(document_id_without)) |>
    filter(class_changed|amount_changed|year_changed|presence_changed)
  write_csv(effects,file.path(out,'probate_adjudication_effects_v3.csv'))
  write_csv(bind_rows(cf_counts |> mutate(row_type='congregation'),cf_summary |> mutate(row_type='overall'),cf_links |> mutate(row_type='links')),file.path(out,'probate_adjudication_counterfactual_v3.csv'))
  reliance<-tibble(measure=c('Source-specific adjudication rows','Estate identities/presence affected','Estates with changed class/congregation','Line amounts changed','Estate years changed','Accepted-link results or eligibility changed'),
    n=c(nrow(adj),n_distinct(coalesce(effects$document_id_with,effects$document_id_without)[effects$presence_changed]),
      n_distinct(coalesce(effects$document_id_with,effects$document_id_without)[effects$class_changed]),sum(effects$amount_changed),
      n_distinct(coalesce(effects$document_id_with,effects$document_id_without)[effects$year_changed]),
      nrow(full_join(links |> select(register_row,archive_ref_raw,link_status,principal_comparison,identity),cf$links |> select(register_row,archive_ref_raw,link_status,principal_comparison,identity),
        by=c('register_row','archive_ref_raw'),suffix=c('_with','_without')) |> filter(coalesce(link_status_with,'absent')!=coalesce(link_status_without,'absent')|coalesce(principal_comparison_with,'absent')!=coalesce(principal_comparison_without,'absent')|coalesce(identity_with,'absent')!=coalesce(identity_without,'absent')))))
  write_csv(reliance,file.path(out,'probate_adjudication_reliance_v3.csv'))
  finish_probate_reports()
}
