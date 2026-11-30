local({
 a<-grep('^--file=',commandArgs(FALSE),value=TRUE)
 p<-if(length(a))dirname(normalizePath(sub('^--file=','',a[1]),winslash='/',mustWork=FALSE)) else getwd()
 candidates<-c(file.path(Sys.getenv('CHURCH_CREDIT_ROOT'),'src/R/config_v3.R'),file.path(p,'config_v3.R'),file.path(p,'src/R/config_v3.R'),file.path(getwd(),'src/R/config_v3.R'))
 hit<-candidates[file.exists(candidates)];if(!length(hit))stop('Cannot find config_v3.R; set CHURCH_CREDIT_ROOT.')
 source(hit[1],local=.GlobalEnv)
})
# =========================================================================================
# 73_build_debtor_panel_v3.R -- debtor account-years, register classification, build log
# =========================================================================================
# Purpose: turn the parsed debtor accounts of the Cape Town deaconry account books into a
#   panel of debtor account-years with checked balances and receipts, link account-years
#   into borrower spells, classify each of the 800 loan-register entries (Loans.xlsx) as a
#   new cash advance, takeover of an existing debt, or carried balance, and write the
#   parse log, review queue and a first LEDGER_BUILD_REPORT.md. The checking, receipt
#   allocation and linking rules themselves live in 73_checked_postings_v3.R and
#   73_repair_panel_v3.R; later products live in 73_round2_products_v3.R.
# Pipeline position: run order 3 of 76_run_ledger_pipeline_v3.R, after
#   71_inventory_ledger_geometry_v3.R and 72_build_fund_series_v3.R. The file is also
#   sourced (as a function library) by 73_rebuild_round3_v3.R (stage 5),
#   73_round3_products_v3.R, 76_round3_assertions_v3.R and other 76_* scripts.
#   Stage 5 replaces the panel and downstream products, but does not rerun finish_build_v3(),
#   and LEDGER_BUILD_REPORT.md is rewritten later by 76_round2/76_round3_validation.
# Run (from the project root): Rscript src/R/73_build_debtor_panel_v3.R --overwrite
#   --overwrite  replace existing outputs (write_new_v3() otherwise stops);
#   --check      suppress most writes; revision_report_v3 still writes its report.
# Inputs: output/data/archive_v2/church_archive_docx_rows_v2.csv.gz (transcribed rows of
#   the deaconry account books, GEM-K 1341-1365, DRC Archive, Stellenbosch, with raw cells
#   in cells_json); church_archive_document_inventory_v2.csv;
#   church_archive_year_coverage_v2.csv; church_archive_event_audit_v2.csv;
#   Loans.xlsx, sheet "Loans to Individuals (Alph.)";
#   output/data/v2/archive_verified_events_v2.csv (hand-verified register events, used
#   only after classification, for validation); pilot_fund_accounts_v3.csv and
#   pilot_debtor_accounts_v3.csv (outputs of the pilot parser 70_*, used as a regression
#   target); output/data/v3/ledger_build_cache_v3.rds (stage-2 cache, if valid).
# Outputs (output/data/v3/): debtor_account_years_v3.csv, debtor_spells_v3.csv,
#   register_entry_classification_v3.csv, ledger_parse_log_v3.csv,
#   ledger_review_queue_v3.csv, ledger_pilot_comparisons_v3.csv, LEDGER_BUILD_REPORT.md,
#   debtor_repaired_panel_cache_v3.rds, plus the files written by the sourced scripts
#   (debtor_posting_corrections_v3.csv, ledger_round4_institutional_exclusions_v3.csv,
#   debtor_excluded_nonloan_accounts_v3.csv, round-two products, revision report).
# Conventions: amounts are ledger guilders:stuivers:penningen (g + s/20 + p/320). The
#   ledger guilder is 1/3 rixdollar before 1 January 1744 and 1/2.4 from then (proven from
#   debtor/probate pairs), so a balance carried from 1743 into 1744 is multiplied by 0.8.
#   Transcribed amounts are never altered: the *_transcribed columns keep them and
#   corrections are written to *_checked columns with evidence. Missing ledger years are
#   never interpolated; a spell that meets a missing year is censored or linked across it.
# Packages: dplyr/tibble/readr (loaded by the sourced 71/72 scripts), stringr, jsonlite,
#   readxl (must already be installed; the script never installs packages).
# =========================================================================================
# Run 71, 72, 73 in order. --check recomputes without writing any output.
# Classifier never reads hand adjudication; validation reads it only afterwards.
source(file.path("src", "R", "72_build_fund_series_v3.R"))
# jv3(): serialise a posting table to JSON (one account-year's postings live in a JSON
# string column so that every line of evidence travels with the account-year).
jv3 <- function(x) as.character(jsonlite::toJSON(x, auto_unbox=TRUE, na="null"))
# read_entries_v3(): parse one account-year's posting JSON back into a data frame with
# columns side (debit/credit), date_raw, description_raw, folio_raw, amount_raw (the
# transcribed g:s:p string), amount (decimal guilders), category and counterparty.
read_entries_v3 <- function(x) {
  e <- jsonlite::fromJSON(x)
  if(is.data.frame(e)) return(e)
  # jsonlite decodes [] as list(), not a zero-row data frame.
  tibble(source_row_id=character(),row_index=integer(),side=character(),date_raw=character(),description_raw=character(),folio_raw=character(),amount_raw=character(),category=character(),amount=numeric(),counterparty=character())
}
# rates_v3(): explicit interest rates stated in the text, e.g. "a 6 p:cto" (at six per
# cent), "6 procent" or "5 %". key_v3() lowercases and turns punctuation into spaces, so
# "p:cto" becomes "p cto". Returns the distinct numbers; used only to report rates.
rates_v3 <- function(x) {
  k <- key_v3(x)
  m <- stringr::str_match_all(k, "([0-9]+)\\s*(?:p\\s*(?:cto|cent|ct)|procent|percent)")[[1]]
  pct <- stringr::str_match_all(x,"([0-9]+)\\s*%")[[1]]
  sort(unique(c(as.numeric(m[,2]),as.numeric(pct[,2]))))
}
# name_key_v3() here is a plain normalisation. NOTE: 73_checked_postings_v3.R redefines
# name_key_v3() (stripping widow, junior/senior and "nu/thans" suffixes) in the global
# environment when 73_repair_panel_v3.R is sourced, so every run in the pipeline
# classifies the register with that later definition, not this one.
# token_key_v3(): the same key with its words sorted, so "Smit Jan" matches "Jan Smit".
name_key_v3 <- function(x) key_v3(x) # No invented surname expansions or estate conflation.
token_key_v3 <- function(x) vapply(strsplit(name_key_v3(x)," +"),function(z) paste(sort(z),collapse=" "),character(1))
# -----------------------------------------------------------------------------------------
# build_panel_v3(): first-generation exact-name panel. Superseded by repair_panel_v3()
# (73_repair_panel_v3.R) and not called anywhere in the v3 pipeline; kept for reference.
# Input: build list b from build_funds_v3(). Output: list(debtors, spells, continuity,
# review). Spells link only an identical name key in consecutive years.
# -----------------------------------------------------------------------------------------
build_panel_v3 <- function(b) {
  d <- b$debtors |> arrange(year,document_id,header_row_index)
  d$normalised_name_key <- name_key_v3(d$raw_debtor_name)
  texts <- vapply(d$parsed_lines_json,function(x) paste(read_entries_v3(x)$description_raw,collapse=" | "),character(1))
  d$explicit_rate_percent <- vapply(texts,function(x)paste(rates_v3(x),collapse=";"),character(1))
  d$explicit_arrears_wording <- grepl("agterstall|achterstall|veragter",key_v3(texts))
  d$sonder_intrest <- grepl("[sz]onder (intrest|interest|rente)",key_v3(texts))
  d$doubtful_debt_wording <- grepl("dubieu|qua[ad]+e? schuld|kwa[ad]+e? schuld|insolvent|geabandon",key_v3(texts))
  d$instrument_words <- vapply(texts,function(x) paste(unique(stringr::str_extract_all(key_v3(x),"obligati[a-z]*|[ck]usting[a-z]*|sche[ep]+en ?kennis[a-z]*|borg[a-z]*|verband[a-z]*")[[1]]),collapse=";"),character(1))
  d$transfers_in_json <- vapply(d$parsed_lines_json,function(x){e<-read_entries_v3(x);if(!is.data.frame(e)) "[]" else jv3(e[e$category=="transfer_in",])},character(1))
  d$transfers_out_json <- vapply(d$parsed_lines_json,function(x){e<-read_entries_v3(x);if(!is.data.frame(e)) "[]" else jv3(e[e$category=="transfer_out",])},character(1))
  d$spell_id <- NA_character_
  review <- list(); continuity <- list()
  ledger_years <- b$annual$year[b$annual$quality!="missing"]
  for(i in seq_len(nrow(d))) {
    prev <- which(d$year==d$year[i]-1 & d$normalised_name_key==d$normalised_name_key[i])
    now <- which(d$year==d$year[i] & d$normalised_name_key==d$normalised_name_key[i])
    if(length(prev)==1 && length(now)==1) {
      d$spell_id[i] <- d$spell_id[prev]
      delta <- d$opening_balance[i]-d$closing_balance[prev]
      continuity[[length(continuity)+1L]] <- tibble(year=d$year[i],account_id=d$account_id[i], previous_account_id=d$account_id[prev],
        raw_name=d$raw_debtor_name[i], previous_closing=d$closing_balance[prev], opening=d$opening_balance[i], difference=delta)
    } else {
      d$spell_id[i] <- paste0("spell_",d$account_id[i])
      pool <- which(d$year==d$year[i]-1)
      if(length(pool)) {
        dist <- as.numeric(adist(d$normalised_name_key[i],d$normalised_name_key[pool])) / pmax(nchar(d$normalised_name_key[i]),nchar(d$normalised_name_key[pool]))
        candidates <- pool[dist<=0.22]
        if(length(candidates)) review[[length(review)+1L]] <- tibble(year=d$year[i],source_row_id=d$account_id[i],
          reason="Candidate consecutive-year name link; not joined", candidate_ids=paste(d$account_id[candidates],collapse=";"),
          impact_amount=max(c(0,d$opening_balance[i],d$closing_balance[candidates]),na.rm=TRUE), priority_class="name_link")
      }
    }
  }
  spells <- lapply(split(d,d$spell_id),function(x) {
    x<-arrange(x,year); a<-x[1,]; z<-x[nrow(x),]
    start_gap <- a$year>min(b$annual$year) && !(a$year-1)%in%ledger_years
    end_gap <- z$year<max(b$annual$year) && !(z$year+1)%in%ledger_years
    entry <- if(!is.na(a$transferred_in) && a$transferred_in>0) "transfer or takeover from a named debtor" else
      if(!is.na(a$new_advance) && a$new_advance>0 && (is.na(a$opening_balance)||a$opening_balance==0)) "new cash advance" else
      if(!is.na(a$opening_balance) && a$opening_balance>0) "opening balance at first surviving year" else "unclear"
    e<-read_entries_v3(z$parsed_lines_json)
    loss <- any(e$side=="credit" & grepl("dubieu|qua[ad]+e? schuld",key_v3(e$description_raw)))
    exit <- if(loss) "moved to doubtful debts" else if(!is.na(z$transferred_out) && z$transferred_out>0 && !is.na(z$closing_balance) && z$closing_balance==0) "transferred to a named successor" else
      if(!is.na(z$closing_balance) && z$closing_balance==0 && !is.na(z$principal_repaid) && z$principal_repaid>0) "repaid in full" else
      if(z$year==max(b$annual$year) && !is.na(z$closing_balance) && z$closing_balance>0) "still open at last year" else
      if(end_gap) "lost in a gap" else "unclear"
    bal<-c(x$opening_balance,x$closing_balance)
    tibble(spell_id=a$spell_id,normalised_name_key=a$normalised_name_key,raw_names=paste(unique(x$raw_debtor_name),collapse=";"),
      first_year=a$year,last_year=z$year,years_observed=nrow(x),start_censored_missing_ledger=start_gap,end_censored_missing_ledger=end_gap,
      start_at_corpus_boundary=a$year==min(b$annual$year),end_at_corpus_boundary=z$year==max(b$annual$year),
      entry_mode=entry,exit_mode=exit,entry_counterparty=a$transfer_counterparties,exit_counterparty=z$transfer_counterparties,
      peak_balance=if(all(is.na(bal))) NA_real_ else max(bal,na.rm=TRUE),
      mean_closing_balance=if(all(is.na(x$closing_balance))) NA_real_ else mean(x$closing_balance,na.rm=TRUE),
      years_with_unpaid_interest=sum(x$arrears_flag %in% TRUE),years_interest_status_unknown=sum(is.na(x$arrears_flag)),
      source_account_ids=paste(x$account_id,collapse=";"),source_row_ids=paste(x$source_row_ids,collapse=";"))
  }) |> bind_rows()
  list(debtors=d,spells=spells,continuity=bind_rows(continuity),review=bind_rows(review))
}

# -----------------------------------------------------------------------------------------
# classify_register_v3(p, b): classify each of the 800 rows of the loan register.
# Inputs: p = repaired panel from repair_panel_v3(); b = parsed build. Reads Loans.xlsx,
#   sheet "Loans to Individuals (Alph.)" (column names as typed in the workbook,
#   including the misspelling "FRIST NAMES"). AMOUNT (f) is in the guilders of the year
#   of entry, the same unit as that year's ledger, so no 1744 factor is applied here.
# Rule: join a register row to a ledger account of the SAME year only by an identical
#   normalised name key, or failing that identical sorted name tokens. If exactly one
#   account matches, the account's checked postings decide the class: a "new_advance" or
#   "capital_funding" posting = new advance; a positive "opening" = carried balance from
#   an earlier book; a "transfer_in" = takeover. Several modes give "composite", unless
#   exactly one relevant posting equals the register amount (within 1/640 guilder, i.e.
#   half a penning), which then decides. Fuzzy names (edit distance <= 0.30 of the
#   longer key) are only listed as candidates for review; they never classify.
# Output: one row per register entry (raw_loan_row_id = data-row number; register_row
#   adds one for the header row), with class, reason and the evidence postings as JSON.
# LIMITATION: exact-name matching gives low recall by design: spelling variants between
#   register and ledger leave entries "unclear"; register years with no parsed ledger
#   are "ledger year missing". Register takeover columns are kept as evidence only.
# -----------------------------------------------------------------------------------------
classify_register_v3 <- function(p,b) {
  if(!requireNamespace("readxl",quietly=TRUE)) stop("Installed readxl required; no installation attempted")
  raw <- readxl::read_excel(file.path(ledger_root,"Loans.xlsx"),sheet="Loans to Individuals (Alph.)",col_types="text",.name_repair="unique")
  # Hard-coded size check: the register workbook has exactly 800 data rows.
  stopifnot(nrow(raw)==800L)
  d <- p$debtors
  results<-lapply(seq_len(nrow(raw)),function(i) {
    r<-raw[i,]; nm<-paste(na.omit(c(r$`FRIST NAMES`,r$`SURNAME (PATRONYM)`)),collapse=" ")
    y<-suppressWarnings(as.integer(r$YEAR)); amount<-suppressWarnings(as.numeric(r$`AMOUNT (f)`))
    pool<-which(d$year==y); hit<-pool[d$normalised_name_key[pool]==name_key_v3(nm)]
    method<-"exact normalised name"
    if(!length(hit)) {hit<-pool[token_key_v3(d$raw_debtor_name[pool])==token_key_v3(nm)];method<-"exact name tokens"}
    # Fuzzy possibilities are review candidates only; no hand labels or archive
    # matching outputs enter the classifier.
    candidates<-integer()
    if(length(pool) && length(hit)!=1) {
      dis<-as.numeric(adist(name_key_v3(nm),d$normalised_name_key[pool]))/pmax(nchar(name_key_v3(nm)),nchar(d$normalised_name_key[pool]))
      candidates<-pool[dis<=0.30]
    }
    cls<-"unclear"; reason<-"No unique exact ledger account match"; evidence<-NA_character_; sid<-NA_character_; aid<-NA_character_
    absent<-is.na(y) || !(y %in% b$annual$year[b$annual$quality!="missing"])
    if(absent) {cls<-"ledger year missing";reason<-"No parsed ledger for register year (journal-only years distinguished in report)"}
    if(length(hit)==1 && !absent) {
      # Prefer the checked postings (checked_lines_json) written by repair_panel_v3().
      z<-d[hit,];e<-read_entries_v3(if('checked_lines_json' %in% names(z))z$checked_lines_json else z$parsed_lines_json)
      modes<-c(if(any(e$category=="new_advance")) "new advance",
        if(any(e$category=="opening" & !is.na(e$amount) & e$amount>0)) "opening balance",
        if(any(e$category=="transfer_in")) "takeover-transfer",
        if(any(e$category=='capital_funding')) 'new advance')
      # A register amount can isolate a unique relevant posting; otherwise
      # opening plus new money is composite, never forced to a single onset.
      if(!is.data.frame(e)) e<-b$entries[0,]; evidence_rows<-e[e$category %in% c("new_advance","opening","transfer_in","capital_funding"),]
      exact_amount<-evidence_rows[!is.na(evidence_rows$amount)&!is.na(amount)&abs(evidence_rows$amount-amount)<1/640,]
      if(nrow(exact_amount)==1) {
        modes<-c(new_advance="new advance",opening="opening balance",transfer_in="takeover-transfer",capital_funding='new advance')[exact_amount$category]
        evidence_rows<-exact_amount
      }
      cls<-if(length(unique(modes))>1) "composite" else if(length(modes)) unname(modes[1]) else "unclear"
      reason<-paste(method,if(nrow(exact_amount)==1) "and unique posting amount" else "with account-year posting types",sep="; ")
      evidence<-jv3(evidence_rows);sid<-z$spell_id;aid<-z$account_id
    }
    tibble(raw_loan_row_id=sprintf("loan_raw_alpha_%04d",i),register_row=i+1L,
      first_names=r$`FRIST NAMES`,surname=r$`SURNAME (PATRONYM)`,raw_name=nm,year=y,year_raw=r$YEAR,amount_raw=r$`AMOUNT (f)`,
      takes_over_debt_of=r$`TAKES OVER DEBT OF ?`,debt_taken_over_by=r$`DEBT TAKEN OVER BY`,reference=r$REF,
      matched_spell_id=sid,matched_account_id=aid,classification=cls,classification_reason=reason,evidence_rows_json=evidence,
      candidate_account_ids=paste(d$account_id[candidates],collapse=";"))
  }) |> bind_rows()
  stopifnot(nrow(results)==800,!anyDuplicated(results$raw_loan_row_id))
  results
}

# md_v3(): render a data frame as a Markdown table for the build reports (4 decimals).
md_v3 <- function(x) {
  if(!nrow(x)) return("None.")
  x<-as.data.frame(x)
  x[]<-lapply(x,function(z){if(is.numeric(z)) z<-ifelse(is.na(z),"NA",format(round(z,4),trim=TRUE,scientific=FALSE,digits=12));z<-as.character(z);z[is.na(z)]<-"NA";gsub("[\r\n|]"," ",z)})
  c(paste0("| ",paste(names(x),collapse=" | ")," |"),paste0("| ",paste(rep("---",ncol(x)),collapse=" | ")," |"),
    apply(x,1,function(z)paste0("| ",paste(z,collapse=" | ")," |")))
}

# validate_pilot_v3(b): regression test against the pilot parser (70_pilot_ledger_parser).
# Compares every numeric field of the pilot fund and debtor accounts for 1722 and 1750
# with the full parser; a match requires both NA or a difference below 1e-10.
validate_pilot_v3 <- function(b) {
  out<-list()
  for(type in c("fund","debtors")) {
    path<-if(type=="fund") "pilot_fund_accounts_v3.csv" else "pilot_debtor_accounts_v3.csv"
    old<-read_csv_v3(file.path(ledger_out,path));new<-b[[type]]
    ix<-match(old$account_id,new$account_id)
    cols<-names(old)[vapply(old,is.numeric,logical(1))]
    for(y in c(1722,1750)) for(col in cols) {
      k<-which(old$year==y);a<-old[[col]][k];z<-new[[col]][ix[k]]
      ok<-(is.na(a)&is.na(z))|(!is.na(a)&!is.na(z)&abs(a-z)<1e-10)
      out[[length(out)+1L]]<-tibble(year=y,type=type,measure=col,values_compared=length(k),exact_matches=sum(ok),
        target_sum=complete_sum_v3(a),parsed_sum=complete_sum_v3(z),difference=complete_sum_v3(z)-complete_sum_v3(a))
    }
  }
  bind_rows(out)
}

# -----------------------------------------------------------------------------------------
# finish_build_v3(b, p, reg): parse log, review queue, coverage, validation and the stage-3
# LEDGER_BUILD_REPORT.md; writes the five core CSVs. Diagnostics only: none of the tables
# built here feed an estimate, and later stages overwrite the report. The report text
# below describes this stage only and is partly superseded (e.g. it says scripts refuse
# to overwrite; the driver passes --overwrite).
# -----------------------------------------------------------------------------------------
finish_build_v3 <- function(b,p,reg) {
  logs<-b$parse_log
  # Every excluded source row is accounted for, including journals and variants.
  # Rows outside the parser: outside 1685-1829, the two duplicate 1711 copies
  # (kas_doc_0039/0040; kas_doc_0038 is kept as the single 1711 book), superseded
  # transcriptions, and journal or other non-ledger layouts.
  excluded<-b$all_rows |> anti_join(b$rows,by="source_row_id") |>
    transmute(year=document_year,document_id,source_document=archive_member,table_index,row_index,source_row_id,
      side="row",severity="excluded", reason=case_when(document_year<1685|document_year>1829 ~ "Outside 1685-1829 build window",
        document_id %in% c('kas_doc_0039','kas_doc_0040') ~ 'Duplicate 1711 representation; kas_doc_0038 retained',
        canonical_status=="superseded_not_used_for_matching" ~ "Superseded transcription excluded",
        TRUE ~ "Non-ledger layout: evidence retained, no ledger account attribution"),row_text,cells_json)
  logs<-bind_rows(logs,excluded)
  # mklog(): attach raw row text and cells_json for a set of flagged account ids.
  mklog<-function(ids,reason,severity="check_failure") {
    b$all_rows |> filter(source_row_id %in% ids) |> transmute(year=document_year,document_id,source_document=archive_member,
      table_index,row_index,source_row_id,side="account",severity=severity,reason=reason,row_text,cells_json)
  }
  # Continuity checks at 1/640 guilder tolerance (half a penning): debtor closing in t
  # against opening in t+1, and capital closing against next opening.
  dc<-p$continuity
  logs<-bind_rows(logs,mklog(dc$account_id[!is.na(dc$difference)&abs(dc$difference)>1/640],"Debtor closing/opening continuity break"))
  a<-b$annual
  capital_pairs<-a |> transmute(year=year+1,previous_closing=capital_control,previous_explicit_closing=capital_closing) |>
    inner_join(a |> select(year,opening=capital_opening),by="year") |>
    mutate(difference=opening-previous_closing,closing_is_candidate=is.na(previous_explicit_closing)&!is.na(previous_closing))
  broken_years<-capital_pairs$year[!is.na(capital_pairs$difference)&abs(capital_pairs$difference)>1/640]
  logs<-bind_rows(logs,mklog(b$fund$account_id[b$fund$year %in% broken_years & b$fund$standard_account_name=="capital"],"Capital closing/opening continuity break"))
  logs<-bind_rows(logs,mklog(b$fund$account_id[b$fund$standard_account_name=="capital" & !is.na(b$fund$closing_candidate)],"Unnamed December capital transfer: closing candidate requires review","interpretation"))
  gaps<-a$year[!is.na(a$loan_book_difference)&abs(a$loan_book_difference)>1/640]
  logs<-bind_rows(logs,mklog(b$fund$account_id[b$fund$year %in% gaps & b$fund$standard_account_name=="capital"],"Loan-book sum differs from capital less non-loan assets"))
  # Years with more than one competing ledger document: annual aggregates withheld.
  multi<-b$geometry |> filter(document_type=="ledger",year>=1686,year<=1825,canonical_status!="superseded_not_used_for_matching",!document_id %in% c('kas_doc_0039','kas_doc_0040')) |> count(year) |> filter(n>1)
  logs<-bind_rows(logs,mklog(b$accounts$account_id[b$accounts$year %in% multi$year],"Competing documents for year; annual aggregates withheld","variant"))
  # 1722 pilot comparison with the Church Council figures, supplied by the authors:
  # cash 1643:18:12 in the transcription versus 16430:18:12 in the Council copy, and
  # capital 110566:1:4 versus 110556:1:4. Logged for review; transcription retained.
  # Known external discrepancies are validation annotations, never parser inputs.
  logs<-bind_rows(logs,mklog(b$fund$account_id[b$fund$year==1722 & b$fund$standard_account_name %in% c("capital","cash")],
    "Pilot Council comparison: capital differs by 10 guilders; cash by 14787; transcribed values retained","external_control"))
  logs<-distinct(logs)
  lookup<-bind_rows(b$fund |> select(account_id,year,raw_name,opening_balance,closing_balance,standard_account_name),
    p$debtors |> transmute(account_id,year,raw_name=raw_debtor_name,opening_balance,closing_balance,standard_account_name="debtor"))
  line_map<-b$entries |> distinct(source_row_id,account_id)
  q<-logs |> left_join(line_map,by="source_row_id",relationship="many-to-many") |>
    mutate(account_id=ifelse(is.na(account_id)&source_row_id %in% lookup$account_id,source_row_id,account_id)) |>
    left_join(select(lookup,-year),by="account_id") |>
    mutate(impact_amount=pmax(abs(opening_balance),abs(closing_balance),0,na.rm=TRUE),
      priority_class=case_when(standard_account_name=="capital" ~ "capital",grepl("total|continuity|Loan-book|Council",reason) ~ "control",TRUE ~ "parse"),
      candidate_ids=NA_character_) |>
    select(year,source_row_id,account_id,raw_name,reason,priority_class,impact_amount,candidate_ids,severity)
  # Register rows left unclear or with fuzzy candidates go to the review queue.
  rq<-reg |> filter(classification=="unclear" | nzchar(candidate_account_ids)) |>
    transmute(year,source_row_id=raw_loan_row_id,account_id=matched_account_id,raw_name,reason=paste("Register:",classification_reason),
      priority_class="register_match",impact_amount=suppressWarnings(as.numeric(amount_raw)),candidate_ids=candidate_account_ids,severity="review")
  # Queue order: capital items first, then control breaks, then by amount at stake.
  # estimated_minutes are planning allowances (15/10/5/3 minutes), not measurements.
  q<-bind_rows(q,p$review,rq) |> mutate(priority_score=case_when(priority_class=="capital"~1e9,priority_class=="control"~1e8,TRUE~0)+coalesce(impact_amount,0)) |>
    arrange(desc(priority_score),year,source_row_id) |> mutate(review_rank=row_number(),estimated_minutes=case_when(priority_class=="capital"~15,priority_class=="control"~10,priority_class %in% c("name_link","register_match")~5,TRUE~3))
  # Coverage counts unique rows, not log reasons; balance checks use accounts.
  cover<-b$all_rows |> mutate(logged=source_row_id %in% logs$source_row_id,
    in_parser=source_row_id %in% b$rows$source_row_id,decade=10*floor(document_year/10),
    structural=source_row_id %in% b$rows$source_row_id[b$rows$disposition=="structural"])
  acct<-bind_rows(b$fund |> select(account_id,year,document_id,debit_credit_difference),p$debtors |> select(account_id,year,document_id,debit_credit_difference)) |>
    left_join(b$all_rows |> distinct(document_id,archival_unit),by="document_id") |> mutate(decade=10*floor(year/10))
  coverage<-function(group) {
    rr<-cover |> group_by(across(all_of(group))) |> summarise(rows=n(),handled=sum(in_parser&!logged),structural_handled=sum(in_parser&!logged&structural),logged=sum(logged),handled_percent=100*handled/rows,.groups="drop")
    aa<-acct |> group_by(across(all_of(group))) |> summarise(accounts=n(),balanced=sum(abs(debit_credit_difference)<1/640,na.rm=TRUE),unknown_balance=sum(is.na(debit_credit_difference)),balanced_percent=100*balanced/accounts,.groups="drop")
    left_join(rr,aa,by=group)
  }
  cv<-coverage("archival_unit");cd<-coverage("decade")
  pilot<-validate_pilot_v3(b)
  write_new_v3(pilot,'ledger_pilot_comparisons_v3.csv')
  # Capital totals supplied as external literature targets for 1718, 1735, 1741, 1795
  # and 1804 (in ledger guilders). They are compared with, never fed into, the parser.
  # The published source of these targets is not named in the code.
  bench<-tibble(year=c(1718,1735,1741,1795,1804),target=c(130483,188092,232230,357660,386008)) |>
    left_join(select(a,year,capital_opening,capital_closing,capital_closing_candidate,capital_stated_debit_total),by="year") |>
    mutate(opening_difference=capital_opening-target,closing_difference=coalesce(capital_closing,capital_closing_candidate)-target,total_difference=capital_stated_debit_total-target)
  # Hand validation. archive_verified_events_v2.csv is the authors' frozen hand reading
  # of register onsets (57 events, 55 households) from the earlier v2 linkage project;
  # it is read only after all 800 automatic classifications exist and never changes them.
  # Validation begins here, after all 800 automatic classifications are frozen.
  hand<-read_csv_v3(file.path(ledger_root,"output/data/v2/archive_verified_events_v2.csv"))
  audit<-read_csv_v3(file.path(ledger_archive,"church_archive_event_audit_v2.csv"))
  hand<-hand |> left_join(select(reg,raw_loan_row_id,classification),by="raw_loan_row_id")
  # The frozen file has 57 events for 55 households: select the first event
  # per household by year then immutable register row id, independently of label.
  first_hand<-hand |> arrange(loan_year,raw_loan_row_id) |> group_by(jacques_household_ids) |> slice_head(n=1) |> ungroup()
  confusion<-first_hand |> count(final_onset_classification,classification,name="households")
  hand_counts<-first_hand |> count(final_onset_classification,name="first_household_events")
  audit_agree<-hand |> select(raw_loan_row_id,verified=final_onset_classification) |>
    left_join(audit |> select(raw_loan_row_id,audit=final_onset_classification),by="raw_loan_row_id")
  # Search every non-superseded row (journals included) for explicit rate wording.
  rate_rows<-b$all_rows |> filter(canonical_status!="superseded_not_used_for_matching")
  rv<-lapply(rate_rows$row_text,rates_v3);rate_rows$rates<-vapply(rv,function(x)paste(x,collapse=";"),character(1))
  rate_rows<-filter(rate_rows,nzchar(rates))
  rate_summary<-rate_rows |> count(document_year,rates,name="source_rows")
  # Enforcement and loss vocabulary: executie (execution), insolvent, vendutie (public
  # auction), geabandonneerd (abandoned estate), quade/kwade schuld (bad debt), dubieus
  # (doubtful), vonnis (court judgment), winst en verlies (profit and loss account).
  # Counts of rows with these words, not counts of defaults (vonnissen is often the
  # income account for fines; Winst en Verlies also books gains).
  loss_pattern<-"executie|insolvent|vendutie|geabandonneerd|qua[ad]+e? schuld|kwa[ad]+e? schuld|dubieu|vonnis|winst.*verlies"
  loss<-b$all_rows |> filter(canonical_status!="superseded_not_used_for_matching",grepl(loss_pattern,key_v3(row_text))) |>
    mutate(decade=10*floor(document_year/10),matched_terms=vapply(stringr::str_extract_all(key_v3(row_text),loss_pattern),function(x)paste(unique(x),collapse=";"),character(1)))
  loss_counts<-loss |> group_by(decade) |> summarise(rows=n(),documents=n_distinct(document_id),
    enforcement_rows=sum(grepl("executie|insolvent|vendutie|geabandon",key_v3(row_text))),
    doubtful_rows=sum(grepl("dubieu|qua[ad]+e? schuld|kwa[ad]+e? schuld",key_v3(row_text))),
    judgment_rows=sum(grepl("vonnis",key_v3(row_text))),profit_loss_rows=sum(grepl("winst.*verlies",key_v3(row_text))),.groups="drop")
  examples<-loss |> mutate(specific=grepl("executie|insolvent|vendutie|geabandon|qua[ad]+e? schuld|dubieu",key_v3(row_text))) |>
    arrange(desc(specific),document_year) |> slice_head(n=10) |> select(document_year,source_row_id,row_text)
  # Strict per-year gate for unattended use; not an accuracy claim.
  reliability<-a |> rowwise() |> mutate(
    fund_reliable=quality=="complete",
    debtor_balances_reliable=quality!="missing" && missing_debtor_closings==0 &&
      all(!p$debtors$has_parse_or_check_issue[p$debtors$year==year]),
    split_reliable=quality!="missing" && all(!is.na(p$debtors$opening_principal[p$debtors$year==year])) &&
      all(!p$debtors$has_parse_or_check_issue[p$debtors$year==year])) |> ungroup() |>
    select(year,volume,quality,fund_reliable,debtor_balances_reliable,split_reliable,quality_reason)
  pair_summary<-bind_rows(tibble(kind="capital including labelled closing candidates",possible=nrow(capital_pairs),
    comparable=sum(!is.na(capital_pairs$difference)),agree=sum(abs(capital_pairs$difference)<1/640,na.rm=TRUE)),
    tibble(kind="debtor exact-name consecutive pairs",possible=nrow(dc),comparable=sum(!is.na(dc$difference)),agree=sum(abs(dc$difference)<1/640,na.rm=TRUE))) |>
    mutate(agreement_percent=100*agree/comparable)
  coverage_file<-read_csv_v3(file.path(ledger_archive,"church_archive_year_coverage_v2.csv"))
  missing<-coverage_file |> filter(document_year>=1686,document_year<=1825,!substantive_word_present)
  # Stage-3 report text. Several sentences carry numbers typed in by hand (e.g. the
  # 24/17/11/2/1 first-event counts and the 44,038 rows); later stages replace the report.
  report<-c("# Ledger build v3", "", "## Reproduction and scope", "",
    "Run Rscript src/R/71_inventory_ledger_geometry_v3.R, then 72_build_fund_series_v3.R, then 73_build_debtor_panel_v3.R from the project root. Each script refuses to overwrite outputs; --check recomputes in memory. No packages installed. No source amount repaired. Line-level evidence and transfer counterparties are embedded in account JSON. This is an auditable conservative extraction, not a publication-ready reconstruction.","",
    paste("Rows inventoried:",nrow(b$all_rows),"; ledger rows selected:",nrow(b$rows),"; fund accounts:",nrow(b$fund),"; debtor account-years:",nrow(p$debtors),"; spells:",nrow(p$spells),"; register entries:",nrow(reg),"."),"",
    "Document years are catalogue labels, not independently established accounting periods. Early books can include later dated postings. Competing 1711 documents are retained separately and annual aggregates withheld. Four-column journals are indexed and searched for rates/enforcement but not converted into ledger balances: opening lists, principal columns and narrative transaction blocks require a separate semantic adapter. Nonempty 17-cell tails remain unresolved; ten-column main blocks are retained. Empty eleventh cells are harmless. Fractional-stuiver strings not accepted by the pilot grammar remain NA. These limitations are logged, never filled from controls.","",
    paste("Confirmed missing document years:",paste(missing$document_year,collapse=", ")),"",
    paste("No parsed ledger years (includes journal-only years):",paste(a$year[a$quality=="missing"],collapse=", ")),"",
    "## Pilot reproduction: every numeric account field", "",md_v3(pilot),"",
    "The two 1722 external discrepancies remain unchanged and are explicitly queued: cash 1643:18:12 versus Council 16430:18:12; capital 110566:1:4 versus 110556:1:4. Pilot NA values must also reproduce; a strict missing total is not replaced by its known subtotal.","",
    "## Literature benchmarks (supplied targets; not parser inputs)","",md_v3(bench),"",
    "Opening, closing and account total are distinct quantities. The 1795 and 1804 supplied figures resemble the summed capital debit total. Unnamed December transfers are reported separately as closing candidates, with source evidence and review flags. Differences are parsed minus supplied target; no values are tuned.","",
    "## Continuity", "",md_v3(pair_summary),"", "Capital breaks:","",md_v3(filter(capital_pairs,!is.na(difference),abs(difference)>=1/640)),"",
    "Debtor breaks (all also in parse log/review queue):","",md_v3(filter(dc,!is.na(difference),abs(difference)>=1/640)),"",
    "## Annual loan-book reconciliation", "",md_v3(select(a,year,capital_control,nonloan_assets,loan_book_debtor_sum,known_debtor_subtotal,missing_debtor_closings,loan_book_capital_residual,loan_book_difference,pooled_doubtful_debts)),"",
    "Non-loan assets include cash, houses, ornaments and separately identified library/mill assets. Pooled doubtful debts are shown separately, not silently added to named debtor balances. Missing values propagate. No separately identified income account means NA, not zero; nominal closing amounts are transfers to capital. Gross flow debit/credit columns remain in the fund-account file.","",
    "## Register classification and independent hand validation", "",md_v3(count(reg,classification)),"",md_v3(confusion),"",md_v3(hand_counts),"",
    paste("The local verified file contains",nrow(hand),"events for",nrow(first_hand),"households. Validation selects the first event per household by year and register id; two later/duplicate household events are excluded by that rule. Its labels agree with the audit file for",sum(audit_agree$verified==audit_agree$audit,na.rm=TRUE),"events. The supplied first-event counts are 24 advances, 17 transfers, 11 opening balances, 2 unclear, 1 outside coverage."),"",
    "Only exact normalised names or identical name tokens join the register to a ledger account. A unique exact posting amount can disambiguate opening/advance/transfer within that account; otherwise multiple modes are composite. Approximate matches are queued, never accepted. Register takeover annotations are retained as evidence but cannot override ledger evidence. Low recall is deliberate and visible.","",
    "## Explicit interest rates", "",paste("Distinct source rows with an explicit numeric rate:",nrow(rate_rows),"; prior search target: 82. Search spans all extracted non-superseded documents, including journals and pre-1686 documents."),"",md_v3(rate_summary),"",
    "Non-six-percent evidence:","",md_v3(rate_rows |> filter(rates!="6") |> select(document_year,source_row_id,rates,row_text)),"",
    "## Coverage by volume", "",md_v3(cv),"", "## Coverage by decade", "",md_v3(cd),"",
    "Handled = selected rows with no logged exception; includes structural titles, blank lines and certification. Logged counts distinct rows, including scope exclusions. An amount parsed on one side does not erase a failure on the other. Account balance shares test transcribed posting arithmetic, not historical accuracy. The volume denominator includes pre-1686 and superseded files so every one of the 44,038 input rows is accounted for.","",
    "## Reliability by year and volume", "",md_v3(reliability),"",
    "Reliable here is a strict unattended-use gate, not an accuracy claim: fund totals require complete annual controls; debtor balances require no missing closing and no debtor parse/control issue; the principal split additionally requires identified conditional principal for every debtor. Many individual observations remain useful in partial years. No volume is approved wholesale for causal work on principal or arrears. Exact-name spells never bridge a missing ledger year; uncertain spelling links are queued. Estate/widow suffixes remain distinct. Unpaid-interest counts concern explicit wording or charges exceeding identified payments, not a complete arrears stock.","",
    "## Review work", "",paste("Log reasons:",nrow(logs),"; distinct logged rows:",n_distinct(logs$source_row_id),"; review items:",nrow(q),"."),"",md_v3(count(q,priority_class)),"",
    paste("Top 100 queue items:",round(sum(head(q$estimated_minutes,100))/60,1),"estimated hours. Top 500:",round(sum(head(q$estimated_minutes,500))/60,1),"hours. These are planning allowances (15 minutes/capital, 10/control, 5/name or register link, 3/other), not measured review times; multiple reasons may share one source image. Journal adapters and archival image retrieval are additional work."),"",
    md_v3(head(q |> select(review_rank,year,source_row_id,reason,impact_amount),30)),"",
    "## Enforcement and loss signals", "",md_v3(loss_counts),"",
    "Counts are source rows with vocabulary, not independent defaults or enforcement events. Vonnissen is often an income account for fines; Winst en Verlies can contain gains as well as write-offs. The wording alone cannot establish a realized loan loss. Ten verbatim transcribed examples:","",
    unlist(lapply(seq_len(nrow(examples)),function(i)c(paste0("- ",examples$document_year[i],"; ",examples$source_row_id[i],": ",examples$row_text[i]),""))),
    "## Build environment", "",paste("R:",R.version.string),paste("Built:",Sys.Date()),"",
    "All outputs are additive. Scripts and inputs are local; no network or paid API is used. The original pilot and its outputs are read only.")
  # Hard-coded totals: 44,038 inventoried source rows; every row parsed or logged.
  stopifnot(nrow(cover)==44038L,all(cover$logged|cover$in_parser),!anyDuplicated(p$debtors$account_id),!anyDuplicated(reg$raw_loan_row_id))
  write_new_v3(p$debtors,"debtor_account_years_v3.csv")
  write_new_v3(p$spells,"debtor_spells_v3.csv")
  write_new_v3(reg,"register_entry_classification_v3.csv")
  write_new_v3(logs,"ledger_parse_log_v3.csv")
  write_new_v3(q,"ledger_review_queue_v3.csv")
  path<-file.path(ledger_out,"LEDGER_BUILD_REPORT.md")
  if(!"--check" %in% commandArgs(TRUE)) {
    if(file.exists(path) && !"--overwrite" %in% commandArgs(TRUE)) stop("Refusing to overwrite: ",path)
    writeLines(enc2utf8(report),path,useBytes=TRUE)
  }
  print(bench,width=Inf);print(pair_summary,width=Inf);print(count(reg,classification));print(cv,width=Inf)
  # Revision report (73_revision_report_v3.R) and gap diagnosis definitions.
  source('src/R/76_diagnose_ledger_v3.R')
  source('src/R/73_revision_report_v3.R')
  revision_report_v3(b,p,reg,pilot,bench)
  invisible(list(report=report,pilot=pilot,benchmarks=bench,coverage_volume=cv,coverage_decade=cd,queue=q,log=logs,confusion=confusion))
}
# -----------------------------------------------------------------------------------------
# Main block: runs only under Rscript, not when the file is sourced.
# Uses the stage-2 cache ledger_build_cache_v3.rds when its signature (MD5 of the 71, 72
# and 72_repair_controls scripts and the two archive files) matches; otherwise re-parses.
# -----------------------------------------------------------------------------------------
if(sys.nframe()==0L) {
  cache_path<-file.path(ledger_out,'ledger_build_cache_v3.rds')
  cached<-if(file.exists(cache_path)) readRDS(cache_path) else NULL
  b<-if(!is.null(cached) && identical(cached$signature,ledger_signature_v3())) {
    message('Using verified parser/source cache from completed script 72');cached$build
  } else build_funds_v3()
  message("Ledger parse complete; linking debtor spells")
  # 72_repair_controls_v3.R provides unit_columns_v3() (rixdollar and constant-unit
  # columns); 73_repair_panel_v3.R provides repair_panel_v3().
  source('src/R/72_repair_controls_v3.R')
  source('src/R/73_repair_panel_v3.R')
  p<-repair_panel_v3(b);message("Classifying 800 register entries")
  if(!'--check' %in% commandArgs(TRUE))saveRDS(p,file.path(ledger_out,'debtor_repaired_panel_cache_v3.rds'))
  reg<-classify_register_v3(p,b)
  result<-finish_build_v3(b,p,reg)
  # Round-two products (relinking, exits, chains, arrears); repeated in stage 5.
  source('src/R/73_round2_products_v3.R')
  final<-round2_products_v3(p,reg)
}



