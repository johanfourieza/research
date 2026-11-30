local({
 a<-grep('^--file=',commandArgs(FALSE),value=TRUE)
 p<-if(length(a))dirname(normalizePath(sub('^--file=','',a[1]),winslash='/',mustWork=FALSE)) else getwd()
 candidates<-c(file.path(Sys.getenv('CHURCH_CREDIT_ROOT'),'src/R/config_v3.R'),file.path(p,'config_v3.R'),file.path(p,'src/R/config_v3.R'),file.path(getwd(),'src/R/config_v3.R'))
 hit<-candidates[file.exists(candidates)];if(!length(hit))stop('Cannot find config_v3.R; set CHURCH_CREDIT_ROOT.')
 source(hit[1],local=.GlobalEnv)
})
source('src/R/text_keys_v3.R')
# =======================================================================================
# 70_pilot_ledger_parser_v3.R
# Church Credit (Fourie and Theron), deaconry ledger build v3: pilot parser, 1722 + 1750.
#
# PURPOSE
#   Feasibility pilot. Parses two volumes of the Cape Town Dutch Reformed Church
#   deaconry account books (GEM-K 1341-1365, DRC Archive, Stellenbosch): 1722 (GEM-K
#   1348, kas_doc_0051) and 1750 (GEM-K 1352, kas_doc_0074). It segments accounts,
#   reads amounts, classifies postings, checks every account's arithmetic and compares
#   the result with hand-supplied benchmark values and with the Council of Policy's
#   reproduction of the 1722 account. The corpus-wide parser in
#   72_build_fund_series_v3.R grew out of this code.
#
# POSITION IN THE PIPELINE
#   NOT part of the reproducible run order: it is absent from PIPELINE_MANIFEST_v3.csv
#   and is not called by 76_run_ledger_pipeline_v3.R. Its outputs are frozen reference
#   snapshots: pilot_fund_accounts_v3.csv and pilot_debtor_accounts_v3.csv are read by
#   73_build_debtor_panel_v3.R and 73_revision_report_v3.R (ledger_pilot_comparisons
#   and ledger_pilot_changes). A fresh build therefore needs these files, either
#   bundled or produced by running this script once beforehand.
#
# INPUTS (read only)
#   output/data/archive_v2/church_archive_docx_rows_v2.csv.gz   transcribed rows
#   sources/Transcriptions. Council of Policy.docx   Council of Policy resolution C 57
#     (old no. 17), 9 February 1723, which reproduces the 1722 account
# OUTPUTS (output/data/v3/)
#   pilot_fund_accounts_v3.csv, pilot_debtor_accounts_v3.csv, pilot_parse_log_v3.csv,
#   PILOT_LEDGER_REPORT.md
#
# HOW TO RUN (from the project root)
#   Rscript src/R/70_pilot_ledger_parser_v3.R          writes the four outputs; stops if
#                                                      any of them already exists
#   Rscript src/R/70_pilot_ledger_parser_v3.R --check  compute and print only
#   There is no --overwrite flag. Packages: dplyr, readr, jsonlite, stringr, xml2.
#
# CONVENTIONS
#   Amounts are guilders:stuivers:penningen, value = g + s/20 + p/320. Both pilot years
#   are in transcribed ledger guilders: 1722 guilders are 1/3 rixdollar, 1750 guilders
#   1/2.4 rixdollar (unit change of 1 January 1744); no unit conversion is applied here.
#   Transcribed amounts are never altered; no digit is repaired from a total.
# =======================================================================================
# Original header lines:
# Additive, conservative ledger pilot. Run from project root with Rscript.
# --check computes and validates in memory; ordinary execution refuses overwrite.
# No packages are installed and no source files are changed.
source(file.path("src", "R", "utils.R"))
suppressPackageStartupMessages(library(dplyr))
root <- v3_root
archive_dir <- file.path(root, "output", "data", "archive_v2")
out_dir <- file.path(root, "output", "data", "v3")
outputs <- file.path(out_dir, c("pilot_fund_accounts_v3.csv",
  "pilot_debtor_accounts_v3.csv", "pilot_parse_log_v3.csv", "PILOT_LEDGER_REPORT.md"))
check_only <- "--check" %in% commandArgs(TRUE)
if (!check_only && any(file.exists(outputs))) stop("Refusing to overwrite existing pilot outputs; use --check.")
# Normalised key (see key_v3 in 71 and its fixed ICU transliteration rule).
key <- function(x) {
  x <- ascii_v3(x)
  x <- tolower(gsub("[^a-zA-Z0-9]+", " ", x))
  trimws(gsub(" +", " ", x))
}
json <- function(x) as.character(jsonlite::toJSON(x, auto_unbox = TRUE, na = "null"))
#' Convert one transcribed amount to decimal guilders, or NA. "f12:10:8" = 12.525;
#' a dash means zero; stuivers >= 20 or penningen >= 16 give NA.
#' Punctuation repairs only: "f850:16-" -> 850:16:-, "5004:--" -> 5004:-:-.
money <- function(x) {
  # Twenty stuivers per guilder, sixteen penningen per stuiver. Never repair
  # digits using an account total. Only punctuation/zero conventions repaired.
  x <- trimws(gsub("[\u2013\u2014\u2212]", "-", x))
  x <- sub("^(Somma|Soma)\\s*", "", x, ignore.case = TRUE)
  x <- gsub("[\u0192fF[:space:]]", "", x)
  x <- sub(":--$", ":-:-", x)
  x <- sub("([0-9]):([0-9]+)-$", "\\1:\\2:-", x)
  if (!nzchar(x)) return(NA_real_)
  if (!grepl("^([0-9]+|-)(:([0-9]+|-)){1,2}$", x)) return(NA_real_)
  p <- strsplit(x, ":", fixed = TRUE)[[1]]
  p[p == "-"] <- "0"
  v <- as.numeric(p)
  if (length(v) == 2L) v <- c(v, 0)
  if (v[2] >= 20 || v[3] >= 16) return(NA_real_)
  sum(v / c(1, 20, 320))
}
stopifnot(money("f12:10:8") == 12.525, money("f-:-:-") == 0,
  is.na(money("f859:93:-")), is.na(money("f12:?:-")),
  money("f5004:--") == 5004, money("Somma f850:16-") == 850.8)
#' Heading -> fund account (pilot vocabulary; the 1722 and 1750 spellings only):
#' "Capitaal", "Cassa", "Aalmoesen", "Interest", "Grafsteden", "Armbossen",
#' "Testamenten/Giften", "Gestoeltens", "Vonnissen", "Huijsen", "Onkosten der armen",
#' "Onkosten der kerk", "Winst en Verlies", "De Kerk"/ornaments/"Dubieuse Schulden".
#' NA = personal (debtor) account.
standard_name <- function(x) {
  k <- key(x)
  patterns <- c(capital = "capitaal", cash = "^cassa$", alms = "aalmoes",
    interest = "intr[eo]st|interest|interessen", graves = "gra[fv]+ste",
    poor_boxes = "armbos", legacies = "testament|gif[f]?ten", seat_rent = "gestoelt",
    fines = "vonnis", houses = "^huijs|^huis|^huizen", relief_spending = "onkosten.*armen",
    church_spending = "onkosten.*kerk", profit_loss = "winst.*verlies", other = "^de kerk$|ornament|dubieu")
  hits <- names(patterns)[vapply(patterns, grepl, logical(1), x = k)]
  if (length(hits)) hits[1] else NA_character_
}
stopifnot(is.na(standard_name("Hendrik Gildenhuijsen")),
  is.na(standard_name("Claas van de Westhuijsen")),
  standard_name("Huijsen over Bouwstoffen") == "houses")
# The two pilot years only, from documents not superseded by a later transcription.
rows <- readr::read_csv(file.path(archive_dir, "church_archive_docx_rows_v2.csv.gz"),
  show_col_types = FALSE, guess_max = Inf) |>
  filter(document_year %in% c(1722, 1750), substantive_word_document,
    canonical_status != "superseded_not_used_for_matching") |>
  arrange(document_year, document_id, table_index, row_index) |>
  mutate(source_row_id = paste(document_id, table_index, row_index, sep = ":"))
stopifnot(setequal(unique(rows$document_year), c(1722, 1750)), !anyDuplicated(rows$source_row_id))
cells <- lapply(rows$cells_json, jsonlite::fromJSON)
stopifnot(all(lengths(cells) == rows$cell_count))
logs <- list(); lines <- list(); headers <- list()
log_row <- function(i, reason, side = "row", severity = "unresolved") {
  logs[[length(logs) + 1L]] <<- tibble(year = rows$document_year[i],
    document_id = rows$document_id[i], source_document = rows$archive_member[i],
    table_index = rows$table_index[i], row_index = rows$row_index[i],
    source_row_id = rows$source_row_id[i], side = side, severity = severity,
    reason = reason, row_text = rows$row_text[i], cells_json = rows$cells_json[i])
}
## ---- Pass 1: segment rows into accounts (cells: ref, heading, 4 debit, 4 credit) ----
account <- NA_character_; document <- ""; table <- NA_real_
row_disposition <- rep("structural", nrow(rows))
for (i in seq_len(nrow(rows))) {
  c <- cells[[i]]; c[is.na(c)] <- ""
  if (rows$document_id[i] != document || !identical(rows$table_index[i], table)) {
    account <- NA_character_; document <- rows$document_id[i]; table <- rows$table_index[i]
  }
  if (length(c) < 10L) {
    if (rows$row_index[i] <= 3L) next
    log_row(i, "Unsupported short row layout"); next
  }
  if (grepl("^[0-9]+$", c[1]) && nzchar(c[2])) {
    account <- rows$source_row_id[i]
    sn <- standard_name(c[2])
    headers[[length(headers) + 1L]] <- tibble(account_id = account,
      year = rows$document_year[i], raw_name = c[2], standard_account_name = sn,
      account_type = ifelse(is.na(sn), "debtor", "impersonal"),
      institutional_debtor = grepl("^(de|d) diacon", key(c[2])) && is.na(sn),
      document_id = document, source_document = rows$archive_member[i],
      table_index = table, header_row_index = rows$row_index[i], header_i = i)
    row_disposition[i] <- "account"
  }
  if (length(c) > 10L && any(nzchar(c[11:length(c)]))) {
    log_row(i, "Nonempty extra cells: first ten parsed; extra block retained but account attribution unresolved", "extra_cells")
  }
  if (key(c[1]) == "verwys" || all(!nzchar(c))) next
  if (is.na(account)) { log_row(i, "No account header context"); next }
  for (side in c("debit", "credit")) {
    j <- if (side == "debit") 3:6 else 7:10
    date <- c[j[1]]; desc <- c[j[2]]; folio <- c[j[3]]; raw <- c[j[4]]
    if (all(!nzchar(c[j]))) next
    # Skip audit certificate lines ("aldus gedaan ...").
    if (!nzchar(raw) && grepl("aldus gedaan", key(desc))) next
    k <- key(desc); amount <- money(raw)
    category <- if (grepl("^som+?[am]a?", key(raw))) "stated_total" else "unclassified"
    # An unlabelled amount-only line is accepted as a total only later, if it
    # equals all preceding postings on that side in this account.
    if (!nzchar(desc) && !nzchar(date) && category != "stated_total") category <- "amount_only"
    # Closing wording "sluijten" / "balans"; opening wording "aan 't capitaal (over
    # restant)", i.e. balance brought forward from the capital account.
    if (grepl("slu[ijy]+t|balan", k)) category <- "closing"
    if (category == "unclassified" && side == "debit" &&
        grepl("^(aan|aen|a) (t )?capitaal( over restand| over restant)?$", k)) category <- "opening"
    if (is.na(amount)) log_row(i, if (nzchar(raw)) "Unparseable amount or out-of-range subunit" else "Description/date without amount", side)
    lines[[length(lines) + 1L]] <- tibble(account_id = account, i = i,
      source_row_id = rows$source_row_id[i], row_index = rows$row_index[i], side = side,
      date_raw = date, description_raw = desc, folio_raw = folio, amount_raw = raw,
      amount = amount, category = category, counterparty = NA_character_)
    row_disposition[i] <- "account"
  }
}
## ---- Pass 2: classify postings (same vocabulary as script 72, without folio rules) --
accounts <- bind_rows(headers); entries <- bind_rows(lines)
for (a in seq_len(nrow(accounts))) {
  h <- accounts[a, ]; ix <- which(entries$account_id == h$account_id)
  for (j in ix) {
    k <- key(entries$description_raw[j]); side <- entries$side[j]; i <- entries$i[j]
    if (entries$category[j] == "amount_only") {
      prev <- ix[ix < j & entries$side[ix] == side & !entries$category[ix] %in% c("stated_total", "amount_only")]
      if (length(prev) && !anyNA(entries$amount[prev]) && !is.na(entries$amount[j]) &&
          abs(sum(entries$amount[prev]) - entries$amount[j]) < 1/640) entries$category[j] <- "stated_total"
      else if (identical(entries$amount[j], 0)) entries$category[j] <- "zero_placeholder"
      else log_row(i, "Unlabelled amount cannot be verified as a total", side)
    }
    if (entries$category[j] != "unclassified") next
    if (h$account_type == "impersonal") {
      # Capital's January credit is opening; remaining non-closing postings
      # are fund flows. The unlabelled December capital debit is kept separate.
      entries$category[j] <- if (h$standard_account_name == "capital" &&
        side == "credit" && grepl("jan", key(entries$date_raw[j]))) "opening" else "fund_flow"
      next
    }
    # interest "intrest/interessen"; repayment "afkorting", "aflegging", "in voldoening".
    interest <- grepl("intrest|interest|interet|interess|inter$", k)
    repayment <- grepl("af[f]?kort|af[f]?legg|voldoening|capit.*int", k)
    if (side == "debit" && interest) entries$category[j] <- "interest_charged"
    else if (side == "credit" && grepl("cassa", k) && repayment && interest) {
      entries$category[j] <- "mixed_repayment"
      log_row(i, "Principal and interest paid in one amount; allocation unresolved", side)
    } else if (side == "credit" && interest && grepl("cassa", k)) entries$category[j] <- "interest_paid"
    else if (side == "credit" && repayment && grepl("cassa", k)) {
      if (grepl("voldoening", k)) {
        entries$category[j] <- "unallocated_receipt"
        log_row(i, "Settlement receipt does not identify principal versus accrued interest", side)
      } else entries$category[j] <- "principal_repaid"
    } else if (side == "credit" && grepl("cassa.*paaij", k)) entries$category[j] <- "principal_repaid"
    else if (side == "debit" && grepl("cassa", k)) {
      if (entries$folio_raw[j] == "1") {
        entries$category[j] <- "ambiguous_opening_or_advance"
        log_row(i, "Cassa debit references capital folio 1; opening versus advance unresolved", side)
      } else entries$category[j] <- "new_advance"
    } else {
      # Transfers only on an exact same-year name match after dropping "p:r"/"aan".
      cp <- sub("^(p r|pr|aan|aen|a) +", "", k)
      possible <- which(accounts$year == h$year & accounts$account_type == "debtor" & key(accounts$raw_name) == cp)
      if (length(possible) == 1L) {
        entries$category[j] <- if (side == "debit") "transfer_in" else "transfer_out"
        entries$counterparty[j] <- accounts$raw_name[possible]
      } else {
        entries$category[j] <- if (side == "credit" && grepl("cassa", k)) "unallocated_receipt" else "unclassified"
        log_row(i, "Transaction type/counterparty unresolved", side)
      }
    }
  }
}
# Identify an otherwise unnamed capital closing posting only if the other
# debit equals independently stated relief+church transfers and the entire
# capital account balances. Retain a conditional interpretation in the CSV.
for (y in unique(accounts$year)) {
  ca <- accounts$account_id[accounts$year == y & accounts$standard_account_name %in% "capital"]
  ex <- accounts$account_id[accounts$year == y & accounts$standard_account_name %in% c("relief_spending", "church_spending")]
  ei <- which(entries$account_id %in% ex & entries$category == "closing")
  ci <- which(entries$account_id %in% ca)
  di <- ci[entries$side[ci] == "debit" & entries$category[ci] == "fund_flow"]
  cr <- ci[entries$side[ci] == "credit" & entries$category[ci] != "stated_total"]
  if (length(di) == 2 && length(ei) == 2 && !anyNA(entries$amount[c(di, cr, ei)]) &&
      abs(sum(entries$amount[di])-sum(entries$amount[cr])) < 1/640) {
    match_expense <- which(abs(entries$amount[di]-sum(entries$amount[ei])) < 1/640)
    if (length(match_expense) == 1) entries$category[di[-match_expense]] <- "closing_inferred"
  }
}
# No ambiguous amount is converted to zero: complete sums propagate NA.
# Totals, arithmetic checks (tolerance 1/640 guilder, half a penning) and account rows.
sum_complete <- function(x) if (anyNA(x)) NA_real_ else sum(x)
get_sum <- function(e, cat, side = NULL, absent = 0) {
  z <- e[e$category %in% cat & (is.null(side) | e$side %in% side), ]
  if (!nrow(z)) return(absent)
  sum_complete(z$amount)
}
fund <- list(); debtors <- list(); checks <- list()
for (a in seq_len(nrow(accounts))) {
  h <- accounts[a, ]; e <- entries[entries$account_id == h$account_id, ]
  posting <- !e$category %in% c("stated_total", "amount_only", "zero_placeholder")
  deb <- sum_complete(e$amount[posting & e$side == "debit"])
  cred <- sum_complete(e$amount[posting & e$side == "credit"])
  stated_d <- get_sum(e, "stated_total", "debit", NA_real_)
  stated_c <- get_sum(e, "stated_total", "credit", NA_real_)
  balance_diff <- deb - cred
  if (!is.na(balance_diff) && abs(balance_diff) > 1/640)
    log_row(h$header_i, paste0("Account postings do not balance: debit minus credit = ", balance_diff), severity = "check_failure")
  for (s in c("debit", "credit")) {
    actual <- if (s == "debit") deb else cred
    stated <- if (s == "debit") stated_d else stated_c
    if (!is.na(actual) && !is.na(stated) && abs(actual - stated) > 1/640)
      log_row(h$header_i, paste0(s, " postings minus stated total = ", actual - stated), s, "check_failure")
  }
  opening <- get_sum(e, "opening", absent = NA_real_)
  closing <- get_sum(e, c("closing", "closing_inferred"), absent = NA_real_)
  closing_basis <- if (!is.na(closing)) "explicit closing entry" else "not separately stated"
  if (any(e$category == "closing_inferred")) closing_basis <- "conditional capital closing: other debit matches relief and church transfers and capital postings balance"
  if (all(!is.na(e$amount)) && all(e$amount == 0)) {
    opening <- 0; closing <- 0; closing_basis <- "explicit zero/dormant account"
  }
  if (is.na(closing) && h$account_type == "debtor" && !is.na(balance_diff) &&
      abs(balance_diff) < 1/640 && !any(e$category %in% c("unclassified", "amount_only"))) {
    closing <- 0; closing_basis <- "zero residual after fully offsetting postings"
  }
  common <- h |> select(-header_i) |> mutate(opening_balance = opening,
    total_debits = deb, total_credits = cred, closing_balance = closing,
    closing_basis = closing_basis, stated_debit_total = stated_d, stated_credit_total = stated_c,
    debit_credit_difference = balance_diff,
    source_row_ids = paste(unique(e$source_row_id), collapse = ";"),
    parsed_lines_json = json(e |> select(-i, -account_id)))
  checks[[a]] <- common |> select(year, raw_name, account_type, total_debits,
    total_credits, debit_credit_difference, stated_debit_total, stated_credit_total)
  if (h$account_type == "impersonal") {
    # For nominal accounts closing_balance is the transfer to capital, not an
    # asset carried to next year. Keep gross flow and transfer separate.
    fund[[length(fund) + 1L]] <- common |> mutate(
      operating_debits = get_sum(e, "fund_flow", "debit"),
      operating_credits = get_sum(e, "fund_flow", "credit"))
    next
  }
  charged <- get_sum(e, "interest_charged")
  paid <- get_sum(e, "interest_paid")
  principal_repaid <- get_sum(e, "principal_repaid")
  mixed <- any(e$category %in% c("mixed_repayment", "unallocated_receipt"))
  if (mixed) { paid <- NA_real_; principal_repaid <- NA_real_ }
  advance <- get_sum(e, "new_advance")
  if (any(e$category == "ambiguous_opening_or_advance")) { advance <- NA_real_; opening <- NA_real_ }
  tin <- get_sum(e, "transfer_in"); tout <- get_sum(e, "transfer_out")
  # This is conditional inference, not a blanket six-percent assumption.
  # A single annual payment matching a single annual charge, no other flows,
  # and unchanged opening/closing support opening less one year's interest.
  principal <- NA_real_; principal_basis <- "principal not separately identified"
  ic <- e[e$category == "interest_charged", ]; ip <- e[e$category == "interest_paid", ]
  annual <- function(x) grepl("over (1|een) jaar( intrest| interest)?$", key(x))
  if (!is.na(opening) && !is.na(closing) && nrow(ic) == 1 && nrow(ip) == 1 &&
      annual(ic$description_raw) && annual(ip$description_raw) &&
      !anyNA(c(paid, charged, advance, principal_repaid)) &&
      abs(paid-charged) < 1/640 && abs(opening-closing) < 1/640 &&
      advance == 0 && principal_repaid == 0 && tin == 0 && tout == 0 && opening > paid) {
    principal <- opening - paid
    principal_basis <- "conditional: opening less single matching annual interest payment; assumes that payment clears opening accrued interest"
  }
  if (is.na(principal) && !is.na(opening) && opening == 0) principal <- 0
  text <- paste(e$description_raw, collapse = " ")
  instruments <- stringr::str_extract_all(key(text), "obligati[a-z]*|[ck]usting[a-z]*|sche[ep]+en ?kennis[a-z]*|borg[a-z]*")[[1]]
  arrears <- if (grepl("agterstall|achterstall|veragter", key(text))) TRUE else
    if (is.na(paid) || is.na(charged)) NA else charged > paid + 1/640
  debtors[[length(debtors) + 1L]] <- common |> rename(raw_debtor_name = raw_name) |>
    mutate(opening_balance = opening, opening_principal = principal,
      opening_principal_basis = principal_basis, interest_charged = charged,
      interest_paid = paid, principal_repaid = principal_repaid,
      mixed_or_unallocated_receipts = get_sum(e, c("mixed_repayment", "unallocated_receipt")),
      transferred_in = tin, transferred_out = tout,
      transfer_counterparties = paste(unique(na.omit(e$counterparty)), collapse = ";"),
      new_advance = advance, implied_interest_rate = ifelse(!is.na(principal) && principal > 0, charged/principal, NA_real_),
      charge_to_opening_balance_ratio = ifelse(!is.na(opening) && opening > 0, charged/opening, NA_real_),
      arrears_flag = arrears, arrears_basis = "explicit arrears wording or current charges exceed identified payments; not a complete stock of overdue interest",
      instrument_words = paste(unique(instruments), collapse = ";"))
}
fund <- bind_rows(fund); debtors <- bind_rows(debtors); checks <- bind_rows(checks)
parse_log <- bind_rows(logs) |> distinct() |> arrange(year, row_index, side, reason)
accounts$has_issue <- FALSE # populated below using document-aware row ids
for (a in seq_len(nrow(accounts))) {
  ids <- entries$source_row_id[entries$account_id == accounts$account_id[a]]
  accounts$has_issue[a] <- any(parse_log$source_row_id %in% ids)
}
fund$has_parse_or_check_issue <- accounts$has_issue[match(fund$account_id, accounts$account_id)]
debtors$has_parse_or_check_issue <- accounts$has_issue[match(debtors$account_id, accounts$account_id)]
# Validate every source row has either a structural disposition, account entry,
# or a logged exception. Rows with any exception count as logged even if one
# side or its numeric amount was successfully parsed.
rows$logged <- rows$source_row_id %in% parse_log$source_row_id
rows$disposition <- row_disposition
coverage <- rows |> group_by(document_year) |> summarise(rows = n(),
  fully_handled = sum(!logged),
  structural_handled = sum(disposition == "structural" & !logged),
  account_rows_handled = sum(disposition == "account" & !logged),
  logged = sum(logged),
  handled_percent = 100*fully_handled/rows, .groups = "drop")
stopifnot(sum(coverage$rows) == nrow(rows),
  all(coverage$fully_handled + coverage$logged == coverage$rows),
  all(coverage$structural_handled + coverage$account_rows_handled == coverage$fully_handled),
  all(entries$source_row_id[is.na(entries$amount) | entries$category %in%
    c("unclassified", "amount_only", "mixed_repayment", "unallocated_receipt",
      "ambiguous_opening_or_advance")] %in% parse_log$source_row_id),
  nrow(accounts) == nrow(fund) + nrow(debtors), !anyDuplicated(accounts$account_id))
## ---- Validation against benchmark values ----------------------------------------
# Targets are whole-guilder benchmark figures supplied to the pilot: for 1722 the Council
# of Policy resolution of 9 February 1723 (capital opening 151637, closing 110556,
# receipts 9887, interest 4411, net relief 4933, bonds 76300, cash 16430, overdue
# interest 4450); for 1750 the authors' reading of the ledger totals (source of the
# figures not stated in the code). Albert Bergh 1750 (opening 4240, interest 240) tests
# the conditional principal and 6% rate.
# All benchmark values below are validation-only; none enters the parser.
fval <- function(y, nm, col = "closing_balance") {
  z <- fund[fund$year == y & fund$standard_account_name == nm, col, drop = TRUE]
  if (length(z) == 1) z else NA_real_
}
targets <- tibble(year = c(rep(1750, 13), rep(1722, 8)),
  measure = c("Capital opening", "Interest", "Alms", "Graves", "Poor boxes", "Legacies", "Seat rents", "Fines", "Profit/loss", "Relief spending", "Church spending", "Albert Bergh opening", "Albert Bergh interest charged",
    "Capital opening", "Capital closing after write-off and flows", "Receipts credited to capital", "Interest", "Relief net spending", "Bonds/mortgages principal", "Cash closing", "Overdue interest stock"),
  target = c(221284,9726,5004,1102,247,80,89,60,900,10174,1888,4240,240,
    151637,110556,9887,4411,4933,76300,16430,4450))
bergh <- debtors |> filter(year == 1750, key(raw_debtor_name) == "albert bergh")
targets$parsed <- c(fval(1750,"capital","opening_balance"),
  vapply(c("interest","alms","graves","poor_boxes","legacies","seat_rent","fines","profit_loss","relief_spending","church_spending"), function(nm) fval(1750,nm), numeric(1)),
  bergh$opening_balance, bergh$interest_charged,
  fval(1722,"capital","opening_balance"), fval(1722,"capital"),
  fval(1722,"capital","operating_credits"), fval(1722,"interest"),
  fval(1722,"relief_spending"), NA_real_, fval(1722,"cash"), NA_real_)
targets$difference <- targets$parsed-targets$target
fmt <- function(x) ifelse(is.na(x), "NA", formatC(x, digits = 4, format = "f"))
md_table <- function(d) {
  d[] <- lapply(d, function(x) if (is.numeric(x)) fmt(x) else as.character(x))
  c(paste0("| ", paste(names(d), collapse = " | "), " |"),
    paste0("| ", paste(rep("---", ncol(d)), collapse = " | "), " |"),
    apply(d, 1, function(x) paste0("| ", paste(gsub("\\|", "/", x), collapse = " | "), " |")))
}
# Internal checks: capital as a control for all assets; debtor residual.
internal <- lapply(c(1722,1750), function(y) {
  d <- filter(debtors, year == y); f <- filter(fund, year == y); cc <- filter(checks, year == y)
  capital <- f |> filter(standard_account_name == "capital")
  # In 1750 closing capital is the second December debit, without explicit
  # closing words. Retain this as a candidate control, not a parsed balance.
  ce <- entries[entries$account_id == capital$account_id, ]
  control <- capital$closing_balance
  if (is.na(control)) {
    candidate <- ce$amount[ce$side == "debit" & ce$category == "fund_flow" &
      grepl("parthijen", key(ce$description_raw))]
    if (length(candidate)) control <- tail(candidate, 1)
  }
  other_assets <- f |> filter(standard_account_name %in% c("cash", "houses", "other"), !grepl("^de kerk$", key(raw_name)))
  implied_debtors <- control-sum_complete(other_assets$closing_balance)
  tibble(year=y, debtor_accounts=nrow(d), institutional_accounts=sum(d$institutional_debtor),
    debtor_closing_sum=sum_complete(d$closing_balance),
    known_debtor_closing_subtotal=sum(d$closing_balance,na.rm=TRUE),
    missing_debtor_closings=sum(is.na(d$closing_balance)),
    capital_control=control, other_asset_closings=sum_complete(other_assets$closing_balance),
    debtor_control_residual=implied_debtors,
    debtor_minus_residual=sum_complete(d$closing_balance)-implied_debtors,
    balanced_accounts=sum(abs(cc$debit_credit_difference)<1/640,na.rm=TRUE),
    unbalanced_accounts=sum(abs(cc$debit_credit_difference)>=1/640,na.rm=TRUE),
    incomplete_amount_accounts=sum(is.na(cc$debit_credit_difference)),
    total_debits=sum_complete(cc$total_debits), total_credits=sum_complete(cc$total_credits))
}) |> bind_rows()
transfer_check <- debtors |> group_by(year) |> summarise(transferred_in=sum_complete(transferred_in),
  transferred_out=sum_complete(transferred_out), difference=transferred_in-transferred_out, .groups="drop")
# The Council of Policy text is read only to quote the paragraphs that contain the
# benchmark numbers; nothing from it enters the parser.
# Read the local Council transcription independently; do not change its text.
council <- xml2::read_xml(unz(file.path(root,"sources","Transcriptions. Council of Policy.docx"),"word/document.xml"))
paragraphs <- vapply(xml2::xml_find_all(council,".//*[local-name()='p']"),xml2::xml_text,character(1))
council_hits <- grep("151637|110556|16430|76300|4450|9 February 1723", paragraphs)
failures <- checks |> filter(is.na(debit_credit_difference) | abs(debit_credit_difference)>1/640)
# Report text. The numerical statements in it (e.g. the 475.70 Rootenburgh gap, the
# 14787-guilder cash gap) were written for this pilot run and are not recomputed.
report <- c("# Pilot ledger parser v3: 1722 and 1750", "",
  "Run from the project root: `Rscript src/R/70_pilot_ledger_parser_v3.R`. Use `--check` to recompute without writing. The script refuses to overwrite existing outputs. No packages installed. Only the four requested data/report outputs are written; line-level evidence is embedded in the account CSVs as JSON.", "",
  "## Coverage and row accounting", "",
  "Both requested years exist: GEM K 1348 (1722), kas_doc_0051; GEM K 1352 (1750), kas_doc_0074. No year substitution. Both contain opening entries, annual postings, closing entries and certification dated the following year. Complete-looking annual coverage does not imply every transcribed number is complete or correct.", "",
  md_table(coverage), "",
  "Fully handled includes recognized title/header/blank/certification rows. Account rows handled excludes those structural rows. Logged means at least one unresolved field or arithmetic check failure; the usable part of a logged row is retained. Multiple reasons may occur for a row. This is coverage, not independently verified accuracy.", "",
  "## Validation (decimal Cape guilders; difference = parsed minus supplied target)", "",
  md_table(targets), "",
  paste0("Albert Bergh: conditional opening principal = ", fmt(bergh$opening_principal),
    "; implied interest rate = ",fmt(bergh$implied_interest_rate),
    "; interest/opening balance = ",fmt(bergh$charge_to_opening_balance_ratio),". The 6% result is calculated, not assumed in parsing."), "",
  "1750 deviations of less than one guilder mostly reflect rounded benchmark amounts. These comparisons use the explicit transfer-to-capital entries for nominal accounts; independent sums of postings are checked separately. A matching transfer is not proof that every monthly entry sums correctly.", "",
  "## Internal checks", "", md_table(internal), "", md_table(transfer_check), "",
  "Capital is a control for all assets, not debtors alone. The residual subtracts cash, ornaments and houses from capital. 1750 uses the December debit of capital (226429:5) as a conditional closing control: the other debit independently matches relief plus church transfers, and capital postings balance. The text says only 'verschijde parthijen over Largo Journaal', so the CSV labels this inference. The cash row's extra seven cells are not used as a debtor control. No separate explicit debtor-list control total was found. Known closing subtotals exclude missing values and are not complete balances.", "",
  "For 1750 the known debtor subtotal is 207227.20 and the residual control is 207702.90: the gap is 475.70. The only missing closing amount is Otto Willem Rootenburgh's malformed `475:14:-:-`, whose stated total is `475:14:-` (475.70). This strongly suggests an extra zero component in transcription, but the strict parsed closing remains NA; moreover his debit postings fall one guilder short of that stated total. Thus a plausible reconciliation is documented without treating it as a validated observation.", "",
  "Accounts with unequal posting sums or incomplete amounts:", "", md_table(failures), "",
  "Stated Somma/Soma totals are excluded from posting sums. Amount-only totals require an exact match to preceding postings. Comparisons use a tolerance of half a penning; no amount is adjusted to achieve balance. All failed stated-total comparisons are also in the log.", "",
  "## 1722 Council reconciliation", "",
  "The local Council source is C 57 (old no. 17), resolution dated 9 February 1723, reproducing the 1722 account certified 2 February 1723. Its period agrees with this ledger. The 110556 figure is a December closing balance after receipts, spending and the building write-off, not January capital merely net of the write-off.", "",
  "The ledger capital opening is 151637:13:8, receipts 9887, interest 4411:10 and net relief 4933:8:12. Gross relief includes a 72-guilder credit offset. Ledger capital closing reads 110566:1:4, whereas the Council reads 110556:1:4: a ten-guilder difference. The ledger cash closing reads 1643:18:12, whereas the Council reads 16430:18:12. That 14787-guilder gap is consistent with a missing zero in the ledger transcription, but is not silently corrected. Independent cash-posting and capital arithmetic show additional discrepancies.", "",
  paste0("Ledger noninstitutional debtor closing claims total ",fmt(sum_complete(debtors$closing_balance[debtors$year==1722 & !debtors$institutional_debtor])),
    "; Council bonds plus overdue interest total 80750.7500. The individual ledger balances combine principal and interest. The two Council components (76300 and 4450:15) cannot be separately recovered without additional assumptions or opening-book/journal evidence; the validation table therefore reports NA for those components."), "",
  "Council excerpts (paragraph indices in word/document.xml):", "",
  paste0("- ",council_hits,": ",paragraphs[council_hits]), "",
  "## Definitions and limitations", "",
  "Account IDs are document:table:header-row, not folio references, which repeat. Impersonal headings use an explicit vocabulary; remaining named headings are debtor accounts, including inter-diaconal institutional loans. Zero/dormant accounts are included in the count. Unknown future headings must be reviewed before scaling.", "",
  "Amounts use guilders + stuivers/20 + penningen/320. Dash means zero; a missing final penningen component is treated as zero. Only unambiguous punctuation variants are normalized. Invalid subunits and malformed extra components return NA. Three 11-cell rows in 1722 have an empty final cell and retain the normal layout. The 1750 17-cell row has a nonempty trailing block, preserved in the log with no inferred account assignment.", "",
  "total_debits/total_credits include opening and closing postings but exclude repeated totals; operating_debits/credits exclude explicit opening/closing entries. For nominal fund accounts closing_balance is the amount transferred to capital, not an asset balance carried forward. Absent opening/closing values remain NA, except a fully offset debtor account can have a documented zero residual closing.", "",
  "Mixed principal/interest receipts remain available as mixed_or_unallocated_receipts while interest_paid and principal_repaid become NA. Bare Cassa receipts cannot be allocated. Cassa debits referencing capital folio 1 are flagged as ambiguous openings/advances. Named transfers require a matching debtor heading; counterparty and side remain in line JSON. A transfer mismatch of one stuiver is not reconciled by changing either side.", "",
  "Opening principal and implied rates are conditional only where a single annual interest payment equals the single annual charge, opening equals closing and no principal flow occurs. The assumption that this payment clears all opening accrued interest is explicit in each row; older arrears can violate it. Otherwise principal/rate is NA. No universal 6% rate is imposed. Rates are charge/principal, not annualized for partial years. The separate charge/opening-balance ratio is not an interest rate on principal. Arrears flags capture explicit wording or charges exceeding known payments; FALSE does not establish absence of older unpaid interest. Instrument terms are searched in transaction descriptions; a blank means no such wording there, not that the debt lacked security.", "",
  "## Feasibility", "",
  "This approach scales well for account segmentation, money parsing and auditable fund totals in the standard ten-column ledgers. It does not yet support an unattended publication-quality principal/arrears panel. Spelling variation is manageable with reviewed dictionaries; bookkeeping semantics, bundled repayments, inconsistent folio references and transcription errors need targeted review. Debtor balances often include accumulated interest. The 1750 text also contains conflicting durations and principal amounts; the original images/journals are needed to adjudicate them.", "",
  "Split/extra cells require geometry-specific adapters. The known 1770 four-column journal is a separate parser task; 11/17-cell layouts cannot be treated as generic ten-column rows. Illegible stuivers must remain unknown, not inferred solely from equality of totals. Missing deposit years cannot be reconstructed: the protocol reports 126 distinct document years over 1670-1825 and specifically identifies 1760-1762 and 1765 as missing; other gaps require catalogue checking.", "",
  "Planning estimate (judgment from two volumes, not a measured corpus rate): allow one layout/lexicon review per volume, roughly 2-4 hours for a regular volume plus exception review, and 1-3 days for a materially different journal/layout. Across 25 volumes that is a baseline 50-100 review hours plus perhaps 3-6 exceptional-volume adapters and image checks. A 1686-1825 build should first inventory each volume's geometry and coverage, then validate opening/closing controls and counterpart transfers. Separate principal, arrears and new lending will require more manual work than account totals. These two years do not justify extrapolating a fixed parse-accuracy rate to all years.")
cat(paste(md_table(targets),collapse="\n"),"\n")
print(coverage, width=Inf); print(internal,width=Inf)
cat("Log entries:",nrow(parse_log),"; distinct logged rows:",sum(rows$logged),"\n")
if (!check_only) {
  ensure_dir(out_dir)
  readr::write_csv(fund, outputs[1], na = "NA")
  readr::write_csv(debtors, outputs[2], na = "NA")
  readr::write_csv(parse_log, outputs[3], na = "NA")
  writeLines(enc2utf8(report), outputs[4], useBytes = TRUE)
  cat("Created:\n",paste(outputs,collapse="\n"),"\n")
}
