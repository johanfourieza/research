local({
 a<-grep('^--file=',commandArgs(FALSE),value=TRUE)
 p<-if(length(a))dirname(normalizePath(sub('^--file=','',a[1]),winslash='/',mustWork=FALSE)) else getwd()
 candidates<-c(file.path(Sys.getenv('CHURCH_CREDIT_ROOT'),'src/R/config_v3.R'),file.path(p,'config_v3.R'),file.path(p,'src/R/config_v3.R'),file.path(getwd(),'src/R/config_v3.R'))
 hit<-candidates[file.exists(candidates)];if(!length(hit))stop('Cannot find config_v3.R; set CHURCH_CREDIT_ROOT.')
 source(hit[1],local=.GlobalEnv)
})
source('src/R/text_keys_v3.R')
source('src/R/wording_rules_v3.R')
# =======================================================================================
# 72_build_fund_series_v3.R
# Church Credit (Fourie and Theron), deaconry ledger build v3, stage 2 of 11.
#
# PURPOSE
#   Parse every standard ten-column ledger of the Cape Town Dutch Reformed Church
#   deaconry account books (GEM-K 1341-1365, DRC Archive, Stellenbosch), 1685-1829, into
#   accounts and postings; classify each posting from its Dutch wording and contra
#   folio; and build the annual fund series (capital, cash, houses, interest, alms and
#   other income, relief and church spending, loan book). The parsed debtor accounts
#   are the raw material of the debtor panel built in script 73.
#
# POSITION IN THE PIPELINE
#   Run by 76_run_ledger_pipeline_v3.R as run_order 2, after 71 (which it sources).
#   Its functions build_funds_v3() and ledger_signature_v3() are reused by 73 and later
#   stages. parse_ledgers_v3() extends the pilot parser in 70_pilot_ledger_parser_v3.R
#   (1722 and 1750 only) with corpus-wide spelling and layout rules.
#
# INPUTS (read only)
#   output/data/archive_v2/church_archive_docx_rows_v2.csv.gz      (transcribed rows)
#   output/data/archive_v2/church_archive_document_inventory_v2.csv (catalogue)
#   output/data/v3/ledger_parsed_cache_v3.rds   (optional; reused if its signature
#     matches, see build_funds_v3)
# OUTPUTS (output/data/v3/)
#   fund_accounts_annual_v3.csv     one row per impersonal (fund) account and year
#   fund_series_annual_v3.csv       one row per year 1685-1829, including missing years
#   fund_series_gap_diagnosis_v3.csv          (via 76_diagnose_ledger_v3.R)
#   fund_capital_controls_v3.csv, debtor_excluded_nonloan_accounts_v3.csv
#                                             (via 72_repair_controls_v3.R)
#   ledger_parsed_cache_v3.rds, ledger_build_cache_v3.rds   (caches)
#   ledger_build_profile_v3.out, ledger_build_profile_summary_v3.txt   (profiling)
#
# HOW TO RUN (from the project root)
#   Rscript src/R/72_build_fund_series_v3.R --overwrite      (or --check: write nothing)
#   Runtime: about 3 minutes for a full parse on the authors' Windows machine (178 s
#   reported in 76_diagnose_ledger_v3.R); seconds when the parse cache is valid.
#   Packages: dplyr, readr, jsonlite, stringr, tibble; base tools (md5sum) and utils.
#
# SOURCE CONVENTIONS
#   Each ledger row has ten cells: reference number, heading, then four debit cells
#   (date, description, contra folio, amount) and four credit cells. Contra folio 1 is
#   the capital account and folio 2 the cash account ("cassa").
#   Amounts are guilders:stuivers:penningen, value = g + s/20 + p/320.
#   The ledger guilder is 1/3 rixdollar before 1 January 1744 and 1/2.4 from then on
#   (unit columns are added in 72_repair_controls_v3.R). Transcribed amounts are never
#   altered; corrections live in *_checked columns with their evidence. Missing years
#   are never interpolated: they stay as rows with NA and quality = "missing".
#
# CACHE NOTE
#   The parse cache signature is the MD5 of 71_inventory_ledger_geometry_v3.R, this file
#   and the two archive inputs; ledger_signature_v3() adds 72_repair_controls_v3.R. Any
#   edit to parser scripts invalidates both caches; a controls-only edit invalidates
#   only ledger_build_cache_v3.rds. Comment-only edits leave analytical results unaffected;
#   the cache files' own hashes change. 76_run_ledger_pipeline_v3.R deletes both caches
#   before a clean run in any case.
# =======================================================================================
# Original header line:
# All original pilot computations retained below, with documented corpus spelling extensions.
source(file.path("src", "R", "71_inventory_ledger_geometry_v3.R"))
#' Parse selected ledger rows into accounts, postings and account-year records.
#' @param selected_rows rows of church_archive_docx_rows_v2 for standard ledgers.
#' @return list(rows, accounts, entries, fund, debtors, parse_log):
#'   accounts  one row per account heading (account_id = document:table:header row);
#'   entries   one row per posting side, with its category and evidence fields;
#'   fund      impersonal accounts with totals, opening, closing and operating flows;
#'   debtors   personal accounts with interest, repayment, advance and transfer sums;
#'   parse_log every row or posting that could not be read or failed a check.
#' Every source row ends up as a structural row, a parsed posting, or a logged
#' exception (asserted at the end). Nothing is set to zero to make an account balance.
#' Known failure cases: competing transcriptions of one year (aggregates withheld),
#' text beyond the tenth cell, journal-only years, malformed amounts (NA and logged).
parse_ledgers_v3 <- function(selected_rows) {
add_fields_v3 <- function(x, ...) {
  z <- as.list(x); fields <- list(...)
  z[names(fields)] <- fields
  tibble::as_tibble(z)
}
# Normalised key: ASCII, lower case, punctuation to single spaces (see key_v3 in 71 and
# its fixed ICU transliteration rule).
key <- function(x) {
  x <- ascii_v3(x)
  x <- tolower(gsub("[^a-zA-Z0-9]+", " ", x))
  trimws(gsub(" +", " ", x))
}
json <- function(x) as.character(jsonlite::toJSON(x, auto_unbox = TRUE, na = "null"))
#' Convert one transcribed amount to decimal ledger guilders, or NA.
#' Example: "f12:10:8" = 12 + 10/20 + 8/320 = 12.525; "f-:-:-" = 0 (dash means zero).
money <- function(x) {
  # Twenty stuivers per guilder, sixteen penningen per stuiver. Never repair
  # digits using an account total. Only punctuation/zero conventions repaired.
  x <- trimws(gsub("[\u2012\u2013\u2014\u2212]", "-", x))
  x <- sub("^(Somma|Soma)\\s*", "", x, ignore.case = TRUE)
  # Later books express fractional stuivers explicitly, including sixths.
  # Read these fractions literally; never use totals to repair a digit.
  fx <- gsub("\u00bd", " 1/2", x, fixed=TRUE)
  fx <- gsub("\u00bc", " 1/4", fx, fixed=TRUE)
  fx <- gsub("\u00be", " 3/4", fx, fixed=TRUE)
  fx <- gsub('\u2153',' 1/3',fx,fixed=TRUE)
  fx <- gsub('\u2154',' 2/3',fx,fixed=TRUE)
  fx <- gsub('\u2159',' 1/6',fx,fixed=TRUE)
  fx <- gsub('\u215a',' 5/6',fx,fixed=TRUE)
  # Amount with an explicit fraction of a stuiver, e.g. "f12:7 1/2" = 12 + 7.5/20.
  fm <- stringr::str_match(fx, "^[fF\u0192]?([0-9]+):([0-9]+)\\s+([0-9]+)/([0-9]+)\\s*$")
  if (!is.na(fm[1,1])) {
    v <- as.numeric(fm[1,2:5])
    if(v[4]>0 && v[3]<v[4] && v[2]+v[3]/v[4]<20)
      return(v[1]+(v[2]+v[3]/v[4])/20)
    return(NA_real_)
  }
  # Punctuation conventions only (no digit is ever changed):
  #   "f850:16-" -> 850:16:- (final penningen omitted); "5004:--" -> 5004:-:-;
  #   "1258:3-:-" -> 1258:3:- (stray dash after a digit); "34-:-" -> 34:-:-.
  # Stuivers >= 20 or penningen >= 16 cannot be valid and give NA (e.g. "f859:93:-").
  x <- gsub("[\u0192fF[:space:]]", "", x)
  x <- sub(':$','',x)
  x <- sub('^([0-9]+)-:+-$','\\1:-:-',x)
  x <- sub(":--$", ":-:-", x)
  x <- gsub('([0-9])-:', '\\1:', x)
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
# Unit tests of the amount reader; the script stops if any fails.
stopifnot(money("f12:10:8") == 12.525, money("f-:-:-") == 0,
  is.na(money("f859:93:-")), is.na(money("f12:?:-")),
  money("f5004:--") == 5004, money("Somma f850:16-") == 850.8)
#' Map an account heading to a standard fund account, or NA for a personal (debtor)
#' account. First matching pattern wins (names may repeat in the vector). Wording:
#'   capital "'t Capitaal (der arme)"; cash "Cassa"; alms "Aalmoesen"; interest
#'   "Interessen", "Reekening van Interest"; graves "Grafsteden"; poor boxes
#'   "Armbussen"; legacies "Testamenten", "Giften"; seat rent "Gestoeltens"; fines
#'   "Vonnissen"; houses "Huijsen"; relief "Onkosten der armen", "Den armen";
#'   church spending "Onkosten der kerk", "Caapse kerk"; profit and loss "Winst en
#'   Verlies"; other "De Kerk", "Kerkelijke ornamenten", "Dubieuse Schulden" (doubtful
#'   debts); manumission fees "Vreijtegevene" (manumitted slaves); house rent
#'   "Huijshuur"; other assets "Kleedingstukken" (clothing), "de Bibliotheecq",
#'   "Corenmolen aan Stellenbosch" (corn mill).
#' DEFECT (recorded, not fixed): "Oncosten der kerk" (spelt with c, 1707) misses the church pattern
#' "onkosten.*kerk" and is caught by the later relief pattern "oncost", so 1707 church
#' spending (f544:12) is classified as relief spending. 1707 relief is NA in the
#' current outputs because the relief account's closing is missing.
standard_name <- function(x) {
  k <- key(x)
  patterns <- c(capital = "capit[a]?a[l]?|captaal", cash = "^cassa$", alms = "a[ae]lm[oi]s|a[ae]lmoes",
    interest = "intr[eo]st|interest|interessen", graves = "gra[fv]+ste",
    poor_boxes = "a[ae]?rmb[ou]s", legacies = "testament|gif[f]?ten", seat_rent = "gestoelt",
    fines = "von+is", houses = "^huijs|^huis|^huizen", relief_spending = "onkosten.*armen",
    church_spending = "onkosten.*kerk", profit_loss = "winst.*verlies", other = "^de kerk$|ornament|dubieu", manumission_fees = "vre?ij ?te ?gee?ven", house_rent = "^hu[ijy]+[sz].*(huur|huer)|^huur", relief_spending = "^(den|d|de|caapse) armen$|oncost|on kost", church_spending = "^ca[abp]+[sz]e kerk$", other_assets = "^kleeding|^de biblioth|^[ck]ore[n ]*m[o]")
  hits <- names(patterns)[vapply(patterns, grepl, logical(1), x = k)]
  if (length(hits)) hits[1] else NA_character_
}
# Name tests: surnames containing "huijs" must not become the houses account.
stopifnot(is.na(standard_name("Hendrik Gildenhuijsen")),
  is.na(standard_name("Claas van de Westhuijsen")),
  standard_name("Huijsen over Bouwstoffen") == "houses")
## ---- Pass 1: segment rows into accounts and posting sides --------------------------
rows <- selected_rows |> arrange(document_year, document_id, table_index, row_index)
cells <- lapply(rows$cells_json, jsonlite::fromJSON)
stopifnot(all(lengths(cells) == rows$cell_count))
logs <- list(); lines <- list(); headers <- list()
log_row <- function(i, reason, side = "row", severity = "unresolved") {
  logs[[length(logs) + 1L]] <<- list(year = rows$document_year[i],
    document_id = rows$document_id[i], source_document = rows$archive_member[i],
    table_index = rows$table_index[i], row_index = rows$row_index[i],
    source_row_id = rows$source_row_id[i], side = side, severity = severity,
    reason = reason, row_text = rows$row_text[i], cells_json = rows$cells_json[i])
}
# A new document or table resets the current account. A row with a numeric reference
# in cell 1 and a name in cell 2 opens a new account heading.
account <- NA_character_; document <- ""; table <- NA_real_
row_disposition <- rep("structural", nrow(rows))
for (i in seq_len(nrow(rows))) {
  c <- cells[[i]]; c[is.na(c)] <- ""
  if (rows$document_id[i] != document || !identical(rows$table_index[i], table)) {
    account <- NA_character_; document <- rows$document_id[i]; table <- rows$table_index[i]
  }
  if (length(c) < 10L) {
    if (rows$row_index[i] <= 3L && length(c) <= 3L) next
    log_row(i, "Unsupported short row layout"); next
  }
  # Heading variants: bracketed reference ("12[3]") or no reference but a recognised
  # fund heading (e.g. the 1791 "Aalmoesen").
  header_variant <- nzchar(c[2]) &&
    (grepl("^([0-9]+\\[[0-9]+\\]|\\[[0-9]+\\])$",c[1]) ||
     (!nzchar(c[1]) && !is.na(standard_name(c[2]))))
  if ((grepl("^[0-9]+$", c[1]) && nzchar(c[2])) || header_variant) {
    account <- rows$source_row_id[i]
    sn <- standard_name(c[2])
    headers[[length(headers) + 1L]] <- list(account_id = account,
      year = rows$document_year[i], raw_name = c[2], standard_account_name = sn,
      account_type = ifelse(is.na(sn), "debtor", "impersonal"),
      # Institutional debtors flagged here: "Diaconie van ..." (country deaconries),
      # "d' E: Compagnie" (the VOC), "Burgerraad".
      institutional_debtor = grepl("(^| )diacon|^d e(de)? compagnie$|burger ?raad", key(c[2])) && is.na(sn),
      document_id = document, source_document = rows$archive_member[i],
      table_index = table, header_row_index = rows$row_index[i], header_i = i)
    row_disposition[i] <- "account"
    if(header_variant) log_row(i,"Heading layout variant: missing or bracketed reference; named heading retained",severity="layout_variant")
  }
  if (length(c) > 10L && any(nzchar(c[11:length(c)]))) {
    log_row(i, "Nonempty extra cells: first ten parsed; extra block retained but account attribution unresolved", "extra_cells")
  }
  # "Verwys" (cross-reference) rows and empty rows carry no posting.
  if (key(c[1]) == "verwys" || all(!nzchar(c))) next
  if (is.na(account)) { log_row(i, "No account header context"); next }
  for (side in c("debit", "credit")) {
    j <- if (side == "debit") 3:6 else 7:10
    date <- c[j[1]]; desc <- c[j[2]]; folio <- c[j[3]]; raw <- c[j[4]]
    if (all(!nzchar(c[j]))) next
    # Audit certificate lines ("aldus gedaan ...", "commissaris politicq") are skipped.
    if (!nzchar(raw) && grepl("aldus ge|commissaris politic", key(desc))) next
    k <- key(desc); amount <- money(raw)
    # Stated total: amount cell reads "Somma f..." / "Soma f...".
    category <- if (grepl("^som+?[am]a?", key(raw))) "stated_total" else "unclassified"
    # An unlabelled amount-only line is accepted as a total only later, if it
    # equals all preceding postings on that side in this account.
    if (!nzchar(desc) && !nzchar(date) && category != "stated_total") category <- "amount_only"
    # Closing wording: "p:r 't capitaal omme te sluijten" (to close: carried to next
    # year's book, not cash) or "balans". A debit "aan balans" is an opening.
    if (grepl("slu[ijy]+t|balan", k)) category <- if (side == "debit" && grepl("^(aan|aen|a) balan", k)) "opening" else "closing"
    # Opening wording: debit "aan 't capitaal (over restant)", i.e. the balance brought
    # forward from the capital account (for the remaining balance).
    if (category == "unclassified" && side == "debit" &&
        grepl("^(aan|aen|a) (t )?capit[a]?a[l]?( over restand| over restant)?$", k)) category <- "opening"
    if (is.na(amount)) log_row(i, if (nzchar(raw)) "Unparseable amount or out-of-range subunit" else "Description/date without amount", side)
    lines[[length(lines) + 1L]] <- list(account_id = account, i = i,
      source_row_id = rows$source_row_id[i], row_index = rows$row_index[i], side = side,
      date_raw = date, description_raw = desc, folio_raw = folio, amount_raw = raw,
      amount = amount, category = category, counterparty = NA_character_)
    row_disposition[i] <- "account"
  }
}
## ---- Pass 2: classify each posting from its wording and contra folio -----------------
accounts <- bind_rows(headers); entries <- bind_rows(lines)
message("Segmented ",nrow(accounts)," accounts and ",nrow(entries)," postings")
account_keys <- key(accounts$raw_name)
entry_groups <- split(seq_len(nrow(entries)), entries$account_id)
entry_category <- entries$category
entry_counterparty <- entries$counterparty
entry_keys <- key(entries$description_raw)
for (a in seq_len(nrow(accounts))) {
  h <- accounts[a, ]; ix <- entry_groups[[h$account_id]]
  for (j in ix) {
    k <- entry_keys[j]; side <- entries$side[j]; i <- entries$i[j]
    # A credit to the capital account worded as a closing is an inflow to capital.
    if(h$standard_account_name %in% "capital" &&
       side=="credit" && entry_category[j]=="closing") {
      entry_category[j] <- "fund_flow"
      log_row(i,"Capital credit closing transfer is an inflow, not closing capital stock",side,"interpretation")
    }
    # Amount-only line: a total only if it equals the sum of the preceding postings on
    # that side to within 1/640 guilder (half a penning, the rounding tolerance used
    # throughout); a zero is a placeholder; otherwise logged.
    if (entry_category[j] == "amount_only") {
      prev <- ix[ix < j & entries$side[ix] == side & !entry_category[ix] %in% c("stated_total", "amount_only")]
      if (length(prev) && !anyNA(entries$amount[prev]) && !is.na(entries$amount[j]) &&
          abs(sum(entries$amount[prev]) - entries$amount[j]) < 1/640) entry_category[j] <- "stated_total"
      else if (identical(entries$amount[j], 0)) entry_category[j] <- "zero_placeholder"
      else log_row(i, "Unlabelled amount cannot be verified as a total", side)
    }
    # In personal accounts the contra folio identifies capital (1) and cash
    # (2), even when the clerk wrote the other account's name.
    # Personal account, description names capital or cash:
    #   folio 1 debit  = opening ("aan 't capitaal", balance brought forward);
    #   folio 1 credit = closing ("p:r 't capitaal omme te sluijten");
    #   folio 2 debit  = new cash advance ("aan cassa");
    #   folio 2 credit naming capital but not cash = cash receipt not yet allocated.
    # LIMITATION: year-end closings written "per capitaal omme te sluijten" with folio 2
    # (e.g. Rijkvoet 1759, Wijffenbagh 1767) are read here as cash receipts. The later
    # posting layer (73_checked_postings_v3.R) reclassifies them; 76_round4_validation
    # lists them in ledger_round4_closing_reclassifications_v3.csv.
    if(h$account_type=='debtor' && !entry_category[j] %in% c('stated_total','amount_only','zero_placeholder') &&
       grepl('capit|capta|capt|cassa',k)) {
      fol<-trimws(entries$folio_raw[j])
      if(fol=='1') {entry_category[j]<-if(side=='debit')'opening' else 'closing';next}
      if(fol=='2' && side=='debit') {entry_category[j]<-'new_advance';next}
      if(fol=='2' && side=='credit' && !grepl('cassa',k)) {entry_category[j]<-'unallocated_receipt';log_row(i,'Cash contra folio 2; allocation unresolved',side);next}
    }
    if (entry_category[j] != "unclassified") next
    # Early-book capital references, any side: "aant capital over obligatie", "p:r cap:l".
    capref_early <- grepl('^((aan|aen|an|a|aent|per|p r|pr) )?(t ?)?cap(it| l)',k)
    if(h$account_type=='debtor' && capref_early) {
      entry_category[j] <- if(side=='debit') 'opening' else 'closing'
      next
    }
    # Later ledgers replace 'om te sluiten' with dated capital transfers,
    # and close nominal accounts through Winst en Verlies.
      # Post-1750 books: a January capital debit is the opening; a December
      # ("ult:o Xber", "Decemb:r") credit to capital, or a nominal account's December
      # transfer to capital or to "Winst en Verlies", is the closing.
    if (h$year > 1750) {
      dt <- key(entries$date_raw[j])
      capref <- grepl("^(aan|aen|a|per|p r|pr) (t )?capit", k)
      nominal <- h$account_type == "impersonal" && !h$standard_account_name %in%
        c("capital","cash","houses","other_assets","other")
      if(capref && side=="debit" && grepl("jan",dt)) {
        entry_category[j] <- "opening"; next
      }
      if(grepl("dec|xber|x ber",dt) &&
         ((capref && side=="credit") || (nominal &&
          (capref || grepl("^(aan|aen|a|per|p r|pr) winst.*ver",k))))) {
        entry_category[j] <- "closing"; next
      }
      # Manumission fees close in December to "Onkosten der armen" (relief).
      if(h$standard_account_name %in% "manumission_fees" && side=="debit" &&
         grepl("dec|xber|x ber",dt) && grepl("^(aan|aen) onkosten.*armen",k)) {
        entry_category[j] <- "closing"; next
      }
    }
    if (h$account_type == "impersonal") {
      # Capital's January credit is opening; remaining non-closing postings
      # are fund flows. The unlabelled December capital debit is kept separate.
      entry_category[j] <- if (h$standard_account_name == "capital" &&
        side == "credit" && grepl("jan", key(entries$date_raw[j]))) "opening" else "fund_flow"
      next
    }
    # Personal-account vocabulary:
    #   interest  "intrest", "interest", "interessen", "renten";
    #   repayment "afkorting" (part repayment), "aflegging" (paying off), "in voldoening"
    #             (in settlement), "capitaal en interest";
    #   advance   "aan cassa ... heeft opgenomen / ter leen / geleend" (borrowed).
    interest <- grepl("intrest|interest|interet|interess|inter$|renten", k)
    repayment <- grepl("af[f]?kort|af[f]?legg|voldoening|capit.*int", k)
    if (side=='debit' && grepl('cassa',k) && grepl('opgenomen|op geno|heeft op|ter leen|geleen',k)) entry_category[j]<-'new_advance'
    else if (side == "debit" && interest) entry_category[j] <- "interest_charged"
    else if (side == "credit" && grepl("cassa", k) && repayment && interest) {
      entry_category[j] <- "mixed_repayment"
      log_row(i, "Principal and interest paid in one amount; allocation unresolved", side)
    # Credit from cash for interest only: interest paid.
    } else if (side == "credit" && interest && grepl("cassa", k)) entry_category[j] <- "interest_paid"
    # "In voldoening" (settlement) receipts do not say how much is principal and how
    # much accrued interest: left unallocated. "gepaaijt" (paid) from cash = principal.
    else if (side == "credit" && repayment && grepl("cassa", k)) {
      if (grepl("voldoening", k)) {
        entry_category[j] <- "unallocated_receipt"
        log_row(i, "Settlement receipt does not identify principal versus accrued interest", side)
      } else entry_category[j] <- "principal_repaid"
    } else if (side == "credit" && grepl("cassa.*paaij", k)) entry_category[j] <- "principal_repaid"
    # Cash debit with capital folio 1: cannot tell an opening from an advance.
    else if (side == "debit" && grepl("cassa", k)) {
      if (entries$folio_raw[j] == "1") {
        entry_category[j] <- "ambiguous_opening_or_advance"
        log_row(i, "Cassa debit references capital folio 1; opening versus advance unresolved", side)
      } else entry_category[j] <- "new_advance"
      # Transfers between debtors. Counterparty = description without the leading
      # "per"/"aan" and without trailing "over/wegens/vide/als ..." text, e.g.
      # "per Jan Smit over 't capitaal" -> "jan smit". Matched to a same-year debtor
      # heading exactly, else by normalised edit distance <= 0.30 with a unique best
      # match. LIMITATION: the 0.30 threshold is the coder's choice, not calibrated in
      # the verification reports; links are refined again in 73.
    } else {
      cp <- sub("^(per|p r|pr|aan|aen|an|a) +", "", k)
      cp <- trimws(sub(' (over|wegens|weeg[a-z]*|vide|als) .*$', '', cp))
      possible <- which(accounts$year == h$year & accounts$account_type == "debtor" & account_keys == cp)
      if(!length(possible) && nzchar(cp) && !grepl('cassa|capit|winst|verlies|dubieu|interest|intrest',cp)) {
        pool <- which(accounts$year==h$year & accounts$account_type=='debtor' & accounts$account_id!=h$account_id)
        dist <- as.numeric(adist(cp,account_keys[pool]))/pmax(nchar(cp),nchar(account_keys[pool]))
        if(length(dist) && min(dist)<=.30 && sum(dist==min(dist))==1) possible<-pool[which.min(dist)]
      }
      if (length(possible) == 1L) {
        entry_category[j] <- if (side == "debit") "transfer_in" else "transfer_out"
        entry_counterparty[j] <- accounts$raw_name[possible]
      # Unmatched but transfer-like: "per twee/drie partijen", "diverse persoonen",
      # "2 crediteuren", or a capitalised personal name not in the exclusion list.
      } else if (grepl('^(per|p r|pr|aan|aen|an|a) ',k) &&
                 !grepl('cassa|capit|cap l|intrest|interest|renten|balan|sluijt|sluij[t]|vereff|liquid|sald|valid',k) &&
                 (grepl('part[hyie]+|pathie|divers.*persoon|[0-9] crediteur',cp) ||
                  (!grepl('^over |interess|interet|intrere|rente|casse|assa |winst|verlies|dubieu|biblioth|huis|huijs|onkost|kerk|reek|comptoir|compagn|om te|oblig',cp) &&
                   grepl(' ',cp) && grepl('[A-Z]',sub('^(aan|aen|an|a|per|p:r|pr)[: ]*','',entries$description_raw[j],ignore.case=TRUE))) ||
                  any(vapply(account_keys[accounts$year==h$year & accounts$account_type=='debtor'],function(n) startsWith(cp,paste0(n,' ')) || identical(cp,n),logical(1))))) {
        entry_category[j] <- if(side=='debit') 'transfer_in' else 'transfer_out'
        entry_counterparty[j] <- cp
      # Write-off: credit "per winst en verlies" or "per dubieuse schulden".
      } else if(side=='credit' && grepl('winst.*verlies|dubieu',k)) {
        entry_category[j] <- 'writeoff'
      } else {
        entry_category[j] <- if (side == "credit" && grepl("cassa", k)) "unallocated_receipt" else "unclassified"
        log_row(i, "Transaction type/counterparty unresolved", side)
      }
    }
  }
}
entries$category <- entry_category
entries$counterparty <- entry_counterparty
# Revisit cash-labelled personal credits using account context, before balances
# are aggregated. Later openings are read from source postings, never verifier data.
for(a in which(accounts$account_type=='debtor')) {
 h<-accounts[a,];ix<-entry_groups[[h$account_id]];e<-entries[ix,]
 if(!any(e$side=='credit' & grepl('cassa',entry_keys[ix])))next
 pool<-which(accounts$account_type=='debtor' & accounts$year>h$year & account_keys==account_keys[a])
 later<-numeric()
 if(length(pool)) {
  pool<-pool[accounts$year[pool]==min(accounts$year[pool])]
  for(p in pool) {
   z<-entries[entry_groups[[accounts$account_id[p]]],]
   vals<-z$amount[z$side=='debit' & z$category=='opening']
   if(length(vals))later<-c(later,sum(vals)/ifelse(h$year<1744 && accounts$year[p]>=1744,.8,1))
  }
 }
 revised<-cassa_categories_v3(e,later)$category
 for(j in which(revised!=e$category))log_row(e$i[j],paste('Cash wording/context reclassification:',e$category[j],'to',revised[j]),e$side[j],'interpretation')
 entries$category[ix]<-revised
}
## ---- Capital account post-processing ---------------------------------------------
# Only one opening credit per capital account; capital credits are income, not stock.
for (aid in accounts$account_id[accounts$standard_account_name %in% 'capital']) {
  ix <- which(entries$account_id==aid)
  op <- ix[entries$side[ix]=='credit' & entries$category[ix]=='opening']
  if(length(op)>1) entries$category[op[-1]] <- 'fund_flow'
  # A capital-account credit is income, never the asset stock carried forward.
  ci <- ix[entries$side[ix]=='credit' & entries$category[ix]=='closing']
  entries$category[ci] <- 'fund_flow'
  di <- ix[entries$side[ix]=='debit' & !entries$category[ix] %in% c('stated_total','amount_only') & !is.na(entries$amount[ix])]
  # Books to 1712 close capital with a final debit "aan diverse parthijen" or
  # "aan balans" (the last debit), rather than with "om te sluijten".
  if(length(di) && accounts$year[match(aid,accounts$account_id)]<=1712) {
    # Last debit to diverse parties is the closing, rather than an earlier expense transfer.
    last <- tail(di,1)
    if(grepl('divers|dievers|balan|ballan',key(entries$description_raw[last]))) {
      entries$category[di[entries$category[di]=='closing']] <- 'fund_flow'
      entries$category[last] <- 'closing'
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
sum_complete <- function(x) if (anyNA(x)) NA_real_ else sum(x)
get_sum <- function(e, cat, side = NULL, absent = 0) {
  ix <- which(e$category %in% cat & (is.null(side) | e$side %in% side))
  if (!length(ix)) return(absent)
  sum_complete(e$amount[ix])
}
## ---- Account-level totals and checks ---------------------------------------------
# Each account: debits and credits (totals and placeholders excluded) must balance and
# agree with the stated Somma to within 1/640 guilder; failures are logged, not fixed.
fund <- list(); debtors <- list(); checks <- list()
message("Posting classification complete; checking accounts")
for (a in seq_len(nrow(accounts))) {
  h <- accounts[a, ]; e <- entries[entry_groups[[h$account_id]], ]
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
  if(h$year>1750 && any(e$category=="closing")) closing_basis <- "explicit closing or dated year-end capital/profit-loss transfer; see line evidence"
  if (nrow(e) > 0 && all(!is.na(e$amount)) && all(e$amount == 0)) {
    opening <- 0; closing <- 0; closing_basis <- "explicit zero/dormant account"
  }
  if (is.na(closing) && h$account_type == "debtor" && !is.na(balance_diff) &&
      abs(balance_diff) < 1/640 && !any(e$category %in% c("unclassified", "amount_only"))) {
    closing <- 0; closing_basis <- "zero residual after fully offsetting postings"
  }
  common <- add_fields_v3(h[,setdiff(names(h),"header_i")], opening_balance = opening,
    total_debits = deb, total_credits = cred, closing_balance = closing,
    closing_basis = closing_basis, stated_debit_total = stated_d, stated_credit_total = stated_c,
    debit_credit_difference = balance_diff,
    source_row_ids = paste(unique(e$source_row_id), collapse = ";"),
    parsed_lines_json = json(e[,setdiff(names(e),c("i","account_id")),drop=FALSE]))
  checks[[a]] <- common[,c("year","raw_name","account_type","total_debits",
    "total_credits","debit_credit_difference","stated_debit_total","stated_credit_total")]
  if (h$account_type == "impersonal") {
    # For nominal accounts closing_balance is the transfer to capital, not an
    # asset carried to next year. Keep gross flow and transfer separate.
    fund[[length(fund) + 1L]] <- add_fields_v3(common,
      operating_debits = get_sum(e, "fund_flow", "debit"),
      operating_credits = get_sum(e, "fund_flow", "credit"))
    next
  }
  # Debtor quantities. Any mixed or unallocated receipt makes interest_paid and
  # principal_repaid NA rather than guessing the split.
  # LIMITATION: these raw panel fields were judged unusable for analysis by the first
  # verifier (LEDGER_VERIFICATION.md, section 8); the analysis uses the checked fields
  # rebuilt in 73_checked_postings_v3.R and 73_repair_panel_v3.R.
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
  # Security instruments named in the account: "obligatie" (bond), "kustingbrief"
  # (mortgage bond on land), "schepenkennis" (debt acknowledged before the aldermen),
  # "borg" (surety).
  text <- paste(e$description_raw, collapse = " ")
  instruments <- stringr::str_extract_all(key(text), "obligati[a-z]*|[ck]usting[a-z]*|sche[ep]+en ?kennis[a-z]*|borg[a-z]*")[[1]]
  # Arrears: explicit wording ("agterstallig", "veragterde interesten") or charges above
  # identified payments. LIMITATION: not used for the arrears results, which use the
  # prior-year-due measures built in 73_round3_products_v3.R.
  arrears <- if (grepl("agterstall|achterstall|veragter", key(text))) TRUE else
    if (is.na(paid) || is.na(charged)) NA else charged > paid + 1/640
  debtors[[length(debtors) + 1L]] <- add_fields_v3(rename(common,raw_debtor_name = raw_name),
    opening_balance = opening, opening_principal = principal,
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
# Coverage audit: every source row is structural, a parsed posting, or logged.
parse_log <- bind_rows(logs) |> distinct() |> arrange(year, row_index, side, reason)
issue_ids <- unique(parse_log$source_row_id)
accounts$has_issue <- accounts$account_id %in% issue_ids |
  accounts$account_id %in% entries$account_id[entries$source_row_id %in% issue_ids]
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
list(rows=rows, accounts=accounts, entries=entries, fund=fund, debtors=debtors, parse_log=parse_log)
}

#' Sum that is NA if any element is NA, and NA (not 0) for an empty vector.
complete_sum_v3 <- function(x) if (!length(x) || anyNA(x)) NA_real_ else sum(x)
#' Build the parsed ledger and the annual fund series.
#' @return list from parse_ledgers_v3() plus geometry, all_rows, annual (one row per
#'   year 1685-1829) and, after repair_controls_v3(), the *_checked and unit columns.
#' Reuses ledger_parsed_cache_v3.rds when its MD5 signature matches (see CACHE NOTE).
#' The cache stores the parse before the controls, which are always re-applied.
build_funds_v3 <- function() {
  parsed_cache <- file.path(ledger_out,'ledger_parsed_cache_v3.rds')
  # Signature paths are relative to the working directory: run from the project root.
  parser_signature <- tools::md5sum(c('src/R/71_inventory_ledger_geometry_v3.R','src/R/72_build_fund_series_v3.R','src/R/wording_rules_v3.R','src/R/text_keys_v3.R','src/R/config_v3.R',file.path(ledger_archive,'church_archive_docx_rows_v2.csv.gz'),file.path(ledger_archive,'church_archive_document_inventory_v2.csv')))
  if(file.exists(parsed_cache)) {
    old <- readRDS(parsed_cache)
    if(identical(old$signature,parser_signature)) {
      source('src/R/72_repair_controls_v3.R')
      return(repair_controls_v3(old$build))
    }
  }
  # Ledger years 1685-1829, substantive documents, not superseded. kas_doc_0039 and
  # kas_doc_0040 are two further transcriptions of the 1711 book (GEM-K 1346); only
  # kas_doc_0038 is kept, so that 1711 is not counted three times (first verifier).
  all_rows <- load_rows_v3(); geometry <- inventory_v3(all_rows)
  selected <- all_rows |> filter(document_year>=1685, document_year<=1829,
    substantive_word_document, canonical_status!="superseded_not_used_for_matching",
    !document_id %in% c('kas_doc_0039','kas_doc_0040')) |>
    semi_join(filter(geometry, document_type=="ledger"), by="document_id")
  # Do not choose between unresolved competing transcriptions by numerical fit.
  # Parse all for inspection, but withhold annual aggregates for duplicate years.
  b <- parse_ledgers_v3(selected)
  b$geometry <- geometry; b$all_rows <- all_rows
  fund <- b$fund
  # Non-loan asset classes; the pooled doubtful-debt account is a loan claim kept apart.
  fund$asset_class <- case_when(fund$standard_account_name %in% c("cash","houses","other_assets") ~ fund$standard_account_name,
    grepl("ornament", key_v3(fund$raw_name)) ~ "ornaments",
    grepl("dubieu", key_v3(fund$raw_name)) ~ "doubtful_debts", TRUE ~ NA_character_)
  fund$flags <- ifelse(fund$has_parse_or_check_issue, "parse_or_control_failure", "")
  # Later capital closings are unnamed December transfers to diverse parties.
  # Expose as candidates; never manufacture a balance or overwrite the pilot's closing.
  fund$closing_candidate <- NA_real_
  fund$closing_candidate_source <- NA_character_
  for (i in which(fund$standard_account_name=="capital" & is.na(fund$closing_balance))) {
    target_id <- fund$account_id[i]
    e <- b$entries |> filter(account_id==.env$target_id, side=="debit", category=="fund_flow",
      grepl("divers|dievers|verschij", key_v3(description_raw)), grepl("dec|xber|x ber",key_v3(date_raw)))
    if(nrow(e)==1L) {
      fund$closing_candidate[i] <- e$amount
      fund$closing_candidate_source[i] <- e$source_row_id
      fund$flags[i] <- paste(fund$flags[i], "unnamed_capital_closing_candidate",sep=";")
    }
  }
  b$fund <- fund
  # Annual series. A year with more than one competing ledger transcription gets NA
  # aggregates rather than a choice by numerical fit; a year with no ledger is kept
  # with quality "missing". No year is interpolated.
  annual <- lapply(1685:1829, function(y) {
    f <- filter(fund, year==y); d <- filter(b$debtors,year==y)
    docs <- geometry |> filter(year==y, document_type=="ledger", canonical_status!="superseded_not_used_for_matching")
    docs <- filter(docs,!document_id %in% c('kas_doc_0039','kas_doc_0040'))
    duplicate <- nrow(docs)>1
    val <- function(n, col="closing_balance") {
      z <- f[f$standard_account_name %in% n, col, drop=TRUE]
      if (duplicate) NA_real_ else complete_sum_v3(z)
    }
    cap <- val("capital"); candidate <- val("capital","closing_candidate")
    assets <- f |> filter(!is.na(asset_class), asset_class!="doubtful_debts")
    # Doubtful debt is still a loan claim; it is separately exposed because the
    # sum of named debtor headings need not include the pooled doubtful account.
    # Non-loan assets need a cash account; any missing component gives NA.
    nonloan <- if (duplicate || !"cash" %in% assets$asset_class) NA_real_ else complete_sum_v3(assets$closing_balance)
    loans <- if(duplicate) NA_real_ else complete_sum_v3(d$closing_balance)
    # Capital control = explicit capital closing, else the December candidate.
    control <- ifelse(is.na(cap),candidate,cap)
    # quality_reason lists every reason a year is not "complete".
    reason <- c(if(!nrow(docs)) "no surviving standard ledger",
      if(duplicate) "unresolved competing documents; aggregates withheld",
      if(nrow(docs) && !all(docs$certification_present %in% TRUE)) "certification not detected",
      if(nrow(docs) && any(!docs$standard_parser_applies)) "extra/unsupported cells",
      if(any(f$has_parse_or_check_issue) || any(d$has_parse_or_check_issue)) "parse/control failures",
      if(nrow(docs) && anyNA(c(cap,nonloan,loans))) "missing explicit totals or balances",
      # loan-book gap: debtor closings versus capital less non-loan assets.
      if(!is.na(loans-control+nonloan) && abs(loans-control+nonloan)>1/640) "loan-book reconciliation gap")
    z <- tibble(year=y, volume=paste(unique(docs$volume),collapse=";"),
      capital_opening=val("capital","opening_balance"), capital_closing=cap,
      capital_closing_candidate=candidate, capital_control=control,
      capital_stated_debit_total=val("capital","stated_debit_total"),
      cash=val("cash"), houses=val("houses"), ornaments=complete_sum_v3(assets$closing_balance[assets$asset_class=="ornaments"]),
      other_nonloan_assets=complete_sum_v3(assets$closing_balance[assets$asset_class=="other_assets"]),
      nonloan_assets=nonloan, pooled_doubtful_debts=complete_sum_v3(f$closing_balance[f$asset_class %in% "doubtful_debts"]),
      loan_book_debtor_sum=loans, known_debtor_subtotal=if(duplicate || !nrow(d)) NA_real_ else if(all(is.na(d$closing_balance))) NA_real_ else sum(d$closing_balance,na.rm=TRUE),
      loan_book_noninstitutional_sum=if(duplicate) NA_real_ else complete_sum_v3(d$closing_balance[!d$institutional_debtor]),
      loan_book_institutional_sum=if(duplicate) NA_real_ else complete_sum_v3(d$closing_balance[d$institutional_debtor]),
      missing_debtor_closings=sum(is.na(d$closing_balance)), loan_book_capital_residual=control-nonloan,
      loan_book_difference=loans-(control-nonloan),
      debtor_accounts=if(duplicate || !nrow(docs)) NA_integer_ else nrow(d),
      institutional_debtor_accounts=if(duplicate || !nrow(docs)) NA_integer_ else sum(d$institutional_debtor),
      quality=if(!nrow(docs)) "missing" else if(length(reason)) "partial" else "complete",
      quality_reason=paste(reason,collapse="; "))
    for (n in c("alms","interest","graves","poor_boxes","legacies","seat_rent","fines","house_rent","manumission_fees","profit_loss","other","relief_spending","church_spending")) {
      # NA means no separately identified account, not zero income.
      z[[if(n %in% c("relief_spending","church_spending")) n else paste0("income_",n)]] <- val(n)
    }
    z
  }) |> bind_rows()
  b$annual <- annual
  # Cache the parse before the controls (signature as above).
  if(!'--check' %in% commandArgs(TRUE)) saveRDS(list(signature=parser_signature,build=b),parsed_cache)
  source('src/R/72_repair_controls_v3.R')
  b <- repair_controls_v3(b)
  b
}
# Signature of the full build (parser plus controls); used by 73 to accept the cached
# build. Absolute paths: the cache is not portable between folders.
ledger_signature_v3 <- function() tools::md5sum(c(
  file.path(ledger_root,'src/R',c('71_inventory_ledger_geometry_v3.R','72_build_fund_series_v3.R','72_repair_controls_v3.R','wording_rules_v3.R','text_keys_v3.R','config_v3.R')),
  file.path(ledger_archive,'church_archive_docx_rows_v2.csv.gz'),
  file.path(ledger_archive,'church_archive_document_inventory_v2.csv')))
# Script mode: parse, write the fund outputs, diagnose gaps, cache the build.
if(sys.nframe()==0L) {
  started <- proc.time()
  if(!'--check' %in% commandArgs(TRUE)) Rprof(file.path(ledger_out,'ledger_build_profile_v3.out'))
  b <- build_funds_v3()
  Rprof(NULL)
  write_new_v3(b$fund, "fund_accounts_annual_v3.csv")
  write_new_v3(b$annual, "fund_series_annual_v3.csv")
  source('src/R/76_diagnose_ledger_v3.R')
  gap_diagnosis_v3(b)
  if(!'--check' %in% commandArgs(TRUE)) {
    saveRDS(list(signature=ledger_signature_v3(),build=b),file.path(ledger_out,'ledger_build_cache_v3.rds'))
    # Diagnostics only: top 25 profile entries (NA rows if fewer were sampled).
    capture.output(summaryRprof(file.path(ledger_out,'ledger_build_profile_v3.out'))$by.total[1:25,],
      file=file.path(ledger_out,'ledger_build_profile_summary_v3.txt'))
  }
  print(proc.time()-started)
  print(b$annual |> count(quality)); cat("Fund accounts:",nrow(b$fund),"\n")
}




