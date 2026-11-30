local({
 a<-grep('^--file=',commandArgs(FALSE),value=TRUE)
 p<-if(length(a))dirname(normalizePath(sub('^--file=','',a[1]),winslash='/',mustWork=FALSE)) else getwd()
 candidates<-c(file.path(Sys.getenv('CHURCH_CREDIT_ROOT'),'src/R/config_v3.R'),file.path(p,'config_v3.R'),file.path(p,'src/R/config_v3.R'),file.path(getwd(),'src/R/config_v3.R'))
 hit<-candidates[file.exists(candidates)];if(!length(hit))stop('Cannot find config_v3.R; set CHURCH_CREDIT_ROOT.')
 source(hit[1],local=.GlobalEnv)
})
source('src/R/text_keys_v3.R')
# =======================================================================================
# 71_inventory_ledger_geometry_v3.R
# Church Credit (Fourie and Theron), deaconry ledger build v3, stage 1 of 11.
#
# PURPOSE
#   Catalogue every transcribed Word document of the Cape Town Dutch Reformed Church
#   deaconry account books (GEM-K 1341-1365, DRC Archive, Stellenbosch) and record each
#   document's table geometry, so that the parser in script 72 is applied only to
#   documents laid out as the standard ten-column ledger. The file also defines the
#   shared paths and the write/key helpers that every later v3 ledger script sources.
#
# POSITION IN THE PIPELINE
#   Run first by 76_run_ledger_pipeline_v3.R (run_order 1). Also sourced as a helper by
#   72, 73, 76_build_real_series, 76_round2/3_validation, 76_validate_revision and the
#   inspection scripts. Upstream: the v2 archive extraction (src/R/50-55), which turned
#   the delivered transcription zip (sources/KAS_FINAAL VIR AFLEWER (20260716).zip) into
#   the row-level CSV read here. Downstream: 72_build_fund_series_v3.R.
#
# INPUTS (read only)
#   output/data/archive_v2/church_archive_docx_rows_v2.csv.gz
#     one row per table row of each transcribed .docx; cells_json holds the cell texts
#     exactly as transcribed. Transcribed text is never altered anywhere in v3.
#   output/data/archive_v2/church_archive_document_inventory_v2.csv  (document catalogue)
# OUTPUT
#   output/data/v3/ledger_volume_geometry_v3.csv   one row per .docx document
#
# HOW TO RUN (from the project root)
#   Rscript src/R/71_inventory_ledger_geometry_v3.R --overwrite
#     --check      compute and print; write nothing
#     --overwrite  replace existing outputs (without it the script stops on an existing
#                  file rather than overwrite it)
#   The project root is found by utils.R::v3_root, which searches upwards
#   for the marker file data_quality_handoff_2026-07-11.md; that file must ship with
#   the release. Packages: dplyr, readr, jsonlite (no installation is attempted).
#
# CACHE NOTE
#   The MD5 of this file is part of the parse-cache signature in script 72
#   (ledger_parsed_cache_v3.rds, ledger_build_cache_v3.rds). Any edit, including a
#   comment, invalidates both caches and forces a full re-parse; results are unaffected.
# =======================================================================================
# Additive v3 build. Run from project root; --check never writes outputs.
source(file.path("src", "R", "utils.R"))
suppressPackageStartupMessages(library(dplyr))
# Shared paths. ledger_out is the only directory the ledger build writes to.
ledger_root <- v3_root
ledger_out <- file.path(ledger_root, "output/data/v3")
ledger_archive <- file.path(ledger_root, "output/data/archive_v2")
# guess_max = Inf: read every row before guessing column types, so that sparse columns
# (many NA before the first value) are not mis-typed.
read_csv_v3 <- function(p) readr::read_csv(p, show_col_types = FALSE, guess_max = Inf)
#' Write one v3 output CSV, honouring --check and --overwrite.
#' @param x data frame (or other object accepted by readr::write_csv).
#' @param name file name inside output/data/v3.
#' Reorders columns only (identifiers first, then the presentation-unit columns
#' ending _const_unit and _rixdollars); values are untouched. Missing values are
#' written as the string "NA". Returns x invisibly under --check.
write_new_v3 <- function(x, name) {
  # Present settled units first while preserving all legacy audit columns.
  if(is.data.frame(x)) {
    front<-c(intersect(c('year','account_id','spell_id','debt_chain_id','raw_debtor_name','raw_name'),names(x)),grep('_const_unit$|_rixdollars$',names(x),value=TRUE))
    x<-x[,unique(c(front,names(x))),drop=FALSE]
  }
  p <- file.path(ledger_out, name)
  if ("--check" %in% commandArgs(TRUE)) return(invisible(x))
  if (file.exists(p) && !"--overwrite" %in% commandArgs(TRUE)) stop("Refusing to overwrite: ", p)
  readr::write_csv(x, p, na = "NA")
}
#' Normalised matching key for names and descriptions: transliterate to ASCII, lower
#' case, replace every non-alphanumeric run by one space. Example:
#' "p:r 't Capitaal omme te sluijten" -> "p r t capitaal omme te sluijten".
#' FIX 8: ICU Any-Latin; Latin-ASCII transliteration is independent of operating-system locale.
#' The release records stringi and ICU versions; C-locale equality is tested on all borrower headings.
key_v3 <- function(x) {
  x <- ascii_v3(x)
  trimws(gsub(" +", " ", tolower(gsub("[^a-zA-Z0-9]+", " ", x))))
}
#' Load all transcribed table rows. source_row_id = document_id:table_index:row_index
#' is the stable identifier used in every later evidence column.
load_rows_v3 <- function() {
  read_csv_v3(file.path(ledger_archive, "church_archive_docx_rows_v2.csv.gz")) |>
    mutate(source_row_id = paste(document_id, table_index, row_index, sep = ":"))
}
#' Inventory the geometry of each transcribed .docx.
#' @param all_rows output of load_rows_v3().
#' @return one row per document: catalogue year, number of rows, layout as
#'   "cells:rows" counts, modal number of cells, whether opening/closing/certification
#'   wording occurs, whether the standard ten-column parser applies, document_type.
#' The standard ledger row has ten cells: reference number, heading, then four debit
#' cells (date, description, contra folio, amount) and four credit cells.
inventory_v3 <- function(all_rows = load_rows_v3()) {
  inv <- read_csv_v3(file.path(ledger_archive, "church_archive_document_inventory_v2.csv")) |>
    filter(extension == "docx", !is_directory)
  geom <- lapply(split(all_rows, all_rows$archive_member), function(r) {
    cc <- lapply(r$cells_json, jsonlite::fromJSON)
    # Cells beyond the tenth that contain text: a layout the parser cannot attribute.
    extra <- vapply(cc, function(x) length(x)>10 && any(nzchar(x[11:length(x)])), logical(1))
    k <- key_v3(r$row_text)
    tibble(archive_member = r$archive_member[1], document_id = r$document_id[1],
      rows = nrow(r), table_layout = paste(names(table(r$cell_count)), as.integer(table(r$cell_count)), sep=":", collapse=";"),
      modal_columns = as.integer(names(which.max(table(r$cell_count)))),
      nonempty_extra_rows = sum(extra),
      # Wording tests on the normalised row text (key_v3):
      #  opening: "aan 't capitaal" / "a: 't capitael" (to capital, i.e. balance brought
      #    forward from the capital account), "over restant" (for the remaining balance),
      #    "primo Januarij" / "p:mo Jan" (1 January);
      #  closing: "sluijten" (to close, as in "p:r 't capitaal omme te sluijten") or
      #    "balans";
      #  certification: "aldus gedaan" (thus done), "commissaris politicq" (the Council
      #    of Policy commissioner who audited the account), "getransporteert ...
      #    kerkenraad" (carried to the church council).
      opening_present = any(grepl("(aan|aen|a) (t )?capit|over restant|primo januar|p mo jan", k)),
      closing_present = any(grepl("slu[ijy]+t|balan", k)),
      certification_present = any(grepl("aldus ge|commissaris politic|getransporteer.*kerken", k)),
      # Standard parser only if some rows have ten cells, none has 4-9, none has text
      # beyond cell ten.
      standard_parser_applies = any(r$cell_count==10) && !any(r$cell_count %in% 4:9) && !any(extra))
  }) |> bind_rows()
  inv |> left_join(geom, by="archive_member") |>
    # Four-column documents are journals (e.g. the 1 January 1770 journal, kas_doc_0088,
    # parsed separately in 73_round3_products_v3.R); ten-column documents are ledgers.
    # year is the catalogue year of the document: postings and the audit certificate
    # can fall in a different calendar year.
    mutate(document_type = case_when(is_alphabet_index ~ "alphabetical index",
      is_journal | modal_columns==4 ~ "journal", modal_columns==10 | is_ledger ~ "ledger", TRUE ~ "other"),
      year_basis="catalogue document year; transaction and certification years may differ",
      parser_scope = case_when(document_type=="ledger" & nonempty_extra_rows>0 ~ "ten-column main block; extra cells unresolved",
        document_type=="ledger" ~ "ten-column ledger", document_type=="journal" ~ "journal evidence only; no ledger balances",
        TRUE ~ "inventory only")) |>
    select(volume=archival_unit, year=document_year, document_id, archive_member, document_type,
      table_layout, modal_columns, rows, nonempty_extra_rows, opening_present, closing_present,
      certification_present, standard_parser_applies, parser_scope, year_basis, canonical_status, variant_status)
}
# Script mode: only when run directly with Rscript, not when sourced by later stages.
if (sys.nframe()==0L) {
  geometry <- inventory_v3()
  write_new_v3(geometry, "ledger_volume_geometry_v3.csv")
  print(geometry |> count(document_type, parser_scope), width=Inf)
}
