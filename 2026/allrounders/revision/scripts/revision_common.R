# Define portable input paths, competition file families and basic validation helpers. Keep
# provider data access explicit and require the stored data-admissibility decision before
# substantive estimation.
# Paper exhibits: Shared analytical or rendering support; see EXHIBIT_MAP.csv.
# Paths below are relative to revision/; ../ is the package root.
# Inputs (including sourced code; optional/resume inputs are marked):
#   - ../data/raw/daft/county/countycricket_batting.csv
#   - ../data/raw/daft/county/countycricket_batting_noshow.csv
#   - ../data/raw/daft/county/countycricket_bowling.csv
#   - ../data/raw/daft/county/countycricket_older1_batting.csv
#   - ../data/raw/daft/county/countycricket_older1_batting_noshow.csv
#   - ../data/raw/daft/county/countycricket_older1_bowling.csv
#   - ../data/raw/daft/county/countycricket_older1_players.csv
#   - ../data/raw/daft/county/countycricket_older1_teams.csv
#   - ../data/raw/daft/county/countycricket_older_batting.csv
#   - ../data/raw/daft/county/countycricket_older_batting_noshow.csv
#   - ../data/raw/daft/county/countycricket_older_bowling.csv
#   - ../data/raw/daft/county/countycricket_older_players.csv
#   - ../data/raw/daft/county/countycricket_older_teams.csv
#   - ../data/raw/daft/county/countycricket_players.csv
#   - ../data/raw/daft/county/countycricket_teams.csv
#   - ../data/raw/daft/international/oneday/oneday_batting.csv
#   - ../data/raw/daft/international/oneday/oneday_batting_noshow.csv
#   - ../data/raw/daft/international/oneday/oneday_bowling.csv
#   - ../data/raw/daft/international/oneday/oneday_players.csv
#   - ../data/raw/daft/international/oneday/oneday_teams.csv
#   - ../data/raw/daft/international/t20/t20_batting.csv
#   - ../data/raw/daft/international/t20/t20_batting_noshow.csv
#   - ../data/raw/daft/international/t20/t20_bowling.csv
#   - ../data/raw/daft/international/t20/t20_players.csv
#   - ../data/raw/daft/international/t20/t20_teams.csv
#   - ../data/raw/daft/international/test/test_batting.csv
#   - ../data/raw/daft/international/test/test_batting_noshow.csv
#   - ../data/raw/daft/international/test/test_bowling.csv
#   - ../data/raw/daft/international/test/test_players.csv
#   - ../data/raw/daft/international/test/test_teams.csv
#   - ../data/raw/daft/sheffield/sheffieldshield_batting.csv
#   - ../data/raw/daft/sheffield/sheffieldshield_batting_noshow.csv
#   - ../data/raw/daft/sheffield/sheffieldshield_bowling.csv
#   - ../data/raw/daft/sheffield/sheffieldshield_players.csv
#   - ../data/raw/daft/sheffield/sheffieldshield_teams.csv
#   - config/data_gate.json
# Outputs (private intermediate records are produced only in licensed execution):
#   - audit/execution/{name}.csv (write_audit argument)
# Run order: Sourced by the analytical or rendering module named in the code; no independent estimation stage.
# Run time: Under a minute to load; estimator time is charged to the calling analysis.
# Timing machine: Windows x86-64, Intel Core i9-10900X at 3.70 GHz, R 4.5.2.
# Licence: CC BY 4.0 code; separately licensed DAFT records are not distributed.

suppressPackageStartupMessages(library(data.table))
set.seed(2412)
arg_file <- sub("^--file=", "", commandArgs(FALSE)[grepl("^--file=", commandArgs(FALSE))])
revision_dir <- normalizePath(file.path(dirname(arg_file), ".."), winslash = "/")
project_dir <- dirname(revision_dir)
book_data <- normalizePath(Sys.getenv("ALLROUNDERS_AUDIT_ARCHIVE", file.path(project_dir,"source_archive")), winslash="/", mustWork=FALSE)
# Construct the provider lookup string from a separately supplied name and birth date during
# licensed execution.
provider_identity <- function(name, birth) paste0(name, " {", "b", birth, "}")
for (folder in c("data/staging", "data/corrected", "audit/execution", "sources", "config"))
  dir.create(file.path(revision_dir, folder), recursive = TRUE, showWarnings = FALSE)
configs <- list(tests=c("international/test", "test"), odis=c("international/oneday", "oneday"),
  t20is=c("international/t20", "t20"), county=c("county", "countycricket", "countycricket_older", "countycricket_older1"),
  sheffield=c("sheffield", "sheffieldshield"))
# Read the supplied comma-separated file as a data table with explicit missing-value strings and
# no progress output.
read_csv <- function(path) fread(path, sep=",", na.strings=c("", "NA"), showProgress=FALSE)
# Write the supplied diagnostic table as audit/execution/{name}.csv; these potentially private
# records remain outside the public package.
write_audit <- function(x, name) fwrite(x, file.path(revision_dir, "audit/execution", paste0(name, ".csv")))
# Read and combine the five raw table types for the selected competition, attaching source
# filenames, row numbers and vintages.
read_comp <- function(comp) {
  cfg <- configs[[comp]]
  setNames(lapply(c("teams", "players", "batting", "bowling", "batting_noshow"), function(kind) {
    rbindlist(lapply(cfg[-1], function(prefix) {
      relative <- file.path("data/raw/daft", cfg[1], paste0(prefix, "_", kind, ".csv"))
      z <- read_csv(file.path(project_dir, relative))
      z[, `:=`(source_file=relative, source_row=seq_len(.N), vintage=prefix)]
      z
    }), use.names=TRUE, fill=TRUE)
  }), c("teams", "players", "batting", "bowling", "batting_noshow"))
}
# Stop if the supplied table has duplicate rows on its stated key columns; otherwise return
# success invisibly.
assert_unique <- function(x, cols, label) {
  if (anyDuplicated(x, by=cols)) stop("Nonunique ", label, ": ", paste(cols, collapse=", "))
  invisible(TRUE)
}
# Return the most frequent observed position, breaking ties by distance to the median and then
# the smaller position.
mode_position <- function(x) {
  x <- x[!is.na(x)]
  if (!length(x)) return(NA_integer_)
  counts <- table(x); candidates <- as.integer(names(counts)[counts==max(counts)])
  candidates[order(abs(candidates-median(x)), candidates)][1]
}
# Read the stored admissibility decision and stop unless estimation is open for the exact
# requested analytical scope.
require_data_gate<-function(scope="all substantive analyses") {
 gate<-jsonlite::read_json(file.path(revision_dir,"config/data_gate.json"),simplifyVector=TRUE)
 if(!identical(gate$status,"OPEN") || !isTRUE(gate$estimation_authorised))
  stop("Data gate CLOSED for ",scope,". Resolve the signed issue register before substantive estimation.")
 if(!scope %in% gate$scope)
  stop("Data gate does not authorise this scope: ",scope)
 invisible(TRUE)
}
