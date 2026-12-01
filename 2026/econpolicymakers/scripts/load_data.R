# Load the CSV and JSON files of the public release into the R session.
#
# Usage (from any working directory):
#   source("path/to/econpolicymakers/scripts/load_data.R")
#
# Creates one tibble per CSV, named after the file (e.g. `ratings_wide`,
# `flags_all`, `frame_2025_2026`), and a list `reviews` holding the 16 final
# aggregated reviews plus the procurement benchmark, keyed by policy_id.

suppressPackageStartupMessages({
  library(readr)
  library(jsonlite)
})

release_root <- local({
  args <- commandArgs(trailingOnly = FALSE)
  sp <- sub("--file=", "", args[grepl("--file=", args)])
  this <- if (length(sp)) sp[1] else tryCatch(sys.frame(1)$ofile, error = function(e) NULL)
  if (!is.null(this) && nzchar(this)) normalizePath(file.path(dirname(this), ".."), winslash = "/")
  else if (dir.exists("data/analysis")) normalizePath(".", winslash = "/")
  else stop("Run from the release root or source() this file by its path.")
})

csv_dirs <- c("data/frame", "data/raw/policies", "data/reviews", "data/analysis",
              "data/analysis/evidence_audit_2026_09_09", "data/reviews/second_provider",
              "survey")
for (d in csv_dirs) {
  for (f in list.files(file.path(release_root, d), pattern = "\\.csv$", full.names = TRUE)) {
    nm <- tools::file_path_sans_ext(basename(f))
    if (exists(nm, inherits = FALSE)) nm <- paste0(basename(d), "_", nm)
    assign(nm, read_csv(f, show_col_types = FALSE, guess_max = 10000))
    cat(sprintf("%-45s %6d rows  (%s)\n", nm, nrow(get(nm)), d))
  }
}

review_files <- c(
  list.files(file.path(release_root, "data/reviews/expanded"), pattern = "_review\\.json$", full.names = TRUE),
  list.files(file.path(release_root, "data/reviews/expanded_benchmark"), pattern = "_review\\.json$", full.names = TRUE))
reviews <- setNames(lapply(review_files, fromJSON, simplifyVector = FALSE),
                    sub("_review\\.json$", "", basename(review_files)))
cat(sprintf("reviews (list)                                %6d policies\n", length(reviews)))
