# ============================================================================
# Economics for policymakers: How AI can strengthen policymaking in South Africa
# Fourie and Welker (2026)
#
# Canonical analysis pipeline. Auto-locates the submission/ root, reads the
# sampling frame, review outputs, and panel ratings from data/, and writes the
# validation tables, calibration table, and figures to output/.
#
# This is a stub. It is populated across Phases 4-6:
#   - frame summary and selection audit          (Phase 4)
#   - validation metrics (precision, agreement)  (Phase 5)
#   - recall against the two expert critiques     (Phase 5)
#   - calibration table                           (Phase 6)
#   - figures (constraint; validation results)    (Phase 6-7)
#
# Run via submission/code/00_run.R.
# ============================================================================

suppressPackageStartupMessages({
  library(readr)
  library(dplyr)
  library(tidyr)
  library(stringr)
  library(ggplot2)
})

# --- Root resolver (identical across LEAP projects) -------------------------
resolve_submission_root <- function() {
  args <- commandArgs(trailingOnly = FALSE)
  file_arg <- "--file="
  script_path <- sub(file_arg, "", args[grepl(file_arg, args)])

  candidate_dirs <- unique(c(
    if (length(script_path) > 0) dirname(normalizePath(script_path[1], winslash = "/", mustWork = FALSE)) else NULL,
    tryCatch(dirname(normalizePath(sys.frames()[[1]]$ofile, winslash = "/", mustWork = FALSE)), error = function(e) NULL),
    getwd()
  ))

  is_submission_root <- function(dir) {
    file.exists(file.path(dir, "code", "pipeline.R")) &&
      dir.exists(file.path(dir, "data")) &&
      dir.exists(file.path(dir, "output"))
  }

  for (candidate in candidate_dirs) {
    if (is.null(candidate) || is.na(candidate) || candidate == "") next
    nc <- normalizePath(candidate, winslash = "/", mustWork = FALSE)
    root <- if (basename(nc) == "code") dirname(nc) else nc
    if (is_submission_root(root)) return(root)
    cur <- nc
    for (i in seq_len(8)) {
      parent <- dirname(cur); if (parent == cur) break
      sib <- file.path(parent, "submission")
      if (dir.exists(sib) && is_submission_root(sib)) return(normalizePath(sib, winslash = "/", mustWork = FALSE))
      cur <- parent
    }
  }
  stop("Could not resolve submission/ root.", call. = FALSE)
}

submission_root <- resolve_submission_root()
setwd(submission_root)
cat("Working directory:", getwd(), "\n")

out_tables <- "output/tables"
out_figs   <- "output/figures"
dir.create(out_tables, recursive = TRUE, showWarnings = FALSE)
dir.create(out_figs,   recursive = TRUE, showWarnings = FALSE)

# --- 1. Sampling frame summary (Phase 4, preliminary) -----------------------
frame_path <- "data/frame/frame.csv"
if (file.exists(frame_path)) {
  frame <- read_csv(frame_path, show_col_types = FALSE)
  cat("\n== Sampling frame (preliminary) ==\n")
  cat("Entries:", nrow(frame), " | sourced:", sum(frame$status == "sourced"),
      " | candidates:", sum(frame$status == "candidate_verify"), "\n")
  cat("Economic-visibility spread:\n"); print(table(frame$economic_visibility))
  cat("Selected for review:", sum(frame$selected == 1),
      " (benchmarks:", sum(frame$benchmark != "" & !is.na(frame$benchmark)), ")\n")
}

# --- 2. Review outputs summary (Phase 4) ------------------------------------
pie_path <- "data/reviews/pie_2026_review.json"
if (requireNamespace("jsonlite", quietly = TRUE) && file.exists(pie_path)) {
  pie <- jsonlite::fromJSON(pie_path, simplifyVector = FALSE)$review
  cat("\n== PIE panel review (v2 demonstration) ==\n")
  cat("Panel size:", length(pie$panel),
      " | merged flags:", length(pie$flags),
      " | contested provisions:", length(pie$disagreements), "\n")
  methods <- vapply(pie$flags, function(f) f$method, character(1))
  cat("Flags by method:\n"); print(table(methods))
  nconv <- sum(vapply(pie$flags, function(f) length(f$subfields) > 1, logical(1)))
  cat("Flags raised by >1 subfield (convergent):", nconv, "/", length(pie$flags), "\n")
} else {
  cat("\n(jsonlite not available or PIE review missing; skipping review summary.)\n")
}

# --- 3. Recall of the AI-policy pilot (Phase 3) -----------------------------
recall_path <- "data/analysis/recall_aipolicy_pilot.csv"
if (file.exists(recall_path)) {
  rc <- read_csv(recall_path, show_col_types = FALSE)
  full <- mean(rc$surfaced == "yes"); part <- mean(rc$surfaced == "partial")
  cat("\n== AI-policy recall (v1 pilot vs expert critique) ==\n")
  cat(sprintf("Issues: %d | recall (full): %.2f | with half-credit: %.2f | missed: %d\n",
              nrow(rc), full, full + 0.5 * part, sum(rc$surfaced == "no")))
}

# --- 4. Calibration (Phase 6) ----------------------------------------------
cal <- file.path("code", "calibration.R")
if (file.exists(cal)) {
  cat("\n== Calibration ==\n")
  source(cal, local = new.env())
}

cat("\nDone. Outputs in output/tables/. Blind-panel validation (Phase 5) pending.\n")
