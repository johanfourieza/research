# Shared readers, paths and exhibit formatting.
suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(tidyr)
  library(ggplot2)
  library(stringr)
  library(purrr)
})
# NB: library(tidyverse) segfaults in this R 4.5.2 build when vroom runs
# multi-threaded; packages are attached one by one and every read_csv call
# uses num_threads = 1 (see rc()).

root <- "."
V3 <- "data"
RESULTS <- file.path("replication", "results")
V1 <- RESULTS
VER1 <- file.path(RESULTS, "verification")
VER2 <- file.path(VER1, "round2")
VER3 <- file.path(VER1, "round3")
VER4 <- file.path(VER1, "round4_collection")
PVER2 <- file.path(VER1, "round2_probate")
PVER3 <- file.path(VER1, "round3_probate")
EXH <- file.path("replication", "output")
VALS <- file.path(EXH, "values")
dir.create(VALS, recursive = TRUE, showWarnings = FALSE)

source(file.path(root, "replication", "R", "leap_theme.R"))   # read-only: palette + theme_leap()

rc <- function(path, ...) {
  if (!file.exists(path) && file.exists(paste0(path, ".gz"))) path <- paste0(path, ".gz")
  read_csv(path, show_col_types = FALSE, guess_max = 20000,
           num_threads = 1, lazy = FALSE, ...)
}
rel <- function(path) sub("^\\./", "", path)

# Ledger periods (Table 1). Collection, arrears, loss and return statistics
# start in 1719 (charges before 1719 are misparsed); the exhibits say so.
period3 <- function(y) {
  cut(y, c(-Inf, 1749, 1794, 1825), labels = c("Before 1750", "1750-1794", "1795-1825"))
}
per_levels <- c("Before 1750", "1750-1794", "1795-1825")

# Save a figure as PDF (vector) and PNG (300 dpi), submitted-paper sizes.
save_fig <- function(name, plot, width = 8.1, height = 4.7) {
  pdf <- file.path(EXH, paste0(name, ".pdf"))
  png <- file.path(EXH, paste0(name, ".png"))
  ggsave(pdf, plot, width = width, height = height, bg = "white")
  ggsave(png, plot, width = width, height = height, dpi = 300, bg = "white")
  invisible(c(pdf, png))
}

# Number formatting for LaTeX cells (round half away from zero, not to even)
rnd  <- function(x, d = 0) sign(x) * floor(abs(x) * 10^d + 0.5 + 1e-9) / 10^d
fmt0 <- function(x) ifelse(is.na(x), "--", formatC(rnd(x), format = "d", big.mark = ","))
fmt1 <- function(x) ifelse(is.na(x), "--", formatC(rnd(x, 1), format = "f", digits = 1, big.mark = ","))
fmt2 <- function(x) ifelse(is.na(x), "--", formatC(rnd(x, 2), format = "f", digits = 2, big.mark = ","))
fmt3 <- function(x) ifelse(is.na(x), "--", formatC(rnd(x, 3), format = "f", digits = 3, big.mark = ","))
pct0 <- function(x) fmt0(100 * x)
pct1 <- function(x) fmt1(100 * x)
pct2 <- function(x) fmt2(100 * x)

# Value log: every number an exhibit prints is written to code/values/ with the
# exhibit cell, the source file and the source column, so the facts sheet can
# map exhibit cells to item ids and a checker can trace every printed figure.
value_log <- new.env()
value_log$rows <- list()
logv <- function(cell, printed, value, unit, period, file, column, note = "") {
  value_log$rows[[length(value_log$rows) + 1]] <- tibble(
    exhibit_cell = cell, printed = as.character(printed),
    value = as.character(value), unit = unit, period = as.character(period),
    source_file = rel(file), source_column = column, note = note
  )
  invisible(printed)
}
write_values <- function(file) {
  out <- bind_rows(value_log$rows)
  write_csv(out, file.path(VALS, file), na = "")
  value_log$rows <- list()
  invisible(out)
}

# Clopper-Pearson interval (binom is not installed)
cp_int <- function(x, n, level = 0.95) {
  a <- (1 - level) / 2
  lo <- ifelse(x == 0, 0, qbeta(a, x, n - x + 1))
  hi <- ifelse(x == n, 1, qbeta(1 - a, x + 1, n - x))
  cbind(lo = lo, hi = hi)
}

# LaTeX helpers
row <- function(label, vals) paste0(label, " & ", paste(vals, collapse = " & "), " \\\\")
notes_block <- function(txt, width = "0.97\\textwidth") {
  c("", "\\vspace{0.4em}", paste0("\\begin{minipage}{", width, "}"),
    paste0("\\footnotesize\\textit{Notes:} ", txt), "\\end{minipage}")
}

# ---------------------------------------------------------------------------
# Gerrit Victor, 1686 (kas_doc_0015:1:121-123). Round 8 added an exhibit-level
# adjustment here (adj_conc_victor / adj_dea_victor) for the closing that the
# transcription leaves blank (f1,613:10). Since round 9 (20 November 2026) the
# pipeline carries the correction as a checked posting (ROUND9_CORRECTION_
# REGISTER_v3.csv; FIX_VERIFICATION_ROUND9.md), so the adjustment is removed.
# The 1770s advances restored in round 4 are likewise carried by the pipeline
# (fund_new_lending_by_decade_v3.csv); no exhibit-level adjustment remains.
