# Run from any directory. An optional argument locates the Cape price package.
args <- commandArgs(trailingOnly = TRUE)
if (!l10n_info()[["UTF-8"]]) {
  candidate <- if (.Platform$OS.type == "windows") ".UTF-8" else "C.UTF-8"
  invisible(Sys.setlocale("LC_CTYPE", candidate))
  if (!l10n_info()[["UTF-8"]]) stop("Select a UTF-8 locale before running the exhibits.")
}
if (length(args) > 1L) stop("Usage: Rscript run_all.R [path-to-capecolonyprices]")
if (length(args)) {
  base <- normalizePath(args[1], mustWork = TRUE)
  hits <- list.files(base, "^annual_index_joint_draws\\.csv\\.gz$", recursive = TRUE, full.names = TRUE)
  dirs <- dirname(hits)
  dirs <- dirs[file.exists(file.path(dirs, "annual_inflation_1700_1834.csv"))]
  if (length(dirs) != 1L) stop("Supply the directory containing one pair of annual price input files.")
  Sys.setenv(POORFUND_PRICE_DATA = dirs)
} else {
  Sys.unsetenv("POORFUND_PRICE_DATA")
}
self <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])
setwd(file.path(dirname(normalizePath(self)), "../.."))
dir.create("replication/output", recursive = TRUE, showWarnings = FALSE)
options(device = function(...) grDevices::pdf(NULL, ...))
jobs <- list.files("replication/R", pattern = "^[0-9]{2}_.*\\.R$", full.names = TRUE)
for (job in jobs[!startsWith(basename(jobs), "00_")]) {
  message(basename(job))
  sys.source(job, envir = .GlobalEnv)
}
message("Exhibits and value logs are in replication/output.")

