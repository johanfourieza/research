# ============================================================================
# Economics for policymakers (Fourie & Welker 2026) -- pipeline entry point.
#
# Runs, in order:
#   01_reviews.R     descriptives of the 16-policy panel-of-specialists run
#                    (Table 1, Figure A1, count macros, data/analysis/flags_all.csv, evidence_all.csv)
#   02_validation.R  blind-panel validation (Tables 2-4, Figures 3-5 and A2, val_params.csv)
#   (then)           pdflatex on the TikZ diagrams in paper/figures/ (Figures 1 and 2)
#   calibration.R    illustrative calibration (Table 5)
#   pipeline.R       legacy frame / pilot-recall summary (kept for the record)
#
# Rscript is not on PATH on this machine:
#   "/c/Program Files/R/R-4.5.2/bin/Rscript.exe" submission/code/00_run.R
# ============================================================================

args <- commandArgs(trailingOnly = FALSE)
sp <- sub("--file=", "", args[grepl("--file=", args)])
code_dir <- if (length(sp)) dirname(normalizePath(sp[1], winslash = "/")) else file.path(getwd(), "code")
rscript <- file.path(R.home("bin"), "Rscript")

run <- function(script) {
  cat("\n==================== ", script, " ====================\n", sep = "")
  status <- system2(rscript, shQuote(file.path(code_dir, script)))
  if (status != 0) stop(sprintf("%s failed with status %d", script, status))
}
run("01_reviews.R")
run("02_validation.R")

# TikZ diagrams (paper/figures/fig1_schema.tex, fig2_study_flow.tex) are compiled into
# output/figures/. They \input the count macros the two scripts above just wrote.
compile_tikz <- function(names = c("fig1_schema", "fig2_study_flow", "fig_study_design", "fig_policy_process")) {
  pdflatex <- Sys.which("pdflatex")
  if (pdflatex == "") { message("pdflatex not on PATH: skipping the TikZ diagrams ", paste(names, collapse = ", ")); return(invisible()) }
  root <- dirname(code_dir)
  figdir <- file.path(root, "paper", "figures"); outdir <- normalizePath(file.path(root, "output", "figures"), winslash = "/")
  old <- setwd(figdir); on.exit(setwd(old))
  pdftoppm <- Sys.which("pdftoppm")
  for (f in names) {
    status <- system2(pdflatex, c("-interaction=nonstopmode", "-halt-on-error",
                                  paste0("-output-directory=", shQuote(outdir)), paste0(f, ".tex")), stdout = FALSE)
    if (status != 0) stop(sprintf("pdflatex failed on %s.tex; see %s/%s.log", f, outdir, f))
    unlink(file.path(outdir, paste0(f, c(".aux", ".log", ".out"))))
    if (pdftoppm != "")
      system2(pdftoppm, c("-png", "-r", "600", "-singlefile", shQuote(file.path(outdir, paste0(f, ".pdf"))), shQuote(file.path(outdir, f))))
    cat("Compiled:", f, "
")
  }
}
compile_tikz()
run("calibration.R")
run("pipeline.R")
cat("\nDone. Tables in output/tables/, figures in output/figures/.\n")
