if (.Platform$OS.type == "windows" && !l10n_info()[["UTF-8"]]) {
  invisible(Sys.setlocale("LC_CTYPE", "English_United States.utf8"))
}
# From the directory containing this file, run Rscript reproduce.R.
# Set --refit to replace the four stored model summaries with a new bootstrap.
suppressPackageStartupMessages(library(tidyverse))
options(readr.show_col_types = FALSE, readr.num_threads = 2L)
dir.create("build/tables", recursive = TRUE, showWarnings = FALSE)
dir.create("build/estimates", recursive = TRUE, showWarnings = FALSE)
run <- function(name) {
  message("Running ", name)
  source(file.path("scripts", name), local = new.env(parent = globalenv()), encoding = "UTF-8")
}
# The model routines share the country-by-period samples, so run them at top level.
if ("--refit" %in% commandArgs(TRUE)) {
  source("scripts/estimate.R", encoding = "UTF-8")
} else {
  estimates <- list.files("data/estimates", full.names = TRUE)
  stopifnot(all(file.copy(estimates, "build/estimates", overwrite = TRUE)))
}
source("scripts/accuracy.R", encoding = "UTF-8")
source("scripts/field_mix.R", encoding = "UTF-8")
run("journals.R")
run("citations.R")
run("legacy.R")
run("rankings.R")
run("appendix_basics.R")
run("appendix_panels.R")

# S10 is the fixed classification rubric.
fixed <- list.files("data/fixed", full.names = TRUE)
stopifnot(all(file.copy(fixed, "build/tables", overwrite = TRUE)))
source("scripts/format.R", encoding = "UTF-8")
country_names <- rd("data/countries.csv")
cn <- function(x) country_names$country[match(x, country_names$cc)]
run("main.R")
run("appendix_models.R")
index <- rd("data/tables.csv")
stopifnot(nrow(index) == 48, all(file.exists(file.path("build/tables", index$file))))
message("Tables 1-5 and S1-S43 are in build/tables.")
