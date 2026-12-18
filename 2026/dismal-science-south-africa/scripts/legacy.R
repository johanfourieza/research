# Preserve the accepted table headers and insert newly computed rows.
render_rows <- function(file, cells, note = NULL) {
  table <- c(
    readLines(file.path("data", paste0(file, ".header"))),
    paste0(apply(cells, 1, paste, collapse = " & "), "\\\\"), note,
    "\\bottomrule", "\\end{tabular}"
  )
  writeLines(table, file.path("build/tables", file))
}
source("scripts/firms.R", local = TRUE)
source("scripts/policy.R", local = TRUE)

# S5 and S6 retain published cells from the earlier national sample.
# Read as text so trailing zeros and the 2025–2025 period stay intact.
for (stem in c("legacy_sample_flow", "legacy_affiliation_missingness")) {
  old <- read_csv(file.path("data", paste0(stem, ".csv")), col_types = cols(.default = "c"))
  if (stem == "legacy_affiliation_missingness") {
    old[[4]] <- str_replace(old[[4]], "-", "--")
  }
  render_rows(paste0(stem, ".tex"), old)
}
