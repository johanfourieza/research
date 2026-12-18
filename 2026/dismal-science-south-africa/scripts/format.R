# All table writers share the same rounding conventions. Read the unrounded
# values first. Never rank or divide already formatted cell strings.
rd <- function(p) read_csv(p, show_col_types = FALSE)
lookup <- function(n) {
  candidates <- file.path(c("build", "build/estimates", "data/summary"), n)
  rd(candidates[file.exists(candidates)][1])
}
own_country <- function() rd("build/own.csv")
MAIN <- APP <- "build/tables"
f0 <- function(x) ifelse(is.na(x), "--", formatC(x, format = "f", digits = 0, big.mark = ","))
f1 <- function(x) ifelse(is.na(x), "--", formatC(x, format = "f", digits = 1))
f2 <- function(x) ifelse(is.na(x), "--", formatC(x, format = "f", digits = 2))
pc <- function(x) f1(100 * x)
esc <- function(x) {
  x <- gsub("_", " ", x, fixed = TRUE)
  x <- gsub("%", "\\%", x, fixed = TRUE)
  gsub("&", "\\&", x, fixed = TRUE)
}
rows <- function(d) paste0(apply(d, 1, paste, collapse = " & "), " \\\\")
body_table <- function(d, headers = names(d), spec = paste0("l", strrep("r", ncol(d) - 1))) {
  c(
    paste0("\\begin{tabular}{", spec, "}"), "\\toprule", paste0(paste(headers, collapse = " & "), " \\\\"),
    "\\midrule", rows(d), "\\bottomrule", "\\end{tabular}"
  )
}
save_table <- function(file, caption, label, d, headers = names(d), note = "", spec = paste0("l", strrep("r", ncol(d) - 1)), appendix = FALSE) {
  path <- file.path(if (appendix) APP else MAIN, file)
  if (!appendix) {
    # Provide machine-readable copies of the five main tables as well as TeX.
    number <- match(file, rd("data/tables.csv")$file)
    names(d) <- gsub("\\%", "%", names(d), fixed = TRUE)
    write_csv(d, file.path("build", paste0("Table_", number, ".csv")))
    names(d) <- gsub("%", "\\%", names(d), fixed = TRUE)
  }
  writeLines(c(
    "\\begin{table}[htbp]", "\\centering", "\\footnotesize",
    paste0("\\caption{", caption, "}\\label{", label, "}"),
    "\\resizebox{\\ifdim\\width>\\linewidth\\linewidth\\else\\width\\fi}{!}{%", "\\begin{threeparttable}",
    body_table(d, headers, spec), "\\begin{tablenotes}[para]", "\\footnotesize",
    paste0("\\item \\emph{Notes:} ", note), "\\end{tablenotes}", "\\end{threeparttable}}", "\\end{table}"
  ), path)
}
