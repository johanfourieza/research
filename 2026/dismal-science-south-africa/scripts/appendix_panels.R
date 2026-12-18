suppressPackageStartupMessages(library(tidyverse))

rd <- function(f) read_csv(file.path("data/summary", f), show_col_types = FALSE)
out_dir <- "build/tables"
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
f1 <- function(x) formatC(x, format = "f", digits = 1)
pct <- function(x) f1(100 * x)
band <- function(lo, hi) paste0(round(lo), "--", round(hi))
row <- function(...) paste0(paste(c(...), collapse = " & "), " \\\\")
NAMES <- c(ZA = "South Africa", CL = "Chile", CO = "Colombia", CZ = "Czechia")

# ---- S17: equal-pool draws --------------------------------------------------------------
conc <- rd("rebuild_author_concentration.csv") |> filter(period == "1990-2025")
pool <- rd("rebuild_equal_pool_summary.csv")
t3_block <- function(set_key, label, n_draw) {
  za <- conc |> filter(set == set_key, cc == "ZA")
  lines <- row(
    label, "South Africa", za$authors, za$authors_ge2, za$authors_ge3, "--",
    paste0(za$top_five_slots, " (observed)"), f1(za$article_equivalents)
  )
  for (k in c("CL", "CO", "CZ")) {
    o <- conc |> filter(set == set_key, cc == k)
    d <- pool |> filter(set == set_key, cc == k)
    stopifnot(nrow(o) == 1, nrow(d) == 1, d$n_authors_drawn == za$authors, d$pool_authors == o$authors)
    lines <- c(lines, row(
      if (k == "CL") sprintf("(draw $N = %d$)", n_draw) else "", NAMES[[k]],
      o$authors, o$authors_ge2, o$authors_ge3, band(d$ge3_low, d$ge3_high),
      band(d$top5_low, d$top5_high), f1(d$article_eq_median)
    ))
  }
  lines
}
n30 <- conc$authors[conc$set == "top30_headline" & conc$cc == "ZA"]
n50 <- conc$authors[conc$set == "top50" & conc$cc == "ZA"]
zero_draws <- pool |>
  filter(set == "top30_headline", cc %in% c("CL", "CO", "CZ")) |>
  mutate(n = round(ge3_pct_sa * 999))
draw_note <- paste0(
  "Draws with as few three-paper authors as South Africa's zero (top 30): ",
  paste(sprintf("%s %d of 999", NAMES[zero_draws$cc], zero_draws$n), collapse = ", "), "."
)
t3 <- c(
  "\\begin{table}[htbp]", "\\centering",
  "\\caption{Author concentration and equal-pool simulations against South Africa's author pool, 1990--2025}\\label{tab:equal_pool}",
  "\\resizebox{\\ifdim\\width>\\linewidth\\linewidth\\else\\width\\fi}{!}{%", "\\footnotesize",
  "\\begin{threeparttable}", "\\begin{tabular}{llrrrrrr}", "\\toprule",
  " & & & \\multicolumn{2}{c}{Observed pool} & \\multicolumn{3}{c}{999 random draws of SA pool size} \\\\",
  "\\cmidrule(lr){4-5} \\cmidrule(lr){6-8}",
  "Journal tier & Country & Pool authors & Authors $\\ge 2$ & Authors $\\ge 3$ & Authors $\\ge 3$ (95\\% band) & Top-five slots (95\\% band) & Median frac.\\ eq. \\\\",
  "\\midrule", t3_block("top30_headline", "Headline top 30", n30), "\\midrule",
  t3_block("top50", "Top 50 (44 journals)", n50), "\\bottomrule", "\\end{tabular}",
  "\\begin{tablenotes}[para]", "\\footnotesize",
  paste0(
    "\\item \\emph{Notes:} Observed author pools count distinct OpenAlex author profiles with at least one regular article in the journal set listing a first affiliation in the country over 1990--2025. The last three columns summarise 999 random draws without replacement of $N = ",
    n30, "$ authors (headline top 30) or $N = ", n50, "$ authors (44-journal top 50) from each peer's observed pool, reporting the 2.5th--97.5th percentile interval for repeat contributors ($\\ge 3$ articles in the set) and top-five author slots, and median fractional article-equivalents; South Africa's row reports its observed values. ",
    draw_note, " Source: \\texttt{rebuild\\_author\\_concentration.csv} and \\texttt{rebuild\\_equal\\_pool\\_summary.csv}."
  ),
  "\\end{tablenotes}", "\\end{threeparttable}}", "\\end{table}"
)
writeLines(t3, file.path(out_dir, "tab_equal_pool.tex"))

# ---- S21: research about South Africa ----------------------------------------------------
cs <- rd("about_sa_counts_shares.csv") |> distinct(set, period, .keep_all = TRUE)
get <- function(s, p) {
  x <- cs |> filter(set == s, period == p)
  stopifnot(nrow(x) == 1)
  x
}
arow <- function(label, s, p) {
  x <- get(s, p)
  row(label, str_replace(p, "-", "--"), x$articles, pct(x$domestic_share), pct(x$foreign_share), pct(x$unresolved_share))
}
pool_window <- function(s, ps, label) { # pool consecutive windows by article-weighted shares
  x <- cs |> filter(set == s, period %in% ps)
  stopifnot(nrow(x) == length(ps))
  n <- sum(x$articles)
  row(
    label, paste0(substr(ps[1], 1, 4), "--", substr(ps[length(ps)], 6, 9)), n,
    pct(sum(x$domestic_equivalents) / n), pct(sum(x$foreign_equivalents) / n), pct(sum(x$unresolved_equivalents) / n)
  )
}
topics <- rd("about_sa_topic_shares.csv") |> filter(set == "top30_headline", period == "1990-2025", topic != "other")
TOPIC_LABELS <- c(
  household = "Household welfare and poverty", labour = "Labour markets and employment",
  fiscal = "Fiscal policy and public economics", institutions = "Political economy and institutions",
  education = "Education and human capital", firms = "Firms, productivity, and industrial org.",
  macro = "Macroeconomics and growth", bee = "Race and affirmative action",
  health = "Health and demography", finance = "Finance and banking", trade = "International trade"
)
body7b <- topics |>
  arrange(desc(topic_article_equivalents)) |>
  pmap_chr(function(...) {
    r <- list(...)
    row(
      TOPIC_LABELS[[r$topic]], "1990--2025", f1(r$topic_article_equivalents), pct(r$domestic_share),
      pct(r$foreign_share), pct(r$unresolved_share)
    )
  })
n_topic <- unique(topics$labelled_articles)
stopifnot(length(n_topic) == 1)
t7 <- c(
  "\\begin{table}[htbp]", "\\centering",
  "\\caption{Authorship of articles about South Africa across journal sets, periods, and topics}\\label{tab:about_sa}",
  "\\footnotesize", "\\begin{threeparttable}", "\\begin{tabular}{llrrrr}", "\\toprule",
  "Set or topic & Window & Articles & Domestic (\\%) & Foreign (\\%) & Unresolved (\\%) \\\\", "\\midrule",
  "\\multicolumn{6}{l}{\\emph{Panel A: Journal sets and time windows}} \\\\",
  arow("Headline top 30", "top30_headline", "1990-2025"), arow("", "top30_headline", "2015-2024"),
  arow("", "top30_headline", "2020-2024"),
  pool_window("top30_headline", c("1990-1994", "1995-1999"), "Headline top 30 (five-year windows)"),
  arow("", "top30_headline", "2000-2004"), arow("", "top30_headline", "2005-2009"),
  arow("", "top30_headline", "2010-2014"), arow("", "top30_headline", "2015-2019"),
  arow("", "top30_headline", "2020-2024"),
  arow("Headline top 30 excl.\\ \\emph{JDE}", "top30_without_JDE", "1990-2025"), arow("", "top30_without_JDE", "2015-2024"),
  arow("Development panel (six journals)", "dev_panel", "1990-2025"), arow("", "dev_panel", "2015-2024"),
  arow("", "dev_panel", "2020-2024"),
  arow("Development panel excl.\\ \\emph{JAE}", "dev_without_JAE", "1990-2025"), arow("", "dev_without_JAE", "2015-2024"),
  "\\midrule",
  sprintf("\\multicolumn{6}{l}{\\emph{Panel B: Topics within the headline top 30, 1990--2025 (%d topic-classified articles)}} \\\\", n_topic),
  body7b, "\\bottomrule", "\\end{tabular}", "\\begin{tablenotes}[para]", "\\footnotesize",
  sprintf("\\item \\emph{Notes:} Fractional first-affiliation shares of regular articles identified from titles and abstracts as studying South Africa. In Panel~A, `Articles' reports integer paper counts (the 1990--1999 row pools two five-year windows; the remaining top-30 articles appeared in 2025). In Panel~B, the third column reports total fractional article-equivalents across the %d topic-classified headline top-30 articles. The six-journal development panel comprises \\emph{JDE}, \\emph{EDCC}, \\emph{RDE}, \\emph{WD}, \\emph{JDS}, and \\emph{JAE}. Source: \\texttt{about\\_sa\\_counts\\_shares.csv} and \\texttt{about\\_sa\\_topic\\_shares.csv}.", n_topic),
  "\\end{tablenotes}", "\\end{threeparttable}", "\\end{table}"
)
writeLines(t7, file.path(out_dir, "tab_about_sa.tex"))
