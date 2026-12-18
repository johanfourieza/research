# S1–S4, S8–S9, S14, S16 and S28. Preserve the row layout used by the appendix.
OUT <- "build/tables"
TAB <- "data/summary"
dir.create(OUT, recursive = TRUE, showWarnings = FALSE)

COUNTRIES <- c(
  ZA = "South Africa", AE = "United Arab Emirates", AR = "Argentina", BD = "Bangladesh",
  BR = "Brazil", CL = "Chile", CO = "Colombia", CZ = "Czechia", EG = "Egypt", FI = "Finland",
  GR = "Greece", ID = "Indonesia", IL = "Israel", IN = "India", KR = "South Korea",
  KZ = "Kazakhstan", MX = "Mexico", MY = "Malaysia", NZ = "New Zealand", PL = "Poland",
  PT = "Portugal", RU = "Russia", TH = "Thailand", TR = "Turkey", UY = "Uruguay", VN = "Vietnam"
)

# ---- helpers ------------------------------------------------------------------------------
esc <- function(x) {
  x <- str_replace_all(x, fixed("\\"), "\\textbackslash{}")
  x <- str_replace_all(x, "([&%$#_{}])", "\\\\\\1")
  x <- str_replace_all(x, fixed("é"), "\\'{e}")
  x <- str_replace_all(x, fixed("ã"), "\\~{a}")
  x <- str_replace_all(x, fixed("ç"), "\\c{c}")
  x <- str_replace_all(x, fixed("ó"), "\\'{o}")
  x <- str_replace_all(x, fixed("á"), "\\'{a}")
  x <- str_replace_all(x, fixed("ú"), "\\'{u}")
  x <- str_replace_all(x, fixed("í"), "\\'{\\i}")
  x <- str_replace_all(x, fixed("ü"), "\\\"{u}")
  x
}
f0 <- function(x) ifelse(is.na(x), "--", formatC(x, format = "f", digits = 0, big.mark = ","))
f1 <- function(x) ifelse(is.na(x), "--", formatC(x, format = "f", digits = 1, big.mark = ","))
f2 <- function(x) ifelse(is.na(x), "--", formatC(x, format = "f", digits = 2, big.mark = ","))
f3 <- function(x) ifelse(is.na(x), "--", formatC(x, format = "f", digits = 3, big.mark = ","))
sgn2 <- function(x) ifelse(is.na(x), "--", sprintf("$%s%.2f$", ifelse(x >= 0, "+", "-"), abs(x)))
pct1 <- function(x) f1(100 * x)
pct2 <- function(x) f2(100 * x)
pm1 <- function(x) ifelse(is.na(x), "--", ifelse(x < 0, sprintf("$-$%s", f1(-100 * x)), f1(100 * x)))
tick <- function(x) ifelse(!is.na(x) & x, "$\\bullet$", "")
rows_tex <- function(df) paste0(apply(df, 1, paste, collapse = " & "), " \\\\")
write_tex <- function(lines, file) {
  writeLines(lines, file.path(OUT, file), useBytes = TRUE)
  message("wrote ", file.path(OUT, file))
}
tabular <- function(spec, header, body, extra_mid = NULL) {
  c(
    sprintf("\\begin{tabular}{%s}", spec), "\\toprule", header, "\\midrule", body,
    "\\bottomrule", "\\end{tabular}"
  )
}
cname <- function(cc) unname(COUNTRIES[cc])

# ---- A1: full evaluated RePEc list ---------------------------------------------------------
jr <- read_csv("data/journal_rule.csv", show_col_types = FALSE)
stopifnot(nrow(jr) == 125)
jr_rows <- jr |>
  mutate(
    status = case_when(
      !include ~ exclusion_reason,
      journal == "The World Bank Economic Review" ~ "Excluded by name (unrecoverable slots)",
      !is.na(coverage_eligible) & !coverage_eligible ~ "Below 65\\% coverage",
      TRUE ~ ""
    ),
    status = if_else(include | journal == "The World Bank Economic Review", status, esc(status)),
    status = str_replace(
      status, "^Survey, invited, proceedings or policy-panel outlet$",
      "Survey, invited, proceedings or policy panel"
    ),
    status = str_replace(
      status, "^Non-research or central-bank review/software series$",
      "Central-bank review or software series"
    ),
    status = str_replace(status, "^Primary discipline outside economics$", "Non-economics discipline"),
    status = str_replace(status, "^Finance or accounting journal$", "Finance or accounting"),
    top5 = include & !is.na(filtered_rank) & filtered_rank <= 5,
    dev = if_else(dev_panel, if_else(dev_group == "dev_economics", "Econ.", "Studies"), "")
  ) |>
  arrange(raw_rank) |>
  transmute(
    raw_rank = f0(raw_rank), journal = esc(journal),
    filtered = f0(filtered_rank), cov = pct1(coverage),
    t5 = tick(top5), t30 = tick(set_top30_headline), t50 = tick(set_top50),
    dev, status
  )
write_tex(rows_tex(jr_rows), "tab_journal_list.tex")

# ---- A2: coverage by journal and decade ----------------------------------------------------
cov_dec <- read_csv(file.path("build", "journal_coverage_decade.csv"), show_col_types = FALSE)
cov_all <- read_csv(file.path("build", "journal_coverage_rule.csv"), show_col_types = FALSE)
cov_wide <- cov_dec |>
  mutate(cell = pct1(coverage)) |>
  select(journal, decade, cell) |>
  pivot_wider(names_from = decade, values_from = cell, names_sort = TRUE) |>
  left_join(cov_all |> select(journal, author_slots, coverage), by = "journal") |>
  arrange(coverage) |>
  transmute(
    journal = esc(journal), slots = f0(author_slots),
    d1990 = replace_na(`1990`, "--"), d2000 = replace_na(`2000`, "--"),
    d2010 = replace_na(`2010`, "--"), d2020 = replace_na(`2020`, "--"),
    all = pct1(coverage), elig = if_else(coverage >= 0.65 & journal != "WBER", "Yes", "No")
  )
stopifnot(nrow(cov_wide) == 55)
# two side-by-side halves keep the table on one page
half <- ceiling(nrow(cov_wide) / 2)
left <- cov_wide[seq_len(half), ]
right <- cov_wide[(half + 1):nrow(cov_wide), ]
right <- bind_rows(right, tibble(journal = rep("", half - nrow(right))) |>
  mutate(slots = "", d1990 = "", d2000 = "", d2010 = "", d2020 = "", all = "", elig = ""))
cov_body <- paste(
  apply(left, 1, paste, collapse = " & "), "&",
  apply(right, 1, paste, collapse = " & "), "\\\\"
)
write_tex(tabular(
  "lrrrrrrl@{\\hspace{14pt}}lrrrrrrl",
  paste0(paste(rep("Journal & Slots & 1990s & 2000s & 2010s & 2020s & All & $\\ge$65\\%", 2),
    collapse = " & "
  ), " \\\\"),
  cov_body
), "tab_coverage_decade.tex")

# ---- C1: three-model slot adjudication -----------------------------------------------------
# The two review panels used the same outcomes and different source labels.
decisions <- read_csv("data/decisions.csv", show_col_types = FALSE)
adj <- filter(decisions, panel == "A")
rde <- filter(decisions, panel == "B") |> rename(suggested = mechanical_suggestion)
stopifnot(nrow(adj) == 224, nrow(rde) == 230)
lv_dec <- c("ZA_first", "ZA_not_first", "not_ZA")
lv_mech <- c("ZA_first", "ZA_not_first", "not_ZA", "unclear")
lab <- c(
  ZA_first = "SA first affiliation", ZA_not_first = "SA affiliation, not first",
  not_ZA = "No SA affiliation", unclear = "Unclear"
)
adj_block <- function(d, mech_col, title) {
  d <- d |> mutate(
    mech = factor(.data[[mech_col]], levels = lv_mech),
    dec = factor(decision, levels = lv_dec)
  )
  stopifnot(!anyNA(d$mech), !anyNA(d$dec))
  m <- d |>
    count(mech, dec, .drop = FALSE) |>
    pivot_wider(names_from = dec, values_from = n, values_fill = 0) |>
    mutate(total = ZA_first + ZA_not_first + not_ZA) |>
    filter(total > 0 | mech != "unclear")
  tot <- d |> count(dec, .drop = FALSE)
  body <- c(
    sprintf("\\multicolumn{5}{l}{\\emph{%s} ($N=%d$)} \\\\", title, nrow(d)),
    sprintf(
      "\\quad %s & %d & %d & %d & %d \\\\", lab[as.character(m$mech)],
      m$ZA_first, m$ZA_not_first, m$not_ZA, m$total
    ),
    sprintf(
      "\\quad Consensus total & %d & %d & %d & %d \\\\",
      tot$n[tot$dec == "ZA_first"], tot$n[tot$dec == "ZA_not_first"],
      tot$n[tot$dec == "not_ZA"], nrow(d)
    ),
    sprintf(
      "\\quad Unanimous / two of three & \\multicolumn{4}{l}{%d / %d} \\\\",
      sum(d$n_agree == 3), sum(d$n_agree == 2)
    ),
    sprintf(
      "\\quad Consensus equals mechanical suggestion & \\multicolumn{4}{l}{%d of %d} \\\\",
      sum(as.character(d$mech) == as.character(d$dec)), nrow(d)
    )
  )
  body
}
adj_body <- c(
  adj_block(
    adj, "mechanical_suggestion",
    "Panel A: South African candidate slots in the expanded journal banks"
  ),
  "\\addlinespace",
  adj_block(rde, "suggested", "Panel B: South African candidate slots in the \\emph{Review of Development Economics}")
)
write_tex(tabular(
  "lrrrr",
  c(
    " & \\multicolumn{3}{c}{Three-model consensus decision} & \\\\", "\\cmidrule(lr){2-4}",
    "Mechanical suggestion & SA first & SA not first & No SA & Total \\\\"
  ),
  adj_body
), "tab_adjudication.tex")

# ---- C2: SA counts before and after slot decisions -----------------------------------------
pp <- read_csv(file.path(TAB, "sa_all_numbers_pre_post.csv"), show_col_types = FALSE) |>
  filter(
    table %in% c("prelim_core_sets", "prelim_dev_totals"),
    metric %in% c("articles", "article_equivalents", "rank_count")
  ) |>
  separate(cell, c("cc", "set", "period"), sep = " / ") |>
  filter(
    period %in% c("1990-2025", "2015-2024"),
    set %in% c("top5", "top30_headline", "top50", "dev_economics", "dev_studies", "dev_studies_without_JAE")
  )
set_lab <- c(
  top5 = "Top five", top30_headline = "Headline top 30", top50 = "Top 50 (44 journals)",
  dev_economics = "Development economics", dev_studies = "Development studies",
  dev_studies_without_JAE = "Development studies excl.\\ \\emph{JAE}"
)
pp_w <- pp |>
  select(set, period, metric, value_pre, value_post) |>
  pivot_wider(names_from = metric, values_from = c(value_pre, value_post)) |>
  mutate(set = factor(set, levels = names(set_lab))) |>
  arrange(period, set)
stopifnot(nrow(pp_w) == 12)
pp_body <- c()
for (p in c("1990-2025", "2015-2024")) {
  d <- pp_w |> filter(period == p)
  pp_body <- c(
    pp_body, sprintf("\\multicolumn{7}{l}{\\emph{%s}} \\\\", str_replace(p, "-", "--")),
    rows_tex(tibble(
      s = paste0("\\quad ", set_lab[as.character(d$set)]),
      a0 = f0(d$value_pre_articles), a1 = f0(d$value_post_articles),
      e0 = f1(d$value_pre_article_equivalents), e1 = f1(d$value_post_article_equivalents),
      r0 = f0(d$value_pre_rank_count), r1 = f0(d$value_post_rank_count)
    ))
  )
}
write_tex(tabular(
  "lrrrrrr",
  c(
    " & \\multicolumn{2}{c}{Articles} & \\multicolumn{2}{c}{Article-equivalents} & \\multicolumn{2}{c}{Rank (of 26)} \\\\",
    "\\cmidrule(lr){2-3} \\cmidrule(lr){4-5} \\cmidrule(lr){6-7}",
    "Journal set & Before & After & Before & After & Before & After \\\\"
  ),
  pp_body
), "tab_pre_post.tex")

# ---- D1: citation levels -------------------------------------------------------------------
cl <- read_csv("build/citation_levels_by_country.csv", show_col_types = FALSE)
ci <- function(lo, hi, fmt = pct1) if_else(is.na(lo), "", paste0("[", fmt(lo), ", ", fmt(hi), "]"))
cl20 <- cl |>
  filter(period == "2011-2020") |>
  arrange(rank_share10)
stopifnot(nrow(cl20) == 26)
cl_body <- cl20 |>
  transmute(
    country = if_else(cc == "ZA", "\\textbf{South Africa}", cname(cc)),
    q = f1(Q), t10 = f1(T10), s10 = pct1(share10), s10ci = ci(s10_lo, s10_hi), r10 = f0(rank_share10),
    s1 = pct2(share1), s1ci = ci(s1_lo, s1_hi, pct2), r1 = f0(rank_share1),
    pm = f1(T10_per_m), rpm = f0(rank_T10_pm)
  )
cl_za <- cl |>
  filter(cc == "ZA") |>
  arrange(period == "1990-2020", period)
cl_za_body <- cl_za |>
  transmute(
    p = paste0("\\quad South Africa, ", str_replace(period, "-", "--")),
    q = f1(Q), t10 = f1(T10), s10 = pct1(share10), s10ci = ci(s10_lo, s10_hi), r10 = f0(rank_share10),
    s1 = pct2(share1), s1ci = ci(s1_lo, s1_hi, pct2), r1 = f0(rank_share1),
    pm = f1(T10_per_m), rpm = f0(rank_T10_pm)
  )
write_tex(tabular(
  "lrrrlrrlrrr",
  c(
    " & Frac. & Top-10\\% & \\multicolumn{3}{c}{Top-10\\% share} & \\multicolumn{3}{c}{Top-1\\% share} & \\multicolumn{2}{c}{Top-10\\% per m.} \\\\",
    "\\cmidrule(lr){4-6} \\cmidrule(lr){7-9} \\cmidrule(lr){10-11}",
    "Country & articles & articles & \\% & 95\\% interval & Rk & \\% & 95\\% interval & Rk & No. & Rk \\\\"
  ),
  c(
    "\\multicolumn{11}{l}{\\emph{Panel A: all countries, 2011--20}} \\\\",
    rows_tex(cl_body), "\\addlinespace", "\\multicolumn{11}{l}{\\emph{Panel B: South Africa by publication period}} \\\\",
    rows_tex(cl_za_body)
  )
), "tab_citation_levels.tex")

# ---- E: QS weights and scores --------------------------------------------------------------
INDICATORS <- c("Academic Reputation", "Employer Reputation", "Citations per Paper", "H-index Citations")
QS_ALIASES <- c(
  "Czech Republic" = "Czechia", "Türkiye" = "Turkey", "Russian Federation" = "Russia",
  "Viet Nam" = "Vietnam", "Republic of Korea" = "South Korea", "Korea, South" = "South Korea"
)
read_qs <- function(key) {
  read_csv(sprintf("data/qs_subject_2026_%s.csv", key), col_types = cols(.default = "c")) |>
    mutate(
      subject = key, country = coalesce(unname(QS_ALIASES[country]), country),
      rank = as.integer(rank),
      across(c(overall_score, all_of(INDICATORS)), \(x) suppressWarnings(as.numeric(x)))
    )
}
qs <- bind_rows(read_qs("economics"), read_qs("development"))
qs_w <- map(c("economics", "development"), \(s) {
  d <- qs |>
    filter(subject == s, is.finite(overall_score)) |>
    drop_na(all_of(INDICATORS))
  fit <- lm(reformulate(sprintf("`%s`", INDICATORS), "overall_score", intercept = FALSE), data = d)
  top10 <- qs |> filter(subject == s, rank <= 10)
  tibble(
    subject = s, indicator = INDICATORS, weight = unname(coef(fit)), n = nrow(d),
    maxres = max(abs(resid(fit))), ranked = sum(qs$subject == s),
    us10 = sum(top10$country == "United States"), uk10 = sum(top10$country == "United Kingdom")
  )
}) |> list_rbind()
w_e <- qs_w |> filter(subject == "economics")
w_d <- qs_w |> filter(subject == "development")
qsw_body <- c(
  sprintf("%s & %s & %s \\\\", INDICATORS, pct1(w_e$weight), pct1(w_d$weight)),
  "\\midrule",
  sprintf("Institutions ranked & %s & %s \\\\", f0(w_e$ranked[1]), f0(w_d$ranked[1])),
  sprintf("Institutions with published overall score & %s & %s \\\\", f0(w_e$n[1]), f0(w_d$n[1])),
  sprintf("Maximum absolute residual (score points) & %s & %s \\\\", f2(w_e$maxres[1]), f2(w_d$maxres[1])),
  sprintf("US institutions in global top 10 & %s & %s \\\\", w_e$us10[1], w_d$us10[1]),
  sprintf("UK institutions in global top 10 & %s & %s \\\\", w_e$uk10[1], w_d$uk10[1])
)
write_tex(
  tabular(
    "lrr",
    "Recovered weight (\\%) & Economics \\& Econometrics & Development Studies \\\\", qsw_body
  ),
  "tab_qs_weights.tex"
)

peer_names <- setdiff(unname(COUNTRIES), "South Africa")
qs_sa <- qs |>
  filter(country == "South Africa") |>
  arrange(subject != "economics", rank)
# S9's submitted median used 164 Economics institutions. The original
# name join omitted T?rkiye. Report the full peer median alongside it so
# readers can check sensitivity to the country-name reconciliation.
all_peers <- qs |> filter(country %in% peer_names)
all_peers |>
  group_by(subject) |>
  summarise(n = n(), across(all_of(INDICATORS), function(x) median(x, na.rm = TRUE))) |>
  write_csv("build/S9_all_peers.csv")
qs_med <- all_peers |>
  filter(country != "Turkey") |>
  group_by(subject) |>
  summarise(n = n(), across(all_of(INDICATORS), \(x) median(x, na.rm = TRUE)), .groups = "drop")
subj_lab <- c(economics = "Economics \\& Econometrics", development = "Development Studies")
qss_body <- c()
for (s in c("economics", "development")) {
  d <- qs_sa |> filter(subject == s)
  m <- qs_med |> filter(subject == s)
  qss_body <- c(
    qss_body, sprintf("\\multicolumn{6}{l}{\\emph{%s}} \\\\", subj_lab[s]),
    sprintf(
      "\\quad %s & %s & %s & %s & %s & %s \\\\", esc(d$institution), esc(d$rank_display),
      f1(d$`Academic Reputation`), f1(d$`Employer Reputation`),
      f1(d$`Citations per Paper`), f1(d$`H-index Citations`)
    ),
    sprintf(
      "\\quad Median, %d ranked comparator institutions & -- & %s & %s & %s & %s \\\\",
      m$n, f1(m$`Academic Reputation`), f1(m$`Employer Reputation`),
      f1(m$`Citations per Paper`), f1(m$`H-index Citations`)
    )
  )
  if (s == "economics") qss_body <- c(qss_body, "\\addlinespace")
}
write_tex(
  tabular(
    "lrrrrr",
    "Institution & Rank & Academic rep. & Employer rep. & Citations/paper & H-index \\\\", qss_body
  ),
  "tab_qs_scores.tex"
)

# ---- G1: education-based counts ------------------------------------------------------------
ed <- read_csv(file.path(TAB, "education_counts_26.csv"), show_col_types = FALSE) |>
  filter(period == "1990-2025")
ed_w <- ed |>
  select(
    cc, set, articles, strict_articles, home_articles, known_foreign_articles, unresolved_country_articles,
    unlinked_home_affiliated_authors, census_people
  ) |>
  pivot_wider(names_from = set, values_from = c(
    articles, strict_articles, home_articles, known_foreign_articles,
    unresolved_country_articles, unlinked_home_affiliated_authors
  )) |>
  arrange(desc(articles_top5), desc(articles_top30_headline))
stopifnot(nrow(ed_w) == 26)
ed_body <- ed_w |>
  transmute(
    country = if_else(cc == "ZA", "\\textbf{South Africa}", cname(cc)), people = f0(census_people),
    a5 = f0(articles_top5), s5 = f0(strict_articles_top5), h5 = f0(home_articles_top5),
    k5 = f0(known_foreign_articles_top5), u5 = f0(unresolved_country_articles_top5),
    a30 = f0(articles_top30_headline), s30 = f0(strict_articles_top30_headline),
    h30 = f0(home_articles_top30_headline), k30 = f0(known_foreign_articles_top30_headline),
    ul = f0(unlinked_home_affiliated_authors_top30_headline)
  )
write_tex(tabular(
  "lrrrrrrrrrrr",
  c(
    " & Census & \\multicolumn{5}{c}{Regular top-five articles} & \\multicolumn{4}{c}{Headline top-30 articles} & Unlinked \\\\",
    "\\cmidrule(lr){3-7} \\cmidrule(lr){8-11}",
    "Country & people & All & Strict & Home & Foreign & Unres. & All & Strict & Home & Foreign & authors \\\\"
  ),
  rows_tex(ed_body)
), "tab_education_26.tex")

# ---- G2: author concentration --------------------------------------------------------------
ac <- read_csv(file.path(TAB, "rebuild_author_concentration.csv"), show_col_types = FALSE) |>
  filter(set == "top30_headline", period == "1990-2025") |>
  arrange(desc(articles))
stopifnot(nrow(ac) == 26)
ac_body <- ac |>
  transmute(
    country = if_else(cc == "ZA", "\\textbf{South Africa}", cname(cc)),
    au = f0(authors), ar = f0(articles), ae = f1(article_equivalents),
    t10 = pct1(top10_share), eff = f1(effective_authors),
    g2 = f0(authors_ge2), g3 = f0(authors_ge3), t5 = f0(top_five_slots), un = f0(unidentified_slots)
  )
write_tex(tabular(
  "lrrrrrrrrr",
  c(
    " & & & Article- & Top-10 & Effective & \\multicolumn{2}{c}{Authors with} & Top-five & Unidentified \\\\",
    "\\cmidrule(lr){7-8}",
    "Country & Authors & Articles & equivalents & share (\\%) & authors & $\\ge$2 & $\\ge$3 & author slots & slots \\\\"
  ),
  rows_tex(ac_body)
), "tab_concentration_26.tex")
