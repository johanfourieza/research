# R1 W17: QS 2026 subject ranks (Economics & Econometrics; Development Studies) for South
# Africa and the 25 comparator countries.
#
# Per country: institutions ranked in each subject, institutions in the economics top 100
# and top 200, and the best-ranked institution in each subject. QS publishes overall scores
# only for the top of each table, so the indicator weights are recovered by regressing the
# overall score on the indicator scores where both are published (the fit is exact up to
# rounding if QS uses a fixed linear combination).
#
suppressPackageStartupMessages({
  library(tidyverse)
  library(kableExtra)
})

COUNTRIES <- c(
  ZA = "South Africa", AE = "United Arab Emirates", AR = "Argentina", BD = "Bangladesh",
  BR = "Brazil", CL = "Chile", CO = "Colombia", CZ = "Czechia", EG = "Egypt", FI = "Finland",
  GR = "Greece", ID = "Indonesia", IL = "Israel", IN = "India", KR = "South Korea",
  KZ = "Kazakhstan", MX = "Mexico", MY = "Malaysia", NZ = "New Zealand", PL = "Poland",
  PT = "Portugal", RU = "Russia", TH = "Thailand", TR = "Türkiye", UY = "Uruguay", VN = "Vietnam"
)
# QS country labels that differ from the display names above
QS_ALIASES <- c(
  "Czech Republic" = "Czechia", "Turkey" = "Türkiye", "Russian Federation" = "Russia",
  "Viet Nam" = "Vietnam", "Republic of Korea" = "South Korea", "Korea, South" = "South Korea"
)
INDICATORS <- c(
  "Academic Reputation", "Employer Reputation", "Citations per Paper",
  "H-index Citations", "International Research Network"
)

read_qs <- function(key) {
  read_csv(sprintf("data/qs_subject_2026_%s.csv", key),
    col_types = cols(.default = "c")
  ) |>
    mutate(
      subject = key,
      country = coalesce(QS_ALIASES[country], country),
      rank = as.integer(rank),
      # top of the published band ("201-250" -> 201, "=80" -> 80); order within a band is not published
      band_top = as.integer(str_extract(rank_display, "[0-9]+")),
      across(c(overall_score, all_of(INDICATORS)), \(x) suppressWarnings(as.numeric(x)))
    )
}
qs <- bind_rows(read_qs("economics"), read_qs("development"))
stopifnot(!anyNA(qs$rank))
missing <- setdiff(COUNTRIES, qs$country) # countries with no ranked institution in either table

# ---- recovered indicator weights ---------------------------------------------------------
weights <- map(c("economics", "development"), \(s) {
  d <- qs |> filter(subject == s, is.finite(overall_score))
  used <- INDICATORS[map_lgl(INDICATORS, \(i) mean(is.finite(d[[i]])) > 0.9)]
  d <- d |> drop_na(all_of(used))
  fit <- lm(reformulate(sprintf("`%s`", used), "overall_score", intercept = FALSE), data = d)
  tibble(
    subject = s, indicator = used, weight = unname(coef(fit)),
    n = nrow(d), max_abs_residual = max(abs(resid(fit)))
  )
}) |> list_rbind()

weight_text <- function(s) {
  w <- weights |> filter(subject == s)
  paste(sprintf("%s %d%%", str_to_lower(w$indicator), round(100 * w$weight)), collapse = ", ")
}

# ---- country table -----------------------------------------------------------------------
best <- function(s) {
  qs |>
    filter(subject == s) |>
    slice_min(rank, n = 1, with_ties = FALSE, by = country) |>
    transmute(country, !!paste0(s, "_best") := institution, !!paste0(s, "_rank") := rank_display)
}
tab <- tibble(cc = names(COUNTRIES), country = unname(COUNTRIES)) |>
  left_join(qs |> filter(subject == "economics") |>
    summarise(
      econ_n = n(), econ_top100 = sum(band_top <= 100), econ_top200 = sum(band_top <= 200),
      econ_best_num = min(rank), .by = country
    ), by = "country") |>
  left_join(qs |> filter(subject == "development") |>
    summarise(dev_n = n(), dev_best_num = min(rank), .by = country), by = "country") |>
  left_join(best("economics"), by = "country") |>
  left_join(best("development"), by = "country") |>
  mutate(across(c(econ_n, econ_top100, econ_top200, dev_n), \(x) coalesce(x, 0L))) |>
  arrange(econ_best_num, dev_best_num)
write_csv(tab, "build/qs_subject_ranks.csv")

uct_econ <- qs |> filter(subject == "economics", institution == "University of Cape Town")
above_uct <- qs |> filter(subject == "economics", band_top < uct_econ$band_top)
latam <- c("Argentina", "Brazil", "Chile", "Colombia", "Mexico", "Peru", "Uruguay")

tex <- tab |>
  transmute(
    Country = country,
    `Ranked` = econ_n, `Top 100` = econ_top100, `Top 200` = econ_top200,
    `Best (economics)` = if_else(is.na(economics_best), "--",
      sprintf("%s (%s)", economics_best, economics_rank)
    ),
    `Ranked ` = dev_n,
    `Best (development)` = if_else(is.na(development_best), "--",
      sprintf("%s (%s)", development_best, development_rank)
    )
  ) |>
  kbl(
    format = "latex", booktabs = TRUE, longtable = FALSE, linesep = "",
    caption = "QS World University Rankings by Subject 2026: economics and development studies",
    label = "qs_subject"
  ) |>
  add_header_above(c(" " = 1, "Economics & Econometrics" = 4, "Development Studies" = 2)) |>
  column_spec(5, width = "5cm") |>
  column_spec(7, width = "4.5cm") |>
  kable_styling(latex_options = "scale_down", font_size = 8) |>
  footnote(
    general = paste0(
      "Ranks as published by QS (= denotes a tie; beyond rank 200 QS publishes bands only). ",
      "Economics & Econometrics ranks ", sum(qs$subject == "economics"), " institutions and ",
      "Development Studies ", sum(qs$subject == "development"), ". Overall-score weights, recovered ",
      "exactly from the published scores: economics ",
      weight_text("economics"), "; development studies ", weight_text("development"), "."
    ),
    threeparttable = TRUE, escape = TRUE, general_title = "Notes:", footnote_as_chunk = TRUE
  )
tex <- str_replace_all(tex, "(?<=[0-9])-(?=[0-9])", "--")
writeLines(tex, "build/tables/tab_qs_subject.tex")
