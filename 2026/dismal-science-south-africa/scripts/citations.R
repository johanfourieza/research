# Citations (Table 5 and Tables S25, S27–S29).
# The year is the year of the cited work. For world percentiles the denominator
# includes uncited papers. Threshold ties are included. The national weight w
# already combines the first-affiliation share and inverse sampling probability.
suppressPackageStartupMessages(library(tidyverse))
input <- function(f) read_csv(file.path("data", f), show_col_types = FALSE)
countries <- input("countries.csv")
d <- input("national.csv.gz") |>
  inner_join(input("thresholds.csv"), by = "year") |>
  mutate(top10 = as.numeric(cited >= p90_t), top1 = as.numeric(cited >= p99_t))
# Reproduce the original within-country resampling order and 499 draws.
set.seed(1010)
B <- 499L
periods <- tribble(
  ~period, ~y0, ~y1,
  "1990-2000", 1990L, 2000L,
  "2001-2010", 2001L, 2010L,
  "2011-2020", 2011L, 2020L,
  "1990-2020", 1990L, 2020L
)
wdi <- input("wdi.csv")
pop <- periods |>
  rowwise() |>
  mutate(data = list(wdi |> filter(year >= y0, year <= y1) |>
    group_by(cc) |> summarise(
      pop_m = mean(population, na.rm = TRUE) / 1e6,
      .groups = "drop"
    ))) |>
  select(period, data) |>
  unnest(data)

# ---- levels -------------------------------------------------------------------
summarise_levels <- function(x) {
  x |>
    summarise(
      Q = sum(w), T10 = sum(w * top10), T1 = sum(w * top1),
      n_docs = n(), .groups = "drop"
    )
}
by_period <- periods |>
  rowwise() |>
  mutate(data = list(d |> filter(year >= y0, year <= y1) |> group_by(cc) |> summarise_levels())) |>
  select(period, data) |>
  unnest(data)

# article bootstrap within country and period (shares and counts)
boot_one <- function(x) {
  idx <- sample.int(nrow(x), nrow(x), replace = TRUE)
  y <- x[idx, ]
  c(
    T10 = sum(y$w * y$top10), T1 = sum(y$w * y$top1),
    s10 = sum(y$w * y$top10) / sum(y$w), s1 = sum(y$w * y$top1) / sum(y$w)
  )
}
boot <- periods |>
  filter(period %in% c("2011-2020", "1990-2020")) |>
  rowwise() |>
  mutate(data = list(
    d |> filter(year >= y0, year <= y1) |> group_by(cc) |> group_modify(function(x, key) {
      # Sample rows with their weights attached. Period order, then
      # country order, fixes the random stream and confidence intervals.
      m <- replicate(B, boot_one(x))
      tibble(
        T10_lo = quantile(m["T10", ], .025), T10_hi = quantile(m["T10", ], .975),
        T1_lo = quantile(m["T1", ], .025), T1_hi = quantile(m["T1", ], .975),
        s10_lo = quantile(m["s10", ], .025), s10_hi = quantile(m["s10", ], .975),
        s1_lo = quantile(m["s1", ], .025), s1_hi = quantile(m["s1", ], .975)
      )
    }) |> ungroup()
  )) |>
  select(period, data) |>
  unnest(data)

levels <- by_period |>
  left_join(pop, by = c("period", "cc")) |>
  left_join(boot, by = c("period", "cc")) |>
  mutate(
    country = countries$country[match(cc, countries$cc)],
    share10 = T10 / Q, share1 = T1 / Q,
    T10_per_m = T10 / pop_m, T1_per_m = T1 / pop_m
  ) |>
  group_by(period) |>
  mutate(
    n_countries = n(),
    rank_T10 = min_rank(desc(T10)), rank_T1 = min_rank(desc(T1)),
    rank_share10 = min_rank(desc(share10)), rank_share1 = min_rank(desc(share1)),
    rank_T10_pm = min_rank(desc(T10_per_m)), rank_T1_pm = min_rank(desc(T1_per_m))
  ) |>
  ungroup() |>
  arrange(period, desc(T10))


write_csv(levels, "build/citation_levels_by_country.csv")

# Incidence uses only papers with a recorded citation. A single binary flag
# captures at least one Top 30 citation, regardless of how many were received.
# This extract already restricts cited works to 2011–2020.
article <- input("incidence.csv.gz") |> mutate(period = "2011-2020")
summarise_incidence <- function(d) {
  d |>
    summarise(
      articles = n(), weighted_articles = sum(weight),
      weighted_core_cited = sum(weight * core_cited), .by = c(cc, period, subset)
    ) |>
    mutate(incidence_pct = 100 * weighted_core_cited / weighted_articles) |>
    group_by(period, subset) |>
    mutate(rank = min_rank(desc(incidence_pct))) |>
    ungroup() |>
    left_join(countries, by = "cc") |>
    arrange(subset, rank, country)
}
tab <- bind_rows(
  mutate(article, subset = "all"),
  filter(article, top10) |> mutate(subset = "top10"),
  filter(article, noncore) |> mutate(subset = "noncore")
) |>
  summarise_incidence()
write_csv(tab, "build/A5_country_incidence.csv")

# S25 restricts BOTH comparisons to articles with a primary JEL label.
lab <- input("portfolio.csv.gz") |>
  transmute(cc, wid = sub("^https://openalex.org/", "", doc_id), jel_primary) |>
  filter(!is.na(jel_primary))
matched <- inner_join(article, lab, by = c("cc", "wid"), relationship = "many-to-one")
bind_rows(
  mutate(matched, subset = "labelled_all_fields"),
  filter(matched, jel_primary != "G") |> mutate(subset = "labelled_non_G")
) |>
  summarise_incidence() |>
  write_csv("build/A3_citation_finance_exclusion.csv")
