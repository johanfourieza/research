# Journal panels and workplace attribution (Tables 1–4, S21 and S36).
# Read only coded publication records. No author names or biographies are required.
suppressPackageStartupMessages(library(tidyverse))
input <- function(file) read_csv(file.path("data", file), show_col_types = FALSE, na = "")
articles <- input("articles.csv.gz")
journals <- input("journals.csv")
countries <- input("countries.csv")
slots <- input("affiliations.csv.gz") |>
  inner_join(articles, by = "work", relationship = "many-to-one") |>
  mutate(w = 1 / n_authors)
stopifnot(
  nrow(countries) == 26, !anyDuplicated(articles$work),
  !anyDuplicated(slots[c("work", "slot")]), all(slots$w > 0)
)

# Count a paper once for each represented country, however many coauthors
# work there. Divide fractional credit over ALL authors, including unresolved
# and non-peer addresses. Never renormalise after filtering to the peer set.
count_set <- function(keys, label, period) {
  years <- if (period == "2015-2024") 2015:2024 else 1990:2025
  n_global <- sum(articles$key %in% keys & articles$year %in% years)
  # Country counts can sum to more than n_global. Fractional totals can
  # sum to less because unresolved and non-peer shares remain outside.
  counts <- slots |>
    filter(key %in% keys, year %in% years, first_cc %in% countries$cc) |>
    summarise(
      articles = n_distinct(work), article_equivalents = sum(w),
      .by = first_cc
    )
  # Retain countries with zero papers. Equal counts share the lowest rank
  # number and the next position is skipped (e.g. 1, 2, 2, 4).
  countries |>
    left_join(counts, by = c("cc" = "first_cc")) |>
    mutate(across(c(articles, article_equivalents), ~ replace_na(.x, 0)),
      set = label, period = period, global_regular_articles = n_global,
      rank_count = min_rank(desc(articles))
    )
}

# Development economics and the headline set overlap at JDE.
# Run each definition separately, so the same paper never enters twice within a set.
core_keys <- with(journals, list(
  top5 = key[set_top5],
  top30_headline = key[set_top30_headline], top50 = key[set_top50]
))
development_keys <- with(journals, list(
  dev_economics = key[dev_group %in% "dev_economics"],
  dev_studies = key[dev_group %in% "dev_studies"],
  dev_studies_without_JAE = c("WD", "JDS")
))
core <- bind_rows(
  imap_dfr(core_keys, count_set, period = "1990-2025"),
  count_set(core_keys$top30_headline, "top30_headline", "2015-2024")
)
dev <- imap_dfr(development_keys, count_set, period = "1990-2025")
write_csv(core, "build/prelim_core_sets.csv")
write_csv(dev, "build/prelim_dev_totals.csv")

# Study country is distinct from workplace. For each included article the
# three location shares sum to one. A missing address stays unresolved.
own <- input("study_articles.csv")
stopifnot(all(abs(own$domestic + own$foreign + own$unresolved - 1) < 1e-8))
own <- own |>
  summarise(
    articles = n(), domestic_share = mean(domestic),
    foreign_share = mean(foreign), unresolved_share = mean(unresolved),
    .by = target_cc
  ) |>
  left_join(countries, by = c("target_cc" = "cc")) |>
  rename(target_country = country) |>
  arrange(match(target_cc, c("ZA", "CL", "BR", "CO", "CZ", "IN")))
stopifnot(nrow(own) == 6, own$articles[1] == 80)
write_csv(own, "build/own.csv")


# S2 and S30. Test source coverage on the original first country.
# Calculate all ranks over the full peer group before extracting South Africa.
coverage <- slots |>
  mutate(decade = 10 * (year %/% 10)) |>
  summarise(
    author_slots = n(), resolved = sum(!is.na(original_first_cc)),
    coverage = resolved / author_slots, .by = c(key, decade)
  )
coverage |>
  rename(journal = key) |>
  write_csv("build/journal_coverage_decade.csv")
coverage |>
  summarise(
    author_slots = sum(author_slots), resolved = sum(resolved),
    coverage = resolved / author_slots, .by = key
  ) |>
  rename(journal = key) |>
  write_csv("build/journal_coverage_rule.csv")
sets <- core_keys
post <- slots |>
  mutate(decade = 10 * (year %/% 10)) |>
  rename(journal = key, oa_work_id = work)
raw <- post |> mutate(first_cc = original_first_cc)
eligible <- coverage |>
  filter(coverage >= .9) |>
  rename(journal = key)
peers <- countries
count_countries <- function(d) {
  z <- d |>
    filter(first_cc %in% peers$cc) |>
    summarise(articles = n_distinct(oa_work_id), slots = n(), article_equivalents = sum(w), .by = first_cc)
  peers |>
    left_join(z, by = c("cc" = "first_cc")) |>
    mutate(across(c(articles, slots, article_equivalents), ~ replace_na(.x, 0)),
      rank_count = min_rank(desc(articles)), rank_fractional = min_rank(desc(article_equivalents))
    )
}
tabs <- imap_dfr(sets[c("top5", "top30_headline")], function(js, g) {
  variants <- list(
    adjudicated = post, metadata_no_adjudication = raw,
    high_coverage = semi_join(post, eligible, by = c("journal", "decade")),
    recent_2010_2025 = filter(post, year >= 2010)
  )
  imap_dfr(variants, function(d, v) count_countries(filter(d, journal %in% js)) |> mutate(set = g, variant = v))
})
write_csv(tabs, "build/A6_counts_ranks.csv")

# S31–S32. Apply the 90% address test independently in the two windows,
# using coverage before the South African manual corrections. Count output
# with corrected affiliations in the intersection of the two journal lists.
window <- slots |>
  filter(key %in% core_keys$top30_headline, year %in% c(2000:2009, 2015:2024)) |>
  mutate(period = if_else(year < 2010, "base", "recent"))
fixed <- window |>
  summarise(coverage = mean(!is.na(original_first_cc)), .by = c(key, period)) |>
  filter(coverage >= .90) |>
  count(key) |>
  filter(n == 2)
stopifnot(nrow(fixed) == 18)
window |>
  semi_join(fixed, by = "key") |>
  filter(first_cc %in% countries$cc) |>
  summarise(total = sum(w), .by = c(first_cc, period)) |>
  pivot_wider(names_from = period, values_from = total, values_fill = 0) |>
  left_join(countries, by = c("first_cc" = "cc")) |>
  mutate(
    article_equivalents_base = base, article_equivalents_recent = recent,
    growth_multiple = if_else(base > 0, recent / base, NA_real_),
    growth_rank = min_rank(desc(growth_multiple)), variant = "fixed_high_coverage"
  ) |>
  write_csv("build/A6_growth.csv")

# S37–S38. For the upper bound, give every unresolved slot to one
# country at a time and deduplicate papers again. These allocations
# cannot hold simultaneously. The high denominator gives the low ratio.
peers <- countries
slots <- rename(slots, journal = key, oa_work_id = work)
build <- function(study_js, econ_js, variant, bounded = FALSE) {
  d <- slots |> filter(journal %in% econ_js)
  x <- map_dfr(peers$cc, function(cc) {
    ds <- slots |> filter(journal %in% study_js, first_cc %in% cc)
    tibble(
      cc = cc, studies = n_distinct(ds$oa_work_id), economics_lower = n_distinct(d$oa_work_id[d$first_cc %in% cc]),
      economics_upper = n_distinct(d$oa_work_id[d$first_cc %in% cc | (bounded & is.na(d$first_cc))])
    )
  }) |>
    left_join(peers, by = "cc") |>
    mutate(
      variant = variant, ratio_lower = studies / economics_upper, ratio_upper = studies / economics_lower,
      rank_studies = min_rank(desc(studies))
    )
  x$rank_economics_best <- map_int(seq_len(nrow(x)), function(i) 1L + sum(x$economics_lower[-i] > x$economics_upper[i]))
  x$rank_economics_worst <- map_int(seq_len(nrow(x)), function(i) 1L + sum(x$economics_upper[-i] > x$economics_lower[i]))
  x$rank_ratio_best <- map_int(seq_len(nrow(x)), function(i) 1L + sum(x$ratio_lower[-i] > x$ratio_upper[i], na.rm = TRUE))
  x$rank_ratio_worst <- map_int(seq_len(nrow(x)), function(i) 1L + sum(x$ratio_upper[-i] > x$ratio_lower[i], na.rm = TRUE))
  x
}
tab <- bind_rows(
  build(c("WD", "JDS", "JAE"), c("JDE", "EDCC", "RDE"), "baseline"),
  build(c("WD", "JDS"), c("JDE", "EDCC", "RDE"), "exclude_JAE"),
  build(c("WD", "JDS", "JAE"), c("JDE", "EDCC", "WBER"), "WBER_replaces_RDE", TRUE),
  build(c("WD", "JDS"), c("JDE", "EDCC", "WBER"), "exclude_JAE_WBER_replaces_RDE", TRUE)
)
write_csv(tab, "build/A10_development_variants.csv")

# S41. Unresolved authors are counted as foreign at the lower bound
# and domestic at the upper bound. The last complete window ends in 2024.
input("study_articles.csv") |>
  filter(target_cc == "ZA", year <= 2024) |>
  mutate(start = year - year %% 5, period = paste(start, start + 4, sep = "-")) |>
  summarise(
    articles = n(), domestic_share = mean(domestic),
    domestic_upper = mean(domestic + unresolved), .by = period
  ) |>
  arrange(period) |>
  mutate(set = "top30_headline") |>
  write_csv("build/A13_domestic_bounds_five_year.csv")

# S34. Use the same 999 cohort-matched draws for each definition of
# repeat publication. The release carries draw counts only, no identities.
input("draws.csv") |>
  summarise(
    entrants = first(entrants), draws = n(), ge3_lo = quantile(ge3, .025),
    ge3_hi = quantile(ge3, .975), .by = scope
  ) |>
  mutate(
    cc = "CL", set = "top30_headline", identity_rule = "verified_identity", window = "ten_year",
    sa_ge3 = input("summary/A7_repeat_counts.csv") |> filter(window == "ten_year") |> pull(ge3)
  ) |>
  write_csv("build/A7_matched_summary.csv")

# S18–20 and S35. The peer comparison reweights the peer percentages
# to the SA distribution of author slots over journal-by-period cells.
cells <- input("network_cells.csv") |>
  group_by(journal, period) |>
  mutate(sa_slots = slots[group == "SA"]) |>
  ungroup() |>
  mutate(
    target_weight = sa_slots / sum(slots[group == "SA"]),
    corpus_pct = 100 * corpus / slots, full_history_pct = 100 * full / slots
  )
write_csv(cells, "build/A8_tie_cells.csv")
cells |>
  summarise(
    corpus_pct = sum(target_weight * corpus_pct),
    full_history_pct = sum(target_weight * full_history_pct),
    slots = sum(slots), .by = group
  ) |>
  left_join(input("network_authors.csv"), by = "group") |>
  write_csv("build/A8_tie_summary.csv")

# S15, S18 and S40. The middle estimate omits unknown doctorates.
# Assign all unknowns first to home, then abroad for the two endpoints.
input("doctorates.csv") |>
  mutate(
    population = "undergraduate_or_school",
    foreign_share = foreign / known, lower = foreign / authors, upper = (foreign + authors - known) / authors
  ) |>
  write_csv("build/A12_foreign_PhD_routes.csv")

# S39. Fractional output retains slots with unknown author identifiers.
input("overlap.csv") |>
  mutate(
    author_share = matched_authors / identified_authors,
    fractional_share = matched_fractional_output / total_fractional_output
  ) |>
  write_csv("build/A11_author_output_overlap.csv")
