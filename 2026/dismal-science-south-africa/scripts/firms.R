# S42. Treat each country in turn as if it had received the intervention.
# The absolute rank of the South African estimate gives its placebo tail fraction.
# Start with the frozen annual country shares from the earlier classification.
suppressPackageStartupMessages({
  library(fixest)
  library(quadprog)
})
panel <- read_csv("data/firm_panel.csv", show_col_types = FALSE)
set.seed(90)
year_min <- 2008L
year_max <- 2024L
event_year <- 2016L
ref_year <- 2015L
placebo_event_year <- 2012L
countries <- sort(unique(panel$cc))
comparators <- setdiff(countries, "ZA")
if (length(comparators) != 25L) stop("Expected 25 comparator countries, found ", length(comparators))
years_expected <- year_min:year_max
balanced <- panel |>
  count(cc) |>
  filter(n != length(years_expected))
if (nrow(balanced)) {
  stop("Panel is not balanced for: ", paste(balanced$cc, collapse = ", "))
}
if (any(panel$weight_sum <= 0)) stop("A country-year cell has zero weight")
# ---------------------------------------------------------------------------
# 2. DiD and event study with descriptive country-placebo ranks
# ---------------------------------------------------------------------------
did_estimate <- function(data, treated, post_year, outcome = "firm_share",
                         years = year_min:year_max) {
  d <- data |>
    filter(year %in% years) |>
    mutate(
      treat_post = as.integer(cc == treated & year >= post_year),
      y = .data[[outcome]]
    )
  fit <- feols(y ~ treat_post | cc + year, data = d)
  unname(coef(fit)["treat_post"])
}

event_estimates <- function(data, treated, ref = ref_year, outcome = "firm_share",
                            years = year_min:year_max) {
  d <- data |>
    filter(year %in% years) |>
    mutate(treat = as.integer(cc == treated), y = .data[[outcome]])
  fml <- as.formula(sprintf("y ~ i(year, treat, ref = %d) | cc + year", as.integer(ref)))
  fit <- feols(fml, data = d)
  cf <- coef(fit)
  tibble(
    treated = treated,
    year = as.integer(str_extract(names(cf), "\\d{4}")),
    estimate = unname(cf)
  ) |>
    bind_rows(tibble(treated = treated, year = ref, estimate = 0)) |>
    arrange(year)
}

ri_summary <- function(estimates, treated = "ZA") {
  sa <- estimates$estimate[estimates$treated == treated]
  abs_all <- abs(estimates$estimate)
  rank <- sum(abs_all >= abs(sa))
  tibble(
    estimate = sa,
    ri_rank = rank,
    ri_n = nrow(estimates),
    ri_p = rank / nrow(estimates),
    placebo_sd = sd(estimates$estimate[estimates$treated != treated]),
    placebo_min = min(estimates$estimate[estimates$treated != treated]),
    placebo_max = max(estimates$estimate[estimates$treated != treated])
  )
}

run_ri <- function(data, post_year, outcome = "firm_share", years = year_min:year_max) {
  map_dfr(countries, function(unit) {
    tibble(
      treated = unit,
      estimate = did_estimate(data, unit, post_year, outcome, years)
    )
  })
}

did_all <- run_ri(panel, event_year)
did_main <- ri_summary(did_all)
did_all_unit <- run_ri(panel, event_year, outcome = "firm_share_unit")
did_unit <- ri_summary(did_all_unit)
placebo_all <- run_ri(panel, placebo_event_year, years = year_min:(event_year - 1L))
placebo_time <- ri_summary(placebo_all)

es_all <- map_dfr(countries, ~ event_estimates(panel, .x))
es_band <- es_all |>
  filter(treated != "ZA") |>
  group_by(year) |>
  summarise(
    band_low = min(estimate), band_high = max(estimate),
    band_p05 = quantile(estimate, 0.05), band_p95 = quantile(estimate, 0.95),
    .groups = "drop"
  )
es_sa <- es_all |>
  filter(treated == "ZA") |>
  left_join(es_band, by = "year") |>
  mutate(
    ri_rank = map2_int(year, estimate, function(y, e) {
      sum(abs(es_all$estimate[es_all$year == y]) >= abs(e))
    }),
    ri_p = ri_rank / length(countries)
  )
es_endpoint <- es_sa |>
  filter(year >= 2020L) |>
  summarise(estimate = mean(estimate)) |>
  pull(estimate)
es_endpoint_all <- es_all |>
  filter(year >= 2020L) |>
  group_by(treated) |>
  summarise(estimate = mean(estimate), .groups = "drop")
es_endpoint_ri <- ri_summary(es_endpoint_all)
# ---------------------------------------------------------------------------
# 4. Synthetic control (quadprog) with placebo-in-space
# ---------------------------------------------------------------------------
synth_fit <- function(data, treated, donors, pre_years, post_years) {
  wide <- function(var) {
    data |>
      filter(year %in% pre_years) |>
      select(cc, year, all_of(var)) |>
      pivot_wider(names_from = cc, values_from = all_of(var)) |>
      arrange(year)
  }
  firm_wide <- wide("firm_share")
  hh_mean <- data |>
    filter(year %in% pre_years) |>
    group_by(cc) |>
    summarise(v = mean(household_share), .groups = "drop")
  fin_mean <- data |>
    filter(year %in% pre_years) |>
    group_by(cc) |>
    summarise(v = mean(finance_share), .groups = "drop")
  X_pre <- as.matrix(firm_wide[, c(treated, donors)])
  x_hh <- setNames(hh_mean$v, hh_mean$cc)[c(treated, donors)]
  x_fin <- setNames(fin_mean$v, fin_mean$cc)[c(treated, donors)]
  X <- rbind(X_pre, x_hh, x_fin)
  X1 <- X[, 1]
  X0 <- X[, -1, drop = FALSE]
  k <- ncol(X0)
  Dmat <- t(X0) %*% X0 + diag(1e-8, k)
  dvec <- as.numeric(t(X0) %*% X1)
  Amat <- cbind(rep(1, k), diag(k))
  bvec <- c(1, rep(0, k))
  sol <- solve.QP(Dmat, dvec, Amat, bvec, meq = 1)
  w <- pmax(sol$solution, 0)
  w <- w / sum(w)
  names(w) <- donors
  full <- data |>
    filter(year %in% c(pre_years, post_years)) |>
    select(cc, year, firm_share) |>
    pivot_wider(names_from = cc, values_from = firm_share) |>
    arrange(year)
  synth <- as.numeric(as.matrix(full[, donors]) %*% w)
  actual <- full[[treated]]
  gap <- actual - synth
  pre_idx <- full$year %in% pre_years
  post_idx <- full$year %in% post_years
  list(
    weights = w,
    series = tibble(year = full$year, actual = actual, synthetic = synth, gap = gap),
    pre_rmspe = sqrt(mean(gap[pre_idx]^2)),
    post_rmspe = sqrt(mean(gap[post_idx]^2)),
    post_gap = mean(gap[post_idx])
  )
}

pre_years <- year_min:(event_year - 1L)
post_years <- event_year:year_max
synth_sa <- synth_fit(panel, "ZA", comparators, pre_years, post_years)
synth_placebos <- map_dfr(comparators, function(unit) {
  fit <- synth_fit(panel, unit, setdiff(countries, unit), pre_years, post_years)
  tibble(
    treated = unit, post_gap = fit$post_gap, pre_rmspe = fit$pre_rmspe,
    post_rmspe = fit$post_rmspe, ratio = fit$post_rmspe / fit$pre_rmspe
  )
})
synth_all <- bind_rows(
  tibble(
    treated = "ZA", post_gap = synth_sa$post_gap, pre_rmspe = synth_sa$pre_rmspe,
    post_rmspe = synth_sa$post_rmspe, ratio = synth_sa$post_rmspe / synth_sa$pre_rmspe
  ),
  synth_placebos
)
synth_gap_rank <- sum(abs(synth_all$post_gap) >= abs(synth_sa$post_gap))
synth_ratio_rank <- sum(synth_all$ratio >= synth_all$ratio[synth_all$treated == "ZA"])
synth_top_weights <- sort(synth_sa$weights, decreasing = TRUE)[1:5]
pp <- function(x) 100 * x
results <- tibble(
  estimator = c(
    "Two-way fixed effects, SA x post-2016",
    "Event study, mean 2020-24 vs 2015",
    "Synthetic control, mean post-2016 gap",
    "Placebo in time, SA x post-2012 on 2008-15"
  ),
  estimate_pp = pp(c(did_main$estimate, es_endpoint, synth_sa$post_gap, placebo_time$estimate)),
  ri_rank = c(did_main$ri_rank, es_endpoint_ri$ri_rank, synth_gap_rank, placebo_time$ri_rank),
  ri_n = c(26L, 26L, 26L, 26L),
  ri_p = c(did_main$ri_p, es_endpoint_ri$ri_p, synth_gap_rank / 26, placebo_time$ri_p),
  placebo_sd_pp = pp(c(
    did_main$placebo_sd, es_endpoint_ri$placebo_sd,
    sd(synth_placebos$post_gap), placebo_time$placebo_sd
  ))
)
tex_rows <- results |>
  mutate(
    estimate_pp = sprintf("%.2f", estimate_pp),
    rank = sprintf("%d of %d", ri_rank, ri_n),
    ri_p = sprintf("%.2f", ri_p),
    placebo_sd_pp = sprintf("%.2f", placebo_sd_pp)
  ) |>
  select(
    Estimator = estimator, `Estimate (pp)` = estimate_pp,
    `Placebo rank` = rank, `Tail fraction` = ri_p, `Placebo SD (pp)` = placebo_sd_pp
  )
write_csv(results, "build/S42.csv")
write_csv(es_sa, "build/event.csv")
write_csv(synth_sa$series, "build/synthetic.csv")
render_rows("legacy_firm_event.tex", tex_rows)
