# Table S13. Build one indicator at a time. Subfields and data sources may overlap.
suppressPackageStartupMessages(library(tidyverse))
B <- 999L
SEED <- 73L
OUT <- "build/estimates"
dir.create(OUT, recursive = TRUE, showWarnings = FALSE)
JEL <- strsplit("ABCDEFGHIJKLMNOPQRYZ", "")[[1]]
SUBFIELDS <- c(
  "urban_spatial", "crime_conflict", "io_competition", "behavioural_experimental",
  "political_economy_public_choice", "theory_mathematical", "econometric_methods",
  "energy", "environment_climate", "agriculture_land", "health", "education",
  "poverty_inequality_transfers", "labour_markets", "migration", "firms_productivity",
  "trade", "monetary_central_bank", "fiscal_tax", "financial_markets_assetpricing",
  "banking_credit", "economic_history", "race_affirmative_action", "gender_demography"
)
METHODS <- c(
  "causal_design", "structural_quant", "theory", "ts_econometrics",
  "cs_panel_regression", "prediction_ml", "methods_development",
  "descriptive_stats", "qualitative_interpretive", "review_other"
)
DATA <- c(
  "admin_microdata", "survey_microdata", "experimental", "financial_market_series",
  "macro_aggregate_series", "cross_country_panel", "geospatial_remote_sensing",
  "text_archival", "qualitative_fieldwork", "none"
)

five_year_bin <- function(year) {
  lower <- 1990L + 5L * floor((as.integer(year) - 1990L) / 5L)
  upper <- if_else(lower == 2025L, 2025L, lower + 4L)
  paste0(lower, "-", upper)
}
has <- function(x, v) str_detect(coalesce(x, ""), paste0("(^|;)", v, "($|;)"))


# ---- outcome indicators ----------------------------------------------------------------
# Crime is a small subfield; two candidate pairings (an article counts if it carries either flag).
COMPOSITES <- list(
  urban_spatial_crime = c("urban_spatial", "crime_conflict"),
  crime_political_economy = c("crime_conflict", "political_economy_public_choice")
)
has_any <- function(x, vs) reduce(map(vs, \(v) has(x, v)), `|`)
categories <- bind_rows(
  tibble(family = "method", category = METHODS),
  tibble(family = "jel", category = JEL),
  tibble(family = "subfield", category = SUBFIELDS),
  tibble(family = "composite", category = names(COMPOSITES)),
  tibble(family = "data", category = DATA)
)
indicator <- function(d, family, category) {
  switch(family,
    method = coalesce(d$method_primary == category, FALSE),
    jel = coalesce(d$jel_primary == category, FALSE),
    subfield = has(d$subfields, category),
    composite = has_any(d$subfields, COMPOSITES[[category]]),
    data = if (category == "macro_financial_union") {
      has_any(d$data_type, c("macro_aggregate_series", "financial_market_series"))
    } else {
      has(d$data_type, category)
    }
  )
}
in_sample <- function(econ, sample_def) {
  if (sample_def == "core") {
    coalesce(econ == "core", FALSE)
  } else {
    coalesce(econ %in% c("core", "adjacent"), FALSE)
  }
}

# ---- fractional logit --------------------------------------------------------------------
fit_flogit <- function(d, wts = NULL) {
  fit <- suppressWarnings(glm(observed_share ~ log_gdp_pc + log_population + bin,
    family = binomial(link = "logit"), data = d, weights = wts
  ))
  if (!isTRUE(fit$converged) || any(!is.finite(coef(fit)))) stop("no convergence")
  fit
}
# Sum score contributions within each peer country before forming the
# sandwich variance. The paper's plotted intervals use the bootstrap below.
cluster_vcov <- function(fit, cluster) {
  x <- model.matrix(fit)
  mu <- fitted(fit)
  y <- model.response(model.frame(fit))
  bread <- solve(crossprod(x, x * as.numeric(mu * (1 - mu))))
  cs <- rowsum(x * as.numeric(y - mu), cluster, reorder = FALSE)
  g <- nrow(cs)
  n <- nrow(x)
  k <- ncol(x)
  g / (g - 1) * (n - 1) / (n - k) * bread %*% crossprod(cs) %*% bread
}
# Hold the distribution of South African output over time fixed while
# evaluating the peer fit at South African income and population.
avg_pred <- function(fit, frame, V = NULL) {
  frame <- mutate(frame, bin = factor(bin, levels = fit$xlevels$bin))
  x <- model.matrix(delete.response(terms(fit)), frame)[, names(coef(fit)), drop = FALSE]
  mu <- plogis(as.numeric(x %*% coef(fit)))
  wt <- frame$bin_weight / sum(frame$bin_weight)
  se <- if (is.null(V)) {
    NA_real_
  } else {
    gr <- colSums(x * as.numeric(wt * mu * (1 - mu)))
    sqrt(as.numeric(t(gr) %*% V %*% gr))
  }
  c(est = sum(wt * mu), se = se)
}

run_sample <- function(sample_def, bootstrap) {
  zs <- za |> filter(in_sample(econ_status, sample_def))
  cs <- comp |> filter(in_sample(econ_status, sample_def))
  frame <- zs |>
    summarise(bin_weight = sum(w), .by = bin) |>
    left_join(filter(cov, cc == "ZA") |> select(-cc), by = "bin")
  stopifnot(all(is.finite(frame$log_gdp_pc)), all(is.finite(frame$log_population)))
  countries <- sort(unique(cs$cc))
  if (bootstrap) {
    set.seed(SEED)
    # Use the same set of resampled countries across categories. Each
    # country brings its entire time series into a draw.
    draws <- replicate(B, table(factor(sample(countries, replace = TRUE), levels = countries)))
  }
  rows <- list()
  coefs <- list()
  for (r in seq_len(nrow(categories))) {
    fam <- categories$family[r]
    cat_ <- categories$category[r]
    message(sample_def, " ", fam, ": ", cat_)
    cs$y <- indicator(cs, fam, cat_)
    md <- cs |>
      summarise(observed_share = sum(w * y) / sum(w), .by = c(cc, bin)) |>
      left_join(cov, by = c("cc", "bin")) |>
      filter(is.finite(log_gdp_pc), is.finite(log_population)) |>
      mutate(bin = factor(bin, levels = bin_levels)) |>
      arrange(cc, bin)
    obs <- sum(zs$w * indicator(zs, fam, cat_)) / sum(zs$w)
    world <- sum(cs$w * cs$y) / sum(cs$w)
    out <- tibble(
      sample = sample_def, family = fam, category = cat_, observed_sa_share = obs,
      world_share = world, sa_weighted_n = sum(zs$w * indicator(zs, fam, cat_)),
      sa_raw_n = sum(indicator(zs, fam, cat_)), predicted_sa_share = NA_real_,
      prediction_robust_se = NA_real_, ci_low = NA_real_, ci_high = NA_real_,
      model_note = ""
    )
    if (sum(md$observed_share > 0) < 10) {
      out$model_note <- "fewer than 10 comparator cells with a positive share; not modelled"
      rows[[r]] <- out
      next
    }
    fit <- tryCatch(fit_flogit(md), error = function(e) NULL)
    if (is.null(fit)) {
      out$model_note <- "fit did not converge"
      rows[[r]] <- out
      next
    }
    V <- cluster_vcov(fit, md$cc)
    p <- avg_pred(fit, frame, V)
    out$predicted_sa_share <- p[["est"]]
    out$prediction_robust_se <- p[["se"]]
    coefs[[r]] <- tibble(
      sample = sample_def, family = fam, category = cat_,
      term = names(coef(fit)), estimate = unname(coef(fit)),
      robust_se = sqrt(diag(V))[names(coef(fit))]
    )
    if (bootstrap) {
      reps <- apply(draws, 2, function(m) {
        cw <- unname(m[md$cc])
        keep <- cw > 0
        f <- tryCatch(fit_flogit(md[keep, ], cw[keep]), error = function(e) NULL)
        if (is.null(f)) NA_real_ else tryCatch(avg_pred(f, frame)[["est"]], error = function(e) NA_real_)
      })
      lr <- log2(obs / reps[is.finite(reps)])
      out$ci_low <- quantile(lr, 0.025, names = FALSE)
      out$ci_high <- quantile(lr, 0.975, names = FALSE)
      out$model_note <- sprintf("%d/%d bootstrap fits", sum(is.finite(reps)), B)
    }
    rows[[r]] <- out
  }
  list(
    res = bind_rows(rows) |> mutate(log2_ratio = log2(observed_sa_share / predicted_sa_share)),
    coefs = bind_rows(coefs)
  )
}


readc <- function(path) read_csv(path, col_types = cols(.default = "c"), progress = FALSE)
write_tab <- function(d, name) write_csv(d, file.path(OUT, paste0(name, ".csv")))
md_table <- function(d, digits = 4) {
  d <- d |> mutate(across(where(is.numeric), ~ format(round(.x, digits), trim = TRUE, scientific = FALSE)))
  c(
    paste0("| ", paste(names(d), collapse = " | "), " |"),
    paste0("|", strrep("---|", ncol(d))),
    apply(d, 1, function(r) paste0("| ", paste(r, collapse = " | "), " |")), ""
  )
}
load_frames <- function() {
  # A country can appear on the same paper as another peer. Keep one record
  # per country and article, preserving the original sampling order for inference.
  all <- read_csv("data/portfolio.csv.gz", show_col_types = FALSE)
  stopifnot(nrow(all) == 139491, !anyDuplicated(all$rec_id))
  main <- filter(all, in_scope, w > 0)
  za <<- filter(main, cc == "ZA")
  comp <<- filter(main, cc != "ZA")
  a <- list(za = za, comp = comp, all_labels = all)
  bin_levels <<- sort(unique(all$bin))
  covariates <- read_csv("data/wdi.csv", show_col_types = FALSE) |>
    transmute(
      cc = str_to_upper(cc), bin = five_year_bin(year),
      gdp = as.numeric(gdp_pc_ppp_constant), pop = as.numeric(population)
    ) |>
    summarise(
      log_gdp_pc = log(mean(gdp[is.finite(gdp)])),
      log_population = log(mean(pop[is.finite(pop)])), .by = c(cc, bin)
    )
  assign("cov", covariates, envir = .GlobalEnv)
  invisible(a)
}
