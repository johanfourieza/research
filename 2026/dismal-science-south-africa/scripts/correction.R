# S13 and S26. Estimate a pooled correction for the peer prediction.
# Use the same validation design for both sides of the comparison.
source("scripts/model.R", encoding = "UTF-8")
a <- load_frames()
B <- 999L
seed <- 7405L
targets <- categories
headline_keys <- read_csv("data/headline.csv",
  show_col_types = FALSE
) |> select(family, category)
val <- bind_rows(
  readc("data/fm_val_consensus.csv") |> mutate(round = 1L),
  readc("data/fm_val2_consensus.csv") |>
    select(-any_of(c("round", "w"))) |> mutate(round = 2L)
) |>
  select(rec_id, round, stratum, econ_status, jel_primary, method_primary, subfields, data_type) |>
  left_join(a$all_labels |> select(rec_id, cc, bin, w, in_scope, source,
    s_econ = econ_status, s_jel = jel_primary, s_method = method_primary,
    s_sub = subfields, s_data = data_type
  ), by = "rec_id", relationship = "one-to-one") |>
  mutate(
    population = case_when(
      round == 1L & stratum == "ZA" ~ 1766,
      round == 1L ~ 18234, stratum == "ZA" ~ 10751, TRUE ~ 108540
    ),
    sample_n = if_else(stratum == "ZA", 100, 200), ipw = population / sample_n,
    portfolio_w = if_else(in_scope, w, 0), correction_w = ipw * portfolio_w
  )
stopifnot(
  nrow(val) == 600, !anyNA(val$s_econ), !anyNA(val$correction_w),
  all(val$source == "sol"), sum(val$stratum == "ZA") == 200,
  all((val$stratum == "ZA") == (val$cc == "ZA"))
)
design <- val |> summarise(
  sample_n = n(), population = first(population),
  inverse_probability = first(ipw), in_portfolio_n = sum(portfolio_w > 0),
  .by = c(round, stratum)
)
write_tab(design, "A4b_validation_design")
solval <- val |> transmute(
  econ_status = s_econ, jel_primary = s_jel,
  method_primary = s_method, subfields = s_sub, data_type = s_data
)
core_s <- as.numeric(val$s_econ == "core")
core_t <- as.numeric(val$econ_status == "core")
delta_den <- core_t - core_s
delta_num <- sapply(seq_len(nrow(targets)), function(k) {
  fam <- targets$family[k]
  cat <- targets$category[k]
  known <- switch(fam,
    method = !is.na(val$method_primary),
    jel = !is.na(val$jel_primary),
    rep(TRUE, nrow(val))
  )
  # Numerator residual = validated joint membership minus model joint
  # membership. With no majority primary label the original analysis
  # sets this residual to zero but still adjusts the core denominator.
  ifelse(known, core_t * indicator(val, fam, cat) -
    core_s * indicator(solval, fam, cat), 0)
})
zs <- filter(za, econ_status == "core")
cs <- filter(comp, econ_status == "core")
zden <- sum(zs$w)
pden <- sum(cs$w)
znum <- vapply(seq_len(nrow(targets)), function(k) {
  sum(zs$w * indicator(zs, targets$family[k], targets$category[k]))
}, numeric(1))
pnum <- vapply(seq_len(nrow(targets)), function(k) {
  sum(cs$w * indicator(cs, targets$family[k], targets$category[k]))
}, numeric(1))
zshare <- znum / zden
pshare <- pnum / pden
pooled <- function(vm) {
  zw <- val$correction_w * vm * (val$stratum == "ZA")
  pw <- val$correction_w * vm * (val$stratum == "other")
  # Start with the model totals, then add inverse-probability-weighted
  # validation residuals. vm is the draw multiplicity, one at the point
  # estimate. This ratio estimator can fall outside the unit interval.
  zd <- zden + sum(zw * delta_den)
  pd <- pden + sum(pw * delta_den)
  zn <- znum + as.vector(crossprod(zw, delta_num))
  pn <- pnum + as.vector(crossprod(pw, delta_num))
  if (zd <= 0 || pd <= 0) stop("Nonpositive pooled corrected denominator")
  list(
    sa = zn / zd, peer = pn / pd, multiplier = (pn / pd) / pshare,
    sa_num = zn, peer_num = pn, sa_den = zd, peer_den = pd
  )
}
pt <- pooled(rep(1, nrow(val)))

# Fit the same equal-country-bin fractional logit as A1, with A1's fixed SA
# period weights. Pool correction totals across ALL peers, including any
# country-period lacking regression covariates.
md <- cs |>
  summarise(den = sum(w), .by = c(cc, bin)) |>
  left_join(cov, by = c("cc", "bin")) |>
  filter(is.finite(log_gdp_pc), is.finite(log_population)) |>
  arrange(cc, bin) |>
  mutate(bin = factor(bin, levels = bin_levels))
zf <- zs |>
  summarise(bin_weight = sum(w), .by = bin) |>
  left_join(filter(cov, cc == "ZA") |> select(-cc), by = "bin") |>
  arrange(bin) |>
  mutate(bin = factor(bin, levels = bin_levels))
X <- model.matrix(~ log_gdp_pc + log_population + bin, md)
XZ <- model.matrix(~ log_gdp_pc + log_population + bin, zf)
stopifnot(nrow(XZ) == nrow(zf), identical(colnames(X), colnames(XZ)), qr(X)$rank == ncol(X))
cell <- match(paste(cs$cc, cs$bin), paste(md$cc, md$bin))
cell_num <- sapply(seq_len(nrow(targets)), function(k) {
  result <- numeric(nrow(md))
  keep <- !is.na(cell)
  rr <- rowsum(cs$w[keep] * indicator(cs, targets$family[k], targets$category[k])[keep],
    cell[keep],
    reorder = FALSE
  )
  # rowsum labels the totals by cell index. Put them back in design
  # matrix order, leaving cells with no category occurrences at zero.
  result[as.integer(rownames(rr))] <- rr[, 1]
  result
})
y <- cell_num / md$den
modelled <- colSums(cell_num > 0) >= 10
predict_refit <- function(k, cluster_m) {
  if (!modelled[k]) {
    return(NA_real_)
  }
  keep <- cluster_m > 0
  # Each country-period gets one vote at the point estimate. Its
  # bootstrap weight counts how often its country was drawn. Failed
  # refits drop out of the interval and reduce bootstrap_valid.
  fit <- tryCatch(suppressWarnings(glm.fit(X[keep, , drop = FALSE], y[keep, k],
    weights = cluster_m[keep], family = binomial()
  )), error = function(e) NULL)
  if (is.null(fit) || !isTRUE(fit$converged) || any(!is.finite(fit$coefficients))) {
    return(NA_real_)
  }
  sum(zf$bin_weight * plogis(as.vector(XZ %*% fit$coefficients))) / sum(zf$bin_weight)
}
prediction <- vapply(seq_len(nrow(targets)), predict_refit, numeric(1),
  cluster_m = rep(1, nrow(md))
)
base <- read_csv(file.path(OUT, "A1_fm_residuals.csv"), show_col_types = FALSE)
point <- targets |>
  mutate(
    sa_sol_share = zshare, peer_sol_share = pshare,
    sa_corrected_share = pt$sa, peer_corrected_share = pt$peer,
    peer_multiplier = pt$multiplier, prediction_refit = prediction,
    sa_sol_num = znum, sa_sol_den = zden, peer_sol_num = pnum, peer_sol_den = pden,
    sa_corrected_num = pt$sa_num, sa_corrected_den = pt$sa_den,
    peer_corrected_num = pt$peer_num, peer_corrected_den = pt$peer_den
  ) |>
  left_join(base |> select(family, category,
    prediction_a1 = predicted_sa_share,
    sa_a1 = observed_sa_share, peer_a1 = world_share
  ), by = c("family", "category")) |>
  mutate(
    corrected_prediction = prediction_a1 * peer_multiplier,
    corrected_gap = sa_corrected_share - corrected_prediction,
    uncorrected_gap = sa_sol_share - prediction_a1,
    za_net_error = sa_corrected_share - sa_sol_share,
    other_net_error = peer_corrected_share - peer_sol_share,
    error_difference = za_net_error - other_net_error
  )
stopifnot(
  max(abs(point$prediction_refit - point$prediction_a1), na.rm = TRUE) < 1e-10,
  max(abs(point$sa_sol_share - point$sa_a1)) < 1e-12,
  max(abs(point$peer_sol_share - point$peer_a1)) < 1e-12
)

# Independent resampling of the four validation samples and comparator
# country clusters. Country multiplicities enter the prediction refit; the
# pooled validation correction targets the fixed A1 publication portfolio.
# Error-rate equality uses the same validation draws and fixed portfolios.
groups <- split(seq_len(nrow(val)), interaction(val$round, val$stratum, drop = TRUE))
countries <- sort(unique(md$cc))
set.seed(seed)
validation_draws <- matrix(0L, nrow(val), B)
country_draws <- matrix(0L, length(countries), B)
for (b in seq_len(B)) {
  validation_draws[, b] <- tabulate(unlist(lapply(
    groups,
    function(ix) sample(ix, length(ix), replace = TRUE)
  )), nbins = nrow(val))
  country_draws[, b] <- tabulate(sample(seq_along(countries), length(countries),
    replace = TRUE
  ), nbins = length(countries))
}
sampling_ok <- all(vapply(groups, function(ix) {
  all(colSums(validation_draws[ix, , drop = FALSE]) == length(ix))
}, logical(1))) &&
  all(colSums(country_draws) == length(countries))
stopifnot(sampling_ok)
boot <- vector("list", B)
for (b in seq_len(B)) {
  if (b %% 50L == 0L) message("A4b bootstrap ", b, "/", B)
  pb <- pooled(validation_draws[, b])
  cm <- country_draws[match(md$cc, countries), b]
  pred <- vapply(seq_len(nrow(targets)), predict_refit, numeric(1), cluster_m = cm)
  boot[[b]] <- targets |> mutate(
    draw = b, sa = pb$sa,
    peer = pb$peer, multiplier = pb$multiplier, uncorrected_prediction = pred,
    prediction = pred * pb$multiplier, gap = pb$sa - prediction,
    za_net_error = pb$sa - zshare, other_net_error = pb$peer - pshare,
    error_difference = za_net_error - other_net_error,
    sa_den = pb$sa_den, peer_den = pb$peer_den, .before = 1
  )
}
boot <- bind_rows(boot)
write_tab(boot, "A4b_joint_bootstrap_draws")
q <- function(x, p) {
  if (any(is.finite(x))) {
    unname(quantile(x[is.finite(x)], p))
  } else {
    NA_real_
  }
}
intervals <- boot |> summarise(
  bootstrap_valid = sum(is.finite(gap)),
  gap_low = q(gap, .025), gap_high = q(gap, .975),
  sa_low = q(sa, .025), sa_high = q(sa, .975),
  prediction_low = q(prediction, .025), prediction_high = q(prediction, .975),
  .by = c(family, category)
)
result <- point |>
  left_join(intervals, by = c("family", "category")) |>
  mutate(
    same_sign = sign(corrected_gap) == sign(uncorrected_gap),
    interval_excludes_zero = gap_low > 0 | gap_high < 0,
    survives = same_sign & interval_excludes_zero,
    headline = paste(family, category) %in% paste(headline_keys$family, headline_keys$category),
    sa_outside_unit_interval = sa_corrected_share < 0 | sa_corrected_share > 1,
    prediction_outside_unit_interval = corrected_prediction < 0 | corrected_prediction > 1
  )
write_tab(result, "A4b_pooled_correction")
error_ci <- boot |> summarise(
  bootstrap_valid = sum(is.finite(error_difference)),
  za_low = q(za_net_error, .025), za_high = q(za_net_error, .975),
  other_low = q(other_net_error, .025), other_high = q(other_net_error, .975),
  difference_low = q(error_difference, .025), difference_high = q(error_difference, .975),
  .by = c(family, category)
)
equality <- point |>
  select(family, category, za_net_error, other_net_error, error_difference) |>
  left_join(error_ci, by = c("family", "category")) |>
  mutate(
    reject_equal_95 = difference_low > 0 | difference_high < 0,
    headline = paste(family, category) %in% paste(headline_keys$family, headline_keys$category)
  )
write_tab(equality, "A4b_error_equality")
