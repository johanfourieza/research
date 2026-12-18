# S11 and S12. Raw confusion counts and weighted precision/recall use
# different denominators. Preserve round-specific sampling probabilities.
source("scripts/model.R", encoding = "UTF-8")
a <- load_frames()
val <- bind_rows(
  readc("data/fm_val_consensus.csv") |> mutate(round = 1L),
  readc("data/fm_val2_consensus.csv") |> select(-any_of(c("round", "w"))) |> mutate(round = 2L)
) |>
  select(rec_id, round, stratum, econ_status, jel_primary, method_primary, subfields, data_type) |>
  left_join(
    a$all_labels |> select(rec_id, cc, bin, w, in_scope, source,
      s_econ = econ_status, s_jel = jel_primary, s_method = method_primary, s_sub = subfields, s_data = data_type
    ),
    by = "rec_id", relationship = "one-to-one"
  ) |>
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
  all(val$source == "sol"), sum(val$stratum == "ZA") == 200
)
design <- val |> summarise(
  sample_n = n(), population = first(population),
  inverse_probability = first(ipw), in_portfolio_n = sum(portfolio_w > 0),
  correction_weight = sum(correction_w), .by = c(round, stratum)
)
write_tab(design, "A4_validation_design")
solval <- val |> transmute(
  econ_status = s_econ, jel_primary = s_jel,
  method_primary = s_method, subfields = s_sub, data_type = s_data
)
targets <- bind_rows(categories, tibble(family = "data", category = "macro_financial_union"))
core_s <- as.numeric(val$s_econ == "core")
core_t <- as.numeric(val$econ_status == "core")
delta_den <- core_t - core_s
delta_num <- sapply(seq_len(nrow(targets)), function(k) {
  fam <- targets$family[k]
  cat <- targets$category[k]
  t <- indicator(val, fam, cat)
  s <- indicator(solval, fam, cat)
  # No majority on the primary label means no observed numerator residual.
  known <- switch(fam,
    method = !is.na(val$method_primary),
    jel = !is.na(val$jel_primary),
    rep(TRUE, nrow(val))
  )
  ifelse(known, core_t * t - core_s * s, 0)
})
colnames(delta_num) <- paste(targets$family, targets$category, sep = ":")

# Binary confusion counts are unconditional on economics-core status; the
# numerator/denominator correction below explicitly incorporates core status.
accuracy_targets <- targets |> filter((family == "method" & category %in%
  c("causal_design", "ts_econometrics", "theory")) | (family == "data" & category %in%
  c("admin_microdata", "survey_microdata", "experimental")))
confusion <- pmap_dfr(accuracy_targets, function(family, category) {
  known <- if (family == "method") !is.na(val$method_primary) else rep(TRUE, nrow(val))
  tibble(
    stratum = val$stratum, known = known, consensus = indicator(val, family, category),
    sol = indicator(solval, family, category), ipw = val$ipw,
    portfolio_ipw = val$correction_w
  ) |>
    filter(known) |>
    summarise(
      n = n(), weighted_n = sum(ipw), portfolio_weighted_n = sum(portfolio_ipw),
      .by = c(stratum, consensus, sol)
    ) |>
    complete(
      stratum = c("ZA", "other"), consensus = c(FALSE, TRUE), sol = c(FALSE, TRUE),
      fill = list(n = 0, weighted_n = 0, portfolio_weighted_n = 0)
    ) |>
    mutate(family = family, category = category, .before = 1)
})
accuracy <- confusion |> summarise(
  tp = sum(n[consensus & sol]), fp = sum(n[!consensus & sol]),
  fn = sum(n[consensus & !sol]), tn = sum(n[!consensus & !sol]),
  precision = tp / (tp + fp), recall = tp / (tp + fn),
  weighted_precision = sum(weighted_n[consensus & sol]) / sum(weighted_n[sol]),
  weighted_recall = sum(weighted_n[consensus & sol]) / sum(weighted_n[consensus]),
  portfolio_precision = sum(portfolio_weighted_n[consensus & sol]) / sum(portfolio_weighted_n[sol]),
  portfolio_recall = sum(portfolio_weighted_n[consensus & sol]) / sum(portfolio_weighted_n[consensus]),
  .by = c(family, category, stratum)
)
write_tab(confusion, "A4_confusion_counts")
write_tab(accuracy, "A4_precision_recall")
method_matrix <- val |>
  filter(!is.na(method_primary)) |>
  mutate(consensus = method_primary, sol = s_method) |>
  summarise(
    n = n(), weighted_n = sum(ipw), portfolio_weighted_n = sum(correction_w),
    .by = c(stratum, consensus, sol)
  )
write_tab(method_matrix, "A4_method_confusion_matrix")
