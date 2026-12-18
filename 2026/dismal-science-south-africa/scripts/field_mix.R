# S23. Reweight within-field peer rates to the SA distribution of JEL codes.
# The symmetric Kitagawa decomposition is a separate comparison.
source("scripts/model.R", encoding = "UTF-8")
load_frames()
targets <- tibble(
  family = c(rep("method", 4), rep("data", 4)),
  category = c(
    "ts_econometrics", "causal_design", "theory", "descriptive_stats",
    "admin_microdata", "survey_microdata", "experimental", "macro_financial_union"
  )
)
z <- filter(za, econ_status == "core")
c <- filter(comp, econ_status == "core")
stopifnot(!anyNA(z$jel_primary), !anyNA(c$jel_primary))
mix <- bind_rows(mutate(z, group = "ZA"), mutate(c, group = "comparators")) |>
  summarise(n = n(), weight = sum(w), .by = c(group, jel_primary)) |>
  group_by(group) |>
  mutate(share = weight / sum(weight)) |>
  ungroup()
write_tab(mix, "A2_jel_mix")
within <- pmap_dfr(targets, function(family, category) {
  z$y <- indicator(z, family, category)
  c$y <- indicator(c, family, category)
  bind_rows(mutate(z, group = "ZA"), mutate(c, group = "comparators")) |>
    summarise(
      n = n(), category_n = sum(y), den = sum(w), num = sum(w * y),
      .by = c(group, jel_primary)
    ) |>
    mutate(share = num / den, family = family, category = category, .before = 1)
})
wide <- within |>
  select(family, category, jel_primary, group, n, den, share) |>
  pivot_wider(names_from = group, values_from = c(n, den, share), values_fill = list(n = 0, den = 0)) |>
  group_by(family, category) |>
  mutate(s_za = den_ZA / sum(den_ZA), s_comp = den_comparators / sum(den_comparators)) |>
  ungroup()
# Zero SA mass (JEL Y): its conditional rate is unidentified. Set it to the peer
# rate, assigning its total gap contribution to composition. This preserves the
# exact decomposition; the imputed rate never changes observed/standardised shares.
wide <- wide |> mutate(
  empty_za_field = den_ZA == 0, empty_peer_field = den_comparators == 0,
  share_ZA = if_else(empty_za_field, share_comparators, share_ZA)
)
stopifnot(!any(wide$empty_peer_field & wide$s_za > 0), !anyNA(wide$share_ZA), !anyNA(wide$share_comparators))
wide <- wide |> mutate(
  between_contribution = (s_za - s_comp) * (share_ZA + share_comparators) / 2,
  within_contribution = (s_za + s_comp) * (share_ZA - share_comparators) / 2,
  within_field_gap_pp = 100 * (share_ZA - share_comparators)
)
decomp <- wide |>
  summarise(
    observed_sa = sum(s_za * share_ZA),
    pooled_comparators = sum(s_comp * share_comparators),
    comparator_at_sa_mix = sum(s_za * share_comparators),
    kitagawa_between = sum(between_contribution), kitagawa_within = sum(within_contribution),
    .by = c(family, category)
  ) |>
  mutate(
    gap = observed_sa - pooled_comparators,
    standardised_gap = observed_sa - comparator_at_sa_mix,
    standardised_gap_fraction = standardised_gap / gap,
    kitagawa_within_fraction = kitagawa_within / gap,
    identity_error = gap - kitagawa_between - kitagawa_within
  )
stopifnot(max(abs(decomp$identity_error)) < 1e-12)
write_tab(decomp, "A2_field_mix_decomposition")
write_tab(wide, "A2_within_field_all")
selected <- wide |> filter(jel_primary %in% c("J", "O", "E", "G", "H", "I"))
write_tab(selected, "A2_within_field_selected")
report <- decomp |> transmute(category,
  sa_pct = 100 * observed_sa,
  pooled_peer_pct = 100 * pooled_comparators, peer_at_sa_mix_pct = 100 * comparator_at_sa_mix,
  observed_gap_pp = 100 * gap, standardised_gap_pp = 100 * standardised_gap,
  between_pp = 100 * kitagawa_between, within_pp = 100 * kitagawa_within
)
write_tab(report, "A2_field_mix_summary")
