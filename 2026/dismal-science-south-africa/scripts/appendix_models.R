body_save <- function(name, d, headers = names(d), spec = paste0("l", strrep("r", ncol(d) - 1))) writeLines(body_table(d, headers, spec), file.path(APP, name))
check_table <- function(file, caption, d, note, spec = paste0("l", strrep("r", ncol(d) - 1)), label = sub("^tab_", "", sub(".tex", "", file, fixed = TRUE))) {
  save_table(file, caption, paste0("tab:", label), d, note = note, spec = spec, appendix = TRUE)
}

growth <- lookup("A6_growth.csv") |>
  filter(variant == "fixed_high_coverage") |>
  arrange(growth_rank, country)
gd <- growth |> transmute(Country = country, `2000--09` = f2(article_equivalents_base), `2015--24` = f2(article_equivalents_recent), Multiple = f2(growth_multiple), Rank = f0(growth_rank))
# Table S32
body_save("tab_growth.tex", gd)

inc <- lookup("A5_country_incidence.csv") |>
  filter(period == "2011-2020") |>
  select(cc, country, subset, weighted_articles, incidence_pct, rank) |>
  pivot_wider(names_from = subset, values_from = c(weighted_articles, incidence_pct, rank)) |>
  arrange(rank_all, country)
id <- inc |> transmute(Country = country, `Cited frac.` = f1(weighted_articles_all), `All (\\%)` = f1(incidence_pct_all), Rank = f0(rank_all), `Top decile (\\%)` = f1(incidence_pct_top10), `Rank TD` = f0(rank_top10), `Non-core (\\%)` = f1(incidence_pct_noncore), `Rank NC` = f0(rank_noncore))
# Table S29
body_save("tab_citing_sources.tex", id)

pr <- lookup("A4_precision_recall.csv") |> filter(category %in% c("causal_design", "ts_econometrics", "theory", "admin_microdata", "survey_microdata", "experimental"))
pd <- pr |> transmute(Category = esc(category), Stratum = if_else(stratum == "ZA", "SA", "Peers"), TP = f0(tp), FP = f0(fp), FN = f0(fn), TN = f0(tn), `Precision (\\%)` = pc(portfolio_precision), `Recall (\\%)` = pc(portfolio_recall))
# Table S11
body_save("tab_sol_agreement.tex", pd, spec = "llrrrrrr")

mat <- lookup("A4_method_confusion_matrix.csv") |>
  select(stratum, consensus, sol, n) |>
  pivot_wider(names_from = sol, values_from = n, values_fill = 0) |>
  arrange(stratum, consensus)
mat <- mat |> mutate(across(where(is.numeric), f0), across(where(is.character), esc))
# Table S12
body_save("tab_sol_method_matrix.tex", mat, headers = c("Stratum", "Consensus", paste0("(", seq_len(ncol(mat) - 2), ")")), spec = paste0("ll", strrep("r", ncol(mat) - 2)))
writeLines(c("# S12 method columns", "", paste(seq_len(ncol(mat) - 2), names(mat)[-(1:2)], sep = ". ")), file.path(APP, "S12_METHOD_COLUMNS.md"))

# Join observed shares to the joint bootstrap by both family and category.
fm <- lookup("A1_fm_residuals.csv") |> left_join(lookup("A4b_pooled_correction.csv") |> select(family, category, corrected_gap, gap_low, gap_high), by = c("family", "category"))
fd <- fm |> transmute(Category = paste0(esc(family), ": ", esc(category)), N = f0(sa_raw_n), SA = pc(observed_sa_share), Prediction = pc(predicted_sa_share), Log2 = f2(log2_ratio), `95 interval` = paste0("[", f2(ci_low), ", ", f2(ci_high), "]"), `Corrected gap (pp)` = f1(100 * corrected_gap), `Gap 95 interval` = if_else(is.na(gap_low), "--", paste0("[", f1(100 * gap_low), ", ", f1(100 * gap_high), "]")))
writeLines(rows(fd), file.path(APP, "tab_fm_residuals.tex"))

routes <- lookup("A12_foreign_PhD_routes.csv") |>
  filter(population == "undergraduate_or_school") |>
  arrange(desc(foreign_share))
route_data <- routes |> transmute(Country = country, Eligible = f0(authors), Known = f0(known), Foreign = f0(foreign), `Foreign (\\%)` = pc(foreign_share), `Bounds (\\%)` = paste0(pc(lower), "--", pc(upper)))
# Table S15
body_save("legacy_census_routes.tex", route_data)

ties <- lookup("A8_tie_summary.csv") |> arrange(group == "Four peers")
td <- ties |> transmute(Group = if_else(group == "SA", "South Africa", "Four peers, reweighted"), Slots = f0(slots), Authors = f0(authors), `Corpus (\\%)` = f1(corpus_pct), `Full history (\\%)` = f1(full_history_pct))
# Table S19
body_save("tab_network_countries.tex", td)
cells <- lookup("A8_tie_cells.csv") |>
  select(journal, period, group, slots, corpus_pct, full_history_pct, target_weight) |>
  pivot_wider(names_from = group, values_from = c(slots, corpus_pct, full_history_pct)) |>
  arrange(journal, period)
cd <- cells |> transmute(Journal = journal, Period = gsub("-", "--", period), `SA slots` = f0(slots_SA), `SA corpus` = f1(corpus_pct_SA), `SA full` = f1(full_history_pct_SA), `Peer slots` = f0(`slots_Four peers`), `Peer corpus` = f1(`corpus_pct_Four peers`), `Peer full` = f1(`full_history_pct_Four peers`), Weight = f2(target_weight))
# Table S20
body_save("tab_network_cells.tex", cd, spec = "llrrrrrrr")
writeLines(c(
  "\\begin{table}[htbp]", "\\centering", "\\footnotesize", "\\caption{Doctoral routes and prior co-authorship ties}\\label{tab:training_networks}",
  "\\resizebox{\\ifdim\\width>\\linewidth\\linewidth\\else\\width\\fi}{!}{%",
  "\\begin{threeparttable}", "\\emph{Panel A: School or undergraduate origin; at least 15 known doctorates}\\par",
  body_table(route_data[routes$known >= 15, ]), "\\medskip\\par", "\\emph{Panel B: Full-history ties in common-support cells}\\par", body_table(td),
  "\\begin{tablenotes}[para]", "\\item Bounds allocate unknown doctoral countries home or abroad. Full histories extend observed corpus collaborations. Both collaboration and partner top-five entry precede the counted article. Sources: A12 and A8 CSVs.",
  "\\end{tablenotes}", "\\end{threeparttable}}", "\\end{table}"
), file.path(APP, "tab_training_networks.tex"))
# Appendix robustness checks in publication order.
# S22. The population and retrieval counts precede classification.
# Recompute the last four stages directly from the coded records.
labels <- rd("data/portfolio.csv.gz")
stages <- list(
  labels, filter(labels, in_scope), filter(labels, in_scope, w > 0),
  filter(labels, in_scope, w > 0, econ_status == "core")
)
flow <- bind_rows(
  rd("data/retrieval.csv"),
  map_dfr(stages, function(d) tibble(ZA = sum(d$cc == "ZA"), comparators = sum(d$cc != "ZA")))
)
flow$step <- c("Field-20 article population", "Retrieved after comparator sampling", "With abstract", "Journal scope", "Positive first-affiliation weight", "Labelled core economics")
# Table S22
check_table(
  "tab_A1_sample_flow.tex", "National portfolio sample construction", flow |> transmute(Stage = step, SA = f0(ZA), Comparators = f0(comparators)),
  "Comparator samples are capped at 1,500 per country/five-year cell. Positive first-affiliation weights are required on both sides. Source: A1\\_sample\\_flow.csv."
)
mix <- lookup("A2_field_mix_summary.csv")
# Table S23
check_table(
  "tab_A2_field_mix.tex", "Field-mix standardisation and decomposition", mix |> transmute(Category = esc(category), `SA (\\%)` = f1(sa_pct), `Pooled (\\%)` = f1(pooled_peer_pct), `At SA mix (\\%)` = f1(peer_at_sa_mix_pct), `Gap (pp)` = f1(observed_gap_pp), `Std. gap (pp)` = f1(standardised_gap_pp), `Between (pp)` = f1(between_pp), `Within (pp)` = f1(within_pp)),
  "Publication-weighted pooled peers. Standardisation and the symmetric Kitagawa within component are different quantities. Source: A2\\_field\\_mix\\_summary.csv."
)
ng <- lookup("A3_no_finance_residuals.csv") |> filter(category %in% c("ts_econometrics", "causal_design", "theory", "admin_microdata", "survey_microdata", "experimental", "education", "labour_markets", "firms_productivity", "urban_spatial_crime"))
# Table S24
check_table(
  "tab_A3_no_finance.tex", "Portfolio gaps excluding primary JEL G", ng |> transmute(Category = esc(category), `SA (\\%)` = pc(observed_sa_share), `Predicted (\\%)` = pc(predicted_sa_share), Log2 = f2(log2_ratio), `95\\% interval` = paste0("[", f2(ci_low), ", ", f2(ci_high), "]")),
  "Both portfolios exclude primary JEL G. The companion citation table compares identical labelled universes. Source: A3\\_no\\_finance\\_residuals.csv."
)
fin <- lookup("A3_citation_finance_exclusion.csv") |> filter(period == "2011-2020", cc %in% c("ZA", "CL"))
# Table S25
check_table("tab_A3_citations.tex", "Core-citation incidence within labelled all-field and non-finance articles", fin |> transmute(Country = country, Subset = if_else(subset == "labelled_all_fields", "Labelled all fields", "Labelled non-G"), Articles = f0(articles), `Weighted cited` = f1(weighted_articles), `Incidence (\\%)` = f1(incidence_pct), Rank = f0(rank)),
  "Only matched JEL labels enter either comparison; unmatched articles are never treated as non-finance. Period: 2011--20. Source: A3\\_citation\\_finance\\_exclusion.csv.",
  spec = "llrrrr"
)
v <- lookup("A4b_pooled_correction.csv") |>
  filter(headline) |>
  left_join(lookup("A4b_error_equality.csv") |> select(family, category, difference_low, difference_high, reject_equal_95), by = c("family", "category"))
# Table S26
check_table(
  "tab_A4b_validation.tex", "Two-sided classification correction and error-equality tests", v |> transmute(Category = esc(category), `Corrected SA (\\%)` = pc(sa_corrected_share), `Corrected pred. (\\%)` = pc(corrected_prediction), `Gap (pp)` = f1(100 * corrected_gap), `Gap 95\\%` = paste0("[", f1(100 * gap_low), ", ", f1(100 * gap_high), "]"), `Error difference 95\\%` = paste0("[", f1(100 * difference_low), ", ", f1(100 * difference_high), "]"), `Survives` = if_else(survives, "Yes", "No")),
  "Reference: three-model consensus. Joint stratified-validation and country-cluster bootstrap, 999 draws. Error-difference intervals are percentage points; none of these headline tests rejects equality. Consensus cannot detect shared model errors; pooled correction assumes proportionally similar errors across peers. Sources: A4b\\_pooled\\_correction.csv and A4b\\_error\\_equality.csv."
)
# Table S27
check_table(
  "tab_A5_citations.tex", "Core-citation incidence and locally selected subsets, 2011--20", id,
  "Weighted percentage of cited articles with at least one core-30 citation, using expansion times fractional affiliation weights. Top-decile and non-core subsets are selected locally; cited-article years define periods. Source: A5\\_country\\_incidence.csv."
)
c6 <- lookup("A6_counts_ranks.csv") |> filter(cc == "ZA", set %in% c("top5", "top30_headline"))
# Table S30
check_table("tab_A6_coverage.tex", "South African participation under coverage and ascertainment checks", c6 |> transmute(Set = esc(set), Variant = esc(variant), Articles = f0(articles), Fractional = f1(article_equivalents), `Count rank` = f0(rank_count), `Frac. rank` = f0(rank_fractional)),
  "No-adjudication disables both historical and R1 overlays; underlying metadata remain enriched. High coverage requires at least 90\\% resolved slots. Source: A6\\_counts\\_ranks.csv.",
  spec = "llrrrr"
)
# Table S31
check_table(
  "tab_A6_growth.tex", "Fixed-journal high-coverage growth, 2000--09 to 2015--24", gd,
  "The same 18 journals have at least 90\\% resolved affiliations in both windows. Growth is fractional output; zero-base multiples are undefined. Source: A6\\_growth.csv."
)
rep <- lookup("A7_repeat_counts.csv") |> filter(set == "top30_headline", cc == "ZA", identity_rule == "verified_identity")
if (nrow(rep) == 0) stop("Missing evidence-linked repeat rows")
# Table S33
check_table("tab_A7_repeat_authors.tex", "Repeat publication among South African headline-top-30 entrants", rep |> transmute(Window = esc(window), Scope = scope, Entrants = f0(entrants), `At least 2` = f0(ge2), `At least 3` = f0(ge3)),
  "Evidence-based identity links; ten-year windows count entry through entry+9, restricting entrants to complete follow-up. Domestic and anywhere output refer to the same journal set after entry. Source: A7\\_repeat\\_counts.csv.",
  spec = "llrrr"
)
draw <- lookup("A7_matched_summary.csv") |> filter(set == "top30_headline", identity_rule == "verified_identity", window != "all_observed")
# Table S34
check_table("tab_A7_matched_peers.tex", "Cohort-matched peer draws for repeat publication", draw |> transmute(Country = cn(cc), Scope = scope, Entrants = f0(entrants), Draws = f0(draws), `Three-paper 95\\%` = paste0(f0(ge3_lo), "--", f0(ge3_hi)), `SA three-paper` = f0(sa_ge3)),
  "Distinct-person draws matched to SA entry cohorts and follow-up. Peers without enough distinct entrants are not forced into these draws; see A7\\_cohort\\_bootstrap\\_summary.csv for the separate with-replacement sensitivity. Source: A7\\_matched\\_summary.csv.",
  spec = "llrrlr"
)
# Table S35
check_table(
  "tab_A8_prior_ties.tex", "Prior top-five ties from the corpus and full histories", td,
  "Same 12 journal-period cells; peer slots reweighted to SA. Full history is the union of downloaded histories and previously observed collaborations. Both events must predate the counted article. Sources: A8\\_tie\\_summary.csv and A8\\_slot\\_ties.csv."
)
own <- own_country()
stopifnot(nrow(own) == 6)
agreement <- lookup("A9_coder_agreement.csv") |> filter(target_cc == "ALL")
agreement_note <- paste(sprintf("%s: %s/%s (%s\\%%)", agreement$comparison, f0(agreement$agreed), f0(agreement$candidates), f1(agreement$agreement_pct)), collapse = "; ")
# Table S36
check_table(
  "tab_A9_own_country.tex", "Own-country authorship benchmark in the headline top 30, 1990--2025", own |> transmute(Country = target_country, Articles = f0(articles), `Domestic (\\%)` = pc(domestic_share), `Foreign (\\%)` = pc(foreign_share), `Unresolved (\\%)` = pc(unresolved_share)),
  paste0("Article-normalised first-affiliation shares; South Africa retains R1 labels. Comparator inclusion uses three-model majority decisions. Agreement on inclusion across all comparator candidates: ", agreement_note, ". Sources: A9\\_country\\_authorship\\_shares.csv and A9\\_coder\\_agreement.csv.")
)
d10 <- lookup("A10_development_variants.csv") |> filter(cc %in% c("ZA", "CL", "BR", "CO", "IN"))
# Table S37
check_table("tab_A10_development.tex", "Development specialisation with alternative journal definitions", d10 |> transmute(Country = country, Variant = esc(variant), Studies = f0(studies), `DE bounds` = paste0(f0(economics_lower), "--", f0(economics_upper)), `DS/DE bounds` = paste0(f2(ratio_lower), "--", f2(ratio_upper)), `DS rank` = f0(rank_studies), `DE rank range` = paste0(f0(rank_economics_best), "--", f0(rank_economics_worst))),
  "Ex-JAE drops JAE from studies. WBER replaces RDE in economics; ratio endpoints reverse denominator endpoints. Rank envelopes allow unresolved affiliations. Source: A10\\_development\\_variants.csv.",
  spec = "llrllrl"
)
# Substitute WBER for RDE, retaining the same study journals.
wb <- lookup("A10_development_variants.csv") |> filter(grepl("WBER", variant))
# Table S38
body_save("tab_wber_bounds.tex", wb |> transmute(Country = country, Studies = if_else(variant == "WBER_replaces_RDE", "With JAE", "Without JAE"), Articles = f0(studies), `DE lower` = f0(economics_lower), `DE upper` = f0(economics_upper), `Ratio lower` = f2(ratio_lower), `Ratio upper` = f2(ratio_upper), `Best rank` = f0(rank_economics_best), `Worst rank` = f0(rank_economics_worst)), spec = "llrrrrrrr")
ov <- lookup("A11_author_output_overlap.csv")
# Table S39
check_table(
  "tab_A11_author_overlap.tex", "Overlap between development-studies authors and economics publishing", ov |> transmute(Definition = esc(measure), `Matched authors` = f0(matched_authors), `Identified authors` = f0(identified_authors), `Author share (\\%)` = pc(author_share), `Fractional share (\\%)` = pc(fractional_share)),
  "Principal definition: national core-labelled economics portfolio OR existing economist classification. Unidentified slots remain in the output denominator. Source: A11\\_author\\_output\\_overlap.csv."
)
# Table S40
check_table(
  "tab_A12_doctoral_routes.tex", "Foreign doctorates among school- or undergraduate-origin census authors", route_data,
  "The same school=yes OR undergraduate=yes restriction applies in every country. Bounds assign unknown doctoral countries all home or all abroad. Census authors are followed wherever they work. Source: A12\\_foreign\\_PhD\\_routes.csv."
)
b13 <- lookup("A13_domestic_bounds_five_year.csv") |> filter(set == "top30_headline")
# Table S41
check_table(
  "tab_A13_domestic_bounds.tex", "Domestic-authorship bounds for research about South Africa", b13 |> transmute(Period = gsub("-", "--", period), Articles = f0(articles), `Observed (\\%)` = pc(domestic_share), `Upper bound (\\%)` = pc(domestic_upper)),
  "Lower bound is observed domestic share; upper assigns all unresolved slots to SA. The post-2010--14 fall is signed; the 2015--19 to 2020--24 rise is not. Source: A13\\_domestic\\_bounds\\_five\\_year.csv."
)
