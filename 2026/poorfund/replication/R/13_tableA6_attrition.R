# ============================================================================
# 13_tableA6_attrition.R -- appendix Table A6: from 213 linked households to
# the 55 in the before-and-after comparison (submitted Table 3, Panel D)
# ----------------------------------------------------------------------------
# Input (read only; not touched by the ledger rebuild):
#   output/data/v3/timing_rule_attrition_v3.csv (row_type == household: reason,
#   entry_in_census_gap, wealth_percentile_same_year, nearest_distance, in_55)
# Output: exhibits/tableA6_attrition.tex; values/values_tableA6.csv
# ============================================================================

source(file.path("replication", "R", "00_setup.R"))

f_att <- file.path(V3, "timing_rule_attrition_v3.csv")
hh <- rc(f_att) %>% filter(row_type == "household")
reasons <- hh %>% count(reason)
cnt <- function(pat) sum(reasons$n[str_detect(reasons$reason, pat)])
vals <- c(linked = nrow(hh), no_before = cnt("^no census before entry"), no_after = cnt("^no census after entry"),
          neither = cnt("before or after"), gap = sum(reasons$n[str_detect(reasons$reason, "six-year|other:")]),
          nocomp = cnt("comparison"), included = cnt("included"), census_gap = sum(hh$entry_in_census_gap))
stopifnot(vals[["linked"]] == 213, vals[["included"]] == 55,
          sum(vals[c("no_before", "no_after", "neither", "gap", "nocomp", "included")]) == 213)
labs_ <- c(linked = "Register-linked households", no_before = "\\quad no census before entry", no_after = "\\quad no census after entry",
           neither = "\\quad no census before or after", gap = "\\quad census more than six years from entry, or on different segments",
           nocomp = "\\quad no comparison households in the same census years", included = "In the comparison",
           census_gap = "Memo: first entry in the 1719--1749 census gap")
for (k in names(vals)) logv(paste0("A6.", k), vals[[k]], vals[[k]], "households", "", f_att, ifelse(k == "census_gap", "entry_in_census_gap", "reason (count)"))
w6 <- hh %>% filter(!is.na(wealth_percentile_same_year), nearest_distance <= 6) %>% group_by(in_55) %>%
  summarise(n = n(), med = median(wealth_percentile_same_year), mean = mean(wealth_percentile_same_year), .groups = "drop")
for (g in c(TRUE, FALSE)) logv(paste0("A6.percentile.", ifelse(g, "in55", "excluded")), sprintf("%s / %s (%d)", fmt1(w6$med[w6$in_55 == g]), fmt1(w6$mean[w6$in_55 == g]), w6$n[w6$in_55 == g]),
                               w6$med[w6$in_55 == g], "percentile median / mean (n)", "", f_att, "wealth_percentile_same_year (nearest_distance <= 6)")

# ---- rows and note numbers added 20 Nov 2026 (NUMBERS_MOVED.md: B12, B4, B6, B7, B9, B17) ----
b12 <- hh %>% group_by(in_55) %>% summarise(med = median(first_loan_year), tk = mean(as.logical(first_entry_takeover)), .groups = "drop")
stopifnot(rnd(b12$med[!b12$in_55]) == 1741, b12$med[b12$in_55] == 1770, rnd(100 * b12$tk[!b12$in_55]) == 16, rnd(100 * b12$tk[b12$in_55]) == 33)
c_b12y <- logv("A6.memo.first_loan_year", sprintf("%d / %d", as.integer(rnd(b12$med[b12$in_55])), as.integer(rnd(b12$med[!b12$in_55]))), sprintf("%.1f / %.1f", b12$med[b12$in_55], b12$med[!b12$in_55]),
               "median year of first loan: compared / excluded", "", f_att, "first_loan_year by in_55", "facts B12 (excluded median 1740.5)")
c_b12t <- logv("A6.memo.first_takeover", sprintf("%s / %s", pct0(b12$tk[b12$in_55]), pct0(b12$tk[!b12$in_55])), sprintf("%.3f / %.3f", b12$tk[b12$in_55], b12$tk[!b12$in_55]),
               "per cent of first entries that take over a debt: compared / excluded", "", f_att, "first_entry_takeover by in_55", "facts B12")
f_fp <- file.path(V3, "recipient_farm_profile_v3.csv"); f_fa <- file.path(VER1, "farm_profile_year_adjusted.csv"); f_gini <- file.path(V1, "selection_gini_v1.csv")
fp <- rc(f_fp) %>% filter(regime == "all observed census years", row_type == "holding")
hv <- function(g, v, col) fp[[col]][fp$group == g & fp$variable == v]
fa <- rc(f_fa); shp_rw <- fa$never_reweighted_to_recipient_years[fa$var == "sheep"]
gini <- rc(f_gini) %>% filter(variant == "all_households", metric == "gini")
gl <- c(rec = gini$value[gini$group == "recipient"], nev = gini$value[gini$group == "never_recipient"])
stopifnot(abs(rnd(100 * hv("213 linked households", "sheep", "share_holders"), 1) - 44.8) < 1e-6, abs(rnd(100 * hv("never verified recipient", "sheep", "share_holders"), 1) - 32.7) < 1e-6,
          abs(shp_rw - 35.6) < 0.05, hv("213 linked households", "vines", "median_among_holders") == 16000, hv("never verified recipient", "vines", "median_among_holders") == 30000,
          abs(rnd(gl[["rec"]], 2) - 0.62) < 1e-6, abs(rnd(gl[["nev"]], 2) - 0.78) < 1e-6)
c_sheep <- logv("A6.B.sheep", sprintf("%s / %s (%s)", pct1(hv("213 linked households", "sheep", "share_holders")), pct1(hv("never verified recipient", "sheep", "share_holders")), fmt1(shp_rw)),
                hv("213 linked households", "sheep", "share_holders"), "per cent of household-years: linked / never (reweighted)", "census years", f_fp, "share_holders (sheep); never_reweighted_to_recipient_years", "facts B4")
c_vines <- logv("A6.B.vines_median", sprintf("%s / %s", fmt0(hv("213 linked households", "vines", "median_among_holders")), fmt0(hv("never verified recipient", "vines", "median_among_holders"))),
                hv("213 linked households", "vines", "median_among_holders"), "vines, median among holders: linked / never", "census years", f_fp, "median_among_holders (vines)", "facts B6")
c_gini <- logv("A6.B.gini", sprintf("%s / %s", fmt2(gl[["rec"]]), fmt2(gl[["nev"]])), sprintf("%.4f / %.4f", gl[["rec"]], gl[["nev"]]), "Gini of recorded wealth: recipients / never-recipients",
               "pooled", f_gini, "gini (all_households)", "facts B7; 200 recipient households")
f_seed <- file.path(RESULTS, "panel_seed_summary_v0.csv")
seed <- rc(f_seed)
stopifnot(seed$tax_units == 125078, seed$tax_units_with_safe_seed == 119934, seed$tax_units_without_safe_seed == 5144, seed$distinct_safe_seed_clusters == 35582)
logv("A6.note.census_rows", "125,078; 119,934; 35,582; 5,144 (4,688 / 404 / 52)", seed$tax_units, "household-year rows; tied; segments; unmatched (no head's name / no match / ambiguous)",
     "census years", f_seed, "tax_units, tax_units_with_safe_seed, distinct_safe_seed_clusters, tax_units_without_safe_seed", "facts B9, B17 (breakdown from R6 scripts/census_5144.R)")

tex <- c(
  "\\begin{table}[htbp]", "\\centering",
  "\\caption*{Table A6. From 213 linked households to the 55 in the before-and-after comparison}",
  "\\label{tab:attrition}", "\\small",
  "\\begin{tabular}{@{}>{\\raggedright\\arraybackslash}p{0.66\\textwidth}r@{}}", "\\toprule", "& Households \\\\", "\\midrule",
  sapply(names(vals), function(k) row(labs_[[k]], vals[[k]])),
  "\\midrule",
  row("Wealth percentile, census within six years: median / mean (n), compared",
      sprintf("%s / %s (%d)", fmt1(w6$med[w6$in_55]), fmt1(w6$mean[w6$in_55]), w6$n[w6$in_55])),
  row("\\quad excluded", sprintf("%s / %s (%d)", fmt1(w6$med[!w6$in_55]), fmt1(w6$mean[!w6$in_55]), w6$n[!w6$in_55])),
  row("Median year of first loan: compared (55) / excluded (158)", c_b12y),
  row("First entry takes over a debt, \\%: compared / excluded", c_b12t),
  "\\midrule",
  "\\multicolumn{2}{@{}l}{\\textit{Further comparisons with never-recipients (Table 3)}} \\\\",
  row("Holding sheep, \\% of household-years: linked / never-recipients (reweighted)", c_sheep),
  row("Vines among vine-holders, median: linked / never-recipients", c_vines),
  row("Gini of recorded wealth: recipients / never-recipients", c_gini),
  "\\bottomrule", "\\end{tabular}",
  notes_block(paste0(
    "Linked households are register borrowers matched by hand to a Stellenbosch--Drakenstein census household. The comparison requires a census within six years before entry and one to six years after, ",
    "and comparison households observed in the same two years; the rule applies only to the before-and-after comparison. Percentiles are of recorded wealth at fixed prices among never-recipients in the same census year. ",
    "Census base: of 125,078 household-year rows, 5,144 could not be tied one-to-one to a household in the linked panel (4,688 record no head's name, 404 have no exact or corroborated match, 52 are ambiguous); ",
    "the other 119,934 form 35,582 household segments. Sheep and vines: pooled census years, descriptive, as Table 3; the reweighted column weights never-recipients to recipients' census years. ",
    "Gini: 200 recipient households, pooled wealth at fixed prices."))
  , "\\end{table}")
writeLines(unlist(tex), file.path(EXH, "tableA6_attrition.tex"))
write_values("values_tableA6.csv")
message("Table A6 written.")
