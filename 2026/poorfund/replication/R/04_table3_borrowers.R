# ============================================================================
# 04_table3_borrowers.R -- Table 3: who borrowed
# ----------------------------------------------------------------------------
# Inputs (read only; none of them was touched by the ledger rebuild):
#   output/data/v3/linkage_scope_comparison_v3.csv     register entries by linkage
#   verification/round2_probate/r2p_linkage_loan_size_rd.csv  verifier medians
#     (reproduced from the entry rows; the script stops if they disagree)
#   output/data/v3/recipient_farm_profile_v3.csv       holdings, farm types
#   verification/farm_profile_year_adjusted.csv        year-reweighted comparison
#   output/data/v3/timing_rule_attrition_v3.csv        percentiles of the 55 / excluded
#   output/data/v1/selection_gini_v1.csv               position among never-recipients
# Women: verifier correction (PLV sec. E): one linked woman (Judit Kuijp), 0.4%.
# Panel D of the submitted Table 3 (attrition 213 -> 55) is appendix Table A6.
# Output: exhibits/table3_borrowers.tex; values/values_table3.csv
# ============================================================================

source(file.path("replication", "R", "00_setup.R"))

f_ls  <- file.path(V3, "linkage_scope_comparison_v3.csv")
f_ver <- file.path(PVER2, "r2p_linkage_loan_size_rd.csv")
f_fp  <- file.path(V3, "recipient_farm_profile_v3.csv")
f_fa  <- file.path(VER1, "farm_profile_year_adjusted.csv")
f_att <- file.path(V3, "timing_rule_attrition_v3.csv")
f_gini <- file.path(V1, "selection_gini_v1.csv")

ls <- rc(f_ls); ent <- ls %>% filter(row_type == "entry_audit"); summ <- ls %>% filter(row_type == "summary")
ver <- rc(f_ver)
statuses <- c("linked to a census household", "verified person but no census observation", "not linked")
short <- c("linked", "identified", "unlinked")

mine <- ent %>% filter(!is.na(loan_amount_rd)) %>%
  mutate(period = case_when(loan_year <= 1743 ~ "to_1743", loan_year <= 1794 ~ "1744_1794", TRUE ~ "1795_1829")) %>%
  group_by(linkage_status, period) %>% summarise(n = n(), med = median(loan_amount_rd), .groups = "drop")
chk <- mine %>% inner_join(ver %>% select(linkage_status, period, n_v = n, med_v = median_rd), by = c("linkage_status", "period"))
stopifnot(nrow(chk) == 9, all(chk$n == chk$n_v), all(abs(chk$med - chk$med_v) < 0.1))

sm <- function(st, col) summ %>% filter(linkage_status == st, stratum == "all dated") %>% pull(!!col)
cells_entries <- sapply(seq_along(statuses), function(i) logv(paste0("T3.A.entries.", short[i]), fmt0(sm(statuses[i], "entries")), sm(statuses[i], "entries"), "register entries", "1685-1829", f_ls, "entries (summary, all dated)"))
cell_med <- function(p) sapply(seq_along(statuses), function(i) {
  x <- ver %>% filter(linkage_status == statuses[i], period == p)
  logv(paste0("T3.A.median.", short[i], ".", p), sprintf("%s (%d)", fmt0(x$median_rd), x$n), x$median_rd, "rd, median (n)", p, f_ver, "median_rd, n", "reproduced from linkage_scope_comparison_v3.csv entry rows")
})
cells_tk <- sapply(seq_along(statuses), function(i) logv(paste0("T3.A.takeover.", short[i]), pct1(sm(statuses[i], "share_takeover")), sm(statuses[i], "share_takeover"), "per cent of entries", "1685-1829", f_ls, "share_takeover"))
wn <- ent %>% group_by(linkage_status) %>% summarise(n = n(), w = sum(woman_coded, na.rm = TRUE), .groups = "drop")
cells_w <- sapply(seq_along(statuses), function(i) {
  if (i == 1) return(logv("T3.A.women.linked", "0.4", 1 / 233, "per cent of entries", "1685-1829", f_ls, "woman_coded (corrected: 1 of 233, Judit Kuijp; PLV sec. E)"))
  logv(paste0("T3.A.women.", short[i]), pct1(sm(statuses[i], "share_women")), sm(statuses[i], "share_women"), "per cent of entries", "1685-1829", f_ls, "share_women")
})

fp <- rc(f_fp) %>% filter(regime == "all observed census years")
fa <- rc(f_fa)
hold <- function(g, v) fp %>% filter(row_type == "holding", group == g, variable == v) %>% pull(share_holders)
lab <- c(vines = "Holding vines", grain_sown = "Sowing grain", cattle = "Holding cattle", enslaved_people = "Holding enslaved people")
rowsB <- sapply(names(lab), function(v) {
  a <- fa %>% filter(var == v)
  adj <- if (nrow(a)) pct1(a$never_reweighted_to_recipient_years / 100) else "--"
  vals <- c(logv(paste0("T3.B.", v, ".linked"), pct1(hold("213 linked households", v)), hold("213 linked households", v), "per cent of household-years", "census years", f_fp, "share_holders (213 linked households)"),
            logv(paste0("T3.B.", v, ".never"), pct1(hold("never verified recipient", v)), hold("never verified recipient", v), "per cent of household-years", "census years", f_fp, "share_holders (never verified recipient)"),
            logv(paste0("T3.B.", v, ".never_reweighted"), adj, if (nrow(a)) a$never_reweighted_to_recipient_years else NA, "per cent", "census years", f_fa, "never_reweighted_to_recipient_years"))
  row(lab[[v]], vals)
})
ft <- function(g, t) fp %>% filter(row_type == "farm_type", group == g, farm_type == t) %>% pull(share_classified)
rowsFT <- c(
  row("Mixed farm (two or more of wine, grain, stock)", c(logv("T3.B.mixed.linked", pct1(ft("213 linked households", "mixed")), ft("213 linked households", "mixed"), "per cent of classified household-years", "census years", f_fp, "share_classified (mixed)"),
                                                  logv("T3.B.mixed.never", pct1(ft("never verified recipient", "mixed")), ft("never verified recipient", "mixed"), "per cent", "census years", f_fp, "share_classified (mixed)"), "--")),
  row("Stock farm only", c(logv("T3.B.stock.linked", pct1(ft("213 linked households", "stock")), ft("213 linked households", "stock"), "per cent", "census years", f_fp, "share_classified (stock)"),
                                 logv("T3.B.stock.never", pct1(ft("never verified recipient", "stock")), ft("never verified recipient", "stock"), "per cent", "census years", f_fp, "share_classified (stock)"), "--")))

gini <- rc(f_gini)
gm <- function(m) gini %>% filter(variant == "all_households", metric == m) %>% pull(value)
c_pct <- logv("T3.C.median_percentile", fmt1(100 * gm("median_percentile_in_never_recipient_distribution")), gm("median_percentile_in_never_recipient_distribution"), "percentile", "pooled", f_gini, "median_percentile_in_never_recipient_distribution (all_households)")
c_tails <- logv("T3.C.tails", sprintf("%s / %s", pct1(gm("share_below_never_recipient_p25")), pct1(gm("share_above_never_recipient_p75"))), sprintf("%.4f / %.4f", gm("share_below_never_recipient_p25"), gm("share_above_never_recipient_p75")), "share below p25 / above p75", "pooled", f_gini, "share_below_never_recipient_p25, share_above_never_recipient_p75")
hh <- rc(f_att) %>% filter(row_type == "household")
w6 <- hh %>% filter(!is.na(wealth_percentile_same_year), nearest_distance <= 6) %>% group_by(in_55) %>%
  summarise(n = n(), med = median(wealth_percentile_same_year), mean = mean(wealth_percentile_same_year), .groups = "drop")
c_med55 <- logv("T3.C.within6_median", sprintf("%s (%d) / %s (%d)", fmt1(w6$med[w6$in_55]), w6$n[w6$in_55], fmt1(w6$med[!w6$in_55]), w6$n[!w6$in_55]), sprintf("%.2f / %.2f", w6$med[w6$in_55], w6$med[!w6$in_55]), "percentile, median (n): in comparison / excluded", "", f_att, "wealth_percentile_same_year, in_55, nearest_distance <= 6")
c_mean55 <- logv("T3.C.within6_mean", sprintf("%s / %s", fmt1(w6$mean[w6$in_55]), fmt1(w6$mean[!w6$in_55])), sprintf("%.3f / %.3f", w6$mean[w6$in_55], w6$mean[!w6$in_55]), "percentile, mean: in comparison / excluded", "", f_att, "wealth_percentile_same_year")

span3 <- function(x) paste0("\\multicolumn{3}{c}{", x, "}")
tex <- c(
  "\\begin{table}[htbp]", "\\centering",
  "\\caption*{Table 3. Who borrowed: register entries, linked households and the settler population}",
  "\\label{tab:borrowers}", "\\small", "\\setlength{\\tabcolsep}{4pt}",
  "\\begin{tabular}{@{}>{\\raggedright\\arraybackslash}p{0.36\\textwidth}ccc@{}}", "\\toprule",
  " & Linked to a & Identified, & Not \\\\", " & census household & no census & linked \\\\", "\\midrule",
  "\\multicolumn{4}{@{}l}{\\textit{A. Register entries, 1685--1829}} \\\\",
  row("Entries", cells_entries),
  row("Median entry, rd (n): to 1743", cell_med("to_1743")),
  row("\\quad 1744--1794", cell_med("1744_1794")),
  row("\\quad 1795--1829", cell_med("1795_1829")),
  row("Takes over another's debt, \\%", cells_tk),
  row("Borrower is a woman, \\%", cells_w),
  "\\bottomrule", "\\end{tabular}", "", "\\vspace{0.6em}",
  "\\begin{tabular}{@{}>{\\raggedright\\arraybackslash}p{0.36\\textwidth}ccc@{}}", "\\toprule",
  " & 213 linked & Never- & Never-recipients, \\\\", " & households & recipients & reweighted \\\\", "\\midrule",
  "\\multicolumn{4}{@{}l}{\\textit{B. Holdings, \\% of household-years}} \\\\",
  rowsB, rowsFT, "\\midrule",
  "\\multicolumn{4}{@{}l}{\\textit{C. Wealth position among never-recipients}} \\\\",
  row("Median recipient's percentile", span3(c_pct)),
  row("\\% below 25th / above 75th percentile", span3(c_tails)),
  row("Percentile near entry, median (n): compared / excluded", span3(c_med55)),
  row("\\quad means: compared / excluded", span3(c_mean55)),
  "\\bottomrule", "\\end{tabular}",
  notes_block(paste0(
    "Loan register (797 dated entries) linked by hand to the Stellenbosch and Drakenstein \\emph{opgaafrolle}; the register does not record residence. ",
    "Register guilders divided by 3 before 1744 and 2.4 from 1744. ",
    "Panels B and C are descriptive and pool census years before and after entry; the third column reweights never-recipients to recipients' census years. ",
    "Wealth at fixed prices. ``Compared'': the 55 households with a census within six years before and after entry; ``excluded'': linked households outside that rule with a census within six years (appendix Table A6)."))
  , "\\end{table}")
writeLines(tex, file.path(EXH, "table3_borrowers.tex"))
write_values("values_table3.csv")
message("Table 3 written.")
