# ============================================================================
# 19_tableA9_capital_income.R -- appendix Table A9: capital, prices, returns,
# income and relief: the numbers behind Figure 3 (capital) (facts N6, P3, P5,
# P6, P7, P8, K18, K19)
# ----------------------------------------------------------------------------
# Numbers moved out of the Section III and VI prose in the 20 November
# thinning pass that the capital figure plots but does not print.
# Inputs (read only):
#   exhibits/code/values/figure1_series.csv (written by 02_figure1_capital.R
#     from output/data/v3/fund_series_real_v3.csv: cap_rd, real_rd, relief_real)
#   output/data/v3/fund_series_real_by_regime_v3.csv (real_return_capital,
#     nominal_yield_capital; constant post-1744 units)
#   output/data/v3/fund_series_real_v3.csv (income_* and relief, as in
#     14_facts_values.R)
# Outputs: exhibits/tableA9_capital_income.tex; values/values_tableA9.csv
# ============================================================================

source(file.path("replication", "R", "00_setup.R"))

f_ser <- file.path(VALS, "figure1_series.csv")
f_reg <- file.path(V3, "fund_series_real_by_regime_v3.csv")
f_fsr <- file.path(V3, "fund_series_real_v3.csv")

# ---- Panel A: benchmark years -------------------------------------------------------
ser <- rc(f_ser)
yrs <- c(1701, 1722, 1750, 1793, 1795, 1804, 1815, 1825)
b <- ser %>% filter(year %in% yrs) %>% arrange(year) %>% mutate(index_prev = 100 * cap_rd / real_rd)
stopifnot(nrow(b) == length(yrs),
          all(round(b$real_rd) == c(15435, 34245, 87445, 119015, 116318, 73127, 54806, 63056)),
          all(round(b$cap_rd[b$year %in% c(1701, 1722, 1750, 1795, 1825)]) == c(21362, 50546, 92202, 137363, 245196)))
cA_nom <- sapply(seq_along(yrs), function(i) logv(paste0("A9.A.nominal.", yrs[i]), fmt0(b$cap_rd[i]), b$cap_rd[i], "rd, capital on 1 January", yrs[i], f_ser, "cap_rd", "facts N6"))
cA_real <- sapply(seq_along(yrs), function(i) logv(paste0("A9.A.real.", yrs[i]), fmt0(b$real_rd[i]), b$real_rd[i], "1770s rd", yrs[i], f_ser, "real_rd", "facts P3"))
cA_idx <- sapply(seq_along(yrs), function(i) logv(paste0("A9.A.index.", yrs[i]), fmt0(b$index_prev[i]), b$index_prev[i], "price index of the previous year, 1770s = 100", yrs[i] - 1, f_ser, "100 * cap_rd / real_rd", "facts P5 (118 in 1794, 389 in 1824)"))
stopifnot(round(b$index_prev[b$year == 1795]) == 118, round(b$index_prev[b$year == 1825]) == 389)

# ---- Panel B: by regime -------------------------------------------------------------------
regs <- c("VOC_1700_1749", "VOC_1750_1779", "VOC_1780_1794", "First_British", "Batavian", "British")
reg <- rc(f_reg) %>% filter(unit_treatment == "constant_post1744_units", regime %in% regs)
gr <- function(m) sapply(regs, function(r) reg$point[reg$regime == r & reg$metric == m])
rr <- gr("real_return_capital"); ny <- gr("nominal_yield_capital")
stopifnot(all(abs(rnd(100 * rr, 1) - c(4.6, 4.2, 4.8, -2.1, 1.5, 3.1)) < 1e-6),
          all(abs(rnd(100 * ny, 2) - c(3.84, 4.05, 4.56, 4.69, 4.88, 5.24)) < 1e-6))
# 1700-49 real return is 4.646: facts P6 printed 4.7 (double rounding via 4.65); 4.6 is correct
cB_rr <- sapply(seq_along(regs), function(i) logv(paste0("A9.B.real_return.", regs[i]), fmt1(100 * rr[i]), rr[i], "per cent a year, real, on capital", regs[i], f_reg, "real_return_capital (point)", ifelse(i == 1, "facts P6 had 4.7: double rounding of 4.646 via 4.65; corrected to 4.6 (20 Nov)", "facts P6")))
cB_ny <- sapply(seq_along(regs), function(i) logv(paste0("A9.B.nominal_yield.", regs[i]), fmt1(100 * ny[i]), ny[i], "per cent a year, nominal, on capital", regs[i], f_reg, "nominal_yield_capital (point)", "facts P7"))

# ---- Panel C: by period (income and relief) ------------------------------------------------
f <- rc(f_fsr)
inc_cols <- c("alms", "interest", "graves", "poor_boxes", "legacies", "seat_rent", "fines", "house_rent", "manumission_fees")
g <- f %>% select(year, all_of(paste0("income_", inc_cols, "_const_unit")), relief_spending_const_unit) %>%
  rename_with(~ sub("_const_unit$", "", sub("^income_", "", .x))) %>%
  mutate(total = rowSums(across(all_of(inc_cols)), na.rm = TRUE), int_share = interest / total, cover = interest / relief_spending) %>%
  filter(!is.na(interest), total > 0)
pblk <- list(c(1701, 1749), c(1750, 1794), c(1795, 1825))
sh <- sapply(pblk, function(p) mean(g$int_share[g$year >= p[1] & g$year <= p[2]]))
cv <- lapply(pblk, function(p) { y <- g %>% filter(year >= p[1], year <= p[2], !is.na(cover)); c(k = sum(y$cover > 1), n = nrow(y)) })
stopifnot(all(abs(rnd(100 * sh, 1) - c(53.2, 51.2, 49.7)) < 1e-6), all(sapply(cv, `[[`, "k") == c(21, 5, 15)), all(sapply(cv, `[[`, "n") == c(31, 30, 31)))
sh_all <- mean(g$int_share[g$year >= 1704 & g$year <= 1804]); n_all <- sum(g$year >= 1704 & g$year <= 1804)
rl <- sapply(list(c(1701, 1749), c(1750, 1794), c(1795, 1825)), function(p) mean(ser$relief_real[ser$year >= p[1] & ser$year <= p[2]], na.rm = TRUE))
rl0625 <- mean(ser$relief_real[ser$year >= 1806 & ser$year <= 1825], na.rm = TRUE)
stopifnot(all(round(rl) == c(1456, 5417, 3565)), round(rl0625) == 2999)
cC_sh <- sapply(1:3, function(i) logv("A9.C.interest_share_income", fmt0(100 * sh[i]), sh[i], "per cent of recorded income, mean of years", paste(pblk[[i]], collapse = "-"), f_fsr, "income_* columns",
                                      sprintf("facts K18: 51 (1704-1804, %d years, %.1f), 50 (1795-1825)", n_all, 100 * sh_all)))
cC_cv <- sapply(1:3, function(i) logv("A9.C.interest_over_relief_years", sprintf("%d of %d", cv[[i]][["k"]], cv[[i]][["n"]]), cv[[i]][["k"]] / cv[[i]][["n"]], "years interest exceeded relief", paste(pblk[[i]], collapse = "-"), f_fsr, "income_interest > relief_spending", "facts K19"))
cC_rl <- sapply(1:3, function(i) logv("A9.C.relief_real", fmt0(rl[i]), rl[i], "1770s rd a year, mean", paste(pblk[[i]], collapse = "-"), f_ser, "relief_real", "facts P8"))
logv("A9.C.relief_real.1806-1825", fmt0(rl0625), rl0625, "1770s rd a year, mean", "1806-1825", f_ser, "relief_real", "facts P8 (note)")

mc <- function(k, x) paste0("\\multicolumn{", k, "}{@{}l}{", x, "} \\\\")
tex <- c(
  "\\begin{table}[htbp]", "\\centering",
  "\\caption*{Table A9. Capital, prices, returns, income and relief, 1701--1825}",
  "\\label{tab:capital-income}", "\\small", "\\setlength{\\tabcolsep}{2.5pt}",
  "\\begin{tabular}{@{}l*{8}{r}@{}}", "\\toprule",
  paste0(" & ", paste(yrs, collapse = " & "), " \\\\"), "\\midrule",
  mc(9, "\\textit{A. Capital on 1 January}"),
  row("Nominal, rd", cA_nom), row("Real, 1770s rd", cA_real), row("Prices, year before", cA_idx),
  "\\bottomrule", "\\end{tabular}", "", "\\vspace{0.6em}",
  "\\begin{tabular}{@{}>{\\raggedright\\arraybackslash}p{0.27\\textwidth}*{6}{c}@{}}", "\\toprule",
  " & 1700--49 & 1750--79 & 1780--94 & 1795--1802 & 1803--05 & 1806--25 \\\\", "\\midrule",
  mc(7, "\\textit{B. Return on capital by regime, \\% a year}"),
  row("Nominal (interest charged)", cB_ny), row("Real", cB_rr),
  "\\bottomrule", "\\end{tabular}", "", "\\vspace{0.6em}",
  "\\begin{tabular}{@{}>{\\raggedright\\arraybackslash}p{0.43\\textwidth}ccc@{}}", "\\toprule",
  " & 1701--1749 & 1750--1794 & 1795--1825 \\\\", "\\midrule",
  mc(4, "\\textit{C. Income and relief}"),
  row("Interest, \\% of recorded income", cC_sh),
  row("Years in which interest exceeded relief", cC_cv),
  row("Relief spending, 1770s rd a year", cC_rl),
  "\\bottomrule", "\\end{tabular}",
  notes_block(paste0(
    "Fund ledgers, capital and income accounts (GEM-K 1344--1365). Guilders at 3 per rixdollar before 1744 and 2.4 from 1744; after 1795, depreciated paper rixdollars. ",
    "Real values use the Cape consumer price index (Fourie 2026; 1770s $=$ 100); a stock on 1 January is deflated by the previous year's index, a flow by the same year's. ",
    "The index has no price quotes for 1796--1814, so real values and returns in those years rest on the reconstructed price path. ",
    "Real capital peaked in 1793. Returns are accrued interest on capital, deflated, averaged over the years of each regime: Company to 1794, first British occupation 1795--1802, Batavian 1803--05, British from 1806; single years swing widely. ",
    "Recorded income: alms, interest, graves, poor boxes, legacies, seat rent, fines, house rent and manumission fees; interest is accrued, not cash. ",
    "Over the 75 years 1704--1804 interest was ", fmt0(100 * sh_all), " per cent of recorded income. Relief in 1806--1825 averaged ", fmt0(rl0625), " rixdollars a year."))
  , "\\end{table}")
writeLines(tex, file.path(EXH, "tableA9_capital_income.tex"))
write_values("values_tableA9.csv")
message("Table A9 written.")
