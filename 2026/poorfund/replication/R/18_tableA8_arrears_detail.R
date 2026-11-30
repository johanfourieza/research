# ============================================================================
# 18_tableA8_arrears_detail.R -- appendix Table A8: arrears, return to paying
# and takeover, detail behind Table 1 Panels B and C (facts A8, A9, A10, A12,
# R2, T6, T8)
# ----------------------------------------------------------------------------
# Numbers moved out of the prose in the 20 November thinning pass
# (manuscript/NUMBERS_MOVED.md) that belong with Table 1 but are not needed to
# read it. Table 1 is at its word cap, so they live here.
# Inputs (read only):
#   output/data/v3/fund_annual_shortfall_return_rates_v3.csv   (A8, A9)
#   output/data/v3/fund_accrued_interest_stock_v3.csv          (A12)
#   output/data/v3/fund_realised_irr_summary_v3.csv            (R2 shares)
#   output/data/v3/fund_overdue_before_exit_detail_v3.csv      (T6 tail)
#   output/data/v3/verification/round4_collection/takeover_arrears_passed.csv (T8)
#   exhibits/code/values/values_figure3.csv                    (AC10, logged)
#   A10's "80 per cent of 1,386" exists only in R4 sec. 1b (inputs_report_values.csv
#   is not needed: the figure is stated in the note with its source).
# Outputs: exhibits/tableA8_arrears_detail.tex; values/values_tableA8.csv
# ============================================================================

source(file.path("replication", "R", "00_setup.R"))

f_ret <- file.path(V3, "fund_annual_shortfall_return_rates_v3.csv")
f_acc <- file.path(V3, "fund_accrued_interest_stock_v3.csv")
f_irr <- file.path(V3, "fund_realised_irr_summary_v3.csv")
f_ovd <- file.path(V3, "fund_overdue_before_exit_detail_v3.csv")
f_evg <- file.path(VER4, "takeover_arrears_passed.csv")
f_f3  <- file.path(VALS, "values_figure3.csv")
pp <- c("1719-1749", "1750-1794", "1795-1825")

# ---- A8, A9 -------------------------------------------------------------------
ret <- rc(f_ret) %>% arrange(match(period, pp))
stopifnot(all(ret$episodes == c(251, 280, 184)), all(ret$returned == c(224, 209, 154)), all(ret$median_years == 1))   # round 9 (20 Nov 2026): 1795-1825 episodes 183 -> 184 (Tichij 1811)
c_eps <- sapply(1:3, function(i) logv("A8.A.episodes", ret$episodes[i], ret$episodes[i], "shortfall episodes", pp[i], f_ret, "episodes"))
c_ret <- sapply(1:3, function(i) logv("A8.A.returned", pct0(ret$return_share[i]), ret$return_share[i], "per cent observed to return to paying", pp[i], f_ret, "return_share",
                                      paste0(ret$returned[i], " of ", ret$episodes[i], "; facts A8 89 / 75 / 84")))
c_med <- sapply(1:3, function(i) logv("A8.A.median_years", ret$median_years[i], ret$median_years[i], "years to return, median", pp[i], f_ret, "median_years", "facts A9"))

# ---- A12 ----------------------------------------------------------------------
acc <- rc(f_acc) %>% filter(year %in% c(1750, 1775, 1795, 1810, 1825)) %>% arrange(year)
od <- setNames(acc$overdue_share, acc$year)
stopifnot(all(abs(100 * od - c(5.08, 3.03, 3.96, 0.06, 0.88)) < 0.01))
od1825 <- acc$implied_overdue_whole_book[acc$year == 1825]
c_od <- paste(sapply(names(od), function(y) logv(paste0("A8.A.overdue.", y), paste0(pct1(od[[y]]), " (", y, ")"), od[[y]],
                                                 "overdue interest, per cent of covered private book, 1 January", y, f_acc, "overdue_share",
                                                 paste0("coverage ", pct0(acc$coverage[acc$year == as.numeric(y)]), "%"))), collapse = ", ")
logv("A8.A.overdue_rd_1825", fmt0(rnd(od1825, -2)), od1825, "rd, whole book (implied)", "1825", f_acc, "implied_overdue_whole_book", "facts A12: about 2,100 rd")

# ---- T6 tail, 1795-1825 -----------------------------------------------------------
ovd <- rc(f_ovd) %>% filter(year >= 1795, year <= 1825, !is.na(overdue_years), mode %in% c("taken over", "repaid in cash"))
tl <- ovd %>% group_by(mode) %>% summarise(n = n(), k = sum(overdue_years > 1), .groups = "drop")
k_t <- tl$k[tl$mode == "taken over"]; n_t <- tl$n[tl$mode == "taken over"]
k_c <- tl$k[tl$mode == "repaid in cash"]; n_c <- tl$n[tl$mode == "repaid in cash"]
stopifnot(k_t == 4, n_t == 89, k_c == 7, n_c == 33)
fp <- fisher.test(matrix(c(k_t, n_t - k_t, k_c, n_c - k_c), 2))$p.value
c_tail <- logv("A8.B.over1yr_1795_1825", sprintf("%s (%d/%d) / %s (%d/%d)", pct0(k_t / n_t), k_t, n_t, pct0(k_c / n_c), k_c, n_c),
               sprintf("%.4f / %.4f", k_t / n_t, k_c / n_c), "per cent more than a year overdue at exit: taken over / repaid in cash", "1795-1825", f_ovd,
               "overdue_years > 1 by mode", sprintf("Fisher exact p = %.4f (facts T6: 0.009)", fp))

# ---- T8 -------------------------------------------------------------------------------
ev <- rc(f_evg)
t8 <- c(n = nrow(ev), gt1 = sum(ev$arrears_years > 1), gt2 = sum(ev$arrears_years > 2),
        arr = sum(pmax(ev$arrears_passed, 0)), tr = sum(ev$transferred_out_rixdollars))
stopifnot(t8[["n"]] == 31, t8[["gt1"]] == 12, t8[["gt2"]] == 7, round(t8[["arr"]]) == 3927, round(t8[["tr"]]) == 48940)
c_t8 <- logv("A8.B.clean_takeovers", sprintf("%d; %d; %d; %s of %s", t8[["n"]], t8[["gt1"]], t8[["gt2"]], fmt0(t8[["arr"]]), fmt0(t8[["tr"]])),
             paste(round(t8, 1), collapse = " / "), "clean no-cash takeovers; >1 yr; >2 yrs; arrears rd of transferred rd", "1719-1825", f_evg,
             "rows; arrears_years; arrears_passed clipped at 0 (as 14_evergreening.py); transferred_out_rixdollars", "facts T8; individual figures approximate (R4 sec. 3)")

# ---- R2 shares -----------------------------------------------------------------------
irr <- rc(f_irr) %>% filter(entry_period %in% pp) %>% arrange(match(entry_period, pp))
stopifnot(all(irr$nominal_identified == c(46, 15, 6)))
c_q <- sapply(1:3, function(i) logv("A8.C.irr_share", sprintf("%s (%d of %d)", pct1(irr$qualification_share[i]), irr$qualified[i], irr$all_spells[i]),
                                    irr$qualification_share[i], "per cent of spells observed from cash advance to cash repayment", pp[i], f_irr,
                                    "qualification_share, qualified, all_spells", "facts R2: 21.2 / 7.3 / 3.5"))

# ---- AC10 (logged by script 16) -------------------------------------------------------
f3 <- rc(f_f3)
const <- f3$printed[f3$exhibit_cell == "F3.long_runs_const_charge"]
stopifnot(const == "35")
logv("A8.A.charge_constant_long", "35 of 44", 35 / 44, "long no-payment episodes with an unchanged charge", "1719-1825", f_f3, "F3.long_runs_const_charge", "facts A10, AC10")
logv("A8.A.charge_unchanged", "80 (1,386)", 0.80, "per cent of unpaid years followed by an unchanged charge", "1719-1825",
     file.path(VER4, "COLLECTION_VERIFICATION.md"), "sec. 1b (report text)", "facts A10")

# ---- Panel D: losses beyond the write-offs (A15, E5, L5; moved here from Table A3's note) ----
f_lub <- file.path(V3, "fund_loss_upper_bounds_v3.csv")
lub <- rc(f_lub) %>% filter(period == "1719-1825")
lb <- setNames(lub$loss_rd, lub$bound); lbp <- lub$loss_per_advance[lub$bound == "A"]
vanished <- c(van_Aard = 673, Jansz = 123, van_As = 2629, van_Dijk = 857)   # R4 sec. 4 table, de Beer removed in round 7 (R7)
stopifnot(abs(lb[["recognised"]] + sum(vanished) - lb[["A"]]) < 2, round(lb[["A"]]) == 7920, abs(rnd(100 * lbp, 1) - 1.6) < 1e-6)
logv("A8.D.bound_A", sprintf("%s rd; %s%%", fmt0(lb[["A"]]), fmt1(100 * lbp)), lb[["A"]], "rd; per cent of principal advanced", "1719-1825", f_lub, "loss_rd, loss_per_advance (bound A)",
     "facts L5; = recognised 3,638.6 + van Aard 673 + Jansz 123 + van As 2,629 + van Dijk 857 (R4 sec. 4 less de Beer, R7)")
logv("A8.D.forbearance", "Schoeman f1,830 (1755); Uijs f259:4 (1759); van Dijk 857 rd (1773)", "1830; 259.2; 856.67", "post-1744 guilders; rd", "1755-1780",
     file.path(VER3, "LEDGER_VERIFICATION_ROUND3.md"), "sec. 5.4; R4 sec. 4(b) (report text)", "facts A15, E5")
spanp <- function(x) paste0("\\multicolumn{3}{>{\\raggedright\\arraybackslash}p{0.55\\textwidth}}{", x, "}")

span3 <- function(x) paste0("\\multicolumn{3}{c}{", x, "}")
tex <- c(
  "\\begin{table}[htbp]", "\\centering",
  "\\caption*{Table A8. Arrears, return to paying and takeover: detail behind Table 1, 1719--1825}",
  "\\label{tab:arrears-detail}", "\\footnotesize", "\\setlength{\\tabcolsep}{4pt}",
  "\\begin{tabular}{@{}>{\\raggedright\\arraybackslash}p{0.37\\textwidth}*{3}{>{\\centering\\arraybackslash}p{0.17\\textwidth}}@{}}", "\\toprule",
  " & 1719--1749 & 1750--1794 & 1795--1825 \\\\", "\\midrule",
  "\\multicolumn{4}{@{}l}{\\textit{A. Shortfalls and arrears}} \\\\",
  row("Shortfall episodes", c_eps),
  row("\\quad observed to return to paying, \\%", c_ret),
  row("\\quad median years to return", c_med),
  row("Charge unchanged after an unpaid year, \\% (cases)", span3("80 (1,386)")),
  row("Charge unchanged through a run of three or more unpaid years", span3("35 of 44 runs")),
  row("Overdue interest, \\% of the private book, 1 January", span3(c_od)),
  "\\midrule",
  "\\multicolumn{4}{@{}l}{\\textit{B. Exits}} \\\\",
  row("More than a year overdue at exit, \\%: taken over / repaid in cash", c("--", "--", c_tail)),
  row("Clean no-cash takeovers; passing on over one / over two years' arrears", span3(sprintf("%d; %d / %d", t8[["n"]], t8[["gt1"]], t8[["gt2"]]))),
  row("\\quad arrears passed on, rd, of claims transferred, rd", span3(sprintf("%s of %s", fmt0(t8[["arr"]]), fmt0(t8[["tr"]])))),
  "\\midrule",
  "\\multicolumn{4}{@{}l}{\\textit{C. The return sample}} \\\\",
  row("Spells from cash advance to cash repayment, \\% of all spells (n)", c_q),
  "\\midrule",
  "\\multicolumn{4}{@{}l}{\\textit{D. Losses beyond the booked write-offs, 1719--1825}} \\\\",
  row("Arrears split off and carried interest-free", spanp("Schoeman f1,830 in 1755 (written off 1756); Uijs f259:4 in 1759")),
  row("Interest stopped for poverty", spanp("C.B. van Dijk, 1773; his balance of 857 rixdollars disappears across the 1781--85 gap")),
  row("Upper bound on loss (Table 1)", spanp(paste0("booked ", fmt0(lb[["recognised"]]), " rd plus unknown exits two or more years overdue or under forbearance (van Aard 673, Jansz 123, van As 2,629, van Dijk 857 rd): ",
                                                   fmt0(lb[["A"]]), " rd, ", fmt1(100 * lbp), " per cent of principal advanced"))),
  "\\bottomrule", "\\end{tabular}",
  notes_block(paste0(
    "Debtor accounts, ledgers GEM-K 1347--1365. A shortfall episode is a run of years in which a debtor paid less than the year's interest, on the rebuilt ledger's definition; ",
    "its return to paying is as coded in the rebuilt ledger; Table 1 gives the share returning within a year. ",
    "The unchanged-charge counts are from the independent verification (rounds 3 and 4) and Figure 2; interest was simple, on principal only. ",
    "Overdue interest excludes the current year's charge; the shares are of the accounts that can be traced (71--93 per cent of the book); in 1825 the overdue stock was about ",
    fmt0(rnd(od1825, -2)), " rixdollars. ",
    "Panel B: overdue interest in the last year before exit; before 1795 takeovers were too few to compare (Table 1). Fisher exact test for 1795--1825, $p = ", sprintf("%.3f", fp), "$. ",
    "A clean no-cash takeover passes the whole claim to a new debtor with no cash in the year; individual arrears figures are approximate. ",
    "Panel C: the spells behind Table 1's median returns (46, 15 and 6 have a solvable return); spells that began before 1719 are excluded."))
  , "\\end{table}")
writeLines(tex, file.path(EXH, "tableA8_arrears_detail.tex"))
write_values("values_tableA8.csv")
message("Table A8 written.")
