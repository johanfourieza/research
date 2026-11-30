# ============================================================================
# 07_tableA2_yield_gap.R -- appendix Table A2: why interest was below 6 per cent
# of capital, decomposition in five years
# ----------------------------------------------------------------------------
# Input (verifier, read only): output/data/v3/verification/yield_decomposition.csv
# (round-1 independent decomposition; not affected by the rebuild).
# Output: exhibits/tableA2_yield_gap.tex; values/values_tableA2.csv
# ============================================================================

source(file.path("replication", "R", "00_setup.R"))

f_yd <- file.path(VER1, "yield_decomposition.csv")
yd <- rc(f_yd) %>%
  mutate(rd_div = ifelse(year < 1744, 3, 2.4),
         t4t5 = T4_part_year_accounts + T5_new_loans_no_opening,
         t6t7 = T6_unreconciled_capital_residual + T7_panel_vs_fund_interest)

lg <- function(lab, col, vals, printed) {
  for (i in seq_len(nrow(yd))) logv(sprintf("A2.%s.%d", lab, yd$year[i]), printed[i], vals[i], lab, yd$year[i], f_yd, col)
  printed
}
cap  <- lg("capital_rd", "capital_opening / guilders per rd", yd$capital_opening / yd$rd_div, fmt0(yd$capital_opening / yd$rd_div))
intr <- lg("interest_rd", "interest_transfer / guilders per rd", yd$interest_transfer / yd$rd_div, fmt0(yd$interest_transfer / yd$rd_div))
yl   <- lg("yield_pct", "yield_pct", yd$yield_pct, fmt1(yd$yield_pct))
gap  <- lg("gap_rd", "gap_vs_6pct / guilders per rd", yd$gap_vs_6pct / yd$rd_div, fmt0(yd$gap_vs_6pct / yd$rd_div))
shr  <- function(lab, col, x) lg(lab, paste(col, "/ gap_vs_6pct"), x / yd$gap_vs_6pct, pct0(x / yd$gap_vs_6pct))
s1 <- shr("share_nonearning", "T1_nonloan_assets", yd$T1_nonloan_assets)
s2 <- shr("share_interestfree", "T2_interest_free_loans", yd$T2_interest_free_loans)
s3 <- shr("share_accrued", "T3_accrued_interest_in_balances", yd$T3_accrued_interest_in_balances)
# ---- note numbers added 20 Nov 2026 (NUMBERS_MOVED.md: K10, R1, K5) ----
f_fs <- file.path(V3, "fund_series_real_v3.csv")
r22 <- rc(f_fs) %>% filter(year == 1722)
g22 <- c(cap = r22$capital_opening_checked_const_unit / 0.8, int = r22$income_interest_const_unit / 0.8, rel = r22$relief_spending_const_unit / 0.8)
stopifnot(abs(g22[["cap"]] - 151637) < 1, abs(g22[["int"]] - 4411) < 1, abs(g22[["rel"]] - 4933) < 1)
y22 <- g22[["int"]] / g22[["cap"]]; stopifnot(abs(rnd(100 * y22, 1) - 2.9) < 1e-6)
logv("A2.note.1722", sprintf("f151,637 (%s rd); f4,411 (%s rd); %s%%; relief f4,933", fmt0(151637 / 3), fmt0(4411 / 3), fmt1(100 * y22)),
     sprintf("%.1f / %.1f / %.1f", g22[1], g22[2], g22[3]), "pre-1744 guilders: capital, interest, relief; yield", "1722", f_fs,
     "capital_opening_checked_const_unit, income_interest_const_unit, relief_spending_const_unit (/ 0.8)",
     "facts K10 (audited account, R1 sec. 3a); f110,556, f76,300 and f4,450 from SUB l.280-290 (Council of Policy C 57)")
logv("A2.note.small_free_loans", "f200; f600", "200; 600", "pre-1744 guilders", "1692-1703", file.path(VER1, "LEDGER_VERIFICATION.md"), "sec. 5 (report text)", "facts R1")
logv("A2.note.unit_change", "73 of 76; 20 of 20; 12 of 12", "73/76; 20/20; 12/12", "accounts; probate pairs", "1743-1744", file.path(VER2, "LEDGER_VERIFICATION_ROUND2.md"), "sec. 6 (report text)", "facts M1, M2")
logv("A2.note.custing", "80 lines in 61 accounts", 80, "custing assignment lines", "1716-1778", file.path(VER1, "LEDGER_VERIFICATION.md"), "sec. 7 (report text)", "facts K5")
s4 <- shr("share_timing", "T4_part_year_accounts + T5_new_loans_no_opening", yd$t4t5)
s5 <- shr("share_residual", "T6_unreconciled_capital_residual + T7_panel_vs_fund_interest", yd$t6t7)
yib <- lg("yield_interest_bearing", "yield_on_interest_bearing_principal_pct", yd$yield_on_interest_bearing_principal_pct, fmt1(yd$yield_on_interest_bearing_principal_pct))

tex <- c(
  "\\begin{table}[htbp]", "\\centering",
  "\\caption*{Table A2. Why interest was below 6 per cent of capital: decomposition in five years}",
  "\\label{tab:yield-gap}", "\\small",
  "\\setlength{\\tabcolsep}{4pt}",
  paste0("\\begin{tabular}{@{}>{\\raggedright\\arraybackslash}p{0.40\\textwidth}", strrep("r", nrow(yd)), "@{}}"), "\\toprule",
  paste0(" & ", paste(yd$year, collapse = " & "), " \\\\"), "\\midrule",
  row("Capital on 1 January (rd)", cap),
  row("Interest charged (rd)", intr),
  row("Interest as per cent of capital", yl),
  row("Gap to 6 per cent of capital (rd)", gap),
  "\\midrule",
  paste0("\\multicolumn{", nrow(yd) + 1, "}{@{}l}{\\textit{Share of the gap (per cent) explained by}} \\\\"),
  row("Non-earning assets (cash, houses, ornaments)", s1),
  row("Interest-free loans (mostly country deaconries)", s2),
  row("Unpaid interest carried in balances, not compounded", s3),
  row("Part-year and new loans", s4),
  row("Unreconciled residual", s5),
  "\\midrule",
  row("Interest as per cent of interest-bearing principal", yib),
  "\\bottomrule", "\\end{tabular}",
  notes_block(paste0(
    "Independent decomposition by the ledger verifier (round 1); the terms sum exactly to the gap. ",
    "Every explicit rate in the ledgers is 6 per cent; the only private loans \\textit{sonder interest} are two small early ones (Andr\\'e Gauche f200 and Frans Hendriksz f600, 1692--1703). ",
    "Custing (sale-price bond) assignments appear from 1716: 80 lines in 61 accounts, mostly 1716--1778. ",
    "In 1722, the lowest-yield year (", fmt1(100 * y22), " per cent), the account audited for the Council of Policy gives opening capital of f151,637 (", fmt0(151637 / 3),
    " rixdollars) and interest charged of f4,411 (", fmt0(4411 / 3), " rixdollars) against relief of f4,933; of the f110,556 left after the church-building claim was written out, ",
    "f76,300 stood in \\textit{obligatien en custingbrieven}, and overdue interest of f4,450 was listed separately (Council of Policy C 57, 9 February 1723). ",
    "Rixdollars at 3 guilders before 1744 and 2.4 from 1744: on 1 January 1744 every balance was converted at 0.8; 73 of 76 accounts matched across the change open at exactly 0.8 times their 1743 closing, ",
    "and ledger principal equals probate guilders in 20 of 20 pairs before 1744 and 0.8 times them in 12 of 12 after. Each term is the balance concerned ",
    "times 6 per cent. Shares can be negative or exceed 100 because timing terms offset. ",
    "Interest is accrued, not cash received."))
  , "\\end{table}")
writeLines(tex, file.path(EXH, "tableA2_yield_gap.tex"))
write_values("values_tableA2.csv")
message("Table A2 written.")
