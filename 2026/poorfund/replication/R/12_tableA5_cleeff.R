# ============================================================================
# 12_tableA5_cleeff.R -- appendix Table A5: one household in four sources,
# Nicolaes Cleeff, 1685-1714
# ----------------------------------------------------------------------------
# Inputs (read only):
#   output/data/v3/traced_household_candidates_v3.csv  census rows, register row
#     (household JH:jacques_manual_3355; not touched by the ledger rebuild)
#   output/data/v3/debtor_account_years_v3.csv         ledger account-years (rebuilt)
#   verification/PROBATE_LINKAGE_VERIFICATION.md sec. D  inventory MOOC8/2.15 and
#     the f212 brought forward from book A (typed from the report; marked as such)
# Timing wording: facts sheet H7 (the loan was outstanding by early 1685 at the
# latest; the 1685 roll is not a pre-loan observation).
# Output: exhibits/tableA5_cleeff.tex; values/values_tableA5.csv
# ============================================================================

source(file.path("replication", "R", "00_setup.R"))

f_th  <- file.path(V3, "traced_household_candidates_v3.csv")
f_day <- file.path(V3, "debtor_account_years_v3.csv")
f_plv <- file.path(VER1, "PROBATE_LINKAGE_VERIFICATION.md")

th <- rc(f_th) %>% filter(analysis_household_id == "JH:jacques_manual_3355")
cen <- th %>% filter(row_type == "census_observation") %>%
  select(year, cattle = cattle_total_harmonized__quality_screened_zero, sheep = sheep_total, vines = vines_total,
         grain = grain_output_total_volume__quality_screened_zero,
         enslaved = enslaved_people_total_harmonized__quality_screened_zero, wealth = basket_wealth) %>% arrange(year)
regrow <- th %>% filter(row_type == "register_entry")
led <- rc(f_day) %>% filter(str_detect(tolower(raw_debtor_name), "cleef|cleev|kleef")) %>% arrange(year)
paid_years <- sum(led$cash_received_checked > 0, na.rm = TRUE)
close_cash <- led$cash_received_checked[led$year == max(led$year)]

logv("A5.register", sprintf("%s, f%s (%s rd)", regrow$year[1], regrow$amount_raw[1], fmt1(regrow$amount_numeric[1])), regrow$amount_numeric[1], "rd", regrow$year[1], f_th, "register_entry: year, amount_raw, amount_numeric")
logv("A5.ledger_years", sprintf("%d-%d (%d)", min(led$year), max(led$year), nrow(led)), nrow(led), "account-years", "1686-1714", f_day, "rows matching cleef|cleev|kleef")
logv("A5.paid_years", paid_years, paid_years, "account-years with cash received", "1686-1714", f_day, "cash_received_checked > 0")
logv("A5.closing_cash", fmt1(close_cash), close_cash, "guilders (pre-1744)", max(led$year), f_day, "cash_received_checked (last year)")
logv("A5.census_rolls", nrow(cen), nrow(cen), "rolls", paste(cen$year, collapse = ","), f_th, "census_observation rows")
for (i in seq_len(nrow(cen))) logv(paste0("A5.census.", cen$year[i]), sprintf("%s/%s/%s/%s/%s/%s", cen$cattle[i], cen$sheep[i], cen$vines[i], cen$grain[i], cen$enslaved[i], fmt0(cen$wealth[i])),
                                   cen$wealth[i], "cattle/sheep/vines/grain/enslaved/wealth rd", cen$year[i], f_th, "harmonised census columns; basket_wealth")
logv("A5.inventory", "MOOC8/2.15, 1708; Cape deaconry f200, Stellenbosch deaconry f400", NA, "text", 1708, f_plv, "section D (typed from the verifier's report)")

c3 <- function(x) ifelse(is.na(x), "--", formatC(x, format = "d", big.mark = ","))
cen_rows <- with(cen, sprintf("\\quad %d & %s & %s & %s & %s & %s & %s \\\\", year, c3(cattle), c3(sheep), c3(vines), c3(grain), c3(enslaved), fmt0(wealth)))
tex <- c(
  "\\begin{table}[htbp]", "\\centering",
  "\\caption*{Table A5. One household in four sources: Nicolaes Cleeff, Stellenbosch, 1685--1714}",
  "\\label{tab:cleeff}", "\\small",
  "\\begin{tabular}{@{}p{0.19\\textwidth}p{0.71\\textwidth}@{}}", "\\toprule",
  "Source & What it records \\\\", "\\midrule",
  sprintf("Loan register & Nicolaes Cleeff, %s, \\textit{f}%s (%s rd); variants Nicolaas, Kleef; probate reference MOOC8/2.15. \\\\",
          regrow$year[1], regrow$amount_raw[1], fmt1(regrow$amount_numeric[1])),
  sprintf("Deaconry ledger & An account in every surviving year %d--%d (%d account-years). The 1686 account opens with \\textit{f}212 brought forward from the lost book A: \\textit{f}200 principal and one year's interest. Interest of \\textit{f}12 (6 per cent) charged every year and never compounded; cash received in %d account-years; two-year arrears paid in 1694, 1703 and 1706. Closed in February 1714, after his death, by cash of \\textit{f}%s for principal and interest. \\\\",
          min(led$year), max(led$year), nrow(led), paid_years, formatC(close_cash, format = "f", digits = 1)),
  sprintf("Census (\\emph{opgaafrol}) & Head of household with his wife Barbara Lefebre in %d rolls: %s. \\\\", nrow(cen), paste(cen$year, collapse = ", ")),
  "Probate inventory & MOOC8/2.15, 15 November 1708: widow Barbara Lefebre, seven children; 57 morgen at Stellenbosch with buildings \\textit{f}2,500; 41 cattle, 300 sheep, 5 horses, one enslaved man (Dol); assets \\textit{f}5,222. Debts: P.\\ van der Bijl \\textit{f}1,000; son-in-law Conterman \\textit{f}1,200; Cape Town deaconry \\textit{f}200; Stellenbosch deaconry \\textit{f}400. \\\\",
  "\\bottomrule", "\\end{tabular}", "", "\\vspace{0.6em}",
  "\\begin{tabular}{@{}lrrrrrr@{}}", "\\toprule",
  "Census year & Cattle & Sheep & Vines & Grain reaped & Enslaved & Wealth (rd) \\\\", "\\midrule",
  cen_rows, "\\bottomrule", "\\end{tabular}",
  notes_block(paste0(
    "Register \\texttt{Loans.xlsx}; deaconry ledgers GEM-K 1342--1346 (\\texttt{debtor\\_account\\_years\\_v3.csv}); Stellenbosch--Drakenstein \\emph{opgaafrolle} as harmonised in the linked panel (the 1695 roll records zeros); ",
    "MOOC8/2.15 as read in the probate-linkage verification, section D. Guilders are pre-1744 guilders (3 per rixdollar). Grain in muiden; wealth at fixed prices. ",
    "Ledgers for 1687 (fragment) and 1696--1700 do not survive. The loan is older than the surviving ledger: a full year's interest was owing at the close of the lost earlier book and was paid on 11 April 1686, ",
    "so the loan was outstanding by early 1685 at the latest, and the 1685 roll does not observe the household before it borrowed. ",
    "The household is one of the 55 in the before-and-after comparison (baseline 1685, follow-up 1691)."))
  , "\\end{table}")
writeLines(tex, file.path(EXH, "tableA5_cleeff.tex"))
write_values("values_tableA5.csv")
message("Table A5 written.")
