# ============================================================================
# 21_tableA11_country_deaconries.R -- appendix Table A11: the loans to the
# four country deaconries (facts D2, D3, D4, D6)
# ----------------------------------------------------------------------------
# Numbers moved out of Section III in the 20 November thinning pass.
# Verified sources: R3 sec. 6 (interest years, exceptions), R2 sec. 8 (1795
# balances, outcomes), Kotze (2026) p. 25 (the 1717-21 allowances; cited).
# Recomputed here from the final (round-8) panel: the 1795 opening balances,
# the 1825 closing balances and the years in which interest was charged.
# Input (read only): output/data/v3/debtor_account_years_v3.csv;
#   output/data/v3/fund_series_real_v3.csv (capital on 1 January 1795)
# Outputs: exhibits/tableA11_country_deaconries.tex; values/values_tableA11.csv
# ============================================================================

source(file.path("replication", "R", "00_setup.R"))

f_ay <- file.path(V3, "debtor_account_years_v3.csv")
f_fs <- file.path(V3, "fund_series_real_v3.csv")
ay <- rc(f_ay) %>% filter(institutional_debtor) %>%
  mutate(nm = tolower(raw_debtor_name),
         inst = case_when(str_detect(nm, "waveren|draken") ~ "Waveren", str_detect(nm, "stellenb") ~ "Stellenbosch",
                          str_detect(nm, "zwart|swart") ~ "Zwartland", str_detect(nm, "zwell|swell") ~ "Swellendam", TRUE ~ NA_character_)) %>%
  filter(!is.na(inst), str_detect(nm, "diacon|kerk"))
insts <- c("Waveren", "Stellenbosch", "Zwartland", "Swellendam")
iy <- sapply(insts, function(k) n_distinct(ay$year[ay$inst == k & coalesce(ay$interest_charged_rixdollars, 0) > 0]))
b95 <- sapply(insts, function(k) sum(ay$opening_balance_checked_const_unit[ay$inst == k & ay$year == 1795], na.rm = TRUE))
b25 <- sapply(insts, function(k) sum(ay$closing_balance_checked_const_unit[ay$inst == k & ay$year == 1825], na.rm = TRUE))
stopifnot(all(iy == c(1, 3, 0, 0)), all(b95 == c(23440, 2400, 20800, 0)), all(b25 == c(0, 0, 6400, 12000)))
cap95 <- rc(f_fs) %>% filter(year == 1795) %>% pull(capital_opening_checked_rixdollars)
tot95 <- sum(b95); tot95_rd <- tot95 / 2.4
stopifnot(tot95 == 46640, round(tot95_rd) == 19433, round(100 * tot95_rd / cap95) == 14)

yrs_r3 <- c(Waveren = 72, Stellenbosch = 62, Zwartland = 69, Swellendam = 27)   # R3 sec. 6
lab <- c(Waveren = "Drakenstein (Land van Waveren)", Stellenbosch = "Stellenbosch", Zwartland = "Zwartland", Swellendam = "Swellendam")
allow <- c(Waveren = "8,000", Stellenbosch = "4,000", Zwartland = "--", Swellendam = "--")
outcome <- c(Waveren = "1739 debt (f8,200) passed to ``various persons''; new loans from 1744; repaid in cash 1796--1811",
             Stellenbosch = "debt passed to J.J. Haman 1771; repaid in instalments 1771--78 and 1799",
             Zwartland = "first loan 1745; repaid slowly; f6,400 owed in 1825",
             Swellendam = "first seen 1799; f12,000 owed in 1825")
rows <- sapply(insts, function(k) {
  c1 <- logv(paste0("A11.allowance.", k), allow[[k]], allow[[k]], "guilders allowed by the Council of Policy, 1717-21", "1717-1721", "Kotze (2026) p. 25", "EK26 p. 25", "facts D6 (cited)")
  c2 <- logv(paste0("A11.interest_years.", k), sprintf("%d of %d", iy[[k]], yrs_r3[[k]]), iy[[k]], "years with interest charged, of years with an account", "1686-1825", f_ay,
             "interest_charged_rixdollars > 0 (count reproduced); years with an account from R3 sec. 6", "facts D2")
  c3 <- logv(paste0("A11.balance1795.", k), ifelse(b95[[k]] > 0, fmt0(b95[[k]]), "--"), b95[[k]], "post-1744 guilders, 1 January 1795", "1795", f_ay, "opening_balance_checked_const_unit", "facts D3")
  logv(paste0("A11.balance1825.", k), fmt0(b25[[k]]), b25[[k]], "post-1744 guilders, closing 1825", "1825", f_ay, "closing_balance_checked_const_unit", "facts D4")
  paste0(lab[[k]], " & ", c1, " & ", c2, " & ", c3, " & ", outcome[[k]], " \\\\")
})
logv("A11.total1795", sprintf("%s (%s rd, %s%% of capital)", fmt0(tot95), fmt0(tot95_rd), fmt0(100 * tot95_rd / cap95)), tot95, "post-1744 guilders", "1795", f_ay, "sum of opening balances", "facts D3")

tex <- c(
  "\\begin{table}[htbp]", "\\centering",
  "\\caption*{Table A11. Loans to the country deaconries, 1717--1825}",
  "\\label{tab:country-deaconries}", "\\small", "\\setlength{\\tabcolsep}{4pt}",
  "\\begin{tabular}{@{}>{\\raggedright\\arraybackslash}p{0.17\\textwidth}>{\\centering\\arraybackslash}p{0.11\\textwidth}>{\\centering\\arraybackslash}p{0.12\\textwidth}>{\\centering\\arraybackslash}p{0.12\\textwidth}>{\\raggedright\\arraybackslash}p{0.34\\textwidth}@{}}",
  "\\toprule",
  "Deaconry & Allowed 1717--21 (f) & Years charged interest & Owed on 1 Jan.\\ 1795 (f) & What became of the debt \\\\", "\\midrule",
  unname(rows),
  row("All four", c("", "", fmt0(tot95), sprintf("%s rixdollars, %s per cent of the fund's capital in 1795", fmt0(tot95_rd), fmt0(100 * tot95_rd / cap95)))),
  "\\bottomrule", "\\end{tabular}",
  notes_block(paste0(
    "Debtor accounts, ledgers GEM-K 1347--1365. Amounts before 1744 are in guilders at 3 per rixdollar, from 1744 at 2.4. Allowances: the Council of Policy's, at the congregations' request (Kotz\\'e 2026, p. 25). ",
    "Years charged interest, of years with an account, from the independent verification (round 3), reproduced on the final ledger. The two exceptions are a Drakenstein f2,000 at 6 per cent in 1719, beside f4,000 \\textit{sonder interest}, and a separate Stellenbosch f2,400 at 6 per cent in 1822--24. ",
    "Interest-free loans explain about half of the gap between interest charged and 6 per cent of capital (Table A2)."))
  , "\\end{table}")
writeLines(tex, file.path(EXH, "tableA11_country_deaconries.tex"))
write_values("values_tableA11.csv")
message("Table A11 written.")
