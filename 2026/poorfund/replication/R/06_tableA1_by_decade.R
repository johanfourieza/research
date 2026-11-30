# ============================================================================
# 06_tableA1_by_decade.R -- appendix Table A1: the loan book by decade
# ----------------------------------------------------------------------------
# Rebuilt files (read only):
#   debtor_account_years_v3.csv          ledger years
#   fund_concentration_v3.csv            private debtors, private book
#   fund_series_real_v3.csv              capital on 1 January; interest / capital;
#                                        interest / interest-bearing loans
#   fund_deaconry_loans_v3.csv           country-deaconry share of the book
#   fund_new_lending_by_decade_v3.csv    new cash lending / book (mean of years),
#                                        new loans and ledger takeovers per year
#   loans_real_v3.csv + register_entry_classification_v3.csv  register takeover share
# Verifier file: round3/r3_arrears_by_decade.csv (share missing a whole year)
# Output: exhibits/tableA1_loan_by_decade.tex; values/values_tableA1.csv;
#         values/tableA1_by_decade.csv (all columns, unrounded)
# ============================================================================

source(file.path("replication", "R", "00_setup.R"))

f_day  <- file.path(V3, "debtor_account_years_v3.csv")
f_conc <- file.path(V3, "fund_concentration_v3.csv")
f_fund <- file.path(V3, "fund_series_real_v3.csv")
f_dea  <- file.path(V3, "fund_deaconry_loans_v3.csv")
f_newd <- file.path(V3, "fund_new_lending_by_decade_v3.csv")
f_reg  <- file.path(V3, "register_entry_classification_v3.csv")
f_loan <- file.path(V3, "loans_real_v3.csv")
f_arr  <- file.path(VER3, "r3_arrears_by_decade.csv")

dec <- function(y) floor(y / 10) * 10
d <- rc(f_day) %>% filter(!institutional_debtor, !ledger_fragment) %>% distinct(year) %>%
  mutate(decade = dec(year)) %>% count(decade, name = "ly")
conc <- rc(f_conc) %>% mutate(decade = dec(year)) %>% group_by(decade) %>%
  summarise(deb = mean(private_debtors), book = mean(total_rixdollars), .groups = "drop")
fund <- rc(f_fund) %>% mutate(decade = dec(year)) %>% group_by(decade) %>%
  summarise(cap = mean(capital_opening_checked_rixdollars, na.rm = TRUE),
            yc = mean(yield_interest_capital_const_unit, na.rm = TRUE),
            yb = mean(yield_interest_bearing_loans_const_unit, na.rm = TRUE), .groups = "drop") %>%
  mutate(across(c(cap, yc, yb), ~ ifelse(is.nan(.x), NA, .x)))
dea <- rc(f_dea) %>% group_by(year) %>% summarise(sh = sum(share_of_known_loan_book), .groups = "drop") %>%
  mutate(decade = dec(year)) %>% group_by(decade) %>% summarise(dsh = mean(sh), .groups = "drop")
newd <- rc(f_newd) %>% transmute(decade, new = new_lending_share_book, new_py = new_n / ledger_years,
                                 tko_py = takeover_n / ledger_years)
reg <- rc(f_reg) %>% select(-year, -amount_rixdollars) %>% bind_cols(rc(f_loan) %>% select(year)) %>%
  filter(!is.na(year), year >= 1685, year <= 1825) %>% mutate(decade = dec(year)) %>%
  group_by(decade) %>%
  summarise(n_new = sum(classification == "new advance"), n_tk = sum(classification == "takeover of an existing debt"),
            .groups = "drop") %>% mutate(tk = n_tk / (n_new + n_tk))
arr <- rc(f_arr) %>% select(decade, missed = r3_share_missed_entirely)

A1 <- tibble(decade = seq(1680, 1820, 10)) %>% left_join(d, by = "decade") %>%
  left_join(conc, by = "decade") %>% left_join(fund, by = "decade") %>% left_join(dea, by = "decade") %>%
  left_join(newd, by = "decade") %>% left_join(reg, by = "decade") %>% left_join(arr, by = "decade") %>%
  mutate(new = ifelse(decade %in% c(1680, 1700), NA, new),       # advances not usable (round 3/4)
         new_py = ifelse(decade %in% c(1680, 1700), NA, new_py),
         missed = ifelse(decade < 1720, NA, missed),               # charges before 1719 misparsed
         tk = ifelse(n_new + n_tk < 5, NA, tk))
write_csv(A1, file.path(VALS, "tableA1_by_decade.csv"))

cols <- list(ly = list(fmt0, f_day, "distinct year"), deb = list(fmt0, f_conc, "private_debtors (mean)"),
             book = list(fmt0, f_conc, "total_rixdollars (mean)"), cap = list(fmt0, f_fund, "capital_opening_checked_rixdollars (mean)"),
             yc = list(pct1, f_fund, "yield_interest_capital_const_unit (mean)"), yb = list(pct1, f_fund, "yield_interest_bearing_loans_const_unit (mean)"),
             dsh = list(pct0, f_dea, "share_of_known_loan_book (summed by year, mean)"), new = list(pct1, f_newd, "new_lending_share_book"),
             new_py = list(fmt1, f_newd, "new_n / ledger_years"), tk = list(pct0, f_reg, "classification (takeover / (new + takeover))"),
             missed = list(pct0, f_arr, "r3_share_missed_entirely"))
lines <- character(0)
for (i in seq_len(nrow(A1))) {
  r <- A1[i, ]
  vals <- sapply(names(cols), function(k) {
    out <- cols[[k]][[1]](r[[k]])
    if (!is.na(r[[k]])) logv(sprintf("A1.%s.%ss", k, r$decade), out, r[[k]], k, paste0(r$decade, "s"), cols[[k]][[2]], cols[[k]][[3]])
    out
  })
  lines <- c(lines, paste0(r$decade, "s & ", paste(vals, collapse = " & "), " \\\\"))
}

# ---- note numbers added 20 Nov 2026 (NUMBERS_MOVED.md: F2, F4, M1, M2, K12, N3) ----
f_j70 <- file.path(V3, "ledger_1770_openings_v3.csv")
j70 <- rc(f_j70); n1770 <- nrow(j70); bk1770 <- sum(j70$opening_balance_checked_rixdollars, na.rm = TRUE)
stopifnot(n1770 == 51, round(bk1770) == 83577)
logv("A1.note.journal1770", sprintf("%d / %s", n1770, fmt0(bk1770)), bk1770, "debtors / rd, opening 1 January 1770", "1770", f_j70, "rows; opening_balance_checked_rixdollars", "facts F4")
lr <- rc(f_loan) %>% filter(!is.na(year), year >= 1686, year <= 1825) %>% mutate(dec = floor(year / 10) * 10)
md <- lr %>% group_by(dec) %>% summarise(m = median(amount_rixdollars), .groups = "drop")
k12 <- c("1730s-50s" = unique(round(md$m[md$dec %in% 1730:1750])), "1760s-70s" = unique(round(md$m[md$dec %in% 1760:1770])))
k12_lo <- min(md$m[md$dec >= 1780]); k12_hi <- max(md$m[md$dec >= 1780])
stopifnot(length(k12) == 2, k12[["1730s-50s"]] == 667, k12[["1760s-70s"]] == 1333, round(k12_lo) == 2000, round(k12_hi, -1) == 2750)
logv("A1.note.median_entry", sprintf("%s; %s; %s-%s", fmt0(k12[1]), fmt0(k12[2]), fmt0(k12_lo), fmt0(rnd(k12_hi, -1))), paste(round(md$m), collapse = "/"),
     "rd, median register entry by decade", "1730s-1820s", f_loan, "amount_rixdollars (median by decade)", "facts K12 (R3 sec. 7)")
nd <- rc(f_newd) %>% filter(decade >= 1800) %>% mutate(py = new_rixdollars / ledger_years)
n3_lo <- rnd(min(nd$py), -2); n3_hi <- rnd(max(nd$py), -2)
logv("A1.note.new_rd_per_year_after1800", sprintf("%s-%s", fmt0(n3_lo), fmt0(n3_hi)), paste(round(nd$py), collapse = "/"), "rd of new cash advances per ledger year",
     "1800s-1820s", f_newd, "new_rixdollars / ledger_years", "facts N3 had 3,700-6,500 (R3 sec. 3.2, earlier build: 3,697 / 6,550 / 5,481); rebuild printed (new lending rule)")
logv("A1.note.transcription", "250 documents; about 616,000 words", 616000, "documents; words", "GEM-K 1341-1365", "SUB l.321-336", "submitted paper", "facts F2")

tex <- c(
  "\\begin{table}[htbp]", "\\centering",
  "\\caption*{Table A1. The loan book by decade, 1680s--1820s}",
  "\\label{tab:loan-decade}", "\\scriptsize", "\\setlength{\\tabcolsep}{3pt}",
  "\\resizebox{\\textwidth}{!}{%", "\\begin{tabular}{@{}lrrrrrrrrrrr@{}}", "\\toprule",
  " & Ledger & Private & Private & Capital, & \\multicolumn{2}{c}{Interest, \\% of} & Deaconry & New & New & Take- & Missed \\\\",
  "\\cmidrule(lr){6-7}",
  "Decade & years & debtors & book & 1 Jan. & capital & int.-bearing & share, \\% & lending, \\% & loans/yr & overs, \\% & interest, \\% \\\\",
  "\\midrule", lines, "\\bottomrule", "\\end{tabular}}",
  notes_block(paste0(
    "Ledgers GEM-K 1342--1365 (the transcription of GEM-K 1341--1365 runs to 250 documents, about 616,000 words) and loan register; decade means over surviving ledger years (missing 1696--1700, 1726--30, 1760--62, 1765, 1768--70, 1781--85). ",
    "The 1770 journal gives only the opening balances of 1 January 1770 (", n1770, " debtors, ", fmt0(bk1770), " rixdollars) and two write-offs. ",
    "Rixdollars, nominal: guilders at 3 per rixdollar before 1744, 2.4 from 1744; after 1795 depreciated paper money. ",
    "Median register entry: ", fmt0(k12[["1730s-50s"]]), " rixdollars in the 1730s--1750s, ", fmt0(k12[["1760s-70s"]]), " in the 1760s--1770s and ",
    fmt0(k12_lo), "--", fmt0(rnd(k12_hi, -1)), " from the 1780s. After 1800 new cash advances came to about ", fmt0(n3_lo), "--", fmt0(n3_hi), " rixdollars a year. ",
    "Private debtors and book exclude church bodies and other institutions. Interest is accrued, not cash. ",
    "Deaconry share: interest-free loans to country deaconries as a share of the loan book. ",
    "New lending: new cash advances to private debtors as a share of the private book, mean of annual ratios; the 1680s and 1700s are not usable (advances misparsed); the 1770s include two advances restored by the round-4 verification (61,367 rd in the decade); the 1680s book adds one 1686 balance (f1,613:10) that the transcription leaves blank but both of the account's totals give. ",
    "Takeovers: register takeovers as a share of new advances plus takeovers (carried balances excluded); blank where fewer than five entries. ",
    "Missed interest: share of assessable debtor-years in which no part of the year's interest was paid (independent verification); nothing before 1719 is usable."))
  , "\\end{table}")
tex <- sub("^\\\\footnotesize\\\\textit\\{Notes:\\}", "\\\\scriptsize\\\\textit{Notes:}", tex)   # 20 Nov 2026: longer note must fit one page
writeLines(tex, file.path(EXH, "tableA1_loan_by_decade.tex"))
write_values("values_tableA1.csv")
message("Table A1 written.")
