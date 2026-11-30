# ============================================================================
# 14_facts_values.R -- facts-sheet numbers that appear in no exhibit
# ----------------------------------------------------------------------------
# Part 1 (ported unchanged from v1 07_extra_facts.R): income composition,
#   interest against relief, the 1722 account, Kotze's capital benchmarks,
#   register and ledger coverage, real return by regime.
#   Inputs: fund_series_real_v3.csv, loans_real_v3.csv, debtor_account_years_v3.csv,
#   fund_series_real_by_regime_v3.csv (all rebuilt; values identical to v1).
# Part 2 (new): numbers from the final rebuild used by the facts sheet:
#   fund_accrued_interest_stock_v3.csv (A11, A12), fund_lifetime_stockflow_bounds_v3.csv
#   (C1, C2), fund_loss_upper_bounds_v3.csv (L3, L5), fund_new_lending_by_decade_v3.csv
#   (N1, N2), ledger_round4_47_relink_recheck_v3.csv (L6), fund_arrears_takeover_test_v3.csv (T7).
# Output: values/values_facts.csv (columns as every values file; the old-style
#   rows put the whole source description in source_column).
# ============================================================================

source(file.path("replication", "R", "00_setup.R"))
logo <- function(id, value, unit, period, source = "", note = "") {
  logv(id, value, value, unit, period, file.path(V3, sub(":.*$", "", sub(" .*$", "", source))), source, note)
}

f <- rc(file.path(V3, "fund_series_real_v3.csv"))
inc_cols <- c("alms", "interest", "graves", "poor_boxes", "legacies", "seat_rent",
              "fines", "house_rent", "manumission_fees")
g <- f %>% select(year, all_of(paste0("income_", inc_cols, "_const_unit")),
                  relief_spending_const_unit, capital_opening_checked_const_unit,
                  capital_closing_checked_const_unit, capital_stated_debit_total_const_unit) %>%
  rename_with(~ sub("_const_unit$", "", sub("^income_", "", .x)))
g <- g %>% mutate(total = rowSums(across(all_of(inc_cols)), na.rm = TRUE),
                  n_obs = rowSums(!is.na(across(all_of(inc_cols)))),
                  int_share = interest / total,
                  cover = interest / relief_spending) %>%
  filter(!is.na(interest), total > 0)
blk <- function(a, b) g %>% filter(year >= a, year <= b)
for (p in list(c(1704, 1804), c(1701, 1749), c(1750, 1794), c(1795, 1825), c(1805, 1825))) {
  x <- blk(p[1], p[2])
  lab <- paste(p, collapse = "-")
  logo(paste0("X.interest_share_income.", lab), round(100 * mean(x$int_share), 1), "per cent of recorded income (mean of years)", lab,
       "fund_series_real_v3.csv income_* columns (alms, interest, graves, poor boxes, legacies, seat rent, fines, house rent, manumission fees)",
       sprintf("%d years; range %.0f-%.0f; income_other (ornaments stock) and profit/loss excluded", nrow(x), 100 * min(x$int_share), 100 * max(x$int_share)))
  y <- x %>% filter(!is.na(cover))
  logo(paste0("X.interest_over_relief.", lab), round(mean(y$cover), 2), "ratio (mean of years)", lab, "income_interest / relief_spending",
       sprintf("%d years; interest exceeded relief in %d", nrow(y), sum(y$cover > 1)))
}
r22 <- f %>% filter(year == 1722)
logo("X.1722.interest_transcribed", round(r22$income_interest_const_unit / 0.8, 1), "pre-1744 guilders", 1722, "fund_series_real_v3.csv", "matches audited account f4,411")
logo("X.1722.relief_transcribed", round(r22$relief_spending_const_unit / 0.8, 1), "pre-1744 guilders", 1722, "fund_series_real_v3.csv", "audited f4,933")
logo("X.1722.capital_opening_transcribed", round(r22$capital_opening_checked_const_unit / 0.8, 1), "pre-1744 guilders", 1722, "fund_series_real_v3.csv", "audited f151,637")

# Kotze's benchmarks: f232,230 (1741) and f357,660 (end of Company rule)
for (y in c(1740, 1741, 1795)) {
  r <- f %>% filter(year == y)
  fac <- ifelse(y < 1744, 0.8, 1)
  logo(paste0("X.capital.", y), sprintf("open %.0f / close %.0f / Somma %.0f transcribed guilders; close %.0f rd",
                                         r$capital_opening_checked_const_unit / fac, r$capital_closing_checked_const_unit / fac,
                                         r$capital_stated_debit_total_const_unit / fac, r$capital_closing_checked_rixdollars),
       "", y, "fund_series_real_v3.csv: capital_*_checked, capital_stated_debit_total")
}
c41 <- f$capital_closing_checked_rixdollars[f$year == 1741]
c95 <- f$capital_closing_checked_rixdollars[f$year == 1795]
logo("X.kotze_growth_guilders", round(100 * (357660 / 232230 - 1), 1), "per cent", "1741-1795", "Kotze (2026) benchmarks as printed")
logo("X.kotze_growth_rd", round(100 * ((357660 / 2.4) / (232230 / 3) - 1), 1), "per cent", "1741-1795", "Kotze benchmarks converted at 3 and 2.4 per rd")
logo("X.capital_growth_rd_1741_1795_closing", round(100 * (c95 / c41 - 1), 1), "per cent", "1741-1795", "capital_closing_checked_rixdollars")

# Register coverage
l <- rc(file.path(V3, "loans_real_v3.csv"))
logo("X.register.rows", nrow(l), "entries", "", "loans_real_v3.csv")
logo("X.register.after1825", sum(l$year > 1825 & l$year < 1900, na.rm = TRUE), "entries", "1826-1829", "loans_real_v3.csv")
logo("X.register.undated_or_1916", sum(is.na(l$year) | l$year > 1900), "entries", "", "loans_real_v3.csv")

# Ledger coverage
d <- rc(file.path(V3, "debtor_account_years_v3.csv"))
yrs <- sort(unique(d$year[!d$ledger_fragment]))
logo("X.ledger.years_with_accounts", length(yrs), "years", "1686-1825", "debtor_account_years_v3.csv", paste("missing:", paste(setdiff(1686:1825, yrs), collapse = ",")))
logo("X.ledger.capital_years", sum(!is.na(f$capital_opening_checked_rixdollars) & f$year <= 1825), "years with checked opening capital", "1686-1825", "fund_series_real_v3.csv")

# Real rate of return: nominal yield deflated, by regime (from the build)
rr <- rc(file.path(V3, "fund_series_real_by_regime_v3.csv")) %>%
  filter(unit_treatment == "constant_post1744_units", metric %in% c("real_return_capital", "nominal_yield_capital", "relief_spending_real"))
for (i in seq_len(nrow(rr))) logo(paste0("X.regime.", rr$metric[i], ".", rr$regime[i]),
                                  ifelse(grepl("relief", rr$metric[i]), round(rr$point[i] / 2.4), round(100 * rr$point[i], 2)),
                                  ifelse(grepl("relief", rr$metric[i]), "1770s rd a year", "per cent"),
                                  paste(rr$start[i], rr$end[i], sep = "-"), "fund_series_real_by_regime_v3.csv (constant units)",
                                  sprintf("n years %d; 5-95 %.3f-%.3f (fractions or const guilders)", rr$n_years[i], rr$q05[i], rr$q95[i]))

# ---------------------------- Part 2: rebuild facts ----------------------------
f_acc <- file.path(V3, "fund_accrued_interest_stock_v3.csv")
acc <- rc(f_acc) %>% filter(year %in% c(1750, 1775, 1795, 1810, 1825))
for (i in seq_len(nrow(acc))) logv(paste0("FS.accrued_overdue.", acc$year[i]), sprintf("%s / %s", pct1(acc$accrued_share[i]), pct1(acc$overdue_share[i])),
                                  sprintf("%.4f / %.4f", acc$accrued_share[i], acc$overdue_share[i]), "accrued / overdue interest, share of covered private book", acc$year[i], f_acc,
                                  "accrued_share, overdue_share", sprintf("coverage %.0f%%; book %s rd; overdue whole book %s rd", 100 * acc$coverage[i], fmt0(acc$book_rd[i]), fmt0(acc$implied_overdue_whole_book[i])))
f_life <- file.path(V3, "fund_lifetime_stockflow_bounds_v3.csv")
life <- rc(f_life)
for (i in seq_len(nrow(life))) logv(paste0("FS.lifetime.", life$period[i]), sprintf("%s-%s", pct1(life$conditional_cash_lower[i]), pct1(life$conditional_eventual_upper[i])),
                                   sprintf("%.4f / %.4f", life$conditional_cash_lower[i], life$conditional_eventual_upper[i]), "lifetime collection envelope", life$period[i], f_life,
                                   "conditional_cash_lower, conditional_eventual_upper", sprintf("charges %s rd (observed %s + imputed %s)", fmt0(life$total_charge_rd[i]), fmt0(life$observed_charge_rd[i]), fmt0(life$imputed_gap_charge_rd[i])))
f_ub <- file.path(V3, "fund_loss_upper_bounds_v3.csv")
ub <- rc(f_ub)
for (i in seq_len(nrow(ub))) logv(sprintf("FS.loss.%s.%s", ub$bound[i], ub$period[i]), sprintf("%s rd; %s%% of principal; %s%% of book a year", fmt0(ub$loss_rd[i]), fmt2(100 * ub$loss_per_advance[i]), fmt3(100 * ub$loss_per_book_year[i])),
                                 ub$loss_rd[i], "rd; shares", ub$period[i], f_ub, "loss_rd, loss_per_advance, loss_per_book_year",
                                 sprintf("advances %s rd; book-years %s rd", fmt0(ub$advances_rd[i]), fmt0(ub$book_years_rd[i])))
f_nd <- file.path(V3, "fund_new_lending_by_decade_v3.csv")
nd <- rc(f_nd)
for (i in seq_len(nrow(nd))) logv(paste0("FS.new_lending.", nd$decade[i], "s"), pct1(nd$new_lending_share_book[i]), nd$new_lending_share_book[i], "new cash lending / private book, mean of years", paste0(nd$decade[i], "s"), f_nd,
                                 "new_lending_share_book", sprintf("%s rd in %d ledgers; %d new loans; register takeover share %s%%; %s", fmt0(nd$new_rixdollars[i]), nd$ledger_years[i], nd$new_n[i], pct0(nd$register_takeover_share_n[i]), nd$quality[i]))
f_47 <- file.path(V3, "ledger_round4_47_relink_recheck_v3.csv")
if (file.exists(f_47)) {
  r47 <- rc(f_47)
  st <- names(r47)[str_detect(names(r47), "status|outcome|decision|result")][1]
  if (!is.na(st)) { tb <- table(r47[[st]]); for (k in names(tb)) logv(paste0("FS.relink47.", k), tb[[k]], tb[[k]], "unknown-exit candidates", "1719-1825", f_47, st) }
}
f_tt <- file.path(V3, "fund_arrears_takeover_test_v3.csv")
if (file.exists(f_tt)) {
  tt <- rc(f_tt)
  write_csv(tt, file.path(VALS, "facts_arrears_takeover_test_copy.csv"))
}
write_values("values_facts.csv")
message("Facts values written.")
