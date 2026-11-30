# ============================================================================
# 01_table1_loan.R -- Table 1: the loan by period (Panels A terms, B arrears /
# collection / loss / return, C exits)
# ----------------------------------------------------------------------------
# Rule for every cell: the independently verified figure is printed unless the
# rebuild demonstrably corrects it (EXHIBIT_SPEC / facts sheet); each cell's
# source file and column is logged to code/values/values_table1.csv, and the
# rebuild-vs-verifier comparison to code/values/reconcile_table1.csv.
#
# Rebuilt build files (Codex, final rebuild 19 Nov 2026), read only:
#   debtor_account_years_v3.csv       surviving ledger years
#   fund_concentration_v3.csv         private debtors, private book
#   loans_real_v3.csv + register_entry_classification_v3.csv  register sizes, types
#   fund_series_real_v3.csv           interest as % of capital / interest-bearing loans
#   fund_deaconry_loans_v3.csv        country-deaconry share of the book
#   fund_new_lending_by_year_v3.csv   new cash lending / private book
#   fund_annual_payment_measures_v3.csv, fund_annual_shortfall_return_rates_v3.csv
#   fund_writeoffs_v3.csv, fund_loss_rates_v3.csv, fund_loss_upper_bounds_v3.csv
#   fund_lifetime_stockflow_bounds_v3.csv, fund_realised_irr_spells_v3.csv
#   fund_overdue_before_exit_detail_v3.csv, debtor_duration_sensitivity_v3.csv
# Verifier files, read only:
#   round3/r3_arrears_by_period_ci.csv, r3_exit_distribution_reweighted.csv,
#   r3_km_results.csv; round4_collection/irr_bound_all_cash_origin_spells.csv,
#   accrued_before_exit_by_mode.csv; code/inputs_report_values.csv (numbers
#   that exist only in the verification reports, with section references)
# Output: exhibits/table1_loan.tex; code/values/values_table1.csv;
#         code/values/reconcile_table1.csv
# ============================================================================

source(file.path("replication", "R", "00_setup.R"))

f_day   <- file.path(V3, "debtor_account_years_v3.csv")
f_conc  <- file.path(V3, "fund_concentration_v3.csv")
f_loans <- file.path(V3, "loans_real_v3.csv")
f_reg   <- file.path(V3, "register_entry_classification_v3.csv")
f_fund  <- file.path(V3, "fund_series_real_v3.csv")
f_dea   <- file.path(V3, "fund_deaconry_loans_v3.csv")
f_newy  <- file.path(V3, "fund_new_lending_by_year_v3.csv")
f_pay   <- file.path(V3, "fund_annual_payment_measures_v3.csv")
f_ret   <- file.path(V3, "fund_annual_shortfall_return_rates_v3.csv")
f_wo    <- file.path(V3, "fund_writeoffs_v3.csv")
f_loss  <- file.path(V3, "fund_loss_rates_v3.csv")
f_ub    <- file.path(V3, "fund_loss_upper_bounds_v3.csv")
f_life  <- file.path(V3, "fund_lifetime_stockflow_bounds_v3.csv")
f_irr   <- file.path(V3, "fund_realised_irr_spells_v3.csv")
f_fv    <- file.path(V3, "fund_irr_face_value_spells_v3.csv")
f_ovd   <- file.path(V3, "fund_overdue_before_exit_detail_v3.csv")
f_dur   <- file.path(V3, "debtor_duration_sensitivity_v3.csv")
f_arr   <- file.path(VER3, "r3_arrears_by_period_ci.csv")
f_exit  <- file.path(VER3, "r3_exit_distribution_reweighted.csv")
f_km    <- file.path(VER3, "r3_km_results.csv")
f_virr  <- file.path(VER4, "irr_bound_all_cash_origin_spells.csv")
f_vovd  <- file.path(VER4, "accrued_before_exit_by_mode.csv")
f_rep   <- file.path(RESULTS, "inputs_report_values.csv")

rep <- rc(f_rep)
repv <- function(k) rep$value[rep$key == k]
recon <- list()
rec <- function(item, period, printed, verifier, rebuild, choice, why) {
  recon[[length(recon) + 1]] <<- tibble(item = item, period = period, printed = printed,
    verifier = as.character(verifier), rebuild = as.character(rebuild), printed_source = choice, reason = why)
}
pmap3 <- c("pre-1750" = "Before 1750", "1719-1749" = "Before 1750", "1750-1794" = "1750-1794",
           "1795-1825" = "1795-1825")

# ---------------------------------------------------------------------------
# Panel A: scale and terms (rebuild)
# ---------------------------------------------------------------------------
d <- rc(f_day) %>% filter(!institutional_debtor, !ledger_fragment)
ly <- d %>% distinct(year) %>% mutate(period = period3(year)) %>% count(period, name = "ledger_years")

conc <- rc(f_conc) %>% mutate(period = period3(year)) %>% filter(!is.na(period)) %>%
  group_by(period) %>% summarise(debtors = mean(private_debtors), book = mean(total_rixdollars), .groups = "drop")

reg <- rc(f_reg) %>% mutate(register_row_id = row_number())
loans <- rc(f_loans) %>% mutate(register_row_id = row_number())
# Row order is shared; year and amount are taken from loans_real_v3.csv (the
# re-parse of Loans.xlsx whose medians the round-3 verifier reproduced). The
# classification file differs in one amount (Oelofsz 1709, "600 + 180") and
# leaves three 1685-86 years blank.
stopifnot(nrow(reg) == nrow(loans), all(reg$year == loans$year, na.rm = TRUE))
reg <- reg %>% select(-year, -amount_rixdollars) %>%
  bind_cols(loans %>% select(year, amount_rixdollars)) %>% filter(!is.na(year), year >= 1685, year <= 1825) %>%
  mutate(period = period3(year),
         class = recode(classification, "new advance" = "new", "takeover of an existing debt" = "takeover",
                        "opening balance carried from an earlier book" = "carried", "unclear" = "unclear"))
regp <- reg %>% group_by(period) %>%
  summarise(n_all = sum(!is.na(amount_rixdollars)), med_all = median(amount_rixdollars, na.rm = TRUE),
            n_newamt = sum(class == "new" & !is.na(amount_rixdollars)),
            med_new = median(amount_rixdollars[class == "new"], na.rm = TRUE),
            n_new = sum(class == "new"), n_tk = sum(class == "takeover"), n_unc = sum(class == "unclear"),
            n_car = sum(class == "carried"), .groups = "drop") %>%
  mutate(tk = n_tk / (n_new + n_tk), tk_lo = n_tk / (n_new + n_tk + n_unc),
         tk_hi = (n_tk + n_unc) / (n_new + n_tk + n_unc))

fund <- rc(f_fund) %>% mutate(period = period3(year)) %>% filter(!is.na(period))
yld <- fund %>% group_by(period) %>%
  summarise(ycap = mean(yield_interest_capital_const_unit, na.rm = TRUE),
            ycap_n = sum(!is.na(yield_interest_capital_const_unit)),
            ycap_min = min(yield_interest_capital_const_unit, na.rm = TRUE),
            ycap_max = max(yield_interest_capital_const_unit, na.rm = TRUE),
            yib = mean(yield_interest_bearing_loans_const_unit, na.rm = TRUE), .groups = "drop")

dea <- rc(f_dea) %>% group_by(year) %>% summarise(sh = sum(share_of_known_loan_book), .groups = "drop") %>%
  mutate(period = period3(year)) %>% group_by(period) %>%
  summarise(dmean = mean(sh), dmax = max(sh), dmax_year = year[which.max(sh)], .groups = "drop")

newy <- rc(f_newy) %>% filter(!(decade %in% c(1680, 1700))) %>% mutate(period = period3(year)) %>%
  group_by(period) %>% summarise(newsh = mean(new_lending_share_book), new_years = n(),
                                 new_n = mean(new_n), .groups = "drop")

A <- tibble(period = factor(per_levels, levels = per_levels)) %>%
  left_join(ly, by = "period") %>% left_join(conc, by = "period") %>% left_join(regp, by = "period") %>%
  left_join(yld, by = "period") %>% left_join(dea, by = "period") %>% left_join(newy, by = "period")

# ---------------------------------------------------------------------------
# Panel B: arrears, collection, loss, return
# ---------------------------------------------------------------------------
arr <- rc(f_arr) %>% filter(measure == "missed") %>% mutate(period = pmap3[period])
pay <- rc(f_pay) %>% mutate(period = pmap3[period])
ret <- rc(f_ret) %>% mutate(period = pmap3[period])

wo <- rc(f_wo) %>% filter(count_in_loss_total) %>%
  mutate(net = amount_checked_rixdollars - coalesce(recovered_checked_rixdollars, 0),
         positive = amount_checked_rixdollars > 0, period = period3(year))
stopifnot(sum(wo$positive) == 16, abs(sum(wo$net) - 3701.0417) < 0.01)
wop <- wo %>% group_by(period) %>% summarise(entries = sum(positive), net = sum(net), .groups = "drop")
# debtors: Debits (1758) has two entries (balance and interest)
wo_debtors <- wo %>% filter(positive) %>%
  distinct(loss_debtor) %>% nrow()
stopifnot(wo_debtors == 15)

loss <- rc(f_loss) %>% mutate(period = pmap3[period]) %>% filter(!is.na(period))
ub <- rc(f_ub)
ubA <- ub %>% filter(period == "1719-1825", bound == "A")
ubB <- ub %>% filter(period == "1719-1825", bound == "B")
life <- rc(f_life) %>% filter(period == "1719-1825")

irr <- rc(f_irr) %>% filter(eligible) %>% mutate(period = pmap3[entry_period])
irrp <- irr %>% filter(!is.na(period)) %>% group_by(period) %>%
  summarise(eligible = n(), n = sum(!is.na(nominal_irr)), med = median(nominal_irr, na.rm = TRUE), .groups = "drop")
irr_pre1719 <- irr %>% filter(entry_period == "before 1719")
virr <- rc(f_virr) %>% mutate(period = pmap3[entry_period])
vfv <- virr %>% filter(!qualified_codex, !is.na(period)) %>% group_by(period) %>%
  summarise(n = sum(!is.na(irr)), med = median(irr, na.rm = TRUE),
            q25 = quantile(irr, .25, na.rm = TRUE), q75 = quantile(irr, .75, na.rm = TRUE), .groups = "drop")
vq <- virr %>% filter(qualified_codex, !is.na(period)) %>% group_by(period) %>%
  summarise(n = sum(!is.na(irr)), med = median(irr, na.rm = TRUE), .groups = "drop")
fv <- rc(f_fv) %>% filter(!qualified_cash) %>% mutate(period = pmap3[entry_period]) %>% filter(!is.na(period)) %>%
  group_by(period) %>% summarise(n = sum(!is.na(nominal_irr)), med = median(nominal_irr, na.rm = TRUE), .groups = "drop")

km <- rc(f_km)
v4 <- km %>% filter(str_starts(variant, "V4 relinked")) %>% mutate(period = pmap3[group])
v4b <- km %>% filter(str_starts(variant, "V4b")) %>% mutate(period = pmap3[group])
dur <- rc(f_dur) %>% filter(variant %in% c("V4", "V4b"), unit == "debtor spell") %>% mutate(period = pmap3[entry_period])

# ---------------------------------------------------------------------------
# Panel C: exits (verifier) and overdue at exit
# ---------------------------------------------------------------------------
ex <- rc(f_exit) %>% filter(variant == "A_main") %>% mutate(period = pmap3[period])
vovd <- rc(f_vovd)
ovd <- rc(f_ovd) %>% filter(year >= 1719) %>% mutate(period = period3(year))
ovd_all <- ovd %>% group_by(mode) %>% summarise(n = n(), assessed = sum(!is.na(overdue_years)),
                                                mean = mean(overdue_years, na.rm = TRUE), .groups = "drop")
ovd_per <- ovd %>% filter(!is.na(period)) %>% group_by(period, mode) %>%
  summarise(assessed = sum(!is.na(overdue_years)), mean = mean(overdue_years, na.rm = TRUE), .groups = "drop")
perm_p <- function(p) {   # rebuild: one-sided permutation p, cash-repaid mean minus taken-over mean
  z <- ovd %>% filter(period == p, mode %in% c("repaid in cash", "taken over"), !is.na(overdue_years))
  a <- z$overdue_years[z$mode == "taken over"]; b <- z$overdue_years[z$mode == "repaid in cash"]
  obs <- mean(b) - mean(a); v <- c(a, b); set.seed(20261119)
  mean(replicate(10000, { s <- sample(v); mean(s[-seq_along(a)]) - mean(s[seq_along(a)]) >= obs }))
}
ovd_p <- setNames(sapply(per_levels, perm_p), per_levels)

# ---------------------------------------------------------------------------
# Cells
# ---------------------------------------------------------------------------
gp <- function(df, p, col) df[[col]][df$period == p]
cells <- list()
for (p in per_levels) {
  c <- list()
  c$years   <- logv(paste0("T1.A.years.", p), fmt0(gp(A, p, "ledger_years")), gp(A, p, "ledger_years"), "ledger years", p, f_day, "distinct year (private, non-fragment rows)")
  c$debtors <- logv(paste0("T1.A.debtors.", p), fmt0(gp(A, p, "debtors")), gp(A, p, "debtors"), "debtors, mean of years", p, f_conc, "private_debtors")
  c$book    <- logv(paste0("T1.A.book.", p), fmt0(gp(A, p, "book")), gp(A, p, "book"), "rd nominal, mean of years", p, f_conc, "total_rixdollars")
  c$med     <- logv(paste0("T1.A.median_entry.", p), fmt0(gp(A, p, "med_all")), gp(A, p, "med_all"), "rd nominal", p, f_loans, "amount_rixdollars (median)", paste("n =", gp(A, p, "n_all")))
  c$mednew  <- logv(paste0("T1.A.median_new.", p), fmt0(gp(A, p, "med_new")), gp(A, p, "med_new"), "rd nominal", p, paste(rel(f_reg), "+", rel(f_loans)), "classification == new advance; amount_rixdollars (median)", paste("n =", gp(A, p, "n_newamt")))
  c$ycap    <- logv(paste0("T1.A.int_capital.", p), pct1(gp(A, p, "ycap")), gp(A, p, "ycap"), "per cent, mean of years", p, f_fund, "yield_interest_capital_const_unit", sprintf("%d years; range %.1f-%.1f", gp(A, p, "ycap_n"), 100 * gp(A, p, "ycap_min"), 100 * gp(A, p, "ycap_max")))
  c$yib     <- logv(paste0("T1.A.int_bearing.", p), pct1(gp(A, p, "yib")), gp(A, p, "yib"), "per cent, mean of years", p, f_fund, "yield_interest_bearing_loans_const_unit")
  c$dea     <- logv(paste0("T1.A.deaconry.", p), sprintf("%s (%s)", pct0(gp(A, p, "dmean")), pct0(gp(A, p, "dmax"))), sprintf("%.4f / %.4f", gp(A, p, "dmean"), gp(A, p, "dmax")), "share of loan book: mean (peak)", p, f_dea, "share_of_known_loan_book summed by year", paste("peak year", gp(A, p, "dmax_year")))
  c$new     <- logv(paste0("T1.A.new_lending.", p), pct1(gp(A, p, "newsh")), gp(A, p, "newsh"), "per cent of private book a year, mean of years", p, f_newy, "new_lending_share_book (1680s, 1700s excluded)", paste(gp(A, p, "new_years"), "years"))
  c$tk      <- logv(paste0("T1.A.takeover.", p), sprintf("%s (%s--%s)", pct0(gp(A, p, "tk")), pct0(gp(A, p, "tk_lo")), pct0(gp(A, p, "tk_hi"))), gp(A, p, "tk"), "per cent of new + takeover register entries (range with unclear)", p, f_reg, "classification", sprintf("new %d, takeover %d, unclear %d, carried %d", gp(A, p, "n_new"), gp(A, p, "n_tk"), gp(A, p, "n_unc"), gp(A, p, "n_car")))
  a <- arr %>% filter(period == p)
  c$missed  <- logv(paste0("T1.B.missed.", p), sprintf("%s (%s--%s)", pct0(a$share), pct0(a$lo95), pct0(a$hi95)), a$share, "share of assessable debtor-years", p, f_arr, "share, lo95, hi95 (measure = missed)", paste(a$account_years, "account-years"))
  r <- ret %>% filter(period == p)
  kcure <- paste0("cured_within_one_", gsub("-", "_", c("Before 1750" = "1719-1749", "1750-1794" = "1750-1794", "1795-1825" = "1795-1825")[[p]]))
  # Round 7 (20 Nov 2026): the rebuild is printed. Cash receipts formerly booked as
  # closings (Herbst, Schonke 1776; Eksteen 1787 ...) are now read as receipts, which
  # removes false shortfall episodes; verified posting by posting (FIX_VERIFICATION_ROUND7).
  c$cure    <- logv(paste0("T1.B.cured_1yr.", p), pct0(r$within_one_share), r$within_one_share, "per cent of shortfall episodes", p, f_ret, "within_one_share", sprintf("%d of %d episodes; verifier R4 sec. 8 %s (%s)", r$within_one, r$episodes, fmt0(repv(kcure)), kcure))
  y <- pay %>% filter(period == p)
  c$t1      <- logv(paste0("T1.B.cash_t1.", p), pct0(y$aligned_ratio), y$aligned_ratio, "cash in t+1 / charge in t", p, f_pay, "aligned_ratio", "verifier R4 sec. 1b 87.3/91.1/94.9")
  w <- wop %>% filter(period == p)
  c$wo      <- logv(paste0("T1.B.writeoffs.", p), sprintf("%d / %s", w$entries, fmt0(w$net)), sprintf("%d / %.2f", w$entries, w$net), "entries / rd net of recoveries", p, f_wo, "count_in_loss_total, amount_checked_rixdollars - recovered_checked_rixdollars")
  l <- loss %>% filter(period == p)
  c$lprin   <- logv(paste0("T1.B.loss_principal.", p), if (p == "1795-1825") pct1(l$loss_over_advances) else pct1(l$loss_over_advances), l$loss_over_advances, "share of principal advanced", p, f_loss, "loss_over_advances")
  c$lbook   <- logv(paste0("T1.B.loss_book.", p), if (p == "1795-1825") fmt3(100 * l$loss_per_observed_book_year) else pct2(l$loss_per_observed_book_year), l$loss_per_observed_book_year, "share of book a year", p, f_loss, "loss_per_observed_book_year")
  i <- irrp %>% filter(period == p); vqi <- vq %>% filter(period == p)
  c$irr     <- logv(paste0("T1.B.irr.", p), sprintf("%s (%d)", pct1(i$med), i$n), i$med, "median nominal IRR (n with IRR)", p, f_irr, "nominal_irr where eligible", sprintf("%d eligible; verifier R4 sec. 6 median replicated (bound file: %.4f, n=%d)", i$eligible, vqi$med, vqi$n))
  v <- vfv %>% filter(period == p)
  c$fv      <- logv(paste0("T1.B.irr_face.", p), sprintf("%s (%d)", pct1(v$med), v$n), v$med, "median nominal IRR, other cash-origin spells at face (n)", p, f_virr, "irr where qualified_codex == FALSE", sprintf("IQR %.1f-%.1f", 100 * v$q25, 100 * v$q75))
  k <- v4 %>% filter(period == p); kb <- v4b %>% filter(period == p)
  c$ten     <- logv(paste0("T1.B.tenure.", p), sprintf("%s (%s--%s)", fmt0(k$median), fmt0(k$med_lo), fmt0(kb$med_hi)), k$median, "years (V4 median; V4 lower CI to V4b upper CI)", p, f_km, "median, med_lo (V4), med_hi (V4b)", sprintf("S(10)=%.2f", k$over10))
  for (q in c("repaid", "takeover_other", "takeover_widow", "written_off", "unknown")) {
    e <- ex %>% filter(period == p, quantity == q)
    val <- if (q %in% c("written_off")) pct0(e$median) else sprintf("%s (%s--%s)", pct0(e$median), pct0(e$lo95), pct0(e$hi95))
    if (q == "takeover_widow" && p == "1795-1825") val <- "--"
    c[[paste0("ex_", q)]] <- logv(paste0("T1.C.exit_", q, ".", p), val, e$median, "share of true exits", p, f_exit, "median, lo95, hi95 (A_main)", if (q == "takeover_widow" && p == "1795-1825") "not comparable after 1795: widow re-headings treated as continuations" else "")
  }
  cells[[p]] <- c
}
cc <- function(k) sapply(per_levels, function(p) cells[[p]][[k]])

# spanning and pooled cells
life_txt <- sprintf("%s--%s", repv("lifetime_collection_low"), repv("lifetime_collection_high"))
logv("T1.B.lifetime_collection", life_txt, life_txt, "per cent of interest charged, 1719-1825", "1719-1825", f_rep, "lifetime_collection_low/high (R4 sec. 1c, 8)", sprintf("rebuild envelope %.2f-%.2f (%s: conditional_cash_lower, conditional_eventual_upper)", 100 * life$conditional_cash_lower, 100 * life$conditional_eventual_upper, rel(f_life)))
lossall <- rc(f_ub) %>% filter(period == "1719-1825", bound == "recognised")
ubA_txt <- fmt1(100 * ubA$loss_per_advance)
logv("T1.B.loss_bound_A", ubA_txt, ubA$loss_per_advance, "share of principal advanced, 1719-1825", "1719-1825", f_ub, "loss_per_advance (bound A)", sprintf("verifier 1.6 (R4 sec. 4); %.0f rd; %.3f%% of book a year", ubA$loss_rd, 100 * ubA$loss_per_book_year))
tk_ovd <- vovd$mean_overdue_years[vovd$mode == "taken over"]; cs_ovd <- vovd$mean_overdue_years[vovd$mode == "repaid in cash"]
ovd_pool <- sprintf("%s / %s", fmt2(tk_ovd), fmt2(cs_ovd))
logv("T1.C.overdue_pooled", ovd_pool, sprintf("%.4f / %.4f", tk_ovd, cs_ovd), "mean years overdue in last year before exit: taken over / repaid in cash", "1719-1825", f_vovd, "mean_overdue_years", sprintf("n = %d / %d", vovd$n[vovd$mode == "taken over"], vovd$n[vovd$mode == "repaid in cash"]))
ovd_late <- sprintf("%s / %s", fmt2(repv("overdue_exit_takeover_1795_1825")), fmt2(repv("overdue_exit_cash_1795_1825")))
logv("T1.C.overdue_1795_1825", ovd_late, ovd_late, "mean years overdue: taken over / repaid in cash", "1795-1825", f_rep, "overdue_exit_takeover_1795_1825 / overdue_exit_cash_1795_1825 (R4 sec. 5)", "share more than a year overdue 4 of 89 vs 7 of 33, Fisher p = 0.009 (do not print permutation p = 0.006)")
# Before 1795 the verifier reports nothing by period (only the pooled means);
# these cells come from the rebuilt panel and are flagged in the note.
ovd_cells <- sapply(per_levels[1:2], function(p) {
  t <- ovd_per %>% filter(period == p, mode == "taken over"); r <- ovd_per %>% filter(period == p, mode == "repaid in cash")
  logv(paste0("T1.C.overdue.", p), sprintf("%s / %s", fmt2(t$mean), fmt2(r$mean)), sprintf("%.4f / %.4f", t$mean, r$mean),
       "mean years overdue: taken over / repaid in cash (rebuild, not verified)", p, f_ovd, "overdue_years by mode (year >= 1719)",
       sprintf("n = %d / %d; one-sided permutation p (cash > takeover) = %.2f; pooled verifier 0.40 / 0.60", t$assessed, r$assessed, ovd_p[[p]]))
})

# ---------------------------------------------------------------------------
# Reconciliation: rebuild vs verifier, with the choice made
# ---------------------------------------------------------------------------
vr <- function(df, p, col) df[[col]][df$period == p]
for (p in per_levels) {
  rec("missed whole year, % debtor-years", p, cells[[p]]$missed, sprintf("%.1f", 100 * vr(arr, p, "share")),
      sprintf("%.1f", 100 * (rc(file.path(V3, "debtor_arrears_by_period_v3.csv")) %>% mutate(period = pmap3[period]) %>% filter(period == p, measure == "missed_whole_year_flag") %>% pull(share))),
      "verifier", "rebuild uses a stricter eligibility (prior-year due, entry and gap years dropped); verifier measure hand-validated on 179 accounts")
  rec("episodes resumed within a year, %", p, cells[[p]]$cure, "64/60/73 (R4 sec. 8)", sprintf("%.1f", 100 * vr(ret, p, "within_one_share")), "rebuild", if (p == "1750-1794") "round 7: receipts formerly booked as closings no longer create false shortfall episodes (284 -> 280 episodes; 59.9 -> 61.1)" else "same to rounding")
  rec("cash t+1 / charge t, %", p, cells[[p]]$t1, "87.3/91.1/94.9 (R4 sec. 1b)", sprintf("%.1f", 100 * vr(pay, p, "aligned_ratio")),
      "rebuild",
      if (p == "1750-1794") "round 5: mixed receipts no longer booked as interest (90.4); round 7: cash receipts no longer booked as closings (Herbst, Schonke 1776, de Beer 1756 ...), 91.0 on the round-6 rows, 91.3 with five newly split settlement years; verified" else if (p == "Before 1750") "round 7: nine settlement years newly split into interest and principal enter (87.1 -> 88.2; each read by the verifier); 87.1 on the round-6 rows" else "unchanged")
  rec("booked loss, % principal", p, cells[[p]]$lprin, "0.72/1.29/0.10 before Debits (R4 sec. 4)", sprintf("%.2f", 100 * vr(loss, p, "loss_over_advances")), "rebuild", "adds Debits 1758 interest write-off (55.33 rd) that the verifier found and asked for; 1750-94 rises 1.29 -> 1.31")
  rec("median IRR (n)", p, cells[[p]]$irr, sprintf("%.2f (bound-file n=%d)", 100 * vr(vq, p, "med"), vr(vq, p, "n")), sprintf("%.2f (n=%d of %d eligible)", 100 * vr(irrp, p, "med"), vr(irrp, p, "n"), vr(irrp, p, "eligible")), "rebuild", "round 7: spells ending in a cash settlement formerly read as a closing now qualify (Booijsz 1742-43, de Beer 1748-56, Horak 1777-80); verifier R4 medians 5.87/5.65/6.16 on 44/14/6; spells entering before 1719 are a separate group")
  rec("face-value IRR (n)", p, cells[[p]]$fv, sprintf("%.2f (n=%d)", 100 * vr(vfv, p, "med"), vr(vfv, p, "n")), sprintf("%.2f (n=%d)", 100 * vr(fv, p, "med"), vr(fv, p, "n")), "verifier", "rebuild relinked spells change n; medians within 0.1 point")
  rec("tenure median V4", p, cells[[p]]$ten, sprintf("%s (%s-%s)", vr(v4, p, "median"), vr(v4, p, "med_lo"), vr(v4, p, "med_hi")),
      sprintf("%s (%s-%s); V4b %s", vr(dur %>% filter(variant == "V4"), p, "median"), vr(dur %>% filter(variant == "V4"), p, "median_lower95"), vr(dur %>% filter(variant == "V4"), p, "median_upper95"), vr(dur %>% filter(variant == "V4b"), p, "median")),
      "verifier", "verifier relinking hand-checked on the 60-spell sample; rebuild within one year")
  rec("overdue at exit, taken over / cash", p, "", "only 1795-1825 reported: 0.18 / 0.50", sprintf("%.2f (n=%d) / %.2f (n=%d); one-sided p=%.3f",
      vr(ovd_per %>% filter(mode == "taken over"), p, "mean"), vr(ovd_per %>% filter(mode == "taken over"), p, "assessed"),
      vr(ovd_per %>% filter(mode == "repaid in cash"), p, "mean"), vr(ovd_per %>% filter(mode == "repaid in cash"), p, "assessed"), ovd_p[[p]]),
      "verifier (pooled and 1795-1825 only)", "before 1795 the rebuild finds taken-over debts no less overdue than cash-repaid ones; the contrast is a post-1795 result")
}
rec("write-offs", "all years", "16 entries / 3,701 rd", "15 / 3,645.71 (+55.33 Debits to add)", sprintf("%d / %.2f", sum(wo$positive), sum(wo$net)), "rebuild", "the 16th entry is the verifier's own finding")
rec("loss bound A, % principal", "1719-1825", ubA_txt, "1.6 (8,272 rd incl. de Beer 353)", sprintf("%.2f", 100 * ubA$loss_per_advance), "rebuild", "round 7: de Beer settled in cash in 1756 and leaves the bound (7,920 rd); both print 1.6")
rec("loss bound B, % principal", "1719-1825", "", "2.9", sprintf("%.2f", 100 * ubB$loss_per_advance), "rebuild", "note only; round 7: de Beer and Blankenbergh settled in cash and leave the bound")
rec("lifetime collection", "1719-1825", life_txt, "97-99; lower 96.6", sprintf("%.2f-%.2f", 100 * life$conditional_cash_lower, 100 * life$conditional_eventual_upper), "both round to 97-99", "lower bound: print 96.6 (holds under both)")
rec("overdue at exit pooled", "1719-1825", ovd_pool, sprintf("%.2f / %.2f (n=%d/%d)", tk_ovd, cs_ovd, vovd$n[vovd$mode == "taken over"], vovd$n[vovd$mode == "repaid in cash"]),
    sprintf("%.3f (assessed %d) / %.3f (assessed %d)", ovd_all$mean[ovd_all$mode == "taken over"], ovd_all$assessed[ovd_all$mode == "taken over"], ovd_all$mean[ovd_all$mode == "repaid in cash"], ovd_all$assessed[ovd_all$mode == "repaid in cash"]), "verifier", "default")
rec("IRR spells entering before 1719", "before 1719", "not printed", "", sprintf("median %.2f (n=%d of %d eligible)", 100 * median(irr_pre1719$nominal_irr, na.rm = TRUE), sum(!is.na(irr_pre1719$nominal_irr)), nrow(irr_pre1719)), "excluded", "charges before 1719 are misparsed; 107 eligible = 47 + 18 + 7 + 35 before 1719")
write_csv(bind_rows(recon), file.path(VALS, "reconcile_table1.csv"))

# ---------------------------------------------------------------------------
# Compact cells: to keep Table 1 under 300 words, intervals are printed only
# for the arrears row; the others are logged (note field) and given in the
# online appendix. The value log is updated so "printed" is what is printed.
# ---------------------------------------------------------------------------
strip_ci <- function(x) sub(" \\(.*\\)$", "", x)
compact_keys <- c(tk = "T1.A.takeover.", ten = "T1.B.tenure.", ex_repaid = "T1.C.exit_repaid.",
                  ex_takeover_other = "T1.C.exit_takeover_other.", ex_takeover_widow = "T1.C.exit_takeover_widow.",
                  ex_unknown = "T1.C.exit_unknown.")
for (k in names(compact_keys)) for (p in per_levels) {
  full <- cells[[p]][[k]]; cells[[p]][[k]] <- strip_ci(full)
  for (i in seq_along(value_log$rows)) if (value_log$rows[[i]]$exhibit_cell == paste0(compact_keys[[k]], p)) {
    value_log$rows[[i]]$printed <- strip_ci(full)
    value_log$rows[[i]]$note <- paste0(value_log$rows[[i]]$note, ifelse(full != strip_ci(full), paste0("; interval not printed: ", full), ""))
  }
}
# drop log rows for cells no longer printed in Table 1 (they stay in Table A1)
dropped <- c("T1.A.debtors.", "T1.A.book.", "T1.C.exit_written_off.", "T1.C.overdue_pooled")
value_log$rows <- Filter(function(r) !any(startsWith(r$exhibit_cell, dropped)), value_log$rows)

# ---------------------------------------------------------------------------
# LaTeX
# ---------------------------------------------------------------------------
span <- function(x) sprintf("\\multicolumn{3}{c}{%s}", x)
tex <- c(
  "\\begin{table}[htbp]", "\\centering",
  "\\caption*{Table 1. The loan: terms, payment, collection, loss and exit by period, 1686--1825}",
  "\\label{tab:loan}", "\\small", "\\setlength{\\tabcolsep}{4pt}",
  "\\begin{tabular}{@{}lccc@{}}", "\\toprule",
  " & Before 1750 & 1750--1794 & 1795--1825 \\\\", "\\midrule",
  "\\multicolumn{4}{@{}l}{\\textit{A. Terms (nominal rixdollars)}} \\\\",
  row("Surviving ledger years", cc("years")),
  row("Median register entry", cc("med")),
  row("\\quad new cash advances only", cc("mednew")),
  row("Interest charged, \\% of capital", cc("ycap")),
  row("\\quad \\% of interest-bearing loans", cc("yib")),
  row("Interest-free deaconry loans, \\% of book (peak)", cc("dea")),
  row("New cash lending, \\% of book a year", cc("new")),
  row("Takeovers, \\% of register entries", cc("tk")),
  row("Median years with one debtor", cc("ten")),
  "\\midrule",
  "\\multicolumn{4}{@{}l}{\\textit{B. Payment, collection, loss and return (from 1719)}} \\\\",
  row("Debtor-years missing a year's interest, \\%", cc("missed")),
  row("Shortfalls resumed within a year, \\%", cc("cure")),
  row("Cash in $t+1$, \\% of charge in $t$", cc("t1")),
  row("Interest collected over lifetime, \\%", span(life_txt)),
  row("Write-offs: entries / rixdollars", cc("wo")),
  row("Booked loss, \\% of principal advanced", cc("lprin")),
  row("\\quad \\% of book a year", cc("lbook")),
  row("Upper bound, \\% of principal advanced", span(ubA_txt)),
  row("Median return (IRR), \\% (spells)", cc("irr")),
  row("\\quad takeovers at face value", cc("fv")),
  "\\midrule",
  "\\multicolumn{4}{@{}l}{\\textit{C. How debts ended (\\% of exits)}} \\\\",
  row("Repaid in cash", cc("ex_repaid")),
  row("Taken over by another debtor", cc("ex_takeover_other")),
  row("\\quad by widow or heirs", cc("ex_takeover_widow")),
  row("Unknown", cc("ex_unknown")),
  row("Years overdue at exit: taken over / repaid", c(ovd_cells, ovd_late)),
  "\\bottomrule", "\\end{tabular}",
  notes_block(paste0(
    "Deaconry ledgers (GEM-K 1342--1365) and loan register. Guilders converted at 3 per rixdollar before 1744, 2.4 from 1744; ",
    "after 1795, paper rixdollars. Collection includes claims still being paid in 1825 (lower bound 96.6). ",
    "Losses are write-offs net of recoveries; the bound adds overdue unknown exits. ",
    "Returns cover cash-to-cash spells only. Exits reweighted from 60 verified spells. ",
    "Overdue interest before 1795 is unverified. Intervals and definitions: online appendix."))
  ,"\\end{table}")
writeLines(tex, file.path(EXH, "table1_loan.tex"))
write_values("values_table1.csv")
message("Table 1 written.")
