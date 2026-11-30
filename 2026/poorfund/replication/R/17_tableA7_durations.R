# ============================================================================
# 17_tableA7_durations.R -- appendix Table A7: how long debts lasted, by period
# of entry (facts K13, K14)
# ----------------------------------------------------------------------------
# Panel A, one debt held by one debtor: the round-3 verifier's variant V4
# (spells relinked across false breaks and gaps; strict known origin) and V4b
# (the same with unknown exits treated as censored). Recomputed here with
# survival::survfit (log-log intervals) from the verifier's own input file,
# exactly as round3/04_km.R does, and checked cell by cell against
# r3_km_results.csv.
# Panel B, debt chains followed across debtors: the verifier's C0 (Codex's
# chain set-up reproduced in round 3). The frozen chain file it used is not
# kept, so C0 is read from r3_km_results.csv and checked against the "C0
# baseline" rows of the final (round-8) debtor_duration_sensitivity_v3.csv,
# which reproduce it.
# For comparison only (logged, and one sentence in the note): the final
# rebuild's own V4 / V4b and its "current strict chain" (revised links,
# strict origins, unknown exits censored), round 8.
# Inputs (read only):
#   output/data/v3/verification/round3/r3_km_input_relinked.csv
#   output/data/v3/verification/round3/r3_km_results.csv
#   output/data/v3/debtor_duration_sensitivity_v3.csv (round 8)
# Outputs: exhibits/tableA7_durations.tex; values/values_tableA7.csv
# ============================================================================

source(file.path("replication", "R", "00_setup.R"))
suppressPackageStartupMessages(library(survival))

f_rl  <- file.path(VER3, "r3_km_input_relinked.csv")
f_km  <- file.path(VER3, "r3_km_results.csv")
f_sen <- file.path(V3, "debtor_duration_sensitivity_v3.csv")
grp <- c("pre-1750", "1750-1794", "1795-1825")

km <- function(d) map_dfr(grp, function(g) {
  x <- d %>% filter(entry_period == g)
  f <- survfit(Surv(end, ev) ~ 1, data = x, conf.type = "log-log")
  q <- quantile(f, 0.5); s <- summary(f, times = c(10, 20), extend = TRUE)
  tibble(group = g, n = nrow(x), events = sum(x$ev), median = unname(q$quantile), med_lo = unname(q$lower), med_hi = unname(q$upper),
         over10 = s$surv[1], over10_lo = s$lower[1], over10_hi = s$upper[1],
         over20 = s$surv[2], over20_lo = s$lower[2], over20_hi = s$upper[2])
})
rl <- rc(f_rl) %>% filter(origin_known) %>% mutate(end = last_year - start + 1)
V4  <- km(rl %>% mutate(ev = event))
V4b <- km(rl %>% mutate(ev = event & exit_mode != "unknown"))

# check against the verifier's own results file (3 decimals)
r3 <- rc(f_km)
chk <- function(mine, lab) {
  ref <- r3 %>% filter(str_starts(variant, lab)) %>% arrange(match(group, grp))
  stopifnot(nrow(ref) == 3, all(ref$n == mine$n), all(ref$events == mine$events), all(ref$median == mine$median),
            all(ref$med_lo == mine$med_lo), all(ref$med_hi == mine$med_hi),
            all(abs(ref$over10 - round(mine$over10, 3)) < 1e-9), all(abs(ref$over20 - round(mine$over20, 3)) < 1e-9),
            all(abs(ref$over10_lo - round(mine$over10_lo, 3)) < 1e-9), all(abs(ref$over20_hi - round(mine$over20_hi, 3)) < 1e-9))
}
chk(V4, "V4 relinked"); chk(V4b, "V4b")
C0 <- r3 %>% filter(str_starts(variant, "C0")) %>% arrange(match(group, grp))
sen <- rc(f_sen)
C0rb <- sen %>% filter(variant == "C0 baseline") %>% arrange(match(entry_period, grp))
stopifnot(all(C0rb$n == C0$n), all(C0rb$events == C0$events), all(abs(round(C0rb$s20_surv, 3) - C0$over20) < 1e-9),
          isTRUE(all.equal(C0rb$median[1], C0$median[1])))
rb <- function(v) sen %>% filter(variant == v) %>% arrange(match(entry_period, grp))
RB4 <- rb("V4"); RB4b <- rb("V4b"); RBc <- rb("current strict chain")

# ---- cells -------------------------------------------------------------------
pc <- function(p, lo, hi) sprintf("%s (%s--%s)", pct0(p), pct0(lo), pct0(hi))
cell_n <- sprintf("%d (%d)", V4$n, V4$events)
cell_med <- sprintf("%d (%d--%d)", V4$median, V4$med_lo, V4b$med_hi)
cell_medb <- sprintf("%d (%d--%d)", V4b$median, V4b$med_lo, V4b$med_hi)
cell_o10 <- pc(V4$over10, V4$over10_lo, V4$over10_hi)
cell_o20 <- pc(V4$over20, V4$over20_lo, V4$over20_hi)
cell_cn <- sprintf("%d (%d)", C0$n, C0$events)
cell_cmed <- c(sprintf("%d (%d--%d)", C0$median[1], C0$med_lo[1], C0$med_hi[1]), "--", "--")
cell_c20 <- c(pc(C0$over20[1:2], C0$over20_lo[1:2], C0$over20_hi[1:2]), "--")

for (i in 1:3) {
  p <- per_levels[i]
  logv("A7.A.n", cell_n[i], V4$n[i], "spells (endings), V4", p, f_rl, "origin_known; event")
  logv("A7.A.median", cell_med[i], V4$median[i], "years; interval V4 lower to V4b upper", p, f_rl, "last_year - start + 1; KM log-log",
       sprintf("V4 %d (%d-%d); V4b %d (%d-%d); rebuild round 8 V4 %d (%d-%d), V4b %d", V4$median[i], V4$med_lo[i], V4$med_hi[i],
               V4b$median[i], V4b$med_lo[i], V4b$med_hi[i], RB4$median[i], RB4$median_lower95[i], RB4$median_upper95[i], RB4b$median[i]))
  logv("A7.A.median_censored", cell_medb[i], V4b$median[i], "years, V4b", p, f_rl, "event & exit_mode != unknown")
  logv("A7.A.over10", cell_o10[i], V4$over10[i], "share surviving 10 years, V4", p, f_rl, "KM", sprintf("rebuild V4 %.3f", RB4$s10_surv[i]))
  logv("A7.A.over20", cell_o20[i], V4$over20[i], "share surviving 20 years, V4", p, f_rl, "KM", sprintf("V4b %.3f; rebuild V4 %.3f", V4b$over20[i], RB4$s20_surv[i]))
  logv("A7.B.n", cell_cn[i], C0$n[i], "chains (endings), C0", p, f_km, "C0 chains", "= rebuild C0 baseline rows, round 8")
  logv("A7.B.median", cell_cmed[i], C0$median[i], "years, C0", p, f_km, "median, med_lo, med_hi",
       sprintf("rebuild current strict chain %s (%s-%s)", RBc$median[i], RBc$median_lower95[i], RBc$median_upper95[i]))
  logv("A7.B.over20", cell_c20[i], C0$over20[i], "share of chains outstanding after 20 years, C0", p, f_km, "over20",
       sprintf("rebuild current strict chain %.3f (%.3f-%.3f)", RBc$s20_surv[i], RBc$s20_lower[i], RBc$s20_upper[i]))
}

tex <- c(
  "\\begin{table}[htbp]", "\\centering",
  "\\caption*{Table A7. How long debts lasted, by period of entry, 1686--1825}",
  "\\label{tab:durations}", "\\small", "\\setlength{\\tabcolsep}{4pt}",
  "\\begin{tabular}{@{}>{\\raggedright\\arraybackslash}p{0.43\\textwidth}ccc@{}}", "\\toprule",
  " & Before 1750 & 1750--1794 & 1795--1825 \\\\", "\\midrule",
  "\\multicolumn{4}{@{}l}{\\textit{A. A debt held by one debtor}} \\\\",
  row("Debts in the sample (endings)", cell_n),
  row("Median years with one debtor", cell_med),
  row("\\quad unknown exits treated as censored", cell_medb),
  row("Lasting over 10 years, \\%", cell_o10),
  row("Lasting over 20 years, \\%", cell_o20),
  "\\midrule",
  "\\multicolumn{4}{@{}l}{\\textit{B. A debt followed across successive debtors}} \\\\",
  row("Debts in the sample (endings)", cell_cn),
  row("Median life, years", cell_cmed),
  row("Still outstanding after 20 years, \\%", cell_c20),
  "\\bottomrule", "\\end{tabular}",
  notes_block(paste0(
    "Debtor accounts, ledgers GEM-K 1342--1365. Durations in ledger years from the first year a debt is observed with a known start (a new cash advance, a dated takeover or a dated register entry). ",
    "Debts outstanding in 1686 or first seen after a ledger gap, and debts whose start is unknown, are excluded. Kaplan--Meier estimates by period of entry, censored at ledger gaps and at 1825; 95 per cent intervals in parentheses. ",
    "Panel A relinks accounts broken by the transcription or by a gap; an unknown exit counts as an ending, and the first row's interval runs from the lower limit on that rule to the upper limit with unknown exits censored. ",
    "Panel B joins a debt across debtors only where the ledger names the successor; about three in ten takeovers cannot be linked, so chain durations are lower bounds. ",
    "Panel B uses the chain set-up of the original build, which times some debts from a balance carried from an earlier book; dropping those changes no cell by more than one point. Too few chains begun after 1750 ended (", C0$events[2], " and ", C0$events[3], ") to give a median with an upper limit, or a 20-year share after 1795. ",
    "On the final rebuilt ledger, with its own links, the medians in Panel A are ", paste(RB4$median, collapse = ", "),
    " years; in Panel B the median before 1750 is ", RBc$median[1], " years and ", pct0(RBc$s20_surv[2]),
    " per cent of chains begun in 1750--1794 were outstanding after 20 years."))
  , "\\end{table}")
writeLines(tex, file.path(EXH, "tableA7_durations.tex"))
write_values("values_tableA7.csv")
message("Table A7 written.")
