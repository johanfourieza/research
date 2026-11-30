# ============================================================================
# 16_figure3_arrears_clearing.R -- Figure 3: how fast arrears cleared,
# 1719-1825 (main text)
# ----------------------------------------------------------------------------
# Episode: a run of consecutive debtor-years in which a private interest-bearing
# debt received no payment at all (the round-3 verifier's "missed a whole
# year"; 00b_arrears.R; facts A1, A3). 772 episodes start in 1719-1825.
# Panel A: Kaplan-Meier share of episodes still unpaid after t years, pooled
#   (thick, with 95% band) and by period of the episode's start (thin). An
#   episode "clears" when the debtor pays cash in the next ledger year (any
#   payment: a lump catch-up, >= 1.5 times that year's charge, or a resumed
#   payment). It is censored when a ledger gap follows, when the debt leaves
#   the books (taken over, unknown exit), when interest stops, or at 1825.
#   Because every episode is at risk in year 1, 1 - S(1) equals the plain
#   share of episodes cleared after one year.
# Panel B: how episodes ended, all episodes against those of 3+ years.
# Checks against the facts sheet: A3 (44 runs of 3+ years, 5.7%), A4 (Uijs,
#   9 years), A6 (what ended the long runs), A9 (resumed within a year,
#   64 / 61 / 73, which is defined on the rebuild's shortfall episodes;
#   recomputed here from output/data/v3/fund_arrears_episode_outcomes_v3.csv).
# Inputs (read only): output/data/v3/debtor_account_years_v3.csv,
#   debtor_spells_v3.csv, fund_arrears_episode_outcomes_v3.csv,
#   fund_annual_shortfall_return_rates_v3.csv,
#   verification/round3/r3_arrears_runs_corrected.csv, r3_arrears_long_runs.csv
# Outputs: exhibits/figure3_arrears_clearing.{pdf,png,tex};
#   values/values_figure3.csv; values/figure3_episodes.csv (one row per
#   episode); values/figure3_km.csv (the plotted step curves)
# ============================================================================

source(file.path("replication", "R", "00_setup.R"))
source(file.path("replication", "R", "00b_arrears.R"))
suppressPackageStartupMessages({ library(survival); library(patchwork) })

f_ep  <- file.path(V3, "fund_arrears_episode_outcomes_v3.csv")
f_ret <- file.path(V3, "fund_annual_shortfall_return_rates_v3.csv")
f_r3  <- file.path(VER3, "r3_arrears_runs_corrected.csv")
f_r3L <- file.path(VER3, "r3_arrears_long_runs.csv")

A <- build_arrears()
r <- A$runs %>% filter(start_year >= 1719) %>%
  mutate(per = factor(ifelse(period == "Before 1750", "1719-1749", as.character(period)),
                      levels = c("1719-1749", "1750-1794", "1795-1825")))
write_csv(r %>% select(spell_id, raw_names, start_year, end_year, run_length, per, charges, const_charge,
                       next_year, next_charge, next_rec, next_tout, r3_outcome, ending, cleared, exit_mode),
          file.path(VALS, "figure3_episodes.csv"), na = "")

# ---- Kaplan-Meier ---------------------------------------------------------------------
km_tab <- function(fit, strata_name = "Pooled") {
  s <- summary(fit, times = 0:9, extend = TRUE)
  tibble(group = if (is.null(s$strata)) strata_name else sub("per=", "", as.character(s$strata)),
         t = s$time, surv = s$surv, lo = s$lower, hi = s$upper, n_risk = s$n.risk, n_event = s$n.event)
}
km_p <- survfit(Surv(run_length, cleared) ~ per, data = r)
km_0 <- survfit(Surv(run_length, cleared) ~ 1, data = r)
kt <- bind_rows(km_tab(km_0), km_tab(km_p))
write_csv(kt, file.path(VALS, "figure3_km.csv"))

# ---- logged numbers ---------------------------------------------------------------------
logv("F3.episodes", nrow(r), nrow(r), "episodes (runs of years with no interest paid)", "starting 1719-1825", f_ay,
     "verifier rule (00b_arrears.R)", "R3 on the build of that time: 777")
for (p in levels(r$per)) {
  z <- r %>% filter(per == p)
  logv(paste0("F3.episodes.", p), nrow(z), nrow(z), "episodes", p, f_ay, "verifier rule")
}
for (g in unique(kt$group)) for (tt in 1:3) {
  k <- kt %>% filter(group == g, t == tt)
  logv(sprintf("F3.cleared_within_%d.%s", tt, g), pct0(1 - k$surv), 1 - k$surv, "share of episodes cleared within t years (KM)",
       g, f_ay, "1 - S(t)", sprintf("95%% CI %s-%s; at risk %d", pct0(1 - k$hi), pct0(1 - k$lo), k$n_risk))
}
n3 <- sum(r$run_length >= 3)
logv("F3.runs_3plus", n3, n3, "episodes of 3+ years", "1719-1825", f_ay, "run_length", "R3: 44 of 777")
logv("F3.share_3plus", pct1(n3 / nrow(r)), n3 / nrow(r), "share of episodes lasting 3+ years", "1719-1825", f_ay, "run_length", "R3: 5.7%")
for (p in levels(r$per)) {
  z <- r %>% filter(per == p)
  logv(paste0("F3.share_3plus.", p), pct1(mean(z$run_length >= 3)), mean(z$run_length >= 3), "share of episodes lasting 3+ years", p, f_ay, "run_length",
       paste0(sum(z$run_length >= 3), " of ", nrow(z)))
}
lg <- r %>% slice_max(run_length, n = 1)
logv("F3.longest", sprintf("%s, %d-%d, %d years", lg$raw_names %>% str_split(";") %>% .[[1]] %>% .[1], lg$start_year, lg$end_year, lg$run_length),
     lg$run_length, "years", "1745-1753", f_ay, "run_length", sprintf("next year %d: cash f%.1f against a charge of f%.1f (post-1744 guilders; 9 x 86.4 = 777.6)", lg$next_year, lg$next_rec, lg$next_charge))
for (e in sort(unique(r$ending))) {
  logv(paste0("F3.ending_all.", e), sum(r$ending == e), sum(r$ending == e), "episodes", "1719-1825", f_ay, "ending")
  logv(paste0("F3.ending_3plus.", e), sum(r$ending == e & r$run_length >= 3), sum(r$ending == e & r$run_length >= 3), "episodes of 3+ years", "1719-1825", f_ay, "ending")
}
for (e in sort(unique(r$r3_outcome[r$run_length >= 3])))
  logv(paste0("F3.r3_outcome_3plus.", e), sum(r$r3_outcome == e & r$run_length >= 3), sum(r$r3_outcome == e & r$run_length >= 3),
       "episodes of 3+ years, round-3 classification", "1719-1825", f_ay, "r3_outcome", "facts A6 (R3): 28 lump / 7 resumed / 4 transferred / 3 open / 2 disappeared")
Lx <- r %>% filter(run_length >= 3)
logv("F3.long_runs_spell_written_off", sum(Lx$exit_mode == "written off"), sum(Lx$exit_mode == "written off"), "long episodes whose debt later ended in a write-off",
     "1719-1825", f_sp, "exit_mode", paste(unique(Lx$raw_names[Lx$exit_mode == "written off"] %>% str_extract("^[^;]+")), collapse = "; "))
logv("F3.long_runs_const_charge", sum(Lx$const_charge), sum(Lx$const_charge), "long episodes with an unchanged charge", "1719-1825", f_ay, "interest_charged",
     "facts A10 (R3): 35 of 44")
logv("F3.episodes_ending_writeoff", sum(r$ending == "written off"), sum(r$ending == "written off"), "episodes ended directly by a write-off", "1719-1825", f_sp, "exit_mode")

# reconciliation with A9 (rebuild's shortfall episodes) and with R3's runs
ep <- rc(f_ep) %>% mutate(ev = !is.na(time_to_current), tt = ifelse(ev, time_to_current, run_length))
ret <- rc(f_ret)
for (p in levels(r$per)) {
  z <- ep %>% filter(period == p)
  w1 <- sum(z$ev & z$time_to_current <= 1)
  logv(paste0("F3.recon_A9_shortfall_within1.", p), pct0(w1 / nrow(z)), w1 / nrow(z), "rebuild shortfall episodes returned within a year", p, f_ep,
       "time_to_current <= 1", sprintf("%d of %d; file %s: %.4f", w1, nrow(z), basename(f_ret), ret$within_one_share[ret$period == p]))
}
r3 <- rc(f_r3) %>% filter(start_year >= 1719)
logv("F3.recon_R3_runs", nrow(r3), nrow(r3), "R3 runs starting 1719-1825 (build of round 3)", "1719-1825", f_r3, "rows",
     sprintf("3+ years: %d; this build %d of %d", sum(r3$run_length >= 3), n3, nrow(r)))

# ---- Panel A ------------------------------------------------------------------------
per_cols <- c("1719-1749" = LEAP_COLORS[["gold"]], "1750-1794" = LEAP_COLORS[["teal"]], "1795-1825" = LEAP_COLORS[["plum"]])
per_lty <- c("1719-1749" = "solid", "1750-1794" = "42", "1795-1825" = "12")
stepify <- function(x) x %>% arrange(t) %>% group_by(group) %>%
  reframe(t = c(rbind(t, t + 1)), surv = c(rbind(surv, surv)), lo = c(rbind(lo, lo)), hi = c(rbind(hi, hi)))
pool <- kt %>% filter(group == "Pooled", n_risk > 0 | t == 0) %>% stepify()
pers <- kt %>% filter(group != "Pooled") %>% group_by(group) %>% filter(t <= max(t[n_risk > 0])) %>% ungroup() %>% stepify()
k1 <- kt %>% filter(group == "Pooled", t %in% 1:3)
w1 <- kt %>% filter(group != "Pooled", t == 1)
per_labels <- setNames(paste0(w1$group, ": ", pct0(1 - w1$surv), "% cleared within a year"), w1$group)

pA <- ggplot() +
  geom_ribbon(data = pool, aes(x = t, ymin = 100 * lo, ymax = 100 * hi), fill = "#4A4A4A", alpha = 0.13) +
  geom_line(data = pers, aes(x = t, y = 100 * surv, colour = group, linetype = group), linewidth = 0.6) +
  geom_line(data = pool, aes(x = t, y = 100 * surv), colour = "#2D2D2D", linewidth = 1.15) +
  annotate("text", x = 1.2, y = 100 * k1$surv[1] + 5, hjust = 0, vjust = 0, size = 3.2, colour = "#2D2D2D", lineheight = 0.95,
           label = sprintf("All %d episodes (thick line): %s%% still unpaid\nafter one year, %s%% after two, %s%% after three",
                           nrow(r), pct0(k1$surv[1]), pct0(k1$surv[2]), pct0(k1$surv[3]))) +
  annotate("text", x = 3.3, y = 23, hjust = 0, vjust = 0, size = 3.0, colour = "#4A4A4A", lineheight = 0.95,
           label = sprintf("%d episodes (%s%%) lasted\nthree years or more", n3, pct1(n3 / nrow(r)))) +
  annotate("segment", x = 3.45, xend = 3.5, y = 22, yend = 6.5, colour = "#6A6A6A", linewidth = 0.3) +
  annotate("text", x = 9.85, y = 6.5, hjust = 1, vjust = 0, size = 3.0, colour = "#4A4A4A", lineheight = 0.95,
           label = "Longest: Dirk Uijs, nine years,\n1745-53; cleared in 1754 by one\npayment of nine years' interest") +
  annotate("segment", x = 9.5, xend = 9.05, y = 6, yend = 1.6, colour = "#6A6A6A", linewidth = 0.3) +
  scale_colour_manual(values = per_cols, labels = per_labels, name = "By period in which the episode began") +
  scale_linetype_manual(values = per_lty, labels = per_labels, name = "By period in which the episode began") +
  scale_x_continuous(breaks = 0:10, limits = c(0, 10), expand = expansion(mult = 0)) +
  scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, 25), expand = expansion(mult = c(0, 0.02))) +
  labs(x = "Years since the episode began", y = "Episodes still unpaid (%)") +
  theme_leap(base_size = 11) +
  theme(legend.position = c(0.99, 0.99), legend.justification = c(1, 1), legend.key.width = unit(22, "pt"),
        legend.text = element_text(size = 8.5), legend.title = element_text(size = 8.5, colour = "#4A4A4A"))

# ---- Panel B: how episodes ended -------------------------------------------------------------
end_lab <- function(e) case_when(
  e == "lump payment" ~ "Lump payment",
  e == "payment resumed" ~ "Payment resumed",
  e == "debt taken over" ~ "Debt taken over",
  e %in% c("ledger gap follows", "still open in 1825") ~ "Gap or 1825",
  TRUE ~ "Unknown exit or other")
end_levels <- c("Lump payment", "Payment resumed", "Debt taken over", "Gap or 1825", "Unknown exit or other")
end_cols <- c("Lump payment" = LEAP_COLORS[["blue"]], "Payment resumed" = "#9CC5DD",
              "Debt taken over" = LEAP_COLORS[["gold"]], "Gap or 1825" = "#D0D0D0", "Unknown exit or other" = "#7A7A7A")
eb <- bind_rows(r %>% mutate(grp = sprintf("All\nepisodes\n(n = %d)", nrow(r))),
                r %>% filter(run_length >= 3) %>% mutate(grp = sprintf("Three years\nor more\n(n = %d)", n3))) %>%
  mutate(e = factor(end_lab(ending), levels = rev(end_levels))) %>% count(grp, e) %>%
  group_by(grp) %>% mutate(share = 100 * n / sum(n)) %>% ungroup() %>%
  mutate(grp = factor(grp, levels = rev(unique(grp))),
         lab = ifelse(share >= 6, as.character(n), ""),
         lab_col = ifelse(e %in% c("Lump payment", "Unknown exit or other"), "white", "#2D2D2D"))
for (i in seq_len(nrow(eb))) logv(paste0("F3.B.", gsub("\n", " ", eb$grp[i]), ".", eb$e[i]), sprintf("%d (%s%%)", eb$n[i], pct0(eb$share[i] / 100)),
                                  eb$share[i] / 100, "share of episodes", "1719-1825", f_ay, "ending",
                                  "Other = unknown exit (8) or interest stopped (1)")
pB <- ggplot(eb, aes(x = share, y = grp, fill = e)) +
  geom_col(width = 0.66, colour = "white", linewidth = 0.3) +
  geom_text(aes(label = lab, colour = lab_col), position = position_stack(vjust = 0.5), size = 3.0) +
  scale_colour_identity() +
  scale_fill_manual(values = end_cols, breaks = end_levels, name = NULL) +
  scale_x_continuous(limits = c(0, 100.5), breaks = seq(0, 100, 25), expand = expansion(mult = 0)) +
  labs(x = "Share of episodes (%)", y = NULL) +
  guides(fill = guide_legend(ncol = 2, byrow = TRUE)) +
  theme_leap(base_size = 11) +
  theme(panel.grid.major.y = element_blank(), panel.grid.major.x = element_line(color = "#E0E0E0", linewidth = 0.4),
        legend.position = "bottom", legend.justification = "left", legend.text = element_text(size = 8.5),
        legend.key.size = unit(9, "pt"), legend.margin = margin(0, 0, 0, -48), axis.text.y = element_text(size = 9, hjust = 1))

fig <- (pA + labs(tag = "A")) + (pB + labs(tag = "B")) + plot_layout(widths = c(1.8, 1)) &
  theme(plot.tag = element_text(face = "bold", size = 11))
# Renumbered 20 Nov 2026 (figures numbered by first citation): this is Figure 2,
# file figure2_arrears_clearing.* (was figure3_arrears_clearing.*).
save_fig("figure2_arrears_clearing", fig, width = 8.1, height = 4.7)


note3 <- paste0(
  "Debtor accounts, ledgers GEM-K 1347--1365. An episode is a run of consecutive years in which a private interest-bearing debt ",
  "received no payment at all; ", nrow(r), " began in 1719--1825. It clears when the debtor pays in the next year. ",
  "Panel A: Kaplan--Meier estimates, censored at ledger gaps, at 1825 and when the debt left the books; band, 95 per cent. ",
  "Panel B: how episodes ended. Table 1's resumption rate counts any shortfall, not only a year with no payment.")
writeLines(c("\\begin{figure}[htbp]", "\\centering",
             "\\caption*{Figure 2. How fast arrears cleared, 1719--1825}",
             "\\label{fig:arrears-clearing}", "\\includegraphics[width=\\textwidth]{figure2_arrears_clearing.pdf}",
             notes_block(note3), "\\end{figure}"), file.path(EXH, "figure2_arrears_clearing.tex"))
message("Figure 2 (arrears) note words: ", length(strsplit(note3, "\\s+")[[1]]))
write_values("values_figure3.csv")
message("Figure 2 (arrears) written.")
