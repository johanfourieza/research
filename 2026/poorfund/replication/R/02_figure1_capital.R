# ============================================================================
# 02_figure1_capital.R -- Figure 1: capital, nominal and real (Panel A), and
# real relief spending (Panel B), 1701-1825
# ----------------------------------------------------------------------------
# Inputs (read only):
#   output/data/v3/fund_series_real_v3.csv
#       capital_opening_checked_rixdollars (nominal capital on 1 January),
#       capital_real_rixdollars (deflated by the index of year t-1),
#       relief_spending_const_unit (post-1744 guilders; / 2.4 = rixdollars),
#       index_point, index_lag
#   external price package: annual_index_joint_draws.csv.gz
#       1,000 joint draws of the annual Cape price index (1770s = 100)
# Real values: stocks dated 1 January use the index of year t-1; flows (relief)
# use the index of year t. Band: 5-95 per cent range across the draws.
# Gaps (missing ledgers) are left as gaps; isolated years are drawn as points.
# Outputs: exhibits/figure1_capital.{pdf,png}; exhibits/figure1_capital.tex
#          (caption and note); values/values_figure1.csv; values/figure1_series.csv
# ============================================================================

source(file.path("replication", "R", "00_setup.R"))
suppressPackageStartupMessages(library(patchwork))

f_fund  <- file.path(V3, "fund_series_real_v3.csv")
price_dir <- Sys.getenv("POORFUND_PRICE_DATA")
f_draws <- file.path(RESULTS, "figure1_series.csv")
cap <- rc(f_draws)
paired_file <- file.path(V3, "fund_real_change_draws_v3.csv")
pair <- rc(paired_file) %>% filter(metric == "capital_real") %>% transmute(chg = change_pct)
cap$index_point <- 100 * lead(cap$cap_rd) / lead(cap$real_rd)
if (nzchar(price_dir)) {
  f_draws <- file.path(price_dir, "annual_index_joint_draws.csv.gz")
  draws <- rc(f_draws)
  prices <- rc(file.path(price_dir, "annual_inflation_1700_1834.csv")) %>% arrange(year) %>% mutate(index_lag = lag(index_point))
  f <- rc(f_fund) %>% left_join(prices %>% select(year, index_point, index_lag), by = "year")
  cap <- tibble(year = 1700:1825) %>%
    left_join(f %>% select(year, cap_rd = capital_opening_checked_rixdollars, real_rd = capital_real_rixdollars,
                           relief_const = relief_spending_const_unit, index_point, index_lag), by = "year")

  dl <- draws %>% arrange(draw_id, year) %>% group_by(draw_id) %>% mutate(index_lag = lag(index)) %>% ungroup()
  band <- dl %>% inner_join(cap %>% select(year, cap_rd), by = "year") %>%
    filter(!is.na(cap_rd), !is.na(index_lag)) %>% mutate(real = cap_rd * 100 / index_lag) %>%
    group_by(year) %>% summarise(q05 = quantile(real, .05), q95 = quantile(real, .95), .groups = "drop")
  rband <- dl %>% inner_join(cap %>% select(year, relief_const), by = "year") %>%
    filter(!is.na(relief_const)) %>% mutate(real = relief_const / 2.4 * 100 / index) %>%
    group_by(year) %>% summarise(r05 = quantile(real, .05), r95 = quantile(real, .95), .groups = "drop")

  cap <- cap %>% left_join(band, by = "year") %>% left_join(rband, by = "year") %>%
    mutate(relief_rd = relief_const / 2.4, relief_real = relief_rd * 100 / index_point,
           real_check = cap_rd * 100 / index_lag) %>% filter(year >= 1701)
  pair <- dl %>% filter(year %in% c(1795, 1825)) %>% left_join(cap %>% select(year, cap_rd), by = "year") %>%
    mutate(real = cap_rd * 100 / index_lag) %>% select(draw_id, year, real) %>%
    pivot_wider(names_from = year, values_from = real) %>% mutate(chg = 100 * (`1825` / `1795` - 1))
  stopifnot(max(abs(cap$real_check - cap$real_rd), na.rm = TRUE) < 1e-6)
}
write_csv(cap %>% select(year, cap_rd, real_rd, q05, q95, relief_rd, relief_real, r05, r95),
          file.path(VALS, "figure1_series.csv"), na = "")

# ---- logged numbers (facts sheet N6, P1-P5, P8) ----
for (y in c(1701, 1722, 1750, 1793, 1795, 1804, 1815, 1825)) {
  r <- cap %>% filter(year == y)
  logv(paste0("F1.capital_nominal.", y), fmt0(r$cap_rd), r$cap_rd, "rd nominal, 1 January", y, f_fund, "capital_opening_checked_rixdollars")
  logv(paste0("F1.capital_real.", y), fmt0(r$real_rd), r$real_rd, "1770s rd", y, f_fund, "capital_real_rixdollars",
       sprintf("draw band %s-%s (%s)", fmt0(r$q05), fmt0(r$q95), basename(f_draws)))
}
pt <- cap %>% filter(year %in% c(1795, 1825))
logv("F1.nominal_change_1795_1825", fmt1(100 * (pt$cap_rd[2] / pt$cap_rd[1] - 1)), pt$cap_rd[2] / pt$cap_rd[1] - 1, "per cent", "1795-1825", f_fund, "capital_opening_checked_rixdollars")
logv("F1.real_change_1795_1825", fmt1(100 * (pt$real_rd[2] / pt$real_rd[1] - 1)), pt$real_rd[2] / pt$real_rd[1] - 1, "per cent", "1795-1825", f_fund, "capital_real_rixdollars",
     sprintf("paired draws 5-95: %.1f to %.1f (%s)", quantile(pair$chg, .05), quantile(pair$chg, .95), basename(f_draws)))
pk <- cap %>% filter(!is.na(real_rd)) %>% slice_max(real_rd, n = 1)
logv("F1.real_peak", sprintf("%d (%s)", pk$year, fmt0(pk$real_rd)), pk$real_rd, "1770s rd", pk$year, f_fund, "capital_real_rixdollars (max)")
for (y in c(1794, 1824)) logv(paste0("F1.index.", y), fmt0(cap$index_point[cap$year == y]), cap$index_point[cap$year == y], "index, 1770s = 100", y, f_fund, "index_point")
relp <- cap %>% filter(!is.na(relief_real)) %>% mutate(period = as.character(period3(year)))
relp <- bind_rows(relp, relp %>% filter(year >= 1806) %>% mutate(period = "1806-1825"))
for (p in unique(relp$period)) {
  z <- relp %>% filter(period == p)
  logv(paste0("F1.relief_real_mean.", p), fmt0(mean(z$relief_real)), mean(z$relief_real), "1770s rd a year, mean of years", p, f_fund, "relief_spending_const_unit / 2.4 * 100 / index_point", paste(nrow(z), "years"))
}
logv("F1.relief_real_max", fmt1(max(cap$relief_real, na.rm = TRUE) / 1000), max(cap$relief_real, na.rm = TRUE), "thousand 1770s rd", cap$year[which.max(cap$relief_real)], f_fund, "relief (max)", "sets the Panel B axis (0-10)")

# ---- plot ----
runs <- function(x) cumsum(is.na(x) != lag(is.na(x), default = TRUE))
cap <- cap %>% mutate(run = runs(cap_rd), rrun = runs(relief_real))
long <- bind_rows(cap %>% transmute(year, run, value = cap_rd / 1000, series = "Nominal"),
                  cap %>% transmute(year, run, value = real_rd / 1000, series = "Real"))
single <- long %>% filter(!is.na(value)) %>% group_by(series, run) %>% filter(n() == 1) %>% ungroup()
cols <- c(Nominal = LEAP_COLORS[["gold"]], Real = LEAP_COLORS[["plum"]])
regimes <- tibble(x = c(1795, 1803, 1806))
shade <- annotate("rect", xmin = 1795.5, xmax = 1814.5, ymin = -Inf, ymax = Inf, fill = "#EDE4EA", alpha = 0.75)
xsc <- scale_x_continuous(breaks = seq(1700, 1820, 20), limits = c(1700, 1827), expand = expansion(mult = 0))
vl <- geom_vline(data = regimes, aes(xintercept = x), color = "#8A8A8A", linewidth = 0.4, linetype = "22")
ymax <- 280
lab_col <- "#4A4A4A"

pA <- ggplot() + shade + vl +
  annotate("text", x = 1799, y = ymax * 0.955, label = "British", size = 2.7, color = lab_col) +
  annotate("text", x = 1804.6, y = ymax * 0.90, label = "Batavian", size = 2.7, color = lab_col, angle = 90, hjust = 1) +
  annotate("text", x = 1816, y = ymax * 0.955, label = "British", size = 2.7, color = lab_col) +
  annotate("text", x = 1762, y = ymax * 0.955, label = "Dutch East India Company", size = 2.7, color = lab_col) +
  annotate("text", x = 1815.4, y = 18, label = "no price\nquotes,\n1796-1814", size = 2.6, color = lab_col, lineheight = 0.9, hjust = 0) +
  geom_ribbon(data = cap %>% filter(!is.na(q05)), aes(x = year, ymin = q05 / 1000, ymax = q95 / 1000, group = run),
              fill = LEAP_COLORS[["plum"]], alpha = 0.20) +
  geom_line(data = long, aes(x = year, y = value, color = series, group = interaction(series, run)), linewidth = 0.85) +
  geom_point(data = single, aes(x = year, y = value, color = series), size = 1.2) +
  annotate("text", x = 1792, y = 162, label = "Nominal (rixdollars)", hjust = 1, size = 3.3, color = cols[["Nominal"]]) +
  annotate("text", x = 1744, y = 104, label = "Real (1770s rixdollars)", hjust = 1, size = 3.3, color = cols[["Real"]]) +
  scale_color_manual(values = cols, guide = "none") + xsc +
  scale_y_continuous(limits = c(0, ymax), breaks = seq(0, 250, 50), expand = expansion(mult = 0)) +
  labs(x = NULL, y = "Capital on 1 January\n(thousand rixdollars)") + theme_leap(base_size = 11)

singleR <- cap %>% filter(!is.na(relief_real)) %>% group_by(rrun) %>% filter(n() == 1) %>% ungroup()
pB <- ggplot(cap) + shade + vl +
  geom_ribbon(data = cap %>% filter(!is.na(r05)), aes(x = year, ymin = r05 / 1000, ymax = r95 / 1000, group = rrun),
              fill = LEAP_COLORS[["teal"]], alpha = 0.22) +
  geom_line(aes(x = year, y = relief_real / 1000, group = rrun), color = LEAP_COLORS[["teal"]], linewidth = 0.8) +
  geom_point(data = singleR, aes(x = year, y = relief_real / 1000), color = LEAP_COLORS[["teal"]], size = 1.2) + xsc +
  scale_y_continuous(limits = c(0, 10), breaks = seq(0, 10, 2.5), labels = c("0", "2.5", "5", "7.5", "10"),
                     expand = expansion(mult = 0)) +
  labs(x = "Year", y = "Relief spending\n(thousand 1770s rixdollars)") + theme_leap(base_size = 11)

fig <- (pA + labs(tag = "A")) / (pB + labs(tag = "B")) + plot_layout(heights = c(2, 1)) &
  theme(plot.tag = element_text(face = "bold", size = 11))
# Renumbered 20 Nov 2026: figures are numbered by first citation, and this one is
# cited in Section VI, after the debt-lines (Figure 1) and arrears (Figure 2) figures.
# Canonical file: figure3_capital.*; figure1_capital.tex is kept as an identical
# alias because the manuscript \inputs it (the old PDF/PNG names are retired).
save_fig("figure3_capital", fig, width = 8.1, height = 6.6)

note <- paste0(
  "Capital account on 1 January (ledgers GEM-K 1344--1365); guilders at 3 per rixdollar before 1744, 2.4 from 1744. ",
  "Real values deflated by the Cape consumer price index (Fourie 2026; 1770s $=$ 100): opening stocks by the previous year's index, relief by the same year's. ",
  "Bands: 5--95 per cent of 1,000 joint price draws; no price quotes 1796--1814 (shaded). ",
  "Gaps are missing ledgers. The 1722 fall is a church-building claim written out; the 1788 dip, a one-year price spike.")
fig3_tex <- c("\\begin{figure}[htbp]", "\\centering",
             "\\caption*{Figure 3. Capital, nominal and real, and real relief spending, 1701--1825}",
             "\\label{fig:capital}", "\\includegraphics[width=\\textwidth]{figure3_capital.pdf}",
             notes_block(note), "\\end{figure}")
writeLines(fig3_tex, file.path(EXH, "figure3_capital.tex"))
write_values("values_figure1.csv")
message("Figure 3 (capital) written.")
