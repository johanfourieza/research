# Optional companion plots from the same inputs. Run after reproduce.R.
# Filenames follow the accepted manuscript. The graphics use a portable
# layout so that no external font files or typesetting tools are required.
suppressPackageStartupMessages({
  library(tidyverse)
  library(patchwork)
})
read <- function(path) read_csv(path, show_col_types = FALSE)
save_plot <- function(name, plot, width = 11, height = 5.8) {
  ggsave(paste0("build/", name, ".pdf"), plot, width = width, height = height, bg = "white")
}
theme_set(theme_minimal(base_size = 10) + theme(
  panel.grid.minor = element_blank(),
  legend.position = "bottom"
))
# Figure 1. Use the interval endpoints rather than interpreting QS rank
# bands as point estimates. Low rank numbers appear on the right.
u <- read("data/university_vs_core_26.csv")
a <- ggplot(u, aes(qs_top500, articles)) +
  geom_vline(xintercept = 5, linetype = 2) +
  geom_hline(yintercept = 36, linetype = 2) +
  geom_point(aes(colour = cc == "ZA"), show.legend = FALSE) +
  ggrepel::geom_text_repel(aes(label = cc), size = 3, seed = 70050,
                           max.overlaps = Inf, min.segment.length = 0) +
  scale_colour_manual(values = c("#19678b", "#7d1649")) +
  scale_y_log10() +
  labs(x = "QS Top 500 universities", y = "Top 30 articles (log scale)")
b <- ggplot(read("data/sa_top5_campuses_qs2026.csv"), aes(r_mid, y_num, colour = series)) +
  geom_segment(aes(x = r_min, xend = r_max, yend = y_num), linewidth = 1) +
  geom_point() +
  scale_x_reverse() +
  scale_y_continuous(
    breaks = 1:5,
    labels = c("Pretoria", "Johannesburg", "Stellenbosch", "Witwatersrand", "Cape Town")
  ) +
  labs(x = "QS rank, 2026", y = NULL, colour = NULL) +
  guides(colour = guide_legend(nrow = 2))
save_plot("Figure_1", a + b, 12)

# Figure 2. Two panels use uncorrected country-cluster intervals.
res <- read("build/estimates/A1_fm_residuals.csv")
LABELS <- c(
  ts_econometrics = "Time-series econometrics", prediction_ml = "Prediction and machine learning",
  structural_quant = "Structural and quantitative models", qualitative_interpretive = "Qualitative and interpretive",
  methods_development = "Methods development", review_other = "Reviews and surveys",
  descriptive_stats = "Descriptive statistics", cs_panel_regression = "Cross-section and panel regression",
  theory = "Theory", causal_design = "Causal design (RCT, DiD, IV, RD)",
  race_affirmative_action = "Race and affirmative action", monetary_central_bank = "Monetary policy and central banking",
  financial_markets_assetpricing = "Financial markets and asset pricing", crime_conflict = "Crime and conflict",
  fiscal_tax = "Fiscal policy and tax", banking_credit = "Banking and credit",
  agriculture_land = "Agriculture and land", energy = "Energy",
  political_economy_public_choice = "Political economy", trade = "Trade",
  io_competition = "Industrial organisation", poverty_inequality_transfers = "Poverty, inequality and transfers",
  environment_climate = "Environment and climate", econometric_methods = "Econometric methods",
  health = "Health", education = "Education", urban_spatial = "Urban and spatial",
  behavioural_experimental = "Behavioural and experimental", labour_markets = "Labour markets",
  gender_demography = "Gender and demography", economic_history = "Economic history",
  migration = "Migration", firms_productivity = "Firms and productivity",
  theory_mathematical = "Mathematical theory",
  urban_spatial_crime = "Urban, spatial and crime"
)
pretty_label <- function(x) coalesce(LABELS[x], str_to_sentence(str_replace_all(x, "_", " ")))
# Panel (b): The combined category replaces the separate urban and crime rows (both stay in the table).
fig_data <- res |>
  filter(
    family %in% c("method", "subfield") | category == "urban_spatial_crime",
    !category %in% c("urban_spatial", "crime_conflict"), is.finite(log2_ratio)
  ) |>
  mutate(
    panel = if_else(family == "method", "(a) Primary method", "(b) Subfields"),
    label = pretty_label(category),
    label = fct_reorder(paste(panel, label, sep = "|"), log2_ratio),
    side = case_when(
      ci_low > 0 ~ "Above prediction", ci_high < 0 ~ "Below prediction",
      TRUE ~ "95% interval includes zero"
    ),
    side = factor(side, c("Below prediction", "Above prediction", "95% interval includes zero"))
  )

fig <- ggplot(fig_data, aes(log2_ratio, label, colour = side)) +
  geom_vline(xintercept = 0) +
  geom_segment(aes(x = ci_low, xend = ci_high, yend = label)) +
  geom_point() +
  facet_grid(panel ~ ., scales = "free_y", space = "free_y") +
  scale_y_discrete(labels = function(x) sub(".*[|]", "", x)) +
  labs(x = "Log2 ratio of actual to predicted share", y = NULL, colour = NULL)
save_plot("Figure_2", fig, 9, 10)

# Figure 3. Keep countries with at least 15 known doctoral destinations.
d <- read("build/A12_foreign_PhD_routes.csv") |> filter(known >= 15)
a <- ggplot(d, aes(foreign_share, reorder(country, foreign_share))) +
  geom_segment(aes(x = lower, xend = upper, yend = reorder(country, foreign_share))) +
  geom_point(colour = "#19678b") +
  scale_x_continuous(labels = scales::percent) +
  labs(x = "Foreign doctorate share and missing-data bounds", y = NULL)
b <- read("build/A8_tie_summary.csv") |>
  pivot_longer(ends_with("_pct")) |>
  ggplot(aes(value, group, colour = name)) +
  geom_point(size = 3) +
  geom_text(aes(label = sprintf("%.1f", value)), vjust = -1, show.legend = FALSE) +
  scale_colour_discrete(labels = c("Corpus", "Full history")) +
  xlim(0, 100) +
  labs(x = "Prior Top 5 co-author tie (%)", y = NULL, colour = NULL)
save_plot("Figure_3", a + b, 11, 6.5)

# S1 separates unresolved addresses from foreign affiliations.
shares <- function(x) pivot_longer(x, c(domestic_share, foreign_share, unresolved_share))
periods <- read("data/summary/about_sa_counts_shares.csv") |>
  filter(
    set %in% c("top30_headline", "dev_panel"),
    period %in% paste(seq(1990, 2020, 5), seq(1994, 2024, 5), sep = "-")
  )
# 2020-2024 appears in both the recent and the five-year panels in S21.
periods <- distinct(periods, set, period, .keep_all = TRUE) |>
  mutate(set = recode(set, dev_panel = "Development journals", top30_headline = "Headline Top 30"))
stopifnot(nrow(periods) == 14,
          all(abs(periods$domestic_share + periods$foreign_share + periods$unresolved_share - 1) < 1e-8))
a <- ggplot(shares(periods), aes(period, value, fill = name)) +
  geom_col(position = position_stack(reverse = TRUE)) +
  scale_fill_manual(values = c("#65234c", "#3683b0", "#bdc4cc"),
                    labels = c("Domestic", "Foreign", "Unresolved")) +
  geom_errorbar(
    data = periods, aes(x = period, ymin = domestic_share, ymax = domestic_share + unresolved_share),
    inherit.aes = FALSE, width = .2
  ) +
  facet_wrap(~set, ncol = 1) +
  scale_x_discrete(guide = guide_axis(angle = 45)) +
  labs(x = NULL, y = "Fractional authorship", fill = NULL)
b <- read("data/summary/about_sa_topic_shares.csv") |>
  filter(topic != "other") |>
  shares() |>
  ggplot(aes(value, topic, fill = name)) +
  geom_col(position = position_stack(reverse = TRUE)) +
  scale_fill_manual(values = c("#65234c", "#3683b0", "#bdc4cc"),
                    labels = c("Domestic", "Foreign", "Unresolved")) +
  labs(x = "Fractional authorship", y = NULL, fill = NULL)
save_plot("Figure_S1", a + b + plot_layout(guides = "collect") & theme(legend.position = "bottom"), 12, 7)

# S2 uses the event estimates and synthetic control produced alongside S42.
a <- ggplot(read("build/event.csv"), aes(year, estimate)) +
  geom_ribbon(aes(ymin = band_low, ymax = band_high), fill = "#dae8ee") +
  geom_hline(yintercept = 0) +
  geom_point() +
  labs(y = "Event estimate", x = NULL)
b <- read("build/synthetic.csv") |>
  pivot_longer(c(actual, synthetic)) |>
  ggplot(aes(year, value, colour = name)) +
  geom_line() +
  geom_vline(xintercept = 2016, linetype = 2) +
  labs(y = "Firm research share", x = NULL, colour = NULL)
save_plot("Figure_S2", a + b)
