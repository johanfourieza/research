# Figure 4 (redesigned 30 Nov 2026): where the pay gap came from in the July-August 1902 intake.
# Panel A: mean daily pay, all spells and within one-year and three-year terms, by group.
# Panel B: share of each group's spells on each term.
# Data: final_pay_by_term.csv (definition B; pay in quarter-shilling bins; terms of one to three years).
source("00_theme.R")
suppressPackageStartupMessages({library(patchwork)})

d <- read_csv(file.path(CSV, "final_pay_by_term.csv"), show_col_types = FALSE) |>
  filter(enlist_ym %in% c("1902-07", "1902-08"), contract_years %in% c(1, 2, 3)) |>
  mutate(group = factor(if_else(afr == 1, "Boer recruits", "Other recruits"),
                        levels = c("Boer recruits", "Other recruits")))

# Panel A: mean daily pay
pay_row <- function(x, lab) x |> group_by(group) |>
  summarise(pay = weighted.mean(wage_bin, n), n = sum(n), .groups = "drop") |> mutate(row = lab)
a <- bind_rows(pay_row(d, "All terms"),
               pay_row(filter(d, contract_years == 1), "One-year terms"),
               pay_row(filter(d, contract_years == 3), "Three-year terms")) |>
  mutate(row = factor(row, levels = rev(c("All terms", "One-year terms", "Three-year terms"))))
write_csv(a, file.path(CSV, "fig4_panelA_check.csv"))

gap <- a |> select(row, group, pay) |> tidyr::pivot_wider(names_from = group, values_from = pay)
pA <- ggplot(a, aes(x = pay, y = row)) +
  geom_segment(data = gap, aes(x = `Boer recruits`, xend = `Other recruits`, y = row, yend = row),
               colour = "grey70", linewidth = 1.2, inherit.aes = FALSE) +
  geom_point(aes(colour = group), size = 3.6) +
  geom_text(aes(label = formatC(pay, format = "f", digits = 2), colour = group,
                vjust = if_else(group == "Boer recruits", -1.1, 2.0)), size = 3, show.legend = FALSE) +
  scale_colour_manual(values = group_cols, name = NULL) +
  scale_x_continuous(limits = c(3.8, 5.2), breaks = seq(4, 5, 0.25)) +
  scale_y_discrete(expand = expansion(add = 0.7)) +
  labs(title = "A. Mean daily pay (shillings)", x = NULL, y = NULL) +
  theme_leap() +
  theme(legend.position = "bottom", panel.grid.major.y = element_blank(),
        plot.title = element_text(size = 10.5, face = "bold"))

# Panel B: which term each group signed
b <- d |> group_by(group, contract_years) |> summarise(n = sum(n), .groups = "drop") |>
  group_by(group) |> mutate(share = n / sum(n)) |> ungroup() |>
  mutate(term = factor(contract_years, levels = c(3, 2, 1), labels = c("Three years", "Two years", "One year")),
         lab = if_else(share >= 0.10, paste0(round(100 * share), "%"), ""),
         group = factor(group, levels = c("Other recruits", "Boer recruits")))
write_csv(b, file.path(CSV, "fig4_panelB_check.csv"))
pB <- ggplot(b, aes(x = share, y = group, fill = term)) +
  geom_col(width = 0.6, colour = "white", linewidth = 0.3) +
  geom_text(aes(label = lab), position = position_stack(vjust = 0.5), colour = "white", size = 3.1) +
  scale_fill_manual(values = term_cols[c("Three years", "Two years", "One year")], name = NULL,
                    breaks = c("One year", "Two years", "Three years")) +
  scale_x_continuous(labels = function(x) paste0(100 * x, "%"), expand = c(0, 0)) +
  labs(title = "B. Term signed (share of spells)", x = NULL, y = NULL) +
  theme_leap() +
  theme(legend.position = "bottom", panel.grid.major.y = element_blank(),
        axis.text.y = element_text(face = "bold"),
        plot.title = element_text(size = 10.5, face = "bold"))

p <- pA + pB + plot_layout(widths = c(1, 1))
save_fig(p, "fig_pay_term", width = 8, height = 3.6)
