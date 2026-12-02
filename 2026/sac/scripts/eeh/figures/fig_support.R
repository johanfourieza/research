# Figure: which spells each comparison keeps (common support by resolution). Data: final_excluded.csv (definition B)
source("00_theme.R")

d <- read_csv(file.path(CSV, "final_excluded.csv"), show_col_types = FALSE) |>
  filter(resolution %in% c("Month", "Day", "Day and place")) |>
  mutate(class = cl, spells = coalesce(spells, 0), group_total = total) |>
  mutate(
    group = if_else(afr == 1, "Boer recruits", "Other recruits"),
    cls = case_when(
      class == "Mixed" ~ "Cell with both groups (compared)",
      grepl("singleton", class) ~ "Recruit alone in his cell",
      grepl("only, multiple", class) ~ "Cell with one group only",
      class == "Missing key" ~ "Date or place not recorded"),
    resolution = factor(resolution, levels = c("Month", "Day", "Day and place"),
                        labels = c("Same month", "Same day", "Same day and place"))) |>
  group_by(resolution, group, cls, group_total) |>
  summarise(spells = sum(spells), .groups = "drop") |>
  mutate(share = spells / group_total)

stopifnot(all(abs(tapply(d$share, interaction(d$resolution, d$group), sum) - 1) < 1e-9))

lv <- c("Cell with both groups (compared)", "Cell with one group only",
        "Recruit alone in his cell", "Date or place not recorded")
cols <- setNames(c(leap[["teal"]], leap[["gold"]], leap[["mint"]], leap[["grey"]]), lv)

d <- d |>
  mutate(cls = factor(cls, levels = rev(lv)),
         group = factor(group, levels = c("Other recruits", "Boer recruits")),
         lab = if_else(share >= 0.06, percent(share, accuracy = 1), ""))

totals <- d |> distinct(group, group_total) |>
  mutate(lbl = paste0(group, " (", comma(group_total), " spells)"))

p <- ggplot(d, aes(x = share, y = group, fill = cls)) +
  geom_col(width = 0.7, colour = "white", linewidth = 0.3) +
  geom_text(aes(label = lab), position = position_stack(vjust = 0.5), size = 3.3,
            colour = if_else(d$cls %in% c("Cell with both groups (compared)"), "white", "grey10")) +
  facet_wrap(~resolution, ncol = 1) +
  scale_fill_manual(values = cols, breaks = lv) +
  scale_x_continuous(labels = percent, expand = c(0, 0)) +
  scale_y_discrete(labels = setNames(totals$lbl, totals$group)) +
  labs(x = "Share of each group's enlistment spells", y = NULL) +
  guides(fill = guide_legend(nrow = 2)) +
  theme_leap() +
  theme(plot.margin = margin(6, 18, 6, 6),
        panel.grid.major.y = element_blank(),
        panel.grid.major.x = element_line(colour = "grey90", linewidth = 0.3))

save_fig(p, "fig_support", width = 7, height = 5.2)
