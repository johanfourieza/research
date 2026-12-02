# Figure: quarterly first-spell entrants by term, Afrikaners and others. Data: final_chronology.csv (definition B)
source("00_theme.R")

d <- read_csv(file.path(CSV, "final_chronology.csv"), show_col_types = FALSE) |>
  filter(frequency == "Quarter") |>
  mutate(start = as.Date(period_start),
         group = factor(if_else(afr == 1, "Boer recruits", "Other recruits"),
                        levels = c("Other recruits", "Boer recruits")),
         term = factor(c("1" = "One year", "2" = "Two years", "3" = "Three years")[as.character(contract_years)],
                       levels = c("Three years", "Two years", "One year"))) |>
  filter(!is.na(term), start >= as.Date("1900-10-01"), start < as.Date("1908-01-01"))

tot <- d |> group_by(group) |> summarise(n = sum(entrants))
lab <- setNames(paste0(tot$group, " (", comma(tot$n), " first spells)"), tot$group)

p <- ggplot(d, aes(x = start + 45, y = entrants, fill = term)) +
  geom_col(width = 80, colour = NA) +
  geom_vline(xintercept = as.Date("1902-05-31"), linetype = "dashed", colour = "grey35", linewidth = 0.4) +
  facet_wrap(~group, ncol = 1, scales = "free_y", labeller = as_labeller(lab)) +
  scale_fill_manual(values = term_cols, breaks = c("One year", "Two years", "Three years")) +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y", expand = c(0.01, 0)) +
  scale_y_continuous(labels = comma, expand = expansion(mult = c(0, 0.05))) +
  labs(x = "Quarter of enlistment", y = "Men enlisting for the first time") +
  theme_leap()

# Label the treaty line once, in the Afrikaner panel.
ann <- data.frame(group = factor("Boer recruits", levels = levels(d$group)),
                  x = as.Date("1902-05-31"), y = Inf, txt = "Treaty of Vereeniging, 31 May 1902")
p <- p + geom_text(data = ann, aes(x = x, y = y, label = txt), inherit.aes = FALSE,
                   hjust = -0.03, vjust = 1.5, size = 3.2, colour = "grey25")

save_fig(p, "fig_chronology", width = 7, height = 5)
