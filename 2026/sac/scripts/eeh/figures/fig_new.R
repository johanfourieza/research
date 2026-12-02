# New figures from the final (definition B) exhibits: depot, first-spell paths, pre-entry, leave-one-month-out.
source("00_theme.R")

# 1. One-year share by signing station, enlistments from June 1902 (places with at least 5 spells in each group).
dep <- read_csv(file.path(CSV, "final_depot.csv"), show_col_types = FALSE) |>
  mutate(group = if_else(afr == 1, "Boer recruits", "Other recruits"))
ord <- dep |> filter(afr == 1) |> arrange(canonical_one_share, n) |> pull(site)
dep <- dep |> mutate(site = factor(site, levels = ord),
                     lbl = paste0(site, " (", n[afr == 1][match(site, site[afr == 1])], " / ",
                                  n[afr == 0][match(site, site[afr == 0])], ")"))
labs_site <- dep |> distinct(site, lbl) |> arrange(site)
wide <- dep |> select(site, afr, canonical_one_share) |>
  pivot_wider(names_from = afr, values_from = canonical_one_share, names_prefix = "s")
p1 <- ggplot(dep, aes(x = canonical_one_share, y = site)) +
  geom_segment(data = wide, aes(x = s0, xend = s1, y = site, yend = site),
               inherit.aes = FALSE, colour = "grey75", linewidth = 0.6) +
  geom_point(aes(colour = group, size = n)) +
  scale_colour_manual(values = group_cols) +
  scale_size_area(max_size = 6, guide = "none") +
  scale_x_continuous(labels = percent, limits = c(0, 1)) +
  scale_y_discrete(labels = setNames(labs_site$lbl, labs_site$site)) +
  labs(x = "Share of spells on a one-year term", y = "Signing place (Boer / other spells)") +
  theme_leap() +
  theme(panel.grid.major.y = element_blank(),
        panel.grid.major.x = element_line(colour = "grey90", linewidth = 0.3))
save_fig(p1, "fig_depot", width = 7, height = 4.6)

# 2. How first spells ended, June 1902 to December 1903 entrants, by group and term.
paths <- read_csv(file.path(CSV, "final_paths.csv"), show_col_types = FALSE) |>
  filter(panel == "First-spell end", group != "Both groups 2y") |>
  mutate(cat = case_when(
    grepl("^Dismissed within|^Deserted within", category) ~ "Dismissed or deserted within 180 days",
    grepl("^Dismissed or deserted later", category) ~ "Dismissed or deserted later",
    category == "Voluntary exit" ~ "Left voluntarily",
    grepl("^Time expired", category) ~ "Served to the end of the term",
    TRUE ~ "Other or not recorded")) |>
  group_by(group, cat, denominator) |> summarise(n = sum(n), .groups = "drop") |>
  mutate(share = n / denominator,
         group = factor(group, levels = c("Other 3y", "Other 1y", "Afrikaner 3y", "Afrikaner 1y"),
                        labels = c("Other recruits, three years", "Other recruits, one year",
                                   "Boer recruits, three years", "Boer recruits, one year")))
lv <- c("Served to the end of the term", "Left voluntarily", "Dismissed or deserted within 180 days",
        "Dismissed or deserted later", "Other or not recorded")
pcol <- setNames(c(leap[["teal"]], leap[["mint"]], leap[["plum"]], leap[["rose"]], leap[["grey"]]), lv)
den <- paths |> distinct(group, denominator)
p2 <- ggplot(paths |> mutate(cat = factor(cat, levels = rev(lv))), aes(x = share, y = group, fill = cat)) +
  geom_col(width = 0.7, colour = "white", linewidth = 0.3) +
  geom_text(aes(label = if_else(share >= 0.07, percent(share, accuracy = 1), ""),
                colour = cat %in% lv[c(1, 3, 4)], group = cat),
            position = position_stack(vjust = 0.5), size = 3.1, show.legend = FALSE) +
  scale_colour_manual(values = c("TRUE" = "white", "FALSE" = "grey10"), guide = "none") +
  scale_fill_manual(values = pcol, breaks = lv) +
  scale_x_continuous(labels = percent, expand = c(0, 0)) +
  scale_y_discrete(labels = setNames(paste0(den$group, " (", den$denominator, ")"), den$group)) +
  labs(x = "Share of first spells", y = NULL) +
  guides(fill = guide_legend(nrow = 3)) +
  theme_leap() +
  theme(plot.margin = margin(6, 18, 6, 6), panel.grid.major.y = element_blank(),
        panel.grid.major.x = element_line(colour = "grey90", linewidth = 0.3))
save_fig(p2, "fig_paths", width = 7, height = 4)

# 3. Recorded characteristics before enlistment (standardised within-month differences).
pre <- read_csv(file.path(CSV, "final_pre_entry.csv"), show_col_types = FALSE)
nice <- c(age = "Age", height_cm = "Height", weight_kg = "Weight", married = "Married", farmer = "Farmer",
          belongs_army = "Belongs to army or reserve", served_army_raw = "Served in army",
          can_ride = "Can ride", can_shoot = "Can shoot", can_swim = "Can swim")
pre <- pre |> mutate(lab = paste0(coalesce(nice[measure], measure), " (", afr_n, " Boer spells)"),
                     lab = reorder(lab, standardised))
p3 <- ggplot(pre, aes(x = standardised, y = lab)) +
  geom_vline(xintercept = 0, colour = "grey50", linewidth = 0.4) +
  geom_errorbar(aes(xmin = standardised_low, xmax = standardised_high), width = 0, orientation = "y", colour = leap[["plum"]]) +
  geom_point(colour = leap[["plum"]], size = 2.3) +
  labs(x = "Difference within enlistment month (standard deviations)", y = NULL) +
  theme_leap() +
  theme(panel.grid.major.y = element_blank(),
        panel.grid.major.x = element_line(colour = "grey90", linewidth = 0.3))
save_fig(p3, "fig_pre_entry", width = 7, height = 4.2)

# 4. Leave-one-month-out estimates.
lo <- read_csv(file.path(CSV, "final_leave_one_month_out.csv"), show_col_types = FALSE)
stopifnot(length(unique(round(lo$headline, 8))) == 1)
lo <- lo |> arrange(estimate) |> mutate(k = row_number())
p4 <- ggplot(lo, aes(x = estimate, y = k)) +
  geom_vline(xintercept = lo$headline[1], linetype = "dashed", colour = "grey40") +
  geom_point(colour = leap[["plum"]], size = 1.6) +
  scale_x_continuous(limits = c(min(lo$estimate, lo$headline[1]) - 0.1, max(0, max(lo$estimate)))) +
  labs(x = "Boer minus other recruits, term in years, one month omitted", y = "Omitted month (sorted by estimate)") +
  theme_leap() + theme(axis.text.y = element_blank(), panel.grid.major.y = element_blank(),
                       panel.grid.major.x = element_line(colour = "grey90", linewidth = 0.3))
save_fig(p4, "fig_leave_one_month_out", width = 6.5, height = 4)
