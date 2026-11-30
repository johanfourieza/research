# ============================================================================
# 05_figureA1_wealth_event.R -- appendix Figure A1 (submitted Figure 2):
# recorded wealth before and after the first church-credit entry
# ----------------------------------------------------------------------------
# Re-renders the submitted Figure 2 from its saved coefficients; the estimation
# is NOT re-run. Input (read only): output/data/v1/selection_general_trajectories_v1.csv
# Plotting code copied from src/R/43_describe_recipient_selection.R (lines
# 497-526), changing only the export (PDF + PNG at 300 dpi).
# Outputs: exhibits/figureA1_wealth_event.{pdf,png}; exhibits/figureA1_wealth_event.tex;
#          values/values_figureA1.csv
# ============================================================================

source(file.path("replication", "R", "00_setup.R"))

f_tr <- file.path(V1, "selection_general_trajectories_v1.csv")
trajectory_table <- rc(f_tr)

divergence_data <- trajectory_table |>
  dplyr::filter(statistic_type == "event_study_coefficient") |>
  dplyr::bind_rows(tibble::tibble(event_time = -1L, estimate = 0, conf_low = 0, conf_high = 0)) |>
  dplyr::arrange(event_time)

divergence_plot <- ggplot2::ggplot(divergence_data, ggplot2::aes(x = event_time, y = estimate)) +
  ggplot2::geom_hline(yintercept = 0, color = "#AAAAAA", linewidth = 0.4) +
  ggplot2::geom_vline(xintercept = 0, color = "#AAAAAA", linewidth = 0.42, linetype = "22") +
  ggplot2::geom_errorbar(ggplot2::aes(ymin = conf_low, ymax = conf_high), width = 0.22, linewidth = 0.5, color = "#5C2346") +
  ggplot2::geom_point(shape = 21, size = 2.3, stroke = 0.9, color = "#5C2346", fill = "white") +
  ggplot2::scale_x_continuous(breaks = seq(-10, 6, by = 2)) +
  ggplot2::labs(x = "Years relative to first recorded church-credit entry",
                y = "Difference in IHS fixed-price wealth\n(recipients minus never-recipients)") +
  theme_leap(base_size = 11)
save_fig("figureA1_wealth_event", divergence_plot, width = 8.1, height = 4.7)

co <- trajectory_table %>% filter(statistic_type == "event_study_coefficient")
for (i in seq_len(nrow(co))) logv(paste0("FA1.coef.", co$event_time[i]), fmt3(co$estimate[i]), co$estimate[i], "IHS wealth difference", co$event_time[i], f_tr, "estimate, conf_low, conf_high", sprintf("95%% CI %.3f to %.3f", co$conf_low[i], co$conf_high[i]))
w <- trajectory_table %>% filter(coefficient == "joint_pre_exposure_wald") %>% mutate(p_value = as.numeric(sub("_df1.*", "", sub(".*p_value=", "", statistic_type))))
logv("FA1.joint_pre_test", sprintf("p = %s", fmt2(w$p_value)), w$p_value, "p-value", "-10 to -2", f_tr, "statistic_type (wald_f_p_value)", sprintf("statistic %.3f", w$estimate))
s <- trajectory_table %>% filter(coefficient == "pre_exposure_linear_slope_per_year") %>% mutate(p_value = as.numeric(sub("_df1.*", "", sub(".*p_value=", "", statistic_type))))
logv("FA1.pre_slope", fmt3(s$estimate), s$estimate, "IHS per year", "-10 to -1", f_tr, "estimate, statistic_type (pre_exposure_linear_slope_per_year)", sprintf("CI %.3f-%.3f; p = %.3f", s$conf_low, s$conf_high, s$p_value))
logv("FA1.n", sprintf("%d / %s", co$recipient_households[1], fmt0(co$never_recipient_households[1])), co$recipient_households[1], "recipient households / never-recipient segments", "", f_tr, "recipient_households, never_recipient_households")

note <- sprintf(paste0(
  "Event-study coefficients with 95 per cent intervals: recorded wealth (inverse hyperbolic sine, fixed prices) of %d recipient households relative to %s never-recipient household segments in the same census years; year $-1$ is the reference. ",
  "The nine pre-entry coefficients are jointly indistinguishable from zero (p = %s); a linear pre-entry slope is %s a year (p = %s). ",
  "Descriptive: the design cannot separate the effect of credit from selection. Submitted Figure 2, re-rendered from saved coefficients."),
  co$recipient_households[1], fmt0(co$never_recipient_households[1]), fmt2(w$p_value), fmt3(s$estimate), fmt3(s$p_value))
writeLines(c("\\begin{figure}[htbp]", "\\centering",
             "\\caption*{Figure A1. Recorded wealth before and after the first church-credit entry}",
             "\\label{fig:wealth-event}", "\\includegraphics[width=\\textwidth]{figureA1_wealth_event.pdf}",
             notes_block(note), "\\end{figure}"), file.path(EXH, "figureA1_wealth_event.tex"))
write_values("values_figureA1.csv")
message("Figure A1 written.")
