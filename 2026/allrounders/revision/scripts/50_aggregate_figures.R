# Draw seven paper figures from released aggregate plot data. Each panel shows the recorded
# estimate, reference curve or uncertainty interval without refitting a statistical model.
# Paper exhibits: Main Figure 1; Main Figure 5; Main Figure 6; Main Figure 7; Appendix Figure A1; Appendix Figure A2
# Paths below are relative to revision/; ../ is the package root.
# Inputs (including sourced code; optional/resume inputs are marked):
#   - results/extended/fig_floor_quantile.csv
#   - results/extended/fig_forecast_differences.csv
#   - results/extended/fig_reliability.csv
#   - results/extended/fig_threshold_grid.csv
#   - results/extended/fig_wicket_decomposition.csv
#   - results/extended/role_contrasts.csv
#   - results/reference_prices.csv
# Outputs (private intermediate records are produced only in licensed execution):
#   - paper/figures/forecast_differences.pdf
#   - paper/figures/forecast_differences.png
#   - paper/figures/prospective_gaps.pdf
#   - paper/figures/prospective_gaps.png
#   - paper/figures/rarity_reference.pdf
#   - paper/figures/rarity_reference.png
#   - paper/figures/split_reliability.pdf
#   - paper/figures/split_reliability.png
#   - paper/figures/threshold_sensitivity.pdf
#   - paper/figures/threshold_sensitivity.png
#   - paper/figures/wicket_decomposition.pdf
#   - paper/figures/wicket_decomposition.png
#   - paper/figures/wicket_prices.pdf
#   - paper/figures/wicket_prices.png
# Run order: run_replication.R aggregate / licensed; position and arguments are fixed in config/run_order.csv.
# Run time: Under a minute from prepared inputs.
# Timing machine: Windows x86-64, Intel Core i9-10900X at 3.70 GHz, R 4.5.2.
# Licence: CC BY 4.0 code; separately licensed DAFT records are not distributed.

suppressPackageStartupMessages({ library(data.table); library(ggplot2) })
args <- commandArgs(FALSE)
revision_dir <- dirname(dirname(normalizePath(sub('^--file=', '', args[grepl('^--file=', args)]))))
# Read the supplied CSV filename in results/extended/ for figure construction; no model is
# estimated.
extended_results_dir <- function(f) fread(file.path(revision_dir, 'results/extended', f))

# --- Shared paper figure style -------------------------
comp_levels <- c(tests = 'Tests', odis = 'ODIs', t20is = 'T20Is',
                 county = 'County first-class', sheffield = 'Sheffield Shield')
# Translate competition codes into an ordered factor so figure panels follow the paper's
# competition order.
lab_comp <- function(x) factor(comp_levels[x], levels = unname(comp_levels))
theme_set(theme_minimal(base_size = 16) +
  theme(text = element_text(family = 'Times New Roman', face = 'plain', colour = '#333333'),
        panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
        legend.position = 'bottom', legend.title = element_blank(),
        strip.text = element_text(face = 'plain'), plot.title = element_text(face = 'plain')))
# Save the supplied plot to paired PDF and 300-dpi PNG files at the requested dimensions.
saveplot <- function(plot, name, width = 9, height = 5) {
  ggsave(file.path(revision_dir, 'paper/figures', paste0(name, '.pdf')), plot,
         width = width, height = height, device = cairo_pdf)
  ggsave(file.path(revision_dir, 'paper/figures', paste0(name, '.png')), plot,
         width = width, height = height, dpi = 300)
  cat('Saved', name, '\n')
}
plum <- '#5C2346'; blue <- '#3D8EB9'; gold <- '#D4A03E'; grey <- '#777777'

# --- Figure: observed joint count against the re-pairing reference ---------
# Raw career means, stratified re-pairing (competition x entry decade x
# appearance band). Observed count in plum; null mean and 95% range in blue.
# Show the observed count against stratified re-pairing across floor quantiles; the ribbon is the
# stored null range.
fq <- extended_results_dir('fig_floor_quantile.csv')[variant == 'Stratified' & type == 'Raw means']
fq[, Competition := lab_comp(comp)]
p <- ggplot(fq, aes(100 * floor_quantile)) +
  geom_ribbon(aes(ymin = null_lower, ymax = null_upper, fill = 'Re-pairing reference, 95% range'), alpha = .25) +
  geom_line(aes(y = null_mean, colour = 'Re-pairing reference, mean'), linetype = 'dashed', linewidth = .7) +
  geom_line(aes(y = observed, colour = 'Observed'), linewidth = .8) +
  geom_point(aes(y = observed, colour = 'Observed'), size = 1.6) +
  geom_vline(xintercept = 50, colour = grey, linewidth = .3, linetype = 'dotted') +
  facet_wrap(~Competition, nrow = 1, scales = 'free_y') +
  scale_colour_manual(values = c('Observed' = plum, 'Re-pairing reference, mean' = blue)) +
  scale_fill_manual(values = c('Re-pairing reference, 95% range' = blue)) +
  scale_x_continuous(breaks = c(10, 50, 90)) +
  scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0, .05))) +
  labs(x = 'Specialist floor (percentile of specialist output)', y = 'Players above both floors') +
  guides(colour = guide_legend(order = 1), fill = guide_legend(order = 2))
saveplot(p, 'rarity_reference', width = 11, height = 4.6)

# --- Figure: threshold-grid sensitivity (revised; both activity conventions) -
# Show the classification range across thresholds under both activity conventions, retaining the
# recorded evaluable denominators.
tg <- extended_results_dir('fig_threshold_grid.csv')
tg[, Competition := lab_comp(comp)]
tg[, Floor := factor(floor_quantile, levels = c(.5, .75), labels = c('Median specialist floor', '75th-percentile floor'))]
p <- ggplot(tg, aes(factor(probability_cutoff), percent, colour = Floor, shape = activity)) +
  geom_point(position = position_jitterdodge(jitter.width = .15, dodge.width = .5, seed = 2412), alpha = .4, size = 1.3) +
  facet_wrap(~Competition, nrow = 1) +
  scale_colour_manual(values = c(plum, blue)) +
  scale_shape_manual(values = c('All observed' = 16, 'Absent in 2025' = 2)) +
  labs(x = 'Joint-probability threshold', y = 'Evaluable players classified (%)') +
  guides(colour = guide_legend(nrow = 1, override.aes = list(alpha = 1, size = 2.5)),
         shape = guide_legend(nrow = 1, override.aes = list(alpha = 1, size = 2.5))) +
  theme(legend.box = 'vertical', legend.spacing.y = unit(0, 'pt'))
saveplot(p, 'threshold_sensitivity', width = 11, height = 5)

# --- Figure: matched-weight decomposition of the wicket gap -----------------
# Shapley contributions of participation, balls per bowled match and wickets
# per ball to the dual-minus-bowling-role gap in wickets per appearance.
# Matched player weights reproduce the Table 4 regression coefficient exactly.
# Plot matched-weight contributions to the wicket gap, separating participation and bowling
# volume from the wicket rate.
wd <- extended_results_dir('fig_wicket_decomposition.csv')[weighting == 'Matched player' & comp != 't20is']
keep <- c(participation_contribution = 'Share of matches bowled in',
          balls_contribution = 'Balls per match bowled in',
          rate_contribution = 'Wickets per ball')
wd <- wd[measure %in% names(keep)]
wd[, Component := factor(keep[measure], levels = rev(unname(keep)))]
wd[, Competition := lab_comp(comp)]
wd[, cohort := factor(cohort, levels = c('Held-out', 'All completed'),
                      labels = c('Held-out cohort', 'All completed landmarks with subsequent play'))]
p <- ggplot(wd, aes(estimate, Component, colour = cohort, group = factor(cohort, levels = rev(levels(cohort))))) +
  geom_vline(xintercept = 0, colour = grey, linetype = 'dashed') +
  geom_errorbar(aes(xmin = lower, xmax = upper), orientation = 'y', width = .25,
                position = position_dodge(width = .55)) +
  geom_point(size = 2, position = position_dodge(width = .55)) +
  facet_wrap(~Competition, nrow = 1) +
  scale_colour_manual(values = c(plum, blue)) +
  scale_x_continuous(breaks = c(-2, -1, 0)) +
  labs(x = 'Contribution to the wickets-per-appearance gap (95% interval)', y = NULL)
saveplot(p, 'wicket_decomposition', width = 11, height = 4.4)

# --- Figure: split-career reliability ---------------------------------------
# Compare predicted and observed half-career exceedances; plotted uncertainty describes repeated
# splitting of the same careers.
rl <- extended_results_dir('fig_reliability.csv')
rl[, Competition := lab_comp(comp)]
rl[, Discipline := factor(discipline, levels = c('bat', 'bowl'), labels = c('Batting', 'Bowling'))]
p <- ggplot(rl, aes(predicted, observed)) +
  geom_abline(slope = 1, intercept = 0, colour = grey, linetype = 'dashed') +
  geom_errorbar(aes(ymin = observed_split_lower, ymax = observed_split_upper), width = 0, colour = plum, alpha = .5) +
  geom_point(colour = plum, size = 1.8) +
  facet_grid(Discipline ~ Competition) +
  scale_x_continuous(limits = c(0, 1), breaks = c(0, .5, 1), labels = c('0', '0.5', '1')) +
  scale_y_continuous(limits = c(0, 1), breaks = c(0, .5, 1), labels = c('0', '0.5', '1')) +
  coord_equal() +
  theme(panel.spacing = unit(1.2, 'lines')) +
  labs(x = 'Predicted probability of exceeding the floor (decile mean)',
       y = 'Observed share exceeding\nthe floor in the other half')
saveplot(p, 'split_reliability', width = 11, height = 5.4)

# --- Figure: forecast-loss differences against exposure only ----------------
# Plot paired forecast-error changes relative to exposure alone; negative changes favour the
# additional predictors.
fd <- extended_results_dir('fig_forecast_differences.csv')[split == 'Baseline' & outcome %in% c('future_bat_annual', 'future_bowl_annual') &
                                         !model %in% c('exposure_only', 'training_mean', 'rca')]
model_lab <- c(workload = 'Role', traditional = 'Average gap', share = 'Share/RCA',
               continuous = 'Separate inputs')
fd <- fd[model %in% names(model_lab)]
fd[, Model := factor(model_lab[model], levels = rev(unname(model_lab)))]
fd[, Competition := lab_comp(comp)]
fd[, Outcome := factor(outcome, levels = c('future_bat_annual', 'future_bowl_annual'),
                       labels = c('Runs per year', 'Wickets per year'))]
fd[, Holm := fifelse(is.na(p_holm) | p_holm >= .05, 'Not significant (Holm)',
               fifelse(pct_delta < 0, 'Lower error, Holm p < 0.05', 'Higher error, Holm p < 0.05'))]
fd[, Holm := factor(Holm, levels = c('Lower error, Holm p < 0.05', 'Higher error, Holm p < 0.05', 'Not significant (Holm)'))]
p <- ggplot(fd, aes(pct_delta, Model, colour = Holm)) +
  geom_vline(xintercept = 0, colour = grey, linetype = 'dashed') +
  geom_errorbar(aes(xmin = pct_lower, xmax = pct_upper), orientation = 'y', width = .25) +
  geom_point(size = 2) +
  facet_grid(Outcome ~ Competition) +
  scale_colour_manual(values = c('Lower error, Holm p < 0.05' = plum, 'Higher error, Holm p < 0.05' = gold,
                                 'Not significant (Holm)' = '#AAAAAA'), drop = FALSE) +
  labs(x = 'Change in RMSE relative to the exposure-only model (%, 95% interval)', y = NULL)
saveplot(p, 'forecast_differences', width = 11, height = 5.4)

# --- Figure: role contrasts, held-out against all completed landmarks -------
# Display decade-adjusted later-output contrasts for both cohorts, omitting the unestimated
# held-out T20I comparison.
rc <- extended_results_dir('role_contrasts.csv')[!(comp == 't20is' & cohort == 'Held-out')]
rc[, Competition := factor(comp_levels[comp], levels = rev(unname(comp_levels)))]
rc[, Discipline := factor(discipline, levels = c('bat', 'bowl'), labels = c('Runs per match', 'Wickets per match'))]
rc[, cohort := factor(cohort, levels = c('Held-out', 'All completed'),
                      labels = c('Held-out cohort', 'All completed landmarks with subsequent play'))]
p <- ggplot(rc, aes(difference, Competition, colour = cohort, group = factor(cohort, levels = rev(levels(cohort))))) +
  geom_vline(xintercept = 0, colour = grey, linetype = 'dashed') +
  geom_errorbar(aes(xmin = lower, xmax = upper), orientation = 'y', width = .25,
                position = position_dodge(width = .55)) +
  geom_point(size = 2, position = position_dodge(width = .55)) +
  facet_wrap(~Discipline, scales = 'free_x') +
  scale_colour_manual(values = c(plum, blue)) +
  labs(x = 'Dual role minus specialist role (95% interval)', y = NULL)
saveplot(p, 'prospective_gaps', width = 9, height = 5)
# Translate competition codes to the paper's display labels in the supplied order.
label <- function(x)unname(comp_levels[x])
# Read the named baseline result CSV from results/ and return its data table; the name excludes
# the extension.
read_result <- function(n)fread(file.path(revision_dir,'results',paste0(n,'.csv')))
colours<-c('Tests'='#5C2346','County first-class'='#3D8EB9','Sheffield Shield'='#D4A03E','ODIs'='#45808B','T20Is'='#6B8E5E')
theme_set(theme_minimal(base_size=16)+theme(text=element_text(family='Times New Roman',face='plain',colour='#333333'),panel.grid.minor=element_blank(),panel.grid.major.x=element_blank(),legend.position='bottom',legend.title=element_blank(),strip.text=element_text(face='plain'),plot.title=element_text(face='plain')))
# Save the supplied plot to paired PDF and 300-dpi PNG files at the requested dimensions.
saveplot<-function(plot,name,width=9,height=5){ggsave(file.path(revision_dir,'paper/figures',paste0(name,'.pdf')),plot,width=width,height=height,device=cairo_pdf);ggsave(file.path(revision_dir,'paper/figures',paste0(name,'.png')),plot,width=width,height=height,dpi=300)}
# Plot the recorded era reference prices that define the common output scale.
ref<-read_result('reference_prices');ref[,Format:=label(comp)]
plot<-ggplot(ref[comp%in%c('tests','county','sheffield')],aes(decade,wicket_price,colour=Format,linetype=Format))+geom_line(linewidth=.7)+geom_point(size=1.5)+scale_colour_manual(values=colours)+labs(x='Calendar decade',y='Bowler-conceded runs\nper credited wicket')
saveplot(plot,'wicket_prices',9,4.6)
