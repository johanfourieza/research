# Aggregate classification and transition figures; no estimation.
# Paper exhibits: Main Figure 4; Appendix Figure A3
# Paths relative to revision/. Braces enumerate literal filename alternatives.
# Inputs (private inputs require the licensed route):
#   - results/extended/fig_floor_quantile.csv
#   - results/checks/fig_rarity_populations.csv; results/checks/fig_transition_comparisons.csv
# Outputs (PRIVATE entries stay local and are excluded from distribution):
#   - paper/figures/{rarity_reference,transition_differences}.{pdf,png}
# Run order: config/run_order.csv; requires preceding estimation outputs for licensed execution.
# Runtime: under one minute from aggregate inputs; requires patchwork.
# Licence: CC BY 4.0 code; licensed player and match records are never distributed.

# rarity_reference figure with a two-panel version.
#

suppressPackageStartupMessages({ library(data.table); library(ggplot2); library(patchwork) })
args <- commandArgs(FALSE)
revision_dir <- dirname(dirname(normalizePath(sub('^--file=', '', args[grepl('^--file=', args)]))))
res <- function(...) fread(file.path(revision_dir, 'results', ...))

comp_levels <- c(tests = 'Tests', odis = 'ODIs', t20is = 'T20Is',
                 county = 'County first-class', sheffield = 'Sheffield Shield')
lab_comp <- function(x) factor(comp_levels[x], levels = unname(comp_levels))
theme_set(theme_minimal(base_size = 16) +
  theme(text = element_text(family = 'Times New Roman', face = 'plain', colour = '#333333'),
        panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
        legend.position = 'bottom', legend.title = element_blank(),
        strip.text = element_text(face = 'plain'), plot.title = element_text(face = 'plain')))
saveplot <- function(plot, name, width, height) {
  ggsave(file.path(revision_dir, 'paper/figures', paste0(name, '.pdf')), plot,
         width = width, height = height, device = cairo_pdf)
  ggsave(file.path(revision_dir, 'paper/figures', paste0(name, '.png')), plot,
         width = width, height = height, dpi = 300)
  cat('Saved', name, '\n')
}
plum <- '#5C2346'; blue <- '#3D8EB9'; grey <- '#777777'

# --- Figure: observed joint counts and re-pairing references ----------------
# Panel A: across specialist floors, full evaluable population (unchanged data).
fq <- res('extended', 'fig_floor_quantile.csv')[variant == 'Stratified' & type == 'Raw means']
fq[, Competition := lab_comp(comp)]
pa <- ggplot(fq, aes(100 * floor_quantile)) +
  geom_ribbon(aes(ymin = null_lower, ymax = null_upper), fill = blue, alpha = .25) +
  geom_line(aes(y = null_mean, colour = 'Re-pairing reference (mean and 95% range)'), linetype = 'dashed', linewidth = .7) +
  geom_line(aes(y = observed, colour = 'Observed'), linewidth = .8) +
  geom_point(aes(y = observed, colour = 'Observed'), size = 1.6) +
  geom_vline(xintercept = 50, colour = grey, linewidth = .3, linetype = 'dotted') +
  facet_wrap(~Competition, nrow = 1, scales = 'free_y') +
  scale_x_continuous(breaks = c(10, 50, 90)) +
  scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0, .05))) +
  labs(x = 'Specialist floor (percentile of specialist output)', y = NULL, title = 'A. Players above both floors, by specialist floor')

# Panel B: median floors, by bowling measure and population.
ra <- res('checks', 'fig_rarity_populations.csv')[pool == 'All countries']
ra[, Competition := lab_comp(comp)]
ra[, limited := comp %in% c('odis', 't20is')]
ra[, Row := fifelse(population == 'full', 'All players', 'Dual role only')]
ra[limited == TRUE, Row := paste0(Row, fifelse(currency == 'Wickets', ', wickets', ', containment'))]
# One common set of rows: first-class bowling output is wickets.
ra[limited == FALSE, Row := paste0(Row, ', wickets')]
rows <- c('All players, containment', 'All players, wickets', 'Dual role only, containment', 'Dual role only, wickets')
ra[, Row := factor(Row, levels = rev(rows))]
pb <- ggplot(ra, aes(y = Row)) +
  geom_errorbar(aes(xmin = null_lower, xmax = null_upper, colour = 'Re-pairing reference (mean and 95% range)'),
                orientation = 'y', width = .3) +
  geom_point(aes(x = null_mean, colour = 'Re-pairing reference (mean and 95% range)'), size = 2) +
  # Observed counts sit just above the reference so that neither hides the other.
  geom_point(aes(x = observed, colour = 'Observed'), size = 2.4, position = position_nudge(y = .28)) +
  facet_wrap(~Competition, nrow = 1, scales = 'free_x') +
  theme(panel.spacing.x = unit(1.6, 'lines')) +
  scale_x_continuous(limits = c(0, NA), breaks = scales::breaks_extended(3)) +
  labs(x = 'Players', y = NULL, title = 'B. Players above both median floors, by bowling measure and population')
cols <- scale_colour_manual(values = c('Observed' = plum, 'Re-pairing reference (mean and 95% range)' = blue))
# Panel B carries the legend for both panels (same colours).
panel_title <- theme(plot.title = element_text(size = 16), plot.title.position = 'plot')
saveplot((pa + cols + guides(colour = 'none') + panel_title) / (pb + cols + panel_title) +
           plot_layout(heights = c(1.15, 1)),
         'rarity_reference', 12, 8)

# --- Figure: Test debut risk differences at the two-year landmark -----------
tr <- res('checks', 'fig_transition_comparisons.csv')
spec <- c(raw = 'Unadjusted', volume = 'Same appearances', volume_output = 'Appearances and output',
          intensity = 'Intensity-based role', complete_followup = 'Complete follow-up')
stopifnot(all(tr$specification %in% names(spec)), all(tr$supported))
# Reject stale elapsed-day inputs before drawing the anniversary contrasts.
complete <- tr[specification=='complete_followup']
stopifnot(nrow(complete)==4L,
  all(abs(complete$dual_risk-complete$dual_debuts/complete$dual_players)<1e-12),
  all(abs(complete$comparator_risk-complete$comparator_debuts/complete$comparator_players)<1e-12))
tr[, Specification := factor(spec[specification], levels = rev(unname(spec)))]
tr[, Competition := factor(comp_levels[competition], levels = c('County first-class', 'Sheffield Shield'))]
tr[, Comparator := factor(comparator, levels = c('Batting role', 'Bowling role'), labels = c('Against batting role', 'Against bowling role'))]
p <- ggplot(tr, aes(100 * difference, Specification, colour = Comparator, group = factor(Comparator, levels = rev(levels(Comparator))))) +
  geom_vline(xintercept = 0, colour = grey, linetype = 'dashed') +
  geom_errorbar(aes(xmin = 100 * difference_lower, xmax = 100 * difference_upper), orientation = 'y', width = .25,
                position = position_dodge(width = .55)) +
  geom_point(size = 2, position = position_dodge(width = .55)) +
  facet_wrap(~Competition, nrow = 1) +
  scale_colour_manual(values = c(plum, blue)) +
  scale_x_continuous(breaks = seq(-10, 40, 10), limits = c(-10, 42)) +
  labs(x = 'Difference in three-year Test debut risk, dual role minus comparator (percentage points)', y = NULL)
saveplot(p, 'transition_differences', 10, 5.4)
