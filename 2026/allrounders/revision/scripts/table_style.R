# Apply the paper's terminology, column alignment and explanatory notes to the extended
# analytical tables. The wrapper changes presentation while passing numerical cell values to
# the common table writer.
# Paper exhibits: Shared formatting for Tables 3-8 and Appendix Tables A5-A18, A24-A25, A28-A43.
# Paths below are relative to revision/; ../ is the package root.
# Inputs (including sourced code; optional/resume inputs are marked):
#   - None; the caller supplies in-memory data or this script constructs synthetic data.
# Outputs (private intermediate records are produced only in licensed execution):
#   - paper/tables/{file}.tex (tex_table argument; the exact accepted analytical names are listed in the function)
# Run order: Sourced by the analytical or rendering module named in the code; no independent estimation stage.
# Run time: Under a minute to load; estimator time is charged to the calling analysis.
# Timing machine: Windows x86-64, Intel Core i9-10900X at 3.70 GHz, R 4.5.2.
# Licence: CC BY 4.0 code; separately licensed DAFT records are not distributed.

if (!isTRUE(attr(tex_table, 'extended_style'))) {
  extended_plain_table <- tex_table
  # Write the supplied cells, caption and notes to a LaTeX table body with explicit alignment and
  # display formatting.
  tex_table <- function(x, file, caption, label, notes, align=NULL) {
    if (!file %in% c("predictive_brier","candidate_decomposition","decomposition","decomposition_all","forecast_alternative","forecast_baseline","forecast_inference","hurdle_diagnosis","marginal_envelope","marginal_models","appearance_margins","npmle_resolution","promotion_adjustment","promotion_cox_diagnostic","promotion_descriptive","promotion_overlap","promotion_overlap_limits","promotion_periods","promotion_ph","promotion_support","rarity","rate_floors","role_contrasts","serial_diagnostics","simulation","simulation_county","simulation_expected_bias","simulation_false_count","simulation_missed_count","simulation_odis","simulation_sheffield","simulation_t20is","split_calibration","whiteball_currency","matched_wicket_ratios","matched_wicket_ratios_all")) return(extended_plain_table(x,file,caption,label,notes,align))
    x <- as.data.frame(x)
    dictionary <- c(tests='Tests', odis='ODIs', t20is='T20Is', county='County first-class',
      sheffield='Sheffield Shield', pooled='Pooled', bat='Runs/match', bowl='Wickets/match',
      workload='Workload role', traditional='Traditional averages', share='Batting share',
      continuous='Separate outputs', past_matches='Prior appearances', bat_rate='Runs/match',
      wicket_rate='Wickets/match', false_count='False classifications',
      missed_count='Missed classifications', expected_bias='Expected-count bias',
      participation='Participation', balls='Balls per bowled match', rate='Wickets per ball',
      'Lognormal MC'='Lognormal: Monte Carlo', 'Lognormal quadrature'='Lognormal: quadrature',
      'Signed correction'='Signed lognormal', 'Smearing correction'='Empirical smearing',
      GLOBAL='Global')
    # Translate text cells through the display dictionary; numerical table columns are passed
    # through unchanged.
    for (j in seq_along(x)) if (is.character(x[[j]]) || is.factor(x[[j]])) {
      v <- as.character(x[[j]]); at <- match(v,names(dictionary)); ok <- !is.na(at)
      v[ok] <- unname(dictionary[at[ok]])
      if(names(x)[j]=='Years after landmark')v <- gsub('-', '--',v,fixed=TRUE)
      v[v=='Balls per used match'] <- 'Balls per bowled match'
      x[[j]] <- v
    }
    # The limited-overs calibration uses containment, not wicket output.
    # Label limited-overs bowling diagnostics in containment units so the displayed scale matches
    # the fitted outcome.
    if(file %in% c('split_calibration','serial_diagnostics')) {
      wb <- x$Competition %in% c('ODIs','T20Is') & x$Discipline=='Wickets/match'
      x$Discipline[wb] <- 'Containment/match'
    }
    names(x) <- gsub('percent','per cent',names(x),fixed=TRUE)
    if(file %in% c('forecast_baseline','forecast_alternative','predictive_brier')) {
      nm <- c(Mean='\\shortstack{Training\\\\mean}',Exposure='Exposure',Role='\\shortstack{Workload\\\\role}',
        Average='\\shortstack{Traditional\\\\averages}',Share='\\shortstack{Batting\\\\share}',Separate='\\shortstack{Separate\\\\outputs}')
      at <- match(names(x),names(nm));names(x)[!is.na(at)] <- nm[at[!is.na(at)]]
    }
    if(file=='forecast_inference')x$Outcome <- paste0(x$Outcome,'/year')
    if(file=='promotion_overlap') {
      names(x) <- sub('^(Events|Years) (before|inside)$','\\\\shortstack{\\1\\\\\\\\\\2}',names(x))
      names(x)[names(x)=='Time retained (%)'] <- '\\shortstack{Time retained\\\\(%)}'
    }
    if(file=='whiteball_currency')x$Pool <- ifelse(x$Pool=='All','All countries','Twelve countries')
    notes <- gsub('percent ', 'per cent ', notes, fixed=TRUE)
    notes <- gsub('the original 500 resamples','500 resamples',notes,fixed=TRUE)
    notes <- gsub('the verified grid','the grid',notes,fixed=TRUE)
    if(file=='candidate_decomposition')notes <- paste('Top eight eligible Test players by baseline joint probability.',
      'Outputs are era-standardised per match. SE is the model-based standard error of the observed career mean;',
      'SD is the posterior standard deviation. Weight is the coefficient on the observed career mean in the Gaussian posterior mean.')
    if(file=='npmle_resolution')notes <- paste('Nonparametric maximum-likelihood priors fitted to eligible prior-pool players.',
      'Points is the number of candidate support points. Count is the number classified; Expected sums joint probabilities.',
      'KKT is the maximum mixture-weight directional derivative minus one (per player); the tolerance is 1e-8.',
      'Active support optimisation is checked against every grid point. Finer grids assess sensitivity to support resolution.')
    if(file=='hurdle_diagnosis') {
      caption <- 'Hurdle integration and conditional-mean sensitivity'
      notes <- paste('Eligible players at median specialist floors. Lognormal rows use a lognormal residual mean,',
        'with Monte Carlo or deterministic quadrature integration. Signed lognormal retains negative synthetic outputs.',
        'Empirical smearing uses the pooled empirical residual mean and deterministic quadrature.',
        'Count is the number classified and Expected sums joint probabilities. Empirical smearing enters the marginal-model comparison.')
    }
    if(file=='rarity')notes <- paste('Eligible players; median specialist per-match floors.',
      'Bat and Bowl count players exceeding the batting and bowling floors; Joint counts those exceeding both.',
      'Independent is the product of the two marginal counts divided by N.',
      'Re-pairing preserves entry decade and career-appearance bands within competition; 5,000 draws.',
      'The range contains the central null draws. The null describes output sorting conditional on exposure, not innate ability.')
    if(file=='promotion_periods')notes <- paste('Dual relative to batting role, fixed at the two-year landmark.',
      'The 0--2 and 2--5 year periods are measured after that landmark, extending follow-up to seven years after entry;',
      'the main cumulative risks end five years after entry. Death ascertainment covers the five-year window;',
      'later death dates are assessed in a sensitivity analysis. No history or era covariates; pooled estimates stratify competition.',
      'Delete-one-entry-team jackknife intervals use a t reference with G minus one degrees of freedom, where G is the number of entry teams.',
      'Ratios are observational descriptions.')
    if(file=='promotion_cox_diagnostic')notes <- paste('Time-varying Cox models compare dual with batting roles, adjusting for entry decade,',
      'prior appearances and prior output; the pooled model stratifies competition. Intervals use an entry-team jackknife.',
      'Poor common support and departures from proportional hazards limit interpretation. Estimates are descriptive, not causal.')
    if(file=='promotion_adjustment')notes <- paste('Identical histories, current roles, entry-decade effects and competition strata.',
      'Successively adds prior appearance and output splines. Intervals use an entry-team jackknife.',
      'The sequence measures sensitivity to conditioning and cannot identify a causal role effect.')
    if(file=='promotion_overlap_limits')notes <- paste('Marginal fifth and ninety-fifth percentiles over reference-role risk-set intervals,',
      'separately by competition. Quantiles are unweighted. Prior appearances count matches;',
      'runs and wickets are per match. Person-time retention is duration-weighted.')
    if(file=='promotion_ph')notes <- paste('Rank-transformed Schoenfeld-residual tests for fully adjusted time-varying Cox models.',
      'DF denotes degrees of freedom. Global tests combine all model terms.')
    if(file=='role_contrasts')notes <- paste('Completed appearance landmarks with subsequent play; dual role relative to batting specialists',
      'for runs and bowling specialists for wickets. Outcomes are per match. Decade-adjusted OLS with CR2 entry-team intervals.',
      'RI permutes roles within landmark decade (4,999 draws); its exchangeability null is descriptive, not causal.',
      'MDE is the minimum detectable effect at two-sided 80 per cent power and 5 per cent size under a noncentral t approximation',
      'using the fitted CR2 standard error and degrees of freedom. Held-out T20Is have only three dual players.')
    if(file=='simulation')notes <- sub('follow the original conditional design',
      'are conditioned on the observed player records',notes,fixed=TRUE)
    if(file %in% paste0('simulation_',c('county','odis','sheffield','t20is')))notes <- paste(
      'Thirty common replications per model and scenario, conditional on observed career lengths, roles and era composition.',
      'Priors and specialist floors are re-estimated in each replication. N counts replications.',
      'Bias is the estimated expected count minus the true count; bootstrap entries instead use selection-stability sums.',
      'MCSE is the standard deviation of replicate bias divided by the square root of N.')
    if(grepl('^decomposition',file))notes <- paste(notes,
      'Intervals are entry-team bootstrap percentile intervals. Valid counts usable resamples. Contributions are wickets per match; workload share is a fraction.')
    if(grepl('^matched_wicket_ratios',file)) {
      notes <- paste('Two thousand entry-team bootstrap resamples with percentile intervals.',
        'Ratios compare dual with bowling roles, using matched decade/player weights or pooled appearances as labelled.',
        'Players must have subsequent play. Valid counts usable resamples.')
      notes <- paste(notes,'The held-out T20I dual group has three players.')
    }
    if(file=='appearance_margins')notes <- paste(notes,'Participation is the fraction of appearances with bowling; Balls is balls per bowled match.')
    # Text columns are left aligned; numeric columns retain right alignment.
    textual <- c('Competition','Format','Scope','Player','Discipline','Cohort','Outcome','Model',
      'Variant','Scenario','Quantity','Measure','Margin','Weighting','Role','Pool','Box role',
      'Variable','Sample','Specification','Term')
    align <- paste(ifelse(names(x) %in% textual,'l','r'),collapse='')
    extended_plain_table(x,file,caption,label,notes,align)
  }
  attr(tex_table,'extended_style') <- TRUE
}
