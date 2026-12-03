# Compare seven ways to estimate whether batting and bowling output exceed specialist floors.
# Paired moving blocks preserve within-career dependence, while alternative prior and hurdle
# models test distributional assumptions; their probability and stability summaries remain
# distinct.
# Paper exhibits: Main Table 4; Appendix Table A10; Appendix Table A11
# Paths below are relative to revision/; ../ is the package root.
# Inputs (including sourced code; optional/resume inputs are marked):
#   - config/data_gate.json
#   - data/analysis/analysis_county.rds
#   - data/analysis/analysis_odis.rds
#   - data/analysis/analysis_sheffield.rds
#   - data/analysis/analysis_t20is.rds
#   - data/analysis/analysis_tests.rds
#   - scripts/classification_helpers.R
# Outputs (private intermediate records are produced only in licensed execution):
#   - paper/macros_classification.tex
#   - paper/tables/marginal_models.tex
#   - results/extended/autocorrelation_players.csv
#   - results/extended/autocorrelation_summary.csv
#   - results/extended/block_floor_draws.csv
#   - results/extended/macros_marginal.tex
#   - results/extended/marginal_counts.csv
#   - results/extended/marginal_envelope.csv
#   - results/extended/marginal_fit_diagnostics.csv
#   - results/extended/marginal_player_envelope.csv
#   - results/extended/marginal_player_probabilities.csv
#   - results/extended/marginal_test_candidates.csv
#   - results/extended/npmle_prior_grid.csv
# Run order: run_replication.R licensed; position and arguments are fixed in config/run_order.csv.
# Run time: The completed log records all five competitions and 500 block draws per block length but no elapsed timer; allow tens of minutes (estimate, driven by NPMLE and hurdle fits).
# Timing machine: Windows x86-64, Intel Core i9-10900X at 3.70 GHz, R 4.5.2.
# Licence: CC BY 4.0 code; separately licensed DAFT records are not distributed.

source(file.path(dirname(sub('^--file=', '', commandArgs(FALSE)[grepl('^--file=', commandArgs(FALSE))])), 'classification_helpers.R'))
set.seed(2412)
draws <- as.integer(Sys.getenv('ALLROUNDERS_BLOCK_DRAWS','500'))
models <- list(); diagnostics <- list(); grids <- list(); floors <- list(); autocorr <- list()
# Treat competitions separately: each has its own exposure thresholds, reference population and
# output distribution.
for(ci in seq_along(configs)) {
  comp <- names(configs)[ci]; a <- classification_load(comp); base <- classification_base(a)
  # Attach model metadata and conditional bounds to aligned probability rows, then append them to
  # this competition's fit collection.
  add <- function(q,model,kind='posterior; independent margins') {
    models[[length(models)+1L]] <<- classification_model_rows(a,q,model,kind)
  }
  add(base$q,'Gaussian baseline')
  dp <- classification_base(a,TRUE); add(dp$q,'Discipline-specific prior')
  diagnostics[[length(diagnostics)+1L]] <- data.table(comp,model='Discipline-specific prior',
    column=c('y_bat','y_bowl'),prior_mean=c(dp$fb$mu,dp$fw$mu),baseline_prior_mean=c(base$fb$mu,base$fw$mu),
    prior_players=c(sum(a$career$innings_batted>=20),sum(a$career$scorecard_balls>=ball_min[[comp]])))
  np <- classification_npmle(a,base);add(np$q,'Grid NPMLE prior')
  for(d in c('bat','bowl')) {
    z <- copy(np[[d]]$grid);z[,`:=`(comp=comp,discipline=d)];grids[[length(grids)+1L]] <- z
    diagnostics[[length(diagnostics)+1L]] <- data.table(comp,model='Grid NPMLE prior',column=d,
      iterations=np[[d]]$iterations,em_delta=np[[d]]$delta,em_converged=np[[d]]$converged)
  }
  # Vary contiguous block length to check sensitivity to serial dependence while keeping batting
  # and bowling paired.
  for(block in c(3L,5L,10L)) {
    bt <- classification_boot(a,block,draws,2412L+ci*100L+block)
    add(bt$q,paste('Paired block',block),'bootstrap selection frequency; direct joint')
    ff <- bt$floors;ff[,`:=`(comp=comp,block=block)];floors[[length(floors)+1L]] <- ff
  }
  cat(comp,'baseline, NPMLE and blocks done; fitting hurdle\n');flush.console()
  hu <- classification_hurdle(a,base,1000L,2412L+ci*100L)
  add(hu$q,'Two-part hurdle','conditional EB probability; empirical smearing; independent parts and margins')
  hd <- hu$diagnostics;hd[,`:=`(comp=comp,model='Two-part hurdle')];diagnostics[[length(diagnostics)+1L]] <- hd
  for(d in c('y_bat','y_bowl')) {
    # Lag correlation uses player-demeaned adjacent appearances. Report the
    # finite-career AR(1) approximation as a diagnostic, not a fitted correction.
    ac <- a$pm[, {
      y <- get(d); n <- length(y)
      rho <- if(n>=5L && sd(y[-1])>0 && sd(y[-n])>0)cor(y[-1],y[-n]) else NA_real_
      rr <- max(-.95,min(.95,rho)); vif <- if(is.finite(rr))1+2*sum((1-seq_len(n-1)/n)*rr^seq_len(n-1)) else NA_real_
      .(matches=n,rho=rho,vif=vif)
    },by=player]
    ac <- merge(ac,a$career[,.(player,evaluable,prior_eligible)],by='player')
    ac[,`:=`(comp=comp,discipline=d)];autocorr[[length(autocorr)+1L]] <- ac
  }
  classification_put(rbindlist(models),'marginal_player_probabilities')
  classification_put(rbindlist(diagnostics,fill=TRUE),'marginal_fit_diagnostics')
  cat(comp,'all marginal models complete\n');flush.console()
}
z <- rbindlist(models); counts <- classification_count(z)
classification_put(counts,'marginal_counts');classification_put(rbindlist(grids),'npmle_prior_grid')
classification_put(rbindlist(floors),'block_floor_draws')
ac <- rbindlist(autocorr);classification_put(ac,'autocorrelation_players')
acs <- ac[evaluable==TRUE & is.finite(rho),.(players=.N,median_rho=median(rho),mean_rho=mean(rho),
  q25_rho=quantile(rho,.25),q75_rho=quantile(rho,.75),median_vif=median(vif),mean_vif=mean(vif)),by=.(comp,discipline)]
classification_put(acs,'autocorrelation_summary')
# Take playerwise extrema of conditional bounds before summing; the model envelope is a
# sensitivity range, not a confidence interval.
envelope <- z[eligible==TRUE,.(q_lower=min(lower),q_upper=max(upper),
  estimate_min=min(q_both),estimate_max=max(q_both)),by=.(comp,player)]
classification_put(envelope,'marginal_player_envelope')
env <- envelope[,.(certain=sum(q_lower>=.5),possible=sum(q_upper>=.5),
  expected_lower=sum(q_lower),expected_upper=sum(q_upper)),by=comp]
env <- merge(env,counts[,.(model_expected_min=min(expected),model_expected_max=max(expected),
  model_count_min=min(classified),model_count_max=max(classified)),by=comp],by='comp')
classification_put(env,'marginal_envelope')
candidate <- z[comp=='tests' & model=='Gaussian baseline' & eligible==TRUE][order(-q_both)][1:8,player]
classification_put(z[comp=='tests' & player %in% candidate],'marginal_test_candidates')
tex_table(counts[,.(Competition=unname(comp_labels[comp]),Model=model,Count=classified,
  Expected=classification_fmt(expected),`Count bounds`=paste(certain,possible,sep='--'),
  `Expected bounds`=paste(classification_fmt(expected_lower),classification_fmt(expected_upper),sep='--'))],
  'marginal_models','Sensitivity to marginal models and paired resampling','tab:extendedmarginal',
  'Median floors and cutoff 0.5. Bootstrap entries are selection frequencies from 500 paired within-player moving-block resamples, including jointly resampled specialist floors; their sum is a stability summary, not a posterior expected count. The hurdle uses empirical residual smearing and deterministic quadrature. NPMLE uses the selected verified support grid. Other rows condition on estimated hyperparameters and observed floors. Bounds are conditional on each row\'s marginals.')
mac <- list(BlockDraws=as.character(draws))
# Apply the same analysis to each competition, retaining its own population and specialist
# reference groups.
for(co in names(configs)) {
  x <- env[comp==co];tag <- gsub('20','Twenty',paste0(toupper(substr(co,1,1)),substring(co,2)))
  for(nm in setdiff(names(x),'comp'))mac[[paste0('Marginal',tag,gsub('_','',nm))]] <- classification_fmt(x[[nm]],if(grepl('count|certain|possible',nm))0 else 2)
}
classification_macro(mac,'marginal')
