# Re-pair bowling and batting records within entry-decade and career-exposure strata to measure
# how much joint output would arise without their observed pairing. Repeat over
# specialist-floor quantiles and report native-rate floors so the rarity result can be
# separated from its chosen output scale.
# Paper exhibits: Main Table 3; Main Figure 4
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
#   - paper/tables/rarity.tex
#   - paper/tables/rate_floors.tex
#   - results/extended/fig_floor_quantile.csv
#   - results/extended/macros_rarity.tex
#   - results/extended/rarity_rate_floors.csv
#   - results/extended/rarity_reference.csv
#   - results/extended/rarity_strata.csv
# Run order: run_replication.R licensed; position and arguments are fixed in config/run_order.csv.
# Run time: The completed log records 5,000 re-pairings for all five competitions but no elapsed timer; allow several minutes (estimate).
# Timing machine: Windows x86-64, Intel Core i9-10900X at 3.70 GHz, R 4.5.2.
# Licence: CC BY 4.0 code; separately licensed DAFT records are not distributed.

source(file.path(dirname(sub('^--file=', '', commandArgs(FALSE)[grepl('^--file=', commandArgs(FALSE))])), 'classification_helpers.R'))
set.seed(2412)
draws <- max(5000L,as.integer(Sys.getenv('ALLROUNDERS_PERM_DRAWS','5000')))
all_summary <- list(); all_curve <- list(); all_strata <- list(); all_rates <- list()
# Re-pair bowling within the chosen exposure strata and return null counts, floor-quantile curves
# and stratum sizes.
permutation_reference <- function(a, base, variant, seed) {
  set.seed(seed); c <- a$career
  ix <- which(c$evaluable & (variant!='Within dual workload' | c$role=='All-round role'))
  z <- c[ix]; N <- nrow(z)
  # Entry decade and fixed career-appearance bands; no outcome-based strata.
  strata <- if(variant=='Unstratified') rep('All',N) else
    paste(z$entry_decade,cut(z$matches,c(0,25,50,100,200,Inf),right=FALSE),sep=':')
  groups <- split(seq_len(N),strata)
  qq <- seq(.1,.9,.1)
  bf <- vapply(qq,function(q)safe_q(base$sb$m[c$role=='Batting role'],q),numeric(1))
  wf <- vapply(qq,function(q)safe_q(base$sw$m[c$role=='Bowling role'],q),numeric(1))
  ub <- outer(base$sb$m[ix],bf,'>='); vb <- outer(base$sw$m[ix],wf,'>=')
  up <- pnorm(sweep(outer(base$pb$mean[ix],bf,'-'),1,base$pb$sd[ix],'/'))
  vp <- pnorm(sweep(outer(base$pw$mean[ix],wf,'-'),1,base$pw$sd[ix],'/'))
  # Keep raw joint exceedances and probability-cutoff classifications separate throughout the
  # re-pairing experiment.
  raw <- prob <- matrix(0,draws,length(qq))
  # Repeat the seeded resampling to estimate the reference distribution; retain paired outputs
  # within each draw.
  for(b in seq_len(draws)) {
    perm <- seq_len(N)
    # Shuffle bowling only inside entry-decade and exposure cells. Singleton cells stay fixed; no
    # outcome is used to define a cell.
    for(g in groups) if(length(g)>1L) perm[g] <- g[sample.int(length(g))]
    raw[b,] <- colSums(ub*vb[perm,,drop=FALSE])
    prob[b,] <- colSums(up*vp[perm,,drop=FALSE]>=.5)
  }
  curve <- rbindlist(lapply(seq_along(qq),function(k) rbindlist(lapply(c('Raw means','Probability >= 0.5'),function(type) {
    null <- if(type=='Raw means')raw[,k] else prob[,k]
    observed <- if(type=='Raw means')sum(ub[,k]&vb[,k]) else sum(up[,k]*vp[,k]>=.5)
    data.table(comp=a$comp,variant,type,floor_quantile=qq[k],N,bat_floor=bf[k],bowl_floor=wf[k],
      observed,null_mean=mean(null),null_lower=as.numeric(quantile(null,.025)),null_upper=as.numeric(quantile(null,.975)),
      observed_expected=if(mean(null)>0)observed/mean(null) else NA_real_,
      lower_tail_p=(1+sum(null<=observed))/(draws+1),null_mean_mcse=sd(null)/sqrt(draws),draws)
  }))))
  summary <- curve[abs(floor_quantile-.5)<1e-8]
  k <- 5L
  summary[, `:=`(n_bat=sum(ub[,k]),n_bowl=sum(vb[,k]),independence_raw=sum(ub[,k])*sum(vb[,k])/N,
    n_prob_bat=sum(up[,k]>=.5),n_prob_bowl=sum(vp[,k]>=.5),strata=length(groups),
    singleton_players=sum(lengths(groups)==1L),movable_players=sum(lengths(groups)[lengths(groups)>1L]))]
  list(summary=summary,curve=curve,strata=data.table(comp=a$comp,variant,stratum=names(groups),players=lengths(groups)))
}
# Treat competitions separately: each has its own exposure thresholds, reference population and
# output distribution.
for(ci in seq_along(configs)) {
  comp <- names(configs)[ci]; a <- classification_load(comp); base <- classification_base(a); c <- a$career
  for(vi in seq_along(c('Stratified','Unstratified','Within dual workload'))) {
    variant <- c('Stratified','Unstratified','Within dual workload')[vi]
    z <- permutation_reference(a,base,variant,2412L+100L*ci+vi)
    all_summary[[length(all_summary)+1L]] <- z$summary
    all_curve[[length(all_curve)+1L]] <- z$curve
    all_strata[[length(all_strata)+1L]] <- z$strata
  }
  # Native rate appendix deliberately changes the estimand and uses wickets in
  # every format. Both rates and floors are based on observed career totals.
  br <- c$bat_runs/pmax(1,c$innings_batted); wr <- c$wickets/pmax(1,c$scorecard_balls)
  bf <- safe_q(br[c$role=='Batting role']); wf <- safe_q(wr[c$role=='Bowling role'])
  ok <- c$evaluable; nb <- sum(br[ok]>=bf); nw <- sum(wr[ok]>=wf)
  all_rates[[comp]] <- data.table(comp,N=sum(ok),bat_floor_runs_per_innings=bf,bowl_floor_wickets_per_ball=wf,
    n_bat=nb,n_bowl=nw,raw_both=sum(br[ok]>=bf & wr[ok]>=wf),independence=nb*nw/sum(ok))
  cat(comp,'rarity references complete\n'); flush.console()
  classification_put(rbindlist(all_summary),'rarity_reference');classification_put(rbindlist(all_curve),'fig_floor_quantile')
}
s <- rbindlist(all_summary); rates <- rbindlist(all_rates)
classification_put(rbindlist(all_strata),'rarity_strata');classification_put(rates,'rarity_rate_floors')
tab <- s[variant=='Stratified' & type=='Raw means',.(Competition=unname(comp_labels[comp]),N,
  Bat=n_bat,Bowl=n_bowl,Joint=observed,Independent=classification_fmt(independence_raw,1),
  `Stratified null`=classification_fmt(null_mean,1),`95 percent range`=paste(null_lower,null_upper,sep='--'))]
tex_table(tab,'rarity','Observed joint output and re-pairing references','tab:extendedrarity',
  'Eligible players; median specialist per-match floors. Bat and Bowl count players exceeding the batting and bowling floors; Joint counts those exceeding both. Independent is the product of the two marginal counts divided by N. Re-pairing preserves entry decade and career-appearance bands within competition; 5,000 draws. The range contains the central null draws. The null describes output sorting conditional on exposure, not innate ability. Appendix references use separate draws, so their means can differ by up to 0.3.')
tex_table(rates[,.(Competition=unname(comp_labels[comp]),N,`Runs/innings floor`=classification_fmt(bat_floor_runs_per_innings),
  `Wickets/ball floor`=classification_fmt(bowl_floor_wickets_per_ball,4),Bat=n_bat,Bowl=n_bowl,Joint=raw_both,
  Independent=classification_fmt(independence,1))], 'rate_floors','Native rate floors','tab:extendedrates',
  'Raw career means and median specialist floors; the eligible population is unchanged. Wickets replace containment in limited-overs formats. These are rate, not per-appearance, comparisons.')
mac <- list()
# Apply the same analysis to each competition, retaining its own population and specialist
# reference groups.
for(co in names(configs)) {
  x <- s[comp==co & variant=='Stratified' & type=='Raw means']; tag <- paste0(toupper(substr(co,1,1)),substring(co,2))
  for(nm in c('N','n_bat','n_bowl','observed','independence_raw','null_mean','null_lower','null_upper','observed_expected','lower_tail_p'))
    mac[[paste0('Rarity',tag,gsub('_','',nm))]] <- classification_fmt(x[[nm]],if(nm %in% c('N','n_bat','n_bowl','observed','null_lower','null_upper'))0 else if(nm=='lower_tail_p')4 else 2)
}
# T20 uses letters only in TeX command names.
names(mac) <- gsub('20','Twenty',names(mac)); classification_macro(mac,'rarity')
