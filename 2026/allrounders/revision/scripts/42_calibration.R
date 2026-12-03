# Randomly split each career to test whether fitted exceedance probabilities predict the noisy
# mean in the other half. Also define known-truth career simulations that retain career lengths
# and empirical output structure while varying zeros, tails and serial dependence.
# Paper exhibits: Appendix Table A8; Appendix Table A9; Appendix Figure A1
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
#   - paper/tables/split_calibration.tex
#   - results/extended/candidate_decomposition.csv
#   - results/extended/fig_reliability.csv
#   - results/extended/macros_calibration.tex
#   - results/extended/split_calibration_replicates.csv
#   - results/extended/split_calibration_summary.csv
#   - results/extended/split_reliability_replicates.csv
# Run order: run_replication.R licensed; position and arguments are fixed in config/run_order.csv.
# Run time: The completed log records 200 splits in each of five competitions but no elapsed timer; allow several minutes (estimate, not a measured duration). Function-only loading takes under a minute.
# Timing machine: Windows x86-64, Intel Core i9-10900X at 3.70 GHz, R 4.5.2.
# Licence: CC BY 4.0 code; separately licensed DAFT records are not distributed.

source(file.path(dirname(sub('^--file=', '', commandArgs(FALSE)[grepl('^--file=', commandArgs(FALSE))])), 'classification_helpers.R'))
set.seed(2412)
args <- commandArgs(TRUE)
stage <- if(length(args))args[1] else 'all'
if(stage %in% c('all','calibration')) {
  decomposition <- list(); split_scores <- list(); reliability <- list()
  # Treat competitions separately: each has its own exposure thresholds, reference population and
  # output distribution.
  for(ci in seq_along(configs)) {
    comp <- names(configs)[ci]; a <- classification_load(comp); c <- a$career; base <- classification_base(a)
    if(comp=='tests') {
      candidates <- which(c$evaluable)[order(-base$q$q_both[c$evaluable])][1:8]
      candidates <- union(candidates,grep('Shakib Al Hasan',c$player,fixed=TRUE))
      for(d in c('bat','bowl')) {
        s <- if(d=='bat')base$sb else base$sw; f <- if(d=='bat')base$fb else base$fw
        pp <- if(d=='bat')base$pb else base$pw; floor <- if(d=='bat')base$bf else base$wf
        decomposition[[d]] <- data.table(comp,player=c$player[candidates],discipline=d,matches=s$n[candidates],
          observed_mean=s$m[candidates],model_SE=sqrt(f$sigma2/s$n[candidates]),
          empirical_SE=sqrt(s$ss[candidates]/pmax(1,s$n[candidates]-1)/s$n[candidates]),prior_mean=f$mu,
          shrinkage_weight=f$tau2/(f$tau2+f$sigma2/s$n[candidates]),posterior_mean=pp$mean[candidates],
          posterior_SD=pp$sd[candidates],floor,observed_margin_SE=(s$m[candidates]-floor)/sqrt(f$sigma2/s$n[candidates]),
          q_bat=base$q$q_bat[candidates],q_bowl=base$q$q_bowl[candidates],q_both=base$q$q_both[candidates])
      }
    }
    # Full-career workload roles and era scales define a fixed target population.
    # Only A outcomes estimate priors and floors. Predict B's noisy mean, adding
    # its sampling variance; also retain the latent-mean probability diagnostic.
    sizes <- tabulate(match(a$pm$player,c$player),nrow(c)); id <- rep(seq_len(nrow(c)),sizes)
    start <- c(0L,head(cumsum(sizes),-1L))
    # Random half-splits remove systematic early/late career differences; training halves alone
    # determine fitted floors and priors.
    for(b in seq_len(200L)) {
      set.seed(2412L+1000L*ci+b)
      random <- runif(nrow(a$pm)); ord <- order(id,random)
      takeA <- rep(seq_len(nrow(c)),floor(sizes/2))
      take <- unlist(lapply(seq_along(sizes),function(i) if(sizes[i]>=2L)
        ord[start[i]+seq_len(floor(sizes[i]/2))] else integer()),use.names=FALSE)
      inA <- rep(FALSE,nrow(a$pm));inA[take] <- TRUE
      for(d in c('bat','bowl')) {
        column <- paste0('y_',d)
        sa <- classification_suff(a$pm[inA],column,c$player); sb <- classification_suff(a$pm[!inA],column,c$player)
        prior <- c$prior_eligible & is.finite(sa$n)
        f <- fit_reml(sa[prior]); valid <- is.finite(sa$n)&is.finite(sb$n)
        post <- posterior(sa[valid],f)
        role <- if(d=='bat')'Batting role' else 'Bowling role'
        floor <- safe_q(sa$m[c$role==role & valid])
        q <- pnorm((post$mean-floor)/sqrt(post$sd^2+f$sigma2/sb$n[valid]))
        latent_q <- pnorm((post$mean-floor)/post$sd)
        ok <- c$evaluable[valid]; target <- as.integer(sb$m[valid]>=floor)
        z <- data.table(q=q[ok],latent_q=latent_q[ok],target=target[ok])
        z[,decile:=pmin(10L,ceiling(frank(q,ties.method='first')/.N*10L))]
        rs <- z[,.(players=.N,predicted=mean(q),observed=mean(target),latent_predicted=mean(latent_q),
          brier=mean((q-target)^2)),by=decile]
        rs[,`:=`(comp=comp,discipline=d,split=b)];reliability[[length(reliability)+1L]] <- rs
        z[,lp:=qlogis(pmin(1-1e-6,pmax(1e-6,q)))]
        calibration <- suppressWarnings(glm(target~lp,data=z,family=binomial()))
        split_scores[[length(split_scores)+1L]] <- data.table(comp,discipline=d,split=b,players=nrow(z),
          brier=mean((z$q-z$target)^2),latent_brier=mean((z$latent_q-z$target)^2),
          intercept=unname(coef(calibration)[1]),slope=unname(coef(calibration)[2]),
          glm_converged=calibration$converged,floor=floor)
      }
      if(b%%50L==0L){cat(comp,b,'random half-splits\n');flush.console()}
    }
  }
  dd <- rbindlist(decomposition);ss <- rbindlist(split_scores);rr <- rbindlist(reliability)
  classification_put(dd,'candidate_decomposition');classification_put(ss,'split_calibration_replicates')
  classification_put(rr,'split_reliability_replicates')
  # Average split diagnostics and report their Monte Carlo variation conditional on these same
  # observed careers.
  summary <- ss[,.(splits=.N,players=mean(players),brier=mean(brier),
    brier_split_mcse=sd(brier)/sqrt(.N),latent_brier=mean(latent_brier),
    intercept=mean(intercept),intercept_split_mcse=sd(intercept)/sqrt(.N),
    slope=mean(slope),slope_split_mcse=sd(slope)/sqrt(.N),failed_glm=sum(!glm_converged)),by=.(comp,discipline)]
  fig <- rr[,.(splits=.N,mean_players=mean(players),predicted=weighted.mean(predicted,players),
    observed=weighted.mean(observed,players),observed_split_lower=quantile(observed,.025),
    observed_split_upper=quantile(observed,.975),latent_predicted=weighted.mean(latent_predicted,players)),
    by=.(comp,discipline,decile)]
  classification_put(summary,'split_calibration_summary');classification_put(fig,'fig_reliability')
  tex_table(summary[,.(Competition=unname(comp_labels[comp]),Discipline=discipline,
    Brier=classification_fmt(brier,3),Intercept=classification_fmt(intercept),Slope=classification_fmt(slope))],
    'split_calibration','Random split-career predictive calibration','tab:extendedsplit',
    '200 random splits. Probabilities predict the held-out half-career mean exceeding the training-half specialist median, including held-out sampling variance. Full-career roles, eligibility and era scales are fixed. Split variation is conditional on these records; it is not independent-player sampling uncertainty or direct validation of latent ability.')
  sh <- dd[grepl('Shakib Al Hasan',player,fixed=TRUE)]
  mac <- list(SplitReplications='200')
  for(d in c('bat','bowl'))for(nm in c('observed_mean','model_SE','shrinkage_weight','posterior_mean','posterior_SD','floor','observed_margin_SE'))
    mac[[paste0('Shakib',d,gsub('_','',nm))]] <- classification_fmt(sh[discipline==d][[nm]],3)
  for(nm in c('q_bat','q_bowl','q_both'))mac[[paste0('Shakib',gsub('_','',nm))]] <- classification_fmt(sh[1][[nm]],3)
  classification_macro(mac,'calibration')
}

# Draw player truth by multiplying each observed career mean by a mean-one
# lognormal factor. This retains observed sorting, zero-only careers, lengths,
# workload and era composition. Empirical scenarios resample each player's own
# paired match outputs. Gaussian deliberately has neither zeros nor skew.
# Generate paired match outcomes with known player means under the chosen scenario and seed;
# return simulated data and true joint exceedance.
simulate_careers <- function(a, scenario, seed) {
  set.seed(seed); p <- copy(a$pm); c <- a$career
  n <- tabulate(match(p$player,c$player),nrow(c)); id <- rep(seq_len(nrow(c)),n)
  y <- as.matrix(p[,.(y_bat,y_bowl)]); means <- rowsum(y,id,reorder=FALSE)/n
  scales <- matrix(exp(rnorm(nrow(c)*2L,0,.3)-.3^2/2),nrow(c),2)
  truth <- means*scales; baseline <- classification_base(a)
  if(scenario=='Gaussian') {
    yy <- truth[id,]+matrix(rnorm(length(y)),nrow(y),2)*
      rep(sqrt(c(baseline$fb$sigma2,baseline$fw$sigma2)),each=nrow(y))
  } else {
    offset <- c(0L,head(cumsum(n),-1L))
    if(scenario=='Block-resampled') {
      bp <- rep(seq_along(n),ceiling(n/5));bn <- sequence(ceiling(n/5));bl <- pmin(5,n[bp]-(bn-1)*5)
      st <- floor(runif(length(bp))*(n[bp]-pmin(n[bp],5)+1))+1
      ix <- rep(offset[bp]+st,bl)+sequence(bl)-1L
      # Circular blocks below give exact expected empirical means, including
      # career endpoints, for a known-truth serial-dependence experiment.
      st <- floor(runif(length(bp))*n[bp])
      local <- (rep(st,bl)+sequence(bl)-1L) %% rep(n[bp],bl)+1L
      ix <- rep(offset[bp],bl)+local
    } else ix <- offset[id]+floor(runif(nrow(p))*n[id])+1L
    yy <- y[ix,,drop=FALSE]*scales[id,]
    if(scenario=='Zero-inflated')yy <- yy*matrix(rbinom(length(yy),1,.75)/.75,nrow(yy),2)
    if(scenario=='Heavy-tailed')yy <- yy*matrix(rt(length(yy),5)^2/(5/3),nrow(yy),2)
    # Mild positive mean-one t5 multiplier: 1 + .25*T conditional on T>-4.
    # Analytic truncated-t mean preserves truth without squaring or clipping.
    if(scenario=='Mild-t5') {
      lo <- -4; nu <- 5; tail <- 1-pt(lo,nu)
      conditional_mean <- ((nu+lo^2)/(nu-1))*dt(lo,nu)/tail
      multiplier <- (1+.25*qt(pt(lo,nu)+runif(length(yy))*tail,nu))/(1+.25*conditional_mean)
      yy <- yy*matrix(multiplier,nrow(yy),2)
    }
    # Heteroscedastic is the unmodified empirical player-specific distribution.
  }
  p[,`:=`(y_bat=yy[,1],y_bowl=yy[,2])]
  if(a$comp %in% c('odis','t20is')) {
    # The no-bowling indicator must travel with the sampled bowling output.
    # In the Gaussian scenario there is no structural point mass by design.
    p[,scorecard_balls:=if(scenario=='Gaussian')as.numeric(yy[,2]!=0) else a$pm$scorecard_balls[ix]]
  }
  aa <- a;aa$pm <- p
  floors <- c(safe_q(truth[c$role=='Batting role',1]),safe_q(truth[c$role=='Bowling role',2]))
  list(a=aa,truth=truth[,1]>=floors[1]&truth[,2]>=floors[2],true_floors=floors)
}
# Compare fitted probabilities with known truth at three cutoffs; return counts, rates, Brier
# loss, count bias and elapsed time.
simulation_score <- function(a,q,truth,scenario,replicate,model,elapsed) {
  ok <- a$career$evaluable; t <- truth[ok]; prob <- q$q_both[ok]
  rbindlist(lapply(c(.3,.5,.7),function(cutoff) {
    selected <- prob>=cutoff; fp <- sum(selected & !t); fn <- sum(!selected & t)
    data.table(comp=a$comp,scenario,replicate,model,cutoff,N=sum(ok),true_count=sum(t),
      classified=sum(selected),false_count=fp,missed_count=fn,
      false_rate=fp/max(1,sum(!t)),missed_rate=if(sum(t))fn/sum(t) else NA_real_,
      false_discovery_fraction=if(sum(selected))fp/sum(selected) else NA_real_,
      expected=sum(prob),expected_bias=sum(prob)-sum(t),brier=mean((prob-t)^2),elapsed_seconds=elapsed)
  }))
}
