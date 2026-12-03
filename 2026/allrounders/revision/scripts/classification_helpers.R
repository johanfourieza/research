# Provide the marginal estimators used to assess specialist-relative dual output. The functions
# distinguish Gaussian shrinkage, paired resampling, grid mixing distributions and
# participation/conditional-output models while returning comparable exceedance probabilities.
# Paper exhibits: Shared analytical or rendering support; see EXHIBIT_MAP.csv.
# Paths below are relative to revision/; ../ is the package root.
# Inputs (including sourced code; optional/resume inputs are marked):
#   - config/data_gate.json
#   - data/analysis/analysis_county.rds
#   - data/analysis/analysis_odis.rds
#   - data/analysis/analysis_sheffield.rds
#   - data/analysis/analysis_t20is.rds
#   - data/analysis/analysis_tests.rds
#   - results/extended/npmle_selected.csv (optional; required to use the recorded selected grids)
#   - scripts/analysis_common.R
#   - scripts/promotion_helpers.R
#   - scripts/table_style.R
#   - results/extended/macros_calibration.tex (existing macro groups when combining outputs)
#   - results/extended/macros_marginal.tex (existing macro groups when combining outputs)
#   - results/extended/macros_rarity.tex (existing macro groups when combining outputs)
#   - results/extended/macros_currency.tex (existing macro groups when combining outputs)
# Outputs (private intermediate records are produced only in licensed execution):
#   - results/extended/{name}.csv (classification_put argument; atomic .{name}-*.pending temporary file)
#   - results/extended/macros_{group}.tex (group = calibration, marginal, rarity, currency)
#   - paper/macros_classification.tex
# Run order: Sourced by the analytical or rendering module named in the code; no independent estimation stage.
# Run time: Under a minute to load; estimator time is charged to the calling analysis.
# Timing machine: Windows x86-64, Intel Core i9-10900X at 3.70 GHz, R 4.5.2.
# Licence: CC BY 4.0 code; separately licensed DAFT records are not distributed.

source(file.path(dirname(sub('^--file=', '', commandArgs(FALSE)[grepl('^--file=', commandArgs(FALSE))])), 'analysis_common.R'))
source(file.path(revision_dir, 'scripts/promotion_helpers.R'))
source(file.path(revision_dir, 'scripts/table_style.R'))
require_data_gate('output uncertainty')
set.seed(2412)
classification_dir <- file.path(revision_dir, 'results/extended')
dir.create(classification_dir, recursive=TRUE, showWarnings=FALSE)
# Write a named extended-result CSV through a temporary file and atomic replacement so an
# interrupted write preserves the last complete result.
classification_put <- function(x, name) {
  # Write fully before replacing the last successful checkpoint. A transient
  # filesystem error must not truncate the only copy of a long simulation.
  target <- file.path(classification_dir,paste0(name,'.csv'))
  pending <- tempfile(pattern=paste0('.',name,'-'),tmpdir=classification_dir,fileext='.pending')
  on.exit(if(file.exists(pending))unlink(pending),add=TRUE)
  success <- FALSE
  for(attempt in 1:3) {
    result <- try(fwrite(x,pending),silent=TRUE)
    if(!inherits(result,'try-error')) {success <- TRUE;break}
    Sys.sleep(.25)
  }
  if(!success)stop('CSV write failed without replacing checkpoint: ',target)
  replaced <- FALSE
  for(attempt in 1:20) {
    if(suppressWarnings(file.rename(pending,target))) {replaced <- TRUE;break}
    Sys.sleep(.1)
  }
  if(!replaced)stop('Could not replace checkpoint: ',target)
  invisible(target)
}
# Format numerical values at a specified fixed decimal precision for the classification displays.
classification_fmt <- function(x, digits=2) formatC(x, format='f', digits=digits)
# Write named formatted values as LaTeX commands and combine the analytical macro groups into the
# manuscript interface file.
classification_macro <- function(values, group) {
  stopifnot(all(grepl('^[A-Za-z]+$', names(values))))
  path <- file.path(classification_dir, paste0('macros_', group, '.tex'))
  writeLines(sprintf('\\newcommand{\\Rthree%s}{%s}', names(values), values), path)
  files <- sort(list.files(classification_dir, '^macros_.*[.]tex$', full.names=TRUE))
  writeLines(unlist(lapply(files, readLines)), file.path(revision_dir, 'paper/macros_classification.tex'))
}
# Load the selected competition's prepared analysis object and sort careers and matches into the
# common player order.
classification_load <- function(comp) {
  a <- readRDS(file.path(revision_dir, 'data/analysis', paste0('analysis_', comp, '.rds')))
  setorder(a$career, player); setorder(a$pm, player, start_date, match_id)
  a$comp <- comp
  a
}
# Compute sufficient statistics for an output column and align them to the supplied career-player
# order.
classification_suff <- function(p, column, players) {
  s <- suff(p, column); setkey(s, player); s[players, on='player']
}
# Fit the baseline or discipline-specific Gaussian priors and return specialist floors, posterior
# moments and exceedance probabilities.
classification_base <- function(a, discipline_prior=FALSE, floor_quantile=.5) {
  c <- a$career; p <- a$pm
  sb <- classification_suff(p, 'y_bat', c$player); sw <- classification_suff(p, 'y_bowl', c$player)
  ib <- if(discipline_prior) c$innings_batted>=20 else c$prior_eligible
  iw <- if(discipline_prior) c$scorecard_balls>=ball_min[[a$comp]] else c$prior_eligible
  fb <- fit_reml(sb[ib]); fw <- fit_reml(sw[iw])
  pb <- posterior(sb, fb); pw <- posterior(sw, fw)
  bf <- safe_q(sb$m[c$role=='Batting role'], floor_quantile)
  wf <- safe_q(sw$m[c$role=='Bowling role'], floor_quantile)
  u <- pnorm((pb$mean-bf)/pb$sd); v <- pnorm((pw$mean-wf)/pw$sd)
  list(q=data.table(player=c$player, q_bat=u, q_bowl=v, q_both=u*v),
       sb=sb, sw=sw, fb=fb, fw=fw, pb=pb, pw=pw, bf=bf, wf=wf)
}
# Attach competition, model and eligibility to aligned probability rows and calculate the
# conditional Frechet bounds.
classification_model_rows <- function(a, q, model, probability_kind='posterior; independent margins') {
  c <- a$career
  stopifnot(identical(c$player, q$player), all(is.finite(as.matrix(q[,.(q_bat,q_bowl,q_both)]))))
  z <- copy(q); z[, `:=`(comp=a$comp, model=model, probability_kind=probability_kind,
                         eligible=c$evaluable, matches=c$matches, role=as.character(c$role))]
  z[, `:=`(lower=pmax(0,q_bat+q_bowl-1), upper=pmin(q_bat,q_bowl))]
  stopifnot(all(z$q_both>=z$lower-1e-10),all(z$q_both<=z$upper+1e-10))
  z
}
# Aggregate eligible probability rows into threshold counts, expected sums and conditional
# lower/upper bounds by model.
classification_count <- function(z) z[eligible==TRUE, .(eligible=.N, classified=sum(q_both>=.5),
  expected=sum(q_both), certain=sum(lower>=.5), possible=sum(upper>=.5),
  expected_lower=sum(lower), expected_upper=sum(upper)), by=.(comp, model, probability_kind)]

# Ordinary (non-circular) moving blocks; both disciplines share every draw.
# Sample ordinary contiguous blocks within a career and truncate to its original length; return
# appearance indices.
classification_block_index <- function(n, block) {
  block <- min(block,n); starts <- sample.int(n-block+1L, ceiling(n/block), replace=TRUE)
  as.vector(outer(seq.int(0L,block-1L),starts,'+'))[seq_len(n)]
}
# Resample paired batting/bowling career blocks and jointly resample specialist floors; return
# marginal and joint selection frequencies.
classification_boot <- function(a, block=5L, draws=500L, seed=2412L) {
  set.seed(seed)
  c <- a$career
  y <- as.matrix(a$pm[,.(y_bat,y_bowl)]); N <- nrow(c)
  n <- tabulate(match(a$pm$player,c$player),N)
  stopifnot(identical(as.character(a$pm$player),rep(c$player,n)))
  block_player <- rep(seq_len(N),ceiling(n/block))
  block_number <- sequence(ceiling(n/block))
  block_length <- pmin(block,n[block_player]-(block_number-1L)*block)
  offset <- c(0L,head(cumsum(n),-1L))
  group <- rep(seq_len(N),n)
  hits <- matrix(0,N,3); floors <- matrix(NA_real_,draws,2)
  # Repeat the seeded resampling to estimate the reference distribution; retain paired outputs
  # within each draw.
  for(b in seq_len(draws)) {
    starts <- floor(runif(length(block_player))*(n[block_player]-pmin(n[block_player],block)+1L))+1L
    take <- rep(offset[block_player]+starts,block_length)+sequence(block_length)-1L
    m <- rowsum(y[take,,drop=FALSE],group,reorder=FALSE)/n
    # One shared player resample carries dependence between both specialist floors.
    ix <- sample.int(N,N,replace=TRUE)
    bf <- safe_q(m[ix[c$role[ix]=='Batting role'],1]); wf <- safe_q(m[ix[c$role[ix]=='Bowling role'],2])
    u <- m[,1]>=bf; v <- m[,2]>=wf
    hits <- hits+cbind(u,v,u&v); floors[b,] <- c(bf,wf)
  }
  list(q=data.table(player=c$player,q_bat=hits[,1]/draws,q_bowl=hits[,2]/draws,q_both=hits[,3]/draws),
       floors=data.table(replicate=seq_len(draws),bat_floor=floors[,1],bowl_floor=floors[,2]))
}

# Grid NPMLE mixing distribution, with baseline sampling variances to isolate
# sensitivity to the prior shape. EM tolerance and achieved residual are saved.
# Fit a discrete mixing prior to the supplied means and sampling variances; return tail
# probabilities, support masses and a full-grid optimality check.
classification_npmle_margin <- function(s, fit, prior, floor, points=161L, maxit=2000L,
                            sparse=TRUE) {
  # Hold Gaussian sampling variances fixed to isolate sensitivity to the shape of the
  # player-effect prior.
  se <- sqrt(fit$sigma2/s$n)
  grid <- seq(min(s$m[prior])-2*median(se[prior]),max(s$m[prior])+2*median(se[prior]),length.out=points)
  ll <- outer(s$m,grid,'-')/se
  ll <- -.5*ll^2; ll <- ll-apply(ll,1,max); lik <- exp(ll)
  full_lp <- lik[prior,,drop=FALSE]
  # Begin on a spread-out subset, then add improving points from the FULL
  # requested grid. Every final fit is checked against every support point.
  active <- if(sparse)unique(round(seq(1,points,length.out=min(points,81L)))) else seq_len(points)
  lp <- full_lp[,active,drop=FALSE];w <- rep(1/length(active),length(active));delta <- Inf
  # Algebraically identical EM update without two full responsibility matrices.
  # Apply one mixture-weight EM update on the current support using the precomputed likelihood
  # matrix.
  em <- function(w) w*as.vector(crossprod(lp,1/pmax(1e-300,as.vector(lp %*% w))))/nrow(lp)
  # Return the current mixture log likelihood from support weights and precomputed likelihoods;
  # used to accept only improving steps.
  objective <- function(w) sum(log(pmax(1e-300,as.vector(lp %*% w))))
  oldobj <- objective(w)
  for(it in seq_len(maxit)) {
    # Safeguarded squared-EM acceleration on the probability simplex. Accept
    # acceleration only when the actual mixture likelihood increases.
    w1 <- em(w); w2 <- em(w1); r <- w1-w; v <- w2-2*w1+w
    alpha <- -max(1,min(100,sqrt(sum(r*r)/max(1e-30,sum(v*v)))))
    trial <- pmax(0,w-2*alpha*r+alpha^2*v);trial <- trial/sum(trial)
    trial <- em(trial)
    obj <- objective(trial)
    if(!is.finite(obj) || obj<oldobj) {trial <- w2;obj <- objective(trial)}
    if(sparse && it%%100L==0L && length(w)<=500L) {
      # On the active support, nonnegative unnormalised masses minimise
      # -mean(log(L w)) + sum(w); its optimum automatically has sum(w)=1.
      # Bound-constrained Newton optimisation can remove an atom exactly.
      # Return the convex negative mean mixture log likelihood plus total mass for nonnegative,
      # unnormalised support weights.
      fn <- function(v)-mean(log(pmax(1e-300,as.vector(lp %*% v))))+sum(v)
      # Return the analytic gradient of the nonnegative mixture-mass objective for the supplied
      # support weights.
      gr <- function(v)1-as.vector(crossprod(lp,1/pmax(1e-300,as.vector(lp %*% v))))/nrow(lp)
      # Return the analytic Hessian of the mixture-mass objective from the density-scaled
      # likelihood matrix.
      hs <- function(v)crossprod(lp/pmax(1e-300,as.vector(lp %*% v)))/nrow(lp)
      opt <- try(nlminb(trial,fn,gr,hs,lower=rep(0,length(trial)),
        control=list(iter.max=300,eval.max=600,rel.tol=1e-13,x.tol=1e-11)),silent=TRUE)
      if(!inherits(opt,'try-error') && sum(opt$par)>0) {
        nextw <- opt$par/sum(opt$par);nextobj <- objective(nextw)
        if(is.finite(nextobj) && nextobj>=obj) {trial <- nextw;obj <- nextobj}
      }
    }
    if(sparse && it%%10L==0L && length(w)<=500L) {
      # A safeguarded equality-constrained Newton step accelerates the same
      # concave mixture-weight likelihood on the active simplex. The ridge
      # only stabilises the search direction; acceptance uses the exact target.
      density <- pmax(1e-300,as.vector(lp %*% trial))
      scaled <- lp/density; grad <- colMeans(scaled)
      H <- crossprod(scaled)/nrow(lp)+diag(1e-10,length(trial))
      direction <- tryCatch({
        solution <- solve(H,cbind(grad,rep(1,length(grad))))
        solution[,1]-solution[,2]*sum(solution[,1])/sum(solution[,2])
      },error=function(e)rep(0,length(trial)))
      negative <- direction<0
      step <- if(any(negative))min(1,min(-trial[negative]/direction[negative])) else 1
      for(ls in 1:20) {
        nextw <- pmax(0,trial+step*direction);nextw <- nextw/sum(nextw)
        nextobj <- objective(nextw)
        if(is.finite(nextobj) && nextobj>=obj) {trial <- nextw;obj <- nextobj;break}
        step <- step/2
      }
    }
    delta <- max(abs(trial-w)); gain <- (obj-oldobj)/nrow(lp);w <- trial;oldobj <- obj
    candidate <- gain<1e-9 && delta<1e-5
    if(sparse && it%%10L==0L) {
      # Drop negligible weights only with a full-grid directional derivative
      # check. Inactive supports that improve the likelihood are reintroduced.
      # This changes computation, not the finite-grid likelihood or estimator.
      density <- pmax(1e-300,as.vector(lp %*% w))
      score <- as.vector(crossprod(full_lp,1/density))/nrow(full_lp)
      # A positive full-grid directional derivative means an omitted support atom could improve
      # likelihood; small weight changes alone are insufficient.
      kkt <- max(score)-1
      # The full-grid KKT bound certifies the concave likelihood directly.
      # Adjacent, nearly indistinguishable atoms may exchange weight even at
      # the optimum; requiring tiny weight changes would stall those fits.
      if(kkt<1e-8)break
      full_w <- numeric(points);full_w[active] <- w
      # Exact vertex exchange supplies an improving step even when a tiny new
      # atom is ignored by a relative-tolerance optimiser. Transfer mass from
      # the worst occupied support to the best full-grid support; the one-
      # dimensional log likelihood is concave and its derivative is monotone.
      best <- which.max(score);occupied <- which(full_w>1e-12)
      worst <- occupied[which.min(score[occupied])]
      if(best!=worst) {
        difference <- full_lp[,best]-full_lp[,worst];limit <- full_w[worst]
        # Return the likelihood derivative when transferring mass from the worst occupied atom to
        # the best full-grid atom.
        derivative <- function(t)sum(difference/pmax(1e-300,density+t*difference))
        if(derivative(0)>0) {
          transfer <- if(derivative(limit)>=0)limit else uniroot(derivative,c(0,limit),tol=1e-13)$root
          full_w[best] <- full_w[best]+transfer;full_w[worst] <- full_w[worst]-transfer
        }
      }
      active <- which(full_w>=1e-12);w <- full_w[active]/sum(full_w[active]);lp <- full_lp[,active,drop=FALSE]
      oldobj <- objective(w)
    } else if(!sparse && candidate)break
  }
  density <- pmax(1e-300,as.vector(lp %*% w))
  kkt <- max(as.vector(crossprod(full_lp,1/density))/nrow(full_lp))-1
  full_w <- numeric(points);full_w[active] <- w;w <- full_w
  # Combine fitted support masses with each player likelihood, normalise posterior masses, and
  # sum atoms above the floor.
  post <- sweep(lik,2,w,'*'); post <- post/rowSums(post)
  list(q=rowSums(post[,grid>=floor,drop=FALSE]), grid=data.table(value=grid,weight=w),
       iterations=it, delta=delta, kkt=kkt,active_points=length(active),
       converged=if(sparse)kkt<1e-8 else gain<1e-9 && delta<1e-5)
}
# Fit both marginal grid priors at the selected resolution and return their independent joint
# exceedance probabilities and diagnostics.
classification_npmle <- function(a, base=classification_base(a), points=NULL, maxit=10000L) {
  if(is.null(points)) {
    selection_path <- file.path(classification_dir,'npmle_selected.csv')
    points <- if(file.exists(selection_path))fread(selection_path)[comp==a$comp,points] else 641L
    if(nzchar(Sys.getenv('ALLROUNDERS_NPMLE_POINTS')))points <- as.integer(Sys.getenv('ALLROUNDERS_NPMLE_POINTS'))
    stopifnot(length(points)==1L,is.finite(points))
  }
  b <- classification_npmle_margin(base$sb,base$fb,a$career$prior_eligible,base$bf,points,maxit)
  w <- classification_npmle_margin(base$sw,base$fw,a$career$prior_eligible,base$wf,points,maxit)
  list(q=data.table(player=a$career$player,q_bat=b$q,q_bowl=w$q,q_both=b$q*w$q),bat=b,bowl=w)
}

# Binomial random intercept for participation, followed by a log-scale positive
# fit (production Gaussian REML plus empirical smearing) or signed Student t.
# the matched diagnosis. Hyperparameters and observed floors are conditioned on.
# Fit participation and conditional output, then integrate their product above a floor using
# quadrature or seeded Monte Carlo.
classification_hurdle_margin <- function(a, column, floor, draws=1000L, seed=2412L,
                             correction='smearing', integration='quadrature', nodes=64L) {
  set.seed(seed)
  p <- a$pm; c <- a$career
  containment <- column=='y_bowl' && a$comp %in% c('odis','t20is')
  # Gaussian synthetic outputs may be negative even for runs/wickets. Dropping
  # them silently changes the mean being estimated. The signed conditional
  # model handles these samples; real nonnegative outcomes retain the hurdle.
  signed <- containment || (correction!='reference' && any(p[[column]]<0))
  # Separate structural participation from output conditional on activity, retaining signed
  # values where containment requires them.
  z <- p[,.(player,y=get(column),active=if(containment) scorecard_balls>0 else
    if(signed) get(column)!=0 else get(column)>0)]
  ag <- z[,.(success=sum(active),failure=sum(!active)),by=player]
  ag[,player:=factor(player,levels=c$player)]
  boundary <- sum(ag$failure)==0L || sum(ag$success)==0L
  # Handle all-participating or never-participating samples as exact boundary cases rather than
  # failed logistic fits.
  if(boundary) {
    # A constant participation component is a boundary model, not a failed
    # logistic random-intercept fit. Gaussian simulations have no zero mass.
    eta <- rep(if(sum(ag$failure)==0L)Inf else -Inf,nrow(c));seeta <- rep(0,nrow(c))
    participation_ok <- participation_hessian <- TRUE
  } else {
    fitz <- glmmTMB::glmmTMB(cbind(success,failure)~1+(1|player),family=binomial(),data=ag)
    rz <- glmmTMB::ranef(fitz,condVar=TRUE)$cond$player
    rz <- rz[match(c$player,rownames(rz)),,drop=FALSE]
    # Obtain variance before subsetting, which otherwise drops condVar attributes.
    rzall <- glmmTMB::ranef(fitz,condVar=TRUE)$cond$player
    vz <- as.numeric(attr(rzall,'condVar'))[match(c$player,rownames(rzall))]
    eta <- as.numeric(glmmTMB::fixef(fitz)$cond[1])+rz[,1]
    seeta <- sqrt(vz+as.numeric(vcov(fitz)$cond[1,1]))
    participation_ok <- fitz$fit$convergence==0;participation_hessian <- isTRUE(fitz$sdr$pdHess)
  }
  zp <- z[active==TRUE]; missing <- !c$player %in% zp$player
  if(signed) {
    zp[,player:=factor(player)]
    fitp <- glmmTMB::glmmTMB(y~1+(1|player),family=glmmTMB::t_family(),data=zp,
      start=list(psi=log(5)),map=list(psi=factor(NA)),
      control=glmmTMB::glmmTMBControl(optCtrl=list(iter.max=500,eval.max=700)))
    rp <- glmmTMB::ranef(fitp,condVar=TRUE)$cond$player
    mu <- rep(as.numeric(glmmTMB::fixef(fitp)$cond[1]),nrow(c))
    sdmu <- rep(sqrt(as.numeric(glmmTMB::VarCorr(fitp)$cond$player)),nrow(c))
    at <- match(rownames(rp),c$player); mu[at] <- mu[at]+rp[,1]
    sdmu[at] <- sqrt(as.numeric(attr(rp,'condVar'))+as.numeric(vcov(fitp)$cond[1,1]))
    cond_ok <- isTRUE(fitp$sdr$pdHess)&&fitp$fit$convergence==0
    detail <- paste('conditional t df',signif(glmmTMB::family_params(fitp),5))
  } else {
    zp[,log_y:=log(y)]; sp <- suff(zp,'log_y')
    fitp <- fit_reml(sp[player %in% c$player[c$prior_eligible]])
    pp <- posterior(sp,fitp); mu <- rep(fitp$mu,nrow(c)); sdmu <- rep(sqrt(fitp$tau2),nrow(c))
    at <- match(sp$player,c$player); mu[at] <- pp$mean; sdmu[at] <- pp$sd
    # Duan's empirical residual mean avoids imposing a lognormal residual tail.
    # Centre by the player's observed log mean, not its shrunken EB mean: the
    # latter would contaminate the residual correction with between-player signal.
    # This is still a pooled plug-in correction, not a heteroscedastic model.
    # Centre residuals at each observed log mean; shrinking the centre would mix between-player
    # signal into the residual correction.
    zp[,log_center:=mean(log_y),by=player]
    # Use the mean exponentiated within-player log residual as the retransformation factor,
    # avoiding an imposed lognormal tail.
    smear <- if(correction %in% c('reference','lognormal')) exp(fitp$sigma2/2) else
      zp[player %in% c$player[c$prior_eligible],mean(exp(log_y-log_center))]
    cond_ok <- fitp$convergence==0
    detail <- paste('positive lognormal sigma2',signif(fitp$sigma2,5),'smear',signif(smear,7))
  }
  # Integrate the conditional normal tail analytically and average over logistic random effects
  # with Gauss-Hermite weights.
  if(integration=='quadrature') {
    # Integrate the conditional normal tail analytically, and the logistic
    # random effect by Gauss-Hermite quadrature. No inner Monte Carlo error.
    j <- seq_len(nodes-1L); J <- matrix(0,nodes,nodes)
    J[cbind(j,j+1L)] <- J[cbind(j+1L,j)] <- sqrt(j)
    gh <- eigen(J,symmetric=TRUE); weights <- gh$vectors[1,]^2
    hits <- total <- numeric(nrow(c))
    for(k in seq_len(nodes)) {
      part <- plogis(eta+seeta*gh$values[k]); threshold <- floor/pmax(part,1e-300)
      prob <- if(signed) pnorm((mu-threshold)/sdmu) else
        if(floor<=0) rep(1,nrow(c)) else pnorm((mu+log(smear)-log(threshold))/sdmu)
      prob[part==0] <- as.numeric(0>=floor)
      hits <- hits+weights[k]*prob
      total <- total+weights[k]*part*(if(signed)mu else exp(mu+sdmu^2/2)*smear)
    }
    return(list(q=hits,mean=total,diagnostics=data.table(column,signed,
      participation_converged=participation_ok,participation_pdHess=participation_hessian,
      participation_boundary=boundary,conditional_converged=cond_ok,
      no_positive_records=sum(missing),negative_records=sum(z$y<0),
      smear=if(signed)NA_real_ else smear,lognormal_smear=if(signed)NA_real_ else exp(fitp$sigma2/2),
      detail,integration,nodes,draws=0L)))
  }
  hits <- numeric(nrow(c)); total <- numeric(nrow(c))
  for(k in seq_len(draws)) {
    participation <- plogis(rnorm(nrow(c),eta,seeta))
    conditional <- rnorm(nrow(c),mu,sdmu)
    if(!signed) conditional <- exp(conditional)*smear
    output <- participation*conditional
    hits <- hits+(output>=floor); total <- total+output
  }
  list(q=hits/draws, mean=total/draws, diagnostics=data.table(column,signed,
    participation_converged=participation_ok,participation_pdHess=participation_hessian,participation_boundary=boundary,
    conditional_converged=cond_ok, no_positive_records=sum(missing),detail,draws))
}
# Apply the participation/output model to batting and bowling with separate seeds and combine
# their probabilities under marginal independence.
classification_hurdle <- function(a, base=classification_base(a), draws=1000L, seed=2412L, ...) {
  b <- classification_hurdle_margin(a,'y_bat',base$bf,draws,seed,...)
  w <- classification_hurdle_margin(a,'y_bowl',base$wf,draws,seed+1L,...)
  list(q=data.table(player=a$career$player,q_bat=b$q,q_bowl=w$q,q_both=b$q*w$q),
       diagnostics=rbind(b$diagnostics,w$diagnostics))
}
