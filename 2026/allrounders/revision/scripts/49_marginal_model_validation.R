# Check NPMLE support resolution and full-grid optimality, and separate hurdle integration from
# the empirical residual-mean correction. Run matched known-truth simulations with shared seeds
# and summarise only complete model-by-scenario comparisons.
# Paper exhibits: Main Table 4; Appendix Table A10; Appendix Table A12; Appendix Table A13; Appendix Table A14; Appendix Table A15; Appendix Table A16; Appendix Table A17; Appendix Table A18; Appendix Table A19; Appendix Table A20; Appendix Table A21
# Paths below are relative to revision/; ../ is the package root.
# Inputs (including sourced code; optional/resume inputs are marked):
#   - config/data_gate.json
#   - data/analysis/analysis_county.rds
#   - data/analysis/analysis_odis.rds
#   - data/analysis/analysis_sheffield.rds
#   - data/analysis/analysis_t20is.rds
#   - data/analysis/analysis_tests.rds
#   - results/extended/hurdle_observed_county.csv
#   - results/extended/hurdle_observed_odis.csv
#   - results/extended/hurdle_observed_sheffield.csv
#   - results/extended/hurdle_observed_t20is.csv
#   - results/extended/hurdle_observed_tests.csv
#   - results/extended/npmle_players_county.csv
#   - results/extended/npmle_players_odis.csv
#   - results/extended/npmle_players_sheffield.csv
#   - results/extended/npmle_players_t20is.csv
#   - results/extended/npmle_players_tests.csv
#   - results/extended/npmle_stability_county.csv
#   - results/extended/npmle_stability_odis.csv
#   - results/extended/npmle_stability_sheffield.csv
#   - results/extended/npmle_stability_t20is.csv
#   - results/extended/npmle_stability_tests.csv
#   - results/extended/npmle_support_county.csv
#   - results/extended/npmle_support_odis.csv
#   - results/extended/npmle_support_sheffield.csv
#   - results/extended/npmle_support_t20is.csv
#   - results/extended/npmle_support_tests.csv
#   - scripts/42_calibration.R
#   - scripts/marginal_summaries.R
#   - results/extended/simulation_samples_{suffix}.csv (resume/summary)
#   - results/extended/simulation_fit_details_{suffix}.csv (resume/repair-npmle)
#   - results/extended/simulation_timing_{suffix}.csv (resume)
#   - results/extended/simulation_npmle_fit_details_{suffix}.csv (npmle-refit resume)
#   - results/extended/marginal_player_probabilities.csv
#   - results/extended/npmle_selected.csv
#   - results/extended/simulation_npmle_samples_{suffix}.csv (optional)
# Outputs (private intermediate records are produced only in licensed execution):
#   - results/extended/hurdle_diagnosis_county.csv
#   - results/extended/hurdle_diagnosis_odis.csv
#   - results/extended/hurdle_diagnosis_sheffield.csv
#   - results/extended/hurdle_diagnosis_t20is.csv
#   - results/extended/hurdle_diagnosis_tests.csv
#   - results/extended/hurdle_matched_county.csv
#   - results/extended/hurdle_matched_odis.csv
#   - results/extended/hurdle_matched_sheffield.csv
#   - results/extended/hurdle_matched_t20is.csv
#   - results/extended/hurdle_matched_tests.csv
#   - results/extended/hurdle_observed_county.csv
#   - results/extended/hurdle_observed_odis.csv
#   - results/extended/hurdle_observed_sheffield.csv
#   - results/extended/hurdle_observed_t20is.csv
#   - results/extended/hurdle_observed_tests.csv
#   - results/extended/hurdle_quadrature.csv
#   - results/extended/hurdle_quadrature_summary.csv
#   - results/extended/mild_tail_check.csv
#   - results/extended/npmle_players_county.csv
#   - results/extended/npmle_players_odis.csv
#   - results/extended/npmle_players_sheffield.csv
#   - results/extended/npmle_players_t20is.csv
#   - results/extended/npmle_players_tests.csv
#   - results/extended/npmle_selected.csv
#   - results/extended/npmle_stability_county.csv
#   - results/extended/npmle_stability_odis.csv
#   - results/extended/npmle_stability_sheffield.csv
#   - results/extended/npmle_stability_t20is.csv
#   - results/extended/npmle_stability_tests.csv
#   - results/extended/npmle_support_county.csv
#   - results/extended/npmle_support_odis.csv
#   - results/extended/npmle_support_sheffield.csv
#   - results/extended/npmle_support_t20is.csv
#   - results/extended/npmle_support_tests.csv
#   - results/extended/simulation_failed_fits_{suffix}.csv
#   - results/extended/simulation_npmle_fit_details_{suffix}.csv
#   - results/extended/simulation_npmle_refit_runtime_{suffix}.csv
#   - results/extended/simulation_npmle_samples_{suffix}.csv
#   - results/extended/simulation_timing_{suffix}.csv
#   - results/extended/simulation_samples_{suffix}.csv (simulate/repair-npmle)
#   - results/extended/simulation_fit_details_{suffix}.csv (simulate/repair-npmle)
#   - results/extended/hurdle_observed_comparison.csv
#   - results/extended/marginal_counts.csv
#   - results/extended/marginal_envelope.csv
#   - results/extended/marginal_player_envelope.csv
#   - results/extended/marginal_player_probabilities.csv
#   - results/extended/npmle_stability.csv
#   - results/extended/simulation_balanced_summary.csv
# Filename parameter: suffix is competition plus _s and selected scenario indices
# (1 Gaussian, 2 Zero-inflated, 3 Heavy-tailed, 4 Heteroscedastic,
# 5 Block-resampled, 6 Mild-t5); optional _from{first_rep} identifies a resumed batch.
# The driver uses tests_s12/s34/s56 and the same three suffixes for odis,
# t20is and sheffield. County uses s12_from1 (1-15), s12_from16 (16-30),
# s34 and s56. Fine-grid refits use tests_s1 through tests_s6.
# Run order: run_replication.R licensed; position and arguments are fixed in config/run_order.csv.
# Run time: Recorded Test two-scenario batches with 50 replicates took 2,503.65-3,437.33 seconds (42-57 minutes); the complete five-competition simulation takes hours. Summary mode: under a minute.
# Timing machine: Windows x86-64, Intel Core i9-10900X at 3.70 GHz, R 4.5.2.
# Licence: CC BY 4.0 code; separately licensed DAFT records are not distributed.

source(file.path(dirname(sub('^--file=', '', commandArgs(FALSE)[grepl('^--file=', commandArgs(FALSE))])), '42_calibration.R'))
set.seed(2412)
setDTthreads(1)
args <- commandArgs(TRUE)
mode <- if(length(args))args[1] else 'summary'
co <- if(length(args)>1L)args[2] else 'tests'
# Read the named CSV in results/extended/ and return its table; the name excludes the extension.
read_extended <- function(name)fread(file.path(classification_dir,paste0(name,'.csv')))
scenarios <- c('Gaussian','Zero-inflated','Heavy-tailed','Heteroscedastic','Block-resampled','Mild-t5')

# Refit on progressively finer prior supports and retain full-grid directional derivatives to
# distinguish convergence from resolution sensitivity.
if(mode=='grid') {
  a <- classification_load(co);base <- classification_base(a);out <- list();prob <- list();grid <- list()
  points <- if(length(args)>2L)as.integer(strsplit(args[3],',',fixed=TRUE)[[1]]) else c(161L,321L,641L,1281L)
  if(length(args)>2L && file.exists(file.path(classification_dir,paste0('npmle_stability_',co,'.csv')))) {
    requested_points <- points
    out[[1L]] <- read_extended(paste0('npmle_stability_',co))[!points %in% requested_points]
    prob[[1L]] <- read_extended(paste0('npmle_players_',co))[!points %in% requested_points]
    grid[[1L]] <- read_extended(paste0('npmle_support_',co))[!points %in% requested_points]
  }
  for(g in points) {
    t0 <- proc.time()[3];fit <- classification_npmle(a,base,g,20000L)
    z <- classification_model_rows(a,fit$q,'Grid NPMLE prior');z[,points:=g]
    count <- classification_count(z);count[,`:=`(points=g,bat_converged=fit$bat$converged,bowl_converged=fit$bowl$converged,
      bat_iterations=fit$bat$iterations,bowl_iterations=fit$bowl$iterations,
      bat_delta=fit$bat$delta,bowl_delta=fit$bowl$delta,
      bat_kkt=fit$bat$kkt,bowl_kkt=fit$bowl$kkt,elapsed_seconds=proc.time()[3]-t0)]
    out[[as.character(g)]] <- count;prob[[as.character(g)]] <- z
    for(d in c('bat','bowl')) {
      gg <- copy(fit[[d]]$grid);gg[,`:=`(comp=co,discipline=d,points=g)]
      grid[[paste(g,d)]] <- gg
    }
    classification_put(rbindlist(out),paste0('npmle_stability_',co))
    classification_put(rbindlist(prob),paste0('npmle_players_',co))
    classification_put(rbindlist(grid),paste0('npmle_support_',co))
    cat(co,g,'count',count$classified,'expected',count$expected,'seconds',count$elapsed_seconds,
        'converged',fit$bat$converged,fit$bowl$converged,'\n');flush.console()
  }
}

# Hold the sample and floors fixed while separating Monte Carlo integration, signed-output
# handling and empirical smearing.
if(mode=='diagnose') {
  a <- classification_load(co);ci <- match(co,names(configs));records <- list();diags <- list();observed <- list()
  nrep <- if(length(args)>2L)as.integer(args[3]) else 6L
  for(b in 0:nrep)for(si in if(b==0L)0L else c(1L,3L)) {
    scenario <- if(b==0L)'Observed' else scenarios[si]
    sim <- if(b==0L)list(a=a) else simulate_careers(a,scenario,2412L+100000L*b+1000L*ci+si)
    base <- classification_base(sim$a)
    for(variant in c('Lognormal MC','Lognormal quadrature','Signed correction','Smearing correction')) {
      t0 <- proc.time()[3]
      correction <- if(variant %in% c('Lognormal MC','Lognormal quadrature'))'reference' else
        if(variant=='Signed correction')'lognormal' else 'smearing'
      fit <- classification_hurdle(sim$a,base,if(b==0L)1000L else 250L,
        if(b==0L)2412L+ci*100L else 2412L+100000L*b+1000L*ci+10L*si+6L,
        correction=correction,integration=if(variant=='Lognormal MC')'mc' else 'quadrature')
      dd <- fit$diagnostics;dd[,`:=`(comp=co,scenario=scenario,replicate=b,variant=variant,elapsed_seconds=proc.time()[3]-t0)]
      diags[[length(diags)+1L]] <- dd
      if(b==0L) observed[[variant]] <- classification_model_rows(a,fit$q,variant) else
        records[[length(records)+1L]] <- simulation_score(a,fit$q,sim$truth,scenario,b,variant,proc.time()[3]-t0)
      cat(co,scenario,b,variant,'seconds',proc.time()[3]-t0,'\n');flush.console()
    }
    classification_put(rbindlist(diags,fill=TRUE),paste0('hurdle_diagnosis_',co))
    classification_put(rbindlist(observed),paste0('hurdle_observed_',co))
    if(length(records))classification_put(rbindlist(records),paste0('hurdle_matched_',co))
  }
}

# Give all models the same simulated careers and seeds so differences reflect estimators rather
# than different random samples.
# Exactly one partition per scenario. Both county halves are authoritative,
# even if an obsolete unsplit CSV is present. Use the identical partition for
# scores, diagnostics and timing. Sort as in the original directory listing.
batch_files <- function(prefix, required=TRUE) {
  suffix <- as.vector(outer(names(configs),c('_s12','_s34','_s56'),paste0))
  suffix <- sort(c(setdiff(suffix,'county_s12'),'county_s12_from1','county_s12_from16'))
  paths <- file.path(classification_dir,paste0(prefix,suffix,'.csv'))
  if(required && !all(file.exists(paths)))stop('Missing batches: ',paste(basename(paths[!file.exists(paths)]),collapse=', '))
  paths[file.exists(paths)]
}

if(mode %in% c('simulate','resume-check')) {
  ci <- match(co,names(configs));records <- list();diags <- list();failures <- list()
  reps <- if(length(args)>2L)as.integer(args[3]) else if(co=='tests')50L else 30L
  inner <- as.integer(Sys.getenv('ALLROUNDERS_BLOCK_DRAWS','30'))
  points <- as.integer(Sys.getenv('ALLROUNDERS_NPMLE_POINTS','641'))
  selected_scenarios <- if(length(args)>3L)as.integer(strsplit(args[4],',',fixed=TRUE)[[1]]) else seq_along(scenarios)
  suffix <- paste0(co,if(length(args)>3L)paste0('_s',paste(selected_scenarios,collapse='')) else '')
  first_rep <- if(length(args)>4L)as.integer(args[5]) else 1L
  if(length(args)>4L)suffix <- paste0(suffix,'_from',first_rep)
  # Resume complete method/scenario checkpoints; retry only failed NPMLE fits.
  old <- if(file.exists(file.path(classification_dir,paste0('simulation_samples_',suffix,'.csv'))))read_extended(paste0('simulation_samples_',suffix)) else data.table()
  olddiag <- if(file.exists(file.path(classification_dir,paste0('simulation_fit_details_',suffix,'.csv'))))read_extended(paste0('simulation_fit_details_',suffix)) else data.table()
  # Test completeness before creating synthetic careers or touching checkpoints.
  if(nrow(old)) {
    stopifnot(all(old$comp==co),all(old$replicate %in% seq.int(first_rep,reps)),
      all(old$scenario %in% scenarios[selected_scenarios]))
    ok <- old[,.(ok=.N==3L && setequal(cutoff,c(.3,.5,.7))),by=.(scenario,replicate,model)][ok==TRUE]
    needs <- c('Grid NPMLE prior','Two-part hurdle')
    if(nrow(olddiag)) {
      good <- olddiag[,.(valid=.N==2L && if(model=='Grid NPMLE prior')
        setequal(discipline,c('bat','bowl')) && all(converged) else setequal(column,c('y_bat','y_bowl'))),
        by=.(scenario,replicate,model)][valid==TRUE]
      incomplete <- ok[model %in% needs][!good,on=.(scenario,replicate,model)]
      ok <- ok[!incomplete,on=.(scenario,replicate,model)]
    } else ok <- ok[!model %in% needs]
    old <- old[ok,on=.(scenario,replicate,model),nomatch=0][,ok:=NULL]
    if(nrow(olddiag))olddiag <- olddiag[ok,on=.(scenario,replicate,model),nomatch=0][,ok:=NULL]
  } else olddiag <- data.table()
  methods <- c('Gaussian baseline','Discipline-specific prior','Grid NPMLE prior',
               'Paired block 3','Paired block 5','Paired block 10','Two-part hurdle')
  pending <- CJ(scenario=scenarios[selected_scenarios],replicate=seq.int(first_rep,reps),model=methods)
  if(nrow(old))pending <- pending[!old,on=.(scenario,replicate,model)]
  cat(suffix, nrow(old),'scores,',nrow(olddiag),'diagnostics,',nrow(pending),'fits pending\n')
  if(mode=='resume-check' || !nrow(pending))quit(save='no',status=as.integer(nrow(pending)>0))
  a <- classification_load(co)
  if(nrow(old))records[[1L]] <- old
  if(nrow(olddiag))diags[[1L]] <- olddiag
  previous_seconds <- if(file.exists(file.path(classification_dir,paste0('simulation_timing_',suffix,'.csv'))))
    read_extended(paste0('simulation_timing_',suffix))$elapsed_seconds else 0
  started <- proc.time()[3]
  for(b in seq.int(first_rep,reps))for(si in selected_scenarios) {
    scenario <- scenarios[si];t0 <- proc.time()[3]
    sim <- simulate_careers(a,scenario,2412L+100000L*b+1000L*ci+si);base <- classification_base(sim$a)

    for(mi in seq_along(methods)) {
      method <- methods[mi];tm <- proc.time()[3]
      if(nrow(old) && old[scenario==scenarios[si] & replicate==b & model==method,.N]==3L)next
      fit <- tryCatch({
        if(mi==1L)base else if(mi==2L)classification_base(sim$a,TRUE) else
        if(mi==3L)classification_npmle(sim$a,base,points,10000L) else
        if(mi<=6L)classification_boot(sim$a,as.integer(sub('Paired block ','',method)),inner,
          2412L+100000L*b+1000L*ci+10L*si+mi-1L) else
        classification_hurdle(sim$a,base,250L,2412L+100000L*b+1000L*ci+10L*si+6L)
      },error=function(e)e)
      if(inherits(fit,'error')) {
        failures[[length(failures)+1L]] <- data.table(comp=co,scenario,replicate=b,model=method,error=conditionMessage(fit))
      } else {
        records[[length(records)+1L]] <- simulation_score(a,fit$q,sim$truth,scenario,b,method,proc.time()[3]-tm)
        if(mi==3L)for(d in c('bat','bowl'))diags[[length(diags)+1L]] <- data.table(comp=co,scenario,replicate=b,
          model=method,discipline=d,converged=fit[[d]]$converged,iterations=fit[[d]]$iterations,
          delta=fit[[d]]$delta,kkt=fit[[d]]$kkt,points)
        if(mi==7L) {
          dd <- fit$diagnostics;dd[,`:=`(comp=co,scenario=scenario,replicate=b,model=method)]
          diags[[length(diags)+1L]] <- dd
        }
      }
    }
    classification_put(rbindlist(records),paste0('simulation_samples_',suffix))
    classification_put(rbindlist(diags,fill=TRUE),paste0('simulation_fit_details_',suffix))
    if(length(failures))classification_put(rbindlist(failures),paste0('simulation_failed_fits_',suffix))
    classification_put(data.table(comp=co,replications=reps,completed=b,scenario,inner_block_draws=inner,
      npmle_points=points,elapsed_seconds=previous_seconds+proc.time()[3]-started),paste0('simulation_timing_',suffix))
    cat(co,b,scenario,'seconds',round(proc.time()[3]-t0,1),'total',round(proc.time()[3]-started,1),'\n');flush.console()
  }
}





if(mode %in% c('observed-summary','summary'))source(file.path(revision_dir,'scripts/marginal_summaries.R'))



# Refit only the NPMLE on the selected finer grid, keeping each simulated truth and all competing
# model results fixed.
if(mode=='npmle-refit') {
  a <- classification_load(co);ci <- match(co,names(configs));points <- as.integer(args[3]);si <- as.integer(args[4])
  reps <- if(co=='tests')50L else 30L;suffix <- paste0(co,'_s',si);out <- list();dd <- list();start <- proc.time()[3]
  done <- integer()
  if(file.exists(file.path(classification_dir,paste0('simulation_npmle_fit_details_',suffix,'.csv')))) {
    prior_d <- read_extended(paste0('simulation_npmle_fit_details_',suffix))
    done <- prior_d[,.(ok=.N==2L && all(converged) && all(points==as.integer(args[3]))),by=replicate][ok==TRUE,replicate]
    if(length(done)) {
      out[[1L]] <- read_extended(paste0('simulation_npmle_samples_',suffix))[replicate %in% done]
      dd[[1L]] <- prior_d[replicate %in% done]
    }
  }
  for(b in seq_len(reps)) {
    if(b %in% done)next
    tm <- proc.time()[3];sim <- simulate_careers(a,scenarios[si],2412L+100000L*b+1000L*ci+si)
    base <- classification_base(sim$a);fit <- classification_npmle(sim$a,base,points,10000L)
    out[[length(out)+1L]] <- simulation_score(a,fit$q,sim$truth,scenarios[si],b,'Grid NPMLE prior',proc.time()[3]-tm)
    for(d in c('bat','bowl'))dd[[length(dd)+1L]] <- data.table(comp=co,scenario=scenarios[si],replicate=b,
      model='Grid NPMLE prior',discipline=d,points,converged=fit[[d]]$converged,kkt=fit[[d]]$kkt,
      iterations=fit[[d]]$iterations,delta=fit[[d]]$delta)
    classification_put(rbindlist(out),paste0('simulation_npmle_samples_',suffix))
    classification_put(rbindlist(dd),paste0('simulation_npmle_fit_details_',suffix))
    classification_put(data.table(comp=co,scenario=scenarios[si],completed=b,points,elapsed_seconds=proc.time()[3]-start),
      paste0('simulation_npmle_refit_runtime_',suffix))
    cat(co,scenarios[si],b,'seconds',proc.time()[3]-tm,'converged',fit$bat$converged,fit$bowl$converged,'\n');flush.console()
  }
}

# Select a reported support only after comparing its probabilities with a finer certified grid.
if(mode=='select') {
  out <- list()
  # Apply the same analysis to each competition, retaining its own population and specialist
  # reference groups.
  for(co in names(configs)) {
    selected <- if(co=='tests')2561L else 641L;verified <- if(co=='tests')5121L else 1281L
    # Stability means identical cutoff counts and <0.05 of one expected player.
    # Report the achieved difference too; it is not accuracy to the last decimal.
    tol <- .05
    x <- read_extended(paste0('npmle_stability_',co));p <- read_extended(paste0('npmle_players_',co))
    a <- x[points==selected];b <- x[points==verified]
    stopifnot(nrow(a)==1L,nrow(b)==1L,a$bat_converged,a$bowl_converged,b$bat_converged,b$bowl_converged,
      a$classified==b$classified,abs(a$expected-b$expected)<tol)
    pa <- p[points==selected & eligible==TRUE][order(player)];pb <- p[points==verified & eligible==TRUE][order(player)]
    out[[co]] <- data.table(comp=co,points=selected,verification_points=verified,
      expected_change=b$expected-a$expected,max_probability_change=max(abs(pa$q_both-pb$q_both)),tolerance=tol)
  }
  classification_put(rbindlist(out),'npmle_selected');print(rbindlist(out))
}

if(mode=='repair-npmle') {
  # Run after workers finish. Repair actual failed fits, retaining their sample
  # seeds; never substitute a different scenario or silently drop a replication.
  for(path in batch_files('simulation_fit_details_',FALSE)) {
    dg <- fread(path);bad <- unique(dg[model=='Grid NPMLE prior' & !converged,.(comp,scenario,replicate)])
    required_reps <- if(grepl('county_s12_from',basename(path)))15L else if(all(dg$comp=='tests'))50L else 30L
    if(any(dg[,uniqueN(replicate),by=.(scenario,model)]$V1<required_reps))next
    if(length(args)>1L)bad <- bad[comp==co]
    # The final Test rows are independently refitted at 2,561 points.
    if(length(args)==1L)bad <- bad[comp!='tests']
    if(!nrow(bad))next
    suffix <- sub('^simulation_fit_details_|[.]csv$','',basename(path))
    suffix <- sub('[.]csv$','',suffix)
    result_name <- paste0('simulation_samples_',suffix);res <- read_extended(result_name)
    for(i in seq_len(nrow(bad))) {
      rr <- bad[i];a <- classification_load(rr$comp);ci <- match(rr$comp,names(configs));si <- match(rr$scenario,scenarios)
      sim <- simulate_careers(a,rr$scenario,2412L+100000L*rr$replicate+1000L*ci+si)
      tm <- proc.time()[3];fit <- classification_npmle(sim$a,classification_base(sim$a),641L,20000L)
      stopifnot(fit$bat$converged,fit$bowl$converged)
      res <- res[!(scenario==rr$scenario & replicate==rr$replicate & model=='Grid NPMLE prior')]
      res <- rbind(res,simulation_score(a,fit$q,sim$truth,rr$scenario,rr$replicate,'Grid NPMLE prior',proc.time()[3]-tm))
      dg <- dg[!(scenario==rr$scenario & replicate==rr$replicate & model=='Grid NPMLE prior')]
      for(d in c('bat','bowl'))dg <- rbind(dg,data.table(comp=rr$comp,scenario=rr$scenario,replicate=rr$replicate,
        model='Grid NPMLE prior',discipline=d,converged=TRUE,iterations=fit[[d]]$iterations,delta=fit[[d]]$delta,
        kkt=fit[[d]]$kkt,points=641L),fill=TRUE)
      classification_put(res,result_name);classification_put(dg,sub('[.]csv$','',basename(path)))
      cat('Repaired',rr$comp,rr$scenario,rr$replicate,'\n');flush.console()
    }
  }
}


# Double the integration nodes to check numerical tail probabilities and classification changes
# near the cutoff.
if(mode=='quadrature') {
  out <- list()
  # Apply the same analysis to each competition, retaining its own population and specialist
  # reference groups.
  for(co in names(configs)) {
    a <- classification_load(co);fit <- classification_hurdle(a,classification_base(a),nodes=128L)
    original <- read_extended(paste0('hurdle_observed_',co))[model=='Smearing correction'][order(player)]
    stopifnot(identical(original$player,fit$q$player))
    out[[co]] <- data.table(comp=co,player=original$player,eligible=original$eligible,
      q64=original$q_both,q128=fit$q$q_both,absolute_error=abs(original$q_both-fit$q$q_both))
    classification_put(rbindlist(out),'hurdle_quadrature')
    cat(co,'64 vs 128 max error',max(out[[co]]$absolute_error),'\n');flush.console()
  }
  x <- rbindlist(out)
  classification_put(x[eligible==TRUE,.(classified=sum(q64>=.5),max_quadrature_error=max(absolute_error),
    expected_quadrature_change=sum(q128)-sum(q64),cutoff_disagreements=sum((q64>=.5)!=(q128>=.5)),
    near_cutoff=sum(abs(q64-.5)<=absolute_error),integration_mcse=0),by=comp],'hurdle_quadrature_summary')
  lo <- -4;nu <- 5;tail <- 1-pt(lo,nu)
  norm <- 1+.25*((nu+lo^2)/(nu-1))*dt(lo,nu)/tail
  numerical_mean <- integrate(function(t)(1+.25*t)*dt(t,5)/(tail*norm),lo,Inf)$value
  classification_put(data.table(scenario='Mild-t5',df=5,scale=.25,truncation_lower=-4,
    retained_probability=tail,normalisation=norm,numerical_mean=numerical_mean),'mild_tail_check')
}



