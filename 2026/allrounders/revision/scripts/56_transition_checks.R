# Landmark transition comparisons and paired period-hazard sensitivity.
# Paper exhibits: Appendix Table A51; Appendix Table A52; Appendix Table A53; Appendix Figure A3
# Paths relative to revision/. Braces enumerate literal filename alternatives.
# Inputs (private inputs require the licensed route):
#   - scripts/classification_helpers.R; scripts/27_promotion_analysis.R; scripts/48_promotion_descriptions.R
#   - data/analysis/promotion.rds; data/analysis/{player_match,analysis}_{county,sheffield}.rds
#   - data/corrected/source_{county,sheffield}.rds; config/data_gate.json
#   - results/extended/{promotion_landmark_risks,promotion_landmark_differences,promotion_period_mortality_sensitivity}.csv
# Outputs (PRIVATE entries stay local and are excluded from distribution):
#   - results/checks/{fig_transition_comparisons,transition_period_ratio,transition_support_summary,transition_group_sizes,transition_role_overlap}.csv
#   - paper/tables/checks_transition.tex; paper/macros_transition_checks.tex; results/checks/transition_macro_ledger.csv
#   - PRIVATE: results/checks/{transition_landmark_states,transition_period_jackknife,transition_support_cells,transition_extended_mortality,transition_calendar_horizon_audit,transition_reproduction}.csv
#   - PRIVATE: paper/tables/checks_transition_support.tex
# Run order: config/run_order.csv; requires preceding estimation outputs for licensed execution.
# Runtime: approximately 110 seconds; one million county draws and exact Shield enumeration.
# Licence: CC BY 4.0 code; licensed player and match records are never distributed.

# Run from revision with R 4.5.2. All data and earlier outputs are read-only.
source(file.path(dirname(sub('^--file=', '', commandArgs(FALSE)[grepl('^--file=', commandArgs(FALSE))])),
                 'classification_helpers.R'))
suppressPackageStartupMessages(library(survival))
require_data_gate('domestic-to-Test observed transitions')
set.seed(2412)
started <- proc.time()[3]
outdir <- file.path(results_dir, 'checks')
dir.create(outdir, recursive=TRUE, showWarnings=FALSE)
out <- function(x, name) fwrite(x, file.path(outdir, paste0(name, '.csv')), na='NA')
say <- function(...) {cat(format(Sys.time(), '%H:%M:%S'), ..., '\n'); flush.console()}
fmt <- function(x, d=1) ifelse(is.finite(x), classification_fmt(x, d), '--')
ci <- function(l, u, d=1) paste0('[', fmt(l,d), ', ', fmt(u,d), ']')
dual <- 'All-round role' # Internal production label; displays use Dual role.
refs <- c('Batting role', 'Bowling role')
display_role <- function(x) sub('All-round role', 'Dual role', as.character(x), fixed=TRUE)
competitions <- c('county', 'sheffield')
draws <- 1000000L

# Load only these production functions, never script 27's data-writing commands.
load_function <- function(script, name) {
  expr <- parse(file.path(revision_dir, 'scripts', script))
  at <- vapply(expr, function(e) is.call(e) && identical(e[[1]], as.name('<-')) &&
                 identical(e[[2]], as.name(name)), logical(1))
  stopifnot(sum(at)==1L)
  eval(expr[[which(at)]], envir=.GlobalEnv)
}
# Calendar functions are supplied by promotion_helpers.R.
load_function('27_promotion_analysis.R', 'cif')
inputs <- c('data/analysis/promotion.rds',
  paste0('data/analysis/player_match_', competitions, '.rds'),
  paste0('data/analysis/analysis_', competitions, '.rds'),
  paste0('data/corrected/source_', competitions, '.rds'),
  'results/extended/promotion_landmark_risks.csv',
  'results/extended/promotion_landmark_differences.csv',
  'results/extended/promotion_period_mortality_sensitivity.csv',
  'scripts/27_promotion_analysis.R', 'scripts/48_promotion_descriptions.R',
  'scripts/classification_helpers.R', 'scripts/analysis_common.R',
  'scripts/revision_common.R', 'scripts/promotion_helpers.R',
  'scripts/table_style.R', 'config/data_gate.json')
hash_before <- unname(tools::md5sum(file.path(revision_dir, inputs)))
stopifnot(!anyNA(hash_before))
pm <- readRDS(file.path(revision_dir, 'data/analysis/promotion.rds'))
land <- copy(pm$landmark)
entry <- copy(pm$entry)
stopifnot(!anyDuplicated(land$player), all(land$end>land$landmark),
          all(land$follow==anniversary_time(land$landmark,land$end,land$horizon,1096)),
          all(land$complete==(land$horizon<=cutoff)))

# As in script 27, histories include both domestic competitions and update half
# a day after completion. Actual batting-position modes use innings records.
say('Rebuilding landmark states')
dom <- rbindlist(lapply(competitions, function(co) {
  z <- readRDS(file.path(revision_dir, 'data/analysis', paste0('player_match_',co,'.rds')))
  z[, comp:=co]
  z[, .(player, match_id, comp, start_date, end_date, bat_runs, wickets,
        scorecard_balls, innings_batted, bowling_row_present)]
}))
bb <- rbindlist(lapply(competitions, function(co) {
  z <- readRDS(file.path(revision_dir, 'data/analysis', paste0('analysis_',co,'.rds')))$batting
  z[, comp:=co]
  z[, .(player, match_id, comp, actual_position)]
}))
dom <- merge(dom, land[,.(player, entry, landmark)], by='player')
dom <- dom[end_date<landmark]
stopifnot(!anyNA(dom$bowling_row_present), !anyNA(dom$scorecard_balls))
assert_unique(dom, c('player','match_id','comp'), 'pre-landmark appearances')
bb <- merge(bb, dom[,.(player, match_id, comp, end_date)], by=c('player','match_id','comp'))
setkey(dom, player); setkey(bb, player)
rebuilt <- vector('list', nrow(land))
for(i in seq_len(nrow(land))) {
  e <- land[i]
  pp <- dom[J(e$player), nomatch=0]
  bp <- bb[J(e$player), nomatch=0]
  initial <- data.table(update=0, past_matches=0L, past_runs=0, past_wickets=0,
    past_balls=0, past_innings=0L, bowl_matches=0L, positive_ball_matches=0L,
    position=NA_integer_, last_completed=as.IDate(NA))
  if(nrow(pp)) {
    updates <- pp[,.(nr=.N, r=sum(bat_runs), w=sum(wickets), balls=sum(scorecard_balls),
      inn=sum(innings_batted), bowl=sum(bowling_row_present), positive=sum(scorecard_balls>0)), by=end_date]
    setorder(updates, end_date)
    updates[, `:=`(past_matches=cumsum(nr), past_runs=cumsum(r), past_wickets=cumsum(w),
      past_balls=cumsum(balls), past_innings=cumsum(inn), bowl_matches=cumsum(bowl),
      positive_ball_matches=cumsum(positive), update=history_update(end_date,e$entry))]
    updates[, position:=vapply(end_date, function(dd) mode_position(bp[end_date<=dd,actual_position]), integer(1))]
    states <- rbind(initial, updates[,.(update,past_matches,past_runs,past_wickets,past_balls,
      past_innings,bowl_matches,positive_ball_matches,position,last_completed=end_date)])
  } else states <- initial
  setorder(states, update)
  state <- copy(states[findInterval(as.numeric(e$landmark-e$entry), states$update)])
  stopifnot(nrow(state)==1L, is.na(state$last_completed) || state$last_completed<e$landmark)
  state[, `:=`(player=e$player, entry_comp=e$entry_comp,
    bat_rate=ifelse(past_matches>0,past_runs/past_matches,0),
    wicket_rate=ifelse(past_matches>0,past_wickets/past_matches,0))]
  rebuilt[[i]] <- state
}
rebuilt <- rbindlist(rebuilt)
role_from <- function(bat, bowl) factor(ifelse(bat & bowl, dual,
  ifelse(bat, refs[1], ifelse(bowl, refs[2], 'Insufficient/other'))), levels=levels(land$role))
rebuilt[, batting_qualified:=past_innings>=20 & !is.na(position) & position<=7]
# Use integer cross-products to avoid round-off at exactly 2,000/30 balls.
rebuilt[, bowling_intensity:=past_matches>0 & 2*bowl_matches>=past_matches &
                              30*past_balls>=2000*past_matches]
rebuilt[, `:=`(baseline_role=role_from(batting_qualified,past_balls>=2000),
  intensity_role=role_from(batting_qualified,bowling_intensity),
  positive_ball_role=role_from(batting_qualified,past_matches>0 &
    2*positive_ball_matches>=past_matches & 30*past_balls>=2000*past_matches))]
stopifnot(identical(rebuilt$player,land$player),
          identical(rebuilt$baseline_role,land$role),
          all(rebuilt$past_matches==land$past_matches),
          max(abs(rebuilt$bat_rate-land$bat_rate))<1e-12,
          max(abs(rebuilt$wicket_rate-land$wicket_rate))<1e-12)
state_audit <- rebuilt[,.(player,competition=entry_comp,past_matches,past_runs,past_wickets,
  past_balls,past_innings,bowl_matches,positive_ball_matches,position,last_completed,
  bat_rate,wicket_rate,baseline_role=display_role(baseline_role),
  intensity_role=display_role(intensity_role),
  positive_ball_rule_same=positive_ball_role==intensity_role)]
out(state_audit, 'transition_landmark_states')
intensity <- copy(land); intensity[,role:=rebuilt$intensity_role]
overlap <- rebuilt[,.(players=.N,debuts=sum(land$status[.I]==1)),
  by=.(competition=entry_comp,baseline_role=display_role(baseline_role),
       intensity_role=display_role(intensity_role))]
out(overlap, 'transition_role_overlap')
group_sizes <- rbindlist(lapply(list(baseline=land,intensity=intensity,
  complete_followup=land[horizon<=cutoff]), function(z)
    z[,.(players=.N,debuts=sum(status==1),deaths=sum(status==2),
      complete_players=sum(complete),censored_players=sum(status==0 & !complete)),
      by=.(competition=entry_comp,role=display_role(role))]), idcol='specification')
out(group_sizes, 'transition_group_sizes')
say('All', nrow(land), 'baseline roles and histories reproduced')

# Output medians are competition-specific medians among the relevant specialist
# group, not within-band medians. Ties enter the <= median cell. Cutpoints stay
# fixed in resampling; dual-role target weights are re-estimated in every draw.
bands <- c('<20','20-29','30-39','40+')
make_cells <- function(z, ref, specification) {
  d <- copy(z[role %in% c(dual, ref)])
  d[, band:=as.character(cut(past_matches,c(-Inf,20,30,40,Inf),right=FALSE,labels=bands))]
  output <- if(ref==refs[1]) 'bat_rate' else 'wicket_rate'
  med <- median(d[role==ref][[output]])
  if(specification=='volume_output') {
    d[, output_band:=ifelse(get(output)<=med,'<= median','> median')]
    grid <- CJ(band=bands,output_band=c('<= median','> median'),sorted=FALSE)
  } else {
    d[, output_band:='All']; grid <- data.table(band=bands,output_band='All')
  }
  d[, cell:=paste(band,output_band,sep=' | ')]
  grid[, cell:=paste(band,output_band,sep=' | ')]
  counts <- d[,.(dual_players=sum(role==dual),dual_debuts=sum(role==dual & status==1),
    comparator_players=sum(role==ref),comparator_debuts=sum(role==ref & status==1)),
    by=.(band,output_band,cell)]
  grid <- merge(grid,counts,by=c('band','output_band','cell'),all.x=TRUE,sort=FALSE)
  for(v in c('dual_players','dual_debuts','comparator_players','comparator_debuts'))
    set(grid, which(is.na(grid[[v]])), v, 0L)
  grid[, `:=`(competition=unique(z$entry_comp),comparator=ref,specification=specification,
    primary_output=output,comparator_median=if(specification=='volume_output')med else NA_real_,
    target_weight=dual_players/sum(dual_players),
    supported=dual_players>0 & comparator_players>0,
    unsupported_target=dual_players>0 & comparator_players==0)]
  grid[, reason:=fcase(dual_players==0,'No dual-role target weight',
    comparator_players==0,'No comparator players',default='Supported')]
  grid[,band_order:=match(band,bands)]
  setorder(grid,band_order,output_band)
  grid[,band_order:=NULL]
  list(data=d,cells=grid)
}

# The comparator is a mixture of cell-specific Aalen-Johansen risks using the
# dual group's landmark cell shares. The dual risk remains its ordinary pooled
# Aalen-Johansen risk, exactly as in the unstandardised comparison.
calculator <- function(z, ref, groups, cells=NULL) {
  a <- copy(z[role==dual]); b <- copy(z[role==ref])
  if(is.null(cells)) return(function(w) {
    ar <- cif_weighted(a,groups,w); br <- cif_weighted(b,groups,w)
    cbind(dual_risk=ar,comparator_risk=br,difference=ar-br)
  })
  target <- cells[dual_players>0,cell]
  asub <- lapply(target, function(s) a[cell==s])
  bsub <- lapply(target, function(s) b[cell==s])
  target_counts <- lapply(asub,function(x)tabulate(match(x$entry_cluster,groups),length(groups)))
  function(w) {
    count <- vapply(target_counts,function(n)as.vector(crossprod(n,w)),numeric(ncol(w)))
    if(is.null(dim(count))) count <- matrix(count,ncol=length(target))
    total <- rowSums(count)
    br <- numeric(ncol(w)); invalid <- total==0
    for(j in seq_along(target)) {
      rate <- cif_weighted(bsub[[j]],groups,w)
      needed <- count[,j]>0
      invalid <- invalid | (needed & !is.finite(rate))
      rate[!needed] <- 0
      br <- br + (count[,j]/pmax(total,1))*rate
    }
    ar <- cif_weighted(a,groups,w)
    br[invalid] <- NA_real_
    cbind(dual_risk=ar,comparator_risk=br,difference=ar-br)
  }
}
weighted_limits <- function(x,p) {
  ord <- order(x); cumulative <- cumsum(p[ord])/sum(p)
  vapply(c(.025,.975),function(q)x[ord][which(cumulative>=q)[1]],numeric(1))
}

# Exact six-team enumeration and county draws/seed match promotion_helpers.R.
analyse <- function(z, co, specification) {
  groups <- sort(unique(z$entry_cluster)); G <- length(groups)
  functions <- list(); info <- list(); cells_out <- list()
  standard <- specification %in% c('volume','volume_output')
  for(ref in refs) {
    cc <- if(standard) make_cells(z,ref,specification) else NULL
    supported <- is.null(cc) || !any(cc$cells$unsupported_target)
    if(standard) cells_out[[ref]] <- cc$cells
    info[[ref]] <- data.table(competition=co,comparator=ref,specification=specification,
      dual_players=sum(z$role==dual),dual_debuts=sum(z$role==dual & z$status==1),
      comparator_players=sum(z$role==ref),comparator_debuts=sum(z$role==ref & z$status==1),
      supported=supported,unsupported_cells=if(standard)sum(cc$cells$unsupported_target)else 0L,
      supported_dual_share=if(standard)sum(cc$cells[supported==TRUE,dual_players])/sum(z$role==dual)else 1,
      clusters=G,method=if(co=='sheffield')'Exact multinomial entry-team bootstrap'else
        'Monte Carlo multinomial entry-team bootstrap',seed=if(co=='sheffield')NA_integer_ else 2412L)
    if(supported) functions[[ref]] <- calculator(if(standard)cc$data else z,ref,groups,
                                               if(standard)cc$cells else NULL)
  }
  point <- lapply(functions,function(f)f(matrix(1,G,1)))
  if(co=='sheffield') {
    stopifnot(G==6L)
    allocations <- as.matrix(expand.grid(rep(list(0:G),G)))
    allocations <- allocations[rowSums(allocations)==G,,drop=FALSE]
    probability <- apply(allocations,1,dmultinom,prob=rep(1/G,G))
    boot <- lapply(functions,function(f)f(t(allocations)))
  } else {
    set.seed(2412)
    probability <- rep(1/draws,draws)
    boot <- lapply(functions,function(f)matrix(NA_real_,draws,3))
    if(length(functions)) for(first in seq.int(1L,draws,by=50000L)) {
      ix <- first:min(first+49999L,draws)
      w <- rmultinom(length(ix),G,rep(1/G,G))
      for(ref in names(functions)) boot[[ref]][ix,] <- functions[[ref]](w)
    }
  }
  ans <- lapply(refs,function(ref) {
    r <- info[[ref]]
    for(v in c('dual_risk','comparator_risk','difference'))
      r[, (c(v,paste0(v,'_lower'),paste0(v,'_upper'))):=list(NA_real_,NA_real_,NA_real_)]
    r[,`:=`(evaluated_resamples=0L,valid_resamples=0L,valid_probability=NA_real_)]
    if(r$supported) {
      bs <- boot[[ref]]
      ok <- apply(is.finite(bs),1,all)
      stopifnot(any(ok),all(is.finite(point[[ref]])),
        max(abs(bs[ok,3]-(bs[ok,1]-bs[ok,2])))<1e-12)
      for(j in 1:3) {
        nm <- c('dual_risk','comparator_risk','difference')[j]
        lim <- weighted_limits(bs[ok,j],probability[ok])
        r[, (c(nm,paste0(nm,'_lower'),paste0(nm,'_upper'))):=as.list(c(point[[ref]][1,j],lim))]
      }
      r[,`:=`(evaluated_resamples=nrow(bs),valid_resamples=sum(ok),
               valid_probability=sum(probability[ok]))]
    }
    r
  })
  say(co,specification,'complete')
  list(results=rbindlist(ans),cells=rbindlist(cells_out))
}
fits <- list()
for(co in competitions) for(spec in c('raw','volume','volume_output','intensity','complete_followup')) {
  z <- copy(if(spec=='intensity')intensity[entry_comp==co]else land[entry_comp==co])
  if(spec=='complete_followup')z <- z[horizon<=cutoff]
  fits[[paste(co,spec,sep='_')]] <- analyse(z,co,spec)
}
results <- rbindlist(lapply(fits,`[[`,'results'))
cells <- rbindlist(lapply(fits,`[[`,'cells'),fill=TRUE)
out(results,'fig_transition_comparisons')
out(cells,'transition_support_cells')
support_summary <- results[specification %in% c('volume','volume_output'),
  .(competition,comparator,specification,supported,unsupported_cells,supported_dual_share,
    valid_resamples,evaluated_resamples,valid_probability)]
out(support_summary,'transition_support_summary')

# Reproduce published baseline points AND intervals to numerical precision.
oldrisk <- read_csv(file.path(results_dir,'extended/promotion_landmark_risks.csv'))
olddiff <- read_csv(file.path(results_dir,'extended/promotion_landmark_differences.csv'))
checks <- list()
check <- function(name,actual,expected,tolerance=1e-10) {
  stopifnot(length(actual)==1L,length(expected)==1L,is.finite(actual),is.finite(expected))
  checks[[length(checks)+1L]] <<- data.table(check=name,actual=actual,expected=expected,
    absolute_error=abs(actual-expected),passed=abs(actual-expected)<tolerance)
  stopifnot(abs(actual-expected)<tolerance)
}
for(co in competitions) for(ref in refs) {
  r <- results[competition==co & comparator==ref & specification=='raw']
  for(nm in c('dual','comparator')) for(v in c('estimate','lower','upper')) {
    col <- paste0(nm,'_risk',if(v=='estimate')''else paste0('_',v))
    old <- oldrisk[comp==co & role==if(nm=='dual')dual else ref][[v]]
    check(paste(co,ref,col),r[[col]],old)
  }
  if(ref==refs[1]) for(v in c('estimate','lower','upper')) {
    col <- paste0('difference',if(v=='estimate')''else paste0('_',v))
    check(paste(co,col),r[[col]],olddiff[comp==co][[v]])
  }
  # Independent scalar estimator for the existing unstandardised comparison.
  check(paste(co,ref,'scalar AJ'),r$comparator_risk,cif(land[entry_comp==co & role==ref]))
}

# Independent package check of every point estimate, including all cell risks.
# Check the common anniversary independently of the stored follow-up index.
package_aj <- function(d) {
  if(!nrow(d))return(NA_real_)
  if(!any(d$status==1))return(0)
  d <- copy(d)
  d[,follow:=ifelse(end==horizon,1096,as.numeric(end-landmark))]
  d[,outcome:=factor(status,levels=0:2,labels=c('Censor','Test','Death'))]
  fit <- survfit(Surv(follow,outcome)~1,data=d)
  unname(tail(fit$pstate[,match('Test',fit$states)],1))
}
for(i in seq_len(nrow(results))) {
  r <- results[i]
  d <- copy(if(r$specification=='intensity')intensity else land)
  d <- d[entry_comp==r$competition]
  if(r$specification=='complete_followup')d <- d[complete==TRUE]
  a <- d[role==dual]; b <- d[role==r$comparator]
  ar <- package_aj(a)
  if(r$specification %in% c('volume','volume_output')) {
    a[,cell:=as.character(cut(past_matches,c(-Inf,20,30,40,Inf),right=FALSE))]
    b[,cell:=as.character(cut(past_matches,c(-Inf,20,30,40,Inf),right=FALSE))]
    if(r$specification=='volume_output') {
      metric <- if(r$comparator==refs[1])'bat_rate'else'wicket_rate'
      threshold <- median(b[[metric]])
      a[,cell:=paste(cell,get(metric)<=threshold)]
      b[,cell:=paste(cell,get(metric)<=threshold)]
    }
    weights <- a[,.(weight=.N/nrow(a)),by=cell]
    available <- all(weights$cell %in% b$cell)
    stopifnot(available==r$supported)
    br <- if(available)sum(vapply(seq_len(nrow(weights)),function(j)
      weights$weight[j]*package_aj(b[cell==weights$cell[j]]),numeric(1)))else NA_real_
  } else br <- package_aj(b)
  if(r$supported) {
    stem <- paste(r$competition,r$comparator,r$specification,'survival package')
    check(paste(stem,'dual'),r$dual_risk,ar)
    check(paste(stem,'comparator'),r$comparator_risk,br)
    check(paste(stem,'difference'),r$difference,ar-br)
  } else stopifnot(all(is.na(r[,.(dual_risk,comparator_risk,difference)])))
}
complete_audit <- land[complete==TRUE,.(players=.N,debuts=sum(status==1),
  event_fraction=mean(status==1),aj_risk=package_aj(.SD),
  events_after_day_1095=sum(status==1 & as.numeric(end-landmark)>1095),
  non_event_horizons_day_1095=sum(status==0 & as.numeric(end-landmark)==1095)),by=.(entry_comp,role)]
complete_audit[,`:=`(role=display_role(role),aj_minus_event_fraction=aj_risk-event_fraction)]
stopifnot(all(abs(complete_audit$aj_minus_event_fraction)<1e-12))
out(complete_audit,'transition_calendar_horizon_audit')

# These periods are 0-2 and 2-5 years AFTER landmark, as in script 48.
say('Fitting early/late paired team jackknife')
extended <- merge(land,entry[,.(player,test,death)],by='player')
extended[,`:=`(period_two=add_years(landmark,2),period_five=add_years(landmark,5))]
extended[,end_extended:=pmin(period_five,cutoff,test,death,na.rm=TRUE)]
extended[,status_extended:=fcase(!is.na(test)&test==end_extended,1L,
  !is.na(death)&death==end_extended,2L,default=0L)]
meta <- rbindlist(lapply(competitions,function(co)
  readRDS(file.path(revision_dir,'data/corrected',paste0('source_',co,'.rds')))$players))
sd <- unique(meta[,.(player,source_death=as.IDate(death_date))])[!is.na(source_death)]
sd <- sd[,.(source_death=min(source_death),source_date_versions=uniqueN(source_death)),by=player]
extended <- merge(extended,sd,by='player',all.x=TRUE)
extended[,additional_source_exit:=!is.na(source_death) & source_death>horizon & source_death<end_extended]
out(extended[role %in% c(dual,refs[1]),.(players=.N,additional_source_deaths=sum(additional_source_exit),
  conflicting_source_dates=sum(additional_source_exit & source_date_versions>1,na.rm=TRUE)),
  by=.(competition=entry_comp,role=display_role(role))],'transition_extended_mortality')
period_results <- loo_results <- list()
archived_periods <- read_csv(file.path(results_dir,'extended/promotion_period_mortality_sensitivity.csv'))
for(basis in c('Reviewed deaths through entry plus five years','Source-date extension sensitivity')) {
  z <- copy(extended[role %in% c(dual,refs[1])])
  if(basis=='Source-date extension sensitivity')
    z[additional_source_exit==TRUE,`:=`(end_extended=source_death,status_extended=2L)]
  periods <- lapply(c('early','late'),function(period) {
    d <- copy(z)
    d[,lo:=if(period=='early')landmark else period_two]
    d[,hi:=pmin(end_extended,if(period=='early')period_two else period_five)]
    d <- d[hi>lo]
    d[,`:=`(tstart=0,tstop=if(period=='early')anniversary_time(lo,hi,period_two,731) else anniversary_time(lo,hi,period_five,1096),
      event=as.integer(status_extended==1 & hi==end_extended),dual=as.integer(role==dual))]
    d
  })
  teams <- sort(unique(unlist(lapply(periods,`[[`,'entry_cluster')))); G <- length(teams)
  beta <- function(d) unname(coef(coxph(Surv(tstart,tstop,event)~dual+strata(entry_comp),
                                        data=d,ties='efron'))['dual'])
  full <- vapply(periods,beta,numeric(1))
  loo <- t(vapply(teams,function(g)vapply(periods,function(d)beta(d[entry_cluster!=g]),numeric(1)),numeric(2)))
  stopifnot(all(is.finite(full)),all(is.finite(loo)))
  change <- full[2]-full[1]; paired <- loo[,2]-loo[,1]
  covariance <- (G-1)/G*crossprod(sweep(loo,2,colMeans(loo)))
  se <- sqrt((G-1)/G*sum((paired-mean(paired))^2))
  check(paste(basis,'paired variance identity'),se^2,
        covariance[1,1]+covariance[2,2]-2*covariance[1,2])
  for(j in 1:2) {
    old <- archived_periods[scope=='pooled' & mortality_basis==basis &
                            period_after_landmark==c('0-2','2-5')[j]]
    check(paste(basis,j,'pooled HR'),exp(full[j]),old$HR)
    check(paste(basis,j,'pooled SE'),sqrt(covariance[j,j]),old$se_log_hr)
  }
  period_results[[basis]] <- data.table(scope='pooled',comparator=refs[1],mortality_basis=basis,
    early_HR=exp(full[1]),late_HR=exp(full[2]),late_to_early_ratio=exp(change),
    lower=exp(change-qt(.975,G-1)*se),upper=exp(change+qt(.975,G-1)*se),
    log_ratio=change,se_log_ratio=se,covariance_log_hr=covariance[1,2],clusters=G,df=G-1,
    p=2*pt(-abs(change/se),G-1),early_dual_debuts=sum(periods[[1]][dual==1,event]),
    late_dual_debuts=sum(periods[[2]][dual==1,event]))
  loo_results[[basis]] <- data.table(mortality_basis=basis,omitted_entry_team=teams,
    early_log_hr=loo[,1],late_log_hr=loo[,2],log_ratio=paired)
}
period_results <- rbindlist(period_results)
out(period_results,'transition_period_ratio')
out(rbindlist(loo_results),'transition_period_jackknife')
out(rbindlist(checks),'transition_reproduction')

# TABLES: production booktabs/threeparttable writer; compact competition panels.
spec_labels <- c(raw='Unadjusted',volume='Same appearances',volume_output='Appearances and output',
                 intensity='Intensity-based role',complete_followup='Complete follow-up')
write_panels <- function(panels,file) {
  content <- character()
  for(p in panels) {
    tex_table(p$data,file,p$caption,p$label,p$notes,align=p$align)
    content <- c(content,readLines(file.path(revision_dir,'paper/tables',paste0(file,'.tex'))),'')
  }
  writeLines(content,file.path(revision_dir,'paper/tables',paste0(file,'.tex')))
}
main_panels <- lapply(competitions,function(co) {
  r <- results[competition==co]
  x <- r[,.(Comparator=sub(' role','',comparator),Specification=unname(spec_labels[specification]),
    `\\shortstack{Dual role\\\\N/E}`=paste0(dual_players,'/',dual_debuts),
    `\\shortstack{Comp.\\\\N/E}`=paste0(comparator_players,'/',comparator_debuts),
    `Dual risk`=fmt(100*dual_risk),`Comp. risk`=fmt(100*comparator_risk),
    `Gap [95% CI]`=ifelse(supported,paste0(fmt(100*difference),' ',
      ci(100*difference_lower,100*difference_upper)),'Unsupported'))]
  list(data=x,caption=paste('Landmark Test-debut comparisons:',comp_labels[co]),
    label=paste0('tab:checkstransition',co),align='llrrrrr',notes=paste(
      'N/E denotes players/debuts; risks are percentages and gaps percentage points. Dual role minus the stated comparator.',
      'Three-year Aalen--Johansen risks after the two-year landmark, with death competing.',
      'Same appearances uses appearance bands below 20, 20--29, 30--39 and 40 or more; Appearances and output adds the comparator median of runs per match against batters or wickets per match against bowlers.',
      'Comparator cell risks are weighted to the dual-role distribution; the dual risk is pooled. Missing comparator support gives no estimate.',
      'Intensity-based role retains batting qualification and requires bowling in at least half of appearances and at least 2,000/30 balls per appearance.',
      'Complete follow-up restricts the fifth entry anniversary to the cutoff or earlier.',
      'Paired entry-team percentile intervals use one million county draws or the exact six-team Shield distribution; cell boundaries are fixed and target weights re-estimated in resamples.',
      paste0('Appearances and output intervals condition on retained support (',
        paste(fmt(100*r[specification=='volume_output',valid_probability],4),collapse=' and '),
        ' per cent probability for batting and bowling, respectively).'),
      'These are descriptive comparisons.'))
})
main_panels[[3]] <- list(data=period_results[,.(Mortality=ifelse(grepl('^Reviewed',mortality_basis),
  'Reviewed dates','Source-date extension'),`Early HR`=fmt(early_HR,2),`Late HR`=fmt(late_HR,2),
  `Late/early`=fmt(late_to_early_ratio,2),`95% CI`=ci(lower,upper,2))],
  caption='Change in the pooled dual-role versus batting-role hazard ratio',
  label='tab:checkstransitionperiod',align='lrrrr',notes=paste(
    'Early is years 0--2 and late years 2--5 after landmark, extending follow-up to seven years after entry.',
    'The pooled Cox models stratify competition. The interval uses paired delete-one-entry-team log-hazard differences, including covariance, and a t reference with 23 degrees of freedom.',
    'External mortality review covers five years after entry; the source-date extension is a separate sensitivity.'))
write_panels(main_panels,'checks_transition')
support_panels <- lapply(competitions,function(co) {
  x <- cells[competition==co,.(Comparator=sub(' role','',comparator),
    Specification=unname(spec_labels[specification]),
    Appearances=ifelse(band=='<20','$<20$',gsub('([0-9])-([0-9])','\\1--\\2',band)),
    Output=fcase(output_band=='<= median','$\\leq$ median',output_band=='> median','$>$ median',default=output_band),
    `\\shortstack{Dual role\\\\N/E}`=paste0(dual_players,'/',dual_debuts),
    `\\shortstack{Comp.\\\\N/E}`=paste0(comparator_players,'/',comparator_debuts),
    Support=ifelse(unsupported_target,'No',ifelse(supported,'Yes','No target')))]
  ss <- support_summary[competition==co]
  summary_text <- paste(vapply(seq_len(nrow(ss)),function(i)paste0(
    sub(' role','',ss$comparator[i]),' / ',spec_labels[ss$specification[i]],': ',
    fmt(100*ss$supported_dual_share[i]),' per cent'),character(1)),collapse='; ')
  med <- unique(cells[competition==co & specification=='volume_output',.(comparator,comparator_median)])
  list(data=x,caption=paste('Landmark comparison cells:',comp_labels[co]),
    label=paste0('tab:checkstransitionsupport',co),align='llllrrl',notes=paste(
      'N/E denotes players/debuts. A supported target cell has at least one dual-role player and one comparator player; zero debuts do not imply absent support.',
      'No target means zero dual-role weight. All cells, including empty ones, are shown. Same appearances stratifies by appearance band; Appearances and output also stratifies by the comparator median output.',
      'Comparator medians are',fmt(med[comparator==refs[1],comparator_median],3),'runs per match and',
      fmt(med[comparator==refs[2],comparator_median],3),'wickets per match. Median ties enter the lower cell.',
      'Share of dual-role players in supported cells:',paste0(summary_text,'.'),
      'An unsupported positive-weight cell prevents the full-target estimate; no trimming or extrapolation is applied.'))
})
write_panels(support_panels,'checks_transition_support')
stopifnot(nrow(results)==20L,nrow(cells)==48L,
  !anyDuplicated(results,by=c('competition','comparator','specification')),
  all(abs(cells[,.(total=sum(target_weight)),by=.(competition,comparator,specification)]$total-1)<1e-12),
  all(results[supported==TRUE,difference_lower<=difference_upper]),
  all(results[supported==TRUE,valid_probability>0 & valid_probability<=1+1e-12]))
for(file in c('checks_transition','checks_transition_support')) {
  text <- readLines(file.path(revision_dir,'paper/tables',paste0(file,'.tex')))
  stopifnot(!any(grepl('All-round role',text,fixed=TRUE)),
    sum(grepl('\\begin{table}',text,fixed=TRUE))==sum(grepl('\\end{table}',text,fixed=TRUE)))
}

# MACROS: own file only, readable names, display precision, fewer than 150.
macros <- list()
add_macro <- function(name,value,d=1) {
  macros[[length(macros)+1L]] <<- data.table(macro=paste0('RthreeD',name),value=value,display=fmt(value,d))
}
co_names <- c(county='County',sheffield='Shield')
spec_names <- c(raw='Raw',volume='Volume',volume_output='VolumeOutput',intensity='Intensity',
                complete_followup='Complete')
for(i in seq_len(nrow(results))) {
  r <- results[i]
  stem <- paste0(co_names[r$competition],spec_names[r$specification],sub(' role','',r$comparator))
  for(v in c(DualRisk='dual_risk',ComparatorRisk='comparator_risk',Difference='difference',
             Lower='difference_lower',Upper='difference_upper')) {
    label <- names(c(DualRisk='dual_risk',ComparatorRisk='comparator_risk',Difference='difference',
                     Lower='difference_lower',Upper='difference_upper'))[
                       match(v,c('dual_risk','comparator_risk','difference','difference_lower','difference_upper'))]
    add_macro(paste0(stem,label),100*r[[v]])
  }
  if(r$specification %in% c('volume','volume_output'))add_macro(paste0(stem,'SupportedPercent'),100*r$supported_dual_share)
}
for(i in seq_len(nrow(group_sizes[specification %in% c('baseline','intensity') & role=='Dual role']))) {
  r <- group_sizes[specification %in% c('baseline','intensity') & role=='Dual role'][i]
  stem <- paste0(co_names[r$competition],if(r$specification=='baseline')'Raw'else'Intensity','Dual')
  add_macro(paste0(stem,'Players'),r$players,0); add_macro(paste0(stem,'Debuts'),r$debuts,0)
}
for(i in seq_len(nrow(period_results))) {
  r <- period_results[i]; stem <- if(i==1)'Period'else'PeriodSource'
  for(v in c('early_HR','late_HR','late_to_early_ratio','lower','upper'))
    add_macro(paste0(stem,c('EarlyHR','LateHR','Ratio','Lower','Upper')[match(v,
      c('early_HR','late_HR','late_to_early_ratio','lower','upper'))]),r[[v]],2)
}
macros <- rbindlist(macros)
stopifnot(nrow(macros)<150L,!anyDuplicated(macros$macro),all(grepl('^RthreeD[A-Za-z]+$',macros$macro)))
writeLines(paste0('\\newcommand{\\',macros$macro,'}{',macros$display,'}'),
           file.path(revision_dir,'paper/macros_transition_checks.tex'))
out(macros,'transition_macro_ledger')

stopifnot(identical(hash_before,unname(tools::md5sum(file.path(revision_dir,inputs)))))
say('Transition checks complete;',length(checks),'checks passed')
