# Provide event-time updates and weighted competing-risk calculations for domestic-to-Test
# transitions. Shared cluster multiplicities preserve the dependence between role-specific
# landmark risks when estimating their difference.
# Paper exhibits: Shared analytical or rendering support; see EXHIBIT_MAP.csv.
# Paths below are relative to revision/; ../ is the package root.
# Inputs (including sourced code; optional/resume inputs are marked):
#   - None; the caller supplies in-memory data or this script constructs synthetic data.
# Outputs (private intermediate records are produced only in licensed execution):
#   - Console assertions only; no files are written.
# Run order: Sourced by the analytical or rendering module named in the code; no independent estimation stage.
# Run time: Under a minute to load; estimator time is charged to the calling analysis.
# Timing machine: Windows x86-64, Intel Core i9-10900X at 3.70 GHz, R 4.5.2.
# Licence: CC BY 4.0 code; separately licensed DAFT records are not distributed.

# Convert a match completion date to days since entry plus half a day, excluding its outcome from
# same-day event risk sets.
history_update <- function(completed, entry) as.numeric(completed - entry) + .5

add_years<-function(x,k)as.IDate(vapply(as.Date(x),function(d)as.numeric(seq(as.Date(d,origin='1970-01-01'),by=paste(k,'years'),length.out=2)[2]),numeric(1)),origin='1970-01-01')

# Only the closing anniversary moves, including any event or death on it.
# Keep elapsed days for earlier exits and half-day updates. The maximum
# calendar length (731, 1096 or 1827 days) places every complete record in
# the last risk set. Person-time always uses actual dates, never this index.
anniversary_time <- function(start, exit, horizon, terminal) {
  span <- as.numeric(horizon - start)
  days <- as.numeric(exit - start)
  stopifnot(all(days >= 0 & days <= span & span <= terminal))
  days[exit == horizon] <- terminal
  days
}

# Group risks and differences must use the same entry-team multiplicities.
# Six-team Shield resampling is enumerated exactly; county draws are batched.
# Return group incidences and their paired difference under common entry-team multiplicities,
# enumerating the six-team bootstrap when requested.
landmark_joint_intervals <- function(d, exact=FALSE, draws=1000000L, seed=2412L) {
  groups<-sort(unique(d$entry_cluster));G<-length(groups)
  roles<-levels(d$role);roles<-roles[roles%in%as.character(d$role)]
  # Convert a matrix of team multiplicities into all role-specific cumulative incidences and the
  # paired dual-minus-batting difference.
  calc<-function(w) {
    z<-matrix(vapply(roles,function(rr)cif_weighted(d[d$role==rr,],groups,w),numeric(ncol(w))),nrow=ncol(w),dimnames=list(NULL,roles))
    cbind(z,difference=z[,'All-round role']-z[,'Batting role'])
  }
  estimate<-as.vector(calc(matrix(1,G,1)));names(estimate)<-c(roles,'difference')
  if(exact) {
    stopifnot(G<=6L)
    # Enumerate all team multiplicity allocations and attach multinomial probabilities; equal
    # allocation weights would give the wrong bootstrap.
    allocations<-as.matrix(expand.grid(rep(list(0:G),G)))
    allocations<-allocations[rowSums(allocations)==G,,drop=FALSE]
    bs<-calc(t(allocations));prob<-apply(allocations,1,dmultinom,prob=rep(1/G,G))
  } else {
    set.seed(seed);bs<-matrix(NA_real_,draws,length(estimate));prob<-rep(1/draws,draws)
    # Batch multinomial draws to limit memory while keeping the same entry-team bootstrap
    # distribution.
    for(first in seq.int(1L,draws,by=50000L)) {
      ix<-first:min(first+49999L,draws)
      bs[ix,]<-calc(rmultinom(length(ix),G,rep(1/G,G)))
    }
  }
  rbindlist(lapply(seq_along(estimate),function(j){
    ok<-is.finite(bs[,j]);ord<-order(bs[ok,j]);value<-bs[ok,j][ord]
    cumulative<-cumsum(prob[ok][ord])/sum(prob[ok])
    lim<-vapply(c(.025,.975),function(p)value[which(cumulative>=p)[1]],numeric(1))
    data.table(measure=names(estimate)[j],estimate=estimate[j],lower=lim[1],upper=lim[2],clusters=G,
      method=if(exact)'Exact multinomial entry-team bootstrap'else'Monte Carlo multinomial entry-team bootstrap',
      evaluated_resamples=nrow(bs),valid_resamples=sum(ok),valid_probability=sum(prob[ok]),seed=if(exact)NA_integer_ else seed)
  }))
}

# Aalen-Johansen incidence for many cluster multiplicity vectors at once.
# Each column of weights is one resample, in the order of groups.
# Return Aalen-Johansen incidence for every column of cluster weights by updating survival and
# debut risk at each observed event time.
cif_weighted <- function(d, groups, weights) {
  # Tabulate selected risk or event records in the fixed entry-team order for multiplication by
  # cluster weights.
  counts <- function(rows) tabulate(match(d$entry_cluster[rows], groups), length(groups))
  populated <- as.vector(crossprod(counts(rep(TRUE, nrow(d))), weights)) > 0
  survival <- rep(1, ncol(weights)); incidence <- rep(0, ncol(weights))
  # Visit observed event times only; censored records stay at risk until their own follow-up
  # ends.
  for (tm in sort(unique(d$follow[d$status > 0]))) {
    n <- as.vector(crossprod(counts(d$follow >= tm), weights))
    n[n == 0] <- Inf
    d1 <- as.vector(crossprod(counts(d$follow == tm & d$status == 1), weights))
    d2 <- as.vector(crossprod(counts(d$follow == tm & d$status == 2), weights))
    # Add debut probability using survival just before the event, then reduce survival for both
    # debut and death.
    incidence <- incidence + survival * d1 / n
    survival <- survival * (1 - (d1 + d2) / n)
  }
  incidence[!populated] <- NA_real_
  incidence
}

# Return the dual-minus-batting cumulative-incidence difference and its weighted bootstrap
# percentile interval.
landmark_difference_interval <- function(d, exact = FALSE, draws = 1000000L, seed = 2412L) {
  groups <- sort(unique(d$entry_cluster)); G <- length(groups)
  a <- d[d$role == 'All-round role', ]; b <- d[d$role == 'Batting role', ]
  # Subtract batting-role incidence from dual-role incidence under identical supplied team
  # multiplicities.
  delta <- function(w) cif_weighted(a, groups, w) - cif_weighted(b, groups, w)
  estimate <- delta(matrix(1, G, 1))
  if (exact) {
    stopifnot(G <= 6L)
    # Enumerate all team multiplicity allocations and attach multinomial probabilities; equal
    # allocation weights would give the wrong bootstrap.
    allocations <- as.matrix(expand.grid(rep(list(0:G), G)))
    allocations <- allocations[rowSums(allocations) == G, , drop = FALSE]
    boot <- delta(t(allocations))
    probability <- apply(allocations, 1, dmultinom, prob = rep(1 / G, G))
    valid <- is.finite(boot); valid_mass <- sum(probability[valid])
    stopifnot(valid_mass > 0)
    ord <- order(boot[valid]); values <- boot[valid][ord]
    cumulative <- cumsum(probability[valid][ord]) / valid_mass
    limits <- vapply(c(.025, .975), function(p) values[which(cumulative >= p)[1]], numeric(1))
    method <- 'Exact multinomial entry-team bootstrap distribution'
  } else {
    # An independent seed makes this result insensitive to other bootstrap calls.
    set.seed(seed)
    boot <- numeric(draws)
    # Batch multinomial draws to limit memory while keeping the same entry-team bootstrap
    # distribution.
    for (first in seq.int(1L, draws, by = 50000L)) {
      idx <- first:min(first + 49999L, draws)
      boot[idx] <- delta(rmultinom(length(idx), G, rep(1 / G, G)))
    }
    valid <- is.finite(boot); valid_mass <- mean(valid)
    stopifnot(any(valid))
    limits <- quantile(boot[valid], c(.025, .975), names = FALSE)
    method <- 'Monte Carlo multinomial entry-team bootstrap distribution'
  }
  data.frame(difference = estimate, lower = limits[1], upper = limits[2],
             clusters = G, method = method, evaluated_resamples = length(boot),
             valid_resamples = sum(valid), valid_probability = valid_mass,
             seed = if (exact) NA_integer_ else seed, margin = .05)
}
