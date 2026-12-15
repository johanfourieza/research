# =============================================================================
# Numerical checks for Appendix S1 (analytical supplement) of Fourie, "When
# Everyone Writes Well: The Economics of Writing with AI" (Kyklos),
# Propositions 1-4.
# Each block is labelled with the proposition and part it checks. The checks
# cover selected examples and comparative statics. They do not prove the
# general claims; the proofs are in Appendix S1. Guards reverse an assumption
# and confirm that the result then fails. Simulations use fixed seeds and are
# illustrations, with their sampling tolerance stated at the call.
#
# Run:  Rscript scripts/appendix_s1_checks.R
# Prints PASS/FAIL per check and a total; exits with status 1 on any failure.
# Base R only.
# =============================================================================

set.seed(42)
tol <- 1e-9          # deterministic algebra
checks <- list()

add <- function(name, pass) {
  checks[[length(checks) + 1L]] <<- list(name = name, pass = isTRUE(pass))
}

`%approx%` <- function(a, b, tolerance = 1e-7) {
  length(a) == length(b) && all(is.finite(a)) && all(is.finite(b)) &&
    all(abs(a - b) <= tolerance)
}

pop_var <- function(x) mean((x - mean(x))^2)
pop_cov <- function(x, y) mean((x - mean(x)) * (y - mean(y)))
pop_cor <- function(x, y) pop_cov(x, y) / sqrt(pop_var(x) * pop_var(y))

# ===================================================== Proposition 1(a) ====
# Whole candidates: gains positive and diminishing; cost; checking bound.

EQ_unif <- function(n) n / (n + 1)                     # U[0,1]
EQ_exp <- function(n) cumsum(1 / seq_len(max(n)))[n]   # Exp(1)
n_grid <- 1:60

add("P1(a) uniform E[Q_n] strictly increasing", all(diff(EQ_unif(n_grid)) > tol))
add("P1(a) uniform gains strictly diminishing",
    all(diff(diff(EQ_unif(n_grid))) < -tol))
add("P1(a) exponential E[Q_n] strictly increasing",
    all(diff(EQ_exp(n_grid)) > tol))
add("P1(a) exponential gains strictly diminishing",
    all(diff(diff(EQ_exp(n_grid))) < -tol))

# Beta(2,5): maxima computed independently from the density of the maximum,
# then compared with the two integrals used in the proof.
Fbeta <- function(x) pbeta(x, 2, 5)
fbeta <- function(x) dbeta(x, 2, 5)
EQ_beta <- vapply(1:62, function(n) {
  integrate(function(x) x * n * fbeta(x) * Fbeta(x)^(n - 1), 0, 1,
            rel.tol = 1e-12)$value
}, numeric(1))
gain_integral <- vapply(1:61, function(n) {
  integrate(function(x) Fbeta(x)^n * (1 - Fbeta(x)), 0, 1,
            rel.tol = 1e-12)$value
}, numeric(1))
second_integral <- vapply(1:60, function(n) {
  -integrate(function(x) Fbeta(x)^n * (1 - Fbeta(x))^2, 0, 1,
             rel.tol = 1e-12)$value
}, numeric(1))
add("P1(a) beta: density-based gains equal the F^n(1-F) integral",
    diff(EQ_beta) %approx% gain_integral)
add("P1(a) beta: density-based second differences equal -F^n(1-F)^2 integral",
    diff(diff(EQ_beta)) %approx% second_integral)
add("P1(a) beta: gains strictly positive", all(gain_integral > tol))
add("P1(a) beta: gains strictly diminishing", all(diff(gain_integral) < -tol))

# Normal maxima by quadrature (also used for Proposition 3(a)).
EQ_norm <- function(n) {
  integrate(function(x) x * n * dnorm(x) * pnorm(x)^(n - 1),
            -Inf, Inf, rel.tol = 1e-10)$value
}
normal_max <- vapply(1:40, EQ_norm, numeric(1))
add("P1(a) normal E[Q_n] strictly increasing", all(diff(normal_max) > tol))
add("P1(a) normal gains strictly diminishing",
    all(diff(diff(normal_max)) < -tol))

# Degenerate F: the gain is zero, so only the weak statement holds.
F_point <- function(x) as.numeric(x >= 0.5)
gain_point <- integrate(function(x) F_point(x)^3 * (1 - F_point(x)), 0, 1)$value
add("P1(a) guard: degenerate F gives zero gain", abs(gain_point) < 1e-12)

# Whole-candidate counts, B = 40, c_s = 1 (the article's example).
B <- 40
c_s <- 1
count <- function(c_v, cs = c_s) floor(B / (c_v + cs))
add("P1(a) article example: drafting cost 7 gives 5, cost 1 gives 20",
    count(7) == 5 && count(1) == 20)
add("P1(a) tie: two costs inside one count interval give equal quality",
    count(6.5) == count(7) && EQ_unif(count(6.5)) == EQ_unif(count(7)))
add("P1(a) threshold crossing: a lower cost that adds a candidate raises quality",
    count(5.6) == 6 && EQ_unif(count(5.6)) > EQ_unif(count(7)) + tol)
cost_path <- seq(0, 39, by = 0.01)
quality_path <- EQ_unif(count(cost_path))
add("P1(a) expected quality weakly decreasing in drafting cost",
    all(diff(quality_path) <= tol))
add("P1(a) expected quality constant on some cost intervals",
    any(abs(diff(quality_path)) <= tol))
check_cost_path <- seq(0.5, 20, by = 0.01)
add("P1(a) expected quality weakly decreasing in checking cost",
    all(diff(EQ_unif(pmax(1, floor(B / (1 + check_cost_path))))) <= tol))
add("P1(a) checking bounds search: n <= B/c_s, attained at zero drafting cost",
    all(count(cost_path) <= B / c_s) && count(0) == B / c_s)

# ===================================================== Proposition 1(b) ====
# Differentiable version, U[0,1]: psi(t) = t/(t+1).

psi_unif <- function(t) t / (t + 1)
psi_unif_prime <- function(t) 1 / (t + 1)^2
psi_unif_second <- function(t) -2 / (t + 1)^3
t_grid <- c(1.01, 1.5, 2, 5, 20)
prime_integral <- vapply(t_grid, function(t) {
  integrate(function(x) -x^t * log(x), 0, 1, rel.tol = 1e-12)$value
}, numeric(1))
second_deriv_integral <- vapply(t_grid, function(t) {
  integrate(function(x) -x^t * log(x)^2, 0, 1, rel.tol = 1e-12)$value
}, numeric(1))
add("P1(b) first-derivative integral matches uniform closed form",
    prime_integral %approx% psi_unif_prime(t_grid))
add("P1(b) second-derivative integral matches uniform closed form",
    second_deriv_integral %approx% psi_unif_second(t_grid))
add("P1(b) derivative integrals have the stated signs",
    all(prime_integral > 0) && all(second_deriv_integral < 0))

# Cost derivative by finite difference against the chain-rule formula.
h_fd <- 1e-6
cv0 <- 3
t0 <- B / (cv0 + c_s)
dpsi_numeric <- (psi_unif(B / (cv0 + h_fd + c_s)) -
                   psi_unif(B / (cv0 - h_fd + c_s))) / (2 * h_fd)
dpsi_formula <- -psi_unif_prime(t0) * B / (cv0 + c_s)^2
add("P1(b) cost derivative matches chain-rule formula and is negative",
    dpsi_numeric %approx% dpsi_formula && dpsi_formula < 0)

# ===================================================== Proposition 1(c) ====
# A common offer of drafting cost 1.

c_offer <- 1
c_v <- c(0.5, 1, 2, 5, 6.5, 7, 8)
affected <- c_v > c_offer
new_cost <- pmin(c_offer, c_v)

t_before <- B / (c_v + c_s)
t_after <- B / (new_cost + c_s)
gain_smooth <- psi_unif(t_after) - psi_unif(t_before)
add("P1(c) differentiable version: gain strictly increasing in initial cost",
    all(diff(gain_smooth[affected]) > tol))
add("P1(c) writers at or below the offer are unaffected",
    all(abs(gain_smooth[!affected]) <= tol))

n_before <- count(c_v)
n_after <- count(new_cost)
gain_whole <- EQ_unif(n_after) - EQ_unif(n_before)
add("P1(c) whole candidates: all takers end at the same count",
    length(unique(n_after[affected])) == 1L)
add("P1(c) whole candidates: gain weakly increasing in initial cost",
    all(diff(gain_whole[affected]) >= -tol))
add("P1(c) whole candidates: equal initial counts give equal gains (tie)",
    n_before[c_v == 6.5] == n_before[c_v == 7] &&
      abs(gain_whole[c_v == 6.5] - gain_whole[c_v == 7]) <= tol)

# Guard: with different checking costs the ranking can fail (binary quality,
# E[Q_n] = 1 - 2^-n; drafting cost falls from 7 to 1).
EQ_binary <- function(n) 1 - 2^(-n)
gain_check1 <- EQ_binary(count(1, 1)) - EQ_binary(count(7, 1))
gain_check3 <- EQ_binary(count(1, 3)) - EQ_binary(count(7, 3))
add("P1(c) guard: counts are 5->20 and 4->10 under checking costs 1 and 3",
    count(7, 1) == 5 && count(1, 1) == 20 && count(7, 3) == 4 && count(1, 3) == 10)
add("P1(c) guard: gains equal 2^-5 - 2^-20 and 2^-4 - 2^-10",
    c(gain_check1, gain_check3) %approx% c(2^-5 - 2^-20, 2^-4 - 2^-10))
add("P1(c) guard: the writer with the higher checking cost gains more",
    gain_check3 > gain_check1 + tol)

# ======================================= Assumption 2 and Proposition 2 ====
# Learning comparison relative to zero formulation delegation.

J_H <- 3
J_L <- 1
L_log <- function(g, J) log(g + J)   # L_g > 0, L_gJ < 0
g0 <- 1
g_H <- 0.8
g_L <- 0.4

loss_H <- L_log(g0, J_H) - L_log(g_H, J_H)
loss_L <- L_log(g0, J_L) - L_log(g_L, J_L)
middle <- L_log(g0, J_L) - L_log(g_H, J_L)
add("P2 three-term chain: loss_L >= middle >= loss_H >= 0",
    loss_L >= middle && middle >= loss_H && loss_H >= 0)
add("P2 weaker author loses strictly more in the log example",
    loss_L > loss_H + tol)

# Worked example with L = g/J: future capabilities computed directly.
J_next <- function(J, g, delta) (1 - delta) * J + g / J
diff_delegated <- J_next(J_H, g_H, 0.6) - J_next(J_L, g_L, 0.6)
diff_own <- J_next(J_H, g0, 0.6) - J_next(J_L, g0, 0.6)
lossH_ratio <- (g0 - g_H) / J_H
lossL_ratio <- (g0 - g_L) / J_L
add("P2 signed difference without delegation equals 2/15", diff_own %approx% (2 / 15))
add("P2 signed difference with delegation equals 2/3",
    diff_delegated %approx% (2 / 3))
add("P2 increase in signed difference equals loss_L - loss_H",
    (diff_delegated - diff_own) %approx% (lossL_ratio - lossH_ratio))
add("P2 non-negative baseline difference: ordering kept, gap at least as wide",
    diff_own >= 0 && diff_delegated >= diff_own &&
      abs(diff_delegated) >= abs(diff_own))
add("P2 no comparison with the initial gap: delegated gap is below J_H - J_L",
    diff_delegated < J_H - J_L)

# Rank-switch example in Appendix S1: J_H = 2, J_L = 1, delta = 0.75,
# L = g/J, g = 1 - d_R, d_R^H = 0, d_R^L = 0.1.
own <- c(H = J_next(2, 1, 0.75), L = J_next(1, 1, 0.75))
del <- c(H = J_next(2, 1 - 0, 0.75), L = J_next(1, 1 - 0.1, 0.75))
add("P2 rank-switch example: future capabilities (1, 1.25) and (1, 1.15)",
    unname(c(own, del)) %approx% c(1, 1.25, 1, 1.15))
add("P2 rank-switch example: signed difference rises from -0.25 to -0.15",
    c(own[["H"]] - own[["L"]], del[["H"]] - del[["L"]]) %approx% c(-0.25, -0.15))
add("P2 rank-switch example: distance between the authors falls",
    abs(del[["H"]] - del[["L"]]) < abs(own[["H"]] - own[["L"]]) - tol)

# Guards on the conditions.
L_super <- function(g, J) g * J^2    # violates L_gJ <= 0
add("P2 guard: L_gJ > 0 can reverse the loss ordering",
    (L_super(g0, J_H) - L_super(g_H, J_H)) >
      (L_super(g0, J_L) - L_super(g_L, J_L)) + tol)

L_channels <- function(g, r, J, k) g / J + k * r
g_of <- function(dR) 1 - 0.6 * dR
dR_H <- 0.25
dR_L <- 1
change_in_difference <- function(k) {
  change_H <- L_channels(g_of(dR_H), dR_H, J_H, k) - L_channels(g_of(0), 0, J_H, k)
  change_L <- L_channels(g_of(dR_L), dR_L, J_L, k) - L_channels(g_of(0), 0, J_L, k)
  change_H - change_L
}
add("P2 other inputs fixed: signed difference rises", change_in_difference(0) > tol)
add("P2 guard: revision that rises with delegation can reverse the result",
    change_in_difference(2) < -tol)
g_flat <- function(dR) 1 + 0 * dR    # g'(d_R) = 0: delegation costs no practice
add("P2 guard: flat g gives zero loss for both authors (weak result only)",
    abs(L_log(g_flat(0), J_H) - L_log(g_flat(dR_H), J_H)) <= tol &&
      abs(L_log(g_flat(0), J_L) - L_log(g_flat(dR_L), J_L)) <= tol)

# Two outputs can move in opposite directions at b = 0.
add("P2 witness: more checked candidates raise E[Q_t], less own generation lowers J_t+1",
    EQ_unif(20) > EQ_unif(5) && J_next(J_L, g_L, 0.6) < J_next(J_L, g0, 0.6))

# ===================================================== Proposition 3(a) ====
# Gaussian evaluation: mu = 0, sigma_q = 1.

sigma_q <- 1
a_n <- vapply(1:40, EQ_norm, numeric(1))
true_winner <- function(n, sigma_eps) sigma_q^2 * a_n[n] / sqrt(sigma_q^2 + sigma_eps^2)
chosen_error <- function(n, sigma_eps) sigma_eps^2 * a_n[n] / sqrt(sigma_q^2 + sigma_eps^2)

add("P3(a) a_1 = 0: with one candidate noise does not affect expected quality",
    abs(a_n[1]) < 1e-8 && abs(true_winner(1, 0) - true_winner(1, 2)) < 1e-8)
add("P3(a) expected true winner strictly increasing in n under noise",
    all(diff(true_winner(1:40, 1)) > tol))
add("P3(a) noise attenuates expected true quality for n >= 2",
    all(true_winner(2:40, 1) < true_winner(2:40, 0) - tol))

noise_grid <- c(2, 1, 0.5, 0.25, 0)             # falling noise = better judge
gain_matrix <- outer(1:39, noise_grid,
                     Vectorize(function(n, s) true_winner(n + 1, s) - true_winner(n, s)))
add("P3(a) gain from one more candidate strictly positive at every n and noise level",
    all(gain_matrix > tol))
add("P3(a) gain from one more candidate strictly larger when noise is lower",
    all(t(apply(gain_matrix, 1, diff)) > tol))
gap_eval <- true_winner(1:40, 0.5) - true_winner(1:40, 2)
add("P3(a) evaluation case: gap between better and worse judge widens with n",
    all(diff(gap_eval) > tol))

# Simulation that selects on noisy scores and records true quality and the
# chosen candidate's error. Sampling tolerance 0.03.
sim_selection <- function(n, sigma_eps, reps = 60000) {
  q <- matrix(rnorm(reps * n, sd = sigma_q), nrow = reps)
  eps <- matrix(rnorm(reps * n, sd = sigma_eps), nrow = reps)
  idx <- max.col(q + eps, ties.method = "first")
  pick <- cbind(seq_len(reps), idx)
  c(quality = mean(q[pick]), error = mean(eps[pick]))
}
sim_ok <- TRUE
for (seed in c(41, 42, 43)) {
  set.seed(seed)
  for (n in c(2, 8, 32)) {
    s <- sim_selection(n, 1)
    sim_ok <- sim_ok && abs(s[["quality"]] - true_winner(n, 1)) < 0.03 &&
      abs(s[["error"]] - chosen_error(n, 1)) < 0.03 && s[["error"]] > 0
  }
}
add("P3(a) simulations match true-winner and chosen-error formulas (tolerance 0.03)",
    sim_ok)

# ===================================================== Proposition 3(b) ====
# Own account u as a floor; machine draws U[0,1].

gain_floor <- function(n, u) {
  lo <- min(max(u, 0), 1)
  if (lo >= 1) return(0)
  integrate(function(x) x^n * (1 - x), lo, 1, rel.tol = 1e-12)$value
}
# The integrand F^n(1-F) is zero below the support for n >= 1 (F = 0) and
# above it (F = 1), so the integral from u reduces to the part inside [0,1].
G_floor <- function(n, u) {            # E[max{u, Y_1..Y_n}], closed form
  if (u >= 1) return(u)
  if (u <= 0) return(n / (n + 1))
  u^(n + 1) + (n / (n + 1)) * (1 - u^(n + 1))
}
u_grid <- c(0.1, 0.3, 0.5, 0.7, 0.9)
add("P3(b) closed-form increments equal the integral from u",
    all(vapply(u_grid, function(u) {
      (G_floor(6, u) - G_floor(5, u)) %approx% gain_floor(5, u)
    }, logical(1))))
gains_by_u <- outer(1:10, u_grid, Vectorize(gain_floor))
add("P3(b) gain from one more machine candidate decreasing in own-account quality",
    all(t(apply(gains_by_u, 1, diff)) < -tol))
gap_form <- vapply(1:20, function(n) G_floor(n, 0.7) - G_floor(n, 0.3), numeric(1))
add("P3(b) formulation case: gap narrows with n and stays non-negative",
    all(diff(gap_form) < -tol) && all(gap_form >= 0))
add("P3(b) own account above the support of machine draws: zero gain",
    gain_floor(5, 1.2) == 0 && G_floor(6, 1.2) == G_floor(5, 1.2))
add("P3(b) both own accounts below the support: equal gains (weak result only)",
    abs((G_floor(6, -0.5) - G_floor(5, -0.5)) -
          (G_floor(6, -0.2) - G_floor(5, -0.2))) <= tol)
set.seed(44)
sim_floor <- function(n, u, reps = 200000) {
  Y <- matrix(runif(reps * n), nrow = reps)
  mean(pmax(u, do.call(pmax, as.data.frame(Y))))
}
add("P3(b) simulation matches closed form (tolerance 0.005)",
    abs(sim_floor(5, 0.5) - G_floor(5, 0.5)) < 0.005)
# Guard: if machine draws shift one-for-one with the own account, they always
# beat it, expected quality is u + n/(n+1), and the gain no longer depends on u.
G_shift <- function(n, u) u + n / (n + 1)
add("P3(b) guard: no narrowing when machine draws move with the own account",
    abs((G_shift(6, 0.7) - G_shift(5, 0.7)) - (G_shift(6, 0.3) - G_shift(5, 0.3))) < 1e-12)

# ===================================================== Proposition 3(c) ====
# Biased selection: conventional (quality 0.3, probability 0.2) wins whenever
# present; originals U[0,1].

pi_c <- 0.2
q_c <- 0.3
f_biased <- function(n) q_c + (1 - pi_c)^n * (n / (n + 1) - q_c)
f_values <- f_biased(1:100)
add("P3(c) f_1 = 0.46, f_2 = 0.5346667, f_3 = 0.5304",
    f_values[1:3] %approx% c(0.46, 0.534666666666667, 0.5304))
add("P3(c) f_n rises from n = 1 to n = 2", f_values[2] > f_values[1] + tol)
add("P3(c) f_n strictly decreasing for n >= 2 (checked to n = 100)",
    all(diff(f_values[2:100]) < 0))
h_fun <- function(n) 0.7 - 1 / (n + 1)
ratio_excess <- (1 - pi_c) * h_fun(2:100) / h_fun(1:99)   # (f_{n+1}-q_c)/(f_n-q_c)
add("P3(c) ratio of successive f_n - q_c equals 54/55 at n = 2",
    ratio_excess[2] %approx% (54 / 55))
add("P3(c) that ratio is strictly decreasing in n and below one for n >= 2",
    all(diff(ratio_excess) < -1e-12) && all(ratio_excess[2:99] < 1))
f_cont_prime <- function(t) {
  0.8^t * (log(0.8) * (t / (t + 1) - 0.3) + 1 / (t + 1)^2)
}
add("P3(c) continuous extension has f'(3) = -0.01941 and f'(t) < 0 on [3, 100]",
    abs(f_cont_prime(3) - (-0.01941)) < 5e-6 &&
      all(f_cont_prime(seq(3, 100, by = 0.01)) < 0))

# Simulation that implements the selector directly. Tolerance 0.005.
set.seed(45)
sim_biased <- function(n, reps = 200000) {
  conventional <- matrix(runif(reps * n) < pi_c, nrow = reps)
  quality <- matrix(runif(reps * n), nrow = reps)
  quality[conventional] <- q_c
  any_conv <- rowSums(conventional) > 0
  best_original <- do.call(pmax, as.data.frame(quality))  # used only if no conventional
  list(biased = mean(ifelse(any_conv, q_c, best_original)),
       accurate = mean(best_original))
}
sims <- lapply(1:4, sim_biased)
add("P3(c) simulated biased selector matches f_n for n = 1..4 (tolerance 0.005)",
    all(abs(vapply(sims, function(s) s$biased, numeric(1)) - f_biased(1:4)) < 0.005))

# Accurate ranking of the SAME pool: F_mix(x) = 0.8 x + 0.2 * 1{x >= 0.3}.
EQ_mix <- function(n) {
  below <- integrate(function(x) 1 - (0.8 * x)^n, 0, 0.3, rel.tol = 1e-12)$value
  above <- integrate(function(x) 1 - (0.8 * x + 0.2)^n, 0.3, 1, rel.tol = 1e-12)$value
  below + above
}
EQ_mix_closed <- function(n) {
  1 - 0.8^n * 0.3^(n + 1) / (n + 1) - (1 - 0.44^(n + 1)) / (0.8 * (n + 1))
}
mix_values <- vapply(1:100, EQ_mix, numeric(1))
add("P3(c) accurate ranking, same pool: quadrature matches closed form",
    mix_values %approx% EQ_mix_closed(1:100))
add("P3(c) accurate ranking, same pool: expected quality strictly increasing in n",
    all(diff(EQ_mix_closed(1:100)) > 0))
add("P3(c) accurate ranking, same pool: simulation agrees (tolerance 0.005)",
    all(abs(vapply(sims, function(s) s$accurate, numeric(1)) - mix_values[1:4]) < 0.005))
add("P3(c) finite approximation at n = 100: accurate 0.98762376, biased 0.30000000",
    abs(mix_values[100] - 0.9876237624) < 1e-8 && abs(f_values[100] - 0.3) < 1e-8)
add("P3(c) same pool: biased selection below accurate selection for n >= 2",
    all(f_values[2:100] < mix_values[2:100] - tol))

# ======================================================= Proposition 4 =====
# Covariance identity, attenuation, reversal condition, correlation caveat.

# Identity from a finite population with unequal group weights (3 and 5),
# different group means and a non-zero pooled covariance.
A <- c(0, 0, 0, 1, 1, 1, 1, 1)
Y <- c(0, 2, 4, 1, 3, 3, 5, 8)
S <- c(1, 2, 6, 0, 2, 4, 5, 9)
p_hat <- mean(A)
kap <- vapply(0:1, function(a) pop_cov(Y[A == a], S[A == a]), numeric(1))
mY <- vapply(0:1, function(a) mean(Y[A == a]), numeric(1))
mS <- vapply(0:1, function(a) mean(S[A == a]), numeric(1))
identity_rhs <- (1 - p_hat) * kap[1] + p_hat * kap[2] +
  p_hat * (1 - p_hat) * (mY[2] - mY[1]) * (mS[2] - mS[1])
add("P4 identity holds with unequal weights and a non-zero total",
    pop_cov(Y, S) %approx% identity_rhs && abs(pop_cov(Y, S)) > 0.1 &&
      abs(mY[2] - mY[1]) > 0.1 && abs(mS[2] - mS[1]) > 0.1 && p_hat != 0.5)

# (a) Attenuation computed from populations, not from the formula. Group 0:
# S = Y + Y-driven extra spread (kappa_0 = 2); group 1: S = Y/2 + 1
# (kappa_1 = 0.5, different prose mean, same research mean).
pooled_cov_at <- function(n1, n0) {
  y_base <- c(-1, 1)
  Yp <- c(rep(y_base, n0), rep(y_base, n1))
  Sp <- c(rep(2 * y_base, n0), rep(0.5 * y_base + 1, n1))
  pop_cov(Yp, Sp)
}
shares <- 0:10                       # assisted share p = 0, 0.1, ..., 1
pooled_a <- vapply(shares, function(k) pooled_cov_at(k, 10 - k), numeric(1))
add("P4(a) pooled covariance equals (1-p)*kappa_0 + p*kappa_1",
    pooled_a %approx% ((1 - shares / 10) * 2 + (shares / 10) * 0.5))
add("P4(a) pooled covariance weakly falls with the assisted share",
    all(diff(pooled_a) <= tol))
add("P4(a) pooled covariance stays non-negative", all(pooled_a >= -tol))
equal_kappa <- vapply(shares, function(k) {
  y_base <- c(-1, 1)
  pop_cov(c(rep(y_base, 10 - k), rep(y_base, k)),
          c(rep(y_base, 10 - k), rep(y_base + 3, k)))
}, numeric(1))
add("P4(a) equal within-group covariances: no change as the share rises",
    all(abs(diff(equal_kappa)) <= tol))

# (b) Reversal needs a negative within-group covariance or a sufficiently
# negative between-group term.
between_term <- function(p, dY, dS) p * (1 - p) * dY * dS
add("P4(b) a sufficiently negative between-group term reverses the sign",
    0.5 * 0.1 + 0.5 * 0.1 + between_term(0.5, -2, 2) < -tol)
add("P4(b) a mildly negative between-group term does not",
    0.5 * 0.1 + 0.5 * 0.1 + between_term(0.5, -0.2, 0.2) > tol)
add("P4(b) guard: equal research means give a zero between-group term",
    between_term(0.5, 0, 2) == 0)

# (c) Constant correlation while covariance falls: S = 2Y unassisted, S = Y
# assisted, Y = -1 or 1, adoption independent of Y.
const_corr <- function(n1, n0) {
  y_base <- c(-1, 1)
  Yp <- c(rep(y_base, n0), rep(y_base, n1))
  Sp <- c(rep(2 * y_base, n0), rep(y_base, n1))
  c(cov = pop_cov(Yp, Sp), cor = pop_cor(Yp, Sp))
}
at_half <- const_corr(5, 5)          # p = 0.5
at_eighty <- const_corr(8, 2)        # p = 0.8
add("P4(c) covariance falls from 1.5 to 1.2 as the share rises from 0.5 to 0.8",
    c(at_half[["cov"]], at_eighty[["cov"]]) %approx% c(1.5, 1.2))
add("P4(c) correlation equals sqrt(0.9) at both shares",
    c(at_half[["cor"]], at_eighty[["cor"]]) %approx% rep(sqrt(0.9), 2))

# (c) Removing uncorrelated language noise: S_0 = Y + ell, S_1 = Y. A balanced
# factorial design makes Y and ell exactly uncorrelated.
design <- expand.grid(Y = c(-1, 1), ell = c(-2, 2))
S0 <- design$Y + design$ell
S1 <- design$Y
add("P4(c) noise example: both within-group covariances equal Var(Y)",
    c(pop_cov(design$Y, S0), pop_cov(design$Y, S1)) %approx% rep(pop_var(design$Y), 2))
add("P4(c) noise example: correlation rises from sqrt(VarY/(VarY+Var ell)) to one",
    pop_cor(design$Y, S0) %approx%
      sqrt(pop_var(design$Y) / (pop_var(design$Y) + pop_var(design$ell))) &&
      pop_cor(design$Y, S1) %approx% 1)

# ---------------------------------------------------------------- report ----

passed <- vapply(checks, function(x) x$pass, logical(1))
for (item in checks) {
  cat(sprintf("[%s] %s\n", if (item$pass) "PASS" else "FAIL", item$name))
}
cat(sprintf("\n%d/%d checks passed\n", sum(passed), length(passed)))
if (!all(passed)) quit(status = 1)
