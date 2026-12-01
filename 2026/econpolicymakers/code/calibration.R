# ============================================================================
# Economics for policymakers (Fourie & Welker 2026)
# Illustrative calibration of the screening model (Section 3 -> Section 5).
#
# Computes the annual welfare gain from universal machine review relative to
# the no-review counterfactual on the policies experts do not reach:
#
#     Delta W_{A|H} = pi * lambda * gamma * delta_A * V_unreviewed
#
# where V_unreviewed = SigmaV * (N - E) / N  (Proposition 1).
#
# EVERY NUMBER HERE IS ILLUSTRATIVE and deliberately conservative. The point is
# the order of magnitude of the return relative to the running cost, not a point
# estimate. Inputs pinned from the paper's own data:
#   N        <- data/frame/frame_2025_2026.csv (gov.za enumeration, 1 Jul 2025 - 30 Jun 2026):
#               pessimistic/conservative/central = draft bills, regulations and policies
#               explicitly out for comment (246); upper = all items inviting comment (660).
#   E        <- expert reviews per year; bounded above by the 495 RePEc-registered
#               economists at South African institutions (July 2026), in practice far
#               fewer; 40 / 25 / 15 (scarcer E => larger gain).
#   delta_A  <- RECALL against the pre-coded expert critiques (Section 4):
#               0.30 = panel run, AI policy, full credit; 0.50 = same with half credit;
#               0.80 = single-pass pilot, AI policy, full credit.
#   gamma    <- Hjort, Moreira, Rao & Santini (2021) policy-adoption effects.
#
# Self-contained. Run with Rscript. Writes output/tables/.
# ============================================================================

resolve_root <- function() {
  is_root <- function(d) dir.exists(file.path(d, "code")) && dir.exists(file.path(d, "output"))
  wd <- getwd()
  if (is_root(wd)) return(wd)
  args <- commandArgs(trailingOnly = FALSE)
  sp <- sub("--file=", "", args[grepl("--file=", args)])
  if (length(sp) > 0) {
    d <- dirname(normalizePath(sp[1], winslash = "/", mustWork = FALSE))
    cand <- normalizePath(file.path(d, ".."), winslash = "/", mustWork = FALSE)
    if (is_root(cand)) return(cand)
  }
  wd
}
root <- resolve_root()
out_tables <- file.path(root, "output", "tables")
dir.create(out_tables, recursive = TRUE, showWarnings = FALSE)

# --- N from the gov.za enumeration (falls back to the pre-enumeration ranges) ---
frame_path <- file.path(root, "data", "frame", "frame_2025_2026.csv")
N_source <- "placeholder ranges (frame not yet enumerated)"
N <- c(pessimistic = 200, conservative = 200, central = 300, upper = 400)
if (file.exists(frame_path)) {
  fr <- read.csv(frame_path, stringsAsFactors = FALSE, encoding = "UTF-8")
  ci <- if ("comments_invited" %in% names(fr)) toupper(as.character(fr$comments_invited)) %in% c("TRUE", "1", "YES") else rep(TRUE, nrow(fr))
  it <- if ("instrument_type" %in% names(fr)) fr$instrument_type else rep("", nrow(fr))
  n_comment <- sum(ci)                                              # broad: any item inviting comment
  n_narrow  <- sum(ci & it %in% c("draft_bill", "draft_regulations", "draft_policy_or_white_paper"))
  n_all     <- nrow(fr)
  if (n_comment > 0) {
    # conservative = draft bills, regulations and policies explicitly out for comment;
    # central and upper = every item inviting comment (place-name changes, exemptions etc. included)
    N <- c(pessimistic = n_narrow, conservative = n_narrow, central = n_narrow, upper = n_comment)
    N_source <- sprintf("gov.za enumeration 2025-07-01..2026-06-30: %d draft bills/regulations/policies for comment; %d items inviting comment; %d items in total",
                        n_narrow, n_comment, n_all)
  }
}

# --- parameter grid: conservative / central / upper -------------------------
# Pessimistic scenario (added after the 2026-09-02 referee round): only a tenth of the value base is
# on drafts that reach no economist (existing attention is stakes-correlated), a flaw in one draft in
# ten, one percent of value lost, one flag in twenty acted on, recall 0.30.
SigmaV  <- c(pessimistic = 1.1e11, conservative = 1.1e12, central = 1.7e12, upper = 2.3e12)   # rand governed by the reviewable flow
E       <- c(pessimistic = 40,   conservative = 40,  central = 25,  upper = 15)               # expert reviews per year
pi_     <- c(pessimistic = 0.10, conservative = 0.20, central = 0.35, upper = 0.50)           # flaw probability
lambda  <- c(pessimistic = 0.01, conservative = 0.02, central = 0.05, upper = 0.10)           # loss share if uncorrected
gamma   <- c(pessimistic = 0.05, conservative = 0.10, central = 0.20, upper = 0.30)           # acceptance (Hjort et al. 2021, order of magnitude)
delta_A <- c(pessimistic = 0.30, conservative = 0.30, central = 0.50, upper = 0.80)           # recall vs expert critiques (Section 4)
cost    <- c(pessimistic = 5e6,  conservative = 5e6, central = 3e6, upper = 2e6)              # annual running cost (rand)
scen <- c("pessimistic", "conservative", "central", "upper")

# --- compute ----------------------------------------------------------------
V_unreviewed <- SigmaV * pmax(N - E, 0) / N
deltaW <- pi_ * lambda * gamma * delta_A * V_unreviewed
ratio  <- deltaW / cost

tab <- data.frame(
  scenario = scen, SigmaV_bnR = round(SigmaV / 1e9, 1), N = as.integer(N), E = E, pi = pi_, lambda = lambda,
  gamma = gamma, delta_A = delta_A, deltaW_bnR = round(deltaW / 1e9, 3), cost_mR = round(cost / 1e6, 1),
  return_x = round(ratio, 1), row.names = NULL)
write.csv(tab, file.path(out_tables, "tab_calibration.csv"), row.names = FALSE)
writeLines(N_source, file.path(out_tables, "calibration_N_source.txt"))

fmt <- function(x) formatC(x, format = "f", digits = 0, big.mark = ",")
row <- function(label, vals, f) paste0(label, " & ", paste(sapply(vals, f), collapse = " & "), " \\\\")
tex <- c(
  "\\begin{tabular}{lcccc}",
  "\\toprule",
  " & Pessimistic & Conservative & Central & Upper \\\\",
  "\\midrule",
  row("Value governed $\\bar V$ (bn R)", tab$SigmaV_bnR, fmt),
  row("Instruments per year $N$", tab$N, function(x) sprintf("%d", x)),
  row("Expert reviews per year $E$", tab$E, function(x) sprintf("%d", x)),
  row("Flaw probability $\\pi$", tab$pi, function(x) sprintf("%.2f", x)),
  row("Loss share $\\lambda$", tab$lambda, function(x) sprintf("%.2f", x)),
  row("Acceptance $\\gamma$", tab$gamma, function(x) sprintf("%.2f", x)),
  row("Machine recall $\\delta_A$", tab$delta_A, function(x) sprintf("%.2f", x)),
  "\\midrule",
  row("Annual gain $\\Delta W$ (bn R)", tab$deltaW_bnR, function(x) sprintf("%.3f", x)),
  row("Running cost (m R)", tab$cost_mR, function(x) sprintf("%.1f", x)),
  row("Return (multiple of cost)", ratio, function(x) paste0(if (x < 10) sprintf("%.1f", x) else fmt(x), "$\\times$")),
  "\\bottomrule",
  "\\end{tabular}"
)
writeLines(tex, file.path(out_tables, "tab_calibration.tex"))

cat("Illustrative calibration (conservative / central / upper):\n\n")
print(tab, row.names = FALSE)
cat("\nN source:", N_source, "\n")
cat("Return over cost:  ", paste0(tab$return_x, "x", collapse = " / "), "\n")
