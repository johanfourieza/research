# ============================================================================
# 03_table2_creditors.R -- Table 2: the poor fund among the creditors of
# inventoried estates, 1673-1834
# ----------------------------------------------------------------------------
# Inputs: the round-3 probate verifier's files only (read only):
#   verification/round3_probate/r3p_share_ranges_final.csv        (Panel A)
#   verification/round3_probate/r3p_incidence_by_decade_period.csv (Panel B; verifier_filtered)
#   verification/round3_probate/r3p_instruments_by_class_block.csv (Panel C)
# Author's decision (19 Nov 2026): Wium's 1780 kustingbrief owed to the Cape
# Town church council (confirmed in the ledger; P3 sec. 2, row "Confirmed
# deaconry loan") counts as a deaconry claim, consistent with the 111 estates.
# It is a bond-like claim of 2,000 rd (interest stated), so it is added to the
# deaconry 1730-1789 denominators: bond-like >= 300 rd 16/24 -> 16/25 (64%);
# all claims 19/48 -> 19/49 (39%). It is not a schepenkennis, so numerators
# are unchanged.
# The decade incidence panel is moved to appendix Figure A3 (script 10).
# Output: exhibits/table2_creditors.tex; values/values_table2.csv
# ============================================================================

source(file.path("replication", "R", "00_setup.R"))

f_sh  <- file.path(PVER3, "r3p_share_ranges_final.csv")
f_inc <- file.path(PVER3, "r3p_incidence_by_decade_period.csv")
f_ins <- file.path(PVER3, "r3p_instruments_by_class_block.csv")
sh  <- rc(f_sh)
inc <- rc(f_inc) %>% filter(version == "verifier_filtered")
ins <- rc(f_ins)

regs <- c("to_1794", "1795_1805", "1806_1834")
rng <- function(g, lab) {
  sapply(regs, function(r) {
    x <- sh %>% filter(regime == r, group == g)
    if (!nrow(x)) return("--")
    out <- if (abs(x$max - x$min) < 0.05) fmt1(x$min) else if (x$max < 1) sprintf("%s--%s", fmt2(x$min), fmt2(x$max)) else sprintf("%s--%s", fmt1(x$min), fmt1(x$max))
    if (g == "banks" && r == "to_1794") out <- "under 0.5"   # P3 sec. 4 printable wording; range 0.26-0.30
    logv(paste0("T2.A.", g, ".", r), out, sprintf("%.3f-%.3f", x$min, x$max), "per cent of recorded liabilities (range)", r, f_sh, "min, max")
  })
}
incp <- function(cr) {
  sapply(regs, function(r) {
    x <- inc %>% filter(period == r, creditor == cr)
    out <- sprintf("%s (%d/%d)", pct1(x$share), x$owing, x$denominator)
    logv(paste0("T2.B.", cr, ".", r), out, x$share, "share of indebted inventories", r, f_inc, "owing, denominator, share", sprintf("CI %.1f-%.1f", 100 * x$lo, 100 * x$hi))
  })
}
ib <- function(g, b, s) ins %>% filter(group == g, block == b, sub == s)
sk <- function(g, b, s, add_den = 0, cell) {
  x <- ib(g, b, s); n <- x$schepenkennis; N <- x$claims + add_den
  ci <- cp_int(n, N)
  out <- sprintf("%d/%d = %s", n, N, pct0(n / N))
  logv(cell, out, n / N, "share of claims written as schepenkennis", b, f_ins, sprintf("schepenkennis, claims (group %s, sub '%s')", g, s),
       paste0(sprintf("Clopper-Pearson %.0f-%.0f", 100 * ci[1], 100 * ci[2]), if (add_den) "; denominator + 1 for Wium 1780 (author's decision)" else ""))
}
oc_reg <- function(b, cell) {
  x <- ib("orphan_chamber", b, "all"); k <- x$schepenkennis + x$weesmeesterkennis + x$kustingbrief
  out <- sprintf("%d/%d = %s", k, x$claims, pct0(k / x$claims))
  logv(cell, out, k / x$claims, "share of claims with any registered bond", b, f_ins, "schepenkennis + weesmeesterkennis + kustingbrief, claims (orphan_chamber, all)")
}

tex <- c(
  "\\begin{table}[htbp]", "\\centering",
  "\\caption*{Table 2. The poor fund among the creditors of inventoried estates, 1673--1834}",
  "\\label{tab:creditors}", "\\small",
  "\\begin{tabular}{@{}lccc@{}}", "\\toprule",
  " & To 1794 & 1795--1805 & 1806--1834 \\\\", "\\midrule",
  "\\multicolumn{4}{@{}l}{\\textit{A. Share of recorded liabilities, \\% (range across treatments)}} \\\\",
  row("Private lenders", rng("private")),
  row("Orphan Chamber", rng("orphan_chamber")),
  row("Deaconries", rng("deaconry")),
  row("\\quad of which Cape Town", rng("deaconry_cape_town")),
  row("Banks", rng("banks")),
  row("Company and government", rng("company_government")),
  row("Unclear creditor (share of total)", rng("unclear")),
  "\\midrule",
  "\\multicolumn{4}{@{}l}{\\textit{B. Indebted inventories owing each creditor, \\% (n/N)}} \\\\",
  row("Private lenders", incp("private")),
  row("Orphan Chamber", incp("orphan_chamber")),
  row("Deaconries", incp("deaconry")),
  "\\bottomrule", "\\end{tabular}",
  "", "\\vspace{0.6em}",
  "\\begin{tabular}{@{}lcc@{}}", "\\toprule",
  "\\multicolumn{3}{@{}l}{\\textit{C. Claims written as a schepenkennis, n/N = \\%}} \\\\",
  " & 1730--1789 & 1790--1807 \\\\", "\\midrule",
  row("Deaconry, bond-like claims of 300 rd or more",
      c(sk("deaconry", "1730-1789", "bond-like and >= 300 rd", 1, "T2.C.deaconry_bond300.1730-1789"),
        sk("deaconry", "1790-1807", "bond-like and >= 300 rd", 0, "T2.C.deaconry_bond300.1790-1807"))),
  row("\\quad all deaconry claims",
      c(sk("deaconry", "1730-1789", "all", 1, "T2.C.deaconry_all.1730-1789"),
        sk("deaconry", "1790-1807", "all", 0, "T2.C.deaconry_all.1790-1807"))),
  row("Private, bond-like claims of 300 rd or more",
      c(sk("private", "1730-1789", "bond-like and >= 300 rd", 0, "T2.C.private_bond300.1730-1789"),
        sk("private", "1790-1807", "bond-like and >= 300 rd", 0, "T2.C.private_bond300.1790-1807"))),
  row("Orphan Chamber, any registered bond", c(oc_reg("1730-1789", "T2.C.oc_registered.1730-1789"), oc_reg("1790-1807", "T2.C.oc_registered.1790-1807"))),
  "\\bottomrule", "\\end{tabular}",
  notes_block(paste0(
    "Liability sections of probate inventories (MOOC8), classified line by line. ",
    "Nominal rixdollars (probate guilders at 3 per rixdollar). Panel A excludes estate-internal items; the deaconry share rests on one inventory in 1795--1805 and three in 1806--1834. ",
    "Panel B: inventories with a priced debt to a named creditor. ",
    "Only 2--6 per cent of ledger borrowers have an inventory: the probates measure the fund's place among liabilities, not its lending. ",
    "Panel C: bond-like means an instrument named or interest recorded; Wium (1780), a kustingbrief owed to the Cape Town church council and confirmed in the ledger, counts as a deaconry claim. ",
    "A schepenkennis is a court-registered acknowledgment of debt. Absence of security wording is not evidence of unsecured lending."))
  , "\\end{table}")
writeLines(tex, file.path(EXH, "table2_creditors.tex"))
write_values("values_table2.csv")
message("Table 2 written.")
