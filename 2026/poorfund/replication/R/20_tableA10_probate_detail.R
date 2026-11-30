# ============================================================================
# 20_tableA10_probate_detail.R -- appendix Table A10: the deaconry in the
# probate inventories: who was owed, coverage, security wording and arrears
# at death (facts Q1, Q9, Q15, A13, A14)
# ----------------------------------------------------------------------------
# Numbers moved out of Section VII in the 20 November thinning pass that
# Table 2 (main text, near its word cap) does not print.
# Inputs (read only; not touched by the ledger rebuild):
#   output/data/v3/verification/round3_probate/r3p_deaconry_estates_by_congregation.csv,
#     r3p_deaconry_estates_final.csv (Q1)
#   output/data/v3/probate_ledger_coverage_v3.csv, probate_liability_coverage_v3.csv (Q9)
#   output/data/v3/verification/round3_probate/r3p_instruments_by_class_block.csv (Q15)
#   output/data/v3/verification/round3_probate/r3p_interest_owing_by_class.csv (A14)
#   output/data/v3/verification/round3_probate/r3p_arrears_durations.csv (A13)
# Outputs: exhibits/tableA10_probate_detail.tex; values/values_tableA10.csv
# ============================================================================

source(file.path("replication", "R", "00_setup.R"))

PV <- PVER3
f_cong <- file.path(PV, "r3p_deaconry_estates_by_congregation.csv")
f_fin  <- file.path(RESULTS, "confirmed_estate_counts.csv")
f_cov  <- file.path(V3, "probate_ledger_coverage_v3.csv")
f_lia  <- file.path(V3, "probate_liability_coverage_v3.csv")
f_ins  <- file.path(PV, "r3p_instruments_by_class_block.csv")
f_own  <- file.path(PV, "r3p_interest_owing_by_class.csv")
f_dur  <- file.path(PV, "r3p_arrears_durations.csv")

# ---- Q1 ------------------------------------------------------------------------
cg <- rc(f_cong); fin <- rc(f_fin)
stopifnot(sum(cg$estates) == 115, fin$estates[fin$period == "all"] == 111)
n1760 <- fin$estates[fin$period == "before_1760"]; stopifnot(n1760 == 88)
lab_c <- c(cape_town = "Cape Town", drakenstein = "Drakenstein", stellenbosch = "Stellenbosch", unassigned = "Not named")
cA <- sapply(names(lab_c), function(k) {
  r <- cg %>% filter(congregation == k)
  logv(paste0("A10.A.", k), sprintf("%d (%d)", r$estates, r$last_year), r$estates, "inventories (last year)", "1673-1822", f_cong, "estates, last_year", "facts Q1")
})
logv("A10.A.total", "111; 88 before 1760", 111, "inventories", "1673-1822", f_fin, "rows; year < 1760", "facts Q1")

# ---- Q9 -------------------------------------------------------------------------
cov <- rc(f_cov)
stopifnot(all(abs(rnd(cov$percent_matched, 1) - c(5.6, 4.0, 2.1, 5.4)) < 1e-6))
cB <- sapply(seq_len(nrow(cov)), function(i) logv(paste0("A10.B.coverage.", cov$period[i]), sprintf("%s (%d of %d)", fmt1(cov$percent_matched[i]), cov$matched_inventories[i], cov$accounts[i]),
                                                 cov$percent_matched[i], "per cent of ledger borrowers with a MOOC8 inventory", cov$period[i], f_cov, "percent_matched", "facts Q9"))
lia <- rc(f_lia) %>% mutate(d = as.numeric(substr(decade, 1, 4)), s = with_liabilities_section / inventories) %>% filter(d >= 1720)
lr <- range(lia$s)
logv("A10.B.liabilities_section", sprintf("%s--%s", pct0(lr[1]), pct0(lr[2])), sprintf("%.4f / %.4f", lr[1], lr[2]), "per cent of inventories with a liabilities section, range over decades",
     "1720s-1830s", f_lia, "with_liabilities_section / inventories",
     "facts Q9 had 53-71 (P3 sec. 8); the file gives 56-71 (1720s-1830s), 58-71 to the 1820s; printed from the file")

# ---- Q15, A14 ------------------------------------------------------------------------
ins <- rc(f_ins)
sec <- function(g, s) ins %>% filter(group == g, block == "1730-1789", sub == s)
d_all <- sec("deaconry", "all"); p300 <- sec("private", ">= 300 rd")
stopifnot(d_all$claims == 48, d_all$security == 0, p300$claims == 528, p300$security == 33)
c_sec <- c(logv("A10.C.security.deaconry", sprintf("0 of %d", d_all$claims), 0, "claims naming property as security", "1730-1789", f_ins, "security (deaconry, all)", "facts Q15"),
           logv("A10.C.security.private300", sprintf("%s (%d of %d)", pct0(p300$security / p300$claims), p300$security, p300$claims), p300$security / p300$claims,
                "per cent of private claims >= 300 rd naming security", "1730-1789", f_ins, "security (private, >= 300 rd)", "facts Q15: 6%"),
           "--")
own <- rc(f_own)
ow <- function(s) own %>% filter(set == s)
sets <- c("deaconry, all claims", "private bonds >= 300 rd", "Orphan Chamber, formal instrument named")
stopifnot(ow(sets[1])$interest_owing == 48, ow(sets[2])$interest_owing == 271, ow(sets[3])$interest_owing == 55)
c_own <- sapply(sets, function(s) { r <- ow(s)
  logv(paste0("A10.C.interest_owing.", s), sprintf("%s (%d of %d)", pct0(r$share_owing), r$interest_owing, r$claims), r$share_owing, "per cent of claims with interest owing at death",
       "1673-1834", f_own, "share_owing", sprintf("95%% interval %s-%s; facts A14", pct0(r$lo), pct0(r$hi))) })
c_ownlo <- sapply(sets, function(s) { r <- ow(s); sprintf("(%s--%s)", pct0(r$lo), pct0(r$hi)) })

# ---- A13 --------------------------------------------------------------------------------
du <- rc(f_dur) %>% filter(series == "stated_date_or_separately_priced_interest")
stopifnot(du$estates == 34, du$median == 12, du$q25 == 8, du$q75 == 16, du$max == 54)
logv("A10.D.arrears_months", "34; 12 (8--16); 54", du$median, "estates; median months (IQR); maximum", "1673-1822", f_dur, "stated_date_or_separately_priced_interest", "facts A13; maximum Van Straalen 1696")

span <- function(x) paste0("\\multicolumn{3}{c}{", x, "}")
tex <- c(
  "\\begin{table}[htbp]", "\\centering",
  "\\caption*{Table A10. The deaconries in the probate inventories, 1673--1834: detail behind Table 2}",
  "\\label{tab:probate-detail}", "\\small", "\\setlength{\\tabcolsep}{4pt}",
  "\\begin{tabular}{@{}>{\\raggedright\\arraybackslash}p{0.40\\textwidth}ccc@{}}", "\\toprule",
  " & Deaconry & Private & Orphan Chamber \\\\", "\\midrule",
  "\\multicolumn{4}{@{}l}{\\textit{A. Inventories recording a deaconry debt, by deaconry owed (last year)}} \\\\",
  row("Cape Town", span(cA[["cape_town"]])), row("Drakenstein", span(cA[["drakenstein"]])),
  row("Stellenbosch", span(cA[["stellenbosch"]])), row("Not named", span(cA[["unassigned"]])),
  row("All (before 1760)", span(sprintf("111 (%d)", n1760))),
  "\\midrule",
  "\\multicolumn{4}{@{}l}{\\textit{B. Coverage: ledger borrowers with an inventory, \\% (n of accounts)}} \\\\",
  row("Accounts ending 1700--1744", span(cB[1])), row("\\quad 1745--1794", span(cB[2])),
  row("\\quad 1795--1807", span(cB[3])), row("\\quad 1808--1829", span(cB[4])),
  row("Inventories with a liabilities section, \\% (range by decade, 1720s--1830s)", span(sprintf("%s--%s", pct0(lr[1]), pct0(lr[2])))),
  "\\midrule",
  "\\multicolumn{4}{@{}l}{\\textit{C. Claims at death}} \\\\",
  row("Naming property as security, 1730--1789", c_sec),
  row("Interest owing at death, \\%", unname(c_own)),
  row("\\quad 95 per cent interval", unname(c_ownlo)),
  "\\midrule",
  "\\multicolumn{4}{@{}l}{\\textit{D. Arrears at death on deaconry debts}} \\\\",
  row("Estates with a stated duration", c("34", "", "")),
  row("\\quad months overdue: median (interquartile range); maximum", c("12 (8--16); 54", "", "")),
  "\\bottomrule", "\\end{tabular}",
  notes_block(paste0(
    "Probate inventories (MOOC8) and surviving Stellenbosch copies, read in the independent probate verification (round 3). ",
    "Panel A: confirmed deaconry debts; four estates owed two deaconries, so the rows sum to more than 111; two probable Drakenstein church loans are excluded. ",
    "Panel B: ledger borrowers matched to an inventory by name, a lower bound. ",
    "Panel C: private claims of 300 rixdollars or more; for interest owing, private bonds of 300 rixdollars or more and Orphan Chamber claims with a named instrument, so that like is compared with like. ",
    "Security wording is rare for every lender; its absence is not evidence of unsecured lending. ",
    "Panel D: the longest, 54 months, is Van Straalen's in 1696, on a debt of f700."))
  , "\\end{table}")
writeLines(tex, file.path(EXH, "tableA10_probate_detail.tex"))
write_values("values_tableA10.csv")
message("Table A10 written.")
