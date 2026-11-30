# ============================================================================
# 09_tableA4_trace25.R -- appendix Table A4: where the missed interest went in
# the 25 accounts with the largest identified shortfall
# ----------------------------------------------------------------------------
# Inputs (read only):
#   verification/round4_collection/trace25_classified.csv   verifier hand-read
#     classification: class, identified_shortfall_rd, note (R4 sec. 1c)
#   output/data/v3/fund_shortfall_trace25_hand_reading_v3.csv   the pipeline's
#     copy of the same hand reading (consistency check only; NOT an independent
#     reproduction -- defect P4, fixed 2026-11-19; the file was renamed from
#     fund_shortfall_trace25_decomposition_v3.csv, which now holds the rebuild's
#     own charge-lot attribution with different categories)
#   output/data/v3/ledger_round4_trace25_recheck_v3.csv   rebuild per-account
#     recheck (lifetime charge, cash-interest bounds; check only)
# The 1812 doubtful debtor is one of the 25: he is not named and the residual
# amount is not printed (facts sheet L10; rounds 2 and 4 disagree on it).
# Output: exhibits/tableA4_trace25.tex; values/values_tableA4.csv
# ============================================================================

source(file.path("replication", "R", "00_setup.R"))

f_t <- file.path(VER4, "trace25_classified.csv")
f_d <- file.path(V3, "fund_shortfall_trace25_hand_reading_v3.csv")
f_r <- file.path(V3, "ledger_round4_trace25_recheck_v3.csv")
t <- rc(f_t) %>% arrange(desc(identified_shortfall_rd))
dcx <- rc(f_d)
stopifnot(nrow(t) == 25)

cls <- c(a = "paid later by the same debtor", b = "carried in the claim to a successor",
         c = "paid in the final settlement", d = "written off", e = "still owing in 1825")
tot <- sum(t$identified_shortfall_rd)
A <- t %>% group_by(class) %>% summarise(n = n(), rd = sum(identified_shortfall_rd), .groups = "drop") %>%
  mutate(share = rd / tot) %>% left_join(dcx %>% select(class = verifier_class, rb_share = share), by = "class")
stopifnot(all(abs(A$share - A$rb_share) < 0.001))
linesA <- sapply(seq_len(nrow(A)), function(i) {
  r <- A[i, ]
  logv(paste0("A4.class.", r$class), sprintf("%d / %s / %s", r$n, fmt0(r$rd), pct0(r$share)), sprintf("%d / %.1f / %.4f", r$n, r$rd, r$share),
       "accounts / rd / share of shortfall", "1719-1825", f_t, "class, identified_shortfall_rd", sprintf("pipeline copy of hand reading %.4f (%s); not an independent reproduction", r$rb_share, rel(f_d)))
  sprintf("(%s) %s & %d & %s & %s \\\\", r$class, cls[[r$class]], r$n, fmt0(r$rd), pct0(r$share))
})
logv("A4.total", fmt0(tot), tot, "rd", "1719-1825", f_t, "identified_shortfall_rd (sum)")
logv("A4.paid_or_passed", pct0(sum(A$share[A$class %in% c("a", "b", "c")])), sum(A$share[A$class %in% c("a", "b", "c")]), "share of shortfall in classes a-c", "1719-1825", f_t, "class")

clean <- function(s) {
  s <- gsub("~", "about ", s); s <- gsub("&", "and", s); s <- gsub("_", " ", s)
  s <- gsub("%", "\\\\%", s); s
}
hide <- t$name == "Johannes Joachim Theron"
stopifnot(sum(hide) == 1)
t <- t %>% mutate(
  name_p = ifelse(hide, "(not named)", name),
  note_p = ifelse(hide, "residual carried interest-free 1791--1811, moved to a doubtful-debt account in 1812, later recovered", clean(note))) %>%
  # Haupt's peak of unpaid interest (facts T13; peak column of the hand-read file) is cited in the text
  mutate(note_p = ifelse(name == "Dani\u00ebl Petrus Haupt", sub("catch-ups; ", "catch-ups; unpaid interest peaked at about 2,176 rd; ", note_p, fixed = TRUE), note_p))
linesB <- sapply(seq_len(nrow(t)), function(i) {
  r <- t[i, ]
  logv(paste0("A4.account.", i), sprintf("%s / %s", fmt0(r$identified_shortfall_rd), r$class), r$identified_shortfall_rd,
       "rd identified shortfall / class", sprintf("%d-%d", r$first, r$last), f_t, "identified_shortfall_rd, class", r$spell_id)
  sprintf("%s & %d--%d & %s & %s & %s \\\\", clean(r$name_p), r$first, r$last, fmt0(r$identified_shortfall_rd), r$class, r$note_p)
})

tex <- c(
  "\\begin{table}[htbp]", "\\centering",
  "\\caption*{Table A4. Where the missed interest went: the 25 accounts with the largest shortfalls, 1719--1825}",
  "\\label{tab:trace25}", "\\scriptsize",
  "\\begin{tabular}{@{}lrrr@{}}", "\\toprule",
  "\\textit{A. By outcome} & Accounts & Rixdollars & \\% of shortfall \\\\", "\\midrule",
  linesA, "\\midrule", sprintf("Total & 25 & %s & 100 \\\\", fmt0(tot)), "\\bottomrule", "\\end{tabular}",
  notes_block(paste0(
    "The 25 debtor spells with the largest cumulative identified shortfall (interest charged minus interest identified as paid), read in the raw ledger by the round-4 verifier ",
    "(\\texttt{trace25\\_classified.csv}); the classes are hand readings, not an output of the rebuilt ledger. Shortfall is weighted by rixdollars. ",
    "Unpaid interest was added to the balance: closing equals opening plus charge minus cash in 98 per cent of account-years (round-4 verification). ",
    "Class (a): paid in later years, often in years whose receipts mix interest and principal; (b): the unpaid interest stayed in the claim that passed to a successor, ",
    "which shows the claim survived, not that the successor paid it (Steijdler and Smal are cases where payment is observed); ",
    "(c): paid in the lump sum that closed the account; (d): booked as a write-off (Table A3); (e): still in the balance in 1825. ",
    "Rixdollars: guilders at 3 per rixdollar before 1744, 2.4 from 1744. One debtor is not named. Panel B (the 25 accounts) follows."))
  , "\\end{table}", "",
  "\\begin{table}[htbp]", "\\centering",
  "\\caption*{Table A4 (continued). B. The 25 accounts, largest shortfall first}", "\\scriptsize", "\\setlength{\\tabcolsep}{3pt}", "\\renewcommand{\\arraystretch}{0.92}",
  "\\begin{tabular}{@{}>{\\raggedright\\arraybackslash}p{0.17\\textwidth}lrc>{\\raggedright\\arraybackslash}p{0.42\\textwidth}@{}}", "\\toprule",
  "Debtor & Years & Shortfall (rd) & Class & What the ledger shows \\\\", "\\midrule",
  linesB, "\\bottomrule", "\\end{tabular}", "\\end{table}")
writeLines(tex, file.path(EXH, "tableA4_trace25.tex"))
write_values("values_tableA4.csv")
message("Table A4 written.")
