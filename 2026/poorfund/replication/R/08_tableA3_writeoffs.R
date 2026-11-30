# ============================================================================
# 08_tableA3_writeoffs.R -- appendix Table A3: the sixteen booked write-offs
# ----------------------------------------------------------------------------
# Input (rebuilt, read only): output/data/v3/fund_writeoffs_v3.csv, rows with
#   count_in_loss_total == TRUE (16 positive entries, one recovery in 1740 and
#   the 1770 Mulder recovery). Amounts: amount_checked_rixdollars,
#   recovered_checked_rixdollars; wording: raw_text / note; source: source_row_id.
# Cross-check: verification/round4_collection/COLLECTION_VERIFICATION.md sec. 4
#   (15 entries confirmed row by row, 3,645.71 rd; the 16th, Debits's 1758
#   interest write-off of 55.33 rd, found by the verifier, sec. 4(c)).
# The English gloss column is the exhibit builder's reading of the quoted text.
# No write-off concerns the 1812 doubtful debtor, who is not named anywhere.
# Output: exhibits/tableA3_writeoffs.tex; values/values_tableA3.csv
# ============================================================================

source(file.path("replication", "R", "00_setup.R"))

f_wo <- file.path(V3, "fund_writeoffs_v3.csv")
w <- rc(f_wo) %>% filter(count_in_loss_total) %>% arrange(year)
stopifnot(sum(w$amount_checked_rixdollars > 0) == 16)

gloss <- c(
  "kas_doc_0043:1:127" = "balance written off to profit and loss",
  "kas_doc_0063:1:277" = "balance written off; 11 rd recovered in 1740",
  "kas_doc_0066:1:148" = "balance written off to profit and loss",
  "kas_doc_0066:1:218" = "balance written off after six years' arrears",
  "kas_doc_0068:1:110" = "balance written off (profit and loss side)",
  "kas_doc_0069:1:256" = "balance written off after long arrears",
  "kas_doc_0069:1:328" = "balance written off to profit and loss",
  "kas_doc_0080:1:241" = "arrears split off in 1755, written off",
  "kas_doc_0081:1:189" = "balance written off to profit and loss",
  "kas_doc_0081:1:283" = "balance written off to profit and loss",
  "kas_doc_0082:1:115" = "interest written off through the interest account",
  "kas_doc_0082:1:255" = "balance written off; rest of claim passed to Roos",
  "kas_doc_0087:1:146" = "balance written off to profit and loss",
  "kas_doc_0115:1:33"  = "balance written off after long arrears",
  "kas_doc_0088:1:729" = "written off end-1768; 228 rd recovered 1770",
  "kas_doc_0088:1:733" = "arrears written off when the capital was repaid"
)
debtor <- function(r) {
  if (r$source_row_id == "kas_doc_0082:1:115") return("Jan Hendrik Debits")
  if (r$source_row_id == "kas_doc_0068:1:110") return("widow of Jan Heijns")
  if (r$source_row_id == "kas_doc_0088:1:729") return("Diederik Mulder (estate)")
  r$raw_name
}
quote_txt <- function(r) {
  q <- r$printed_quote
  if (r$source_row_id == "kas_doc_0088:1:729") q <- "... afgeschreven ... volgens Vonnisse van preferentie"
  if (r$source_row_id == "kas_doc_0088:1:733") q <- "drie jaar agterstallige intrest dat by afbetaling zijner schuld te kort is geschooten"
  q
}
tex_esc <- function(s) { s <- gsub("&", "\\\\&", s); s <- gsub("_", "\\\\_", s); s <- gsub("ƒ", "\\\\textit{f}", s); gsub("ʼ", "'", s) }

pos <- w %>% filter(amount_checked_rixdollars > 0)
rec1740 <- w %>% filter(amount_checked_rixdollars < 0)
lines <- character(0)
for (i in seq_len(nrow(pos))) {
  r <- pos[i, ]
  recov <- coalesce(r$recovered_checked_rixdollars, 0)
  if (r$source_row_id == "kas_doc_0063:1:277") recov <- -sum(rec1740$amount_checked_rixdollars)
  net <- r$amount_checked_rixdollars - recov
  nm <- debtor(r)
  logv(sprintf("A3.%d.%s", r$year, nm), sprintf("%s / %s / %s", fmt1(r$amount_checked_rixdollars), ifelse(recov > 0, fmt1(recov), "--"), fmt1(net)),
       sprintf("%.4f / %.4f / %.4f", r$amount_checked_rixdollars, recov, net), "rd: written off / recovered / net", r$year, f_wo,
       "amount_checked_rixdollars; recovered_checked_rixdollars (or the 1740 negative entry); source_row_id",
       paste(r$source_row_id, r$amount_raw))
  lines <- c(lines, sprintf("%d & %s & %s & %s & %s & %s & \\textit{%s}; %s \\\\",
                            r$year, tex_esc(nm), tex_esc(r$amount_raw), fmt1(r$amount_checked_rixdollars),
                            ifelse(recov > 0, fmt1(recov), "--"), fmt1(net), tex_esc(quote_txt(r)), gloss[[r$source_row_id]]))
}
tot_g <- sum(pos$amount_checked_rixdollars); tot_r <- sum(pos$recovered_checked_rixdollars, na.rm = TRUE) - sum(rec1740$amount_checked_rixdollars)
tot_n <- tot_g - tot_r
stopifnot(abs(tot_n - 3701.0417) < 0.01)
logv("A3.total", sprintf("%s / %s / %s", fmt1(tot_g), fmt1(tot_r), fmt1(tot_n)), sprintf("%.4f / %.4f / %.4f", tot_g, tot_r, tot_n), "rd", "1714-1812", f_wo, "sums of the above", "16 entries, 15 debtors")
in1719 <- pos %>% filter(year >= 1719)
logv("A3.total_1719_1825", fmt0(tot_n - (pos$amount_checked_rixdollars[pos$year < 1719])), tot_n - sum(pos$amount_checked_rixdollars[pos$year < 1719]), "rd net", "1719-1825", f_wo, "net excluding Burgert 1714", "basis of the loss rates in Table 1")

tex <- c(
  "\\begin{table}[htbp]", "\\centering",
  "\\caption*{Table A3. The sixteen booked write-offs, 1714--1812}",
  "\\label{tab:writeoffs}", "\\scriptsize", "\\setlength{\\tabcolsep}{3pt}",
  "\\begin{tabular}{@{}l>{\\raggedright\\arraybackslash}p{0.14\\textwidth}rrrr>{\\raggedright\\arraybackslash}p{0.31\\textwidth}@{}}", "\\toprule",
  " & & Ledger & \\multicolumn{3}{c}{Rixdollars} & \\\\", "\\cmidrule(lr){4-6}",
  "Year & Debtor & guilders & written off & recovered & net & What the entry says \\\\", "\\midrule",
  lines, "\\midrule",
  sprintf("Total & 15 debtors & & %s & %s & %s & \\\\", fmt1(tot_g), fmt1(tot_r), fmt1(tot_n)),
  "\\bottomrule", "\\end{tabular}",
  notes_block(paste0(
    "Every debtor balance or interest posted to profit and loss (\\textit{Winst en Verlies}) in the surviving ledgers and the 1770 journal ",
    "(\\texttt{fund\\_writeoffs\\_v3.csv}; source rows kas\\_doc document:table:row). Fifteen entries confirmed row by row in the round-4 verification; ",
    "the sixteenth, Debits's 1758 interest, was found there. Guilders are pre-1744 guilders before 1744 (3 per rixdollar) and post-1744 guilders from 1744 (2.4 per rixdollar). ",
    "Mulder and Wigt are entries in the 1770 journal; both recoveries came under preference judgments of the Council of Justice on insolvent estates. ",
    sprintf("Net of Burgert (1714), the total for 1719--1825 is %s rixdollars, the basis of the loss rates in Table 1. ", fmt0(tot_n - sum(pos$amount_checked_rixdollars[pos$year < 1719]))),
    "After 1801 the profit and loss account is aggregated, so write-offs are a lower bound on recognised loss. ",
    "Table A8, Panel D, lists the debts behind Table 1's upper bound on loss and the arrears carried interest-free."))
  , "\\end{table}")
tex <- sub("^\\\\footnotesize\\\\textit\\{Notes:\\}", "\\\\scriptsize\\\\textit{Notes:}", tex)   # 20 Nov 2026: one-page fit after the added pointer
writeLines(tex, file.path(EXH, "tableA3_writeoffs.tex"))
write_values("values_tableA3.csv")
message("Table A3 written.")
