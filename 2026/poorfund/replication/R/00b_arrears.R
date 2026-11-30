# ============================================================================
# 00b_arrears.R -- the verified arrears measure on the final rebuilt panel,
# shared by Figure 2 (15_figure2_lifelines.R) and Figure 3
# (16_figure3_arrears_clearing.R). Sourced after 00_setup.R; not run alone
# (the README loop skips it: its name does not match [0-9][0-9]_*.R).
# ----------------------------------------------------------------------------
# Definition: the round-3 verifier's "missed a whole year's interest"
# (output/data/v3/verification/round3/11_arrears_series.py, ported line for
# line; validated by hand on every account of 1722, 1775 and 1810; facts A1).
#   assessable  = interest charged > 0, checked opening balance > 0, not an
#                 institutional debtor (country deaconries, church, Company,
#                 burgher councillors ...), and not an account closed by
#                 transfer with no cash;
#   missed      = assessable, no cash receipt at all in the year (credit lines
#                 classed interest_paid, mixed_repayment, unallocated_receipt,
#                 principal_repaid, amount_only or unclassified sum < f0.5),
#                 and nothing transferred out.
# Runs (episodes): consecutive missed years within one debtor spell, in
# adjacent calendar years (a ledger gap or a non-missed year ends a run)
# (round3/12_arrears_runs.py). What followed each run follows
# round3/13_long_runs_outcomes.py, with one addition for the survival curve:
# a run whose next observed year lies beyond a ledger gap is censored at the
# gap (the verifier's script read the first year after the gap).
# Charges before 1719 are misparsed (round 2), so nothing before 1719 is used.
# Inputs (read only): output/data/v3/debtor_account_years_v3.csv,
#                     output/data/v3/debtor_spells_v3.csv
# ============================================================================

suppressPackageStartupMessages(library(jsonlite))

f_ay <- file.path(V3, "debtor_account_years_v3.csv")
f_sp <- file.path(V3, "debtor_spells_v3.csv")

RECEIPT_CATS <- c("interest_paid", "mixed_repayment", "unallocated_receipt",
                  "principal_repaid", "amount_only", "unclassified")

cash_receipts <- function(js) {
  L <- tryCatch(fromJSON(js, simplifyVector = FALSE), error = function(e) NULL)
  if (is.null(L)) return(NA_real_)
  s <- 0
  for (x in L) if (identical(x$side, "credit") && !is.null(x$category) &&
                   x$category %in% RECEIPT_CATS && !is.null(x$amount)) s <- s + as.numeric(x$amount)
  s
}

build_arrears <- function() {
  ay <- rc(f_ay, col_select = c(year, account_id, spell_id, raw_debtor_name, institutional_debtor,
                                interest_charged, opening_balance_checked, transferred_out,
                                posting_codes_json, missed_whole_year_flag))
  ay$receipts <- vapply(ay$posting_codes_json, cash_receipts, numeric(1), USE.NAMES = FALSE)
  ay <- ay %>% select(-posting_codes_json) %>%
    mutate(charge = coalesce(interest_charged, 0), tout = coalesce(transferred_out, 0),
           rec = coalesce(receipts, 0),
           ass = charge > 0 & coalesce(opening_balance_checked, 0) > 0 & !institutional_debtor,
           missed = ass & rec < 0.5 & tout < 0.5,
           assessable = ass & !(rec < 0.5 & tout >= 0.5)) %>%
    arrange(spell_id, year)

  sp <- rc(f_sp)

  # runs of consecutive missed years within a spell (adjacent calendar years)
  runs <- ay %>% group_by(spell_id) %>%
    mutate(contig = !is.na(lag(year)) & year == lag(year) + 1,
           brk = !(missed & lag(missed, default = FALSE) & contig), rid = cumsum(brk)) %>%
    filter(missed) %>% group_by(spell_id, rid) %>%
    summarise(start_year = min(year), end_year = max(year), run_length = n(),
              charges = paste(sort(unique(charge)), collapse = ";"),
              const_charge = n_distinct(charge) == 1, .groups = "drop") %>% select(-rid)

  # what followed: the first later account-year of the same spell
  nxt <- ay %>% select(spell_id, year, charge, rec, tout, assessable, missed)
  runs <- runs %>% left_join(sp %>% select(spell_id, raw_names, first_year, last_year, exit_mode), by = "spell_id")
  follow <- runs %>% select(spell_id, end_year) %>% inner_join(nxt, by = "spell_id", relationship = "many-to-many") %>%
    filter(year > end_year) %>% group_by(spell_id, end_year) %>% slice_min(year, n = 1) %>% ungroup() %>%
    rename(next_year = year, next_charge = charge, next_rec = rec, next_tout = tout)
  runs <- runs %>% left_join(follow %>% select(spell_id, end_year, next_year, next_charge, next_rec, next_tout),
                             by = c("spell_id", "end_year")) %>%
    mutate(
      # round-3 immediate outcome (13_long_runs_outcomes.py), reading the next observed year even across a gap
      r3_outcome = case_when(
        is.na(next_year) & exit_mode == "censored (end of data)" ~ "still open at end of data (1825)",
        is.na(next_year) & exit_mode == "censored (gap)" ~ "still open when ledger gap begins",
        is.na(next_year) ~ paste0("spell ends at run end: ", exit_mode),
        next_tout > 0 ~ "transferred in the next year",
        next_rec >= 1.5 * next_charge & next_rec > 0 ~ "lump catch-up payment next year",
        next_rec > 0 ~ "resumed paying (one year or less) next year",
        TRUE ~ "next year not assessable / no receipt"),
      gap_follows = !is.na(next_year) & next_year > end_year + 1,
      # the survival ending: payment counts only in the adjacent year; a gap censors
      ending = case_when(
        end_year == 1825 ~ "still open in 1825",
        is.na(next_year) & exit_mode == "censored (end of data)" ~ "still open in 1825",
        is.na(next_year) & exit_mode == "censored (gap)" ~ "ledger gap follows",
        is.na(next_year) & exit_mode == "written off" ~ "written off",
        is.na(next_year) & str_detect(exit_mode, "taken over") ~ "debt taken over",
        is.na(next_year) ~ paste0("debt left the books: ", exit_mode),
        gap_follows ~ "ledger gap follows",
        next_tout > 0 ~ "debt taken over",
        next_rec >= 1.5 * next_charge & next_rec > 0 ~ "lump payment",
        next_rec > 0 ~ "payment resumed",
        TRUE ~ "no receipt; interest stopped or not assessable"),
      cleared = ending %in% c("lump payment", "payment resumed"),
      period = period3(start_year))
  list(ay = ay, runs = runs, sp = sp)
}

