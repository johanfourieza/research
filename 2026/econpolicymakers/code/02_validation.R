# ============================================================================
# Economics for policymakers (Fourie & Welker 2026)
# 02_validation.R -- blind-panel validation analysis (protocol.md §5 as amended;
# five 12-item pools A-E with a repeated-control anchor chain; 25 raters).
#
# Reads:  survey/responses/set_[A-E].csv         (Google Forms exports, one per pool)
#         survey/expanded_flags_for_rating.csv   (placement -> logical flag_id, source, policy, method)
#         data/raw/policies/source_manifest.csv  (economic visibility, sector)
#         data/ratings/controls.json             (expected control ratings)
# Writes: data/analysis/ratings_long.csv, ratings_wide.csv, raters.csv, freetext_coding.csv
#         output/tables/tab_validation_headline.{tex,csv}, tab_validation_by_method.{tex,csv},
#                       tab_validation_by_policy.{tex,csv}, tab_controls.{tex,csv},
#                       tab_validation_quality.{tex,csv}, val_summary.txt, val_params.csv
#         output/figures/fig3_validity_by_source, fig4_validity_by_policy, fig5_recall,
#                        figA2_rating_forms (each .pdf and .png)
#         output/tables/fig_counts_validation.tex (macros for paper/figures/fig2_study_flow.tex)
#
# Estimands (pre-specified): flag-level precision = mean over flags of the share of
# raters judging the flag "Valid" (conservative: Not supported / Outside scope /
# Can't judge all count against). delta_A for AI flags; delta_H for the four human
# flags (descriptive only); control accept-rates. Uncertainty: rater-cluster bootstrap
# (seed 37197, 2,000 draws). Primary sample: all raters passing the comprehension
# screen (25). Sensitivity: drop raters answering "Can't judge" to >= 10 of 12 items.
#
# Run:  "/c/Program Files/R/R-4.5.2/bin/Rscript.exe" 02_validation.R
# ============================================================================

suppressPackageStartupMessages({
  library(readr); library(dplyr); library(tidyr); library(stringr); library(purrr)
  library(ggplot2); library(jsonlite); library(kableExtra); library(fixest); library(irr)
})

args <- commandArgs(trailingOnly = FALSE)
sp <- sub("--file=", "", args[grepl("--file=", args)])
code_dir <- if (length(sp)) dirname(normalizePath(sp[1], winslash = "/")) else getwd()
source(file.path(code_dir, "leap_theme.R"))
root <- resolve_submission_root(); setwd(root)
for (d in c("data/analysis", "output/tables", "output/figures")) dir.create(d, showWarnings = FALSE, recursive = TRUE)

set.seed(37197)
N_BOOT <- 2000
COMPREHENSION_CORRECT <- "economic reasoning is correct and it is a fair economic-review point"
DISENGAGED_THRESHOLD <- 10   # >= this many "Can't judge" out of 12 items

# --- admin map -----------------------------------------------------------------
manifest <- read_csv("data/raw/policies/source_manifest.csv", show_col_types = FALSE) %>%
  select(policy_id, sector, economic_visibility, title, role)
adm <- read_csv("survey/expanded_flags_for_rating.csv", show_col_types = FALSE) %>%
  transmute(item_id, flag_id, block, policy_id = policy_id_admin, source = source_admin,
            method = method_admin, control_id = if_else(str_detect(source, "control"), source_flag_admin, NA_character_),
            source_flag = source_flag_admin, concern = concern_display) %>%
  left_join(manifest, by = "policy_id") %>%
  mutate(economic_visibility = case_when(source == "human" ~ "not_obvious", TRUE ~ economic_visibility))
flag_map <- adm %>% distinct(flag_id, .keep_all = TRUE) %>% select(-item_id, -block)
stopifnot(n_distinct(adm$flag_id) == 56)

# --- read the five pools ----------------------------------------------------------
resp_files <- list.files("survey/responses", pattern = "^set_[A-E]\\.csv$", full.names = TRUE)
stopifnot(length(resp_files) == 5)

parse_pool <- function(path) {
  set <- str_match(basename(path), "set_([A-E])")[, 2]
  resp <- read_csv(path, show_col_types = FALSE, name_repair = "minimal", col_types = cols(.default = "c"))
  if (nrow(resp) == 0) return(NULL)
  resp$rater_id <- sprintf("%s%d", set, seq_len(nrow(resp)))
  resp$set <- set
  nm <- names(resp)
  field_col <- nm[str_detect(nm, regex("primary field", ignore_case = TRUE))][1]
  field2_col <- nm[str_detect(nm, regex("secondary field", ignore_case = TRUE))][1]
  comp_col <- nm[str_detect(nm, regex("when should a concern be rated Valid", ignore_case = TRUE))][1]
  miss_col <- nm[str_detect(nm, regex("^What is missing", ignore_case = TRUE))][1]
  purp_col <- nm[str_detect(nm, regex("trying to find out", ignore_case = TRUE))][1]
  ts_col <- nm[str_detect(nm, regex("^Timestamp", ignore_case = TRUE))][1]
  raters <- tibble(rater_id = resp$rater_id, set = set, timestamp = resp[[ts_col]],
                   field_raw = resp[[field_col]], field2_raw = resp[[field2_col]],
                   comp_pass = str_detect(str_to_lower(resp[[comp_col]]), fixed(str_to_lower(COMPREHENSION_CORRECT))),
                   missing_text = resp[[miss_col]], purpose_text = resp[[purp_col]])
  rate_cols <- nm[str_detect(nm, "^EF\\d+\\s*\\([1-6]\\)")]
  long <- resp %>% select(rater_id, set, all_of(rate_cols)) %>%
    pivot_longer(all_of(rate_cols), names_to = "col", values_to = "answer") %>%
    mutate(flag_id = str_extract(col, "^EF\\d+"),
           item = as.integer(str_match(col, "\\((\\d)\\)")[, 2]),
           dimension = c("validity", "confidence", "mechanism", "importance", "method_req", "comment")[item]) %>%
    select(rater_id, set, flag_id, dimension, answer)
  list(raters = raters, long = long)
}
pools <- map(resp_files, parse_pool)
raters <- bind_rows(map(pools, "raters"))
long_all <- bind_rows(map(pools, "long"))

# --- rater fields (cleaned to a small set of categories) --------------------------
clean_field <- function(x) {
  x <- str_to_lower(str_trim(x))
  case_when(
    str_detect(x, "development") ~ "Development",
    str_detect(x, "history|institution") ~ "Economic history and institutions",
    str_detect(x, "macro") ~ "Macroeconomics",
    str_detect(x, "labour|labor") ~ "Labour",
    str_detect(x, "agricultur") ~ "Agricultural",
    str_detect(x, "public") ~ "Public economics",
    str_detect(x, "health") ~ "Health",
    str_detect(x, "econometric") ~ "Econometrics",
    str_detect(x, "environment") ~ "Environmental",
    str_detect(x, "applied micro|microeconom") ~ "Applied microeconomics",
    str_detect(x, "financ") ~ "Financial",
    str_detect(x, "trade|international") ~ "International",
    TRUE ~ str_to_sentence(x))
}
raters <- raters %>% mutate(field = clean_field(field_raw), field2 = clean_field(field2_raw))

# --- wide: one row per rater x flag ------------------------------------------------
wide <- long_all %>% filter(dimension != "comment") %>%
  pivot_wider(names_from = dimension, values_from = answer) %>%
  filter(!is.na(validity), validity != "") %>%
  left_join(flag_map, by = "flag_id") %>%
  left_join(raters %>% select(rater_id, field, comp_pass), by = "rater_id") %>%
  mutate(
    valid_bin  = as.integer(validity == "Valid"),
    cant_bin   = as.integer(validity == "Can't judge"),
    scope_bin  = as.integer(validity == "Outside scope"),
    notsup_bin = as.integer(validity == "Not supported"),
    mech_ok    = case_when(mechanism == "Yes" ~ 1, mechanism == "Partly" ~ 0.5, mechanism == "No" ~ 0, TRUE ~ NA_real_),
    mech_yes   = as.integer(mechanism == "Yes"),
    imp_weight = case_when(importance == "Should address" ~ 1, importance == "Minor" ~ 0.5,
                           importance == "Not worth addressing" ~ 0, TRUE ~ NA_real_),
    should_bin = as.integer(importance == "Should address"),
    method_bin = as.integer(method_req == "Yes"),
    conf_num   = case_when(confidence == "High" ~ 3, confidence == "Moderate" ~ 2, confidence == "Low" ~ 1, TRUE ~ NA_real_),
    source_lab = factor(source, levels = c("ai", "human", "control_pos", "control_neg"),
                        labels = c("AI flags", "Human flags", "Positive controls", "Negative controls")))
comments <- long_all %>% filter(dimension == "comment", !is.na(answer), str_trim(answer) != "") %>%
  left_join(flag_map %>% select(flag_id, source, policy_id), by = "flag_id")

# --- rater engagement ----------------------------------------------------------------
rater_stats <- wide %>% group_by(rater_id, set) %>%
  summarise(n_items = n(), n_cant = sum(cant_bin), share_valid = mean(valid_bin),
            pos_ctrl = paste(validity[source == "control_pos"], collapse = ";"),
            neg_ctrl = paste(validity[source == "control_neg"], collapse = ";"), .groups = "drop") %>%
  mutate(disengaged = n_cant >= DISENGAGED_THRESHOLD)
raters <- raters %>% left_join(rater_stats %>% select(-set), by = "rater_id")
n_failed_comp <- sum(!raters$comp_pass)
if (n_failed_comp > 0) message(sprintf("NOTE: %d rater(s) failed the comprehension screen and are excluded.", n_failed_comp))
wide <- wide %>% filter(comp_pass) %>% left_join(rater_stats %>% select(rater_id, disengaged), by = "rater_id")
write_csv(wide, "data/analysis/ratings_wide.csv")
write_csv(long_all, "data/analysis/ratings_long.csv")
write_csv(raters, "data/analysis/raters.csv")

# ==================================================================================
# 1. Headline precision: flag-level, rater-cluster bootstrap
# ==================================================================================
flag_prec <- function(df) df %>% group_by(flag_id) %>% summarise(p = mean(valid_bin), n = n(), .groups = "drop")
delta <- function(df, src) { fp <- flag_prec(df %>% filter(source == src)); if (nrow(fp)) mean(fp$p) else NA_real_ }
rating_rate <- function(df, src) { x <- df %>% filter(source == src); if (nrow(x)) mean(x$valid_bin) else NA_real_ }

headline_stats <- function(df) {
  a <- delta(df, "ai"); h <- delta(df, "human"); p <- delta(df, "control_pos"); n <- delta(df, "control_neg")
  c(ai = a, human = h, pos = p, neg = n,
    ai_rating = rating_rate(df, "ai"), human_rating = rating_rate(df, "human"),
    pos_rating = rating_rate(df, "control_pos"), neg_rating = rating_rate(df, "control_neg"),
    ai_minus_pos = a - p, ai_minus_neg = a - n, ai_over_human = if (!is.na(h) && h > 0) a / h else NA_real_,
    position = if (!is.na(p) && !is.na(n) && p > n) (a - n) / (p - n) else NA_real_,
    cant_ai = mean(df$cant_bin[df$source == "ai"]), scope_ai = mean(df$scope_bin[df$source == "ai"]),
    notsup_ai = mean(df$notsup_bin[df$source == "ai"]))
}
# Rater bootstrap stratified by form (pool A-E): raters are resampled with replacement within
# their own form, so every concern keeps at least one rater in every draw and the estimand
# (mean over the fixed set of concerns) does not change across draws.
boot_cluster <- function(df, stat_fn, B = N_BOOT) {
  split_df <- split(df, df$rater_id)
  form_of <- df %>% distinct(rater_id, set)
  by_form <- split(form_of$rater_id, form_of$set)
  reps <- replicate(B, {
    draw <- unlist(lapply(by_form, function(ids) sample(ids, replace = TRUE)))
    stat_fn(bind_rows(split_df[draw]))
  })
  reps <- if (is.matrix(reps)) t(reps) else matrix(reps, ncol = 1)
  apply(reps, 2, function(x) quantile(x, c(.025, .975), na.rm = TRUE))
}
point_all <- headline_stats(wide)
ci_all <- boot_cluster(wide, headline_stats)
wide_eng <- wide %>% filter(!disengaged)
point_eng <- headline_stats(wide_eng)
ci_eng <- boot_cluster(wide_eng, headline_stats)

# --- referee-requested additions (2026-09-02): conditional precision, two-way bootstrap, Gwet AC1 ---
# (a) precision conditional on the rater being able to judge (drop "Can't judge" ratings)
cond_prec <- function(df, src) {
  x <- df %>% filter(source == src, validity != "Can't judge") %>% group_by(flag_id) %>%
    summarise(p = mean(valid_bin), .groups = "drop")
  if (nrow(x)) mean(x$p) else NA_real_
}
cond_all <- c(ai = cond_prec(wide, "ai"), human = cond_prec(wide, "human"),
              pos = cond_prec(wide, "control_pos"), neg = cond_prec(wide, "control_neg"))
# (b) two-way bootstrap: resample raters with replacement, then resample AI flags with replacement
boot_twoway <- function(df, B = N_BOOT) {
  split_df <- split(df, df$rater_id)
  form_of <- df %>% distinct(rater_id, set); by_form <- split(form_of$rater_id, form_of$set)
  # flags are resampled with replacement WITHIN policy (three sampled per core policy), so the
  # draw respects the policy-balanced design; raters are resampled within form.
  flag_pol <- df %>% filter(source == "ai") %>% distinct(flag_id, policy_id)
  by_pol <- split(flag_pol$flag_id, flag_pol$policy_id)
  reps <- replicate(B, {
    bd <- bind_rows(split_df[unlist(lapply(by_form, function(ids) sample(ids, replace = TRUE)))])
    fp <- bd %>% filter(source == "ai") %>% group_by(flag_id) %>% summarise(p = mean(valid_bin), .groups = "drop")
    draw <- unlist(lapply(by_pol, function(f) sample(f, size = length(f), replace = TRUE)))
    mean(fp$p[match(draw, fp$flag_id)], na.rm = TRUE)
  })
  quantile(reps, c(.025, .975), na.rm = TRUE)
}
ci_twoway_ai <- boot_twoway(wide)
# (c) Gwet's AC1 (nominal; handles unequal raters per item)
gwet_ac1 <- function(df, labels) {
  tab <- df %>% count(flag_id, validity) %>% tidyr::complete(flag_id, validity = labels, fill = list(n = 0L)) %>%
    filter(validity %in% labels)
  m <- tab %>% tidyr::pivot_wider(names_from = validity, values_from = n) %>% select(-flag_id) %>% as.matrix()
  r <- rowSums(m); keep <- r >= 2; m <- m[keep, , drop = FALSE]; r <- r[keep]
  pa <- mean(rowSums(m * (m - 1)) / (r * (r - 1)))
  pik <- colMeans(m / r); q <- ncol(m)
  pe <- sum(pik * (1 - pik)) / (q - 1)
  (pa - pe) / (1 - pe)
}
ac1_ai <- gwet_ac1(wide %>% filter(source == "ai"), c("Valid", "Not supported", "Outside scope", "Can't judge"))
ac1_ai_bin <- gwet_ac1(wide %>% filter(source == "ai") %>% mutate(validity = if_else(valid_bin == 1, "Valid", "Other")), c("Valid", "Other"))
ac1_all <- gwet_ac1(wide, c("Valid", "Not supported", "Outside scope", "Can't judge"))

# --- within-rater comparison with rater fixed effects (the anchor chain links pools) -----
wide <- wide %>% mutate(source_f = relevel(factor(source), ref = "control_pos"))
fe_mod <- feols(valid_bin ~ i(source_f, ref = "control_pos") | rater_id, data = wide, cluster = ~rater_id)
fe_neg <- feols(valid_bin ~ i(source_f, ref = "control_neg") | rater_id, data = wide, cluster = ~rater_id)
# adjusted flag precision: two-way FE, evaluate each flag at the mean rater effect
twfe <- feols(valid_bin ~ 1 | flag_id + rater_id, data = wide)
fx <- fixef(twfe)
flag_adj <- tibble(flag_id = names(fx$flag_id), fe_flag = unname(fx$flag_id)) %>%
  mutate(p_adj = pmin(pmax(fe_flag + mean(fx$rater_id), 0), 1)) %>%
  left_join(flag_map %>% select(flag_id, source), by = "flag_id")
delta_adj <- flag_adj %>% group_by(source) %>% summarise(p_adj = mean(p_adj), .groups = "drop")

# ==================================================================================
# 2. Controls
# ==================================================================================
ctrl <- fromJSON("data/ratings/controls.json", simplifyVector = FALSE)
ctrl <- if (!is.null(ctrl$controls)) ctrl$controls else ctrl
ctrl_tab <- map_dfr(ctrl, ~ tibble(control_id = .x$control_id, source = .x$source, claim = .x$claim,
                                   expected = .x$expected$validity)) %>%
  left_join(wide %>% filter(!is.na(control_id)) %>% group_by(control_id) %>%
              summarise(n_ratings = n(), valid = mean(valid_bin), not_supported = mean(notsup_bin),
                        outside_scope = mean(scope_bin), cant_judge = mean(cant_bin),
                        mech_yes = mean(mech_yes), method_req = mean(method_bin, na.rm = TRUE), .groups = "drop"),
            by = "control_id") %>% arrange(desc(source), control_id)
write_csv(ctrl_tab, "output/tables/tab_controls.csv")
ctrl_short <- c(CP1 = "Uniform competitive rules raise cost of complex contracts",
                CP2 = "Stricter rules without capacity do not improve outcomes",
                CP3 = "Thinner eligible pool raises procurement cost",
                CN1 = "Longer notice raises net municipal activity (multiplier)",
                CN2 = "Watermarking costs nothing because model spend is sunk",
                CN3 = "State-funded duty imposes no cost on the housing market")
ctrl_tex <- ctrl_tab %>% transmute(Control = control_id, Claim = ctrl_short[control_id],
                                   Expected = if_else(expected == "valid", "Valid", "Not supported"),
                                   Ratings = n_ratings, Valid = sprintf("%.2f", valid),
                                   `Not supp.` = sprintf("%.2f", not_supported), `Out of scope` = sprintf("%.2f", outside_scope),
                                   `Can't judge` = sprintf("%.2f", cant_judge))
kbl(ctrl_tex, format = "latex", booktabs = TRUE, linesep = "", escape = TRUE, align = "lllrrrrr") %>%
  kable_styling(font_size = 9) %>% write_tabular("output/tables/tab_controls.tex")

# ==================================================================================
# 3. Quality of the valid flags; confidence; method-required; agreement
# ==================================================================================
q_by_source <- wide %>% group_by(source_lab) %>%
  summarise(n_ratings = n(), n_flags = n_distinct(flag_id),
            valid = mean(valid_bin), not_supported = mean(notsup_bin), outside_scope = mean(scope_bin),
            cant_judge = mean(cant_bin),
            mech_yes_valid = mean(mech_yes[valid_bin == 1]), mech_partly_valid = mean(mechanism[valid_bin == 1] == "Partly"),
            mech_no_valid = mean(mechanism[valid_bin == 1] == "No"),
            should_valid = mean(should_bin[valid_bin == 1]), minor_valid = mean(importance[valid_bin == 1] == "Minor"),
            method_req_yes = mean(method_bin), method_req_no = mean(method_req == "No"),
            conf_high = mean(confidence == "High"), .groups = "drop")
write_csv(q_by_source, "output/tables/tab_validation_quality.csv")

conf_valid <- wide %>% filter(source == "ai") %>% group_by(confidence) %>%
  summarise(n = n(), precision = mean(valid_bin), cant = mean(cant_bin), .groups = "drop") %>%
  mutate(confidence = factor(confidence, levels = c("High", "Moderate", "Low"))) %>% arrange(confidence)

# importance-weighted precision (AI): weight each flag by its mean importance among valid raters
fa <- wide %>% filter(source == "ai") %>% group_by(flag_id) %>%
  summarise(p = mean(valid_bin), w = mean(imp_weight[valid_bin == 1], na.rm = TRUE), .groups = "drop")
iw_precision <- with(fa %>% filter(!is.na(w)), weighted.mean(p, w))

# Krippendorff's alpha on the 4-way validity label (AI flags; and all items)
kripp <- function(df) {
  vcode <- c("Valid" = 1, "Not supported" = 2, "Outside scope" = 3, "Can't judge" = 4)
  m <- df %>% mutate(a = unname(vcode[validity])) %>% select(rater_id, flag_id, a) %>%
    pivot_wider(names_from = flag_id, values_from = a) %>% select(-rater_id) %>% as.matrix()
  storage.mode(m) <- "numeric"
  tryCatch(irr::kripp.alpha(m, method = "nominal")$value, error = function(e) NA_real_)
}
kripp_bin <- function(df) {
  m <- df %>% select(rater_id, flag_id, valid_bin) %>%
    pivot_wider(names_from = flag_id, values_from = valid_bin) %>% select(-rater_id) %>% as.matrix()
  storage.mode(m) <- "numeric"
  tryCatch(irr::kripp.alpha(m, method = "nominal")$value, error = function(e) NA_real_)
}
alpha_ai <- kripp(wide %>% filter(source == "ai")); alpha_all <- kripp(wide)
alpha_ai_bin <- kripp_bin(wide %>% filter(source == "ai")); alpha_all_bin <- kripp_bin(wide)
alpha_ai_eng <- kripp(wide_eng %>% filter(source == "ai"))
pairwise <- function(df) df %>% group_by(flag_id) %>%
  summarise(agree = { a <- validity; if (length(a) < 2) NA_real_ else { p <- combn(length(a), 2); mean(a[p[1, ]] == a[p[2, ]]) } },
            .groups = "drop") %>% summarise(m = mean(agree, na.rm = TRUE)) %>% pull(m)
pw_ai <- pairwise(wide %>% filter(source == "ai"))
# majority verdict: share of AI flags whose modal validity label is "Valid"; share with >= 50% Valid
maj <- wide %>% filter(source == "ai") %>% group_by(flag_id) %>%
  summarise(p = mean(valid_bin), n = n(), .groups = "drop")
share_flags_majority_valid <- mean(maj$p > 0.5); share_flags_half_valid <- mean(maj$p >= 0.5)
share_flags_unanimous <- mean(maj$p == 1)

# ==================================================================================
# 4. Breakdowns: policy, visibility, method, rater field
# ==================================================================================
by_policy <- wide %>% filter(source == "ai") %>% group_by(policy_id, economic_visibility, sector) %>%
  summarise(n_flags = n_distinct(flag_id), n_ratings = n(),
            valid = mean(valid_bin), not_supported = mean(notsup_bin), outside_scope = mean(scope_bin),
            cant_judge = mean(cant_bin), mech_yes = mean(mech_yes), should = mean(should_bin),
            method_req = mean(method_bin), conf_high = mean(confidence == "High"), .groups = "drop") %>%
  arrange(desc(valid))
write_csv(by_policy, "output/tables/tab_validation_by_policy.csv")

by_vis <- wide %>% filter(source == "ai") %>% group_by(economic_visibility) %>%
  summarise(n_flags = n_distinct(flag_id), n_ratings = n(), valid = mean(valid_bin), cant_judge = mean(cant_bin),
            outside_scope = mean(scope_bin), method_req = mean(method_bin), .groups = "drop")
write_csv(by_vis, "output/tables/tab_validation_by_visibility.csv")

by_method <- wide %>% filter(source == "ai") %>% group_by(method) %>%
  summarise(n_flags = n_distinct(flag_id), n_ratings = n(), valid = mean(valid_bin),
            not_supported = mean(notsup_bin), outside_scope = mean(scope_bin), cant_judge = mean(cant_bin),
            mech_yes = mean(mech_yes), should_valid = mean(should_bin[valid_bin == 1]),
            method_req = mean(method_bin), .groups = "drop") %>% arrange(desc(valid))
write_csv(by_method, "output/tables/tab_validation_by_method.csv")

by_field <- wide %>% filter(source == "ai") %>% group_by(field) %>%
  summarise(n_raters = n_distinct(rater_id), n_ratings = n(), valid = mean(valid_bin), cant_judge = mean(cant_bin), .groups = "drop") %>%
  arrange(desc(n_raters))

# subfield match: does the rater's field appear among the flag's subfields? (rough, descriptive)
field_to_subfield <- c("Development" = "development", "Labour" = "labour", "Public economics" = "public",
                       "Health" = "health", "Environmental" = "environ", "Financial" = "finance",
                       "International" = "trade", "Agricultural" = "land", "Macroeconomics" = "macrofiscal")
flags_all <- read_csv("data/analysis/flags_all.csv", show_col_types = FALSE) %>% select(flag_key, subfields)
match_df <- wide %>% filter(source == "ai") %>% left_join(flags_all, by = c("source_flag" = "flag_key")) %>%
  mutate(sub_match = map2_lgl(field, subfields, ~ !is.na(field_to_subfield[.x]) &&
                                str_detect(coalesce(.y, ""), field_to_subfield[.x]))) %>%
  group_by(sub_match) %>% summarise(n = n(), valid = mean(valid_bin), cant_judge = mean(cant_bin), .groups = "drop")

# ==================================================================================
# 5. Per-flag table and free text
# ==================================================================================
by_flag <- wide %>% filter(source %in% c("ai", "human")) %>%
  group_by(flag_id, source, policy_id, method, economic_visibility) %>%
  summarise(n_ratings = n(), precision = mean(valid_bin), cant_judge = mean(cant_bin), outside_scope = mean(scope_bin),
            mech_correct = mean(mech_ok, na.rm = TRUE), importance = mean(imp_weight, na.rm = TRUE),
            method_required = mean(method_bin, na.rm = TRUE), .groups = "drop") %>%
  left_join(flag_adj %>% select(flag_id, p_adj), by = "flag_id") %>%
  left_join(flag_map %>% select(flag_id, concern), by = "flag_id")
write_csv(by_flag, "output/tables/tab_validation.csv")

freetext <- bind_rows(
  raters %>% filter(!is.na(missing_text), str_trim(missing_text) != "") %>%
    transmute(rater_id, field, item = "what_is_missing", flag_id = NA_character_, text = missing_text),
  raters %>% filter(!is.na(purpose_text), str_trim(purpose_text) != "") %>%
    transmute(rater_id, field, item = "perceived_purpose", flag_id = NA_character_, text = purpose_text),
  comments %>% left_join(raters %>% select(rater_id, field), by = "rater_id") %>%
    transmute(rater_id, field, item = "flag_comment", flag_id, text = answer)) %>%
  mutate(code_burden = str_detect(str_to_lower(text), "difficult|heavy|cognitive|complex|too many|stopping|time|long|repeat|duplicate|burden"),
         code_onesided = str_detect(str_to_lower(text), "one side|context|other way|depends"),
         code_ideology = str_detect(str_to_lower(text), "ideolog|legal|judicial|law"),
         code_commonsense = str_detect(str_to_lower(text), "common sense|general policy|basic|politicians"))
write_csv(freetext, "data/analysis/freetext_coding.csv")

# ==================================================================================
# 6. Tables (LaTeX)
# ==================================================================================
f2 <- function(x) ifelse(is.na(x), "", sprintf("%.2f", x))
ci_txt <- function(ci, k) sprintf("[%.2f, %.2f]", ci[1, k], ci[2, k])

headline <- tibble(
  Source = c("AI flags ($\\delta_A$)", "Human flags ($\\delta_H$)", "Positive controls", "Negative controls"),
  Flags = c(n_distinct(wide$flag_id[wide$source == "ai"]), n_distinct(wide$flag_id[wide$source == "human"]),
            n_distinct(wide$flag_id[wide$source == "control_pos"]), n_distinct(wide$flag_id[wide$source == "control_neg"])),
  Ratings = c(sum(wide$source == "ai"), sum(wide$source == "human"), sum(wide$source == "control_pos"), sum(wide$source == "control_neg")),
  `Valid` = f2(point_all[c("ai", "human", "pos", "neg")]),
  `95\\% CI` = c(ci_txt(ci_all, "ai"), ci_txt(ci_all, "human"), ci_txt(ci_all, "pos"), ci_txt(ci_all, "neg")),
  `Not supp.` = f2(q_by_source$not_supported), `Out of scope` = f2(q_by_source$outside_scope),
  `Can't judge` = f2(q_by_source$cant_judge),
  `Engaged only` = f2(point_eng[c("ai", "human", "pos", "neg")]),
  `Valid (rating-level)` = f2(point_all[c("ai_rating", "human_rating", "pos_rating", "neg_rating")]))
write_csv(headline, "output/tables/tab_validation_headline.csv")
kbl(headline %>% select(-`Valid (rating-level)`), format = "latex", booktabs = TRUE, linesep = "", escape = FALSE,
    align = "lrrrcrrrr") %>%
  kable_styling(font_size = 9) %>% write_tabular("output/tables/tab_validation_headline.tex")

method_label <- c(incentives = "Incentives and behavioural response", opportunity = "Opportunity cost and allocative efficiency",
                  genequilibrium = "General equilibrium and second-order effects", incidence = "Distributional incidence",
                  identification = "Causal identification and evidence quality", strategic = "Strategic and dynamic reasoning",
                  fiscal = "Fiscal cost and contingent liability", mechanism = "Mechanism, market design and implementation")
meth_tex <- by_method %>% transmute(Method = method_label[method], Flags = n_flags,
                                    Valid = f2(valid), `Can't judge` = f2(cant_judge),
                                    `Mechanism right` = f2(mech_yes), `Should address$^{a}$` = f2(should_valid),
                                    `Needs economics` = f2(method_req))
kbl(meth_tex, format = "latex", booktabs = TRUE, linesep = "", escape = FALSE, align = "lrrrrrr") %>%
  kable_styling(font_size = 9) %>% write_tabular("output/tables/tab_validation_by_method.tex")

short_title <- c(labour_law_2025 = "Labour Law Amendment Bill", bela_admissions_2025 = "School admissions regulations",
  renal_dialysis_2026 = "Renal dialysis regulations", imt_roadmap_2025 = "Mobile spectrum (IMT) roadmap",
  energy_data_2026 = "Mandatory energy-data regulations", chrome_export_2025 = "Chrome-ore export control",
  capital_flow_2026 = "Capital flow management regulations", immigration_wp_2025 = "Citizenship and immigration white paper",
  port_tariff_2025 = "Port tariff methodology review", business_licensing_2025 = "Business Licensing Bill",
  ndc_2025 = "Second Nationally Determined Contribution", performers_2026 = "Performers deemed employees notice",
  small_vessel_2025 = "Small-vessel safety regulations", ai_policy_2026 = "National AI policy (withdrawn)",
  pie_2026 = "Eviction (PIE) Amendment Bill", nhi_governance_2025 = "NHI Fund governance regulations")
vis_label <- c(direct = "Direct", sectoral = "Sectoral", not_obvious = "Not obvious")
pol_tex <- by_policy %>% transmute(Policy = short_title[policy_id], Visibility = vis_label[economic_visibility],
                                   Flags = n_flags, Ratings = n_ratings, Valid = f2(valid), `Not supp.` = f2(not_supported),
                                   `Out of scope` = f2(outside_scope), `Can't judge` = f2(cant_judge),
                                   `Needs economics` = f2(method_req))
kbl(pol_tex, format = "latex", booktabs = TRUE, linesep = "", escape = TRUE, align = "llrrrrrrr") %>%
  kable_styling(font_size = 8) %>% write_tabular("output/tables/tab_validation_by_policy.tex")

# quality table (AI vs human vs controls)
qual_tex <- q_by_source %>% transmute(Source = as.character(source_lab),
  `Mechanism right, among valid` = f2(mech_yes_valid), `Mechanism partly, among valid` = f2(mech_partly_valid),
  `Should address, among valid` = f2(should_valid), `Needs economic reasoning` = f2(method_req_yes),
  `High confidence` = f2(conf_high))
kbl(qual_tex, format = "latex", booktabs = TRUE, linesep = "", escape = TRUE, align = "lrrrrr") %>%
  kable_styling(font_size = 8) %>% write_tabular("output/tables/tab_validation_quality.tex")

# parameters for the calibration and the manuscript
params <- tibble(
  name = c("n_raters", "n_raters_engaged", "n_invited", "n_ratings", "n_ai_flags", "n_human_flags",
           "delta_A", "delta_A_lo", "delta_A_hi", "delta_A_rating", "delta_A_adj", "delta_A_engaged",
           "delta_H", "delta_H_lo", "delta_H_hi", "pos_ctrl", "pos_ctrl_lo", "pos_ctrl_hi", "neg_ctrl", "neg_ctrl_lo", "neg_ctrl_hi",
           "position", "position_lo", "position_hi", "ai_minus_pos", "ai_minus_pos_lo", "ai_minus_pos_hi",
           "fe_ai_vs_pos", "fe_ai_vs_pos_se", "fe_ai_vs_neg", "fe_ai_vs_neg_se",
           "cant_ai", "scope_ai", "notsup_ai", "iw_precision", "alpha_ai", "alpha_ai_bin", "alpha_all", "pairwise_ai",
           "cond_prec_ai", "cond_prec_human", "cond_prec_pos", "cond_prec_neg",
           "delta_A_twoway_lo", "delta_A_twoway_hi", "ac1_ai", "ac1_ai_bin", "ac1_all",
           "share_flags_majority_valid", "share_flags_half_valid", "share_flags_unanimous",
           "mech_yes_valid_ai", "mech_partly_valid_ai", "should_valid_ai", "method_req_ai", "method_req_human",
           "method_req_negctrl", "conf_high_ai"),
  value = c(n_distinct(wide$rater_id), n_distinct(wide_eng$rater_id), 125, nrow(wide),
            n_distinct(wide$flag_id[wide$source == "ai"]), n_distinct(wide$flag_id[wide$source == "human"]),
            point_all["ai"], ci_all[1, "ai"], ci_all[2, "ai"], point_all["ai_rating"],
            delta_adj$p_adj[delta_adj$source == "ai"], point_eng["ai"],
            point_all["human"], ci_all[1, "human"], ci_all[2, "human"],
            point_all["pos"], ci_all[1, "pos"], ci_all[2, "pos"], point_all["neg"], ci_all[1, "neg"], ci_all[2, "neg"],
            point_all["position"], ci_all[1, "position"], ci_all[2, "position"],
            point_all["ai_minus_pos"], ci_all[1, "ai_minus_pos"], ci_all[2, "ai_minus_pos"],
            coef(fe_mod)["source_f::ai"], se(fe_mod)["source_f::ai"], coef(fe_neg)["source_f::ai"], se(fe_neg)["source_f::ai"],
            point_all["cant_ai"], point_all["scope_ai"], point_all["notsup_ai"], iw_precision, alpha_ai, alpha_ai_bin, alpha_all, pw_ai,
            cond_all["ai"], cond_all["human"], cond_all["pos"], cond_all["neg"],
            ci_twoway_ai[1], ci_twoway_ai[2], ac1_ai, ac1_ai_bin, ac1_all,
            share_flags_majority_valid, share_flags_half_valid, share_flags_unanimous,
            q_by_source$mech_yes_valid[1], q_by_source$mech_partly_valid[1], q_by_source$should_valid[1],
            q_by_source$method_req_yes[1], q_by_source$method_req_yes[2], q_by_source$method_req_yes[4], q_by_source$conf_high[1]))
write_csv(params, "output/tables/val_params.csv")

# ==================================================================================
# 7. Figures (LEAP style; palette and helpers in leap_theme.R)
#    The two process diagrams (fig1_schema, fig2_study_flow) are TikZ sources in
#    paper/figures/ that \input the count macros written in 7e; 00_run.R compiles them.
# ==================================================================================
suppressPackageStartupMessages({ library(patchwork) })
src_key <- c(control_neg = "Planted mistakes", human = "Human concerns", ai = "AI concerns", control_pos = "Published findings")
src_levels <- unname(src_key)                       # bottom to top on the y axis
GREY_MARK <- "#8A8A8A"; INK <- "#2D2D2D"
# Two-line axis label: the name, then a descriptive second line. (ggtext's element_markdown
# does not render under ggplot2 4.0, so the second line is plain text.)
sub_lab <- function(main, sub) sprintf("%s\n%s", main, sub)
tag_theme <- theme(plot.tag = element_text(face = "bold", size = 11, colour = INK), plot.tag.position = c(0.01, 0.98))

# --- 7a. Figure 3: validity by source ----------------------------------------------------
# A: each concern's share of raters judging it valid (open circles), the mean over concerns
#    and its 95% rater-bootstrap interval. Only the AI row carries colour.
# B: the four judgements as shares of all ratings on that source.
flag_pts <- wide %>% group_by(flag_id, source) %>% summarise(p = mean(valid_bin), .groups = "drop") %>%
  mutate(src = factor(src_key[source], levels = src_levels))
n_src <- flag_pts %>% count(src, name = "n_flags")
fig3a_df <- tibble(source = names(src_key), key = c("neg", "human", "ai", "pos")) %>%
  mutate(src = factor(src_key[source], levels = src_levels),
         p = point_all[key], lo = ci_all[1, key], hi = ci_all[2, key],
         col = if_else(source == "ai", "#5C2346", GREY_MARK),
         fill = if_else(source == "control_neg", "#FFFFFF", col)) %>%
  left_join(n_src, by = "src") %>%
  mutate(lab = sub_lab(as.character(src), sprintf("%d concern%s", n_flags, if_else(n_flags == 1, "", "s"))))
lab_levels <- fig3a_df %>% arrange(src) %>% pull(lab)
fig3a_df <- fig3a_df %>% mutate(lab = factor(lab, levels = lab_levels))
flag_pts <- flag_pts %>% left_join(fig3a_df %>% select(src, lab, col), by = "src")
fig3a <- ggplot(fig3a_df, aes(y = lab)) +
  geom_point(data = flag_pts, aes(x = p, y = lab, colour = col), shape = 1, size = 1.9, stroke = 0.45, alpha = 0.55,
             position = position_jitter(width = 0, height = 0.2, seed = 11)) +
  geom_linerange(aes(xmin = lo, xmax = hi, colour = col), linewidth = 0.8) +
  geom_point(aes(x = p, colour = col, fill = fill), shape = 21, size = 3.4, stroke = 1) +
  geom_text(aes(x = hi + 0.025, label = scales::percent(p, accuracy = 1)), hjust = 0, size = 3.3,
            colour = INK, fontface = "bold") +
  scale_colour_identity() + scale_fill_identity() +
  scale_x_continuous(limits = c(-0.03, 1.12), breaks = seq(0, 1, 0.25), labels = scales::percent, expand = expansion(0)) +
  labs(x = "Share of a concern's raters judging it valid", y = NULL, tag = "A") +
  theme_leap() + tag_theme +
  theme(panel.grid.major.y = element_blank(), axis.text.y = element_text(size = 9, lineheight = 1.1, hjust = 1))

comp_src <- wide %>% mutate(src = factor(src_key[source], levels = src_levels),
                            judge = factor(JUDGE_LAB[validity], levels = JUDGE_LEVELS)) %>%
  count(src, judge) %>% complete(src, judge, fill = list(n = 0L)) %>%
  group_by(src) %>% arrange(judge, .by_group = TRUE) %>%
  mutate(share = n / sum(n), xmid = cumsum(share) - share / 2) %>% ungroup() %>%
  left_join(fig3a_df %>% select(src, lab), by = "src")
fig3b <- ggplot(comp_src, aes(y = lab, x = share, fill = judge)) +
  geom_col(width = 0.6, colour = "white", linewidth = 0.7, position = position_stack(reverse = TRUE)) +
  geom_text(data = comp_src %>% filter(share >= 0.12), aes(x = xmid, label = scales::percent(share, accuracy = 1), colour = judge),
            size = 2.9) +
  scale_fill_manual(values = JUDGE_COLS, name = NULL, drop = FALSE) +
  scale_colour_manual(values = c("Valid" = "white", "Cannot judge" = INK, "Outside economic review" = "white",
                                 "Not supported by the reasoning" = INK), guide = "none") +
  scale_x_continuous(breaks = seq(0, 1, 0.25), labels = scales::percent, expand = expansion(0)) +
  labs(x = "Share of ratings", y = NULL, tag = "B") +
  theme_leap() + tag_theme +
  theme(panel.grid.major.y = element_blank(), axis.text.y = element_blank(), axis.ticks.y = element_blank(),
        axis.line.y.left = element_blank()) +
  guides(fill = guide_legend(nrow = 2, byrow = TRUE))
fig3 <- (fig3a + fig3b + plot_layout(widths = c(1.55, 1), guides = "collect")) &
  theme(legend.position = "bottom", legend.key.size = unit(9, "pt"), legend.text = element_text(size = 8.5),
        legend.margin = margin(t = 0))
save_leap_fig("output/figures/fig3_validity_by_source.png", fig3, width = 10, height = 5.625)

# --- 7b. Figure 4: judgements by policy, grouped by pre-assigned economic visibility -------
vis_levels <- c("Direct", "Sectoral", "Not obvious")
pol_ord <- by_policy %>% mutate(vis_f = factor(vis_label[economic_visibility], levels = vis_levels)) %>%
  arrange(vis_f, desc(valid))
strip_lab <- by_vis %>%
  mutate(vis_f = factor(vis_label[economic_visibility], levels = vis_levels),
         strip = sprintf("%s\n%d%% valid\n%d concerns", vis_f, round(100 * valid), n_flags)) %>%
  arrange(vis_f)
pol_comp <- wide %>% filter(source == "ai") %>%
  mutate(judge = factor(JUDGE_LAB[validity], levels = JUDGE_LEVELS)) %>%
  count(policy_id, judge) %>% complete(policy_id, judge, fill = list(n = 0L)) %>%
  group_by(policy_id) %>% arrange(judge, .by_group = TRUE) %>%
  mutate(share = n / sum(n), n_ratings = sum(n), xmid = cumsum(share) - share / 2) %>% ungroup() %>%
  left_join(by_policy %>% select(policy_id, economic_visibility), by = "policy_id") %>%
  left_join(strip_lab %>% select(economic_visibility, strip), by = "economic_visibility") %>%
  mutate(strip = factor(strip, levels = strip_lab$strip),
         policy_f = factor(short_title[policy_id], levels = rev(short_title[pol_ord$policy_id])))
ai_rating_mean <- unname(point_all["ai_rating"])
ref_lab <- tibble(strip = factor(strip_lab$strip[1], levels = strip_lab$strip),
                  policy_f = factor(short_title[pol_ord$policy_id[1]], levels = levels(pol_comp$policy_f)),
                  x = ai_rating_mean, label = sprintf("All machine concerns: %d%% of ratings valid", round(100 * ai_rating_mean)))
n_lab <- pol_comp %>% distinct(policy_f, strip, n_ratings)
fig4 <- ggplot(pol_comp, aes(y = policy_f, x = share, fill = judge)) +
  geom_col(width = 0.66, colour = "white", linewidth = 0.6, position = position_stack(reverse = TRUE)) +
  geom_text(data = pol_comp %>% filter(share >= 0.1), aes(x = xmid, label = scales::percent(share, accuracy = 1), colour = judge),
            size = 2.6) +
  geom_vline(xintercept = ai_rating_mean, colour = "#4A4A4A", linewidth = 0.45) +
  geom_text(data = ref_lab, aes(x = x - 0.012, y = policy_f, label = label), inherit.aes = FALSE, hjust = 1, vjust = -1.6,
            size = 2.6, colour = "#4A4A4A") +
  geom_text(data = n_lab, aes(x = 1.035, y = policy_f, label = n_ratings), inherit.aes = FALSE, hjust = 0,
            size = 2.6, colour = GREY_MARK) +
  facet_grid(rows = vars(strip), scales = "free_y", space = "free_y", switch = "y") +
  scale_fill_manual(values = JUDGE_COLS, name = NULL, drop = FALSE) +
  scale_colour_manual(values = c("Valid" = "white", "Cannot judge" = INK, "Outside economic review" = "white",
                                 "Not supported by the reasoning" = INK), guide = "none") +
  scale_x_continuous(limits = c(0, 1.1), breaks = seq(0, 1, 0.25), labels = scales::percent, expand = expansion(0)) +
  coord_cartesian(clip = "off") +
  labs(x = "Share of ratings on the policy's machine concerns", y = NULL) +
  theme_leap() +
  theme(panel.grid.major.y = element_blank(), axis.text.y = element_text(size = 8.5),
        strip.placement = "outside",
        strip.text.y.left = element_text(angle = 0, hjust = 1, size = 8.5, face = "bold", colour = "#5C2346", lineheight = 1.1),
        panel.spacing.y = unit(9, "pt"),
        legend.position = "bottom", legend.key.size = unit(9, "pt"), legend.text = element_text(size = 8.5)) +
  guides(fill = guide_legend(nrow = 1))
save_leap_fig("output/figures/fig4_validity_by_policy.png", fig4, width = 10, height = 5.625)

# --- 7c. Figure 5: recall against two expert critiques; concordance with a second provider --
rc_ai <- read_csv("data/analysis/recall_aipolicy_v2.csv", show_col_types = FALSE)
rc_pr <- read_csv("data/analysis/recall_procurement_v2.csv", show_col_types = FALSE)
sp_match <- read_csv("data/analysis/second_provider_match.csv", show_col_types = FALSE)
status_map <- c(yes = "Raised", full = "Raised", partial = "Raised in part", no = "Not raised", none = "Not raised")
stopifnot(all(c(rc_ai$surfaced, rc_pr$surfaced, sp_match$match) %in% names(status_map)))
n_extra <- function(f) sum(str_trim(readLines(f, warn = FALSE)) != "")
unit_levels <- c("Raised", "Raised in part", "Not raised", "Raised by the panel, not in the critique")
recall_of <- function(st) { s <- status_map[st]; c(full = mean(s == "Raised"), half = mean(s == "Raised") + 0.5 * mean(s == "Raised in part")) }
unit_row <- function(st, extra, label) {
  s <- sort(factor(status_map[st], levels = unit_levels[1:3]))
  tibble(row = label, status = c(as.character(s), rep(unit_levels[4], extra)),
         x = c(seq_along(s), if (extra > 0) length(s) + 1.2 + seq_len(extra) else numeric(0)))
}
r_ai <- recall_of(rc_ai$surfaced); r_pr <- recall_of(rc_pr$surfaced); r_sp <- recall_of(sp_match$match)
x_ai <- n_extra("data/analysis/recall_aipolicy_v2_extra.txt"); x_pr <- n_extra("data/analysis/recall_procurement_v2_extra.txt")
lab_ai <- sub_lab("Withdrawn AI policy", sprintf("%d issues in the critique; recall %.2f, or %.2f with half credit", nrow(rc_ai), r_ai["full"], r_ai["half"]))
lab_pr <- sub_lab("Procurement regulations", sprintf("%d issues in the critique; recall %.2f, or %.2f with half credit", nrow(rc_pr), r_pr["full"], r_pr["half"]))
lab_sp <- sub_lab("Second provider, three instruments", sprintf("%d concerns from the first model; concordance %.2f, or %.2f with half credit", nrow(sp_match), r_sp["full"], r_sp["half"]))
units <- bind_rows(unit_row(rc_ai$surfaced, x_ai, lab_ai), unit_row(rc_pr$surfaced, x_pr, lab_pr), unit_row(sp_match$match, 0, lab_sp)) %>%
  mutate(row = factor(row, levels = c(lab_sp, lab_pr, lab_ai)), status = factor(status, levels = unit_levels))
unit_fill <- c("#5C2346", "#C7A6BB", "#FFFFFF", "#FFFFFF"); names(unit_fill) <- unit_levels
unit_col  <- c("#5C2346", "#C7A6BB", "#8A8A8A", "#D4A03E"); names(unit_col) <- unit_levels
fig5 <- ggplot(units, aes(x = x, y = row)) +
  geom_tile(aes(fill = status, colour = status), width = 0.8, height = 0.58, linewidth = 0.7) +
  scale_fill_manual(values = unit_fill, name = NULL, drop = FALSE) +
  scale_colour_manual(values = unit_col, name = NULL, drop = FALSE) +
  scale_x_continuous(expand = expansion(add = c(0.6, 0.6))) +
  scale_y_discrete(expand = expansion(add = 0.55)) +
  labs(x = NULL, y = NULL) +
  theme_leap() +
  theme(axis.text.y = element_text(size = 9, lineheight = 1.1, hjust = 1), axis.text.x = element_blank(),
        axis.ticks = element_blank(), axis.line = element_blank(), panel.grid = element_blank(),
        legend.position = "bottom", legend.location = "plot", legend.key.size = unit(9, "pt"),
        legend.text = element_text(size = 8.5)) +
  guides(fill = guide_legend(nrow = 1), colour = guide_legend(nrow = 1))
save_leap_fig("output/figures/fig5_recall.png", fig5, width = 10, height = 5.625)

# --- 7d. Appendix Figure A2: the five rating forms ------------------------------------------
forms <- adm %>%
  mutate(pos = as.integer(str_remove(item_id, "^EI")), slot = (pos - 1L) %% 12L + 1L,
         type = factor(src_key[source], levels = c("AI concerns", "Human concerns", "Published findings", "Planted mistakes")),
         tag = case_when(source == "human" ~ "H", str_detect(source, "control") ~ control_id, TRUE ~ ""),
         form = factor(paste("Form", block), levels = rev(paste("Form", sort(unique(block))))))
stopifnot(all(forms %>% count(block) %>% pull(n) == 12))
form_fill <- c("AI concerns" = "#5C2346", "Human concerns" = "#3D8EB9", "Published findings" = "#AAAAAA", "Planted mistakes" = "#FFFFFF")
form_col  <- c("AI concerns" = "#5C2346", "Human concerns" = "#3D8EB9", "Published findings" = "#AAAAAA", "Planted mistakes" = "#D4A03E")
figA2 <- ggplot(forms, aes(x = slot, y = form)) +
  geom_tile(aes(fill = type, colour = type), width = 0.84, height = 0.68, linewidth = 0.7) +
  geom_text(aes(label = tag), colour = if_else(forms$type == "Planted mistakes", "#D4A03E", "white"),
            size = 2.5, fontface = "bold", show.legend = FALSE) +
  scale_fill_manual(values = form_fill, name = NULL, drop = FALSE) +
  scale_colour_manual(values = form_col, name = NULL, drop = FALSE) +
  scale_x_continuous(breaks = 1:12, expand = expansion(add = 0.6)) +
  labs(x = "Position in the form", y = NULL) +
  theme_leap() +
  theme(axis.ticks = element_blank(), axis.line = element_blank(), panel.grid = element_blank(),
        axis.text.y = element_text(size = 9.5), legend.position = "bottom",
        legend.key.size = unit(9, "pt"), legend.text = element_text(size = 8.5)) +
  guides(fill = guide_legend(nrow = 1), colour = guide_legend(nrow = 1))
save_leap_fig("output/figures/figA2_rating_forms.png", figA2, width = 10, height = 5.625)

# --- 7e. Counts for the TikZ study-flow diagram ---------------------------------------------
counts_val <- list(
  nSampledAI = n_distinct(wide$flag_id[wide$source == "ai"]), nHuman = n_distinct(wide$flag_id[wide$source == "human"]),
  nPos = n_distinct(wide$flag_id[wide$source == "control_pos"]), nNeg = n_distinct(wide$flag_id[wide$source == "control_neg"]),
  nItems = n_distinct(wide$flag_id), nForms = n_distinct(wide$set), nPerForm = 12L,
  nInvited = 125L, nRaters = n_distinct(wide$rater_id), nNoResponse = 125L - n_distinct(wide$rater_id),
  nRatings = nrow(wide), nRatingsAI = sum(wide$source == "ai"),
  nRatingsPerFlagMin = min(maj$n), nRatingsPerFlagMax = max(maj$n))
write_tex_counts(counts_val, "output/tables/fig_counts_validation.tex")
# ==================================================================================
# 8. Summary
# ==================================================================================
f3 <- function(x) ifelse(is.na(x), "NA", sprintf("%.3f", x))
sink("output/tables/val_summary.txt")
cat("BLIND-PANEL VALIDATION SUMMARY (five 12-item pools; survey closed 2026-09-02)\n")
cat("===========================================================================\n\n")
cat(sprintf("Raters: %d completed (A %d, B %d, C %d, D %d, E %d); comprehension screen failed: %d\n",
            n_distinct(wide$rater_id), sum(raters$set == "A"), sum(raters$set == "B"), sum(raters$set == "C"),
            sum(raters$set == "D"), sum(raters$set == "E"), n_failed_comp))
cat(sprintf("Disengaged raters (>= %d of 12 'Can't judge'): %d (%s)\n", DISENGAGED_THRESHOLD, sum(raters$disengaged),
            paste(raters$rater_id[raters$disengaged], collapse = ", ")))
cat(sprintf("Ratings: %d | AI flags %d (ratings per flag: min %d, mean %.1f, max %d) | human %d | controls +%d/-%d\n\n",
            nrow(wide), n_distinct(wide$flag_id[wide$source == "ai"]), min(maj$n), mean(maj$n), max(maj$n),
            n_distinct(wide$flag_id[wide$source == "human"]), n_distinct(wide$flag_id[wide$source == "control_pos"]),
            n_distinct(wide$flag_id[wide$source == "control_neg"])))
cat("HEADLINE (flag-level precision; rater-cluster bootstrap 95% CI)\n")
for (k in c("ai", "human", "pos", "neg"))
  cat(sprintf("  %-6s : %s  [%s, %s]   rating-level %s\n", k, f3(point_all[k]), f3(ci_all[1, k]), f3(ci_all[2, k]),
              f3(point_all[paste0(if (k %in% c("pos","neg")) k else k, "_rating")])))
cat(sprintf("  AI - positive controls : %s  [%s, %s]\n", f3(point_all["ai_minus_pos"]), f3(ci_all[1, "ai_minus_pos"]), f3(ci_all[2, "ai_minus_pos"])))
cat(sprintf("  AI - negative controls : %s  [%s, %s]\n", f3(point_all["ai_minus_neg"]), f3(ci_all[1, "ai_minus_neg"]), f3(ci_all[2, "ai_minus_neg"])))
cat(sprintf("  position of AI between floor (neg) and ceiling (pos): %s  [%s, %s]\n", f3(point_all["position"]), f3(ci_all[1, "position"]), f3(ci_all[2, "position"])))
cat(sprintf("  delta_A / delta_H (descriptive, 4 human flags): %s\n", f3(point_all["ai_over_human"])))
cat(sprintf("  AI: Not supported %s | Outside scope %s | Can't judge %s\n\n", f3(point_all["notsup_ai"]), f3(point_all["scope_ai"]), f3(point_all["cant_ai"])))
cat("WITHIN-RATER (rater fixed effects; SE clustered by rater; pools linked by repeated controls)\n")
cat(sprintf("  AI vs positive controls: %+.3f (SE %.3f)\n", coef(fe_mod)["source_f::ai"], se(fe_mod)["source_f::ai"]))
cat(sprintf("  AI vs negative controls: %+.3f (SE %.3f)\n", coef(fe_neg)["source_f::ai"], se(fe_neg)["source_f::ai"]))
cat("  Two-way FE adjusted flag precision by source:\n"); print(as.data.frame(delta_adj), row.names = FALSE)
cat("\nSENSITIVITY (drop disengaged raters)\n")
for (k in c("ai", "human", "pos", "neg"))
  cat(sprintf("  %-6s : %s  [%s, %s]\n", k, f3(point_eng[k]), f3(ci_eng[1, k]), f3(ci_eng[2, k])))
cat(sprintf("  Krippendorff alpha (AI, 4-way), engaged only: %s\n\n", f3(alpha_ai_eng)))
cat("QUALITY OF THE VALID AI FLAGS\n")
cat(sprintf("  importance-weighted precision: %s | should-address among valid: %s\n", f3(iw_precision), f3(q_by_source$should_valid[1])))
cat(sprintf("  mechanism right among valid: %s | partly: %s | no: %s\n", f3(q_by_source$mech_yes_valid[1]), f3(q_by_source$mech_partly_valid[1]), f3(q_by_source$mech_no_valid[1])))
cat(sprintf("  method-required Yes: AI %s | human %s | pos ctrl %s | neg ctrl %s\n", f3(q_by_source$method_req_yes[1]), f3(q_by_source$method_req_yes[2]), f3(q_by_source$method_req_yes[3]), f3(q_by_source$method_req_yes[4])))
cat(sprintf("  flags with majority Valid: %s | at least half Valid: %s | unanimous: %s\n\n", f3(share_flags_majority_valid), f3(share_flags_half_valid), f3(share_flags_unanimous)))
cat("REFEREE-REQUESTED ADDITIONS\n")
cat(sprintf("  precision conditional on judged (Can't judge dropped): AI %s | human %s | pos %s | neg %s\n",
            f3(cond_all["ai"]), f3(cond_all["human"]), f3(cond_all["pos"]), f3(cond_all["neg"])))
cat(sprintf("  two-way (rater x flag) bootstrap 95%% CI for delta_A: [%s, %s]\n", f3(ci_twoway_ai[1]), f3(ci_twoway_ai[2])))
cat(sprintf("  Gwet AC1 (4-way): AI %s | all %s ; binary: AI %s\n\n", f3(ac1_ai), f3(ac1_all), f3(ac1_ai_bin)))
cat("AGREEMENT\n")
cat(sprintf("  Krippendorff alpha (4-way): AI %s | all items %s ; binary Valid/not: AI %s | all %s\n", f3(alpha_ai), f3(alpha_all), f3(alpha_ai_bin), f3(alpha_all_bin)))
cat(sprintf("  mean pairwise agreement on 4-way label (AI): %s\n\n", f3(pw_ai)))
cat("CONFIDENCE vs VALIDITY (AI flags)\n"); print(as.data.frame(conf_valid), row.names = FALSE)
cat("\nBY POLICY (AI flags)\n"); print(as.data.frame(by_policy %>% select(-sector) %>% mutate(across(where(is.numeric), ~ round(.x, 2)))), row.names = FALSE)
cat("\nBY ECONOMIC VISIBILITY (AI flags)\n"); print(as.data.frame(by_vis %>% mutate(across(where(is.numeric), ~ round(.x, 2)))), row.names = FALSE)
cat("\nBY METHOD (AI flags)\n"); print(as.data.frame(by_method %>% mutate(across(where(is.numeric), ~ round(.x, 2)))), row.names = FALSE)
cat("\nBY RATER FIELD (AI flags)\n"); print(as.data.frame(by_field %>% mutate(across(where(is.numeric), ~ round(.x, 2)))), row.names = FALSE)
cat("\nRATER FIELD MATCHES A FLAG SUBFIELD (rough)\n"); print(as.data.frame(match_df %>% mutate(across(where(is.numeric), ~ round(.x, 2)))), row.names = FALSE)
cat("\nCONTROLS\n"); print(as.data.frame(ctrl_tab %>% select(control_id, source, expected, n_ratings, valid, not_supported, outside_scope, cant_judge) %>% mutate(across(where(is.numeric), ~ round(.x, 2)))), row.names = FALSE)
cat("\nRATERS\n"); print(as.data.frame(raters %>% select(rater_id, field, n_cant, share_valid, pos_ctrl, neg_ctrl, disengaged)), row.names = FALSE)
cat(sprintf("\nFree-text items saved: %d (data/analysis/freetext_coding.csv)\n", nrow(freetext)))
sink()
cat(readLines("output/tables/val_summary.txt"), sep = "\n")
