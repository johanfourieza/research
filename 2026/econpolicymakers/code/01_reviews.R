# ============================================================================
# Economics for policymakers (Fourie & Welker 2026)
# 01_reviews.R -- descriptives of the scored panel-of-specialists run.
#
# Reads:  data/reviews/expanded/<policy_id>_review.json   (16 aggregated reviews)
#         data/reviews/expanded_run/state.json             (cost ledger)
#         data/raw/policies/source_manifest.csv            (policy metadata)
#         data/raw/policies/policy_wiki/papers/<id>.md     (document length)
#         survey/expanded_flags_for_rating.csv             (which flags were rated)
# Writes: data/analysis/flags_all.csv, panels_all.csv, evidence_all.csv
#         output/tables/tab_policies.{tex,csv}, tab_review_run.txt
#         output/tables/fig_counts_reviews.tex (macros for paper/figures/fig2_study_flow.tex)
#         output/figures/figA1_panel_heatmap.{pdf,png}
#
# Run:  "/c/Program Files/R/R-4.5.2/bin/Rscript.exe" 01_reviews.R
# ============================================================================

suppressPackageStartupMessages({
  library(readr); library(dplyr); library(tidyr); library(stringr); library(purrr)
  library(ggplot2); library(jsonlite); library(kableExtra)
})

args <- commandArgs(trailingOnly = FALSE)
sp <- sub("--file=", "", args[grepl("--file=", args)])
code_dir <- if (length(sp)) dirname(normalizePath(sp[1], winslash = "/")) else getwd()
source(file.path(code_dir, "leap_theme.R"))
root <- resolve_submission_root(); setwd(root)
dir.create("data/analysis", showWarnings = FALSE, recursive = TRUE)
dir.create("output/tables", showWarnings = FALSE, recursive = TRUE)
dir.create("output/figures", showWarnings = FALSE, recursive = TRUE)

# --- metadata ---------------------------------------------------------------
manifest <- read_csv("data/raw/policies/source_manifest.csv", show_col_types = FALSE) %>%
  filter(role %in% c("core", "supplement", "benchmark_control"))

doc_words <- function(id) {
  f <- file.path("data/raw/policies/policy_wiki/papers", paste0(id, ".md"))
  if (!file.exists(f)) { warning("No policy text for ", id); return(NA_integer_) }
  txt <- readLines(f, warn = FALSE, encoding = "UTF-8")
  # drop the YAML front matter
  if (length(txt) && txt[1] == "---") { end <- which(txt == "---")[2]; if (!is.na(end)) txt <- txt[-(1:end)] }
  sum(str_count(txt, "\\S+"))
}
# port_tariff file has a different stem
word_file <- c(port_tariff_2025 = "port_tariff_methodology_2025", business_licensing_2025 = "business_licensing_full_2025")
manifest <- manifest %>%
  mutate(wiki_stem = coalesce(word_file[policy_id], policy_id),
         doc_words = map_int(wiki_stem, doc_words))

# --- flatten the aggregated reviews ------------------------------------------
files <- list.files("data/reviews/expanded", pattern = "_review\\.json$", full.names = TRUE)
read_review <- function(f) {
  d <- fromJSON(f, simplifyVector = FALSE)
  pid <- d$policy_id
  panel <- tibble(policy_id = pid,
                  subfield = map_chr(d$panel, "subfield"),
                  reason = map_chr(d$panel, ~ .x$reason %||% ""))
  flags <- imap_dfr(d$flags, function(fl, i) {
    ev <- fl$evidence
    ev_n <- if (is.null(ev)) 0L else length(ev)
    tibble(policy_id = pid, flag_index = i,
           flag_key = paste0(pid, ":", i),
           provision_anchor = fl$provision_anchor %||% "",
           provision = fl$provision %||% "",
           subfields = paste(unlist(fl$subfields), collapse = ";"),
           n_subfields = length(unlist(fl$subfields)),
           method = fl$method %||% "",
           claim = fl$claim %||% "",
           mechanism = fl$mechanism %||% "",
           evidence_strength = fl$evidence_strength %||% "",
           n_evidence = ev_n,
           disagreement = fl$disagreement %||% "",
           direction = fl$direction %||% "")
  })
  evidence <- imap_dfr(d$flags, function(fl, i) {
    ev <- fl$evidence
    if (is.null(ev) || !length(ev)) return(NULL)
    tibble(policy_id = pid, flag_index = i, flag_key = paste0(pid, ":", i),
           citation = map_chr(ev, ~ if (is.list(.x)) (.x$citation %||% "") else as.character(.x)),
           supports = map_chr(ev, ~ if (is.list(.x)) (.x$supports %||% "") else ""))
  })
  list(panel = panel, flags = flags, evidence = evidence)
}
revs <- map(files, read_review)
panels <- bind_rows(map(revs, "panel"))
flags  <- bind_rows(map(revs, "flags"))
evid   <- bind_rows(map(revs, "evidence"))

# which flags were rated in the survey (logical flag ids, source_flag_admin = "policy:index", 1-based)
rated <- read_csv("survey/expanded_flags_for_rating.csv", show_col_types = FALSE) %>%
  filter(source_admin == "ai") %>% distinct(flag_id, source_flag_admin)
stopifnot(all(rated$source_flag_admin %in% flags$flag_key))
flags <- flags %>% left_join(rated %>% rename(flag_key = source_flag_admin, survey_flag_id = flag_id), by = "flag_key") %>%
  mutate(rated = !is.na(survey_flag_id))
evid  <- evid %>% left_join(flags %>% select(flag_key, rated, survey_flag_id), by = "flag_key")

write_csv(flags,  "data/analysis/flags_all.csv")
write_csv(panels, "data/analysis/panels_all.csv")
write_csv(evid,   "data/analysis/evidence_all.csv")

# --- cost ledger ---------------------------------------------------------------
state <- fromJSON("data/reviews/expanded_run/state.json", simplifyVector = TRUE)
cost_total <- state$completed_cost_usd
n_policies <- n_distinct(flags$policy_id)
cost_per_policy <- cost_total / n_policies

# --- Table 1: the policies -------------------------------------------------------
by_policy <- flags %>% group_by(policy_id) %>%
  summarise(flags = n(), multi = sum(n_subfields > 1), evidence = sum(n_evidence), .groups = "drop")
panel_n <- panels %>% count(policy_id, name = "panel")
tab1 <- manifest %>% filter(policy_id %in% flags$policy_id) %>%
  left_join(panel_n, by = "policy_id") %>% left_join(by_policy, by = "policy_id") %>%
  mutate(vis = recode(economic_visibility, direct = "Direct", sectoral = "Sectoral", not_obvious = "Not obvious"),
         pub_date = as.Date(published),
         published = format(pub_date, "%d %b %Y"),
         kwords = round(doc_words / 1000, 1)) %>%
  arrange(desc(economic_visibility == "direct"), desc(economic_visibility == "sectoral"), pub_date) %>%
  select(policy_id, title, department, vis, published, kwords, panel, flags, multi, evidence, role)
write_csv(tab1, "output/tables/tab_policies.csv")

short_title <- c(
  labour_law_2025 = "Labour Law Amendment Bill",
  bela_admissions_2025 = "School admissions regulations",
  renal_dialysis_2026 = "Renal dialysis regulations",
  imt_roadmap_2025 = "Mobile spectrum (IMT) roadmap",
  energy_data_2026 = "Mandatory energy-data regulations",
  chrome_export_2025 = "Chrome-ore export control",
  capital_flow_2026 = "Capital flow management regulations",
  immigration_wp_2025 = "Citizenship and immigration white paper",
  port_tariff_2025 = "Port tariff methodology review",
  business_licensing_2025 = "Business Licensing Bill",
  ndc_2025 = "Second Nationally Determined Contribution",
  performers_2026 = "Performers deemed employees notice",
  small_vessel_2025 = "Small-vessel safety regulations",
  ai_policy_2026 = "National AI policy (withdrawn)",
  pie_2026 = "Eviction (PIE) Amendment Bill",
  nhi_governance_2025 = "NHI Fund governance regulations",
  procurement_2026 = "Public procurement regulations")
short_dept <- function(x) x %>%
  str_replace("^Department of ", "") %>%
  str_replace("National Department of Health", "Health") %>%
  str_replace("Independent Communications Authority of South Africa", "ICASA") %>%
  str_replace("National Treasury and South African Reserve Bank", "Treasury and SARB") %>%
  str_replace("Ports Regulator of South Africa", "Ports Regulator") %>%
  str_replace("Trade Industry and Competition", "Trade, Industry and Competition") %>%
  str_replace("Forestry Fisheries and the Environment", "Forestry, Fisheries and Environment") %>%
  str_replace("Communications and Digital Technologies", "Communications and Digital Tech.")

tex1 <- tab1 %>% transmute(
  Policy = paste0(short_title[policy_id], if_else(role == "supplement", "$^{\\dagger}$", "")),
  Department = short_dept(department), Visibility = vis,
  `Words (000)` = kwords, Flags = flags, `Multi-field` = multi, Citations = evidence)
kbl(tex1, format = "latex", booktabs = TRUE, linesep = "", escape = FALSE, align = "lllrrrr",
    col.names = names(tex1)) %>%
  kable_styling(font_size = 9) %>% write_tabular("output/tables/tab_policies.tex")

# --- Counts for the TikZ study-flow diagram (paper/figures/fig2_study_flow.tex) -------
# Every number printed in that diagram comes from this block, so the figure cannot
# drift from the data.
frame <- read_csv("data/frame/frame_2025_2026.csv", show_col_types = FALSE)
spec_stop <- map_chr(readLines("data/reviews/expanded_run/specialists_results.jsonl", warn = FALSE),
                     ~ fromJSON(.x, simplifyVector = FALSE)$result$message$stop_reason %||% NA_character_)
raw_spec_files <- list.files("data/reviews/expanded_raw", pattern = "\\.json$", recursive = TRUE, full.names = TRUE) %>%
  str_subset("/specialists/")
n_raw_flags <- sum(map_int(raw_spec_files, ~ length(fromJSON(.x, simplifyVector = FALSE)$flags)))
audit <- read_csv("data/reviews/citation_audit.csv", show_col_types = FALSE)
in_run <- manifest %>% filter(policy_id %in% flags$policy_id)
vis_get <- function(v) sum(in_run$economic_visibility == v)
n_drafts <- sum(frame$instrument_type %in% c("draft_regulations", "draft_policy_or_white_paper", "draft_bill"))
n_core <- sum(in_run$role == "core")
counts_reviews <- list(
  nFrame = nrow(frame), nComment = sum(frame$comments_invited), nDrafts = n_drafts,
  nPolicies = n_policies, nCore = n_core, nSupplement = sum(in_run$role == "supplement"),
  nNotSelected = n_drafts - n_core,
  nDirect = vis_get("direct"), nSectoral = vis_get("sectoral"), nNotObvious = vis_get("not_obvious"),
  nFields = n_distinct(panels$subfield), nSpecialist = nrow(panels), nTruncated = sum(spec_stop == "max_tokens"),
  nRawFlags = n_raw_flags, nRetained = nrow(flags), nNotRetained = n_raw_flags - nrow(flags),
  nMulti = sum(flags$n_subfields > 1), nSingle = sum(flags$n_subfields == 1), nEvidence = nrow(evid),
  nRatedFlags = sum(flags$rated), nCitationsRated = sum(evid$rated), nCitationStringsRated = n_distinct(evid$citation[evid$rated]),
  costTotal = sprintf("%.2f", cost_total), costPerPolicy = sprintf("%.2f", cost_per_policy))
stopifnot(counts_reviews$nSpecialist == length(spec_stop))
write_tex_counts(counts_reviews, "output/tables/fig_counts_reviews.tex")

# --- Appendix Figure A1: field x policy panel heatmap -------------------------------------
# Discrete plum ramp for 1 to 5+ retained concerns; a convened field that contributed
# to no retained concern is an outlined white tile, not a pale fill. Rows are grouped
# by pre-assigned economic visibility; the two policies whose specialist concerns were
# retained unmerged carry a dagger.
subfield_label <- c(regulation = "Regulation", development = "Development", io = "Industrial organisation",
  lawecon = "Law and economics", polecon = "Political economy", labour = "Labour", inequality = "Inequality",
  marketdesign = "Market design", public = "Public economics", fiscalfed = "Fiscal federalism", digital = "Digital",
  energy = "Energy", finance = "Finance", micro = "Microeconomic theory", environ = "Environmental",
  behavioural = "Behavioural", indpolicy = "Industrial policy", migration = "Migration", health = "Health",
  trade = "International trade", urban = "Urban", procurement = "Procurement", growth = "Growth",
  education = "Education", openmacro = "Open-economy macro", monetary = "Monetary", macrofiscal = "Macro-fiscal",
  housing = "Housing", crime = "Economics of crime", land = "Land")
contrib <- flags %>% separate_rows(subfields, sep = ";") %>% filter(subfields != "") %>%
  count(policy_id, subfield = subfields, name = "n_flags")
unmerged <- c("ndc_2025", "imt_roadmap_2025")
pol_meta <- manifest %>% filter(policy_id %in% panels$policy_id) %>%
  left_join(flags %>% count(policy_id, name = "n_pol"), by = "policy_id") %>%
  mutate(vis_f = factor(recode(economic_visibility, direct = "Direct", sectoral = "Sectoral", not_obvious = "Not obvious"),
                        levels = c("Direct", "Sectoral", "Not obvious")),
         row_lab = sprintf("%s%s  (%d)", short_title[policy_id], if_else(policy_id %in% unmerged, "†", ""), n_pol)) %>%
  arrange(vis_f, as.Date(published))
sub_order <- panels %>% count(subfield, sort = TRUE) %>% pull(subfield)
heat <- panels %>% left_join(contrib, by = c("policy_id", "subfield")) %>%
  mutate(n_flags = replace_na(n_flags, 0L)) %>%
  left_join(pol_meta %>% select(policy_id, vis_f, row_lab), by = "policy_id") %>%
  mutate(subfield_f = factor(subfield_label[subfield], levels = subfield_label[sub_order]),
         policy_f = factor(row_lab, levels = rev(pol_meta$row_lab)),
         n_cat = factor(pmin(n_flags, 5L), levels = 0:5, labels = c("0", "1", "2", "3", "4", "5+")))
ramp_vals <- c("0" = "#FFFFFF", "1" = LEAP_PLUM_RAMP[1], "2" = LEAP_PLUM_RAMP[2], "3" = LEAP_PLUM_RAMP[3],
               "4" = LEAP_PLUM_RAMP[4], "5+" = LEAP_PLUM_RAMP[5])
figA1 <- ggplot(heat, aes(x = subfield_f, y = policy_f)) +
  geom_tile(aes(fill = n_cat), colour = "white", linewidth = 0.8, width = 0.94, height = 0.88) +
  geom_tile(data = heat %>% filter(n_flags == 0), fill = "white", colour = "#5C2346", linewidth = 0.35,
            width = 0.84, height = 0.78) +
  facet_grid(rows = vars(vis_f), scales = "free_y", space = "free_y", switch = "y") +
  scale_fill_manual(values = ramp_vals, breaks = c("1", "2", "3", "4", "5+", "0"),
                    labels = c("1", "2", "3", "4", "5 or more", "Convened, no retained concern"),
                    name = "Retained concerns the field contributed to") +
  guides(fill = guide_legend(nrow = 1, override.aes = list(colour = c(NA, NA, NA, NA, NA, "#5C2346"), linewidth = 0.4))) +
  labs(x = NULL, y = NULL) +
  theme_leap() +
  theme(axis.text.x = element_text(angle = 50, hjust = 1, size = 8), axis.text.y = element_text(size = 8.5),
        panel.grid.major.y = element_blank(), axis.line.x.bottom = element_blank(),
        axis.line.y.left = element_blank(), axis.ticks = element_blank(),
        strip.placement = "outside",
        strip.text.y.left = element_text(angle = 0, hjust = 1, size = 8.5, face = "bold", colour = "#5C2346"),
        panel.spacing.y = unit(7, "pt"),
        legend.position = "bottom", legend.title = element_text(size = 8.5), legend.text = element_text(size = 8.5),
        legend.key.size = unit(10, "pt"), legend.margin = margin(t = 2))
save_leap_fig("output/figures/figA1_panel_heatmap.png", figA1, width = 10, height = 5.625)

# --- run summary ------------------------------------------------------------------
sink("output/tables/tab_review_run.txt")
cat("PANEL-OF-SPECIALISTS RUN: DESCRIPTIVES\n=====================================\n")
cat(sprintf("Policies reviewed: %d (15 in-window + 1 pre-window supplement)\n", n_policies))
cat(sprintf("Specialist reviews: %d  | distinct subfields convened: %d\n", nrow(panels), n_distinct(panels$subfield)))
cat(sprintf("Retained flags: %d  | raised by >1 subfield: %d (%.0f%%)\n", nrow(flags), sum(flags$n_subfields > 1),
            100 * mean(flags$n_subfields > 1)))
cat(sprintf("Evidence entries (citations): %d  | flags with no citation: %d\n", nrow(evid), sum(flags$n_evidence == 0)))
cat(sprintf("Flags rated in the survey: %d  | citations attached to rated flags: %d\n",
            sum(flags$rated), sum(evid$rated)))
cat(sprintf("Actual Batch API cost: US$%.2f  | per policy: US$%.2f\n", cost_total, cost_per_policy))
cat(sprintf("Median document length: %.0f words\n", median(manifest$doc_words[manifest$policy_id %in% flags$policy_id], na.rm = TRUE)))
cat("\nFlags by method:\n"); print(as.data.frame(flags %>% count(method, sort = TRUE)), row.names = FALSE)
cat("\nFlags by evidence strength:\n"); print(as.data.frame(flags %>% count(evidence_strength, sort = TRUE)), row.names = FALSE)
cat("\nSubfields most often convened:\n"); print(as.data.frame(panels %>% count(subfield, sort = TRUE)), row.names = FALSE)
cat("\nPer policy:\n"); print(as.data.frame(tab1 %>% select(policy_id, vis, kwords, flags, multi, evidence)), row.names = FALSE)
sink()
cat(readLines("output/tables/tab_review_run.txt"), sep = "\n")
