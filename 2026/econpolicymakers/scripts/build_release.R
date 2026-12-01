# Rebuild the public release/ package from submission/. Idempotent.
#
# Copies the public subset of the replication material (sampling frame, policy
# manifest, model review outputs, citation audits, anonymised survey ratings,
# analysis datasets, frozen instrument, analysis and runner code, protocol and
# codebook, survey instrument, output tables and figures) into release/.
#
# Excluded: policy PDFs and converted policy text, raw HTML, the raw Google Forms
# survey exports (timestamps and unrestricted columns), flag-writer packets and
# returned Word forms, recruitment material, ethics correspondence and proposal,
# LaTeX build files, credential files and editorial tooling.
#
# Anonymisation applied to the staged survey files:
#   data/analysis/raters.csv           drops timestamp, raw field text, secondary field, open answers
#   data/analysis/ratings_long.csv     drops per-item comment rows
#   data/analysis/freetext_coding.csv  keeps category codes only (no verbatim text)
# The build stops if any verbatim respondent answer or comment remains anywhere.
#
# Run from any working directory:
#   "/c/Program Files/R/R-4.5.2/bin/Rscript.exe" release/scripts/build_release.R

suppressPackageStartupMessages({
  library(readr)
  library(dplyr)
  library(stringr)
})

# --- locate roots -------------------------------------------------------------
script_dir <- tryCatch({
  args <- commandArgs(trailingOnly = FALSE)
  sp <- sub("--file=", "", args[grepl("--file=", args)])
  if (length(sp) > 0) dirname(normalizePath(sp[1], winslash = "/")) else
    tryCatch(dirname(rstudioapi::getSourceEditorContext()$path), error = function(e) getwd())
}, error = function(e) getwd())

release_root    <- normalizePath(file.path(script_dir, ".."), winslash = "/")
project_root    <- normalizePath(file.path(release_root, ".."), winslash = "/")
submission_root <- file.path(project_root, "submission")
stopifnot(dir.exists(submission_root), basename(release_root) == "release")

S <- function(...) file.path(submission_root, ...)
R <- function(...) file.path(release_root, ...)

# --- clean the managed folders (README.md, LICENSE and scripts/ are kept) -------
managed <- c("code", "data", "docs", "instrument", "survey", "output", "paper")
for (d in managed) unlink(R(d), recursive = TRUE, force = TRUE)

n_copied <- 0L
copy_files <- function(from, to_dir) {
  from <- from[file.exists(from) & !dir.exists(from)]
  if (!length(from)) return(invisible(0L))
  dir.create(to_dir, recursive = TRUE, showWarnings = FALSE)
  ok <- file.copy(from, to_dir, overwrite = TRUE, copy.date = TRUE)
  if (!all(ok)) stop("Copy failed: ", paste(from[!ok], collapse = ", "))
  n_copied <<- n_copied + length(from)
  invisible(length(from))
}
# copy files in a submission folder matching a pattern into the same relative folder
copy_rel <- function(rel_dir, pattern = NULL, exclude = NULL, to_rel = rel_dir) {
  f <- list.files(S(rel_dir), pattern = pattern, full.names = TRUE)
  f <- f[!dir.exists(f)]
  if (!is.null(exclude)) f <- f[!str_detect(basename(f), exclude)]
  copy_files(f, R(to_rel))
}

# --- 1. sampling frame and policy manifest ------------------------------------
copy_rel("data/frame", "^(frame.*\\.csv|frame_notes\\.md|frame_2025_2026_summary\\.md)$")
# Policy PDFs are not redistributed. The manifest gives title, department, gazette
# number, publication date and the gov.za source and document URLs.
copy_files(S("data/raw/policies/source_manifest.csv"), R("data/raw/policies"))
copy_files(S("data/raw/policies/policy_metadata_overrides.json"), R("data/raw/policies"))

# --- 2. review outputs ----------------------------------------------------------
copy_rel("data/reviews", "^(aipolicy_review\\.json|pie_2026_review\\.json|citation_audit\\.csv|expanded_flag_audit\\.csv|release_sample_source_check\\.csv|second_provider_console\\.log)$")
copy_rel("data/reviews/expanded", "_review\\.json$")
copy_rel("data/reviews/expanded_benchmark", "_review\\.json$")
copy_rel("data/reviews/pie_2026")
copy_rel("data/reviews/pilot_v2")
for (run in c("expanded_run", "expanded_run_benchmark")) copy_rel(file.path("data/reviews", run))
# Parsed scoping and specialist outputs per policy (the pre-aggregation record).
# The *_api.json files duplicate the batch results in expanded_run*/ and are omitted.
for (raw in c("expanded_raw", "expanded_raw_benchmark")) {
  for (pol in list.dirs(S("data/reviews", raw), recursive = FALSE, full.names = FALSE)) {
    copy_rel(file.path("data/reviews", raw, pol), "^scoping\\.json$")
    copy_rel(file.path("data/reviews", raw, pol, "specialists"), "\\.json$")
  }
}
# Second provider (GPT via Codex CLI): parsed JSON, raw final message, prompts, logs.
# Event streams (*.events.jsonl) and empty stderr files are omitted.
copy_rel("data/reviews/second_provider", "^(run_log\\.csv|run_record\\.md|codex_command\\.txt)$")
for (pol in list.dirs(S("data/reviews/second_provider"), recursive = FALSE, full.names = FALSE)) {
  copy_rel(file.path("data/reviews/second_provider", pol), "\\.(json|raw\\.txt)$")
  copy_rel(file.path("data/reviews/second_provider", pol, "prompts"), "\\.md$")
}

# --- 3. ratings inputs (controls, presentation edits, human-written concerns) ---
copy_rel("data/ratings", "^(controls|ai_presentation_overrides)\\.json$")
copy_rel("data/ratings/human_flags", "^(econ_[0-9]+\\.json|presentation_overrides\\.json|TEMPLATE\\.json)$")

# --- 4. analysis datasets -------------------------------------------------------
copy_rel("data/analysis", "\\.(csv|txt|bib)$")
copy_rel("data/analysis/evidence_audit_2026_09_09", "\\.(csv|md)$")
copy_rel("data/analysis/kris", "^(REPORT\\.md|scorecard\\.(json|md)|ADJUDICATION\\.md|chimeric_references\\.md|fake_references\\.md|disagreements\\.md|kris_all_kris_annotated\\.bib|reconciliation\\.json|refs\\.json)$")

# --- 5. instrument, code, docs --------------------------------------------------
copy_rel("instrument", "\\.(md|json)$")
code_keep <- c("00_run.R", "01_reviews.R", "02_validation.R", "calibration.R", "pipeline.R",
               "leap_theme.R", "prepare_source_documents.R", "finish_evidence_audit.R",
               "scrape_gazette_frame.py", "run_expanded_reviews.mjs", "run_benchmark_review.mjs",
               "run_codex_second_provider.py", "validate_expanded_reviews.js", "validate_pilot_reviews.js",
               "init_expanded_flag_audit.js", "audit_release_sample.js", "mark_release_sample_audit.js",
               "build_kris_bib.py", "build_kris_prompts.py", "build_kris_challenge.py")
copy_files(S("code", code_keep), R("code"))
copy_rel("docs", "^(protocol\\.md|protocol_amendment_.*\\.md|CODEBOOK\\.md)$")
copy_rel("docs/recall_benchmarks", "\\.(csv|md)$")
copy_rel("paper/figures", "\\.tex$")

# --- 6. survey instrument -------------------------------------------------------
copy_files(S("ethics", c("survey_questionnaire.pdf", "consent_form_v2.pdf")), R("survey"))
copy_files(S("survey", "expanded_flags_for_rating.csv"), R("survey"))

# --- 7. output tables and figures -----------------------------------------------
copy_rel("output/tables", "\\.(csv|tex|txt)$")
copy_rel("output/figures", "\\.(pdf|png)$")

# --- 8. anonymisation of survey-derived files -------------------------------------
# The consent form states that the public dataset contains only the ratings and the
# broad field of economics. All respondent free text is therefore removed:
#   raters.csv          drop timestamp, raw field text, secondary field, both open answers
#   ratings_long.csv    drop the optional per-item comment rows (dimension == "comment")
#   freetext_coding.csv keep the coded categories only; drop the verbatim text
free_text_cols <- c("timestamp", "field_raw", "field2_raw", "field2", "missing_text", "purpose_text", "comment", "text", "note")

raters <- read_csv(R("data/analysis/raters.csv"), show_col_types = FALSE, col_types = cols(.default = "c")) %>%
  select(-any_of(free_text_cols))
write_csv(raters, R("data/analysis/raters.csv"), na = "NA")

rl <- read_csv(R("data/analysis/ratings_long.csv"), show_col_types = FALSE, col_types = cols(.default = "c")) %>%
  filter(dimension != "comment") %>% select(-any_of(free_text_cols))
write_csv(rl, R("data/analysis/ratings_long.csv"), na = "NA")

rw <- read_csv(R("data/analysis/ratings_wide.csv"), show_col_types = FALSE, col_types = cols(.default = "c")) %>%
  select(-any_of(free_text_cols))
write_csv(rw, R("data/analysis/ratings_wide.csv"), na = "NA")

ft <- read_csv(R("data/analysis/freetext_coding.csv"), show_col_types = FALSE, col_types = cols(.default = "c")) %>%
  select(rater_id, field, item, flag_id, starts_with("code_"))
write_csv(ft, R("data/analysis/freetext_coding.csv"), na = "NA")

# Guard: no verbatim respondent text may remain anywhere in the release. Every
# open answer and comment of 25+ characters from the working files is searched for.
src_raters <- read_csv(S("data/analysis/raters.csv"), show_col_types = FALSE, col_types = cols(.default = "c"))
src_long   <- read_csv(S("data/analysis/ratings_long.csv"), show_col_types = FALSE, col_types = cols(.default = "c"))
verbatim <- c(src_raters$missing_text, src_raters$purpose_text, src_long$answer[src_long$dimension == "comment"])
verbatim <- unique(str_squish(verbatim[!is.na(verbatim)]))
verbatim <- verbatim[nchar(verbatim) >= 25]
probes <- str_sub(verbatim, 1, 40)

# Local machine paths (user profile, Dropbox root) in run records and audit files.
sep <- "(?:\\\\\\\\|\\\\|/)+"   # one or more of: escaped backslash, backslash, slash
path_rules <- c(
  setNames("codex", paste0("C:", sep, "Users", sep, "[^\\\\/\"]+", sep, "AppData", sep, "Roaming", sep, "npm", sep, "codex\\.CMD")),
  setNames("", paste0("C:", sep, "Users", sep, "[^\\\\/\"]+", sep, "Dropbox", sep, "0Claude0", sep, "1Research", sep, "FourieWelker_Policy", sep)))
for (f in list.files(release_root, pattern = "\\.(md|json|jsonl|txt|csv|bib)$", recursive = TRUE, full.names = TRUE)) {
  x <- read_file(f)
  y <- x
  for (p in names(path_rules)) y <- str_replace_all(y, regex(p, ignore_case = TRUE), path_rules[[p]])
  if (!identical(x, y)) write_file(y, f)
}

# Google Forms response and edit links (protocol §8) are not published, so the
# closed forms cannot receive further submissions and the edit URL is not exposed.
for (f in list.files(R("docs"), pattern = "\\.md$", full.names = TRUE)) {
  x <- read_file(f)
  y <- str_replace_all(x, "https://docs\\.google\\.com/forms/[A-Za-z0-9_/.-]+", "[Google Forms link withheld from the public release]")
  if (!identical(x, y)) write_file(y, f)
}

# --- 9. checks --------------------------------------------------------------------
all_files <- list.files(release_root, recursive = TRUE, full.names = TRUE)
sizes <- file.size(all_files)
if (any(sizes > 50 * 1024^2)) stop("File over 50 MB: ", paste(all_files[sizes > 50 * 1024^2], collapse = ", "))
bad_ext <- all_files[str_detect(all_files, "\\.(aux|log|out|pyc|docx)$") & !str_detect(all_files, "second_provider_console\\.log$")]
if (length(bad_ext)) stop("Build artefacts staged: ", paste(bad_ext, collapse = ", "))
if (any(str_detect(all_files, "/data/raw/policies/.*\\.pdf$"))) stop("Policy PDF staged.")

# Secret and personal-data scan over every staged text file.
text_files <- all_files[!str_detect(all_files, "\\.(pdf|png)$")]
patterns <- c(api_key = "sk-ant-[A-Za-z0-9_-]{20,}|sk-[A-Za-z0-9]{32,}|gho_[A-Za-z0-9]{20,}|AKIA[0-9A-Z]{16}",
              email = "[A-Za-z0-9._%+-]+@[A-Za-z0-9.-]+\\.[A-Za-z]{2,}",
              ipv4 = "\\b(?:[0-9]{1,3}\\.){3}[0-9]{1,3}\\b")
hits <- list()
for (f in text_files) {
  x <- tryCatch(readLines(f, warn = FALSE, encoding = "UTF-8"), error = function(e) character())
  for (p in names(patterns)) {
    m <- unique(unlist(str_extract_all(x, patterns[[p]])))
    if (length(m)) hits[[length(hits) + 1]] <- tibble(file = str_remove(f, paste0(release_root, "/")), type = p, match = m)
  }
}
hits <- bind_rows(hits)

# Verbatim respondent text check (probes built in section 8).
leaks <- list()
for (f in text_files) {
  x <- str_squish(paste(tryCatch(readLines(f, warn = FALSE, encoding = "UTF-8"), error = function(e) character()), collapse = " "))
  found <- probes[str_detect(x, fixed(probes))]
  if (length(found)) leaks[[length(leaks) + 1]] <- tibble(file = str_remove(f, paste0(release_root, "/")), probe = found)
}
leaks <- bind_rows(leaks)
if (nrow(leaks)) stop("Verbatim respondent text found in the release:\n", paste(capture.output(print(as.data.frame(leaks))), collapse = "\n"))
cat(sprintf("Verbatim respondent text check: %d probes, 0 matches.\n", length(probes)))
if (nrow(hits) && any(hits$type == "api_key")) stop("Possible API key staged:\n", paste(capture.output(print(filter(hits, type == "api_key"))), collapse = "\n"))

cat(sprintf("Copied %d files. Release now holds %d files, %.1f MB.\n",
            n_copied, length(all_files), sum(sizes) / 1024^2))
if (nrow(hits)) {
  cat("Pattern hits for manual review (emails / IP-like strings):\n")
  print(as.data.frame(hits), row.names = FALSE)
}
