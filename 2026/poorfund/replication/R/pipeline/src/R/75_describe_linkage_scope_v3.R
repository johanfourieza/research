local({
 a<-grep('^--file=',commandArgs(FALSE),value=TRUE)
 p<-if(length(a))dirname(normalizePath(sub('^--file=','',a[1]),winslash='/',mustWork=FALSE)) else getwd()
 candidates<-c(file.path(Sys.getenv('CHURCH_CREDIT_ROOT'),'src/R/config_v3.R'),file.path(p,'config_v3.R'),file.path(p,'src/R/config_v3.R'),file.path(getwd(),'src/R/config_v3.R'))
 hit<-candidates[file.exists(candidates)];if(!length(hit))stop('Cannot find config_v3.R; set CHURCH_CREDIT_ROOT.')
 source(hit[1],local=.GlobalEnv)
})
source('src/R/text_keys_v3.R')
# =====================================================================================
# 75_describe_linkage_scope_v3.R -- scope of the register-census linkage and a profile
#                                    of the linked borrowers
#
# Purpose. Describes which loan-register entries are linked to census (opgaaf)
# households, how the 213 linked households shrink to the 58 with timing support and
# the 55 in the primary overlap sample of the frozen v1 design, and how linked and
# unlinked borrowers differ (loan size, takeovers, probate references, women). It also
# assembles worked-example timelines (register, ledger, census) for the eight
# highest-scoring households and three named dossiers (Cleeff, van den Brink, Raats).
# Writes LINKAGE_SCOPE_REPORT.md. Descriptive only: no model is estimated.
#
# Pipeline position. Not in the ledger run order of PIPELINE_MANIFEST_v3.csv and not
# called by 76_run_ledger_pipeline_v3.R (whose guard protects 7[45]* scripts and
# linkage outputs). It does not use the v3 ledger build: it reads the frozen v0/v1
# linkage and design products of the household project (scripts 20-43 in src/R) and
# the archive_v2 ledger transcription. Run it on its own.
#
# Inputs (relative to the project root found by v3_root in utils.R):
#   Loans.xlsx, sheet 'Loans to Individuals (Alph.)'      the register, 800 entries
#   output/data/v0/loan_events_with_panel_linkage_v0.csv  frozen linkage, per entry
#   output/data/v0/compiled_borrower_linkage_status_summary_v0.csv
#   output/data/v0/structural_missingness_v0.csv.gz (path in econometric_design_v1.yml)
#   output/data/v1/econometric_harmonized_panel_v1.csv.gz  census household panel
#   output/data/v1/econometric_risk_sets_v1.csv.gz
#   output/data/v1/econometric_preliminary_design_weights_v1.csv.gz
#   config/econometric_design_v1.yml, config/outcome_harmonization_v1.yml
#   output/data/archive_v2/church_archive_docx_rows_v2.csv.gz (ledger transcription),
#     church_archive_event_audit_v2.csv, church_archive_event_candidates_v2.csv
#   Code read as data: src/R/43_describe_recipient_selection.R (a block is evaluated),
#     src/R/59_build_risk_set_outcomes_v2.R and 33_build_risk_set_outcomes.R (single
#     assignments evaluated), 57_build_harmonized_outcomes_v2.R (line numbers quoted).
#   Helpers: src/R/utils.R, src/R/v2_design_utils.R.
# Outputs (output/data/v3/): linkage_scope_comparison_v3.csv,
#   timing_rule_attrition_v3.csv, index_construction_v3.csv,
#   recipient_farm_profile_v3.csv, traced_household_candidates_v3.csv,
#   LINKAGE_SCOPE_REPORT.md.
#
# Run: Rscript src/R/75_describe_linkage_scope_v3.R [--refresh-created-v3]
#   Stops if any output exists unless --refresh-created-v3 is given. No seed is used
#   and ties are broken by IDs, so the run is deterministic.
# Packages: dplyr, tidyr, purrr, stringr, readr, readxl, yaml.
# Amounts: register guilders / 3 before 1 January 1744 and / 2.4 from then =
#   rixdollars (the 1744 unit-of-account change; see 76_build_real_series_v3.R).
#
# LIMITATION: linkage is selective and every comparison is descriptive; sex is coded
#   from names and register wording; census characteristics may post-date borrowing;
#   ledger rows attached by exact account name need homonym review (see the report).
# =====================================================================================
# Descriptive only. Run from project root; no models, package installation or
# writes to existing artifacts unless --refresh-created-v3 is passed. Outputs are written last.
source(file.path("src", "R", "utils.R"))
source(file.path("src", "R", "v2_design_utils.R"))
suppressPackageStartupMessages({library(dplyr); library(tidyr); library(purrr); library(stringr)})
stopifnot(requireNamespace("readxl", quietly = TRUE), requireNamespace("yaml", quietly = TRUE))
root <- v3_root
out <- file.path(root, "output/data/v3")
targets <- c("linkage_scope_comparison_v3.csv", "timing_rule_attrition_v3.csv",
             "index_construction_v3.csv", "recipient_farm_profile_v3.csv",
             "traced_household_candidates_v3.csv", "LINKAGE_SCOPE_REPORT.md")
if (any(file.exists(file.path(out, targets))) && !"--refresh-created-v3" %in% commandArgs(TRUE)) stop("Refusing to overwrite an existing output.")
# Helpers: present() = non-missing and non-blank; q() = quantile ignoring NA;
# period() = political regime of a year (to 1794 VOC; 1795-1805 First British and
# Batavian; 1806-1829 British); key() = lower-case ASCII key for exact name matching.
read <- function(p) readr::read_csv(file.path(root,p), show_col_types=FALSE, guess_max=Inf)
present <- function(x) !is.na(x) & nzchar(trimws(x))
q <- function(x,p=.5) if(all(is.na(x))) NA_real_ else unname(quantile(x,p,na.rm=TRUE))
collapse <- function(x) paste(unique(x[present(x)]),collapse=" | ")
period <- function(y) case_when(is.na(y)~"undated",y<=1794~"to 1794",y<=1805~"1795-1805",TRUE~"1806-1829")
key <- function(x) str_squish(str_replace_all(tolower(ascii_v3(x)),"[^a-z0-9]+"," "))
# Frozen register-to-census linkage (one row per register entry) and the workbook.
events <- read("output/data/v0/loan_events_with_panel_linkage_v0.csv")
loans <- readxl::read_excel(file.path(root,"Loans.xlsx"),sheet="Loans to Individuals (Alph.)",col_types="text")
stopifnot(nrow(loans)==nrow(events),!anyDuplicated(events$raw_loan_row_id))
# Check original workbook strings against the frozen extraction, by source row.
source_row <- as.integer(sub("loan_raw_alpha_", "", events$raw_loan_row_id))
for (pair in list(c("MOOC 8","probate_reference_raw"),c("NOTES","notes_raw"),c("REF","archive_reference_raw"))) {
  stopifnot(identical(as.character(loans[[pair[1]]][source_row]),as.character(events[[pair[2]]])))
}
# Dated entries to 1829 (797 of 800). Linkage status collapses the frozen classes
# into three groups. Loan size in rixdollars: /3 before 1744, /2.4 from 1744.
# Sex coding (the register has no sex field): woman_explicit = 'weduwe'/'widow' in the
# first names, or a husband's name that differs from the borrower's own name;
# woman_name = one of the listed female given names. The joint loan 'Johanna, Maria
# en Evert' is mixed; Sirke, Rutgard and '(Unknown)' are ambiguous (authors' coding).
# Repeat entries share a compiled borrower ID (else an exact normalised name).
# LIMITATION: sex inferred from names is unreliable; the report says so.
dated <- events |> filter(!is.na(loan_year),loan_year<=1829) |>
  mutate(linkage_status=case_when(final_linkage_status=="accepted_jacques_manual_supported"~"linked to a census household",
    final_linkage_status=="verified_but_no_uploaded_source_observation"~"verified person but no census observation",TRUE~"not linked"),
    loan_unit_divisor=if_else(loan_year<1744,3,2.4),loan_amount_rd=loan_amount_numeric/loan_unit_divisor,loan_size_period=case_when(loan_year<1744~"to 1743",loan_year<=1794~"1744-1794",TRUE~"1795-1829"),regime=period(loan_year),decade=paste0(floor(loan_year/10)*10,"s"),
    takeover=present(takes_over_debt_of_raw),probate=present(probate_reference_raw),
    woman_explicit=str_detect(coalesce(first_names_raw,""),regex("weduw|widow",ignore_case=TRUE)) | (present(husband_name_raw) & key(husband_name_raw)!=key(borrower_name_constructed)),
    woman_name=str_detect(coalesce(first_names_raw,""),"^(Alletta|Anna|Barbara|Beatrix|Catharina|Christina|Dirkje|Elisabeth|Elizabeth|Magdalena|Margaretha|Sara|Rachel|Sophia|Cornelia|Martha|Petronella|Wilhelmina|Eva|Geertruij|Helena|Hendrina|Hester|Jacomina|Johanna|Judit|Maria|Neeltje|Susanna)( |$)"),
    mixed_joint=str_detect(coalesce(first_names_raw,""),"Johanna, Maria en Evert"),
    woman_coded=(woman_explicit|woman_name)&!mixed_joint,
    gender_ambiguous=mixed_joint | (first_names_raw %in% c("Sirke","Rutgard","(Unknown)") & !woman_explicit),
    repeat_key=coalesce(loan_event_id,paste0("unmapped_name:",borrower_name_ordered_key))) |>
  add_count(repeat_key,name="repeat_entries")
# Summaries by linkage status: all dated entries, monetary period and decade.
scope_summary <- function(x,dimension) x |> group_by(linkage_status,stratum=.data[[dimension]]) |>
  summarise(entries=n(),amount_q25=q(loan_amount_rd,.25),amount_median=q(loan_amount_rd),amount_q75=q(loan_amount_rd,.75),
    share_takeover=mean(takeover),share_probate=mean(probate),share_women=mean(woman_coded),
    share_women_explicit=mean(woman_explicit & !mixed_joint),gender_ambiguous_n=sum(gender_ambiguous),
    share_repeat_entries=mean(repeat_entries>1),.groups="drop") |> mutate(row_type="summary",dimension=dimension,amount_unit="rixdollars")
scope <- bind_rows(scope_summary(mutate(dated,all="all dated"),"all"),scope_summary(dated,"loan_size_period"),scope_summary(dated,"decade"))

# Census side: the frozen v1 harmonised panel, safe-seed segments only. 'structural'
# is not used directly in this file: the block of script 43 evaluated below needs it.
panel <- read("output/data/v1/econometric_harmonized_panel_v1.csv.gz")
structural <- read(yaml::read_yaml(file.path(root,"config/econometric_design_v1.yml"))$inputs$structural_missingness)
panel_safe <- panel |> filter(present(panel_id_safe_seed))
# FRAGILE: the block is found by two regexes (its first and last lines) and evaluated
# in the global environment. An edit to script 43 that changes those lines or the
# names it uses (panel_safe, structural) breaks or silently changes this step. The
# block defines is_recorded() and adds panel_safe$basket_wealth.
# Evaluate only the descriptive wealth-basket block, verbatim from script 43.
# This excludes all setup, regressions and writes in that script.
selection_lines <- readLines(file.path(root,"src/R/43_describe_recipient_selection.R"),warn=FALSE)
b_start <- grep("^BASKET_PRICES <-",selection_lines)
b_end <- grep("^panel_safe\\$basket_wealth\\[!basket_valid\\]",selection_lines)
stopifnot(length(b_start)==1,length(b_end)==1)
eval(parse(text=selection_lines[b_start:b_end]))
# Household characteristics compared (field names of the frozen v1 harmonised panel).
characteristics <- c(basket_wealth="basket_wealth",grain_reaped="grain_output_total_volume__quality_screened_zero",
  grain_sown="grain_seed_total_volume__quality_screened_zero",wine="wine_volume_leggers",
  cattle="cattle_total_harmonized__quality_screened_zero",horses="horses_total_harmonized__quality_screened_zero",
  sheep="sheep_total",vines="vines_total",enslaved_people="enslaved_people_total_harmonized__quality_screened_zero",
  settler_household_members="settler_household_members_form_specific__quality_screened_zero")
# The 213 linked households (treatment_ever_verified). in_58 = treated member of a
# risk set (timing rule met); in_55 = primary_overlap_eligible in the frozen design
# weights. 'reason' gives one mutually exclusive primary reason for leaving, in the
# order listed; 1719-1749 is the gap in the surviving census (opgaaf) panel.
rec <- panel_safe |> filter(treatment_ever_verified)
risk <- read("output/data/v1/econometric_risk_sets_v1.csv.gz")
weights <- read("output/data/v1/econometric_preliminary_design_weights_v1.csv.gz")
timing_ids <- unique(risk$member_analysis_household_id[risk$member_role=="treated"])
primary_ids <- unique(weights$member_analysis_household_id[weights$member_role=="treated" & weights$primary_overlap_eligible])
hh <- rec |> group_by(analysis_household_id) |> summarise(first_loan_year=first(first_loan_year),
  loan_names=collapse(loan_names),n_census=n(),n_safe_segments=n_distinct(panel_id_safe_seed),
  census_before=sum(year<first_loan_year),census_after=sum(year>first_loan_year),
  census_before_6=sum(year<first_loan_year & year>=first_loan_year-6),
  census_after_6=sum(year>first_loan_year & year<=first_loan_year+6),.groups="drop") |>
  mutate(in_58=analysis_household_id %in% timing_ids,in_55=analysis_household_id %in% primary_ids,
    entry_in_census_gap=between(first_loan_year,1719,1749),
    simple_before_after=census_before>0 & census_after>0,
    reason=case_when(in_55~"included in 55",in_58~"no adequate comparison group",
      census_before==0 & census_after==0~"no census before or after entry",
      census_before==0~"no census before entry",census_after==0~"no census after entry",
      entry_in_census_gap~"entry falls in 1719-1749 gap; fails six-year support",
      census_before_6==0~"other: no census within six years before",
      census_after_6==0~"other: no census within six years after",
      TRUE~"other: pre/post observations on different safe segments"))
# Register entries of linked households, one row per household ID.
event_hh <- dated |> filter(linkage_status=="linked to a census household") |>
  separate_rows(jacques_household_ids,sep=" \\| ") |> mutate(analysis_household_id=paste0("JH:",jacques_household_ids))
first_events <- event_hh |> group_by(analysis_household_id) |> filter(loan_year==min(loan_year)) |>
  summarise(register_entry_year=min(loan_year),first_entry_amount=sum(loan_amount_rd),
    first_entry_takeover=any(takeover),first_entry_count=n(),.groups="drop")
# Nearest observation (either side); ties favour pre-entry, then stable tax ID.
nearest <- rec |> mutate(distance=abs(year-first_loan_year)) |>
  arrange(analysis_household_id,distance,year,tax_unit_id) |> group_by(analysis_household_id) |> slice_head(n=1) |> ungroup()
never <- panel_safe |> filter(!treatment_ever_verified)
# Wealth percentile: share (0-100) of never-verified households in the same census
# year whose basket wealth is at or below the borrower's.
nearest$wealth_percentile_same_year <- map2_dbl(nearest$year,nearest$basket_wealth,function(y,w) {
  ref <- never$basket_wealth[never$year==y & !is.na(never$basket_wealth)]
  if (!length(ref)||is.na(w)) NA_real_ else 100*mean(ref<=w)
})
hh <- hh |> left_join(first_events,by="analysis_household_id") |>
  left_join(nearest |> select(analysis_household_id,nearest_census_year=year,nearest_distance=distance,
    nearest_tax_unit_id=tax_unit_id,wealth_percentile_same_year,all_of(unname(characteristics))),by="analysis_household_id")
# Attrition counts and comparisons of in_58 and in_55 households with the rest. The
# wealth percentile is compared only where the nearest census is within six years.
attrition_counts <- hh |> count(reason,name="households") |> mutate(row_type="reason_count")
attrition_flags <- tibble(reason=c("entry in 1719-1749 gap (overlapping flag)","simple before-and-after rule", "six-year same-segment rule", "primary overlap"),
  households=c(sum(hh$entry_in_census_gap),sum(hh$simple_before_after),sum(hh$in_58),sum(hh$in_55)),row_type="flag_count")
compare_fields <- c("first_loan_year","first_entry_amount","first_entry_takeover","wealth_percentile_same_year",unname(characteristics))
comparison <- map_dfr(c("in_58","in_55"),function(stage) map_dfr(compare_fields,function(field) {
  hh |> filter(field!="wealth_percentile_same_year" | nearest_distance<=6) |> group_by(included=.data[[stage]]) |> summarise(households=n(),observed=sum(!is.na(.data[[field]])),
    mean=if(all(is.na(.data[[field]]))) NA_real_ else mean(.data[[field]],na.rm=TRUE),
    q25=q(as.numeric(.data[[field]]),.25),median=q(as.numeric(.data[[field]])),q75=q(as.numeric(.data[[field]]),.75),.groups="drop") |>
    mutate(row_type="characteristic_summary",stage=stage,variable=field)
}))
attrition <- bind_rows(mutate(hh,row_type="household"),attrition_counts,attrition_flags,comparison)

# Read construction metadata from code, without running either design script.
# extract_assign(): parses a script and evaluates the right-hand side of its single
# top-level assignment to 'variable'. Fails unless there is exactly one; would break if
# that expression depended on other objects of that script.
extract_assign <- function(file,variable) {
  expressions <- parse(file.path(root,file))
  matches <- keep(as.list(expressions),function(e) is.call(e)&&identical(e[[1]],as.name("<-"))&&identical(e[[2]],as.name(variable)))
  stopifnot(length(matches)==1); eval(matches[[1]][[3]])
}
component_sources <- extract_assign("src/R/59_build_risk_set_outcomes_v2.R","component_sources")
domains <- extract_assign("src/R/59_build_risk_set_outcomes_v2.R","domain_components")
stopifnot(identical(domains,extract_assign("src/R/33_build_risk_set_outcomes.R","domain_components")))
harm <- yaml::read_yaml(file.path(root,"config/outcome_harmonization_v1.yml"))$derived_outcomes
# line_ref(): line numbers in another file matching a pattern, quoted in the CSV so a
# reader can find the code; they describe those files as they stand at run time.
line_ref <- function(file,pattern) paste0(file,":",paste(grep(pattern,readLines(file.path(root,file),warn=FALSE)),collapse=","))
index <- imap_dfr(domains,function(components,domain) map_dfr(components,function(component) {
  s <- component_sources[[component]]; base <- sub("__quality_screened_zero$","",s$field); definition <- harm[[base]]
  tibble(domain=domain,component=component,source_field=s$field,
    aggregation=if(is.null(definition)) "raw field" else definition$method,
    raw_components=if(is.null(definition)) s$field else paste(definition$components,collapse=" | "),
    direct_override=if(is.null(definition)) "" else paste(definition$direct,collapse=" | "),
    transformation="asinh(followup) - asinh(baseline); asinh(x)=log(x+sqrt(x^2+1))",
    reference_group="Unweighted control membership rows within each risk_set_id, before overlap filtering; component-specific nonmissing changes",
    standardisation="Subtract control mean change and divide by sample SD of control changes",
    selection="Retain component only with >=5 observed controls and finite positive control SD",
    combination="Equal arithmetic mean of selected standardized changes; all selected components required for each row; no second rescaling",
    blanks="Only schema-recorded blanks on quality-screened rows become 0; structural absence remains NA; explicit zeros retained (asinh(0)=0)",
    quality_screen="No row review, unparsed numeric, high-severity flags, corrections or overlapping numeric targets",
    source_references=paste(line_ref("src/R/59_build_risk_set_outcomes_v2.R","^domain_components|^build_change_index|^quality_raw_at|^row_zero_eligible|^component_sources|group_by\\(risk_set_id"),
      line_ref("src/R/57_build_harmonized_outcomes_v2.R","^quality_screened_partition_sum|^direct_or_partition|^quality_screened_zero_eligible"),
      line_ref("src/R/33_build_risk_set_outcomes.R","^domain_components|^build_change_index"),
      line_ref("config/outcome_harmonization_v1.yml",paste0("^  ",base,":")),sep="; "))
}))

# Farm profile: household-year observations, in years represented among recipients.
# Raw single fields follow the same quality-screened within-schema rule as 59.
farm_fields <- characteristics[c("vines","wine","grain_sown","grain_reaped","cattle","sheep","horses","enslaved_people")]
farm <- panel_safe |> filter(year %in% unique(rec$year))
eligible <- !coalesce(as.logical(farm$row_review_required),FALSE) & !coalesce(as.logical(farm$has_unparsed_numeric),FALSE) &
  coalesce(farm$high_severity_flag_count,0)==0 & !coalesce(as.logical(farm$has_correction),FALSE) & coalesce(farm$overlapping_numeric_target_count,0)==0
for (label in names(farm_fields)) {
  field <- farm_fields[[label]]; value <- as.numeric(farm[[field]])
  if (!grepl("__",field)) {
    recorded <- is_recorded(field,farm$year); value[recorded & is.na(value) & eligible] <- 0; value[!recorded] <- NA_real_
  }
  farm[[label]] <- value
}
# Farm type: a domain is active if any component is positive, inactive only if all
# are observed zero, otherwise unknown; two or three active domains = mixed.
farm <- farm |> mutate(group=if_else(treatment_ever_verified,"213 linked households","never verified recipient"),
  regime=period(year),wine_activity=case_when(vines>0 | wine>0~TRUE,!is.na(vines)&!is.na(wine)~FALSE,TRUE~NA),
  grain_activity=case_when(grain_sown>0|grain_reaped>0~TRUE,!is.na(grain_sown)&!is.na(grain_reaped)~FALSE,TRUE~NA),
  stock_activity=case_when(cattle>0|sheep>0|horses>0~TRUE,!is.na(cattle)&!is.na(sheep)&!is.na(horses)~FALSE,TRUE~NA),
  farm_type=case_when(is.na(wine_activity)|is.na(grain_activity)|is.na(stock_activity)~"unknown",
    wine_activity+grain_activity+stock_activity>=2~"mixed",wine_activity~"wine",grain_activity~"grain",stock_activity~"stock",TRUE~"none"))
# Census series extends beyond register end: report those observations separately.
farm$regime[farm$year>1829] <- "after 1829 (census follow-up)"
farm_both <- bind_rows(farm,mutate(farm,regime="all observed census years"))
profile <- map_dfr(names(farm_fields),function(field) farm_both |> group_by(group,regime) |>
  summarise(household_years=n(),households=n_distinct(analysis_household_id),observed=sum(!is.na(.data[[field]])),
    holders=sum(.data[[field]]>0,na.rm=TRUE),share_holders=ifelse(observed>0,holders/observed,NA_real_),
    median_among_holders=q(.data[[field]][!is.na(.data[[field]]) & .data[[field]]>0]),.groups="drop") |>
  mutate(row_type="holding",variable=field,unit=ifelse(field %in% c("grain_sown","grain_reaped"),"muiden as transcribed",ifelse(field=="wine","leggers","count"))))
farm_types <- farm_both |> count(group,regime,farm_type,name="household_years") |> group_by(group,regime) |>
  mutate(share_all=household_years/sum(household_years),classified_n=sum(household_years[farm_type!="unknown"]),
    share_classified=if_else(farm_type!="unknown" & classified_n>0,household_years/classified_n,NA_real_)) |> ungroup() |>
  mutate(row_type="farm_type",variable=farm_type)
profile <- bind_rows(profile,farm_types)

# Ledger transcription (archive_v2 docx rows): cell texts joined by ' || '. As used
# here, a 4- or 10-cell row whose first cell is a folio number and second cell is not
# empty opens an account (cell 2 = account name). 10-cell posting rows hold the debit
# date (cell 3), debit amount (6), credit date (7) and credit amount (10). The account
# name is carried down to the following rows of the same table.
audit <- read("output/data/archive_v2/church_archive_event_audit_v2.csv")
candidates <- read("output/data/archive_v2/church_archive_event_candidates_v2.csv")
ledger <- read("output/data/archive_v2/church_archive_docx_rows_v2.csv.gz") |> filter(canonical_status!="superseded_not_used_for_matching")
cells <- str_split_fixed(ledger$row_text,fixed(" || "),max(ledger$cell_count))
ledger$account <- ifelse(ledger$cell_count %in% c(4,10) & str_detect(cells[,1],"^[0-9]+$") & nzchar(cells[,2]),cells[,2],NA_character_)
ledger$debit_date_raw <- ifelse(ledger$cell_count==10,cells[,3],NA_character_)
ledger$debit_amount_raw <- ifelse(ledger$cell_count==10,cells[,6],NA_character_)
ledger$credit_date_raw <- ifelse(ledger$cell_count==10,cells[,7],NA_character_)
ledger$credit_amount_raw <- ifelse(ledger$cell_count==10,cells[,10],NA_character_)
ledger <- ledger |> group_by(document_id,table_index) |> fill(account,.direction="down") |> ungroup() |>
  mutate(account_key=key(account),source_id=paste(document_id,table_index,row_index,sep=":"))
# Header words and fund accounts that are never borrower names (Cassa = cash,
# Balans = balance, Capitaal = capital, Transport = carried forward, Somma = total).
generic_accounts <- c("persoon ander","debet","credit","beschrijving","beskrywing","cassa","balans","capitaal","interest","intrest","folio","bedrag","datum","transport","somma")
# Accepted audit coordinates seed accounts; do not equate all fuzzy candidates with identification.
# An accepted audit coordinate anchors an account only if the account label shares a
# substring matching a borrower name token of at least three letters (excluding van/der/den).
# LIMITATION: every other row with the same exact account label is then attributed to
# that household; homonyms and successive holders of an account are not resolved.
anchors <- audit |> filter(!final_onset_classification %in% c("unclear","event_not_located","source_year_not_covered")) |>
  transmute(raw_loan_row_id,document_id=coalesce(candidate_document_id,best_document_id),
    table_index=coalesce(candidate_table_index,best_table_index),row_index=coalesce(candidate_row_index,best_row_index),adjudication_basis) |>
  inner_join(ledger |> select(document_id,table_index,row_index,account_key),by=c("document_id","table_index","row_index")) |>
  filter(present(account_key),!account_key %in% generic_accounts) |>
  inner_join(event_hh |> distinct(raw_loan_row_id,analysis_household_id,borrower_name_constructed),by="raw_loan_row_id") |>
  filter(map2_lgl(account_key,key(borrower_name_constructed),function(a,b) {
    tokens <- strsplit(b," ",fixed=TRUE)[[1]]; tokens <- tokens[nchar(tokens)>=3 & !tokens %in% c("van","der","den")]
    length(tokens)>0 && any(vapply(tokens,function(t) str_detect(a,fixed(t)),logical(1)))
  }))
account_map <- anchors |> distinct(analysis_household_id,account_key)
ledger_hh <- account_map |> inner_join(ledger,by="account_key",relationship="many-to-many") |>
  distinct(analysis_household_id,source_id,.keep_all=TRUE)
# Worked-example ranking: one point each for register entry, identified ledger
# account, census before entry, census after entry, membership of the 55 and a probate
# reference; ties broken by probate, the 55, ledger rows, then household ID.
ranked <- hh |> select(analysis_household_id,loan_names,first_loan_year,in_55,census_before,census_after) |>
  mutate(has_register=analysis_household_id %in% event_hh$analysis_household_id,
    has_identified_ledger_account=analysis_household_id %in% anchors$analysis_household_id,
    has_before=census_before>0,has_after=census_after>0,
    has_probate=analysis_household_id %in% event_hh$analysis_household_id[event_hh$probate],
    source_score=as.integer(has_register)+has_identified_ledger_account+has_before+has_after+in_55+has_probate) |>
  left_join(ledger_hh |> count(analysis_household_id,name="ledger_rows"),by="analysis_household_id") |>
  mutate(ledger_rows=coalesce(ledger_rows,0L)) |>
  arrange(desc(source_score),desc(has_probate),desc(in_55),desc(ledger_rows),analysis_household_id) |>
  mutate(candidate_rank=row_number())
# Named dossiers chosen by the authors: Nicolaes Cleeff (Kleef), Wernard van den
# Brink and Jasper Raats (Raets), added to the top eight.
dossier_ids <- event_hh |> filter(str_detect(borrower_name_constructed,regex("clee?ff|kleef|van den brink|raats|raets",ignore_case=TRUE))) |> pull(analysis_household_id) |> unique()
top <- unique(c(head(ranked$analysis_household_id,8),dossier_ids))
timeline_register <- event_hh |> filter(analysis_household_id %in% top) |>
  transmute(analysis_household_id,row_type="register_entry",year=loan_year,source_id=raw_loan_row_id,
    source_file="Loans.xlsx / Loans to Individuals (Alph.)",borrower_name=borrower_name_constructed,
    amount_raw=loan_amount_raw,amount_numeric=loan_amount_rd,amount_unit="rixdollars",takeover_notes=takes_over_debt_of_raw,
    transfer_notes=debt_taken_over_by_raw,source_text=notes_raw,archive_reference=archive_reference_raw,probate_reference=probate_reference_raw,
    date_raw=as.character(YEAR))
# Ledger rows: year from a four-digit 16xx-18xx debit date, else the document year.
timeline_ledger <- ledger_hh |> filter(analysis_household_id %in% top) |>
  transmute(analysis_household_id,row_type="ledger_account_row",
    year=coalesce(as.numeric(str_extract(debit_date_raw,"\\b1[678][0-9]{2}\\b")),document_year),document_year,source_id,source_file=archive_member,
    source_text=row_text,archive_reference=archival_unit,account,amount_raw=debit_amount_raw,
    credit_amount_raw,date_raw=debit_date_raw,credit_date_raw,
    evidence_status="Accepted audit anchor; other rows linked by exact normalized account label (not independently adjudicated)")
# Retain every frozen candidate row for top-eight register entries, explicitly labelled.
timeline_candidates <- candidates |> inner_join(event_hh |> filter(analysis_household_id %in% top) |>
  distinct(raw_loan_row_id,analysis_household_id),by="raw_loan_row_id") |>
  left_join(ledger |> select(document_id,table_index,row_index,document_year),by=c("document_id","table_index","row_index")) |>
  transmute(analysis_household_id,row_type="ledger_search_candidate",year=document_year,
    source_id=paste(document_id,table_index,row_index,sep=":"),source_file=archive_member,source_text=row_text,
    amount_raw=debit_amount_raw,credit_amount_raw,date_raw=debit_date_raw,credit_date_raw,
    archive_reference=archival_unit,account=account_context_raw,evidence_status="Search candidate, not an accepted household attribution",candidate_score,candidate_search_rank=candidate_rank)
timeline_census <- rec |> filter(analysis_household_id %in% top) |>
  transmute(analysis_household_id,row_type="census_observation",year,source_id=tax_unit_id,source_file=workbook,
    sheet_name,primary_source_row,panel_id_safe_seed,household_id=jacques_manual_household_ids,
    source_text=primary_person_raw,spouse_raw,across(all_of(unname(characteristics))))
trace <- bind_rows(mutate(ranked,row_type="candidate_rank"),bind_rows(timeline_register,timeline_ledger,timeline_candidates,timeline_census) |>
  left_join(ranked |> select(analysis_household_id,candidate_rank,source_score),by="analysis_household_id")) |>
  arrange(candidate_rank,year,row_type,source_id)

# Dead code: the 'dossiers' table built here is replaced by named_sources below
# ('dossiers<-named_sources'); only the named_sources version reaches the outputs.
# Named dossiers use raw archive rows and frozen census/design membership.
dossiers <- event_hh |> filter(analysis_household_id %in% dossier_ids) |>
  transmute(analysis_household_id,row_type="named_source_dossier",source_id=raw_loan_row_id,
    borrower_name=borrower_name_constructed,register_row=as.integer(str_remove(raw_loan_row_id,"loan_raw_alpha_"))+1L,
    year=loan_year,amount_raw=loan_amount_raw,probate_reference=probate_reference_raw) |>
  left_join(rec |> filter(analysis_household_id %in% dossier_ids) |> group_by(analysis_household_id) |>
    summarise(census_years=collapse(as.character(sort(unique(year)))),.groups="drop"),by="analysis_household_id") |>
  left_join(ledger_hh |> filter(analysis_household_id %in% dossier_ids) |> group_by(analysis_household_id) |>
    summarise(ledger_account_years=collapse(as.character(sort(unique(document_year)))),ledger_source_ids=collapse(source_id),.groups="drop"),by="analysis_household_id") |>
  left_join(risk |> filter(member_role=="treated") |> group_by(analysis_household_id=member_analysis_household_id) |>
    summarise(risk_set_ids=collapse(risk_set_id),.groups="drop"),by="analysis_household_id") |>
  left_join(hh |> select(analysis_household_id,in_58,in_55),by="analysis_household_id") |>
  mutate(evidence_status=if_else(str_detect(borrower_name,regex("clee?ff|kleef",ignore_case=TRUE)),
    "1686 account opens with balance brought forward from boek A; full year's interest paid 11 April 1686. Loan predates the 1685 census baseline; baseline may be post-treatment. MOOC8/2.15 (1708): Cape f200; Stellenbosch f400; estate repayment February 1714. authors' reading of the source, 2026-11.",
    "Ledger years use accepted audit anchors extended by exact account label; missing matches are not evidence of absence. Probate references are register annotations; see script 74 for validation."))
# Named source summaries: the register entry plus raw ledger rows found by a name
# regex that allows spelling variants (Cleeff: 'ni... cleef/cleev/kleef'; van den
# Brink: 'wernard/warnard ... brink/brinck'; Raats: 'jasper ... raats/raets').
# The evidence_status texts are the authors' reading of the ledger and probate sources
# (November 2026): Cleeff's 1686 account opens with a balance brought forward from
# 'boek A' (an earlier book), so his debt predates the 1685 census baseline; van den
# Brink's account opens in January 1703 with f700 capital and two years' interest paid
# that July, so the loan predates its register year. Hand adjudications, disclosed in
# the report.
named_register <- dated |> filter(str_detect(borrower_name_constructed,regex("Nicolaes Cleeff|Wernard van den Brink|Jasper Raats",ignore_case=TRUE)))
named_sources <- pmap_dfr(named_register |> select(raw_loan_row_id,borrower_name_constructed,loan_year,loan_amount_raw,probate_reference_raw,linkage_status),
  function(raw_loan_row_id,borrower_name_constructed,loan_year,loan_amount_raw,probate_reference_raw,linkage_status) {
    pat<-if(str_detect(borrower_name_constructed,"Cleeff")) "ni[a-z: ]* (cle+[fv]+|kle+[fv]+)" else if(str_detect(borrower_name_constructed,"Brink")) "w[ae]r[nm][a-z: ]*(van|v:|v d|v:)?.*brin[c]?k" else "jasper.*ra[ae]ts"
    z<-ledger |> filter(str_detect(coalesce(account_key,""),pat) | str_detect(key(row_text),pat))
    h<-event_hh |> filter(.data$raw_loan_row_id==.env$raw_loan_row_id) |> pull(analysis_household_id) |> unique()
    tibble(row_type="named_source_summary",source_id=raw_loan_row_id,borrower_name=borrower_name_constructed,
      register_row=as.integer(str_remove(raw_loan_row_id,"loan_raw_alpha_"))+1L,year=loan_year,amount_raw=loan_amount_raw,
      probate_reference=probate_reference_raw,analysis_household_id=collapse(h),linkage_status,
      census_years=collapse(as.character(sort(unique(rec$year[rec$analysis_household_id %in% h])))),
      ledger_account_years=collapse(as.character(sort(unique(z$document_year)))),ledger_source_ids=collapse(z$source_id),
      risk_set_ids=collapse(risk$risk_set_id[risk$member_role=="treated" & risk$member_analysis_household_id %in% h]),
      in_58=any(h %in% timing_ids),in_55=any(h %in% primary_ids),
      evidence_status=if(str_detect(borrower_name_constructed,"Cleeff"))
        "1686 balance brought forward from boek A; full year interest paid 11 April 1686, so debt predates 1685 census baseline. Probate 1708 MOOC8/2.15 Cape f200, Stellenbosch f400; ledger estate settlement February 1714. authors' reading of the source, 2026-11." else if(str_detect(borrower_name_constructed,"Brink"))
        "Wernard 1703 f700, probate MOOC8/4.32 (1722) f700 plus f56 interest. Ledger kas_doc_0027 row 334 opens January 1703 with f700 capital and records two years interest f84 paid in July: loan predates register year. Register not linked to census; no accepted risk-set membership. Do not confuse with Barent van den Brink (1687/1692). Raw account-name matches are candidates." else
        "MOOC8/2.107 own declaration (1713) f600; MOOC8/5.6 (1729) same Cape debt. Two frozen census household IDs; no eligible risk set. Account-name variants remain candidates.")
  })
dossiers<-named_sources
trace <- bind_rows(trace,dossiers)

# Search register text and exact-name ledger accounts for explicit social/place clues.
# Mentions are evidence to inspect, never assigned residence, occupation or race.
# Lexical screens (Dutch and English stems): place (Kaap/Cape, Stellenbosch,
# Drakenstein); occupation (predikant = minister, bakker, smit, visser = fisherman,
# schoenmaker, timmerman = carpenter, chirurg = surgeon, koopman = merchant,
# landbouwer/boer = farmer); Company service (compagnie, soldaat, matroos = sailor,
# dienaar = servant, VOC); free black (vrijzwart); security (custing/kusting = bond on
# fixed property, hypotheek, onderpand = pledge, borg = surety, land, huis, erf = plot,
# plaats = farm). Short stems also match inside other words and surnames ('land',
# 'smit', 'boer'), so hits are evidence to inspect, never classifications.
patterns <- c(place="caab|kaap|cape|stellenbos|drakenst|draakenst",occupation="predikant|eerw:|dominee|diakon|deacon|bakker|baker|smit|smith|visser|schoenmaker|timmerman|chirurg|koopman|landbouwer|boer",
  company="compagn|companie|company|soldaat|soldier|matroos|sailor|dienaar|servant|voc",free_black="vrijzwart|vryswart|vrij zwart|vry swart|free black",security="custing|kusting|hypothe|onderpand|secur|borg|land|huijs|huis|erf|plaats")
unlinked_text <- dated |> filter(linkage_status=="not linked") |>
  select(raw_loan_row_id,borrower_name_constructed,loan_year,notes_raw,takes_over_debt_of_raw,debt_taken_over_by_raw,alternate_names_raw,husband_name_raw) |>
  pivot_longer(ends_with("_raw"),names_to="source_field",values_to="source_text") |> filter(present(source_text)) |>
  mutate(source_id=raw_loan_row_id,source_file="Loans.xlsx",evidence_status="Register text; a mention need not describe the borrower")
unlinked_accounts <- dated |> filter(linkage_status=="not linked") |>
  transmute(raw_loan_row_id,borrower_name_constructed,loan_year,account_key=key(borrower_name_constructed)) |>
  inner_join(ledger,by="account_key",relationship="many-to-many") |>
  transmute(raw_loan_row_id,borrower_name_constructed,loan_year,source_field="ledger_row",source_text=row_text,
    source_id,source_file=archive_member,evidence_status="Exact normalized account-name candidate; identity unverified")
evidence <- imap_dfr(patterns,function(pattern,category) bind_rows(unlinked_text,unlinked_accounts) |>
  filter(str_detect(source_text,regex(pattern,ignore_case=TRUE))) |> mutate(evidence_category=category,row_type="unlinked_text_evidence",linkage_status="not linked"))
scope <- bind_rows(scope,evidence,dated |> transmute(row_type="entry_audit",raw_loan_row_id,borrower_name_constructed,
  loan_year,linkage_status,loan_event_id,loan_amount_numeric,loan_amount_rd,loan_unit_divisor,loan_size_period,takeover,probate,woman_coded,woman_explicit,gender_ambiguous,mixed_joint,repeat_entries,
  first_names_raw,husband_name_raw,notes_raw,probate_reference_raw,archive_reference_raw))

# Reconciliation and report. All shares in CSVs are fractions, percentiles 0-100.
# Reconciliation counts. 'expected' holds the authors' frozen figures; only the
# 213-household count and membership nesting are asserted. Other counts are printed for
# inspection, not enforced.
counts <- tibble(metric=c("All register entries","Dated through 1829","Compiled rows in status summary","Compiled IDs represented by dated entries",
  "Census-linked entries","Verified without census entries","Not linked/unresolved entries","Verified households","Timing households","Overlap households"),
  expected=c(800,797,NA,742,233,73,491,213,58,55),
  actual=c(nrow(events),nrow(dated),sum(read("output/data/v0/compiled_borrower_linkage_status_summary_v0.csv")$compiled_rows),
    n_distinct(dated$loan_event_id,na.rm=TRUE),sum(dated$linkage_status=="linked to a census household"),
    sum(dated$linkage_status=="verified person but no census observation"),sum(dated$linkage_status=="not linked"),nrow(hh),sum(hh$in_58),sum(hh$in_55)),
  source=c(rep("v0/loan_events_with_panel_linkage_v0.csv",2),"v0/compiled_borrower_linkage_status_summary_v0.csv",rep("v0/loan_events_with_panel_linkage_v0.csv",4),
    "v1/econometric_harmonized_panel_v1.csv.gz","v1/econometric_risk_sets_v1.csv.gz","v1/econometric_preliminary_design_weights_v1.csv.gz"))
stopifnot(nrow(hh)==213,!anyDuplicated(hh$analysis_household_id),sum(attrition_counts$households)==nrow(hh),
  sum(scope$entries[scope$row_type=="summary" & scope$dimension=="all"],na.rm=TRUE)==nrow(dated),all(!hh$in_55 | hh$in_58))
# Markdown table writer: escapes '|' and line breaks so source strings stay intact.
md <- function(x) {
  x <- as.data.frame(x); x[] <- lapply(x,function(v) {
    if(is.numeric(v)) v <- format(round(v,3),trim=TRUE,scientific=FALSE)
    v <- as.character(v); v[is.na(v)] <- ""; gsub("[\r\n]+","<br>",gsub("|","&#124;",v,fixed=TRUE))
  })
  c(paste0("| ",paste(names(x),collapse=" | ")," |"),paste0("| ",paste(rep("---",ncol(x)),collapse=" | ")," |"),
    apply(x,1,function(r) paste0("| ",paste(r,collapse=" | ")," |")),"")
}
summary_table <- scope |> filter(row_type=="summary",dimension=="all") |>
  select(linkage_status,entries,amount_q25,amount_median,amount_q75,share_takeover,share_probate,share_women,share_repeat_entries)
# Report body. Several sentences state fixed numbers or findings typed as text (e.g.
# 233/73/491, 'Linked women: 0.4%', no Company-servant or free-black wording, and line
# ranges in scripts 30 and 32). They are not recomputed: re-check them if inputs change.
report <- c("# Linkage scope and recipient profile", "", "Generated by src/R/75_describe_linkage_scope_v3.R using R; descriptive only, no model estimation. Frozen v1 defines the 213/58/55 samples. v2 is a different archive-verified treatment design and must not replace these membership definitions.","",
  "## 1. Register linkage", "", md(summary_table),
  "All loan-size summaries are nominal rixdollars: register guilders divided by 3 before 1744 and 2.4 from 1744. Original guilder amounts remain in entry-audit fields. Guilder medians spanning 1744 must not be used. Denominators are dated register entries, not unique people. Repeat means multiple dated entries sharing a compiled borrower ID (unmapped entries use exact normalized name); it is not a newly adjudicated identity. The register has no sex variable: share_women codes female given names, widow titles or a husband's-name field different from the borrower's normalized full name, excluding the explicitly mixed Johanna/Maria/Evert loan. share_women_explicit is the narrower title/husband-field measure; ambiguous cases and all coding inputs are in entry_audit rows. A husband's name is evidence of how the borrower was recorded, not independent verification of sex.","",
  "The unlinked group is larger in loan amount, but neither unlinked status nor a geographical surname establishes residence. Text evidence below is a lexical screen, with source strings preserved exactly in the CSV. Place mentions can identify a congregation or counterparty; occupation words can be surnames. Exact-name ledger hits are unverified candidates. Absence of a hit is not absence of the characteristic. No race is inferred from names or origins such as 'van Bengalen'.","",
  md(evidence |> group_by(evidence_category) |> summarise(text_rows=n(),register_entries=n_distinct(raw_loan_row_id),.groups="drop") |>
    complete(evidence_category=names(patterns),fill=list(text_rows=0L,register_entries=0L))),
  "No explicit Company-servant or free-black wording was found by this screen. The place hits are a Drakenstein congregation reference and 'van de Kaap' names, not verified borrower residence. Therefore the surviving fields cannot quantify an urban/rural or racial composition of the unlinked group.","",
  "### Decade and regime tables", "",md(scope |> filter(row_type=="summary",dimension!="all") |> select(dimension,stratum,linkage_status,entries,amount_q25,amount_median,amount_q75,share_takeover,share_probate,share_women,share_repeat_entries)),
  "### Exact register evidence for unlinked borrowers", "",md(evidence |> filter(source_file=="Loans.xlsx") |> select(raw_loan_row_id,borrower_name_constructed,evidence_category,source_field,source_text)),
  "## 2. Timing and comparison-group attrition", "",md(attrition_counts |> select(reason,households)),md(attrition_flags |> select(reason,households)),
  "The paper's bare before-and-after sentence is insufficient to reproduce 58. Script 30 requires baseline in [entry-6, entry-1] and follow-up in [entry+1, entry+6], both on the same safe segment (src/R/30_build_econometric_design_inputs.R:146-185). The gap flag overlaps other failures and is not a causal attribution: an entry during 1719-1749 need not fail solely because of the gap. Counts by primary reason are mutually exclusive, in the order printed in the script. Every household retains all before/after and gap flags. All 213 are observed somewhere in the safe panel; this is not the group verified without census observations.","",
  "The 55 use frozen primary_overlap_eligible: control effective sample size at least 10 and maximum control weight share at most 0.25 within a risk set (src/R/32_build_baseline_covariates_and_overlap.R:419-430; config/econometric_design_v1.yml:85-86). No weights or models are recomputed.","",
  "Characteristics use the nearest available census on either side of entry (earlier wins a tie; stable tax-unit ID breaks remaining ties), explicitly retaining the census date and distance. They may be post-exposure and are descriptive, not baseline causal controls. First-entry amount sums same-year entries; takeover absent means 'not recorded as takeover', not proven new cash. The basket exactly evaluates the descriptive block of script 43. Raw components in the comparison retain script 43's missing values. Percentiles here use same-year never-verified-recipient household observations; script 43 instead uses the pooled distribution of household-average wealth. These are deliberately different reference distributions.","",
  md(comparison |> select(stage,included,variable,households,observed,mean,q25,median,q75)),
  "## 3. Index construction", "",
  "Agricultural production combines grain reaped, wine in leggers and brandy. Productive capacity combines grain sown, cattle, horses, transport vehicles, sheep, goats, pigs and vines. For each component the existing code takes asinh(follow-up) minus asinh(baseline). Within each risk set, it retains components with at least five observed controls and positive finite control-change standard deviation, then subtracts the unweighted control mean change and divides by its sample standard deviation. It averages the selected standardized changes with equal weights, only for rows observed on every selected component; it does not rescale that average to unit variance. Thus component signatures can vary across risk sets. Enslaved people are reported separately and are not in the capacity index. Explicit zeros remain zeros. A blank becomes zero only when the form records that field and the row passes all five quality screens; structural non-recording remains missing. Direct schema totals override partitions where available. This describes the existing computation, unchanged (scripts 33/59; harmonization 31/57).", "",md(index),
  "## 4. Farm profile and the land/security question", "",
  "Shares below weight household-year observations equally, comparing all 213 verified households with never-verified-recipient safe-panel households in the same census years, without matching or reweighting year composition. Recipient observations include years before and after borrowing; they are not a treatment-effect comparison. 'Never recipient' means never verified in this linked data, not demonstrated absence of church debt. Holdings shares divide by observed values; medians divide by positive holders. Schema-absent fields stay missing. Census follow-up after 1829 is shown separately.","",
  "Farm type uses any positive vines/wine for wine activity; sown/reaped grain for grain; cattle/sheep/horses for stock. Two or three activities are mixed. None requires observed zero in all activities. A domain is positive if any component is positive, negative only if all are observed zero; uncertain classifications are 'unknown', not 'none'. This broad stock definition includes working cattle and horses and is a holdings description, not an occupation classification. It makes the phrase 'grain and stock farmers' testable, but cannot establish why credit was granted. Neither these assets nor a probate reference prove ownership of pledged land or collateral. Kusting, house or security wording in source rows is evidence about particular transactions; a general land/security mechanism needs deed-level verification.","",
  md(profile |> filter(row_type=="holding") |> select(group,regime,variable,household_years,observed,holders,share_holders,median_among_holders,unit)),
  md(farm_types |> select(group,regime,farm_type,household_years,share_all,share_classified)),
  "## 5. Worked-example candidates", "",
  "Score is the sum of six flags: register, identified ledger account, census before, census after, membership of 55, probate reference. Ties favour probate, membership of 55, number of ledger rows, then household ID. All 213 ranks are in the CSV; the top eight have timelines. An accepted audit coordinate anchors a named ledger account only if it is not generic (such as Cassa) and shares a substantive name token with the register borrower; further rows use that exact normalized account label across deposited non-superseded documents. They require historical checking for homonyms and account succession. Fuzzy search candidates are separately labelled, never counted as identified. Timeline years use an explicit four-digit debit-date year where present, otherwise the document year; raw debit/credit dates and document year are retained. All source-text columns are verbatim extraction strings (including separators); annotations occupy separate columns. A MOOC 8 reference is not an inspected inventory. Alexander Blancq's reference explicitly says 'not clear if same', so Nicolaes Cleeff is the stronger starting point for probate verification despite their tied completeness scores. An all-source candidate need not belong to the 55.","",
  md(head(ranked,8)),"## Reconciliation", "",md(counts),
  "The 743 compiled rows count the full compiled workbook, while 742 counts IDs represented among dated entries. The status-summary counts (215 accepted, 67 verified without uploaded observation, 461 rejected) use compiled rows, not register entries or unique households. Compare updates/linkage_diagnostic.csv for the 233/73/491 and 213/58/55 figures. The 1719-1749 and isolated missing years are limitations of the surviving uploaded census panel; no missing years were filled.","",
  "## Top-eight dated timelines", "")
for(id in top) {
  report <- c(report,paste0("### ",id," — ",ranked$loan_names[match(id,ranked$analysis_household_id)]),"",
    "Register entries (verbatim source columns):","",md(timeline_register |> filter(analysis_household_id==id) |> select(-analysis_household_id,-row_type)),
    "Ledger account rows (verbatim extracted text; exact account-name extension):","",md(timeline_ledger |> filter(analysis_household_id==id) |> arrange(year,source_id) |> select(year,document_year,source_id,archive_reference,account,date_raw,amount_raw,credit_date_raw,credit_amount_raw,source_text)),
    "Census observations:","",md(timeline_census |> filter(analysis_household_id==id) |> arrange(year) |> select(year,source_id,panel_id_safe_seed,source_text,all_of(unname(characteristics)))))
}
report <- c(report,"## File layout and reproducibility","",
  "The five CSVs contain row_type discriminators: linkage summaries/text evidence/entry audit; attrition households/counts/comparisons; component metadata; holdings/farm types; candidate ranks/register/ledger/census timelines. Empty numeric cells mean missing, never zero. Search candidate rows remain in the trace CSV for inspection; they are not asserted in the narrative timeline. Run Rscript src/R/75_describe_linkage_scope_v3.R from the project root. By default the script refuses to overwrite requested outputs; --refresh-created-v3 explicitly refreshes only these six new artifacts. Existing source artifacts are read only; no package is installed, model re-estimated or frozen source script executed in full.")
# Wealth comparisons for the report summary; the six-year restriction is primary.
wealth6 <- hh |> filter(nearest_distance<=6) |> group_by(in_55) |> summarise(n=n(),median_percentile=q(wealth_percentile_same_year),.groups="drop")
wealth_all <- hh |> group_by(in_55) |> summarise(n=n(),median_percentile=q(wealth_percentile_same_year),.groups="drop")
# Entries outside scope: undated (Chrommert, Schultzer) and the transcribed '1916'
# (Horak); kept in the source, excluded from the summaries.
dropped <- events |> filter(is.na(loan_year)|loan_year>1829) |> select(raw_loan_row_id,borrower_name_constructed,loan_year)
# Put the results summary at the top of the report.
report <- c(report[1],"",
  "Results: 233 census-linked, 73 verified without census, 491 unlinked dated entries; 213 households reduce to 55 under the frozen design. Linked women: 0.4%. Loan medians in rixdollars appear below by monetary period; guilder medians spanning 1744 must not be used.","",
  md(scope |> filter(row_type=="summary",dimension=="loan_size_period") |> select(stratum,linkage_status,entries,amount_median,amount_unit)),
  "Safe: workbook row counts, frozen sample membership and the stated rixdollar conversions. Qualified: linkage is selective; gender is coded from register wording, and wealth comparisons require nearby census observations. Not to be used: guilder medians spanning 1744 or unverified ledger search candidates as established household identities.","",
  "Still unreliable: sex inferred from names; ledger account extensions need homonym review; census holdings mix pre/post borrowing; Cleeff's 1685 baseline may already be treated. These are descriptive comparisons.","",
  "Wealth comparison restricted to censuses within six years of entry:",md(wealth6),
  "Footnote only: unrestricted nearest-census comparison:",md(wealth_all),
  "Three excluded entries: Chrommert and Schultzer lack years; Horak has transcribed 1916. IDs below use data-row numbers; workbook row adds one. No source values corrected.",md(dropped),
  "Named source dossiers:",md(dossiers |> select(-ledger_source_ids)),report[-1])
# Outputs are written only at the end, after the checks above have passed.
ensure_dir(out)
for(i in seq_len(5)) readr::write_csv(list(scope,attrition,index,profile,trace)[[i]],file.path(out,targets[i]),na="")
writeLines(enc2utf8(report),file.path(out,targets[6]),useBytes=TRUE)
print(counts,width=180); print(summary_table,width=180); print(attrition_counts)
message("Created five descriptive CSVs and LINKAGE_SCOPE_REPORT.md. No models estimated.")
stopifnot(all(file.exists(file.path(out,targets))),all(file.info(file.path(out,targets))$size>0))
