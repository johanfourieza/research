# Claude: appendix tables from Astra's final CSVs. Writes paper/tables/app_*.tex and paper/sections/appendix.tex
suppressPackageStartupMessages({library(dplyr); library(readr); library(tidyr)})
CSV <- "../../../output_eeh/csv"
P <- "../../../output_eeh/paper_tables"; dir.create(file.path(P, "tables"), showWarnings = FALSE, recursive = TRUE); dir.create(file.path(P, "sections"), showWarnings = FALSE, recursive = TRUE)
rd <- function(f) read_csv(file.path(CSV, f), show_col_types = FALSE)
f3 <- function(x) ifelse(is.na(x), "", sub("^-", "$-$", formatC(x, format = "f", digits = 3)))
f2 <- function(x) ifelse(is.na(x), "", sub("^-", "$-$", formatC(x, format = "f", digits = 2)))
cm <- function(x) formatC(x, format = "d", big.mark = ",")
pv <- function(p) ifelse(is.na(p), "", ifelse(p < 0.001, "$<$0.001", formatC(p, format = "f", digits = 3)))
wrap <- function(label, caption, colspec, header, body, notes) {
  c("\\begin{table}[htbp]", "\\centering", "\\begin{threeparttable}", paste0("\\caption{", caption, "}"),
    paste0("\\label{", label, "}"), "\\small", "\\setlength{\\tabcolsep}{4pt}", paste0("\\begin{tabular}{", colspec, "}"), "\\toprule",
    header, "\\midrule", body, "\\bottomrule", "\\end{tabular}", "\\begin{tablenotes}[flushleft]", "\\footnotesize",
    paste0("\\item \\textit{Notes:} ", notes, " Source: SAC enlistment registers."), "\\end{tablenotes}", "\\end{threeparttable}", "\\end{table}")
}
save <- function(x, name) writeLines(x, file.path(P, "tables", paste0(name, ".tex")))

# A1: three definitions
d <- rd("22_definitions.csv")
pick <- function(def, blk, sp, out, per, tgt = NULL) {
  x <- d |> filter(definition == def, block == blk, spec == sp, outcome == out, period == per)
  if (!is.null(tgt)) x <- x |> filter(target == tgt)
  x[1, ]
}
rows <- list(
  list("Within month, all months", "Headline", "Month FE", "Term", "All", NULL),
  list("Same day and place", "Design", "Day and place", "Term", "All", NULL),
  list("Within month, July--September 1902", "Timing", "Month FE", "Term", "Jul-Sep 1902", NULL),
  list("Within month, 1903", "Timing", "Month FE", "Term", "1903", NULL),
  list("Against other men recruited in southern Africa", "Local", "Southern recruitment", "contract_years", "All", "All classified"),
  list("Against other men of southern African origin, July--September 1902", "Local", "Southern origin", "contract_years", "Jul-Sep 1902", "All classified"))
cnt <- d |> filter(!is.na(spells), is.na(estimate) | TRUE, !is.na(persons)) |> select(definition, spells, persons) |> distinct()
body <- c(paste0("Boer spells in the register & ", paste(cm(cnt$spells[match(c("A", "B", "C"), cnt$definition)]), collapse = " & "), " \\\\"),
          paste0("Boer persons & ", paste(cm(cnt$persons[match(c("A", "B", "C"), cnt$definition)]), collapse = " & "), " \\\\"), "\\midrule")
for (r in rows) {
  v <- lapply(c("A", "B", "C"), function(df) pick(df, r[[2]], r[[3]], r[[4]], r[[5]], r[[6]]))
  body <- c(body, paste0(r[[1]], " & ", paste(vapply(v, function(z) f3(z$estimate), ""), collapse = " & "), " \\\\"),
            paste0(" & ", paste(vapply(v, function(z) paste0("(", f3(z$se), ")"), ""), collapse = " & "), " \\\\"))
}
save(wrap("tab:definitions", "The term gap under three definitions of Boer recruits", "@{}>{\\raggedright\\arraybackslash}p{7.2cm}rrr@{}",
  "& A & B (main) & C \\\\", body,
  "Definition A uses names, place of origin and a manual review, coded consistently for each person. Definition B adds 12 men identified in a second review of men born in southern Africa or of Dutch Reformed religion. Definition C adds all other Dutch Reformed men of southern African origin. Gaps in years with CR2 standard errors clustered by enlistment month in parentheses."),
  "app_definitions")

# A2: origin groups
og <- rd("final_origin_groups.csv") |> filter(reference == "England")
lab <- c("Afrikaner" = "Boer recruits", "Scotland" = "Scottish", "Ireland" = "Irish", "Wales" = "Welsh", "Canada" = "Canadian",
         "Australasia" = "Australasian", "Southern Africa, other" = "Other southern African", "Other recorded" = "Other recorded origin")
og <- og |> mutate(name = coalesce(lab[comparison], comparison)) |> arrange(estimate)
body <- with(og, paste0(name, " & ", f3(estimate), " & (", f3(se), ") & ", pv(p), " & ", cm(group_n), " \\\\"))
save(wrap("tab:origins", "The term gap by recorded origin, relative to English recruits", "@{}lrrrr@{}",
  "Origin & Gap (years) & (SE) & $p$ & Spells \\\\", body,
  "One regression of the stated term on origin indicators with enlistment-month fixed effects; English recruits are the reference group. CR2 standard errors clustered by enlistment month. Definition B of Boer recruits; other spells with no recorded country are excluded."),
  "app_origins")

# A3: robustness (controls, matching, sensitivity, wild bootstrap)
se <- rd("final_sensitivity.csv"); mt <- rd("final_matching.csv"); wb <- rd("final_wild.csv")
body <- c(paste0("Within month, all spells & ", f3(wb$estimate), " & ", cm(wb$n), " & ", cm(wb$afr_n), " \\\\"),
          paste0("Wild cluster bootstrap $p$ (99,999 draws) & ", f3(wb$wild_p), " & & \\\\"),
          paste0("Within month, complete cases, no controls & ", f3(se$restricted), " & ", cm(se$n), " & ", cm(se$afr_n), " \\\\"),
          paste0("Within month, complete cases, with controls & ", f3(se$adjusted), " & ", cm(se$n), " & ", cm(se$afr_n), " \\\\"),
          paste0("Coarsened exact matching & ", f3(mt$estimate), " & ", cm(mt$n), " & ", cm(mt$afr_n), " \\\\"),
          paste0("Robustness value \\citep{CinelliHazlett2020} & ", f3(se$robustness_value), " & & \\\\"))
save(wrap("tab:robust", "Robustness of the term gap", "@{}>{\\raggedright\\arraybackslash}p{8cm}rrr@{}",
  "& Estimate & Spells & Boer spells \\\\", body,
  "Controls are age, height, weight, marital status, farmer and an answer of yes to `Served in Army'. Matching uses enlistment month, signing place, age band, farmer and army service, and weights cells by their number of Boer recruits. The robustness value is the share of the residual variation in both Boer status and the term that an omitted variable would need to explain to reduce the adjusted estimate to zero. Definition B."),
  "app_robust")

# A4: ratings and dismissal
ra <- rd("final_ratings.csv"); di <- rd("final_dismissal.csv")
ml <- c(character_score = "Rating score (1--7)", good = "Rated good or better", very_good = "Rated very good or exemplary")
body <- c(with(ra, paste0(ml[measure], ", ", ifelse(grepl("^All", sample), "all rated", "rated 3/c Troopers"), " & ",
                         f3(estimate), " & [", f3(ci_low), ", ", f3(ci_high), "] & ", cm(n), " & ", cm(afr_n), " \\\\")),
          "\\midrule",
          with(di, paste0("Dismissal hazard, ", ifelse(window == "Early", "first 180 days", "after 180 days"), ", ",
                          ifelse(grepl("^Month strata", spec), "month strata", "month and term strata"), " & ", f2(hr), " & [", f2(hr_low), ", ", f2(hr_high), "] & ",
                          cm(n), " & ", cm(events_B), " \\\\")))
save(wrap("tab:after", "Ratings at discharge and early dismissal", "@{}>{\\raggedright\\arraybackslash}p{8.4cm}rrrr@{}",
  "& Estimate & 95\\% CI & Spells & Boer \\\\", body,
  "Rating rows: within-month differences (Boer minus other) in the rating recorded at discharge; the last column gives Boer spells. Dismissal rows: Cox models with baseline hazards stratified as stated and standard errors clustered by enlistment month; the last column gives the number of Boer dismissals in the window. Definition B."),
  "app_after")

fig <- function(label, file, caption, notes) c("\\begin{figure}[htbp]", "\\centering", paste0("\\includegraphics[width=0.95\\linewidth]{", file, ".pdf}"),
  paste0("\\caption{", caption, "}\\label{", label, "}"), "\\begin{minipage}{0.95\\textwidth}\\footnotesize",
  paste0("\\textit{Notes:} ", notes, " Source: SAC enlistment registers."), "\\end{minipage}", "\\end{figure}")
app <- c("\\section{Definitions and robustness}\\label{app:robust}", "", "\\input{tables/app_definitions}", "", "\\input{tables/app_origins}", "",
         "\\input{tables/app_robust}", "",
         fig("fig:loo", "fig_leave_one_month_out", "The term gap with one enlistment month omitted",
             "Each point is the within-month gap with one of the 56 months that contain both groups omitted. The dashed line is the estimate on all months. Definition B."),
         "", "\\clearpage", "\\section{Recorded characteristics and later records}\\label{app:later}", "",
         fig("fig:preentry", "fig_pre_entry", "Recorded characteristics before enlistment",
             "Each point is the Boer-minus-other difference in a separate regression with enlistment-month fixed effects, divided by the standard deviation of the characteristic; lines are 95\\% confidence intervals from CR2 standard errors clustered by month. The number of Boer spells with the item recorded is in brackets. Most Boer recruits were recorded on a form without the riding, shooting and swimming questions. Definition B."),
         "", "\\input{tables/app_after}")
writeLines(app, file.path(P, "sections", "appendix.tex"))
cat("appendix written\n")
