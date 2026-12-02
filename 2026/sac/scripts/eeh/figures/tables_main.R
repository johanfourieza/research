# Claude: AER-style main-text tables from Astra's final CSVs (definition B). Writes paper/tables/*.tex
suppressPackageStartupMessages({library(dplyr); library(readr); library(tidyr)})
CSV <- "../../../output_eeh/csv"
OUT <- "../../../output_eeh/paper_tables"; dir.create(OUT, showWarnings = FALSE, recursive = TRUE)
rd <- function(f) read_csv(file.path(CSV, f), show_col_types = FALSE)
f3 <- function(x) ifelse(is.na(x), "", sub("^-", "$-$", formatC(x, format = "f", digits = 3)))
f2 <- function(x) ifelse(is.na(x), "", sub("^-", "$-$", formatC(x, format = "f", digits = 2)))
f1 <- function(x) ifelse(is.na(x), "", sub("^-", "$-$", formatC(x, format = "f", digits = 1)))
cm <- function(x) formatC(x, format = "d", big.mark = ",")
pv <- function(p) ifelse(p < 0.001, "$<$0.001", formatC(p, format = "f", digits = 3))
wrap <- function(label, caption, colspec, header, body, notes) {
  c("\\begin{table}[htbp]", "\\centering", "\\begin{threeparttable}", paste0("\\caption{", caption, "}"),
    paste0("\\label{", label, "}"), "\\small", "\\setlength{\\tabcolsep}{4pt}", paste0("\\begin{tabular}{", colspec, "}"), "\\toprule",
    header, "\\midrule", body, "\\bottomrule", "\\end{tabular}", "\\begin{tablenotes}[flushleft]", "\\footnotesize",
    paste0("\\item \\textit{Notes:} ", notes), "\\end{tablenotes}", "\\end{threeparttable}", "\\end{table}")
}
save <- function(x, name) { writeLines(x, file.path(OUT, paste0(name, ".tex"))); message("wrote ", name) }

# Table: narrower comparisons
l <- rd("final_ladder.csv")
lab <- c("Month" = "Same month", "Week" = "Same week", "Day" = "Same day", "Month and place" = "Same month and place",
         "Week and place" = "Same week and place", "Day and place" = "Same day and place",
         "Month on day/place support" = "Same month, on the same-day-and-place spells")
body <- with(l, paste0(lab[spec], " & ", f3(estimate), " & (", f3(se), ") & ", pv(p), " & ", f3(att), " & ",
                       cm(n), " & ", cm(afr_n), " & ", cm(mixed_cells), " \\\\"))
save(wrap("tab:ladder", "The term gap in narrower comparisons",
  "@{}>{\\raggedright\\arraybackslash}p{4.4cm}rrrrrrr@{}",
  "Recruits compared within & Gap & (SE) & $p$ & \\shortstack{Boer-\\\\weighted gap} & Spells & \\shortstack{Boer\\\\spells} & Cells \\\\",
  body,
  "Each row regresses the stated term (years) on a Boer-recruit indicator with fixed effects for the comparison cell, using only cells that contain both groups. Standard errors are CR2, clustered by enlistment month. The Boer-weighted gap averages the within-cell differences using the number of Boer recruits in each cell as weights. Places are standardised signing places. The last row repeats the same-month comparison on the spells kept by the same-day-and-place comparison. Definition B of Boer recruits. Source: SAC enlistment registers."),
  "tab_ladder")

# Table: terms in July-September 1902 by group
pk <- rd("final_peak_terms.csv")
gl <- c("B Afrikaner" = "Boer recruits", "DRC, southern origin, not B" = "Dutch Reformed men of southern African origin",
        "Other southern origin" = "Other men of southern African origin",
        "Other southern recruitment" = "Other men recruited in southern Africa",
        "Other overseas recruitment" = "Overseas recruits", "Other unresolved channel" = "Recruitment channel not recorded")
pk <- pk |> mutate(grp2 = unname(gl[grp]))  # exact match (12-character prefixes collided)
stopifnot(!any(is.na(pk$grp2)))
w <- pk |> group_by(grp2) |> summarise(total = first(total),
  one = sum(spells[term_bin == "1"]), two = sum(spells[term_bin == "2"]), three = sum(spells[term_bin == "3"]),
  oth = sum(spells[!term_bin %in% c("1", "2", "3")]), at4 = sum(at_4s[term_bin == "1"]), .groups = "drop") |>
  mutate(grp2 = factor(grp2, levels = unname(gl))) |> arrange(grp2)
body <- with(w, paste0(grp2, " & ", cm(total), " & ", cm(one), " & ", cm(two), " & ", cm(three), " & ", cm(oth),
                       " & ", f1(100 * one / total), " \\\\"))
save(wrap("tab:peak", "Terms signed in July--September 1902, by group",
  "@{}>{\\raggedright\\arraybackslash}p{5cm}rrrrrr@{}",
  "Group & Spells & \\shortstack{One\\\\year} & \\shortstack{Two\\\\years} & \\shortstack{Three\\\\years} & \\shortstack{Other\\\\or none} & \\shortstack{One year\\\\(\\%)} \\\\",
  body,
  paste0("Enlistment spells with an enlistment date from 1 July to 30 September 1902. Groups are mutually exclusive. ",
         "Dutch Reformed men of southern African origin are men of that religion and origin not classified as Boer recruits under definition B. ",
         "Recruitment channel is the recorded place of recruitment. Of the ", cm(w$one[1]), " Boer recruits on one-year terms, ",
         cm(w$at4[1]), " were paid 4 shillings a day. Source: SAC enlistment registers.")),
  "tab_peak")

# Table: comparison by recruitment channel
lo <- rd("final_local.csv") |> filter(outcome == "contract_years", target == "All classified")
cl <- c("All others" = "All other recruits", "Overseas recruitment" = "Overseas recruits",
        "Southern recruitment" = "Other men recruited in southern Africa", "Southern origin" = "Other men of southern African origin")
lo <- lo |> filter(spec %in% names(cl)) |> mutate(spec = factor(cl[spec], levels = unname(cl)),
       cell = paste0(f3(estimate), " (", f3(se), ")"))
wide <- lo |> select(spec, period, cell, n) |>
  pivot_wider(names_from = period, values_from = c(cell, n)) |> arrange(spec)
body <- with(wide, paste0(spec, " & ", `cell_All`, " & ", `cell_Jul-Sep 1902`, " & ", `cell_Other months`, " & ",
                          cm(`n_All`), " \\\\"))
save(wrap("tab:local", "The term gap by comparison group",
  "@{}>{\\raggedright\\arraybackslash}p{5.6cm}rrrr@{}",
  "Comparison group & All months & \\shortstack{July--September\\\\1902} & \\shortstack{Other\\\\months} & Spells \\\\",
  body,
  "Each cell is the within-month gap in the stated term (years) between all Boer recruits (definition B) and the comparison group, with CR2 standard errors clustered by enlistment month in parentheses. Spells counts both groups for all months. Recruitment channel is the recorded place of recruitment; origin is the recorded country or region of origin. The southern-origin comparison group includes 27 Dutch Reformed men who were treated like Boer recruits in July--September 1902 (Table~\\ref{tab:peak}). Source: SAC enlistment registers."),
  "tab_local")

# Table: pay
pl <- rd("final_pay_ladder.csv")
pa <- rd("final_package.csv")
cols <- c("None", "Month", "Month and", "Month, ti", "Month by ")
pl <- pl |> mutate(k = match(substr(spec, 1, 9), cols)) |> arrange(k)
stopifnot(!any(is.na(pl$k)))
body <- c(paste0("Boer recruit & ", paste(f3(pl$estimate), collapse = " & "), " \\\\"),
          paste0(" & ", paste0("(", f3(pl$se), ")", collapse = " & "), " \\\\"),
          paste0("$R^2$ & ", paste(f3(pl$r_squared), collapse = " & "), " \\\\"),
          "\\midrule",
          "Enlistment month & & Yes & Yes & Yes & \\\\", "Rank & & & Yes & Yes & \\\\",
          "Term & & & & Yes & \\\\", "Month $\\times$ term & & & & & Yes \\\\",
          paste0("Spells & ", paste(cm(pl$n), collapse = " & "), " \\\\"))
pkg <- pa |> filter(spec == "Month FE", outcome %in% c("package_s", "log_package"))
save(wrap("tab:pay", "Daily pay and the engagement",
  "@{}lrrrrr@{}",
  "& (1) & (2) & (3) & (4) & (5) \\\\",
  body,
  paste0("Dependent variable: log daily pay. Standard errors in parentheses are clustered by enlistment month. Column (5) compares recruits on the same term who enlisted in the same month. ",
         "With enlistment-month fixed effects, the stated value of the engagement (daily pay multiplied by the days in the term) was ",
         cm(round(-pkg$estimate[pkg$outcome == "package_s"])), " shillings lower for Boer recruits ($p=",
         f3(pkg$p[pkg$outcome == "package_s"]), "$). Source: SAC enlistment registers.")),
  "tab_pay")

# Table: who signed for one year
pr <- rd("final_profile.csv")
pick <- c("First dated spells" = "First spells (number)", "Jun-Nov 1902" = "Enlisted June--November 1902 (\\%)",
          "3/c Trooper" = "3/c Trooper at enlistment (\\%)", "Short-form recording pattern" = "Recorded on the short form (\\%)",
          "Previous army service" = "Served in the army before (\\%)", "Farmer" = "Farmer (\\%)",
          "Daily wage" = "Daily pay (shillings)", "Median recorded tenure" = "Median days served",
          "Time expired" = "Served to the end of the term (\\%)", "Dismissed by day 180" = "Dismissed within 180 days (\\%)",
          "Later dated spell observed" = "Enlisted again later (\\%)")
cols4 <- c("Other 1y", "Other 3y", "Afrikaner 1y", "Afrikaner 3y")
x <- pr |> filter(measure %in% names(pick)) |> mutate(col = substr(column, 1, 12))
cell <- function(m, c) { v <- x |> filter(measure == m, startsWith(column, sub("y$", "", c)), substr(column, nchar(column) - 1, nchar(column)) == substr(c, nchar(c) - 1, nchar(c)))
  if (nrow(v) != 1) return("")
  if (v$unit %in% c("count", "days")) cm(round(v$value)) else if (v$unit == "percent") f1(v$value) else f2(v$value) }
body <- vapply(names(pick), function(m) paste0(pick[[m]], " & ", paste(vapply(cols4, function(c) cell(m, c), ""), collapse = " & "), " \\\\"), "")
save(wrap("tab:profile", "Who signed for one year? First spells by group and term",
  "@{}lrrrr@{}",
  "& \\multicolumn{2}{c}{Other recruits} & \\multicolumn{2}{c}{Boer recruits} \\\\\n\\cmidrule(lr){2-3}\\cmidrule(lr){4-5}\n& One year & Three years & One year & Three years \\\\",
  body,
  "First recorded spell of each person, all enlistment dates, terms of one or three years. Percentages use the spells with the item recorded. The short form is the attestation form without the riding, shooting, swimming and language questions. Served in the army before is the answer to the question `Served in Army'. Definition B of Boer recruits. Source: SAC enlistment registers."),
  "tab_profile")
