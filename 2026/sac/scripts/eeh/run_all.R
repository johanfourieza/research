# Reproduce every estimate, table and figure in "From Commando to Constable".
# Run from scripts/eeh:  Rscript run_all.R   (about 30 minutes; the wild cluster bootstrap uses 99,999 draws)
# Packages: dplyr, readr, tidyr, clubSandwich, survival, ggplot2, scales, patchwork.
system2("Rscript", "22_definitions.R")     # Table A.1 inputs: estimates under definitions A, B and C
system2("Rscript", "23_final_exhibits.R")  # all other exhibits; writes ../../output_eeh/csv/final_*.csv
owd <- setwd("figures")
for (f in c("fig_chronology.R", "fig_support.R", "fig_new.R", "fig_pay_term.R",
            "tables_main.R", "tables_appendix.R")) system2("Rscript", f)
setwd(owd)
