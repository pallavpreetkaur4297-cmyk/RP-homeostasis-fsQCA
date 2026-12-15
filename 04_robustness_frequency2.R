###############################################################################
# 04_robustness_frequency2.R - ROBUSTNESS: FREQUENCY THRESHOLD OF TWO CASES
#
# Produces: Tables A.6 and A.7. Identical to the main analysis (script 01)
#           except n.cut = 2 instead of 3.
###############################################################################

source("00_common.R")

tableA6 <- run_solutions(fs_df, outcome_A, incl.cut = 0.80, pri.cut = 0.65, n.cut = 2,
                         label = "TABLE A.6: Homeostasis - frequency threshold = 2")
tableA7 <- run_solutions(fs_df, outcome_B, incl.cut = 0.85, pri.cut = 0.65, n.cut = 2,
                         label = "TABLE A.7: Productive entrepreneurship - frequency threshold = 2")

sink("results_04_robustness_frequency2.txt")
for (r in list(tableA6, tableA7)) {
  print(r$tt); print(r$complex); print(r$parsimonious); print(r$intermediate)
}
sink()
cat("\nDone. File written to:", getwd(), "\n")
