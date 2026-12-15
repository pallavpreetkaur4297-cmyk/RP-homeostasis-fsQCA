###############################################################################
# 02_robustness_calibration_threshold.R - ROBUSTNESS: CALIBRATION ANCHORS AND
# CONSISTENCY THRESHOLD (Section 4.4)
#
# Produces: Tables A.8 and A.9 (alternative calibration) and the stricter-
#           threshold (0.90) results reported in Section 4.4.
#
# Each factor is varied independently of the other:
#   Alternative calibration: the nine CONDITIONS are recalibrated at the 20th /
#     50th / 80th percentiles; the OUTCOME anchors stay at 25 / 50 / 75 and
#     the consistency thresholds stay at 0.80 / 0.85.
#   Stricter threshold: main 25/50/75 calibration with incl.cut = 0.90.
# All runs use n.cut = 3 and pri.cut = 0.65.
###############################################################################

source("00_common.R")

fs_2575 <- fs_df                                   # main calibration
fs_alt  <- fs_2575                                 # conditions at 20/50/80
for (v in condition_vars) fs_alt[[v]] <- calibrate_pct(transformed[[v]], 0.20, 0.50, 0.80)

cat("\n20th/50th/80th percentile anchors used for the conditions:\n")
print(round(data.frame(
  p20 = sapply(transformed[, condition_vars], quantile, 0.20),
  p50 = sapply(transformed[, condition_vars], quantile, 0.50),
  p80 = sapply(transformed[, condition_vars], quantile, 0.80)), 3))

## ---- Alternative calibration (Tables A.8 and A.9) ---------------------------
tableA8 <- run_solutions(fs_alt, outcome_A, incl.cut = 0.80, n.cut = 3,
                         label = "TABLE A.8: Homeostasis - alternative calibration (conditions 20/50/80)")
tableA9 <- run_solutions(fs_alt, outcome_B, incl.cut = 0.85, n.cut = 3,
                         label = "TABLE A.9: Productive entrepreneurship - alternative calibration (conditions 20/50/80)")

## ---- Stricter consistency threshold (Section 4.4) ---------------------------
strict_A <- run_solutions(fs_2575, outcome_A, incl.cut = 0.90, n.cut = 3,
                          label = "Homeostasis - incl.cut = 0.90 (calibration 25/50/75)")
strict_B <- run_solutions(fs_2575, outcome_B, incl.cut = 0.90, n.cut = 3,
                          label = "Productive entrepreneurship - incl.cut = 0.90 (calibration 25/50/75)")

sink("results_02_robustness_calibration_threshold.txt")
for (r in list(tableA8, tableA9, strict_A, strict_B)) {
  print(r$tt); print(r$complex); print(r$parsimonious); print(r$intermediate)
}
sink()
cat("\nDone. File written to:", getwd(), "\n")
