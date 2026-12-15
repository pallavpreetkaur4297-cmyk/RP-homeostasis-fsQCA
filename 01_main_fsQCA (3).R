###############################################################################
# 01_main_fsQCA.R - MAIN ANALYSIS
#
# Produces: Table 2 (descriptive statistics), Table 3 (correlations),
#           Table 4 and Table A.11 (necessity, presence and absence of
#           conditions, for each outcome and its negation), Tables 5-6 and
#           A.2-A.5 (truth tables; complex, parsimonious and intermediate
#           solutions) and Table A.1 (calibration anchors).
#
# Parameters (Section 3.4):
#   Homeostasis:                 incl.cut = 0.80, pri.cut = 0.65, n.cut = 3
#   Productive entrepreneurship: incl.cut = 0.85, pri.cut = 0.65, n.cut = 3
#   Calibration: 25th / 50th / 75th percentile of the transformed variable.
###############################################################################

source("00_common.R")

## ---- Table 2 (descriptives) and Table A.1 (anchors = P25 / Median / P75) ----
cat("\nDescriptive statistics of the transformed variables (Table 2):\n")
desc <- data.frame(
  N      = sapply(transformed, function(v) sum(!is.na(v))),
  Mean   = sapply(transformed, mean),
  SD     = sapply(transformed, sd),
  Min    = sapply(transformed, min),
  P25    = sapply(transformed, quantile, 0.25),
  Median = sapply(transformed, median),
  P75    = sapply(transformed, quantile, 0.75),
  Max    = sapply(transformed, max))
print(round(desc, 3))

## ---- Table 3 (correlations) ------------------------------------------------
cat("\nCorrelation matrix of the transformed variables (Table 3):\n")
print(round(cor(transformed[, c(outcome_A, outcome_B, condition_vars)]), 2))

## ---- Necessity: presence and absence of each condition ----------------------
necessity_both <- function(fs_df, outcome_values) {
  pres <- pof(fs_df[, condition_vars], outcome_values, relation = "necessity")
  neg_df <- 1 - fs_df[, condition_vars]
  names(neg_df) <- paste0("~", condition_vars)
  neg <- pof(neg_df, outcome_values, relation = "necessity")
  list(presence = pres, absence = neg)
}

## Table 4: necessity for the outcomes
nec_A <- necessity_both(fs_df, fs_df[[outcome_A]])
nec_B <- necessity_both(fs_df, fs_df[[outcome_B]])
cat("\n--- NECESSITY (Table 4): Homeostasis (conditions present, then absent) ---\n")
print(nec_A$presence); print(nec_A$absence)
cat("\n--- NECESSITY (Table 4): Productive entrepreneurship ---\n")
print(nec_B$presence); print(nec_B$absence)

## Table A.11: necessity for the absence of each outcome (1 - membership)
nec_notA <- necessity_both(fs_df, 1 - fs_df[[outcome_A]])
nec_notB <- necessity_both(fs_df, 1 - fs_df[[outcome_B]])
cat("\n--- NECESSITY (Table A.11): ~Homeostasis ---\n")
print(nec_notA$presence); print(nec_notA$absence)
cat("\n--- NECESSITY (Table A.11): ~Productive entrepreneurship ---\n")
print(nec_notB$presence); print(nec_notB$absence)

## ---- Sufficiency (Tables 5-6, A.2-A.5) ---------------------------------------
res_A <- run_solutions(fs_df, outcome_A, incl.cut = 0.80, pri.cut = 0.65, n.cut = 3,
                       label = "Homeostasis (main analysis)")
res_B <- run_solutions(fs_df, outcome_B, incl.cut = 0.85, pri.cut = 0.65, n.cut = 3,
                       label = "Productive entrepreneurship (main analysis)")

## ---- Export -----------------------------------------------------------------
sink("results_01_main_Homeostasis.txt")
print(res_A$tt); print(res_A$complex); print(res_A$parsimonious); print(res_A$intermediate)
print(nec_A$presence); print(nec_A$absence)
sink()
sink("results_01_main_ProductiveEntrepreneurship.txt")
print(res_B$tt); print(res_B$complex); print(res_B$parsimonious); print(res_B$intermediate)
print(nec_B$presence); print(nec_B$absence)
sink()
sink("results_01_necessity_absence_of_outcomes.txt")
print(nec_notA$presence); print(nec_notA$absence)
print(nec_notB$presence); print(nec_notB$absence)
sink()
cat("\nDone. Files written to:", getwd(), "\n")
