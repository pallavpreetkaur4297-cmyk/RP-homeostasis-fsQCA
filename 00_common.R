###############################################################################
# 00_common.R - shared set-up sourced by scripts 01-06
#
# Loads FSQCA_data.csv (88 SA4 regions; raw, pre-transformation values),
# defines the transformation and calibration used throughout the paper
# (Section 3.4) and a helper that returns the truth table and the complex,
# parsimonious and intermediate solutions.
#
# Data: FSQCA_data.csv is not distributed because it contains values derived
# from licensed Crunchbase and CB Insights data (see the Data availability
# statement). Expected columns: SA4.region, Homeostasis,
# Productive.entrepreneurship, Unicorns and the nine conditions listed below.
###############################################################################

if (!requireNamespace("QCA", quietly = TRUE)) install.packages("QCA")
library(QCA)

## ---- Load raw data and clean column names -----------------------------------
data <- read.csv("FSQCA_data.csv", stringsAsFactors = FALSE, check.names = TRUE)
names(data) <- trimws(names(data))
names(data) <- gsub("\\.$", "", names(data))
data$SA4.region <- trimws(data$SA4.region)
rownames(data) <- data$SA4.region

outcome_A <- "Homeostasis"
outcome_B <- "Productive.entrepreneurship"
condition_vars <- c(
  "Intermediaries", "Finance", "Digital.infrastructure",
  "Physical.infrastructure", "Talent", "Demand", "Culture",
  "New.knowledge", "Networks"
)

all_vars <- c(outcome_A, outcome_B, condition_vars)
missing_vars <- all_vars[!all_vars %in% names(data)]
if (length(missing_vars) > 0) {
  stop(sprintf("Missing expected column(s): %s. Check the column names in FSQCA_data.csv.",
               paste(missing_vars, collapse = ", ")))
}
cat(sprintf("Loaded %d cases, %d causal conditions, 2 outcomes.\n",
            nrow(data), length(condition_vars)))

## ---- Transformation (applied BEFORE calibration; Section 3.4) ---------------
## Conditions: z-score -> exponentiate -> divide by sample mean -> cap at 5.
## Outcomes:   divide by sample mean -> cap at 5.
transform_condition <- function(x) {
  z <- as.numeric(scale(x))
  e <- exp(z)
  pmin(e / mean(e), 5)
}
transform_outcome <- function(x) pmin(x / mean(x), 5)

transformed <- data.frame(row.names = rownames(data))
for (v in condition_vars) transformed[[v]] <- transform_condition(as.numeric(data[[v]]))
transformed[[outcome_A]] <- transform_outcome(as.numeric(data[[outcome_A]]))
transformed[[outcome_B]] <- transform_outcome(as.numeric(data[[outcome_B]]))

## ---- Direct-method calibration at sample percentiles (Ragin, 2008) ----------
## full non-membership = p_low, crossover = p_mid, full membership = p_high.
## 0.001 is added to every membership score below 1 (capped at 0.999) so that
## no case sits at exactly 0.50 (Fiss, 2011). Used for all reported results.
calibrate_pct <- function(x, p_low, p_mid, p_high) {
  th <- quantile(x, probs = c(p_low, p_mid, p_high), na.rm = TRUE)
  if (length(unique(th)) < 3) stop("Percentile thresholds are not distinct.")
  fs <- calibrate(x, type = "fuzzy",
                  thresholds = c(e = th[[1]], cr = th[[2]], i = th[[3]]))
  below_one <- which(fs < 1)
  fs[below_one] <- pmin(fs[below_one] + 0.001, 0.999)
  fs
}

## Directional expectations: presence of every condition contributes to the outcome
dir.exp <- setNames(rep(1, length(condition_vars)), condition_vars)

## ---- Helper: truth table + complex / parsimonious / intermediate solutions ---
run_solutions <- function(fs_df, outcome, incl.cut, pri.cut = 0.65, n.cut = 3, label) {
  cat("\n\n========================================\n")
  cat(label, "| incl.cut =", incl.cut, "| pri.cut =", pri.cut, "| n.cut =", n.cut, "\n")
  cat("========================================\n\n")
  tt <- truthTable(fs_df, outcome = outcome, conditions = condition_vars,
                   incl.cut = incl.cut, pri.cut = pri.cut, n.cut = n.cut,
                   show.cases = TRUE, sort.by = "incl")
  print(tt)
  n_retained <- sum(tt$tt$n >= n.cut)
  cat(sprintf("\nConfigurations meeting n.cut: %d; logical remainders: %d of %d (%.0f%%)\n",
              n_retained, 2^length(condition_vars) - n_retained, 2^length(condition_vars),
              100 * (2^length(condition_vars) - n_retained) / 2^length(condition_vars)))
  sol_complex <- minimize(tt, details = TRUE, show.cases = TRUE)
  cat("\n--- COMPLEX SOLUTION ---\n"); print(sol_complex)
  sol_pars <- tryCatch(
    minimize(tt, details = TRUE, show.cases = TRUE, include = "?", method = "CCubes"),
    error = function(e) { cat("PARSIMONIOUS SOLUTION FAILED:", conditionMessage(e), "\n"); NULL })
  if (!is.null(sol_pars)) { cat("\n--- PARSIMONIOUS SOLUTION ---\n"); print(sol_pars) }
  sol_int <- tryCatch(
    minimize(tt, details = TRUE, show.cases = TRUE, include = "?",
             dir.exp = dir.exp, method = "CCubes"),
    error = function(e) { cat("INTERMEDIATE SOLUTION FAILED:", conditionMessage(e), "\n"); NULL })
  if (!is.null(sol_int)) { cat("\n--- INTERMEDIATE SOLUTION ---\n"); print(sol_int) }
  list(tt = tt, complex = sol_complex, parsimonious = sol_pars, intermediate = sol_int)
}

## ---- Main calibration: 25th / 50th / 75th percentiles of transformed values --
fs_df <- as.data.frame(lapply(transformed, function(v) calibrate_pct(v, 0.25, 0.50, 0.75)))
rownames(fs_df) <- rownames(transformed)
