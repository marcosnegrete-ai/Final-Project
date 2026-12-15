# STAT 156 Final Project
# Re-analysis: Lin's Regression Adjustment
# Bertrand & Mullainathan (2004)

# Step 1: Load the prepared dataset
d <- read.csv("data/cleaned_data_with_adid.csv")

# Step 2: Create the treatment indicator
# 1 = White-sounding name
# 0 = African-American-sounding name
d$white <- as.integer(d$race == "w")

# Step 3: Verify variables
stopifnot(nrow(d) == 4870)
stopifnot(all(d$race %in% c("w", "b")))
stopifnot(all(d$call %in% c(0, 1)))
stopifnot(!anyNA(d[, c("white", "call", "adid")]))

# Step 4: Calculate the original unadjusted ATE
unadjusted_model <- lm(call ~ white, data = d)

unadjusted_ate <- coef(unadjusted_model)["white"]

cat("STAT 156 - Lin Regression Adjustment\n")
cat("-----------------------------------\n")
cat("Observations:", nrow(d), "\n")
cat("Advertisement clusters:", length(unique(d$adid)), "\n")

cat("\nUnadjusted ATE:", unadjusted_ate, "\n")
cat("Unadjusted ATE (percentage points):",
    unadjusted_ate * 100, "\n")

# Step 5: Select pre-treatment covariates

covariates <- c(
  "prevyears",
  "ofjobs",
  "honors",
  "volunteer",
  "militaryexp",
  "computerskills",
  "specialskills",
  "h"
)

# Education is categorical, so create dummy variables
# Category 0 is the reference category
for (k in 1:4) {
  name <- paste0("education_", k)
  d[[name]] <- as.integer(d$education == k)
  covariates <- c(covariates, name)
}

# Step 6: Mean-center each covariate
centered_vars <- paste0(covariates, "_c")

for (j in seq_along(covariates)) {
  original_var <- covariates[j]
  centered_var <- centered_vars[j]

  d[[centered_var]] <- d[[original_var]] -
    mean(d[[original_var]])
}

# Step 7: Verify centering
cat("\nNumber of centered covariates:",
    length(centered_vars), "\n")

cat("\nMeans after centering:\n")
print(round(colMeans(d[centered_vars]), 6))

# Step 8: Fit Lin's fully interacted regression

# Include centered covariates and treatment interactions
lin_formula <- as.formula(
  paste(
    "call ~ white * (",
    paste(centered_vars, collapse = " + "),
    ")"
  )
)

lin_model <- lm(lin_formula, data = d)

# Step 9: Extract Lin-adjusted ATE
lin_ate <- coef(lin_model)["white"]

cat("\nLin's Regression Adjustment Results:\n")
cat("-----------------------------------\n")

cat("Unadjusted ATE:", unadjusted_ate, "\n")
cat("Lin-adjusted ATE:", lin_ate, "\n")

cat("\nUnadjusted ATE (percentage points):",
    unadjusted_ate * 100, "\n")

cat("Lin-adjusted ATE (percentage points):",
    lin_ate * 100, "\n")

cat("\nDifference between estimates:",
    (lin_ate - unadjusted_ate) * 100,
    "percentage points\n")

# Step 10: Cluster-robust variance for Lin's regression

lin_vcov <- sandwich::vcovCL(
  lin_model,
  cluster = d$adid,
  type = "HC1"
)

# Step 11: Extract the cluster-robust SE
lin_se <- sqrt(lin_vcov["white", "white"])

# Step 12: Degrees of freedom
n_clusters <- length(unique(d$adid))
df_cluster <- n_clusters - 1

# Step 13: Calculate 95% confidence interval
t_critical <- qt(0.975, df = df_cluster)

lin_ci_lower <- lin_ate - t_critical * lin_se
lin_ci_upper <- lin_ate + t_critical * lin_se

# Step 14: Calculate t-statistic and p-value
lin_t <- lin_ate / lin_se
lin_p <- 2 * pt(-abs(lin_t), df = df_cluster)

# Step 15: Display results
cat("\nLin-Adjusted Cluster-Robust Inference:\n")
cat("-----------------------------------\n")

cat("Lin-adjusted ATE:", lin_ate, "\n")
cat("Cluster-robust SE:", lin_se, "\n")

cat("95% CI:",
    lin_ci_lower, "to", lin_ci_upper, "\n")

cat("95% CI (percentage points):",
    lin_ci_lower * 100, "to",
    lin_ci_upper * 100, "\n")

cat("t-statistic:", lin_t, "\n")
cat("p-value:", lin_p, "\n")

# Step 16: Calculate unadjusted cluster-robust inference

unadjusted_vcov <- sandwich::vcovCL(
  unadjusted_model,
  cluster = d$adid,
  type = "HC1"
)

unadjusted_se <- sqrt(
  unadjusted_vcov["white", "white"]
)

unadjusted_ci_lower <- unadjusted_ate -
  t_critical * unadjusted_se

unadjusted_ci_upper <- unadjusted_ate +
  t_critical * unadjusted_se

unadjusted_t <- unadjusted_ate / unadjusted_se

unadjusted_p <- 2 * pt(
  -abs(unadjusted_t),
  df = df_cluster
)

# Step 17: Create comparison table

comparison_table <- data.frame(
  Method = c("Unadjusted", "Lin-adjusted"),
  N = c(nrow(d), nrow(d)),
  Clusters = c(n_clusters, n_clusters),
  ATE_pp = c(unadjusted_ate, lin_ate) * 100,
  Cluster_SE_pp = c(unadjusted_se, lin_se) * 100,
  CI_Lower_pp = c(unadjusted_ci_lower, lin_ci_lower) * 100,
  CI_Upper_pp = c(unadjusted_ci_upper, lin_ci_upper) * 100,
  P_Value = c(unadjusted_p, lin_p)
)

# Step 18: Display the comparison
cat("\nFinal Comparison Table:\n")
print(comparison_table, row.names = FALSE)

# Step 19: Save results
dir.create(
  "results/tables",
  recursive = TRUE,
  showWarnings = FALSE
)

write.csv(
  comparison_table,
  "results/tables/lin_adjustment_comparison.csv",
  row.names = FALSE
)

cat("\nResults saved successfully!\n")

# Step 20: Verify Lin's regression specification

cat("\nLin Model Verification:\n")
cat("-----------------------\n")

cat("Observations used:",
    nobs(lin_model), "\n")

cat("Total coefficients:",
    length(coef(lin_model)), "\n")

cat("Treatment interactions:",
    sum(grepl("^white:", names(coef(lin_model)))),
    "\n")

cat("Undefined coefficients:",
    sum(is.na(coef(lin_model))), "\n")

# Stop if the specification is incorrect
stopifnot(
  nobs(lin_model) == nrow(d),
  sum(grepl("^white:", names(coef(lin_model)))) ==
    length(centered_vars),
  !anyNA(coef(lin_model))
)

cat("\nModel verification passed!\n")
