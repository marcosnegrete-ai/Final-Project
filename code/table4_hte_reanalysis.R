# STAT 156 Final Project
# Bertrand & Mullainathan (2004)
# Table 4 - Heterogeneous Treatment Effects

library(sandwich)

# Step 1: Load data
d <- read.csv("data/cleaned_data_with_adid.csv")

# Verify required variables
stopifnot(!anyNA(d[, c("race", "h", "call", "adid")]))

# Step 2: Define treatment and quality indicators
d$white <- as.integer(d$race == "w")
d$high <- as.integer(d$h == 1)

# Step 3: Estimate the interaction model
hte_model <- lm(
  call ~ white * high,
  data = d
)

# Step 4: Cluster-robust covariance matrix
# Cluster at the job advertisement level
V <- vcovCL(
  hte_model,
  cluster = d$adid,
  type = "HC1"
)

# Step 5: Extract the treatment effects
b <- coef(hte_model)

ate_low <- unname(b["white"])
ate_high <- unname(b["white"] + b["white:high"])

interaction <- unname(b["white:high"])
interaction_se <- sqrt(V["white:high", "white:high"])

# Step 6: Inference for the interaction
G <- length(unique(d$adid))
df_cluster <- G - 1

t_stat <- interaction / interaction_se
p_value <- 2 * pt(-abs(t_stat), df = df_cluster)

critical <- qt(0.975, df = df_cluster)

ci_lower <- interaction - critical * interaction_se
ci_upper <- interaction + critical * interaction_se

# Step 7: Display results in percentage points
cat("\nHTE Re-analysis - Unadjusted Model\n")
cat("-----------------------------------\n")

cat("ATE - Low quality:",
    round(100 * ate_low, 4), "pp\n")

cat("ATE - High quality:",
    round(100 * ate_high, 4), "pp\n")

cat("HTE interaction:",
    round(100 * interaction, 4), "pp\n")

cat("Cluster-robust SE:",
    round(100 * interaction_se, 4), "pp\n")

cat("95% CI:",
    round(100 * ci_lower, 4), "to",
    round(100 * ci_upper, 4), "pp\n")

cat("P-value:",
    round(p_value, 6), "\n")

cat("Number of clusters:", G, "\n")


# Step 8: Covariate-Adjusted HTE Regression

# Verify that all control variables are available
controls <- c(
  "prevyears", "ofjobs", "honors",
  "volunteer", "militaryexp",
  "computerskills", "specialskills",
  "education"
)

stopifnot(all(controls %in% names(d)))
stopifnot(!anyNA(d[, controls]))

# Fit the covariate-adjusted interaction model
hte_adjusted <- lm(
  call ~ white * high +
    prevyears +
    ofjobs +
    honors +
    volunteer +
    militaryexp +
    computerskills +
    specialskills +
    factor(education),
  data = d
)

# Ensure no observations were dropped
stopifnot(nobs(hte_adjusted) == nrow(d))

# Cluster-robust covariance matrix
V_adjusted <- vcovCL(
  hte_adjusted,
  cluster = d$adid,
  type = "HC1"
)

# Extract the adjusted interaction estimate
b_adjusted <- coef(hte_adjusted)

adjusted_interaction <- unname(
  b_adjusted["white:high"]
)

adjusted_se <- sqrt(
  V_adjusted["white:high", "white:high"]
)

# Cluster-based inference
G <- length(unique(d$adid))
df_cluster <- G - 1

adjusted_t <- adjusted_interaction / adjusted_se

adjusted_p <- 2 * pt(
  -abs(adjusted_t),
  df = df_cluster
)

critical <- qt(0.975, df = df_cluster)

adjusted_lower <- adjusted_interaction -
  critical * adjusted_se

adjusted_upper <- adjusted_interaction +
  critical * adjusted_se

# Display the adjusted results
cat("\nHTE Re-analysis - Adjusted Model\n")
cat("-----------------------------------\n")

cat("Adjusted HTE interaction:",
    round(100 * adjusted_interaction, 4), "pp\n")

cat("Cluster-robust SE:",
    round(100 * adjusted_se, 4), "pp\n")

cat("95% CI:",
    round(100 * adjusted_lower, 4), "to",
    round(100 * adjusted_upper, 4), "pp\n")

cat("P-value:",
    round(adjusted_p, 6), "\n")

cat("Observations:", nobs(hte_adjusted), "\n")
cat("Clusters:", G, "\n")


# Step 9: Save HTE comparison results

hte_comparison <- data.frame(
  Model = c("Unadjusted", "Covariate-adjusted"),

  Interaction_pp = 100 * c(
    interaction,
    adjusted_interaction
  ),

  Cluster_SE_pp = 100 * c(
    interaction_se,
    adjusted_se
  ),

  CI_Lower_pp = 100 * c(
    ci_lower,
    adjusted_lower
  ),

  CI_Upper_pp = 100 * c(
    ci_upper,
    adjusted_upper
  ),

  P_Value = c(
    p_value,
    adjusted_p
  ),

  N = c(
    nobs(hte_model),
    nobs(hte_adjusted)
  ),

  Clusters = c(G, G)
)

# Save results
dir.create(
  "results/tables",
  recursive = TRUE,
  showWarnings = FALSE
)

write.csv(
  hte_comparison,
  "results/tables/table4_hte_comparison.csv",
  row.names = FALSE
)

cat("\nFinal HTE Model Comparison\n")
print(hte_comparison, row.names = FALSE, digits = 6)
