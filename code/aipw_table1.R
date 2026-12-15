# STAT 156 Final Project
# Re-analysis: AIPW Estimation
# Table 1 - Overall Average Treatment Effect

# Step 1: Load prepared dataset
d <- read.csv("data/cleaned_data_with_adid.csv")

# Step 2: Define treatment
# 1 = White-sounding name
# 0 = African-American-sounding name
d$white <- as.integer(d$race == "w")

# Step 3: Verify dataset
stopifnot(nrow(d) == 4870)
stopifnot(all(d$white %in% c(0, 1)))
stopifnot(all(d$call %in% c(0, 1)))
stopifnot(!anyNA(d[, c("white", "call", "adid")]))

# Step 4: Check treatment assignment
cat("STAT 156 - AIPW Estimation\n")
cat("--------------------------\n")
cat("Observations:", nrow(d), "\n")
cat("Advertisement clusters:",
    length(unique(d$adid)), "\n")

cat("\nTreatment Group Counts:\n")
print(table(d$white))

cat("\nTreatment Proportions:\n")
print(prop.table(table(d$white)))

# Step 5: Check original callback rates
cat("\nCallback Rates by Treatment:\n")
print(tapply(d$call, d$white, mean))

# Step 6: Define propensity score
# Treatment assignment probability is known
# from the randomized experimental design.

d$ps <- rep(0.5, nrow(d))

# Step 7: Verify propensity scores
stopifnot(
  all(d$ps > 0),
  all(d$ps < 1),
  !anyNA(d$ps)
)

cat("\nPropensity Score Verification:\n")
cat("-----------------------------\n")

cat("Minimum propensity score:", min(d$ps), "\n")
cat("Maximum propensity score:", max(d$ps), "\n")
cat("Mean propensity score:", mean(d$ps), "\n")

cat("\nPropensity score verification passed!\n")

# Step 8: Fit the outcome regression model
# Logistic regression for the binary callback outcome

outcome_model <- glm(
  call ~ white +
    prevyears +
    ofjobs +
    honors +
    volunteer +
    militaryexp +
    computerskills +
    specialskills +
    h +
    factor(education),
  data = d,
  family = binomial(link = "logit")
)

# Step 9: Create counterfactual datasets
# Keep resume characteristics unchanged
# Change only the treatment assignment

d_white <- d
d_black <- d

d_white$white <- 1
d_black$white <- 0

# Step 10: Predict potential callback probabilities

d$m1_hat <- predict(
  outcome_model,
  newdata = d_white,
  type = "response"
)

d$m0_hat <- predict(
  outcome_model,
  newdata = d_black,
  type = "response"
)

# Step 11: Verify predictions

stopifnot(
  isTRUE(outcome_model$converged),
  !anyNA(d$m1_hat),
  !anyNA(d$m0_hat),
  all(d$m1_hat >= 0 & d$m1_hat <= 1),
  all(d$m0_hat >= 0 & d$m0_hat <= 1)
)

cat("\nOutcome Regression Verification:\n")
cat("--------------------------------\n")

cat("Model converged:", outcome_model$converged, "\n")

cat("Mean predicted callback rate (White):",
    mean(d$m1_hat), "\n")

cat("Mean predicted callback rate (Black):",
    mean(d$m0_hat), "\n")

cat("Number of predictions:",
    length(d$m1_hat), "\n")

cat("\nOutcome regression verification passed!\n")

# Step 12: Calculate AIPW scores

d$aipw_score <- (
  d$m1_hat - d$m0_hat +
  d$white * (d$call - d$m1_hat) / d$ps -
  (1 - d$white) * (d$call - d$m0_hat) / (1 - d$ps)
)

# Step 13: Calculate AIPW estimate
aipw_ate <- mean(d$aipw_score)

# Step 14: Calculate unadjusted estimate
unadjusted_ate <- mean(d$call[d$white == 1]) -
  mean(d$call[d$white == 0])

# Step 15: Display results
cat("\nAIPW Estimation Results:\n")
cat("------------------------\n")

cat("Unadjusted ATE:", unadjusted_ate, "\n")
cat("AIPW ATE:", aipw_ate, "\n")

cat("\nUnadjusted ATE (percentage points):",
    unadjusted_ate * 100, "\n")

cat("AIPW ATE (percentage points):",
    aipw_ate * 100, "\n")

cat("\nDifference (percentage points):",
    (aipw_ate - unadjusted_ate) * 100, "\n")

# Step 16: Verify AIPW scores
stopifnot(
  length(d$aipw_score) == nrow(d),
  all(is.finite(d$aipw_score)),
  is.finite(aipw_ate)
)

cat("\nAIPW calculation passed!\n")

# Step 17: Calculate centered AIPW influence scores

d$aipw_if <- d$aipw_score - aipw_ate

# Step 18: Sum influence scores within advertisements

cluster_sums <- rowsum(
  d$aipw_if,
  group = d$adid
)[, 1]

n <- nrow(d)
G <- length(cluster_sums)

# Step 19: Calculate cluster-robust standard error

aipw_var <- (G / (G - 1)) *
  sum(cluster_sums^2) / (n^2)

aipw_se <- sqrt(aipw_var)

# Step 20: Calculate 95% confidence interval

df_cluster <- G - 1
t_critical <- qt(0.975, df = df_cluster)

aipw_ci_lower <- aipw_ate - t_critical * aipw_se
aipw_ci_upper <- aipw_ate + t_critical * aipw_se

# Step 21: Calculate t-statistic and p-value

aipw_t <- aipw_ate / aipw_se

aipw_p <- 2 * pt(
  -abs(aipw_t),
  df = df_cluster
)

# Step 22: Display results

cat("\nAIPW Cluster-Robust Inference:\n")
cat("------------------------------\n")

cat("Observations:", n, "\n")
cat("Advertisement clusters:", G, "\n")

cat("\nAIPW ATE:", aipw_ate, "\n")
cat("Cluster-robust SE:", aipw_se, "\n")

cat("95% CI:",
    aipw_ci_lower, "to", aipw_ci_upper, "\n")

cat("\nAIPW ATE (percentage points):",
    aipw_ate * 100, "\n")

cat("Cluster-robust SE (percentage points):",
    aipw_se * 100, "\n")

cat("95% CI (percentage points):",
    aipw_ci_lower * 100, "to",
    aipw_ci_upper * 100, "\n")

cat("\nt-statistic:", aipw_t, "\n")
cat("p-value:", aipw_p, "\n")

# Step 23: Verify results

stopifnot(
  G == 1323,
  is.finite(aipw_se),
  aipw_se > 0,
  aipw_ci_lower < aipw_ate,
  aipw_ci_upper > aipw_ate
)

cat("\nAIPW inference verification passed!\n")

# Step 24: Load previous estimator results

lin_comparison <- read.csv(
  "results/tables/lin_adjustment_comparison.csv"
)

# Step 25: Create AIPW result row

aipw_row <- data.frame(
  Method = "AIPW",
  N = n,
  Clusters = G,
  ATE_pp = aipw_ate * 100,
  Cluster_SE_pp = aipw_se * 100,
  CI_Lower_pp = aipw_ci_lower * 100,
  CI_Upper_pp = aipw_ci_upper * 100,
  P_Value = aipw_p
)

# Step 26: Combine all three estimators

comparison_three <- rbind(
  lin_comparison,
  aipw_row
)

# Step 27: Display results

cat("\nThree-Estimator Comparison:\n")
cat("---------------------------\n")

print(comparison_three, row.names = FALSE)

cat("\nAIPW minus Lin (percentage points):",
    aipw_ate * 100 -
    lin_comparison$ATE_pp[
      lin_comparison$Method == "Lin-adjusted"
    ],
    "\n")

# Step 28: Save AIPW results

write.csv(
  aipw_row,
  "results/tables/aipw_table1.csv",
  row.names = FALSE
)

# Step 29: Save three-estimator comparison

write.csv(
  comparison_three,
  "results/tables/ate_estimators_comparison.csv",
  row.names = FALSE
)

cat("\nAIPW and comparison CSV files saved!\n")
