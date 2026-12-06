# STAT 156 Final Project
# Bertrand & Mullainathan (2004)
# Table 1: Cluster-Robust Standard Errors

# Step 1: Load dataset with advertisement ID
data <- read.csv("data/cleaned_data_with_adid.csv")

# Step 2: Verify required variables
stopifnot(!anyNA(data[, c("race", "call", "adid")]))

# Step 3: Create treatment indicator
# 1 = White-sounding name
# 0 = African-American-sounding name
data$white <- as.integer(data$race == "w")

# Step 4: Estimate the treatment effect
model <- lm(call ~ white, data = data)

# Step 5: Cluster standard errors by job advertisement
cluster_vcov <- sandwich::vcovCL(
  model,
  cluster = data$adid,
  type = "HC1"
)

# Step 6: Display results
cat("Number of observations:", nrow(data), "\n")
cat("Number of clusters:", length(unique(data$adid)), "\n")

cat("\nCluster-Robust Regression Results:\n")
print(
  lmtest::coeftest(
    model,
    vcov. = cluster_vcov,
    df = length(unique(data$adid)) - 1
  )
)

# Step 7: Cluster-Robust 95% Confidence Interval

# Extract the treatment effect and clustered SE
cluster_ate <- coef(model)["white"]

cluster_se <- sqrt(
  cluster_vcov["white", "white"]
)

# Degrees of freedom based on number of clusters
n_clusters <- length(unique(data$adid))
df_cluster <- n_clusters - 1

# Calculate 95% confidence interval
t_critical <- qt(0.975, df = df_cluster)

ci_lower <- cluster_ate - t_critical * cluster_se
ci_upper <- cluster_ate + t_critical * cluster_se

cat("\nCluster-Robust 95% Confidence Interval:\n")
cat("Lower Bound:", ci_lower, "\n")
cat("Upper Bound:", ci_upper, "\n")

cat("\nConfidence Interval in Percentage Points:\n")
cat(ci_lower * 100, "to", ci_upper * 100, "\n")

