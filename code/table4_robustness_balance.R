# STAT 156 Final Project
# Bertrand & Mullainathan (2004)
# Table 4, Panel A: Subgroup balance and cluster-robust checks
# Run from the repository root:
# Rscript code/table4_robustness_balance.R

library(sandwich)

# 1. Load the SAME data used in our Table 1 and Table 4 analyses.
d <- read.csv("data/cleaned_data_with_adid.csv")

required <- c(
  "race", "h", "call", "adid", "education",
  "prevyears", "ofjobs", "honors", "volunteer",
  "militaryexp", "computerskills", "specialskills"
)

stopifnot(all(required %in% names(d)))
stopifnot(!anyNA(d[, required]))
stopifnot(nrow(d) == 4870)
stopifnot(all(d$race %in% c("w", "b")))
stopifnot(all(d$h %in% c(0, 1)))
stopifnot(all(d$call %in% c(0, 1)))

d$white <- as.integer(d$race == "w")
G <- length(unique(d$adid))

cat("Dataset:", nrow(d), "resumes;", G, "advertisement clusters\n")
cat("Name group by resume quality:\n")
print(table(d$race, d$h))

# 2. Subgroup balance: compare observed PRE-TREATMENT resume
# characteristics between White- and Black-sounding names,
# separately within each resume-quality group.
# Omit h itself: it is constant within a quality subgroup.
variables <- c(
  "prevyears", "ofjobs", "honors", "volunteer",
  "militaryexp", "computerskills", "specialskills"
)

X <- d[variables]
for (level in sort(unique(d$education))) {
  X[[paste0("education_", level)]] <-
    as.integer(d$education == level)
}

balance_rows <- list()
k <- 1L

for (quality in c(0, 1)) {
  subset_idx <- d$h == quality
  white_idx <- subset_idx & d$white == 1
  black_idx <- subset_idx & d$white == 0
  quality_name <- if (quality == 0) "Low" else "High"

  for (variable in names(X)) {
    x <- X[[variable]]
    white_mean <- mean(x[white_idx])
    black_mean <- mean(x[black_idx])

    pooled_sd <- sqrt(
      (var(x[white_idx]) + var(x[black_idx])) / 2
    )

    smd <- if (is.finite(pooled_sd) && pooled_sd > 0) {
      (white_mean - black_mean) / pooled_sd
    } else {
      NA_real_  # SMD undefined when both groups have zero variance
    }

    balance_rows[[k]] <- data.frame(
      Quality = quality_name,
      Variable = variable,
      White_Mean = white_mean,
      Black_Mean = black_mean,
      SMD = smd
    )
    k <- k + 1L
  }
}

balance <- do.call(rbind, balance_rows)

cat("\nTable 4: Within-quality covariate balance\n")
print(balance, row.names = FALSE, digits = 4)

for (quality_name in c("Low", "High")) {
  smds <- abs(balance$SMD[balance$Quality == quality_name])
  cat(
    quality_name, "quality: max |SMD| =",
    round(max(smds, na.rm = TRUE), 4),
    "; number with |SMD| > 0.10 =",
    sum(smds > 0.10, na.rm = TRUE), "\n"
  )
}

# 3. Robustness: estimate White-minus-Black callback gaps
# separately within each quality group, with standard errors
# clustered by job advertisement (adid).
clustered_rows <- lapply(c(0, 1), function(quality) {
  sub <- d[d$h == quality, , drop = FALSE]
  stopifnot(length(unique(sub$white)) == 2L)

  fit <- lm(call ~ white, data = sub)
  stopifnot(nobs(fit) == nrow(sub))

  V <- sandwich::vcovCL(
    fit,
    cluster = sub$adid,
    type = "HC1"
  )

  estimate <- unname(coef(fit)["white"])
  se <- sqrt(V["white", "white"])
  clusters <- length(unique(sub$adid))
  df_cluster <- clusters - 1
  critical <- qt(0.975, df = df_cluster)
  p_value <- 2 * pt(-abs(estimate / se), df = df_cluster)

  data.frame(
    Quality = if (quality == 0) "Low" else "High",
    N = nrow(sub),
    Clusters = clusters,
    Gap_pp = 100 * estimate,
    Cluster_SE_pp = 100 * se,
    CI_Lower_pp = 100 * (estimate - critical * se),
    CI_Upper_pp = 100 * (estimate + critical * se),
    P_Value = p_value
  )
})

clustered_gaps <- do.call(rbind, clustered_rows)

cat("\nTable 4: Cluster-robust racial-name gaps within quality groups\n")
print(clustered_gaps, row.names = FALSE, digits = 6)

# 4. Export both final diagnostics for the report and appendix.
dir.create("results/tables", recursive = TRUE, showWarnings = FALSE)
write.csv(
  balance,
  "results/tables/table4_subgroup_balance.csv",
  row.names = FALSE
)
write.csv(
  clustered_gaps,
  "results/tables/table4_subgroup_clustered.csv",
  row.names = FALSE
)

cat("\nSaved table4_subgroup_balance.csv and table4_subgroup_clustered.csv\n")
