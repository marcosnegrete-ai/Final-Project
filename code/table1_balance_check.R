# STAT 156 Final Project
# Table 1: Covariate Balance Check

# Step 1: Load data
d <- read.csv("data/cleaned_data_with_adid.csv")

stopifnot(all(d$race %in% c("w", "b")))

# Step 2: Select covariates
vars <- c(
  "prevyears", "ofjobs", "honors",
  "volunteer", "militaryexp",
  "computerskills", "specialskills", "h"
)

X <- d[vars]

# Treat education as a categorical variable
for (k in sort(unique(d$education))) {
  X[[paste0("education_", k)]] <-
    as.integer(d$education == k)
}

# Step 3: Define the two groups
white <- d$race == "w"
black <- d$race == "b"

# Step 4: Calculate means and standardized differences
balance <- lapply(names(X), function(v) {

  x <- X[[v]]

  mean_w <- mean(x[white])
  mean_b <- mean(x[black])

  pooled_sd <- sqrt(
    (var(x[white]) + var(x[black])) / 2
  )

  smd <- if (pooled_sd > 0) {
    (mean_w - mean_b) / pooled_sd
  } else {
    NA_real_
  }

  data.frame(
    Variable = v,
    White_Mean = mean_w,
    Black_Mean = mean_b,
    SMD = smd
  )
})

balance_table <- do.call(rbind, balance)

# Step 5: Display results
print(round(balance_table[, -1], 4),
      row.names = FALSE)

cat("\nFull Balance Table:\n")
print(
  transform(
    balance_table,
    White_Mean = round(White_Mean, 4),
    Black_Mean = round(Black_Mean, 4),
    SMD = round(SMD, 4)
  ),
  row.names = FALSE
)

# Step 6: Save results
dir.create("results/tables",
           recursive = TRUE,
           showWarnings = FALSE)

write.csv(
  balance_table,
  "results/tables/table1_balance.csv",
  row.names = FALSE
)
