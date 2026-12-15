
# STAT 156 Final Project
# Bertrand & Mullainathan (2004)
# Table 4 Panel A Reproduction

# Step 1: Load the prepared dataset
d <- read.csv("data/cleaned_data_with_adid.csv")

# Step 2: Verify the variables
stopifnot(nrow(d) == 4870)
stopifnot(all(d$race %in% c("w", "b")))
stopifnot(all(d$h %in% c(0, 1)))
stopifnot(all(d$call %in% c(0, 1)))
stopifnot(!anyNA(d[, c("race", "h", "call")]))

# Step 3: Define the four groups
results <- data.frame(
  Name_Group = c("White", "White",
                 "African-American", "African-American"),
  Quality = c("Low", "High", "Low", "High"),
  race = c("w", "w", "b", "b"),
  h = c(0, 1, 0, 1),
  N = 0L,
  Callbacks = 0L,
  Callback_Rate = 0
)

# Step 4: Calculate callback rates
for (i in seq_len(nrow(results))) {

  selected <- d$race == results$race[i] &
              d$h == results$h[i]

  results$N[i] <- sum(selected)

  results$Callbacks[i] <- sum(d$call[selected])

  results$Callback_Rate[i] <-
    100 * mean(d$call[selected])
}

# Step 5: Display results
cat("Table 4 Panel A Reproduction\n")
cat("----------------------------\n")

print(
  results[, c("Name_Group", "Quality",
              "N", "Callbacks", "Callback_Rate")],
  row.names = FALSE,
  digits = 6
)


# Step 6: Compare callback rates across groups

# Extract the four callback rates
white_low <- results$Callback_Rate[
  results$race == "w" & results$h == 0
]

white_high <- results$Callback_Rate[
  results$race == "w" & results$h == 1
]

black_low <- results$Callback_Rate[
  results$race == "b" & results$h == 0
]

black_high <- results$Callback_Rate[
  results$race == "b" & results$h == 1
]

# Racial callback gaps within quality groups
gap_low <- white_low - black_low
gap_high <- white_high - black_high

# Quality differences within name groups
quality_white <- white_high - white_low
quality_black <- black_high - black_low

cat("\nTable 4 Panel A - Group Comparisons\n")
cat("-----------------------------------\n")

cat("Racial gap - Low quality:",
    round(gap_low, 4), "pp\n")

cat("Racial gap - High quality:",
    round(gap_high, 4), "pp\n")

cat("Quality difference - White:",
    round(quality_white, 4), "pp\n")

cat("Quality difference - African-American:",
    round(quality_black, 4), "pp\n")


# Step 7: Calculate quality ratios and p-values

quality_test <- function(race_code) {

  low <- results[
    results$race == race_code & results$h == 0,
  ]

  high <- results[
    results$race == race_code & results$h == 1,
  ]

  # High-quality / Low-quality callback-rate ratio
  ratio <- high$Callback_Rate / low$Callback_Rate

  # Two-sided test of equal proportions
  test <- prop.test(
    x = c(low$Callbacks, high$Callbacks),
    n = c(low$N, high$N),
    correct = FALSE
  )

  return(c(
    Ratio = ratio,
    Difference_pp = high$Callback_Rate - low$Callback_Rate,
    P_Value = test$p.value
  ))
}

comparison <- rbind(
  White = quality_test("w"),
  African_American = quality_test("b")
)

cat("\nTable 4 Panel A - Statistical Tests\n")
cat("-----------------------------------\n")

print(round(comparison, 6))


# Step 8: Save Table 4 Panel A results

dir.create(
  "results/tables",
  recursive = TRUE,
  showWarnings = FALSE
)

# Save callback rates and sample sizes
write.csv(
  results,
  "results/tables/table4_panelA_replication.csv",
  row.names = FALSE
)

# Save quality comparisons and p-values
quality_comparison <- data.frame(
  Name_Group = rownames(comparison),
  comparison,
  row.names = NULL
)

write.csv(
  quality_comparison,
  "results/tables/table4_quality_comparison.csv",
  row.names = FALSE
)

cat("\nTable 4 reproduction results saved successfully.\n")
