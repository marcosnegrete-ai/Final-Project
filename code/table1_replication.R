
# STAT 156 Final Project
# Bertrand & Mullainathan (2004)
# Replication: Table 1

# Load cleaned dataset
data <- read.csv("Stat 156 - Cleaned Data Set V1.csv")

# Step 1: Calculate callback rates for each group
callback_white <- mean(data$call[data$race == "w"])
callback_black <- mean(data$call[data$race == "b"])

# Estimate Average Treatment Effect (ATE)
ate <- callback_white - callback_black

# Display results
cat("White-sounding callback rate:", callback_white, "\n")
cat("African-American-sounding callback rate:", callback_black, "\n")
cat("Estimated ATE:", ate, "\n")
cat("ATE in percentage points:", ate * 100, "\n")


# Step 2: Calculate the standard error of ATE

white_calls <- data$call[data$race == "w"]
black_calls <- data$call[data$race == "b"]

n_white <- length(white_calls)
n_black <- length(black_calls)

se_ate <- sqrt(
  var(white_calls) / n_white +
  var(black_calls) / n_black
)

cat("Standard Error of ATE:", se_ate, "\n")
cat("Standard Error in percentage points:", se_ate * 100, "\n")


# Step 3: Calculate the 95% Confidence Interval

z_critical <- qnorm(0.975)

ci_lower <- ate - z_critical * se_ate
ci_upper <- ate + z_critical * se_ate

cat("\n95% Confidence Interval:\n")
cat("Lower Bound:", ci_lower, "\n")
cat("Upper Bound:", ci_upper, "\n")


# Step 4: Hypothesis Test and P-value

# Calculate the Z-statistic
z_stat <- ate / se_ate

# Calculate two-sided p-value
p_value <- 2 * pnorm(-abs(z_stat))

# Display results
cat("\nHypothesis Test:\n")
cat("Z-statistic:", z_stat, "\n")
cat("P-value:", p_value, "\n")


# Step 5: Replicate Table 1 by City

# Calculate sample size for each group
city_counts <- aggregate(
  call ~ city + race,
  data = data,
  FUN = length
)

names(city_counts)[3] <- "n"

# Calculate callback rates by city and race
city_rates <- aggregate(
  call ~ city + race,
  data = data,
  FUN = mean
)

city_rates$call <- round(city_rates$call * 100, 2)
names(city_rates)[3] <- "callback_rate"

# Combine results
city_results <- merge(
  city_counts,
  city_rates,
  by = c("city", "race")
)

cat("\nTable 1: Callback Rates by City\n")
print(city_results)


# Step 6: Calculate ATE by City

for (city_code in c("b", "c")) {

  city_data <- subset(data, city == city_code)

  white_rate <- mean(
    city_data$call[city_data$race == "w"]
  )

  black_rate <- mean(
    city_data$call[city_data$race == "b"]
  )

  city_ate <- white_rate - black_rate

  city_name <- ifelse(
    city_code == "b", "Boston", "Chicago"
  )

  cat("\nCity:", city_name, "\n")
  cat("ATE:", city_ate, "\n")
  cat("ATE in percentage points:", city_ate * 100, "\n")
}


# Step 7: Replicate city-level p-values
# Two-proportion test without continuity correction

for (city_code in c("b", "c")) {

  d_city <- subset(data, city == city_code)

  white <- subset(d_city, race == "w")
  black <- subset(d_city, race == "b")

  test <- prop.test(
    x = c(sum(white$call), sum(black$call)),
    n = c(nrow(white), nrow(black)),
    correct = FALSE
  )

  city_name <- ifelse(city_code == "b", "Boston", "Chicago")

  cat("\n", city_name, "p-value:", test$p.value, "\n")
}


# Step 8: Replicate Table 1 by Gender

# Count resumes and callbacks by gender and race
gender_counts <- with(
  data,
  table(sex, race, call)
)

cat("\nTable 1: Gender Callback Counts\n")
print(gender_counts)

# Calculate callback rates
gender_rates <- aggregate(
  call ~ sex + race,
  data = data,
  FUN = mean
)

gender_rates$call <- round(gender_rates$call * 100, 2)

cat("\nTable 1: Callback Rates by Gender (%)\n")
print(gender_rates)


# Step 9: Female Administrative and Sales Jobs

# Keep female applicants
female_data <- subset(data, sex == "f")

# Calculate callback rates by job type and race
job_rates <- aggregate(
  call ~ kind + race,
  data = female_data,
  FUN = mean
)

# Convert to percentages
job_rates$call <- round(job_rates$call * 100, 2)

cat("\nTable 1: Female Callback Rates by Job Type (%)\n")
print(job_rates)


# Step 10: Verify Female Job-Type Results

for (job_code in c("a", "s")) {

  d_job <- subset(
    data,
    sex == "f" & kind == job_code
  )

  white <- subset(d_job, race == "w")
  black <- subset(d_job, race == "b")

  test <- prop.test(
    x = c(sum(white$call), sum(black$call)),
    n = c(nrow(white), nrow(black)),
    correct = FALSE
  )

  job_name <- ifelse(
    job_code == "a", "Administrative", "Sales"
  )

  cat("\nJob Type:", job_name, "\n")
  cat("White sample size:", nrow(white), "\n")
  cat("Black sample size:", nrow(black), "\n")
  cat("P-value:", test$p.value, "\n")
}


# Step 11: Verify Gender-Level P-values

for (gender_code in c("f", "m")) {

  d_gender <- subset(data, sex == gender_code)

  white <- subset(d_gender, race == "w")
  black <- subset(d_gender, race == "b")

  test <- prop.test(
    x = c(sum(white$call), sum(black$call)),
    n = c(nrow(white), nrow(black)),
    correct = FALSE
  )

  gender_name <- ifelse(
    gender_code == "f", "Female", "Male"
  )

  cat("\nGender:", gender_name, "\n")
  cat("White sample size:", nrow(white), "\n")
  cat("Black sample size:", nrow(black), "\n")
  cat("P-value:", test$p.value, "\n")
}


# Step 12: Create Complete Table 1 Replication

# Function to summarize each subgroup
make_row <- function(group_name, d) {

  white <- subset(d, race == "w")
  black <- subset(d, race == "b")

  white_rate <- mean(white$call)
  black_rate <- mean(black$call)

  test <- prop.test(
    x = c(sum(white$call), sum(black$call)),
    n = c(nrow(white), nrow(black)),
    correct = FALSE
  )

  data.frame(
    Group = group_name,
    White_N = nrow(white),
    Black_N = nrow(black),
    White_Rate = round(white_rate * 100, 2),
    Black_Rate = round(black_rate * 100, 2),
    Ratio = round(white_rate / black_rate, 2),
    Difference_pp = round(
      (white_rate - black_rate) * 100, 2
    ),
    P_Value = round(test$p.value, 4)
  )
}

# Combine all seven groups
table1_results <- do.call(rbind, list(
  make_row("All resumes", data),
  make_row("Chicago", subset(data, city == "c")),
  make_row("Boston", subset(data, city == "b")),
  make_row("Females", subset(data, sex == "f")),
  make_row("Female Admin",
           subset(data, sex == "f" & kind == "a")),
  make_row("Female Sales",
           subset(data, sex == "f" & kind == "s")),
  make_row("Males", subset(data, sex == "m"))
))

# Display final results
cat("\nComplete Table 1 Replication:\n")
print(table1_results, row.names = FALSE)

# Save results for our report
dir.create("results/tables",
           recursive = TRUE,
           showWarnings = FALSE)

write.csv(
  table1_results,
  "results/tables/table1_replication.csv",
  row.names = FALSE
)
