
# STAT 156 Final Project
# Dataset Summary and Data Dictionary
# Bertrand & Mullainathan (2004)

# Step 1: Load datasets
raw <- read.csv("Stat 156 Project Data.csv")
d <- read.csv("data/cleaned_data_with_adid.csv")

stopifnot(
  nrow(raw) == 4870,
  nrow(d) == 4870,
  ncol(d) == 17
)

dir.create(
  "results/tables",
  recursive = TRUE,
  showWarnings = FALSE
)

# Step 2: Define the variable dictionary
dictionary <- data.frame(
  Variable = c(
    "race", "city", "sex", "kind",
    "call", "h", "education", "prevyears",
    "ofjobs", "honors", "volunteer",
    "militaryexp", "computerskills",
    "specialskills", "id", "ad", "adid"
  ),

  Description = c(
    "Racial signal of applicant name",
    "City of job application",
    "Gender signal of applicant name",
    "Original category code",
    "Employer callback indicator",
    "Resume quality indicator",
    "Education category",
    "Years of previous work experience",
    "Number of previous jobs listed",
    "Honors indicator",
    "Volunteer experience indicator",
    "Military experience indicator",
    "Computer skills indicator",
    "Special skills indicator",
    "Original ID code",
    "Original advertisement code",
    "Unique job advertisement identifier"
  ),

  Coding = c(
    "w = White; b = African-American",
    "c = Chicago; b = Boston",
    "f = Female; m = Male",
    "Original categorical codes; verify meaning",
    "1 = Callback; 0 = No callback",
    "1 = High quality; 0 = Low quality",
    "Original education category codes",
    "Numeric years",
    "Numeric count",
    "1 = Yes; 0 = No",
    "1 = Yes; 0 = No",
    "1 = Yes; 0 = No",
    "1 = Yes; 0 = No",
    "1 = Yes; 0 = No",
    "Original code; verify meaning",
    "Original code; verify meaning",
    "Advertisement ID"
  ),

  stringsAsFactors = FALSE
)

# Check dictionary matches our cleaned data
stopifnot(
  identical(dictionary$Variable, names(d))
)

# Step 3: Count missing values
dictionary$Missing_N <- vapply(
  dictionary$Variable,
  function(v) sum(is.na(d[[v]])),
  integer(1)
)

# Step 4: Save variable dictionary
write.csv(
  dictionary,
  "results/tables/variable_dictionary.csv",
  row.names = FALSE
)

# Step 5: Create dataset summary
summary_table <- data.frame(
  Characteristic = c(
    "Original observations",
    "Original variables",
    "Cleaned observations",
    "Retained variables",
    "White-sounding names",
    "African-American-sounding names",
    "Low-quality resumes",
    "High-quality resumes",
    "Unique job advertisements",
    "Overall callback rate",
    "White callback rate",
    "African-American callback rate"
  ),

  Value = c(
    nrow(raw),
    ncol(raw),
    nrow(d),
    ncol(d),
    sum(d$race == "w"),
    sum(d$race == "b"),
    sum(d$h == 0),
    sum(d$h == 1),
    length(unique(d$adid)),
    sprintf("%.2f%%", 100 * mean(d$call)),
    sprintf("%.2f%%",
            100 * mean(d$call[d$race == "w"])),
    sprintf("%.2f%%",
            100 * mean(d$call[d$race == "b"]))
  ),

  stringsAsFactors = FALSE
)

# Step 6: Save dataset summary
write.csv(
  summary_table,
  "results/tables/dataset_summary.csv",
  row.names = FALSE
)

# Step 7: Display results
cat("\nDataset Summary\n")
cat("-----------------------------\n")
print(summary_table, row.names = FALSE)

cat("\nData Dictionary\n")
cat("-----------------------------\n")
print(dictionary, row.names = FALSE)

cat("\nBoth CSV files saved successfully.\n")
