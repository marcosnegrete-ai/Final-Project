# STAT 156 Final Project
# Prepare Cleaned Dataset with Advertisement ID
# Bertrand & Mullainathan (2004)

# Step 1: Load the datasets
original <- read.csv("Stat 156 Project Data.csv")
cleaned <- read.csv("Stat 156 - Cleaned Data Set V1.csv")

# Step 2: Verify row counts
stopifnot(nrow(original) == nrow(cleaned))

# Step 3: Verify alignment of shared variables
common_vars <- intersect(names(original), names(cleaned))

matches <- sapply(common_vars, function(v) {
  identical(
    as.character(original[[v]]),
    as.character(cleaned[[v]])
  )
})

stopifnot(all(matches))

# Step 4: Add advertisement ID
stopifnot("adid" %in% names(original))
stopifnot(!("adid" %in% names(cleaned)))

data_with_adid <- cleaned
data_with_adid$adid <- original$adid

# Step 5: Save as a NEW dataset
dir.create("data", showWarnings = FALSE)

write.csv(
  data_with_adid,
  "data/cleaned_data_with_adid.csv",
  row.names = FALSE
)

# Step 6: Verify output
cat("Dataset created successfully!\n")
cat("Observations:", nrow(data_with_adid), "\n")
cat("Variables:", ncol(data_with_adid), "\n")
cat("Unique advertisement IDs:",
    length(unique(data_with_adid$adid)), "\n")
cat("Missing advertisement IDs:",
    sum(is.na(data_with_adid$adid)), "\n")
