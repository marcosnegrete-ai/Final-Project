# STAT 156 Final Project
# Bertrand & Mullainathan (2004)
# Data Cleaning and Preparation
#
# Goal:
# Create one consistent cleaned dataset
# for all reproduction and re-analysis.

# Step 1: Load original dataset
raw <- read.csv(
  "Stat 156 Project Data.csv",
  stringsAsFactors = FALSE
)

cat("Original dataset:\n")
cat("Observations:", nrow(raw), "\n")
cat("Variables:", ncol(raw), "\n\n")


# Step 2: Select relevant variables
selected_vars <- c(
  "race",
  "city",
  "sex",
  "kind",
  "call",
  "h",
  "education",
  "yearsexp",
  "ofjobs",
  "honors",
  "volunteer",
  "military",
  "computerskills",
  "specialskills",
  "id",
  "ad",
  "adid"
)

stopifnot(
  all(selected_vars %in% names(raw))
)

cleaned <- raw[, selected_vars, drop = FALSE]


# Step 3: Standardize variable names
names(cleaned)[
  names(cleaned) == "yearsexp"
] <- "prevyears"

names(cleaned)[
  names(cleaned) == "military"
] <- "militaryexp"


# Step 4: Validate cleaned dataset
stopifnot(
  nrow(cleaned) == 4870,
  ncol(cleaned) == 17,
  length(unique(cleaned$adid)) == 1323,
  !anyNA(cleaned$adid),
  all(cleaned$race %in% c("w", "b")),
  all(cleaned$call %in% c(0, 1)),
  all(cleaned$h %in% c(0, 1))
)

cat("Prepared dataset:\n")
cat("Observations:", nrow(cleaned), "\n")
cat("Variables:", ncol(cleaned), "\n")
cat("Advertisement clusters:",
    length(unique(cleaned$adid)), "\n\n")


# Step 5: Verify against existing dataset
output_path <- "data/cleaned_data_with_adid.csv"

if (file.exists(output_path)) {

  existing <- read.csv(
    output_path,
    stringsAsFactors = FALSE
  )

  stopifnot(
    identical(names(existing), names(cleaned)),
    identical(dim(existing), dim(cleaned))
  )

  matches <- vapply(
    names(cleaned),
    function(v) {
      isTRUE(all.equal(
        existing[[v]],
        cleaned[[v]],
        check.attributes = FALSE
      ))
    },
    logical(1)
  )

  if (!all(matches)) {
    stop(paste(
      "Variables do not match:",
      paste(names(matches)[!matches],
            collapse = ", ")
    ))
  }

  cat("Verification PASSED!\n")
  cat("All 17 variables match the existing dataset.\n")

} else {

  # Only create a new CSV if one does not exist
  dir.create(
    "data",
    recursive = TRUE,
    showWarnings = FALSE
  )

  write.csv(
    cleaned,
    output_path,
    row.names = FALSE
  )

  cat("New cleaned dataset created successfully!\n")
}

cat("\nData preparation completed.\n")
