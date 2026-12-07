library(tidyverse)

# Import and validate the dataset fields used in the analysis
books <- read_csv(
  "bestsellers with categories.csv",
  show_col_types = FALSE
)

required_columns <- c("User Rating", "Genre")
missing_columns <- setdiff(required_columns, names(books))

if (length(missing_columns) > 0) {
  stop(
    "Required column(s) missing: ",
    paste(missing_columns, collapse = ", "),
    call. = FALSE
  )
}

cat("Dataset dimensions:\n")
cat("Rows:", nrow(books), "\n")
cat("Columns:", ncol(books), "\n")

# Inspect the dataset structure
glimpse(books)

# Report missing values and duplicate records
cat("\nMissing values by column:\n")
print(colSums(is.na(books)))

cat("\nDuplicate records:\n")
cat(sum(duplicated(books)), "\n")
