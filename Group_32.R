library(tidyverse)

# Import original dataset
books <- read_csv(
  "bestsellers with categories.csv",
  show_col_types = FALSE
)

# Inspect dataset
cat("Original Dataset Dimensions:\n")
cat("Rows:", nrow(books), "\n")
cat("Columns:", ncol(books), "\n")


# Display structure
glimpse(books)

# Check missing values
cat("\n Missing Values: \n")
print(colSums(is.na(books)))

# Check duplicate records
cat("\nDuplicate Records:\n")
print(sum(duplicated(books)))
