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


# Display genre distribution
cat("\nGenre Distribution:\n")
print(table(books$Genre))

# Remove duplicate title-year entries
books_clean <- books %>%
  distinct(Name, Year, .keep_all = TRUE)

# Aggregate repeated book titles
book_level <- books_clean %>%
  group_by(Name, Genre) %>%
  summarise(
    mean_rating = mean(`User Rating`, na.rm = TRUE),
    appearances = n(),
    .groups = "drop"
  )

# Set genre order for analysis
book_level <- book_level %>%
  mutate(
    Genre = factor(
      Genre,
      levels = c("Fiction","Non Fiction")
    )
  )

# Display cleaning results
cat("\nCLEANING RESULTS:\n")
cat("Original records:", nrow(books), "\n")
cat("After removing duplicate title-year entries:",
    nrow(books_clean), "\n")
cat("Unique book titles:", nrow(book_level), "\n")

cat("\nBooks by Genre:\n")
print(count(book_level, Genre))

