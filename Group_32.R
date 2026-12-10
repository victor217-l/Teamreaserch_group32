# Import original dataset
books <- read_csv(
  "bestsellers with categories.csv",
  show_col_types = FALSE
)

# Inspect dataset
cat("Original Dataset Dimensions:\n")
cat("Rows:", nrow(books), "\n")
cat("Columns:", ncol(books), "\n")
