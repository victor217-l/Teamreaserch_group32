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

# Compare rating distributions between the two genres
genre_summary <- books |>
  group_by(Genre) |>
  summarise(
    n = n(),
    mean_rating = mean(`User Rating`),
    sd_rating = sd(`User Rating`),
    median_rating = median(`User Rating`),
    .groups = "drop"
  )

cat("\nRating summary by genre:\n")
print(genre_summary)

rating_boxplot <- ggplot(books, aes(x = Genre, y = `User Rating`, fill = Genre)) +
  geom_boxplot(show.legend = FALSE) +
  labs(
    title = "Amazon Bestseller User Ratings by Genre",
    x = "Book genre",
    y = "User rating (stars)"
  ) +
  theme_minimal()

rating_histogram <- ggplot(books, aes(x = `User Rating`, fill = Genre)) +
  geom_histogram(binwidth = 0.1, color = "white") +
  facet_wrap(~Genre) +
  labs(
    title = "Distribution of User Ratings by Genre",
    x = "User rating (stars)",
    y = "Number of books"
  ) +
  theme_minimal() +
  theme(legend.position = "none")

dir.create("figures", showWarnings = FALSE)
ggsave("figures/ratings_by_genre.png", rating_boxplot, width = 7, height = 5)
ggsave("figures/rating_distribution_by_genre.png", rating_histogram, width = 7, height = 5)

# Test whether mean ratings differ between Fiction and Non Fiction books
cat("\nWelch two-sample t-test for mean user ratings by genre:\n")
cat("H0: The mean user ratings are equal between genres.\n")
cat("H1: The mean user ratings differ between genres.\n")

rating_test <- t.test(`User Rating` ~ Genre, data = books)
print(rating_test)

decision <- if (rating_test$p.value < 0.05) {
  "Reject H0 at the 0.05 significance level."
} else {
  "Do not reject H0 at the 0.05 significance level."
}
cat("\nConclusion:", decision, "\n")
