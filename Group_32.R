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

# Report exact duplicate records and genre counts
cat("\nExact duplicate records:\n")
cat(sum(duplicated(books)), "\n")

cat("\nGenre distribution in the original dataset:\n")
print(table(books$Genre))

# Keep one record per book and year, then give each unique title equal weight
books_clean <- books |>
  distinct(Name, Year, .keep_all = TRUE)

book_level <- books_clean |>
  group_by(Name, Genre) |>
  summarise(
    book_rating = mean(`User Rating`),
    appearances = n(),
    .groups = "drop"
  ) |>
  mutate(Genre = factor(Genre, levels = c("Fiction", "Non Fiction")))

cat("\nCleaning results:\n")
cat("Original records:", nrow(books), "\n")
cat("Records after removing repeated book-year entries:", nrow(books_clean), "\n")
cat("Unique book titles:", nrow(book_level), "\n")
cat("\nUnique books by genre:\n")
print(count(book_level, Genre))

# Compare rating distributions across unique book titles
genre_summary <- book_level |>
  group_by(Genre) |>
  summarise(
    n = n(),
    mean_rating = mean(book_rating),
    sd_rating = sd(book_rating),
    median_rating = median(book_rating),
    .groups = "drop"
  )

cat("\nRating summary by genre:\n")
print(genre_summary)

dir.create("results", showWarnings = FALSE)
write_csv(genre_summary, "results/genre_rating_summary.csv")
cat("\nSaved genre rating summary to results/genre_rating_summary.csv\n")

rating_boxplot <- ggplot(book_level, aes(x = Genre, y = book_rating, fill = Genre)) +
  geom_boxplot(show.legend = FALSE) +
  labs(
    title = "Average Amazon Bestseller Ratings by Genre",
    x = "Book genre",
    y = "Mean user rating per book (stars)"
  ) +
  theme_minimal()

rating_histogram <- ggplot(book_level, aes(x = book_rating, fill = Genre)) +
  geom_histogram(binwidth = 0.1, color = "white") +
  facet_wrap(~Genre) +
  labs(
    title = "Distribution of Mean Book Ratings by Genre",
    x = "Mean user rating per book (stars)",
    y = "Number of unique books"
  ) +
  theme_minimal() +
  theme(legend.position = "none")

dir.create("figures", showWarnings = FALSE)
ggsave("figures/ratings_by_genre.png", rating_boxplot, width = 7, height = 5)
ggsave("figures/rating_distribution_by_genre.png", rating_histogram, width = 7, height = 5)

# Test whether mean book-level ratings differ between Fiction and Non Fiction
cat("\nWelch two-sample t-test for mean book ratings by genre:\n")
cat("H0: Mean book-level ratings are equal between genres.\n")
cat("H1: Mean book-level ratings differ between genres.\n")

rating_test <- t.test(book_rating ~ Genre, data = book_level)
print(rating_test)

decision <- if (rating_test$p.value < 0.05) {
  "Reject H0 at the 0.05 significance level."
} else {
  "Do not reject H0 at the 0.05 significance level."
}
cat("\nConclusion:", decision, "\n")

# Robustness check: Wilcoxon rank-sum test (does not assume normality)
cat("\nWilcoxon rank-sum test for book ratings by genre:\n")
cat("H0: Rating distributions are the same in both genres.\n")
cat("H1: Rating distributions differ between genres.\n")

wilcox_test <- wilcox.test(book_rating ~ Genre, data = book_level, exact = FALSE)
print(wilcox_test)

wilcox_decision <- if (wilcox_test$p.value < 0.05) {
  "Reject H0 at the 0.05 significance level."
} else {
  "Do not reject H0 at the 0.05 significance level."
}
cat("\nWilcoxon conclusion:", wilcox_decision, "\n")


# Create a summary of the statistical test results
final_results <- data.frame(
  Test = c("Independent Samples T-test", "Wilcoxon Rank-Sum Test"),
  Statistic = c(
    as.numeric(rating_test$statistic),
    as.numeric(wilcox_test$statistic)
  ),
  P_Value = c(
    rating_test$p.value,
    wilcox_test$p.value
  ),
  Conclusion = c(
    decision,
    wilcox_decision
  )
)

# Export final statistical results
dir.create("results", showWarnings = FALSE)

write.csv(
  final_results,
  "results/final_statistical_results.csv",
  row.names = FALSE
)

cat("\nFinal statistical results saved successfully to:")
cat("\nresults/final_statistical_results.csv\n")

cat("\n============================================\n")
cat("STATISTICAL ANALYSIS COMPLETED SUCCESSFULLY\n")
cat("============================================\n")

# Final statistical analysis completed.
# Contributor: Chukwuemeka-Dike
# Institution: University of Hertfordshire
