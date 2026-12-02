# Load dataset and wrangle Genre into a clean factor
# Load dataset 
df <- read.csv("bestsellers with categories.csv", stringsAsFactors = FALSE)
names(df)[names(df) == "User.Rating"] <- "UserRating"
df$Genre <- factor(df$Genre, levels = c("Fiction", "Non Fiction"))

# Check group means using aggregate()
genreMeans <- aggregate(df$UserRating ~ df$Genre, FUN = mean)
colnames(genreMeans) <- c("Genre", "MeanRating")
print(genreMeans)