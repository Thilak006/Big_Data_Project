# ==========================================================
# STEP 1 — Install and load required libraries
# ==========================================================
# Set CRAN mirror (required)
options(repos = c(CRAN = "https://cloud.r-project.org"))

# Function to safely install and load packages
install_and_load <- function(packages) {
  for (pkg in packages) {
    if (!require(pkg, character.only = TRUE, quietly = TRUE)) {
      install.packages(pkg)
      library(pkg, character.only = TRUE)
    }
  }
}

# Install and load required packages
required_packages <- c("ggplot2", "dplyr", "reshape2", "textreuse")
install_and_load(required_packages)

# Set seed for reproducibility
set.seed(123)
# ==========================================================
# STEP 2 — Load your dataset
# ==========================================================
# Define file path (using the correct filename in current directory)
data_file <- "Customer Flight Activity.csv"
# Check if file exists
if (!file.exists(data_file)) {
  stop(paste("Error: Data file not found at:", normalizePath(data_file)))
}

# Read data with error handling
tryCatch({
  data <- read.csv(data_file, header = TRUE, stringsAsFactors = FALSE)
  
  # Check required columns
  required_cols <- c("Loyalty.Number", "Total.Flights", "Distance",
                    "Points.Accumulated", "Points.Redeemed",
                    "Dollar.Cost.Points.Redeemed")
  
  if (!all(required_cols %in% colnames(data))) {
    missing_cols <- setdiff(required_cols, colnames(data))
    stop(paste("Missing required columns:", paste(missing_cols, collapse = ", ")))
  }
  
  # Keep only behavior-related variables and clean data
  data_clean <- data %>%
    select(all_of(required_cols)) %>%
    na.omit()
  
  # Quick check
  cat("\nFirst few rows of cleaned data:\n")
  print(head(data_clean))
  cat("\nDataset dimensions:", dim(data_clean), "\n")
  
}, error = function(e) {
  stop(paste("Error loading data:", e$message))
})
# ==========================================================
# STEP 3 — Summarize by each customer
# ==========================================================
# Average values for each Loyalty Number
customer_summary <- data_clean %>%
group_by(Loyalty.Number) %>%
summarise(across(everything(), \(x) mean(x, na.rm = TRUE)))
# View sample
head(customer_summary)
# ==========================================================
# STEP 4 — Convert numeric rows into "documents"
# ==========================================================
# Combine each customer's numeric pattern into one text line
# This creates your "shingled" version for LSH
customer_summary$text <- apply(round(customer_summary[-1], 2), 1, paste, collapse = " ")
# View the first few text entries
head(customer_summary$text)
# ==========================================================
# STEP 5 — Create MinHash signatures
# ==========================================================
# Define a MinHash generator (100 hash functions)
minhash_gen <- minhash_generator(n = 100, seed = 123)
# Build a corpus (like a collection of documents)
corpus <- TextReuseCorpus(
text = customer_summary$text,
tokenizer = tokenize_ngrams, # breaks text into 2-character shingles
n = 2,
minhash_func = minhash_gen
)
corpus # should show number of documents
# ==========================================================
# STEP 6 — Build the LSH index
# ==========================================================
# Create buckets based on similarity bands
lsh_buckets <- lsh(corpus, bands = 20, progress = FALSE)
lsh_buckets # should show a tibble with doc and bucket IDs
# ==========================================================
# STEP 7 — Find candidate similar pairs
# ==========================================================
candidates <- lsh_candidates(lsh_buckets)
candidates # number of candidate pairs found
# ==========================================================
# STEP 8 — Measure actual similarity
# ==========================================================
similarities <- lsh_compare(candidates, corpus, jaccard_similarity)
# Sort by highest similarity score
similarities <- similarities[order(-similarities$score), ]
# View the top 10
head(similarities, 10)
# ==========================================================
# STEP 9 — Match back to real customer IDs
# ==========================================================
# Start fresh from your existing 'similarities' with only doc columns
similarities <- similarities[, c("a", "b", "score")]
# Recreate your ID lookup
customer_ids <- data.frame(
doc = paste0("doc-", 1:nrow(customer_summary)),
LoyaltyNumber = customer_summary$Loyalty.Number
)
# Merge for both 'a' and 'b'
similarities <- merge(similarities, customer_ids, by.x = "a", by.y = "doc")
similarities <- merge(similarities, customer_ids, by.x = "b", by.y = "doc",
suffixes = c("_A", "_B"))
# Check your final result
head(similarities, 10)
# ==========================================================
# STEP 10 — Explore and visualize results
# ==========================================================
if (exists("similarities") && nrow(similarities) > 0) {
  # Basic statistics
  cat("\n=== Similarity Analysis ===\n")
  cat("Total customer pairs:", nrow(similarities), "\n")
  cat("Perfect matches (score = 1):", sum(similarities$score == 1), "\n")
  cat("Strong similarity (score ≥ 0.8):", sum(similarities$score >= 0.8), "\n")
  
  # Distribution of similarity scores
  cat("\nSimilarity score distribution:\n")
  print(summary(similarities$score))
  
  # Visualize similarity distribution
  similarity_plot <- ggplot(similarities, aes(x = score)) +
    geom_histogram(binwidth = 0.05, fill = "steelblue", color = "white") +
    labs(title = "Distribution of Customer Similarity Scores",
         x = "Jaccard Similarity Score",
         y = "Number of Pairs") +
    theme_minimal()
  
  print(similarity_plot)
  
  # Save results
  output_dir <- "results"
  if (!dir.exists(output_dir)) dir.create(output_dir, recursive = TRUE)
  
  # Save similarity results
  write.csv(similarities, 
            file = file.path(output_dir, "customer_similarities.csv"), 
            row.names = FALSE)
  
  # Save visualization
  ggsave(file.path(output_dir, "similarity_distribution.png"), 
         plot = similarity_plot, 
         width = 8, height = 6, dpi = 300)
  
  cat("\nResults saved to:", normalizePath(output_dir), "\n")
  
} else {
  warning("No similar customer pairs found. Consider adjusting the similarity threshold.")
}
similar_high <- similarities[similarities$score >= 0.8, ]
head(similar_high, 20)
# Count how many unique customers appear in high-similarity pairs
length(unique(c(similar_high$LoyaltyNumber_A, similar_high$LoyaltyNumber_B)))
# ==========================================================
# OPTIONAL — If you want faster tests
# ==========================================================
# You can limit to a smaller sample before running LSH:
# corpus <- corpus[1:3000]
# (Then repeat from Step 6)