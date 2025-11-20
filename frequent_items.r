############################################################
# Apriori on Customer Flight Activity - R Implementation
# k-pass Apriori (k <= 3) with visualizations
############################################################

# Load required packages
library(dplyr)
library(ggplot2)
library(reshape2)

#-----------------------------------------------------------
# STEP 1: LOAD DATASET
#-----------------------------------------------------------

# Using the current directory for input and output
data_path   <- "Customer Flight Activity.csv"
output_dir  <- "output"

if (!dir.exists(output_dir)) dir.create(output_dir, recursive = TRUE)

df <- read.csv(data_path, stringsAsFactors = FALSE)

cat("Rows:", nrow(df), "\n")
cat("Unique customers:", length(unique(df$Loyalty.Number)), "\n\n")

#-----------------------------------------------------------
# STEP 2: TRANSFORM NUMERIC FEATURES INTO BEHAVIORAL ITEMS
#-----------------------------------------------------------

categorize_flights <- function(x) {
  if (x > 10) return("Flights_High")
  if (x >= 5) return("Flights_Medium")
  if (x >= 1) return("Flights_Low")
  return("Flights_Zero")
}

categorize_distance <- function(x) {
  if (x > 10000) return("Distance_Long")
  if (x >= 5000) return("Distance_Medium")
  if (x >= 1) return("Distance_Short")
  return("Distance_Zero")
}

categorize_points <- function(x) {
  if (x > 20000) return("Points_High")
  if (x >= 10000) return("Points_Medium")
  if (x >= 1) return("Points_Low")
  return("Points_Zero")
}

categorize_redeemed <- function(x) {
  if (x > 0) return("Redeemed_Yes")
  return("Redeemed_No")
}

df <- df %>%
  mutate(
    Flight_Item   = sapply(Total.Flights, categorize_flights),
    Distance_Item = sapply(Distance, categorize_distance),
    Points_Item   = sapply(Points.Accumulated, categorize_points),
    Redeem_Item   = sapply(Points.Redeemed, categorize_redeemed),
    Month_Item    = paste0("Month_", Month)
  )

#-----------------------------------------------------------
# STEP 3: BUILD BASKETS PER CUSTOMER (LOYALTY NUMBER)
#-----------------------------------------------------------

baskets_df <- df %>%
  group_by(Loyalty.Number) %>%
  summarise(
    Items = list(unique(c(
      Flight_Item,
      Distance_Item,
      Points_Item,
      Redeem_Item,
      Month_Item
    ))),
    .groups = "drop"
  )

transactions <- baskets_df$Items

# Export transformed baskets as CSV (Loyalty.Number + string of items)
baskets_export <- baskets_df %>%
  mutate(Itemset = sapply(Items, function(x) paste(sort(x), collapse = ","))) %>%
  select(Loyalty.Number, Itemset)

write.csv(baskets_export,
          file = file.path(output_dir, "flight_baskets_transformed.csv"),
          row.names = FALSE)

cat("Transformed baskets saved to output/flight_baskets_transformed.csv\n\n")

#-----------------------------------------------------------
# STEP 4: APRIORI IMPLEMENTATION (k <= 3) FROM SCRATCH
#-----------------------------------------------------------

apriori_algorithm <- function(transactions, min_support = 0.2, min_confidence = 0.5) {
  n <- length(transactions)
  
  # ----- L1: Frequent single items -----
  item_vec <- unlist(transactions)
  item_counts <- table(item_vec)
  L1_items <- names(item_counts)[(item_counts / n) >= min_support]
  
  # ----- L2: Frequent pairs -----
  pair_list <- c()
  for (basket in transactions) {
    freq_items <- intersect(basket, L1_items)
    if (length(freq_items) >= 2) {
      combs <- combn(sort(freq_items), 2, simplify = FALSE)
      pair_strs <- sapply(combs, function(x) paste(x, collapse = ","))
      pair_list <- c(pair_list, pair_strs)
    }
  }
  pair_counts <- table(pair_list)
  L2_pairs <- names(pair_counts)[(pair_counts / n) >= min_support]
  
  # ----- L3: Frequent triples -----
  triple_list <- c()
  for (basket in transactions) {
    freq_items <- intersect(basket, L1_items)
    if (length(freq_items) >= 3) {
      combs <- combn(sort(freq_items), 3, simplify = FALSE)
      triple_strs <- sapply(combs, function(x) paste(x, collapse = ","))
      triple_list <- c(triple_list, triple_strs)
    }
  }
  triple_counts <- if (length(triple_list) > 0) table(triple_list) else integer(0)
  L3_triples <- if (length(triple_counts) > 0) {
    names(triple_counts)[(triple_counts / n) >= min_support]
  } else character(0)
  
  # ----- Association rules from L2 -----
  rules <- data.frame(
    Antecedent = character(),
    Consequent = character(),
    Support = numeric(),
    Confidence = numeric(),
    stringsAsFactors = FALSE
  )
  
  for (pair_str in L2_pairs) {
    items <- unlist(strsplit(pair_str, ","))
    a <- items[1]
    b <- items[2]
    
    count_pair <- as.numeric(pair_counts[pair_str])
    support_pair <- count_pair / n
    
    count_a <- as.numeric(item_counts[a])
    count_b <- as.numeric(item_counts[b])
    
    conf_ab <- count_pair / count_a
    conf_ba <- count_pair / count_b
    
    if (conf_ab >= min_confidence) {
      rules <- rbind(
        rules,
        data.frame(
          Antecedent = a,
          Consequent = b,
          Support = support_pair,
          Confidence = conf_ab,
          stringsAsFactors = FALSE
        )
      )
    }
    if (conf_ba >= min_confidence) {
      rules <- rbind(
        rules,
        data.frame(
          Antecedent = b,
          Consequent = a,
          Support = support_pair,
          Confidence = conf_ba,
          stringsAsFactors = FALSE
        )
      )
    }
  }
  
  list(
    L1_items = L1_items,
    L2_pairs = L2_pairs,
    L3_triples = L3_triples,
    item_counts = item_counts,
    pair_counts = pair_counts,
    triple_counts = triple_counts,
    rules = rules
  )
}

# Run Apriori with same thresholds as Python
min_support    <- 0.2
min_confidence <- 0.5

ap_result <- apriori_algorithm(transactions, min_support, min_confidence)

L1_items      <- ap_result$L1_items
L2_pairs      <- ap_result$L2_pairs
L3_triples    <- ap_result$L3_triples
item_counts   <- ap_result$item_counts
pair_counts   <- ap_result$pair_counts
triple_counts <- ap_result$triple_counts
rules         <- ap_result$rules

cat("L1 size:", length(L1_items), "\n")
cat("L2 size:", length(L2_pairs), "\n")
cat("L3 size:", length(L3_triples), "\n")
cat("Number of rules:", nrow(rules), "\n\n")

#-----------------------------------------------------------
# STEP 5: VISUALIZATIONS (MATCH PYTHON OUTPUT)
#   1) Item frequency barplot
#   2) Support vs Confidence scatter
#   3) k-pass L1/L2/L3 line plot
#   4) Co-occurrence heatmap
#-----------------------------------------------------------

# 5.1 Item frequency barplot
item_freq_df <- data.frame(
  Item  = names(item_counts),
  Count = as.numeric(item_counts),
  stringsAsFactors = FALSE
)

p_freq <- ggplot(item_freq_df, aes(x = reorder(Item, -Count), y = Count)) +
  geom_bar(stat = "identity", fill = "steelblue") +
  theme_minimal() +
  labs(
    title = "Behavioral Item Frequency",
    x = "Item",
    y = "Count"
  ) +
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1))

ggsave(filename = file.path(output_dir, "freq.png"),
       plot = p_freq, width = 10, height = 5, dpi = 300)

# 5.2 Rules: Support vs Confidence scatter
if (nrow(rules) > 0) {
  rules$Label <- paste(rules$Antecedent, "→", rules$Consequent)
  
  p_rules <- ggplot(rules, aes(x = Support, y = Confidence)) +
    geom_point(color = "darkred") +
    geom_text(aes(label = Label), vjust = -0.5, size = 3) +
    theme_minimal() +
    labs(
      title = "Association Rules: Support vs Confidence",
      x = "Support",
      y = "Confidence"
    )
} else {
  p_rules <- ggplot() +
    annotate("text", x = 0.5, y = 0.5, label = "No rules generated",
             size = 6, color = "grey30") +
    theme_void()
}

ggsave(filename = file.path(output_dir, "rules.png"),
       plot = p_rules, width = 7, height = 5, dpi = 300)

# 5.3 k-pass summary (L1, L2, L3)
kpass_df <- data.frame(
  Level = factor(c("L1", "L2", "L3"), levels = c("L1", "L2", "L3")),
  Count = c(length(L1_items), length(L2_pairs), length(L3_triples))
)

p_kpass <- ggplot(kpass_df, aes(x = Level, y = Count, group = 1)) +
  geom_line(color = "darkgreen") +
  geom_point(size = 3, color = "darkgreen") +
  geom_text(aes(label = Count), vjust = -0.7, size = 4) +
  theme_minimal() +
  labs(
    title = "k-pass Frequent Itemsets (Flight Dataset)",
    x = "Level",
    y = "Number of Frequent Itemsets"
  )

ggsave(filename = file.path(output_dir, "kpass.png"),
       plot = p_kpass, width = 6, height = 4, dpi = 300)

# 5.4 Co-occurrence heatmap for frequent items (L1)
L1_vec <- L1_items
cooc_mat <- matrix(0, nrow = length(L1_vec), ncol = length(L1_vec),
                   dimnames = list(L1_vec, L1_vec))

if (length(pair_counts) > 0) {
  for (pair_str in names(pair_counts)) {
    items <- unlist(strsplit(pair_str, ","))
    a <- items[1]; b <- items[2]
    if (a %in% L1_vec && b %in% L1_vec) {
      cooc_mat[a, b] <- as.numeric(pair_counts[pair_str])
      cooc_mat[b, a] <- as.numeric(pair_counts[pair_str])
    }
  }
}

cooc_df <- melt(cooc_mat, varnames = c("Item1", "Item2"), value.name = "Count")

p_heat <- ggplot(cooc_df, aes(x = Item1, y = Item2, fill = Count)) +
  geom_tile(color = "white") +
  scale_fill_gradient(low = "white", high = "steelblue") +
  theme_minimal() +
  labs(
    title = "Behavioral Co-occurrence Heatmap",
    x = "Item",
    y = "Item",
    fill = "Count"
  ) +
  theme(
    axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1)
  )

ggsave(filename = file.path(output_dir, "heatmap.png"),
       plot = p_heat, width = 8, height = 6, dpi = 300)

cat("All visualizations saved in:", output_dir, "\n")
cat("Done.\n")