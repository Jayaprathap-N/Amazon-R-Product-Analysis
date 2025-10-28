# ===========================================
# Amazon Product Ratings and Reviews Analysis
# ===========================================

library(tidyverse)
library(ggplot2)
library(dplyr)
library(stringr)

data <- read.csv("data/amazon.csv", stringsAsFactors = FALSE)

cat("Dataset Loaded Successfully!\n")
cat("Number of rows:", nrow(data), "\n")
cat("Number of columns:", ncol(data), "\n\n")

data <- distinct(data)
data <- data %>% filter(!is.na(rating) & rating != "")

data$discounted_price <- as.numeric(gsub("[^0-9.]", "", data$discounted_price))
data$actual_price <- as.numeric(gsub("[^0-9.]", "", data$actual_price))
data$discount_percentage <- as.numeric(gsub("%", "", data$discount_percentage))
data$rating <- as.numeric(data$rating)
data$rating_count <- as.numeric(gsub(",", "", data$rating_count))

cat("Basic summary of dataset:\n")
print(summary(data))

top_categories <- data %>%
  group_by(category) %>%
  summarise(total_products = n()) %>%
  arrange(desc(total_products)) %>%
  head(10)

cat("\nTop 10 categories:\n")
print(top_categories)

if(!dir.exists("outputs/plots")) dir.create("outputs/plots", recursive = TRUE)

p1 <- ggplot(top_categories, aes(x=reorder(category, total_products), y=total_products, fill=category)) +
  geom_bar(stat="identity") +
  coord_flip() +
  labs(title="Top 10 Product Categories", x="Category", y="Number of Products") +
  theme_minimal() +
  theme(legend.position="none")
ggsave("outputs/plots/top_categories.png", plot=p1, width=7, height=5)

p2 <- ggplot(data, aes(x=rating)) +
  geom_histogram(bins=20, fill="skyblue", color="black") +
  labs(title="Distribution of Product Ratings", x="Rating", y="Count") +
  theme_minimal()
ggsave("outputs/plots/rating_distribution.png", plot=p2, width=7, height=5)

p3 <- ggplot(data, aes(x=discount_percentage, y=rating)) +
  geom_point(alpha=0.5, color="purple") +
  labs(title="Discount % vs Rating", x="Discount Percentage", y="Rating") +
  theme_minimal()
ggsave("outputs/plots/discount_vs_rating.png", plot=p3, width=7, height=5)

avg_rating <- data %>%
  group_by(category) %>%
  summarise(avg_rating = mean(rating, na.rm = TRUE)) %>%
  arrange(desc(avg_rating)) %>%
  head(10)

p4 <- ggplot(avg_rating, aes(x=reorder(category, avg_rating), y=avg_rating, fill=category)) +
  geom_bar(stat="identity") +
  coord_flip() +
  labs(title="Top 10 Categories by Average Rating", x="Category", y="Average Rating") +
  theme_minimal() +
  theme(legend.position="none")
ggsave("outputs/plots/top_categories_by_rating.png", plot=p4, width=7, height=5)

cat("\n✅ All plots saved in 'outputs/plots/' folder!\n")
