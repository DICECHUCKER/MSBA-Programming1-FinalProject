#Libraries and loading datasets
library(tidyverse)
library (ggplot2)

listings <- read.csv("Listings.csv")
reviews <- read.csv("Reviews.csv")

#Combine the datasets

combined_data <- left_join(listings, reviews, by = c("id" = "listing_id"))

#Missing values and replace null values in avg_rating with its mean
combined_data$avg_rating[is.na(combined_data$avg_rating)] <- mean(combined_data$avg_rating, na.rm = TRUE)

#Check for other missing values

print(sum(is.na(combined_data)))


#1)Visualization: Distribution of prices across neighborhoods

# Summary statistics
summary_stats <- summary(combined_data)

price_plot <- ggplot(combined_data, aes(x = neighborhood, y = price)) +
  geom_boxplot() +
  labs(title = "Distribution of Prices Across Neighborhoods", x = "Neighborhood", y = "Price") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

print(summary_stats)
print(price_plot)

#2)Price Analysis by Neighborhood and Room Type

# Find the combination with highest and lowest average price
price_avg <- combined_data %>%
  group_by(neighborhood, room_type) %>%
  summarise(avg_price = mean(price, na.rm = TRUE)) %>%
  arrange(-avg_price)
highest_avg_price <- price_avg[1, ]
lowest_avg_price <- price_avg[nrow(price_avg), ]

# Find the combination with highest and lowest price variability (standard deviation)
price_var <- combined_data %>%
  group_by(neighborhood, room_type) %>%
  summarise(std_dev = sd(price, na.rm = TRUE)) %>%
  arrange(-std_dev)
highest_var <- price_var[1, ]
lowest_var <- price_var[nrow(price_var), ]

print(highest_avg_price)
print(lowest_avg_price)
print(highest_var)
print(lowest_var)


#3)Confidence Interval for Proportion of Superhosts

library(stats)

#Proportion of superhosts
prop_superhost <- mean(combined_data$superhost == "T", na.rm = TRUE)

#Standard error for proportion
n <- nrow(combined_data)
std_error <- sqrt(prop_superhost * (1 - prop_superhost) / n)

#90% confidence interval
z_value <- qnorm(0.95) # One-tailed for 90% CI
ci_lower <- prop_superhost - z_value * std_error
ci_upper <- prop_superhost + z_value * std_error

print(paste("90% Confidence Interval for proportion of superhosts: [", ci_lower, ", ", ci_upper, "]"))


#4)Confidence Interval for Average Price

#95% confidence interval for average price
mean_price <- mean(combined_data$price, na.rm = TRUE)
std_dev_price <- sd(combined_data$price, na.rm = TRUE)
z_value_95 <- qnorm(0.975) # Two-tailed for 95% CI
ci_lower_price <- mean_price - z_value_95 * (std_dev_price / sqrt(n))
ci_upper_price <- mean_price + z_value_95 * (std_dev_price / sqrt(n))

print(paste("95% Confidence Interval for average price: [", ci_lower_price, ", ", ci_upper_price, "]"))


#5)Hypothesis Test for Average Rating

# Test if the average rating is greater than 4 at 95% confidence level

t_test_result <- t.test(combined_data$avg_rating, mu = 4, alternative = "greater")

print(t_test_result)


#6)Correlation with Price

#Correlations of all numeric variables with price
correlations <- cor(combined_data[, sapply(combined_data, is.numeric)], use = "complete.obs")
cor_with_price <- correlations["price",]

# Sort and pick top 2 correlated variables
sorted_cor <- sort(cor_with_price, decreasing = TRUE)
top_correlated <- names(sorted_cor[2:3]) # Excluding the price-price correlation

print(top_correlated)

#7)Visualization of Price

# Histogram for Price Distribution
price_hist <- ggplot(combined_data, aes(x = price)) +
  geom_histogram(aes(y = ..density..), bins = 50, fill = "blue", alpha = 0.7) +
  geom_density(color = "red") +
  labs(title = "Distribution of Prices", x = "Price", y = "Density") +
  theme_minimal()

print(price_hist)

#8)Regression Analysis

# Model 1: Price regressed on avg_rating, total_reviews, and accommodates
model1 <- lm(price ~ avg_rating + total_reviews + accommodates, data = combined_data)

# Model 2: Price regressed on neighborhood, room_type, and beds
model2 <- lm(price ~ neighborhood + room_type + beds, data = combined_data)

# Summarize and compare the results of the two models
summary_model1 <- summary(model1)
summary_model2 <- summary(model2)

print(summary_model1)
print(summary_model2)
