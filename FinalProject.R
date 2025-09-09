#Programming 1 - Final Project
#Your name(s): Kathryn Anderson, Kirubel Bekele, Novleen Cheema, Will Salvi


# Preparation: Load packages used in this session of R
require(ggplot2)
require(dplyr)
require(stargazer)

# Load the data sets
Listings = read.csv("Listings.csv", na.strings = c("","NA"))
Reviews = read.csv("Reviews.csv")

#Join the data sets
Listings = Listings %>% 
  left_join(Reviews, by = c('id' = 'listing_id'))

#change 0 to NULL
Listings$avg_rating[Listings$avg_rating==0] = NA

#check for NULL values
apply(Listings, 2, anyNA)
sum(is.na(Listings$host_acceptance_rate))
sum(is.na(Listings$bedrooms))
sum(is.na(Listings$avg_rating))
sum(is.na(Listings$room_type))

#replacing NULL values
MissingaRating = which(is.na(Listings$avg_rating))
Listings$avg_rating[MissingaRating] = mean(Listings$avg_rating, na.rm = T)  #replace nulls with avg
sum(is.na(Listings$avg_rating))

MissingRoomType = which(is.na(Listings$room_type))
Listings$room_type[MissingRoomType] = names(which.max(table(Listings$room_type))) #replace nulls with mode
sum(is.na(Listings$room_type))

airbnbData = Listings %>% 
  select(-bedrooms,-host_acceptance_rate)
anyNA(airbnbData)


#1. data analysis
dim(airbnbData)
str(airbnbData)
summary(airbnbData)
hist(airbnbData$avg_rating)

#2. show the highest avg price by neighborhood and room type
airbnbData %>% 
  group_by(neighborhood,room_type) %>%
  summarise(avgPrice = mean(price)) %>% 
  arrange(-avgPrice) %>% 
  ungroup() %>% 
  slice_head(n = 1)

#show the lowest avg price by neighborhood and room type
airbnbData %>% 
  group_by(neighborhood,room_type) %>%
  summarise(avgPrice = mean(price)) %>% 
  arrange(-avgPrice) %>% 
  ungroup() %>% 
  slice_tail(n = 1)

#show the highest SD price by neighborhood and room type
airbnbData %>% 
  group_by(neighborhood,room_type) %>%
  summarise(stDev = sd(price)) %>% 
  arrange(-stDev) %>% 
  ungroup() %>% 
  slice_head(n = 1)

#show the lowest SD price by neighborhood and room type
airbnbData %>% 
  group_by(neighborhood,room_type) %>%
  summarise(stDev = sd(price)) %>% 
  arrange(-stDev) %>% 
  ungroup() %>% 
  slice_tail(n = 1)

#3. 90% confidence interval
PhatSuper = mean(airbnbData$superhost)
PhatSuper
StdErrSuper = sqrt((PhatSuper * (1 - PhatSuper) / nrow(airbnbData)))
StdErrSuper
UpperSuper = round(PhatSuper + qnorm(.95) * StdErrSuper, digits = 4)
LowerSuper = round(PhatSuper - qnorm(.95) * StdErrSuper, digits = 4)
UpperSuper
LowerSuper
print(paste("We are confident that 90% of the proportion of superhosts falls between", LowerSuper, "and", UpperSuper))

#4. 95% confidence interval
PhatPrice = mean(airbnbData$price)
PhatPrice
SDPrice = sd(airbnbData$price)
SDPrice
StdErrPrice = SDPrice / sqrt(nrow(airbnbData))
StdErrPrice
UpperPrice = round(PhatPrice + qnorm(.975) * StdErrPrice, digits = 4)
LowerPrice = round(PhatPrice - qnorm(.975) * StdErrPrice, digits = 4)
UpperPrice
LowerPrice
print(paste("We are confident that 95% of the average price falls between", LowerPrice, "and", UpperPrice))

#5. Test the 95% confidence interval
t.test(airbnbData$avg_rating, mu=4, alternative = "greater")

#6. correlation with price
correlations <- cor(airbnbData[, sapply(airbnbData, is.numeric)], use = "complete.obs")
cor_with_price <- correlations["price",]

# Sort and pick top 2 correlated variables
sorted_cor <- sort(cor_with_price, decreasing = TRUE)
top_correlated <- names(sorted_cor[2:3]) # Excluding the price-price correlation
top_correlated

#7. Plot of Price
airbnbData %>% 
  ggplot(aes(price)) +
  geom_histogram(fill = "darkgreen") +
  theme_minimal() +
  labs(x = "Price", 
       y = "Count",
       title = "Price Histogram") +
  theme(plot.title = element_text(hjust = .5))

#8. Price Regressions
TypeReg = lm(price~room_type, airbnbData)
summary(TypeReg)

HoodReg = lm(price~neighborhood, airbnbData)
summary(HoodReg)

stargazer(TypeReg, HoodReg, type= "text",
          column.labels = c("Room Type", "Neighborhood"),
          model.numbers = F,
          dep.var.caption = "Price",
          dep.var.labels.include = F,
          keep.stat = c("ser","rsq","adj.rsq"),
          df = F)

          