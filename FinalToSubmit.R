#Programming 1 - Final Project
#Your name(s): Kathryn Anderson, Kirubel Bekele, Novleen Cheema, Will Salvi, Thomas Hoover


# Preparation: Load packages used in this session of R

# Load ggplot2
require(ggplot2)
# Load dplyr
require(dplyr)
# Load stargazer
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

#Check for NAs
airbnbData = Listings %>% 
  select(-bedrooms,-host_acceptance_rate)
anyNA(airbnbData)


#1. data analysis


dim(airbnbData) # Return the dimensions of airbnbData
str(airbnbData) # Return the structure of airbnbData
summary(airbnbData) # Return the summary of airbnbData
hist(airbnbData$avg_rating) # Return a histogram of how frequently each rating occurs

type_freq = table(airbnbData$superhost,airbnbData$neighborhood) # Return the frequency of each neighborhood
print(type_freq)
contingency = prop.table(type_freq) # Create Contingency Table for the proportion of Superhosts per neighborhood
addmargins(contingency) 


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

#3.Compute and report a 90% confidence interval for the proportion of superhosts 
#in the population using the available sample. Provide an interpretation of the 
#computed confidence interval.

phat = mean(airbnbData$superhost) #Proportion of Superhosts
s1 = sqrt(phat*(1-phat)/(nrow(airbnbData))) #Standard error
z1 = qnorm(.95) #Critical Value for 10% alpha 

margin1 = z1*s1 #Margin of Error
lowertail1 = round(phat - margin1, digits=4)
uppertail1 = round(phat + margin1, digits=4)
print(paste("We are confident that 90% of the proportion of superhosts falls between", lowertail1, "and", uppertail1))


#There is a 90% chance that an interval of 0.4070 and 0.4463 will contain 
#the population mean for the proportion of Superhosts in Washington D.C.

#4. Compute and report a 95% confidence interval for the average price of the
#population using the available sample. Provide an interpretation of the 
#computed confidence interval.


xbar2 = mean(airbnbData$price) #Average of price 
s2 = sd(airbnbData$price)/sqrt(nrow(airbnbData)) #Standard Error
n = nrow(airbnbData) #NUmber of rows in airbnbData

margin = qt(.975,df = n-1)*s2 #Margin of Error
lowertail2 = round(xbar2 - margin, digits=4)
uppertail2 = round(xbar2 + margin, digits=4)
print(paste("We are confident that 95% of the proportion of superhosts falls between", lowertail2, "and", uppertail2))


#5)Hypothesis Test for Average Rating

# Test if the average rating is greater than 4 at 95% confidence level
t_test_result <- t.test(airbnbData$avg_rating, mu = 4, alternative = "greater")
print(t_test_result)

#6)Correlation with Price

#Correlations of all numeric variables with price
correlations <- cor(airbnbData[, sapply(airbnbData, is.numeric)], use = "complete.obs")
cor_with_price <- correlations["price",]

# Sort and pick top 2 correlated variables
sorted_cor <- sort(cor_with_price, decreasing = TRUE)
top_correlated <- names(sorted_cor[2:3]) # Excluding the price-price correlation

print(top_correlated)

#7)Visualization of Price

# Histogram for Price Distribution
price_hist <- ggplot(airbnbData, aes(x = price)) +
  geom_histogram(aes(y = ..density..), bins = 50, fill = "blue", alpha = 0.7) +
  geom_density(color = "red") +
  labs(title = "Distribution of Prices", x = "Price", y = "Density") +
  theme_minimal()

print(price_hist)

#8.Implement two meaningful regression models for the price of the listings. 
#Compare/present the results of the two models as a table. (Note: The point is 
#not to build the best regression models in terms of fit. The point is to simply 
#build and compare two relevant regression models.)

# Create multiple regression model to predict price using accommodates, neighborhood, beds
accommadationReg = lm(price~accommodates+neighborhood+beds, airbnbData)
summary(accommadationReg)

# Create multiple regression model to predict price using bathrooms and avg rating
bathroomsReg = lm(price~bathrooms+avg_rating,airbnbData)
summary(bathroomsReg)

# Compare the two models using the stargazer function
stargazer(accommadationReg,bathroomsReg, type="text",
          dep.var.caption = "", dep.var.labels.include = T,
          report = "vc*", df = F, model.numbers = F,single.row = T, out = "stargazer.html",
          keep.stat = c("ser","rsq","adj.rsq"),
          column.labels = c("Influence of Accommadates et al on Price","Influence of Bathrooms et al on Price"))

