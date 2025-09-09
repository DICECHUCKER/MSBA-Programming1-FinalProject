#Load Packages
library(tidyverse)
library(stargazer)

#Load Dataset
Listings = read.csv("Listings.csv")
Reviews = read.csv("Reviews.csv")

#The common variable between the two data frames is Listing ID
mergedData = left_join(Listings,Reviews,by=c('id'='listing_id'))

#ID, Neighborhood, Room Type, Price, Superhost, Rating

#Replace zero ratings with NA
mergedData$avg_rating[mergedData$avg_rating==0] = NA

#Check for missing values
anyNA(mergedData)
apply(mergedData,2,anyNA)

#There are missing Values in Host Acceptance Rate, Room Type, Bedrooms, 
#and AVG Rating, but only Room Type and AVG Rating are applicable to our
#analysis. Removing Bedrooms and Host Acceptance Rate from the dataset. 

airbnbData = mergedData %>% 
  select(-bedrooms,-host_acceptance_rate)

#Identify missing values for Room Type and Average Rating

missing_avgrating = which(is.na(airbnbData$avg_rating))
missing_roomtype = which(is.na(airbnbData$room_type))

#Replace missing values in Average Rating with the mean
airbnbData$avg_rating[missing_avgrating] = mean(airbnbData$avg_rating, na.rm = T)

#Replace missing values in Room Type with most common room type 

airbnbData$room_type[missing_roomtype] = names(which.max(table(airbnbData$room_type)))

#Check to make sure NAs were filled correctly

anyNA(airbnbData) #False

#1.(Will) Report your exploratory analysis of the data. This can include data 
#visualization, summary tables, or any other insightful findings about the data.

type_freq = table(airbnbData$superhost,airbnbData$neighborhood)
type_freq
contingency = prop.table(type_freq)
addmargins(contingency) #Contingency Table for the proportion of Superhosts
#in each neighborhood 

#The probability of being a Superhost given that the Airbnb is in Georgetown
#is 0.478.

pA = mean(airbnbData$superhost)
pB = sum(airbnbData$neighborhood=="Georgetown")/nrow(airbnbData)
pAB= sum(airbnbData$neighborhood == "Georgetown" & airbnbData$superhost == TRUE)/nrow(airbnbData)

pAgivenB = pAB/pB
pAgivenB

#2. (Will) Which combination of neighborhood and room type has the highest 
#average price? Which one has the lowest? Which combination has the highest 
#variability? Which combination has the lowest?

airbnbData %>% 
  group_by(neighborhood,room_type) %>%
  summarise(avgPrice = mean(price)) %>% 
  arrange(-avgPrice)

airbnbData %>% 
  group_by(neighborhood,room_type) %>%
  summarise(avgPrice = mean(price)) %>% 
  arrange(avgPrice)
 
#Private rooms in Foggy Bottom have the highest avg price. 
#Shared rooms in Capitol Hill have the lowest. 

airbnbData %>% 
  group_by(neighborhood,room_type) %>%
  summarise(stDev = sd(price)) %>% 
  arrange(-stDev)

airbnbData %>% 
  group_by(neighborhood,room_type) %>%
  summarise(stDev = sd(price)) %>% 
  arrange(stDev)

#Private rooms in Foggy Bottom have the highest variability, while Shared Rooms 
#in Capitol Hill have the least.

#3.(Kathryn) Compute and report a 90% confidence interval for the proportion of superhosts 
#in the population using the available sample. Provide an interpretation of the 
#computed confidence interval.

xbar1 = mean(airbnbData$superhost) #Proportion of Superhosts
s1 = sqrt(xbar1*(1-xbar1)/(nrow(airbnbData))) #Standard error
z1 = qnorm(.95) #Critical Value for 10% alpha 

margin1 = z1*s1 #Margin of Error
lowertail1 = xbar1 - margin1
uppertail1 = xbar1 + margin1

#There is a 90% chance that an interval of 0.4070 and 0.4463 will contain 
#the population mean for the proportion of Superhosts in Washington D.C.

#4.(Kathryn) Compute and report a 95% confidence interval for the average price of the
#population using the available sample. Provide an interpretation of the 
#computed confidence interval.

xbar2 = mean(airbnbData$price)
s2 = sd(airbnbData$price)/sqrt(nrow(airbnbData))
n = nrow(airbnbData)
margin = qt(.975,df = n-1)*s2/sqrt(n)
lowertail2 = xbar2 - margin
uppertail2 = xbar2 + margin

#There is a 95% chance that an inverval of $204.69 and $205 will contain the 
#population mean for the average price of the population of Airbnbs. 

#5. (Kirubel) Test whether the average rating of all listings in the population is more 
#than 4 (at 95% level of confidence).

t.test(airbnbData$avg_rating,mu=4,alternative = "greater")

#At a 5% significance level, we can reject the null hypothesis that the average
#Airbnb rating equals 4. With a p-value of 2.2e-16 (nearly zero), our sample would
#be an extremely rare instance if the average rating were truly four. 

#6.(Novleen) What are the top two highly correlated variables with price?

airbnbData %>% select_if(is.numeric) %>% cor()
cor(price~accommodates, airbnbData)
#Accommodates and beds

#7. (Novleen) Visualize price to test for normality (this plot will be counted toward the 
#total number of plots noted below).

airbnbData %>% 
  ggplot(aes(price))+
  geom_histogram(color="black",fill="lightblue") +
  theme_bw()+
  labs(title = "Distribution of Prices",
       x = "Price",
       y="Count",
       subtitle = "Washington D.C. Airbnbs")+
  theme(plot.title = element_text(hjust = .5,
                                  size = 15),
        plot.subtitle = element_text(hjust=.5,
                             size = 10,
                             color = "gray13"))

#8.(Thomas) Implement two meaningful regression models for the “price” of the listings. 
#Compare/present the results of the two models as a table. (Note: The point is 
#not to build the best regression models in terms of fit. The point is to simply 
#build and compare two relevant regression models.)

ratingReg = lm(price~avg_rating, airbnbData)
summary(ratingReg)

neighborhoodReg = lm(price~neighborhood,airbnbData)
summary(neighborhoodReg)

stargazer(ratingReg,neighborhoodReg, type="text",
          dep.var.caption = "", dep.var.labels.include = F,
          report = "c*", df = F, model.numbers = F,
          keep.stat = c("ser","rsq","adj.rsq"),
          column.labels = c("Avg Rating","Neighborhood"))
