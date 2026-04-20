# Taxi Project
# By: Andy Bui and Lindsay Gills
#install.packages("arrow")
#install.packages("lubridate")
library(arrow)
library(dplyr)
library(tidyverse)
library(ggplot2)
library(reshape2)
library(lubridate)

#Loading all parquet data into one container
data_path <-"C:/Users/bboym/OneDrive/Documents/SMU_School/DS_6306/Taxi Project/data"
taxi <- open_dataset(data_path, format="parquet") %>% collect()
city_path <- "C:/Users/bboym/OneDrive/Documents/SMU_School/DS_6306/Taxi Project/taxi_zone_lookup.csv"
city_code = read.csv(city_path)
head(city_code)

# Lindsay's computer: Had to take random samples for each month's csv file (2 percent, seed = 7) and then bind all the 
# CSV month files into one file "taxicabdata.csv" so the data could run on my computer.
#write.csv(taxi, "taxicabdata.csv")


# Read taxi data CSV file
#taxi = read_csv("taxicabdata.csv")


#Filtering out data with fare amount equal to zero and distance traveled equal to zero; Non-riders
taxi_payment_type <- taxi %>% 
  filter(fare_amount > 0, trip_distance > 0) %>% 
  select(payment_type, tip_amount)


#Determining which payments to remove
for(i in 0:6){
  print(summary(taxi_payment_type %>% filter(payment_type == i)))
}
#Remove Unknown(5) and Voided Trip(6); Unknown tip amount is showing min 0 and max 0; Voided trip data is NA

#Checking to see if cash tip is negligible
cash_tippers <- taxi_payment_type %>% 
  filter(payment_type == 2) %>% 
  summarise(
    total = n(),
    tipped = sum(tip_amount>0),
    )%>%
  mutate(not_tipped = total - tipped) %>% 
  pivot_longer(cols =c(tipped, not_tipped), names_to = "category", values_to = "count") %>% 
  mutate(category = ifelse(category == "tipped", "Tipped", "Did Not Tip")) %>% 
  mutate(pct_tipped = round(count / total * 100, 4))
cash_tippers
#Plotting Cash payments
cash_tippers %>% ggplot(aes(x = category, y=  count, fill= category)) + 
  geom_bar(stat = "identity") +
  geom_text(aes(label = paste0(pct_tipped,"%")))+
  scale_fill_manual(values = c("Tipped" = "steelblue", "Did Not Tip" = "tomato"))+
  labs(title = "Cashing Tipping Behavior", x ="", y= "Number of Rides")+
  theme(legend.position = "none")

#Cash payments can be removed from data set; Cash payments are either not reporting tip or is negligble

#Adding trip duration column and adding tipped column
new_taxi <-  taxi %>% 
  filter(payment_type !=  2 & payment_type !=  5 & payment_type !=  6) %>%
  select(tpep_pickup_datetime,tpep_dropoff_datetime,
         passenger_count,trip_distance, 
         PULocationID,DOLocationID,
         fare_amount,payment_type,
         tip_amount,total_amount)%>% 
  mutate(trip_duration = as.numeric(difftime(tpep_dropoff_datetime, 
                                             tpep_pickup_datetime, 
                                             units="mins")))%>%
  mutate(tipped = as.factor(ifelse(tip_amount>0, "Tipped", "Did Not Tip")))
dim(new_taxi)

#Dispute data

summary(new_taxi %>% filter(payment_type == 4)) #Data is showing weird fare values and trip distances; fare mount ranges from -1807.60 to 863372.12; trip distance from 0 to 47137.310; Also only about .3% tipped

#Removing payment type "Dispute"
new_taxi <- new_taxi %>% filter(payment_type!= 4)

#Checking what payment types are left
unique(new_taxi$payment_type)

#Viewing "No Charge" data
summary(new_taxi%>%filter(payment_type==3))# Data is also unreliable; Fare amount ranges from -1777 to 132531; Trip duration is showing negative time (min = -681.083); Also only about .3% tipped

#Removing payment type "No Charge"
new_taxi <- new_taxi %>% filter(payment_type != 3)

#Viewing "Flex Fare Trip" data
summary(new_taxi%>%filter(payment_type==0))# Data is showing no passenger count(Everything is NA), Trip distance ranges from 0 - 397994, also some -57; NA value could cause issues with predictions

#Removing payment type "Flex Fare Trip"
new_taxi <- new_taxi %>% filter(payment_type != 0)
new_taxi <- new_taxi %>% left_join(city_code %>% select(LocationID, Borough, Zone), by= c("PULocationID"= "LocationID")) %>%
  rename(PUBorough = Borough, PUZone = Zone) %>%
  left_join(city_code %>% select(LocationID, Borough, Zone), by= c("DOLocationID"= "LocationID")) %>%
  rename(DOBorough =  Borough, DOZone =  Zone)

#Bar graph determining where most tippers are
new_taxi %>% ggplot(aes(x=PUBorough, fill = tipped)) + geom_bar(position = "Dodge") +
  labs(x="Borough", y= "Count", title = "Tip Vs No Tip", subtitle="Based on Borough", fill= "Tipped") +
  scale_fill_manual(values = c("Tipped" = "steelblue", "Did Not Tip" = "tomato"))

#Checking for fare amount greater 300 than and less than 0 
new_taxi %>% filter(fare_amount>300)
new_taxi %>% filter(fare_amount<0)
#Checking for trip duration greater than 240 minutes and less than 0
new_taxi %>% filter(trip_duration>240) 
new_taxi %>% filter(trip_duration<0)
new_taxi %>% filter(trip_distance>50)

#Setting Variables 
max_fare = 150 #Max fare; dollar
min_fare = 5 #Min fare; dollar
max_dura = 90 #Max duration; minutes
min_dura = 1 #Min duration; minutes
max_tip = 300 #Max tip; dollar
min_tip = 0 #Min tip; dollar
max_pass = 5 #Max passenger count; person
min_pass = 1 #Min passenger count; person
max_dist = 100 #Max distance traveled; miles
min_dist = .1 #Min distance traveled; miles



#Removing Outliers
new_taxi<- new_taxi %>% filter(fare_amount <= max_fare & fare_amount >= min_fare) # No Fare amount higher than $150 and no less than 5
new_taxi<- new_taxi %>% filter(trip_duration <= max_dura & trip_duration >= min_dura) #No trip duration greater than 1.5 hours and no negative duration
new_taxi<- new_taxi %>% filter(tip_amount <= max_tip & tip_amount >= min_tip) #Tip must be plausible nothing too drastic and nothing in the negative
new_taxi <- new_taxi %>% filter(tpep_pickup_datetime >= "2025-01-01", tpep_pickup_datetime <="2025-12-31", tpep_dropoff_datetime >= "2025-01-01", tpep_dropoff_datetime <= "2025-12-31") # Data must be within year 2025
new_taxi <- new_taxi %>% filter(passenger_count <= max_pass & passenger_count >= min_pass) #No taxi with more than 5 riders
new_taxi <- new_taxi %>% filter(trip_distance <= max_dist & trip_distance >= min_dist) #Must be within NYC; Anything farther than 100miles is traveling to another state
new_taxi <- new_taxi %>% mutate(PUBorough = as.factor(PUBorough), DOBorough  = as.factor(DOBorough)) #Creating column for Pick ups(PU) and Drop Offs(DO) boroughs as factors
new_taxi <- new_taxi %>% mutate(day_of_week = wday(tpep_pickup_datetime, label = TRUE)) #Creating column for day of the week
new_taxi <- new_taxi %>% mutate(hour = hour(tpep_pickup_datetime)) #Creating columnn for certain hour picked up
new_taxi<- new_taxi %>% filter(PUBorough == "Manhattan" | PUBorough == "Queens" | PUBorough == "Brooklyn" | PUBorough == "Bronx" | PUBorough == "EWR"| PUBorough == "Staten Island") #PU Only within NYC
new_taxi<- new_taxi %>% filter(DOBorough == "Manhattan" | DOBorough == "Queens" | DOBorough == "Brooklyn" | DOBorough == "Bronx" | DOBorough == "EWR"| DOBorough == "Staten Island") #DO Only within NYC
unique(new_taxi$PUBorough)

taxi_tip_over <- new_taxi %>% filter(fare_amount*.5<tip_amount)# Variable for tippers that are tipping more than 50% of fair
fit_over= lm(tip_amount ~ fare_amount + trip_distance + PUBorough + DOBorough + trip_duration + day_of_week + hour, data = taxi_tip_over) #Linear Model Regression for tipping more than 50% of fair
summary(fit_over)
#Residual standard error: 6.544 on 306137 degrees of freedom
#Residuals:
#Min      1Q  Median      3Q     Max 
#-41.294  -1.503  -0.741  -0.025 261.691 
#Under predicted by $261; Over predicted by $41
#Graph to determine what time people over tipped
#May not need this data
#Can be used as insight why we got rid of crazy tippers

borough_tips <- new_taxi %>% group_by(PUBorough) %>%
  summarise(
    avg_tip = round(mean(tip_amount),2),
    avg_fare = round(mean(fare_amount),2),
    n = n()
  ) %>% 
  arrange(desc(avg_tip))

borough_tips

hourly_tips <- new_taxi %>% group_by(hour) %>%
  summarise(
    avg_tip = round(mean(tip_amount),2),
    avg_fare = round(mean(fare_amount),2),
    n = n()
  ) %>% 
  arrange(desc(avg_tip))
hourly_tips

daily_tips <- new_taxi %>% group_by(day_of_week) %>%
  summarise(
    avg_tip = round(mean(tip_amount),2),
    avg_fare = round(mean(fare_amount),2),
    n = n()
  ) %>% 
  arrange(desc(avg_tip))
daily_tips

big_tippers <- new_taxi %>%
  filter(tip_amount >= 100)

#When do they ride?
big_tippers %>%
  group_by(hour) %>%
  summarise(count = n()) %>%
  ggplot(aes(x = hour, y = count)) +
  geom_bar(stat = "identity", fill = "steelblue") +
  scale_x_continuous(breaks = 0:23) +
  labs(title = "When Do $100+ Tippers Ride?",
       x = "Hour of Day", y = "Number of Trips") +
  theme_minimal()
con_csv <- taxi_tip_under %>% select(tip_amount,trip_distance)
noncon_csv <- new_taxi %>% select(tip_amount,trip_distance)
#write.csv(con_csv, "conservative_taxi_data.csv")
write.csv(noncon_csv,"nonconservative_taxi_data.csv")



taxi_tip_under <-  new_taxi %>% filter(fare_amount*.5>=tip_amount)#Variable for tippers tipping less than 50% of fair
fit_under = lm(tip_amount ~ fare_amount + passenger_count + trip_distance + PUBorough + trip_duration + DOBorough + day_of_week + hour, data = taxi_tip_under) #Linear Model Regression
summary(fit_under)
#Residual standard error: 2.278 on 28837057 degrees of freedom
#Residuals:
#Min      1Q  Median      3Q     Max 
#-34.213  -0.634   0.351   0.795  41.860 
#Under predicted by $42 ; Over predicted $34
#Will probably use this model as RMSE is closest to 2 and Over/Under is not too off; Only issue is that this is a more conservative model when it comes to predicting tip amount


fit= lm(tip_amount ~ fare_amount + trip_distance + PUBorough + trip_duration + passenger_count + DOBorough + day_of_week + hour, data = new_taxi) #Linear Model Regression for entire data
summary(fit)
#Residual standard error: 2.506 on 29228856 degrees of freedom
#Residuals:
#Min      1Q  Median      3Q     Max 
#-34.336  -0.664   0.304   0.776 296.184 
#Under predicted by $296 ; Over predicted $34
#Probably not a good model to use, just because under prediction is drastic; May use as second model for shiny app; Optional option

#Conservative model
set.seed(3)
trainIndex = sample(nrow(taxi_tip_under),nrow(taxi_tip_under)* .8)
traintaxi = taxi_tip_under[trainIndex,]
testtaxi = taxi_tip_under[-trainIndex,]
model1 = lm(tip_amount ~ fare_amount + passenger_count + trip_distance + PUBorough + trip_duration + DOBorough + day_of_week + hour, data = traintaxi)
conservative_testpred = predict(model1, testtaxi)
conservative_testrmse = sqrt(mean((conservative_testpred-testtaxi$tip_amount)^2))
conservative_testmae = mean(abs(conservative_testpred - testtaxi$tip_amount))
conservative_testrmse
conservative_testmae

#Non conservative model
set.seed(3)
trainIndex = sample(nrow(new_taxi),nrow(new_taxi)* .8)
traintaxi = new_taxi[trainIndex,]
testtaxi = new_taxi[-trainIndex,]
model1 = lm(tip_amount ~ fare_amount + passenger_count + trip_distance + PUBorough + trip_duration + DOBorough + day_of_week + hour, data = traintaxi)
testpred = predict(model1, testtaxi)
testrmse = sqrt(mean((testpred-testtaxi$tip_amount)^2))
testmae = mean(abs(testpred - testtaxi$tip_amount))
testrmse
testmae
taxi_text <- paste0(
  "NYC Taxi Yellow Cab Data Anaylsis
  Year: 2025
  Data: Yellow Cab
  City: New York
  
  2 Models:
    Conservative Model
      -Doesn't allow for tip predictions of more than 50% of the fare
      -RMSE: " , conservative_testrmse, "
      -MAE: " , conservative_testmae, "
      -Under predicted by $35 
      -Over predicted by $34
      -For every dollar in fare tip is increased by $0.22
      -Unable to get below " , conservative_testrmse, " unless more data is cleaned up. To be able to get the RMSE lower may need to lower max duration or max fare amount. Tightening up variables
      
    Non-conservative model
      -Allows for generous tip amounts up to $300
      -RMSE: " , testrmse, "
      -MAE: " , testmae, "
      -Under predicted by $296 ; 
      -Over predicted $34
      -For every dollar in fare tip is increased by $0.22
  
  Data Cleanup:
    Max Fare: ", max_fare," 
    Minimum Fare: ", min_fare," 
    Max Duration: ", max_dura," 
    Minimum Duration: ", min_dura," 
    Max Tip: ", max_tip," 
    Minimum Tip: ", min_tip," 
    Max amount of Passengers: ", max_pass," 
    Minimum amount of passenegers: ", min_pass," 
    Max distance traveled: ", max_dist," 
    Minimum distance traveled: ", min_dist," 
    Conventional data set reduced from " ,nrow(taxi)," to " ,nrow(taxi_tip_under), "
    Non Conventional data set reduced from " ,nrow(taxi)," to " ,nrow(new_taxi), "
  
  Borough Tip Data:
    " , paste(capture.output(print(borough_tips)), collapse="\n"),"
    
  Hourly Tip Data:
    " , paste(capture.output(print(hourly_tips, n=nrow(hourly_tips))), collapse="\n"),"
    
  Daily Tip Data:
    " , paste(capture.output(print(daily_tips)), collapse="\n"),"
    
  Insights:
    - Removed Cash payments because only 0.3% tip. Either cash people don't tip or tips are not being reported by cash payments
    - Removed Flex Fare Cash Payments because it was report NA in passenger count
    - Removed Voided trip payments because it was also reporting NA
    - Removed Dispute payment type because data was unreliable. It was showing fare ranges from -1807.60 to 863372.12. Also only about .3% tipped
    - Removed No charge payment because data was unreliable.  It was showing fare ranges from -1777 to 132531. Trip duration is showing negative time (min = -681.083); Also only about .3% tipped
    - Pick up location is a good variable in for predicting tip
    - Drop location is also good variable in predicting tip
    - Best tippers come from " , borough_tips$PUBorough[1]," with tip average of " , borough_tips$avg_tip[1],"
    - Worst tippers come from " , borough_tips$PUBorough[nrow(borough_tips)]," with tip average of " , borough_tips$avg_tip[nrow(borough_tips)],"
    - Best tippers are at this hour " , hourly_tips$hour[1]," with tip average of " , hourly_tips$avg_tip[1],"
    - Worst tippers are at this hour " , hourly_tips$hour[nrow(hourly_tips)]," with tip average of " , hourly_tips$avg_tip[nrow(hourly_tips)],"
    - Best tippers are on this day " , daily_tips$day_of_week[1]," with tip average of " , daily_tips$avg_tip[1],"
    - Worst tippers are on this day " , daily_tips$day_of_week[nrow(daily_tips)]," with tip average of " , daily_tips$avg_tip[nrow(daily_tips)],"
  "
  
)
writeLines(taxi_text, "C:/Users/bboym/OneDrive/Documents/SMU_School/DS_6306/Taxi Project/taxi_knowledge.txt")


