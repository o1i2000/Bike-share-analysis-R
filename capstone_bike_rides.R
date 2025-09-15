# Capstone project in R
# Goal / desired outcome increase numbers of annual memberships
# compare annual members with casual 


install.packages("tidyverse")
install.packages("tidyr")
install.packages("dplyr")
install.packages("ggplot2")
install.packages("janitor")
install.packages("lubridate")
install.packages("readr")
library(lubridate)
library(janitor)
library(ggplot2)
library(dplyr)
library(tidyr)
library(readr)

# As we are trying to get all data from 2019 we need to merge datasets of each quater

# Define your final schema
col_names <- c(
  "trip_id", "start_time", "end_time", "bike_id", "tripduration",
  "from_station_id", "from_station_name", "to_station_id",
  "to_station_name", "usertype", "gender", "birthyear"
)

# List all CSVs
data_all <- list.files(
  path = "C:/Users/Joach/Desktop/my_folder",
  pattern = "*.csv",
  full.names = TRUE
)

# Function to clean and standardize each file
clean_file <- function(file) {
  df <- read_csv(file, show_col_types = FALSE)
  
  # Keep only columns you care about
  df <- df %>%
    select(any_of(col_names))
  
  # Add any missing columns
  missing_cols <- setdiff(col_names, names(df))
  df[missing_cols] <- NA
  
  # Reorder columns
  df <- df %>%
    select(all_of(col_names))
  
  # Force consistent types
  df <- df %>%
    mutate(
      trip_id = as.character(trip_id),
      start_time = as.POSIXct(start_time, errors = "coerce"),
      end_time = as.POSIXct(end_time, errors = "coerce"),
      bike_id = as.character(bike_id),
      tripduration = as.numeric(tripduration),
      from_station_id = as.character(from_station_id),
      from_station_name = as.character(from_station_name),
      to_station_id = as.character(to_station_id),
      to_station_name = as.character(to_station_name),
      usertype = as.character(usertype),
      gender = as.character(gender),
      birthyear = as.numeric(birthyear)
    )
  
  return(df)
}


#lets explore the dataset to see what is there

head(df,3)

colnames("df_bikes")


#from exploration the columns are as follows

#  Ride_id
#  Bike_Type
#  Member_Type 
#  Start_Station_Name
#  End_Station_Name
#  Start_Station_ID
#  End_Station_ID
#  Start_Latitude
#  Start_Longitude
#  End_Latitude
#  End_Longitude
#  Season
#  Day_Of_Week
#  Started_Datetime
#  Ended_DateTime
#  Ride_Length
#  Rude_Length_In_Seconds



# start time and end time include both the date and time these should
# be seperated so we can analyse data by the day of the week and hour of day



#lets clean some of the data to only focus on columns we think we will need

df_bikes$start_time <- ymd_hms(df_bikes$Started_Datetime)
df_bikes$end_time   <- ymd_hms(df_bikes$Ended_Datetime)


# create a new dataset that has duration of time biked 
df_bikes$ride_length <- as.numeric(difftime(df_bikes$Ended_Datetime, df_bikes$Started_Datetime, units = "mins"))


# create some new columns with some of the time data for later use

df_bikes$month       <- month(df_bikes$start_time, label = TRUE)
df_bikes$d_of_w      <- wday(df_bikes$start_time, label = TRUE)
df_bikes$start_hour  <- hour(df_bikes$start_time)
df_bikes$end_hour    <- hour(df_bikes$end_time)

df_bikes


df_bikes <- df_bikes %>%
  mutate(start_hour = lubridate::hour(start_time),
         time_of_day = case_when(
           start_hour >= 0  & start_hour < 4  ~ "00:00-03:59",
           start_hour >= 4  & start_hour < 8  ~ "04:00-07:59",
           start_hour >= 8  & start_hour < 12 ~ "08:00-11:59",
           start_hour >= 12 & start_hour < 16 ~ "12:00-15:59",
           start_hour >= 16 & start_hour < 20 ~ "16:00-19:59",
           start_hour >= 20 & start_hour < 24 ~ "20:00-23:59"
         ))


# lets chart some graphs on annual memberships vs casual memberships


# overall number comparison


#plots a (point) graph of x,y 
ggplot(data = df_bikes) + geom_bar(mapping=aes(x=Member_Type))

ggplot(data = df_bikes_annual)+ geom_bar(mapping=aes(x=month))

ggplot(data = df_bikes, aes(fill=usertype,x=month)) + geom_bar(position = "dodge")


#Because the number of subscribers far outweighs the number of customers, comparing absolute counts makes it difficult to see meaningful patterns for casual riders. To address this, I normalized the data by showing percentages (distribution of rides within each group) and also compared average ride length. This makes differences in behavior clearer and avoids the dominance of one group’s larger sample size.
ggplot(data = df_bikes, aes(fill=usertype,x=d_of_w)) + geom_bar(position = "dodge")


#mutated day of weeks bar plot 

df_bikes %>% 
  group_by(usertype, d_of_w) %>% 
  summarise(count = n(), .groups = "drop") %>% 
  group_by(usertype) %>% 
  mutate(perc = count / sum(count) * 100) %>% 
  ggplot(aes(x=d_of_w,y=perc, fill=usertype)) + 
  geom_bar(stat = "identity", position = "dodge") +
  labs(x = "Day of Week", y = "Percentage of Rides", fill = "User Type") +
  theme_minimal()

# we can see that the casual users ("customer") use the bike much more 
# on the weekends whereas the subscribers are much more freaquent users
# during the week 


# facet wrap side by side comparison of day 
ggplot(df_bikes, aes(x = d_of_w, fill = usertype)) +
  geom_bar() +
  facet_wrap(~usertype, scales = "free_y") +
  labs(x = "Day of Week", y = "Number of Rides", fill = "User Type") +
  theme_minimal()


# create a donut/pie chart of sorts 


ggplot(data = df_bikes, aes(fill = usertype, x=usertype)) + geom_bar()



#monthly dispersion shows that during the summer months there seems 
# ot be a large rise in casual users 
# however the monthly users maintain strong numbers throught the winter 

df_bikes %>% 
  group_by(usertype, month) %>% 
  summarise(count = n(), .groups = "drop") %>% 
  group_by(usertype) %>% 
  mutate(perc = count / sum(count) * 100) %>% 
  ggplot(aes(x=month,y=perc, fill=usertype)) + 
  geom_bar(stat = "identity", position = "dodge") +
  labs(x = "Month", y = "Percentage of Rides", fill = "User Type") +
  theme_minimal()


# create filter categories for time of day 

#0-4, 4-8, 8-12, 12-4, 4-8,  8-12 

df_bikes %>%
  group_by(usertype, time_of_day) %>%
  summarise(count = n(), .groups = "drop") %>%
  group_by(usertype) %>%
  mutate(perc = count / sum(count) * 100) %>%
  ggplot(aes(x = time_of_day, y = perc, fill = usertype)) +
  geom_bar(stat = "identity", position = "dodge") +
  labs(x = "Time of Day (4-hour bins)", 
       y = "Percentage of Rides", 
       fill = "User Type") +
  theme_minimal()


    
# average ride time compared between casual and subscriber

  

df_bikes %>% 
  group_by(usertype, )
