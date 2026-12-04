################################ Will Samuel ###################################
############### Cambridge Bay stream temperature data cleanup ##################
############################ Started on 2/12/2024 ##############################


library(tidyverse)
library(lubridate)
library(ggplot2)
library(cowplot)



rm(list=ls(all=TRUE)) # clear the working environment



# Clean up the Stream HOBO data --------------------------------------------------

#Each has the prior years data in it
#fileEncoding = "latin1" (Dec 2026): newer R (4.2+) reads files as UTF-8, which breaks the column names with the degree symbol.
#latin1 reads them the same way the older R did, so the rename lines below still work
HOBO_17 <- read.csv("Data/FWC_HOBO_2017.csv", fileEncoding = "latin1")
HOBO_18 <- read.csv("Data/FWC_HOBO_2018.csv", fileEncoding = "latin1")
HOBO_19 <- read.csv("Data/FWC_HOBO_2019.csv", fileEncoding = "latin1")
HOBO_21 <- read.csv("Data/FWC_HOBO_2021_outside.csv", fileEncoding = "latin1")
HOBO_22 <- read.csv("Data/FWC_HOBO_2022_outside.csv", fileEncoding = "latin1")
HOBO_23 <- read.csv("Data/FWC_HOBO_2023_outside.csv", fileEncoding = "latin1")
HOBO_24 <- read.csv("Data/FWC_HOBO_2024_outside.csv", fileEncoding = "latin1")
HOBO_25 <- read.csv("Data/FWC_HOBO_2025_outside.csv", fileEncoding = "latin1")



str(HOBO_17)
str(HOBO_18)
str(HOBO_19)
str(HOBO_21)
str(HOBO_22)
str(HOBO_23)
str(HOBO_24)
str(HOBO_25)


#Remove junk columns
HOBO_17 <- HOBO_17[,-c(1)]
HOBO_18 <- HOBO_18[,-c(1)]
HOBO_19 <- HOBO_19[,-c(1,5:6)]

HOBO_21 <- HOBO_21[,-c(1,5)]
HOBO_22 <- HOBO_22[-c(1),-c(1,5:9)]
HOBO_23 <- HOBO_23[,-c(1,5:9)]
HOBO_23 <- HOBO_23[,-c(4,5)]
HOBO_24 <- HOBO_24[,-c(1,5:9)]
HOBO_24 <- HOBO_24[,-c(4,5)]
#Don't need any for 2025


#function to standardize time zones
convert_to_gmt7 <- function(df, source_tz) {
  df %>%
    dplyr::mutate(
      Date_Time = lubridate::parse_date_time(Date_Time, orders = "Y-m-d H:M"),
      Date_Time = force_tz(Date_Time, tzone = source_tz),
      Date_Time = with_tz(Date_Time, tzone = "Etc/GMT+7"),
      Date_Time = format(Date_Time, "%Y-%m-%d %H:%M")
    )
}



#Rename the columns and standardize the timezones
HOBO_17 <- HOBO_17 %>% rename("Date_Time" = Date.Time..GMT.05.00, 
                              "Temp" = Temp..Â.C..LGR.S.N..10234015..SEN.S.N..10234015.,
                              "Intensity_Lux" = Intensity..Lux..LGR.S.N..10234015..SEN.S.N..10234015.)
HOBO_17 <- convert_to_gmt7(HOBO_17, "Etc/GMT+5")


HOBO_18 <- HOBO_18 %>% rename("Date_Time" = Date.Time..GMT.07.00, 
                              "Temp" = Temp.C..LGR.S.N..10234015..SEN.S.N..10234015..LBL...Freshwater.Creek..,
                              "Intensity_Lux" = Intensity..lum.ftå_..LGR.S.N..10234015..SEN.S.N..10234015..LBL...Freshwater.Creek.Light..)
HOBO_18 <- convert_to_gmt7(HOBO_18, "Etc/GMT+7")


HOBO_19 <- HOBO_19 %>% rename("Date_Time" = Date.Time..GMT.07.00, 
                              "Temp" = Temp..Â.C..LGR.S.N..20300639..SEN.S.N..20300639.,
                              "Intensity_Lux" = Intensity..Lux..LGR.S.N..20300639..SEN.S.N..20300639.)
HOBO_19 <- convert_to_gmt7(HOBO_19, "Etc/GMT+7")



HOBO_21 <- HOBO_21 %>% rename("Date_Time" = Date.Time..GMT.05.00, 
                              "Temp" = Temp..Â.C..LGR.S.N..21054914..SEN.S.N..21054914.,
                              "Intensity_Lux" = Intensity..Lux..LGR.S.N..21054914..SEN.S.N..21054914.)
HOBO_21 <- convert_to_gmt7(HOBO_21, "Etc/GMT+5")



HOBO_22 <- HOBO_22 %>% rename("Date_Time" = X, #This is GMT-3
                              "Temp" = X.1,
                              "Intensity_Lux" = X.2)

HOBO_22$parsed_date <- strptime(HOBO_22$Date_Time, format = "%m/%d/%Y %H:%M")
HOBO_22$formatted_date <- format(HOBO_22$parsed_date, "%Y-%m-%d %H:%M")

HOBO_22 <- HOBO_22[,-c(1,4)]

HOBO_22 <- HOBO_22 %>% rename("Date_Time" = formatted_date)

HOBO_22 <- convert_to_gmt7(HOBO_22, "Etc/GMT+3")



HOBO_23 <- HOBO_23 %>% rename("Date_Time" = Date.Time..GMT.03.00, 
                              "Temp" = Temp..Â.C..LGR.S.N..10234015..SEN.S.N..10234015..LBL...Freshwater.Creek..,
                              "Intensity_Lux" = Intensity..Lux..LGR.S.N..10234015..SEN.S.N..10234015..LBL...Freshwater.Creek.Light..)

#This file uses a 12 hour clock with AM/PM (e.g., "18-08-22 07:09:35PM"), so it needs %I and %p.
#Previously "%H:%M" read 07:09 PM as 07:09 AM, which shifted afternoon temps onto the previous day after the time zone change
HOBO_23$parsed_date <- strptime(HOBO_23$Date_Time, format = "%d-%m-%y %I:%M:%S%p")
HOBO_23$formatted_date <- format(HOBO_23$parsed_date, "%Y-%m-%d %H:%M")

HOBO_23 <- HOBO_23[,-c(1,4)]

HOBO_23 <- HOBO_23 %>% rename("Date_Time" = formatted_date)

HOBO_23 <- convert_to_gmt7(HOBO_23, "Etc/GMT+3")




str(HOBO_24)

HOBO_24 <- HOBO_24 %>% rename("Date_Time" = Date.Time..GMT.03.00, 
                              "Temp" = Temp..Â.C..LGR.S.N..10234015..SEN.S.N..10234015..LBL...Freshwater.Creek..,
                              "Intensity_Lux" = Intensity..Lux..LGR.S.N..10234015..SEN.S.N..10234015..LBL...Freshwater.Creek.Light..)

HOBO_24$parsed_date <- strptime(HOBO_24$Date_Time, format = "%m/%d/%Y %H:%M")
HOBO_24$formatted_date <- format(HOBO_24$parsed_date, "%Y-%m-%d %H:%M")

HOBO_24 <- HOBO_24[,-c(1,4)]

HOBO_24 <- HOBO_24 %>% rename("Date_Time" = formatted_date)

HOBO_24 <- convert_to_gmt7(HOBO_24, "Etc/GMT+3")




str(HOBO_25)

HOBO_25 <- HOBO_25 %>% rename("Date_Time" = Date.Time..GMT.06.00, 
                              "Temp" = Temp..Â.C..LGR.S.N..21976586..SEN.S.N..21976586.,
                              "Intensity_Lux" = Intensity..Lux..LGR.S.N..21976586..SEN.S.N..21976586.)

HOBO_25$parsed_date <- strptime(HOBO_25$Date_Time, format = "%m/%d/%Y %H:%M")
HOBO_25$formatted_date <- format(HOBO_25$parsed_date, "%Y-%m-%d %H:%M")

#Rows 1, 3, and 4 are the logger reading air temps before it went in the water (23-30 C on 8/17/2024), and row 2 is blank
HOBO_25 <- HOBO_25[-c(1:4),-c(1,2,5)]

HOBO_25 <- HOBO_25 %>% rename("Date_Time" = formatted_date)

HOBO_25 <- convert_to_gmt7(HOBO_25, "Etc/GMT+6")


str(HOBO_25)



#Combine them all to look at the trends
temp.dat <- rbind(HOBO_17, HOBO_18, HOBO_19, HOBO_21, HOBO_22, HOBO_23, HOBO_24, HOBO_25)
#View(temp.dat)
str(temp.dat)


write.csv(temp.dat, "Newdata/HOBO Temp with times.csv")

  
temp.dat <- temp.dat %>%
  mutate(Date = str_extract(Date_Time, "\\d{4}-\\d{2}-\\d{2}"),
         Date_Time = ymd_hm(Date_Time),  # Convert to datetime
         Time = format(Date_Time, "%H:%M"))



#temp.dat <- temp.dat %>%
#  mutate(DateTime = as.POSIXct(str_extract(Date_Time, "\\d{4}-\\d{2}-\\d{2} \\d{2}:\\d{2}"), format = "%Y-%m-%d %H:%M"))


temp.dat$Date <- as.Date(temp.dat$Date)
temp.dat$Temp <- as.numeric(temp.dat$Temp)
temp.dat$Intensity_Lux <- as.numeric(temp.dat$Intensity_Lux)



#temp.dat.removed <- temp.dat %>% 
#  filter(is.na(Date) | is.na(Temp)) 

temp.dat <- temp.dat %>% 
  filter(!is.na(Date) | !is.na(Temp)) #Removes 4,131 observations that are missing either a Date/Time or temp measurement
#filter(complete.cases(Date_Time, Temp)) #Removes 2,576 observations that are missing either a Date/Time or temp measurement


#temp.dat <- temp.dat[,-c(1)]#removing the time measurements, I can add these back in later if needed.
str(temp.dat)


# Compute daily min, max, mean temperature and mean intensity
temp.dat <- temp.dat %>%
  group_by(Date) %>%
  summarise(
    Hours_logged = as.numeric(difftime(max(Date_Time[!is.na(Temp)]), min(Date_Time[!is.na(Temp)]), units = "hours")), #needs to come before Temp gets summarized
    Temp = mean(Temp, na.rm = TRUE),
    Intensity_Lux = mean(Intensity_Lux, na.rm = TRUE)) %>%
  left_join(
    temp.dat %>%
      group_by(Date) %>%
      slice_min(order_by = Temp, n = 1, with_ties = FALSE) %>%
      dplyr::select(Date, Min_Temp = Temp),
    by = "Date") %>%
  left_join(
    temp.dat %>%
      group_by(Date) %>%
      slice_max(order_by = Temp, n = 1, with_ties = FALSE) %>%
      dplyr::select(Date, Max_Temp = Temp),
    by = "Date") %>% 
  filter(Hours_logged >= 6) #Drop days with <6 hours of logging (deployment/retrieval days), their daily mean, min, and max are biased.
#6 hours removes 2 days in the Jun 20 - Sep 15 season (7/31/2017, 7/28/2018) and gives the same model fit as a 20 hour cutoff, which removed 11 days




str(temp.dat)
write.csv(temp.dat, "Newdata/HOBO Temp by day.csv")


ggplot(temp.dat, aes(Date, Temp))+
  geom_line(linewidth = 0.75)+
  labs(x = "Date", y = "Temperature (C)")+
  theme_cowplot()


Date <- data.frame(Date = seq(as.Date("2017-07-31"), as.Date("2025-01-30"), by = "1 day"))

temp.dat <- merge(Date, temp.dat, by = "Date", all = TRUE)


write.csv(temp.dat, "Newdata/HOBO Temp full time period.csv")




Temp_data <- ggplot(temp.dat, aes(Date, Temp))+
  geom_line(color = "lightblue", linewidth = 3, alpha = 0.6)+
  geom_line(linewidth = 0.5)+
  #scale_x_date(breaks = c(2017, 2018, 2019, 2020, 2021, 2022, 2023))+
  scale_x_date(breaks = seq(as.Date("2017-01-01"), as.Date("2024-12-31"), by = "1 year"),
               date_labels = "%Y")+
  labs(x = "Date", y = "Temperature (C)")+
  theme_cowplot()
Temp_data


ggsave(plot = Temp_data, 
       "Figures/Temp_data.jpeg", 
       width = 20, 
       height = 8,
       units = "cm",
       dpi = 300)



# Clean up the climate data -----------------------------------------------

#This covers all the way to Dec 2026
climate_1 <- read.csv("Data/climate-daily.csv")
climate_2 <- read.csv("Data/climate-daily (1).csv")
climate_3 <- read.csv("Data/climate-daily (2).csv")
climate_4 <- read.csv("Data/climate-daily (3).csv")
climate_5 <- read.csv("Data/climate-daily (4).csv")
climate_6 <- read.csv("Data/climate-daily (5).csv")
climate_7 <- read.csv("Data/climate-daily 6 (2026).csv") #Cambridge Bay A (2400603), Oct 2018 - Dec 2026, downloaded Dec 2026



climate_6$parsed_date <- strptime(climate_6$LOCAL_DATE, format = "%m/%d/%Y %H:%M")
climate_6$formatted_date <- format(climate_6$parsed_date, "%Y-%m-%d %H:%M")

climate_6 <- climate_6[,-c(7,37)]

climate_6 <- climate_6 %>% rename("LOCAL_DATE" = formatted_date)

#The 2026 download has an extra STN_ID column and is missing the MAX_REL_HUMIDITY columns, so match it to the others
#It overlaps with climate_5 and climate_6 (Oct 2018 - Jan 2025), but the values are identical, 
#and duplicate dates get collapsed to one value per day below
climate_7 <- climate_7 %>% 
  dplyr::select(-STN_ID) %>% 
  mutate(MAX_REL_HUMIDITY = NA,
         MAX_REL_HUMIDITY_FLAG = NA)




climate <- rbind(climate_1, climate_2, climate_3, climate_4, climate_5, climate_6, climate_7)
#View(climate)


climate <- climate %>%
  mutate(Date = str_extract(LOCAL_DATE, "\\d{4}-\\d{2}-\\d{2}"))

#Some dates have records from 2 stations (2002-2024). Cambridge Bay A (2400600, 2400601, 2400603) is the 
#main airport station, so use it first and only use Cambridge Bay GSN (2400602) when A is missing that day.
#GSN has a few clearly bad values (e.g., mean of -5 C on 2018-07-12 when A was 9.4 C)
climate <- climate %>%
  mutate(station_priority = ifelse(CLIMATE_IDENTIFIER == 2400602, 2, 1))




#In order to get daily averages, I'll need to group by Date, I can do that later
climate <- climate[,-c(1,2,4,6,10,12,14,15,16,17,18,19,20,21,23,24,28,29,31,33,34, 35)]
str(climate)

Date <- climate$Date
climate <- mutate_all(climate[,-c(15)], as.numeric)
climate <- cbind(Date, climate)



#Previously this took mean/max/min across both stations without na.rm, so if either station was 
#missing a value the whole day became NA (~170 summer days lost from 2016-2023). 
#Now it takes the first non-missing value, using the station priority above.
climate.daily <- climate %>%
  arrange(Date, station_priority) %>% 
  group_by(Date) %>% 
  summarize(LOCAL_DAY = first(LOCAL_DAY),
            LOCAL_MONTH = first(LOCAL_MONTH),
            LOCAL_YEAR = first(LOCAL_YEAR),
    
            MEAN_TEMPERATURE = first(na.omit(MEAN_TEMPERATURE)),
            MAX_TEMPERATURE = first(na.omit(MAX_TEMPERATURE)),
            MIN_TEMPERATURE = first(na.omit(MIN_TEMPERATURE)),
            
            TOTAL_PRECIPITATION = max(TOTAL_PRECIPITATION),
            TOTAL_RAIN = max(TOTAL_RAIN),
            TOTAL_SNOW = max(TOTAL_SNOW),
            SNOW_ON_GROUND = max(SNOW_ON_GROUND),
            MAX_REL_HUMIDITY = max(MAX_REL_HUMIDITY),
            MIN_REL_HUMIDITY = min(MIN_REL_HUMIDITY),
            HEATING_DEGREE_DAYS = mean(HEATING_DEGREE_DAYS),
            COOLING_DEGREE_DAYS = mean(COOLING_DEGREE_DAYS)
            )


#Date <- data.frame(as.Date("1929-01-01"), as.Date("2024-02-11"), by = "1 day")

#climate.daily <- merge(Date, climate.daily, by = "Date", all = TRUE)

write.csv(climate.daily, "Newdata/climate.daily.csv")



mean_air_temp <- ggplot(climate)+
  #geom_line(color = "lightblue", linewidth = 3, alpha = 0.6)+
  geom_line(aes(x = as.Date(Date), y = MEAN_TEMPERATURE), linewidth = 0.5)+
  #geom_line(aes(x = Date, y = MAX_TEMPERATURE), linewidth = 0.5, col = "darkred")+
  #geom_line(aes(x = Date, y = MIN_TEMPERATURE), linewidth = 0.5, col = "darkred")+
      #geom_line(linewidth = 0.5)+
  #geom_line(linewidth = 0.5)+
    #scale_x_date(breaks = c(2017, 2018, 2019, 2020, 2021, 2022, 2023))+
  scale_x_date(breaks = seq(as.Date("1929-01-01"), as.Date("2025-01-30"), by = "5 year"), date_labels = "%Y")+
  theme(axis.text.x = element_text(angle = 45, hjust = 1))+
  labs(x = "Date", y = "Mean Air Temperature (C)")+
  theme_cowplot()
mean_air_temp



ggsave(plot = mean_air_temp, 
       "Figures/mean_air_temp.jpeg", 
       width = 40, 
       height = 15,
       units = "cm",
       dpi = 300)





climate_filtered <- climate %>% 
  filter(Date > as.Date("2016-12-31"))


mean_air_temp_2016 <- ggplot(climate_filtered)+
  #geom_line(color = "lightblue", linewidth = 3, alpha = 0.6)+
  geom_line(aes(x = as.Date(Date), y = MEAN_TEMPERATURE), linewidth = 0.5)+
  #geom_line(aes(x = Date, y = MAX_TEMPERATURE), linewidth = 0.5, col = "darkred")+
  #geom_line(aes(x = Date, y = MIN_TEMPERATURE), linewidth = 0.5, col = "darkred")+
  #geom_line(linewidth = 0.5)+
  #geom_line(linewidth = 0.5)+
  #scale_x_date(breaks = c(2017, 2018, 2019, 2020, 2021, 2022, 2023))+
  scale_x_date(breaks = seq(as.Date("1929-01-01"), as.Date("2025-01-30"), by = "1 year"), date_labels = "%Y")+
  theme(axis.text.x = element_text(angle = 45, hjust = 1))+
  labs(x = "Date", y = "Mean Air Temperature (C)")+
  theme_cowplot()
mean_air_temp_2016



ggsave(plot = mean_air_temp_2016, 
       "Figures/mean_air_temp.jpeg", 
       width = 40, 
       height = 15,
       units = "cm",
       dpi = 300)







temp.dat<- read.csv("Newdata/HOBO Temp full time period.csv")



temp.dat$Date <- as.Date(temp.dat$Date)


Temp_and_air <- ggplot()+
  geom_line(data = climate_filtered, aes(x = as.Date(Date), y = MEAN_TEMPERATURE), linewidth = 0.5, col="darkred", alpha = 0.7)+ #air temp
  #geom_line(data = temp.dat, aes(Date, Temp), color = "lightblue", linewidth = 3, alpha = 0.6)+ #stream temp
  geom_line(data = temp.dat, aes(Date, Temp), linewidth = 1)+ #stream temp
    #scale_x_date(breaks = c(2017, 2018, 2019, 2020, 2021, 2022, 2023))+
  scale_x_date(breaks = seq(as.Date("2017-01-01"), as.Date("2025-01-30"), by = "1 year"),
               date_labels = "%Y")+
  labs(x = "Date", y = "Temperature (C)")+
  theme_cowplot()
Temp_and_air


ggsave(plot = Temp_and_air, 
       "Figures/Temp_and_air.jpeg", 
       width = 20, 
       height = 8,
       units = "cm",
       dpi = 300)




# Repeat the same process using hourly climate data -------------------------




### THIS IS OUT OF DATE BECAUSE I HAVEN'T ADDED 2024 DATA ###
### But we decided not to use the hourly data ###





# Create an empty list to store the dataframes
climate_hourly_list <- list()

# Set the number of files you have
num_files <- 61

# Loop through each file and read it into a dataframe with appropriate naming
for (i in 1:num_files) {
  file_path <- paste("Data/Hourly Climate Data/climate-hourly (", i - 1, ").csv", sep="")
  df_name <- paste("climate_h_", i, sep="")
  climate_hourly_list[[df_name]] <- read.csv(file_path)
}

head(climate_hourly_list, 2)






climate_hourly <- NULL


# Loop through each dataframe and combine them column-wise using cbind
for (i in 1:length(climate_hourly_list)) {
  # Create the variable name based on your naming convention
  var_name <- paste("climate_h_", i, sep="")
  # Check if the variable exists in your list
  if (var_name %in% names(climate_hourly_list)) {
    # If it exists, combine it with the existing climate_hourly
    climate_hourly <- rbind(climate_hourly, climate_hourly_list[[var_name]])
  }
}


climate_hourly
View(climate_hourly)







climate_hourly <- climate_hourly %>%
  mutate(Date = str_extract(LOCAL_DATE, "\\d{4}-\\d{2}-\\d{2}"),
         Time = str_extract(LOCAL_DATE, "\\d{2}:\\d{2}"))







write.csv(climate_hourly, "Newdata/climate hourly.csv")































# Clean up the discharge data -----------------------------------------------

#I can't update the discharge data since it only goes through 2023. 
#That's okay cause we end up excluding it from the model so we can hindcast further back in history


discharge <- read.csv("Data/daily_20240213T2226.csv")
#discharge_missingdays <- read.csv("Data/daily_20240213T2226 (with mising days).csv")

#Discharge is in m3/s

sum(duplicated(discharge$Date)) #Hmmmmm why are there 2703 duplicate dates? The discharge measurements are different for these dates... 
options(max.print = 20000)
dups <- duplicated(discharge$Date)
dups

str(discharge)

discharge <-discharge %>% rename("discharge" = Value)


discharge$parsed_date <- mdy(discharge$Date)
discharge$formatted_date <- format(discharge$parsed_date, "%Y-%m-%d")

discharge <- discharge[,-c(3)]

discharge <- discharge %>% rename("Date" = formatted_date)

discharge$Date <- as.Date(discharge$Date)
discharge$discharge <- as.numeric(discharge$discharge)


discharge <- discharge[,-c(1,2,4,5)]



discharge_daily <- discharge %>%
  group_by(Date) %>%
  summarize(discharge = mean(discharge)) #average daily discharge (m3/s)


write.csv(discharge, "Newdata/Daily Discharge.csv")



mean_discharge <- ggplot(discharge_daily)+
  #geom_line(color = "lightblue", linewidth = 3, alpha = 0.6)+
  geom_line(aes(x = Date, y = discharge), linewidth = 0.5)+
  #geom_line(aes(x = Date, y = MAX_TEMPERATURE), linewidth = 0.5, col = "darkred")+
  #geom_line(aes(x = Date, y = MIN_TEMPERATURE), linewidth = 0.5, col = "darkred")+
  #geom_line(linewidth = 0.5)+
  #geom_line(linewidth = 0.5)+
  #scale_x_date(breaks = c(2017, 2018, 2019, 2020, 2021, 2022, 2023))+
  scale_x_date(breaks = seq(as.Date("1929-01-01"), as.Date("2024-02-11"), by = "5 year"), date_labels = "%Y")+
  theme(axis.text.x = element_text(angle = 45, hjust = 1))+
  labs(x = "Date", y = "Mean Discharge (m3/s)")+
  theme_cowplot()
mean_discharge



ggsave(plot = mean_discharge, 
       "Figures/mean_discharge.jpeg", 
       width = 40, 
       height = 15,
       units = "cm",
       dpi = 300)





Date <- data.frame(Date = seq(as.Date("2017-07-31"), as.Date("2023-08-18"), by = "1 day"))

discharge_daily <- merge(Date, discharge_daily, by = "Date", all = TRUE)



discharge_filtered <- discharge_daily %>% 
  filter(Date > as.Date("2016-12-31"))



discharge_2016 <- ggplot(discharge_filtered)+
  #geom_line(color = "lightblue", linewidth = 3, alpha = 0.6)+
  geom_line(aes(x = Date, y = discharge), linewidth = 0.5)+
  #geom_line(aes(x = Date, y = MAX_TEMPERATURE), linewidth = 0.5, col = "darkred")+
  #geom_line(aes(x = Date, y = MIN_TEMPERATURE), linewidth = 0.5, col = "darkred")+
  #geom_line(linewidth = 0.5)+
  #geom_line(linewidth = 0.5)+
  #scale_x_date(breaks = c(2017, 2018, 2019, 2020, 2021, 2022, 2023))+
  scale_x_date(breaks = seq(as.Date("1929-01-01"), as.Date("2024-02-11"), by = "1 year"), date_labels = "%Y")+
  theme(axis.text.x = element_text(angle = 45, hjust = 1))+
  labs(x = "Date", y = "Mean discharge (m3/s))")+
  theme_cowplot()
discharge_2016



ggsave(plot = discharge_2016, 
       "Figures/discharge_2016.jpeg", 
       width = 40, 
       height = 15,
       units = "cm",
       dpi = 300)





temp.dat <- read.csv("Newdata/HOBO Temp full time period.csv")

temp.dat$Date <- as.Date(temp.dat$Date)


Temp_and_discharge <- ggplot()+
  geom_line(data = discharge_filtered, aes(x = Date, y = discharge), linewidth = 0.5, col="darkblue", alpha = 0.7)+ #air temp
  #geom_line(data = temp.dat, aes(Date, Temp), color = "lightblue", linewidth = 3, alpha = 0.6)+ #stream temp
  geom_line(data = temp.dat, aes(Date, Temp), linewidth = 0.5)+ #stream temp
  #scale_x_date(breaks = c(2017, 2018, 2019, 2020, 2021, 2022, 2023))+
  scale_x_date(breaks = seq(as.Date("2017-01-01"), as.Date("2024-12-31"), by = "1 year"),
               date_labels = "%Y")+
  labs(x = "Date", y = "Temperature (C)")+
  theme_cowplot()
Temp_and_discharge






# Plot them all together --------------------------------------------------

#Couldn't get this to work how I want, moving on.....

coeff <- 2
darkblue <- "darkblue"

Temp_air_discharge <- ggplot()+
  geom_line(data = climate_filtered, aes(x = as.Date(Date), y = MEAN_TEMPERATURE), linewidth = 0.5, col="darkred", alpha = 0.7)+ #air temp
  geom_line(data = discharge_filtered, aes(x = Date, y = discharge), linewidth = 0.5, col="darkblue", alpha = 0.7)+ #air temp
  #geom_line(data = temp.dat, aes(Date, Temp), color = "lightblue", linewidth = 3, alpha = 0.6)+ #stream temp
  geom_line(data = temp.dat, aes(Date, Temp), linewidth = 0.5)+ #stream temp
  #scale_x_date(breaks = c(2017, 2018, 2019, 2020, 2021, 2022, 2023))+
  scale_x_date(breaks = seq(as.Date("2017-01-01"), as.Date("2024-12-31"), by = "1 year"),
               date_labels = "%Y")+
  labs(x = "Date", y = "Temperature (C)")+
  
  
  
  #scale_y_continuous(
  #  name = "Temperature(C)",
  #  sec.axis = sec_axis(name="Discharge (m3/s)"))+ #~./coeff, 
  
  
  #theme(legend.position = c(.95, .95))+
  theme_cowplot()


Temp_air_discharge








ggsave(plot = Temp_air_discharge, 
       "Figures/Temp_air_discharge.jpeg", 
       width = 40, 
       height = 15,
       units = "cm",
       dpi = 300)

























# Clean up the lake temperature data --------------------------------------
#Inuhuktok_2024_SpringXXXXX is redundant with Inuhuktok_2023_Top, so we don't need to use it


#Each has the current and following year's data in it. 
Inuhuktok_18 <- read.csv("Data/Lake Data/Lake data cleaned/Inuhuktok_2018.csv")
Inuhuktok_21 <- read.csv("Data/Lake Data/Lake data cleaned/Inuhuktok_2021_Bottom.csv")
Inuhuktok_22 <- read.csv("Data/Lake Data/Lake data cleaned/Inuhuktok_2022_Top.csv")
Inuhuktok_23 <- read.csv("Data/Lake Data/Lake data cleaned/Inuhuktok_2023_Top.csv")
Inuhuktok_24 <- read.csv("Data/Lake Data/Lake data cleaned/Inuhuktok_2024_Top.csv")

FirstLake_22 <- read.csv("Data/Lake Data/Lake data cleaned/FirstLake_2022.csv")
FirstLake_24 <- read.csv("Data/Lake Data/Lake data cleaned/FirstLake_2024.csv")
Greiner_24 <- read.csv("Data/Lake Data/Lake data cleaned/Greiner_2024.csv")
Nakyulik_18 <- read.csv("Data/Lake Data/Lake data cleaned/Nakyulik_2018.csv")
Nakyulik_24 <- read.csv("Data/Lake Data/Lake data cleaned/Nakyulik_2024.csv")
SecondLake_21 <- read.csv("Data/Lake Data/Lake data cleaned/SecondLake_2021_Top.csv")
SecondLake_22 <- read.csv("Data/Lake Data/Lake data cleaned/SecondLake_2022_Top.csv")
SecondLake_24 <- read.csv("Data/Lake Data/Lake data cleaned/SecondLake_2024.csv")



#Missing datasets now getting put in google drive
#2023-2024 Greiner, split in 2 files
#2021, 2023 Nakyulik 
#



str(Inuhuktok_18)
str(Inuhuktok_21)
str(Inuhuktok_22)
str(Inuhuktok_23)
str(Inuhuktok_24)

str(FirstLake_22)
str(FirstLake_24)
str(Greiner_24)
str(Nakyulik_18)
str(Nakyulik_24)
str(SecondLake_21)
str(SecondLake_22)
str(SecondLake_24)


#Remove junk columns
Inuhuktok_18 <- Inuhuktok_18[,-c(1)]
Inuhuktok_21 <- Inuhuktok_21[,-c(1,3,4,8)]
Inuhuktok_22 <- Inuhuktok_22[,-c(1,3,4,8)]
Inuhuktok_23 <- Inuhuktok_23[,-c(1,3,4,8)]
Inuhuktok_24 <- Inuhuktok_24[,-c(1,3,4,8)]

FirstLake_22 <- FirstLake_22[,-c(4,5,6)]
FirstLake_24 <- FirstLake_24[,-c(1,3,4,8)]
Greiner_24 <- Greiner_24[,-c(1,3,4,8)]
#Nakyulik_18 <- Nakyulik_18[,-c()] No changes
Nakyulik_24 <- Nakyulik_24[,-c(1,3,4,8)]
SecondLake_21 <- SecondLake_21[,-c(1,3,4,8,9)]
SecondLake_22 <- SecondLake_22[,-c(1,3,4,8,9)]
SecondLake_24 <- SecondLake_24[,-c(1,3,4,8)]





#function to standardize time zones
convert_to_gmt7 <- function(df, source_tz) {
  df %>%
    dplyr::mutate(
      Date_Time = stringr::str_trim(Date_Time),
      Date_Time = lubridate::parse_date_time(
        Date_Time,
        orders = c("Y-m-d H:M", "Y-m-d H:M:S", "m/d/Y H:M", "m/d/Y H:M:S", "d-m-y I:M:S p"),
        tz = source_tz
      ),
      Date_Time = lubridate::with_tz(Date_Time, "Etc/GMT+7"),
      Date_Time = format(Date_Time, "%Y-%m-%d %H:%M")
    )
}

#{convert_to_gmt7 <- function(df, source_tz) {
#  df %>%
#    dplyr::mutate(
#      Date_Time = lubridate::parse_date_time(Date_Time, orders = "Y-m-d H:M"),
#      Date_Time = force_tz(Date_Time, tzone = source_tz),
#      Date_Time = with_tz(Date_Time, tzone = "Etc/GMT+7"),
#      Date_Time = format(Date_Time, "%Y-%m-%d %H:%M")
#    )
#}


Inuhuktok_18 <- Inuhuktok_18 %>%
  rename(
    "Date_Time" = Date.time,
    "Temp" = temp
  ) %>%
  mutate(
    `DO_mgL` = NA_real_,
    `DO_pct`     = NA_real_,
    'Lake' = rep("Inuhuktok"),
    Date_Time = lubridate::ymd_hms(Date_Time)
  )
#LAKE_18 <- convert_to_gmt7(LAKE_18, "Etc/GMT+XXX") I don't know what the time zone is so I won't change it


Inuhuktok_21 <- Inuhuktok_21 %>% rename("Date_Time" = UTC_Date_._Time, 
                              "Temp" = Temperature,
                              "DO_mgL" = Dissolved.Oxygen,
                              "DO_pct" = Dissolved.Oxygen.Saturation) %>% 
                      mutate('Lake' = rep("Inuhuktok"))
Inuhuktok_21 <- convert_to_gmt7(Inuhuktok_21, "UTC")


Inuhuktok_22 <- Inuhuktok_22 %>% rename("Date_Time" = UTC_Date_._Time, 
                              "Temp" = Temperature,
                              "DO_mgL" = Dissolved.Oxygen,
                              "DO_pct" = Dissolved.Oxygen.Saturation) %>% 
                        mutate('Lake' = rep("Inuhuktok")) 
Inuhuktok_22 <- convert_to_gmt7(Inuhuktok_22, "UTC")


Inuhuktok_23 <- Inuhuktok_23 %>% rename("Date_Time" = UTC_Date_._Time, 
                              "Temp" = Temperature,
                              "DO_mgL" = Dissolved.Oxygen,
                              "DO_pct" = Dissolved.Oxygen.Saturation) %>% 
                        mutate('Lake' = rep("Inuhuktok"))
Inuhuktok_23 <- convert_to_gmt7(Inuhuktok_23, "UTC")


Inuhuktok_24 <- Inuhuktok_24 %>% rename("Date_Time" = UTC_Date_._Time, 
                              "Temp" = Temperature,
                              "DO_mgL" = Dissolved.Oxygen,
                              "DO_pct" = Dissolved.Oxygen.Saturation) %>% 
                        mutate('Lake' = rep("Inuhuktok"))
Inuhuktok_24 <- convert_to_gmt7(Inuhuktok_24, "UTC")



FirstLake_22 <- FirstLake_22 %>%
  rename(
    "Date_Time" = Date
  ) %>%
  mutate(
    `DO_mgL` = NA_real_,
    'Lake' = rep("FirstLake"),
    Date_Time = lubridate::parse_date_time(Date_Time, orders = "A, B d, Y")
  )



FirstLake_24 <- FirstLake_24 %>% 
  rename(
    "Date_Time" = UTC_Date_._Time, 
    "Temp" = Temperature,
    "DO_mgL" = Dissolved.Oxygen,
    "DO_pct" = Dissolved.Oxygen.Saturation
  ) %>% 
  mutate('Lake' = rep("FirstLake"))
FirstLake_24 <- convert_to_gmt7(FirstLake_24, "UTC")



Greiner_24 <- Greiner_24 %>% 
  rename(
    "Date_Time" = UTC_Date_._Time, 
    "Temp" = Temperature,
    "DO_mgL" = Dissolved.Oxygen,
    "DO_pct" = Dissolved.Oxygen.Saturation
  ) %>% 
  mutate('Lake' = rep("Greiner"))
Greiner_24 <- convert_to_gmt7(Greiner_24, "UTC")



Nakyulik_18 <- Nakyulik_18 %>%
  rename(
    "Date_Time" = Date.time,
    "Temp" = temp
  ) %>%
  mutate(
    `DO_mgL` = NA_real_,
    `DO_pct` = NA_real_,
    'Lake' = rep("Nakyulik"),
    Date_Time = lubridate::ymd_hms(Date_Time)
  )
# Nakyulik_18 <- convert_to_gmt7(Nakyulik_18, "Etc/GMT+XXX")  # unknown time zone



Nakyulik_24 <- Nakyulik_24 %>% 
  rename(
    "Date_Time" = UTC_Date_._Time, 
    "Temp" = Temperature,
    "DO_mgL" = Dissolved.Oxygen,
    "DO_pct" = Dissolved.Oxygen.Saturation
  ) %>% 
  mutate('Lake' = rep("Nakyulik"))
Nakyulik_24 <- convert_to_gmt7(Nakyulik_24, "UTC")



SecondLake_21 <- SecondLake_21 %>% 
  rename(
    "Date_Time" = UTC_Date_._Time, 
    "Temp" = Temperature,
    "DO_mgL" = Dissolved.Oxygen,
    "DO_pct" = Dissolved.Oxygen.Saturation
  ) %>% 
  mutate('Lake' = rep("SecondLake"))
SecondLake_21 <- convert_to_gmt7(SecondLake_21, "UTC")



SecondLake_22 <- SecondLake_22 %>% 
  rename(
    "Date_Time" = UTC_Date_._Time, 
    "Temp" = Temperature,
    "DO_mgL" = Dissolved.Oxygen,
    "DO_pct" = Dissolved.Oxygen.Saturation
  ) %>% 
  mutate('Lake' = rep("SecondLake"))
SecondLake_22 <- convert_to_gmt7(SecondLake_22, "UTC")



SecondLake_24 <- SecondLake_24 %>% 
  rename(
    "Date_Time" = UTC_Date_._Time, 
    "Temp" = Temperature,
    "DO_mgL" = Dissolved.Oxygen,
    "DO_pct" = Dissolved.Oxygen.Saturation
  ) %>% 
  mutate('Lake' = rep("SecondLake"))
SecondLake_24 <- convert_to_gmt7(SecondLake_24, "UTC")








#Combine them all to look at the trends
lake.dat <- rbind(Inuhuktok_18, Inuhuktok_21, Inuhuktok_22, Inuhuktok_23, Inuhuktok_24,
                  FirstLake_22, FirstLake_24,
                  Greiner_24,
                  Nakyulik_18, Nakyulik_24,
                  SecondLake_21, SecondLake_22, SecondLake_24)
#View(lake.dat)
str(lake.dat)


write.csv(lake.dat, "Newdata/HOBO LAKE Temp with times.csv")



#QA/QC
# --- 1. Basic structure check ---
str(lake.dat)
summary(lake.dat)

# --- 2. Ensure correct types ---
lake.dat <- lake.dat %>%
  mutate(
    Date_Time = as.POSIXct(Date_Time, tz = "UTC"),
    Temp = as.numeric(Temp),
    DO_mgL = as.numeric(DO_mgL),
    DO_pct = as.numeric(DO_pct),
    Lake = as.character(Lake)
  )

# --- 3. Check for duplicates (same lake + timestamp) ---
dup_rows <- lake.dat %>%
  group_by(Lake, Date_Time) %>%
  filter(n() > 1)

dup_rows <- lake.dat %>%
  group_by(across(everything())) %>%
  filter(n() > 1) %>%
  arrange(Lake, Date_Time)


#print(dup_rows, n = 1000)  # inspect if non-empty
#I think these are just multiple measurements during the same days/hours. It shouldn't matter since they all get averaged into a single daily value anyways

# Remove duplicates (keep first)
#lake.dat <- lake.dat %>%
#  distinct(Lake, Date_Time, .keep_all = TRUE)

# --- 4. Check time ordering within lakes ---
time_issues <- lake.dat %>%
  arrange(Lake, Date_Time) %>%
  group_by(Lake) %>%
  mutate(dt_diff = as.numeric(difftime(Date_Time, lag(Date_Time), units = "mins"))) %>%
  filter(dt_diff < 0)

time_issues  # should be empty

# --- 5. Check gaps (optional, for awareness) ---
time_gaps <- lake.dat %>%
  arrange(Lake, Date_Time) %>%
  group_by(Lake) %>%
  mutate(dt_diff = as.numeric(difftime(Date_Time, lag(Date_Time), units = "hours"))) %>%
  filter(dt_diff > 48)

time_gaps

# --- 6. Missing data summary ---
na_summary <- lake.dat %>%
  summarise(
    n = n(),
    Temp_NA = sum(is.na(Temp)),
    DO_mgL_NA = sum(is.na(DO_mgL)),
    DO_pct_NA = sum(is.na(DO_pct))
  )

na_summary

# --- 7. Range checks (flag unrealistic values) ---
bad_values <- lake.dat %>%
  filter(
    Temp < -2 | Temp > 35 |
      DO_mgL < 0 | DO_mgL > 20 |
      DO_pct < 0 | DO_pct > 200
  )

bad_values  # inspect

# Option: set bad values to NA
#lake.dat <- lake.dat %>%
#  mutate(
#    Temp = ifelse(Temp < -2 | Temp > 35, NA, Temp),
#    DO_mgL = ifelse(DO_mgL < 0 | DO_mgL > 20, NA, DO_mgL),
#    DO_pct = ifelse(DO_pct < 0 | DO_pct > 200, NA, DO_pct)
#  )

# --- 8. Add useful fields for modeling ---
#lake.dat <- lake.dat %>%
#  mutate(
#    Date = as.Date(Date_Time),
#    DOY = yday(Date_Time),
#    Year = year(Date_Time)
#  )

# --- 9. Final check ---
summary(lake.dat)
str(lake.dat)



lake.dat <- lake.dat %>%
  mutate(
    Date = as.Date(Date_Time),
    Time = format(Date_Time, "%H:%M")
  )


lake.dat$Date <- as.Date(lake.dat$Date)
lake.dat$Temp <- as.numeric(lake.dat$Temp)
lake.dat$DO_mgL <- as.numeric(lake.dat$DO_mgL)
lake.dat$DO_pct <- as.numeric(lake.dat$DO_pct)



#temp.dat <- temp.dat[,-c(1)]#removing the time measurements, I can add these back in later if needed.
str(lake.dat)


# Compute daily min, max, mean temperature and mean intensity
lake.dat <- lake.dat %>%
  group_by(Lake, Date) %>%
  summarise(
    Temp = mean(Temp, na.rm = TRUE),
    DO_mgL = mean(DO_mgL, na.rm = TRUE),
    DO_pct = mean(DO_pct, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(
    lake.dat %>%
      group_by(Lake, Date) %>%
      slice_min(order_by = Temp, n = 1, with_ties = FALSE) %>%
      dplyr::select(Lake, Date, Min_Temp = Temp) %>%
      ungroup(),
    by = c("Lake", "Date")
  ) %>%
  left_join(
    lake.dat %>%
      group_by(Lake, Date) %>%
      slice_max(order_by = Temp, n = 1, with_ties = FALSE) %>%
      dplyr::select(Lake, Date, Max_Temp = Temp) %>%
      ungroup(),
    by = c("Lake", "Date")
  )




lake.dat <- lake.dat %>%
  mutate(DO_mgL = ifelse(is.nan(DO_mgL), NA, DO_mgL),
         DO_pct = ifelse(is.nan(DO_pct), NA, DO_pct))



str(lake.dat)
write.csv(lake.dat, "Newdata/HOBO LAKE Temp by day.csv")


ggplot(lake.dat, aes(Date, Temp, group = Lake, color = Lake))+
  geom_line(linewidth = 0.75)+
  labs(x = "Date", y = "Temperature (C)")+
  theme_cowplot()


Date <- data.frame(Date = seq(as.Date("2018-01-01"), as.Date("2026-01-30"), by = "1 day"))

lake.dat <- merge(Date, lake.dat, by = "Date", all = TRUE)


write.csv(lake.dat, "Newdata/HOBO LAKE Temp full time period.csv")




Temp_data <- ggplot(lake.dat, aes(Date, Temp, group = Lake, color = Lake))+
  #geom_line(color = "lightblue", linewidth = 3, alpha = 0.6)+
  geom_line(linewidth = 0.5)+
  scale_x_date(breaks = c(2017, 2018, 2019, 2020, 2021, 2022, 2023))+
  #scale_x_date(breaks = seq(as.Date("2017-01-01"), as.Date("2025-12-31"), by = "1 year"),
               #date_labels = "%Y")+
  labs(x = "Date", y = "Temperature (C)")+
  theme_cowplot()
Temp_data


#ggsave(plot = Temp_data, 
#       "Figures/Temp_data.jpeg", 
#       width = 20, 
#       height = 8,
#       units = "cm",
#       dpi = 300)





