################################ Will Samuel ###################################
################## Cambridge Bay stream temperature modeling ###################
############################ Started on 4/9/2024 ##############################


library(tidyverse) #for data manipulation
library(lubridate) #for data manipulation
library(data.table) #Changes format to help the analysis run quicker
library(ggplot2)  #for plotting
library(ggridges) #for plotting ridge plots
library(patchwork) #for making panels
library(viridis)  #For plotting color palettes
library(cowplot)  #for plotting
library(AICcmodavg) #for model statistics
library(rcompanion) #for pseudo R-squared
library(boot) #For cross validation
library(zoo) #For lag functions
library(relaimpo) #for R2 decomposition



set.seed(1)  



rm(list=ls(all=TRUE)) # clear the working environment


# Quick data prep ---------------------------------------------------------

Hobo.Temp <- fread("Newdata/HOBO Temp by day.csv")
climate.daily <- fread("Newdata/climate.daily.csv")
Discharge.daily <- fread("Newdata/Daily Discharge.csv")

Hobo.Temp <- Hobo.Temp[,-c(1)]
climate.daily <- climate.daily[,-c(1)]
Discharge.daily <- Discharge.daily[,-c(1)]

Hobo.Temp$Date <- as.Date(Hobo.Temp$Date)
climate.daily$Date <- as.Date(climate.daily$Date)

Discharge.daily <- Discharge.daily %>%
  mutate(Date = mdy(Date) %>% format("%Y-%m-%d"))

Discharge.daily$Date <- as.Date(Discharge.daily$Date)

#The discharge has repeated dates, not sure why.... Going to remove it for now since we end up excluding it from our models anyways. 
sum(duplicated(Discharge.daily$Date))
options(max.print = 20000)
dups <- duplicated(Discharge.daily$Date)
dups

           
#temp.dat <- merge(Hobo.Temp, Discharge.daily, by = c("Date"), all.x = TRUE)
#temp.dat <- merge(temp.dat, climate.daily, by = c("Date"), all.x = TRUE)
temp.dat <- merge(Hobo.Temp, climate.daily, by = c("Date"), all.x = TRUE)
#temp.dat <- merge(temp.dat, Discharge.daily, by = c("Date"), all.x = TRUE)


temp.dat <- temp.dat %>% 
  mutate("DOY" = yday(Date))


names(temp.dat)[duplicated(names(temp.dat))]


#temp.dat <- temp.dat %>% 
#  rename("TEMP" = MEAN_TEMPERATURE) %>% 
#  filter(!is.na(TEMP) & !is.na(Temp) & !is.na(discharge))

temp.dat <- temp.dat %>% 
  rename("TEMP" = MEAN_TEMPERATURE) %>% 
  filter(!is.na(TEMP) & !is.na(Temp))

View(temp.dat)

#write.csv(temp.dat, "Newdata/Daily HOBO, climate, and discharge data.csv")
#write.csv(temp.dat, "Newdata/Daily HOBO and climate data.csv")
fwrite(temp.dat, "Newdata/Daily HOBO and climate data.csv", row.names = TRUE, na = "NA", dateTimeAs = "write.csv")






# Melting Degree Day summary ----------------------------------------------

#Melting Degree Days (MDD) defined as number of days above 0 degrees C

#temp.dat <- fread("Newdata/Daily HOBO and climate data.csv")


climate.daily <- fread("Newdata/climate.daily.csv")
str(climate.daily)

MDD <- climate.daily %>% 
  rename("TEMP" = MEAN_TEMPERATURE) %>% 
  mutate(#"Date" = as.Date(Date),
         "Year" = lubridate::year(Date), 
         "MDD" = ifelse(TEMP > 0, 1, 0),
         "temp_present" = ifelse(is.na(TEMP), 0, 1)) %>% 
  dplyr::select(Year, MDD, temp_present) %>% 
  group_by(Year) %>% 
  summarize(MDD = sum(MDD, na.rm = T),
            "num_days" = sum(temp_present)) %>% 
  mutate("MDD_percent" = (MDD/num_days)*100)
MDD




MDD_plot <- ggplot(MDD, aes(x = Year, y = MDD)) +
  geom_bar(stat = "identity", fill = "red", col = "grey4") +  # Plot MDD_percent
  geom_smooth(method = "lm", se = F, linewidth = 1.5, col = "black")+
  labs(y = "Melting Degree Days") +
  scale_fill_manual(values = c("red"))+
  scale_x_continuous(breaks = seq(1925, 2025, by = 10)) + 
  scale_y_continuous(expand = c(0,0))+ 
  theme_cowplot()
MDD_plot
#Initially it looks like a pretty rapid warming trend, but this is mostly caused by missing data during the early years. I am replotting MDD as a percent of days that had data, see below

ggsave(plot = MDD_plot, 
       "Figures/MDD full time period.jpeg", 
       width = 40, 
       height = 10,
       units = "cm",
       dpi = 300)


percent_plot <- ggplot(MDD, aes(x = Year)) +
  geom_bar(aes(y = MDD_percent, fill = "MDD %",), stat = "identity", col = "grey4") + 
  scale_fill_manual(values = c("lightblue")) + 
  geom_point(aes(y = num_days/10, col = "Number of days with temperature data")) +
  geom_smooth(aes(y = MDD_percent), method = "lm", se = FALSE, linewidth = 1.5, col = "black", #linetype = 2
              ) + 
  labs(y = "Melting Degree Days (%)", fill = "", color = "") +
  scale_color_manual(values = c("darkred"), name = "") + 
  scale_x_continuous(breaks = seq(1925, 2025, by = 10)) + 
  scale_y_continuous(expand = c(0, 0), 
                     sec.axis = sec_axis(~.*10, name = "Number of days with temperature data")) +   theme_cowplot() + 
  theme(legend.position = c(0.65, 0.9),
        legend.box = "horizontal",  
        legend.spacing.x = unit(0.2, "lines"))
percent_plot

ggsave(plot = percent_plot, 
       "Figures/MDD percent full time period.jpeg", 
       width = 40, 
       height = 10,
       units = "cm",
       dpi = 300)


# Exploratory modeling -----------------------------------------------------

#temp.dat <- fread("Newdata/Daily HOBO, climate, and discharge data.csv")
temp.dat <- fread("Newdata/Daily HOBO and climate data.csv")



ggplot(temp.dat, aes(x = TEMP, y = Temp)) +
  geom_point(aes(col =DOY)) +
  geom_smooth() +  
  theme_cowplot()+
  labs(x = "Air Temp (\u00B0C)", y = "Water Temp (\u00B0C)")

#Looks ok, let subset it to the summer season

temp.dat <- temp.dat %>%
 # mutate(DOY = yday(Date)) %>% 
  #rename(TEMP = MEAN_TEMPERATURE) %>% 
  #filter(!is.na(TEMP) & !is.na(Temp) & !is.na(discharge)) %>% 
  filter(between(as.Date(Date), as.Date(paste(year(Date), "-06-20", sep = "")), as.Date(paste(year(Date), "-9-15", sep = ""))))
  #filter(Temp > 0)





ggplot(temp.dat, aes(x = TEMP, y = Temp)) +
  geom_point(aes(col = DOY)) +
  geom_smooth(method = "lm") +  
  theme_cowplot()+
  labs(x = "Air Temperature (\u00B0C)", y = "Water Temperature (\u00B0C)")+
  scale_color_gradient(low = "blue", high = "red") +  # Reversed colors
  theme(legend.position = c(0.07, 0.8))




#Compare different years with colors

p1<-ggplot(temp.dat, aes(x = TEMP, y = Temp, col = Date)) +
  scale_color_gradient(low = "red", high = "blue", ) +  
  geom_point(alpha = 0.5) +
  geom_smooth() +  
  theme_cowplot()+
  theme(legend.position = "bottom")+
  labs(x = "Air Temp (C)", y = "Water Temp (C)")
p1

p2<-ggplot(temp.dat, aes(x = DOY, y = Temp, col = Date)) +
  scale_color_gradient(low = "red", high = "blue", ) +  
  geom_point(alpha = 0.5) +
  geom_smooth() +  
  theme_cowplot()+
  theme(legend.position = "bottom")+
  labs(x = "DOY", y = "Water Temp (C)")
p2

#p3<-ggplot(temp.dat, aes(x = discharge, y = Temp, col = Date)) +
#  scale_color_gradient(low = "red", high = "blue", ) +  
#  geom_point(alpha = 0.5) +
#  geom_smooth() +  
#  theme_cowplot()+
#  theme(legend.position = "bottom")+
#  labs(x = "Discharge (CMS)", y = "Water Temp (C)")
#p3

panel <- p1+p2
panel


ggsave(plot = panel, 
       "Figures/daily temp relationships no discharge.jpeg", 
       width = 20, 
       height = 10,
       units = "cm",
       dpi = 300)




#Linear Model
#m0 <- lm(Temp ~ TEMP, data = temp.dat)
#summary(m0) #adjusted R2 is 0.6209

#m1 <- lm(Temp ~ TEMP + DOY, data = temp.dat)
#summary(m1) #adjusted R2 is 0.6583

#m2 <- lm(Temp ~ TEMP + DOY + discharge, data = temp.dat)
#summary(m2) #adjusted R2 is 0.6729



#GLM
m3 <- glm(Temp ~ TEMP, data = temp.dat)
summary(m3)
nagelkerke(m3) #Nagelkerke  psuedo R2 is 0.506
accuracy(list(m3)) #Efron psuedo R2 is 0.503


m4 <- glm(Temp ~ TEMP + DOY, data = temp.dat)
summary(m4)
nagelkerke(m4) #Nagelkerke psuedo R2 is 0.666
accuracy(list(m4)) #Efron psuedo R2 is 0.663





# Add the lagged temp data ------------------------------------------------




#Create a 24 hour lag
str(temp.dat)
TEMP <- temp.dat %>% dplyr::select(Date, TEMP)
TEMP$Date <- as.Date(TEMP$Date)


#FIX (Dec 2026): build the 24 hour lag and the moving averages from the full air temperature record, 
#with one row per calendar day, instead of from temp.dat (which only has days with stream data). 
#Before, the 3-7 day averages counted rows, so a window could reach across the gap between deployments 
#(up to 699 days back). Days with no air temp stay in as NA, so a window with a missing day becomes NA.
#Starting on Jun 1 2017 covers the first stream data with room for the 7 day window.
temp.dat$Date <- as.Date(temp.dat$Date)

climate.full <- fread("Newdata/climate.daily.csv") %>% 
  dplyr::select(Date, TEMP = MEAN_TEMPERATURE) %>% 
  mutate(Date = as.Date(Date)) %>% 
  complete(Date = seq(min(Date), max(Date), by = "1 day")) %>% 
  filter(Date >= as.Date("2017-06-01")) %>% 
  arrange(Date)


# Create a function to apply a lag based on the Date
#lag_function <- function(df) {
  # Create a lag column by matching the current Date with the previous day
#  lagged_values <- sapply(df$Date, function(current_date) {
#    previous_day <- current_date - 1
#    lagged_value <- df$TEMP[df$Date == previous_day]
#    if (length(lagged_value) > 0) {
#      return(lagged_value)
#    } else {
#      return(NA)  # If no previous day's data, return NA
#    }
#  })
#  return(lagged_values)
#}


# Create a lag function
lag_function <- function(df) {
  # Convert the Date column to Date type if needed
  df$Date <- as.Date(df$Date)
  
  # Create a lagged column by matching current Date with the previous day
  lagged_values <- sapply(df$Date, function(current_date) {
    previous_day <- current_date - 1
    lagged_value <- df$TEMP[df$Date == previous_day]
    if (length(lagged_value) > 0) {
      return(lagged_value)
    } else {
      return(NA)  # If no previous day's data, return NA
    }
  })
  
  # Add the lagged values as a new column in the data frame
  df$TEMP_lag_24h <- lagged_values
  return(df)
}


# Apply the function to get the 24-hour lag (from the full air temp record)
TEMP_lag_24h <- lag_function(climate.full) %>% dplyr::select(Date, TEMP_lag_24h)

# Add the lag column to the data frame, matched by date
temp.dat_lag <- merge(temp.dat, TEMP_lag_24h, by = "Date", all.x = TRUE)

# Remove the first row, as it does not have a lag value
#Going to wait to remove this until I do the moving averages below
#temp.dat_lag <- temp.dat_lag[-1,]

# Verify the result
str(temp.dat_lag)




m4.5 <- glm(Temp ~ TEMP_lag_24h + DOY, data = temp.dat_lag)
summary(m4.5)
nagelkerke(m4.5) #Nagelkerke psuedo R2 is 0.81
accuracy(list(m4.5)) #Efron psuedo R2 is 0.66



m5 <- glm(Temp ~ TEMP + TEMP_lag_24h + DOY, data = temp.dat_lag)
summary(m5)
nagelkerke(m5) #Nagelkerke psuedo R2 is 0.85
accuracy(list(m5)) #Efron psuedo R2 is 0.73
### Including both air temp (TEMP) and a 1 day lagged air temp seemed to help ###







##Calculate a 3 day moving average (2 day moving averge is too closely correlated with other predictors)
#The "if(FALSE)" part render this function intert for the time being, hashed it out
if (FALSE) {
  
  moving_average_3days <- function(df) {
  # Create a vector to store the moving averages
  moving_avg_values <- sapply(df$Date, function(current_date) {
    # Get the previous two days
    previous_day_1 <- current_date - 1
    previous_day_2 <- current_date - 2
    
    # Find the current day's temperature and the temperatures of the previous two days
    current_value <- df$TEMP[df$Date == current_date]
    previous_value_1 <- df$TEMP[df$Date == previous_day_1]
    previous_value_2 <- df$TEMP[df$Date == previous_day_2]
    
    # If we have the current and both previous day's values, calculate the average
    if (length(current_value) > 0 && length(previous_value_1) > 0 && length(previous_value_2) > 0) {
      return(mean(c(current_value, previous_value_1, previous_value_2)))
    } else {
      return(NA)  # If any value is missing, return NA
    }
  })
  
  return(moving_avg_values)
}
}
  

moving_average_3days <- function(df) {
  df <- df[order(df$Date), ]          # ensure sorted
  n  <- nrow(df)
  out <- rep(NA_real_, n)
  for (i in 3:n) {
    out[i] <- mean(df$TEMP[(i-2):i], na.rm = FALSE)
  }
  out
}


# Apply the function to get the 3-day moving average
TEMP_3day_avg <- data.frame(Date = climate.full$Date, TEMP_3day_avg = moving_average_3days(climate.full))

# Add the 3-day moving average column to the data frame
temp.dat_3lag <- temp.dat %>% 
  merge(TEMP_lag_24h, by = "Date", all.x = TRUE) %>% 
  merge(TEMP_3day_avg, by = "Date", all.x = TRUE)

# Remove rows with NA in TEMP_3day_avg and TEMP_lag_24h (if needed)
#temp.dat_3lag <- temp.dat_3lag[!is.na(temp.dat_3lag$TEMP_3day_avg) & !is.na(temp.dat_3lag$TEMP_lag_24h), ]

# Verify the result
str(temp.dat_3lag)

# Run the GLM model
m6.3 <- glm(Temp ~ TEMP + TEMP_lag_24h + TEMP_3day_avg + DOY, data = temp.dat_3lag)
summary(m6.3)
nagelkerke(m6.3) # Nagelkerke pseudo R2 0.872
accuracy(list(m6.3)) # Efron pseudo R2 0.77



#4 day moving average
if (FALSE) { 
  moving_average_4days <- function(df) {
  # Create a vector to store the moving averages
  moving_avg_values <- sapply(df$Date, function(current_date) {
    # Get the previous three days
    previous_day_1 <- current_date - 1
    previous_day_2 <- current_date - 2
    previous_day_3 <- current_date - 3
    
    # Find the current day's temperature and the temperatures of the previous three days
    current_value <- df$TEMP[df$Date == current_date]
    previous_value_1 <- df$TEMP[df$Date == previous_day_1]
    previous_value_2 <- df$TEMP[df$Date == previous_day_2]
    previous_value_3 <- df$TEMP[df$Date == previous_day_3]
    
    # If we have the current and all three previous day's values, calculate the average
    if (length(current_value) > 0 && length(previous_value_1) > 0 && 
        length(previous_value_2) > 0 && length(previous_value_3) > 0) {
      return(mean(c(current_value, previous_value_1, previous_value_2, previous_value_3)))
    } else {
      return(NA)  # If any value is missing, return NA
    }
  })
  
  return(moving_avg_values)
  }
}

moving_average_4days <- function(df) {
  df <- df[order(df$Date), ]   # ensure sorted by date
  n  <- nrow(df)
  out <- rep(NA_real_, n)
  for (i in 4:n) {
    out[i] <- mean(df$TEMP[(i-3):i], na.rm = FALSE)
  }
  out
}


TEMP_4day_avg <- data.frame(Date = climate.full$Date, TEMP_4day_avg = moving_average_4days(climate.full))

temp.dat_4lag <- temp.dat %>% 
  merge(TEMP_lag_24h, by = "Date", all.x = TRUE) %>% 
  merge(TEMP_4day_avg, by = "Date", all.x = TRUE)

# Remove rows with NA in TEMP_4day_avg and TEMP_lag_24h (if needed)
# temp.dat_4lag <- temp.dat_4lag[!is.na(temp.dat_4lag$TEMP_4day_avg) & !is.na(temp.dat_4lag$TEMP_lag_24h), ]

# Run the GLM model
m6.4 <- glm(Temp ~ TEMP + TEMP_lag_24h + TEMP_4day_avg + DOY, data = temp.dat_4lag)
summary(m6.4)
nagelkerke(m6.4) # Nagelkerke pseudo R2 0.886
accuracy(list(m6.4)) # Efron pseudo R2 0.791




# 5 day moving average
if (FALSE) {
  moving_average_5days <- function(df) {
  moving_avg_values <- sapply(df$Date, function(current_date) {
    # Get the previous four days
    previous_day_1 <- current_date - 1
    previous_day_2 <- current_date - 2
    previous_day_3 <- current_date - 3
    previous_day_4 <- current_date - 4
    
    # Find the current day's temperature and the temperatures of the previous four days
    current_value <- df$TEMP[df$Date == current_date]
    previous_value_1 <- df$TEMP[df$Date == previous_day_1]
    previous_value_2 <- df$TEMP[df$Date == previous_day_2]
    previous_value_3 <- df$TEMP[df$Date == previous_day_3]
    previous_value_4 <- df$TEMP[df$Date == previous_day_4]
    
    # If we have the current and all four previous day's values, calculate the average
    if (length(current_value) > 0 && length(previous_value_1) > 0 && 
        length(previous_value_2) > 0 && length(previous_value_3) > 0 && length(previous_value_4) > 0) {
      return(mean(c(current_value, previous_value_1, previous_value_2, previous_value_3, previous_value_4)))
    } else {
      return(NA)  # If any value is missing, return NA
    }
  })
  
  return(moving_avg_values)
  }
}

moving_average_5days <- function(df) {
  df <- df[order(df$Date), ]   # ensure sorted by date
  n  <- nrow(df)
  out <- rep(NA_real_, n)
  for (i in 5:n) {
    out[i] <- mean(df$TEMP[(i-4):i], na.rm = FALSE)
  }
  out
}


TEMP_5day_avg <- data.frame(Date = climate.full$Date, TEMP_5day_avg = moving_average_5days(climate.full))
temp.dat_5lag <- temp.dat %>% 
  merge(TEMP_lag_24h, by = "Date", all.x = TRUE) %>% 
  merge(TEMP_5day_avg, by = "Date", all.x = TRUE)

# Run the GLM model for 5-day moving average
m6.5 <- glm(Temp ~ TEMP + TEMP_lag_24h + TEMP_5day_avg + DOY, data = temp.dat_5lag)
summary(m6.5)
nagelkerke(m6.5) # Nagelkerke pseudo R2 0.895
accuracy(list(m6.5)) # Efron pseudo R2 0.803


# 6 day moving average
if (FALSE) {
  moving_average_6days <- function(df) {
  moving_avg_values <- sapply(df$Date, function(current_date) {
    # Get the previous five days
    previous_day_1 <- current_date - 1
    previous_day_2 <- current_date - 2
    previous_day_3 <- current_date - 3
    previous_day_4 <- current_date - 4
    previous_day_5 <- current_date - 5
    
    # Find the current day's temperature and the temperatures of the previous five days
    current_value <- df$TEMP[df$Date == current_date]
    previous_value_1 <- df$TEMP[df$Date == previous_day_1]
    previous_value_2 <- df$TEMP[df$Date == previous_day_2]
    previous_value_3 <- df$TEMP[df$Date == previous_day_3]
    previous_value_4 <- df$TEMP[df$Date == previous_day_4]
    previous_value_5 <- df$TEMP[df$Date == previous_day_5]
    
    # If we have the current and all five previous day's values, calculate the average
    if (length(current_value) > 0 && length(previous_value_1) > 0 && 
        length(previous_value_2) > 0 && length(previous_value_3) > 0 && 
        length(previous_value_4) > 0 && length(previous_value_5) > 0) {
      return(mean(c(current_value, previous_value_1, previous_value_2, previous_value_3, previous_value_4, previous_value_5)))
    } else {
      return(NA)  # If any value is missing, return NA
    }
  })
  
  return(moving_avg_values)
  }
}

moving_average_6days <- function(df) {
  df <- df[order(df$Date), ]   # ensure sorted by date
  n  <- nrow(df)
  out <- rep(NA_real_, n)
  for (i in 6:n) {
    out[i] <- mean(df$TEMP[(i-5):i], na.rm = FALSE)
  }
  out
}

TEMP_6day_avg <- data.frame(Date = climate.full$Date, TEMP_6day_avg = moving_average_6days(climate.full))
temp.dat_6lag <- temp.dat %>% 
  merge(TEMP_lag_24h, by = "Date", all.x = TRUE) %>% 
  merge(TEMP_6day_avg, by = "Date", all.x = TRUE)

# Run the GLM model for 6-day moving average
m6.6 <- glm(Temp ~ TEMP + TEMP_lag_24h + TEMP_6day_avg + DOY, data = temp.dat_6lag)
summary(m6.6)
nagelkerke(m6.6) # Nagelkerke pseudo R2 0.901
accuracy(list(m6.6)) # Efron pseudo R2 0.812


# 7 day moving average
if(FALSE) {
  moving_average_7days <- function(df) { 
  # Convert the Date column to Date type if needed
  df$Date <- as.Date(df$Date)
  
  # Create a vector to store moving averages
  moving_avg_values <- sapply(df$Date, function(current_date) {
    # Get the previous six days
    previous_day_1 <- current_date - 1
    previous_day_2 <- current_date - 2
    previous_day_3 <- current_date - 3
    previous_day_4 <- current_date - 4
    previous_day_5 <- current_date - 5
    previous_day_6 <- current_date - 6
    
    # Find the current day's temperature and the temperatures of the previous six days
    current_value <- df$TEMP[df$Date == current_date]
    previous_value_1 <- df$TEMP[df$Date == previous_day_1]
    previous_value_2 <- df$TEMP[df$Date == previous_day_2]
    previous_value_3 <- df$TEMP[df$Date == previous_day_3]
    previous_value_4 <- df$TEMP[df$Date == previous_day_4]
    previous_value_5 <- df$TEMP[df$Date == previous_day_5]
    previous_value_6 <- df$TEMP[df$Date == previous_day_6]
    
    # If we have the current and all six previous day's values, calculate the average
    if (length(current_value) > 0 && length(previous_value_1) > 0 && 
        length(previous_value_2) > 0 && length(previous_value_3) > 0 && 
        length(previous_value_4) > 0 && length(previous_value_5) > 0 && 
        length(previous_value_6) > 0) {
      return(mean(c(current_value, previous_value_1, previous_value_2, previous_value_3, 
                    previous_value_4, previous_value_5, previous_value_6), na.rm = TRUE))
    } else {
      return(NA)  # If any value is missing, return NA
    }
  })
  
  return(moving_avg_values)
  }
}

moving_average_7days <- function(df) {
  df <- df[order(df$Date), ]    # ensure sorted
  n  <- nrow(df)
  out <- rep(NA_real_, n)
  
  for (i in 7:n) {
    out[i] <- mean(df$TEMP[(i-6):i], na.rm = FALSE)
  }
  
  out
}

TEMP_7day_avg <- data.frame(Date = climate.full$Date, TEMP_7day_avg = moving_average_7days(climate.full))
temp.dat_7lag <- temp.dat %>% 
  merge(TEMP_lag_24h, by = "Date", all.x = TRUE) %>% 
  merge(TEMP_7day_avg, by = "Date", all.x = TRUE)

#I haven't created this function yet, its a few lines below
##temp.dat_flexlag <- temp.dat_flexlag[!is.na(temp.dat_flexlag$TEMP_7day_avg), ]


# Run the GLM model for 7-day moving average
m6.7 <- glm(Temp ~ TEMP + TEMP_lag_24h + TEMP_7day_avg + DOY, data = temp.dat_7lag)
summary(m6.7)
nagelkerke(m6.7) # Nagelkerke pseudo R2 0.905
accuracy(list(m6.7)) # Efron pseudo R2 0.815





#Fills in the moving average based on data availability, e.g., 7 day moving average,
# then if that's not available, it calculates a 6 day moving average, ... all the way to 2 days. 
# This avoids losing lots of data around the beginning of the monitoring events
# This also makes the 24 hour lag non significant and it doesn't really have an effect
if(FALSE) {
moving_average_flexible <- function(df) {
  moving_avg_values <- sapply(df$Date, function(current_date) {
    # Try moving averages from 7 days down to 3 days
    for (window in 7:2) {
      previous_days <- (current_date - (window - 1)):current_date
      temp_values <- df$TEMP[df$Date %in% previous_days]
      
      # If we have all required values, calculate the moving average
      if (length(temp_values) == window) {
        return(mean(temp_values))
      }
    }
    
    return(NA)  # Return NA if not enough data for even a 3-day moving average
  })
  
  return(moving_avg_values)
  }
}

moving_average_flexible <- function(df) {
  # Ensure correct types and ordering
  df <- df[order(df$Date), ]
  df$Date <- as.Date(df$Date)
  df$TEMP <- as.numeric(df$TEMP)
  
  # Vector to store results
  moving_avg_values <- sapply(seq_len(nrow(df)), function(i) {
    
    current_date <- df$Date[i]
    
    # Try windows from 7 down to 2
    for (window in 7:2) {
      previous_days <- seq(current_date - (window - 1),
                           current_date,
                           by = "1 day")
      
      # Extract temps for those exact days
      temp_values <- df$TEMP[df$Date %in% previous_days]
      
      if (length(temp_values) == window) {
        return(mean(temp_values))
      }
    }
    
    return(NA_real_)
  })
  
  # Attach the column to the original df
  df$TEMP_flexible_avg <- moving_avg_values
  
  return(df)
}



# Apply the function to get the flexible moving average
#Flexible moving average from the full air temp record too (rows with no air temp removed, so the window shrinks around gaps)
TEMP_flexible_avg <- moving_average_flexible(climate.full %>% filter(!is.na(TEMP)))

# Add the flexible moving average column to the data frame
#TEMP_lag_24h <- data.frame(TEMP_lag_24h$TEMP_lag_24h)
#TEMP_lag_24h <- TEMP_lag_24h %>% rename("TEMP_lag_24h" =  TEMP_lag_24h.TEMP_lag_24h)

#TEMP_flexible_avg <- data.frame(TEMP_flexible_avg$TEMP_flexible_avg)
#TEMP_flexible_avg <- TEMP_flexible_avg %>% rename("TEMP_flexible_avg" =  TEMP_flexible_avg.TEMP_flexible_avg)

#temp.dat_flexlag <- data.frame(temp.dat, TEMP_lag_24h, TEMP_flexible_avg)



TEMP_lag_24h <- data.frame(
  Date = TEMP_lag_24h$Date,
  TEMP_lag_24h = TEMP_lag_24h$TEMP_lag_24h
)

TEMP_flexible_avg <- data.frame(
  Date = TEMP_flexible_avg$Date,
  TEMP_flexible_avg = TEMP_flexible_avg$TEMP_flexible_avg
)

temp.dat_flexlag <- temp.dat %>%
  merge(TEMP_lag_24h, by = "Date", all.x = TRUE) %>%
  merge(TEMP_flexible_avg, by = "Date", all.x = TRUE)


# Run the GLM model
m6.flex <- glm(Temp ~ TEMP + TEMP_flexible_avg + DOY, data = temp.dat_flexlag)
summary(m6.flex)
nagelkerke(m6.flex) #0.884
accuracy(list(m6.flex)) #0.791


length(TEMP_flexible_avg)


#Curved day of year (Dec 2026): water temps rise and then fall through the season, so a straight DOY line 
#doesn't fit the seasonal shape. DOY^2 lets it curve. The interaction lets the effect of the 7-day air temp 
#change through the season (e.g., less response in late June when the creek is still full of snowmelt)
m6.flex.DOY2 <- glm(Temp ~ TEMP + TEMP_flexible_avg + DOY + I(DOY^2), data = temp.dat_flexlag)
summary(m6.flex.DOY2)
accuracy(list(m6.flex.DOY2))

m6.flex.DOY2.int <- glm(Temp ~ TEMP + TEMP_flexible_avg + DOY + I(DOY^2) + TEMP_flexible_avg:DOY, data = temp.dat_flexlag)
summary(m6.flex.DOY2.int)
accuracy(list(m6.flex.DOY2.int))


# Run the GLM model
m6.flex2 <- glm(Temp ~ TEMP + TEMP_lag_24h + TEMP_flexible_avg + DOY, data = temp.dat_flexlag)
summary(m6.flex2)
nagelkerke(m6.flex2) #
accuracy(list(m6.flex2)) #




#Calculate relative importance
m6.flex_no_TEMP <- glm(Temp ~ TEMP_flexible_avg + DOY, data = temp.dat_flexlag)
m6.flex_no_TEMP_flexible_avg <- glm(Temp ~ TEMP + DOY, data = temp.dat_flexlag)
m6.flex_no_DOY <- glm(Temp ~ TEMP + TEMP_flexible_avg, data = temp.dat_flexlag)

rsq_manual <- function(model) {
  y    <- model$y                # response used in the fit (after NA removal)
  yhat <- model$fitted.values    # fitted values from the same rows
  1 - sum((y - yhat)^2) / sum((y - mean(y))^2)
}


rsq_manual(m6.flex) #.791                          # Full model R²
rsq_manual(m6.flex_no_TEMP) #0.740                  # R² without TEMP
rsq_manual(m6.flex_no_TEMP_flexible_avg) #0.663     # R² without TEMP_flexible_avg
rsq_manual(m6.flex_no_DOY) #0.639
0.791-0.74 #0.051
0.791-0.663 #0.128
0.791-0.639 #0.152




# Perform R² decomposition using the LMG method
relative_importance <- calc.relimp(m6.flex, type = "lmg", rela = TRUE)
print(relative_importance)
#Relative importance % (lmg)
#TEMP              0.3968132
#TEMP_flexible_avg 0.4832193
#DOY               0.1199675

relative_importance <- calc.relimp(m6.7, type = "lmg", rela = TRUE)
print(relative_importance)
#Relative importance % (lmg)
#TEMP          0.2672313
#TEMP_lag_24h  0.2483594
#TEMP_7day_avg 0.3712214
#DOY           0.1131879






#Double check to make sure there is no multi-colinerarity between the air temp predictors
VIF<-function(X) {
  #Computes Variance Inflation Factors for a Predictor Matrix
  #INPUTS:
  #X is a matrix (or data frame) of the predictors (no column of ones).
  cat("REMINDER: Your input matrix should not include the response\n")
  a<-1/sqrt(dim(X)[1]-1)*scale(X)
  b<-cbind(diag(solve(t(a)%*%a)))
  dimnames(b)<-list(dimnames(X)[[2]],"VIF")
  return(b)
}


Data_for_VIF <- temp.dat_flexlag  %>% 
  dplyr::select(TEMP, TEMP_lag_24h, TEMP_flexible_avg, DOY)

Data_for_VIF <- Data_for_VIF %>% 
  mutate(across(everything(), as.numeric)) %>% 
  na.omit()

#Calculate using the other function
postVIF <- VIF(Data_for_VIF)
postVIF
#VIF
#TEMP              4.451566
#TEMP_lag_24h      5.921449
#TEMP_flexible_avg 4.817863
#DOY               1.206943

#looks good, there is a little multi-colinearity with the 24 hr lag, but that is to be expected



#No longer including discharge....
#m5 <- glm(Temp ~ TEMP + DOY + discharge, data = temp.dat)
#summary(m5)
#nagelkerke(m5) #Nagelkerke psuedo R2 is _____
#accuracy(list(m5)) #Efron psuedo R2 is _____



#Assess the models
#I think I'll use just the GLM's since that will have a better fit to the seasonal changes
models <- list(m3, m4, m4.5, m5, m6.3, m6.4, m6.5, m6.6, m6.7, m6.flex, m6.flex.DOY2, m6.flex.DOY2.int)
mod.names <- c("m3", "m4", "m4.5", "m5", "m6.3", "m6.4", "m6.5", "m6.6", "m6.7", "m6.flex", "m6.flex.DOY2", "m6.flex.DOY2.int")

#calculate AIC of each model
aictab(cand.set = models, modnames = mod.names)
#Model selection based on AICc:
  
#K        AICc Delta_AICc AICcWt Cum.Wt      LL
#m6.7    6 1127.25       0.00   0.99   0.99 -557.49
#m6.6    6 1136.67       9.41   0.01   1.00 -562.19
#m6.5    6 1153.12      25.87   0.00   1.00 -570.42
#m6.4    6 1174.26      47.01   0.00   1.00 -580.99
#m6.flex 5 1176.50      49.25   0.00   1.00 -583.15
#m6.3    6 1207.23      79.98   0.00   1.00 -597.48
#m5      5 1257.10     129.84   0.00   1.00 -623.45
#m4.5    4 1324.28     197.03   0.00   1.00 -658.08
#m4      4 1462.57     335.32   0.00   1.00 -727.23
#m3      3 1593.68     466.43   0.00   1.00 -793.81




#K fold cross validtion (library boot)
#NOTE (Nov 2026): cv.glm()$delta is the cross-validated mean squared error (MSE, in degrees C squared),
#not a percent. sqrt(delta) gives the cross-validated RMSE in degrees C, which is what we report.
sqrt(cv.glm(temp.dat, m3, K = 10)$delta)
#CV RMSE (deg C): see output
sqrt(cv.glm(temp.dat, m4, K = 10)$delta)
#CV RMSE (deg C): see output

temp.dat_lag <- temp.dat_lag[!is.na(temp.dat_lag$TEMP_lag_24h), ]
sqrt(cv.glm(temp.dat_lag, m4.5, K = 10)$delta)
#CV RMSE (deg C): see output

sqrt(cv.glm(temp.dat_lag, m5, K = 10)$delta)
#CV RMSE (deg C): see output

temp.dat_3lag <- temp.dat_3lag[!is.na(temp.dat_3lag$TEMP_3day_avg), ]
temp.dat_3lag <- temp.dat_3lag[!is.na(temp.dat_3lag$TEMP_lag_24h), ]
sqrt(cv.glm(temp.dat_3lag, m6.3, K = 10)$delta)
#CV RMSE (deg C): see output


temp.dat_4lag <- temp.dat_4lag[!is.na(temp.dat_4lag$TEMP_4day_avg), ]
temp.dat_4lag <- temp.dat_4lag[!is.na(temp.dat_4lag$TEMP_lag_24h), ]
sqrt(cv.glm(temp.dat_4lag, m6.4, K = 10)$delta)
#CV RMSE (deg C): see output


temp.dat_5lag <- temp.dat_5lag[!is.na(temp.dat_5lag$TEMP_5day_avg), ]
temp.dat_5lag <- temp.dat_5lag[!is.na(temp.dat_5lag$TEMP_lag_24h), ]
sqrt(cv.glm(temp.dat_5lag, m6.5, K = 10)$delta)
#CV RMSE (deg C): see output

temp.dat_6lag <- temp.dat_6lag[!is.na(temp.dat_6lag$TEMP_6day_avg), ]
temp.dat_6lag <- temp.dat_6lag[!is.na(temp.dat_6lag$TEMP_lag_24h), ]
sqrt(cv.glm(temp.dat_6lag, m6.6, K = 10)$delta)
#CV RMSE (deg C): see output

temp.dat_7lag <- temp.dat_7lag[!is.na(temp.dat_7lag$TEMP_7day_avg), ]
temp.dat_7lag <- temp.dat_7lag[!is.na(temp.dat_7lag$TEMP_lag_24h), ]
sqrt(cv.glm(temp.dat_7lag, m6.7, K = 10)$delta)
#CV RMSE (deg C): see output



temp.dat_flexlag <- temp.dat_flexlag[!is.na(temp.dat_flexlag$TEMP_flexible_avg), ]
(cv.err.6_flex <- sqrt(cv.glm(temp.dat_flexlag, m6.flex, K = 10)$delta))
#CV RMSE (deg C): see output

#temp.dat_flexlag <- temp.dat_flexlag[!is.na(temp.dat_flexlag$TEMP_flexible_avg), ]
(cv.err.6_flex <- sqrt(cv.glm(temp.dat_flexlag, m6.flex2, K = 10)$delta))
#CV RMSE (deg C): see output

sqrt(cv.glm(temp.dat_flexlag, m6.flex.DOY2, K = 10)$delta)
sqrt(cv.glm(temp.dat_flexlag, m6.flex.DOY2.int, K = 10)$delta)










#Predict with a GLM
preds <- data.frame(predict(m4, newdata = temp.dat, se.fit = TRUE))
head(preds)
preds2 <- data.frame(predict(m4.5, newdata = temp.dat_lag, se.fit = TRUE))
preds3 <- data.frame(predict(m6.3, newdata = temp.dat_3lag, se.fit = TRUE))
preds4 <- data.frame(predict(m6.flex, newdata = temp.dat_flexlag, se.fit = TRUE))



df <- m4$df.residual
df2 <- m4.5$df.residual
df3 <- m6.3$df.residual
df4 <- m6.flex$df.residual


# Calculate the t-multiplier for 95% confidence interval
t_multiplier <- qt(0.975, df)
t_multiplier2 <- qt(0.975, df2)
t_multiplier3 <- qt(0.975, df3)
t_multiplier4 <- qt(0.975, df4)


# Calculate confidence intervals for predictions
preds$fit <- preds$fit  # Fitted values (predictions)
preds$lower <- preds$fit - t_multiplier * preds$se.fit  # Lower bound of CI
preds$upper <- preds$fit + t_multiplier * preds$se.fit  # Upper bound of CI

# Calculate confidence intervals for predictions
preds2$fit <- preds2$fit  # Fitted values (predictions)
preds2$lower <- preds2$fit - t_multiplier2 * preds2$se.fit  # Lower bound of CI
preds2$upper <- preds2$fit + t_multiplier2 * preds2$se.fit  # Upper bound of CI

# Calculate confidence intervals for predictions
preds3$fit <- preds3$fit  # Fitted values (predictions)
preds3$lower <- preds3$fit - t_multiplier3 * preds3$se.fit  # Lower bound of CI
preds3$upper <- preds3$fit + t_multiplier3 * preds3$se.fit  # Upper bound of CI

# Calculate confidence intervals for predictions
preds4$fit <- preds4$fit  # Fitted values (predictions)
preds4$lower <- preds4$fit - t_multiplier4 * preds4$se.fit  # Lower bound of CI
preds4$upper <- preds4$fit + t_multiplier4 * preds4$se.fit  # Upper bound of CI


mean(preds$upper - preds$lower) 
max(preds$upper - preds$lower) 
#Overall, these predictions have very tight CI's (mean 95% CI is 0.72 and max is 1.25)

mean(preds2$upper - preds2$lower) 
max(preds2$upper - preds2$lower) 
#Overall, these predictions have very tight CI's (mean 95% CI is 0.76 and max is 1.32)

mean(preds3$upper - preds3$lower, na.rm = TRUE) 
max(preds3$upper - preds3$lower, na.rm = TRUE) 
#Overall, these predictions have very tight CI's (mean 95% CI is 0.807 and max is 2.12)

mean(preds4$upper - preds4$lower, na.rm = TRUE) 
max(preds4$upper - preds4$lower, na.rm = TRUE) 
#Overall, these predictions have very tight CI's (mean 95% CI is 0.69 and max is 1.29)

temp.dat.preds <- cbind(temp.dat, preds)
head(temp.dat.preds)
temp.dat.preds2 <- cbind(temp.dat_lag, preds2)
temp.dat.preds3 <- cbind(temp.dat_3lag, preds3)
temp.dat.preds4 <- cbind(temp.dat_flexlag, preds4)


RMSE = mean((temp.dat.preds$Temp - temp.dat.preds$fit)^2) %>% sqrt()
RMSE #Root Mean Square Error = 2.01 degrees C

RMSE2 = mean((temp.dat.preds2$Temp - temp.dat.preds2$fit)^2) %>% sqrt()
RMSE2 #Root Mean Square Error = 2.02 degrees C

RMSE3 = mean((temp.dat.preds3$Temp - temp.dat.preds3$fit)^2) %>% sqrt()
RMSE3 #Root Mean Square Error = 1.698 degrees C

RMSE4 = mean((temp.dat.preds4$Temp - temp.dat.preds4$fit)^2) %>% sqrt()
RMSE4 #Root Mean Square Error = 1.59 degrees C


MAE = mean(abs(temp.dat.preds$fit - temp.dat.preds$Temp))
MAE #mean absolute error = 1.61 degrees C

MAE2 = mean(abs(temp.dat.preds2$fit - temp.dat.preds2$Temp))
MAE2 #mean absolute error = 1.61 degrees C

MAE3 = mean(abs(temp.dat.preds3$fit - temp.dat.preds3$Temp))
MAE3 #mean absolute error = 1.29 degrees C

MAE4 = mean(abs(temp.dat.preds4$fit - temp.dat.preds4$Temp))
MAE4 #mean absolute error = 1.22 degrees C



# Create Q-Q plot
residuals <- resid(m4)
residuals2 <- resid(m4.5)
residuals3 <- resid(m6.3)
residuals4 <- resid(m6.flex)


qqnorm(residuals)
qqline(residuals)

qqnorm(residuals2)
qqline(residuals2) 

qqnorm(residuals3)
qqline(residuals3) 

qqnorm(residuals4)
qqline(residuals4) 



ggplot(temp.dat.preds, aes(x = fit, y = Temp))+
  geom_point(alpha =0.4)+
  geom_smooth(linewidth = 1.5, col = "green3")+
  geom_smooth(linewidth = 1, method = "lm")+
  theme_cowplot()


ggplot(temp.dat.preds2, aes(x = fit, y = Temp))+
  geom_point(alpha =0.4)+
  geom_smooth(linewidth = 1.5, col = "green3")+
  geom_smooth(linewidth = 1, method = "lm")+
  theme_cowplot()

ggplot(temp.dat.preds3, aes(x = fit, y = Temp))+
  geom_point(alpha =0.4)+
  geom_smooth(linewidth = 1.5, col = "green3")+
  geom_smooth(linewidth = 1, method = "lm")+
  theme_cowplot()

ggplot(temp.dat.preds4, aes(x = fit, y = Temp))+
  geom_point(alpha =0.4)+
  geom_smooth(linewidth = 1.5, col = "green3")+
  geom_smooth(linewidth = 1, method = "lm")+
  theme_cowplot()



# Model selection table for the supplement (Dec 2026) ---------------------
#Supplement S1, Table S1.2: the 12 candidate models above, for daily mean, max and min water temp, scored by
#  AICc (lowest = best fit for the number of terms)
#  Efron pseudo R2 (1 - SSE/SST, same as rsq_manual above)
#  Leave-one-year-out RMSE (LOYOCV): refit without each summer, then predict that summer. This is the test that matters
#  most for us, because the hindcast predicts summers with no water temp data. (The 10-fold cv.glm above mixes days
#  from the same summer into training and testing, so it is a bit optimistic.)
#The air terms are rebuilt here for mean, max and min air temp from the full air record (one row per calendar day),
#so every model is fit to the same 400 days: lag = the day before, 3-7 day averages need every day in the window,
#and the flexible 7-day average is the longest complete run of days up to 7 (same rule as the hindcast tool).
flex_avg_fast <- function(x, max_window) {
  out <- rep(NA_real_, length(x))
  for (w in 2:max_window) {
    m <- frollmean(x, w)            #NA if any day in the window is missing
    out <- ifelse(is.na(m), out, m) #a longer complete window replaces a shorter one
  }
  out
}

air.full <- fread("Newdata/climate.daily.csv") %>%
  mutate(Date = as.Date(Date)) %>%
  dplyr::select(Date, MEAN_TEMPERATURE, MAX_TEMPERATURE, MIN_TEMPERATURE) %>%
  complete(Date = seq(min(Date), max(Date), by = "1 day")) %>%
  arrange(Date)

#Candidate models, written with generic names: water, air, lag (air the day before), avg3-avg7, flex7
stream_candidates <- c("M3"     = "water ~ air",
                       "M4"     = "water ~ air + DOY",
                       "M4.5"   = "water ~ lag + DOY",
                       "M5"     = "water ~ air + lag + DOY",
                       "M6.3"   = "water ~ air + lag + avg3 + DOY",
                       "M6.4"   = "water ~ air + lag + avg4 + DOY",
                       "M6.5"   = "water ~ air + lag + avg5 + DOY",
                       "M6.6"   = "water ~ air + lag + avg6 + DOY",
                       "M6.7"   = "water ~ air + lag + avg7 + DOY",
                       "M6flex" = "water ~ air + flex7 + DOY",
                       "M6flex + DOY2" = "water ~ air + flex7 + DOY + I(DOY^2)",
                       "M6flex + DOY2 + avg x DOY (final)" = "water ~ air + flex7 + DOY + I(DOY^2) + flex7:DOY")

stream_responses <- list(Mean = c(water = "Temp", air = "MEAN_TEMPERATURE"),
                         Max  = c(water = "Max_Temp", air = "MAX_TEMPERATURE"),
                         Min  = c(water = "Min_Temp", air = "MIN_TEMPERATURE"))

#AICc = AIC with the small-sample correction (same as aictab above)
AICc_value <- function(m) {
  ll <- logLik(m); k <- attr(ll, "df"); n <- nobs(m)
  -2 * as.numeric(ll) + 2 * k + 2 * k * (k + 1) / (n - k - 1)
}

stream_selection <- list()
for (r in names(stream_responses)) {
  x <- air.full[[stream_responses[[r]]["air"]]]
  air.terms <- data.frame(Date = air.full$Date, air = x, lag = dplyr::lag(x),
                          avg3 = frollmean(x, 3), avg4 = frollmean(x, 4), avg5 = frollmean(x, 5),
                          avg6 = frollmean(x, 6), avg7 = frollmean(x, 7), flex7 = flex_avg_fast(x, 7))
  sel.dat <- fread("Newdata/Daily HOBO and climate data.csv") %>%
    mutate(Date = as.Date(Date)) %>%
    filter(between(Date, as.Date(paste0(year(Date), "-06-20")), as.Date(paste0(year(Date), "-09-15")))) %>%
    mutate(water = .data[[stream_responses[[r]]["water"]]], DOY = yday(Date), Year = year(Date)) %>%
    dplyr::select(Date, Year, DOY, water) %>%
    left_join(air.terms, by = "Date") %>%
    drop_na() #same days for every candidate
  for (mod in names(stream_candidates)) {
    m <- glm(as.formula(stream_candidates[[mod]]), data = sel.dat)
    loyo_error <- c()
    for (yr in sort(unique(sel.dat$Year))) {
      m_loyo <- glm(as.formula(stream_candidates[[mod]]), data = filter(sel.dat, Year != yr))
      held_out <- filter(sel.dat, Year == yr)
      loyo_error <- c(loyo_error, held_out$water - predict(m_loyo, newdata = held_out))
    }
    stream_selection[[paste(r, mod)]] <- data.frame(Response = r, Model = mod, Formula = stream_candidates[[mod]], n = nrow(sel.dat),
                                                    K = attr(logLik(m), "df"), AICc = AICc_value(m),
                                                    Efron_R2 = 1 - sum((sel.dat$water - fitted(m))^2) / sum((sel.dat$water - mean(sel.dat$water))^2),
                                                    RMSE_LOYO = sqrt(mean(loyo_error^2)))
  }
}
stream_selection <- bind_rows(stream_selection) %>%
  group_by(Response) %>%
  mutate(Delta_AICc = AICc - min(AICc)) %>%
  ungroup()

stream_selection %>% dplyr::select(Response, Model, n, Delta_AICc, Efron_R2, RMSE_LOYO) %>%
  mutate(across(where(is.numeric), ~ round(.x, 3))) %>% print(n = 40)

#write.csv(stream_selection, "Newdata/Stream model selection.csv", row.names = FALSE)
fwrite(stream_selection, "Newdata/Stream model selection.csv", row.names = FALSE, na = "NA", dateTimeAs = "write.csv")


# Predict back across the whole dataset  ----------------------------------

#temp.dat <- fread("Newdata/Daily HOBO, climate, and discharge data.csv")
temp.dat <- fread("Newdata/Daily HOBO and climate data.csv")


temp.dat <- temp.dat %>%
  filter(between(as.Date(Date), as.Date(paste(year(Date), "-06-20", sep = "")), as.Date(paste(year(Date), "-9-15", sep = ""))))





#temp.dat.full <- fread("Newdata/HOBO and air temp HOURLY full time period.csv")


#names(temp.dat.full)[duplicated(names(temp.dat.full))]
#temp.dat.full <- temp.dat.full[,-c(1)]

#temp.dat.full <- temp.dat.full %>% 
#  mutate(DOY = yday(Date)) %>% 
#  filter(!is.na(TEMP) & !is.na(discharge))

#temp.dat.full <- temp.dat.full %>%
#  filter(between(as.Date(Date), as.Date(paste(year(Date), "-05-01", sep = "")), as.Date(paste(year(Date), "-9-30", sep = ""))))





climate.daily <- fread("Newdata/climate.daily.csv")

climate.daily <- climate.daily %>% 
  rename("TEMP" = MEAN_TEMPERATURE) %>% 
  mutate(Date = as.Date(Date)) %>% 
  mutate(DOY = yday(Date)) %>% 
  #Starts on Jun 14 so the 7-day moving average is complete by Jun 20. The extra days get dropped again before predicting
  filter(between(as.Date(Date), as.Date(paste(year(Date), "-06-14", sep = "")), as.Date(paste(year(Date), "-9-15", sep = "")))) %>% 
  filter(!is.na(TEMP))  #Removed about 400 days out of 32,642 without climate data





#Create the model
if(FALSE) {
  moving_average_flexible <- function(df) {
  moving_avg_values <- sapply(df$Date, function(current_date) {
    # Try moving averages from 7 days down to 3 days
    for (window in 7:2) {
      previous_days <- (current_date - (window - 1)):current_date
      temp_values <- df$TEMP[df$Date %in% previous_days]
      
      # If we have all required values, calculate the moving average
      if (length(temp_values) == window) {
        return(mean(temp_values))
      }
    }
    
    return(NA)  # Return NA if not enough data for even a 3-day moving average
  })
  
  return(moving_avg_values)
  }
}

moving_average_flexible <- function(df) {
  # Ensure correct types and ordering
  df <- df[order(df$Date), ]
  df$Date <- as.Date(df$Date)
  df$TEMP <- as.numeric(df$TEMP)
  
  # Vector to store results
  moving_avg_values <- sapply(seq_len(nrow(df)), function(i) {
    
    current_date <- df$Date[i]
    
    # Try windows from 7 down to 2
    for (window in 7:2) {
      previous_days <- seq(current_date - (window - 1),
                           current_date,
                           by = "1 day")
      
      # Extract temps for those exact days
      temp_values <- df$TEMP[df$Date %in% previous_days]
      
      if (length(temp_values) == window) {
        return(mean(temp_values))
      }
    }
    
    return(NA_real_)
  })
  
  # Attach the column to the original df
  df$TEMP_flexible_avg <- moving_avg_values
  
  return(df)
}



temp.dat$Date <- as.Date(temp.dat$Date)
#The moving average now comes from the full air temperature record (not just the days with stream data),
#so the first days of each deployment get a complete 7-day window instead of a 2-6 day window
TEMP_flexible_avg <- moving_average_flexible(climate.daily %>% dplyr::select(Date, TEMP))



TEMP_flexible_avg <- data.frame(
  Date = TEMP_flexible_avg$Date,
  TEMP_flexible_avg = TEMP_flexible_avg$TEMP_flexible_avg
)



temp.dat_flexlag <- temp.dat %>%
  merge(TEMP_flexible_avg, by = "Date", all.x = TRUE) 
  
#temp.dat_flexlag <- cbind(temp.dat, TEMP_flexible_avg)

# Run the GLM model
#FINAL MODEL (Dec 2026): added the curved day of year term (DOY^2) and the 7-day air temp x DOY interaction,
#which had the lowest AICc and the lowest error when predicting years left out of the model
m6.flex <- glm(Temp ~ TEMP + TEMP_flexible_avg + DOY + I(DOY^2) + TEMP_flexible_avg:DOY, data = temp.dat_flexlag)
summary(m6.flex)
nagelkerke(m6.flex) #0.884
accuracy(list(m6.flex)) #0.791



#Error-adjusted threshold days (Dec 2026) ----------------------------------
#Point-estimate days only count a day if its predicted temp is past the threshold, which undercounts days in the tails
#(the max model's point estimates caught only 3 of the 20 observed days above 16 C in held-out years).
#Error-adjusted days add up each day's chance of being past the threshold, based on the size and shape of the
#model's real errors on years it never saw. The predictions themselves don't change.

#1. Leave-one-year-out: predict each logger year from a model fit to the other years, to get honest errors
temp.dat_flexlag$year <- year(temp.dat_flexlag$Date)
temp.dat_flexlag$loyo_fit <- NA
for (yr in unique(temp.dat_flexlag$year)) {
  m_loyo <- glm(formula(m6.flex), data = filter(temp.dat_flexlag, year != yr))
  temp.dat_flexlag$loyo_fit[temp.dat_flexlag$year == yr] <- predict(m_loyo, newdata = filter(temp.dat_flexlag, year == yr))
}
temp.dat_flexlag$loyo_error <- temp.dat_flexlag$Temp - temp.dat_flexlag$loyo_fit

#2. Errors get bigger on warmer days, so fit a line of error size vs predicted temp.
#x sqrt(pi/2) turns the average error size into a standard deviation (floor of 0.1 C so it can't hit 0 on very cold days)
spread_line <- lm(abs(loyo_error) ~ loyo_fit, data = temp.dat_flexlag)
summary(spread_line)
temp.dat_flexlag$typical_error <- pmax(predict(spread_line, newdata = temp.dat_flexlag) * sqrt(pi/2), 0.1)

#3. Put every error in units of "typical misses". This keeps the real shape of the errors (a long upper tail)
#instead of assuming a bell curve. error_shape(x) = share of errors at or below x typical misses
error_shape <- ecdf(temp.dat_flexlag$loyo_error / temp.dat_flexlag$typical_error)

#Check against the logger data: observed vs point-estimate vs error-adjusted days in the held-out years
#(uses all years' errors, so it is slightly optimistic; the fully held-out version gave 19.6 of 20 days above 16 C for the max model)
temp.dat_flexlag %>% 
  filter(!is.na(loyo_fit)) %>% 
  summarize(observed_above_16 = sum(Temp > 16), 
            point_estimate_above_16 = sum(loyo_fit > 16), 
            error_adjusted_above_16 = sum(1 - error_shape((16 - loyo_fit) / typical_error)),
            observed_8_12 = sum(Temp >= 8 & Temp <= 12), 
            point_estimate_8_12 = sum(loyo_fit >= 8 & loyo_fit <= 12), 
            error_adjusted_8_12 = sum(error_shape((12 - loyo_fit) / typical_error) - error_shape((8 - loyo_fit) / typical_error)))


length(temp.dat$Temp)




#Predict with it
climate.daily$Date <- as.Date(climate.daily$Date)

Climate_TEMP <- climate.daily %>% dplyr::select(Date, TEMP)


TEMP_flexible_avg <- moving_average_flexible(Climate_TEMP)

#Now drop the extra days before Jun 20 that were only needed to fill in the 7-day moving average
TEMP_flexible_avg <- TEMP_flexible_avg %>% 
  filter(between(Date, as.Date(paste(year(Date), "-06-20", sep = "")), as.Date(paste(year(Date), "-9-15", sep = ""))))
climate.daily <- climate.daily %>% 
  filter(between(as.Date(Date), as.Date(paste(year(Date), "-06-20", sep = "")), as.Date(paste(year(Date), "-9-15", sep = ""))))

# Add the new column to the data
Climate_TEMP <- cbind(climate.daily, TEMP_flexible_avg)

#temp.dat_lag2 <- temp.dat_lag2[complete.cases(temp.dat_lag2), ]
#Climate_TEMP <- Climate_TEMP[-c(1:4),]
#Climate_TEMP <- Climate_TEMP[-c(7535),]

#Climate_TEMP <- Climate_TEMP[!is.na(Climate_TEMP$TEMP_flexlag), ]


preds <- data.frame(predict(m6.flex, newdata = Climate_TEMP, se.fit = TRUE))
head(preds)


preds.full <- cbind(climate.daily, preds)
head(preds.full)

preds.full <- preds.full %>% rename(temp.fit = fit)


#Chance each day is past the thresholds (error-adjusted). Uses the prediction before the zero floor, and adds the
#small uncertainty in the fitted line itself (se.fit) to the typical miss
preds.full <- preds.full %>% 
  mutate(typical_error = sqrt(pmax(predict(spread_line, newdata = data.frame(loyo_fit = temp.fit)) * sqrt(pi/2), 0.1)^2 + se.fit^2),
         p_above_16 = 1 - error_shape((16 - temp.fit) / typical_error),
         p_8_12 = error_shape((12 - temp.fit) / typical_error) - error_shape((8 - temp.fit) / typical_error))

#Water can't be colder than 0 C (a prediction below 0 just means the creek is frozen), so set negative predictions to 0. 
#Otherwise values like -4 C pull down the yearly averages and minimums. This runs every time, so new data are handled too
preds.full <- preds.full %>% mutate(temp.fit = ifelse(temp.fit < 0, 0, temp.fit))
#preds.full <- preds.full[,-c(1,2)]
hist(preds.full$temp.fit, breaks = 50)

#Write the predictions
#write.csv(preds.full, "Newdata/Daily full predictions M6.flex.csv")
fwrite(preds.full, "Newdata/Daily full predictions M6.flex.csv", row.names = TRUE, na = "NA", dateTimeAs = "write.csv")


str(preds.full)



p1 <- ggplot(temp.dat_flexlag, aes(x = TEMP, y = Temp)) +
  geom_point(size = 1) +
  geom_smooth() +  
  theme_cowplot()+
  labs(x = "Air Temperature (\u00B0C)", y = "Water Temperature (\u00B0C)")+
  #scale_color_gradient(low = "blue", high = "red") +  # Reversed colors
  theme(legend.position = c(0.07, 0.8))
p1

p2 <- ggplot(temp.dat_flexlag, aes(x = DOY, y = Temp)) +
  geom_point(size = 1) +
  geom_smooth() +  
  theme_cowplot()+
  labs(x = "Day of year", y = "")+
  #scale_color_gradient(low = "blue", high = "red") +  # Reversed colors
  theme(legend.position = c(0.07, 0.8))
p2

p3 <- ggplot(temp.dat_flexlag, aes(x = TEMP_flexible_avg, y = Temp)) +
  geom_point(size = 1) +
  geom_smooth() +  
  theme_cowplot()+
  labs(x = "7 Day Moving Average (\u00B0C)", y = "")+
  #scale_color_gradient(low = "blue", high = "red") +  # Reversed colors
  theme(legend.position = c(0.07, 0.8))
p3

model_predictors <- p1+p3+p2
model_predictors

ggsave(plot = model_predictors, 
       "Figures/model_predictors.jpeg", 
       width = 30, 
       height = 10,
       units = "cm",
       dpi = 300)


# Plot the predictions ----------------------------------------------------



#Read back in
preds.full <- fread("Newdata/Daily full predictions M6.flex.csv") #Goes back to 1929
preds.full <- preds.full[,-c(1,2)]





#Add the missing time periods for plotting
preds.full$Date <-  as.Date(preds.full$Date, format = "%Y-%m-%d")

date_range <- range(preds.full$Date)

min_date <- as.Date(floor_date(date_range[1]))
max_date <- as.Date(ceiling_date(date_range[2]))

Date <- data.frame(Date_Time = seq(as.POSIXct(min_date), as.POSIXct(max_date), by = "hour"))

Date <- Date %>% 
  mutate(Date = format(Date_Time, "%Y-%m-%d"),
         Time = format(Date_Time, "%H:%M"))




preds.full <- preds.full %>% 
  mutate(Date = format(Date, "%Y-%m-%d"))

preds.filtered <- merge(Date, preds.full, by = c("Date"), all = TRUE)
#View(preds.filtered)






#Show the entire time period
preds.unfiltered <- preds.filtered

preds_unfiltered_plot <- ggplot(preds.unfiltered, aes(x = as.Date(Date), y = temp.fit))+
  geom_hline(yintercept = 16, linewidth = 2, col = "red")+
  geom_hline(yintercept = 10, linewidth = 27, col = "blue", alpha = 0.3)+
  geom_hline(yintercept = 8, linewidth = 2, col = "blue")+
  geom_hline(yintercept = 12, linewidth = 2, col = "blue")+
  geom_line()+
  theme_cowplot()+
  scale_y_continuous(breaks = c(-15, -10, -5, 0, 5, 10, 15, 20))+
  scale_x_date(breaks = seq(as.Date("1929-01-01"), as.Date("2025-01-01"), by = "1 year"), 
               date_labels = "%Y", expand = c(0.01, 0.01)) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))+
  labs(x = "Date", y = "Mean Stream Temperature (C)")
preds_unfiltered_plot




ggsave(plot = preds_unfiltered_plot, 
       "Figures/Historically predicted DAILY MEAN stream temps 1929-2024.jpeg", 
       width = 80, 
       height = 15,
       units = "cm",
       dpi = 300)






#Filter the observations down to just the last 75 years 
preds.filtered <- preds.filtered %>% 
  filter(between(Date, as.Date("1949-06-20"), as.Date("2025-01-01"))) 


# Convert "Date" variable to class "Date"
#preds.filtered$Date <-  as.Date(preds.filtered$Date, format = "%Y-%m-%d")

str(preds.filtered)

#preds.filtered$Date <- as.Date(preds.filtered$Date)


preds_plot <- ggplot(preds.filtered, aes(x = as.Date(Date), y = temp.fit))+
  geom_hline(yintercept = 16, linewidth = 2, col = "red")+
  geom_hline(yintercept = 10, linewidth = 30, col = "blue", alpha = 0.3)+
  geom_hline(yintercept = 8, linewidth = 2, col = "blue")+
  geom_hline(yintercept = 12, linewidth = 2, col = "blue")+
  geom_line()+
  theme_cowplot()+
  scale_y_continuous(breaks = c(-15, -10, -5, 0, 5, 10, 15, 20))+
  scale_x_date(breaks = seq(as.Date("1949-01-01"), as.Date("2025-01-01"), by = "1 year"), 
               date_labels = "%Y", expand = c(0.01, 0.01)) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))+
  labs(x = "Year", y = "Mean Daily Stream Temperature (C)")
preds_plot




ggsave(plot = preds_plot, 
       "Figures/Historically predicted DAILY MEAN stream temps 1949-2024.jpeg", 
       width = 70, 
       height = 15,
       units = "cm",
       dpi = 300)



# Boxplots instead of line plot
preds_boxplot <- ggplot(preds.filtered, aes(x = as.Date(Date), y = temp.fit, group = as.Date(LOCAL_YEAR))) +
  geom_hline(yintercept = 16, linewidth = 2, col = "red") +
  geom_hline(yintercept = 10, linewidth = 30, col = "blue", alpha = 0.3) +
  geom_hline(yintercept = 8, linewidth = 2, col = "blue") +
  geom_hline(yintercept = 12, linewidth = 2, col = "blue") +
  #geom_smooth(aes(x = as.Date(Date), y = temp.fit, group = as.Date(LOCAL_YEAR)), 
  #            method = "lm", se = F, lwd = 1, col = "black") +
  #geom_violin(fill = "#FFA500", width = 20, alpha = 0.4) +  
  geom_boxplot(fill = "#FFA500", alpha = 0.8) +  
  #geom_density_ridges(fill = "#FFA500", alpha = 0.4, scale = 2, rel_min_height = 0.01) +
  theme_cowplot() +
  scale_y_continuous(breaks = c(-15, -10, -5, 0, 5, 10, 15, 20)) +
  scale_x_date(breaks = seq(as.Date("1949-01-01"), as.Date("2025-01-01"), by = "1 year"), 
               date_labels = "%Y", expand = c(0.01, 0.01)) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(x = "Year", y = "Mean Daily Stream Temperature (C)")
preds_boxplot



ggsave(plot = preds_boxplot, 
       "Figures/Historically predicted DAILY MEAN stream temps 1949-2024 BOXPLOT.jpeg", 
       width = 70, 
       height = 15,
       units = "cm",
       dpi = 300)



library(ggridges)

#Cant get it to plot violin plots or density histograms.... 
preds_density <- ggplot(preds.filtered, aes(x = temp.fit, y = factor(as.Date(Date)), group = as.Date(Date))) +
  geom_hline(yintercept = 16, linewidth = 2, col = "red") +
  geom_hline(yintercept = 10, linewidth = 30, col = "blue", alpha = 0.3) +
  geom_hline(yintercept = 8, linewidth = 2, col = "blue") +
  geom_hline(yintercept = 12, linewidth = 2, col = "blue") +
  geom_density_ridges(fill = "#FFA500", alpha = 0.4, scale = 2, rel_min_height = 0.01) +
  theme_cowplot() +
  scale_y_discrete() + # Using discrete scale for the Date factor on y-axis
  scale_x_continuous(breaks = c(-15, -10, -5, 0, 5, 10, 15, 20)) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(x = "Mean Stream Temperature (C)", y = "Date")

preds_density



















#Filter the observations down to just the last 20 years 
preds.filtered2 <- preds.filtered %>% 
  filter(between(Date, as.Date("2003-06-20"), as.Date("2025-01-01"))) 


preds_plot2 <- ggplot(preds.filtered2, aes(x = as.Date(Date), y = temp.fit))+
  geom_hline(yintercept = 16, linewidth = 2, col = "red")+
  geom_hline(yintercept = 10, linewidth = 36, col = "blue", alpha = 0.3)+
  geom_hline(yintercept = 8, linewidth = 2, col = "blue")+
  geom_hline(yintercept = 12, linewidth = 2, col = "blue")+
  geom_line()+
  theme_cowplot()+
  scale_y_continuous(breaks = c(-15, -10, -5, 0, 5, 10, 15, 20))+
  scale_x_date(breaks = seq(as.Date("1973-01-01"), as.Date("2025-01-01"), by = "1 year"), 
               date_labels = "%Y", expand = c(0.01, 0.01)) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))+
  labs(x = "Date", y = "Mean Stream Temperature (C)")
preds_plot2




ggsave(plot = preds_plot2, 
       "Figures/Historically predicted DAILY MEAN stream temps 2003-2024.jpeg", 
       width = 60, 
       height = 15,
       units = "cm",
       dpi = 300)





#Filter the observations down to just the last 20 years 
preds.filtered3 <- preds.filtered %>% 
  filter(between(Date, as.Date("2013-06-20"), as.Date("2025-01-01"))) 


preds_plot3 <- ggplot(preds.filtered3, aes(x = as.Date(Date), y = temp.fit))+
  geom_hline(yintercept = 16, linewidth = 2, col = "red")+
  geom_hline(yintercept = 10, linewidth = 36, col = "blue", alpha = 0.3)+
  geom_hline(yintercept = 8, linewidth = 2, col = "blue")+
  geom_hline(yintercept = 12, linewidth = 2, col = "blue")+
  geom_line()+
  theme_cowplot()+
  scale_y_continuous(breaks = c(-15, -10, -5, 0, 5, 10, 15, 20))+
  #scale_x_date(breaks = seq(as.Date("1973-01-01"), as.Date("2025-01-01"), by = "3 months"), 
  #             date_labels = "%Y-%m") +
  scale_x_date(breaks = "3 months", date_labels = "%Y-%B") +  # Set breaks to one month and format the labels as YYYY-MonthName
  theme(axis.text.x = element_text(angle = 45, hjust = 1))+
  labs(x = "Date", y = "Mean Stream Temperature (C)")
preds_plot3




ggsave(plot = preds_plot3, 
       "Figures/Historically predicted DAILY MEAN stream temps 2013-2024.jpeg", 
       width = 60, 
       height = 15,
       units = "cm",
       dpi = 300)



















# Repeat the prediction process with daily MAX temperatures --------------------


#temp.dat <- fread("Newdata/Daily HOBO, climate, and discharge data.csv")
temp.dat <- fread("Newdata/Daily HOBO and climate data.csv")



temp.dat <- temp.dat %>%
  filter(between(as.Date(Date), as.Date(paste(year(Date), "-06-20", sep = "")), as.Date(paste(year(Date), "-9-15", sep = ""))))







climate.daily <- fread("Newdata/climate.daily.csv")


climate.daily <- climate.daily %>% 
  #rename("TEMP" = MAX_TEMPERATURE) %>% 
  mutate(Date = as.Date(Date)) %>% 
  mutate(DOY = yday(Date)) %>% 
  #Starts on Jun 14 so the 7-day moving average is complete by Jun 20. The extra days get dropped again before predicting
  filter(between(as.Date(Date), as.Date(paste(year(Date), "-06-14", sep = "")), as.Date(paste(year(Date), "-9-15", sep = "")))) %>% 
  filter(!is.na(MAX_TEMPERATURE))  #Removed about 400 days out of 32,642 without climate data





#Create the model
if(FALSE) { 
  moving_average_flexible <- function(df) {
  moving_avg_values <- sapply(df$Date, function(current_date) {
    # Try moving averages from 7 days down to 3 days
    for (window in 7:2) {
      previous_days <- (current_date - (window - 1)):current_date
      temp_values <- df$MAX_TEMPERATURE[df$Date %in% previous_days]
      
      # If we have all required values, calculate the moving average
      if (length(temp_values) == window) {
        return(mean(temp_values))
      }
    }
    
    return(NA)  # Return NA if not enough data for even a 3-day moving average
  })
  
  return(moving_avg_values)
  }
}



moving_average_flexible <- function(df) {
  # Ensure correct types and ordering
  df <- df[order(df$Date), ]
  df$Date <- as.Date(df$Date)
  df$TEMP <- as.numeric(df$TEMP)
  
  # Vector to store results
  moving_avg_values <- sapply(seq_len(nrow(df)), function(i) {
    
    current_date <- df$Date[i]
    
    # Try windows from 7 down to 2
    for (window in 7:2) {
      previous_days <- seq(current_date - (window - 1),
                           current_date,
                           by = "1 day")
      
      # Extract temps for those exact days
      temp_values <- df$TEMP[df$Date %in% previous_days]
      
      if (length(temp_values) == window) {
        return(mean(temp_values))
      }
    }
    
    return(NA_real_)
  })
  
  # Attach the column to the original df
  df$TEMP_flexible_avg <- moving_avg_values
  
  return(df)
}



temp.dat$Date <- as.Date(temp.dat$Date)
#FIX (Nov 2026): the moving average was previously built from MEAN air temp (TEMP) here,
#but the hindcast below builds it from MAX air temp. Use MAX air temp in both places.
#The moving average now comes from the full air temperature record (not just the days with stream data),
#so the first days of each deployment get a complete 7-day window instead of a 2-6 day window
TEMP_flexible_avg <- moving_average_flexible(climate.daily %>% dplyr::select(Date, TEMP = MAX_TEMPERATURE))



TEMP_flexible_avg <- data.frame(
  Date = TEMP_flexible_avg$Date,
  TEMP_flexible_avg = TEMP_flexible_avg$TEMP_flexible_avg
)



temp.dat_flexlag <- temp.dat %>%
  merge(TEMP_flexible_avg, by = "Date", all.x = TRUE) 



#temp.dat$Date <- as.Date(temp.dat$Date) 
#TEMP_flexible_avg <- moving_average_flexible(temp.dat)

#temp.dat_flexlag <- cbind(temp.dat, TEMP_flexible_avg)

# Run the GLM model
#FINAL MODEL (Dec 2026): added the curved day of year term (DOY^2) and the 7-day air temp x DOY interaction,
#which had the lowest AICc and the lowest error when predicting years left out of the model
m6.flex <- glm(Max_Temp ~ MAX_TEMPERATURE + TEMP_flexible_avg + DOY + I(DOY^2) + TEMP_flexible_avg:DOY, data = temp.dat_flexlag)
summary(m6.flex)
nagelkerke(m6.flex) #0.851
accuracy(list(m6.flex)) #0.732



#Error-adjusted threshold days (Dec 2026) ----------------------------------
#Point-estimate days only count a day if its predicted temp is past the threshold, which undercounts days in the tails
#(the max model's point estimates caught only 3 of the 20 observed days above 16 C in held-out years).
#Error-adjusted days add up each day's chance of being past the threshold, based on the size and shape of the
#model's real errors on years it never saw. The predictions themselves don't change.

#1. Leave-one-year-out: predict each logger year from a model fit to the other years, to get honest errors
temp.dat_flexlag$year <- year(temp.dat_flexlag$Date)
temp.dat_flexlag$loyo_fit <- NA
for (yr in unique(temp.dat_flexlag$year)) {
  m_loyo <- glm(formula(m6.flex), data = filter(temp.dat_flexlag, year != yr))
  temp.dat_flexlag$loyo_fit[temp.dat_flexlag$year == yr] <- predict(m_loyo, newdata = filter(temp.dat_flexlag, year == yr))
}
temp.dat_flexlag$loyo_error <- temp.dat_flexlag$Max_Temp - temp.dat_flexlag$loyo_fit

#2. Errors get bigger on warmer days, so fit a line of error size vs predicted temp.
#x sqrt(pi/2) turns the average error size into a standard deviation (floor of 0.1 C so it can't hit 0 on very cold days)
spread_line <- lm(abs(loyo_error) ~ loyo_fit, data = temp.dat_flexlag)
summary(spread_line)
temp.dat_flexlag$typical_error <- pmax(predict(spread_line, newdata = temp.dat_flexlag) * sqrt(pi/2), 0.1)

#3. Put every error in units of "typical misses". This keeps the real shape of the errors (a long upper tail)
#instead of assuming a bell curve. error_shape(x) = share of errors at or below x typical misses
error_shape <- ecdf(temp.dat_flexlag$loyo_error / temp.dat_flexlag$typical_error)

#Check against the logger data: observed vs point-estimate vs error-adjusted days in the held-out years
#(uses all years' errors, so it is slightly optimistic; the fully held-out version gave 19.6 of 20 days above 16 C for the max model)
temp.dat_flexlag %>% 
  filter(!is.na(loyo_fit)) %>% 
  summarize(observed_above_16 = sum(Max_Temp > 16), 
            point_estimate_above_16 = sum(loyo_fit > 16), 
            error_adjusted_above_16 = sum(1 - error_shape((16 - loyo_fit) / typical_error)))




#Predict with it
climate.daily$Date <- as.Date(climate.daily$Date)

Climate_TEMP <- climate.daily %>% 
  dplyr::select(Date, MAX_TEMPERATURE) %>% 
  dplyr::rename(TEMP = MAX_TEMPERATURE)



TEMP_flexible_avg <- moving_average_flexible(Climate_TEMP)

#Now drop the extra days before Jun 20 that were only needed to fill in the 7-day moving average
TEMP_flexible_avg <- TEMP_flexible_avg %>% 
  filter(between(Date, as.Date(paste(year(Date), "-06-20", sep = "")), as.Date(paste(year(Date), "-9-15", sep = ""))))
climate.daily <- climate.daily %>% 
  filter(between(as.Date(Date), as.Date(paste(year(Date), "-06-20", sep = "")), as.Date(paste(year(Date), "-9-15", sep = ""))))

# Add the new column to the data
Climate_TEMP <- cbind(climate.daily, TEMP_flexible_avg)
Climate_TEMP$TEMP_flexible_avg <- as.numeric(Climate_TEMP$TEMP_flexible_avg)






preds <- data.frame(predict(m6.flex, newdata = Climate_TEMP, se.fit = TRUE))
head(preds)


preds.full <- cbind(climate.daily, preds)
head(preds.full)


preds.full$Date <- as.Date(preds.full$Date)
preds.full <- preds.full %>% rename(temp.fit = fit)


#Chance each day is past the thresholds (error-adjusted). Uses the prediction before the zero floor, and adds the
#small uncertainty in the fitted line itself (se.fit) to the typical miss
preds.full <- preds.full %>% 
  mutate(typical_error = sqrt(pmax(predict(spread_line, newdata = data.frame(loyo_fit = temp.fit)) * sqrt(pi/2), 0.1)^2 + se.fit^2),
         p_above_16 = 1 - error_shape((16 - temp.fit) / typical_error))

#Water can't be colder than 0 C (a prediction below 0 just means the creek is frozen), so set negative predictions to 0. 
#Otherwise values like -4 C pull down the yearly averages and minimums. This runs every time, so new data are handled too
preds.full <- preds.full %>% mutate(temp.fit = ifelse(temp.fit < 0, 0, temp.fit))
#preds.full <- preds.full[,-c(1,2)]


#Write the predictions
#write.csv(preds.full, "Newdata/Daily MAX Temp full predictions M6.flex.csv")
fwrite(preds.full, "Newdata/Daily MAX Temp full predictions M6.flex.csv", row.names = TRUE, na = "NA", dateTimeAs = "write.csv")



#Add the missing time periods for plotting
preds.full$Date <-  as.Date(preds.full$Date, format = "%Y-%m-%d")

date_range <- range(preds.full$Date)

min_date <- as.Date(floor_date(date_range[1]))
max_date <- as.Date(ceiling_date(date_range[2]))

Date <- data.frame(Date_Time = seq(as.POSIXct(min_date), as.POSIXct(max_date), by = "hour"))

Date <- Date %>% 
  mutate(Date = format(Date_Time, "%Y-%m-%d"),
         Time = format(Date_Time, "%H:%M"))


preds.full <- preds.full %>% 
  mutate(Date = format(Date, "%Y-%m-%d"))



preds.filtered <- merge(Date, preds.full, by = c("Date"), all = TRUE)
#View(preds.filtered)





preds.unfiltered <- preds.filtered

preds_unfiltered_plot <- ggplot(preds.unfiltered, aes(x = as.Date(Date), y = temp.fit))+
  geom_line()+
  geom_hline(yintercept = 16, linewidth = 2, col = "red")+
  geom_hline(yintercept = 10, linewidth = 27, col = "blue", alpha = 0.3)+
  geom_hline(yintercept = 8, linewidth = 2, col = "blue")+
  geom_hline(yintercept = 12, linewidth = 2, col = "blue")+
  theme_cowplot()+
  scale_y_continuous(breaks = c(-15, -10, -5, 0, 5, 10, 15, 20))+
  scale_x_date(breaks = seq(as.Date("1929-01-01"), as.Date("2024-01-01"), by = "1 year"), 
               date_labels = "%Y", expand = c(0.01, 0.01)) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))+
  labs(x = "Date", y = "Max Stream Temperature (C)")
preds_unfiltered_plot




ggsave(plot = preds_unfiltered_plot, 
       "Figures/Historically predicted DAILY MAX stream temps 1929-2024.jpeg", 
       width = 80, 
       height = 15,
       units = "cm",
       dpi = 300)










#Filter the observations down to just the last 50 years 
preds.filtered <- preds.filtered %>% 
  filter(between(Date, as.Date("1949-06-15"), as.Date("2025-09-15"))) 


# Convert "Date" variable to class "Date"
#preds.filtered$Date <-  as.Date(preds.filtered$Date, format = "%Y-%m-%d")

str(preds.filtered)

#preds.filtered$Date <- as.Date(preds.filtered$Date)


preds_plot <- ggplot(preds.filtered, aes(x = as.Date(Date), y = temp.fit))+
  geom_line()+
  geom_hline(yintercept = 16, linewidth = 2, col = "red")+
  geom_hline(yintercept = 10, linewidth = 25, col = "blue", alpha = 0.3)+
  geom_hline(yintercept = 8, linewidth = 2, col = "blue")+
  geom_hline(yintercept = 12, linewidth = 2, col = "blue")+
  theme_cowplot()+
  scale_y_continuous(breaks = c(-15, -10, -5, 0, 5, 10, 15, 20, 25))+
  scale_x_date(breaks = seq(as.Date("1949-01-01"), as.Date("2025-01-01"), by = "1 year"), 
               date_labels = "%Y", expand = c(0.01, 0.01)) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))+
  labs(x = "Year", y = "Max Daily Stream Temperature (C)")
preds_plot




ggsave(plot = preds_plot, 
       "Figures/Historically predicted DAILY MAX stream temps 1949-2024.jpeg", 
       width = 70, 
       height = 15,
       units = "cm",
       dpi = 300)







# Boxplots instead of line plot
preds_boxplot <- ggplot(preds.filtered, aes(x = as.Date(Date), y = temp.fit, group = as.Date(LOCAL_YEAR))) +
  geom_hline(yintercept = 16, linewidth = 2, col = "red") +
  geom_hline(yintercept = 10, linewidth = 30, col = "blue", alpha = 0.3) +
  geom_hline(yintercept = 8, linewidth = 2, col = "blue") +
  geom_hline(yintercept = 12, linewidth = 2, col = "blue") +
  #geom_violin(fill = "#FFA500", width = 20, alpha = 0.4) +  
  geom_boxplot(fill = "red3", alpha = 0.8) +  
  #geom_density_ridges(fill = "#FFA500", alpha = 0.4, scale = 2, rel_min_height = 0.01) +
  theme_cowplot() +
  scale_y_continuous(breaks = c(-15, -10, -5, 0, 5, 10, 15, 20)) +
  scale_x_date(breaks = seq(as.Date("1949-01-01"), as.Date("2025-01-01"), by = "1 year"), 
               date_labels = "%Y", expand = c(0.01, 0.01)) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(x = "Year", y = "Max Daily Stream Temperature (C)")
preds_boxplot



ggsave(plot = preds_boxplot, 
       "Figures/Historically predicted DAILY MAX stream temps 1949-2024 BOXPLOT.jpeg", 
       width = 70, 
       height = 15,
       units = "cm",
       dpi = 300)
















#Filter the observations down to just the last 20 years 
preds.filtered2 <- preds.filtered %>% 
  filter(between(Date, as.Date("2003-06-20"), as.Date("2025-01-01"))) 


preds_plot2 <- ggplot(preds.filtered2, aes(x = as.Date(Date), y = temp.fit))+
  geom_line()+
  geom_hline(yintercept = 16, linewidth = 2, col = "red")+
  geom_hline(yintercept = 10, linewidth = 30, col = "blue", alpha = 0.3)+
  geom_hline(yintercept = 8, linewidth = 2, col = "blue")+
  geom_hline(yintercept = 12, linewidth = 2, col = "blue")+
  theme_cowplot()+
  scale_y_continuous(breaks = c(-15, -10, -5, 0, 5, 10, 15, 20))+
  scale_x_date(breaks = seq(as.Date("1973-01-01"), as.Date("2025-01-01"), by = "1 year"), 
               date_labels = "%Y", expand = c(0.01, 0.01)) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))+
  labs(x = "Date", y = "Max Stream Temperature (C)")
preds_plot2




ggsave(plot = preds_plot2, 
       "Figures/Historically predicted DAILY MAX stream temps 2003-2024.jpeg", 
       width = 60, 
       height = 15,
       units = "cm",
       dpi = 300)





#Filter the observations down to just the last 20 years 
preds.filtered3 <- preds.filtered %>% 
  filter(between(Date, as.Date("2013-06-20"), as.Date("2025-01-01"))) 


preds_plot3 <- ggplot(preds.filtered3, aes(x = as.Date(Date), y = temp.fit))+
  geom_line()+
  geom_hline(yintercept = 16, linewidth = 2, col = "red")+
  geom_hline(yintercept = 10, linewidth = 15, col = "blue", alpha = 0.3)+
  geom_hline(yintercept = 8, linewidth = 2, col = "blue")+
  geom_hline(yintercept = 12, linewidth = 2, col = "blue")+
  theme_cowplot()+
  scale_y_continuous(breaks = c(-15, -10, -5, 0, 5, 10, 15, 20))+
  #scale_x_date(breaks = seq(as.Date("1973-01-01"), as.Date("2023-01-01"), by = "3 months"), 
  #             date_labels = "%Y-%m") +
  scale_x_date(breaks = "3 months", date_labels = "%Y-%B") +  # Set breaks to one month and format the labels as YYYY-MonthName
  theme(axis.text.x = element_text(angle = 45, hjust = 1))+
  labs(x = "Date", y = "Max Stream Temperature (C)")
preds_plot3




#ggsave(plot = preds_plot3, 
#       "Figures/Historically predicted DAILY MAX stream temps 2013-2023.jpeg", 
#       width = 60, 
#       height = 15,
#       units = "cm",
#       dpi = 300)

















# Repeat the prediction process with daily MIN temperatures --------------------


#temp.dat <- fread("Newdata/Daily HOBO, climate, and discharge data.csv")
temp.dat <- fread("Newdata/Daily HOBO and climate data.csv")



temp.dat <- temp.dat %>%
  filter(between(as.Date(Date), as.Date(paste(year(Date), "-06-20", sep = "")), as.Date(paste(year(Date), "-9-15", sep = ""))))







climate.daily <- fread("Newdata/climate.daily.csv")


climate.daily <- climate.daily %>% 
  #rename("TEMP" = MAX_TEMPERATURE) %>% 
  mutate(Date = as.Date(Date)) %>% 
  mutate(DOY = yday(Date)) %>% 
  #Starts on Jun 14 so the 7-day moving average is complete by Jun 20. The extra days get dropped again before predicting
  filter(between(as.Date(Date), as.Date(paste(year(Date), "-06-14", sep = "")), as.Date(paste(year(Date), "-9-15", sep = "")))) %>% 
  filter(!is.na(MIN_TEMPERATURE))  #Removed about 400 days out of 32,642 without climate data





#Create the model
if(FALSE) {
  moving_average_flexible <- function(df) {
  moving_avg_values <- sapply(df$Date, function(current_date) {
    # Try moving averages from 7 days down to 3 days
    for (window in 7:2) {
      previous_days <- (current_date - (window - 1)):current_date
      temp_values <- df$MIN_TEMPERATURE[df$Date %in% previous_days]
      
      # If we have all required values, calculate the moving average
      if (length(temp_values) == window) {
        return(mean(temp_values))
      }
    }
    
    return(NA)  # Return NA if not enough data for even a 3-day moving average
  })
  
  return(moving_avg_values)
  }
}


moving_average_flexible <- function(df) {
  # Ensure correct types and ordering
  df <- df[order(df$Date), ]
  df$Date <- as.Date(df$Date)
  df$TEMP <- as.numeric(df$TEMP)
  
  # Vector to store results
  moving_avg_values <- sapply(seq_len(nrow(df)), function(i) {
    
    current_date <- df$Date[i]
    
    # Try windows from 7 down to 2
    for (window in 7:2) {
      previous_days <- seq(current_date - (window - 1),
                           current_date,
                           by = "1 day")
      
      # Extract temps for those exact days
      temp_values <- df$TEMP[df$Date %in% previous_days]
      
      if (length(temp_values) == window) {
        return(mean(temp_values))
      }
    }
    
    return(NA_real_)
  })
  
  # Attach the column to the original df
  df$TEMP_flexible_avg <- moving_avg_values
  
  return(df)
}



temp.dat$Date <- as.Date(temp.dat$Date)
#FIX (Nov 2026): the moving average was previously built from MEAN air temp (TEMP) here,
#but the hindcast below builds it from MIN air temp. Use MIN air temp in both places.
#The moving average now comes from the full air temperature record (not just the days with stream data),
#so the first days of each deployment get a complete 7-day window instead of a 2-6 day window
TEMP_flexible_avg <- moving_average_flexible(climate.daily %>% dplyr::select(Date, TEMP = MIN_TEMPERATURE))



TEMP_flexible_avg <- data.frame(
  Date = TEMP_flexible_avg$Date,
  TEMP_flexible_avg = TEMP_flexible_avg$TEMP_flexible_avg
)



temp.dat_flexlag <- temp.dat %>%
  merge(TEMP_flexible_avg, by = "Date", all.x = TRUE) 





#temp.dat$Date <- as.Date(temp.dat$Date) 
#TEMP_flexible_avg <- moving_average_flexible(temp.dat)

#temp.dat_flexlag <- cbind(temp.dat, TEMP_flexible_avg)

# Run the GLM model
#FINAL MODEL (Dec 2026): added the curved day of year term (DOY^2) and the 7-day air temp x DOY interaction,
#which had the lowest AICc and the lowest error when predicting years left out of the model
m6.flex <- glm(Min_Temp ~ MIN_TEMPERATURE + TEMP_flexible_avg + DOY + I(DOY^2) + TEMP_flexible_avg:DOY, data = temp.dat_flexlag)
summary(m6.flex)
nagelkerke(m6.flex) #0.883
accuracy(list(m6.flex)) #0.789



#Error-adjusted threshold days (Dec 2026) ----------------------------------
#Point-estimate days only count a day if its predicted temp is past the threshold, which undercounts days in the tails
#(the max model's point estimates caught only 3 of the 20 observed days above 16 C in held-out years).
#Error-adjusted days add up each day's chance of being past the threshold, based on the size and shape of the
#model's real errors on years it never saw. The predictions themselves don't change.

#1. Leave-one-year-out: predict each logger year from a model fit to the other years, to get honest errors
temp.dat_flexlag$year <- year(temp.dat_flexlag$Date)
temp.dat_flexlag$loyo_fit <- NA
for (yr in unique(temp.dat_flexlag$year)) {
  m_loyo <- glm(formula(m6.flex), data = filter(temp.dat_flexlag, year != yr))
  temp.dat_flexlag$loyo_fit[temp.dat_flexlag$year == yr] <- predict(m_loyo, newdata = filter(temp.dat_flexlag, year == yr))
}
temp.dat_flexlag$loyo_error <- temp.dat_flexlag$Min_Temp - temp.dat_flexlag$loyo_fit

#2. Errors get bigger on warmer days, so fit a line of error size vs predicted temp.
#x sqrt(pi/2) turns the average error size into a standard deviation (floor of 0.1 C so it can't hit 0 on very cold days)
spread_line <- lm(abs(loyo_error) ~ loyo_fit, data = temp.dat_flexlag)
summary(spread_line)
temp.dat_flexlag$typical_error <- pmax(predict(spread_line, newdata = temp.dat_flexlag) * sqrt(pi/2), 0.1)

#3. Put every error in units of "typical misses". This keeps the real shape of the errors (a long upper tail)
#instead of assuming a bell curve. error_shape(x) = share of errors at or below x typical misses
error_shape <- ecdf(temp.dat_flexlag$loyo_error / temp.dat_flexlag$typical_error)

#Check against the logger data: observed vs point-estimate vs error-adjusted days in the held-out years
#(uses all years' errors, so it is slightly optimistic; the fully held-out version gave 19.6 of 20 days above 16 C for the max model)
temp.dat_flexlag %>% 
  filter(!is.na(loyo_fit)) %>% 
  summarize(observed_below_8 = sum(Min_Temp < 8), 
            point_estimate_below_8 = sum(loyo_fit < 8), 
            error_adjusted_below_8 = sum(error_shape((8 - loyo_fit) / typical_error)))




#Predict with it
climate.daily$Date <- as.Date(climate.daily$Date)

Climate_TEMP <- climate.daily %>% 
  dplyr::select(Date, MIN_TEMPERATURE)  %>% 
  dplyr::rename(TEMP = MIN_TEMPERATURE)


TEMP_flexible_avg <- moving_average_flexible(Climate_TEMP)

#Now drop the extra days before Jun 20 that were only needed to fill in the 7-day moving average
TEMP_flexible_avg <- TEMP_flexible_avg %>% 
  filter(between(Date, as.Date(paste(year(Date), "-06-20", sep = "")), as.Date(paste(year(Date), "-9-15", sep = ""))))
climate.daily <- climate.daily %>% 
  filter(between(as.Date(Date), as.Date(paste(year(Date), "-06-20", sep = "")), as.Date(paste(year(Date), "-9-15", sep = ""))))

# Add the new column to the data
Climate_TEMP <- cbind(climate.daily, TEMP_flexible_avg)
Climate_TEMP$TEMP_flexible_avg <- as.numeric(Climate_TEMP$TEMP_flexible_avg)






preds <- data.frame(predict(m6.flex, newdata = Climate_TEMP, se.fit = TRUE))
head(preds)


preds.full <- cbind(climate.daily, preds)
head(preds.full)


preds.full$Date <- as.Date(preds.full$Date)
preds.full <- preds.full %>% rename(temp.fit = fit)


#Chance each day is past the thresholds (error-adjusted). Uses the prediction before the zero floor, and adds the
#small uncertainty in the fitted line itself (se.fit) to the typical miss
preds.full <- preds.full %>% 
  mutate(typical_error = sqrt(pmax(predict(spread_line, newdata = data.frame(loyo_fit = temp.fit)) * sqrt(pi/2), 0.1)^2 + se.fit^2),
         p_below_8 = error_shape((8 - temp.fit) / typical_error))

#Water can't be colder than 0 C (a prediction below 0 just means the creek is frozen), so set negative predictions to 0. 
#Otherwise values like -4 C pull down the yearly averages and minimums. This runs every time, so new data are handled too
preds.full <- preds.full %>% mutate(temp.fit = ifelse(temp.fit < 0, 0, temp.fit))
#preds.full <- preds.full[,-c(1,2)]

#Write the predictions
#write.csv(preds.full, "Newdata/Daily MIN Temp full predictions M6.flex.csv")
fwrite(preds.full, "Newdata/Daily MIN Temp full predictions M6.flex.csv", row.names = TRUE, na = "NA", dateTimeAs = "write.csv")



#Add the missing time periods for plotting
preds.full$Date <-  as.Date(preds.full$Date, format = "%Y-%m-%d")

date_range <- range(preds.full$Date)

min_date <- as.Date(floor_date(date_range[1]))
max_date <- as.Date(ceiling_date(date_range[2]))

Date <- data.frame(Date_Time = seq(as.POSIXct(min_date), as.POSIXct(max_date), by = "hour"))

Date <- Date %>% 
  mutate(Date = format(Date_Time, "%Y-%m-%d"),
         Time = format(Date_Time, "%H:%M"))




preds.full <- preds.full %>% 
  mutate(Date = format(Date, "%Y-%m-%d"))

preds.filtered <- merge(Date, preds.full, by = c("Date"), all = TRUE)
#View(preds.filtered)




preds.unfiltered <- preds.filtered

preds_unfiltered_plot <- ggplot(preds.unfiltered, aes(x = as.Date(Date), y = temp.fit))+
  geom_line()+
  geom_hline(yintercept = 16, linewidth = 2, col = "red")+
  geom_hline(yintercept = 10, linewidth = 27, col = "blue", alpha = 0.3)+
  geom_hline(yintercept = 8, linewidth = 2, col = "blue")+
  geom_hline(yintercept = 12, linewidth = 2, col = "blue")+
  theme_cowplot()+
  scale_y_continuous(breaks = c(-15, -10, -5, 0, 5, 10, 15, 20))+
  scale_x_date(breaks = seq(as.Date("1929-01-01"), as.Date("2025-01-01"), by = "1 year"), 
               date_labels = "%Y", expand = c(0, 0)) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))+
  labs(x = "Date", y = "Min Stream Temperature (C)")
preds_unfiltered_plot




#ggsave(plot = preds_unfiltered_plot, 
#       "Figures/Historically predicted DAILY MIN stream temps 1929-2024.jpeg", 
#       width = 80, 
#       height = 15,
#       units = "cm",
#       dpi = 300)










#Filter the observations down to just the last 50 years 
preds.filtered <- preds.filtered %>% 
  filter(between(Date, as.Date("1973-05-01"), as.Date("2023-09-30"))) 


# Convert "Date" variable to class "Date"
#preds.filtered$Date <-  as.Date(preds.filtered$Date, format = "%Y-%m-%d")

str(preds.filtered)

#preds.filtered$Date <- as.Date(preds.filtered$Date)


preds_plot <- ggplot(preds.filtered, aes(x = as.Date(Date), y = temp.fit))+
  geom_line()+
  geom_hline(yintercept = 16, linewidth = 2, col = "red")+
  geom_hline(yintercept = 10, linewidth = 15, col = "blue", alpha = 0.3)+
  geom_hline(yintercept = 8, linewidth = 2, col = "blue")+
  geom_hline(yintercept = 12, linewidth = 2, col = "blue")+
  theme_cowplot()+
  scale_y_continuous(breaks = c(-15, -10, -5, 0, 5, 10, 15, 20))+
  scale_x_date(breaks = seq(as.Date("1973-01-01"), as.Date("2023-01-01"), by = "1 year"), 
               date_labels = "%Y", expand = c(0, 0)) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))+
  labs(x = "Date", y = "Stream Temperature (C)")
preds_plot




#ggsave(plot = preds_plot, 
#       "Figures/Historically predicted DAILY MIN stream temps 1973-2023.jpeg", 
#       width = 60, 
#       height = 15,
#       units = "cm",
#       dpi = 300)






#Filter the observations down to just the last 20 years 
preds.filtered2 <- preds.filtered %>% 
  filter(between(Date, as.Date("2003-05-01"), as.Date("2023-09-30"))) 


preds_plot2 <- ggplot(preds.filtered2, aes(x = as.Date(Date), y = temp.fit))+
  geom_line()+
  geom_hline(yintercept = 16, linewidth = 2, col = "red")+
  geom_hline(yintercept = 10, linewidth = 17, col = "blue", alpha = 0.3)+
  geom_hline(yintercept = 8, linewidth = 2, col = "blue")+
  geom_hline(yintercept = 12, linewidth = 2, col = "blue")+
  theme_cowplot()+
  scale_y_continuous(breaks = c(-15, -10, -5, 0, 5, 10, 15, 20))+
  scale_x_date(breaks = seq(as.Date("1973-01-01"), as.Date("2023-01-01"), by = "1 year"), 
               date_labels = "%Y", expand = c(0, 0)) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))+
  labs(x = "Date", y = "Stream Temperature (C)")
preds_plot2




#ggsave(plot = preds_plot2, 
#       "Figures/Historically predicted DAILY MIN stream temps 2003-2023.jpeg", 
#       width = 60, 
#       height = 15,
#       units = "cm",
#       dpi = 300)





#Filter the observations down to just the last 20 years 
preds.filtered3 <- preds.filtered %>% 
  filter(between(Date, as.Date("2013-05-01"), as.Date("2023-09-30"))) 


preds_plot3 <- ggplot(preds.filtered3, aes(x = as.Date(Date), y = temp.fit))+
  geom_line()+
  geom_hline(yintercept = 16, linewidth = 2, col = "red")+
  geom_hline(yintercept = 10, linewidth = 15, col = "blue", alpha = 0.3)+
  geom_hline(yintercept = 8, linewidth = 2, col = "blue")+
  geom_hline(yintercept = 12, linewidth = 2, col = "blue")+
  theme_cowplot()+
  scale_y_continuous(breaks = c(-15, -10, -5, 0, 5, 10, 15, 20))+
  #scale_x_date(breaks = seq(as.Date("1973-01-01"), as.Date("2023-01-01"), by = "3 months"), 
  #             date_labels = "%Y-%m") +
  scale_x_date(breaks = "3 months", date_labels = "%Y-%B") +  # Set breaks to one month and format the labels as YYYY-MonthName
  theme(axis.text.x = element_text(angle = 45, hjust = 1))+
  labs(x = "Date", y = "Stream Temperature (C)")
preds_plot3




#ggsave(plot = preds_plot3, 
#       "Figures/Historically predicted DAILY MIN stream temps 2013-2023.jpeg", 
#       width = 60, 
#       height = 15,
#       units = "cm",
#       dpi = 300)




















# Summary statistics and more plots --------------------------------------------

preds.full <- fread("Newdata/Daily full predictions M6.flex.csv") #Goes back to 1929
preds.max.full <- fread("Newdata/Daily MAX Temp full predictions M6.flex.csv") #Goes back to 1929
preds.min.full <- fread("Newdata/Daily MIN Temp full predictions M6.flex.csv") #Goes back to 1929


preds.full <- preds.full[,-c(1,2)]
preds.max.full <- preds.max.full[,-c(1,2)]
preds.min.full <- preds.min.full[,-c(1,2)]


#Filter to just the open water fish spawning season
preds.full <- preds.full %>%
  filter(between(as.Date(Date), as.Date(paste(year(Date), "-06-20", sep = "")), 
                 as.Date(paste(year(Date), "-9-15", sep = "")))) %>% 
  rename(mean_temp = temp.fit)


preds.max.full <- preds.max.full %>%
  filter(between(as.Date(Date), as.Date(paste(year(Date), "-06-20", sep = "")), 
                 as.Date(paste(year(Date), "-9-15", sep = "")))) %>% 
  rename(max_temp = temp.fit)


preds.min.full <- preds.min.full %>%
  filter(between(as.Date(Date), as.Date(paste(year(Date), "-06-20", sep = "")), 
                 as.Date(paste(year(Date), "-9-15", sep = "")))) %>% 
  rename(min_temp = temp.fit)


max.dat <- preds.max.full %>% dplyr::select(Date, max_temp)
min.dat <- preds.min.full %>% dplyr::select(Date, min_temp)


# Set the Date column as the key in both datasets
setkey(preds.full, Date)
setkey(max.dat, Date)
setkey(min.dat, Date)


# Perform the left join by Date
preds.full <- preds.full[max.dat,]
preds.full <- preds.full[min.dat,]


preds.full <- preds.full %>%
  filter(LOCAL_YEAR > 1948) 
  

# Boxplots instead of line plot
preds_boxplot <- ggplot(preds.full, aes(group = as.Date(LOCAL_YEAR))) +
  geom_hline(yintercept = 16, linewidth = 2, col = "red") +
  geom_hline(yintercept = 10, linewidth = 30, col = "blue", alpha = 0.3) +
  geom_hline(yintercept = 8, linewidth = 2, col = "blue") +
  geom_hline(yintercept = 12, linewidth = 2, col = "blue") +
  #geom_line()+
  #geom_line(aes(y = max_temp), col = "red4")+
  #geom_violin(fill = "#FFA500", width = 20, alpha = 0.4) +  
  geom_boxplot(aes(x = as.Date(Date) -0.2, y = mean_temp), fill = "#FFA500", alpha = 0.8,  position = position_dodge(width = 0.8)) +  
  geom_boxplot(aes(x = as.Date(Date) +0.2, y = max_temp), fill = "red4", alpha = 0.8, position = position_dodge(width = 0.8)) +  
  #geom_boxplot(fill = "#FFA500", alpha = 0.8) +  
  #geom_density_ridges(fill = "#FFA500", alpha = 0.4, scale = 2, rel_min_height = 0.01) +
  theme_cowplot() +
  scale_y_continuous(breaks = c(-15, -10, -5, 0, 5, 10, 15, 20)) +
  scale_x_date(breaks = seq(as.Date("1949-01-01"), as.Date("2025-01-01"), by = "1 year"), 
               date_labels = "%Y") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(x = "Date", y = "Mean Stream Temperature (C)")
preds_boxplot




ggsave(plot = preds_boxplot, 
       "Figures/Historically predicted DAILY MEAN stream temps 1949-2024 BOXPLOT.jpeg", 
       width = 70, 
       height = 15,
       units = "cm",
       dpi = 300)








#Looks like the full measurements start in 1946.
#preds.full <- preds.full %>% 
#  filter(LOCAL_YEAR > 1945)

#preds.max.full <- preds.max.full %>% 
#  filter(LOCAL_YEAR > 1945)

#There are also a bunch of missing measurements since 2016.... Might need to interpolate that.
#For now I'll just filter to year that have > 60 measurements (out of 88)

#preds.full <- preds.full %>% 
#  group_by(LOCAL_YEAR) %>%
#  filter(n() >= 60) %>%
#  ungroup()

#preds.max.full <- preds.max.full %>% 
#  group_by(LOCAL_YEAR) %>%
#  filter(n() >= 60) %>%
#  ungroup()


preds.full <- preds.full %>%   filter(LOCAL_YEAR > 1948)
preds.max.full <- preds.max.full %>%   filter(LOCAL_YEAR > 1948)
preds.min.full <- preds.min.full %>%   filter(LOCAL_YEAR > 1948)


preds.full <- preds.full %>% 
  mutate(mean_above_16 = ifelse(mean_temp >= 16, 1, 0),
         between_8_12 = ifelse(mean_temp >= 8 & mean_temp <= 12, 1, 0))

preds.max.full <- preds.max.full %>% 
  mutate(max_above_16 = ifelse(max_temp >= 16, 1, 0))

preds.min.full <- preds.min.full %>% 
  mutate(min_below_8 = ifelse(min_temp < 8, 1, 0))


obs_per_year <- preds.full %>%
  group_by(LOCAL_YEAR) %>%
  #FIX (Nov 2026): median is computed BEFORE mean_temp is overwritten; previously median_temp
  #was the median of the single yearly mean (so it just equaled mean_temp).
  summarize(num_measurements = n(), 
            median_temp = median(mean_temp, na.rm = TRUE),
            mean_temp = mean(mean_temp, na.rm = TRUE),
            mean_above_16 = (sum(mean_above_16, na.rm = TRUE)/num_measurements)*100,
            mean_between_8_12 = (sum(between_8_12, na.rm = TRUE)/num_measurements)*100,
            #Error-adjusted versions (Dec 2026): sum of each day's chance instead of a yes/no count of the prediction
            mean_above_16_adj = (sum(p_above_16, na.rm = TRUE)/num_measurements)*100,
            mean_between_8_12_adj = (sum(p_8_12, na.rm = TRUE)/num_measurements)*100) %>%
  relocate(mean_temp, .before = median_temp)
            

            
            #percent_days_above_16 = count(temp.fit > 16)/num_measurements)
print(n = 100, obs_per_year)
mean(obs_per_year$mean_temp, na.rm = TRUE) #6.81
median(obs_per_year$median_temp, na.rm = TRUE) #6.82
mean(obs_per_year$mean_between_8_12, na.rm = TRUE) #29.78 of days between 8 and 12 C
median(obs_per_year$mean_between_8_12, na.rm = TRUE) #31.25 of days between 8 and 12 C




obs_per_year_max <- preds.max.full %>%
  group_by(LOCAL_YEAR) %>%
  summarize(num_measurements = n(), 
            mean_annual_max_temps = mean(max_temp, na.rm = TRUE),
            max_temp = max(max_temp, na.rm = TRUE),
            max_above_16 = (sum(max_above_16, na.rm = TRUE)/num_measurements)*100,
            max_above_16_adj = (sum(p_above_16, na.rm = TRUE)/num_measurements)*100)


print(n = 100, obs_per_year_max)
max(obs_per_year_max$max_temp, na.rm = TRUE) # 22.36
mean(obs_per_year_max$max_above_16, na.rm = TRUE) #6.4 of days above 16 C
median(obs_per_year_max$max_above_16, na.rm = TRUE) #2.86 of days above 16 C



maxes <- obs_per_year_max[,c(3:5)]







obs_per_year_min <- preds.min.full %>%
  group_by(LOCAL_YEAR) %>%
  summarize(num_measurements = n(), 
            min_temp = min(min_temp, na.rm = TRUE),
            min_below_8 = (sum(min_below_8, na.rm = TRUE)/num_measurements)*100,
            min_below_8_adj = (sum(p_below_8, na.rm = TRUE)/num_measurements)*100)
print(n = 100, obs_per_year_min)




mins <- obs_per_year_min[,c(3,4)]



#FIX (Nov 2026): join by year rather than cbind, so rows can't misalign if years differ
summary_table <- obs_per_year %>%
  left_join(dplyr::select(obs_per_year_max, -num_measurements), by = "LOCAL_YEAR") %>%
  left_join(dplyr::select(obs_per_year_min, -num_measurements), by = "LOCAL_YEAR")


summary_table <- summary_table %>% 
  rename(percent_of_days_with_mean_above_16 = mean_above_16,
         percent_of_days_with_mean_between_8_12 = mean_between_8_12,
         percent_of_days_with_max_above_16 = max_above_16,
         percent_of_days_with_min_below_8 = min_below_8,
         #Point-estimate = count of days whose prediction is past the threshold. Error-adjusted = sum of each day's chance
         percent_of_days_with_mean_above_16_error_adjusted = mean_above_16_adj,
         percent_of_days_with_mean_between_8_12_error_adjusted = mean_between_8_12_adj,
         percent_of_days_with_max_above_16_error_adjusted = max_above_16_adj,
         percent_of_days_with_min_below_8_error_adjusted = min_below_8_adj
         )




#write.csv(summary_table, "Newdata/Summary Table.csv")
fwrite(summary_table, "Newdata/Summary Table.csv", row.names = TRUE, na = "NA", dateTimeAs = "write.csv")



str(summary_table)
summary(lm(mean_temp ~ LOCAL_YEAR, data = summary_table)) #0.027935 * 75 yrs = 2.09 C 
summary(lm(max_temp ~ LOCAL_YEAR, data = summary_table)) #0.02824 * 75 yrs = 2.118 C
summary(lm(min_temp ~ LOCAL_YEAR, data = summary_table)) #0.02524 * 75 yrs = 1.893 C
#Both all temps have increased significantly 

summary(lm(percent_of_days_with_max_above_16 ~ LOCAL_YEAR, data = summary_table))
#The number of ice-free days with a max temp above 16 has increased significantly (8% more frequent) p = 0.002
#There is on average, 6.96 more days (8%) with a max temp above 16 per year 

summary(lm(percent_of_days_with_max_above_16_error_adjusted ~ LOCAL_YEAR, data = summary_table))
#Error-adjusted version of the same trend (Dec 2026). Report both

summary(lm(percent_of_days_with_mean_between_8_12 ~ LOCAL_YEAR, data = summary_table))
#The percent of days with a mean between 8 and 12 C has increased significantly, 
#by 0.16 percent per year or 12.28% total, which is 87*0.1228 = 10.7 days total. 

summary(lm(percent_of_days_with_mean_between_8_12_error_adjusted ~ LOCAL_YEAR, data = summary_table))
#Error-adjusted version of the same trend (Dec 2026). Report both
summary(lm(percent_of_days_with_min_below_8_error_adjusted ~ LOCAL_YEAR, data = summary_table))







stream_temp_trends <- ggplot()+
  #geom_point(data = obs_per_year_max, aes(x = LOCAL_YEAR, y = mean_annual_max_temps),#
  #           col = "red3", fill = "red3", alpha = 0.8, shape = 22, size = 2) +#
  #geom_line(data = obs_per_year_max, aes(x = LOCAL_YEAR, y = mean_annual_max_temps), lwd = 0.5,
  #          col = "red3") +
  geom_point(data = obs_per_year, aes(x = LOCAL_YEAR, y = mean_temp),
            fill = "black",alpha = 0.8, shape = 21, size = 2) +
  geom_line(data = obs_per_year, aes(x = LOCAL_YEAR, y = mean_temp), lwd = 0.5) +
  geom_smooth(data = obs_per_year_max, aes(x = LOCAL_YEAR, y = mean_annual_max_temps), lwd = 2,
              col = "red3") +
  geom_smooth(data = obs_per_year, aes(x = LOCAL_YEAR, y = mean_temp), lwd = 2) +
  geom_point(data = obs_per_year_max, aes(x = LOCAL_YEAR, y = max_temp),#
             col = "red3", fill = "red3", alpha = 0.8, shape = 22, size = 2) +#
  geom_line(data = obs_per_year_max, aes(x = LOCAL_YEAR, y = max_temp), lwd = 0.5,
              col = "red3") +
  geom_smooth(data = obs_per_year_max, aes(x = LOCAL_YEAR, y = max_temp), lwd = 2,
              col = "red3") +
  scale_y_continuous(breaks = seq(-2, 20, by = 2)) +
  scale_x_continuous(breaks = seq(1930, 2025, by = 5)) +
  labs(x = "Year", y = "Mean and Max Summer Stream Temperature (predicted)") +
  theme_cowplot()

stream_temp_trends


ggsave(plot = stream_temp_trends, 
       "Figures/Historical trendline of mean and max summer stream temps.jpeg", 
       width = 25, 
       height = 16.5,
       units = "cm",
       dpi = 300)





annual_stream_temp_trends <- ggplot(preds.full, aes(x = DOY, y = mean_temp))+
  geom_point(size = 2, alpha = 0.2)+
  geom_smooth(aes(group = LOCAL_YEAR, color = LOCAL_YEAR), se = F)+
  scale_color_viridis(option="D", discrete = FALSE, alpha = 0.7) +
  scale_y_continuous(breaks = seq(-5, 20, by = 2.5))+
  #scale_x_continuous(breaks = seq(1930, 2023, by = 5))+
  #scale_x_date(breaks = seq(as.Date("06-20"), as.Date("09-15"), by = "10 days"), 
  #             date_labels = "%m-%d") +
  labs(x = "Day of Year", y = "Daily Mean Stream Temperature (predicted)", color = "Year")+
  theme_cowplot()+
  scale_x_continuous(expand = c(0.01, 0.01))+
  scale_y_continuous(expand = c(0.02, 0.05))+
  theme(legend.position = c(0.6, 0.1),  # Adjust legend position as needed
        #legend.box.background = element_rect(fill = NA),  # Make legend box transparent
        #legend.box.margin = margin(t = -10),  # Adjust legend box margin to avoid overlap with plot
        #legend.key.height = unit(1, "cm"),  # Increase legend key height
        legend.direction = "horizontal") +  # Ensure legend items are arranged horizontally
  guides(color = guide_colorbar(barwidth = 10, barheight = 1.3))  # Adjust barwidth and barheight as needed

annual_stream_temp_trends

ggsave(plot = annual_stream_temp_trends, 
       "Figures/Mean Daily Summer Temperatures.jpeg", 
       width = 20, 
       height = 12,
       units = "cm",
       dpi = 300)




preds.full <- preds.full %>%
  mutate(Decade = floor(LOCAL_YEAR / 10) * 10)

(mean_1950s <- mean(preds.full$mean_temp[preds.full$Decade == '1950'], na.rm = T))
(mean_2020s <- mean(preds.full$mean_temp[preds.full$Decade == '2020'], na.rm = T))
#This warming trend aling with what the models showed earlier


preds.full$mean_temp

mean_temp_by_decade <- ggplot(preds.full)+
  geom_density(aes(x=mean_temp, group = Decade, fill = Decade), alpha = 0.4)+
  geom_vline(xintercept = mean_1950s, linewidth = 2,  col = "black") +# col = "#1E6B74") +
  geom_vline(xintercept = mean_2020s, linewidth = 2, col = "black") + # col = "#BF4E1E") +
  scale_fill_gradient(low = "darkblue", high = "red3") +  # Gradient from blue (oldest) to red (newest)
  #scale_fill_gradient(low = "#1E6B74", high = "#BF4E1E") +  # Gradient from blue (oldest) to red (newest)
  labs(x = "Mean Daily Temperature (\u00B0C)")+
  theme_cowplot()+
  scale_x_continuous(expand = c(0,0))+
  scale_y_continuous(expand = c(0,0))+
  theme(legend.position = c(0.05, 0.77))

mean_temp_by_decade

ggsave(plot = mean_temp_by_decade, 
       "Figures/mean_temp_by_decade.jpeg", 
       width = 15, 
       height = 10,
       units = "cm",
       dpi = 300)


(max_1950s <- mean(preds.full$max_temp[preds.full$Decade == '1950'], na.rm = T))
(max_2020s <- mean(preds.full$max_temp[preds.full$Decade == '2020'], na.rm = T))

max_temp_by_decade <- ggplot(preds.full)+
  geom_density(aes(x=max_temp, group = Decade, fill = Decade), alpha = 0.4)+
  scale_fill_gradient(low = "darkblue", high = "red3") +  # Gradient from blue (oldest) to red (newest)
  geom_vline(xintercept = max_1950s, linewidth = 2, col = "black") +# col = "#1E6B74") +
  geom_vline(xintercept = max_2020s, linewidth = 2,  col = "black") + # col = "#BF4E1E") +
  labs(x = "Max Daily Temperature (\u00B0C)")+
  theme_cowplot()+
  scale_x_continuous(expand = c(0,0))+
  scale_y_continuous(expand = c(0,0))+
  theme(legend.position = c(0.05, 0.77))

max_temp_by_decade

ggsave(plot = max_temp_by_decade, 
       "Figures/max_temp_by_decade.jpeg", 
       width = 15, 
       height = 10,
       units = "cm",
       dpi = 300)






ggplot(filter(preds.full, Decade > 1940), 
       aes(x = mean_temp, y = as.factor(Decade), group = as.factor(Decade), fill=stat(x)))+
  geom_density_ridges_gradient(scale=3, rel_min_height = 0.01) +
  scale_fill_gradient2(low="darkblue", mid= "#8A4D4B", high = "darkred", 
                       name='Temperature (\u00B0C)',
                       midpoint=10,
                       limits=c(-6,16),
                       guide = guide_colorbar(direction = "horizontal", title.position = "top"))+
  #geom_vline(xintercept = 6.36, linewidth = 1,  col = "black") +# col = "#1E6B74") +
  #geom_vline(xintercept = 8.26, linewidth = 1, col = "black") + # col = "#BF4E1E") +
  scale_y_discrete(breaks = seq(1940, 2020, by = 10))+
  scale_x_continuous(breaks = seq(-6, 18, by = 2),guide=guide_axis(minor.ticks=T), expand = c(0,0))+
  labs(x = "Mean Water Temperature (\u00B0C)", y = "Decade") +
  theme_classic()+
  theme(plot.margin=margin(c(10,10,2,10)))+ ##plot spacing
  #annotate("segment",x=-3,xend=-3.1, #length of y-axis ticks
  #         y=seq(2.5,52,3),yend=seq(2.5,52,3), #how often the ticks show up
  #         colour="black",linewidth=0.5)+
  theme(axis.title = element_text(size=16),
        axis.text = element_text(size=14, color = "black"),
        legend.position = c(0.15,0.9),
        legend.title = element_text(face = "bold", hjust = 0.5),
        legend.text = element_text(face = "bold"),
        axis.title.y = element_text(size= 16, margin = margin(r = 10)),
        #axis.line = element_line(colour = "black", size = 1, lineend = "square"),
        #axis.ticks = element_line(size=1),
        axis.ticks.length = unit(0.15, "cm"))
  






summary_table <- summary_table %>%
  mutate(Decade = floor(LOCAL_YEAR / 10) * 10)


above_16_by_decade <- ggplot(summary_table)+
  geom_density(aes(x=percent_of_days_with_max_above_16, group = Decade, fill = Decade), alpha = 0.5)+
  #scale_fill_gradient(low = "darkblue", high = "red3") +  # Gradient from blue (oldest) to red (newest)
  #scale_fill_gradient(low = "#008E9B", high = "#BF4E1E") +  # Gradient from blue (oldest) to red (newest)
  scale_fill_gradient(low = "darkblue", high = "red3") +  # Gradient from blue (oldest) to red (newest)
  labs(x = "Percent of Days Above 16 \u00B0C")+
  theme_cowplot()+
  scale_x_continuous(expand = c(0,0))+
  scale_y_continuous(expand = c(0,0))+
  theme(legend.position = c(0.85, 0.77))

above_16_by_decade

ggsave(plot = above_16_by_decade, 
       "Figures/above_16_by_decade.jpeg", 
       width = 15, 
       height = 10,
       units = "cm",
       dpi = 300)


(pct812_1950s <- mean(summary_table$percent_of_days_with_mean_between_8_12[summary_table$Decade == '1950'], na.rm = T))
(pct812_2020s <- mean(summary_table$percent_of_days_with_mean_between_8_12[summary_table$Decade == '2020'], na.rm = T))


between_12_8_by_decade <- ggplot(summary_table)+
  geom_density(aes(x=percent_of_days_with_mean_between_8_12, group = Decade, fill = Decade), alpha = 0.5)+
  #scale_fill_gradient(low = "darkblue", high = "red3") +  # Gradient from blue (oldest) to red (newest)
  geom_vline(xintercept = pct812_1950s, linewidth = 2,  col = "black") + # col = "#1E6B74") +
  geom_vline(xintercept = pct812_2020s, linewidth = 2,  col = "black") + # col = "#BF4E1E") +
  #scale_fill_gradient(low = "#008E9B", high = "#BF4E1E") +  # Gradient from blue (oldest) to red (newest)
  scale_fill_gradient(low = "darkblue", high = "red3") +  # Gradient from blue (oldest) to red (newest)
  labs(x = "Percent of Days between 8 and 12 \u00B0C")+
  theme_cowplot()+
  scale_x_continuous(expand = c(0,0))+
  scale_y_continuous(expand = c(0,0))+
  theme(legend.position = c(0.05, 0.77))

between_12_8_by_decade

ggsave(plot = between_12_8_by_decade, 
       "Figures/between_12_8_by_decade.jpeg", 
       width = 15, 
       height = 10,
       units = "cm",
       dpi = 300)








# Look at the temperature during migration timing -------------------------


preds.full <- fread("Newdata/Daily full predictions M6.flex.csv") #Goes back to 1929
preds.max.full <- fread("Newdata/Daily MAX Temp full predictions M6.flex.csv") #Goes back to 1929
preds.min.full <- fread("Newdata/Daily MIN Temp full predictions M6.flex.csv") #Goes back to 1929
summary_table <- fread("Newdata/Summary Table.csv") 
migration.data <- fread("Data/entrymodel_paired_WS.csv") 



preds.full <- preds.full[,-c(1,2)]
preds.max.full <- preds.max.full[,-c(1,2)]
preds.min.full <- preds.min.full[,-c(1,2)]


#Filter to just the open water fish spawning season
preds.full <- preds.full %>%
  filter(between(as.Date(Date), as.Date(paste(year(Date), "-06-20", sep = "")), 
                 as.Date(paste(year(Date), "-9-15", sep = "")))) %>% 
  rename(mean_temp = temp.fit)


preds.max.full <- preds.max.full %>%
  filter(between(as.Date(Date), as.Date(paste(year(Date), "-06-20", sep = "")), 
                 as.Date(paste(year(Date), "-9-15", sep = "")))) %>% 
  rename(max_temp = temp.fit)


preds.min.full <- preds.min.full %>%
  filter(between(as.Date(Date), as.Date(paste(year(Date), "-06-20", sep = "")), 
                 as.Date(paste(year(Date), "-9-15", sep = "")))) %>% 
  rename(min_temp = temp.fit)


max.dat <- preds.max.full %>% dplyr::select(Date, max_temp)
min.dat <- preds.min.full %>% dplyr::select(Date, min_temp)


# Set the Date column as the key in both datasets
setkey(preds.full, Date)
setkey(max.dat, Date)
setkey(min.dat, Date)


# Perform the left join by Date
preds.full <- preds.full[max.dat,]
preds.full <- preds.full[min.dat,]


preds.full <- preds.full %>%
  filter(LOCAL_YEAR > 1948) 





#What are the temperatures during migration? First lets look at the migration times
str(migration.data)
out <- migration.data %>% filter(migrationdirection == "out")
return <- migration.data %>% filter(migrationdirection == "return")


# Function to calculate migration time windows
migration_summary <- function(data) {
  data %>%
    #group_by(year) %>%
    arrange(jul_date_migration) %>%
    mutate(cum_percent = cume_dist(row_number())) %>%  # Cumulative proportion
    summarize(
      p50_start = ifelse(any(cum_percent >= 0.25), min(jul_date_migration[which(cum_percent >= 0.25)]), NA),
      p50_end   = ifelse(any(cum_percent <= 0.75), max(jul_date_migration[which(cum_percent <= 0.75)]), NA),
      p90_start = ifelse(any(cum_percent >= 0.05), min(jul_date_migration[which(cum_percent >= 0.05)]), NA),
      p90_end   = ifelse(any(cum_percent <= 0.95), max(jul_date_migration[which(cum_percent <= 0.95)]), NA)
    )
}


# Apply function to outmigrating and returning fish
print(out_summary <- migration_summary(out)) 
#  p50_start p50_end p90_start p90_end
#      180     190       176     198
print(return_summary <- migration_summary(return))
#  p50_start p50_end p90_start p90_end
#      238     245       233     249



#subset the temp data to 2014-2021
preds.full_2014UP <- preds.full %>% filter(LOCAL_YEAR > 2013 & LOCAL_YEAR < 2022)
preds.full_2014UP





#plotting only the temps during migration
migration_temps <- ggplot(preds.full_2014UP)+
  #geom_density(aes(x=mean_temp, group = LOCAL_YEAR, fill = LOCAL_YEAR), alpha = 0.5)+
  #geom_line(aes(x=DOY, y = mean_temp, group = LOCAL_YEAR, col = LOCAL_YEAR), lwd = 1)+
  annotate("rect", xmin = 176, xmax = 198, ymin = 0, ymax = 16, #90th percentile of migration
           fill = "tan1", alpha = 0.5) +  # Tan rectangle
  annotate("rect", xmin = 180, xmax = 190, ymin = 0, ymax = 16, #50th percentile of migration
           fill = "tan1", alpha = 0.5) +  # Tan rectangle
  annotate("rect", xmin = 233, xmax = 249, ymin = 0, ymax = 16, #90th percentile of migration
           fill = "gray70", alpha = 0.6) +  # Gray rectangle
  annotate("rect", xmin = 238, xmax = 245, ymin = 0, ymax = 16, #50th percentile of migration
           fill = "gray70", alpha = 0.6) +  # Gray rectangle
  #stat_function(fun = dnorm, args = list(mean = 200, sd = 10),                 #different attempt at visualizing
  #              aes(x = DOY), geom = "area", fill = "gray50", alpha = 0.3) +   
  #geom_ribbon(data = norm_curve, aes(x = DOY, ymin = 0, ymax = density),       #different attempt at visualizing
  #            fill = "gray50", alpha = 0.3) +
  geom_point(aes(x=DOY, y = mean_temp, group = LOCAL_YEAR, col = LOCAL_YEAR),
             col = "black", alpha = 0.5)+
  geom_smooth(aes(x=DOY, y = mean_temp, group = LOCAL_YEAR),
              col = "#008E9B", lwd = 1, se = F, alpha = 0.3)+
  geom_smooth(aes(x=DOY, y = mean_temp),
              col = "#BF4E1E", lwd = 2)+
  #scale_fill_gradient(low = "darkblue", high = "red3") +  # Gradient from blue (oldest) to red (newest)
  #scale_color_gradient(low = "#008E9B", high = "#BF4E1E") +  # Gradient from blue (oldest) to red (newest)
  labs(x = "Day of Year", y = "Mean Daily Temperature")+
  theme_cowplot()+
  scale_x_continuous(limits = c(170,261), breaks = seq(160, 260, by = 10), expand = c(0,0))+
  scale_y_continuous(limits = c(0,16), breaks = seq(0, 16, by = 2), expand = c(0,0))#+
  #theme(legend.position = c(0.05, 0.77))

migration_temps

ggsave(plot = migration_temps, 
       "Figures/migration_temps.jpeg", 
       width = 20, 
       height = 12,
       units = "cm",
       dpi = 300)






migration_temps_full <- ggplot(preds.full)+
  #geom_density(aes(x=mean_temp, group = LOCAL_YEAR, fill = LOCAL_YEAR), alpha = 0.5)+
  #geom_line(aes(x=DOY, y = mean_temp, group = LOCAL_YEAR, col = LOCAL_YEAR), lwd = 1)+
  annotate("rect", xmin = 176, xmax = 198, ymin = 0, ymax = 16, #90th percentile of migration
           fill = "tan1", alpha = 0.5) +  # Tan rectangle
  annotate("rect", xmin = 180, xmax = 190, ymin = 0, ymax = 16, #50th percentile of migration
           fill = "tan1", alpha = 0.5) +  # Tan rectangle
  annotate("rect", xmin = 233, xmax = 249, ymin = 0, ymax = 16, #90th percentile of migration
           fill = "gray70", alpha = 0.6) +  # Gray rectangle
  annotate("rect", xmin = 238, xmax = 245, ymin = 0, ymax = 16, #50th percentile of migration
           fill = "gray70", alpha = 0.6) +  # Gray rectangle
  #stat_function(fun = dnorm, args = list(mean = 200, sd = 10),                 #different attempt at visualizing
  #              aes(x = DOY), geom = "area", fill = "gray50", alpha = 0.3) +   
  #geom_ribbon(data = norm_curve, aes(x = DOY, ymin = 0, ymax = density),       #different attempt at visualizing
  #            fill = "gray50", alpha = 0.3) +
  geom_point(aes(x=DOY, y = mean_temp, group = LOCAL_YEAR, col = LOCAL_YEAR),
             col = "black", alpha = 0.3)+
  geom_smooth(aes(x=DOY, y = mean_temp, group = LOCAL_YEAR),
              col = "#008E9B", lwd = 0.5, se = F, alpha = 0.3)+
  geom_smooth(aes(x=DOY, y = mean_temp),
              col = "#BF4E1E", lwd = 2)+
  #scale_fill_gradient(low = "darkblue", high = "red3") +  # Gradient from blue (oldest) to red (newest)
  #scale_color_gradient(low = "#008E9B", high = "#BF4E1E") +  # Gradient from blue (oldest) to red (newest)
  labs(x = "Day of Year", y = "Mean Daily Temperature")+
  theme_cowplot()+
  scale_x_continuous(limits = c(170,261), breaks = seq(160, 260, by = 10), expand = c(0,0))+
  scale_y_continuous(limits = c(0,16), breaks = seq(0, 16, by = 2), expand = c(0,0))#+
#theme(legend.position = c(0.05, 0.77))

migration_temps_full


ggsave(plot = migration_temps_full, 
       "Figures/migration_temps_full.jpeg", 
       width = 20, 
       height = 12,
       units = "cm",
       dpi = 300)










#plotting the MAX temps during migration
migration_temps_max <- ggplot(preds.full_2014UP)+
  #geom_density(aes(x=mean_temp, group = LOCAL_YEAR, fill = LOCAL_YEAR), alpha = 0.5)+
  #geom_line(aes(x=DOY, y = mean_temp, group = LOCAL_YEAR, col = LOCAL_YEAR), lwd = 1)+
  annotate("rect", xmin = 176, xmax = 198, ymin = 0, ymax = 18, #90th percentile of migration
           fill = "tan1", alpha = 0.5) +  # Tan rectangle
  annotate("rect", xmin = 180, xmax = 190, ymin = 0, ymax = 18, #50th percentile of migration
           fill = "tan1", alpha = 0.5) +  # Tan rectangle
  annotate("rect", xmin = 233, xmax = 249, ymin = 0, ymax = 18, #90th percentile of migration
           fill = "gray70", alpha = 0.6) +  # Gray rectangle
  annotate("rect", xmin = 238, xmax = 245, ymin = 0, ymax = 18, #50th percentile of migration
           fill = "gray70", alpha = 0.6) +  # Gray rectangle
  #stat_function(fun = dnorm, args = list(mean = 200, sd = 10),                 #different attempt at visualizing
  #              aes(x = DOY), geom = "area", fill = "gray50", alpha = 0.3) +   
  #geom_ribbon(data = norm_curve, aes(x = DOY, ymin = 0, ymax = density),       #different attempt at visualizing
  #            fill = "gray50", alpha = 0.3) +
  geom_point(aes(x=DOY, y = max_temp, group = LOCAL_YEAR, col = LOCAL_YEAR),
             col = "black", alpha = 0.5)+
  geom_smooth(aes(x=DOY, y = max_temp, group = LOCAL_YEAR),
              col = "#008E9B", lwd = 1, se = F, alpha = 0.3)+
  geom_smooth(aes(x=DOY, y = max_temp),
              col = "#BF4E1E", lwd = 2)+
  #scale_fill_gradient(low = "darkblue", high = "red3") +  # Gradient from blue (oldest) to red (newest)
  #scale_color_gradient(low = "#008E9B", high = "#BF4E1E") +  # Gradient from blue (oldest) to red (newest)
  labs(x = "Day of Year", y = "Max Daily Temperature")+
  theme_cowplot()+
  scale_x_continuous(limits = c(170,261), breaks = seq(160, 260, by = 10), expand = c(0,0))+
  scale_y_continuous(limits = c(0,18), breaks = seq(0, 18, by = 2), expand = c(0,0))#+
#theme(legend.position = c(0.05, 0.77))

migration_temps_max

ggsave(plot = migration_temps_max, 
       "Figures/migration_temps_max.jpeg", 
       width = 20, 
       height = 12,
       units = "cm",
       dpi = 300)














