################################ Will Samuel ###################################
################## Cambridge Bay stream temperature modeling ###################
############################ Started on 2/12/2024 ##############################


library(tidyverse) #for data manipulation
library(lubridate) #for data manipulation
library(data.table) #Changes format to help the analysis run quicker
library(ggplot2)  #for plotting
library(patchwork) #for making panels
library(cowplot)  #for plotting
library(AICcmodavg) #for model statistics
library(rcompanion) #for pseudo R-squared
library(boot) #For cross validation

set.seed(1)  


setwd("C:/Users/npwil/OneDrive/Desktop/UAF Research Work/UAF Research Projects/Cam Bay Temp (Gilbert)/Cam_Bay_Temp2")

rm(list=ls(all=TRUE)) # clear the working environment



# Quick data prep ---------------------------------------------------------

Hobo.Temp <- fread("Newdata/HOBO Temp with times.csv")
climate.hourly <- fread("Newdata/climate hourly.csv")
Discharge.daily<- fread("Newdata/Daily Discharge.csv")
#Temp_daily_avg <- read.csv("Newdata/Temp by day.csv") Using hourly instead of daily
#Temp_full <- read.csv("Newdata/Temp full time period.csv")

View(Hobo.Temp)
View(climate.hourly)
View(Discharge.hourly)

##Need to round the HOBO temps to the closest hour. 
Hobo.Temp <- Hobo.Temp %>%
  mutate(Date = str_extract(Date_Time, "\\d{4}-\\d{2}-\\d{2}"),
         Time = str_extract(Date_Time, "\\d{1,2}:\\d{2}")) %>%
  mutate(DOY = yday(Date)) %>% 
  filter(!is.na(Temp))



# Function to round time to the nearest hour
round_time <- function(time_str) {
  hour <- as.integer(str_extract(time_str, "\\d+(?=:)"))  # Extract the hour part
  minute <- as.integer(str_extract(time_str, "(?<=:)\\d+"))  # Extract the minute part
  
  if (hour == 0) {
    rounded_hour <- 0
  } else if (minute >= 30) {
    rounded_hour <- hour + 1
    if (rounded_hour == 24) rounded_hour <- 0  # Wrap around for 24-hour format
  } else {
    rounded_hour <- hour
  }
  
  return(rounded_hour)
}

# Apply the rounding function to the "Time" column
Hobo.Temp <- Hobo.Temp %>%
  mutate(Hour = map_dbl(Time, round_time))


#Remove rows so I can group it on an hourly basis
Hobo.Temp <- Hobo.Temp[,-c(1,2,6)]


# Average data on an hourly basis (the HOBOs collected data more frequently)
Hobo.Temp <- Hobo.Temp %>% 
  group_by(Date, Hour) %>% 
  mutate(Date = as.Date(Date)) %>% 
  summarize(DOY = first(DOY), 
            Temp = mean(Temp),
            Intensity_Lux = mean(Intensity_Lux),
            .groups = "drop")



climate.hourly <- climate.hourly %>% 
  rename(Hour = LOCAL_HOUR) %>% 
  mutate(Date = as.Date(Date))


#Merge together
temp.dat <- merge(Hobo.Temp, climate.hourly, by = c("Date", "Hour"), all.x = TRUE)
temp.dat <- temp.dat[,-c(6)]
View(temp.dat)


#Add discharge data
temp.dat <- merge(temp.dat, Discharge.daily, by = c("Date"), all.x = TRUE)
temp.dat <- temp.dat[,-c(43)]
View(temp.dat)



write.csv(temp.dat, "Newdata/HOBO and air temp HOURLY.csv")






#Merge together
temp.dat.full <- merge(Hobo.Temp, climate.hourly, by = c("Date", "Hour"), all = TRUE)
temp.dat.full <- temp.dat.full[,-c(6)]
View(temp.dat.full)


#Add discharge data
temp.dat.full <- merge(temp.dat.full, Discharge.daily, by = c("Date"), all.x = TRUE)
temp.dat.full <- temp.dat[,-c(43)]
View(temp.dat.full)



write.csv(temp.dat.full, "Newdata/HOBO and air temp HOURLY full time period.csv")










# Exploratory modeling -----------------------------------------------------


temp.dat <- fread("Newdata/HOBO and air temp HOURLY.csv")

names(temp.dat)[duplicated(names(temp.dat))]

temp.dat <- temp.dat %>% 
  filter(!is.na(TEMP) & !is.na(Temp) & !is.na(discharge))



ggplot(temp.dat, aes(x = TEMP, y = Temp)) +
  geom_point(alpha = 0.2) +
  geom_smooth() +  
  theme_cowplot()+
  labs(x = "Air Temp (C)", y = "Water Temp (C)")

#Looks ok, let subset it to the summer season

temp.dat <- temp.dat %>%
  filter(between(as.Date(Date), as.Date(paste(year(Date), "-05-01", sep = "")), as.Date(paste(year(Date), "-9-30", sep = ""))))


ggplot(temp.dat, aes(x = TEMP, y = Temp)) +
  geom_point(alpha = 0.2) +
  geom_smooth() +  
  theme_cowplot()+
  labs(x = "Air Temp (C)", y = "Water Temp (C)")




#Compare different years with colors

p1<-ggplot(temp.dat, aes(x = TEMP, y = Temp, col = Date)) +
  scale_color_gradient(low = "red", high = "lightblue", ) +  # Continuous color scale
  geom_point(alpha = 0.2) +
  geom_smooth() +  
  theme_cowplot()+
  theme(legend.position = "bottom")+
  labs(x = "Air Temp (C)", y = "Water Temp (C)")
p1

p2<-ggplot(temp.dat, aes(x = DOY, y = Temp, col = Date)) +
  scale_color_gradient(low = "red", high = "lightblue", ) +  # Continuous color scale
  geom_point(alpha = 0.2) +
  geom_smooth() +  
  theme_cowplot()+
  theme(legend.position = "bottom")+
  labs(x = "DOY", y = "Water Temp (C)")
p2

p3<-ggplot(temp.dat, aes(x = discharge, y = Temp, col = Date)) +
  scale_color_gradient(low = "red", high = "lightblue", ) +  # Continuous color scale
  geom_point(alpha = 0.2) +
  geom_smooth() +  
  theme_cowplot()+
  theme(legend.position = "bottom")+
  labs(x = "Discharge (CMS)", y = "Water Temp (C)")
p3

panel <- p1+p2+p3
panel


ggsave(plot = panel, 
       "Figures/temp relationships.jpeg", 
       width = 40, 
       height = 10,
       units = "cm",
       dpi = 300)




#Linear Model
m0 <- lm(Temp ~ TEMP + DOY, data = temp.dat)
summary(m0) #adjusted R2 is 0.523

m1 <- lm(Temp ~ TEMP + DOY, data = temp.dat)
summary(m1) #adjusted R2 is 0.527

m2 <- lm(Temp ~ TEMP + DOY + discharge, data = temp.dat)
summary(m2) #adjusted R2 is 0.5584. 



#GLM
m3 <- glm(Temp ~ TEMP, data = temp.dat)
summary(m3)
nagelkerke(m3) #Cox and Snell psuedo R2 is 0.515
accuracy(list(m3)) #Efron psuedo R2 is 0.515


m4 <- glm(Temp ~ TEMP + DOY, data = temp.dat)
summary(m4)
nagelkerke(m4) #Cox and Snellpsuedo R2 is 0.527
accuracy(list(m4)) #Efron psuedo R2 is 0.528


m5 <- glm(Temp ~ TEMP + DOY + discharge, data = temp.dat)
summary(m5)
nagelkerke(m5) #Cox and Snellpsuedo R2 is 0.558
accuracy(list(m5)) #Efron psuedo R2 is 0.559


m6 <- glm(Temp ~ TEMP + DOY + Hour, data = temp.dat)
summary(m6)
nagelkerke(m6) #Cox and Snellpsuedo R2 is 0.532
accuracy(list(m6)) #Efron psuedo R2 is 0.529



#Assess the models
#I think I'll use just the GLM's since that will have a better fit to the seasonal changes
models <- list(m3, m4, m5, m6)
mod.names <- c("m3", "m4", "m5", "m6")

#calculate AIC of each model
aictab(cand.set = models, modnames = mod.names)
#Model selection based on AICc:
  
#   K     AICc Delta_AICc AICcWt Cum.Wt        LL
#m5 5 45786.26       0.00      1      1 -22888.12
#m6 5 46430.71     644.46      0      1 -23210.35
#m4 4 46463.08     676.83      0      1 -23227.54
#m3 3 46722.02     935.76      0      1 -23358.01
#Looks like model 5 is performing the best, so including air temp, DOY, and discharge all helps





#K fold cross validtion (library boot)
(cv.err.6 <- cv.glm(temp.dat, m4, K = 10)$delta)
#About 5.598% prediction error




#Predict with a GLM
preds <- data.frame(predict(m4, newdata = temp.dat, se.fit = TRUE))
head(preds)

df <- m5$df.residual

# Calculate the t-multiplier for 95% confidence interval
t_multiplier <- qt(0.975, df)

# Calculate confidence intervals for predictions
preds$fit <- preds$fit  # Fitted values (predictions)
preds$lower <- preds$fit - t_multiplier * preds$se.fit  # Lower bound of CI
preds$upper <- preds$fit + t_multiplier * preds$se.fit  # Upper bound of CI


head(preds)
mean(preds$upper - preds$lower) 
max(preds$upper - preds$lower) 
#Overall, these predictions have very tight CI's (mean 95% CI is 0.158)



temp.dat.preds <- cbind(temp.dat, preds)
head(temp.dat.preds)


RMSE = mean((temp.dat.preds$Temp - temp.dat.preds$fit)^2) %>% sqrt()
RMSE #Root Mean Square Error = 2.446 degrees C


MAE = mean(abs(temp.dat.preds$fit - temp.dat.preds$Temp))
MAE #mean absolute error = 2.031 degrees C


residuals <- resid(m4)

# Create Q-Q plot
qqnorm(residuals)
qqline(residuals)





ggplot(temp.dat.preds, aes(x = fit, y = Temp))+
  geom_point(alpha =0.1)+
  geom_smooth(linewidth = 1.5, col = "green3")+
    geom_smooth(linewidth = 1.5, method = "lm")+
  theme_cowplot()










# Experiment with a mixed effect?  ----------------------------------------



# Load the required package
library(lme4)

# Fit the GLMM
glmm_model <- glmer(Temp ~ TEMP + (1 | DOY), data = data, family = gaussian)

# Summarize the model
summary(glmm_model)














# Predict back across the whole dataset  ----------------------------------

temp.dat <- fread("Newdata/HOBO and air temp HOURLY.csv")

names(temp.dat)[duplicated(names(temp.dat))]

temp.dat <- temp.dat %>% 
  filter(!is.na(TEMP) & !is.na(Temp) & !is.na(discharge))

temp.dat <- temp.dat %>%
  filter(between(as.Date(Date), as.Date(paste(year(Date), "-05-01", sep = "")), as.Date(paste(year(Date), "-9-30", sep = ""))))





#temp.dat.full <- fread("Newdata/HOBO and air temp HOURLY full time period.csv")


#names(temp.dat.full)[duplicated(names(temp.dat.full))]
#temp.dat.full <- temp.dat.full[,-c(1)]

#temp.dat.full <- temp.dat.full %>% 
#  mutate(DOY = yday(Date)) %>% 
#  filter(!is.na(TEMP) & !is.na(discharge))

#temp.dat.full <- temp.dat.full %>%
#  filter(between(as.Date(Date), as.Date(paste(year(Date), "-05-01", sep = "")), as.Date(paste(year(Date), "-9-30", sep = ""))))








climate.hourly <- fread("Newdata/climate hourly.csv")

climate.hourly <- climate.hourly %>% 
  rename(Hour = LOCAL_HOUR) %>% 
  mutate(Date = as.Date(Date)) %>% 
  mutate(DOY = yday(Date)) %>% 
  filter(between(as.Date(Date), as.Date(paste(year(Date), "-05-01", sep = "")), as.Date(paste(year(Date), "-9-30", sep = ""))))





#Create the model
m4 <- glm(Temp ~ TEMP + DOY, data = temp.dat)

#Predict with it
preds <- data.frame(predict(m4, newdata = climate.hourly, se.fit = TRUE))
head(preds)


preds.full <- cbind(climate.hourly, preds)
head(preds.full)

preds.full$Date <- as.Date(preds.full$Date)
preds.full <- preds.full %>% rename(temp.fit = fit)
preds.full <- preds.full[,-c(1,2)]


#Write the predictions
write.csv(preds.full, "Newdata/full predictions M4.csv")



# Calculate Growing Degree Days -------------------------------------------











# Plot the predictions ----------------------------------------------------



#Read back in
preds.full <- fread("Newdata/full predictions M4.csv") #Goes back to 1954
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


# Function to round time to the nearest hour
round_time <- function(time_str) {
hour <- as.integer(str_extract(time_str, "\\d+(?=:)"))  # Extract the hour part
minute <- as.integer(str_extract(time_str, "(?<=:)\\d+"))  # Extract the minute part

if (hour == 0) {
  rounded_hour <- 0
} else if (minute >= 30) {
  rounded_hour <- hour + 1
  if (rounded_hour == 24) rounded_hour <- 0  # Wrap around for 24-hour format
} else {
  rounded_hour <- hour
}

return(rounded_hour)
}

# Apply the rounding function to the "Time" column
Date <- Date %>%
  mutate(Hour = map_dbl(Time, round_time))

Date <- Date %>% rename(UTC_DATE = Date_Time)
  
#Date <- Date[,-c(1,3)]
#head(Date)


preds.full <- preds.full %>% 
  mutate(Date = format(Date, "%Y-%m-%d"))

preds.filtered <- merge(Date, preds.full, by = c("UTC_DATE"), all = TRUE)
View(preds.filtered)


#Filter the observations down to just the last 50 years 
preds.filtered <- preds.filtered %>% 
  filter(between(UTC_DATE, as.Date("1973-05-01 01:00:00"), as.Date("2023-09-30 16:00:00"))) 




# Convert "Date" variable to class "Date"
#preds.filtered$Date <-  as.Date(preds.filtered$Date, format = "%Y-%m-%d")

str(preds.filtered)

preds.filtered$Date <- as.Date(preds.filtered$Date)


preds_plot <- ggplot(preds.filtered, aes(x = as.Date(UTC_DATE), y = fit))+
  geom_line()+
  geom_hline(yintercept = 16, linewidth = 2, col = "red")+
  geom_hline(yintercept = 10, linewidth = 15, col = "blue", alpha = 0.3)+
  geom_hline(yintercept = 8, linewidth = 2, col = "blue")+
  geom_hline(yintercept = 12, linewidth = 2, col = "blue")+
  theme_cowplot()+
  scale_y_continuous(breaks = c(-15, -10, -5, 0, 5, 10, 15, 20))+
  scale_x_date(breaks = seq(as.Date("1973-01-01"), as.Date("2023-01-01"), by = "1 year"), 
               date_labels = "%Y") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))+
  labs(x = "Date", y = "Stream Temperature (C)")
preds_plot




ggsave(plot = preds_plot, 
       "Figures/Historically predicted stream temps 1973-2023.jpeg", 
       width = 60, 
       height = 15,
       units = "cm",
       dpi = 300)






#Filter the observations down to just the last 20 years 
preds.filtered2 <- preds.filtered %>% 
  filter(between(UTC_DATE, as.Date("2003-05-01 01:00:00"), as.Date("2023-09-30 16:00:00"))) 


preds_plot2 <- ggplot(preds.filtered2, aes(x = as.Date(UTC_DATE), y = fit))+
  geom_line()+
  geom_hline(yintercept = 16, linewidth = 2, col = "red")+
  geom_hline(yintercept = 10, linewidth = 17, col = "blue", alpha = 0.3)+
  geom_hline(yintercept = 8, linewidth = 2, col = "blue")+
  geom_hline(yintercept = 12, linewidth = 2, col = "blue")+
  theme_cowplot()+
  scale_y_continuous(breaks = c(-15, -10, -5, 0, 5, 10, 15, 20))+
  scale_x_date(breaks = seq(as.Date("1973-01-01"), as.Date("2023-01-01"), by = "1 year"), 
               date_labels = "%Y") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))+
  labs(x = "Date", y = "Stream Temperature (C)")
preds_plot2




ggsave(plot = preds_plot2, 
       "Figures/Historically predicted stream temps 2003-2023.jpeg", 
       width = 60, 
       height = 15,
       units = "cm",
       dpi = 300)





#Filter the observations down to just the last 20 years 
preds.filtered3 <- preds.filtered %>% 
  filter(between(UTC_DATE, as.Date("2013-05-01 01:00:00"), as.Date("2023-09-30 16:00:00"))) 


preds_plot3 <- ggplot(preds.filtered3, aes(x = as.Date(UTC_DATE), y = fit))+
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




ggsave(plot = preds_plot3, 
       "Figures/Historically predicted stream temps 2013-2023.jpeg", 
       width = 60, 
       height = 15,
       units = "cm",
       dpi = 300)







#Filter the observations down to just the last 20 years 
preds.filtered4 <- preds.filtered %>% 
  filter(between(UTC_DATE, as.Date("2022-05-01 01:00:00"), as.Date("2022-09-30 16:00:00")))





preds_plot4 <- ggplot(preds.filtered4, aes(x = as.Date(UTC_DATE), y = fit))+
  #geom_line()+
  geom_point(aes(col= factor(Time.x)), alpha = 0.8)+
  #scale_color_gradient("yellow", "green2", "purple4")+
  #scale_color_gradient(low = "yellow", mid = "green2",  high = "purple4", name = "Time") +
  #scale_color_gradient(low = "yellow", high = "purple4", name = "Time") +
  #scale_color_manual(values = time_colors) +  # cant get this color scheme to work
  geom_smooth()+
  geom_hline(yintercept = 16, linewidth = 2, col = "red")+
  geom_hline(yintercept = 10, linewidth = 20, col = "blue", alpha = 0.2)+
  geom_hline(yintercept = 8, linewidth = 2, col = "blue")+
  geom_hline(yintercept = 12, linewidth = 2, col = "blue")+
  theme_cowplot()+
  scale_y_continuous(breaks = c(-15, -10, -5, 0, 5, 10, 15, 20))+
  scale_x_date(breaks = "10 days", date_labels = "%Y-%m-%d") +  
  theme(axis.text.x = element_text(angle = 45, hjust = 1))+
  labs(x = "Date", y = "Stream Temperature (C)")
preds_plot4




ggsave(plot = preds_plot4, 
       "Figures/Historically predicted stream temps 2022.jpeg", 
       width = 30, 
       height = 15,
       units = "cm",
       dpi = 300)










HOBO.AIR <- read.csv( "Newdata/HOBO and air temp HOURLY.csv")

#Filter the observations down to just the last 20 years 
HOBO.AIR <- HOBO.AIR %>% 
  filter(between(Date, as.Date("2022-05-01"), as.Date("2022-09-30")))


HOBO.plot <- ggplot(HOBO.AIR, aes(x = as.Date(Date), y = Temp))+
  #geom_line()+
  geom_point(aes(col= factor(Hour)), alpha = 0.8)+
  #scale_color_gradient("yellow", "green2", "purple4")+
  #scale_color_gradient(low = "yellow", mid = "green2",  high = "purple4", name = "Time") +
  #scale_color_gradient(low = "yellow", high = "purple4", name = "Time") +
  #scale_color_manual(values = time_colors) +  # cant get this color scheme to work
  geom_smooth()+
  geom_hline(yintercept = 16, linewidth = 2, col = "red")+
  geom_hline(yintercept = 10, linewidth = 20, col = "blue", alpha = 0.2)+
  geom_hline(yintercept = 8, linewidth = 2, col = "blue")+
  geom_hline(yintercept = 12, linewidth = 2, col = "blue")+
  theme_cowplot()+
  scale_y_continuous(breaks = c(-15, -10, -5, 0, 5, 10, 15, 20))+
  scale_x_date(breaks = "10 days", date_labels = "%Y-%m-%d") +  
  theme(axis.text.x = element_text(angle = 45, hjust = 1))+
  labs(x = "Date", y = "Stream Temperature (C)")
HOBO.plot
















