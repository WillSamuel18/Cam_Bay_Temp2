################################ Will Samuel ###################################
################## Cambridge Bay stream temperature modeling ###################
############################ Started on 4/9/2024 ##############################


library(tidyverse) #for data manipulation
library(lubridate) #for data manipulation
library(data.table) #Changes format to help the analysis run quicker
library(ggplot2)  #for plotting
library(patchwork) #for making panels
library(viridis)  #For plotting color palettes
library(cowplot)  #for plotting
library(AICcmodavg) #for model statistics
library(rcompanion) #for pseudo R-squared
library(boot) #For cross validation

set.seed(1)  


setwd("C:/Users/npwil/OneDrive/Desktop/UAF Research Work/UAF Research Projects/Cam Bay Temp (Gilbert)/Cam_Bay_Temp2")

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
write.csv(temp.dat, "Newdata/Daily HOBO and climate data.csv")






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
  select(Year, MDD, temp_present) %>% 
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
  labs(x = "Air Temp (C)", y = "Water Temp (C)")

#Looks ok, let subset it to the summer season

temp.dat <- temp.dat %>%
 # mutate(DOY = yday(Date)) %>% 
  #rename(TEMP = MEAN_TEMPERATURE) %>% 
  #filter(!is.na(TEMP) & !is.na(Temp) & !is.na(discharge)) %>% 
  filter(between(as.Date(Date), as.Date(paste(year(Date), "-06-20", sep = "")), as.Date(paste(year(Date), "-9-15", sep = ""))))
  #filter(Temp > 0)





ggplot(temp.dat, aes(x = TEMP, y = Temp)) +
  geom_point(aes(col = DOY)) +
  geom_smooth() +  
  theme_cowplot()+
  labs(x = "Air Temp (C)", y = "Water Temp (C)")




#Compare different years with colors

p1<-ggplot(temp.dat, aes(x = TEMP, y = Temp, col = Date)) +
  scale_color_gradient(low = "red", high = "blue", ) +  # Continuous color scale
  geom_point(alpha = 0.5) +
  geom_smooth() +  
  theme_cowplot()+
  theme(legend.position = "bottom")+
  labs(x = "Air Temp (C)", y = "Water Temp (C)")
p1

p2<-ggplot(temp.dat, aes(x = DOY, y = Temp, col = Date)) +
  scale_color_gradient(low = "red", high = "blue", ) +  # Continuous color scale
  geom_point(alpha = 0.5) +
  geom_smooth() +  
  theme_cowplot()+
  theme(legend.position = "bottom")+
  labs(x = "DOY", y = "Water Temp (C)")
p2

p3<-ggplot(temp.dat, aes(x = discharge, y = Temp, col = Date)) +
  scale_color_gradient(low = "red", high = "blue", ) +  # Continuous color scale
  geom_point(alpha = 0.5) +
  geom_smooth() +  
  theme_cowplot()+
  theme(legend.position = "bottom")+
  labs(x = "Discharge (CMS)", y = "Water Temp (C)")
p3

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
nagelkerke(m3) #Nagelkerke  psuedo R2 is 0.479
accuracy(list(m3)) #Efron psuedo R2 is 0.477


m4 <- glm(Temp ~ TEMP + DOY, data = temp.dat)
summary(m4)
nagelkerke(m4) #Nagelkerke psuedo R2 is 0.666
accuracy(list(m4)) #Efron psuedo R2 is 0.664



TEMP <- temp.dat$TEMP
lag_function <- function (x) c(NA, x[1:(length(x)-1)])
TEMP_lag <- lag_function(TEMP)

temp.dat <- cbind(temp.dat, TEMP_lag)

temp.dat2 <- temp.dat[-c(1),]

m4.5 <- glm(Temp ~ TEMP_lag + DOY, data = temp.dat2)
summary(m4.5)
nagelkerke(m4.5) #Nagelkerke psuedo R2 is 0.645
accuracy(list(m4.5)) #Efron psuedo R2 is 0.642


#No longer including discharge
#m5 <- glm(Temp ~ TEMP + DOY + discharge, data = temp.dat)
#summary(m5)
#nagelkerke(m5) #Nagelkerke psuedo R2 is _____
#accuracy(list(m5)) #Efron psuedo R2 is _____



#Assess the models
#I think I'll use just the GLM's since that will have a better fit to the seasonal changes
models <- list(m3, m4, m4.5)
mod.names <- c("m3", "m4", "m4.5")

#calculate AIC of each model
aictab(cand.set = models, modnames = mod.names)
#Model selection based on AICc:

#K    AICc        Delta_AICc AICcWt Cum.Wt      LL
#m4   4 1029.53       0.00      1      1 -510.68
#m4.5 4 1040.72      11.19      0      1 -516.27
#m3   3 1131.62     102.09      0      1 -562.76
#m4.5 is performing the best with a 1 day temperature lag
#Looks like model 5 is performing the second best, so including air temp, DOY, and discharge all helps
#But, we decided that using m4 makes more sense since we get an extra ~40-50 years of back predicted stream temperature estimates. 
#Overall it looks like this has slightly lower R-squared, but the metrics below make it seem like it doesn't hurt the overall predictive accuracy all that much. 



#K fold cross validtion (library boot)
(cv.err.6 <- cv.glm(temp.dat, m4, K = 10)$delta)
#About 4.52% prediction error
(cv.err.6_2 <- cv.glm(temp.dat2, m4.5, K = 10)$delta)
#About 4.85% prediction error



#Predict with a GLM
preds <- data.frame(predict(m4, newdata = temp.dat, se.fit = TRUE))
head(preds)
preds2 <- data.frame(predict(m4.5, newdata = temp.dat, se.fit = TRUE))
preds2 <- preds2[-c(1),]

df <- m4$df.residual
df2 <- m4.5$df.residual


# Calculate the t-multiplier for 95% confidence interval
t_multiplier <- qt(0.975, df)
t_multiplier2 <- qt(0.975, df2)


# Calculate confidence intervals for predictions
preds$fit <- preds$fit  # Fitted values (predictions)
preds$lower <- preds$fit - t_multiplier * preds$se.fit  # Lower bound of CI
preds$upper <- preds$fit + t_multiplier * preds$se.fit  # Upper bound of CI

# Calculate confidence intervals for predictions
preds2$fit <- preds2$fit  # Fitted values (predictions)
preds2$lower <- preds2$fit - t_multiplier2 * preds2$se.fit  # Lower bound of CI
preds2$upper <- preds2$fit + t_multiplier2 * preds2$se.fit  # Upper bound of CI



mean(preds$upper - preds$lower) 
max(preds$upper - preds$lower) 
#Overall, these predictions have very tight CI's (mean 95% CI is 0.91 and max is 1.625)

mean(preds2$upper - preds2$lower) 
max(preds2$upper - preds2$lower) 
#Overall, these predictions have very tight CI's (mean 95% CI is 0.943 and max is 1.651)


temp.dat.preds <- cbind(temp.dat, preds)
head(temp.dat.preds)
temp.dat.preds2 <- cbind(temp.dat2, preds2)


RMSE = mean((temp.dat.preds$Temp - temp.dat.preds$fit)^2) %>% sqrt()
RMSE #Root Mean Square Error = 2.11 degrees C

RMSE2 = mean((temp.dat.preds2$Temp - temp.dat.preds2$fit)^2) %>% sqrt()
RMSE2 #Root Mean Square Error = 2.18 degrees C


MAE = mean(abs(temp.dat.preds$fit - temp.dat.preds$Temp))
MAE #mean absolute error = 1.695 degrees C

MAE2 = mean(abs(temp.dat.preds2$fit - temp.dat.preds2$Temp))
MAE2 #mean absolute error = 1.71 degrees C


# Create Q-Q plot
residuals <- resid(m4)
residuals2 <- resid(m4.5)

qqnorm(residuals)
qqline(residuals)

qqnorm(residuals2)
qqline(residuals2) #the lagged model performs worse across the board



ggplot(temp.dat.preds, aes(x = fit, y = Temp))+
  geom_point(alpha =0.4)+
  geom_smooth(linewidth = 1.5, col = "green3")+
  geom_smooth(linewidth = 1.5, method = "lm")+
  theme_cowplot()


ggplot(temp.dat.preds2, aes(x = fit, y = Temp))+
  geom_point(alpha =0.4)+
  geom_smooth(linewidth = 1.5, col = "green3")+
  geom_smooth(linewidth = 1.5, method = "lm")+
  theme_cowplot()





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
  filter(between(as.Date(Date), as.Date(paste(year(Date), "-06-20", sep = "")), as.Date(paste(year(Date), "-9-15", sep = "")))) %>% 
  filter(!is.na(TEMP))  #Removed about 400 days out of 32,642 without climate data





#Create the model
m4 <- glm(Temp ~ TEMP + DOY, data = temp.dat)

#Predict with it
preds <- data.frame(predict(m4, newdata = climate.daily, se.fit = TRUE))
head(preds)


preds.full <- cbind(climate.daily, preds)
head(preds.full)

preds.full$Date <- as.Date(preds.full$Date)
preds.full <- preds.full %>% rename(temp.fit = fit)
#preds.full <- preds.full[,-c(1,2)]


#Write the predictions
write.csv(preds.full, "Newdata/Daily full predictions M4.csv")



# Plot the predictions ----------------------------------------------------



#Read back in
preds.full <- fread("Newdata/Daily full predictions M4.csv") #Goes back to 1929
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
#Filter the observations down to just the last 50 years 
preds.unfiltered <- preds.filtered

preds_unfiltered_plot <- ggplot(preds.unfiltered, aes(x = as.Date(Date), y = temp.fit))+
  geom_line()+
  geom_hline(yintercept = 16, linewidth = 2, col = "red")+
  geom_hline(yintercept = 10, linewidth = 27, col = "blue", alpha = 0.3)+
  geom_hline(yintercept = 8, linewidth = 2, col = "blue")+
  geom_hline(yintercept = 12, linewidth = 2, col = "blue")+
  theme_cowplot()+
  scale_y_continuous(breaks = c(-15, -10, -5, 0, 5, 10, 15, 20))+
  scale_x_date(breaks = seq(as.Date("1929-01-01"), as.Date("2023-01-01"), by = "1 year"), 
               date_labels = "%Y") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))+
  labs(x = "Date", y = "Mean Stream Temperature (C)")
preds_unfiltered_plot




ggsave(plot = preds_unfiltered_plot, 
       "Figures/Historically predicted DAILY MEAN stream temps 1929-2023.jpeg", 
       width = 80, 
       height = 15,
       units = "cm",
       dpi = 300)















#Filter the observations down to just the last 50 years 
preds.filtered <- preds.filtered %>% 
  filter(between(Date, as.Date("1973-06-20"), as.Date("2023-09-15"))) 


# Convert "Date" variable to class "Date"
#preds.filtered$Date <-  as.Date(preds.filtered$Date, format = "%Y-%m-%d")

str(preds.filtered)

#preds.filtered$Date <- as.Date(preds.filtered$Date)


preds_plot <- ggplot(preds.filtered, aes(x = as.Date(Date), y = temp.fit))+
  geom_line()+
  geom_hline(yintercept = 16, linewidth = 2, col = "red")+
  geom_hline(yintercept = 10, linewidth = 30, col = "blue", alpha = 0.3)+
  geom_hline(yintercept = 8, linewidth = 2, col = "blue")+
  geom_hline(yintercept = 12, linewidth = 2, col = "blue")+
  theme_cowplot()+
  scale_y_continuous(breaks = c(-15, -10, -5, 0, 5, 10, 15, 20))+
  scale_x_date(breaks = seq(as.Date("1973-01-01"), as.Date("2023-01-01"), by = "1 year"), 
               date_labels = "%Y") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))+
  labs(x = "Date", y = "Mean Stream Temperature (C)")
preds_plot




ggsave(plot = preds_plot, 
       "Figures/Historically predicted DAILY MEAN stream temps 1973-2023.jpeg", 
       width = 60, 
       height = 15,
       units = "cm",
       dpi = 300)






#Filter the observations down to just the last 20 years 
preds.filtered2 <- preds.filtered %>% 
  filter(between(Date, as.Date("2003-06-20"), as.Date("2023-09-15"))) 


preds_plot2 <- ggplot(preds.filtered2, aes(x = as.Date(Date), y = temp.fit))+
  geom_line()+
  geom_hline(yintercept = 16, linewidth = 2, col = "red")+
  geom_hline(yintercept = 10, linewidth = 36, col = "blue", alpha = 0.3)+
  geom_hline(yintercept = 8, linewidth = 2, col = "blue")+
  geom_hline(yintercept = 12, linewidth = 2, col = "blue")+
  theme_cowplot()+
  scale_y_continuous(breaks = c(-15, -10, -5, 0, 5, 10, 15, 20))+
  scale_x_date(breaks = seq(as.Date("1973-01-01"), as.Date("2023-01-01"), by = "1 year"), 
               date_labels = "%Y") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))+
  labs(x = "Date", y = "Mean Stream Temperature (C)")
preds_plot2




ggsave(plot = preds_plot2, 
       "Figures/Historically predicted DAILY MEAN stream temps 2003-2023.jpeg", 
       width = 60, 
       height = 15,
       units = "cm",
       dpi = 300)





#Filter the observations down to just the last 20 years 
preds.filtered3 <- preds.filtered %>% 
  filter(between(Date, as.Date("2013-06-20"), as.Date("2023-09-15"))) 


preds_plot3 <- ggplot(preds.filtered3, aes(x = as.Date(Date), y = temp.fit))+
  geom_line()+
  geom_hline(yintercept = 16, linewidth = 2, col = "red")+
  geom_hline(yintercept = 10, linewidth = 36, col = "blue", alpha = 0.3)+
  geom_hline(yintercept = 8, linewidth = 2, col = "blue")+
  geom_hline(yintercept = 12, linewidth = 2, col = "blue")+
  theme_cowplot()+
  scale_y_continuous(breaks = c(-15, -10, -5, 0, 5, 10, 15, 20))+
  #scale_x_date(breaks = seq(as.Date("1973-01-01"), as.Date("2023-01-01"), by = "3 months"), 
  #             date_labels = "%Y-%m") +
  scale_x_date(breaks = "3 months", date_labels = "%Y-%B") +  # Set breaks to one month and format the labels as YYYY-MonthName
  theme(axis.text.x = element_text(angle = 45, hjust = 1))+
  labs(x = "Date", y = "Mean Stream Temperature (C)")
preds_plot3




ggsave(plot = preds_plot3, 
       "Figures/Historically predicted DAILY MEAN stream temps 2013-2023.jpeg", 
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
  rename("TEMP" = MAX_TEMPERATURE) %>% 
  mutate(Date = as.Date(Date)) %>% 
  mutate(DOY = yday(Date)) %>% 
  filter(between(as.Date(Date), as.Date(paste(year(Date), "-06-20", sep = "")), as.Date(paste(year(Date), "-9-15", sep = "")))) %>% 
  filter(!is.na(TEMP))  #Removed about 400 days out of 32,642 without climate data





#Create the model
m4 <- glm(Temp ~ TEMP + DOY, data = temp.dat)

#Predict with it
preds <- data.frame(predict(m4, newdata = climate.daily, se.fit = TRUE))
head(preds)


preds.full <- cbind(climate.daily, preds)
head(preds.full)

preds.full$Date <- as.Date(preds.full$Date)
preds.full <- preds.full %>% rename(temp.fit = fit)
#preds.full <- preds.full[,-c(1,2)]


#Write the predictions
write.csv(preds.full, "Newdata/Daily MAX Temp full predictions M4.csv")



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


#Filter the observations down to just the last 50 years 
preds.filtered <- preds.filtered %>% 
  filter(between(Date, as.Date("1973-05-01"), as.Date("2023-09-15"))) 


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
  scale_x_date(breaks = seq(as.Date("1973-01-01"), as.Date("2023-01-01"), by = "1 year"), 
               date_labels = "%Y") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))+
  labs(x = "Date", y = "Max Stream Temperature (C)")
preds_plot




ggsave(plot = preds_plot, 
       "Figures/Historically predicted DAILY MAX stream temps 1973-2023.jpeg", 
       width = 60, 
       height = 15,
       units = "cm",
       dpi = 300)






#Filter the observations down to just the last 20 years 
preds.filtered2 <- preds.filtered %>% 
  filter(between(Date, as.Date("2003-06-20"), as.Date("2023-09-15"))) 


preds_plot2 <- ggplot(preds.filtered2, aes(x = as.Date(Date), y = temp.fit))+
  geom_line()+
  geom_hline(yintercept = 16, linewidth = 2, col = "red")+
  geom_hline(yintercept = 10, linewidth = 30, col = "blue", alpha = 0.3)+
  geom_hline(yintercept = 8, linewidth = 2, col = "blue")+
  geom_hline(yintercept = 12, linewidth = 2, col = "blue")+
  theme_cowplot()+
  scale_y_continuous(breaks = c(-15, -10, -5, 0, 5, 10, 15, 20))+
  scale_x_date(breaks = seq(as.Date("1973-01-01"), as.Date("2023-01-01"), by = "1 year"), 
               date_labels = "%Y") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))+
  labs(x = "Date", y = "Max Stream Temperature (C)")
preds_plot2




ggsave(plot = preds_plot2, 
       "Figures/Historically predicted DAILY MAX stream temps 2003-2023.jpeg", 
       width = 60, 
       height = 15,
       units = "cm",
       dpi = 300)





#Filter the observations down to just the last 20 years 
preds.filtered3 <- preds.filtered %>% 
  filter(between(Date, as.Date("2013-06-20"), as.Date("2023-09-15"))) 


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
  filter(between(as.Date(Date), as.Date(paste(year(Date), "-05-01", sep = "")), as.Date(paste(year(Date), "-9-30", sep = ""))))


climate.daily <- fread("Newdata/climate.daily.csv")

climate.daily <- climate.daily %>% 
  rename("TEMP" = MIN_TEMPERATURE) %>% 
  mutate(Date = as.Date(Date)) %>% 
  mutate(DOY = yday(Date)) %>% 
  filter(between(as.Date(Date), as.Date(paste(year(Date), "-05-01", sep = "")), as.Date(paste(year(Date), "-9-30", sep = "")))) %>% 
  filter(!is.na(TEMP))  #Removed about 400 days out of 32,642 without climate data





#Create the model
m4 <- glm(Temp ~ TEMP + DOY, data = temp.dat)

#Predict with it
preds <- data.frame(predict(m4, newdata = climate.daily, se.fit = TRUE))
head(preds)


preds.full <- cbind(climate.daily, preds)
head(preds.full)

preds.full$Date <- as.Date(preds.full$Date)
preds.full <- preds.full %>% rename(temp.fit = fit)
#preds.full <- preds.full[,-c(1,2)]


#Write the predictions
write.csv(preds.full, "Newdata/Daily MAX Temp full predictions M4.csv")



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
               date_labels = "%Y") +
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
               date_labels = "%Y") +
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

preds.full <- fread("Newdata/Daily full predictions M4.csv") #Goes back to 1929
preds.max.full <- fread("Newdata/Daily MAX Temp full predictions M4.csv") #Goes back to 1929

preds.full <- preds.full[,-c(1,2)]
preds.max.full <- preds.full[,-c(1,2)]
#Looks like the full measurements start in 1946.
#preds.full <- preds.full %>% 
#  filter(LOCAL_YEAR > 1945)

#preds.max.full <- preds.max.full %>% 
#  filter(LOCAL_YEAR > 1945)

#There are also a bunch of missing measurements since 2016.... Might need to interpolate that.
#For now I'll just filter to year that have > 60 measurements (out of 88)

preds.full <- preds.full %>% 
  group_by(LOCAL_YEAR) %>%
  filter(n() >= 60) %>%
  ungroup()

preds.max.full <- preds.max.full %>% 
  group_by(LOCAL_YEAR) %>%
  filter(n() >= 60) %>%
  ungroup()


preds.full <- preds.full %>% 
  mutate(above_16 = ifelse(temp.fit >= 16, 1, 0),
         between_8_12 = ifelse(temp.fit >= 8 & temp.fit <= 12, 1, 0))

preds.max.full <- preds.max.full %>% 
  mutate(above_16 = ifelse(temp.fit >= 16, 1, 0))


obs_per_year <- preds.full %>%
  group_by(LOCAL_YEAR) %>%
  summarize(num_measurements = n(), 
            mean_temp = mean(temp.fit),
            median_temp = median(temp.fit),
            mean_above_16 = (sum(above_16)/num_measurements)*100, 
            mean_between_8_12 = (sum(between_8_12)/num_measurements)*100)
            
            #percent_days_above_16 = count(temp.fit > 16)/num_measurements)
print(n = 100, obs_per_year)
mean(obs_per_year$mean_temp) #7.005464
median(obs_per_year$median_temp) #6.94503
mean(obs_per_year$mean_between_8_12) #31.59657 % 
median(obs_per_year$mean_between_8_12) #31.81818 %




obs_per_year_max <- preds.max.full %>%
  group_by(LOCAL_YEAR) %>%
  summarize(num_measurements = n(), 
            max_temp = max(temp.fit),
            max_above_16 = (sum(above_16)/num_measurements)*100)
print(n = 100, obs_per_year_max)
max(obs_per_year_max$max_temp) # 17.91255
mean(obs_per_year_max$max_above_16) #0.147 %
median(obs_per_year_max$max_above_16) #0 %



maxes <- obs_per_year_max[,c(3,4)]
summary_table <- cbind(obs_per_year, maxes)
summary_table <- summary_table %>% 
  rename(percent_of_days_with_mean_above_16 = mean_above_16,
         percent_of_days_with_mean_between_8_12 = mean_between_8_12,
         percent_of_days_with_MAX_above_16 = max_above_16,)

write.csv(summary_table, "Newdata/Summary Table.csv")





stream_temp_trends <- ggplot()+
  geom_point(data = obs_per_year, aes(x = LOCAL_YEAR, y = mean_temp),
            fill = "black",alpha = 0.8, shape = 21, size = 3) +
  geom_smooth(data = obs_per_year, aes(x = LOCAL_YEAR, y = mean_temp), lwd = 2) +
  geom_point(data = obs_per_year_max, aes(x = LOCAL_YEAR, y = max_temp),#
             col = "darkred", fill = "darkred", alpha = 0.8, shape = 22, size = 3) +#
  geom_smooth(data = obs_per_year_max, aes(x = LOCAL_YEAR, y = max_temp), lwd = 2,
              col = "darkred") +
  scale_y_continuous(breaks = seq(4, 20, by = 2)) +
  scale_x_continuous(breaks = seq(1930, 2023, by = 5)) +
  labs(x = "Year", y = "Mean Summer Stream Temperature (predicted)") +
  theme_cowplot()

stream_temp_trends

#ggsave(plot = stream_temp_trends, 
#         "Figures/Historical trendline of mean summer stream temps.jpeg", 
#         width = 35, 
#         height = 12,
#         units = "cm",
#         dpi = 300)

ggsave(plot = stream_temp_trends, 
       "Figures/Historical trendline of mean and max summer stream temps.jpeg", 
       width = 30, 
       height = 20,
       units = "cm",
       dpi = 300)



# Apply the function to create a new column with MM-DD format
preds.full$MM_DD <- doy_to_date(preds.full$LOCAL_YEAR, preds.full$DOY)


annual_stream_temp_trends <- ggplot(preds.full, aes(x = DOY, y = temp.fit))+
  geom_point(size = 2, alpha = 0.2)+
  geom_smooth(aes(group = LOCAL_YEAR, color = LOCAL_YEAR), se = F)+
  scale_color_viridis(option="D", discrete = FALSE) +
  scale_y_continuous(breaks = seq(-5, 20, by = 2.5))+
  #scale_x_continuous(breaks = seq(1930, 2023, by = 5))+
  #scale_x_date(breaks = seq(as.Date("06-20"), as.Date("09-15"), by = "10 days"), 
  #             date_labels = "%m-%d") +
  labs(x = "Day of Year", y = "Daily Mean Stream Temperature (predicted)", color = "Year")+
  theme_cowplot()+
  theme(legend.position = c(0.62, 0.95),  # Adjust legend position as needed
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



