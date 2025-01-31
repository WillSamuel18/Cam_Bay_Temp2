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
library(zoo) #For lag functions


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

p3<-ggplot(temp.dat, aes(x = discharge, y = Temp, col = Date)) +
  scale_color_gradient(low = "red", high = "blue", ) +  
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
nagelkerke(m3) #Nagelkerke  psuedo R2 is 0.479, increased to 0.499 with 2024 data
accuracy(list(m3)) #Efron psuedo R2 is 0.477, increased to 0.498 with 2024 data


m4 <- glm(Temp ~ TEMP + DOY, data = temp.dat)
summary(m4)
nagelkerke(m4) #Nagelkerke psuedo R2 is 0.666, no change to 0.662 with 2024 data
accuracy(list(m4)) #Efron psuedo R2 is 0.664, decreased to 0.659 with 2024 data

#Create a 24 hour lag
str(temp.dat)
TEMP <- temp.dat$TEMP
lag_function <- function (x) c(NA, x[1:(length(x)-1)]) #24 hour lag
TEMP_lag_24h <- lag_function(TEMP)

temp.dat_lag <- cbind(temp.dat, TEMP_lag_24h)

temp.dat_lag <- temp.dat_lag[-c(1),]

m4.5 <- glm(Temp ~ TEMP_lag_24h + DOY, data = temp.dat_lag)
summary(m4.5)
nagelkerke(m4.5) #Nagelkerke psuedo R2 is 0.645, increased to 0.666 with 2024 data
accuracy(list(m4.5)) #Efron psuedo R2 is 0.642, increased to 0.66 with 2024 data



m5 <- glm(Temp ~ TEMP + TEMP_lag_24h + DOY, data = temp.dat_lag)
summary(m5)
nagelkerke(m5) #Nagelkerke psuedo R2 is 0.729
accuracy(list(m5)) #Efron psuedo R2 is 0.726
### Including both air temp (TEMP) and a 1 day lagged air temp seemed to help ###



#Create a prior 3 day temperature category
# Function to calculate the sum of the previous 3 days (72-hour sum)
lag_mean_3days <- function(x) {
  # Pad with NAs for the first two days, then calculate rolling sums
  c(NA, NA, rollapply(x, width = 3, FUN = mean, align = "right", fill = NA))
}

# Apply the lag_sum_2days function to TEMP
TEMP_lag_mean_3d <- lag_mean_3days(TEMP)

# Add the new column to the data
temp.dat_lag2 <- cbind(temp.dat, TEMP_lag_24h, TEMP_lag_mean_3d)

#temp.dat_lag2 <- temp.dat_lag2[complete.cases(temp.dat_lag2), ]
temp.dat_lag2 <- temp.dat_lag2[-c(1:4),]
temp.dat_lag2 <- temp.dat_lag2[-c(311),]


m6 <- glm(Temp ~ TEMP + TEMP_lag_24h + TEMP_lag_mean_3d + DOY, data = temp.dat_lag2)
summary(m6)
nagelkerke(m6) #Nagelkerke psuedo R2 is 0.792
accuracy(list(m6)) #Efron psuedo R2 is 0.789
### Including both air temp (TEMP) and a 1 day lagged air temp, and the 3 day prior avg seemed to help ###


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


Data_for_VIF <- temp.dat_lag  %>% 
  select(TEMP, TEMP_lag_24h, TEMP_lag_mean_3d, DOY)

Data_for_VIF <- Data_for_VIF %>% 
  mutate(across(everything(), as.numeric)) %>% 
  na.omit()

#Calculate using the other function
postVIF <- VIF(Data_for_VIF)
postVIF
#VIF
#TEMP           3.607712
#TEMP_lag_24h   4.677550
#TEMP_lagsum_3d 2.467695
#DOY            1.199847

#looks good, doesn't look like there is much multi-colinearity



#No longer including discharge....
#m5 <- glm(Temp ~ TEMP + DOY + discharge, data = temp.dat)
#summary(m5)
#nagelkerke(m5) #Nagelkerke psuedo R2 is _____
#accuracy(list(m5)) #Efron psuedo R2 is _____



#Assess the models
#I think I'll use just the GLM's since that will have a better fit to the seasonal changes
models <- list(m3, m4, m4.5, m5, m6)
mod.names <- c("m3", "m4", "m4.5", "m5", "m6")

#calculate AIC of each model
aictab(cand.set = models, modnames = mod.names)
#Model selection based on AICc:

#Model selection based on AICc:
  
#  K    AICc Delta_AICc AICcWt Cum.Wt      LL
#m6   6 1199.97       0.00      1      1 -593.85
#m5   5 1285.74      85.77      0      1 -637.77
#m4.5 4 1351.11     151.14      0      1 -671.49
#m4   4 1355.77     155.80      0      1 -673.82
#m3   3 1475.56     275.59      0      1 -734.74


#M6 performs the best, including a 24 hour lag and a 3 day moving average along with air temp and DOY

#Looks like old model 5 is performing the second best, so including air temp, DOY, and discharge all helps
#But, we decided that eliminating discharge makes more sense since we get an extra ~40-50 years of hindcasted stream temperature estimates. 
#Overall it looks like this has slightly lower R-squared, but the metrics below make it seem like it doesn't hurt the overall predictive accuracy all that much. 



#K fold cross validtion (library boot)
(cv.err.6 <- cv.glm(temp.dat, m4, K = 10)$delta)
#About 4.34% prediction error
(cv.err.6_2 <- cv.glm(temp.dat_lag, m4.5, K = 10)$delta)
#About 4.36% prediction error
(cv.err.6_3 <- cv.glm(temp.dat_lag2, m6, K = 10)$delta)
#About 2.74% prediction error


#Predict with a GLM
preds <- data.frame(predict(m4, newdata = temp.dat, se.fit = TRUE))
head(preds)
preds2 <- data.frame(predict(m4.5, newdata = temp.dat_lag, se.fit = TRUE))
preds3 <- data.frame(predict(m6, newdata = temp.dat_lag2, se.fit = TRUE))

df <- m4$df.residual
df2 <- m4.5$df.residual
df3 <- m6$df.residual


# Calculate the t-multiplier for 95% confidence interval
t_multiplier <- qt(0.975, df)
t_multiplier2 <- qt(0.975, df2)
t_multiplier3 <- qt(0.975, df3)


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
preds3$lower <- preds3$fit - t_multiplier2 * preds3$se.fit  # Lower bound of CI
preds3$upper <- preds3$fit + t_multiplier2 * preds3$se.fit  # Upper bound of CI



mean(preds$upper - preds$lower) 
max(preds$upper - preds$lower) 
#Overall, these predictions have very tight CI's (mean 95% CI is 0.77 and max is 1.359)

mean(preds2$upper - preds2$lower) 
max(preds2$upper - preds2$lower) 
#Overall, these predictions have very tight CI's (mean 95% CI is 0.77 and max is 1.836)

mean(preds3$upper - preds3$lower) 
max(preds3$upper - preds3$lower) 
#Overall, these predictions have very tight CI's (mean 95% CI is 0.79 and max is 2.058)


temp.dat.preds <- cbind(temp.dat, preds)
head(temp.dat.preds)
temp.dat.preds2 <- cbind(temp.dat_lag, preds2)
temp.dat.preds3 <- cbind(temp.dat_lag2, preds3)


RMSE = mean((temp.dat.preds$Temp - temp.dat.preds$fit)^2) %>% sqrt()
RMSE #Root Mean Square Error = 2.068 degrees C

RMSE2 = mean((temp.dat.preds2$Temp - temp.dat.preds2$fit)^2) %>% sqrt()
RMSE2 #Root Mean Square Error = 2.067 degrees C

RMSE3 = mean((temp.dat.preds3$Temp - temp.dat.preds3$fit)^2) %>% sqrt()
RMSE3 #Root Mean Square Error = 1.63 degrees C



MAE = mean(abs(temp.dat.preds$fit - temp.dat.preds$Temp))
MAE #mean absolute error = 1.657 degrees C

MAE2 = mean(abs(temp.dat.preds2$fit - temp.dat.preds2$Temp))
MAE2 #mean absolute error = 1.638 degrees C

MAE2 = mean(abs(temp.dat.preds3$fit - temp.dat.preds3$Temp))
MAE2 #mean absolute error = 1.29 degrees C

# Create Q-Q plot
residuals <- resid(m4)
residuals2 <- resid(m4.5)
residuals3 <- resid(m6)


qqnorm(residuals)
qqline(residuals)

qqnorm(residuals2)
qqline(residuals2) 

qqnorm(residuals3)
qqline(residuals3) 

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
lag_function <- function (x) c(NA, x[1:(length(x)-1)]) #24 hour lag
lag_mean_3days <- function(x) {
  # Pad with NAs for the first two days, then calculate rolling sums
  c(NA, NA, rollapply(x, width = 3, FUN = mean, align = "right", fill = NA))
}

TEMP <- temp.dat$TEMP

TEMP_lag_24h <- lag_function(TEMP)
TEMP_lag_mean_3d <- lag_mean_3days(TEMP)

# Add the new column to the data
temp.dat_lag2 <- cbind(temp.dat, TEMP_lag_24h, TEMP_lag_mean_3d)

#temp.dat_lag2 <- temp.dat_lag2[complete.cases(temp.dat_lag2), ]
temp.dat_lag2 <- temp.dat_lag2[-c(1:4),]
temp.dat_lag2 <- temp.dat_lag2[-c(311),]


m6 <- glm(Temp ~ TEMP + TEMP_lag_24h + TEMP_lag_mean_3d + DOY, data = temp.dat_lag2)
summary(m6)






#Predict with it
Climate_TEMP <- climate.daily$TEMP


TEMP_lag_24h <- lag_function(Climate_TEMP)
TEMP_lag_mean_3d <- lag_mean_3days(Climate_TEMP)

# Add the new column to the data
Climate_TEMP <- cbind(climate.daily, TEMP_lag_24h, TEMP_lag_mean_3d)

#temp.dat_lag2 <- temp.dat_lag2[complete.cases(temp.dat_lag2), ]
Climate_TEMP <- Climate_TEMP[-c(1:4),]
Climate_TEMP <- Climate_TEMP[-c(7535),]



preds <- data.frame(predict(m6, newdata = Climate_TEMP, se.fit = TRUE))
head(preds)


preds.full <- cbind(climate.daily, preds)
head(preds.full)

preds.full$Date <- as.Date(preds.full$Date)
preds.full <- preds.full %>% rename(temp.fit = fit)
#preds.full <- preds.full[,-c(1,2)]


#Write the predictions
write.csv(preds.full, "Newdata/Daily full predictions M6.csv")



# Plot the predictions ----------------------------------------------------



#Read back in
preds.full <- fread("Newdata/Daily full predictions M6.csv") #Goes back to 1929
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
  scale_x_date(breaks = seq(as.Date("1929-01-01"), as.Date("2025-01-01"), by = "1 year"), 
               date_labels = "%Y") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))+
  labs(x = "Date", y = "Mean Stream Temperature (C)")
preds_unfiltered_plot




ggsave(plot = preds_unfiltered_plot, 
       "Figures/Historically predicted DAILY MEAN stream temps 1929-2024.jpeg", 
       width = 80, 
       height = 15,
       units = "cm",
       dpi = 300)















#Filter the observations down to just the last 50 years 
preds.filtered <- preds.filtered %>% 
  filter(between(Date, as.Date("1973-06-20"), as.Date("2025-01-01"))) 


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
  scale_x_date(breaks = seq(as.Date("1973-01-01"), as.Date("2025-01-01"), by = "1 year"), 
               date_labels = "%Y") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))+
  labs(x = "Date", y = "Mean Stream Temperature (C)")
preds_plot




ggsave(plot = preds_plot, 
       "Figures/Historically predicted DAILY MEAN stream temps 1973-2024.jpeg", 
       width = 60, 
       height = 15,
       units = "cm",
       dpi = 300)






#Filter the observations down to just the last 20 years 
preds.filtered2 <- preds.filtered %>% 
  filter(between(Date, as.Date("2003-06-20"), as.Date("2025-01-01"))) 


preds_plot2 <- ggplot(preds.filtered2, aes(x = as.Date(Date), y = temp.fit))+
  geom_line()+
  geom_hline(yintercept = 16, linewidth = 2, col = "red")+
  geom_hline(yintercept = 10, linewidth = 36, col = "blue", alpha = 0.3)+
  geom_hline(yintercept = 8, linewidth = 2, col = "blue")+
  geom_hline(yintercept = 12, linewidth = 2, col = "blue")+
  theme_cowplot()+
  scale_y_continuous(breaks = c(-15, -10, -5, 0, 5, 10, 15, 20))+
  scale_x_date(breaks = seq(as.Date("1973-01-01"), as.Date("2025-01-01"), by = "1 year"), 
               date_labels = "%Y") +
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
  geom_line()+
  geom_hline(yintercept = 16, linewidth = 2, col = "red")+
  geom_hline(yintercept = 10, linewidth = 36, col = "blue", alpha = 0.3)+
  geom_hline(yintercept = 8, linewidth = 2, col = "blue")+
  geom_hline(yintercept = 12, linewidth = 2, col = "blue")+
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
  rename("TEMP" = MAX_TEMPERATURE) %>% 
  mutate(Date = as.Date(Date)) %>% 
  mutate(DOY = yday(Date)) %>% 
  filter(between(as.Date(Date), as.Date(paste(year(Date), "-06-20", sep = "")), as.Date(paste(year(Date), "-9-15", sep = "")))) %>% 
  filter(!is.na(TEMP))  #Removed about 400 days out of 32,642 without climate data





#Create the model
lag_function <- function (x) c(NA, x[1:(length(x)-1)]) #24 hour lag
lag_mean_3days <- function(x) {
  # Pad with NAs for the first two days, then calculate rolling sums
  c(NA, NA, rollapply(x, width = 3, FUN = mean, align = "right", fill = NA))
}

TEMP <- temp.dat$TEMP

TEMP_lag_24h <- lag_function(TEMP)
TEMP_lag_mean_3d <- lag_mean_3days(TEMP)

# Add the new column to the data
temp.dat_lag2 <- cbind(temp.dat, TEMP_lag_24h, TEMP_lag_mean_3d)

#temp.dat_lag2 <- temp.dat_lag2[complete.cases(temp.dat_lag2), ]
temp.dat_lag2 <- temp.dat_lag2[-c(1:4),]
temp.dat_lag2 <- temp.dat_lag2[-c(311),]


m6 <- glm(Temp ~ TEMP + TEMP_lag_24h + TEMP_lag_mean_3d + DOY, data = temp.dat_lag2)
summary(m6)






#Predict with it
Climate_TEMP <- climate.daily$TEMP


TEMP_lag_24h <- lag_function(Climate_TEMP)
TEMP_lag_mean_3d <- lag_mean_3days(Climate_TEMP)

# Add the new column to the data
Climate_TEMP <- cbind(climate.daily, TEMP_lag_24h, TEMP_lag_mean_3d)

#temp.dat_lag2 <- temp.dat_lag2[complete.cases(temp.dat_lag2), ]
Climate_TEMP <- Climate_TEMP[-c(1:4),]
Climate_TEMP <- Climate_TEMP[-c(7535),]



preds <- data.frame(predict(m6, newdata = Climate_TEMP, se.fit = TRUE))
head(preds)


preds.full <- cbind(climate.daily, preds)
head(preds.full)

preds.full$Date <- as.Date(preds.full$Date)
preds.full <- preds.full %>% rename(temp.fit = fit)
#preds.full <- preds.full[,-c(1,2)]


#Write the predictions
write.csv(preds.full, "Newdata/Daily MAX Temp full predictions M6.csv")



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
  scale_x_date(breaks = seq(as.Date("1973-01-01"), as.Date("2025-01-01"), by = "1 year"), 
               date_labels = "%Y") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))+
  labs(x = "Date", y = "Max Stream Temperature (C)")
preds_plot




ggsave(plot = preds_plot, 
       "Figures/Historically predicted DAILY MAX stream temps 1973-2024.jpeg", 
       width = 60, 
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
               date_labels = "%Y") +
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
  filter(between(as.Date(Date), as.Date(paste(year(Date), "-05-01", sep = "")), as.Date(paste(year(Date), "-9-30", sep = ""))))


climate.daily <- fread("Newdata/climate.daily.csv")

climate.daily <- climate.daily %>% 
  rename("TEMP" = MIN_TEMPERATURE) %>% 
  mutate(Date = as.Date(Date)) %>% 
  mutate(DOY = yday(Date)) %>% 
  filter(between(as.Date(Date), as.Date(paste(year(Date), "-05-01", sep = "")), as.Date(paste(year(Date), "-9-30", sep = "")))) %>% 
  filter(!is.na(TEMP))  #Removed about 400 days out of 32,642 without climate data




#Create the model
lag_function <- function (x) c(NA, x[1:(length(x)-1)]) #24 hour lag
lag_mean_3days <- function(x) {
  # Pad with NAs for the first two days, then calculate rolling sums
  c(NA, NA, rollapply(x, width = 3, FUN = mean, align = "right", fill = NA))
}

TEMP <- temp.dat$TEMP

TEMP_lag_24h <- lag_function(TEMP)
TEMP_lag_mean_3d <- lag_mean_3days(TEMP)

# Add the new column to the data
temp.dat_lag2 <- cbind(temp.dat, TEMP_lag_24h, TEMP_lag_mean_3d)

#temp.dat_lag2 <- temp.dat_lag2[complete.cases(temp.dat_lag2), ]
temp.dat_lag2 <- temp.dat_lag2[-c(1:4),]
temp.dat_lag2 <- temp.dat_lag2[-c(311),]


m6 <- glm(Temp ~ TEMP + TEMP_lag_24h + TEMP_lag_mean_3d + DOY, data = temp.dat_lag2)
summary(m6)






#Predict with it
Climate_TEMP <- climate.daily$TEMP


TEMP_lag_24h <- lag_function(Climate_TEMP)
TEMP_lag_mean_3d <- lag_mean_3days(Climate_TEMP)

# Add the new column to the data
Climate_TEMP <- cbind(climate.daily, TEMP_lag_24h, TEMP_lag_mean_3d)

#temp.dat_lag2 <- temp.dat_lag2[complete.cases(temp.dat_lag2), ]
Climate_TEMP <- Climate_TEMP[-c(1:4),]
Climate_TEMP <- Climate_TEMP[-c(7535),]



preds <- data.frame(predict(m6, newdata = Climate_TEMP, se.fit = TRUE))
head(preds)

preds.full <- cbind(climate.daily, preds)
head(preds.full)

preds.full$Date <- as.Date(preds.full$Date)
preds.full <- preds.full %>% rename(temp.fit = fit)
#preds.full <- preds.full[,-c(1,2)]


#Write the predictions
write.csv(preds.full, "Newdata/Daily MIN Temp full predictions M6.csv")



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

preds.full <- fread("Newdata/Daily full predictions M6.csv") #Goes back to 1929
preds.max.full <- fread("Newdata/Daily MAX Temp full predictions M6.csv") #Goes back to 1929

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
mean(obs_per_year$mean_temp, na.rm = TRUE) #6.82
median(obs_per_year$median_temp, na.rm = TRUE) #6.87
mean(obs_per_year$mean_between_8_12, na.rm = TRUE) #30.64 % 
median(obs_per_year$mean_between_8_12, na.rm = TRUE) #30.68 %




obs_per_year_max <- preds.max.full %>%
  group_by(LOCAL_YEAR) %>%
  summarize(num_measurements = n(), 
            max_temp = max(temp.fit),
            max_above_16 = (sum(above_16)/num_measurements)*100)
print(n = 100, obs_per_year_max)
max(obs_per_year_max$max_temp, na.rm = TRUE) # 17.90
mean(obs_per_year_max$max_above_16, na.rm = TRUE) #0.067 %
median(obs_per_year_max$max_above_16, na.rm = TRUE) #0 %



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





annual_stream_temp_trends <- ggplot(preds.full, aes(x = DOY, y = temp.fit))+
  geom_point(size = 2, alpha = 0.2)+
  geom_smooth(aes(group = LOCAL_YEAR, color = LOCAL_YEAR), se = F)+
  scale_color_viridis(option="D", discrete = FALSE, alpha = 0.5) +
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



