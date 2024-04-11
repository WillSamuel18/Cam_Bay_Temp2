################################ Will Samuel ###################################
############# Cambridge Bay stream temperature data exploration ################
############################ Started on 2/20/2024 ##############################


library(tidyverse)
library(lubridate)
library(ggplot2)
library(cowplot)


setwd("C:/Users/npwil/OneDrive/Desktop/UAF Research Work/UAF Research Projects/Cam Bay Temp (Gilbert)/Cam_Bay_Temp")

Temp_daily <- read.csv("Newdata/Temp by day.csv")
Temp_daily_full <- read.csv("Newdata/Temp full time period.csv")
climate <- read.csv("Newdata/climate.daily.csv")
discharge <- read.csv("Data/daily_20240213T2226.csv")
















