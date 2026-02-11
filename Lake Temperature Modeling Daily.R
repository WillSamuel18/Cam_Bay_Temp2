################################ Will Samuel ###################################
################### Cambridge Bay lake temperature modeling ####################
############################ Started on 2/10/2026 ##############################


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







