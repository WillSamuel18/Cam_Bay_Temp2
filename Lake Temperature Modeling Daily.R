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
#library(AICcmodavg) #for model statistics
library(rcompanion) #for pseudo R-squared
library(boot) #For cross validation
library(zoo) #For lag functions
library(relaimpo) #for R2 decomposition
library(MASS) #for backward selection
library(lme4) #for random effect modeling
library(MuMIn) #for linear mixed effect stats




set.seed(1)  



rm(list=ls(all=TRUE)) # clear the working environment


# Season window ----------------------------------------------------------
# One place to set the season used for model fitting, hindcasting, and summaries.
# (Previously the exploratory models used Jun 10-Oct 10, the final model Jun 20-Oct 10,
#  the MIN hindcast Jun 20-Sep 15, and the summaries Jun 20-Sep 15.)
season_start <- "06-20"
season_end   <- "10-10"

in_season <- function(d) {
  d <- as.Date(d)
  between(d, as.Date(paste0(year(d), "-", season_start)), as.Date(paste0(year(d), "-", season_end)))
}
#Dec 2026: in_season() is now only used by the summary sections. The models are fit to the 4 C open-water season below,
#and the summaries will switch to the 4 C season once we have the hindcast predictions.


# Open-water season: 4 C threshold (Dec 2026) -----------------------------
#The models are fit to the open-water season of each lake and year instead of a fixed calendar window.
#Season = first day the daily lake mean stays above 4 C (3 days in a row) to the last day before it stays below 4 C (3 days in a row).
#Why 4 C: under the ice these lakes warm up to ~2.3 C, so a 1-2 C threshold starts the season while the lake is still frozen.
#The 4 C crossings line up with ice-off and ice-on from the loggers (within ~1 week on average), 4 C is the temperature of
#maximum density of water (when the lakes turn over in spring and fall), and it's the threshold Matt suggested.
season_threshold <- 4

open_water_season <- function(df) {
  df %>%
    arrange(Lake, Date) %>%
    group_by(Lake, Year = year(Date)) %>%
    mutate(
      above = Temp > season_threshold,
      run_above = above & lead(above, 1, default = FALSE) & lead(above, 2, default = FALSE),    #first of 3 days in a row above 4 C
      run_below = !above & lead(!above, 1, default = FALSE) & lead(!above, 2, default = FALSE), #first of 3 days in a row below 4 C
      #Start: spring crossing before Aug 1, or the first day of data if the loggers went in after Jul 1 (season already going)
      Season_start = if (any(run_above & month(Date) < 8)) min(Date[run_above & month(Date) < 8]) else
        if (min(Date) >= as.Date(paste0(first(Year), "-07-01"))) min(Date) else as.Date(NA),
      #End: the day before the fall crossing after Aug 1, or the last day of data if the loggers came out before Nov 1
      Season_end = if (any(run_below & month(Date) >= 8)) min(Date[run_below & month(Date) >= 8]) - 1 else
        if (max(Date) <= as.Date(paste0(first(Year), "-10-31"))) max(Date) else as.Date(NA),
      Open_water = !is.na(Season_start) & !is.na(Season_end) & Date >= Season_start & Date <= Season_end
    ) %>%
    ungroup() %>%
    dplyr::select(-above, -run_above, -run_below, -Year)
}


#Hindcast predictions are made over a wider window so the 4 C season can be found in the predictions later
pred_start <- "05-15"
pred_end   <- "10-31"

in_pred_window <- function(d) {
  d <- as.Date(d)
  between(d, as.Date(paste0(year(d), "-", pred_start)), as.Date(paste0(year(d), "-", pred_end)))
}


#Flexible moving average, fast version (Dec 2026)
#Same rule as the old flex_avg (mean of the last max_window days if they all have data, otherwise the longest
#complete window down to 2 days), but it runs in seconds instead of 15+ minutes on the full air record.
#x needs to be one row per calendar day in date order (missing days as NA).
flex_avg_fast <- function(x, max_window) {
  out <- rep(NA_real_, length(x))
  for (w in 2:max_window) {
    m <- frollmean(x, w)            #NA if any day in the window is missing
    out <- ifelse(is.na(m), out, m) #a longer complete window replaces a shorter one
  }
  out
}



# Quick data prep ---------------------------------------------------------

lake.dat <- fread("Newdata/HOBO LAKE Temp by day.csv")
climate.daily <- fread("Newdata/climate.daily.csv")

lake.dat <- lake.dat[,-c(1)]
climate.daily <- climate.daily[,-c(1)]

lake.dat$Date <- as.Date(lake.dat$Date)
climate.daily$Date <- as.Date(climate.daily$Date)


#Flag the 4 C open-water season for each lake and year (see top of script)
lake.dat <- open_water_season(lake.dat)

lake.dat %>% 
  group_by(Lake, Year = year(Date)) %>% 
  summarise(Season_start = first(Season_start), Season_end = first(Season_end), Open_water_days = sum(Open_water), .groups = "drop") %>% 
  print(n = 50)


#Check the 4 C season against ice-off and ice-on (Dec 2026, Supplement S1)
#Ice dates come from the daily temperature cycle of one bottom logger per lake ("Temperature data cleaning.R").
#Spring: days from ice-off to the start of the 4 C season. Fall: days from ice-on to the fall 4 C crossing
#(the first of 3 days below 4 C, the day after the season ends). Positive = the 4 C date comes after the ice date.
ice_dates <- fread("Newdata/Lake ice dates from loggers.csv") %>%
  mutate(Ice_off = as.Date(Ice_off), Ice_on = as.Date(Ice_on))

season_vs_ice <- lake.dat %>%
  group_by(Lake, Year = year(Date)) %>%
  summarise(Season_start = first(Season_start), Season_end = first(Season_end), .groups = "drop") %>%
  inner_join(ice_dates, by = c("Lake", "Year")) %>%
  mutate(Spring_difference = as.numeric(Season_start - Ice_off),
         Fall_difference = as.numeric((Season_end + 1) - Ice_on))
season_vs_ice

season_vs_ice %>%
  summarise(Spring_n = sum(!is.na(Spring_difference)),
            Spring_mean = mean(Spring_difference, na.rm = TRUE), Spring_mean_abs = mean(abs(Spring_difference), na.rm = TRUE),
            Fall_n = sum(!is.na(Fall_difference)),
            Fall_mean = mean(Fall_difference, na.rm = TRUE), Fall_mean_abs = mean(abs(Fall_difference), na.rm = TRUE))


#How warm do the lakes get under the ice? (why a 1-2 C threshold would start the season too early)
#Warmest daily lake mean from Jan 1 to May 31, for lake-years with at least 100 days of data in that window
lake.dat %>%
  filter(month(Date) <= 5) %>%
  group_by(Lake, Year = year(Date)) %>%
  filter(n() >= 100) %>%
  summarise(Warmest_under_ice = max(Temp), .groups = "drop") %>%
  print() %>%
  summarise(Lowest = min(Warmest_under_ice), Highest = max(Warmest_under_ice))


#Air temperature lag and moving averages (Dec 2026)
#Computed by calendar date on the full air record, not just the days with lake data, so the averages are
#complete on the first day of the season too. Done once here and saved for the hindcast sections below.
air <- climate.daily %>%
  dplyr::select(Date, MEAN_TEMPERATURE, MAX_TEMPERATURE, MIN_TEMPERATURE) %>%
  complete(Date = seq(min(Date), max(Date), by = "1 day")) %>%
  arrange(Date) %>%
  mutate(TEMP_lag_24h        = lag(MEAN_TEMPERATURE),
         TEMP_3day_avg       = flex_avg_fast(MEAN_TEMPERATURE, 3),
         TEMP_flexible_avg7  = flex_avg_fast(MEAN_TEMPERATURE, 7),
         TEMP_flexible_avg10 = flex_avg_fast(MEAN_TEMPERATURE, 10),
         TEMP_flexible_avg15 = flex_avg_fast(MEAN_TEMPERATURE, 15),
         TEMP_flexible_avg20 = flex_avg_fast(MEAN_TEMPERATURE, 20),
         TEMP_flexible_avg30 = flex_avg_fast(MEAN_TEMPERATURE, 30),
         MAX_3day_avg        = flex_avg_fast(MAX_TEMPERATURE, 3),
         MAX_flexible_avg7   = flex_avg_fast(MAX_TEMPERATURE, 7),
         MAX_flexible_avg10  = flex_avg_fast(MAX_TEMPERATURE, 10),
         MAX_flexible_avg15  = flex_avg_fast(MAX_TEMPERATURE, 15),
         MAX_flexible_avg20  = flex_avg_fast(MAX_TEMPERATURE, 20),
         MAX_flexible_avg30  = flex_avg_fast(MAX_TEMPERATURE, 30),
         MIN_3day_avg        = flex_avg_fast(MIN_TEMPERATURE, 3),
         MIN_flexible_avg7   = flex_avg_fast(MIN_TEMPERATURE, 7),
         MIN_flexible_avg10  = flex_avg_fast(MIN_TEMPERATURE, 10),
         MIN_flexible_avg15  = flex_avg_fast(MIN_TEMPERATURE, 15),
         MIN_flexible_avg20  = flex_avg_fast(MIN_TEMPERATURE, 20),
         MIN_flexible_avg30  = flex_avg_fast(MIN_TEMPERATURE, 30)) %>%
  dplyr::select(-MEAN_TEMPERATURE, -MAX_TEMPERATURE, -MIN_TEMPERATURE)

climate.daily <- merge(climate.daily, air, by = "Date", all.x = TRUE)

#write.csv(climate.daily, "Newdata/climate.daily with moving averages.csv")
fwrite(climate.daily, "Newdata/climate.daily with moving averages.csv", row.names = TRUE, na = "NA", dateTimeAs = "write.csv")


# Air temperature index of the 4 C season (Dec 2026, Supplement S3) -------
#The water temperature models only work inside the open-water season (the DOY^2 term), so they can't tell us when the
#lakes crossed 4 C in past years. For the long-term record we use an air temperature index instead (Supplement S3 only):
#  Start = first day from about May 1 to Aug 15 (DOY 121-227) that the 15-day air average is 4 C or warmer
#  End   = first day from about Aug 1 to Nov 30 (DOY 213-334) that the 15-day air average drops below 4 C
#Check against the lake 4 C dates we observed. Only real crossings count: the logger was already in before the spring
#crossing, or still in after the fall crossing (fall date = first of the 3 days below 4 C = Season_end + 1).
#Leave-one-year-out: predicted lake date = air date + the average lag (lake date - air date) in the other years.
#Baseline to beat: the same date every year (the average lake date in the other years).

#Observed lake crossing dates (day of year)
lake_crossings <- lake.dat %>%
  group_by(Lake, Year = year(Date)) %>%
  summarise(Season_start = first(Season_start), Season_end = first(Season_end),
            First_data = min(Date), Last_data = max(Date), .groups = "drop") %>%
  mutate(Start_DOY = ifelse(!is.na(Season_start) & First_data < Season_start, yday(Season_start), NA),
         End_DOY   = ifelse(!is.na(Season_end) & Last_data > Season_end, yday(Season_end + 1), NA))
lake_crossings %>% summarise(Spring_crossings = sum(!is.na(Start_DOY)), Spring_years = n_distinct(Year[!is.na(Start_DOY)]),
                             Fall_crossings = sum(!is.na(End_DOY)), Fall_years = n_distinct(Year[!is.na(End_DOY)]))

#Air index dates for any threshold (uses the 15-day flexible air average from the section above)
air_season_dates <- function(threshold) {
  air %>%
    mutate(Year = year(Date), DOY = yday(Date)) %>%
    group_by(Year) %>%
    summarise(Air_start = DOY[which(DOY >= 121 & DOY <= 227 & TEMP_flexible_avg15 >= threshold)[1]],
              Air_end   = DOY[which(DOY >= 213 & DOY <= 334 & TEMP_flexible_avg15 < threshold)[1]], .groups = "drop")
}

#Leave-one-year-out errors (days): air date + average lag in the other years, and the same date every year
air_index_error <- function(obs, air_date, years) {
  sapply(seq_along(obs), function(i) {
    other <- years != years[i]
    obs[i] - (air_date[i] + mean(obs[other] - air_date[other]))
  })
}
same_date_error <- function(obs, years) sapply(seq_along(obs), function(i) obs[i] - mean(obs[years != years[i]]))

#Targets: the lake 4 C crossings, and ice-off/ice-on from the loggers (Ice dates from "Temperature data cleaning.R").
#For the fall we also tried lower air thresholds, since the lakes keep cooling for a while after the air drops below 4 C.
ice_doy <- ice_dates %>% mutate(Ice_off = yday(Ice_off), Ice_on = yday(Ice_on))
targets <- list("Spring: lake rises above 4 C" = list(d = lake_crossings, col = "Start_DOY", side = "Air_start", thresholds = 4),
                "Spring: ice-off (loggers)"    = list(d = ice_doy, col = "Ice_off", side = "Air_start", thresholds = 4),
                "Fall: lake drops below 4 C"   = list(d = lake_crossings, col = "End_DOY", side = "Air_end", thresholds = c(-2, 0, 2, 4)),
                "Fall: ice-on (loggers)"       = list(d = ice_doy, col = "Ice_on", side = "Air_end", thresholds = c(-2, 0, 2, 4)))
season_check <- list()
for (tn in names(targets)) {
  tg <- targets[[tn]]
  obs <- tg$d %>% filter(!is.na(.data[[tg$col]]))
  y <- obs[[tg$col]]
  season_check[[paste(tn, "null")]] <- data.frame(Target = tn, Lake_years = length(y), Years = n_distinct(obs$Year),
                                                  Method = "Same date every year", Mean_lake_DOY = mean(y), Mean_air_DOY = NA,
                                                  RMSE_days = sqrt(mean(same_date_error(y, obs$Year)^2)), r = NA)
  for (thr in tg$thresholds) {
    x <- (obs %>% left_join(air_season_dates(thr), by = "Year"))[[tg$side]]
    season_check[[paste(tn, thr)]] <- data.frame(Target = tn, Lake_years = length(y), Years = n_distinct(obs$Year),
                                                 Method = paste0("A: 15-day air average crosses ", thr, " C"),
                                                 Mean_lake_DOY = mean(y), Mean_air_DOY = mean(x),
                                                 RMSE_days = sqrt(mean(air_index_error(y, x, obs$Year)^2)), r = cor(y, x))
  }
}

#Option B for comparison: lake date ~ mean air temp over a fixed window before it (spring Jun 1-30, fall Aug 15-Sep 15),
#with a random intercept for lake. Leave-one-year-out the same way.
air_windows <- list(Start_DOY = c(152, 181), End_DOY = c(227, 258))
for (side in c("Start_DOY", "End_DOY")) {
  win <- air_windows[[side]]
  air_mean <- climate.daily %>% mutate(Year = year(Date), DOY = yday(Date)) %>% filter(DOY >= win[1] & DOY <= win[2]) %>%
    group_by(Year) %>% summarise(Air_window = mean(MEAN_TEMPERATURE, na.rm = TRUE))
  d <- lake_crossings %>% filter(!is.na(.data[[side]])) %>% left_join(air_mean, by = "Year") %>% mutate(y = .data[[side]])
  B_error <- c()
  for (yr in unique(d$Year)) {
    train <- filter(d, Year != yr); test <- filter(d, Year == yr)
    m <- if (n_distinct(train$Lake) > 1 & n_distinct(train$Year) > 2) lmer(y ~ Air_window + (1 | Lake), data = train) else lm(y ~ Air_window, data = train)
    B_error <- c(B_error, test$y - predict(m, newdata = test, allow.new.levels = TRUE))
  }
  print(summary(lmer(y ~ Air_window + (1 | Lake), data = d))$coefficients) #days per C of air temp in the window
  season_check[[paste(side, "B")]] <- data.frame(Target = ifelse(side == "Start_DOY", "Spring: lake rises above 4 C", "Fall: lake drops below 4 C"),
                                                 Lake_years = nrow(d), Years = n_distinct(d$Year),
                                                 Method = paste0("B: lake date ~ mean air ", ifelse(side == "Start_DOY", "Jun 1-30", "Aug 15-Sep 15"), " + lake"),
                                                 Mean_lake_DOY = mean(d$y), Mean_air_DOY = NA,
                                                 RMSE_days = sqrt(mean(B_error^2)), r = cor(d$y, d$Air_window))
}
season_check <- bind_rows(season_check) %>% arrange(Target)
rownames(season_check) <- NULL
season_check %>% mutate(across(where(is.numeric), ~ round(.x, 2)))
#write.csv(season_check, "Newdata/Air season index check.csv", row.names = FALSE)
fwrite(season_check, "Newdata/Air season index check.csv", row.names = FALSE, na = "NA", dateTimeAs = "write.csv")


#The index for 1949-2026 and its trends (days per decade)
air_season <- air_season_dates(4) %>% filter(Year >= 1949 & Year <= 2026) %>% mutate(Length = Air_end - Air_start)
#write.csv(air_season, "Newdata/Air 4 C season index.csv", row.names = FALSE)
fwrite(air_season, "Newdata/Air 4 C season index.csv", row.names = FALSE, na = "NA", dateTimeAs = "write.csv")
air_season_trends <- air_season %>%
  pivot_longer(c(Air_start, Air_end, Length), names_to = "Index", values_to = "Days") %>%
  group_by(Index) %>%
  summarise(Mean = mean(Days, na.rm = TRUE), Earliest_or_shortest = min(Days, na.rm = TRUE), Latest_or_longest = max(Days, na.rm = TRUE),
            #Per_decade = 10 * coef(lm(Days ~ Year))[[2]], p = summary(lm(Days ~ Year))$coefficients[2, 4])
            Per_decade = 10 * coef(lm(Days ~ Year))[[2]], t = summary(lm(Days ~ Year))$coefficients[2, 3],
            df = lm(Days ~ Year)$df.residual, p = summary(lm(Days ~ Year))$coefficients[2, 4])

#Option B's fall end over 1949-2026 for comparison (fit to all lake-years; years with at least 25 days of air temps in the
#window). Days_per_C = how many days later the lakes drop below 4 C for each 1 C warmer Aug 15-Sep 15
air_mean <- climate.daily %>% mutate(Year = year(Date), DOY = yday(Date)) %>% filter(DOY >= 227 & DOY <= 258) %>%
  group_by(Year) %>% summarise(Air_window = mean(MEAN_TEMPERATURE, na.rm = TRUE), n = sum(!is.na(MEAN_TEMPERATURE))) %>%
  filter(Year >= 1949 & Year <= 2026 & n >= 25)
B_fit <- lm(End_DOY ~ Air_window, data = lake_crossings %>% filter(!is.na(End_DOY)) %>% left_join(air_mean, by = "Year"))
air_mean$B_end <- predict(B_fit, newdata = air_mean)
air_season_trends <- bind_rows(air_season_trends,
  data.frame(Index = "B_end", Mean = mean(air_mean$B_end),
             Earliest_or_shortest = min(air_mean$B_end), Latest_or_longest = max(air_mean$B_end),
             #Per_decade = 10 * coef(lm(B_end ~ Year, data = air_mean))[[2]], p = summary(lm(B_end ~ Year, data = air_mean))$coefficients[2, 4],
             Per_decade = 10 * coef(lm(B_end ~ Year, data = air_mean))[[2]], t = summary(lm(B_end ~ Year, data = air_mean))$coefficients[2, 3],
             df = lm(B_end ~ Year, data = air_mean)$df.residual, p = summary(lm(B_end ~ Year, data = air_mean))$coefficients[2, 4],
             Days_per_C = coef(B_fit)[[2]]))
air_season_trends
#write.csv(air_season_trends, "Newdata/Air season index trends.csv", row.names = FALSE)
fwrite(air_season_trends, "Newdata/Air season index trends.csv", row.names = FALSE, na = "NA", dateTimeAs = "write.csv")


#temp.dat <- merge(lake.dat, climate.daily, by = c("Date"), all.x = TRUE)


#Need to add 30 days of lag for modeling
# Build a Date index that starts 31 days before the first lake date
date0 <- min(lake.dat$Date, na.rm = TRUE) - 31L
date1 <- max(lake.dat$Date, na.rm = TRUE)

date_index <- data.table(Date = seq(date0, date1, by = "day"))

# Join lake + climate onto the index (lake will be NA for the extra 31 days)
temp.dat <- merge(date_index, lake.dat, by = "Date", all.x = TRUE)
temp.dat <- merge(temp.dat, climate.daily, by = "Date", all.x = TRUE)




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
#write.csv(temp.dat, "Newdata/Daily HOBO LAKE and climate data.csv")
fwrite(temp.dat, "Newdata/Daily HOBO LAKE and climate data.csv", row.names = TRUE, na = "NA", dateTimeAs = "write.csv")







# Exploratory modeling -----------------------------------------------------

temp.dat <- fread("Newdata/Daily HOBO LAKE and climate data.csv")


ggplot(temp.dat, aes(x = TEMP, y = Temp)) +
  geom_point(aes(col =DOY)) +
  geom_smooth() +  
  theme_cowplot()+
  labs(x = "Air Temp (\u00B0C)", y = "Water Temp (\u00B0C)")



ggplot(temp.dat, aes(x = TEMP, y = Temp)) +
  geom_point(aes(col =Lake)) +
  geom_smooth() +  
  theme_cowplot()+
  labs(x = "Air Temp (\u00B0C)", y = "Water Temp (\u00B0C)")


ggplot(temp.dat, aes(x = TEMP, y = Temp)) +
  geom_point(aes(col = LOCAL_YEAR)) +
  geom_smooth() +  
  theme_cowplot()+
  labs(x = "Air Temp (\u00B0C)", y = "Water Temp (\u00B0C)")
#Looks ok, let subset it to the summer season

temp.dat <- temp.dat %>%
  # mutate(DOY = yday(Date)) %>% 
  #rename(TEMP = MEAN_TEMPERATURE) %>% 
  #filter(!is.na(TEMP) & !is.na(Temp) & !is.na(discharge)) %>% 
  filter(Open_water == TRUE) #4 C open-water season for each lake and year (Dec 2026, was in_season(Date))
#filter(Temp > 0)





ggplot(temp.dat, aes(x = TEMP, y = Temp)) +
  geom_point(aes(col = DOY)) +
  geom_smooth(method = "lm") +  
  theme_cowplot()+
  labs(x = "Air Temperature (\u00B0C)", y = "Water Temperature (\u00B0C)")+
  scale_color_gradient(low = "blue", high = "red") +  # Reversed colors
  theme(legend.position = c(0.07, 0.8))



ggplot(temp.dat, aes(x = TEMP, y = Temp)) +
  geom_point(aes(col = Lake)) +
  geom_smooth(method = "lm") +  
  theme_cowplot()+
  labs(x = "Air Temperature (\u00B0C)", y = "Water Temperature (\u00B0C)")+
  #scale_color_gradient(low = "blue", high = "red") +  # Reversed colors
  theme(legend.position = c(0.07, 0.8))




ggplot(temp.dat, aes(x = TEMP, y = Temp)) +
  geom_point(aes(col = LOCAL_YEAR)) +
  geom_smooth(method = "lm") +  
  theme_cowplot()+
  labs(x = "Air Temperature (\u00B0C)", y = "Water Temperature (\u00B0C)")+
  #scale_color_gradient(low = "blue", high = "red") +  # Reversed colors
  theme(legend.position = c(0.07, 0.8))
#It looks like the lake temp data is pretty randomly distributed...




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


panel <- p1+p2
panel


#ggsave(plot = panel, 
#       "Figures/daily LAKE temp relationships no discharge.jpeg", 
#       width = 20, 
#       height = 10,
#       units = "cm",
#       dpi = 300)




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
nagelkerke(m3) #Nagelkerke  psuedo R2 is 0.44. Summer R2 is 0.516
accuracy(list(m3)) #Efron psuedo R2 is 0.44. Summer R2 is 0.516


m4 <- glm(Temp ~ TEMP + DOY, data = temp.dat)
summary(m4)
nagelkerke(m4) #Nagelkerke psuedo R2 is 0.452. Summer R2 is 0.607
accuracy(list(m4)) #Efron psuedo R2 is 0.451. Summer R2 is 0.605


#Add Lake as factor (fixed effect). This is better for hind casting within this study area, but a random effect would be more appropriate for broader modeling outside of this study area
m4 <- glm(Temp ~ TEMP + DOY + Lake, data = temp.dat)
summary(m4)
nagelkerke(m4) #Nagelkerke psuedo R2 is 0.455. Summer is 0.609
accuracy(list(m4)) #Efron psuedo R2 is 0.453. Summer is 0.609
#Adding lake as a factor did not improve the model fit at all

#Try as a random effect
m4 <- lmer(Temp ~ TEMP + DOY + (1|Lake), data = temp.dat)
r.squaredGLMM(m4)  # Marginal R2 (fixed effects only) and Conditional R2 (fixed + random)
#Adding lake as a factor did not improve the model fit at all
#So lets move forward without adding those. 


# Add the lagged temp data ------------------------------------------------


# Start fresh from temp.dat
temp.dat_lag <- data.table(temp.dat)

#Dec 2026: the 24h lag and the 3-30 day moving averages now come from the full air record (Quick data prep section),
#by calendar date. Before, they were calculated within each lake on the in-season rows only, so they came up short
#at the start of the season and across gaps in the lake data.



#24 hr lag
m4.5 <- glm(Temp ~ TEMP_lag_24h + DOY, data = temp.dat_lag)
summary(m4.5)
nagelkerke(m4.5) #Nagelkerke pseudo R2 is 0.640. Summer is 0.814.
accuracy(list(m4.5)) #Efron pseudo R2 is 0.459. Summer is 0.658.

#Temp plus 24 hour lag
m5 <- glm(Temp ~ TEMP + TEMP_lag_24h + DOY, data = temp.dat_lag)
summary(m5)
nagelkerke(m5) #Nagelkerke pseudo R2 is 0.643. Summer is 0.825.
accuracy(list(m5)) #Efron pseudo R2 is 0.462. Summer is 0.678.

#Temp plus 3 day lag
m6.3 <- glm(Temp ~ TEMP + TEMP_3day_avg + DOY, data = temp.dat_lag)
summary(m6.3)
nagelkerke(m6.3) #Nagelkerke pseudo R2 is 0.646. Summer is 0.842.
accuracy(list(m6.3)) #Efron pseudo R2 is 0.467. Summer is 0.708.

#Temp plus 7 day lag
m6.flex7 <- glm(Temp ~ TEMP + TEMP_flexible_avg7 + DOY, data = temp.dat_lag)
summary(m6.flex7)
nagelkerke(m6.flex7) #Nagelkerke pseudo R2 is 0.655. Summer is 0.875.
accuracy(list(m6.flex7)) #Efron pseudo R2 is 0.482. Summer is 0.768.

#Temp plus 10 day lag
m6.flex10 <- glm(Temp ~ TEMP + TEMP_flexible_avg10 + DOY, data = temp.dat_lag)
summary(m6.flex10)
nagelkerke(m6.flex10) #Nagelkerke pseudo R2 is 0.660. Summer is 0.885.
accuracy(list(m6.flex10)) #Efron pseudo R2 is 0.489. Summer is 0.786.

#Temp plus 15 day lag
m6.flex15 <- glm(Temp ~ TEMP + TEMP_flexible_avg15 + DOY, data = temp.dat_lag)
summary(m6.flex15)
nagelkerke(m6.flex15) #Nagelkerke pseudo R2 is 0.665. Summer is 0.889.
accuracy(list(m6.flex15)) #Efron pseudo R2 is 0.496. Summer is 0.794.

#Temp plus 20 day lag
m6.flex20 <- glm(Temp ~ TEMP + TEMP_flexible_avg20 + DOY, data = temp.dat_lag)
summary(m6.flex20)
nagelkerke(m6.flex20) #Nagelkerke pseudo R2 is 0.668. Summer is 0.888.
accuracy(list(m6.flex20)) #Efron pseudo R2 is 0.501. Summer is 0.793.

#Temp plus 30 day lag
m6.flex30 <- glm(Temp ~ TEMP + TEMP_flexible_avg30 + DOY, data = temp.dat_lag)
summary(m6.flex30)
nagelkerke(m6.flex30) #Nagelkerke pseudo R2 is 0.671. Summer is 0.881.
accuracy(list(m6.flex30)) #Efron pseudo R2 is 0.505. Summer is 0.780.




#Backward selection using AIC
vars <- c("Temp","TEMP","TEMP_lag_24h","TEMP_3day_avg",
          "TEMP_flexible_avg7","TEMP_flexible_avg10","TEMP_flexible_avg15",
          "TEMP_flexible_avg20","TEMP_flexible_avg30","DOY")

datAIC <- temp.dat_lag %>%
  dplyr::select(all_of(vars)) %>%
  tidyr::drop_na()

m6.full <- glm(
  Temp ~ TEMP + TEMP_lag_24h + TEMP_3day_avg + TEMP_flexible_avg7 +
    TEMP_flexible_avg10 + TEMP_flexible_avg15 + TEMP_flexible_avg20 +
    TEMP_flexible_avg30 + DOY,
  data = datAIC
)

m6.backward <- stepAIC(m6.full, direction = "backward", trace = TRUE)
summary(m6.backward)
AIC(m6.full, m6.backward)


#Final selected model via backwards selection (For the full year timeframe)
m6.flexALL <- glm(Temp ~  TEMP_flexible_avg30 + DOY, data = temp.dat_lag)
summary(m6.flexALL)
nagelkerke(m6.flexALL) #0.671
accuracy(list(m6.flexALL)) #0.505



#Selected model via backwards selection (For the summer restricted timeframe)
m6.flexALL <- glm(Temp ~ TEMP_flexible_avg10 + TEMP_flexible_avg20 +
                    TEMP_flexible_avg30 + DOY, data = temp.dat_lag)
summary(m6.flexALL)
nagelkerke(m6.flexALL) #0.891
accuracy(list(m6.flexALL)) #0.798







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
  dplyr::select(TEMP, TEMP_lag_24h, TEMP_3day_avg, TEMP_flexible_avg7, 
                TEMP_flexible_avg10, TEMP_flexible_avg15, TEMP_flexible_avg20, 
                TEMP_flexible_avg30, DOY)

Data_for_VIF <- Data_for_VIF %>% 
  mutate(across(everything(), as.numeric)) %>% 
  na.omit()

#Calculate using the other function
postVIF <- VIF(Data_for_VIF)
postVIF
#VIF
#TEMP                 18.744436
#TEMP_lag_24h         46.065268
#TEMP_3day_avg       138.427595
#TEMP_flexible_avg7  155.578401
#TEMP_flexible_avg10 297.349898
#TEMP_flexible_avg15 454.443619
#TEMP_flexible_avg20 558.230438
#TEMP_flexible_avg30 190.558451
#DOY                   1.771541

#LOTS of multi-colinearity with this lake dataset, we will need to whittle down and only use 1 or 2. 

Data_for_VIF <- temp.dat_lag  %>% 
  dplyr::select(TEMP_flexible_avg10, TEMP_flexible_avg20, 
                TEMP_flexible_avg30, DOY)

Data_for_VIF <- Data_for_VIF %>% 
  mutate(across(everything(), as.numeric)) %>% 
  na.omit()

#Calculate using the other function
postVIF <- VIF(Data_for_VIF)
postVIF
#TEMP_flexible_avg10  44.333316
#TEMP_flexible_avg20 250.734634
#TEMP_flexible_avg30 176.052089
#DOY                   1.574636
#Still highly colinear


Data_for_VIF <- temp.dat_lag  %>% 
  dplyr::select(TEMP, TEMP_flexible_avg30, DOY)

Data_for_VIF <- Data_for_VIF %>% 
  mutate(across(everything(), as.numeric)) %>% 
  na.omit()

#Calculate using the other function
postVIF <- VIF(Data_for_VIF)
postVIF
#TEMP                6.198776
#TEMP_flexible_avg30 5.057695
#DOY                 1.629406



#Final model (For the summer restricted timeframe)
m6.flexFINAL <- glm(Temp ~ TEMP + TEMP_flexible_avg30 + DOY, data = temp.dat_lag)
summary(m6.flexFINAL)
nagelkerke(m6.flexFINAL) #0.881
accuracy(list(m6.flexFINAL)) #0.78



# Perform R² decomposition using the LMG method
relative_importance <- calc.relimp(m6.flexFINAL, type = "lmg", rela = TRUE)
print(relative_importance)
#Relative importance % (lmg)





#Assess the models
#I think I'll use just the GLM's since that will have a better fit to the seasonal changes
#models <- list(m3, m4, m4.5, m5, m6.3, m6.4, m6.5, m6.6, m6.7, m6.flex, m6.flexFINAL)
#mod.names <- c("m3", "m4", "m4.5", "m5", "m6.3", "m6.4", "m6.5", "m6.6", "m6.7", "m6.flex", "m6.flexFINAL")

#calculate AIC of each model
#aictab(cand.set = models, modnames = mod.names)
#Model selection based on AICc:




#Estimate error
#FIX (Nov 2026): cross-validate on the same rows the final model was fit to
#(previously used datAIC, which had different rows). delta = CV mean squared error (C^2); sqrt = CV RMSE (C)
cv_dat <- temp.dat_lag %>% dplyr::select(Temp, TEMP, TEMP_flexible_avg30, DOY) %>% tidyr::drop_na()
m6.flexFINAL.cv <- glm(Temp ~ TEMP + TEMP_flexible_avg30 + DOY, data = cv_dat)
cv.err.6_flex <- cv.glm(cv_dat, m6.flexFINAL.cv, K = 10)$delta
cv.err.6_flex
sqrt(cv.err.6_flex)
#RMSE = 2.039 degrees C




#Predict with a GLM
preds <- data.frame(predict(m6.flexFINAL, newdata = temp.dat_lag, se.fit = TRUE))
head(preds)


df <- m6.flexFINAL$df.residual

# Calculate the t-multiplier for 95% confidence interval
t_multiplier <- qt(0.975, df)


# Calculate confidence intervals for predictions
preds$fit <- preds$fit  # Fitted values (predictions)
preds$lower <- preds$fit - t_multiplier * preds$se.fit  # Lower bound of CI
preds$upper <- preds$fit + t_multiplier * preds$se.fit  # Upper bound of CI


mean(preds$upper - preds$lower, na.rm = TRUE) 
max(preds$upper - preds$lower, na.rm = TRUE) 
#Overall, these predictions have very tight CI's (mean 95% CI is 0.498 and max is 0.930)

temp.dat.preds <- cbind(temp.dat, preds)
head(temp.dat.preds)



RMSE = mean((temp.dat.preds$Temp - temp.dat.preds$fit)^2, na.rm = TRUE) %>% sqrt()
RMSE #Root Mean Square Error = 2.03 degrees C



MAE = mean(abs(temp.dat.preds$fit - temp.dat.preds$Temp), na.rm = TRUE)
MAE #mean absolute error = 1.57 degrees C





# Create Q-Q plot (FIX Nov 2026: was using m4 instead of the final model)
residuals <- resid(m6.flexFINAL)


qqnorm(residuals)
qqline(residuals)




ggplot(temp.dat.preds, aes(x = fit, y = Temp))+
  geom_point(alpha =0.4)+
  geom_smooth(linewidth = 1.5, col = "green3")+
  geom_smooth(linewidth = 1, method = "lm")+
  theme_cowplot()


# Find the suspicious high point
temp.dat.preds %>% filter(Temp > 20) %>% dplyr::select(Date, Lake, Temp, fit)

# Check points where Temp is high but fit is low
temp.dat.preds %>% filter(Temp > 15 & fit < 5) %>% dplyr::select(Date, Lake, Temp, fit)










# Model selection: window, season shape and lake term (Dec 2026) ----------
#Supplement S1, Tables S1.3 and S1.4. Three steps, each testing one question about what drives lake temperature:
#  Step 1. Which moving-average window? air + average + DOY + DOY^2 + (1|Lake), with no average or a 3, 7, 10, 15, 20 or 30-day average
#  Step 2. What shape does the season take? With the 15-day average: DOY only, or DOY + DOY^2 + average x DOY
#  Step 3. How should lake go in? With the 15-day average and DOY + DOY^2: no lake term, or lake as a fixed effect
#11 models for each of daily mean, max and min (33 total). The final model (15-day, DOY + DOY^2, random lake) is in Step 1.
#Each model is scored three ways:
#  AICc, with every model fit by maximum likelihood (REML = FALSE) so lmer and glm AICc values can be compared
#  Leave-one-year-out RMSE (LOYOCV): refit without each year, then predict that year (lake offsets included)
#  Leave-one-lake-out RMSE: refit without each lake, then predict it with no lake offset (= a lake outside the study).
#  Not possible for a fixed lake effect, because a left-out lake has no coefficient.

sel.dat <- fread("Newdata/Daily HOBO LAKE and climate data.csv") %>%
  mutate(Date = as.Date(Date), Year = year(Date)) %>%
  filter(Open_water == TRUE)

#All the candidate models have to be fit to the same days, so keep the days that have every air term (mean, max and min)
avg_windows <- c(3, 7, 10, 15, 20, 30)
air_terms <- c("TEMP", "MAX_TEMPERATURE", "MIN_TEMPERATURE",
               paste0(rep(c("TEMP", "MAX", "MIN"), each = length(avg_windows)),
                      ifelse(avg_windows == 3, "_3day_avg", paste0("_flexible_avg", avg_windows))))
sel.dat <- sel.dat %>% filter(if_all(all_of(air_terms), ~ !is.na(.x)))
nrow(sel.dat) #1,328 open-water lake-days

#Water and air temperature columns for each response
responses <- list(Mean = c(water = "Temp", air = "TEMP", avg_prefix = "TEMP"),
                  Max  = c(water = "Max_Temp", air = "MAX_TEMPERATURE", avg_prefix = "MAX"),
                  Min  = c(water = "Min_Temp", air = "MIN_TEMPERATURE", avg_prefix = "MIN"))

#The 11 candidate models (Window = 0 means no moving average)
candidates <- bind_rows(
  data.frame(Step = "1 Window", Window = c(0, 3, 7, 10, 15, 20, 30), DOY_form = "DOY + DOY^2", Lake_term = "Random"),
  data.frame(Step = "2 Season shape", Window = 15, DOY_form = c("DOY", "DOY + DOY^2 + avg x DOY"), Lake_term = "Random"),
  data.frame(Step = "3 Lake term", Window = 15, DOY_form = "DOY + DOY^2", Lake_term = c("None", "Fixed")))

#Build the model formula for one response and one candidate
make_formula <- function(resp, Window, DOY_form, Lake_term) {
  avg <- if (Window == 0) NA else if (Window == 3) paste0(resp["avg_prefix"], "_3day_avg") else paste0(resp["avg_prefix"], "_flexible_avg", Window)
  terms <- c(resp["air"], if (!is.na(avg)) avg, "DOY")
  if (DOY_form != "DOY") terms <- c(terms, "I(DOY^2)")
  if (DOY_form == "DOY + DOY^2 + avg x DOY") terms <- c(terms, paste0(avg, ":DOY"))
  if (Lake_term == "Fixed") terms <- c(terms, "Lake")
  if (Lake_term == "Random") terms <- c(terms, "(1 | Lake)")
  as.formula(paste(resp["water"], "~", paste(terms, collapse = " + ")))
}

#Fit with lmer for a random lake effect, otherwise glm. Both by maximum likelihood.
#lmer may say the predictors are on very different scales (DOY^2 is in the 10,000s). That's only a note, the fit is fine.
fit_model <- function(f, dat, Lake_term) {
  if (Lake_term == "Random") lmer(f, data = dat, REML = FALSE) else glm(f, data = dat)
}

#AICc = AIC with the small-sample correction (same as AICcmodavg::AICc and MuMIn::AICc)
AICc_value <- function(m) {
  ll <- logLik(m); k <- attr(ll, "df"); n <- nobs(m)
  -2 * as.numeric(ll) + 2 * k + 2 * k * (k + 1) / (n - k - 1)
}

lake_selection <- list()
for (r in names(responses)) {
  resp <- responses[[r]]
  for (i in seq_len(nrow(candidates))) {
    cand <- candidates[i, ]
    f <- make_formula(resp, cand$Window, cand$DOY_form, cand$Lake_term)
    m <- fit_model(f, sel.dat, cand$Lake_term)

    #Leave one year out (lake offsets included for random and fixed lake terms)
    loyo_error <- c()
    for (yr in sort(unique(sel.dat$Year))) {
      m_loyo <- fit_model(f, filter(sel.dat, Year != yr), cand$Lake_term)
      held_out <- filter(sel.dat, Year == yr)
      pred <- if (cand$Lake_term == "Random") predict(m_loyo, newdata = held_out, allow.new.levels = TRUE) else predict(m_loyo, newdata = held_out)
      loyo_error <- c(loyo_error, held_out[[resp["water"]]] - pred)
    }

    #Leave one lake out, predicted with no lake offset (not possible for a fixed lake effect)
    lolo_error <- c()
    if (cand$Lake_term != "Fixed") {
      for (lk in sort(unique(sel.dat$Lake))) {
        m_lolo <- fit_model(f, filter(sel.dat, Lake != lk), cand$Lake_term)
        held_out <- filter(sel.dat, Lake == lk)
        pred <- if (cand$Lake_term == "Random") predict(m_lolo, newdata = held_out, re.form = NA) else predict(m_lolo, newdata = held_out)
        lolo_error <- c(lolo_error, held_out[[resp["water"]]] - pred)
      }
    }

    lake_selection[[paste(r, i)]] <- data.frame(Response = r, cand, Formula = paste(deparse(f), collapse = ""),
                                                K = attr(logLik(m), "df"), AICc = AICc_value(m),
                                                RMSE_LOYO = sqrt(mean(loyo_error^2)),
                                                RMSE_new_lake = if (length(lolo_error) > 0) sqrt(mean(lolo_error^2)) else NA)
  }
}
lake_selection <- bind_rows(lake_selection) %>%
  group_by(Response) %>%
  mutate(Delta_AICc = AICc - min(AICc)) %>%
  ungroup()

lake_selection %>% dplyr::select(Response, Step, Window, DOY_form, Lake_term, Delta_AICc, RMSE_LOYO, RMSE_new_lake) %>%
  mutate(across(where(is.numeric), ~ round(.x, 3))) %>% print(n = 40)
#Lowest leave-one-year-out error for each response
lake_selection %>% group_by(Response) %>% slice_min(RMSE_LOYO, n = 2) %>% dplyr::select(Response, Window, DOY_form, Lake_term, RMSE_LOYO)

#write.csv(lake_selection, "Newdata/Lake model selection.csv", row.names = FALSE)
fwrite(lake_selection, "Newdata/Lake model selection.csv", row.names = FALSE, na = "NA", dateTimeAs = "write.csv")


#Fixed vs random lake effect: do they predict the study lakes differently? (Supplement S1)
#Same final form (15-day average, DOY + DOY^2), lake as a fixed effect vs a random intercept, both fit to all the data
fixed_vs_random <- list()
for (r in names(responses)) {
  resp <- responses[[r]]
  m_fixed  <- fit_model(make_formula(resp, 15, "DOY + DOY^2", "Fixed"), sel.dat, "Fixed")
  m_random <- fit_model(make_formula(resp, 15, "DOY + DOY^2", "Random"), sel.dat, "Random")
  difference <- predict(m_fixed) - predict(m_random) #random-effect predictions include each lake's offset
  fixed_vs_random[[r]] <- data.frame(Response = r, Mean_abs_difference = mean(abs(difference)), Max_abs_difference = max(abs(difference)))
}
bind_rows(fixed_vs_random)


# Stratification test (Dec 2026) ------------------------------------------
#Supplement S1. Matt's lake average mixes surface and bottom loggers, and the mix changes between years.
#If the lakes stratify, the average would shift with the share of surface loggers, so we add that share
#(from "Temperature data cleaning.R") to the final model and see if it helps.
logger_depths <- fread("Newdata/Lake logger depths by day.csv") %>% mutate(Date = as.Date(Date))

#How different are surface and bottom temps? Monthly average of surface minus bottom, on days with both
logger_depths %>%
  filter(!is.na(Top_temp) & !is.na(Bottom_temp)) %>%
  group_by(Lake, Month = month(Date)) %>%
  summarise(Surface_minus_bottom = mean(Top_temp - Bottom_temp), Days = n(), .groups = "drop") %>%
  filter(Month %in% 6:9)

strat.dat <- sel.dat %>%
  left_join(logger_depths %>% dplyr::select(Lake, Date, Top_share), by = c("Lake", "Date")) %>%
  mutate(Top_share = ifelse(is.na(Top_share), 0, Top_share)) #lakes with no surface loggers = 0

strat_test <- list()
for (r in names(responses)) {
  resp <- responses[[r]]
  f_final <- make_formula(resp, 15, "DOY + DOY^2", "Random")
  f_strat <- update(f_final, . ~ . + Top_share)
  for (f in list(f_final, f_strat)) {
    m <- lmer(f, data = strat.dat, REML = FALSE)
    loyo_error <- c()
    for (yr in sort(unique(strat.dat$Year))) {
      m_loyo <- lmer(f, data = filter(strat.dat, Year != yr), REML = FALSE)
      held_out <- filter(strat.dat, Year == yr)
      loyo_error <- c(loyo_error, held_out[[resp["water"]]] - predict(m_loyo, newdata = held_out, allow.new.levels = TRUE))
    }
    strat_test[[paste(r, length(strat_test))]] <- data.frame(Response = r, Model = ifelse("Top_share" %in% all.vars(f), "Final + surface share", "Final"),
                                                             Surface_share_coef = if ("Top_share" %in% names(fixef(m))) fixef(m)[["Top_share"]] else NA,
                                                             AICc = AICc_value(m), RMSE_LOYO = sqrt(mean(loyo_error^2)))
  }
}
strat_test <- bind_rows(strat_test)
strat_test
#A stratification effect would make the surface share positive (more surface loggers = warmer lake average).



# Predict back across the whole dataset  ----------------------------------


temp.dat <- fread("Newdata/Daily HOBO LAKE and climate data.csv")
temp.dat$Date <- as.Date(temp.dat$Date)

temp.dat <- temp.dat %>%
  filter(Open_water == TRUE) #4 C open-water season (Dec 2026)


# 2. The 30-day flexible moving average is already in the data (from the full air record, see Quick data prep)

temp.dat_lag <- data.table(temp.dat)


# --- 3. Refit the final model

#OLD final model (before Dec 2026), kept for reference
#m6.flexFINAL <- glm(Temp ~ TEMP + TEMP_flexible_avg30 + DOY, data = temp.dat_lag)
#summary(m6.flexFINAL)
#nagelkerke(m6.flexFINAL)        # pseudo R2 ~0.881
#accuracy(list(m6.flexFINAL))    # Efron pseudo R2 ~0.78

#FINAL model (Dec 2026): air + 15-day flexible average + DOY + DOY^2, with lake as a random effect.
#Model selection is in the "Model selection" section above (11 models for each response, Supplement S1).
#The random effect gives each lake its own offset (how much warmer or cooler it runs than the average lake).
#lmer may say the predictors are on very different scales (DOY^2 is in the 10,000s). That's only a note, the fit is fine.
m.lmerFINAL <- lmer(Temp ~ TEMP + TEMP_flexible_avg15 + DOY + I(DOY^2) + (1 | Lake), data = temp.dat_lag)
summary(m.lmerFINAL)
r.squaredGLMM(m.lmerFINAL)   #R2m = air and season only, R2c = with the lake offsets
ranef(m.lmerFINAL)           #lake offsets (C, relative to the average lake)

#Leave-one-year-out check: refit without each year, then predict that year (lake offsets included)
loyo_error <- c()
for (yr in sort(unique(year(temp.dat_lag$Date)))) {
  m_loyo <- lmer(formula(m.lmerFINAL), data = filter(temp.dat_lag, year(Date) != yr))
  held_out <- filter(temp.dat_lag, year(Date) == yr)
  loyo_error <- c(loyo_error, held_out$Temp - predict(m_loyo, newdata = held_out, allow.new.levels = TRUE))
}
sqrt(mean(loyo_error^2, na.rm = TRUE)) #held-out-year RMSE (C)


# --- 4. Load and prep the full climate record

#Dec 2026: read the climate record with the moving averages already calculated on the full air record (Quick data prep),
#then filter to the prediction window. Before, the 30-day average was calculated after filtering to the season, so it
#was short at the start of every season, and it took 15+ minutes to run.
climate.daily <- fread("Newdata/climate.daily with moving averages.csv")

climate.daily <- climate.daily %>%
  rename("TEMP" = MEAN_TEMPERATURE) %>%
  mutate(Date = as.Date(Date),
         DOY  = yday(Date)) %>%
  filter(in_pred_window(Date)) %>% #wider window (May 15 - Oct 31) so the 4 C season can be found in the predictions
  filter(!is.na(TEMP) & !is.na(TEMP_flexible_avg15))


# --- 6. Predict across the full climate record, once for each study lake and once for the average lake

#Dec 2026: each study lake gets its own offset from the random effect. "AverageLake" isn't in the training
#data, so allow.new.levels = TRUE gives it no offset (this is the equation for lakes outside this study).
lake_names <- c(sort(unique(temp.dat_lag$Lake)), "AverageLake")
climate.lakes <- tidyr::expand_grid(climate.daily, Lake = lake_names)

preds <- data.frame(fit = predict(m.lmerFINAL, newdata = climate.lakes, allow.new.levels = TRUE))

#Standard error of the fitted line (fixed effects only), the same as se.fit from a glm
X <- model.matrix(~ TEMP + TEMP_flexible_avg15 + DOY + I(DOY^2), data = climate.lakes)
preds$se.fit <- sqrt(rowSums((X %*% as.matrix(vcov(m.lmerFINAL))) * X))
head(preds)

preds.full <- cbind(climate.lakes, preds)
preds.full <- preds.full %>% rename(temp.fit = fit)
preds.full <- preds.full %>% mutate(temp.fit = ifelse(temp.fit < 0, 0, temp.fit)) #zero floor, like the stream

hist(preds.full$temp.fit, breaks = 50)

# Write the predictions
#write.csv(preds.full, "Newdata/Daily Lake full predictions M6.flexFINAL.csv")
fwrite(preds.full, "Newdata/Daily Lake full predictions M6.flexFINAL.csv", row.names = TRUE, na = "NA", dateTimeAs = "write.csv")

str(preds.full)

# Plot model predictors 

p1 <- ggplot(temp.dat_lag, aes(x = TEMP, y = Temp)) +
  geom_point(size = 1) +
  geom_smooth() +
  theme_cowplot() +
  labs(x = "Air Temperature (\u00B0C)", y = "Water Temperature (\u00B0C)") +
  theme(legend.position = c(0.07, 0.8))

p2 <- ggplot(temp.dat_lag, aes(x = DOY, y = Temp)) +
  geom_point(size = 1) +
  geom_smooth() +
  theme_cowplot() +
  labs(x = "Day of year", y = "") +
  theme(legend.position = c(0.07, 0.8))

p3 <- ggplot(temp.dat_lag, aes(x = TEMP_flexible_avg15, y = Temp)) +
  geom_point(size = 1) +
  geom_smooth() +
  theme_cowplot() +
  labs(x = "15-Day Moving Average (\u00B0C)", y = "") +
  theme(legend.position = c(0.07, 0.8))

model_predictors <- p1 + p3 + p2
model_predictors

#ggsave(plot = model_predictors,
#       "Figures/model_predictors_LAKE.jpeg",
#       width = 30, height = 10, units = "cm", dpi = 300)


# Plot the predictions ---------------------------------------------------------

# Read back in
preds.full <- fread("Newdata/Daily Lake full predictions M6.flexFINAL.csv")
preds.full <- preds.full[, -c(1, 2)]

#Dec 2026: plot the average lake for now (the study lakes are the same line shifted up or down by their offset)
preds.full <- preds.full %>% filter(Lake == "AverageLake")

# Expand to a continuous hourly date spine so gaps appear in line plots
preds.full$Date <- as.Date(preds.full$Date, format = "%Y-%m-%d")

date_range <- range(preds.full$Date)
min_date   <- as.Date(floor_date(date_range[1]))
max_date   <- as.Date(ceiling_date(date_range[2]))

Date_spine <- data.frame(
  Date_Time = seq(as.POSIXct(min_date), as.POSIXct(max_date), by = "hour")
) %>%
  mutate(Date = format(Date_Time, "%Y-%m-%d"),
         Time = format(Date_Time, "%H:%M"))

preds.full <- preds.full %>%
  mutate(Date = format(Date, "%Y-%m-%d"))

preds.filtered <- merge(Date_spine, preds.full, by = "Date", all = TRUE)


# Full historical record
preds.unfiltered <- preds.filtered

preds_unfiltered_plot <- ggplot(preds.unfiltered, aes(x = as.Date(Date), y = temp.fit)) +
  geom_hline(yintercept = 16, linewidth = 2, col = "red") +
  geom_hline(yintercept = 10, linewidth = 27, col = "blue", alpha = 0.3) +
  geom_hline(yintercept = 8,  linewidth = 2, col = "blue") +
  geom_hline(yintercept = 12, linewidth = 2, col = "blue") +
  geom_line() +
  theme_cowplot() +
  scale_y_continuous(breaks = c(-15, -10, -5, 0, 5, 10, 15, 20)) +
  scale_x_date(breaks   = seq(as.Date("1929-01-01"), as.Date("2026-01-01"), by = "1 year"),
               date_labels = "%Y", expand = c(0.01, 0.01)) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(x = "Date", y = "Mean Daily Lake Temperature (\u00B0C)")
preds_unfiltered_plot

#ggsave(plot = preds_unfiltered_plot,
#       "Figures/Historically predicted DAILY MEAN lake temps 1929-2025.jpeg",
#       width = 80, height = 15, units = "cm", dpi = 300)


# Last ~75 years
preds.filtered <- preds.filtered %>%
  filter(between(Date, as.Date("1949-06-20"), as.Date("2026-01-01")))

preds_plot <- ggplot(preds.filtered, aes(x = as.Date(Date), y = temp.fit)) +
  geom_hline(yintercept = 16, linewidth = 2, col = "red") +
  geom_hline(yintercept = 10, linewidth = 30, col = "blue", alpha = 0.3) +
  geom_hline(yintercept = 8,  linewidth = 2, col = "blue") +
  geom_hline(yintercept = 12, linewidth = 2, col = "blue") +
  geom_line() +
  theme_cowplot() +
  scale_y_continuous(breaks = c(-15, -10, -5, 0, 5, 10, 15, 20)) +
  scale_x_date(breaks   = seq(as.Date("1949-01-01"), as.Date("2026-01-01"), by = "1 year"),
               date_labels = "%Y", expand = c(0.01, 0.01)) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(x = "Year", y = "Mean Daily Lake Temperature (\u00B0C)")
preds_plot

ggsave(plot = preds_plot,
      "Figures/Historically predicted DAILY MEAN lake temps 1949-2025.jpeg",
       width = 70, height = 15, units = "cm", dpi = 300)


# Last ~20 years
preds.filtered2 <- preds.filtered %>%
  filter(between(Date, as.Date("2003-06-20"), as.Date("2026-01-01")))

preds_plot2 <- ggplot(preds.filtered2, aes(x = as.Date(Date), y = temp.fit)) +
  geom_hline(yintercept = 16, linewidth = 2, col = "red") +
  geom_hline(yintercept = 10, linewidth = 36, col = "blue", alpha = 0.3) +
  geom_hline(yintercept = 8,  linewidth = 2, col = "blue") +
  geom_hline(yintercept = 12, linewidth = 2, col = "blue") +
  geom_line() +
  theme_cowplot() +
  scale_y_continuous(breaks = c(-15, -10, -5, 0, 5, 10, 15, 20)) +
  scale_x_date(breaks   = seq(as.Date("2003-01-01"), as.Date("2026-01-01"), by = "1 year"),
               date_labels = "%Y", expand = c(0.01, 0.01)) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(x = "Date", y = "Mean Daily Lake Temperature (\u00B0C)")
preds_plot2

#ggsave(plot = preds_plot2,
#       "Figures/Historically predicted DAILY MEAN lake temps 2003-2025.jpeg",
#       width = 60, height = 15, units = "cm", dpi = 300)


# Last ~10 years (monthly x-axis labels)
preds.filtered3 <- preds.filtered %>%
  filter(between(Date, as.Date("2013-06-20"), as.Date("2026-01-01")))

preds_plot3 <- ggplot(preds.filtered3, aes(x = as.Date(Date), y = temp.fit)) +
  geom_hline(yintercept = 16, linewidth = 2, col = "red") +
  geom_hline(yintercept = 10, linewidth = 36, col = "blue", alpha = 0.3) +
  geom_hline(yintercept = 8,  linewidth = 2, col = "blue") +
  geom_hline(yintercept = 12, linewidth = 2, col = "blue") +
  geom_line() +
  theme_cowplot() +
  scale_y_continuous(breaks = c(-15, -10, -5, 0, 5, 10, 15, 20)) +
  scale_x_date(breaks = "3 months", date_labels = "%Y-%B") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(x = "Date", y = "Mean Daily Lake Temperature (\u00B0C)")
preds_plot3

ggsave(plot = preds_plot3,
       "Figures/Historically predicted DAILY MEAN lake temps 2013-2025.jpeg",
       width = 60, height = 15, units = "cm", dpi = 300)




# Repeat the prediction process with daily MAX temperatures --------------------


# --- 1. Reload and prep the HOBO training data

temp.dat <- fread("Newdata/Daily HOBO LAKE and climate data.csv")
temp.dat$Date <- as.Date(temp.dat$Date)

temp.dat <- temp.dat %>%
  filter(Open_water == TRUE) #4 C open-water season (Dec 2026)


# --- 2. 15-day flexible moving average of MAX_TEMPERATURE (from the full air record, see Quick data prep)

temp.dat_lag <- data.table(temp.dat)
#temp.dat_lag$TEMP_flexible_avg30 <- temp.dat_lag$MAX_flexible_avg30 #old final model
temp.dat_lag$TEMP_flexible_avg15 <- temp.dat_lag$MAX_flexible_avg15


# --- 3. Refit the final MAX model

#OLD final model (before Dec 2026), kept for reference
#m6.flexFINAL.max <- glm(Max_Temp ~ MAX_TEMPERATURE + TEMP_flexible_avg30 + DOY, data = temp.dat_lag)
#summary(m6.flexFINAL.max)
#nagelkerke(m6.flexFINAL.max)
#accuracy(list(m6.flexFINAL.max))

#FINAL MAX model (Dec 2026): same form as the mean model, with lake as a random effect
m.lmerFINAL.max <- lmer(Max_Temp ~ MAX_TEMPERATURE + TEMP_flexible_avg15 + DOY + I(DOY^2) + (1 | Lake), data = temp.dat_lag)
summary(m.lmerFINAL.max)
r.squaredGLMM(m.lmerFINAL.max)   #R2m = air and season only, R2c = with the lake offsets
ranef(m.lmerFINAL.max)           #lake offsets (C, relative to the average lake)

#Leave-one-year-out check
loyo_error <- c()
for (yr in sort(unique(year(temp.dat_lag$Date)))) {
  m_loyo <- lmer(formula(m.lmerFINAL.max), data = filter(temp.dat_lag, year(Date) != yr))
  held_out <- filter(temp.dat_lag, year(Date) == yr)
  loyo_error <- c(loyo_error, held_out$Max_Temp - predict(m_loyo, newdata = held_out, allow.new.levels = TRUE))
}
sqrt(mean(loyo_error^2, na.rm = TRUE)) #held-out-year RMSE (C)


# --- 4. Load and prep the full climate record

#Dec 2026: moving averages from the full air record (Quick data prep), then filter to the prediction window
climate.daily <- fread("Newdata/climate.daily with moving averages.csv")

climate.daily <- climate.daily %>%
  mutate(Date = as.Date(Date),
         DOY  = yday(Date)) %>%
  filter(in_pred_window(Date)) %>% #wider window (May 15 - Oct 31) so the 4 C season can be found in the predictions
  filter(!is.na(MAX_TEMPERATURE) & !is.na(MAX_flexible_avg15))

# --- 5. 15-day flexible moving average of MAX_TEMPERATURE (already calculated on the full air record)
#climate.daily$TEMP_flexible_avg30 <- climate.daily$MAX_flexible_avg30 #old final model
climate.daily$TEMP_flexible_avg15 <- climate.daily$MAX_flexible_avg15


# --- 6. Predict across the full climate record, once for each study lake and once for the average lake

lake_names <- c(sort(unique(temp.dat_lag$Lake)), "AverageLake")
climate.lakes <- tidyr::expand_grid(climate.daily, Lake = lake_names)

preds <- data.frame(fit = predict(m.lmerFINAL.max, newdata = climate.lakes, allow.new.levels = TRUE))

#Standard error of the fitted line (fixed effects only), the same as se.fit from a glm
X <- model.matrix(~ MAX_TEMPERATURE + TEMP_flexible_avg15 + DOY + I(DOY^2), data = climate.lakes)
preds$se.fit <- sqrt(rowSums((X %*% as.matrix(vcov(m.lmerFINAL.max))) * X))
head(preds)

preds.full <- cbind(climate.lakes, preds)
preds.full <- preds.full %>% rename(temp.fit = fit)
preds.full <- preds.full %>% mutate(temp.fit = ifelse(temp.fit < 0, 0, temp.fit)) #zero floor, like the stream

hist(preds.full$temp.fit, breaks = 50)

#write.csv(preds.full, "Newdata/Daily MAX Lake full predictions M6.flexFINAL.csv")
fwrite(preds.full, "Newdata/Daily MAX Lake full predictions M6.flexFINAL.csv", row.names = TRUE, na = "NA", dateTimeAs = "write.csv")

str(preds.full)


# --- 7. Plot the predictions

preds.full <- fread("Newdata/Daily MAX Lake full predictions M6.flexFINAL.csv")
preds.full <- preds.full[, -c(1, 2)]

#Dec 2026: plot the average lake for now (the study lakes are the same line shifted up or down by their offset)
preds.full <- preds.full %>% filter(Lake == "AverageLake")

preds.full$Date <- as.Date(preds.full$Date, format = "%Y-%m-%d")

date_range <- range(preds.full$Date)
min_date   <- as.Date(floor_date(date_range[1]))
max_date   <- as.Date(ceiling_date(date_range[2]))

Date_spine <- data.frame(
  Date_Time = seq(as.POSIXct(min_date), as.POSIXct(max_date), by = "hour")
) %>%
  mutate(Date = format(Date_Time, "%Y-%m-%d"),
         Time = format(Date_Time, "%H:%M"))

preds.full <- preds.full %>%
  mutate(Date = format(Date, "%Y-%m-%d"))

preds.filtered <- merge(Date_spine, preds.full, by = "Date", all = TRUE)


# Full historical record
preds.unfiltered <- preds.filtered

preds_unfiltered_plot <- ggplot(preds.unfiltered, aes(x = as.Date(Date), y = temp.fit)) +
  geom_hline(yintercept = 16, linewidth = 2, col = "red") +
  geom_hline(yintercept = 10, linewidth = 27, col = "blue", alpha = 0.3) +
  geom_hline(yintercept = 8,  linewidth = 2, col = "blue") +
  geom_hline(yintercept = 12, linewidth = 2, col = "blue") +
  geom_line() +
  theme_cowplot() +
  scale_y_continuous(breaks = c(-15, -10, -5, 0, 5, 10, 15, 20, 25)) +
  scale_x_date(breaks   = seq(as.Date("1929-01-01"), as.Date("2026-01-01"), by = "1 year"),
               date_labels = "%Y", expand = c(0.01, 0.01)) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(x = "Date", y = "Max Daily Lake Temperature (\u00B0C)")
preds_unfiltered_plot

#ggsave(plot = preds_unfiltered_plot,
#       "Figures/Historically predicted DAILY MAX lake temps 1929-2025.jpeg",
#       width = 80, height = 15, units = "cm", dpi = 300)


# Last ~75 years
preds.filtered <- preds.filtered %>%
  filter(between(Date, as.Date("1949-06-20"), as.Date("2026-01-01")))

preds_plot <- ggplot(preds.filtered, aes(x = as.Date(Date), y = temp.fit)) +
  geom_hline(yintercept = 16, linewidth = 2, col = "red") +
  geom_hline(yintercept = 10, linewidth = 30, col = "blue", alpha = 0.3) +
  geom_hline(yintercept = 8,  linewidth = 2, col = "blue") +
  geom_hline(yintercept = 12, linewidth = 2, col = "blue") +
  geom_line() +
  theme_cowplot() +
  scale_y_continuous(breaks = c(-15, -10, -5, 0, 5, 10, 15, 20, 25)) +
  scale_x_date(breaks   = seq(as.Date("1949-01-01"), as.Date("2026-01-01"), by = "1 year"),
               date_labels = "%Y", expand = c(0.01, 0.01)) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(x = "Year", y = "Max Daily Lake Temperature (\u00B0C)")
preds_plot

ggsave(plot = preds_plot,
       "Figures/Historically predicted DAILY MAX lake temps 1949-2025.jpeg",
       width = 70, height = 15, units = "cm", dpi = 300)


# Last ~20 years
preds.filtered2 <- preds.filtered %>%
  filter(between(Date, as.Date("2003-06-20"), as.Date("2026-01-01")))

preds_plot2 <- ggplot(preds.filtered2, aes(x = as.Date(Date), y = temp.fit)) +
  geom_hline(yintercept = 16, linewidth = 2, col = "red") +
  geom_hline(yintercept = 10, linewidth = 36, col = "blue", alpha = 0.3) +
  geom_hline(yintercept = 8,  linewidth = 2, col = "blue") +
  geom_hline(yintercept = 12, linewidth = 2, col = "blue") +
  geom_line() +
  theme_cowplot() +
  scale_y_continuous(breaks = c(-15, -10, -5, 0, 5, 10, 15, 20, 25)) +
  scale_x_date(breaks   = seq(as.Date("2003-01-01"), as.Date("2026-01-01"), by = "1 year"),
               date_labels = "%Y", expand = c(0.01, 0.01)) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(x = "Date", y = "Max Daily Lake Temperature (\u00B0C)")
preds_plot2

#ggsave(plot = preds_plot2,
#       "Figures/Historically predicted DAILY MAX lake temps 2003-2025.jpeg",
#       width = 60, height = 15, units = "cm", dpi = 300)


# Last ~10 years (monthly x-axis labels)
preds.filtered3 <- preds.filtered %>%
  filter(between(Date, as.Date("2013-06-20"), as.Date("2026-01-01")))

preds_plot3 <- ggplot(preds.filtered3, aes(x = as.Date(Date), y = temp.fit)) +
  geom_hline(yintercept = 16, linewidth = 2, col = "red") +
  geom_hline(yintercept = 10, linewidth = 36, col = "blue", alpha = 0.3) +
  geom_hline(yintercept = 8,  linewidth = 2, col = "blue") +
  geom_hline(yintercept = 12, linewidth = 2, col = "blue") +
  geom_line() +
  theme_cowplot() +
  scale_y_continuous(breaks = c(-15, -10, -5, 0, 5, 10, 15, 20, 25)) +
  scale_x_date(breaks = "3 months", date_labels = "%Y-%B") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(x = "Date", y = "Max Daily Lake Temperature (\u00B0C)")
preds_plot3

ggsave(plot = preds_plot3,
       "Figures/Historically predicted DAILY MAX lake temps 2013-2025.jpeg",
       width = 60, height = 15, units = "cm", dpi = 300)




# Repeat the prediction process with daily MIN temperatures --------------------


# --- 1. Reload and prep the HOBO training data

temp.dat <- fread("Newdata/Daily HOBO LAKE and climate data.csv")
temp.dat$Date <- as.Date(temp.dat$Date)

temp.dat <- temp.dat %>%
  filter(Open_water == TRUE) #4 C open-water season (Dec 2026)


# --- 2. 15-day flexible moving average of MIN_TEMPERATURE (from the full air record, see Quick data prep)

temp.dat_lag <- data.table(temp.dat)
#temp.dat_lag$TEMP_flexible_avg30 <- temp.dat_lag$MIN_flexible_avg30 #old final model
temp.dat_lag$TEMP_flexible_avg15 <- temp.dat_lag$MIN_flexible_avg15


# --- 3. Refit the final MIN model

#OLD final model (before Dec 2026), kept for reference
#m6.flexFINAL.min <- glm(Min_Temp ~ MIN_TEMPERATURE + TEMP_flexible_avg30 + DOY, data = temp.dat_lag)
#summary(m6.flexFINAL.min)
#nagelkerke(m6.flexFINAL.min)
#accuracy(list(m6.flexFINAL.min))

#FINAL MIN model (Dec 2026): same form as the mean model, with lake as a random effect
m.lmerFINAL.min <- lmer(Min_Temp ~ MIN_TEMPERATURE + TEMP_flexible_avg15 + DOY + I(DOY^2) + (1 | Lake), data = temp.dat_lag)
summary(m.lmerFINAL.min)
r.squaredGLMM(m.lmerFINAL.min)   #R2m = air and season only, R2c = with the lake offsets
ranef(m.lmerFINAL.min)           #lake offsets (C, relative to the average lake)

#Leave-one-year-out check
loyo_error <- c()
for (yr in sort(unique(year(temp.dat_lag$Date)))) {
  m_loyo <- lmer(formula(m.lmerFINAL.min), data = filter(temp.dat_lag, year(Date) != yr))
  held_out <- filter(temp.dat_lag, year(Date) == yr)
  loyo_error <- c(loyo_error, held_out$Min_Temp - predict(m_loyo, newdata = held_out, allow.new.levels = TRUE))
}
sqrt(mean(loyo_error^2, na.rm = TRUE)) #held-out-year RMSE (C)


# --- 4. Load and prep the full climate record

#Dec 2026: moving averages from the full air record (Quick data prep), then filter to the prediction window
climate.daily <- fread("Newdata/climate.daily with moving averages.csv")

climate.daily <- climate.daily %>%
  mutate(Date = as.Date(Date),
         DOY  = yday(Date)) %>%
  filter(in_pred_window(Date)) %>% #wider window (May 15 - Oct 31) so the 4 C season can be found in the predictions
  filter(!is.na(MIN_TEMPERATURE) & !is.na(MIN_flexible_avg15))

# --- 5. 15-day flexible moving average of MIN_TEMPERATURE (already calculated on the full air record)
#climate.daily$TEMP_flexible_avg30 <- climate.daily$MIN_flexible_avg30 #old final model
climate.daily$TEMP_flexible_avg15 <- climate.daily$MIN_flexible_avg15


# --- 6. Predict across the full climate record, once for each study lake and once for the average lake

lake_names <- c(sort(unique(temp.dat_lag$Lake)), "AverageLake")
climate.lakes <- tidyr::expand_grid(climate.daily, Lake = lake_names)

preds <- data.frame(fit = predict(m.lmerFINAL.min, newdata = climate.lakes, allow.new.levels = TRUE))

#Standard error of the fitted line (fixed effects only), the same as se.fit from a glm
X <- model.matrix(~ MIN_TEMPERATURE + TEMP_flexible_avg15 + DOY + I(DOY^2), data = climate.lakes)
preds$se.fit <- sqrt(rowSums((X %*% as.matrix(vcov(m.lmerFINAL.min))) * X))
head(preds)

preds.full <- cbind(climate.lakes, preds)
preds.full <- preds.full %>% rename(temp.fit = fit)
preds.full <- preds.full %>% mutate(temp.fit = ifelse(temp.fit < 0, 0, temp.fit)) #zero floor, like the stream

hist(preds.full$temp.fit, breaks = 50)

#write.csv(preds.full, "Newdata/Daily MIN Lake full predictions M6.flexFINAL.csv")
fwrite(preds.full, "Newdata/Daily MIN Lake full predictions M6.flexFINAL.csv", row.names = TRUE, na = "NA", dateTimeAs = "write.csv")

str(preds.full)


# --- 7. Plot the predictions

preds.full <- fread("Newdata/Daily MIN Lake full predictions M6.flexFINAL.csv")
preds.full <- preds.full[, -c(1, 2)]

#Dec 2026: plot the average lake for now (the study lakes are the same line shifted up or down by their offset)
preds.full <- preds.full %>% filter(Lake == "AverageLake")

preds.full$Date <- as.Date(preds.full$Date, format = "%Y-%m-%d")

date_range <- range(preds.full$Date)
min_date   <- as.Date(floor_date(date_range[1]))
max_date   <- as.Date(ceiling_date(date_range[2]))

Date_spine <- data.frame(
  Date_Time = seq(as.POSIXct(min_date), as.POSIXct(max_date), by = "hour")
) %>%
  mutate(Date = format(Date_Time, "%Y-%m-%d"),
         Time = format(Date_Time, "%H:%M"))

preds.full <- preds.full %>%
  mutate(Date = format(Date, "%Y-%m-%d"))

preds.filtered <- merge(Date_spine, preds.full, by = "Date", all = TRUE)


# Full historical record
preds.unfiltered <- preds.filtered

preds_unfiltered_plot <- ggplot(preds.unfiltered, aes(x = as.Date(Date), y = temp.fit)) +
  geom_hline(yintercept = 16, linewidth = 2, col = "red") +
  geom_hline(yintercept = 10, linewidth = 27, col = "blue", alpha = 0.3) +
  geom_hline(yintercept = 8,  linewidth = 2, col = "blue") +
  geom_hline(yintercept = 12, linewidth = 2, col = "blue") +
  geom_line() +
  theme_cowplot() +
  scale_y_continuous(breaks = c(-15, -10, -5, 0, 5, 10, 15, 20)) +
  scale_x_date(breaks   = seq(as.Date("1929-01-01"), as.Date("2026-01-01"), by = "1 year"),
               date_labels = "%Y", expand = c(0.01, 0.01)) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(x = "Date", y = "Min Daily Lake Temperature (\u00B0C)")
preds_unfiltered_plot

#ggsave(plot = preds_unfiltered_plot,
#       "Figures/Historically predicted DAILY MIN lake temps 1929-2025.jpeg",
#       width = 80, height = 15, units = "cm", dpi = 300)


# Last ~75 years
preds.filtered <- preds.filtered %>%
  filter(between(Date, as.Date("1949-06-20"), as.Date("2026-01-01")))

preds_plot <- ggplot(preds.filtered, aes(x = as.Date(Date), y = temp.fit)) +
  geom_hline(yintercept = 16, linewidth = 2, col = "red") +
  geom_hline(yintercept = 10, linewidth = 30, col = "blue", alpha = 0.3) +
  geom_hline(yintercept = 8,  linewidth = 2, col = "blue") +
  geom_hline(yintercept = 12, linewidth = 2, col = "blue") +
  geom_line() +
  theme_cowplot() +
  scale_y_continuous(breaks = c(-15, -10, -5, 0, 5, 10, 15, 20)) +
  scale_x_date(breaks   = seq(as.Date("1949-01-01"), as.Date("2026-01-01"), by = "1 year"),
               date_labels = "%Y", expand = c(0.01, 0.01)) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(x = "Year", y = "Min Daily Lake Temperature (\u00B0C)")
preds_plot

ggsave(plot = preds_plot,
       "Figures/Historically predicted DAILY MIN lake temps 1949-2025.jpeg",
       width = 70, height = 15, units = "cm", dpi = 300)


# Last ~20 years
preds.filtered2 <- preds.filtered %>%
  filter(between(Date, as.Date("2003-06-20"), as.Date("2026-01-01")))

preds_plot2 <- ggplot(preds.filtered2, aes(x = as.Date(Date), y = temp.fit)) +
  geom_hline(yintercept = 16, linewidth = 2, col = "red") +
  geom_hline(yintercept = 10, linewidth = 36, col = "blue", alpha = 0.3) +
  geom_hline(yintercept = 8,  linewidth = 2, col = "blue") +
  geom_hline(yintercept = 12, linewidth = 2, col = "blue") +
  geom_line() +
  theme_cowplot() +
  scale_y_continuous(breaks = c(-15, -10, -5, 0, 5, 10, 15, 20)) +
  scale_x_date(breaks   = seq(as.Date("2003-01-01"), as.Date("2026-01-01"), by = "1 year"),
               date_labels = "%Y", expand = c(0.01, 0.01)) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(x = "Date", y = "Min Daily Lake Temperature (\u00B0C)")
preds_plot2

#ggsave(plot = preds_plot2,
#       "Figures/Historically predicted DAILY MIN lake temps 2003-2025.jpeg",
#       width = 60, height = 15, units = "cm", dpi = 300)


# Last ~10 years (monthly x-axis labels)
preds.filtered3 <- preds.filtered %>%
  filter(between(Date, as.Date("2013-06-20"), as.Date("2026-01-01")))

preds_plot3 <- ggplot(preds.filtered3, aes(x = as.Date(Date), y = temp.fit)) +
  geom_hline(yintercept = 16, linewidth = 2, col = "red") +
  geom_hline(yintercept = 10, linewidth = 36, col = "blue", alpha = 0.3) +
  geom_hline(yintercept = 8,  linewidth = 2, col = "blue") +
  geom_hline(yintercept = 12, linewidth = 2, col = "blue") +
  geom_line() +
  theme_cowplot() +
  scale_y_continuous(breaks = c(-15, -10, -5, 0, 5, 10, 15, 20)) +
  scale_x_date(breaks = "3 months", date_labels = "%Y-%B") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(x = "Date", y = "Min Daily Lake Temperature (\u00B0C)")
preds_plot3

ggsave(plot = preds_plot3,
       "Figures/Historically predicted DAILY MIN lake temps 2013-2025.jpeg",
       width = 60, height = 15, units = "cm", dpi = 300)








#-----------------------




# Summary statistics and more plots --------------------------------------------

#First verify air temp data from recent years
#then add new lakes and re test lake random/fixed effect


#Statistics to add for final manuscript
#Summer growing degree days (cumulative degrees above 0C per day). Set during a summer period 
#Breakpoint regression to determine ice off/and ice on or summer start/end
#Summarize the period (days) above 2 degrees C (maybe compare full year and summer model?). 
###Water temps do not exceed 2C during the winter. Calculate length of summer and length of winter
###Actual dates for summer and winter times would be good, but we can work with number of days too.
#Summarize again percent of time between 8 and 12C. 
#Probably don't need to summarize days above 16C




preds.full <- fread("Newdata/Daily Lake full predictions M6.flexFINAL.csv")
preds.max.full <- fread("Newdata/Daily MAX Lake full predictions M6.flexFINAL.csv")
preds.min.full <- fread("Newdata/Daily MIN Lake full predictions M6.flexFINAL.csv")


preds.full <- preds.full[,-c(1,2)]
preds.max.full <- preds.max.full[,-c(1,2)]
preds.min.full <- preds.min.full[,-c(1,2)]

#Dec 2026: summarize the average lake for now (closest to the old no-lake model).
#Lake-by-lake summaries come with the error-adjusted threshold days and the 4 C season (later steps).
preds.full <- preds.full %>% filter(Lake == "AverageLake")
preds.max.full <- preds.max.full %>% filter(Lake == "AverageLake")
preds.min.full <- preds.min.full %>% filter(Lake == "AverageLake")


#Filter to the lake season window (set at top of script)
preds.full <- preds.full %>%
  filter(in_season(Date)) %>% 
  rename(mean_temp = temp.fit)


preds.max.full <- preds.max.full %>%
  filter(in_season(Date)) %>% 
  rename(max_temp = temp.fit)


preds.min.full <- preds.min.full %>%
  filter(in_season(Date)) %>% 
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
  labs(x = "Date", y = "Mean Lake Temperature (C)")
preds_boxplot




ggsave(plot = preds_boxplot, 
       "Figures/Historically predicted DAILY MEAN lake temps 1949-2025 BOXPLOT.jpeg", 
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
            mean_between_8_12 = (sum(between_8_12, na.rm = TRUE)/num_measurements)*100) %>%
  relocate(mean_temp, .before = median_temp)



#percent_days_above_16 = count(temp.fit > 16)/num_measurements)
print(n = 100, obs_per_year)
mean(obs_per_year$mean_temp, na.rm = TRUE)
median(obs_per_year$median_temp, na.rm = TRUE)
mean(obs_per_year$mean_between_8_12, na.rm = TRUE)
median(obs_per_year$mean_between_8_12, na.rm = TRUE)




obs_per_year_max <- preds.max.full %>%
  group_by(LOCAL_YEAR) %>%
  summarize(num_measurements = n(), 
            mean_annual_max_temps = mean(max_temp, na.rm = TRUE),
            max_temp = max(max_temp, na.rm = TRUE),
            max_above_16 = (sum(max_above_16, na.rm = TRUE)/num_measurements)*100)


print(n = 100, obs_per_year_max)
max(obs_per_year_max$max_temp, na.rm = TRUE)
mean(obs_per_year_max$max_above_16, na.rm = TRUE)
median(obs_per_year_max$max_above_16, na.rm = TRUE)



maxes <- obs_per_year_max[,c(3:5)]







obs_per_year_min <- preds.min.full %>%
  group_by(LOCAL_YEAR) %>%
  summarize(num_measurements = n(), 
            min_temp = min(min_temp, na.rm = TRUE),
            min_below_8 = (sum(min_below_8, na.rm = TRUE)/num_measurements)*100)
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
  )




#write.csv(summary_table, "Newdata/Summary Table LAKE.csv")
fwrite(summary_table, "Newdata/Summary Table LAKE.csv", row.names = TRUE, na = "NA", dateTimeAs = "write.csv")



str(summary_table)
summary(lm(mean_temp ~ LOCAL_YEAR, data = summary_table))
summary(lm(max_temp ~ LOCAL_YEAR, data = summary_table))
summary(lm(min_temp ~ LOCAL_YEAR, data = summary_table))

summary(lm(percent_of_days_with_max_above_16 ~ LOCAL_YEAR, data = summary_table))

summary(lm(percent_of_days_with_mean_between_8_12 ~ LOCAL_YEAR, data = summary_table))







lake_temp_trends <- ggplot()+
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
  labs(x = "Year", y = "Mean and Max Summer Lake Temperature (predicted)") +
  theme_cowplot()

lake_temp_trends


ggsave(plot = lake_temp_trends, 
       "Figures/Historical trendline of mean and max summer lake temps.jpeg", 
       width = 25, 
       height = 16.5,
       units = "cm",
       dpi = 300)





annual_lake_temp_trends <- ggplot(preds.full, aes(x = DOY, y = mean_temp))+
  geom_point(size = 2, alpha = 0.2)+
  geom_smooth(aes(group = LOCAL_YEAR, color = LOCAL_YEAR), se = F)+
  scale_color_viridis(option="D", discrete = FALSE, alpha = 0.7) +
  scale_y_continuous(breaks = seq(-5, 20, by = 2.5))+
  #scale_x_continuous(breaks = seq(1930, 2023, by = 5))+
  #scale_x_date(breaks = seq(as.Date("06-20"), as.Date("09-15"), by = "10 days"), 
  #             date_labels = "%m-%d") +
  labs(x = "Day of Year", y = "Daily Mean Lake Temperature (predicted)", color = "Year")+
  theme_cowplot()+
  scale_x_continuous(expand = c(0.01, 0.01))+
  scale_y_continuous(expand = c(0.02, 0.05))+
  theme(legend.position = c(0.6, 0.1),  # Adjust legend position as needed
        #legend.box.background = element_rect(fill = NA),  # Make legend box transparent
        #legend.box.margin = margin(t = -10),  # Adjust legend box margin to avoid overlap with plot
        #legend.key.height = unit(1, "cm"),  # Increase legend key height
        legend.direction = "horizontal") +  # Ensure legend items are arranged horizontally
  guides(color = guide_colorbar(barwidth = 10, barheight = 1.3))  # Adjust barwidth and barheight as needed

annual_lake_temp_trends

ggsave(plot = annual_lake_temp_trends, 
       "Figures/Mean Daily Summer LAKE Temperatures.jpeg", 
       width = 20, 
       height = 12,
       units = "cm",
       dpi = 300)




preds.full <- preds.full %>%
  mutate(Decade = floor(LOCAL_YEAR / 10) * 10)

(mean_1950s <- mean(preds.full$mean_temp[preds.full$Decade == '1950'], na.rm = T))
(mean_2020s <- mean(preds.full$mean_temp[preds.full$Decade == '2020'], na.rm = T))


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
       "Figures/mean_temp_by_decade_LAKE.jpeg", 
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
       "Figures/max_temp_by_decade_LAKE.jpeg", 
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
       "Figures/above_16_by_decade_LAKE.jpeg", 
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
       "Figures/between_12_8_by_decade_LAKE.jpeg", 
       width = 15, 
       height = 10,
       units = "cm",
       dpi = 300)








# Look at the temperature during migration timing -------------------------
# PARKED (Nov 2026): this section was copied from the stream script. Migration happens through
# Freshwater Creek, so it's unclear whether lake temps during migration windows are needed.
# Wrapped in if (FALSE) so it doesn't run; decide whether to adapt or delete.
if (FALSE) {


preds.full <- fread("Newdata/Daily Lake full predictions M6.flexFINAL.csv")
preds.max.full <- fread("Newdata/Daily MAX Lake full predictions M6.flexFINAL.csv")
preds.min.full <- fread("Newdata/Daily MIN Lake full predictions M6.flexFINAL.csv")
summary_table <- fread("Newdata/Summary Table LAKE.csv") 
migration.data <- fread("Data/entrymodel_paired_WS.csv") 



preds.full <- preds.full[,-c(1,2)]
preds.max.full <- preds.max.full[,-c(1,2)]
preds.min.full <- preds.min.full[,-c(1,2)]

#Dec 2026: summarize the average lake for now (closest to the old no-lake model).
#Lake-by-lake summaries come with the error-adjusted threshold days and the 4 C season (later steps).
preds.full <- preds.full %>% filter(Lake == "AverageLake")
preds.max.full <- preds.max.full %>% filter(Lake == "AverageLake")
preds.min.full <- preds.min.full %>% filter(Lake == "AverageLake")


#Filter to the lake season window (set at top of script)
preds.full <- preds.full %>%
  filter(in_season(Date)) %>% 
  rename(mean_temp = temp.fit)


preds.max.full <- preds.max.full %>%
  filter(in_season(Date)) %>% 
  rename(max_temp = temp.fit)


preds.min.full <- preds.min.full %>%
  filter(in_season(Date)) %>% 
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
       "Figures/migration_temps_LAKE.jpeg", 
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
       "Figures/migration_temps_full_LAKE.jpeg", 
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
       "Figures/migration_temps_max_LAKE.jpeg", 
       width = 20, 
       height = 12,
       units = "cm",
       dpi = 300)

} # end parked migration section
