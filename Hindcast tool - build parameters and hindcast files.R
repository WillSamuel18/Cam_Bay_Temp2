#Hindcast tool - build parameters and hindcast files (Dec 2026)
#
#FOR US (the authors), not for people using the tool. Run it any time the final models change.
#It does three things, in order:
#  1. Refits the FINAL stream and lake models from our data and writes every number the stand-alone hindcast tool
#     needs into "Hindcast tool/Cam Bay model parameters.csv". It also writes "Newdata/Held-out predictions.csv"
#     (the training data with the held-out predictions), which the figures and statistics scripts use.
#  2. Runs the stand-alone tool ("Hindcast tool/Cam Bay water temperature hindcast tool.R") on the Cambridge Bay
#     air record for Freshwater Creek, each study lake and the average (new) lake, and writes the tool's hindcast
#     files to "Newdata/Hindcast exports/" (working files for the statistics and figures scripts). The clean
#     1949-2026 hindcasts we share go to "Hindcast tool/Cambridge Bay hindcasts 1949-2026/" (written by
#     "Manuscript tables and statistics.R", because they include the error-adjusted values).
#  3. Makes a short MADE-UP air temperature file ("Hindcast tool/Example air temperature - made-up data.csv")
#     so new users can try the tool (Supplement S2).
#
#Run order: "Temperature data cleaning.R" -> stream script -> lake script -> THIS SCRIPT
#           -> "Manuscript tables and statistics.R" -> "Manuscript figures.R"
#(This replaces the two older scripts "Hindcast tool - build model parameters.R" and
# "Hindcast tool - make Cambridge Bay hindcast files.R", which can be deleted.)
#
#What part 1 saves for each model (stream mean/max/min, lake mean/max/min):
#  - model coefficients and their covariance matrix
#  - site offsets (the lake random effect) and their uncertainty, and the study sites for each water body type
#  - held-out errors for the 95% prediction interval and the error-adjusted threshold days:
#      stream and study lakes = leave-one-year-out errors ("study")
#      new lakes (not in our data) = leave-one-lake-out errors ("new")
#    The errors are saved in "typical misses" (error / spread line), so the real (right-skewed) shape of the
#    errors is kept.
#  - for the error-adjusted MWMT in the tool's yearly summary: the predicted temperature class each held-out error
#    came from and the day-to-day correlation of the errors (the same simulation as Supplement S3)


library(tidyverse) #for data manipulation
library(lubridate) #for data manipulation
library(data.table) #for fread
library(lme4) #for random effect modeling


# 1. Build the parameter file ==================================================

# Settings that have to match the final models ---------------------------

stream_window   <- 7    #days in the stream flexible moving average
lake_window     <- 15   #days in the lake flexible moving average
stream_season   <- c("06-20", "09-15") #stream model dates (training and predictions)
lake_season     <- c("06-25", "09-30") #lake model dates = the range of open-water days in the lake data
output_file     <- "Hindcast tool/Cam Bay model parameters.csv"


#Flexible moving average: the mean of the longest complete run of days up to max_window (at least 2 days),
#ending on that day. Same rule as the stream and lake scripts. Base R so the hindcast tool needs no packages
flex_avg <- function(x, max_window) {
  out <- rep(NA_real_, length(x))
  for (w in 2:max_window) {
    m <- as.numeric(stats::filter(x, rep(1 / w, w), sides = 1))
    out <- ifelse(is.na(m), out, m)
  }
  out
}

in_dates <- function(d, season) {
  md <- format(d, "%m-%d")
  md >= season[1] & md <= season[2]
}


# Air temperature with moving averages ------------------------------------

climate.daily <- fread("Newdata/climate.daily.csv")
climate.daily <- climate.daily[, -c(1)]
climate.daily$Date <- as.Date(climate.daily$Date)

air <- climate.daily %>%
  dplyr::select(Date, MEAN_TEMPERATURE, MAX_TEMPERATURE, MIN_TEMPERATURE) %>%
  complete(Date = seq(min(Date), max(Date), by = "1 day")) %>%
  arrange(Date) %>%
  mutate(mean_avg_stream = flex_avg(MEAN_TEMPERATURE, stream_window),
         max_avg_stream  = flex_avg(MAX_TEMPERATURE,  stream_window),
         min_avg_stream  = flex_avg(MIN_TEMPERATURE,  stream_window),
         mean_avg_lake   = flex_avg(MEAN_TEMPERATURE, lake_window),
         max_avg_lake    = flex_avg(MAX_TEMPERATURE,  lake_window),
         min_avg_lake    = flex_avg(MIN_TEMPERATURE,  lake_window))


# Training data ------------------------------------------------------------

#Stream: logger days Jun 20 - Sep 15 (same as the stream script)
stream.dat <- fread("Newdata/Daily HOBO and climate data.csv")
stream.dat$Date <- as.Date(stream.dat$Date)
stream.dat <- stream.dat %>%
  filter(in_dates(Date, stream_season)) %>%
  dplyr::select(Date, Temp, Max_Temp, Min_Temp) %>%
  left_join(air, by = "Date") %>%
  mutate(DOY = yday(Date), year = year(Date), Lake = "FreshwaterCreek")

#Lakes: open-water (4 C) lake-days, from the file the lake script writes
lake.dat <- fread("Newdata/Daily HOBO LAKE and climate data.csv")
lake.dat$Date <- as.Date(lake.dat$Date)
lake.dat <- lake.dat %>%
  filter(Open_water == TRUE) %>%
  dplyr::select(Date, Lake, Temp, Max_Temp, Min_Temp) %>%
  left_join(air, by = "Date") %>%
  mutate(DOY = yday(Date), year = year(Date))


# Fit the models and save their numbers -----------------------------------

#Every model is written with the same generic names: water = water temp, air = same-day air temp,
#avg = flexible moving average of air temp, DOY = day of year
f_stream <- water ~ air + avg + DOY + I(DOY^2) + avg:DOY
f_lake   <- water ~ air + avg + DOY + I(DOY^2) + (1 | Lake)

model_list <- tribble(
  ~model,        ~type,    ~response,  ~air_col,           ~avg_col,
  "stream_mean", "stream", "Temp",     "MEAN_TEMPERATURE", "mean_avg_stream",
  "stream_max",  "stream", "Max_Temp", "MAX_TEMPERATURE",  "max_avg_stream",
  "stream_min",  "stream", "Min_Temp", "MIN_TEMPERATURE",  "min_avg_stream",
  "lake_mean",   "lake",   "Temp",     "MEAN_TEMPERATURE", "mean_avg_lake",
  "lake_max",    "lake",   "Max_Temp", "MAX_TEMPERATURE",  "max_avg_lake",
  "lake_min",    "lake",   "Min_Temp", "MIN_TEMPERATURE",  "min_avg_lake")

fit_model <- function(dat, type) {
  if (type == "stream") glm(f_stream, data = dat) else lmer(f_lake, data = dat)
}

#Predicted temperature classes for the shape of the simulated errors (below 4, 4-8, 8-12 and above 12 C), the same as the
#thermal metrics section of "Manuscript tables and statistics.R"
temp_classes <- c(-Inf, 4, 8, 12, Inf)

#Spread line (error size vs predicted temp) and errors in "typical misses", like the stream script
#error_pieces <- function(fit, error, group) {
error_pieces <- function(fit, error, group, dat) {
  spread_line <- lm(abs(error) ~ fit)
  typical_error <- pmax(predict(spread_line) * sqrt(pi / 2), 0.1)
  #Day-to-day correlation of the errors (consecutive days, same year and site), put on the normal scale the tool uses to
  #simulate whole summers for the error-adjusted MWMT (rank-based, so the skewed shape doesn't matter)
  h <- dat %>% mutate(z = error / typical_error) %>% arrange(Lake, Date) %>% group_by(Lake, year) %>%
    mutate(z_next = lead(z), next_day = lead(Date)) %>% ungroup() %>% filter(!is.na(z_next) & next_day == Date + 1)
  bind_rows(
    tibble(item = "spread_intercept", group = group, value = coef(spread_line)[1]),
    tibble(item = "spread_slope",     group = group, value = coef(spread_line)[2]),
    #tibble(item = "std_error",        group = group, value = error / typical_error))
    #term = upper edge of the predicted temperature class each error came from. The tool draws the errors of its
    #simulated summers from days with a similar predicted temperature (as in Supplement S3)
    tibble(item = "std_error",        group = group, term = as.character(cut(fit, temp_classes, labels = temp_classes[-1])),
           value = error / typical_error),
    tibble(item = "error_rho",        group = group, value = 2 * sin(pi / 6 * cor(h$z, h$z_next, method = "spearman"))))
}

params <- list()
checks <- list()
heldout <- list()

for (i in seq_len(nrow(model_list))) {

  spec <- model_list[i, ]
  base <- if (spec$type == "stream") stream.dat else lake.dat
  dat <- base %>%
    mutate(water = .data[[spec$response]], air = .data[[spec$air_col]], avg = .data[[spec$avg_col]]) %>%
    filter(!is.na(water) & !is.na(air) & !is.na(avg))

  m <- fit_model(dat, spec$type)

  #Coefficients and their covariance (for the 95% confidence interval of the fitted line)
  b <- if (spec$type == "stream") coef(m) else fixef(m)
  V <- as.matrix(vcov(m))
  p <- bind_rows(
    tibble(item = "coef", term = names(b), value = unname(b)),
    expand_grid(term = rownames(V), term2 = colnames(V)) %>%
      mutate(item = "vcov", value = V[cbind(term, term2)]),
    tibble(item = "n_days", value = nrow(dat)),
    tibble(item = "df_residual", value = if (spec$type == "stream") m$df.residual else NA_real_),
    tibble(item = "avg_window", value = if (spec$type == "stream") stream_window else lake_window))

  #Site offsets (lake random effect) and their uncertainty. Named "site" so the tool works the same way for any
  #water body type with a site random effect (lakes now; e.g. nearshore sites later)
  if (spec$type == "lake") {
    re <- ranef(m, condVar = TRUE)$Lake
    p <- bind_rows(p,
      # tibble(item = "lake_offset", term = rownames(re), value = re[, 1]),
      # tibble(item = "lake_offset_var", term = rownames(re), value = as.numeric(attr(re, "postVar"))),
      # tibble(item = "lake_sd", value = as.data.frame(VarCorr(m))$sdcor[1]))
      tibble(item = "site_offset", term = rownames(re), value = re[, 1]),
      tibble(item = "site_offset_var", term = rownames(re), value = as.numeric(attr(re, "postVar"))),
      tibble(item = "site_sd", value = as.data.frame(VarCorr(m))$sdcor[1]))
  }

  #Held-out errors, leaving out one year at a time (lake offsets included for the study lakes)
  dat$loyo_fit <- NA_real_
  for (yr in unique(dat$year)) {
    m_loyo <- fit_model(filter(dat, year != yr), spec$type)
    held_out <- filter(dat, year == yr)
    dat$loyo_fit[dat$year == yr] <- if (spec$type == "stream") predict(m_loyo, newdata = held_out) else
      predict(m_loyo, newdata = held_out, allow.new.levels = TRUE)
  }
  #p <- bind_rows(p, error_pieces(dat$loyo_fit, dat$water - dat$loyo_fit, "study"))
  p <- bind_rows(p, error_pieces(dat$loyo_fit, dat$water - dat$loyo_fit, "study", dat))
  checks[[spec$model]] <- tibble(model = spec$model, group = "study", n = nrow(dat),
                                 RMSE_heldout = sqrt(mean((dat$water - dat$loyo_fit)^2)))

  #Lakes only: held-out errors leaving out one lake at a time, predicted with no lake offset (= a new lake)
  if (spec$type == "lake") {
    dat$lolo_fit <- NA_real_
    for (lk in unique(dat$Lake)) {
      m_lolo <- fit_model(filter(dat, Lake != lk), spec$type)
      dat$lolo_fit[dat$Lake == lk] <- predict(m_lolo, newdata = filter(dat, Lake == lk), re.form = NA)
    }
    #p <- bind_rows(p, error_pieces(dat$lolo_fit, dat$water - dat$lolo_fit, "new"))
    p <- bind_rows(p, error_pieces(dat$lolo_fit, dat$water - dat$lolo_fit, "new", dat))
    checks[[paste(spec$model, "new")]] <- tibble(model = spec$model, group = "new", n = nrow(dat),
                                                 RMSE_heldout = sqrt(mean((dat$water - dat$lolo_fit)^2)))
  }

  params[[spec$model]] <- p %>% mutate(model = spec$model)
  heldout[[spec$model]] <- dat %>%
    mutate(model = spec$model, lolo_fit = if ("lolo_fit" %in% names(dat)) lolo_fit else NA_real_) %>%
    dplyr::select(model, Date, year, DOY, Lake, water, air, avg, loyo_fit, lolo_fit)
}

params <- bind_rows(params) %>%
  dplyr::select(model, item, group, term, term2, value)

#Model dates, so the tool only predicts inside the dates each model was fit to
params <- bind_rows(params,
  tibble(model = c("stream", "stream", "lake", "lake"), item = c("season_start", "season_end", "season_start", "season_end"),
         term = c(stream_season, lake_season)))

#Study sites for each water body type (the tool checks site names against these)
params <- bind_rows(params,
  tibble(model = "stream", item = "study_site", term = "FreshwaterCreek"),
  tibble(model = "lake", item = "study_site", term = sort(unique(lake.dat$Lake))))

#write.csv(params, output_file, row.names = FALSE, na = "")
fwrite(params, output_file, row.names = FALSE, na = "", dateTimeAs = "write.csv")

#Training data and held-out predictions (for the manuscript figures): loyo_fit = year left out, lolo_fit = lake left out
#write.csv(bind_rows(heldout), "Newdata/Held-out predictions.csv", row.names = FALSE, na = "")
fwrite(bind_rows(heldout), "Newdata/Held-out predictions.csv", row.names = FALSE, na = "", dateTimeAs = "write.csv")

#Held-out error of each model (C). Should match the stream and lake scripts
bind_rows(checks)



# 2. Make the Cambridge Bay hindcast files =====================================
#Runs the stand-alone tool once for each water body, the same way a user would, by changing the settings at the
#top of the tool (air file, water body type, site, output files) and running it.
#Freshwater Creek = stream model; the five study lakes = lake model with each lake's offset;
#"Average lake (new lakes)" = lake model with no offset (NewSite), which stands for any lake outside the study.

tool_file <- "Hindcast tool/Cam Bay water temperature hindcast tool.R"
air_file  <- "Hindcast tool/Example air temperature - Cambridge Bay.csv"
#dir.create("Hindcast exports", showWarnings = FALSE)
dir.create("Newdata/Hindcast exports", showWarnings = FALSE)

#Cambridge Bay air record in the tool's format (Date, Mean_air, Max_air, Min_air), from the cleaned climate data.
#Days with no air temps at all are left out. This is the air file the Cambridge Bay hindcasts are made from.
climate.daily %>%
  transmute(Date, Mean_air = MEAN_TEMPERATURE, Max_air = MAX_TEMPERATURE, Min_air = MIN_TEMPERATURE) %>%
  filter(!(is.na(Mean_air) & is.na(Max_air) & is.na(Min_air))) %>%
  #write.csv(air_file, row.names = FALSE, na = "")
  fwrite(air_file, row.names = FALSE, na = "", dateTimeAs = "write.csv")

# runs <- data.frame(water_body = c("stream", rep("lake", 6)),
#                    lake_name  = c("NewLake", "FirstLake", "Greiner", "Inuhuktok", "Nakyulik", "SecondLake", "NewLake"),
runs <- data.frame(water_body = c("stream", rep("lake", 6)),
                   site_name  = c("FreshwaterCreek", "FirstLake", "Greiner", "Inuhuktok", "Nakyulik", "SecondLake", "NewSite"),
                   label      = c("Freshwater Creek", "First Lake", "Greiner Lake", "Inuhuktok Lake", "Nakyulik Lake",
                                  "Second Lake", "Average lake (new lakes)"))

#Read the tool's code once, then for each water body swap in the settings and run it
tool <- readLines(tool_file)
set_line <- function(code, name, value) sub(paste0("^", name, "\\s*<- .*"), paste0(name, " <- ", value), code) #replaces one setting line

for (i in seq_len(nrow(runs))) {
  code <- tool
  code <- set_line(code, "air_file", deparse(air_file))
  code <- set_line(code, "water_body", deparse(runs$water_body[i]))
  # code <- set_line(code, "lake_name", deparse(runs$lake_name[i]))
  code <- set_line(code, "site_name", deparse(runs$site_name[i]))
  #code <- set_line(code, "daily_output_file", deparse(paste0("Hindcast exports/", runs$label[i], " - daily hindcast.csv")))
  code <- set_line(code, "daily_output_file", deparse(paste0("Newdata/Hindcast exports/", runs$label[i], " - daily hindcast.csv")))
  #code <- set_line(code, "yearly_output_file", deparse(paste0("Hindcast exports/", runs$label[i], " - yearly summary.csv")))
  code <- set_line(code, "yearly_output_file", deparse(paste0("Newdata/Hindcast exports/", runs$label[i], " - yearly summary.csv")))
  code <- sub("^script_dir <- .*", "script_dir <- \"Hindcast tool\"", code) #so the tool finds its parameter file
  eval(parse(text = code), envir = new.env()) #run the tool with these settings
}



# 3. Made-up example air file for new users ====================================
#A short, MADE-UP air temperature file so someone new to the tool can walk through it and check that it runs
#(Supplement S2). It is not real data: it follows the typical Cambridge Bay seasonal cycle (the 1991-2020 average for
#each day of the year) plus random day-to-day weather made up by the computer, for 10 years labelled 2001-2010.
#The made-up weather is about as variable as the real weather in each month and, like real weather, a warm or
#cold day tends to be followed by another one. A few days are missing on purpose (3 blank days in July 2005 and
#Aug 1 2008 left out) to show that the tool handles missing days.

set.seed(2026)
example_years <- 2001:2010
example_file  <- "Hindcast tool/Example air temperature - made-up data.csv"

#Typical seasonal cycle: average daily mean, max and min air temp for each day of the year (1991-2020), smoothed with
#a 31-day moving average that wraps around New Year. Day 366 (leap years) uses day 365.
wrap_smooth <- function(x) {
  n <- length(x)
  as.numeric(stats::filter(c(tail(x, 15), x, head(x, 15)), rep(1 / 31, 31), sides = 2))[16:(n + 15)]
}
normals <- climate.daily %>%
  filter(year(Date) %in% 1991:2020) %>%
  mutate(DOY = pmin(yday(Date), 365)) %>%
  group_by(DOY) %>%
  summarise(Mean_normal = mean(MEAN_TEMPERATURE, na.rm = TRUE),
            Range_normal = mean(MAX_TEMPERATURE - MIN_TEMPERATURE, na.rm = TRUE), .groups = "drop") %>%
  mutate(Mean_normal = wrap_smooth(Mean_normal), Range_normal = wrap_smooth(Range_normal))

#How variable the real weather is: spread of the daily mean around the seasonal cycle in each month, and how
#related one day's departure is to the next day's
real <- air %>%
  filter(year(Date) %in% 1991:2020) %>%
  mutate(DOY = pmin(yday(Date), 365), Month = month(Date)) %>%
  left_join(normals, by = "DOY") %>%
  mutate(Departure = MEAN_TEMPERATURE - Mean_normal)
month_sd <- real %>% group_by(Month) %>% summarise(SD = sd(Departure, na.rm = TRUE))
day_to_day <- cor(real$Departure[-nrow(real)], real$Departure[-1], use = "complete.obs") #air is one row per day
c(Day_to_day_correlation = day_to_day)
month_sd

#Made-up weather: departures that carry over from day to day (same correlation as the real record), scaled to each
#month's spread, added to the seasonal cycle. The daily range gets its own random wobble (at least 1 C), and the daily
#mean is the average of the max and min, as in the Environment Canada record.
example_air <- data.frame(Date = seq(as.Date(paste0(min(example_years), "-01-01")), as.Date(paste0(max(example_years), "-12-31")), by = "1 day")) %>%
  mutate(DOY = pmin(yday(Date), 365), Month = month(Date)) %>%
  left_join(normals, by = "DOY") %>%
  left_join(month_sd, by = "Month")
z <- numeric(nrow(example_air))
z[1] <- rnorm(1)
for (t in 2:nrow(example_air)) z[t] <- day_to_day * z[t - 1] + sqrt(1 - day_to_day^2) * rnorm(1)
example_air <- example_air %>%
  mutate(Daily_mean = Mean_normal + SD * z,
         Daily_range = pmax(Range_normal + rnorm(n(), 0, 1.5), 1),
         Max_air = round(Daily_mean + Daily_range / 2, 1),
         Min_air = round(Daily_mean - Daily_range / 2, 1),
         Mean_air = round((Max_air + Min_air) / 2, 1)) %>%
  dplyr::select(Date, Mean_air, Max_air, Min_air)

#Missing days on purpose: 3 blank days, and 1 day left out of the file
example_air[example_air$Date %in% as.Date(c("2005-07-10", "2005-07-11", "2005-07-12")), c("Mean_air", "Max_air", "Min_air")] <- NA
example_air <- example_air %>% filter(Date != as.Date("2008-08-01"))

#Quick look: made-up vs real summer (Jun 20 - Sep 30) average air temp
c(Made_up_summer = mean(example_air$Mean_air[format(example_air$Date, "%m-%d") >= "06-20" & format(example_air$Date, "%m-%d") <= "09-30"], na.rm = TRUE),
  Real_summer_1991_2020 = mean(real$MEAN_TEMPERATURE[format(real$Date, "%m-%d") >= "06-20" & format(real$Date, "%m-%d") <= "09-30"], na.rm = TRUE))

#write.csv(example_air, example_file, row.names = FALSE, na = "")
fwrite(example_air, example_file, row.names = FALSE, na = "", dateTimeAs = "write.csv")
