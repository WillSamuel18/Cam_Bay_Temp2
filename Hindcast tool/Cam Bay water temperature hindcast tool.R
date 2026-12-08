#Cambridge Bay water temperature hindcast tool (Dec 2026)
#
#Predicts daily mean, maximum and minimum water temperature for water bodies near Cambridge Bay, Nunavut,
#from daily air temperature, using the final models in:
#  Samuel, Gilbert, Williams et al. (in prep) Hindcasting historical temperature exposures of Canadian Arctic char.
#Water body types and their models are read from "Cam Bay model parameters.csv": now "stream" (Freshwater Creek)
#and "lake" (five study lakes). Other types (for example nearshore marine sites) can be added to that file later
#without changing this script. See Supplement S2 for a step-by-step guide.
#
#Needs only base R (no packages). Keep this script and "Cam Bay model parameters.csv" in the same folder.
#
#QUICK START
#  1. Put three files in one folder: this script, "Cam Bay model parameters.csv", and your air temperature file
#     (.csv with columns Date (YYYY-MM-DD), Mean_air, Max_air, Min_air, in C). To try the tool first, use
#     "Example air temperature - made-up data.csv" (10 made-up years, NOT real data; it also shows the format).
#     "Example air temperature - Cambridge Bay.csv" is the real Cambridge Bay air record (1929-2026).
#  2. Open this script in RStudio and choose Session > Set Working Directory > To Source File Location.
#  3. In section 1 below, set air_file (your air file), water_body ("stream" or "lake") and site_name
#     (a study site, or "NewSite" for any other stream or lake). Change the output file names if you like.
#  4. Click Source (or Ctrl+Shift+S). It writes a daily file and a yearly file and prints how many days and years.
#Nothing below section 1 needs to change.
#
#Output, one row per day:
#  pred_mean / pred_max / pred_min ......... predicted water temperature (C)
#  ..._PI_low / ..._PI_high ................ 95% prediction interval (where the real water temperature on that day
#                                            is likely to be). Built from the models' real held-out errors, so it is
#                                            wider on warm days and wider above the prediction than below it
#  p_max_above_16, p_mean_8_12, p_min_below_8 ... chance that day is past each threshold (error-adjusted)
#And one row per year: number of days, average temperatures, and error-adjusted percent of days past each threshold.


# ======================= 1. YOUR SETTINGS (edit these) =======================

#Daily air temperature file (.csv) with four columns:
#  Date (YYYY-MM-DD), Mean_air, Max_air, Min_air (daily mean, maximum and minimum air temperature, C)
#Missing days are fine (leave them out or leave the temperature blank).
# air_file <- "Example air temperature - Cambridge Bay.csv"
air_file <- "Example air temperature - made-up data.csv" #made-up example to try the tool; put your own file name here

#Water body type: "stream" or "lake" (the types in the parameter file)
water_body <- "lake"
water_body <- "stream"


#Site: one of the study sites for that type, or "NewSite" for any other site of the same type
#  stream: "FreshwaterCreek"
#  lake:   "FirstLake", "Greiner", "Inuhuktok", "Nakyulik", "SecondLake"
#Study lakes are predicted with their own offset (how much warmer or cooler they run than the average lake).
#"NewSite" uses the average site. For lakes, its intervals come from lakes left out of the model, so they are wider.
#The stream model was built on one stream, so "NewSite" assumes another stream behaves like Freshwater Creek.
site_name <- "NewSite"

#Output files
daily_output_file  <- "Hindcast daily.csv"
yearly_output_file <- "Hindcast yearly summary.csv"

#Years to keep (NA = all years in the air file)
first_year <- NA
last_year  <- NA

#Keep only days inside the dates each model was built on (recommended). The stream model was built on
#Jun 20 - Sep 15 and the lake models on Jun 25 - Sep 30 (open water). Outside those dates the curved
#day-of-year term is an extrapolation and predictions are not reliable.
only_model_dates <- TRUE

#Minimum days with predictions for a year to be included in the yearly summary
min_days_per_year <- 60

# =============================================================================


# 2. Read the model parameters and the air temperature --------------------

#Find the parameter file next to this script (works with source() or Rscript), else in the working folder
script_dir <- tryCatch(dirname(sys.frame(1)$ofile), error = function(e) NULL)
if (is.null(script_dir)) {
  args <- commandArgs(trailingOnly = FALSE)
  f <- sub("^--file=", "", args[grep("^--file=", args)])
  script_dir <- if (length(f)) dirname(f) else "."
}
param_file <- file.path(script_dir, "Cam Bay model parameters.csv")
if (!file.exists(param_file)) param_file <- "Cam Bay model parameters.csv"
if (!file.exists(param_file))
  stop("Can't find \"Cam Bay model parameters.csv\". Set the working directory to the folder that holds this script ",
       "(RStudio: Session > Set Working Directory > To Source File Location), or keep both files in your working directory.")
if (!file.exists(air_file)) stop("Can't find the air temperature file \"", air_file, "\" in ", getwd())
params <- read.csv(param_file, stringsAsFactors = FALSE)

types <- unique(params$model[params$item == "season_start"])
if (!water_body %in% types) stop("water_body must be one of: ", paste0("\"", types, "\"", collapse = ", "))
study_sites <- params$term[params$model == water_body & params$item == "study_site"]
if (!site_name %in% c(study_sites, "NewSite"))
  stop("site_name for ", water_body, " must be one of: ", paste(c(study_sites, "NewSite"), collapse = ", "))
new_site_tested <- any(params$model == paste0(water_body, "_mean") & params$item == "std_error" & params$group == "new")
if (site_name == "NewSite" && !new_site_tested)
  warning("The ", water_body, " model was built on one site, so it has not been tested on other sites. Predictions for ",
          "a new site assume it behaves like the study site, and the intervals do not include differences between sites.")

air <- read.csv(air_file, stringsAsFactors = FALSE)
need <- c("Date", "Mean_air", "Max_air", "Min_air")
if (!all(need %in% names(air))) stop("The air file needs these columns: ", paste(need, collapse = ", "))
air$Date <- as.Date(air$Date)
if (any(is.na(air$Date))) stop("Some dates could not be read. Use the YYYY-MM-DD format.")
if (any(duplicated(air$Date))) stop("The air file has repeated dates. Use one row per day.")

#Fill in missing calendar days so the moving averages only use days that are really there
all_days <- data.frame(Date = seq(min(air$Date), max(air$Date), by = "1 day"))
air <- merge(all_days, air[, need], by = "Date", all.x = TRUE)
air <- air[order(air$Date), ]


# 3. Functions ---------------------------------------------------------------

#Flexible moving average: mean of the longest complete run of days, up to max_window (at least 2 days),
#ending on that day (same rule as the model scripts)
flex_avg <- function(x, max_window) {
  out <- rep(NA_real_, length(x))
  for (w in 2:max_window) {
    m <- as.numeric(stats::filter(x, rep(1 / w, w), sides = 1))
    out <- ifelse(is.na(m), out, m)
  }
  out
}

get_value <- function(p, item, group = NA, term = NA) {
  keep <- p$item == item
  if (!is.na(group)) keep <- keep & p$group %in% group
  if (!is.na(term)) keep <- keep & p$term %in% term
  p$value[keep]
}

predict_one <- function(model_name, air_temp, doy) {

  p <- params[params$model == model_name, ]

  #Moving average of the matching air temperature (mean, max or min)
  avg <- flex_avg(air_temp, get_value(p, "avg_window"))

  #Design matrix with the terms this model uses (each model keeps the ones listed in the parameter file)
  X_all <- cbind("(Intercept)" = 1, air = air_temp, avg = avg, DOY = doy, "I(DOY^2)" = doy^2, "avg:DOY" = avg * doy)
  b <- p[p$item == "coef", ]
  if (!all(b$term %in% colnames(X_all)))
    stop("The ", model_name, " model uses a term this script doesn't know: ", paste(setdiff(b$term, colnames(X_all)), collapse = ", "))
  X <- X_all[, b$term, drop = FALSE]
  b <- setNames(b$value, b$term)

  V <- p[p$item == "vcov", ]
  V <- matrix(V$value, nrow = length(b), dimnames = list(unique(V$term), unique(V$term2)))[colnames(X), colnames(X)]

  fit <- as.numeric(X %*% b)
  se  <- sqrt(rowSums((X %*% V) * X))

  #Site offset (study sites of types with a site random effect, now the lakes). A new site uses the average site
  #(no offset) and, where the model was tested on sites left out of the fit (lakes), those wider errors
  group <- "study"
  if (site_name == "NewSite") {
    if (new_site_tested) group <- "new"
  } else if (any(p$item == "site_offset")) {
    fit <- fit + get_value(p, "site_offset", term = site_name)
    se  <- sqrt(se^2 + get_value(p, "site_offset_var", term = site_name))
  }

  #Typical miss for that day (held-out errors grow with predicted temperature) plus the fitted-line uncertainty
  spread <- get_value(p, "spread_intercept", group) + get_value(p, "spread_slope", group) * fit
  typical_error <- sqrt(pmax(spread * sqrt(pi / 2), 0.1)^2 + se^2)
  std_errors <- get_value(p, "std_error", group)
  error_shape <- ecdf(std_errors)
  q <- quantile(std_errors, c(0.025, 0.975), names = FALSE)

  list(fit = fit,
       PI_low = fit + q[1] * typical_error, PI_high = fit + q[2] * typical_error,
       typical_error = typical_error, error_shape = error_shape)
}

zero_floor <- function(x) ifelse(x < 0, 0, x)


# 4. Predict ---------------------------------------------------------------

air$DOY <- as.numeric(format(air$Date, "%j"))
mean_p <- predict_one(paste0(water_body, "_mean"), air$Mean_air, air$DOY)
max_p  <- predict_one(paste0(water_body, "_max"),  air$Max_air,  air$DOY)
min_p  <- predict_one(paste0(water_body, "_min"),  air$Min_air,  air$DOY)

shape_mean <- mean_p$error_shape; shape_max <- max_p$error_shape; shape_min <- min_p$error_shape

out <- data.frame(
  Date = air$Date,
  Year = as.numeric(format(air$Date, "%Y")),
  DOY = air$DOY,
  Water_body = water_body,
  Site = site_name,
  Mean_air = air$Mean_air, Max_air = air$Max_air, Min_air = air$Min_air,
  pred_mean = mean_p$fit,
  pred_mean_PI_low = mean_p$PI_low, pred_mean_PI_high = mean_p$PI_high,
  pred_max = max_p$fit,
  pred_max_PI_low = max_p$PI_low, pred_max_PI_high = max_p$PI_high,
  pred_min = min_p$fit,
  pred_min_PI_low = min_p$PI_low, pred_min_PI_high = min_p$PI_high,
  #Error-adjusted chance each day is past the thresholds (uses the prediction before the zero floor)
  p_max_above_16 = 1 - shape_max((16 - max_p$fit) / max_p$typical_error),
  p_mean_8_12 = shape_mean((12 - mean_p$fit) / mean_p$typical_error) - shape_mean((8 - mean_p$fit) / mean_p$typical_error),
  p_min_below_8 = shape_min((8 - min_p$fit) / min_p$typical_error)
)

#Keep the model dates and the chosen years, and drop days without enough air data to predict
season <- params$term[params$model == water_body & params$item %in% c("season_start", "season_end")]
md <- format(out$Date, "%m-%d")
out$Within_model_dates <- md >= season[1] & md <= season[2]
if (only_model_dates) out <- out[out$Within_model_dates, ]
if (!is.na(first_year)) out <- out[out$Year >= first_year, ]
if (!is.na(last_year))  out <- out[out$Year <= last_year, ]
out <- out[!is.na(out$pred_mean) | !is.na(out$pred_max) | !is.na(out$pred_min), ]

#Water can't be much colder than 0 C (a prediction below 0 means frozen), so set negative values to 0
pred_cols <- grep("^pred_", names(out), value = TRUE)
out[pred_cols] <- lapply(out[pred_cols], zero_floor)
num_cols <- sapply(out, is.numeric) & !names(out) %in% c("Year", "DOY")
out[num_cols] <- lapply(out[num_cols], round, 3)

write.csv(out, daily_output_file, row.names = FALSE, na = "")


# 5. Yearly summary ------------------------------------------------------------

yearly <- do.call(rbind, lapply(split(out, out$Year), function(d) {
  data.frame(Year = d$Year[1],
             Water_body = d$Water_body[1],
             Site = d$Site[1],
             Days_predicted = sum(!is.na(d$pred_mean)),
             Mean_of_daily_means = mean(d$pred_mean, na.rm = TRUE),
             Max_of_daily_maxes = max(d$pred_max, na.rm = TRUE),
             Mean_of_daily_maxes = mean(d$pred_max, na.rm = TRUE),
             Min_of_daily_mins = min(d$pred_min, na.rm = TRUE),
             Percent_days_max_above_16_error_adjusted = 100 * mean(d$p_max_above_16, na.rm = TRUE),
             Percent_days_mean_8_12_error_adjusted = 100 * mean(d$p_mean_8_12, na.rm = TRUE),
             Percent_days_min_below_8_error_adjusted = 100 * mean(d$p_min_below_8, na.rm = TRUE))
}))
yearly <- yearly[yearly$Days_predicted >= min_days_per_year, ]
yearly[sapply(yearly, is.numeric)] <- lapply(yearly[sapply(yearly, is.numeric)], round, 3)

write.csv(yearly, yearly_output_file, row.names = FALSE, na = "")

cat("Done:", nrow(out), "days and", nrow(yearly), "years written to\n ", daily_output_file, "\n ", yearly_output_file, "\n")
