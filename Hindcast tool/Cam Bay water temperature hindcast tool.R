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
#                                            (errors of held-out days with a similar predicted temperature)
#  p_max_above_16, p_mean_8_12, p_min_below_8 ... chance that day is past each threshold (error-adjusted, from the
#                                            same errors)
#And one row per year: number of days, average temperatures, the error-adjusted MWMT with its 95% prediction interval,
#and error-adjusted percent of days past each threshold.
#  MWMT_error_adjusted / MWMT_PI_low / MWMT_PI_high ... maximum weekly maximum temperature (the highest 7-day average of
#                                            the daily maxima), error-adjusted, and its 95% prediction interval (C).
#                                            Use this for the year's maximum: the hottest predicted day
#                                            (Max_of_daily_maxes) runs low, because predictions miss the warmest days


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

#Error-adjusted MWMT in the yearly summary: number of simulated summers per year, and a random seed so the
#results repeat exactly each time the tool is run
n_sims <- 1000
seed <- 1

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
  # std_errors <- get_value(p, "std_error", group)
  # error_shape <- ecdf(std_errors)
  # q <- quantile(std_errors, c(0.025, 0.975), names = FALSE)
  #Shape of the errors: the real held-out errors (in typical misses) of days with a similar predicted temperature
  #(below 4, 4-8, 8-12 and above 12 C, the same classes as the error-adjusted MWMT in section 5). One shape for all
  #days missed half of the held-out lake days above 16 C, because warm lake days tend to come in warmer than
  #predicted while cold days don't (Will, Dec 2026; Supplement S1)
  e <- p[p$item == "std_error" & p$group == group, ]
  class_upper <- sort(unique(as.numeric(e$term))) #upper edge of each predicted temperature class
  day_class <- as.character(cut(fit, c(-Inf, class_upper), labels = class_upper))
  class_errors <- split(e$value, e$term)
  q_low <- q_high <- rep(NA_real_, length(fit))
  for (k in names(class_errors)) {
    q <- quantile(class_errors[[k]], c(0.025, 0.975), names = FALSE)
    q_low[day_class %in% k] <- q[1]; q_high[day_class %in% k] <- q[2]
  }
  #Chance the water is at or below temperature x on each day
  chance_below <- function(x) {
    out <- rep(NA_real_, length(fit))
    for (k in names(class_errors)) {
      d <- which(day_class == k)
      out[d] <- ecdf(class_errors[[k]])((x - fit[d]) / typical_error[d])
    }
    out
  }

  # list(fit = fit,
  #      PI_low = fit + q[1] * typical_error, PI_high = fit + q[2] * typical_error,
  #      typical_error = typical_error, error_shape = error_shape)
  list(fit = fit,
       PI_low = fit + q_low * typical_error, PI_high = fit + q_high * typical_error,
       typical_error = typical_error, chance_below = chance_below)
}

zero_floor <- function(x) ifelse(x < 0, 0, x)


# 4. Predict ---------------------------------------------------------------

air$DOY <- as.numeric(format(air$Date, "%j"))
mean_p <- predict_one(paste0(water_body, "_mean"), air$Mean_air, air$DOY)
max_p  <- predict_one(paste0(water_body, "_max"),  air$Max_air,  air$DOY)
min_p  <- predict_one(paste0(water_body, "_min"),  air$Min_air,  air$DOY)

# shape_mean <- mean_p$error_shape; shape_max <- max_p$error_shape; shape_min <- min_p$error_shape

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
  # p_max_above_16 = 1 - shape_max((16 - max_p$fit) / max_p$typical_error),
  # p_mean_8_12 = shape_mean((12 - mean_p$fit) / mean_p$typical_error) - shape_mean((8 - mean_p$fit) / mean_p$typical_error),
  # p_min_below_8 = shape_min((8 - min_p$fit) / min_p$typical_error)
  p_max_above_16 = 1 - max_p$chance_below(16),
  p_mean_8_12 = mean_p$chance_below(12) - mean_p$chance_below(8),
  p_min_below_8 = min_p$chance_below(8)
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

#Error-adjusted MWMT (maximum weekly maximum temperature: the highest 7-day average of the daily maxima) and its 95%
#prediction interval, the same way as the paper (Supplement S3). Predictions are pulled toward the average and miss
#the warmest days, so we simulate n_sims versions of each summer by adding realistic errors to the predicted daily
#maxima, and report the average MWMT of the simulated summers (error-adjusted) and their 2.5-97.5% range (95% PI).
#The simulated errors are like the models' real held-out errors: they grow with the predicted temperature, are drawn
#from the held-out errors of days with a similar predicted temperature, and carry over from one day to the next.
p_max <- params[params$model == paste0(water_body, "_max"), ]
sim_group <- if (site_name == "NewSite" && new_site_tested) "new" else "study"
spread_a <- get_value(p_max, "spread_intercept", sim_group)
spread_b <- get_value(p_max, "spread_slope", sim_group)
rho <- get_value(p_max, "error_rho", sim_group)
e <- p_max[p_max$item == "std_error" & p_max$group %in% sim_group, ]
class_upper <- sort(unique(as.numeric(e$term))) #upper edge of each predicted temperature class
class_errors <- lapply(split(e$value, e$term), sort)

simulate_mwmt <- function(d) {
  d <- d[d$Within_model_dates, ]
  if (sum(!is.na(d$pred_max)) < 7) return(c(NA, NA, NA))
  #Predicted daily maxima for every calendar day of the season, in order (missing days stay NA, and weeks
  #that include a missing day are skipped)
  days <- data.frame(Date = seq(min(d$Date), max(d$Date), by = "1 day"))
  fit <- merge(days, d[, c("Date", "pred_max")], by = "Date", all.x = TRUE)$pred_max
  n_days <- length(fit)
  #Errors that carry over from one day to the next (on the normal scale), turned into chances...
  z <- matrix(NA_real_, n_sims, n_days)
  z[, 1] <- rnorm(n_sims)
  for (t in seq_len(n_days)[-1]) z[, t] <- rho * z[, t - 1] + sqrt(1 - rho^2) * rnorm(n_sims)
  u <- pnorm(z)
  #...then into real held-out errors (in typical misses) of days with a similar predicted temperature
  std_error <- matrix(NA_real_, n_sims, n_days)
  day_class <- as.character(cut(fit, c(-Inf, class_upper), labels = class_upper))
  for (k in names(class_errors)) {
    cols <- which(day_class == k)
    se <- class_errors[[k]]
    std_error[, cols] <- se[pmax(1, ceiling(u[, cols] * length(se)))]
  }
  typical <- matrix(pmax((spread_a + spread_b * fit) * sqrt(pi / 2), 0.1), n_sims, n_days, byrow = TRUE)
  sims <- pmax(matrix(fit, n_sims, n_days, byrow = TRUE) + std_error * typical, 0) #water can't go below 0 C
  #MWMT of each simulated summer
  week <- 0
  for (j in 1:7) week <- week + sims[, j:(n_days - 7 + j), drop = FALSE]
  mwmt <- apply(week / 7, 1, function(x) if (all(is.na(x))) NA else max(x, na.rm = TRUE))
  c(mean(mwmt, na.rm = TRUE), quantile(mwmt, c(0.025, 0.975), na.rm = TRUE, names = FALSE))
}

set.seed(seed)
yearly <- do.call(rbind, lapply(split(out, out$Year), function(d) {
  mwmt <- simulate_mwmt(d)
  data.frame(Year = d$Year[1],
             Water_body = d$Water_body[1],
             Site = d$Site[1],
             Days_predicted = sum(!is.na(d$pred_mean)),
             Mean_of_daily_means = mean(d$pred_mean, na.rm = TRUE),
             Max_of_daily_maxes = max(d$pred_max, na.rm = TRUE),
             Mean_of_daily_maxes = mean(d$pred_max, na.rm = TRUE),
             Min_of_daily_mins = min(d$pred_min, na.rm = TRUE),
             MWMT_error_adjusted = mwmt[1], MWMT_PI_low = mwmt[2], MWMT_PI_high = mwmt[3],
             Percent_days_max_above_16_error_adjusted = 100 * mean(d$p_max_above_16, na.rm = TRUE),
             Percent_days_mean_8_12_error_adjusted = 100 * mean(d$p_mean_8_12, na.rm = TRUE),
             Percent_days_min_below_8_error_adjusted = 100 * mean(d$p_min_below_8, na.rm = TRUE))
}))
yearly <- yearly[yearly$Days_predicted >= min_days_per_year, ]
yearly[sapply(yearly, is.numeric)] <- lapply(yearly[sapply(yearly, is.numeric)], round, 3)

write.csv(yearly, yearly_output_file, row.names = FALSE, na = "")

cat("Done:", nrow(out), "days and", nrow(yearly), "years written to\n ", daily_output_file, "\n ", yearly_output_file, "\n")
