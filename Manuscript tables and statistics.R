################################ Will Samuel ###################################
############# Cambridge Bay temperature: manuscript tables and statistics ######
############################ Started on 12/7/2026 ##############################

#Every number in the Results and Supplements S1 and S3 that comes from the final models and the hindcasts, in one place,
#so the paper can be reproduced from our R code. Tables are written to "Tables/" as csv files.
#
#Run order: "Temperature data cleaning.R" -> "Stream Temperature Modeling Daily.R" -> "Lake Temperature Modeling Daily.R"
#           -> "Hindcast tool - build parameters and hindcast files.R" -> this script -> "Manuscript figures.R"
#
#Where everything else comes from:
#  Table S1.1 (lake open-water seasons), ice-off/ice-on check, under-ice temps .. "Lake Temperature Modeling Daily.R"
#  Table S1.2 (stream model selection) ......................................... "Stream Temperature Modeling Daily.R"
#  Tables S1.3-S1.4 (lake model selection), fixed vs random, stratification ..... "Lake Temperature Modeling Daily.R"
#  Data cleaning numbers (6 h rule, logger swap days, 6,506 lake-days) .......... "Temperature data cleaning.R"
#  Figures (including Fig S1.3) ................................................. "Manuscript figures.R"
#  Supplement S3 air temperature index of the 4 C season (Table S3.4) ........... "Lake Temperature Modeling Daily.R"
#  Supplement S3 thermal metrics and heat waves (Tables S3.1-S3.3) .............. this script


library(tidyverse) #for data manipulation
library(lubridate) #for dates
library(data.table) #for fread
library(lme4) #for the lake models

first_year <- 1949 #air temperature records are patchy before 1949
dir.create("Tables", showWarnings = FALSE)

held_out <- fread("Newdata/Held-out predictions.csv") %>% mutate(Date = as.Date(Date)) #training data + held-out predictions
params <- read.csv("Hindcast tool/Cam Bay model parameters.csv", stringsAsFactors = FALSE)

sites <- c("Freshwater Creek", "First Lake", "Greiner Lake", "Inuhuktok Lake", "Nakyulik Lake", "Second Lake", "Average lake (new lakes)")
#read_daily <- function(site) fread(paste0("Hindcast exports/", site, " - daily hindcast.csv")) %>%
  #mutate(Date = as.Date(Date)) %>% filter(Year >= first_year)
read_daily <- function(site) fread(paste0("Newdata/Hindcast exports/", site, " - daily hindcast.csv")) %>%
  mutate(Date = as.Date(Date)) %>% filter(Year >= first_year)
#read_yearly <- function(site) fread(paste0("Hindcast exports/", site, " - yearly summary.csv")) %>% filter(Year >= first_year)
read_yearly <- function(site) fread(paste0("Newdata/Hindcast exports/", site, " - yearly summary.csv")) %>% filter(Year >= first_year)

#Pull a number out of the parameter file (same helper as the hindcast tool)
get_value <- function(p, item, group = NA, term = NA) {
  keep <- p$item == item
  if (!is.na(group)) keep <- keep & p$group %in% group
  if (!is.na(term)) keep <- keep & p$term %in% term
  p$value[keep]
}


# Data summary (Methods and Supplement S1.1) ---------------------------------
#Stream: logger days used in the models (Jun 20 - Sep 15, with air temperature) and the summers they came from
held_out %>% filter(model == "stream_mean") %>% summarise(Days = n(), Summers = paste(sort(unique(year)), collapse = ", "))

#Lakes: all lake-days after cleaning, the open-water (4 C) lake-days, and those with all air temperature terms
lake_days <- fread("Newdata/HOBO LAKE Temp by day.csv") %>% mutate(Date = as.Date(Date))
c(All_lake_days = nrow(lake_days), First = as.character(min(lake_days$Date)), Last = as.character(max(lake_days$Date)))
lake_open <- fread("Newdata/Daily HOBO LAKE and climate data.csv") %>% filter(Open_water == TRUE)
c(Open_water_lake_days = nrow(lake_open), Modeled_lake_days = nrow(filter(held_out, model == "lake_mean")))
#Summers of data per lake in the models
held_out %>% filter(model == "lake_mean") %>% group_by(Lake) %>% summarise(Summers = n_distinct(year))


# Table 1. Final models -----------------------------------------------------
#Refit the final models to the same training data the hindcast tool was built from. "Held-out predictions.csv" has
#the water temp and the predictors with generic names: air = same-day air temp, avg = flexible moving average
#(7-day stream, 15-day lakes), DOY = day of year. Lakes are fit by REML, the same as the build script.
final_models <- list()
for (mod in c("stream_mean", "stream_max", "stream_min"))
  final_models[[mod]] <- glm(water ~ air + avg + DOY + I(DOY^2) + avg:DOY, data = filter(held_out, model == mod))
for (mod in c("lake_mean", "lake_max", "lake_min"))
  final_models[[mod]] <- lmer(water ~ air + avg + DOY + I(DOY^2) + (1 | Lake), data = filter(held_out, model == mod))

#R2 for the lakes: marginal (air and season only) and conditional (with the lake offsets), Nakagawa & Schielzeth.
#Same numbers as MuMIn::r.squaredGLMM() in the lake script, written out so it's clear what goes into them.
nakagawa_r2 <- function(m) {
  var_fixed <- var(as.vector(model.matrix(m) %*% fixef(m))) #variance explained by air temp and season
  var_lake  <- as.data.frame(VarCorr(m))$vcov[1]            #variance among lakes
  var_resid <- sigma(m)^2                                    #day-to-day variance left over
  c(R2m = var_fixed / (var_fixed + var_lake + var_resid), R2c = (var_fixed + var_lake) / (var_fixed + var_lake + var_resid))
}
#R2 for the stream (1 - SSE/SST, same as accuracy() and rsq_manual() in the stream script). For a Gaussian GLM with an identity
#link this is the ordinary R2 (Efron's pseudo-R2 gives the same number), so the manuscript just calls it R2
efron_r2 <- function(m) 1 - sum(residuals(m, type = "response")^2) / sum((m$y - mean(m$y))^2)

table1 <- list()
for (mod in names(final_models)) {
  m <- final_models[[mod]]
  est <- if (grepl("^stream", mod)) coef(m) else fixef(m)
  se <- sqrt(diag(as.matrix(vcov(m))))
  rows <- data.frame(Model = mod, Term = names(est), Estimate = unname(est), SE = unname(se))
  if (grepl("^lake", mod)) {
    re <- ranef(m, condVar = TRUE)$Lake
    rows <- bind_rows(rows,
      data.frame(Model = mod, Term = "Among-lake SD", Estimate = as.data.frame(VarCorr(m))$sdcor[1], SE = NA),
      data.frame(Model = mod, Term = paste("Offset:", rownames(re)), Estimate = re[, 1], SE = sqrt(as.numeric(attr(re, "postVar")))))
  }
  h <- filter(held_out, model == mod)
  r2 <- if (grepl("^stream", mod)) c(efron_r2(m), NA) else nakagawa_r2(m)
  rows <- bind_rows(rows, data.frame(Model = mod,
    #Term = c("n (days)", "R2 (Efron, or marginal)", "R2 conditional", "RMSE year left out", "RMSE lake left out"),
    Term = c("n (days)", "R2 (or marginal)", "R2 conditional", "RMSE year left out", "RMSE lake left out"),
    Estimate = c(nrow(h), r2[1], r2[2], sqrt(mean((h$water - h$loyo_fit)^2)),
                 if (grepl("^lake", mod)) sqrt(mean((h$water - h$lolo_fit)^2)) else NA), SE = NA))
  table1[[mod]] <- rows
}
table1 <- bind_rows(table1)
table1 %>% as_tibble() %>% mutate(across(where(is.numeric), ~ signif(.x, 4))) %>% print(n = 100)
#write.csv(table1, "Tables/Table 1 final models.csv", row.names = FALSE)
#fwrite(table1, "Tables/Table 1 final models.csv", row.names = FALSE, na = "NA", dateTimeAs = "write.csv")
#Table 1 in the main text now shows only how well the models fit and predict, and the lake offsets; the coefficients
#(with their standard errors) moved to Supplement S1, Table S1.9 (Will, Dec 2026)
coef_terms <- c("(Intercept)", "air", "avg", "DOY", "I(DOY^2)", "avg:DOY")
fwrite(filter(table1, !Term %in% coef_terms), "Tables/Table 1 model fit and lake offsets.csv", row.names = FALSE, na = "NA", dateTimeAs = "write.csv")
fwrite(filter(table1, Term %in% coef_terms), "Tables/Table S1.9 final model coefficients.csv", row.names = FALSE, na = "NA", dateTimeAs = "write.csv")

#Check: the coefficients match the parameter file the hindcast tool uses (should print ~0)
max(abs(table1$Estimate[table1$Term %in% c("(Intercept)", "air", "avg", "DOY", "I(DOY^2)", "avg:DOY")] -
          params$value[params$item == "coef"]))

#How the 7-day average's effect changes through the season (stream daily mean model, Results):
#slope for the 7-day average = avg + avg:DOY x DOY, from Jun 20 (DOY 171) to Sep 15 (DOY 258)
b <- coef(final_models$stream_mean)
c(Jun_20 = b[["avg"]] + b[["avg:DOY"]] * 171, Sep_15 = b[["avg"]] + b[["avg:DOY"]] * 258, Same_day_air = b[["air"]])


# Relative importance of the predictors (LMG, Supplement S1, Table S1.8) ---------
#Share of the explained variance (R2) that goes to each predictor in the final models, averaged over every order the
#predictors could be added in (LMG method, Lindeman et al. 1980; relaimpo package, Gromping 2006).
#Stream: the final model refit with lm (same fit as the glm). The interaction only enters after both of its terms.
#Lakes: lm with lake as a fixed factor held in every submodel (always = "Lake"), so the lake offsets are set aside and
#the rest of the R2 is split among air temperature and season. DOY and DOY^2 are split separately, but together they
#describe one seasonal curve, so the text also gives air terms vs season terms.
library(relaimpo) #for R2 decomposition
lmg_table <- list()
for (mod in c("stream_mean", "stream_max", "stream_min", "lake_mean", "lake_max", "lake_min")) {
  d <- filter(held_out, model == mod) %>% mutate(Lake = factor(Lake))
  ri <- if (grepl("^stream", mod)) {
    calc.relimp(lm(water ~ air + avg + DOY + I(DOY^2) + avg:DOY, data = d), type = "lmg", rela = TRUE)
  } else {
    calc.relimp(lm(water ~ Lake + air + avg + DOY + I(DOY^2), data = d), type = "lmg", rela = TRUE, always = "Lake")
  }
  lmg_table[[mod]] <- data.frame(Model = mod, Term = c(names(ri@lmg), "R2 of the model (%)", "R2 from the lake offsets (%)"),
                                 Percent = c(100 * unname(ri@lmg), 100 * ri@R2, 100 * (ri@R2 - ri@R2.decomp)))
}
lmg_table <- bind_rows(lmg_table)
lmg_table %>% mutate(Percent = round(Percent, 1)) %>% pivot_wider(names_from = Model, values_from = Percent)
#write.csv(lmg_table, "Tables/Table S1.8 relative importance of predictors.csv", row.names = FALSE)
fwrite(lmg_table, "Tables/Table S1.8 relative importance of predictors.csv", row.names = FALSE, na = "NA", dateTimeAs = "write.csv")

#Air temperature terms (same-day + moving average) vs season terms (DOY + DOY^2), % of the decomposed R2
lmg_table %>% group_by(Model) %>%
  summarise(Air_terms = sum(Percent[Term %in% c("air", "avg")]), Season_terms = sum(Percent[Term %in% c("DOY", "I(DOY^2)")]),
            Interaction = sum(Percent[Term == "avg:DOY"]))


# Held-out checks: prediction intervals and threshold days (Supplement S1) --------
#Each held-out day gets the same error adjustment as the hindcast tool: a typical miss for its predicted temp
#(spread line x sqrt(pi/2), at least 0.1 C) and the real shape of the held-out errors (empirical distribution of
#errors / typical miss). Stream and study lakes use the leave-one-year-out errors ("study"), new lakes the
#leave-one-lake-out errors ("new").
#The shape comes from held-out days with a similar predicted temperature (below 4, 4-8, 8-12 and above 12 C), the
#same classes as the error-adjusted thermal metrics below. One shape for all days found only 18 of the 36 held-out
#lake days above 16 C, because warm lake days tend to come in warmer than predicted (Will, Dec 2026)
heldout_chances <- function(mod, fit_col, group) {
  p <- params[params$model == mod, ]
  d <- held_out %>% filter(model == mod, !is.na(.data[[fit_col]])) %>% mutate(fit = .data[[fit_col]])
  d$typical_error <- pmax((get_value(p, "spread_intercept", group) + get_value(p, "spread_slope", group) * d$fit) * sqrt(pi / 2), 0.1)
  # std_errors <- get_value(p, "std_error", group)
  # error_shape <- ecdf(std_errors)
  # q <- quantile(std_errors, c(0.025, 0.975), names = FALSE)
  # d %>% mutate(PI_low = fit + q[1] * typical_error, PI_high = fit + q[2] * typical_error,
  #              p_max_above_16 = 1 - error_shape((16 - fit) / typical_error),
  #              p_mean_8_12 = error_shape((12 - fit) / typical_error) - error_shape((8 - fit) / typical_error),
  #              p_min_below_8 = error_shape((8 - fit) / typical_error))
  e <- p[p$item == "std_error" & p$group == group, ]
  class_errors <- split(e$value, e$term) #term = upper edge of the predicted temperature class (4, 8, 12, Inf)
  d$Class <- as.character(cut(d$fit, c(-Inf, 4, 8, 12, Inf), labels = c(4, 8, 12, Inf)))
  q <- sapply(class_errors, quantile, c(0.025, 0.975), names = FALSE) #2.5% and 97.5% errors of each class
  #Chance each day is at or below temperature x
  chance_below <- function(x) {
    out <- rep(NA_real_, nrow(d))
    for (k in names(class_errors)) {
      i <- which(d$Class == k)
      out[i] <- ecdf(class_errors[[k]])((x - d$fit[i]) / d$typical_error[i])
    }
    out
  }
  d %>% mutate(PI_low = fit + q[1, Class] * typical_error, PI_high = fit + q[2, Class] * typical_error,
               p_max_above_16 = 1 - chance_below(16),
               p_mean_8_12 = chance_below(12) - chance_below(8),
               p_min_below_8 = chance_below(8),
               p_above_14 = 1 - chance_below(14)) #only for the 14-16 C check in the warm extremes section
}

#95% prediction interval coverage in held-out data (should be close to 95%)
for (mod in c("stream_mean", "stream_max", "stream_min", "lake_mean", "lake_max", "lake_min")) {
  d <- heldout_chances(mod, "loyo_fit", "study")
  cat(mod, "held-out PI coverage:", round(100 * mean(d$water >= d$PI_low & d$water <= d$PI_high), 1), "%\n")
}

#Table S1.5: observed, point-estimate and error-adjusted logger days past each threshold in held-out years
thresholds <- tribble(
  ~Threshold,           ~stat,  ~past_obs,                              ~past_point,                         ~chance,
  "Daily max > 16 C",   "max",  function(x) x > 16,                     function(x) x > 16,                  "p_max_above_16",
  "Daily mean 8-12 C",  "mean", function(x) x >= 8 & x <= 12,           function(x) x >= 8 & x <= 12,        "p_mean_8_12",
  "Daily min < 8 C",    "min",  function(x) x < 8,                      function(x) x < 8,                   "p_min_below_8")
table_s1.5 <- list()
for (wb in c("stream", "lake")) {
  for (i in 1:3) {
    d <- heldout_chances(paste0(wb, "_", thresholds$stat[i]), "loyo_fit", "study")
    table_s1.5[[paste(wb, i)]] <- data.frame(Water_body = ifelse(wb == "stream", "Freshwater Creek", "Lakes"),
                                             Threshold = thresholds$Threshold[i],
                                             Observed = sum(thresholds$past_obs[[i]](d$water)),
                                             Point_estimate = sum(thresholds$past_point[[i]](d$fit)),
                                             Error_adjusted = sum(d[[thresholds$chance[i]]]))
  }
}
table_s1.5 <- bind_rows(table_s1.5)
table_s1.5
#write.csv(table_s1.5, "Tables/Table S1.5 held-out threshold days.csv", row.names = FALSE)
fwrite(table_s1.5, "Tables/Table S1.5 held-out threshold days.csv", row.names = FALSE, na = "NA", dateTimeAs = "write.csv")

#Why the error shape comes from days with a similar predicted temperature (Will, Dec 2026): with one shape for all days
#(the tool before Dec 2026), the expected held-out lake days above 16 C were about half the observed days, because warm
#lake days tend to come in warmer than predicted. Observed days, expected days with the classes (used) and with one shape,
#and the average error (observed - predicted, C) on days predicted above 12 C
shape_check <- function(mod) {
  d <- heldout_chances(mod, "loyo_fit", "study")
  one_shape <- ecdf(get_value(params[params$model == mod, ], "std_error", "study"))
  c(Observed = sum(d$water > 16), Expected_classes = sum(d$p_max_above_16),
    Expected_one_shape = sum(1 - one_shape((16 - d$fit) / d$typical_error)),
    Mean_error_predicted_above_12C = mean((d$water - d$fit)[d$fit > 12]))
}
print(round(rbind(Creek = shape_check("stream_max"), Lakes = shape_check("lake_max")), 2))

#The stream errors are right-skewed on warm days: on days predicted above 13 C, most days come in a bit cooler
#than predicted (median error below 0) but the few warmer days are much warmer
d <- heldout_chances("stream_max", "loyo_fit", "study") %>% filter(fit > 13)
c(Days = nrow(d), Median_error = median(d$water - d$fit), Mean_error = mean(d$water - d$fit))

#When did the observed days above 16 C happen? (all in 2023)
held_out %>% filter(model %in% c("stream_max", "lake_max"), water > 16) %>% count(model, year)


# Warm extremes: alternatives to the error adjustment (Supplement S1) ----------
#Stream daily max, leave-one-year-out, expected days above 16 C (observed = 20) with three other approaches:
#  1. Normal errors: same typical miss, but a bell curve instead of the real (right-skewed) error shape
#  2. Quantile regression: the final model fit at 49 quantiles (2% to 98%); chance = share of quantiles above 16 C
#  3. Log model: the final model on log(water + 1) with normal errors on that scale
# install.packages("quantreg")
# library(quantreg) #for quantile regression 
#Quantile regression in base R (Dec 2026). quantreg needs the SparseM package, whose compiled file is blocked by
#Windows Application Control on Will's laptop, so we fit the quantile lines ourselves. Iteratively reweighted least
#squares: each day is weighted by tau if it sits above the line (1 - tau if below), divided by the size of its miss,
#and the weighted fit is repeated until the line stops moving. This converges to the quantile regression line
#(the same answer as quantreg::rq). Returns the coefficients.
rq_base <- function(formula, tau, data, max_iterations = 1000, tol = 1e-9) {
  X <- model.matrix(formula, data)
  y <- model.response(model.frame(formula, data))
  b <- lm.fit(X, y)$coefficients #start from the ordinary least squares line
  for (i in 1:max_iterations) {
    r <- as.numeric(y - X %*% b)
    w <- ifelse(r > 0, tau, 1 - tau) / pmax(abs(r), 1e-8)
    b_new <- lm.wfit(X, y, w)$coefficients
    if (max(abs(b_new - b)) < tol) break
    b <- b_new
  }
  b_new
}
#Predictions from rq_base coefficients for new data
predict_rq_base <- function(b, formula, newdata) as.numeric(model.matrix(delete.response(terms(formula)), newdata) %*% b)
qr_formula <- water ~ air + avg + DOY + I(DOY^2) + avg:DOY #the final stream model
stream_max <- held_out %>% filter(model == "stream_max")
d <- heldout_chances("stream_max", "loyo_fit", "study")
normal_days <- sum(1 - pnorm((16 - d$fit) / d$typical_error))

taus <- seq(0.02, 0.98, by = 0.02)
quantile_days <- 0
log_fit <- rep(NA_real_, nrow(stream_max))
for (yr in sort(unique(stream_max$year))) {
  train <- filter(stream_max, year != yr); test <- filter(stream_max, year == yr)
  #Quantile regression
  # Q <- sapply(taus, function(tau) predict(rq(water ~ air + avg + DOY + I(DOY^2) + avg:DOY, tau = tau, data = train), newdata = test))
  Q <- sapply(taus, function(tau) predict_rq_base(rq_base(qr_formula, tau, train), qr_formula, test))
  Q <- t(apply(matrix(Q, nrow = nrow(test)), 1, sort)) #sort each day's quantiles in case they cross
  quantile_days <- quantile_days + sum(rowMeans(Q > 16))
  #Log model
  log_fit[stream_max$year == yr] <- predict(glm(log(water + 1) ~ air + avg + DOY + I(DOY^2) + avg:DOY, data = train), newdata = test)
}
log_error <- log(stream_max$water + 1) - log_fit
log_spread <- lm(abs(log_error) ~ log_fit)
log_days <- sum(1 - pnorm((log(16 + 1) - log_fit) / pmax(predict(log_spread) * sqrt(pi / 2), 0.01)))
#How many days does each approach expect at 14-16 C? (too many = the log model's problem)
log_days_14_16 <- sum(pnorm((log(16 + 1) - log_fit) / pmax(predict(log_spread) * sqrt(pi / 2), 0.01)) -
                        pnorm((log(14 + 1) - log_fit) / pmax(predict(log_spread) * sqrt(pi / 2), 0.01)))

warm_alternatives <- data.frame(Approach = c("Observed", "Point predictions", "Error-adjusted (used)", "Normal errors", "Quantile regression", "Log model"),
                                Days_above_16 = c(sum(stream_max$water > 16), sum(d$fit > 16), sum(d$p_max_above_16), normal_days, quantile_days, log_days))
warm_alternatives
c(Observed_14_16 = sum(stream_max$water > 14 & stream_max$water <= 16), Log_model_14_16 = log_days_14_16,
  #Error_adjusted_14_16 = sum((1 - ecdf(get_value(params[params$model == "stream_max", ], "std_error", "study"))((14 - d$fit) / d$typical_error)) - d$p_max_above_16))
  Error_adjusted_14_16 = sum(d$p_above_14 - d$p_max_above_16))
#write.csv(warm_alternatives, "Tables/Warm extreme alternatives.csv", row.names = FALSE)
fwrite(warm_alternatives, "Tables/Warm extreme alternatives.csv", row.names = FALSE, na = "NA", dateTimeAs = "write.csv")


# Uncertainty of yearly values (Supplement S1.4, Table S1.7) ------------------
#Errors on consecutive days are related, so they don't average out over a summer. First, how related:
#correlation between one day's held-out error and the next day's (within the same year and lake)
lag1 <- held_out %>%
  arrange(model, Lake, Date) %>%
  mutate(error = water - loyo_fit) %>%
  group_by(model, Lake, year) %>%
  mutate(next_error = lead(error), next_day = lead(Date)) %>%
  ungroup() %>%
  filter(!is.na(next_error) & next_day == Date + 1)
lag1 %>% group_by(model) %>% summarise(Day_to_day_correlation = cor(error, next_error))

#Then how far off held-out yearly values were: observed vs predicted for the same days, for years (stream) or
#lake-years (lakes) with at least 20 logger days. Stream = year left out; lakes = lake left out (the figures
#show the average lake, which stands for a lake outside the study)
yearly_errors <- function(mod, fit_col, group) {
  d <- heldout_chances(mod, fit_col, group)
  d %>% group_by(year, Lake) %>% filter(n() >= 20) %>%
    summarise(Mean = mean(water) - mean(fit),
              Max = max(water) - max(fit),
              Max_above_16 = 100 * (mean(water > 16) - mean(p_max_above_16)),
              Mean_8_12 = 100 * (mean(water >= 8 & water <= 12) - mean(p_mean_8_12)),
              Min_below_8 = 100 * (mean(water < 8) - mean(p_min_below_8)), .groups = "drop")
}
rms <- function(x) sqrt(mean(x^2))
table_s1.7 <- bind_rows(
  data.frame(Water_body = "Freshwater Creek (year left out)",
             Years = nrow(yearly_errors("stream_mean", "loyo_fit", "study")),
             Mean_of_daily_means = rms(yearly_errors("stream_mean", "loyo_fit", "study")$Mean),
             Highest_daily_max = rms(yearly_errors("stream_max", "loyo_fit", "study")$Max),
             Pct_max_above_16 = rms(yearly_errors("stream_max", "loyo_fit", "study")$Max_above_16),
             Pct_mean_8_12 = rms(yearly_errors("stream_mean", "loyo_fit", "study")$Mean_8_12),
             Pct_min_below_8 = rms(yearly_errors("stream_min", "loyo_fit", "study")$Min_below_8)),
  data.frame(Water_body = "Lakes (lake left out, new lake)",
             Years = nrow(yearly_errors("lake_mean", "lolo_fit", "new")),
             Mean_of_daily_means = rms(yearly_errors("lake_mean", "lolo_fit", "new")$Mean),
             Highest_daily_max = rms(yearly_errors("lake_max", "lolo_fit", "new")$Max),
             Pct_max_above_16 = rms(yearly_errors("lake_max", "lolo_fit", "new")$Max_above_16),
             Pct_mean_8_12 = rms(yearly_errors("lake_mean", "lolo_fit", "new")$Mean_8_12),
             Pct_min_below_8 = rms(yearly_errors("lake_min", "lolo_fit", "new")$Min_below_8)))
table_s1.7
#write.csv(table_s1.7, "Tables/Table S1.7 held-out error of yearly values.csv", row.names = FALSE)
fwrite(table_s1.7, "Tables/Table S1.7 held-out error of yearly values.csv", row.names = FALSE, na = "NA", dateTimeAs = "write.csv")

#(Figs 3a and 4a now show the error-adjusted MWMT and its simulated 95% band, from the thermal metrics section below.
#The hottest predicted day ran low in held-out summers, and the simulated hottest day ran high; MWMT was close.)
#Width of the yearly maximum band in Figs 3 and 4: 95% prediction interval of the hottest predicted day (median over years)
#for (site in c("Freshwater Creek", "Average lake (new lakes)")) {
  #hottest <- read_daily(site) %>% filter(!is.na(pred_max)) %>% group_by(Year) %>% slice_max(pred_max, n = 1, with_ties = FALSE)
  #cat(site, "hottest-day PI: median", round(median(hottest$pred_max_PI_low - hottest$pred_max), 1), "to +",
      #round(median(hottest$pred_max_PI_high - hottest$pred_max), 1), "C\n")
#}


# Table 2. Hindcast summary by water body (1949-2026) -------------------------
table2 <- list()
for (site in sites) {
  d <- read_daily(site); y <- read_yearly(site)
  table2[[site]] <- data.frame(Water_body = site, Years = nrow(y),
                               Mean_of_daily_means = mean(d$pred_mean, na.rm = TRUE),
                               Median_of_daily_means = median(d$pred_mean, na.rm = TRUE),
                               #Highest_daily_max = max(d$pred_max, na.rm = TRUE), #replaced by the error-adjusted MWMT, added after the thermal metrics section
                               Pct_max_above_16_mean = mean(y$Percent_days_max_above_16_error_adjusted),
                               Pct_max_above_16_median = median(y$Percent_days_max_above_16_error_adjusted),
                               Days_max_above_16_per_year = mean(y$Percent_days_max_above_16_error_adjusted / 100 * y$Days_predicted),
                               Pct_mean_8_12_mean = mean(y$Percent_days_mean_8_12_error_adjusted),
                               #Pct_mean_8_12_median = median(y$Percent_days_mean_8_12_error_adjusted))
                               Pct_mean_8_12_median = median(y$Percent_days_mean_8_12_error_adjusted),
                               #days with daily minimum below 8 C, the third threshold in the Methods (Will, Dec 2026)
                               Pct_min_below_8_mean = mean(y$Percent_days_min_below_8_error_adjusted),
                               Pct_min_below_8_median = median(y$Percent_days_min_below_8_error_adjusted))
}
table2 <- bind_rows(table2)
table2 %>% mutate(across(where(is.numeric), ~ round(.x, 2)))
#write.csv(table2, "Tables/Table 2 hindcast summary.csv", row.names = FALSE)
#fwrite(table2, "Tables/Table 2 hindcast summary.csv", row.names = FALSE, na = "NA", dateTimeAs = "write.csv")
#(saved after the thermal metrics section below, once the error-adjusted MWMT is added)


# Trends 1949-2026 (Results) ---------------------------------------------------
#Linear regression of each yearly value on year, reported per decade, plus the 1950s and 2020s (2020-2026) means
#(t and df = t statistic and residual degrees of freedom of the slope, reported with each p-value)
#Change_1949_2026 = change over the record: the rise of the trend line from the first to the last year (slope x 77 years
#for 1949-2026). The Results report every trend per decade and as this change, not as 1950s vs 2020s means (Will, Dec 2026)
trend_row <- function(site, metric, y) {
  f <- lm(y[[metric]] ~ y$Year)
  #data.frame(Site = site, Metric = metric, Per_decade = 10 * coef(f)[[2]], p = summary(f)$coefficients[2, 4],
  data.frame(Site = site, Metric = metric, Per_decade = 10 * coef(f)[[2]], t = summary(f)$coefficients[2, 3], df = f$df.residual, p = summary(f)$coefficients[2, 4],
             Mean_1950s = mean(y[[metric]][y$Year >= 1950 & y$Year <= 1959]),
             #Mean_2020s = mean(y[[metric]][y$Year >= 2020]))
             Mean_2020s = mean(y[[metric]][y$Year >= 2020]),
             Change_1949_2026 = coef(f)[[2]] * diff(range(y$Year[!is.na(y[[metric]])])))
}
trends <- list()
for (site in sites) {
  y <- read_yearly(site)
  #for (metric in c("Mean_of_daily_means", "Max_of_daily_maxes", "Percent_days_max_above_16_error_adjusted",
                   #"Percent_days_mean_8_12_error_adjusted", "Percent_days_min_below_8_error_adjusted"))
  #(the yearly maximum is now the error-adjusted MWMT: "Thermal metrics trends.csv" below)
  for (metric in c("Mean_of_daily_means", "Percent_days_max_above_16_error_adjusted",
                   "Percent_days_mean_8_12_error_adjusted", "Percent_days_min_below_8_error_adjusted"))
    trends[[paste(site, metric)]] <- trend_row(site, metric, y)
}

#Summer air temperature (Jun 20 - Sep 15, the stream season), years with at least 60 days of air data
air <- read.csv("Hindcast tool/Example air temperature - Cambridge Bay.csv") %>%
  mutate(Date = as.Date(Date), Year = year(Date), md = format(Date, "%m-%d")) %>%
  filter(md >= "06-20" & md <= "09-15" & Year >= first_year) %>%
  group_by(Year) %>%
  summarise(Summer_air = mean(Mean_air, na.rm = TRUE), Days = sum(!is.na(Mean_air)), .groups = "drop") %>%
  filter(Days >= 60)
trends[["air"]] <- trend_row("Cambridge Bay air", "Summer_air", air)
#Air temperature index of the open-water (4 C) season (Supplement S3.5; the index is made in "Lake Temperature Modeling Daily.R")
air_index <- read.csv("Newdata/Air 4 C season index.csv")
for (metric in c("Air_start", "Air_end", "Length")) trends[[paste("air index", metric)]] <- trend_row("Cambridge Bay air (4 C season index)", metric, air_index)

trends <- bind_rows(trends)
trends %>% as_tibble() %>% mutate(across(where(is.numeric), ~ signif(.x, 3))) %>% print(n = 50)
#write.csv(trends, "Tables/Trends 1949-2026.csv", row.names = FALSE)
fwrite(trends, "Tables/Trends 1949-2026.csv", row.names = FALSE, na = "NA", dateTimeAs = "write.csv")

#Warmest summers: the 2026 seasonal mean and how many days of air temperature it has
for (site in c("Freshwater Creek", "Average lake (new lakes)")) print(read_yearly(site) %>% slice_max(Mean_of_daily_means, n = 3) %>%
                                                                          dplyr::select(Year, Days_predicted, Mean_of_daily_means))


# Table S1.6. Point estimates vs error-adjusted percentages --------------------
#Point estimate = percent of days whose prediction crosses the threshold. Error-adjusted = from the yearly summary.
table_s1.6 <- list()
for (site in sites) {
  d <- read_daily(site); y <- read_yearly(site)
  point <- d %>% group_by(Year) %>%
    summarise(Point_max_above_16 = 100 * mean(pred_max > 16, na.rm = TRUE),
              Point_mean_8_12 = 100 * mean(pred_mean >= 8 & pred_mean <= 12, na.rm = TRUE),
              Point_min_below_8 = 100 * mean(pred_min < 8, na.rm = TRUE), .groups = "drop") %>%
    left_join(y, by = "Year")
  for (metric in c("Point_max_above_16", "Point_mean_8_12", "Point_min_below_8", "Percent_days_max_above_16_error_adjusted",
                   "Percent_days_mean_8_12_error_adjusted", "Percent_days_min_below_8_error_adjusted")) {
    row <- trend_row(site, metric, point)
    row$Mean <- mean(point[[metric]])
    table_s1.6[[paste(site, metric)]] <- row
  }
}
#table_s1.6 <- bind_rows(table_s1.6) %>% dplyr::select(Site, Metric, Mean, Mean_1950s, Mean_2020s, Per_decade, p)
#table_s1.6 <- bind_rows(table_s1.6) %>% dplyr::select(Site, Metric, Mean, Mean_1950s, Mean_2020s, Per_decade, t, df, p)
table_s1.6 <- bind_rows(table_s1.6) %>% dplyr::select(Site, Metric, Mean, Mean_1950s, Mean_2020s, Per_decade, t, df, p, Change_1949_2026)
table_s1.6 %>% as_tibble() %>% mutate(across(where(is.numeric), ~ round(.x, 3))) %>% print(n = 50)
#write.csv(table_s1.6, "Tables/Table S1.6 point estimate vs error adjusted.csv", row.names = FALSE)
fwrite(table_s1.6, "Tables/Table S1.6 point estimate vs error adjusted.csv", row.names = FALSE, na = "NA", dateTimeAs = "write.csv")
#(No lake day has a point prediction above 16 C, so those trends can't be fit: lm returns NA)


# Seasonal exposure and migration windows (Fig 5, Results) ----------------------
#Numbers for the Fig 5 paragraph. Two parts:
#  1. The seasonal curve in the 1950s vs 2020-2026: the average predicted daily mean for each day of the year
#     (smoothed with a 7-day centered moving average), when it peaks, and the days it sits at or above 8 C.
#     Averages of the point predictions are fine here (errors average out over the years in a decade); counts of
#     days past a threshold use the error-adjusted chances instead (part 2).
#  2. Freshwater Creek during the char migration windows on Fig 5 (tagging data; day of year):
#     out-migration, middle 50% of fish DOY 180-190 (about Jun 29 - Jul 9), middle 90% DOY 176-198 (Jun 25 - Jul 17);
#     return, middle 50% DOY 238-245 (about Aug 26 - Sep 2), middle 90% DOY 233-249 (Aug 21 - Sep 6).
#     Most of the hottest days fall outside these windows, when adults aren't in the creek, so the Results report the
#     windows next to the whole season (the heat wave section below also counts heat wave days inside each window).
#     Average daily mean and daily max in each window, and error-adjusted % of window days with daily max above 16 C
#     and with daily mean at 8-12 C, by decade and as a trend over 1949-2026.
#Lake periods for Fig 5c/d still to come from Matt.

smooth7 <- function(x) as.numeric(stats::filter(x, rep(1 / 7, 7), sides = 2))
season_curve <- list()
for (site in c("Freshwater Creek", "Average lake (new lakes)")) {
  d <- read_daily(site)
  for (period in c("1950s", "2020-2026")) {
    yrs <- if (period == "1950s") 1950:1959 else 2020:2026
    curve <- d %>% filter(Year %in% yrs) %>% group_by(DOY) %>% summarise(Mean = mean(pred_mean, na.rm = TRUE), .groups = "drop") %>%
      arrange(DOY) %>% mutate(Smooth = smooth7(Mean))
    warm <- curve$DOY[!is.na(curve$Smooth) & curve$Smooth >= 8]
    season_curve[[paste(site, period)]] <- data.frame(Site = site, Period = period,
      Peak_DOY = curve$DOY[which.max(curve$Smooth)], Peak_temp = max(curve$Smooth, na.rm = TRUE),
      First_DOY_8C = ifelse(length(warm) > 0, min(warm), NA), Last_DOY_8C = ifelse(length(warm) > 0, max(warm), NA),
      Days_at_or_above_8C = length(warm))
  }
}
season_curve <- bind_rows(season_curve)
season_curve %>% mutate(across(where(is.numeric), ~ round(.x, 1)))

migration_windows <- tribble(
  ~Window,          ~Fish,         ~First_DOY, ~Last_DOY,
  "Out-migration",  "middle 50%",  180,        190,
  "Out-migration",  "middle 90%",  176,        198,
  "Return",         "middle 50%",  238,        245,
  "Return",         "middle 90%",  233,        249)
stream_d <- read_daily("Freshwater Creek")
#The whole season goes in as a "window" too, so the windows can be compared side by side with the season
windows_and_season <- bind_rows(tibble(Window = "Whole season", Fish = "all days", First_DOY = 1, Last_DOY = 366), migration_windows)
migration <- list()
window_years <- list() #yearly values for each window, kept for the trend check at the end of the script
for (i in 1:nrow(windows_and_season)) {
  w <- stream_d %>% filter(DOY >= windows_and_season$First_DOY[i], DOY <= windows_and_season$Last_DOY[i]) %>%
    group_by(Year) %>%
    summarise(Mean = mean(pred_mean, na.rm = TRUE), Max = mean(pred_max, na.rm = TRUE),
              Pct_max_above_16 = 100 * mean(p_max_above_16, na.rm = TRUE), Days_max_above_16 = sum(p_max_above_16, na.rm = TRUE),
              Pct_mean_8_12 = 100 * mean(p_mean_8_12, na.rm = TRUE), .groups = "drop")
  window_years[[paste(windows_and_season$Window[i], windows_and_season$Fish[i])]] <- w
  for (metric in c("Mean", "Max", "Pct_max_above_16", "Days_max_above_16", "Pct_mean_8_12"))
    migration[[paste(i, metric)]] <- data.frame(Window = windows_and_season$Window[i], Fish = windows_and_season$Fish[i],
                                                trend_row("Freshwater Creek", metric, w))
}
migration <- bind_rows(migration)
migration %>% mutate(across(where(is.numeric), ~ signif(.x, 3)))
#write.csv(migration, "Tables/Migration window temperatures.csv", row.names = FALSE)
fwrite(migration, "Tables/Migration window temperatures.csv", row.names = FALSE, na = "NA", dateTimeAs = "write.csv")


# Thermal metrics for Arctic char (Supplement S3, Matt's metrics) -------------
#For each year (1949-2026) and water body, over the model dates (stream Jun 20 - Sep 15, lakes Jun 25 - Sep 30):
#  GDD  = growing degree days, base 4 C: sum of (daily mean - 4) on days above 4 C (Gendron et al. 2025 used a 4 C base for charr)
#  MDD  = melting degree days, base 0 C: sum of daily means above 0 C
#  MWAT = highest 7-day average of the daily means;  MWMT = highest 7-day average of the daily maximums
#  Max_1d ... Max_30d = highest 1, 2, 4, 14 and 30-day average of the daily means (the highest 7-day average is the MWAT)
#  Days_8C = days with daily mean at or above 8 C, the warm part of the season (bottom of the 8-12 C growth range;
#            the per-year version of the 1950s vs 2020-2026 seasonal-curve comparison below). Manuscript only, not in the shared files
#Point predictions smooth out the extremes (the same reason point predictions undercount days above 16 C), so every metric
#is also ERROR-ADJUSTED: we simulate 1,000 versions of each summer by adding realistic errors to the daily predictions, work out
#the metric for each version, and report the average (error-adjusted value) and the 2.5-97.5% range (95% band).
#The simulated errors are like the real held-out errors in three ways:
#  1. size: they grow with the predicted temperature (typical miss = spread line x sqrt(pi/2), same as the tool)
#  2. shape: drawn from the real (right-skewed) held-out errors of days with a similar predicted temperature (below 4, 4-8,
#     8-12 and above 12 C). The biggest misses in the stream data were on cold days early in the season (predicted near 0 C,
#     stream a few degrees warmer), and those misses don't happen on warm days, so they shouldn't be added to the hottest days.
#  3. persistence: a miss on one day carries into the next (day-to-day correlation of the held-out errors, ~0.85-0.95)
#Seasons missing more than 10% of their days are left out; degree days for seasons missing a few days are scaled up to a full season.

set.seed(1)
n_sims <- 1000
windows <- c(1, 2, 4, 14, 30) #the hottest 7-day mean is the MWAT

#Error pieces for one model and group ("study" = stream and study lakes, "new" = average lake)
temp_bins <- c(-Inf, 4, 8, 12, Inf) #predicted temperature classes for the error shape
#leave_out_lake / leave_out_year are only for the stricter held-out check at the end of this section
error_pieces <- function(mod, group, fit_col, leave_out_lake = NA, leave_out_year = NA) {
  p <- params[params$model == mod, ]
  a <- get_value(p, "spread_intercept", group); b <- get_value(p, "spread_slope", group)
  #Standardized held-out errors (error / typical miss), the same numbers as std_error in the parameter file
  h <- held_out %>% filter(model == mod, !is.na(.data[[fit_col]])) %>% arrange(Lake, Date) %>%
    mutate(fit = .data[[fit_col]], z = (water - fit) / pmax((a + b * fit) * sqrt(pi / 2), 0.1), Bin = cut(fit, temp_bins)) %>%
    filter(!(Lake %in% leave_out_lake), !(year %in% leave_out_year))
  #Day-to-day correlation (consecutive days, same year and lake), put on the normal scale used in the simulation
  #(rank-based, so the skewed shape doesn't matter)
  h_next <- h %>% group_by(Lake, year) %>% mutate(z_next = lead(z), next_day = lead(Date)) %>% ungroup() %>%
    filter(!is.na(z_next) & next_day == Date + 1)
  rho <- 2 * sin(pi / 6 * cor(h_next$z, h_next$z_next, method = "spearman"))
  list(a = a, b = b, rho = rho, std_errors = lapply(split(h$z, h$Bin), sort))
}

#Simulate n_sims versions of one season of daily predictions (fit = vector of days in date order, missing days NA)
simulate_season <- function(fit, ep) {
  n_days <- length(fit)
  z <- matrix(NA_real_, n_sims, n_days)
  z[, 1] <- rnorm(n_sims)
  for (t in seq_len(n_days)[-1]) z[, t] <- ep$rho * z[, t - 1] + sqrt(1 - ep$rho^2) * rnorm(n_sims) #errors that persist
  u <- pnorm(z) #turn into chances, then into real held-out errors of days with a similar predicted temperature
  std_error <- matrix(NA_real_, n_sims, n_days)
  bin <- cut(fit, temp_bins)
  for (k in levels(bin)) {
    days <- which(bin == k)
    se <- ep$std_errors[[k]]
    std_error[, days] <- se[pmax(1, ceiling(u[, days] * length(se)))]
  }
  typical <- matrix(pmax((ep$a + ep$b * fit) * sqrt(pi / 2), 0.1), n_sims, n_days, byrow = TRUE)
  pmax(matrix(fit, n_sims, n_days, byrow = TRUE) + std_error * typical, 0) #water can't go below 0 C
}

#Highest k-day average in each row (a window that includes a missing day is skipped)
max_window_mean <- function(x, k) {
  if (is.null(dim(x))) x <- matrix(x, nrow = 1)
  n_days <- ncol(x)
  window_sum <- 0
  for (j in 1:k) window_sum <- window_sum + x[, j:(n_days - k + j), drop = FALSE] #sum of day j of every k-day window
  apply(window_sum / k, 1, max, na.rm = TRUE)
}

#All the metrics for a set of seasons (rows) of daily means and daily maxes
season_metrics <- function(daily_mean, daily_max, scale) {
  if (is.null(dim(daily_mean))) { daily_mean <- matrix(daily_mean, nrow = 1); daily_max <- matrix(daily_max, nrow = 1) }
  out <- data.frame(GDD = scale * rowSums(pmax(daily_mean - 4, 0), na.rm = TRUE),
                    MDD = scale * rowSums(pmax(daily_mean, 0), na.rm = TRUE),
                    MWAT = max_window_mean(daily_mean, 7),
                    #MWMT = max_window_mean(daily_max, 7))
                    MWMT = max_window_mean(daily_max, 7),
                    Days_8C = scale * rowSums(daily_mean >= 8, na.rm = TRUE))
  for (k in windows) out[[paste0("Max_", k, "d")]] <- max_window_mean(daily_mean, k)
  out
}

metric_sites <- c("Freshwater Creek" = "stream", "Average lake (new lakes)" = "lake", "First Lake" = "lake", "Greiner Lake" = "lake",
                  "Inuhuktok Lake" = "lake", "Nakyulik Lake" = "lake", "Second Lake" = "lake")
metrics <- list()
for (site in names(metric_sites)) {
  wb <- metric_sites[[site]]
  group <- ifelse(site == "Average lake (new lakes)", "new", "study")
  ep_mean <- error_pieces(paste0(wb, "_mean"), group, ifelse(group == "new", "lolo_fit", "loyo_fit"))
  ep_max  <- error_pieces(paste0(wb, "_max"),  group, ifelse(group == "new", "lolo_fit", "loyo_fit"))
  d <- read_daily(site)
  season_days <- max(table(d$Year))
  for (yr in sort(unique(d$Year))) {
    s <- d %>% filter(Year == yr) %>% arrange(Date)
    s <- data.frame(Date = seq(min(s$Date), max(s$Date), by = "1 day")) %>% left_join(s, by = "Date") #missing days stay NA
    if (sum(!is.na(s$pred_mean)) < 0.9 * season_days) next
    scale <- season_days / sum(!is.na(s$pred_mean)) #scale degree days up for a few missing days
    point <- season_metrics(s$pred_mean, s$pred_max, scale)
    sim <- season_metrics(simulate_season(s$pred_mean, ep_mean), simulate_season(s$pred_max, ep_max), scale)
    metrics[[paste(site, yr)]] <- data.frame(Site = site, Year = yr, Metric = names(point), Point = unlist(point),
                                            Error_adjusted = colMeans(sim, na.rm = TRUE),
                                            Low_95 = apply(sim, 2, quantile, 0.025, na.rm = TRUE),
                                            High_95 = apply(sim, 2, quantile, 0.975, na.rm = TRUE))
  }
}
metrics <- bind_rows(metrics)
rownames(metrics) <- NULL
#write.csv(metrics, "Tables/Thermal metrics by year.csv", row.names = FALSE)
fwrite(metrics, "Tables/Thermal metrics by year.csv", row.names = FALSE, na = "NA", dateTimeAs = "write.csv")

#Summary and trends of the error-adjusted metrics, 1949-2026
metric_trends <- metrics %>% group_by(Site, Metric) %>%
  group_modify(~ {
    f <- lm(Error_adjusted ~ Year, data = .x)
    data.frame(Mean = mean(.x$Error_adjusted), Mean_point = mean(.x$Point), Mean_1950s = mean(.x$Error_adjusted[.x$Year >= 1950 & .x$Year <= 1959]),
               #Mean_2020_2026 = mean(.x$Error_adjusted[.x$Year >= 2020]), Per_decade = 10 * coef(f)[[2]], p = summary(f)$coefficients[2, 4],
               Mean_2020_2026 = mean(.x$Error_adjusted[.x$Year >= 2020]), Per_decade = 10 * coef(f)[[2]], t = summary(f)$coefficients[2, 3], df = f$df.residual, p = summary(f)$coefficients[2, 4],
               Change_1949_2026 = coef(f)[[2]] * diff(range(.x$Year)),
               Band_width = mean(.x$High_95 - .x$Low_95))
  }) %>% ungroup()
metric_trends %>% filter(Site %in% c("Freshwater Creek", "Average lake (new lakes)")) %>%
  mutate(across(where(is.numeric), ~ signif(.x, 3))) %>% print(n = 40)
#write.csv(metric_trends, "Tables/Thermal metrics trends.csv", row.names = FALSE)
fwrite(metric_trends, "Tables/Thermal metrics trends.csv", row.names = FALSE, na = "NA", dateTimeAs = "write.csv")

#Table 2: add the error-adjusted MWMT (highest 7-day average of the daily maximums), averaged across years. It replaces the
#highest predicted daily maximum: in held-out summers the error-adjusted MWMT was within 0.3 C of the observed value on average
table2 <- table2 %>% left_join(metrics %>% filter(Metric == "MWMT") %>% group_by(Site) %>%
                                 summarise(MWMT_mean = mean(Error_adjusted), .groups = "drop"), by = c("Water_body" = "Site")) %>%
  relocate(MWMT_mean, .after = Median_of_daily_means)
table2 %>% mutate(across(where(is.numeric), ~ round(.x, 2)))
fwrite(table2, "Tables/Table 2 hindcast summary.csv", row.names = FALSE, na = "NA", dateTimeAs = "write.csv")

#Width of the MWMT band in Figs 3a and 4a: 2.5-97.5% of the simulated MWMT, below and above the
#error-adjusted value (median over years)
metrics %>% filter(Metric == "MWMT", Site %in% c("Freshwater Creek", "Average lake (new lakes)")) %>% group_by(Site) %>%
  summarise(Below = median(Low_95 - Error_adjusted), Above = median(High_95 - Error_adjusted), Width = median(High_95 - Low_95))


#Check the error adjustment on held-out data: for each held-out summer with at least 60 logger days, simulate the metrics from
#the held-out predictions (over the same days as the logger) and see whether the observed value falls inside the 95% band
#(should be about 95% of summers) and whether the error-adjusted value is closer to the observed value than the point prediction.
#Stream and study lakes = year left out ("study"); new lakes = lake left out ("new"), which stands for the average lake.
#Stricter version: the summer being checked doesn't get to use its own errors (that year, or that lake for "new", is left out
#of the error shape too). This matters because most of the big warm misses came from one summer (2023).
check_sets <- tribble(
  ~Water_body, ~Check,                ~group,  ~fit_col,
  "stream",    "Year left out",       "study", "loyo_fit",
  "lake",      "Year left out",       "study", "loyo_fit",
  "lake",      "Lake left out (new)", "new",   "lolo_fit")
set.seed(1)
metric_check <- list()
for (i in 1:nrow(check_sets)) {
  wb <- check_sets$Water_body[i]; group <- check_sets$group[i]; fit_col <- check_sets$fit_col[i]
  hm <- held_out %>% filter(model == paste0(wb, "_mean")) %>% dplyr::select(Date, year, Lake, obs_mean = water, fit_mean = all_of(fit_col))
  hx <- held_out %>% filter(model == paste0(wb, "_max")) %>% dplyr::select(Date, Lake, obs_max = water, fit_max = all_of(fit_col))
  h <- inner_join(hm, hx, by = c("Date", "Lake")) %>% filter(!is.na(fit_mean) & !is.na(fit_max))
  for (g in split(h, list(h$Lake, h$year), drop = TRUE)) {
    if (nrow(g) < 60) next
    lake <- g$Lake[1]; yr <- g$year[1]
    g <- data.frame(Date = seq(min(g$Date), max(g$Date), by = "1 day")) %>% left_join(g, by = "Date") #days without a logger stay NA
    obs <- season_metrics(g$obs_mean, g$obs_max, 1)
    point <- season_metrics(g$fit_mean, g$fit_max, 1)
    for (version in c("All held-out errors", "Own summer left out")) {
      drop_lake <- ifelse(version == "Own summer left out" & group == "new", lake, NA)
      drop_year <- ifelse(version == "Own summer left out" & group == "study", yr, NA)
      ep_mean <- error_pieces(paste0(wb, "_mean"), group, fit_col, drop_lake, drop_year)
      ep_max  <- error_pieces(paste0(wb, "_max"),  group, fit_col, drop_lake, drop_year)
      sim <- season_metrics(simulate_season(g$fit_mean, ep_mean), simulate_season(g$fit_max, ep_max), 1)
      metric_check[[paste(i, lake, yr, version)]] <- data.frame(Water_body = wb, Check = check_sets$Check[i], Errors = version,
        Lake = lake, Year = yr, Days = sum(!is.na(g$obs_mean)), Metric = names(obs), Observed = unlist(obs), Point = unlist(point),
        Error_adjusted = colMeans(sim, na.rm = TRUE),
        Low_95 = apply(sim, 2, quantile, 0.025, na.rm = TRUE), High_95 = apply(sim, 2, quantile, 0.975, na.rm = TRUE))
    }
  }
}
metric_check <- bind_rows(metric_check)
rownames(metric_check) <- NULL
#Summers checked, % of summers inside the 95% band, average miss (observed - predicted) and average size of the miss
metric_check_summary <- metric_check %>% group_by(Water_body, Check, Errors, Metric) %>%
  summarise(Summers = n(), Inside_95_band = 100 * mean(Observed >= Low_95 & Observed <= High_95),
            Point_miss = mean(Observed - Point), Error_adjusted_miss = mean(Observed - Error_adjusted),
            Point_abs_miss = mean(abs(Observed - Point)), Error_adjusted_abs_miss = mean(abs(Observed - Error_adjusted)), .groups = "drop")
metric_check_summary %>% mutate(across(where(is.numeric), ~ round(.x, 2))) %>% print(n = 70)
#write.csv(metric_check, "Tables/Thermal metrics held-out check.csv", row.names = FALSE)
fwrite(metric_check, "Tables/Thermal metrics held-out check.csv", row.names = FALSE, na = "NA", dateTimeAs = "write.csv")
#write.csv(metric_check_summary, "Tables/Thermal metrics held-out check summary.csv", row.names = FALSE)
fwrite(metric_check_summary, "Tables/Thermal metrics held-out check summary.csv", row.names = FALSE, na = "NA", dateTimeAs = "write.csv")


# Heat waves (Hobday et al. 2016), Supplement S3 --------------------------------
#A heat wave = at least 5 days in a row when the daily mean is above the 90th percentile for that day of the season, with
#gaps of 2 days or less between heat waves joined into one (Hobday et al. 2016). The 90th percentile ("threshold") and the
#average ("climatology") for each day of the season come from the 1961-1990 baseline (WMO reference period for long-term
#climate change): all baseline days within 5 days either side (11-day window), then smoothed with a 31-day moving average.
#Only the model dates are covered, so these are summer heat waves (one running past either end of the window is cut off).
#Per year: number of heat waves, heat wave days, peak intensity (highest daily mean minus the climatology during a heat
#wave, C; blank if there wasn't one) and cumulative intensity (daily mean minus climatology added up over heat wave days, C-days).
#Error-adjusted the same way as the metrics above: 1,000 simulated versions of the whole 1949-2026 record, each with its own
#1961-1990 threshold, then the average and 2.5-97.5% range of each year's numbers across the simulations.

set.seed(1)
baseline_years <- 1961:1990
season_first_day <- c(stream = "06-20", lake = "06-25") #first day of the model dates

#Climatology and threshold for each day of the season. x = array of seasons [simulation, year, day of season],
#with only the baseline years in it. Returns matrices [simulation, day of season].
smooth31 <- function(m) matrix(sapply(1:ncol(m), function(i) rowMeans(m[, max(1, i - 15):min(ncol(m), i + 15), drop = FALSE], na.rm = TRUE)), nrow = nrow(m))
baseline_climatology <- function(x) {
  n_days <- dim(x)[3]
  clim <- thr <- matrix(NA_real_, dim(x)[1], n_days)
  for (i in 1:n_days) {
    window_days <- matrix(x[, , max(1, i - 5):min(n_days, i + 5)], nrow = dim(x)[1]) #every baseline value in the 11-day window
    clim[, i] <- rowMeans(window_days, na.rm = TRUE)
    thr[, i] <- apply(window_days, 1, quantile, 0.9, na.rm = TRUE, names = FALSE)
  }
  list(clim = smooth31(clim), thr = smooth31(thr))
}

#Heat waves in one season (temp, thr and clim = vectors for each day of the season).
#doy (stream only) = day of year of each day of the season, to count heat wave days inside each migration window
heat_waves <- function(temp, thr, clim, doy = NULL) {
  hot <- !is.na(temp) & temp > thr
  runs <- rle(hot)
  run_end <- cumsum(runs$lengths); run_start <- run_end - runs$lengths + 1
  hw <- which(runs$values & runs$lengths >= 5) #5 or more days in a row above the threshold
  hw_days <- c()
  if (length(hw) > 0) {
    hw_start <- run_start[hw]; hw_end <- run_end[hw]
    new_hw <- c(TRUE, hw_start[-1] - hw_end[-length(hw_end)] - 1 > 2) #a gap of 2 days or less joins two heat waves
    hw_start <- tapply(hw_start, cumsum(new_hw), min); hw_end <- tapply(hw_end, cumsum(new_hw), max)
    hw_days <- unlist(mapply(seq, hw_start, hw_end))
  }
  # if (length(hw) == 0) return(c(Heat_waves = 0, Heat_wave_days = 0, Peak_intensity = NA, Cumulative_intensity = 0))
  out <- c(Heat_waves = if (length(hw) > 0) length(hw_start) else 0, Heat_wave_days = length(hw_days),
           Peak_intensity = if (length(hw) > 0) max(temp[hw_days] - clim[hw_days], na.rm = TRUE) else NA,
           Cumulative_intensity = sum(temp[hw_days] - clim[hw_days], na.rm = TRUE))
  if (!is.null(doy)) for (i in 1:nrow(migration_windows)) #migration windows from the Fig 5 section above
    out[paste0("Heat_wave_days_", migration_windows$Window[i], "_", sub("middle ", "", sub("%", "", migration_windows$Fish[i])))] <-
      sum(doy[hw_days] >= migration_windows$First_DOY[i] & doy[hw_days] <= migration_windows$Last_DOY[i])
  out
}

heatwaves <- list()
for (site in names(metric_sites)) {
  wb <- metric_sites[[site]]
  group <- ifelse(site == "Average lake (new lakes)", "new", "study")
  ep_mean <- error_pieces(paste0(wb, "_mean"), group, ifelse(group == "new", "lolo_fit", "loyo_fit"))
  d <- read_daily(site) %>% mutate(Day = as.numeric(Date - as.Date(paste0(Year, "-", season_first_day[[wb]]))) + 1)
  season_days <- max(d$Day)
  #Keep the same seasons as the metrics above (no more than 10% of days missing)
  years <- d %>% group_by(Year) %>% summarise(n = sum(!is.na(pred_mean))) %>% filter(n >= 0.9 * season_days) %>% pull(Year)
  #Point predictions and simulated seasons for every year: [simulation, year, day of season]
  point <- matrix(NA_real_, length(years), season_days)
  sims <- array(NA_real_, c(n_sims, length(years), season_days))
  for (j in seq_along(years)) {
    s <- d %>% filter(Year == years[j])
    point[j, s$Day] <- s$pred_mean
    sims[, j, ] <- simulate_season(point[j, ], ep_mean)
  }
  base <- years %in% baseline_years
  point_base <- baseline_climatology(array(point[base, ], c(1, sum(base), season_days)))
  sim_base <- baseline_climatology(sims[, base, , drop = FALSE])
  for (j in seq_along(years)) {
    doy <- if (wb == "stream") yday(as.Date(paste0(years[j], "-", season_first_day[[wb]])) + 0:(season_days - 1)) else NULL
    hw_point <- heat_waves(point[j, ], point_base$thr[1, ], point_base$clim[1, ], doy)
    hw_sim <- t(sapply(1:n_sims, function(k) heat_waves(sims[k, j, ], sim_base$thr[k, ], sim_base$clim[k, ], doy)))
    heatwaves[[paste(site, years[j])]] <- data.frame(Site = site, Year = years[j], Metric = names(hw_point), Point = hw_point,
                                                    Error_adjusted = colMeans(hw_sim, na.rm = TRUE),
                                                    Low_95 = apply(hw_sim, 2, quantile, 0.025, na.rm = TRUE, names = FALSE),
                                                    High_95 = apply(hw_sim, 2, quantile, 0.975, na.rm = TRUE, names = FALSE),
                                                    Share_with_heat_wave = mean(hw_sim[, "Heat_waves"] > 0))
  }
}
heatwaves <- bind_rows(heatwaves)
rownames(heatwaves) <- NULL
#write.csv(heatwaves, "Tables/Heat waves by year.csv", row.names = FALSE)
fwrite(heatwaves, "Tables/Heat waves by year.csv", row.names = FALSE, na = "NA", dateTimeAs = "write.csv")

#Summary and trends, 1949-2026: average per summer in the 1950s and in 2020-2026 (the same periods as the other metrics;
#the 1961-1990 baseline still defines what a heat wave is), and change per decade
#(peak intensity only averages the summers that had a heat wave)
heatwave_trends <- heatwaves %>% filter(!is.na(Error_adjusted)) %>% group_by(Site, Metric) %>%
  group_modify(~ {
    f <- lm(Error_adjusted ~ Year, data = .x)
    #data.frame(Mean_1961_1990 = mean(.x$Error_adjusted[.x$Year %in% baseline_years]),
               #Mean_2017_2026 = mean(.x$Error_adjusted[.x$Year >= 2017]),
               #Point_1961_1990 = mean(.x$Point[.x$Year %in% baseline_years], na.rm = TRUE),
               #Point_2017_2026 = mean(.x$Point[.x$Year >= 2017], na.rm = TRUE),
    data.frame(Mean_1950s = mean(.x$Error_adjusted[.x$Year >= 1950 & .x$Year <= 1959]),
               Mean_2020_2026 = mean(.x$Error_adjusted[.x$Year >= 2020]),
               Point_1950s = mean(.x$Point[.x$Year >= 1950 & .x$Year <= 1959], na.rm = TRUE),
               Point_2020_2026 = mean(.x$Point[.x$Year >= 2020], na.rm = TRUE),
               #Per_decade = 10 * coef(f)[[2]], p = summary(f)$coefficients[2, 4])
               #Per_decade = 10 * coef(f)[[2]], t = summary(f)$coefficients[2, 3], df = f$df.residual, p = summary(f)$coefficients[2, 4])
               Per_decade = 10 * coef(f)[[2]], t = summary(f)$coefficients[2, 3], df = f$df.residual, p = summary(f)$coefficients[2, 4],
               Change_1949_2026 = coef(f)[[2]] * diff(range(.x$Year)))
  }) %>% ungroup()
heatwave_trends %>% filter(Site %in% c("Freshwater Creek", "Average lake (new lakes)")) %>%
  mutate(across(where(is.numeric), ~ signif(.x, 3))) %>% print(n = 20)
#write.csv(heatwave_trends, "Tables/Heat wave trends.csv", row.names = FALSE)
fwrite(heatwave_trends, "Tables/Heat wave trends.csv", row.names = FALSE, na = "NA", dateTimeAs = "write.csv")


# Trend check: are neighboring years related? (Results, Supplements S1 and S3) ---
#A trend's p-value assumes each year is independent of the next. If warm (or cool) summers come in runs, a trend
#looks more certain than it really is. For every trend we report: (1) the correlation between one year's departure
#from the trend line and the next year's (lag-1 autocorrelation of the residuals), and (2) the same trend refit
#allowing for that correlation (regression with AR(1) errors, base R arima(), fit by maximum likelihood).
#If the AR(1) p-values tell the same story, the ordinary trends stand.
trend_ar1 <- function(y, year) {
  all_years <- min(year):max(year)
  y_full <- y[match(all_years, year)] #one row per year, gaps as NA
  ols <- lm(y_full ~ all_years)
  r <- y_full - predict(ols, newdata = data.frame(all_years = all_years))
  year_c <- cbind(Year = all_years - mean(all_years)) #centered year, so arima fits more easily
  ar <- arima(y_full, order = c(1, 0, 0), xreg = year_c, method = "ML")
  slope <- ar$coef[["Year"]]; se <- sqrt(ar$var.coef["Year", "Year"])
  data.frame(Years = sum(!is.na(y_full)), Per_decade = 10 * coef(ols)[[2]], p = summary(ols)$coefficients[2, 4],
             Lag1_autocorrelation = acf(r, lag.max = 1, na.action = na.pass, plot = FALSE)$acf[2],
             AR1 = ar$coef[["ar1"]], Per_decade_AR1 = 10 * slope, p_AR1 = 2 * pnorm(-abs(slope / se)))
}

trend_check <- list()
#Main text trends (Table 2 / Trends 1949-2026): yearly summaries of each water body, and summer air temperature
for (site in sites) {
  y <- read_yearly(site)
  #for (metric in c("Mean_of_daily_means", "Max_of_daily_maxes", "Percent_days_max_above_16_error_adjusted",
                   #"Percent_days_mean_8_12_error_adjusted", "Percent_days_min_below_8_error_adjusted"))
  #(the yearly maximum is now the error-adjusted MWMT, checked with the S3 thermal metrics below)
  for (metric in c("Mean_of_daily_means", "Percent_days_max_above_16_error_adjusted",
                   "Percent_days_mean_8_12_error_adjusted", "Percent_days_min_below_8_error_adjusted"))
    trend_check[[paste(site, metric)]] <- data.frame(Set = "Main text", Site = site, Metric = metric, trend_ar1(y[[metric]], y$Year))
}
#(air = summer air temperature by year, from the "Trends 1949-2026" section above)
trend_check[["air"]] <- data.frame(Set = "Main text", Site = "Cambridge Bay air", Metric = "Summer_air", trend_ar1(air$Summer_air, air$Year))
#Supplement S3: thermal metrics, heat waves, and the air temperature index of the 4 C season
for (set in list(list("S3 thermal metrics", read.csv("Tables/Thermal metrics by year.csv")),
                 list("S3 heat waves", read.csv("Tables/Heat waves by year.csv")))) {
  d <- set[[2]]
  for (site in unique(d$Site)) for (metric in unique(d$Metric)) {
    s <- filter(d, Site == site, Metric == metric, !is.na(Error_adjusted))
    if (nrow(s) == 0) next #the migration-window heat wave counts are for the creek only
    trend_check[[paste(set[[1]], site, metric)]] <- data.frame(Set = set[[1]], Site = site, Metric = metric, trend_ar1(s$Error_adjusted, s$Year))
  }
}
#Fig 5 paragraph: Freshwater Creek migration windows (window_years from the "Seasonal exposure and migration windows" section)
for (window in names(window_years)) for (metric in c("Mean", "Max", "Pct_max_above_16", "Days_max_above_16", "Pct_mean_8_12"))
  trend_check[[paste(window, metric)]] <- data.frame(Set = "Main text (Fig 5 windows)", Site = paste("Freshwater Creek,", window), Metric = metric,
                                                    trend_ar1(window_years[[window]][[metric]], window_years[[window]]$Year))
air_season <- read.csv("Newdata/Air 4 C season index.csv") #from "Lake Temperature Modeling Daily.R"
for (metric in c("Air_start", "Air_end", "Length"))
  trend_check[[metric]] <- data.frame(Set = "S3 air season index", Site = "Cambridge Bay air", Metric = metric, trend_ar1(air_season[[metric]], air_season$Year))
trend_check <- bind_rows(trend_check)
rownames(trend_check) <- NULL
#write.csv(trend_check, "Tables/Trend autocorrelation check.csv", row.names = FALSE)
fwrite(trend_check, "Tables/Trend autocorrelation check.csv", row.names = FALSE, na = "NA", dateTimeAs = "write.csv")

#Summary: how related neighboring years are, and how many trends stay below p = 0.05 once that's allowed for
trend_check %>% group_by(Set) %>%
  summarise(Trends = n(), Lag1_median = median(Lag1_autocorrelation), Lag1_max = max(Lag1_autocorrelation),
            Significant_OLS = sum(p < 0.05), Significant_AR1 = sum(p_AR1 < 0.05), .groups = "drop")
#Trends whose conclusion changes
trend_check %>% filter((p < 0.05) != (p_AR1 < 0.05)) %>% mutate(across(where(is.numeric), ~ signif(.x, 3)))


# Hindcast files to share (Data availability) ------------------------------------
#Clean copies of the Cambridge Bay hindcasts for anyone who wants the paper's products. They go in the "Hindcast tool"
#folder, so the tool, its parameter file, the Cambridge Bay air record and the hindcasts are all in one folder that can be
#zipped and shared (see "Hindcast tool/README.md" for the column definitions). Compared with the tool's working files in
#"Newdata/Hindcast exports/": 1949-2026 only, plain column names with units, temperatures rounded to 0.1 C, the yearly
#maximum error-adjusted (MWMT), and the lakes stacked in one file (Site column; "Average lake" = no lake offset, for
#lakes outside the study). Model dates only: Freshwater Creek 20 June - 15 September, lakes 25 June - 30 September.
#  1. daily hindcasts: predicted daily mean, maximum and minimum water temperature with 95% prediction intervals, the
#     chance that each day was past each threshold, and the air temperatures they were predicted from
#  2. yearly summaries: the values in Table 2 and Figs 3 and 4 (error-adjusted)
#  3. thermal metrics and heat waves by year: Supplement S3 (error-adjusted, with 95% bands)
#All intervals are 95% prediction intervals (PI95): where the actual value is expected to fall, not a confidence interval of the mean
product_dir <- "Hindcast tool/Cambridge Bay hindcasts 1949-2026"
dir.create(product_dir, showWarnings = FALSE)
product_site <- c("Freshwater Creek" = "Freshwater Creek", "First Lake" = "First Lake", "Greiner Lake" = "Greiner Lake",
                  "Inuhuktok Lake" = "Inuhuktok Lake", "Nakyulik Lake" = "Nakyulik Lake", "Second Lake" = "Second Lake",
                  "Average lake (new lakes)" = "Average lake")
product_daily <- function(site) read_daily(site) %>%
  transmute(Site = product_site[[site]], Date, Year, DOY,
            Air_mean_C = Mean_air, Air_max_C = Max_air, Air_min_C = Min_air,
            #Water_mean_C = pred_mean, Water_mean_lower95_C = pred_mean_PI_low, Water_mean_upper95_C = pred_mean_PI_high,
            Water_mean_C = pred_mean, Water_mean_PI95_lower_C = pred_mean_PI_low, Water_mean_PI95_upper_C = pred_mean_PI_high,
            #Water_max_C = pred_max, Water_max_lower95_C = pred_max_PI_low, Water_max_upper95_C = pred_max_PI_high,
            Water_max_C = pred_max, Water_max_PI95_lower_C = pred_max_PI_low, Water_max_PI95_upper_C = pred_max_PI_high,
            #Water_min_C = pred_min, Water_min_lower95_C = pred_min_PI_low, Water_min_upper95_C = pred_min_PI_high,
            Water_min_C = pred_min, Water_min_PI95_lower_C = pred_min_PI_low, Water_min_PI95_upper_C = pred_min_PI_high,
            Prob_max_above_16C = p_max_above_16, Prob_mean_8_to_12C = p_mean_8_12, Prob_min_below_8C = p_min_below_8) %>%
  mutate(across(starts_with("Water_"), ~ round(.x, 1)), across(starts_with("Prob_"), ~ round(.x, 3)))
product_yearly <- function(site) {
  mwmt <- metrics %>% filter(Site == site, Metric == "MWMT") %>%
    #dplyr::select(Year, MWMT_C = Error_adjusted, MWMT_lower95_C = Low_95, MWMT_upper95_C = High_95)
    dplyr::select(Year, MWMT_C = Error_adjusted, MWMT_PI95_lower_C = Low_95, MWMT_PI95_upper_C = High_95)
  read_yearly(site) %>% left_join(mwmt, by = "Year") %>%
    transmute(Site = product_site[[site]], Year, Days_predicted, Mean_daily_mean_C = Mean_of_daily_means,
              #MWMT_C, MWMT_lower95_C, MWMT_upper95_C,
              MWMT_C, MWMT_PI95_lower_C, MWMT_PI95_upper_C,
              Pct_days_max_above_16C = Percent_days_max_above_16_error_adjusted,
              Pct_days_mean_8_to_12C = Percent_days_mean_8_12_error_adjusted,
              Pct_days_min_below_8C = Percent_days_min_below_8_error_adjusted) %>%
    mutate(across(ends_with("_C"), ~ round(.x, 1)), across(starts_with("Pct_"), ~ round(.x, 1)))
}
metric_units <- function(m) case_when(m %in% c("GDD", "MDD", "Cumulative_intensity") ~ "C-days", m == "Heat_waves" ~ "count",
                                      grepl("^Heat_wave_days", m) ~ "days", TRUE ~ "C")
product_metrics <- function(site) bind_rows(metrics %>% filter(Site == site), heatwaves %>% filter(Site == site)) %>%
  #filter(!is.na(Error_adjusted)) %>%
  filter(!is.na(Error_adjusted), Metric != "Days_8C") %>% #Days_8C is for the manuscript; the shared files keep their metrics (Supplement S2)
  transmute(Site = product_site[[site]], Year, Metric, Units = metric_units(Metric),
            #Error_adjusted, Lower95 = Low_95, Upper95 = High_95) %>%
            Error_adjusted, PI95_lower = Low_95, PI95_upper = High_95) %>%
  #mutate(across(c(Error_adjusted, Lower95, Upper95), ~ ifelse(Units %in% c("C", "C-days"), round(.x, 1), round(.x, 2))))
  mutate(across(c(Error_adjusted, PI95_lower, PI95_upper), ~ ifelse(Units %in% c("C", "C-days"), round(.x, 1), round(.x, 2))))
product_lakes <- setdiff(names(product_site), "Freshwater Creek")
products <- list("daily hindcast" = product_daily, "yearly summary" = product_yearly, "thermal metrics and heat waves by year" = product_metrics)
for (k in names(products)) {
  fwrite(products[[k]]("Freshwater Creek"), paste0(product_dir, "/Freshwater Creek ", k, " 1949-2026.csv"), row.names = FALSE, na = "NA", dateTimeAs = "write.csv")
  fwrite(bind_rows(lapply(product_lakes, products[[k]])), paste0(product_dir, "/Lakes ", k, " 1949-2026.csv"), row.names = FALSE, na = "NA", dateTimeAs = "write.csv")
}
list.files(product_dir)


# Simulated daily temperatures for the figures (Figs 3c-d, 4c-d, 5, S3.1) -------
#The figures of daily temperatures show error-adjusted values, like the statistics (Will, Dec 2026). Point predictions
#are too smooth: they almost never reach 16 C in the lakes, while the error-adjusted counts say some days do. Same
#simulation as the thermal metrics above (held-out error size, shape and day-to-day persistence), done separately for
#the daily mean, maximum and minimum. 10 simulated summers per year are kept: Fig 5 plots the first one (one plausible
#version of each summer), and the decade distributions and yearly boxplots pool all 10. The average of the simulated
#summers for a day is its error-adjusted daily value (used for the curves in Fig 5).
set.seed(1)
n_fig_sims <- 10
fig_sims <- list()
for (site in c("Freshwater Creek", "Average lake (new lakes)")) {
  wb <- metric_sites[[site]]
  group <- ifelse(site == "Average lake (new lakes)", "new", "study")
  fit_col <- ifelse(group == "new", "lolo_fit", "loyo_fit")
  ep <- list(mean = error_pieces(paste0(wb, "_mean"), group, fit_col), max = error_pieces(paste0(wb, "_max"), group, fit_col),
             min = error_pieces(paste0(wb, "_min"), group, fit_col))
  d <- read_daily(site)
  for (yr in sort(unique(d$Year))) {
    s <- d %>% filter(Year == yr) %>% arrange(Date)
    s <- data.frame(Date = seq(min(s$Date), max(s$Date), by = "1 day")) %>% left_join(s, by = "Date") #missing days stay NA
    sim <- list(mean = simulate_season(s$pred_mean, ep$mean)[1:n_fig_sims, , drop = FALSE],
                max = simulate_season(s$pred_max, ep$max)[1:n_fig_sims, , drop = FALSE],
                min = simulate_season(s$pred_min, ep$min)[1:n_fig_sims, , drop = FALSE])
    fig_sims[[paste(site, yr)]] <- data.frame(Site = site, Year = yr, DOY = rep(yday(s$Date), each = n_fig_sims),
                                              Sim = rep(1:n_fig_sims, times = nrow(s)), sim_mean = as.vector(sim$mean),
                                              sim_max = as.vector(sim$max), sim_min = as.vector(sim$min)) %>%
      filter(!is.na(sim_mean))
  }
}
fig_sims <- bind_rows(fig_sims)
saveRDS(fig_sims, "Newdata/Error-adjusted daily temperatures (simulated).rds")
#Check: days with daily max above 16 C in the plotted summers vs the error-adjusted expectation (sum of each day's chance)
for (site in c("Freshwater Creek", "Average lake (new lakes)")) {
  expected <- sum(read_daily(site)$p_max_above_16, na.rm = TRUE)
  x <- fig_sims %>% filter(Site == site) %>% group_by(Sim) %>% summarise(above_16 = sum(sim_max > 16), .groups = "drop")
  print(c(site = site, expected_days_above_16 = round(expected, 1), Fig5_summer_1 = x$above_16[x$Sim == 1],
          mean_of_10 = mean(x$above_16), highest_sim_max = round(max(fig_sims$sim_max[fig_sims$Site == site]), 1)))
}
