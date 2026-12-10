#Manuscript figures (Dec 2026)
#
#Draws the main-text and supplement figures from the final models and the hindcast tool output.
#Inputs: "Newdata/Held-out predictions.csv" (training data + held-out predictions, written by
#"Hindcast tool - build parameters and hindcast files.R") and "Newdata/Hindcast exports/" (written by the same script).
#Supplement S3 figures also use "Tables/" (from "Manuscript tables and statistics.R") and
#"Newdata/Air 4 C season index.csv" (from "Lake Temperature Modeling Daily.R").
#Run order: cleaning -> stream -> lake -> "Hindcast tool - build parameters and hindcast files.R"
#           -> "Manuscript tables and statistics.R" -> this script.
#
#Figure order (Will, Dec 2026): 1 map (ArcGIS), 2 predictors, 3 stream warming, 4 lake warming, 5 seasonal exposure.

library(tidyverse) #for data manipulation
library(lubridate) #for dates
library(data.table) #for fread
library(lme4) #for the lake models
library(cowplot) #for plotting
library(patchwork) #for making panels

dir.create("Figures/Manuscript", showWarnings = FALSE, recursive = TRUE)

first_year <- 1949 #air temperature records are patchy before 1949
font_family <- "" #"" = your default font

lake_labels <- c(FreshwaterCreek = "Freshwater Creek", FirstLake = "First", Greiner = "Greiner",
                 Inuhuktok = "Inuhuktok", Nakyulik = "Nakyulik", SecondLake = "Second")
lake_colors <- c(First = "#E69F00", Greiner = "#56B4E9", Inuhuktok = "#009E73", Nakyulik = "#0072B2", Second = "#D55E00")

theme_ms <- theme_cowplot(font_size = 10, font_family = font_family) +
  theme(strip.background = element_blank(), strip.text = element_text(face = "bold", size = 10),
        plot.title = element_text(size = 10, face = "bold", hjust = 0), legend.title = element_blank())

train <- fread("Newdata/Held-out predictions.csv") %>%
  mutate(Date = as.Date(Date), Lake = lake_labels[Lake])


# Figure 2. Water temperature vs the predictors in the final models ----------
#Points = observed daily mean water temperature; lines = geom_smooth of the data (same style as the stream script's
#model_predictors figure), so the lines describe the data, not the fitted model (Table 1 and Supplement S1 show the models).
#The curve in the day-of-year panels is what the DOY + DOY^2 terms capture in the models. Stream panel d shows the 7-day x DOY
#interaction: the water-air relationship gets steeper through the season.

stream_mean <- filter(train, model == "stream_mean") %>%
  #mutate(Season = cut(DOY, c(0, 199, 229, 366), labels = c("Before 19 Jul", "19 Jul\u201317 Aug", "After 17 Aug")))
  mutate(Season = cut(DOY, c(0, 199, 229, 366), labels = c("Before Jul 19", "Jul 19 \u2013 Aug 17", "After Aug 17"))) #month-day dates (Will, Dec 2026)
lake_mean   <- filter(train, model == "lake_mean")

#pred_panel <- function(dat, var, xlab, ylab, title, lake = FALSE, quad = FALSE) {
#  p <- ggplot(dat, aes(x = .data[[var]], y = water))
#  p <- if (lake) p + geom_point(aes(col = Lake), size = 1, alpha = 0.6) + scale_color_manual(values = lake_colors) else
#    p + geom_point(size = 1)
#  p <- if (quad) p + geom_smooth(method = "lm", formula = y ~ x + I(x^2)) else p + geom_smooth()
#  p + labs(x = xlab, y = ylab, title = title) + theme_ms
#}
#interaction_panel <- ggplot(stream_mean, aes(x = avg, y = water, col = Season, fill = Season)) +
#  geom_point(size = 1, alpha = 0.6) +
#  geom_smooth(method = "lm") +
#  scale_color_manual(values = c("#56B4E9", "#E69F00", "#BF4E1E")) +
#  scale_fill_manual(values = c("#56B4E9", "#E69F00", "#BF4E1E")) +
#  labs(x = "7-day moving average (\u00B0C)", y = "", title = "d  7-day average \u00D7 DOY") + theme_ms +
#  theme(legend.position = c(0.02, 0.86), legend.text = element_text(size = 7), legend.key.size = unit(0.3, "cm"),
#        legend.background = element_blank())

#fig2 <- ((pred_panel(stream_mean, "air", "Air temperature (\u00B0C)", "Water temperature (\u00B0C)", "a  Freshwater Creek") |
#           pred_panel(stream_mean, "avg", "7-day moving average (\u00B0C)", "", "b") |
#           pred_panel(stream_mean, "DOY", "Day of year (DOY + DOY\u00B2)", "", "c") |
#           interaction_panel) + plot_layout(guides = "keep")) /
#  ((pred_panel(lake_mean, "air", "Air temperature (\u00B0C)", "Water temperature (\u00B0C)", "e  Lakes", lake = TRUE) |
#     pred_panel(lake_mean, "avg", "15-day moving average (\u00B0C)", "", "f", lake = TRUE) |
#     pred_panel(lake_mean, "DOY", "Day of year (DOY + DOY\u00B2)", "", "g", lake = TRUE) |
#     guide_area()) + plot_layout(guides = "collect"))

#ggsave(plot = fig2, "Figures/Manuscript/Fig 2 predictors and model relationships.jpeg",
#       width = 24, height = 12, units = "cm", dpi = 300, bg = "white")

#Two options for Figure 2, for the co-authors to choose between (Dec 2026). Both use the same y-axis (0-18 C) in every
#panel, see-through points and smoothed fits to the data (GAM with 4 knots; they describe the data, not the fitted
#models), and are drawn at print size (18 cm wide).
#  Option A: points colored by part of the season (the same three parts as the moving average x DOY panel), in 2 rows
#            (creek, lakes) x 3 predictors. The creek moving-average panel (b) shows the moving average x DOY
#            interaction, with a straight line for each part of the season.
#  Option B: the old layout (interaction panel d), with gray points and, in the lake panels, a thin line for each lake.
lake_mean <- lake_mean %>% mutate(Season = cut(DOY, c(0, 199, 229, 366), labels = levels(stream_mean$Season)))
season_colors <- c("#56B4E9", "#E69F00", "#BF4E1E")
y_scale <- scale_y_continuous(limits = c(0, 18.5), breaks = seq(0, 15, 5), expand = c(0, 0))
theme_fig2 <- theme_cowplot(font_size = 9, font_family = font_family) +
  theme(plot.title = element_text(size = 9, face = "bold", hjust = 0), legend.title = element_blank(),
        plot.margin = margin(4, 6, 2, 2))
smooth_fit <- function(...) geom_smooth(method = "gam", formula = y ~ s(x, k = 4), linewidth = 0.7, show.legend = FALSE, ...)
interaction_fig2 <- function(title) {
  ggplot(stream_mean, aes(x = avg, y = water, col = Season, fill = Season)) +
    geom_point(size = 0.9, alpha = 0.55, shape = 16) +
    geom_smooth(method = "lm", formula = y ~ x, linewidth = 0.7, show.legend = FALSE) +
    scale_color_manual(values = season_colors) + scale_fill_manual(values = season_colors, guide = "none") + y_scale +
    labs(x = "7-day moving average (\u00B0C)", y = "", title = title) + theme_fig2
}

#Option A: points colored by part of the season
season_panel <- function(dat, var, xlab, title, ylab = "") {
  ggplot(dat, aes(x = .data[[var]], y = water)) +
    geom_point(aes(col = Season), size = 0.9, alpha = 0.55, shape = 16) +
    smooth_fit(col = "grey15", fill = "grey75") +
    scale_color_manual(values = season_colors) + y_scale + labs(x = xlab, y = ylab, title = title) + theme_fig2
}
fig2_A <- (season_panel(stream_mean, "air", "Air temperature (\u00B0C)", "a  Freshwater Creek", "Water temperature (\u00B0C)") |
             interaction_fig2("b") | season_panel(stream_mean, "DOY", "Day of year", "c")) /
  (season_panel(lake_mean, "air", "Air temperature (\u00B0C)", "d  Lakes", "Water temperature (\u00B0C)") |
     season_panel(lake_mean, "avg", "15-day moving average (\u00B0C)", "e") |
     season_panel(lake_mean, "DOY", "Day of year", "f")) +
  plot_layout(guides = "collect") & theme(legend.position = "bottom") &
  guides(col = guide_legend(override.aes = list(size = 2.5, alpha = 1)))
ggsave(plot = fig2_A, "Figures/Manuscript/Fig 2 predictors (option A, season colors).jpeg",
       width = 18, height = 12, units = "cm", dpi = 300, bg = "white")

#Option B: gray points, and a thin line for each lake
gray_panel <- function(dat, var, xlab, title, ylab = "", lake = FALSE) {
  p <- ggplot(dat, aes(x = .data[[var]], y = water)) +
    geom_point(size = 0.8, alpha = if (lake) 0.25 else 0.4, shape = 16, col = "grey45")
  if (lake) p <- p + geom_smooth(aes(col = Lake), method = "gam", formula = y ~ s(x, k = 4), se = FALSE, linewidth = 0.5) +
    scale_color_manual(values = lake_colors)
  p + smooth_fit(col = "black", fill = "grey70") + y_scale + labs(x = xlab, y = ylab, title = title) + theme_fig2
}
interaction_B <- interaction_fig2("d") +
  theme(legend.position = c(0.02, 0.88), legend.text = element_text(size = 7), legend.key.size = unit(0.3, "cm"),
        legend.background = element_blank(), plot.margin = margin(4, 18, 2, 2)) + #wider right margin so the x-axis title fits
  guides(col = guide_legend(override.aes = list(size = 2, alpha = 1)))
fig2_B <- ((gray_panel(stream_mean, "air", "Air temperature (\u00B0C)", "a  Freshwater Creek", "Water temperature (\u00B0C)") |
              gray_panel(stream_mean, "avg", "7-day moving average (\u00B0C)", "b") |
              gray_panel(stream_mean, "DOY", "Day of year", "c") | interaction_B) + plot_layout(guides = "keep")) /
  ((gray_panel(lake_mean, "air", "Air temperature (\u00B0C)", "e  Lakes", "Water temperature (\u00B0C)", lake = TRUE) |
      gray_panel(lake_mean, "avg", "15-day moving average (\u00B0C)", "f", lake = TRUE) |
      gray_panel(lake_mean, "DOY", "Day of year", "g", lake = TRUE) | guide_area()) + plot_layout(guides = "collect"))
ggsave(plot = fig2_B, "Figures/Manuscript/Fig 2 predictors (option B, lake lines).jpeg",
       width = 18, height = 10, units = "cm", dpi = 300, bg = "white")


# Hindcast data ---------------------------------------------------------------

#read_daily <- function(label) fread(paste0("Hindcast exports/", label, " - daily hindcast.csv")) %>%
  #mutate(Site = label, Date = as.Date(Date)) %>% filter(Year >= first_year)
read_daily <- function(label) fread(paste0("Newdata/Hindcast exports/", label, " - daily hindcast.csv")) %>%
  mutate(Site = label, Date = as.Date(Date)) %>% filter(Year >= first_year)
#read_yearly <- function(label) fread(paste0("Hindcast exports/", label, " - yearly summary.csv")) %>%
  #mutate(Site = label) %>% filter(Year >= first_year)
read_yearly <- function(label) fread(paste0("Newdata/Hindcast exports/", label, " - yearly summary.csv")) %>%
  mutate(Site = label) %>% filter(Year >= first_year)

#Uncertainty of each year's error-adjusted percentage (panels e/f).
#Old band: the daily chances add up like coin flips with different odds, so SE (%) = 100 * sqrt(sum(p * (1 - p))) / days.
#That assumed independent days and was far too narrow (errors on consecutive days are strongly related).
#Band now (Will, 12-07): +/- 1.96 x RMS held-out error of yearly percentages = observed % of days past the threshold minus the
#error-adjusted % for the same days, years/lakes with >= 20 days (leave-one-year-out for the stream, leave-one-lake-out for the
#lakes because the panels show a new lake). Daily chances use the same steps as the hindcast tool (these reproduce Table S1.5).
params <- read.csv("Hindcast tool/Cam Bay model parameters.csv")
get_value <- function(p, item, group = NA, term = NA) {
  keep <- p$item == item
  if (!is.na(group)) keep <- keep & p$group %in% group
  if (!is.na(term)) keep <- keep & p$term %in% term
  p$value[keep]
}
heldout_pct_rmse <- function(mod, fit, group, threshold) {
  p <- params[params$model == mod, ]
  d <- train %>% filter(model == mod, !is.na(water), !is.na(.data[[fit]]))
  typical_error <- pmax((get_value(p, "spread_intercept", group) + get_value(p, "spread_slope", group) * d[[fit]]) * sqrt(pi / 2), 0.1)
  # error_shape <- ecdf(get_value(p, "std_error", group))
  # if (threshold == "max_above_16") {
  #   d$p <- 1 - error_shape((16 - d[[fit]]) / typical_error); d$obs <- d$water > 16
  # } else {
  #   d$p <- error_shape((12 - d[[fit]]) / typical_error) - error_shape((8 - d[[fit]]) / typical_error); d$obs <- d$water >= 8 & d$water <= 12
  # }
  #Errors of held-out days with a similar predicted temperature (below 4, 4-8, 8-12, above 12 C), as in the tool
  e <- p[p$item == "std_error" & p$group == group, ]
  class_errors <- split(e$value, e$term)
  day_class <- as.character(cut(d[[fit]], c(-Inf, 4, 8, 12, Inf), labels = c(4, 8, 12, Inf)))
  chance_below <- function(x) {
    out <- rep(NA_real_, nrow(d))
    for (k in names(class_errors)) {
      i <- which(day_class == k)
      out[i] <- ecdf(class_errors[[k]])((x - d[[fit]][i]) / typical_error[i])
    }
    out
  }
  if (threshold == "max_above_16") {
    d$p <- 1 - chance_below(16); d$obs <- d$water > 16
  } else {
    d$p <- chance_below(12) - chance_below(8); d$obs <- d$water >= 8 & d$water <= 12
  }
  d %>% group_by(year, Lake) %>% filter(n() >= 20) %>%
    summarize(err = 100 * (mean(obs) - mean(p)), .groups = "drop") %>%
    summarize(rmse = sqrt(mean(err^2))) %>% pull(rmse)
}
pct_rmse <- list(stream = c(above16 = heldout_pct_rmse("stream_max", "loyo_fit", "study", "max_above_16"),
                            in812   = heldout_pct_rmse("stream_mean", "loyo_fit", "study", "mean_8_12")),
                 lake   = c(above16 = heldout_pct_rmse("lake_max", "lolo_fit", "new", "max_above_16"),
                            in812   = heldout_pct_rmse("lake_mean", "lolo_fit", "new", "mean_8_12")))
print(pct_rmse)

add_se <- function(y, d, rmse) {
  # se <- d %>% group_by(Year) %>%
  #   summarize(se16 = 100 * sqrt(sum(p_max_above_16 * (1 - p_max_above_16), na.rm = TRUE)) / sum(!is.na(p_max_above_16)),
  #             se812 = 100 * sqrt(sum(p_mean_8_12 * (1 - p_mean_8_12), na.rm = TRUE)) / sum(!is.na(p_mean_8_12)))
  # y <- y %>% left_join(se, by = "Year")
  y %>% mutate(se16 = rmse[["above16"]], se812 = rmse[["in812"]]) %>% #RMS held-out error, used in place of the SE
    mutate(Percent_days_max_above_16_error_adjusted_lo = pmax(Percent_days_max_above_16_error_adjusted - 1.96 * se16, 0),
           Percent_days_max_above_16_error_adjusted_hi = pmin(Percent_days_max_above_16_error_adjusted + 1.96 * se16, 100),
           Percent_days_mean_8_12_error_adjusted_lo = pmax(Percent_days_mean_8_12_error_adjusted - 1.96 * se812, 0),
           Percent_days_mean_8_12_error_adjusted_hi = pmin(Percent_days_mean_8_12_error_adjusted + 1.96 * se812, 100))
}

#Uncertainty of the yearly mean and yearly maximum (panel a).
#Yearly maximum: the error-adjusted MWMT (add_mwmt below). It used to be the point prediction of the hottest day,
#with the 95% prediction interval of that day, but point predictions run low on the hottest days.
#Yearly mean: the old band (+/- 1.96 SE, SE = sqrt(sum(SD^2)) / days, each day's SD = PI width / 3.92) assumed independent days.
#Errors on consecutive days are strongly related (day-to-day correlation ~0.9), so that band was ~6x too narrow (+/- ~0.3 C)
#compared with how far off held-out yearly means actually were (~1 C). The band now uses the held-out error directly:
#+/- 1.96 x RMS error of yearly means in cross-validation (observed vs predicted mean over the same days, years/lakes with
#>= 20 days; leave-one-year-out for the stream, leave-one-lake-out for the lakes because panel a shows a new lake).
yearly_mean_rmse <- function(mod, fit) {
  train %>% filter(model == mod, !is.na(water), !is.na(.data[[fit]])) %>%
    group_by(year, Lake) %>% filter(n() >= 20) %>%
    summarize(err = mean(water - .data[[fit]]), .groups = "drop") %>%
    summarize(rmse = sqrt(mean(err^2))) %>% pull(rmse)
}
stream_mean_rmse <- yearly_mean_rmse("stream_mean", "loyo_fit")
lake_mean_rmse   <- yearly_mean_rmse("lake_mean", "lolo_fit")
print(c(stream = stream_mean_rmse, lake = lake_mean_rmse))
add_year_bands <- function(y, d, mean_rmse) {
  b <- d %>% group_by(Year) %>%
    summarize(#se_mean = sqrt(sum(((pred_mean_PI_high - pred_mean_PI_low) / 3.92)^2, na.rm = TRUE)) / sum(!is.na(pred_mean)),
              max_lo = pred_max_PI_low[which.max(pred_max)], max_hi = pred_max_PI_high[which.max(pred_max)])
  y %>% left_join(b, by = "Year") %>%
    mutate(#Mean_of_daily_means_lo = Mean_of_daily_means - 1.96 * se_mean, Mean_of_daily_means_hi = Mean_of_daily_means + 1.96 * se_mean,
           Mean_of_daily_means_lo = Mean_of_daily_means - 1.96 * mean_rmse, Mean_of_daily_means_hi = Mean_of_daily_means + 1.96 * mean_rmse,
           Max_of_daily_maxes_lo = max_lo, Max_of_daily_maxes_hi = max_hi)
}

study_lakes <- c("First Lake", "Greiner Lake", "Inuhuktok Lake", "Nakyulik Lake", "Second Lake")
stream_d <- read_daily("Freshwater Creek");  stream_y <- add_se(read_yearly("Freshwater Creek"), stream_d, pct_rmse$stream)
lake_d   <- read_daily("Average lake (new lakes)"); lake_y <- add_se(read_yearly("Average lake (new lakes)"), lake_d, pct_rmse$lake)
#Error-adjusted daily temperatures (10 simulated summers per year, from "Manuscript tables and statistics.R"). The figures of daily
#temperatures (Figs 3c-d, 4c-d, 5, S3.1) use these, not the point predictions, so they match the error-adjusted statistics (Will, Dec 2026)
fig_sims <- readRDS("Newdata/Error-adjusted daily temperatures (simulated).rds")
stream_sims <- filter(fig_sims, Site == "Freshwater Creek"); lake_sims <- filter(fig_sims, Site == "Average lake (new lakes)")
stream_y <- add_year_bands(stream_y, stream_d, stream_mean_rmse); lake_y <- add_year_bands(lake_y, lake_d, lake_mean_rmse)
#Error-adjusted MWMT (highest 7-day average of the daily maximums) and its 95% band (2.5-97.5% of 1,000 simulated summers),
#from "Manuscript tables and statistics.R" (Thermal metrics by year.csv, Supplement S3)
add_mwmt <- function(y, site) {
  w <- read.csv("Tables/Thermal metrics by year.csv") %>% filter(Site == site, Metric == "MWMT") %>%
    dplyr::select(Year, MWMT = Error_adjusted, MWMT_lo = Low_95, MWMT_hi = High_95)
  y %>% left_join(w, by = "Year")
}
stream_y <- add_mwmt(stream_y, "Freshwater Creek"); lake_y <- add_mwmt(lake_y, "Average lake (new lakes)")
lakes_band <- bind_rows(lapply(study_lakes, read_yearly)) %>%
  group_by(Year) %>%
  summarize(across(c(Mean_of_daily_means, Max_of_daily_maxes, Percent_days_max_above_16_error_adjusted,
                     Percent_days_mean_8_12_error_adjusted), list(lo = min, hi = max)), .groups = "drop")


# Figures 3 (stream) and 4 (lakes). Warming over time ---------------------------

trend_panel <- function(y, title) {
  #Maximum first, then the mean on top so its (narrow) band stays visible
  ggplot(y, aes(x = Year)) +
    #geom_ribbon(aes(ymin = Max_of_daily_maxes_lo, ymax = Max_of_daily_maxes_hi), fill = "red3", alpha = 0.15) +
    #geom_line(aes(y = Max_of_daily_maxes), col = "red3", linewidth = 0.3) +
    #geom_point(aes(y = Max_of_daily_maxes), col = "red3", shape = 15, size = 0.9) +
    #geom_smooth(aes(y = Max_of_daily_maxes), method = "lm", col = "red3", fill = "red3", alpha = 0.2, linewidth = 0.9) +
    geom_ribbon(aes(ymin = MWMT_lo, ymax = MWMT_hi), fill = "red3", alpha = 0.15) +
    geom_line(aes(y = MWMT), col = "red3", linewidth = 0.3) +
    geom_point(aes(y = MWMT), col = "red3", shape = 15, size = 0.9) +
    geom_smooth(aes(y = MWMT), method = "lm", col = "red3", fill = "red3", alpha = 0.2, linewidth = 0.9) +
    geom_ribbon(aes(ymin = Mean_of_daily_means_lo, ymax = Mean_of_daily_means_hi), fill = "grey20", alpha = 0.35) +
    geom_line(aes(y = Mean_of_daily_means), linewidth = 0.3) +
    geom_point(aes(y = Mean_of_daily_means), size = 0.9) +
    geom_smooth(aes(y = Mean_of_daily_means), method = "lm", col = "black", fill = "grey50", alpha = 0.3, linewidth = 0.9) +
    scale_x_continuous(breaks = seq(1950, 2025, by = 25)) +
    labs(title = title, x = "Year", y = "Water temperature (\u00B0C)") + theme_ms
}

season_panel <- function(d, title, ylab = "Daily Mean Temperature (predicted)", col = "pred_mean") {
  #Same style as the stream script's annual_temp_trends figure ("Mean Daily Summer Temperatures")
  ggplot(d, aes(x = DOY, y = .data[[col]])) +
    geom_point(size = 1, alpha = 0.2) +
    geom_smooth(aes(group = Year, color = Year), se = FALSE, linewidth = 0.5) +
    scale_color_viridis_c(option = "D", alpha = 0.7, breaks = c(1960, 1990, 2020)) +
    labs(title = title, x = "Day of Year", y = ylab, color = "Year") + theme_ms +
    scale_x_continuous(expand = c(0.01, 0.01)) +
    theme(legend.position = c(0.5, 0.06), legend.justification = c(0.5, 0), legend.direction = "horizontal",
          legend.title = element_text(size = 8), legend.text = element_text(size = 7),
          legend.background = element_blank()) +
    guides(color = guide_colorbar(barwidth = 6, barheight = 0.5, title.position = "left", title.vjust = 1))
}

decade_panel <- function(d, col, title, xlab) {
  #Same style as the stream script's mean_temp_by_decade figure.
  #Lines: 1950s mean (dashed, dark blue) and 2020s mean (solid, black); the arrow shows the shift between them
  d <- mutate(d, Decade = floor(Year / 10) * 10)
  m <- d %>% filter(Decade %in% c(1950, 2020)) %>% group_by(Decade) %>% summarize(v = mean(.data[[col]]))
  ymax <- max(sapply(split(d[[col]], d$Decade), function(x) max(density(x)$y)))
  ggplot(d) +
    geom_density(aes(x = .data[[col]], group = Decade, fill = Decade), alpha = 0.4) +
    geom_vline(xintercept = m$v[1], linewidth = 1, linetype = "dashed", col = "darkblue") +
    geom_vline(xintercept = m$v[2], linewidth = 1, col = "black") +
    annotate("segment", x = m$v[1], xend = m$v[2], y = ymax * 0.25, yend = ymax * 0.25, linewidth = 0.9, col = "black",
             arrow = arrow(length = unit(0.18, "cm"), type = "closed")) +
    scale_fill_gradient(low = "darkblue", high = "red3") +
    scale_x_continuous(expand = c(0, 0)) +
    scale_y_continuous(expand = c(0, 0), limits = c(0, ymax * 1.05)) +
    labs(title = title, x = xlab, y = "Density") + theme_ms +
    theme(legend.position = c(0.01, 0.99), legend.justification = c(0, 1), legend.key.height = unit(0.25, "cm"),
          legend.key.width = unit(0.3, "cm"), legend.text = element_text(size = 7), legend.background = element_blank())
}

thresh_panel <- function(y, col, title, ylab, colour) {
  ggplot(y, aes(x = Year, y = .data[[col]])) +
    geom_ribbon(aes(ymin = .data[[paste0(col, "_lo")]], ymax = .data[[paste0(col, "_hi")]]), fill = colour, alpha = 0.15) +
    geom_line(col = colour, linewidth = 0.3) + geom_point(col = colour, size = 0.9) +
    geom_smooth(method = "lm", col = colour, fill = colour, alpha = 0.2, linewidth = 0.9) +
    scale_x_continuous(breaks = seq(1950, 2025, by = 25)) +
    # coord_cartesian(ylim = c(0, max(y[[col]], na.rm = TRUE) * 1.15)) + #axis fit to the points (Will chose the full axis, 12-07)
    labs(title = title, x = "Year", y = ylab) + theme_ms
}

#warming_figure <- function(d, y, band, wb) { #wb = "stream" or "lake", named in every panel title (Will, 12-08)
warming_figure <- function(d, y, band, wb, sims) { #sims = simulated (error-adjusted) daily temperatures for panels c and d
  #(trend_panel(y, "a  Summer mean and maximum") | season_panel(d, "b  Seasonal pattern by year")) /
  #(trend_panel(y, "a  Summer mean and MWMT") | season_panel(d, "b  Seasonal pattern by year")) /
  (trend_panel(y, paste0("a  Summer ", wb, " mean and MWMT")) | season_panel(d, paste0("b  ", tools::toTitleCase(wb), " seasonal pattern by year"))) /
    #(decade_panel(d, "pred_mean", "c  Daily mean by decade", "Daily mean water temperature (\u00B0C)") |
       #decade_panel(d, "pred_max", "d  Daily maximum by decade", "Daily maximum water temperature (\u00B0C)")) /
    #(thresh_panel(y, "Percent_days_max_above_16_error_adjusted", "e  Days above 16 \u00B0C", "Days with maximum > 16 \u00B0C (%)", "red3") |
       #thresh_panel(y, "Percent_days_mean_8_12_error_adjusted", "f  Days at 8\u201312 \u00B0C", "Days with mean 8\u201312 \u00B0C (%)", "#0072B2"))
    #(decade_panel(d, "pred_mean", paste0("c  Daily ", wb, " mean by decade"), "Daily mean water temperature (\u00B0C)") |
       #decade_panel(d, "pred_max", paste0("d  Daily ", wb, " maximum by decade"), "Daily maximum water temperature (\u00B0C)")) /
    (decade_panel(sims, "sim_mean", paste0("c  Daily ", wb, " mean by decade"), "Daily mean water temperature (\u00B0C)") |
       decade_panel(sims, "sim_max", paste0("d  Daily ", wb, " maximum by decade"), "Daily maximum water temperature (\u00B0C)")) /
    (thresh_panel(y, "Percent_days_max_above_16_error_adjusted", paste0("e  ", tools::toTitleCase(wb), " days above 16 \u00B0C"), "Days with maximum > 16 \u00B0C (%)", "red3") |
       thresh_panel(y, "Percent_days_mean_8_12_error_adjusted", paste0("f  ", tools::toTitleCase(wb), " days at 8\u201312 \u00B0C"), "Days with mean 8\u201312 \u00B0C (%)", "#0072B2"))
}

#ggsave(plot = warming_figure(stream_d, stream_y, NULL), "Figures/Manuscript/Fig 3 Freshwater Creek warming.jpeg",
#ggsave(plot = warming_figure(stream_d, stream_y, NULL, "stream"), "Figures/Manuscript/Fig 3 Freshwater Creek warming.jpeg",
ggsave(plot = warming_figure(stream_d, stream_y, NULL, "stream", stream_sims), "Figures/Manuscript/Fig 3 Freshwater Creek warming.jpeg",
       width = 18, height = 22, units = "cm", dpi = 300, bg = "white")
#ggsave(plot = warming_figure(lake_d, lake_y, lakes_band), "Figures/Manuscript/Fig 4 lake warming.jpeg",
#ggsave(plot = warming_figure(lake_d, lake_y, lakes_band, "lake"), "Figures/Manuscript/Fig 4 lake warming.jpeg",
ggsave(plot = warming_figure(lake_d, lake_y, lakes_band, "lake", lake_sims), "Figures/Manuscript/Fig 4 lake warming.jpeg",
       width = 18, height = 22, units = "cm", dpi = 300, bg = "white")


# Figure 5. Seasonal exposure (hindcasts, all years) ------------------------
#Same style as the stream script's migration_temps figures. Stream panels show the char migration windows from the
#tagging data (tan = out-migration, grey = return; light = middle 90% of fish, dark = middle 50%).
#Lake panels: fish periods to be added later.

#seasonal_panel <- function(d, col, ylab, xlim, migration = FALSE, title = NULL) {
seasonal_panel <- function(d, col, ylab, xlim, migration = FALSE, title = NULL, ymax = 18) { #ymax: simulated summers run past 18 C
  #d = simulated (error-adjusted) summers: points = the first simulated summer of each year (one plausible version of it);
  #lines = the average of the simulated summers for each day (the error-adjusted daily curve)
  pts <- filter(d, Sim == 1)
  avg <- d %>% group_by(Year, DOY) %>% summarise(v = mean(.data[[col]]), .groups = "drop")
  p <- ggplot(d)
  if (migration) p <- p +
      #annotate("rect", xmin = 176, xmax = 198, ymin = 0, ymax = 18, fill = "tan1", alpha = 0.5) + #90th percentile of out-migration
      annotate("rect", xmin = 176, xmax = 198, ymin = 0, ymax = ymax, fill = "tan1", alpha = 0.5) + #90th percentile of out-migration
      #annotate("rect", xmin = 180, xmax = 190, ymin = 0, ymax = 18, fill = "tan1", alpha = 0.5) + #50th percentile
      annotate("rect", xmin = 180, xmax = 190, ymin = 0, ymax = ymax, fill = "tan1", alpha = 0.5) + #50th percentile
      #annotate("rect", xmin = 233, xmax = 249, ymin = 0, ymax = 18, fill = "gray70", alpha = 0.6) + #90th percentile of return
      annotate("rect", xmin = 233, xmax = 249, ymin = 0, ymax = ymax, fill = "gray70", alpha = 0.6) + #90th percentile of return
      #annotate("rect", xmin = 238, xmax = 245, ymin = 0, ymax = 18, fill = "gray70", alpha = 0.6) #50th percentile
      annotate("rect", xmin = 238, xmax = 245, ymin = 0, ymax = ymax, fill = "gray70", alpha = 0.6) #50th percentile
  p +
    geom_hline(yintercept = 16, linetype = "dashed", col = "red3", linewidth = 0.6) +
    #geom_point(aes(x = DOY, y = .data[[col]]), col = "black", alpha = 0.3, size = 0.8) +
    #geom_smooth(aes(x = DOY, y = .data[[col]], group = Year), col = "#008E9B", linewidth = 0.4, se = FALSE, alpha = 0.3) +
    #geom_smooth(aes(x = DOY, y = .data[[col]]), col = "#BF4E1E", linewidth = 1.5) +
    geom_point(data = pts, aes(x = DOY, y = .data[[col]]), col = "black", alpha = 0.3, size = 0.8) +
    geom_smooth(data = avg, aes(x = DOY, y = v, group = Year), col = "#008E9B", linewidth = 0.4, se = FALSE, alpha = 0.3) +
    geom_smooth(data = avg, aes(x = DOY, y = v), col = "#BF4E1E", linewidth = 1.5) +
    annotate("rect", xmin = -Inf, xmax = Inf, ymin = 8, ymax = 12, fill = "#0072B2", alpha = 0.35) + #8-12 C band drawn on top of the data and lines
    labs(x = "Day of Year", y = ylab, title = title) +
    theme_cowplot(font_size = 10, font_family = font_family) +
    theme(plot.title = element_text(size = 10, face = "bold", hjust = 0)) +
    scale_x_continuous(limits = xlim, breaks = seq(160, 280, by = 10), expand = c(0, 0)) +
    #scale_y_continuous(limits = c(0, 18), breaks = seq(0, 18, by = 2), expand = c(0, 0))
    scale_y_continuous(limits = c(0, ymax), breaks = seq(0, ymax, by = 2), expand = c(0, 0))
}

#fig5 <- (seasonal_panel(stream_d, "pred_mean", "Mean Daily Temperature", c(170, 261), TRUE, "a  Freshwater Creek") |
           #seasonal_panel(stream_d, "pred_max", "Max Daily Temperature", c(170, 261), TRUE, "b")) /
  #(seasonal_panel(lake_d, "pred_mean", "Mean Daily Temperature", c(175, 275), FALSE, "c  Lakes (average lake)") |
     #seasonal_panel(lake_d, "pred_max", "Max Daily Temperature", c(175, 275), FALSE, "d"))
#fig5 <- (seasonal_panel(stream_sims, "sim_mean", "Mean Daily Temperature", c(170, 261), TRUE, "a  Freshwater Creek") |
           #seasonal_panel(stream_sims, "sim_max", "Max Daily Temperature", c(170, 261), TRUE, "b")) /
  #(seasonal_panel(lake_sims, "sim_mean", "Mean Daily Temperature", c(175, 275), FALSE, "c  Lakes (average lake)") |
     #seasonal_panel(lake_sims, "sim_max", "Max Daily Temperature", c(175, 275), FALSE, "d"))
#y axis to the warmest plotted day (simulated creek days reach about 22.5 C, lake days about 18.5 C)
fig5 <- (seasonal_panel(stream_sims, "sim_mean", "Mean Daily Temperature", c(170, 261), TRUE, "a  Freshwater Creek", ymax = 24) |
           seasonal_panel(stream_sims, "sim_max", "Max Daily Temperature", c(170, 261), TRUE, "b", ymax = 24)) /
  (seasonal_panel(lake_sims, "sim_mean", "Mean Daily Temperature", c(175, 275), FALSE, "c  Lakes (average lake)", ymax = 20) |
     seasonal_panel(lake_sims, "sim_max", "Max Daily Temperature", c(175, 275), FALSE, "d", ymax = 20))
#Taller rows for the wider y axes (Will, 12-09), each row's height in proportion to its range so 1 C takes the same
#height in the creek and lake panels
fig5 <- fig5 + plot_layout(heights = c(24, 20))

#ggsave(plot = fig5, "Figures/Manuscript/Fig 5 seasonal exposure.jpeg",
#       width = 24, height = 15, units = "cm", dpi = 300, bg = "white")
ggsave(plot = fig5, "Figures/Manuscript/Fig 5 seasonal exposure.jpeg",
       width = 24, height = 17.5, units = "cm", dpi = 300, bg = "white")


# Supplement S1: model accuracy on held-out years (stream and lake separately) ---

acc_plot <- function(dat, lake = FALSE) {
  dat <- dat %>% mutate(Stat = factor(str_to_title(sub(".*_", "", model)), levels = c("Mean", "Max", "Min"),
                                      labels = c("Daily mean", "Daily maximum", "Daily minimum")))
  lab <- dat %>% group_by(Stat) %>% summarize(RMSE = sqrt(mean((water - loyo_fit)^2)), n = n()) %>%
    mutate(label = sprintf("RMSE = %.2f \u00B0C\nn = %d days", RMSE, n))
  p <- ggplot(dat, aes(x = loyo_fit, y = water)) + geom_abline(slope = 1, intercept = 0, linetype = "dashed", col = "grey40")
  p <- if (lake) p + geom_point(aes(col = Lake), size = 0.7, alpha = 0.5) + scale_color_manual(values = lake_colors) else
    p + geom_point(size = 0.7, alpha = 0.5)
  p + geom_text(data = lab, aes(x = -Inf, y = Inf, label = label), hjust = -0.08, vjust = 1.3, size = 3, lineheight = 0.9, family = font_family) +
    facet_wrap(~Stat) + coord_equal(xlim = c(-2, 22), ylim = c(-2, 22)) +
    labs(x = "Predicted, year held out (\u00B0C)", y = "Observed (\u00B0C)") + theme_ms + theme(legend.position = "bottom")
}
ggsave(plot = acc_plot(filter(train, grepl("^stream", model))), "Figures/Manuscript/Fig S1 stream model accuracy.jpeg",
       width = 18, height = 7.5, units = "cm", dpi = 300, bg = "white")
ggsave(plot = acc_plot(filter(train, grepl("^lake", model)), lake = TRUE), "Figures/Manuscript/Fig S1 lake model accuracy.jpeg",
       width = 18, height = 8.5, units = "cm", dpi = 300, bg = "white")


# Supplement S3: daily hindcast temperatures by year (boxplots) ------------------
#Same style as the stream script's BOXPLOT figure: daily mean (orange) and daily max (red) for each year.
#Daily minimum (blue) added (Will, Dec 2026): three boxes per year, minimum, mean and maximum.

box_panel <- function(d, title) {
  ggplot(d, aes(group = Year)) +
    annotate("rect", xmin = -Inf, xmax = Inf, ymin = 8, ymax = 12, fill = "blue", alpha = 0.2) +
    geom_hline(yintercept = 16, linewidth = 0.8, col = "red") +
    #geom_boxplot(aes(x = Year - 0.2, y = pred_mean), fill = "#FFA500", alpha = 0.8, width = 0.4, outlier.size = 0.3, linewidth = 0.2) +
    #geom_boxplot(aes(x = Year + 0.2, y = pred_max), fill = "red4", alpha = 0.8, width = 0.4, outlier.size = 0.3, linewidth = 0.2) +
    #geom_boxplot(aes(x = Year - 0.27, y = pred_min), fill = "#0072B2", alpha = 0.8, width = 0.27, outlier.size = 0.3, linewidth = 0.2) +
    #geom_boxplot(aes(x = Year, y = pred_mean), fill = "#FFA500", alpha = 0.8, width = 0.27, outlier.size = 0.3, linewidth = 0.2) +
    #geom_boxplot(aes(x = Year + 0.27, y = pred_max), fill = "red4", alpha = 0.8, width = 0.27, outlier.size = 0.3, linewidth = 0.2) +
    #simulated (error-adjusted) daily values, all 10 simulated summers of each year pooled
    geom_boxplot(aes(x = Year - 0.27, y = sim_min), fill = "#0072B2", alpha = 0.8, width = 0.27, outlier.size = 0.3, linewidth = 0.2) +
    geom_boxplot(aes(x = Year, y = sim_mean), fill = "#FFA500", alpha = 0.8, width = 0.27, outlier.size = 0.3, linewidth = 0.2) +
    geom_boxplot(aes(x = Year + 0.27, y = sim_max), fill = "red4", alpha = 0.8, width = 0.27, outlier.size = 0.3, linewidth = 0.2) +
    scale_x_continuous(breaks = seq(1950, 2025, by = 5), expand = c(0.01, 0.01)) +
    scale_y_continuous(breaks = seq(0, 20, by = 4)) +
    labs(title = title, x = NULL, y = "Water temperature (\u00B0C)") + theme_ms
}
#figS_box <- box_panel(stream_d, "a  Freshwater Creek (orange = daily mean, red = daily maximum)") /
#figS_box <- box_panel(stream_d, "a  Freshwater Creek (blue = daily minimum, orange = daily mean, red = daily maximum)") /
  #(box_panel(lake_d, "b  Lakes (average lake)") + labs(x = "Year"))
figS_box <- box_panel(stream_sims, "a  Freshwater Creek (blue = daily minimum, orange = daily mean, red = daily maximum)") /
  (box_panel(lake_sims, "b  Lakes (average lake)") + labs(x = "Year"))
#ggsave(plot = figS_box, "Figures/Manuscript/Fig S3 yearly boxplots.jpeg",
#       width = 30, height = 16, units = "cm", dpi = 300, bg = "white")
#Drawn at its printed size: a full landscape page in S3 (9 in wide inside 1 in margins, room left for the caption)
ggsave(plot = figS_box, "Figures/Manuscript/Fig S3 yearly boxplots.jpeg",
       width = 22.86, height = 13.4, units = "cm", dpi = 300, bg = "white")


# Supplement S3: melting days (air temperature context) --------------------------
#Revised from the stream script's MDD figures: percent of days with mean air temperature above 0 C, 1949-2026,
#only years with at least 350 days of air data (earlier years and gaps made the raw counts misleading).

mdd <- fread("Newdata/climate.daily.csv") %>%
  mutate(Year = year(as.Date(Date))) %>%
  group_by(Year) %>%
  summarize(days_with_data = sum(!is.na(MEAN_TEMPERATURE)),
            MDD_percent = 100 * sum(MEAN_TEMPERATURE > 0, na.rm = TRUE) / days_with_data) %>%
  filter(Year >= first_year, days_with_data >= 350) #350+ days also drops the current, unfinished year
#Trend in the share of days above 0 C (Supplement S3 text): percentage points per decade, with the t-test of the slope
mdd_fit <- lm(MDD_percent ~ Year, data = mdd)
#print(c(per_decade = 10 * coef(mdd_fit)[[2]], t = summary(mdd_fit)$coefficients[2, 3], df = mdd_fit$df.residual,
        #p = summary(mdd_fit)$coefficients[2, 4], years = nrow(mdd)))
#change over the record = rise of the trend line from the first to the last year (1949-2025), in percentage points and days
print(c(per_decade = 10 * coef(mdd_fit)[[2]], t = summary(mdd_fit)$coefficients[2, 3], df = mdd_fit$df.residual,
        p = summary(mdd_fit)$coefficients[2, 4], years = nrow(mdd), first = min(mdd$Year), last = max(mdd$Year),
        change_pp = coef(mdd_fit)[[2]] * diff(range(mdd$Year)), change_days = 365 / 100 * coef(mdd_fit)[[2]] * diff(range(mdd$Year))))
figS_mdd <- ggplot(mdd, aes(x = Year, y = MDD_percent)) +
  geom_col(fill = "lightblue", col = "grey4", linewidth = 0.2) +
  geom_smooth(method = "lm", col = "black", linewidth = 1) +
  scale_x_continuous(breaks = seq(1950, 2025, by = 10)) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.05))) +
  labs(x = "Year", y = "Days above 0 \u00B0C (%)") + theme_ms
ggsave(plot = figS_mdd, "Figures/Manuscript/Fig S3 melting days.jpeg",
       width = 18, height = 8, units = "cm", dpi = 300, bg = "white")


# Supplement S3: thermal metrics and heat waves (Figs S3.3 and S3.4) ------------
#Error-adjusted yearly values (points and line), their 95% band (shaded) and the linear trend, from
#"Manuscript tables and statistics.R". Left = Freshwater Creek, right = average lake (new lakes).

metrics_y <- read.csv("Tables/Thermal metrics by year.csv")
heatwaves_y <- read.csv("Tables/Heat waves by year.csv")

metric_panel <- function(y, title, ylab, colour) {
  ggplot(y, aes(x = Year, y = Error_adjusted)) +
    geom_ribbon(aes(ymin = Low_95, ymax = High_95), fill = colour, alpha = 0.15) +
    geom_line(col = colour, linewidth = 0.3) + geom_point(col = colour, size = 0.9) +
    geom_smooth(method = "lm", col = colour, fill = colour, alpha = 0.2, linewidth = 0.9) +
    scale_x_continuous(breaks = seq(1950, 2025, by = 25)) +
    labs(title = title, x = "Year", y = ylab) + theme_ms
}
pick <- function(d, site, metric) filter(d, Site == site, Metric == metric)
creek <- "Freshwater Creek"; avg_lake <- "Average lake (new lakes)"

figS_metrics <- (metric_panel(pick(metrics_y, creek, "GDD"), "a  Freshwater Creek", "Growing degree days (\u00B0C-days)", "darkorange3") |
                   metric_panel(pick(metrics_y, avg_lake, "GDD"), "b  Average lake", "Growing degree days (\u00B0C-days)", "darkorange3")) /
  (metric_panel(pick(metrics_y, creek, "MWAT"), "c", "MWAT (\u00B0C)", "grey20") |
     metric_panel(pick(metrics_y, avg_lake, "MWAT"), "d", "MWAT (\u00B0C)", "grey20")) /
  (metric_panel(pick(metrics_y, creek, "MWMT"), "e", "MWMT (\u00B0C)", "red3") |
     metric_panel(pick(metrics_y, avg_lake, "MWMT"), "f", "MWMT (\u00B0C)", "red3"))
ggsave(plot = figS_metrics, "Figures/Manuscript/Fig S3 thermal metrics.jpeg",
       width = 18, height = 20, units = "cm", dpi = 300, bg = "white")

#Warm part of the season each year: error-adjusted days with daily mean at or above 8 C (Days_8C), same layout as above
figS_warmdays <- metric_panel(pick(metrics_y, creek, "Days_8C"), "a  Freshwater Creek", "Days at or above 8 \u00B0C", "darkorange3") |
  metric_panel(pick(metrics_y, avg_lake, "Days_8C"), "b  Average lake", "Days at or above 8 \u00B0C", "darkorange3")
ggsave(plot = figS_warmdays, "Figures/Manuscript/Fig S3 warm season days.jpeg",
       width = 18, height = 8, units = "cm", dpi = 300, bg = "white")

figS_heatwaves <- (metric_panel(pick(heatwaves_y, creek, "Heat_wave_days"), "a  Freshwater Creek", "Heat wave days", "red3") |
                     metric_panel(pick(heatwaves_y, avg_lake, "Heat_wave_days"), "b  Average lake", "Heat wave days", "red3")) /
  (metric_panel(pick(heatwaves_y, creek, "Cumulative_intensity"), "c", "Cumulative intensity (\u00B0C-days)", "darkred") |
     metric_panel(pick(heatwaves_y, avg_lake, "Cumulative_intensity"), "d", "Cumulative intensity (\u00B0C-days)", "darkred"))
ggsave(plot = figS_heatwaves, "Figures/Manuscript/Fig S3 heat waves.jpeg",
       width = 18, height = 14, units = "cm", dpi = 300, bg = "white")


# Supplement S3: air temperature index of the 4 C season (Fig S3.5) -------------
#Start and end of the season from the 15-day air average crossing 4 C ("Lake Temperature Modeling Daily.R"),
#with linear trends. Day of year is labelled with dates (non-leap year).

air_season <- read.csv("Newdata/Air 4 C season index.csv")
date_breaks <- yday(as.Date(c("2001-06-01", "2001-07-01", "2001-08-01", "2001-09-01", "2001-10-01")))
figS_season <- (ggplot(air_season, aes(x = Year)) +
                  geom_line(aes(y = Air_start), col = "#0072B2", linewidth = 0.3) + geom_point(aes(y = Air_start), col = "#0072B2", size = 0.9) +
                  geom_smooth(aes(y = Air_start), method = "lm", col = "#0072B2", fill = "#0072B2", alpha = 0.2, linewidth = 0.9) +
                  geom_line(aes(y = Air_end), col = "darkorange3", linewidth = 0.3) + geom_point(aes(y = Air_end), col = "darkorange3", size = 0.9) +
                  geom_smooth(aes(y = Air_end), method = "lm", col = "darkorange3", fill = "darkorange3", alpha = 0.2, linewidth = 0.9) +
                  scale_y_continuous(breaks = date_breaks, labels = c("Jun 1", "Jul 1", "Aug 1", "Sep 1", "Oct 1")) +
                  scale_x_continuous(breaks = seq(1950, 2025, by = 25)) +
                  labs(title = "a  Start (blue) and end (orange)", x = "Year", y = "Date") + theme_ms) |
  (ggplot(air_season, aes(x = Year, y = Length)) +
     geom_line(linewidth = 0.3) + geom_point(size = 0.9) +
     geom_smooth(method = "lm", col = "black", fill = "grey50", alpha = 0.3, linewidth = 0.9) +
     scale_x_continuous(breaks = seq(1950, 2025, by = 25)) +
     #labs(title = "b  Length", x = "Year", y = "Days") + theme_ms)
     labs(title = "b  Season length", x = "Year", y = "Days") + theme_ms)
ggsave(plot = figS_season, "Figures/Manuscript/Fig S3 air 4C season.jpeg",
       width = 18, height = 8, units = "cm", dpi = 300, bg = "white")


# Supplement S1: why point predictions undercount days above 16 C (Fig S1.3) -------
#Freshwater Creek daily max, held-out years (each summer predicted from a model fit to the other summers).
#Uses the same error adjustment as the hindcast tool: a typical miss for each predicted temp (spread line x sqrt(pi/2))
#times the real (right-skewed) shape of the held-out errors of days with a similar predicted temperature (below 4, 4-8,
#8-12 and above 12 C). The three example days in panel a are all predicted above 12 C, so they use that class.
#  a: possible real daily max for days predicted at 13, 15 and 17 C, shaded above 16 C (the chance the day tops 16 C)
#  b: how many logger days were predicted just below vs above 16 C
#  c: observed days above 16 C vs the error-adjusted expectation, by predicted daily max
p_max <- params[params$model == "stream_max", ]
spread_a <- get_value(p_max, "spread_intercept", "study"); spread_b <- get_value(p_max, "spread_slope", "study")
# std_errors <- get_value(p_max, "std_error", "study")
# error_shape <- ecdf(std_errors)
e_max <- filter(p_max, item == "std_error", group == "study")
class_shape <- lapply(split(e_max$value, e_max$term), ecdf) #term = upper edge of the predicted temperature class
std_errors <- e_max$value[e_max$term == "Inf"] #days predicted above 12 C
error_shape <- class_shape[["Inf"]]
typical_miss <- function(fit) pmax((spread_a + spread_b * fit) * sqrt(pi / 2), 0.1)

s1_dat <- train %>% filter(model == "stream_max") %>%
  # mutate(fit = loyo_fit, p16 = 1 - error_shape((16 - fit) / typical_miss(fit)))
  mutate(fit = loyo_fit, Class = as.character(cut(fit, c(-Inf, 4, 8, 12, Inf), labels = c(4, 8, 12, Inf))),
         p16 = mapply(function(f, k) if (is.na(k)) NA else 1 - class_shape[[k]]((16 - f) / typical_miss(f)), fit, Class))

#a. spread of the real value for three example predictions
example_days <- list()
for (pred in c(13, 15, 17)) {
  dens <- density(pred + std_errors * typical_miss(pred), from = 6, to = 24, n = 512)
  example_days[[as.character(pred)]] <- data.frame(Predicted = paste0("Predicted ", pred, " \u00B0C: ",
                                                                      #round(100 * (1 - error_shape((16 - pred) / typical_miss(pred)))), "% above 16"),
                                                                      round(100 * (1 - error_shape((16 - pred) / typical_miss(pred))), 1), "% above 16"),
                                                   x = dens$x, y = dens$y)
}
example_days <- bind_rows(example_days)
s1_a <- ggplot(example_days, aes(x = x, y = y, col = Predicted, fill = Predicted)) +
  geom_area(data = filter(example_days, x >= 16), alpha = 0.35, col = NA, position = "identity") +
  geom_line(linewidth = 0.8) +
  geom_vline(xintercept = 16, linetype = "dashed", col = "red3") +
  scale_color_manual(values = c("#7a9cc6", "#2c5aa0", "#0b2a5b")) +
  scale_fill_manual(values = c("#7a9cc6", "#2c5aa0", "#0b2a5b")) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.45))) + #room above the curves for the legend
  labs(title = "a", x = "Daily max water temperature (\u00B0C)", y = "Likelihood") + theme_ms +
  theme(axis.text.y = element_blank(), axis.ticks.y = element_blank(),
        legend.position = c(1, 1), legend.justification = c(1, 1), legend.text = element_text(size = 7),
        legend.key.size = unit(0.3, "cm"), legend.background = element_blank())

#b. held-out predictions
s1_b <- ggplot(s1_dat, aes(x = fit)) +
  geom_histogram(binwidth = 1, boundary = 0, fill = "grey60", col = "white") +
  geom_vline(xintercept = 16, linetype = "dashed", col = "red3") +
  annotate("text", x = -1, y = Inf, hjust = 0, vjust = 1.3, size = 2.6,
           label = paste0(sum(s1_dat$fit > 13 & s1_dat$fit <= 16), " days predicted 13-16 \u00B0C\n",
                          sum(s1_dat$fit > 16), " days predicted above 16 \u00B0C")) +
  labs(title = "b", x = "Predicted daily max (\u00B0C)", y = "Logger days") + theme_ms

#c. observed vs expected days above 16 C, by predicted daily max
s1_c <- s1_dat %>%
  mutate(Bin = cut(fit, c(-Inf, 12, 13, 14, 15, 16, Inf), labels = c("<12", "12-13", "13-14", "14-15", "15-16", ">16"))) %>%
  group_by(Bin, .drop = FALSE) %>%
  summarize(Observed = sum(water > 16), Expected = sum(p16), .groups = "drop") %>%
  pivot_longer(c(Observed, Expected), names_to = "Days", values_to = "n") %>%
  ggplot(aes(x = Bin, y = n, fill = Days)) +
  geom_col(position = "dodge", width = 0.75) +
  scale_fill_manual(values = c(Expected = "#2c5aa0", Observed = "red3"), labels = c("Expected (error-adjusted)", "Observed")) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.05))) +
  labs(title = "c", x = "Predicted daily max (\u00B0C)", y = "Days above 16 \u00B0C") + theme_ms +
  theme(legend.position = c(0.02, 0.9), legend.text = element_text(size = 7), legend.key.size = unit(0.3, "cm"),
        axis.text.x = element_text(angle = 40, hjust = 1))

figS_error <- s1_a | s1_b | s1_c
ggsave(plot = figS_error, "Figures/Manuscript/Fig S1 error adjustment.png",
       width = 24, height = 8.5, units = "cm", dpi = 300, bg = "white")

#Numbers for the caption
sum(s1_dat$water > 16); sum(s1_dat$fit > 16); round(sum(s1_dat$p16), 1)
