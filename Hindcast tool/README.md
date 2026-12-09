# Cambridge Bay water temperature hindcast tool and hindcasts

This folder holds everything needed to use the water temperature models from:

Samuel, W.T., Gilbert, M.J.H., Williams, E.K., Moore, J.-S., and Harris, L.N. Hindcasting historical temperature exposures of Canadian Arctic char. [Journal, year, DOI to be added.]

Please cite the paper if you use the tool or the hindcasts.

## What is here

| File or folder | What it is |
|---|---|
| `Cam Bay water temperature hindcast tool.R` | Stand-alone R script. Predicts daily water temperature in Freshwater Creek, the five study lakes or a lake outside the study from daily air temperature, with a yearly summary that includes the error-adjusted MWMT. Instructions are at the top of the script and in Supplement S2 of the paper. |
| `Cam Bay model parameters.csv` | Model coefficients and error terms the tool reads. Do not edit. |
| `Example air temperature - Cambridge Bay.csv` | Daily air temperature at Cambridge Bay (Environment and Climate Change Canada), in the format the tool needs. The hindcasts below were made from this file. |
| `Example air temperature - made-up data.csv` | Ten years of made-up air temperature for trying the tool. Not real data. |
| `Cambridge Bay hindcasts 1949-2026/` | The hindcasts reported in the paper (below). |

## Cambridge Bay hindcasts 1949–2026

Each product comes as one file for Freshwater Creek and one for the lakes. The lakes file stacks First, Greiner, Inuhuktok, Nakyulik and Second lakes and the "Average lake" in a `Site` column. The Average lake is the lake model with no lake offset; use it for lakes outside the study.

All intervals in these files are 95% prediction intervals (PI95): the range within which the actual value is expected to fall. They are not confidence intervals for the mean prediction, which would be much narrower and would understate the uncertainty of any single day or year.

Hindcasts cover the model dates only: Freshwater Creek 20 June–15 September (88 days) and the lakes 25 June–30 September (98 days). Days without air temperature have no prediction (NA). Temperatures are in °C and are rounded to 0.1 °C.

### Daily hindcast (`... daily hindcast 1949-2026.csv`)

| Column | Meaning |
|---|---|
| `Site`, `Date`, `Year`, `DOY` | Water body, date, year and day of year |
| `Air_mean_C`, `Air_max_C`, `Air_min_C` | Cambridge Bay daily mean, maximum and minimum air temperature |
| `Water_mean_C`, `Water_max_C`, `Water_min_C` | Predicted daily mean, maximum and minimum water temperature |
| `..._PI95_lower_C`, `..._PI95_upper_C` | 95% prediction interval for that day: the range within which the actual water temperature is expected to fall on 95% of days |
| `Prob_max_above_16C` | Chance that the daily maximum was above 16 °C |
| `Prob_mean_8_to_12C` | Chance that the daily mean was between 8 and 12 °C |
| `Prob_min_below_8C` | Chance that the daily minimum was below 8 °C |

Adding up the chances over days gives the expected number of days past a threshold. This is the error-adjusted count used in the paper. Counting the days whose prediction crosses a threshold undercounts warm days, because predictions are pulled toward the average.

### Yearly summary (`... yearly summary 1949-2026.csv`)

| Column | Meaning |
|---|---|
| `Days_predicted` | Days in the season with a prediction |
| `Mean_daily_mean_C` | Seasonal mean of the predicted daily means |
| `MWMT_C` | Error-adjusted maximum weekly maximum temperature: the highest 7-day average of the daily maxima |
| `MWMT_PI95_lower_C`, `MWMT_PI95_upper_C` | 95% prediction interval for that season's MWMT, from 1,000 simulated seasons |
| `Pct_days_max_above_16C`, `Pct_days_mean_8_to_12C`, `Pct_days_min_below_8C` | Error-adjusted percentage of the season's days past each threshold |

Values for single years are uncertain, because prediction errors persist through a summer. Trends over many years are much better constrained. See Supplement S1 of the paper.

The tool calculates the same error-adjusted MWMT. Because it comes from a random simulation, the tool's value for a single year can differ from this file by up to about 0.2 °C, with no difference on average.

### Thermal metrics and heat waves by year (`... thermal metrics and heat waves by year 1949-2026.csv`)

Tidy format: one row per site, year and metric. `Error_adjusted` is the average over 1,000 simulated seasons. `PI95_lower` and `PI95_upper` are the 2.5th and 97.5th percentiles across those simulations: a 95% prediction interval for that year's value. `Units` gives each metric's units.

| Metric | Meaning |
|---|---|
| `GDD` | Growing degree days above 4 °C |
| `MDD` | Melting degree days above 0 °C |
| `MWAT` | Maximum weekly average temperature: highest 7-day average of the daily means |
| `MWMT` | Maximum weekly maximum temperature: highest 7-day average of the daily maxima (same as `MWMT_C` in the yearly summary) |
| `Max_1d` ... `Max_30d` | Highest 1-, 2-, 4-, 14- and 30-day average of the daily means |
| `Heat_waves` | Number of heat waves: at least 5 days in a row with the daily mean above the 90th percentile for that day of the season, relative to 1961–1990 (Hobday et al. 2016) |
| `Heat_wave_days` | Days in a heat wave |
| `Peak_intensity` | Highest daily mean minus the 1961–1990 average for that day, during a heat wave |
| `Cumulative_intensity` | Daily mean minus the 1961–1990 average, added up over heat wave days |
| `Heat_wave_days_Out-migration_50`, `_90` | Freshwater Creek only: heat wave days within the Arctic char out-migration window (middle 50% or 90% of fish) |
| `Heat_wave_days_Return_50`, `_90` | Freshwater Creek only: heat wave days within the return migration window |

The metrics cover the model dates only, so they describe the core of summer rather than the whole open-water season. Supplement S3 of the paper explains the methods.

## How these files were made

The R code in the repository rebuilds everything from the raw logger and air temperature data. Run, in order: `Temperature data cleaning.R`, `Stream Temperature Modeling Daily.R`, `Lake Temperature Modeling Daily.R`, `Hindcast tool - build parameters and hindcast files.R`, `Manuscript tables and statistics.R`, `Manuscript figures.R`. The hindcast files in this folder are written by `Manuscript tables and statistics.R`.
