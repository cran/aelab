## ----setup, include=FALSE-----------------------------------------------------
knitr::opts_chunk$set(warning = FALSE)
knitr::opts_chunk$set(message = FALSE)
options(rmarkdown.html_vignette.check_title = FALSE)
library(aelab)
library(readxl)
library(tibble)
library(lubridate)
library(stats)
library(dplyr)
library(openxlsx)
library(ggplot2)

## -----------------------------------------------------------------------------
# The provided file is a raw data file downloaded from 
# the LI-COR Trace Gas Analyzer
ghg_data_path <- system.file("extdata", "ch4.xlsx", package = "aelab", mustWork = T)
ch4 <- tidy_ghg_analyzer(ghg_data_path, "ch4")
ch4[c(1:3), ]

## -----------------------------------------------------------------------------
# The analyzer's time was assumed to be 
# 15 minutes and 30 seconds faster than real time
ch4 <- convert_time(ch4, min = -15, sec = 30)
ch4[c(1:3), c(5:6)]

## -----------------------------------------------------------------------------
ref_data_path <- system.file("extdata", "reference.xlsx", package = "aelab", mustWork = T)
ref <- read_excel(ref_data_path)
ref

## -----------------------------------------------------------------------------
# Sliding window: best 5-min sub-window within 7-min period
calculate_regression(ch4, ref, ghg = "CH4", reference_time = "date_time",
                     site = "site", analyzer_code = "1337", window_type = "sliding",
                     duration_minutes = 7, num_rows = 300)

# Fixed window: regress from t+30 s to t+7 min (skips dead band)
calculate_regression(ch4, ref, ghg = "CH4", reference_time = "date_time",
                     site = "site", analyzer_code = "1337",
                     window_type = "fixed", start_offset_s = 30)

## -----------------------------------------------------------------------------
# Auto model selection with fixed window and 30-s dead-band skip
calculate_regression(ch4, ref, ghg = "CH4", reference_time = "date_time",
                     site = "site", analyzer_code = "1337",
                     fit_type = "auto",
                     window_type = "fixed", start_offset_s = 30)

## -----------------------------------------------------------------------------
ref_direct <- data.frame(
  date_time = as.POSIXct("2023-03-11 07:32:00", tz = "Asia/Taipei"),
  site = "S1",
  analyzer = "1337"
)
calculate_regression(ch4, ref_direct, ghg = "CH4", reference_time = "date_time",
                     site = "site", analyzer_code = "1337")

# The same with the defaults (all rows of ref_direct)
calculate_regression(ch4, ref_direct, ghg = "CH4")

## -----------------------------------------------------------------------------
slopes <- purrr::map_dfr(c("CH4", "CO2"), \(g)
  calculate_regression(ch4, ref_direct, ghg = g) |> dplyr::mutate(gas = g))
slopes[, c("gas", "slope", "slope_unit", "flag")]

## -----------------------------------------------------------------------------
make_reference(
  date = "2023-03-11",
  measurements = "
    07:32:00  S1  1337
    07:45:00  S2  1337
  "
)

## -----------------------------------------------------------------------------
make_reference(
  date = "2023-03-11",
  measurements = "
    07:32:00  S1  1337  dur=3.5
    07:45:00  S2  1337  dur=2.0  off=45
    08:00:00  S3  1337
  "
)

## ----eval=FALSE---------------------------------------------------------------
# make_reference(
#   date = "2023-03-11",
#   measurements = "
#     07:32:00  S1  1337
#     07:45:00  S2  1337
#   ",
#   output = "reference.xlsx"
# )

## -----------------------------------------------------------------------------
results_ch4 <- calculate_regression(ch4, ref_direct, ghg = "CH4", reference_time = "date_time",
                                    site = "site", analyzer_code = "1337")
# The flux is calculated for every row; check `flag` (and `ch4_flag`) before using it
flux_ch4 <- data.frame(
    slope      = results_ch4$slope,
    slope_unit = results_ch4$slope_unit, # "ppb s-1": LI-COR CH4, read by calculate_ghg_flux()
    area       = 1, # in square meter
    volume     = 1, # in litre
    temp       = 1) # in celsius
calculate_ghg_flux(flux_ch4)

## -----------------------------------------------------------------------------
t0 <- as.POSIXct("2024-01-01 08:00:00", tz = "Asia/Taipei")
sec <- 0:299
set.seed(1)
# 0.1 ppb/s diffusion and one 50 ppb bubble at 100 s, in ppm
readings <- data.frame(real_datetime = t0 + sec,
                       CH4 = (2000 + 0.1 * sec + ifelse(sec >= 100, 50, 0) + rnorm(300, 0, 0.3)) / 1000)
ref <- data.frame(date_time = t0, site = "P1", analyzer = "LI-7810")
reg <- calculate_regression(readings, ref, "CH4", reference_time = "date_time", site = "site",
                            analyzer_code = "LI-7810", window_type = "fixed",
                            duration_minutes = 299 / 60, bubble_detection = TRUE)
res <- calculate_ghg_flux(cbind(reg, area = 1, volume = 1, temp = 25))
res[, c("slope", "slope_regression", "slope_diffusion", "slope_ebullition", "flux",
        "flux_diffusion", "flux_ebullition", "ch4_flag")]

## -----------------------------------------------------------------------------
dec <- data.frame(site = "P1", reference_time = format(t0, "%Y-%m-%d %H:%M:%S"), decision = "accept")
apply_ch4_review(reg, dec)[, c("slope", "slope_diffusion", "ch4_flag", "ch4_decision")]

## -----------------------------------------------------------------------------
reg2 <- calculate_regression(readings, ref, "CH4", reference_time = "date_time", site = "site",
                             analyzer_code = "LI-7810", window_type = "fixed",
                             duration_minutes = 299 / 60, bubble_detection = TRUE,
                             ch4_options = list(min_rise = 0.1))  # the 50 ppb step is now no bubble
reg2[, c("slope", "slope_diffusion", "slope_ebullition", "ch4_flag")]

## -----------------------------------------------------------------------------
rev <- apply_ch4_review(reg, dec)
flux <- calculate_ghg_flux(cbind(rev, area = 1, volume = 1, temp = 25))  # mmol m-2 h-1
flux$flux_mg <- convert_ghg_unit(flux$flux, ghg = "ch4", mass = "mmol", to_mass = "mg")
flux[, c("ch4_decision", "flux", "flux_diffusion", "flux_ebullition", "flux_mg")]

## -----------------------------------------------------------------------------
# Numeric input: 97 mg CH4 m-2 h-1 → µg m-2 h-1 (default target)
convert_ghg_unit(97, ghg = "ch4", mass = "mg", area = "m2", time = "hr")

# Numeric vector: works directly in dplyr::mutate()
convert_ghg_unit(c(1.2, 0.8, NA), ghg = "ch4", mass = "µmol", area = "m2", time = "hr")

# Custom target unit: µmol m-2 h-1 → mmol m-2 d-1
convert_ghg_unit(97, ghg = "ch4", mass = "µmol", area = "m2", time = "hr",
                 to_mass = "mmol", to_area = "m2", to_time = "day")

# Character string input: each number is converted individually, string is preserved
convert_ghg_unit("0.002 ± 0.003", ghg = "ch4", mass = "mmol", area = "m2", time = "hr")

## -----------------------------------------------------------------------------
calculate_MDF(
  precision_ppm     = 1,
  closure_time_s    = 300,
  data_point_n      = 300,
  chamber_volume_m3 = 0.0064,
  temperature_C     = 25,
  chamber_area_m2   = 0.07
)

## -----------------------------------------------------------------------------
calculate_total_co2e(co2 = 4.02, ch4 = 0.001, n2o = 0.003, verbose = TRUE)

## -----------------------------------------------------------------------------
hobo_data_path <- system.file("extdata", "ex_hobo.csv", package = "aelab")
do <- process_hobo(hobo_data_path, no_hobo = "code_for_logger", type = "do")
do[c(1:3), ]

## -----------------------------------------------------------------------------
weather_data_path <- system.file("extdata", "ex_weather.csv", package = "aelab")
weather <- process_weather(weather_data_path, date = "2024-04-10", zone = "zone_A")
weather[c(1:5), ]

## -----------------------------------------------------------------------------
info_data_path <- system.file("extdata", "info.xlsx", package = "aelab")
info <- process_info(info_data_path)
info

## -----------------------------------------------------------------------------
data <- merge(weather, do, by = "date_time")
merged_df <- data %>% 
  inner_join(info, by = c("zone", "no_hobo"))
merged_df[c(1:3), ]
plot_hobo(merged_df)

## -----------------------------------------------------------------------------
hobo_data_dir <- system.file("extdata", package = "aelab")
hobo_all <- combine_hobo(hobo_data_dir, file_prefix = "ex_ho")
hobo_all[c(1:3), ]

## -----------------------------------------------------------------------------
filter_complete_days(hobo_all, summary_only = TRUE)

## -----------------------------------------------------------------------------
hobo_complete <- filter_complete_days(hobo_all)
nrow(hobo_complete)

## -----------------------------------------------------------------------------
hobo_complete <- add_sun_times(hobo_complete, lat = 22.3900, lon = 120.5777)
hobo_complete[c(1:3), ]

## -----------------------------------------------------------------------------
weather_mh_path <- system.file("extdata", "ex_weather_mh.txt", package = "aelab")
process_weather_mh(weather_mh_path, station_id = "C0R660")

## -----------------------------------------------------------------------------
weather_dir <- system.file("extdata", package = "aelab")
combine_weather_mh(weather_dir, station_id = c("C0R660", "C0R850"))

## ----eval=FALSE---------------------------------------------------------------
# weather <- combine_weather_mh("path/to/weather_mh", station_id = "C0R660")
# 
# hobo <- combine_hobo("path/to/logger_csvs/site_A")
# hobo <- filter_complete_days(hobo)
# hobo <- add_sun_times(hobo, lat = 22.3900, lon = 120.5777)
# hobo$site <- "site_A"
# hobo$depth_m <- 2.0
# hobo$salinity <- 30
# 
# merged <- merge(hobo, weather[c("date_time", "pressure_hpa", "wind_ms")], by = "date_time")
# calculate_do(merged)

## -----------------------------------------------------------------------------
calculate_do(merged_df)

## -----------------------------------------------------------------------------
set.seed(42)
stat_df <- data.frame(
  group = rep(c("A", "B", "C"), each = 8),
  value = c(rnorm(8, 2, 0.4), rnorm(8, 3.5, 0.5), rnorm(8, 5, 0.6))
)

## -----------------------------------------------------------------------------
descriptive_statistic(stat_df, vars = value, groups = group)

## -----------------------------------------------------------------------------
find_outlier(stat_df, var = "value")

## -----------------------------------------------------------------------------
# Two-group context
normality_test_t(stat_df, "value", group, "A", "B")

# One-way ANOVA context (all three groups)
normality_test_aov(stat_df, "value", "group")

## -----------------------------------------------------------------------------
stat_df_t <- df_trans(stat_df, "value", "sqrt")
head(stat_df_t)

## -----------------------------------------------------------------------------
aov_test(stat_df, "value", "group")

## -----------------------------------------------------------------------------
ks_test(stat_df, "value", "group")

## ----results='hide'-----------------------------------------------------------
set.seed(1)
sig_df <- data.frame(
  year = rep(c("2023", "2024"), each = 20),
  site = rep(c("A", "B", "C", "D"), 10),
  flux = c(
    rnorm(20, mean = rep(c(1, 3, 2, 6), 5)),
    rnorm(20)
  )
)
labels <- sig_labels(sig_df, "flux", "site", by = "year")

## -----------------------------------------------------------------------------
labels

## -----------------------------------------------------------------------------
ggplot(sig_df, aes(x = site, y = flux)) +
  geom_boxplot() +
  geom_text(
    data   = labels,
    aes(x = site, y = y_pos, label = Letter),
    vjust  = -0.5
  ) +
  facet_wrap(~year)

## ----eval=FALSE---------------------------------------------------------------
# # Preview the "ghg" palette
# aelab_palettes("ghg")
# 
# # Box plot with aelab palette
# df_vis <- data.frame(
#   site = rep(c("Mangrove", "Mudflat", "Seagrass"), each = 10),
#   ch4  = c(rnorm(10, 2, 0.5), rnorm(10, 1, 0.3), rnorm(10, 0.5, 0.2))
# )
# 
# plot_box(df_vis, site, ch4, site) +
#   scale_fill_aelab_d("ghg")

