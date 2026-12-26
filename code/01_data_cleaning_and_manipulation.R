# Chapter 1: Data cleaning and manipulation
#
# Prepare weekly microclimate responses and spatial/weather predictors from
# the Smithsonian observation dataset (DOI: 10.60635/C36W61) and the included
# analysis-ready inputs. Run from the repository root before 02_modeling.R.

options(stringsAsFactors = FALSE)

suppressPackageStartupMessages({
  library(here)
  library(tidyverse)
  library(lubridate)
  library(terra)
})

# =============================================================================
# 0. Project paths and analysis settings
# =============================================================================

data_dir              <- here("data")
microclimate_dir      <- file.path(data_dir, "microclimate")
clean_logger_dir      <- file.path(microclimate_dir, "cleaned")
processed_microclimate_dir <- file.path(microclimate_dir, "processed")
weather_dir           <- file.path(data_dir, "weather")
spatial_dir           <- file.path(data_dir, "spatial")
predictor_dir         <- file.path(spatial_dir, "predictors")
boundary_dir          <- file.path(spatial_dir, "boundary")
intermediate_dir      <- here("intermediate")
output_table_dir      <- here("outputs", "tables")

invisible(lapply(
  c(clean_logger_dir, processed_microclimate_dir, intermediate_dir, output_table_dir),
  dir.create,
  recursive = TRUE,
  showWarnings = FALSE
))

# Import the published 15-minute CSV with code/00_import_smithsonian_csv.R
# to create this observation checkpoint, if it is not already available.
clean_logger_file <- file.path(
  clean_logger_dir,
  "BCI_microclim_20260410.rds"
)

weather_file <- file.path(weather_dir, "cl.data.rds")
boundary_file <- file.path(boundary_dir, "BCIshape.shp")
forest_age_file <- file.path(predictor_dir, "ForestAge.tif")

# The spatial layers represent terrain and forest structure. Unit_height is
# measured at deployment. TPI_1 is the local-scale TPI_10 in the manuscript.
spatial_predictor_vars <- c(
  "Elevation",
  "Slope",
  "TPI_1",
  "TPI_50",
  "Roughness",
  "Eastness",
  "Northness",
  "EdgeDist",
  "TWI",
  "CanopyHeightSD",
  "CanopyHeight_10",
  "Closure5m",
  "Closure20m",
  "Closure35m",
  "StreamDist",
  "ForestAge",
  "CanopyHeight_100"
)

numeric_spatial_predictor_vars <- setdiff(
  spatial_predictor_vars,
  "ForestAge"
)

# Weekly station variables retained as temporally varying BRT predictors.
weather_predictor_vars <- c(
  "CL_DSR_mean",       # Mean daily days-since-rain value within the week
  "CL_ra_total",       # Total rainfall accumulated during the week
  "CL_avg_temp_mean",  # Mean of daily mean temperatures
  "CL_avg_rh_median"   # Median of daily mean relative humidity
)

model_predictor_vars <- c(
  "Unit_height",
  spatial_predictor_vars,
  weather_predictor_vars
)

forest_age_levels <- c(
  "Youngest",
  "Younger",
  "Young",
  "Older",
  "Oldest"
)

# =============================================================================
# 1. Load published 15-minute observations
# =============================================================================

if (!file.exists(clean_logger_file)) {
  stop(
    "Cleaned logger RDS not found: ", clean_logger_file,
    "\nFollow data/README.md to import the Smithsonian observation CSV."
  )
}

BCI_microclimate <- readRDS(clean_logger_file)

# =============================================================================
# 2. Correct logger coordinates and create logger-week response metrics
# =============================================================================

required_logger_columns <- c(
  "Date",
  "Logger_ID",
  "Temperature",
  "RelativeHumidity",
  "VPD",
  "Latitude",
  "Longitude",
  "Unit_height"
)

missing_logger_columns <- setdiff(
  required_logger_columns,
  names(BCI_microclimate)
)
if (length(missing_logger_columns) > 0) {
  stop(
    "Missing required logger columns: ",
    paste(missing_logger_columns, collapse = ", ")
  )
}

# Apply the two manually verified coordinate offsets used for predictor extraction.
coordinate_corrections <- tribble(
  ~Logger_ID,          ~Latitude_delta, ~Longitude_delta,
  "Clements21932490", -0.000269,       0,
  "Clements21932502",  0,              0.000339
)

BCI_processed <- BCI_microclimate %>%
  left_join(coordinate_corrections, by = "Logger_ID") %>%
  mutate(
    Date = as.POSIXct(Date, tz = "America/Panama"),
    Latitude = Latitude + coalesce(Latitude_delta, 0),
    Longitude = Longitude + coalesce(Longitude_delta, 0),
    Lat_r = round(Latitude, 5),
    Lon_r = round(Longitude, 5),
    Logger_Location_ID = paste(
      Logger_ID,
      Lat_r,
      Lon_r,
      Unit_height,
      sep = "_"
    ),
    week_start = as.Date(
      floor_date(Date, "week", week_start = 1)
    ),
    datetime_hour = floor_date(Date, "hour"),
    year = year(week_start),
    month = month(week_start),
    Season = case_when(
      month %in% 1:4 ~ "Dry",
      month %in% 5:12 ~ "Wet",
      TRUE ~ NA_character_
    )
  ) %>%
  dplyr::select(-Latitude_delta, -Longitude_delta)

# Season-specific thresholds used to define weekly heat- and cool-exposure
# hours. Thresholds are calculated from all valid 15-minute readings in the
# focal season, pooled across logger locations and sampling dates.
temp_80 <- quantile(
  BCI_processed$Temperature[BCI_processed$Season == "Dry"],
  0.80,
  na.rm = TRUE
)

temp_20_wet <- quantile(
  BCI_processed$Temperature[BCI_processed$Season == "Wet"],
  0.20,
  na.rm = TRUE
)

vpd_80 <- quantile(
  BCI_processed$VPD[BCI_processed$Season == "Dry"],
  0.80,
  na.rm = TRUE
)

message("Dry-season temperature 80th percentile: ", round(temp_80, 3))
message("Wet-season temperature 20th percentile: ", round(temp_20_wet, 3))
message("Dry-season VPD 80th percentile: ", round(vpd_80, 3))

BCI_processed <- BCI_processed %>%
  mutate(
    Temp_exceed = coalesce(Temperature > temp_80, FALSE),
    Temp_below20 = coalesce(Temperature < temp_20_wet, FALSE),
    VPD_exceed = coalesce(VPD > vpd_80, FALSE)
  )

safe_mean <- function(x) {
  if (all(is.na(x))) NA_real_ else mean(x, na.rm = TRUE)
}

safe_median <- function(x) {
  if (all(is.na(x))) NA_real_ else median(x, na.rm = TRUE)
}

safe_min <- function(x) {
  if (all(is.na(x))) NA_real_ else min(x, na.rm = TRUE)
}

safe_max <- function(x) {
  if (all(is.na(x))) NA_real_ else max(x, na.rm = TRUE)
}

safe_iqr <- function(x) {
  if (all(is.na(x))) NA_real_ else IQR(x, na.rm = TRUE)
}

weekly_group_vars <- c(
  "Logger_Location_ID",
  "Logger_ID",
  "Lat_r",
  "Lon_r",
  "Unit_height",
  "year",
  "week_start",
  "Season"
)

weekly_summary <- BCI_processed %>%
  group_by(across(all_of(weekly_group_vars))) %>%
  summarise(
    mean_Temp = safe_mean(Temperature),
    max_Temp = safe_max(Temperature),
    min_Temp = safe_min(Temperature),
    IQR_Temp = safe_iqr(Temperature),
    median_VPD = safe_median(VPD),
    max_VPD = safe_max(VPD),
    IQR_VPD = safe_iqr(VPD),
    median_RH = safe_median(RelativeHumidity),
    min_RH = safe_min(RelativeHumidity),
    IQR_RH = safe_iqr(RelativeHumidity),
    n_obs = n(),
    first_datetime = min(Date, na.rm = TRUE),
    last_datetime = max(Date, na.rm = TRUE),
    .groups = "drop"
  )

hourly_threshold <- BCI_processed %>%
  group_by(
    across(all_of(weekly_group_vars)),
    datetime_hour
  ) %>%
  summarise(
    Temp_exceed = any(Temp_exceed),
    Temp_below20 = any(Temp_below20),
    VPD_exceed = any(VPD_exceed),
    .groups = "drop"
  )

weekly_threshold <- hourly_threshold %>%
  group_by(across(all_of(weekly_group_vars))) %>%
  summarise(
    hours_Temp_exceed = sum(Temp_exceed),
    hours_Temp_below20 = sum(Temp_below20),
    hours_VPD_exceed = sum(VPD_exceed),
    .groups = "drop"
  )

microclimate_weekly <- weekly_summary %>%
  left_join(
    weekly_threshold,
    by = weekly_group_vars
  )

sampling_dates <- BCI_processed %>%
  summarise(
    first_sample = as.Date(min(Date, na.rm = TRUE)),
    last_sample = as.Date(max(Date, na.rm = TRUE))
  )

logger_location_summary <- BCI_processed %>%
  mutate(sample_date = as.Date(Date)) %>%
  distinct(
    sample_date,
    Logger_ID,
    Lat_r,
    Lon_r
  ) %>%
  group_by(Lat_r, Lon_r) %>%
  summarise(
    days_total = n_distinct(sample_date),
    n_loggers = n_distinct(Logger_ID),
    .groups = "drop"
  )

# =============================================================================
# 3. Load and extract finalized spatial predictors
# =============================================================================

# Use the aligned 10-m analysis rasters, including categorical ForestAge.tif.
# Forest age is handled as a factor rather than a continuous predictor.
numeric_predictor_files <- file.path(
  predictor_dir,
  paste0(numeric_spatial_predictor_vars, ".tif")
)

missing_numeric_predictors <- numeric_predictor_files[
  !file.exists(numeric_predictor_files)
]
if (length(missing_numeric_predictors) > 0) {
  stop(
    "Missing numeric spatial predictors:\n",
    paste(missing_numeric_predictors, collapse = "\n")
  )
}

if (!file.exists(forest_age_file)) {
  stop("Categorical forest-age raster not found: ", forest_age_file)
}
if (!file.exists(boundary_file)) {
  stop("BCI boundary shapefile not found: ", boundary_file)
}

numeric_predictors <- terra::rast(numeric_predictor_files)
names(numeric_predictors) <- numeric_spatial_predictor_vars

forest_age <- terra::rast(forest_age_file)
names(forest_age) <- "ForestAge"

forest_age_values <- sort(
  unique(terra::values(forest_age, na.rm = TRUE))
)
if (!identical(as.integer(forest_age_values), 1:5)) {
  stop(
    "ForestAge.tif must contain only integer classes 1-5; found: ",
    paste(forest_age_values, collapse = ", ")
  )
}

if (!terra::compareGeom(
  numeric_predictors[[1]],
  forest_age,
  stopOnError = FALSE
)) {
  stop("ForestAge.tif does not match the numeric predictor grid.")
}

forest_age <- terra::as.factor(forest_age)
levels(forest_age) <- data.frame(
  ID = 1:5,
  ForestAge = forest_age_levels
)

pred_stack <- c(
  numeric_predictors,
  forest_age
)[[spatial_predictor_vars]]

island_boundary <- terra::vect(boundary_file)
if (!terra::same.crs(island_boundary, pred_stack)) {
  island_boundary <- terra::project(
    island_boundary,
    terra::crs(pred_stack)
  )
}

pred_stack <- terra::mask(pred_stack, island_boundary)

unique_locs <- microclimate_weekly %>%
  distinct(
    Logger_Location_ID,
    Logger_ID,
    Lat_r,
    Lon_r,
    Unit_height
  )

sensor_loc <- terra::vect(
  unique_locs,
  geom = c("Lon_r", "Lat_r"),
  crs = "EPSG:4326"
)

sensor_loc_proj <- terra::project(
  sensor_loc,
  terra::crs(pred_stack)
)

extracted_values <- terra::extract(
  pred_stack,
  sensor_loc_proj,
  ID = FALSE
) %>%
  as_tibble()

unique_locs_with_preds <- bind_cols(
  unique_locs,
  extracted_values
)

microclimate_weekly_withpreds <- microclimate_weekly %>%
  left_join(
    unique_locs_with_preds,
    by = c(
      "Logger_Location_ID",
      "Logger_ID",
      "Lat_r",
      "Lon_r",
      "Unit_height"
    )
  )

# Two site-level forest-age assignments were verified manually. All other
# locations use the categorical raster extraction.
forest_age_logger_qa <- microclimate_weekly_withpreds %>%
  distinct(Logger_ID, Lat_r, Lon_r, ForestAge) %>%
  mutate(
    ForestAge_extracted = as.character(ForestAge),
    ForestAge_override = case_when(
      Logger_ID == "Clements21932495" &
        near(Lat_r, 9.16132, tol = 1e-5) &
        near(Lon_r, -79.84645, tol = 1e-5) ~ "Young",
      Logger_ID == "Clements21932496" &
        near(Lat_r, 9.15881, tol = 1e-5) &
        near(Lon_r, -79.84466, tol = 1e-5) ~ "Young",
      TRUE ~ NA_character_
    ),
    ForestAge_final = coalesce(
      ForestAge_override,
      ForestAge_extracted
    )
  )

readr::write_csv(
  forest_age_logger_qa,
  file.path(output_table_dir, "forest_age_logger_QA.csv")
)

microclimate_weekly_withpreds <- microclimate_weekly_withpreds %>%
  mutate(
    ForestAge = case_when(
      Logger_ID == "Clements21932495" &
        near(Lat_r, 9.16132, tol = 1e-5) &
        near(Lon_r, -79.84645, tol = 1e-5) ~ "Young",
      Logger_ID == "Clements21932496" &
        near(Lat_r, 9.15881, tol = 1e-5) &
        near(Lon_r, -79.84466, tol = 1e-5) ~ "Young",
      TRUE ~ as.character(ForestAge)
    ),
    ForestAge = factor(
      ForestAge,
      levels = forest_age_levels
    )
  )

if (any(is.na(microclimate_weekly_withpreds$ForestAge))) {
  stop(
    "Forest age is missing at one or more logger locations. Review ",
    file.path(output_table_dir, "forest_age_logger_QA.csv")
  )
}

# Remove periods affected by a ground-level logger and a damaged logger, then
# correct the post-March-2026 sensor height for Clements21932504.
microclimate_weekly_withpreds_clean <- microclimate_weekly_withpreds %>%
  filter(
    !(
      Logger_ID == "Clements21932504" &
        week_start >= as.Date("2025-09-01") &
        week_start <= as.Date("2026-03-04")
    ),
    !(
      Logger_ID == "Clements21932506" &
        week_start >= as.Date("2025-08-01") &
        week_start <= as.Date("2026-01-01")
    )
  ) %>%
  mutate(
    Unit_height = if_else(
      Logger_ID == "Clements21932504" &
        week_start > as.Date("2026-03-04"),
      1.6,
      Unit_height
    )
  )

response_vars <- c(
  "mean_Temp",
  "max_Temp",
  "min_Temp",
  "IQR_Temp",
  "hours_Temp_exceed",
  "hours_Temp_below20",
  "median_VPD",
  "max_VPD",
  "IQR_VPD",
  "hours_VPD_exceed",
  "median_RH",
  "min_RH",
  "IQR_RH"
)

microclimate_model_data <- microclimate_weekly_withpreds_clean %>%
  mutate(
    Latitude = Lat_r,
    Longitude = Lon_r,
    Location_ID = paste(Lat_r, Lon_r, sep = "_")
  ) %>%
  dplyr::select(
    Logger_ID,
    Logger_Location_ID,
    Location_ID,
    Latitude,
    Longitude,
    Lat_r,
    Lon_r,
    Unit_height,
    Season,
    year,
    week_start,
    all_of(response_vars),
    n_obs,
    first_datetime,
    last_datetime,
    all_of(spatial_predictor_vars)
  )

# =============================================================================
# 4. Prepare weekly weather predictors
# =============================================================================

if (!file.exists(weather_file)) {
  stop("Weather-station RDS not found: ", weather_file)
}

cl_data_raw <- readRDS(weather_file) %>%
  mutate(date = as.Date(date)) %>%
  arrange(date)

cl_data <- cl_data_raw %>%
  filter(
    date > as.Date("2008-01-01"),
    if_all(where(is.numeric), ~ .x >= 0 | is.na(.x))
  )

cl_data_daily <- cl_data %>%
  arrange(date) %>%
  mutate(
    # Each rainfall day begins a new event group
    rain_event = if_else(ra > 0, 1L, 0L),
    event_group = cumsum(rain_event)
  ) %>%
  group_by(event_group) %>%
  mutate(
    # Rainfall days receive DSR = 0; subsequent dry days increase
    # sequentially until the next rainfall day
    DSR = row_number() - 1L
  ) %>%
  ungroup() %>%
  dplyr::select(
    -rain_event,
    -event_group
  )

cl_weekly <- cl_data_daily %>%
  mutate(
    # Match the Monday-based logger weeks
    week_start = as.Date(
      floor_date(
        date,
        unit = "week",
        week_start = 1
      )
    ),

    month = month(week_start),

    Season = case_when(
      month %in% 1:4  ~ "Dry",
      month %in% 5:12 ~ "Wet",
      TRUE            ~ NA_character_
    )
  ) %>%
  group_by(
    week_start,
    Season
  ) %>%
  summarise(
    # Average daily days-since-rain value during the week
    CL_DSR_mean = safe_mean(DSR),

    # Total weekly rainfall accumulation
    CL_ra_total = if (
      all(is.na(ra))
    ) {
      NA_real_
    } else {
      sum(ra, na.rm = TRUE)
    },

    # Weekly mean of station daily mean temperature
    CL_avg_temp_mean = safe_mean(avg_temp),

    # Weekly median of station daily mean relative humidity
    CL_avg_rh_median = safe_median(avg_rh),

    .groups = "drop"
  )

microclimate_model_data <- microclimate_model_data %>%
  left_join(
    cl_weekly %>% dplyr::select(-Season),
    by = "week_start"
  )

missing_model_predictors <- setdiff(
  model_predictor_vars,
  names(microclimate_model_data)
)
if (length(missing_model_predictors) > 0) {
  stop(
    "Missing final model predictors: ",
    paste(missing_model_predictors, collapse = ", ")
  )
}

# =============================================================================
# 5. Create seasonal predictor stacks for island-wide prediction
# =============================================================================

cl_weekly_avg_by_season <- cl_weekly %>%
  group_by(Season) %>%
  summarise(
    across(
      all_of(weather_predictor_vars),
      safe_mean
    ),
    .groups = "drop"
  )

create_constant_raster_stack <- function(values_row, template_raster) {
  layer_names <- names(values_row)

  map(layer_names, function(layer_name) {
    out <- template_raster
    terra::values(out) <- values_row[[layer_name]][1]
    names(out) <- layer_name
    out
  }) %>%
    terra::rast()
}

template_raster <- pred_stack$Elevation

average_weather_stack_dry <- cl_weekly_avg_by_season %>%
  filter(Season == "Dry") %>%
  dplyr::select(-Season) %>%
  create_constant_raster_stack(template_raster)

average_weather_stack_wet <- cl_weekly_avg_by_season %>%
  filter(Season == "Wet") %>%
  dplyr::select(-Season) %>%
  create_constant_raster_stack(template_raster)

unit_height_raster <- template_raster
terra::values(unit_height_raster) <- median(
  microclimate_model_data$Unit_height,
  na.rm = TRUE
)
names(unit_height_raster) <- "Unit_height"

prediction_spatial_stack <- c(
  unit_height_raster,
  pred_stack
)

combined_stack_dry_avg_weather <- c(
  prediction_spatial_stack,
  average_weather_stack_dry
)

combined_stack_wet_avg_weather <- c(
  prediction_spatial_stack,
  average_weather_stack_wet
)

missing_dry_layers <- setdiff(
  model_predictor_vars,
  names(combined_stack_dry_avg_weather)
)
missing_wet_layers <- setdiff(
  model_predictor_vars,
  names(combined_stack_wet_avg_weather)
)

if (length(missing_dry_layers) > 0 || length(missing_wet_layers) > 0) {
  stop(
    "Seasonal prediction stacks are incomplete. Dry missing: ",
    paste(missing_dry_layers, collapse = ", "),
    "; Wet missing: ",
    paste(missing_wet_layers, collapse = ", ")
  )
}

# =============================================================================
# 6. Validation and exports
# =============================================================================

validation_summary <- microclimate_model_data %>%
  summarise(
    n_rows = n(),
    n_loggers = n_distinct(Logger_ID),
    n_locations = n_distinct(Location_ID),
    first_week = min(week_start, na.rm = TRUE),
    last_week = max(week_start, na.rm = TRUE),
    missing_response_values = sum(
      if_any(all_of(response_vars), is.na)
    ),
    missing_predictor_values = sum(
      if_any(all_of(model_predictor_vars), is.na)
    )
  )

print(validation_summary)

readr::write_csv(
  microclimate_model_data,
  file.path(processed_microclimate_dir, "BCI_microclimate_model_data.csv")
)

saveRDS(
  microclimate_model_data,
  file.path(processed_microclimate_dir, "BCI_microclimate_model_data.rds")
)

readr::write_csv(
  cl_weekly,
  file.path(output_table_dir, "weekly_weather_predictors.csv")
)

readr::write_csv(
  validation_summary,
  file.path(output_table_dir, "data_validation_summary.csv")
)

chapter1_data_objects <- list(
  microclimate_model_data = microclimate_model_data,
  cl_data_raw = cl_data_raw,
  cl_data = cl_data,
  cl_weekly = cl_weekly,
  cl_weekly_avg_by_season = cl_weekly_avg_by_season,
  sampling_dates = sampling_dates,
  logger_location_summary = logger_location_summary,

  # Pack terra objects so they remain valid after saveRDS/readRDS
  pred_stack = terra::wrap(pred_stack, proxy = FALSE),
  island_boundary = terra::wrap(island_boundary),
  combined_stack_dry_avg_weather = terra::wrap(
    combined_stack_dry_avg_weather,
    proxy = FALSE
  ),
  combined_stack_wet_avg_weather = terra::wrap(
    combined_stack_wet_avg_weather,
    proxy = FALSE
  ),

  forest_age_levels = forest_age_levels,
  spatial_predictor_vars = spatial_predictor_vars,
  weather_predictor_vars = weather_predictor_vars,
  model_predictor_vars = model_predictor_vars,
  response_vars = response_vars,
  temp_80 = temp_80,
  temp_20_wet = temp_20_wet,
  vpd_80 = vpd_80
)

saveRDS(
  chapter1_data_objects,
  file.path(intermediate_dir, "chapter1_data_objects.rds")
)

capture.output(
  sessionInfo(),
  file = file.path(intermediate_dir, "session_info_data.txt")
)

message("Data preparation complete.")
