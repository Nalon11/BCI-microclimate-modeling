# Chapter 1: Data cleaning and manipulation
#
# This script creates the finalized logger-week modeling dataset from the
# microclimate, spatial-predictor, and weather-station inputs. Run it from the
# project root before running 02_modeling.R.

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
raw_logger_dir        <- file.path(microclimate_dir, "raw")
logger_attribute_dir  <- file.path(microclimate_dir, "attributes")
clean_logger_dir      <- file.path(microclimate_dir, "cleaned")
processed_microclimate_dir <- file.path(microclimate_dir, "processed")
weather_dir           <- file.path(data_dir, "weather")
spatial_dir           <- file.path(data_dir, "spatial")
predictor_dir         <- file.path(spatial_dir, "predictors")
boundary_dir          <- file.path(spatial_dir, "boundary")
forest_age_source_dir <- file.path(spatial_dir, "forest_age_source")
intermediate_dir      <- here("intermediate")
output_table_dir      <- here("outputs", "tables")

invisible(lapply(
  c(clean_logger_dir, processed_microclimate_dir, intermediate_dir, output_table_dir),
  dir.create,
  recursive = TRUE,
  showWarnings = FALSE
))

# The canonical analysis begins with the cleaned 15-minute checkpoint. Set this
# to TRUE to reconstruct that checkpoint from the archived logger exports and
# deployment table. The rebuilt file is saved under a new filename and does not
# overwrite the canonical checkpoint.
REBUILD_LOGGER_DATA_FROM_RAW <- FALSE
REBUILD_FOREST_AGE_RASTER <- FALSE

clean_logger_file <- file.path(
  clean_logger_dir,
  "BCI_microclim_20260410.rds"
)

rebuilt_logger_file <- file.path(
  clean_logger_dir,
  "BCI_microclim_rebuilt_from_raw.rds"
)

logger_attribute_file <- file.path(
  logger_attribute_dir,
  "BCI_microclim_attributes_20260410.csv"
)

weather_file <- file.path(weather_dir, "cl.data.rds")
boundary_file <- file.path(boundary_dir, "BCIshape.shp")
forest_age_file <- file.path(predictor_dir, "ForestAge.tif")
forest_age_vector_file <- file.path(
  forest_age_source_dir,
  "BCI_ForestAge.shp"
)

# Static spatial predictors retained in the final analysis. Unit_height comes
# from the logger deployment table rather than a raster.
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
# 1. Optional reconstruction of cleaned 15-minute logger data
# =============================================================================

# This is the VPD equation used when the canonical logger checkpoint was built.
calc_logger_vpd <- function(temp_c, rh_percent) {
  saturation_vp <- 0.611 * exp(
    ((2.5 * 10^6) / 461.5) *
      ((1 / 273) - (1 / (temp_c + 273.15)))
  )
  actual_vp <- saturation_vp * (rh_percent / 100)
  saturation_vp - actual_vp
}

parse_logger_datetime <- function(x) {
  parse_date_time(
    x,
    orders = c("mdy HMS", "mdy HM", "ymd HMS", "ymd HM"),
    tz = "America/Panama",
    quiet = TRUE
  )
}

read_logger_export <- function(file) {
  dat <- readr::read_csv(file, show_col_types = FALSE)
  names(dat) <- make.names(names(dat), unique = TRUE)

  date_col <- names(dat)[
    str_detect(names(dat), regex("Date.*Time|Date", ignore_case = TRUE))
  ][1]
  temp_col <- names(dat)[
    str_detect(names(dat), regex("Temperature", ignore_case = TRUE))
  ][1]
  rh_col <- names(dat)[
    str_detect(names(dat), regex("RH|Relative.*Humidity", ignore_case = TRUE))
  ][1]
  dew_col <- names(dat)[
    str_detect(names(dat), regex("Dew.*Point", ignore_case = TRUE))
  ][1]

  required_cols <- c(date_col, temp_col, rh_col, dew_col)
  if (any(is.na(required_cols))) {
    stop("Could not identify all required logger columns in: ", file)
  }

  dat %>%
    transmute(
      Date = parse_logger_datetime(.data[[date_col]]),
      Logger_ID = str_extract(basename(file), "Clements\\d+"),
      Temperature = as.numeric(.data[[temp_col]]),
      RelativeHumidity = as.numeric(.data[[rh_col]]),
      DewPoint = as.numeric(.data[[dew_col]])
    ) %>%
    filter(
      !is.na(Date),
      !is.na(Logger_ID),
      !if_all(
        all_of(c("Temperature", "RelativeHumidity", "DewPoint")),
        is.na
      )
    )
}

read_logger_batch <- function(folder) {
  files <- list.files(
    folder,
    pattern = "\\.csv$",
    full.names = TRUE
  )

  if (length(files) == 0) {
    stop("No logger CSV files found in: ", folder)
  }

  map_dfr(files, read_logger_export)
}

read_legacy_wide_logger_file <- function(file) {
  dat <- readr::read_csv(file, show_col_types = FALSE)

  date_col <- names(dat)[
    str_detect(names(dat), regex("^Date$|Date", ignore_case = TRUE))
  ][1]
  temp_cols <- names(dat)[
    str_detect(names(dat), regex("^Temperature", ignore_case = TRUE))
  ]

  if (is.na(date_col) || length(temp_cols) == 0) {
    stop("Could not identify the date and logger columns in: ", file)
  }

  date_values <- parse_logger_datetime(dat[[date_col]])

  map_dfr(temp_cols, function(temp_col) {
    logger_id <- str_extract(temp_col, "Clements\\d+")

    rh_col <- names(dat)[
      str_detect(names(dat), fixed(logger_id)) &
        str_detect(names(dat), regex("^RH|Relative.*Humidity", ignore_case = TRUE))
    ][1]

    dew_col <- names(dat)[
      str_detect(names(dat), fixed(logger_id)) &
        str_detect(names(dat), regex("^Dew.*Point", ignore_case = TRUE))
    ][1]

    if (is.na(logger_id) || is.na(rh_col) || is.na(dew_col)) {
      stop("Could not match all variables for a logger in: ", file)
    }

    tibble(
      Date = date_values,
      Logger_ID = logger_id,
      Temperature = as.numeric(dat[[temp_col]]),
      RelativeHumidity = as.numeric(dat[[rh_col]]),
      DewPoint = as.numeric(dat[[dew_col]])
    )
  }) %>%
    filter(
      !is.na(Date),
      !if_all(
        all_of(c("Temperature", "RelativeHumidity", "DewPoint")),
        is.na
      )
    )
}

if (REBUILD_LOGGER_DATA_FROM_RAW) {
  legacy_logger_file <- file.path(
    raw_logger_dir,
    "BCI_microclim_20240616.csv"
  )

  batch_folders <- file.path(
    raw_logger_dir,
    c(
      "BCI_microclim_20250304",
      "BCI_microclim_20250820",
      "BCI_microclim_20260227"
    )
  )

  required_raw_inputs <- c(
    legacy_logger_file,
    batch_folders,
    logger_attribute_file
  )
  missing_raw_inputs <- required_raw_inputs[!file.exists(required_raw_inputs)]

  if (length(missing_raw_inputs) > 0) {
    stop(
      "Missing raw logger inputs:\n",
      paste(missing_raw_inputs, collapse = "\n")
    )
  }

  combined_microclimate <- bind_rows(
    read_legacy_wide_logger_file(legacy_logger_file),
    map_dfr(batch_folders, read_logger_batch)
  ) %>%
    mutate(
      VPD = calc_logger_vpd(Temperature, RelativeHumidity),
      Date_Rounded = floor_date(Date, unit = "minute")
    )

  sensor_attributes_raw <- readr::read_csv(
    logger_attribute_file,
    show_col_types = FALSE
  )

  latitude_attribute <- if ("Latitude" %in% names(sensor_attributes_raw)) {
    "Latitude"
  } else if ("Latitutde" %in% names(sensor_attributes_raw)) {
    "Latitutde"
  } else {
    stop("No latitude column was found in the logger-attribute file.")
  }

  # The original workflow treated deployment and retrieval entries as UTC and
  # converted them to Panama time before matching them to logger timestamps.
  sensor_attributes <- sensor_attributes_raw %>%
    mutate(
      Logger_ID = str_replace(Logger_ID, "Clements_", "Clements"),
      Deployment = with_tz(
        parse_date_time(
          Deployment,
          orders = c("mdy HM", "mdy HMS", "ymd HM", "ymd HMS"),
          tz = "UTC",
          quiet = TRUE
        ),
        "America/Panama"
      ),
      Retrieval = with_tz(
        parse_date_time(
          Retrieval,
          orders = c("mdy HM", "mdy HMS", "ymd HM", "ymd HMS"),
          tz = "UTC",
          quiet = TRUE
        ),
        "America/Panama"
      ),
      Retrieval = coalesce(
        Retrieval,
        max(combined_microclimate$Date, na.rm = TRUE)
      )
    ) %>%
    filter(
      Type_of_deployment == "Environmental",
      !is.na(Logger_ID),
      !is.na(Deployment),
      !is.na(Retrieval),
      Retrieval >= Deployment
    ) %>%
    transmute(
      Logger_ID,
      Deployment,
      Retrieval,
      Latitude = .data[[latitude_attribute]],
      Longitude,
      Unit_height
    ) %>%
    distinct()

  # An inequality join retains the logic of the original minute-by-minute join
  # without creating a very large expanded deployment table.
  BCI_microclimate <- combined_microclimate %>%
    left_join(
      sensor_attributes,
      by = join_by(
        Logger_ID,
        Date_Rounded >= Deployment,
        Date_Rounded <= Retrieval
      ),
      relationship = "many-to-many"
    ) %>%
    filter(!is.na(Unit_height)) %>%
    dplyr::select(
      Date,
      Logger_ID,
      Temperature,
      RelativeHumidity,
      DewPoint,
      VPD,
      Latitude,
      Longitude,
      Unit_height
    ) %>%
    distinct()

  saveRDS(BCI_microclimate, rebuilt_logger_file)
  message("Saved rebuilt logger checkpoint: ", rebuilt_logger_file)

  if (file.exists(clean_logger_file)) {
    canonical_logger_data <- readRDS(clean_logger_file)

    rebuild_validation_summary <- bind_rows(
      tibble(
        dataset = "canonical_checkpoint",
        n_rows = nrow(canonical_logger_data),
        n_loggers = n_distinct(canonical_logger_data$Logger_ID),
        first_timestamp = as.character(min(canonical_logger_data$Date, na.rm = TRUE)),
        last_timestamp = as.character(max(canonical_logger_data$Date, na.rm = TRUE))
      ),
      tibble(
        dataset = "rebuilt_from_raw",
        n_rows = nrow(BCI_microclimate),
        n_loggers = n_distinct(BCI_microclimate$Logger_ID),
        first_timestamp = as.character(min(BCI_microclimate$Date, na.rm = TRUE)),
        last_timestamp = as.character(max(BCI_microclimate$Date, na.rm = TRUE))
      )
    )

    rebuild_validation_by_logger <- full_join(
      canonical_logger_data %>%
        count(Logger_ID, name = "canonical_rows"),
      BCI_microclimate %>%
        count(Logger_ID, name = "rebuilt_rows"),
      by = "Logger_ID"
    ) %>%
      mutate(
        across(c(canonical_rows, rebuilt_rows), ~ coalesce(.x, 0L)),
        row_difference = rebuilt_rows - canonical_rows
      )

    readr::write_csv(
      rebuild_validation_summary,
      file.path(output_table_dir, "raw_rebuild_validation_summary.csv")
    )
    readr::write_csv(
      rebuild_validation_by_logger,
      file.path(output_table_dir, "raw_rebuild_validation_by_logger.csv")
    )

    if (nrow(canonical_logger_data) != nrow(BCI_microclimate)) {
      warning(
        "The rebuilt and canonical logger checkpoints have different row counts. ",
        "Review the raw-rebuild validation tables before using the rebuilt data."
      )
    }
  }
} else {
  if (!file.exists(clean_logger_file)) {
    stop(
      "Cleaned logger RDS not found: ", clean_logger_file,
      "\nProvide the file or set REBUILD_LOGGER_DATA_FROM_RAW <- TRUE."
    )
  }

  BCI_microclimate <- readRDS(clean_logger_file)
}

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

# The analysis-ready ForestAge.tif is included with the repository. This
# optional block regenerates it from the original polygon layer on the exact
# 10-m elevation grid using categorical rasterization (never bilinear
# interpolation).
if (REBUILD_FOREST_AGE_RASTER) {
  if (!file.exists(forest_age_vector_file)) {
    stop("Forest-age source shapefile not found: ", forest_age_vector_file)
  }

  elevation_template_file <- file.path(predictor_dir, "Elevation.tif")
  elevation_template <- terra::rast(elevation_template_file)
  forest_age_source <- terra::vect(forest_age_vector_file)
  forest_age_source <- terra::makeValid(forest_age_source)
  forest_age_source <- terra::project(
    forest_age_source,
    terra::crs(elevation_template)
  )

  forest_age_source$ForestAge_code <- match(
    forest_age_source$LABEL_EN,
    forest_age_levels
  )

  if (any(is.na(forest_age_source$ForestAge_code))) {
    stop("Unrecognized forest-age labels in the source polygon layer.")
  }

  forest_age_rebuilt <- terra::rasterize(
    forest_age_source,
    elevation_template,
    field = "ForestAge_code",
    background = NA,
    touches = FALSE
  )
  names(forest_age_rebuilt) <- "ForestAge"

  boundary_for_raster <- terra::vect(boundary_file)
  if (!terra::same.crs(boundary_for_raster, forest_age_rebuilt)) {
    boundary_for_raster <- terra::project(
      boundary_for_raster,
      terra::crs(forest_age_rebuilt)
    )
  }

  forest_age_rebuilt <- terra::mask(
    forest_age_rebuilt,
    boundary_for_raster
  )

  terra::writeRaster(
    forest_age_rebuilt,
    forest_age_file,
    datatype = "INT1U",
    NAflag = 0,
    overwrite = TRUE
  )

  message("Rebuilt categorical forest-age raster: ", forest_age_file)
}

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
  stop("Corrected categorical forest-age raster not found: ", forest_age_file)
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

# Two site-level forest-age assignments from the final QA/QC workflow are
# retained as explicit overrides. All other logger locations use the corrected
# categorical raster directly.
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
