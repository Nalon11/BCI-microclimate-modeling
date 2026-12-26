# Chapter 1: Modeling
#
# This script fits the final boosted regression tree (BRT) models with external
# spatial cross-validation and complementary edge/elevation mixed models.
# Run code/01_data_cleaning_and_manipulation.R first.

options(stringsAsFactors = FALSE)

suppressPackageStartupMessages({
  library(here)
  library(tidyverse)
  library(dismo)
  library(gbm)
  library(sf)
  library(spdep)
  library(lme4)
  library(lmerTest)
})

intermediate_dir <- here("intermediate")
model_dir        <- here("models")
invisible(lapply(
  c(model_dir),
  dir.create,
  recursive = TRUE,
  showWarnings = FALSE
))

data_bundle_file <- file.path(
  intermediate_dir,
  "chapter1_data_objects.rds"
)

if (!file.exists(data_bundle_file)) {
  stop(
    "Data handoff bundle not found: ", data_bundle_file,
    "\nRun code/01_data_cleaning_and_manipulation.R first."
  )
}

data_objects <- readRDS(data_bundle_file)

required_data_objects <- c(
  "microclimate_model_data",
  "model_predictor_vars"
)
missing_data_objects <- setdiff(
  required_data_objects,
  names(data_objects)
)
if (length(missing_data_objects) > 0) {
  stop(
    "Missing objects in data handoff bundle: ",
    paste(missing_data_objects, collapse = ", ")
  )
}

model_source_data <- data_objects$microclimate_model_data
predictor_vars    <- data_objects$model_predictor_vars

# =============================================================================
# 1. Final response-by-season model grid
# =============================================================================

model_grid <- tibble::tribble(
  ~response,             ~Season,
  "mean_Temp",           "Dry",
  "max_Temp",            "Dry",
  "IQR_Temp",            "Dry",
  "hours_Temp_exceed",   "Dry",
  "mean_Temp",           "Wet",
  "min_Temp",            "Wet",
  "hours_Temp_below20",  "Wet",
  "median_VPD",          "Dry",
  "max_VPD",             "Dry",
  "IQR_VPD",             "Dry",
  "hours_VPD_exceed",    "Dry",
  "median_VPD",          "Wet",
  "median_RH",           "Dry",
  "min_RH",              "Dry",
  "IQR_RH",              "Dry",
  "min_RH",              "Wet"
)

missing_predictors <- setdiff(
  predictor_vars,
  names(model_source_data)
)
if (length(missing_predictors) > 0) {
  stop(
    "Missing BRT predictors: ",
    paste(missing_predictors, collapse = ", ")
  )
}

missing_responses <- setdiff(
  unique(model_grid$response),
  names(model_source_data)
)
if (length(missing_responses) > 0) {
  stop(
    "Missing response variables: ",
    paste(missing_responses, collapse = ", ")
  )
}

message(
  "BRT predictors: ",
  paste(predictor_vars, collapse = ", ")
)

# =============================================================================
# 2. BRT helper functions
# =============================================================================

calc_metrics <- function(observed, predicted) {
  observed_mean <- mean(observed, na.rm = TRUE)
  denominator <- sum(
    (observed - observed_mean)^2,
    na.rm = TRUE
  )

  tibble(
    RMSE = sqrt(
      mean((predicted - observed)^2, na.rm = TRUE)
    ),
    MAE = mean(
      abs(predicted - observed),
      na.rm = TRUE
    ),
    MBE = mean(
      predicted - observed,
      na.rm = TRUE
    ),
    CV_R2 = if_else(
      denominator > 0,
      1 - sum(
        (observed - predicted)^2,
        na.rm = TRUE
      ) / denominator,
      NA_real_
    )
  )
}

fit_brt_safe <- function(
    dat,
    gbm_x_cols,
    gbm_y_col,
    tree_complexity = 5,
    learning_rate_start = 0.001,
    learning_rate_step = 0.0005,
    min_trees = 1000,
    max_trees = 25000,
    bag_fraction = 0.75,
    verbose = FALSE
) {
  learning_rate <- learning_rate_start

  repeat {
    brt_fit <- dismo::gbm.step(
      data = data.frame(dat),
      gbm.x = gbm_x_cols,
      gbm.y = gbm_y_col,
      family = "gaussian",
      tree.complexity = tree_complexity,
      learning.rate = learning_rate,
      bag.fraction = bag_fraction,
      max.trees = max_trees,
      verbose = verbose
    )

    if (is.null(brt_fit)) {
      stop("gbm.step() returned NULL.")
    }

    n_trees <- brt_fit$gbm.call$best.trees

    if (!is.null(n_trees) &&
        !is.na(n_trees) &&
        n_trees >= min_trees) {
      break
    }

    next_learning_rate <- learning_rate - learning_rate_step
    if (next_learning_rate <= 0) {
      warning(
        "The learning rate could not be reduced further before reaching ",
        min_trees,
        " trees."
      )
      break
    }

    learning_rate <- next_learning_rate
  }

  list(
    model = brt_fit,
    n_trees = brt_fit$gbm.call$best.trees,
    learning_rate = learning_rate
  )
}

run_one_brt <- function(
    response_var,
    season_value,
    model_source_data,
    predictor_vars,
    n_folds = 5,
    seed = 123
) {
  message(
    "Fitting ", season_value, " ", response_var
  )

  model_dat <- model_source_data %>%
    filter(Season == season_value) %>%
    mutate(
      ForestAge = factor(ForestAge),
      Location_ID = factor(Location_ID)
    ) %>%
    dplyr::select(
      Logger_ID,
      Location_ID,
      Lat_r,
      Lon_r,
      Season,
      all_of(response_var),
      all_of(predictor_vars)
    ) %>%
    drop_na()

  n_locations <- n_distinct(model_dat$Location_ID)

  if (nrow(model_dat) == 0 || n_locations < n_folds) {
    warning(
      "Skipping ", season_value, " ", response_var,
      ": insufficient complete observations or locations."
    )
    return(NULL)
  }

  gbm_y_col <- match(response_var, names(model_dat))
  gbm_x_cols <- match(predictor_vars, names(model_dat))

  if (any(is.na(c(gbm_y_col, gbm_x_cols)))) {
    stop(
      "Could not match BRT columns for ",
      season_value, " ", response_var
    )
  }

  set.seed(seed)

  location_folds <- model_dat %>%
    distinct(Location_ID, Lat_r, Lon_r) %>%
    mutate(
      fold = sample(
        rep(seq_len(n_folds), length.out = n())
      )
    )

  model_dat <- model_dat %>%
    left_join(
      location_folds %>% dplyr::select(Location_ID, fold),
      by = "Location_ID"
    )

  if (anyDuplicated(
    model_dat %>% distinct(Location_ID, fold) %>% pull(Location_ID)
  )) {
    stop("A spatial location was assigned to multiple folds.")
  }

  final_fit <- fit_brt_safe(
    dat = model_dat,
    gbm_x_cols = gbm_x_cols,
    gbm_y_col = gbm_y_col
  )

  fold_outputs <- map(seq_len(n_folds), function(fold_id) {
    train_dat <- model_dat %>%
      filter(fold != fold_id)

    test_dat <- model_dat %>%
      filter(fold == fold_id)

    train_locations <- unique(train_dat$Location_ID)
    test_locations <- unique(test_dat$Location_ID)

    if (length(intersect(train_locations, test_locations)) > 0) {
      stop("Training and test locations overlap in fold ", fold_id)
    }

    fold_fit <- fit_brt_safe(
      dat = train_dat,
      gbm_x_cols = gbm_x_cols,
      gbm_y_col = gbm_y_col
    )

    predictions <- predict(
      fold_fit$model,
      newdata = data.frame(test_dat),
      n.trees = fold_fit$n_trees,
      type = "response"
    )

    fold_metrics <- calc_metrics(
      observed = test_dat[[response_var]],
      predicted = predictions
    ) %>%
      mutate(
        response = response_var,
        Season = season_value,
        fold = fold_id,
        n_train = nrow(train_dat),
        n_test = nrow(test_dat),
        n_train_locations = n_distinct(train_dat$Location_ID),
        n_test_locations = n_distinct(test_dat$Location_ID),
        n_trees = fold_fit$n_trees,
        learning_rate = fold_fit$learning_rate
      )

    fold_predictions <- test_dat %>%
      transmute(
        response = response_var,
        Season = season_value,
        fold = fold_id,
        Logger_ID,
        Location_ID = as.character(Location_ID),
        Lat_r,
        Lon_r,
        observed = .data[[response_var]],
        predicted = predictions,
        residual = predictions - .data[[response_var]],
        n_trees = fold_fit$n_trees,
        learning_rate = fold_fit$learning_rate
      )

    list(
      metrics = fold_metrics,
      predictions = fold_predictions
    )
  })

  spatial_cv_results <- map_dfr(
    fold_outputs,
    "metrics"
  )

  spatial_cv_predictions <- map_dfr(
    fold_outputs,
    "predictions"
  )

  spatial_cv_summary <- spatial_cv_results %>%
    summarise(
      response = response_var,
      Season = season_value,
      mean_RMSE = mean(RMSE, na.rm = TRUE),
      sd_RMSE = sd(RMSE, na.rm = TRUE),
      mean_MAE = mean(MAE, na.rm = TRUE),
      sd_MAE = sd(MAE, na.rm = TRUE),
      mean_MBE = mean(MBE, na.rm = TRUE),
      sd_MBE = sd(MBE, na.rm = TRUE),
      mean_CV_R2 = mean(CV_R2, na.rm = TRUE),
      sd_CV_R2 = sd(CV_R2, na.rm = TRUE),
      mean_trees = mean(n_trees, na.rm = TRUE),
      min_trees = min(n_trees, na.rm = TRUE),
      max_trees = max(n_trees, na.rm = TRUE),
      mean_learning_rate = mean(
        learning_rate,
        na.rm = TRUE
      ),
      n_total = nrow(model_dat),
      n_locations = n_locations
    )

  relative_influence <- summary(
    final_fit$model,
    plotit = FALSE
  ) %>%
    as_tibble() %>%
    rename(
      predictor = var,
      relative_influence = rel.inf
    ) %>%
    mutate(
      response = response_var,
      Season = season_value,
      n_trees = final_fit$n_trees,
      learning_rate = final_fit$learning_rate
    )

  list(
    response = response_var,
    Season = season_value,
    model_data = model_dat,
    final_model = final_fit$model,
    final_n_trees = final_fit$n_trees,
    final_learning_rate = final_fit$learning_rate,
    spatial_cv_results = spatial_cv_results,
    spatial_cv_summary = spatial_cv_summary,
    spatial_cv_predictions = spatial_cv_predictions,
    relative_influence = relative_influence
  )
}

# =============================================================================
# 3. Fit all BRT models and summarize external spatial cross-validation
# =============================================================================

all_model_results <- pmap(
  model_grid,
  function(response, Season) {
    run_one_brt(
      response_var = response,
      season_value = Season,
      model_source_data = model_source_data,
      predictor_vars = predictor_vars,
      n_folds = 5,
      seed = 123
    )
  }
)

names(all_model_results) <- paste(
  model_grid$Season,
  model_grid$response,
  sep = "_"
)
all_model_results <- compact(all_model_results)

all_cv_results <- map_dfr(
  all_model_results,
  "spatial_cv_results"
)

all_cv_summaries <- map_dfr(
  all_model_results,
  "spatial_cv_summary"
)

all_cv_predictions <- map_dfr(
  all_model_results,
  "spatial_cv_predictions"
)

all_relative_influence <- map_dfr(
  all_model_results,
  "relative_influence"
)

# Moran's I is calculated on location-averaged external-CV residuals.
calc_morans_i <- function(dat, k_neighbors = 5) {
  location_residuals <- dat %>%
    group_by(Location_ID, Lat_r, Lon_r) %>%
    summarise(
      mean_residual = mean(residual, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    filter(!is.na(mean_residual))

  if (nrow(location_residuals) <= k_neighbors) {
    return(tibble(
      Moran_I = NA_real_,
      expected_I = NA_real_,
      variance_I = NA_real_,
      Moran_p = NA_real_,
      n_locations_moran = nrow(location_residuals)
    ))
  }

  location_sf <- st_as_sf(
    location_residuals,
    coords = c("Lon_r", "Lat_r"),
    crs = 4326
  ) %>%
    st_transform(32617)

  coordinates <- st_coordinates(location_sf)
  neighbors <- spdep::knearneigh(
    coordinates,
    k = k_neighbors
  ) %>%
    spdep::knn2nb()

  weights <- spdep::nb2listw(
    neighbors,
    style = "W"
  )

  moran_output <- spdep::moran.test(
    location_sf$mean_residual,
    weights
  )

  tibble(
    Moran_I = unname(
      moran_output$estimate[["Moran I statistic"]]
    ),
    expected_I = unname(
      moran_output$estimate[["Expectation"]]
    ),
    variance_I = unname(
      moran_output$estimate[["Variance"]]
    ),
    Moran_p = moran_output$p.value,
    n_locations_moran = nrow(location_residuals)
  )
}

moran_results <- all_cv_predictions %>%
  group_by(response, Season) %>%
  group_split() %>%
  map_dfr(function(dat) {
    calc_morans_i(dat, k_neighbors = 5) %>%
      mutate(
        response = unique(dat$response),
        Season = unique(dat$Season)
      )
  }) %>%
  dplyr::select(response, Season, everything())

all_cv_summaries_with_moran <- all_cv_summaries %>%
  left_join(
    moran_results,
    by = c("response", "Season")
  )

top_predictors <- all_relative_influence %>%
  group_by(response, Season) %>%
  slice_max(
    relative_influence,
    n = 10,
    with_ties = FALSE
  ) %>%
  arrange(Season, response, desc(relative_influence)) %>%
  ungroup()

print(all_cv_summaries_with_moran)
print(top_predictors)

# =============================================================================
# 4. Complementary edge-distance versus elevation mixed models
# =============================================================================
#
# These maximum-likelihood models complement the BRTs by providing simple,
# interpretable effect sizes. The three candidate specifications quantify:
#   1. the total observed gradient associated with distance from the island edge;
#   2. the gradient associated with elevation; and
#   3. their conditional coefficients when both correlated predictors are fitted.
#
# This script only fits and saves the models. Coefficient extraction, model
# comparisons, supplemental tables, and figures are created in
# code/03_figure_creation.R. No vegetation-height interaction is included.

required_lmm_columns <- c(
  "Location_ID",
  "week_start",
  "Season",
  "EdgeDist",
  "Elevation",
  unique(model_grid$response)
)

missing_lmm_columns <- setdiff(
  required_lmm_columns,
  names(model_source_data)
)

if (length(missing_lmm_columns) > 0) {
  stop(
    "Missing columns required for the edge/elevation LMMs: ",
    paste(missing_lmm_columns, collapse = ", ")
  )
}

edge_elevation_model_data <- model_source_data %>%
  mutate(
    Location_ID = factor(Location_ID),
    week_start = factor(week_start),
    EdgeDist_100m = EdgeDist / 100,
    Elevation_100m = Elevation / 100,
    EdgeDist_z = as.numeric(scale(EdgeDist)),
    Elevation_z = as.numeric(scale(Elevation))
  )

response_labels <- c(
  mean_Temp = "Mean temperature",
  max_Temp = "Maximum temperature",
  min_Temp = "Minimum temperature",
  IQR_Temp = "Temperature IQR",
  hours_Temp_exceed = "High-temperature exposure hours",
  hours_Temp_below20 = "Cool-exposure hours",
  median_VPD = "Median VPD",
  max_VPD = "Maximum VPD",
  IQR_VPD = "VPD IQR",
  hours_VPD_exceed = "VPD exceedance hours",
  median_RH = "Median RH",
  min_RH = "Minimum RH",
  IQR_RH = "RH IQR"
)

lmm_response_metadata <- model_grid %>%
  mutate(
    response_order = row_number(),
    Response = recode(response, !!!response_labels),
    Group = case_when(
      str_detect(response, "Temp") ~ "Temperature",
      str_detect(response, "VPD") ~ "VPD",
      str_detect(response, "RH") ~ "Relative humidity",
      TRUE ~ "Other"
    ),
    Units = case_when(
      str_detect(response, "hours") ~ "hours",
      str_detect(response, "Temp") ~ "C",
      str_detect(response, "VPD") ~ "kPa",
      str_detect(response, "RH") ~ "%",
      TRUE ~ NA_character_
    )
  )

lmm_model_specs <- tribble(
  ~Model, ~Model_key, ~raw_terms, ~standardized_terms,
  "Edge only", "edge_only",
  "EdgeDist_100m", "EdgeDist_z",
  "Elevation only", "elevation_only",
  "Elevation_100m", "Elevation_z",
  "Combined", "combined",
  "EdgeDist_100m + Elevation_100m",
  "EdgeDist_z + Elevation_z"
)

fit_edge_elevation_lmm <- function(
    response,
    Season,
    response_order,
    Response,
    Group,
    Units,
    Model,
    Model_key,
    raw_terms,
    standardized_terms
) {
  dat <- edge_elevation_model_data %>%
    filter(.data$Season == .env$Season) %>%
    mutate(
      response_z = as.numeric(scale(.data[[response]]))
    ) %>%
    dplyr::select(
      Location_ID,
      week_start,
      EdgeDist_100m,
      Elevation_100m,
      EdgeDist_z,
      Elevation_z,
      all_of(response),
      response_z
    ) %>%
    drop_na()

  if (nrow(dat) == 0) {
    stop("No complete observations for ", Season, " ", response, ".")
  }

  raw_formula <- as.formula(
    paste0(
      response,
      " ~ ",
      raw_terms,
      " + (1 | Location_ID) + (1 | week_start)"
    )
  )

  standardized_formula <- as.formula(
    paste0(
      "response_z ~ ",
      standardized_terms,
      " + (1 | Location_ID) + (1 | week_start)"
    )
  )

  model_control <- lmerControl(
    optimizer = "bobyqa",
    optCtrl = list(maxfun = 2e5)
  )

  raw_model <- lmer(
    raw_formula,
    data = dat,
    REML = FALSE,
    control = model_control
  )

  standardized_model <- lmer(
    standardized_formula,
    data = dat,
    REML = FALSE,
    control = model_control
  )

  list(
    response = response,
    Season = Season,
    response_order = response_order,
    Response = Response,
    Group = Group,
    Units = Units,
    Model = Model,
    Model_key = Model_key,
    raw_terms = raw_terms,
    standardized_terms = standardized_terms,
    raw_model = raw_model,
    standardized_model = standardized_model
  )
}

lmm_analysis_grid <- crossing(
  lmm_response_metadata,
  lmm_model_specs
)

edge_elevation_lmm_results <- pmap(
  lmm_analysis_grid,
  fit_edge_elevation_lmm
)

names(edge_elevation_lmm_results) <- paste(
  lmm_analysis_grid$Season,
  lmm_analysis_grid$response,
  lmm_analysis_grid$Model_key,
  sep = "_"
)

# =============================================================================
# 5. Save fitted model objects for downstream figure and table creation
# =============================================================================

chapter1_model_objects <- list(
  model_grid = model_grid,
  predictor_vars = predictor_vars,
  all_model_results = all_model_results,
  all_cv_results = all_cv_results,
  all_cv_summaries = all_cv_summaries,
  all_cv_predictions = all_cv_predictions,
  all_relative_influence = all_relative_influence,
  moran_results = moran_results,
  all_cv_summaries_with_moran = all_cv_summaries_with_moran,
  top_predictors = top_predictors,
  lmm_response_metadata = lmm_response_metadata,
  lmm_model_specs = lmm_model_specs,
  edge_elevation_lmm_results = edge_elevation_lmm_results
)

saveRDS(
  chapter1_model_objects,
  file.path(model_dir, "chapter1_model_objects.rds")
)

capture.output(
  sessionInfo(),
  file = file.path(model_dir, "session_info_models.txt")
)

message(
  "Model fitting complete. Run code/03_figure_creation.R ",
  "to create figures and tables."
)
