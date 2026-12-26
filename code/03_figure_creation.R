# Chapter 1: Figure creation
#
# This script creates the manuscript and supplemental figures and tables from
# the saved data and model objects. Run code/01_data_cleaning_and_manipulation.R and
# code/02_modeling.R first.
#
# -----------------------------------------------------------------------------
# EDITS APPLIED (draft 7). Search for "EDIT:" to find each one.
#   1. Exposure-hour naming        -> response_labels + surface_figure_metadata
#   2. Label capitalisation        -> lower_first() helper, model_labels
#   3. "Other" legend key removed  -> assign_predictor_group + both fill scales
#   4. Rug on fitted responses     -> Figure 6 block
#   5. Figure 2 historical range   -> sampling period now EXCLUDED
#   6. Metric-class palette        -> Figure 7 colour scale
#   7. Wet-season median VPD excluded from interpretive figures and maps;
#      all fitted models, performance summaries and supplemental tables retained.
#
# NOTE ON FIGURE NUMBERING: this script's internal numbers do not match the
# manuscript. Figure 4 here = manuscript Figure 7; Figure 5 = ms Figure 8;
# Figure 6 = ms Figure 9; Figure 7 = ms Figure 10. Figure 2 matches.
#
# D8 revisions: standardized exposure labels, repaired LMM summaries,
# aligned all IQR coefficients for Figure 10 only, and ordered forest ages.
# Existing output filenames and model identifiers are retained.
# -----------------------------------------------------------------------------

options(stringsAsFactors = FALSE)

suppressPackageStartupMessages({
  library(here)
  library(tidyverse)
  library(terra)
  library(sf)
  library(gbm)
  library(viridis)
  library(forcats)
  library(tidytext)
  library(corrplot)
  library(lme4)
  library(lmerTest)
  library(broom.mixed)
  library(performance)
})

intermediate_dir <- here("intermediate")
model_dir        <- here("models")
figure_dir       <- here("outputs", "figures")
table_dir        <- here("outputs", "tables")
prediction_dir   <- here("outputs", "prediction_rasters")
map_cache_dir    <- file.path(intermediate_dir, "map_cache")
surface_figure_dir <- file.path(figure_dir, "prediction_surfaces")
predictor_figure_dir <- file.path(figure_dir, "predictor_maps")

invisible(lapply(
  c(
    figure_dir,
    table_dir,
    prediction_dir,
    map_cache_dir,
    surface_figure_dir,
    predictor_figure_dir
  ),
  dir.create,
  recursive = TRUE,
  showWarnings = FALSE
))

data_bundle_file <- file.path(
  intermediate_dir,
  "chapter1_data_objects.rds"
)
model_bundle_file <- file.path(
  model_dir,
  "chapter1_model_objects.rds"
)

if (!file.exists(data_bundle_file)) {
  stop("Missing data bundle: ", data_bundle_file)
}
if (!file.exists(model_bundle_file)) {
  stop("Missing model bundle: ", model_bundle_file)
}

data_objects <- readRDS(data_bundle_file)
model_objects <- readRDS(model_bundle_file)

required_data_objects <- c(
  "microclimate_model_data",
  "cl_data_raw",
  "sampling_dates",
  "logger_location_summary",
  "pred_stack",
  "island_boundary",
  "combined_stack_dry_avg_weather",
  "combined_stack_wet_avg_weather",
  "spatial_predictor_vars",
  "weather_predictor_vars"
)
required_model_objects <- c(
  "model_grid",
  "all_model_results",
  "all_relative_influence",
  "all_cv_results",
  "all_cv_summaries_with_moran",
  "top_predictors",
  "lmm_response_metadata",
  "lmm_model_specs",
  "edge_elevation_lmm_results"
)

missing_data_objects <- setdiff(
  required_data_objects,
  names(data_objects)
)
missing_model_objects <- setdiff(
  required_model_objects,
  names(model_objects)
)

if (length(missing_data_objects) > 0) {
  stop(
    "Missing data objects: ",
    paste(missing_data_objects, collapse = ", ")
  )
}
if (length(missing_model_objects) > 0) {
  stop(
    "Missing model objects: ",
    paste(missing_model_objects, collapse = ", ")
  )
}

microclimate_model_data <- data_objects$microclimate_model_data
cl_data_raw             <- data_objects$cl_data_raw
sampling_dates          <- data_objects$sampling_dates
logger_location_summary <- data_objects$logger_location_summary
pred_stack <- terra::unwrap(
  data_objects$pred_stack
)
island_boundary <- terra::unwrap(
  data_objects$island_boundary
)
combined_stack_dry <- terra::unwrap(
  data_objects$combined_stack_dry_avg_weather
)
combined_stack_wet <- terra::unwrap(
  data_objects$combined_stack_wet_avg_weather
)

stopifnot(
  inherits(pred_stack, "SpatRaster"),
  inherits(combined_stack_dry, "SpatRaster"),
  inherits(combined_stack_wet, "SpatRaster"),
  inherits(island_boundary, "SpatVector")
)

message(
  "Spatial objects restored successfully: ",
  terra::nlyr(combined_stack_dry), " dry layers; ",
  terra::nlyr(combined_stack_wet), " wet layers."
)

spatial_predictor_vars  <- data_objects$spatial_predictor_vars
weather_predictor_vars  <- data_objects$weather_predictor_vars

model_grid             <- model_objects$model_grid
all_model_results      <- model_objects$all_model_results
all_relative_influence <- model_objects$all_relative_influence
all_cv_results         <- model_objects$all_cv_results
all_cv_summaries_with_moran <-
  model_objects$all_cv_summaries_with_moran
top_predictors         <- model_objects$top_predictors
lmm_response_metadata  <- model_objects$lmm_response_metadata
lmm_model_specs        <- model_objects$lmm_model_specs
edge_elevation_lmm_results <-
  model_objects$edge_elevation_lmm_results

expected_lmm_model_count <-
  nrow(lmm_response_metadata) * nrow(lmm_model_specs)

if (length(edge_elevation_lmm_results) != expected_lmm_model_count) {
  stop(
    "Expected ",
    expected_lmm_model_count,
    " fitted edge/elevation LMMs from 02_modeling.R, but found ",
    length(edge_elevation_lmm_results),
    ". Rerun code/02_modeling.R before this script."
  )
}

# EDIT 1: canonical display names. Internal response identifiers are unchanged.
# Use these labels for figure axes, exposure-map titles, and manuscript tables.
response_labels <- c(
  mean_Temp = "Mean temperature",
  max_Temp = "Maximum temperature",
  min_Temp = "Minimum temperature",
  IQR_Temp = "Temperature IQR",
  hours_Temp_exceed = "High-temperature exposure hours",
  hours_Temp_below20 = "Cool-temperature exposure hours",
  median_VPD = "Median VPD",
  max_VPD = "Maximum VPD",
  IQR_VPD = "VPD IQR",
  hours_VPD_exceed = "High-VPD exposure hours",
  median_RH = "Median RH",
  min_RH = "Minimum RH",
  IQR_RH = "RH IQR"
)

# Translate internal response identifiers without modifying the saved models.
# Fail clearly for an unknown identifier rather than displaying a stale label.
label_response <- function(response) {
  keys <- as.character(response)
  out <- unname(response_labels[keys])
  if (anyNA(out)) {
    stop("Unknown response identifier(s): ",
         paste(unique(keys[is.na(out)]), collapse = ", "))
  }
  out
}

# EDIT 2: label capitalisation. Pasting a capitalised season onto an already
# capitalised metric produced "Dry Mean temperature". Lower-casing the first
# character naively would break the acronym-initial labels ("VPD IQR" ->
# "vPD IQR"), so only lower-case when the first word is not an all-caps
# acronym.
lower_first <- function(x) {
  first_word <- sub("^(\\S+).*$", "\\1", x)
  is_acronym_initial <- grepl("^[A-Z]{2,}", first_word)
  ifelse(
    is_acronym_initial,
    x,
    paste0(tolower(substr(x, 1, 1)), substr(x, 2, nchar(x)))
  )
}

# EDIT 7: Exclude this response from interpretive figures only.
# Do not filter the saved model grid, coefficients or performance tables.
excluded_figure_models <- c("Wet_median_VPD")

model_order <- paste(
  model_grid$Season,
  model_grid$response,
  sep = "_"
)

model_labels <- setNames(
  paste(
    model_grid$Season,
    lower_first(label_response(model_grid$response))
  ),
  model_order
)

vegetation_predictors <- c(
  "CanopyHeight_10",
  "CanopyHeight_100",
  "CanopyHeightSD",
  "Closure5m",
  "Closure20m",
  "Closure35m",
  "ForestAge"
)

topographic_predictors <- c(
  "Elevation",
  "Slope",
  "Eastness",
  "Northness",
  "Roughness",
  "TPI_1",
  "TPI_50",
  "TWI",
  "StreamDist",
  "EdgeDist"
)

# EDIT 3: the "Other" legend key. The empty key appeared because the factor
# carried an "Other" level and both fill scales used drop = FALSE. The catch-all
# below is kept as a guard but now fails loudly: an unclassified predictor is a
# typo in one of the group vectors, not a category to plot.
predictor_group_levels <- c(
  "Temporal weather",
  "Vegetation structure",
  "Topography / landscape position",
  "Sensor height"
)

predictor_group_colors <- c(
  "Temporal weather" = "#E69F00",
  "Vegetation structure" = "#009E73",
  "Topography / landscape position" = "#0072B2",
  "Sensor height" = "#CC79A7"
)

assign_predictor_group <- function(predictor) {
  case_when(
    predictor %in% weather_predictor_vars ~ "Temporal weather",
    predictor %in% vegetation_predictors ~ "Vegetation structure",
    predictor %in% topographic_predictors ~
      "Topography / landscape position",
    predictor == "Unit_height" ~ "Sensor height",
    TRUE ~ NA_character_
  )
}

check_predictor_groups <- function(predictors) {
  unclassified <- unique(
    predictors[is.na(assign_predictor_group(predictors))]
  )
  if (length(unclassified) > 0) {
    stop(
      "Predictors not assigned to a group (check the group vectors above): ",
      paste(unclassified, collapse = ", ")
    )
  }
  invisible(TRUE)
}

check_predictor_groups(unique(all_relative_influence$predictor))

# Export model summaries generated from the fitted objects in 02_modeling.R.
# Preserve the raw summary export and create a manuscript-labeled copy.
write_csv(
  all_cv_summaries_with_moran,
  file.path(table_dir, "brt_cross_validation_summary.csv")
)
if ("response" %in% names(all_cv_summaries_with_moran)) {
  table2_labeled <- all_cv_summaries_with_moran %>%
    mutate(Response = label_response(response))
  write_csv(table2_labeled,
            file.path(table_dir, "brt_cross_validation_summary_labeled.csv"))
} else {
  warning("Table 2 labeled export skipped: no response column in CV summary.")
}

write_csv(
  all_cv_results,
  file.path(table_dir, "brt_cross_validation_by_fold.csv")
)

write_csv(
  all_relative_influence,
  file.path(table_dir, "brt_relative_influence.csv")
)

write_csv(
  top_predictors,
  file.path(table_dir, "brt_top_predictors.csv")
)

# =============================================================================
# 1. Figure 4 (= manuscript Figure 7): predictor-group relative influence
# =============================================================================

ri_grouped <- all_relative_influence %>%
  filter(!paste(Season, response, sep = "_") %in% excluded_figure_models) %>%
  mutate(
    model = paste(Season, response, sep = "_"),
    model = factor(model, levels = model_order),
    predictor_group = assign_predictor_group(predictor)
  ) %>%
  filter(!is.na(model))

ri_group_summed <- ri_grouped %>%
  group_by(
    model,
    Season,
    response,
    predictor_group
  ) %>%
  summarise(
    relative_influence = sum(
      relative_influence,
      na.rm = TRUE
    ),
    .groups = "drop"
  )

ri_all <- ri_group_summed %>%
  mutate(
    figure_panel = "All predictors",
    relative_influence_plot = relative_influence
  )

ri_spatial_only <- ri_group_summed %>%
  filter(predictor_group != "Temporal weather") %>%
  group_by(model) %>%
  mutate(
    relative_influence_plot =
      100 * relative_influence /
      sum(relative_influence, na.rm = TRUE)
  ) %>%
  ungroup() %>%
  mutate(figure_panel = "Spatial predictors only")

ri_faceted <- bind_rows(
  ri_all,
  ri_spatial_only
) %>%
  mutate(
    figure_panel = factor(
      figure_panel,
      levels = c(
        "All predictors",
        "Spatial predictors only"
      )
    ),
    # EDIT 3: "Other" removed from the level set.
    predictor_group = factor(
      predictor_group,
      levels = predictor_group_levels
    )
  ) %>%
  droplevels()

figure4_relative_influence <- ggplot(
  ri_faceted,
  aes(
    x = model,
    y = relative_influence_plot,
    fill = predictor_group
  )
) +
  geom_col(
    width = 0.8,
    color = "black",
    linewidth = 0.2
  ) +
  facet_wrap(~ figure_panel, ncol = 1) +
  scale_x_discrete(labels = model_labels) +
  # EDIT 3: limits pins the legend to the four real groups; drop = TRUE stops an
  # unused level from reappearing.
  scale_fill_manual(
    values = predictor_group_colors,
    limits = predictor_group_levels,
    drop = TRUE
  ) +
  labs(
    x = "Response variable",
    y = "Relative influence (%)",
    fill = "Predictor group"
  ) +
  theme_classic() +
  theme(
    strip.text = element_text(face = "bold", size = 12),
    axis.text.x = element_text(angle = 60, hjust = 1),
    legend.position = "right"
  )

print(figure4_relative_influence)

ggsave(
  file.path(figure_dir, "Figure4_predictor_group_influence.png"),
  figure4_relative_influence,
  width = 11,
  height = 9,
  dpi = 300
)

ggsave(
  file.path(figure_dir, "Figure4_predictor_group_influence.pdf"),
  figure4_relative_influence,
  width = 11,
  height = 9
)

# =============================================================================
# 2. Figure 5 (= manuscript Figure 8): individual spatial-predictor influence
# =============================================================================

ri_individual <- all_relative_influence %>%
  mutate(
    model = paste(Season, response, sep = "_"),
    metric_group = case_when(
      str_detect(response, "Temp") ~ "Temperature metrics",
      str_detect(response, "VPD") ~ "VPD metrics",
      str_detect(response, "RH") ~ "Relative humidity metrics",
      TRUE ~ "Other"
    ),
    predictor_group = assign_predictor_group(predictor)
  )

ri_spatial_individual <- ri_individual %>%
  filter(
    predictor_group != "Temporal weather",
    metric_group %in% c(
      "Temperature metrics",
      "VPD metrics",
      "Relative humidity metrics"
    )
  ) %>%
  group_by(model) %>%
  mutate(
    relative_influence_spatial_scaled =
      100 * relative_influence /
      sum(relative_influence, na.rm = TRUE)
  ) %>%
  ungroup()

# Retain the all-model summary for the supplemental results/archival export.
summarize_spatial_importance <- function(dat) {
  dat %>%
    group_by(
      metric_group,
      predictor,
      predictor_group
    ) %>%
    summarise(
      mean_spatial_influence = mean(
        relative_influence_spatial_scaled,
        na.rm = TRUE
      ),
      median_spatial_influence = median(
        relative_influence_spatial_scaled,
        na.rm = TRUE
      ),
      max_spatial_influence = max(
        relative_influence_spatial_scaled,
        na.rm = TRUE
      ),
      n_models = n_distinct(model),
      .groups = "drop"
    ) %>%
    arrange(metric_group, desc(mean_spatial_influence))
}

spatial_importance_by_metric <- summarize_spatial_importance(
  ri_spatial_individual
)

# Figure 8: omit the poorly predictive response BEFORE averaging and ranking.
spatial_importance_for_figure <- ri_spatial_individual %>%
  filter(!model %in% excluded_figure_models) %>%
  summarize_spatial_importance()


predictor_labels <- c(
  CanopyHeight_10 = "Canopy height (10 m)",
  CanopyHeight_100 = "Canopy height (100 m)",
  CanopyHeightSD = "Canopy-height SD",
  Closure5m = "Canopy closure (5 m)",
  Closure20m = "Canopy closure (20 m)",
  Closure35m = "Canopy closure (35 m)",
  ForestAge = "Forest age",
  Elevation = "Elevation",
  Slope = "Slope",
  Eastness = "Eastness",
  Northness = "Northness",
  Roughness = "Terrain roughness",
  TPI_1 = "Topographic position (10 m)",
  TPI_50 = "Topographic position (50 m)",
  TWI = "Topographic wetness index",
  StreamDist = "Distance to stream",
  EdgeDist = "Distance to island edge",
  Unit_height = "Sensor height"
)

plot_data <- spatial_importance_for_figure %>%
  group_by(metric_group) %>%
  slice_max(
    mean_spatial_influence,
    n = 12,
    with_ties = FALSE
  ) %>%
  ungroup() %>%
  mutate(
    predictor_label = recode(
      predictor,
      !!!predictor_labels,
      .default = predictor
    ),
    metric_group = factor(
      metric_group,
      levels = c(
        "Temperature metrics",
        "VPD metrics",
        "Relative humidity metrics"
      )
    ),
    predictor_ordered = reorder_within(
      predictor_label,
      mean_spatial_influence,
      metric_group
    )
  )

# The panels show the twelve most influential spatial predictors, not all
# eighteen - the caption should say so.
figure5_spatial_influence <- ggplot(
  plot_data,
  aes(
    x = mean_spatial_influence,
    y = predictor_ordered,
    fill = predictor_group
  )
) +
  geom_col(color = "black", linewidth = 0.2) +
  facet_wrap(
    ~ metric_group,
    scales = "free_y",
    ncol = 1
  ) +
  scale_y_reordered() +
  # EDIT 3: same treatment here. Temporal weather is filtered out upstream, so
  # limits covers only the three groups that can appear.
  scale_fill_manual(
    values = predictor_group_colors,
    limits = setdiff(predictor_group_levels, "Temporal weather"),
    drop = TRUE
  ) +
  labs(
    x = "Mean relative influence among spatial predictors (%)",
    y = NULL,
    fill = "Predictor group"
  ) +
  theme_classic() +
  theme(
    strip.text = element_text(face = "bold", size = 12),
    legend.position = "right"
  )

print(figure5_spatial_influence)

ggsave(
  file.path(figure_dir, "Figure5_spatial_predictor_influence.png"),
  figure5_spatial_influence,
  width = 8,
  height = 10,
  dpi = 300
)

ggsave(
  file.path(figure_dir, "Figure5_spatial_predictor_influence.pdf"),
  figure5_spatial_influence,
  width = 8,
  height = 10
)

write_csv(
  spatial_importance_by_metric,
  file.path(table_dir, "spatial_predictor_influence_by_metric.csv")
)

# Separate export reproduces the manuscript Figure 8 averages.
write_csv(
  spatial_importance_for_figure,
  file.path(table_dir, "spatial_predictor_influence_by_metric_figure8.csv")
)

# =============================================================================
# 3. Figure 6 (= manuscript Figure 9): selected fitted BRT relationships
# =============================================================================

selected_partial_responses <- tribble(
  ~model_name,        ~predictor,         ~panel_label,
  "Dry_max_Temp",     "EdgeDist",         "A. Edge distance (m)\nDry maximum temperature (°C)",
  "Dry_mean_Temp",    "CanopyHeight_100", "B. Canopy height (100 m scale; m)\nDry mean temperature (°C)",
  "Dry_median_VPD",   "CanopyHeight_100", "C. Canopy height (100 m scale; m)\nDry median VPD (kPa)",
  "Dry_max_VPD",      "TPI_50",           "D. Topographic position (50 m scale; m)\nDry maximum VPD (kPa)",
  "Dry_min_RH",       "TPI_50",           "E. Topographic position (50 m scale; m)\nDry minimum RH (%)",
  "Dry_IQR_RH",       "CanopyHeight_100", "F. Canopy height (100 m scale; m)\nDry RH IQR (percentage points)"
)

missing_partial_models <- setdiff(
  selected_partial_responses$model_name,
  names(all_model_results)
)
if (length(missing_partial_models) > 0) {
  stop(
    "Missing models required for fitted-response figure: ",
    paste(missing_partial_models, collapse = ", ")
  )
}

get_mode <- function(x) {
  nonmissing <- x[!is.na(x)]
  unique_values <- unique(nonmissing)
  unique_values[
    which.max(tabulate(match(nonmissing, unique_values)))
  ]
}

make_reference_row <- function(dat, predictors) {
  dat %>%
    dplyr::select(all_of(predictors)) %>%
    summarise(
      across(
        everything(),
        ~ if (is.numeric(.x)) {
          median(.x, na.rm = TRUE)
        } else {
          get_mode(.x)
        }
      )
    )
}

make_partial_response <- function(
    model_result,
    predictor,
    panel_label,
    n_points = 100
) {
  model <- model_result$final_model
  dat <- model_result$model_data
  model_predictors <- model$gbm.call$predictor.names
  
  if (!predictor %in% model_predictors) {
    stop(
      "Predictor ", predictor,
      " is not in model ",
      model_result$Season, "_", model_result$response
    )
  }
  
  reference_data <- make_reference_row(
    dat,
    model_predictors
  )
  
  if (is.numeric(dat[[predictor]])) {
    predictor_sequence <- seq(
      quantile(dat[[predictor]], 0.02, na.rm = TRUE),
      quantile(dat[[predictor]], 0.98, na.rm = TRUE),
      length.out = n_points
    )
    
    new_data <- reference_data[
      rep(1, n_points),
      ,
      drop = FALSE
    ]
    new_data[[predictor]] <- predictor_sequence
  } else {
    predictor_sequence <- unique(
      dat[[predictor]][!is.na(dat[[predictor]])]
    )
    new_data <- reference_data[
      rep(1, length(predictor_sequence)),
      ,
      drop = FALSE
    ]
    new_data[[predictor]] <- predictor_sequence
  }
  
  for (variable in names(new_data)) {
    if (is.factor(dat[[variable]])) {
      new_data[[variable]] <- factor(
        new_data[[variable]],
        levels = levels(dat[[variable]])
      )
    }
  }
  
  fitted_values <- predict(
    model,
    newdata = data.frame(new_data),
    n.trees = model$gbm.call$best.trees,
    type = "response"
  )
  
  tibble(
    predictor = predictor,
    predictor_value = new_data[[predictor]],
    fitted_value = fitted_values,
    panel_label = panel_label,
    response = model_result$response,
    Season = model_result$Season
  )
}

partial_response_data <- pmap_dfr(
  selected_partial_responses,
  function(model_name, predictor, panel_label) {
    make_partial_response(
      model_result = all_model_results[[model_name]],
      predictor = predictor,
      panel_label = panel_label
    )
  }
)

# EDIT 4: rug showing where the data actually are.
#
# Built from the 56 UNIQUE LOGGER LOCATIONS, not the 1,625 logger-weeks. These
# predictors are static per location, so using logger-weeks would weight the rug
# by sampling effort (which ranges ~10-100 weeks per location) and would
# overstate density at the ad hoc sites.
#
# Rug values are clipped to each panel's plotted range so that adding the rug
# does not change any axis limits - make_partial_response() already trims the
# fitted sequence to the 2nd-98th percentile of the logger-week distribution.

logger_predictor_values <- microclimate_model_data %>%
  distinct(Location_ID, .keep_all = TRUE) %>%
  dplyr::select(
    Location_ID,
    all_of(unique(selected_partial_responses$predictor))
  ) %>%
  pivot_longer(
    -Location_ID,
    names_to = "predictor",
    values_to = "predictor_value"
  ) %>%
  filter(!is.na(predictor_value))

message(
  "Rug built from ",
  n_distinct(logger_predictor_values$Location_ID),
  " unique logger locations."
)

panel_ranges <- partial_response_data %>%
  group_by(panel_label) %>%
  summarise(
    x_min = min(predictor_value, na.rm = TRUE),
    x_max = max(predictor_value, na.rm = TRUE),
    .groups = "drop"
  )

rug_data <- selected_partial_responses %>%
  dplyr::select(predictor, panel_label) %>%
  left_join(
    logger_predictor_values,
    by = "predictor",
    relationship = "many-to-many"
  ) %>%
  left_join(panel_ranges, by = "panel_label") %>%
  filter(
    predictor_value >= x_min,
    predictor_value <= x_max
  )

figure6_fitted_responses <- ggplot(
  partial_response_data,
  aes(
    x = predictor_value,
    y = fitted_value
  )
) +
  geom_line(linewidth = 0.6, alpha = 0.35) +
  geom_smooth(
    method = "loess",
    formula = y ~ x,
    se = FALSE,
    linewidth = 1.1,
    span = 0.45
  ) +
  geom_rug(
    data = rug_data,
    aes(x = predictor_value),
    inherit.aes = FALSE,
    sides = "b",
    length = grid::unit(0.035, "npc"),
    alpha = 0.5,
    linewidth = 0.3,
    color = "grey25"
  ) +
  facet_wrap(
    ~ panel_label,
    scales = "free",
    ncol = 2
  ) +
  labs(
    x = NULL,
    y = "Fitted response"
  ) +
  theme_classic() +
  theme(
    strip.text = element_text(face = "bold", size = 10),
    axis.text = element_text(size = 9),
    axis.title = element_text(size = 11)
  )

print(figure6_fitted_responses)

ggsave(
  file.path(figure_dir, "Figure6_fitted_BRT_relationships.png"),
  figure6_fitted_responses,
  width = 10,
  height = 8,
  dpi = 300
)

ggsave(
  file.path(figure_dir, "Figure6_fitted_BRT_relationships.pdf"),
  figure6_fitted_responses,
  width = 10,
  height = 8
)

write_csv(
  partial_response_data,
  file.path(table_dir, "fitted_BRT_relationships.csv")
)

write_csv(
  rug_data,
  file.path(table_dir, "fitted_BRT_rug_values.csv")
)

# ============================================================
# SUPPLEMENTAL ANALYSIS: TERRAIN ASPECT AND FOREST STRUCTURE
# ============================================================

library(tidyverse)
library(gbm)
library(here)

# ------------------------------------------------------------
# 1. Load saved objects and establish settings
# ------------------------------------------------------------

if (!exists("microclimate_model_data")) {
  data_objects <- readRDS(
    here("intermediate", "chapter1_data_objects.rds")
  )
  microclimate_model_data <- data_objects$microclimate_model_data
}

if (!exists("all_model_results")) {
  model_objects <- readRDS(
    here("models", "chapter1_model_objects.rds")
  )
  all_model_results <- model_objects$all_model_results
}

aspect_dir <- here("outputs", "figures", "aspect_analysis")

dir.create(
  aspect_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

season_colors <- c(
  "Dry" = "#D55E00",
  "Wet" = "#0072B2"
)

vegetation_vars <- c(
  "ForestAge",
  "CanopyHeight_10",
  "CanopyHeight_100",
  "CanopyHeightSD",
  "Closure5m",
  "Closure20m",
  "Closure35m"
)

compass_breaks <- seq(0, 360, by = 45)

compass_labels <- c(
  "N", "NE", "E", "SE", "S",
  "SW", "W", "NW", "N"
)

aspect_models <- tribble(
  ~Model,          ~Season, ~Response,
  "Dry_mean_Temp", "Dry",   "Mean temperature (°C)",
  "Wet_mean_Temp", "Wet",   "Mean temperature (°C)",
  "Dry_max_Temp",  "Dry",   "Maximum temperature (°C; dry only)",
  "Dry_min_RH",    "Dry",   "Minimum RH (percentage points)",
  "Wet_min_RH",    "Wet",   "Minimum RH (percentage points)"
)

stopifnot(
  all(aspect_models$Model %in% names(all_model_results))
)

response_order <- unique(aspect_models$Response)

aspect_theme <- theme_classic(base_size = 13) +
  theme(
    legend.position = "bottom",
    strip.background = element_rect(
      fill = "white",
      color = "black"
    ),
    strip.text = element_text(color = "black")
  )

# ------------------------------------------------------------
# 2. Prepare unique sampling location data
# ------------------------------------------------------------

aspect_sites <- microclimate_model_data %>%
  distinct(Location_ID, .keep_all = TRUE) %>%
  dplyr::select(
    Location_ID,
    Northness,
    Eastness,
    all_of(vegetation_vars)
  ) %>%
  drop_na(
    Northness,
    Eastness,
    ForestAge,
    CanopyHeight_100,
    CanopyHeight_10
  ) %>%
  mutate(
    Age = as.character(ForestAge),
    
    radius = sqrt(Northness^2 + Eastness^2),
    
    Aspect = (
      atan2(Eastness, Northness) * 180 / pi
    ) %% 360,
    
    Direction = factor(
      compass_labels[
        floor((Aspect + 22.5) / 45) %% 8 + 1
      ],
      levels = compass_labels[1:8]
    )
  ) %>%
  filter(radius > 0)

print(table(aspect_sites$Age))
print(summary(aspect_sites$radius))

message(
  "Number of unique sampling locations: ",
  n_distinct(aspect_sites$Location_ID)
)

# ------------------------------------------------------------
# 3. Summarize potential collinearity
# ------------------------------------------------------------

aspect_age_summary <- aspect_sites %>%
  group_by(Direction, Age) %>%
  summarise(
    n_locations = n(),
    median_canopy_100 = median(CanopyHeight_100),
    median_canopy_10 = median(CanopyHeight_10),
    .groups = "drop"
  )

aspect_correlations <- aspect_sites %>%
  dplyr::select(
    Northness,
    Eastness,
    CanopyHeight_10,
    CanopyHeight_100
  ) %>%
  cor(method = "spearman")

print(aspect_age_summary, n = Inf)
print(round(aspect_correlations, 3))

write_csv(
  aspect_sites,
  file.path(aspect_dir, "Aspect_sampling_locations.csv")
)

write_csv(
  aspect_age_summary,
  file.path(aspect_dir, "Aspect_forest_age_summary.csv")
)

write.csv(
  aspect_correlations,
  file.path(aspect_dir, "Aspect_canopy_correlations.csv")
)

# ------------------------------------------------------------
# 4. Figure B: Aspect and forest age
# ------------------------------------------------------------

forest_age_order <- c("Oldest", "Older", "Young", "Younger", "Youngest")

p_aspect_age <- ggplot(
  aspect_sites %>% mutate(Age = factor(Age, levels = forest_age_order)),
  aes(
    x = Eastness,
    y = Northness,
    color = CanopyHeight_100
  )
) +
  geom_hline(yintercept = 0, color = "grey80") +
  geom_vline(xintercept = 0, color = "grey80") +
  geom_point(size = 3.5) +
  facet_wrap(~ Age, ncol = 3) +
  scale_color_viridis_c(
    name = "Canopy height\n(100 m scale; m)"
  ) +
  coord_fixed(
    xlim = c(-1.05, 1.05),
    ylim = c(-1.05, 1.05)
  ) +
  labs(
    x = "Eastness",
    y = "Northness"
  ) +
  aspect_theme +
  theme(legend.position = "right")

# ------------------------------------------------------------
# 5. Figure C: Canopy height and aspect
# ------------------------------------------------------------

aspect_height <- aspect_sites %>%
  pivot_longer(
    cols = c(CanopyHeight_10, CanopyHeight_100),
    names_to = "Scale",
    values_to = "CanopyHeight"
  ) %>%
  mutate(
    Scale = recode(
      Scale,
      CanopyHeight_10 = "Canopy height (10 m)",
      CanopyHeight_100 = "Canopy height (100 m)"
    ),
    Scale = factor(
      Scale,
      levels = c(
        "Canopy height (10 m)",
        "Canopy height (100 m)"
      )
    )
  )

p_aspect_canopy <- ggplot(
  aspect_height %>% mutate(Age = factor(Age, levels = forest_age_order)),
  aes(
    x = Aspect,
    y = CanopyHeight,
    color = Age
  )
) +
  geom_point(size = 3, alpha = 0.8) +
  facet_wrap(~ Scale, ncol = 1) +
  scale_x_continuous(
    breaks = compass_breaks,
    labels = compass_labels
  ) +
  labs(
    x = "Terrain aspect",
    y = "Canopy height (m)",
    color = "Forest age"
  ) +
  aspect_theme

# ------------------------------------------------------------
# 6. Select representative forest structure profiles
# ------------------------------------------------------------

# Select actual vegetation profiles closest to the 25th
# and 75th percentiles of broad-scale canopy height
# within each forest age class.

forest_profiles <- aspect_sites %>%
  drop_na(all_of(vegetation_vars)) %>%
  group_by(Age) %>%
  filter(n() >= 4) %>%
  group_modify(~ {
    
    short_target <- quantile(
      .x$CanopyHeight_100, 0.25
    )
    
    tall_target <- quantile(
      .x$CanopyHeight_100, 0.75
    )
    
    bind_rows(
      .x %>%
        slice_min(
          abs(CanopyHeight_100 - short_target),
          n = 1,
          with_ties = FALSE
        ) %>%
        mutate(Height_profile = "Shorter canopy"),
      
      .x %>%
        slice_min(
          abs(CanopyHeight_100 - tall_target),
          n = 1,
          with_ties = FALSE
        ) %>%
        mutate(Height_profile = "Taller canopy")
    )
  }) %>%
  ungroup()

print(
  forest_profiles %>%
    dplyr::select(
      Location_ID,
      Age,
      Height_profile,
      all_of(vegetation_vars)
    ),
  width = Inf
)

write_csv(
  forest_profiles,
  file.path(aspect_dir, "Aspect_forest_profiles.csv")
)

# ------------------------------------------------------------
# 7. Construct joint aspect prediction grid
# ------------------------------------------------------------

# Preserve the circular relationship between northness
# and eastness while using the median observed vector
# magnitude.

aspect_radius <- median(aspect_sites$radius)

aspect_grid <- tibble(
  Aspect = seq(0, 360, by = 1)
) %>%
  mutate(
    theta = (Aspect %% 360) * pi / 180,
    Northness = aspect_radius * cos(theta),
    Eastness = aspect_radius * sin(theta)
  )

message("Reference aspect radius: ", aspect_radius)

# ------------------------------------------------------------
# 8. Functions for fitted-response predictions
# ------------------------------------------------------------

aspect_get_mode <- function(x) {
  x <- x[!is.na(x)]
  u <- unique(x)
  u[which.max(tabulate(match(x, u)))]
}

make_joint_aspect_response <- function(
    model_result,
    season,
    response,
    profile = NULL
) {
  
  model <- model_result$final_model
  dat <- model_result$model_data
  predictors <- model$gbm.call$predictor.names
  
  stopifnot(
    all(c("Northness", "Eastness") %in% predictors)
  )
  
  # Seasonal median and modal reference conditions
  reference_data <- dat %>%
    dplyr::select(all_of(predictors)) %>%
    summarise(
      across(
        everything(),
        ~ if (is.numeric(.x)) {
          median(.x, na.rm = TRUE)
        } else {
          aspect_get_mode(.x)
        }
      )
    )
  
  new_data <- reference_data[
    rep(1, nrow(aspect_grid)), , drop = FALSE
  ]
  
  # Jointly vary terrain aspect
  new_data$Northness <- aspect_grid$Northness
  new_data$Eastness <- aspect_grid$Eastness
  
  # Replace vegetation predictors when a forest
  # structure profile has been supplied
  if (!is.null(profile)) {
    
    for (variable in vegetation_vars) {
      
      if (variable %in% predictors) {
        
        new_data[[variable]] <- rep(
          profile[[variable]][1],
          nrow(aspect_grid)
        )
      }
    }
  }
  
  # Preserve training-data factor levels
  for (variable in names(new_data)) {
    
    if (is.factor(dat[[variable]])) {
      
      new_data[[variable]] <- factor(
        new_data[[variable]],
        levels = levels(dat[[variable]])
      )
    }
  }
  
  if (anyNA(new_data)) {
    stop("Missing or unsupported reference predictor values")
  }
  
  fitted_values <- predict(
    model,
    newdata = as.data.frame(new_data),
    n.trees = model$gbm.call$best.trees,
    type = "response"
  )
  
  output <- tibble(
    Aspect = aspect_grid$Aspect,
    Northness = aspect_grid$Northness,
    Eastness = aspect_grid$Eastness,
    Season = season,
    Response = response,
    fitted_value = fitted_values,
    centered_value = fitted_values - fitted_values[1]
  )
  
  if (!is.null(profile)) {
    
    output <- output %>%
      mutate(
        Age = profile$Age[1],
        Height_profile = profile$Height_profile[1],
        CanopyHeight_100 = profile$CanopyHeight_100[1],
        CanopyHeight_10 = profile$CanopyHeight_10[1]
      )
  }
  
  output
}

# ------------------------------------------------------------
# 9. Generate original joint fitted-response curves
# ------------------------------------------------------------

aspect_responses <- pmap_dfr(
  aspect_models,
  function(Model, Season, Response) {
    
    make_joint_aspect_response(
      model_result = all_model_results[[Model]],
      season = Season,
      response = Response
    )
  }
) %>%
  mutate(
    Response = factor(
      Response,
      levels = response_order
    ),
    Season = factor(
      Season,
      levels = c("Dry", "Wet")
    )
  )

# ------------------------------------------------------------
# 10. Figure A: Joint fitted relationships with aspect
# ------------------------------------------------------------

p_aspect_response <- ggplot(
  aspect_responses,
  aes(
    x = Aspect,
    y = centered_value,
    color = Season
  )
) +
  geom_hline(
    yintercept = 0,
    linetype = "dashed",
    color = "grey50"
  ) +
  geom_line(linewidth = 1) +
  geom_rug(
    data = aspect_sites,
    aes(x = Aspect),
    inherit.aes = FALSE,
    sides = "b",
    color = "grey40",
    alpha = 0.6
  ) +
  facet_wrap(
    ~ Response,
    scales = "free_y",
    ncol = 1
  ) +
  scale_color_manual(values = season_colors) +
  scale_x_continuous(
    breaks = compass_breaks,
    labels = compass_labels
  ) +
  labs(
    x = "Terrain aspect",
    y = "Difference relative to north-facing slopes",
    color = "Season"
  ) +
  aspect_theme

# ------------------------------------------------------------
# 11. Predict responses under alternative forest conditions
# ------------------------------------------------------------

forest_aspect_responses <- map_dfr(
  seq_len(nrow(forest_profiles)),
  function(i) {
    
    profile <- forest_profiles[i, ]
    
    pmap_dfr(
      aspect_models,
      function(Model, Season, Response) {
        
        make_joint_aspect_response(
          model_result = all_model_results[[Model]],
          season = Season,
          response = Response,
          profile = profile
        )
      }
    )
  }
) %>%
  mutate(
    Response = factor(
      Response,
      levels = response_order
    ),
    Season = factor(
      Season,
      levels = c("Dry", "Wet")
    ),
    Height_profile = factor(
      Height_profile,
      levels = c("Shorter canopy", "Taller canopy")
    ),
    Age = factor(
      Age,
      levels = forest_age_order
    )
  )

# ------------------------------------------------------------
# 12. Figure D: Sensitivity to forest structure
# ------------------------------------------------------------

p_forest_aspect <- ggplot(
  forest_aspect_responses,
  aes(
    x = Aspect,
    y = centered_value,
    color = Season,
    linetype = Height_profile
  )
) +
  geom_hline(
    yintercept = 0,
    linetype = "dashed",
    color = "grey50"
  ) +
  geom_line(linewidth = 0.9) +
  facet_grid(
    Response ~ Age,
    scales = "free_y"
  ) +
  scale_color_manual(values = season_colors) +
  scale_linetype_manual(
    values = c(
      "Shorter canopy" = "dashed",
      "Taller canopy" = "solid"
    )
  ) +
  scale_x_continuous(
    breaks = seq(0, 360, by = 90),
    labels = c("N", "E", "S", "W", "N")
  ) +
  labs(
    x = "Terrain aspect",
    y = "Difference relative to north-facing slopes",
    color = "Season",
    linetype = "Forest profile"
  ) +
  aspect_theme

# ------------------------------------------------------------
# 13. Summarize fitted directional contrasts
# ------------------------------------------------------------

aspect_response_summary <- aspect_responses %>%
  group_by(Response, Season) %>%
  summarise(
    East_difference = centered_value[Aspect == 90],
    South_difference = centered_value[Aspect == 180],
    West_difference = centered_value[Aspect == 270],
    Maximum_difference = max(centered_value),
    Minimum_difference = min(centered_value),
    Aspect_range = max(fitted_value) - min(fitted_value),
    .groups = "drop"
  )

forest_aspect_summary <- forest_aspect_responses %>%
  group_by(Response, Season, Age, Height_profile) %>%
  summarise(
    CanopyHeight_100 = first(CanopyHeight_100),
    East_difference = centered_value[Aspect == 90],
    South_difference = centered_value[Aspect == 180],
    West_difference = centered_value[Aspect == 270],
    Maximum_difference = max(centered_value),
    Minimum_difference = min(centered_value),
    Aspect_range = max(fitted_value) - min(fitted_value),
    .groups = "drop"
  )

# Summarize the range of contrasts across forest profiles

forest_sensitivity_summary <- forest_aspect_summary %>%
  group_by(Response, Season) %>%
  summarise(
    East_min = min(East_difference),
    East_max = max(East_difference),
    South_min = min(South_difference),
    South_max = max(South_difference),
    West_min = min(West_difference),
    West_max = max(West_difference),
    .groups = "drop"
  )

print(aspect_response_summary, width = Inf)
print(forest_aspect_summary, n = Inf, width = Inf)
print(forest_sensitivity_summary, width = Inf)

# ------------------------------------------------------------
# 14. Export prediction data and summaries
# ------------------------------------------------------------

write_csv(
  aspect_responses,
  file.path(aspect_dir, "Aspect_fitted_responses.csv")
)

write_csv(
  aspect_response_summary,
  file.path(aspect_dir, "Aspect_response_summary.csv")
)

write_csv(
  forest_aspect_responses,
  file.path(aspect_dir, "Aspect_forest_fitted_responses.csv")
)

write_csv(
  forest_aspect_summary,
  file.path(aspect_dir, "Aspect_forest_response_summary.csv")
)

write_csv(
  forest_sensitivity_summary,
  file.path(aspect_dir, "Aspect_forest_sensitivity_summary.csv")
)

# ------------------------------------------------------------
# 15. Display and save figures
# ------------------------------------------------------------

print(p_aspect_response)
print(p_aspect_age)
print(p_aspect_canopy)
print(p_forest_aspect)

aspect_figures <- list(
  list(
    plot = p_aspect_response,
    filename = "Figure_S12_Aspect_fitted_responses",
    width = 8,
    height = 9
  ),
  list(
    plot = p_forest_aspect,
    filename = "Figure_S13_Aspect_forest_sensitivity",
    width = 13,
    height = 10
  ),
  list(
    plot = p_aspect_age,
    filename = "Diagnostic_Aspect_forest_age",
    width = 10,
    height = 8
  ),
  list(
    plot = p_aspect_canopy,
    filename = "Diagnostic_Aspect_canopy_height",
    width = 9,
    height = 8
  )
)

walk(aspect_figures, function(f) {
  
  # Save high-resolution PNG
  ggsave(
    filename = file.path(
      aspect_dir,
      paste0(f$filename, ".png")
    ),
    plot = f$plot,
    width = f$width,
    height = f$height,
    units = "in",
    dpi = 600,
    bg = "white"
  )
  
  # Save vector PDF
  ggsave(
    filename = file.path(
      aspect_dir,
      paste0(f$filename, ".pdf")
    ),
    plot = f$plot,
    width = f$width,
    height = f$height,
    units = "in",
    bg = "white"
  )
})

message("Figures saved to: ", aspect_dir)

# ============================================================
# END SUPPLEMENTAL ASPECT ANALYSIS
# ============================================================
# =============================================================================
# 4. Prediction surfaces and map panels
# =============================================================================

predict_brt_surface <- function(model_result, dry_stack, wet_stack) {
  predictor_stack <- if (model_result$Season == "Dry") {
    dry_stack
  } else {
    wet_stack
  }
  
  required_predictors <- model_result$final_model$gbm.call$predictor.names
  missing_layers <- setdiff(
    required_predictors,
    names(predictor_stack)
  )
  
  if (length(missing_layers) > 0) {
    stop(
      "Prediction stack is missing layers for ",
      model_result$Season, "_", model_result$response,
      ": ",
      paste(missing_layers, collapse = ", ")
    )
  }
  
  prediction <- terra::predict(
    predictor_stack[[required_predictors]],
    model_result$final_model,
    n.trees = model_result$final_model$gbm.call$best.trees,
    type = "response"
  ) %>%
    terra::mask(island_boundary)
  
  names(prediction) <- paste(
    model_result$Season,
    model_result$response,
    sep = "_"
  )
  
  prediction
}

# No new publication prediction surface for the excluded model.
# The fitted model and CV results remain in the saved model bundle.
prediction_surfaces <- imap(
  all_model_results[setdiff(names(all_model_results), excluded_figure_models)],
  function(model_result, model_name) {
    prediction <- predict_brt_surface(
      model_result,
      combined_stack_dry,
      combined_stack_wet
    )
    
    terra::writeRaster(
      prediction,
      file.path(
        prediction_dir,
        paste0(model_name, ".tif")
      ),
      overwrite = TRUE
    )
    
    prediction
  }
)

add_scalebar <- function(
    raster,
    length_km = 1,
    x_frac = 0.08,
    y_frac = 0.07,
    height_frac = 0.015,
    cex = 0.8
) {
  extent <- terra::ext(raster)
  xmin <- extent[1]
  xmax <- extent[2]
  ymin <- extent[3]
  ymax <- extent[4]
  dx <- xmax - xmin
  dy <- ymax - ymin
  bar_length <- length_km * 1000
  x0 <- xmin + x_frac * dx
  y0 <- ymin + y_frac * dy
  height <- height_frac * dy
  
  rect(
    x0,
    y0,
    x0 + bar_length / 2,
    y0 + height,
    col = "black",
    border = "black"
  )
  rect(
    x0 + bar_length / 2,
    y0,
    x0 + bar_length,
    y0 + height,
    col = "white",
    border = "black"
  )
  text(x0, y0 - 0.025 * dy, "0", cex = cex)
  text(
    x0 + bar_length,
    y0 - 0.025 * dy,
    paste0(length_km, " km"),
    cex = cex
  )
}

add_north_arrow <- function(
    raster,
    x_frac = 0.90,
    y_frac = 0.82,
    length_frac = 0.08,
    cex = 1
) {
  extent <- terra::ext(raster)
  xmin <- extent[1]
  xmax <- extent[2]
  ymin <- extent[3]
  ymax <- extent[4]
  dx <- xmax - xmin
  dy <- ymax - ymin
  x0 <- xmin + x_frac * dx
  y0 <- ymin + y_frac * dy
  arrow_length <- length_frac * dy
  
  arrows(
    x0,
    y0,
    x0,
    y0 + arrow_length,
    length = 0.08,
    lwd = 2
  )
  text(
    x0,
    y0 + arrow_length + 0.035 * dy,
    "N",
    cex = cex,
    font = 2
  )
}

plot_micro_map <- function(
    raster,
    title,
    legend_title,
    scale_km = 1,
    colors = viridis::viridis(100),
    breaks = NULL
) {
  plot_args <- list(
    x = raster,
    main = title,
    axes = FALSE,
    col = colors,
    plg = list(
      title = legend_title,
      cex = 0.9
    )
  )
  if (!is.null(breaks)) {
    plot_args$breaks <- breaks
  }
  do.call(plot, plot_args)
  add_scalebar(raster, length_km = scale_km)
  add_north_arrow(raster)
}

save_micro_map <- function(
    raster,
    title,
    legend_title,
    output_stub,
    output_dir,
    scale_km = 1,
    colors = viridis::viridis(100),
    breaks = NULL,
    width = 7.5,
    height = 5.5,
    dpi = 300
) {
  draw_map <- function() {
    par(mar = c(2.2, 2.2, 3.2, 5.2))
    plot_micro_map(
      raster = raster,
      title = title,
      legend_title = legend_title,
      scale_km = scale_km,
      colors = colors,
      breaks = breaks
    )
  }
  
  png(
    file.path(output_dir, paste0(output_stub, ".png")),
    width = width,
    height = height,
    units = "in",
    res = dpi
  )
  draw_map()
  dev.off()
  
  pdf(
    file.path(output_dir, paste0(output_stub, ".pdf")),
    width = width,
    height = height,
    useDingbats = FALSE
  )
  draw_map()
  dev.off()
}

required_surface_names <- c(
  "Dry_max_Temp",
  "Wet_min_Temp",
  "Dry_median_VPD",
  "Dry_IQR_RH",
  "Dry_mean_Temp",
  "Dry_IQR_Temp",
  "Dry_hours_Temp_exceed",
  "Wet_mean_Temp",
  "Wet_hours_Temp_below20",
  "Dry_max_VPD",
  "Dry_IQR_VPD",
  "Dry_hours_VPD_exceed",
  "Dry_median_RH",
  "Dry_min_RH",
  "Wet_min_RH"
)

missing_surfaces <- setdiff(
  required_surface_names,
  names(prediction_surfaces)
)
if (length(missing_surfaces) > 0) {
  stop(
    "Missing prediction surfaces: ",
    paste(missing_surfaces, collapse = ", ")
  )
}

# EDIT 1 (continued): the three exposure-hour map titles now use the canonical
# names. output_stub values are deliberately UNCHANGED - they are filenames, not
# reader-facing text, and renaming them would orphan anything that consumes the
# existing files. Rename them if you prefer; nothing in this script depends on
# the old names.
surface_figure_metadata <- tribble(
  ~surface_name, ~title, ~legend_title, ~output_stub,
  "Dry_max_Temp", "Dry-season maximum temperature", "Temperature (°C)", "Surface_01_dry_max_temperature",
  "Wet_min_Temp", "Wet-season minimum temperature", "Temperature (°C)", "Surface_02_wet_min_temperature",
  "Dry_median_VPD", "Dry-season median VPD", "VPD (kPa)", "Surface_03_dry_median_VPD",
  "Dry_IQR_RH", "Dry-season relative humidity IQR", "RH IQR (percentage points)", "Surface_04_dry_RH_IQR",
  "Dry_mean_Temp", "Dry-season mean temperature", "Temperature (°C)", "Surface_05_dry_mean_temperature",
  "Dry_IQR_Temp", "Dry-season temperature IQR", "Temperature IQR (°C)", "Surface_06_dry_temperature_IQR",
  "Dry_hours_Temp_exceed", "Dry-season high-temperature exposure hours", "Hours per week", "Surface_07_dry_high_temperature_hours",
  "Wet_mean_Temp", "Wet-season mean temperature", "Temperature (°C)", "Surface_08_wet_mean_temperature",
  "Wet_hours_Temp_below20", "Wet-season cool-temperature exposure hours", "Hours per week", "Surface_09_wet_cool_exposure_hours",
  "Dry_max_VPD", "Dry-season maximum VPD", "VPD (kPa)", "Surface_10_dry_max_VPD",
  "Dry_IQR_VPD", "Dry-season VPD IQR", "VPD IQR (kPa)", "Surface_11_dry_VPD_IQR",
  "Dry_hours_VPD_exceed", "Dry-season high-VPD exposure hours", "Hours per week", "Surface_12_dry_VPD_exceedance_hours",
  "Dry_median_RH", "Dry-season median relative humidity", "Relative humidity (%)", "Surface_14_dry_median_RH",
  "Dry_min_RH", "Dry-season minimum relative humidity", "Relative humidity (%)", "Surface_15_dry_min_RH",
  "Wet_min_RH", "Wet-season minimum relative humidity", "Relative humidity (%)", "Surface_16_wet_min_RH"
) %>%
  mutate(
    title = if_else(
      grepl("^(Dry|Wet)_hours_", surface_name),
      paste0(sub("_.*$", "", surface_name), "-season ",
             lower_first(label_response(sub("^(Dry|Wet)_", "", surface_name)))),
      title
    )
  )

# Warn if excluded outputs from a previous run remain on disk.
# Do not delete files automatically; move them out of the publication outputs.
excluded_surface_files <- c(
  file.path(prediction_dir, "Wet_median_VPD.tif"),
  file.path(surface_figure_dir, "Surface_13_wet_median_VPD.png"),
  file.path(surface_figure_dir, "Surface_13_wet_median_VPD.pdf")
)
stale_surface_files <- excluded_surface_files[file.exists(excluded_surface_files)]
if (length(stale_surface_files) > 0) {
  warning(
    "Previously generated wet-season median VPD outputs remain on disk; ",
    "remove or archive before publication: ",
    paste(stale_surface_files, collapse = "; ")
  )
}

pwalk(
  surface_figure_metadata,
  function(
    surface_name,
    title,
    legend_title,
    output_stub
  ) {
    save_micro_map(
      raster = prediction_surfaces[[surface_name]],
      title = title,
      legend_title = legend_title,
      output_stub = output_stub,
      output_dir = surface_figure_dir
    )
  }
)

# Context maps requested to help distinguish canopy-height patterns from
# ridge/valley effects. Elevation is already mapped in Figure 1C.
required_context_layers <- c("TPI_50", "CanopyHeight_100")
missing_context_layers <- setdiff(
  required_context_layers,
  names(pred_stack)
)
if (length(missing_context_layers) > 0) {
  stop(
    "Prediction stack is missing context-map layers: ",
    paste(missing_context_layers, collapse = ", ")
  )
}

tpi_limit <- terra::global(
  abs(pred_stack$TPI_50),
  fun = "max",
  na.rm = TRUE
)[1, 1]
tpi_breaks <- seq(
  -tpi_limit,
  tpi_limit,
  length.out = 101
)

save_micro_map(
  raster = pred_stack$TPI_50,
  title = "Broad-scale topographic position",
  legend_title = "TPI (m)",
  output_stub = "Predictor_topographic_position_TPI50",
  output_dir = predictor_figure_dir,
  colors = hcl.colors(100, "Blue-Red 3"),
  breaks = tpi_breaks
)

save_micro_map(
  raster = pred_stack$CanopyHeight_100,
  title = "Stand-scale canopy height",
  legend_title = "Canopy height (m)",
  output_stub = "Predictor_canopy_height_100m",
  output_dir = predictor_figure_dir
)




# =============================================================================
# 5. Figure 2: Sampled weather conditions in historical context
# =============================================================================

cl_qaqc <- cl_data_raw %>%
  mutate(
    year = year(date),
    month = month(date),
    season = case_when(
      month %in% 1:4 ~ "Dry",
      month %in% 5:12 ~ "Wet",
      TRUE ~ NA_character_
    ),
    ra_clean = if_else(
      !is.na(ra) & ra < 0,
      NA_real_,
      ra
    ),
    max_rh_clean = if_else(
      !is.na(max_rh) & (max_rh < 0 | max_rh > 100),
      NA_real_,
      max_rh
    ),
    min_rh_clean = if_else(
      !is.na(min_rh) & (min_rh < 0 | min_rh > 100),
      NA_real_,
      min_rh
    ),
    avg_rh_clean = if_else(
      !is.na(avg_rh) & (avg_rh < 0 | avg_rh > 100),
      NA_real_,
      avg_rh
    ),
    max_temp_clean = if_else(
      !is.na(max_temp) & (max_temp < 18 | max_temp > 38),
      NA_real_,
      max_temp
    ),
    min_temp_clean = if_else(
      !is.na(min_temp) & (min_temp < 18 | min_temp > 38),
      NA_real_,
      min_temp
    ),
    avg_temp_clean = if_else(
      !is.na(avg_temp) & (avg_temp < 18 | avg_temp > 38),
      NA_real_,
      avg_temp
    )
  )

sample_start <- sampling_dates$first_sample
sample_end <- sampling_dates$last_sample

calc_vpd <- function(temp_c, rh_percent) {
  saturation_vp <- 0.6108 * exp(
    (17.27 * temp_c) / (temp_c + 237.3)
  )
  actual_vp <- saturation_vp * (rh_percent / 100)
  saturation_vp - actual_vp
}

cl_clean <- cl_qaqc %>%
  transmute(
    date,
    year = year(date),
    month = month(date),
    season = case_when(
      month %in% 1:4 ~ "Dry season",
      month %in% 5:12 ~ "Wet season",
      TRUE ~ NA_character_
    ),
    sampled_microclimate_period =
      date >= sample_start & date <= sample_end,
    max_temp = max_temp_clean,
    mean_temp = avg_temp_clean,
    log_rainfall = log1p(ra_clean),
    mean_vpd = calc_vpd(avg_temp_clean, avg_rh_clean),
    mean_rh = avg_rh_clean
  )

# EDIT 5: the historical record now EXCLUDES the sampling period.
#
# Previously cl_figure_sampled was a subset of cl_figure_historical, so the two
# densities were nested and the comparison was partly self-referential - the
# sampling period was being compared against a record containing itself.
# Excluding it makes the figure say what the caption implies.
#
# The labels below are generated from the data so the legend and the caption
# cannot drift out of step with the actual date range.

cl_long <- cl_clean %>%
  filter(!is.na(season)) %>%
  pivot_longer(
    cols = c(
      max_temp,
      mean_temp,
      log_rainfall,
      mean_vpd,
      mean_rh
    ),
    names_to = "metric",
    values_to = "value"
  ) %>%
  filter(!is.na(value))

historical_years <- cl_long %>%
  filter(!sampled_microclimate_period) %>%
  pull(year) %>%
  range()

historical_label <- "Historical record (excluding sampling period)"

sampling_label <- sprintf(
  "Microclimate sampling period (%s – %s)",
  format(sample_start, "%b %Y"),
  format(sample_end, "%b %Y")
)

message("Figure 2 historical range: ", historical_label)
message("Figure 2 sampling range:   ", sampling_label)

cl_figure_historical <- cl_long %>%
  filter(!sampled_microclimate_period) %>%
  mutate(period = historical_label)

cl_figure_sampled <- cl_long %>%
  filter(sampled_microclimate_period) %>%
  mutate(period = sampling_label)

cl_figure_overlap <- bind_rows(
  cl_figure_historical,
  cl_figure_sampled
) %>%
  mutate(
    metric = recode(
      metric,
      max_temp = "Maximum temperature (°C)",
      mean_temp = "Mean temperature (°C)",
      log_rainfall = "Log rainfall [log(mm + 1)]",
      mean_vpd = "Daily VPD (kPa)",
      mean_rh = "Mean relative humidity (%)"
    ),
    metric = factor(
      metric,
      levels = c(
        "Maximum temperature (°C)",
        "Mean temperature (°C)",
        "Log rainfall [log(mm + 1)]",
        "Daily VPD (kPa)",
        "Mean relative humidity (%)"
      )
    ),
    season = factor(
      season,
      levels = c("Dry season", "Wet season")
    ),
    period = factor(
      period,
      levels = c(historical_label, sampling_label)
    )
  )

weather_period_fills <- setNames(
  c("#999999", "#0072B2"),
  c(historical_label, sampling_label)
)
weather_period_colors <- setNames(
  c("#666666", "#0072B2"),
  c(historical_label, sampling_label)
)

figure2_weather_context <- ggplot() +
  geom_density(
    data = filter(
      cl_figure_overlap,
      period == historical_label
    ),
    aes(
      x = value,
      y = after_stat(scaled),
      fill = period,
      color = period
    ),
    alpha = 0.35,
    linewidth = 0.8,
    na.rm = TRUE
  ) +
  geom_density(
    data = filter(
      cl_figure_overlap,
      period == sampling_label
    ),
    aes(
      x = value,
      y = after_stat(scaled),
      fill = period,
      color = period
    ),
    alpha = 0.45,
    linewidth = 0.9,
    na.rm = TRUE
  ) +
  facet_grid(season ~ metric, scales = "free_x") +
  scale_fill_manual(values = weather_period_fills) +
  scale_color_manual(values = weather_period_colors) +
  labs(
    x = "Daily regional weather value",
    y = "Scaled density",
    fill = NULL,
    color = NULL
  ) +
  theme_classic() +
  theme(
    strip.background = element_blank(),
    strip.text = element_text(face = "bold", size = 10),
    legend.position = "bottom",
    axis.text.x = element_text(angle = 45, hjust = 1)
  )

print(figure2_weather_context)

ggsave(
  file.path(figure_dir, "Figure2_weather_context.png"),
  figure2_weather_context,
  width = 13,
  height = 6,
  dpi = 300
)

ggsave(
  file.path(figure_dir, "Figure2_weather_context.pdf"),
  figure2_weather_context,
  width = 13,
  height = 6
)

# =============================================================================
# 6. Manuscript climate-summary table
# =============================================================================

# REVIEW: seasonal precipitation totals need a separate completeness audit.
# Existing aggregation is retained to avoid silently changing manuscript values.
cl_qaqc_trimmed <- cl_qaqc %>%
  filter(
    year > min(year, na.rm = TRUE),
    year < max(year, na.rm = TRUE)
  )

seasonal_weather_by_year <- cl_qaqc_trimmed %>%
  group_by(year, season) %>%
  summarise(
    mean_temp_C = mean(avg_temp_clean, na.rm = TRUE),
    mean_max_temp_C = mean(max_temp_clean, na.rm = TRUE),
    mean_min_temp_C = mean(min_temp_clean, na.rm = TRUE),
    total_precip_mm = sum(ra_clean, na.rm = TRUE),
    mean_daily_precip_mm = mean(ra_clean, na.rm = TRUE),
    rain_days = sum(ra_clean > 0, na.rm = TRUE),
    n_temp_days = sum(!is.na(avg_temp_clean)),
    n_precip_days = sum(!is.na(ra_clean)),
    .groups = "drop"
  ) %>%
  filter(n_temp_days > 0 | n_precip_days > 0)

seasonal_climate_summary <- seasonal_weather_by_year %>%
  group_by(season) %>%
  summarise(
    avg_temp_mean_C = mean(mean_temp_C, na.rm = TRUE),
    avg_temp_min_C = min(mean_temp_C, na.rm = TRUE),
    avg_temp_max_C = max(mean_temp_C, na.rm = TRUE),
    max_temp_mean_C = mean(mean_max_temp_C, na.rm = TRUE),
    max_temp_min_C = min(mean_max_temp_C, na.rm = TRUE),
    max_temp_max_C = max(mean_max_temp_C, na.rm = TRUE),
    precip_mean_mm = mean(total_precip_mm, na.rm = TRUE),
    precip_min_mm = min(total_precip_mm, na.rm = TRUE),
    precip_max_mm = max(total_precip_mm, na.rm = TRUE),
    rain_days_mean = mean(rain_days, na.rm = TRUE),
    rain_days_min = min(rain_days, na.rm = TRUE),
    rain_days_max = max(rain_days, na.rm = TRUE),
    n_years_temp = sum(!is.na(mean_temp_C)),
    n_years_precip = sum(!is.na(total_precip_mm)),
    .groups = "drop"
  )

seasonal_climate_summary_rounded <- seasonal_climate_summary %>%
  mutate(
    temperature_range = paste0(
      round(avg_temp_min_C, 1),
      "–",
      round(avg_temp_max_C, 1),
      " °C"
    ),
    precipitation_summary = paste0(
      round(precip_mean_mm),
      " mm on average (",
      round(precip_min_mm),
      "–",
      round(precip_max_mm),
      " mm)"
    ),
    rain_days_summary = paste0(
      round(rain_days_mean),
      " days on average (",
      rain_days_min,
      "–",
      rain_days_max,
      " days)"
    )
  ) %>%
  dplyr::select(
    season,
    n_years_temp,
    n_years_precip,
    temperature_range,
    precipitation_summary,
    rain_days_summary
  )

write_csv(
  seasonal_weather_by_year,
  file.path(table_dir, "seasonal_weather_by_year.csv")
)

write_csv(
  seasonal_climate_summary,
  file.path(table_dir, "seasonal_climate_summary.csv")
)

write_csv(
  seasonal_climate_summary_rounded,
  file.path(table_dir, "seasonal_climate_summary_rounded.csv")
)

# =============================================================================
# 7. Edge/elevation LMM results, supplemental tables, and Figure 7
#    (= manuscript Figure 10)
# =============================================================================
#
# The fitted raw and standardized models are created in 02_modeling.R and
# carried into this script in edge_elevation_lmm_results. All coefficient
# extraction, model comparison, table construction, and plotting occur here.

lmm_predictor_labels <- c(
  EdgeDist_100m = "Distance from edge",
  Elevation_100m = "Elevation",
  EdgeDist_z = "Distance from edge",
  Elevation_z = "Elevation"
)

summarize_one_edge_elevation_lmm <- function(model_result) {
  raw_model <- model_result$raw_model
  standardized_model <- model_result$standardized_model
  
  raw_coefficients <- broom.mixed::tidy(
    raw_model,
    effects = "fixed",
    conf.int = TRUE
  ) %>%
    filter(term != "(Intercept)") %>%
    transmute(
      Predictor = recode(term, !!!lmm_predictor_labels),
      predictor_variable = term,
      estimate_per_100m = estimate,
      conf_low = conf.low,
      conf_high = conf.high,
      std_error = std.error,
      statistic,
      p_value = p.value
    )
  
  standardized_coefficients <- broom.mixed::tidy(
    standardized_model,
    effects = "fixed",
    conf.int = TRUE
  ) %>%
    filter(term != "(Intercept)") %>%
    transmute(
      Predictor = recode(term, !!!lmm_predictor_labels),
      standardized_beta = estimate,
      standardized_conf_low = conf.low,
      standardized_conf_high = conf.high,
      standardized_p_value = p.value
    )
  
  raw_model_frame <- model.frame(raw_model)
  r2_values <- performance::r2_nakagawa(raw_model)
  
  coefficients <- raw_coefficients %>%
    left_join(
      standardized_coefficients,
      by = "Predictor"
    ) %>%
    mutate(
      response_order = model_result$response_order,
      Response = label_response(model_result$response),
      Group = model_result$Group,
      Season = model_result$Season,
      Units = model_result$Units,
      response_variable = model_result$response,
      Model = model_result$Model,
      Model_key = model_result$Model_key,
      n_observations = nrow(raw_model_frame),
      n_locations = n_distinct(raw_model_frame$Location_ID),
      n_weeks = n_distinct(raw_model_frame$week_start),
      singular_fit = isSingular(raw_model),
      converged = is.null(
        raw_model@optinfo$conv$lme4$messages
      )
    ) %>%
    relocate(
      response_order,
      Response,
      Group,
      Season,
      Units,
      response_variable,
      Model,
      Model_key,
      Predictor,
      predictor_variable
    )
  
  fit_statistics <- tibble(
    response_order = model_result$response_order,
    Response = label_response(model_result$response),
    Group = model_result$Group,
    Season = model_result$Season,
    response_variable = model_result$response,
    Model = model_result$Model,
    Model_key = model_result$Model_key,
    AIC = AIC(raw_model),
    log_likelihood = as.numeric(logLik(raw_model)),
    n_parameters = attr(logLik(raw_model), "df"),
    marginal_R2 = as.numeric(r2_values$R2_marginal),
    conditional_R2 = as.numeric(r2_values$R2_conditional),
    n_observations = nrow(raw_model_frame),
    n_locations = n_distinct(raw_model_frame$Location_ID),
    n_weeks = n_distinct(raw_model_frame$week_start),
    singular_fit = isSingular(raw_model),
    converged = is.null(
      raw_model@optinfo$conv$lme4$messages
    )
  )
  
  list(
    coefficients = coefficients,
    fit_statistics = fit_statistics
  )
}

edge_elevation_lmm_summaries <- map(
  edge_elevation_lmm_results,
  summarize_one_edge_elevation_lmm
)

all_lmm_coefficients <- map_dfr(
  edge_elevation_lmm_summaries,
  "coefficients"
) %>%
  arrange(response_order, Model_key, Predictor)

all_lmm_fit_statistics <- map_dfr(
  edge_elevation_lmm_summaries,
  "fit_statistics"
) %>%
  group_by(response_order) %>%
  mutate(
    delta_AIC = AIC - min(AIC),
    AIC_weight = exp(-0.5 * delta_AIC) /
      sum(exp(-0.5 * delta_AIC))
  ) %>%
  ungroup() %>%
  arrange(response_order, Model_key)

edge_elevation_correlation <- microclimate_model_data %>%
  distinct(Location_ID, EdgeDist, Elevation) %>%
  drop_na(EdgeDist, Elevation) %>%
  summarize(
    n_locations = n(),
    pearson_r = cor(
      EdgeDist,
      Elevation,
      method = "pearson"
    ),
    spearman_rho = cor(
      EdgeDist,
      Elevation,
      method = "spearman"
    )
  )

# Table S2: edge-only coefficients.
supp_table_s2_edge_only <- all_lmm_coefficients %>%
  filter(Model_key == "edge_only")

# Table S3: elevation-only coefficients.
supp_table_s3_elevation_only <- all_lmm_coefficients %>%
  filter(Model_key == "elevation_only")

# Table S4: both coefficients from the combined models.
supp_table_s4_combined <- all_lmm_coefficients %>%
  filter(Model_key == "combined")

best_lmm_model <- all_lmm_fit_statistics %>%
  group_by(response_order) %>%
  slice_min(AIC, n = 1, with_ties = FALSE) %>%
  ungroup() %>%
  transmute(
    response_order,
    best_AIC_model = Model
  )

# Table S5: model support and variance explained.
supp_table_s5_model_comparison <- all_lmm_fit_statistics %>%
  dplyr::select(
    response_order,
    Response,
    Group,
    Season,
    Model_key,
    AIC,
    delta_AIC,
    AIC_weight,
    marginal_R2,
    conditional_R2
  ) %>%
  pivot_wider(
    names_from = Model_key,
    values_from = c(
      AIC,
      delta_AIC,
      AIC_weight,
      marginal_R2,
      conditional_R2
    ),
    names_sep = "_"
  ) %>%
  left_join(best_lmm_model, by = "response_order") %>%
  relocate(best_AIC_model, .after = Season) %>%
  arrange(response_order)

write_csv(
  edge_elevation_correlation,
  file.path(table_dir, "edge_elevation_correlation.csv")
)

write_csv(
  all_lmm_coefficients,
  file.path(table_dir, "lmm_all_model_coefficients.csv")
)

write_csv(
  all_lmm_fit_statistics,
  file.path(table_dir, "lmm_all_model_fit_statistics.csv")
)

write_csv(
  supp_table_s2_edge_only,
  file.path(table_dir, "table_S2_edge_only.csv")
)

write_csv(
  supp_table_s3_elevation_only,
  file.path(table_dir, "table_S3_elevation_only.csv")
)

write_csv(
  supp_table_s4_combined,
  file.path(table_dir, "table_S4_combined.csv")
)

write_csv(
  supp_table_s5_model_comparison,
  file.path(table_dir, "table_S5_model_comparison.csv")
)

# Align coefficients FOR FIGURE 10 ONLY. Positive values indicate cooler
# temperatures, more cool-temperature exposure hours, fewer high-temperature
# and high-VPD exposure hours, lower VPD, higher median/minimum RH, or lower
# variability (all IQR responses). Raw coefficients and CIs in Tables S2-S5
# remain unchanged. Reorder the CI endpoints after sign reversal.
edge_elevation_plot_data <- bind_rows(
  all_lmm_coefficients %>%
    filter(
      Model_key == "edge_only",
      Predictor == "Distance from edge"
    ) %>%
    mutate(Panel = "Edge-only model"),
  all_lmm_coefficients %>%
    filter(
      Model_key == "elevation_only",
      Predictor == "Elevation"
    ) %>%
    mutate(Panel = "Elevation-only model"),
  all_lmm_coefficients %>%
    filter(
      Model_key == "combined",
      Predictor == "Distance from edge"
    ) %>%
    mutate(Panel = "Combined model: edge term")
) %>%
  filter(!paste(Season, response_variable, sep = "_") %in% excluded_figure_models) %>%
  mutate(
    alignment_multiplier = case_when(
      response_variable == "hours_Temp_below20" ~ 1,
      str_detect(response_variable, "^IQR_") ~ -1,
      Group == "Relative humidity" ~ 1,
      TRUE ~ -1
    ),
    aligned_beta = standardized_beta *
      alignment_multiplier,
    aligned_low_unordered = standardized_conf_low *
      alignment_multiplier,
    aligned_high_unordered = standardized_conf_high *
      alignment_multiplier,
    aligned_low = pmin(
      aligned_low_unordered,
      aligned_high_unordered
    ),
    aligned_high = pmax(
      aligned_low_unordered,
      aligned_high_unordered
    ),
    # EDIT 2: sentence-case display labels, matching Figure 4.
    display_response = paste(
      Season,
      lower_first(label_response(response_variable))
    ),
    Panel = factor(
      Panel,
      levels = c(
        "Edge-only model",
        "Elevation-only model",
        "Combined model: edge term"
      )
    )
  )

edge_elevation_response_order <- edge_elevation_plot_data %>%
  filter(Panel == "Edge-only model") %>%
  arrange(aligned_beta) %>%
  pull(display_response)

edge_elevation_plot_data <- edge_elevation_plot_data %>%
  mutate(
    display_response = factor(
      display_response,
      levels = edge_elevation_response_order
    )
  )

# EDIT 6: metric-class palette.
#
# The previous colours were ggplot2's default three hues (#F8766D / #00BA38 /
# #619CFF). Under deuteranopia the Temperature green and the Relative humidity
# red separate by only dE 4.8 - below the dE 6 floor - so roughly 1 in 12 male
# readers could not reliably tell those two series apart. All three also fell
# below 3:1 contrast against a white page.
#
# These are Okabe-Ito steps: worst adjacent CVD pair dE 11.0, all checks pass.
# Hues are also semantically apt (warm vermillion for temperature, blue for
# humidity). This matches the predictor-group palette already used in Figures 4
# and 5, which needed no change.
metric_class_colors <- c(
  "Temperature" = "#D55E00",
  "VPD" = "#009E73",
  "Relative humidity" = "#0072B2"
)

figure7_edge_elevation_comparison <- ggplot(
  edge_elevation_plot_data,
  aes(
    x = aligned_beta,
    y = display_response,
    xmin = aligned_low,
    xmax = aligned_high,
    color = Group
  )
) +
  geom_vline(
    xintercept = 0,
    linetype = "dashed",
    linewidth = 0.45
  ) +
  geom_errorbarh(
    height = 0.16,
    linewidth = 0.55
  ) +
  geom_point(size = 2.1) +
  facet_grid(. ~ Panel) +
  scale_color_manual(values = metric_class_colors) +
  labs(
    x = "Aligned standardized effect",
    y = NULL,
    color = "Response group"
  ) +
  theme_classic(base_size = 10) +
  theme(
    legend.position = "top",
    strip.background = element_blank(),
    strip.text = element_text(face = "bold", size = 10),
    axis.text.y = element_text(size = 8),
    panel.spacing = grid::unit(1, "lines")
  )

print(edge_elevation_correlation)
print(all_lmm_coefficients)
print(all_lmm_fit_statistics)
print(figure7_edge_elevation_comparison)

ggsave(
  file.path(
    figure_dir,
    "Figure7_edge_elevation_comparison.png"
  ),
  figure7_edge_elevation_comparison,
  width = 12.5,
  height = 7.1,
  units = "in",
  dpi = 400
)

ggsave(
  file.path(
    figure_dir,
    "Figure7_edge_elevation_comparison.pdf"
  ),
  figure7_edge_elevation_comparison,
  width = 12.5,
  height = 7.1,
  units = "in"
)

# =============================================================================
# 8. Figure 1C: Logger sampling locations and meteorological station
# =============================================================================

library(here)
library(dplyr)
library(readr)
library(terra)
library(sf)
library(ggplot2)
library(viridis)
library(scales)
library(ggspatial)
library(ggnewscale)

# ------------------------------------------------------------
# 8.1. Source files and output directories
# ------------------------------------------------------------

figure_dir <- here("outputs", "figures")

dir.create(
  figure_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

data_bundle_file <- here(
  "intermediate",
  "chapter1_data_objects.rds"
)

scheme_file <- here(
  "data",
  "microclimate",
  "attributes",
  "location_scheme_lookup_final.csv"
)

if (!file.exists(data_bundle_file)) {
  stop("Missing data bundle: ", data_bundle_file)
}

if (!file.exists(scheme_file)) {
  stop("Missing sampling-scheme lookup: ", scheme_file)
}

# Load saved spatial objects
data_objects <- readRDS(data_bundle_file)

pred_stack <- terra::unwrap(
  data_objects$pred_stack
)

# Load sampling scheme and effort data
location_scheme_lookup <- read_csv(
  scheme_file,
  show_col_types = FALSE
)

# ------------------------------------------------------------
# 8.2. Prepare logger locations and sampling effort
# ------------------------------------------------------------

required_columns <- c(
  "Lat_r",
  "Lon_r",
  "sample_scheme",
  "n_logger_weeks"
)

missing_columns <- setdiff(
  required_columns,
  names(location_scheme_lookup)
)

if (length(missing_columns) > 0) {
  stop(
    "Missing columns in sampling-scheme lookup: ",
    paste(missing_columns, collapse = ", ")
  )
}

loc_summary <- location_scheme_lookup %>%
  transmute(
    Lat_r = as.numeric(Lat_r),
    Lon_r = as.numeric(Lon_r),
    Lat_join = round(Lat_r, 5),
    Lon_join = round(Lon_r, 5),
    sample_scheme = trimws(sample_scheme),
    logger_weeks_total = as.numeric(n_logger_weeks)
  ) %>%
  distinct()

# Standardize sampling-scheme labels
loc_summary <- loc_summary %>%
  mutate(
    sample_scheme = case_when(
      tolower(sample_scheme) == "ad hoc" ~
        "Ad hoc",
      tolower(sample_scheme) == "stratified random" ~
        "Stratified random",
      tolower(sample_scheme) == "stratified ra." ~
        "Stratified random",
      tolower(sample_scheme) == "transect" ~
        "Transect",
      TRUE ~ sample_scheme
    )
  )

# Check for duplicate locations
duplicate_locations <- loc_summary %>%
  count(Lat_join, Lon_join) %>%
  filter(n > 1)

if (nrow(duplicate_locations) > 0) {
  stop("Duplicate coordinates in sampling-scheme lookup.")
}

# Define sampling-scheme order
loc_summary <- loc_summary %>%
  mutate(
    sample_scheme = factor(
      sample_scheme,
      levels = c(
        "Ad hoc",
        "Stratified random",
        "Transect"
      )
    )
  )

if (anyNA(loc_summary$sample_scheme)) {
  stop("One or more sampling locations lack a valid scheme.")
}

if (any(!is.finite(loc_summary$logger_weeks_total)) ||
    any(loc_summary$logger_weeks_total <= 0)) {
  stop("Invalid logger-week counts in sampling-scheme lookup.")
}

if (any(!is.finite(loc_summary$Lat_r)) ||
    any(!is.finite(loc_summary$Lon_r))) {
  stop("Missing or invalid logger coordinates.")
}

# Validate sampling effort against manuscript
message(
  "Number of logger locations: ",
  nrow(loc_summary)
)

message(
  "Total logger-weeks: ",
  sum(loc_summary$logger_weeks_total)
)

if (nrow(loc_summary) != 56) {
  warning("Expected 56 logger locations. Check lookup file.")
}

# Summarize sampling effort by scheme
sampling_scheme_summary <- loc_summary %>%
  group_by(sample_scheme) %>%
  summarise(
    n_locations = n(),
    total_logger_weeks = sum(logger_weeks_total),
    median_logger_weeks = median(logger_weeks_total),
    .groups = "drop"
  )

print(sampling_scheme_summary)

# ------------------------------------------------------------
# 8.3. Prepare elevation raster and spatial points
# ------------------------------------------------------------

r <- pred_stack$Elevation

# Convert logger locations to sf
loc_sf <- loc_summary %>%
  st_as_sf(
    coords = c("Lon_r", "Lat_r"),
    crs = 4326,
    remove = FALSE
  ) %>%
  st_transform(crs = terra::crs(r))

# Convert elevation raster to data frame
elev_df <- as.data.frame(
  r,
  xy = TRUE,
  na.rm = TRUE
)

names(elev_df)[3] <- "Elevation"

# ------------------------------------------------------------
# 8.4. BCI Clearing meteorological station
# ------------------------------------------------------------

met_station <- tibble(
  station = "BCI Clearing",
  Longitude = -79.8382333,
  Latitude = 9.1631139
)

met_station_sf <- met_station %>%
  st_as_sf(
    coords = c("Longitude", "Latitude"),
    crs = 4326,
    remove = FALSE
  ) %>%
  st_transform(crs = terra::crs(r))

# Create a five-pointed star polygon
# Assumes the projected coordinate system uses meters

stopifnot(!sf::st_is_longlat(met_station_sf))

station_xy <- sf::st_coordinates(met_station_sf)

star_radius <- 75
inner_radius <- star_radius * 0.4

star_angles <- pi / 2 + (0:9) * pi / 5

star_radii <- rep(
  c(star_radius, inner_radius),
  5
)

star_coords <- cbind(
  station_xy[1, 1] + star_radii * cos(star_angles),
  station_xy[1, 2] + star_radii * sin(star_angles)
)

# Close the polygon
star_coords <- rbind(
  star_coords,
  star_coords[1, ]
)

met_star_sf <- st_sf(
  station = "BCI Clearing",
  geometry = st_sfc(
    st_polygon(list(star_coords)),
    crs = st_crs(met_station_sf)
  )
)

# Custom five-pointed star for the legend
draw_key_star <- function(data, params, size) {
  
  angles <- pi / 2 + (0:9) * pi / 5
  radii <- rep(c(0.43, 0.17), 5)
  
  grid::polygonGrob(
    x = grid::unit(
      0.5 + radii * cos(angles), "npc"
    ),
    y = grid::unit(
      0.5 + radii * sin(angles), "npc"
    ),
    gp = grid::gpar(
      fill = "black",
      col = NA
    )
  )
}

# ------------------------------------------------------------
# 8.5. Define sampling-scheme symbols
# ------------------------------------------------------------

shape_vals <- c(
  "Ad hoc" = 21,
  "Stratified random" = 24,
  "Transect" = 22
)

# ------------------------------------------------------------
# 8.6. Create Figure 1C
# ------------------------------------------------------------

p_bci_sampling <- ggplot() +
  
  # Elevation background
  geom_raster(
    data = elev_df,
    aes(x = x, y = y, fill = Elevation)
  ) +
  
  scale_fill_viridis_c(
    option = "D",
    name = "Elevation (m)",
    guide = guide_colorbar(
      barheight = grid::unit(35, "mm"),
      barwidth = grid::unit(4, "mm"),
      title.position = "top",
      order = 2
    )
  ) +
  
  # Separate fill scale for sampling effort
  ggnewscale::new_scale_fill() +
  
  # Logger locations
  geom_sf(
    data = loc_sf,
    aes(
      shape = sample_scheme,
      fill = logger_weeks_total
    ),
    color = "black",
    size = 3.2,
    stroke = 0.6,
    key_glyph = ggplot2::draw_key_point
  ) +
  
  scale_fill_viridis_c(
    option = "plasma",
    trans = "sqrt",
    name = "Logger-weeks",
    breaks = scales::pretty_breaks(n = 5),
    guide = guide_colorbar(
      barheight = grid::unit(35, "mm"),
      barwidth = grid::unit(4, "mm"),
      title.position = "top",
      order = 1
    )
  ) +
  
  # Sampling-scheme legend
  scale_shape_manual(
    values = shape_vals,
    breaks = names(shape_vals),
    name = "Sampling scheme",
    guide = guide_legend(
      order = 3,
      override.aes = list(
        fill = "white",
        color = "black",
        size = 3.5,
        stroke = 0.6
      )
    )
  ) +
  
  # Meteorological station: five-pointed star
  geom_sf(
    data = met_star_sf,
    aes(color = station),
    fill = "black",
    linewidth = 0.3,
    inherit.aes = FALSE,
    show.legend = c(
      colour = TRUE,
      fill = FALSE,
      shape = FALSE
    ),
    key_glyph = draw_key_star
  ) +
  
  # Meteorological station legend
  scale_color_manual(
    name = "Meteorological station",
    values = c("BCI Clearing" = "white"),
    guide = guide_legend(order = 4)
  ) +
  
  # Scale bar
  annotation_scale(
    location = "bl",
    width_hint = 0.25,
    text_cex = 0.7
  ) +
  
  # North arrow
  annotation_north_arrow(
    location = "tl",
    which_north = "true",
    style = north_arrow_fancy_orienteering,
    height = grid::unit(0.7, "cm"),
    width = grid::unit(0.7, "cm")
  ) +
  
  labs(
    x = NULL,
    y = NULL
  ) +
  
  theme_classic(base_size = 11) +
  
  theme(
    axis.text = element_text(size = 8),
    axis.title = element_blank(),
    legend.position = "right",
    legend.title = element_text(
      face = "bold",
      size = 9
    ),
    legend.text = element_text(size = 8),
    panel.border = element_rect(
      fill = NA,
      color = "black",
      linewidth = 0.4
    )
  )

print(p_bci_sampling)


# ------------------------------------------------------------
# 8.7. Save Figure 1C
# ------------------------------------------------------------

ggsave(
  filename = file.path(
    figure_dir,
    "Figure1C_logger_sampling_map.png"
  ),
  plot = p_bci_sampling,
  width = 9,
  height = 8,
  dpi = 300,
  bg = "white"
)

ggsave(
  filename = file.path(
    figure_dir,
    "Figure1C_logger_sampling_map.pdf"
  ),
  plot = p_bci_sampling,
  width = 9,
  height = 8,
  bg = "white"
)

# Legacy logger map retained for archival use; disabled by default.
CREATE_LEGACY_LOGGER_MAP <- FALSE
if (CREATE_LEGACY_LOGGER_MAP) {
  logger_points <- terra::vect(
    logger_location_summary,
    geom = c("Lon_r", "Lat_r"),
    crs = "EPSG:4326"
  ) %>%
    terra::project(terra::crs(pred_stack))
  
  logger_values <- terra::values(logger_points)$days_total
  logger_palette <- viridis(100)
  
  if (diff(range(logger_values, na.rm = TRUE)) == 0) {
    logger_color_index <- rep(50L, length(logger_values))
  } else {
    logger_color_index <- 1L + floor(
      (logger_values - min(logger_values, na.rm = TRUE)) /
        diff(range(logger_values, na.rm = TRUE)) * 99
    )
  }
  logger_color_index[!is.finite(logger_color_index)] <- 1L
  
  png(
    file.path(figure_dir, "Logger_location_sampling_map.png"),
    width = 1800,
    height = 1600,
    res = 300
  )
  plot(
    pred_stack$Elevation,
    main = "Logger sampling locations"
  )
  points(
    logger_points,
    pch = 21,
    bg = logger_palette[logger_color_index],
    cex = 1.2
  )
  logger_legend_values <- pretty(logger_values, n = 5)
  legend(
    "bottom",
    legend = round(logger_legend_values),
    fill = logger_palette[
      round(seq(1, 100, length.out = length(logger_legend_values)))
    ],
    title = "Days sampled",
    horiz = TRUE,
    bty = "n"
  )
  dev.off()
}
# =============================================================================
# 9. Broad-scale study-area map
# =============================================================================

CREATE_ONLINE_CONTEXT_MAP <- TRUE

if (CREATE_ONLINE_CONTEXT_MAP) {
  optional_map_packages <- c(
    "geodata",
    "osmdata",
    "ggspatial"
  )
  
  missing_map_packages <- optional_map_packages[
    !vapply(
      optional_map_packages,
      requireNamespace,
      logical(1),
      quietly = TRUE
    )
  ]
  
  if (length(missing_map_packages) > 0) {
    warning(
      "Skipping the online context map because packages are missing: ",
      paste(missing_map_packages, collapse = ", ")
    )
  } else {
    tryCatch({
      panama <- geodata::gadm(
        country = "PAN",
        level = 0,
        path = map_cache_dir
      ) %>%
        st_as_sf()
      
      costa_rica <- geodata::gadm(
        country = "CRI",
        level = 0,
        path = map_cache_dir
      ) %>%
        st_as_sf()
      
      colombia <- geodata::gadm(
        country = "COL",
        level = 0,
        path = map_cache_dir
      ) %>%
        st_as_sf()
      
      region_sf <- bind_rows(
        costa_rica %>% mutate(country = "Costa Rica"),
        panama %>% mutate(country = "Panama"),
        colombia %>% mutate(country = "Colombia")
      )
      
      bci_point <- tibble(
        site = "BCI",
        lon = -79.8465,
        lat = 9.1519
      ) %>%
        st_as_sf(
          coords = c("lon", "lat"),
          crs = 4326
        )
      
      canal_bbox <- c(
        xmin = -80.15,
        ymin = 8.75,
        xmax = -79.45,
        ymax = 9.45
      )
      
      gatun_osm <- osmdata::opq(bbox = canal_bbox) %>%
        osmdata::add_osm_feature(
          key = "name",
          value = c("Lago Gatún", "Gatun Lake")
        ) %>%
        osmdata::osmdata_sf()
      
      gatun_lake <- bind_rows(
        gatun_osm$osm_multipolygons,
        gatun_osm$osm_polygons
      ) %>%
        st_make_valid()
      
      canal_osm <- osmdata::opq(bbox = canal_bbox) %>%
        osmdata::add_osm_feature(
          key = "name",
          value = c("Panama Canal", "Canal de Panamá")
        ) %>%
        osmdata::osmdata_sf()
      
      panama_canal_lines <- canal_osm$osm_lines %>%
        st_make_valid()
      
      context_map <- ggplot() +
        annotate(
          "rect",
          xmin = -Inf,
          xmax = Inf,
          ymin = -Inf,
          ymax = Inf,
          fill = "#DCEEF7"
        ) +
        geom_sf(
          data = region_sf,
          fill = "grey85",
          color = "grey55",
          linewidth = 0.25
        ) +
        geom_sf(
          data = panama,
          fill = "grey72",
          color = "black",
          linewidth = 0.35
        ) +
        geom_sf(
          data = gatun_lake,
          fill = "#5DADE2",
          color = "#21618C",
          linewidth = 0.2,
          inherit.aes = FALSE
        ) +
        geom_sf(
          data = panama_canal_lines,
          color = "#08519C",
          linewidth = 0.55,
          inherit.aes = FALSE
        ) +
        geom_sf(
          data = bci_point,
          shape = 21,
          fill = "#D55E00",
          color = "black",
          size = 3.2,
          stroke = 0.7
        ) +
        coord_sf(
          xlim = c(-83.7, -76.7),
          ylim = c(6.4, 10.8),
          expand = FALSE
        ) +
        ggspatial::annotation_scale(
          location = "bl",
          width_hint = 0.25,
          text_cex = 0.7,
          line_width = 0.6
        ) +
        ggspatial::annotation_north_arrow(
          location = "tl",
          which_north = "true",
          style = ggspatial::north_arrow_fancy_orienteering,
          height = grid::unit(0.75, "cm"),
          width = grid::unit(0.75, "cm"),
          pad_x = grid::unit(0.15, "cm"),
          pad_y = grid::unit(0.15, "cm")
        ) +
        labs(x = NULL, y = NULL) +
        theme_classic(base_size = 10) +
        theme(
          axis.title = element_blank(),
          axis.text = element_text(size = 8),
          axis.ticks = element_line(linewidth = 0.25),
          panel.background = element_rect(
            fill = "#DCEEF7",
            color = NA
          ),
          plot.background = element_rect(
            fill = "white",
            color = NA
          ),
          panel.border = element_rect(
            fill = NA,
            color = "black",
            linewidth = 0.45
          )
        )
      
      print(context_map)
      
      ggsave(
        file.path(figure_dir, "Figure1_panama_context_map.png"),
        context_map,
        width = 5.5,
        height = 3.6,
        dpi = 300
      )
    }, error = function(error) {
      warning(
        "The online context map was not created: ",
        conditionMessage(error)
      )
    })
  }
}

# =============================================================================
# 10. Spatial-predictor correlation diagnostic
# =============================================================================

numeric_spatial_predictors <- spatial_predictor_vars[
  vapply(
    microclimate_model_data[spatial_predictor_vars],
    is.numeric,
    logical(1)
  )
]

correlation_data <- microclimate_model_data %>%
  distinct(Location_ID, .keep_all = TRUE) %>%
  dplyr::select(Unit_height, all_of(numeric_spatial_predictors)) %>%
  drop_na()

correlation_matrix <- cor(
  correlation_data,
  method = "spearman"
)

png(
  file.path(figure_dir, "Predictor_correlation_matrix.png"),
  width = 2400,
  height = 2200,
  res = 300
)
corrplot(
  correlation_matrix,
  method = "color",
  type = "upper",
  tl.col = "black",
  tl.srt = 45,
  addCoef.col = "black",
  title = "Spearman correlation matrix",
  mar = c(0, 0, 1, 0)
)
dev.off()

write_csv(
  as.data.frame(correlation_matrix) %>%
    rownames_to_column("predictor"),
  file.path(table_dir, "predictor_correlation_matrix.csv")
)

capture.output(
  sessionInfo(),
  file = file.path(intermediate_dir, "session_info_figures.txt")
)

message("Figure and table creation complete.")
