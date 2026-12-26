# Manuscript outputs

Figure filename stems follow the manuscript and supplemental material.
Files are generated under `outputs/figures/`. Except for the online
regional context panel (PNG only), plots are exported as PNG and PDF.
Figure 1B is a field photograph. The final Figure 1 is a composite assembled
from its panels outside R.

| Manuscript figure | Output stem (relative to outputs/figures/) | Description |
| --- | --- | --- |
| Figure 1A | `Figure1A_panama_context_map` | Regional context map (online sources) |
| Figure 1C | `Figure1C_logger_sampling_map` | Logger sampling design and BCI Clearing station |
| Figure 2 | `Figure2_weather_context` | Daily weather during sampling and historical period |
| Figure 3 | `prediction_surfaces/Figure3_dry_max_temperature` | Dry-season maximum temperature |
| Figure 4 | `prediction_surfaces/Figure4_wet_min_temperature` | Wet-season minimum temperature |
| Figure 5 | `prediction_surfaces/Figure5_dry_median_VPD` | Dry-season median VPD |
| Figure 6 | `prediction_surfaces/Figure6_dry_RH_IQR` | Dry-season relative humidity IQR |
| Figure 7 | `Figure7_predictor_group_influence` | Predictor-group relative influence |
| Figure 8 | `Figure8_spatial_predictor_influence` | Top 12 spatial predictors by response group |
| Figure 9 | `Figure9_fitted_BRT_relationships` | Selected fitted BRT response functions |
| Figure 10 | `Figure10_edge_elevation_comparison` | Standardized edge-distance/elevation coefficients |
| Figure S1 | `prediction_surfaces/FigureS1_dry_mean_temperature` | Dry-season mean temperature |
| Figure S2 | `prediction_surfaces/FigureS2_wet_mean_temperature` | Wet-season mean temperature |
| Figure S3 | `prediction_surfaces/FigureS3_dry_temperature_IQR` | Dry-season temperature IQR |
| Figure S4 | `prediction_surfaces/FigureS4_dry_high_temperature_hours` | Dry-season high-temperature exposure hours |
| Figure S5 | `prediction_surfaces/FigureS5_wet_cool_exposure_hours` | Wet-season cool-temperature exposure hours |
| Figure S6 | `prediction_surfaces/FigureS6_dry_median_RH` | Dry-season median relative humidity |
| Figure S7 | `prediction_surfaces/FigureS7_dry_max_VPD` | Dry-season maximum VPD |
| Figure S8 | `prediction_surfaces/FigureS8_dry_VPD_IQR` | Dry-season VPD IQR |
| Figure S9 | `prediction_surfaces/FigureS9_dry_VPD_exposure_hours` | Dry-season high-VPD exposure hours |
| Figure S10 | `prediction_surfaces/FigureS10_wet_min_RH` | Wet-season minimum relative humidity |
| Figure S11 | `prediction_surfaces/FigureS11_dry_min_RH` | Dry-season minimum relative humidity |
| Figure S12 | `aspect_analysis/FigureS12_aspect_fitted_responses` | Joint aspect response functions |
| Figure S13 | `aspect_analysis/FigureS13_aspect_forest_sensitivity` | Aspect sensitivity across forest structure profiles |


## Tables and numerical outputs

- Table 1 lists the input predictors and sources; see [data/SOURCES.md](../data/SOURCES.md).
- Table 2 source data: `outputs/tables/brt_cross_validation_summary_labeled.csv`.
  Fold-level performance, raw summaries and relative influence are exported separately.
- Table S1: `outputs/tables/table_S1_sampling_effort.csv`.
- Tables S2–S5: `outputs/tables/table_S2_edge_only.csv`,
  `table_S3_elevation_only.csv`, `table_S4_combined.csv`, and
  `table_S5_model_comparison.csv`.
- Supporting climate summaries, fitted-response values, relative-influence
  estimates, and aspect contrasts are exported for numerical verification.
- The 15 mapped responses also have GeoTIFF prediction rasters under
  `outputs/prediction_rasters/`, using their model identifiers as filenames.
