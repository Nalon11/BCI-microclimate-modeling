# Script inventory

The workflow accompanies *Spatial patterns and environmental predictors of
understory microclimate in a tropical forest fragment* by Nolan M. Clements
and W. Douglas Robinson.

| Script | Role | SHA-256 |
| --- | --- | --- |
| `code/01_data_cleaning_and_manipulation.R` | Prepare logger-week responses, predictor data and seasonal spatial stacks | `8ac06489be69433831e0e9a1c1aa95c4d2947f3931b1a65f4b68b3e6f5c79410` |
| `code/02_modeling.R` | Fit and evaluate 16 seasonal BRTs and complementary edge/elevation mixed models | `df3b756c7bf6aa40a831a3c90e5dbf5ff22e3e43ad1f6514716c3be6610635b0` |
| `code/03_figure_creation.R` | Create manuscript and supplemental figures, tables and prediction rasters | `3cc0d73cb51af323ed86a247361bdba79f905f465048afe2e7fae033a536964c` |

The setup, import and weekly comparison scripts and `run_workflow.R`
are workflow utilities. The analysis starts from the published 15-minute
observations ([DOI: 10.60635/C36W61](https://doi.org/10.60635/C36W61)), the exact
weather input and aligned spatial predictor grids. Original device exports,
source LiDAR point clouds and historical fitted model caches are not required.
The model-fitting environment for the successful replication test is recorded in
[session_info_models_tested.txt](session_info_models_tested.txt). Historical R
session information is also provided for reference.
