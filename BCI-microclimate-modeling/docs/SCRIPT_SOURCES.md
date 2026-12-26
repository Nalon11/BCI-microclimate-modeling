# Script inventory

The three scientific scripts are the versions provided directly by the author
on December 26, 2026. They were copied byte-for-byte without changes to
scientific computations or model settings.

| Script | Role | SHA-256 |
| --- | --- | --- |
| `code/01_data_cleaning_and_manipulation.R` | Prepare weekly data and packed spatial objects | `a7b476a934a87626882d2ba96791f7f4583c4f7ce5ea7d86d49c0c717ef8942b` |
| `code/02_modeling.R` | Fit 16 seasonal BRTs, spatial CV, and mixed-effects models | `f4d3b2bb5d273d30a27e8ffe2a5f78ce2259e4914cca48d022f55656fb34398d` |
| `code/03_figure_creation.R` | Generate manuscript and supplemental figures, tables and prediction rasters | `4d61b42b8dc2458ecafbe427c37058a1c61559569fe6ee69ae220e4c0ce42e6a` |

The setup, import and comparison helpers and run_workflow.R are supplemental
workflow utilities. The original raw exports and older fitted model cache are
not distributed here. No historical model cache is used in the staging run.
Historical environment files are retained for reference only.
