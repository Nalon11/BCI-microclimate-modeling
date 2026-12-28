# BCI microclimate modeling

Reproducible R workflow for *Spatial patterns and environmental predictors of
understory microclimate in a tropical forest fragment* (Nolan M. Clements and
W. Douglas Robinson), Barro Colorado Island, Panama.

## Data availability

The observational and weekly datasets are permanently archived by the
Smithsonian Research Data Repository: [DOI: 10.60635/C36W61](https://doi.org/10.60635/C36W61) ([dataset record](https://smithsonian.dataone.org/view/doi%3A10.60635%2FC36W61)). The record contains full-resolution observations, deployment metadata, location predictors and the final weekly analytical dataset.
See [data/README.md](data/README.md) for local input placement and
[data/INPUT_MANIFEST.csv](data/INPUT_MANIFEST.csv) for byte sizes and SHA-256
hashes of the exact analysis-input copies. This project includes the analysis-ready
Clearing weather file, 17 aligned predictor rasters, BCI boundary and sampling-scheme
lookup. The original field observations and weekly analytical benchmark are
retrieved from the Smithsonian DOI rather than duplicated on GitHub.

See [data/SOURCES.md](data/SOURCES.md) for source credits, layer-by-layer
provenance, and source-specific usage rights. The included third-party
meteorological and spatial data products are distributed under
[CC BY 4.0](https://creativecommons.org/licenses/by/4.0/), with attribution
and descriptions of modifications provided in the source documentation.
These data licenses do not extend to the analytical code.

## Environment

The workflow was tested using R 4.5.2 on Windows. See
[docs/session_info_models_tested.txt](docs/session_info_models_tested.txt) for
the successful model-fitting session, including R and loaded package versions.
Historical data-preparation and modeling session information is also provided
in `docs/`. These records describe the tested environment; they are not
a dependency lockfile. Install the analysis packages if needed:

```r
install.packages(c("here", "tidyverse", "lubridate", "terra", "dismo", "gbm",
  "sf", "spdep", "lme4", "lmerTest", "broom.mixed", "performance",
  "viridis", "forcats", "tidytext", "ggspatial", "ggnewscale",
  "scales", "geodata", "osmdata", "renv"))
```

The optional broad-scale map downloads context data using `geodata` and
`osmdata`; network access and source attribution requirements apply. For
replication, consult the recorded R and package versions.

## Run order

Open `Chapter1_microclimate.Rproj` in RStudio. The default starts from the
canonical cleaned RDS and analysis-ready grids, not the original HOBO files
or source LiDAR point clouds. The first stage recreates weekly response
metrics and weather/spatial predictor stacks.

```r
source("code/00_preflight.R")
source("code/01_data_cleaning_and_manipulation.R")
source("code/00_check_weekly.R") # stop and investigate any difference
source("code/02_modeling.R")
source("code/03_figure_creation.R")
```

Run one stage at a time or use `run_workflow.R` for the same sequence.
Model fitting and island-wide spatial prediction are computationally expensive.

If the canonical RDS is unavailable, obtain the Smithsonian observation CSV
and create the expected schema using `code/00_import_smithsonian_csv.R`; the
import script does not overwrite any existing checkpoint. The published weekly CSV can also serve as the benchmark; see the data README.

Generated data handoff, fitted objects, tables, figures and prediction rasters
are created under `intermediate/`, `models/`, and `outputs/`. They are
ignored by Git.

## Manuscript outputs

Figure filenames follow the manuscript and supplemental material: Figures 2–10
and S1–S13. Figures 3–6 and S1–S11 are stored in
`outputs/figures/prediction_surfaces/`; Figures S12–S13 are in
`outputs/figures/aspect_analysis/`. Figure 1A (regional map) and Figure 1C
(sampling map) are exported as separate panels. Figure 1B is a field photograph,
and the three panels are assembled outside R. The regional map is generated
from online sources and depends on network access.

Tables and numerical supporting results are exported to `outputs/tables/`.
See [docs/OUTPUTS.md](docs/OUTPUTS.md) for the complete figure and table index.
The analysis-ready weather and spatial inputs are described in
[data/SOURCES.md](data/SOURCES.md).

## Workflow validation

The authors completed a replication test in a local repository clone: weekly
data passed the analytical benchmark comparison, all 16 BRTs and the
complementary edge-distance/elevation mixed-effects models fit successfully,
and figure and table generation completed. The generated figures were visually
checked against the corresponding manuscript figures.

The analysis benchmark has 1,625 logger-weeks (577 dry; 1,048 wet), 56 sampling
locations, 17 static spatial predictors, deployment height and four weekly
weather predictors. See the associated manuscript for the 16 seasonal
response models, predictor definitions, exposure thresholds and evaluation.
The figure script retains performance results for wet-season median
VPD but omits its interpretive figures and prediction map.

The scope includes the BRTs, edge/elevation mixed models, manuscript figures,
supplemental aspect analyses, and associated table and prediction exports.
See [docs/SCRIPT_SOURCES.md](docs/SCRIPT_SOURCES.md) for the script inventory.
