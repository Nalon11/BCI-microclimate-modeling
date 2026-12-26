# BCI microclimate modeling

**Repository draft — end-to-end validation and third-party data redistribution review pending.**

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
provenance, and redistribution status. Confirm third-party redistribution terms
before making the repository public. The code license does not license the data.

## Environment

Original recorded R version: 4.5.2 (Windows). Historical session-information
files are in `docs/`. They are not a lockfile for the final figure workflow.
Install the packages in the original workflow:

```r
install.packages(c("here", "tidyverse", "lubridate", "terra", "dismo", "gbm",
  "sf", "spdep", "lme4", "lmerTest", "broom.mixed", "performance",
  "viridis", "forcats", "tidytext", "ggspatial", "ggnewscale",
  "scales", "geodata", "osmdata", "renv"))
```

The optional broad-scale map downloads context data using geodata and osmdata;
network access and source/attribution requirements apply. Use the original
session info to reconcile package versions, then create a tested renv.lock on
the analysis computer; do not claim the historical version list is an exact
final dependency lock.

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

Run one stage at a time for the first validation run. `run_workflow.R` provides
the same sequence. Model fitting is computationally expensive.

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

## Scientific validation and citation

The analysis benchmark has 1,625 logger-weeks (577 dry; 1,048 wet), 56 sampling
locations, 17 static spatial predictors, deployment height and four weekly
weather predictors. See the associated manuscript for the 16 seasonal
response models, predictor definitions, exposure thresholds and evaluation.
The figure script retains performance results for wet-season median
VPD but omits its interpretive figures and prediction map.

The scope includes the BRTs, edge/elevation mixed models, manuscript figures,
supplemental aspect analyses, and associated table and prediction exports.
See [docs/SCRIPT_SOURCES.md](docs/SCRIPT_SOURCES.md) for the script inventory.
