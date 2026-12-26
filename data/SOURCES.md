# Data sources and provenance

This inventory follows Table 1, the environmental-predictor methods and the
supplemental methods of *Spatial patterns and environmental predictors of
understory microclimate in a tropical forest fragment* (Clements and
Robinson, manuscript D8). It identifies the source data underlying the exact
analysis-ready inputs. Source dates and reference-year suffixes follow the
manuscript. This is a data attribution file, not a license grant.

## Primary microclimate data

Clements and Robinson. BCI microclimate observations and associated deployment,
location-predictor and weekly analytical datasets (2024–2026). Smithsonian
Research Data Repository. [10.60635/C36W61](https://doi.org/10.60635/C36W61).
The published 15-minute observation and weekly analytical CSVs supply the
local observation checkpoint and analytical reference, respectively.
Logger height (`Unit_height`) was measured at deployment; it is not a raster.

The authors' sampling scheme lookup in
`data/microclimate/attributes/location_scheme_lookup_final.csv` is also used
for the sampling-location figure.

## BCI Clearing weather-station input

`data/weather/cl.data.rds` is the exact archived daily weather-station input
used by the R scripts, rather than a new download from a potentially updated
station record. The following are the source records cited in Table 1.

| Original source | Source record | Associated weather information |
| --- | --- | --- |
| Paton, S. (2025a). BCI Clearing Manual Air Temperature. | [Smithsonian record](https://smithsonian.dataone.org/view/urn%3Auuid%3A1669ebbb-e4fb-45ca-b137-66f3659be399) | Air temperature |
| Paton, S. (2026a). BCI Clearing Electronic Air Temperature. | [10.60635/C3CG9K](https://doi.org/10.60635/C3CG9K) | Air temperature |
| Paton, S. (2026b). BCI Clearing Manual Precipitation. | [10.60635/C3091D](https://doi.org/10.60635/C3091D) | Precipitation |
| Paton, S. (2026c). BCI Clearing Electronic Precipitation. | [10.60635/C37S69](https://doi.org/10.60635/C37S69) | Precipitation |
| Paton, S. (2026d). BCI Clearing Relative Humidity. | [10.60635/C3VH0V](https://doi.org/10.60635/C3VH0V) | Relative humidity |

All five are Smithsonian Research Data Repository records. The manuscript also
lists Paton, S. (2025b), *Barro Colorado Island, Clearing Weather Data*; no
persistent URL is supplied in the manuscript for that reference.

The R workflow matches daily observations to Monday-based weeks. The
2008–2026 interval is used for weekly weather predictors and seasonal-average
weather covariates for the island-wide prediction surfaces, as implemented
in stage 01. The daily weather file is additionally used for historical
weather context in stage 03.

| Code variable | Derived predictor | Original source(s) |
| --- | --- | --- |
| `CL_ra_total` | Weekly precipitation total (mm) | Paton 2026b, 2026c |
| `CL_avg_temp_mean` | Weekly average air temperature (°C) | Paton 2025a, 2026a |
| `CL_avg_rh_median` | Weekly median relative humidity (%) | Paton 2026d |
| `CL_DSR_mean` | Weekly average days since measurable rain (days) | Paton 2026b, 2026c |

## Spatial products

The main LiDAR source cited in Table 1 is:

Dalling, J. W., and S. P. Hubbell (2009). *Barro Colorado Nature Monument –
DTM LiDAR.* Smithsonian research data. [Source record, version 1](https://smithsonian.figshare.com/articles/dataset/Barro_Colorado_Nature_Monument_-_DTM_LiDAR/25843519/1).

The supplemental methods identify the 2009 LiDAR digital terrain model,
first LiDAR returns and LiDAR-derived stream data as the underlying sources.
The exact separate identifiers for the first-return and stream products
are not specified in the manuscript; the DTM citation is retained as used
by the authors. The distributed GeoTIFFs are the final, aligned, derived
analysis grids. This repository does not distribute the source point clouds.

Forest age source:

Albrecht, L., R. F. Stallard, and E. K. V. Kalko (2017). Land use history and
population dynamics of free-standing figs in a maturing forest. *PLOS ONE*
12(5): e0177060. [10.1371/journal.pone.0177060](https://doi.org/10.1371/journal.pone.0177060).
The original forest-age layer metadata names this article and identifies
the layer as **BCI Forest Age 1927**. Figure 2 of the article
([10.1371/journal.pone.0177060.g002](https://doi.org/10.1371/journal.pone.0177060.g002))
credits R. Stallard and D. Kinner (2002) for compiling the historical
age map from the 1927 aerial photograph. The article is dedicated to the
public domain under CC0; confirm the status of the separate geospatial source
layer and its derived raster. The final raster was aligned to the elevation
grid using categorical rasterization; the code/class lookup preserves the
five ordered age classes.

### Raster inventory (files under `data/spatial/predictors/`)

| Filename | Predictor | Source |
| --- | --- | --- |
| `Elevation.tif` | Elevation (m) | Dalling and Hubbell 2009 |
| `Slope.tif` | Slope | Derived from Dalling and Hubbell 2009 |
| `TPI_1.tif` | Local-scale topographic position index (TPI_10, 10 × 10 m neighborhood) | Derived from Dalling and Hubbell 2009 |
| `TPI_50.tif` | Broad-scale topographic position index (50 × 50 m neighborhood) | Derived from Dalling and Hubbell 2009 |
| `Roughness.tif` | Topographic rugosity index | Derived from Dalling and Hubbell 2009 |
| `Eastness.tif` | Eastness, transformed from aspect | Derived from Dalling and Hubbell 2009 |
| `Northness.tif` | Northness, transformed from aspect | Derived from Dalling and Hubbell 2009 |
| `EdgeDist.tif` | Euclidean distance to island edge (m) | Derived from Dalling and Hubbell 2009 |
| `TWI.tif` | Topographic wetness index | Derived from Dalling and Hubbell 2009 |
| `StreamDist.tif` | Euclidean distance to major streams (m) | Derived from Dalling and Hubbell 2009 |
| `CanopyHeight_10.tif` | Canopy height at 10 × 10 m scale (m) | Derived from Dalling and Hubbell 2009 |
| `CanopyHeight_100.tif` | Canopy height at 100 × 100 m scale (m), represented on the 10 m analysis grid | Derived from Dalling and Hubbell 2009 |
| `CanopyHeightSD.tif` | Canopy-height standard deviation | Derived from Dalling and Hubbell 2009 |
| `Closure5m.tif` | Percent canopy closure above 5 m | Derived from Dalling and Hubbell 2009 |
| `Closure20m.tif` | Percent canopy closure above 20 m | Derived from Dalling and Hubbell 2009 |
| `Closure35m.tif` | Percent canopy closure above 35 m | Derived from Dalling and Hubbell 2009 |
| `ForestAge.tif` | Categorical forest age | Albrecht et al. 2017; historical map credit Stallard and Kinner 2002 |

`TPI_1` is the legacy filename/code column corresponding to the manuscript's
`TPI_10`; retain the original name for reproducibility. The manuscript's
`Closure5`, `Closure20` and `Closure35` abbreviations correspond to file/code
names `Closure5m`, `Closure20m` and `Closure35m`. Consult the supplemental
methods for predictor derivation and scale. The exact original terrain and
canopy grids are supplied, not recalculated using newer LiDAR.

### Study-area boundary

`data/spatial/boundary/BCIshape.shp` plus its .shx, .dbf and .prj components
are the island outline digitized by Nolan Clements for this study from an
existing map. The map used as the digitizing reference has not been identified
in the available documentation; verify any applicable terms before public
redistribution.

### Optional regional context map

Stage 03 optionally queries GADM administrative boundaries via the R package
`geodata` and OpenStreetMap via `osmdata` for the regional context map.
These are retrieved online, not packaged as local inputs. See [GADM](https://gadm.org/)
and [OpenStreetMap copyright and attribution](https://www.openstreetmap.org/copyright).
Record the downloaded versions and required map attribution if using this map
in the manuscript.

## Redistribution status

The repository is prepared for private staging with the exact weather and
spatial analysis inputs. The individual Smithsonian record licenses could not
be independently confirmed during preparation of this inventory. Smithsonian
Figshare's [general licensing guidance](https://confluence.si.edu/pages/viewpage.action?pageId=134086871)
describes CC BY 4.0 as the default but does not establish the license of any
specific record. Review each record for its actual license/rights statements.
The PLOS article itself is CC0, but that does not establish the license of the
separate source shapefile. The BCI boundary was digitized by Nolan Clements;
the underlying map reference and any applicable conditions remain unconfirmed.

Before making the repository public, record the terms for each original
source/derived product and seek confirmation from data custodians where
unclear. If a file cannot be redistributed, retain its citation, exact
checksum, local placement and versioned access instructions, but exclude its
bytes from public Git history. The code's software license must not be applied
to third-party data.
