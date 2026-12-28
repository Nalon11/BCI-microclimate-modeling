# Data sources and provenance

This inventory follows Table 1, the environmental-predictor methods and the
supplemental methods of *Spatial patterns and environmental predictors of
understory microclimate in a tropical forest fragment* (Clements and
Robinson). It identifies the source data underlying the analysis-ready inputs.
Reference-year suffixes for the weather records follow the manuscript. Source
licenses apply to the specified datasets and do not extend to the analytical
code.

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

**Source license:** [Creative Commons Attribution 4.0 International (CC BY 4.0)](https://creativecommons.org/licenses/by/4.0/) for each of the five records below, as stated in its Data Set Usage Rights section (verified 26 December 2026).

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

All five are Smithsonian Research Data Repository records created by Steven
Paton, Smithsonian Tropical Research Institute (STRI). The manuscript also
cites Paton, S. (2025b), *Barro Colorado Island, Clearing Weather Data* as a
general weather-data reference; no persistent URL is supplied for it.

The bundled `cl.data.rds` is the study's combined daily weather-station
input (modified data, rather than the original downloads). Stage 01 converts
dates, screens negative numeric values, derives days since measurable rain,
and aggregates the daily series into Monday-based weeks. The 2008–2026
interval supplies weekly weather predictors and seasonal-average weather
covariates for island-wide prediction surfaces; stage 03 also uses the daily
data for historical weather context. Credit: Steven Paton and STRI; original
records linked above. Their CC BY 4.0 license permits sharing and adaptation
with appropriate attribution, a license link, and identification of modifications.

| Code variable | Derived predictor | Original source(s) |
| --- | --- | --- |
| `CL_ra_total` | Weekly precipitation total (mm) | Paton 2026b, 2026c |
| `CL_avg_temp_mean` | Weekly average air temperature (°C) | Paton 2025a, 2026a |
| `CL_avg_rh_median` | Weekly median relative humidity (%) | Paton 2026d |
| `CL_DSR_mean` | Weekly average days since measurable rain (days) | Paton 2026b, 2026c |

## Spatial products

### 2009 LiDAR digital terrain model (DTM)

Dalling, J. W., and S. P. Hubbell (2024). *Barro Colorado Nature Monument –
DTM LiDAR* [dataset, version 1]. Smithsonian Tropical Research Institute.
[10.25573/data.25843519.v1](https://doi.org/10.25573/data.25843519.v1).
The LiDAR acquisition took place in 2009 (the year used in the manuscript
citation); the archived dataset was published in 2024.

**Source license:** [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/),
as recorded in the [DataCite registration for version 1](https://commons.datacite.org/doi.org/10.25573/data.25843519.v1)
(verified 26 December 2026). The dataset is a 1 m digital terrain model
derived from airborne LiDAR collected by Blom.

**Requested acknowledgment:** We acknowledge STRI, National Science Foundation
grant DEB0939907, J. Dalling, S. Hubbell, and S. DeWalt for funding acquisition
of the LiDAR data, as specified in the dataset documentation.

Elevation, slope, topographic position indices (TPI_10 and TPI_50), roughness,
eastness, northness, topographic wetness index, and distance to major streams
are derived from the 2009 DTM. The stream network is a DTM-derived layer,
according to the authors. The resulting grids are resampled/aligned to the
10 m analysis grid. CC BY 4.0 permits redistribution of these derivatives
provided the source is credited, the license is linked and modifications
are identified.

### Forest structure derived from the 2009 LiDAR acquisition

Canopy height was obtained by subtracting the DTM from the first-return
LiDAR raster. Canopy height was summarized at 10 and 100 m resolutions, and
canopy height standard deviation was computed over a 10 m neighborhood.
Canopy closure above 5, 20 and 35 m was calculated from the proportions
of LiDAR returns above these thresholds. The final GeoTIFFs contain the
derived analysis grids rather than the original LiDAR point clouds or
first-return product. They use the same 2009 acquisition cited above.

**Source license:** [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/)
for the DTM, first-return raster and return-level LiDAR inputs, as confirmed
for this study. The derived canopy height, canopy height variability and
canopy closure grids are distributed with attribution to the original data
providers and acknowledgment of the LiDAR acquisition funding listed above.

### Forest age

Albrecht, L., R. F. Stallard, and E. K. V. Kalko (2017). Land use history and
population dynamics of free-standing figs in a maturing forest. *PLOS ONE*
12(5): e0177060. [10.1371/journal.pone.0177060](https://doi.org/10.1371/journal.pone.0177060).
The original forest-age layer metadata names this article and identifies
the layer as **BCI Forest Age 1927**. Figure 2 of the article
([10.1371/journal.pone.0177060.g002](https://doi.org/10.1371/journal.pone.0177060.g002))
credits R. Stallard and D. Kinner (2002) for compiling the historical
age map from the 1927 aerial photograph. The article and its published figure
are dedicated to the public domain under
[CC0](https://creativecommons.org/publicdomain/zero/1.0/). The source
forest-age geospatial layer is licensed under
[CC BY 4.0](https://creativecommons.org/licenses/by/4.0/), as confirmed
for this study. The final raster was aligned to the elevation grid using
categorical rasterization; the code/class lookup preserves the
five ordered age classes.

### Raster inventory (files under `data/spatial/predictors/`)

| Filename | Predictor | Source |
| --- | --- | --- |
| `Elevation.tif` | Elevation (m) | 2009 DTM, Dalling and Hubbell (2024), CC BY 4.0 |
| `Slope.tif` | Slope | 2009 DTM, Dalling and Hubbell (2024), CC BY 4.0 |
| `TPI_1.tif` | Local-scale topographic position index (TPI_10, 10 × 10 m neighborhood) | 2009 DTM, Dalling and Hubbell (2024), CC BY 4.0 |
| `TPI_50.tif` | Broad-scale topographic position index (50 × 50 m neighborhood) | 2009 DTM, Dalling and Hubbell (2024), CC BY 4.0 |
| `Roughness.tif` | Topographic rugosity index | 2009 DTM, Dalling and Hubbell (2024), CC BY 4.0 |
| `Eastness.tif` | Eastness, transformed from aspect | 2009 DTM, Dalling and Hubbell (2024), CC BY 4.0 |
| `Northness.tif` | Northness, transformed from aspect | 2009 DTM, Dalling and Hubbell (2024), CC BY 4.0 |
| `EdgeDist.tif` | Euclidean distance to island edge (m) | Study-area island boundary digitized from a CC BY 4.0 source map (see below) |
| `TWI.tif` | Topographic wetness index | 2009 DTM, Dalling and Hubbell (2024), CC BY 4.0 |
| `StreamDist.tif` | Euclidean distance to major streams (m) | DTM-derived stream layer; 2009 DTM, Dalling and Hubbell (2024), CC BY 4.0 |
| `CanopyHeight_10.tif` | Canopy height at 10 × 10 m scale (m) | 2009 LiDAR acquisition: DTM and first-return/return-level data, CC BY 4.0 (see forest structure section) |
| `CanopyHeight_100.tif` | Canopy height at 100 × 100 m scale (m), represented on the 10 m analysis grid | 2009 LiDAR acquisition: DTM and first-return/return-level data, CC BY 4.0 (see forest structure section) |
| `CanopyHeightSD.tif` | Canopy-height standard deviation | 2009 LiDAR acquisition: DTM and first-return/return-level data, CC BY 4.0 (see forest structure section) |
| `Closure5m.tif` | Percent canopy closure above 5 m | 2009 LiDAR acquisition: DTM and first-return/return-level data, CC BY 4.0 (see forest structure section) |
| `Closure20m.tif` | Percent canopy closure above 20 m | 2009 LiDAR acquisition: DTM and first-return/return-level data, CC BY 4.0 (see forest structure section) |
| `Closure35m.tif` | Percent canopy closure above 35 m | 2009 LiDAR acquisition: DTM and first-return/return-level data, CC BY 4.0 (see forest structure section) |
| `ForestAge.tif` | Categorical forest age | Albrecht et al. 2017; historical map credit Stallard and Kinner 2002; source geospatial layer CC BY 4.0 |

`TPI_1` is the legacy filename/code column corresponding to the manuscript's
`TPI_10`; retain the original name for reproducibility. The manuscript's
`Closure5`, `Closure20` and `Closure35` abbreviations correspond to file/code
names `Closure5m`, `Closure20m` and `Closure35m`. Consult the supplemental
methods for predictor derivation and scale. The exact original terrain and
canopy grids are supplied, not recalculated using newer LiDAR.

### Study-area boundary

`data/spatial/boundary/BCIshape.shp` plus its .shx, .dbf and .prj components
are the island outline digitized by Nolan Clements for this study from an
existing map licensed under
[CC BY 4.0](https://creativecommons.org/licenses/by/4.0/), as confirmed
for this study. The specific reference-map citation is not recorded.
The derived `EdgeDist.tif` uses this island boundary.

### Optional regional context map

Stage 03 optionally queries GADM administrative boundaries via the R package
`geodata` and OpenStreetMap via `osmdata` for the regional context map.
These are retrieved online, not packaged as local inputs. See [GADM](https://gadm.org/)
and [OpenStreetMap copyright and attribution](https://www.openstreetmap.org/copyright).
Record the downloaded versions and required map attribution if using this map
in the manuscript.

## Source-license summary

| Source or derived products | License / status |
| --- | --- |
| Five Clearing weather-station source records and the combined daily weather input | CC BY 4.0; verified for all five published source records |
| 2009 DTM; its terrain and DTM-derived stream-distance grids | CC BY 4.0; DTM source verified, stream derivation documented by authors |
| Forest-structure grids (height, height variability, closure) | CC BY 4.0; DTM, first-return and return-level source licenses confirmed for this study |
| Forest age raster | CC BY 4.0 for the source geospatial layer; published article/figure CC0 |
| Digitized BCI boundary and edge-distance grid | CC BY 4.0 source map; boundary digitized and edge-distance grid derived by the authors |

The included third-party meteorological and spatial data products are
distributed under the
[Creative Commons Attribution 4.0 International (CC BY 4.0) license](https://creativecommons.org/licenses/by/4.0/).
Original sources, attribution and modifications are documented above.
CC BY 4.0 permits sharing and adaptation with appropriate attribution, a
link to the license, indication of modifications and retention of required
notices. These data licenses do not extend to the analytical code.
