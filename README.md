# Public adaptation priorities only modestly track local hazard exposure

Data and R code to reproduce the results reported in the manuscript by Oliver Becker, Tobias Börger, Klaus Glenk, Jürgen Meyerhoff and Katrin Rehdanz.

## Install R packages

Install R and run the following once in R:

```r
install.packages(c("apollo", "dplyr", "readr", "ggplot2", "patchwork",
                   "scales", "sf", "scico", "cowplot"))
```

The scripts also use MASS, a recommended package included in standard R installations.
The tested versions are listed under Software.

## Reproduce the figures and table

To use the supplied exposure indicators, open R in the folder containing this README and run the scripts below in one R session.

```r
source("analysis/00_paths.R")
source("analysis/01_build_exposure_indicators.R")
source("analysis/02_prepare_analysis_sample.R")
source("analysis/03_estimate_models.R")
source("analysis/04_predictions.R")
source("analysis/05_supplementary_table_1.R")
source("analysis/06_figure_1.R")
source("analysis/07_figure_2.R")
source("analysis/08_extended_data_figure_1.R")
source("analysis/09_extended_data_figure_2.R")
```

Script 01 combines the exposure tables. Script 02 links the indicators to the survey data, excludes 31 respondents without a matching postcode area and 90 whose postcode areas lack valid heat estimates for at least 95% of the local population, and prepares the sample of 10,604 respondents. Script 03 estimates the pooled model and the two separate models by survey order and saves them in `output/models/`. Scripts 04 and 05 read those models to produce the predictions and Supplementary Table 1. Scripts 06–09 draw the four figures. The scripts create `output/` for files passed between scripts, fitted models, the four figures and Supplementary Table 1.

Allow about 20 minutes for model estimation, based on a previous run of the three models.

## Software

The analysis with the supplied exposure tables was tested on macOS 15.7.9 (Apple M3, 8 GB RAM) using R 4.4.1 and the following R packages: apollo 0.3.4, dplyr 1.1.4, readr 2.1.5, ggplot2 3.5.1, patchwork 1.3.0, scales 1.3.0, sf 1.0-19, scico 1.5.0, cowplot 1.1.3 and MASS 7.3-60.2. The spatial libraries were GEOS 3.11.0, GDAL 3.5.3 and PROJ 9.1.0.

Rebuilding the exposure indicators from geodata also requires the following R packages
(versions installed on the test computer), plus the GDAL command-line tools, `awk` and `unar`.

```r
install.packages(c("exactextractr", "fs", "ncdf4", "processx", "stringr", "terra"))
```

Versions: exactextractr 0.10.1, fs 1.6.4, ncdf4 1.24, processx 3.8.4, stringr 1.5.1 and terra 1.7-78.

## Input files

- `data/survey.csv` contains seven tasks per respondent for all 10,725 respondents who completed the survey. `ID` identifies the respondent, `setno` the task, `plz` the postcode and `Treat` the survey version (13 means BWS first). `b` and `w` are the best and worst positions (1–4). A no-action response is coded 5 in both. `coa_1`–`bio_5` identify the domains shown at each position, and `avail1`–`avail5` are the availability fields from the survey data. `interview_days_since_valencia` gives days since 29 October 2024.
- `data/plz-5stellig.geojson` contains the German postcode boundaries.
- `data/indicators/` contains the seven postcode-level exposure tables used by script 01.

| Exposure indicator | File in `data/indicators/` |
| --- | --- |
| Coastal flood depth | `plz_coastal_flood_exposure_ecfas_extended.csv` |
| River flood depth | `bfg_hq100_exposure_by_plz.csv` |
| Extreme rainfall | `plz_heavy_rain_exposure_dwd.csv` |
| Hot-day frequency, heat coverage and urbanization | `plz_heat_exposure.csv` |
| Soil-moisture deficit | `plz_drought_exposure_ufz_2020_2024.csv` |
| Forest canopy loss and forest absence | `plz_forest_loss.csv` |
| Biodiversity impairment | `plz_globio_biodiversity_2020.csv` |

## Rebuild the exposure indicators from geodata

Open a terminal in `spatial_preparation/` and run the script for the indicator you want to rebuild, for example `Rscript 07_forest_loss_by_postcode.R`. The script headers give the download details. Input paths in the table are relative to `spatial_preparation/01_data/risk_exposure/`.

Each indicator script replaces its CSV in `data/indicators/` at the end of the run. Start again at analysis script 00 to use the updated indicators.

| Script | Input subfolder and file |
| --- | --- |
| `01_population_grid.R` | `population_100m/` — Zensus 2011 CSV. Used by both flood scripts and the heat script. |
| `02_coastal_flood_by_postcode.R` | `coastal_flood_ecfas/` — ECFAS v1.3 RAR, or the original `coastal_flood_max_depth_ecfas_germany.tif`. |
| `03_river_flood_by_postcode.R` | `flood_official_unzipped/` — BfG state FileGDBs. Alternatively, use `flood_hq100_100m/bfg_hq100_germany_100m.tif`. |
| `04_extreme_rainfall_by_postcode.R` | Downloads the KOSTRA-DWD 60-minute archive to `heavy_rain_dwd/` if needed. |
| `05_drought_by_postcode.R` | Downloads the UFZ NetCDF to `drought_ufz/` if needed. Use the 1950–2025 release. |
| `06_heat_by_postcode.R` | `heat_hostrada/` — 59 monthly files. `degurba/` — `DGUR_LEVEL2_GRD_1KM_2021.tif`. |
| `07_forest_loss_by_postcode.R` | `forest_canopy_loss_dlr/` — `FCCL_DE_P1M.tif`. |
| `08_biodiversity_by_postcode.R` | `globio_msa_2020/` — GLOBIOweb 2020 exports `south.zip` and `north.zip`. |

If rebuilding the river flood raster from BfG archives, keep each extracted `.gdb` folder intact. For example, place Brandenburg's geodatabase at `flood_official_unzipped/Ueberflutungstiefen_DEBB/Ueberflutungstiefen_DEBB.gdb`.

