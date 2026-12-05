# Predicting PM2.5 hazards from regional fire detections

42.510 Statistical Learning for Data Science, course project (LS01).
Zachary Seow Shijie (1005979), Kaung Khant Htet (1003437).

**Question.** For NEA air-quality forecasters and haze-advisory decision makers,
does adding regional satellite fire detections to persistence, seasonality and
local weather improve next-day prediction of PM2.5 in Singapore's five
monitoring regions, 2017–2024?

## How to reproduce

1. Open `project.Rproj` in RStudio (R 4.3 or later).
2. Restore packages: `renv::restore()`. If the lockfile is incomplete, install
   the packages below and run `renv::snapshot()`.
3. Run everything: `source("run_all.R")`. Each notebook renders an HTML file in
   `analysis/`, writes outputs to `data_processed/` and figures to `figures/`.

Packages: tidyverse, lubridate, here, slider, glmnet, ranger, yardstick,
rmarkdown, knitr.

The final test on 2024 is skipped by default (`RUN_TEST <- FALSE` in
`run_all.R`). It runs only with a written reason, which is appended to
`data_processed/test_run_log.txt`.

## Folder layout

| Path | Contents |
| --- | --- |
| `data_raw/pm25/` | NEA historical PM2.5, one CSV per year (2017–2024), from data.gov.sg |
| `data_raw/firms/` | NASA FIRMS archive: VIIRS S-NPP (`SV-C2`) and MODIS C6.1 (`M-C61`), box 95–120°E, 6°S–8°N, 2017–2024 |
| `data_raw/mss/` | MSS daily station records, `<station>_<yyyymm>.csv` (S24, S44, S109, S116, S111), Dec 2016–Dec 2024 |
| `R/build.R` | Functions that build the region × day dataset |
| `R/models.R` | Feature sets, baselines, lasso and random-forest models, forward-chaining CV |
| `R/metrics.R` | Metrics, block bootstrap, alert cut-offs, plot theme |
| `analysis/01_build_data.Rmd` | Raw files → `analysis.rds`; threshold rule; rows lost |
| `analysis/02_eda.Rmd` | EDA on 2017–2023 only |
| `analysis/03_cross_validation.Rmd` | Forward-chaining CV (2020–2023), bootstrap, alert cut-offs |
| `analysis/04_final_test.Rmd` | One-off test on 2024 and the false-alarm check |
| `analysis/05_diagnostics.Rmd` | Calibration, interpretation, residuals, onsets, subgroups |
| `analysis/06_sensitivity.Rmd` | Sensitivity variants and the 2019 haze stress test |
| `data_processed/` | Generated outputs (do not edit by hand) |
| `figures/` | Generated figures used in the report and slides |
| `AI_USE.md` | Generative-AI disclosure |

## Data sources

| Source | Licence / terms | Link |
| --- | --- | --- |
| NEA Historical PM2.5 (data.gov.sg) | Singapore Open Data Licence | https://data.gov.sg/collections/2216/view |
| NASA FIRMS active fire archive | NASA open data; cite product DOIs | https://firms.modaps.eosdis.nasa.gov/download/ |
| MSS historical daily records | Public download, weather.gov.sg | https://www.weather.gov.sg/climate-historical-daily |

## Data sources

| Source | Files in `data_raw/` | Licence / terms | Retrieved | Link |
| --- | --- | --- | --- | --- |
| NEA Historical PM2.5 (data.gov.sg) | `pm25/pm25_2017.csv` … `pm25_2024.csv` | Singapore Open Data Licence | 23 Nov 2026 | https://data.gov.sg/collections/2216/view |
| NASA FIRMS archive, VIIRS S-NPP 375 m (SV-C2) | `firms/fire_archive_SV-C2_854993.csv` (request 854993) | NASA open data; cite product DOI | 23 Nov 2026 | https://firms.modaps.eosdis.nasa.gov/download/ |
| NASA FIRMS archive, MODIS C6.1 (M-C61) | `firms/fire_archive_M-C61_854992.csv` (request 854992) | NASA open data; cite product DOI | 23 Nov 2026 | https://firms.modaps.eosdis.nasa.gov/download/ |
| MSS historical daily records | `mss/<station>_<yyyymm>.csv` (S24, S44, S109, S116, S111; Dec 2016–Dec 2024) | Public download, weather.gov.sg | 23 Nov 2026 | https://www.weather.gov.sg/climate-historical-daily |

FIRMS request area: 95–120°E, 6°S–8°N, 2017-01-01 to 2024-12-31.

Retrieval dates and FIRMS request IDs: record them in this table before
submission (FIRMS request files end in `_854992` and `_854993`).

## Design in brief

- **Unit:** region × day. Features use day *d* or earlier; targets use day *d* + 1.
- **Targets:** `pm25_next` (ug/m3) and `high_next` = `pm25_next > T_HIGH`, where
  `T_HIGH` = 37.5 ug/m3 by a rule fixed in advance on 2017–2023.
- **Models:** B1 persistence, B2 week-of-year climatology, M1/M2 lasso without/with
  fire features, M3/M4 random forest without/with fire features (fixed
  hyperparameters: 500 trees, mtry 5, min node size 20).
- **Validation:** forward chaining (train 2017…v−1, validate v, v = 2020–2023);
  2024 held out; 2019 haze used as a separate stress test.
- **Uncertainty:** block bootstrap over calendar weeks.
