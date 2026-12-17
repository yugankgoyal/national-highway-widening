# More Lanes, Same Towns — replication package

Reproduces the tables and Figures 3, 4 and A1–A3 of the paper.

## Run

```
Rscript run_all.R
```

Run from this folder. Results go to `output/`: tables as CSV files in `output/tables/`, figures as PDFs in `output/figures/`. Each script saves its progress and resumes where it stopped if interrupted.

Tested with R 4.5.1 and data.table 1.18.6.1, did 2.5.1, HonestDiD 0.2.8, fixest 0.14.2, didimputation 0.5.1, glmnet 5.2, ggplot2 4.0.2, jsonlite 2.0.0, R.utils 2.13.0. Needs about 16 GB of memory. A full run takes about a day on one machine; most of it is the 93 estimates in `1_cs.R` and the 100 placebo estimates in `2_placebo.R`. Bootstrap standard errors use fixed seeds, so they can differ from the paper in the third significant digit.

## Code

| Script | Produces |
|---|---|
| `code/functions.R` | Sample rules, Callaway–Sant'Anna estimator, HonestDiD breakdown values |
| `code/1_cs.R` | Tables 2–5, A3, A4 (Callaway–Sant'Anna rows), event studies |
| `code/2_placebo.R` | Placebo estimates for Tables 3 and 6 |
| `code/3_estimators.R` | Sun–Abraham and Borusyak–Jaravel–Spiess rows of Table A4 |
| `code/4_lasso.R` | Post-double-selection lasso: Tables A5–A8 |
| `code/5_tables.R` | Tables 1–6 and A1–A8 |
| `code/6_figures.R` | Figures 3, 4, A1–A3 |

## Data

| File | Contents |
|---|---|
| `episodes.geojson` | The 494 construction episodes (695 project records): geometry, dates, status, finished width, length |
| `settlements.csv.gz` | One row per SHRUG settlement (`unit`; `shrid2` is the SHRUG identifier): state, district, nearest episode, treatment timing, distances and exposure |
| `outcome_lights.csv.gz` | Mean VIIRS radiance (nW/cm²/sr), 2012–2026, one column per year |
| `outcome_buildings.csv.gz` | log(1 + building count), Open Buildings 2.5D Temporal, 2016–2023 |
| `outcome_ndvi.csv.gz` | Annual mean NDVI, MODIS MOD13Q1, 2012–2025 |
| `covariates_<outcome>.csv.gz` | Main-specification covariates (Table A2), logged where skewed, capped at the 1st and 99th percentiles, missing set to 0 with an indicator |
| `pool_<outcome>.csv.gz` | Lasso candidate pool for the estimation sample, transformed the same way |
| `pool_missing_groups_<outcome>.csv` | Variables covered by each missing-value indicator |
| `placebo.csv.gz` | For each of the 20 placebo draws: placebo-treated and comparison settlements, placebo start year, distance to the placebo line |

Settlement columns:

| Column | Meaning |
|---|---|
| `in25` | Within 25 km by road of an episode |
| `n_ep10` | Episodes within 10 km by road |
| `typ10` | Status of the episodes within 10 km (1 all ongoing, 2 all completed with a date, 3 mixed or completed without a date) |
| `g_start` / `g_comp` / `g_pcod` | First year of construction start / completion / PCOD within 10 km |
| `pcod_ok` | Episode has a PCOD between start and completion |
| `H10` | Completion year minus `g_start`, median over completed episodes within 10 km |
| `ep_widen` / `ep_width` | Episode is a widening / its finished width |
| `poly_dist` | Straight-line distance from the settlement boundary to its own episode, km |
| `near_dist` | Same, to the nearest episode |
| `ring` / `g_near` / `near_comp` | 1-km ring, start year and completion of the nearest episode |
| `band` / `g_band` | Road-distance band of the nearest episode (0–5, 5–10, 10–25, 25–50 km; `far` = more than 50 km) and its start year |
| `ldmsp01` | log(1 + DMSP light, 2001), used for the comparison-group support restriction |
| `dmin` | Road distance to the nearest episode, km |
| `pop11` / `elec11` | 2011 population / share of households with electricity |
| `log_tri` / `elev_km` | log(1 + terrain ruggedness) / elevation, km |
| `episode` | Episode identifier, for clustering |

Figures 1 and 2 are maps drawn from network and settlement geometry that is not included here.
