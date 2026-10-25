# Protected bike lanes, cyclist casualties, and coverage gaps across NYC neighborhoods

These scripts ask three questions about NYC's 2020 Neighborhood Tabulation Areas (NTAs):
1. Do protected lanes, poverty, and race predict weekday daytime cyclist casualty rates? (Model 1, negative binomial)
2. Is the lane association the same regardless of poverty and race? (Model 2, interactions)
3. Where is protected lane coverage lower than casualty risk would warrant, and who lives there? (Model 3, quasibinomial, plus a map)

## Run it

You need R 4.3 or newer and an internet connection. **No API keys or accounts are needed.**

```r
# from this folder, in a fresh R session
source("01_pull_data.R")   # downloads and caches everything (~2 min, ~300 MB transferred once)
source("02_analysis.R")    # builds the data, fits models, writes output/ (~15 s)
source("03_report.R")      # writes output/report.html, one self-contained page with all results
```

From a terminal, run `Rscript 01_pull_data.R && Rscript 02_analysis.R && Rscript 03_report.R`.

`output/report.html` embeds every table and figure, so it can be emailed or opened offline.

Missing packages install themselves the first time. The scripts find their files with `here::here()`, which works as long as this folder contains `nyc-bike-lanes.Rproj` or you run from inside it.

## Folders

| Path | Contents |
|---|---|
| `data/raw/` | Downloaded data, cached as `.rds`, plus `pull_log.csv` with row counts. Delete a file (or set `REFRESH <- TRUE`) to download it again. |
| `data/derived/` | The analysis data frame, fitted models, prediction tables, and the saved map object. |
| `output/` | Tables (`.csv`), figures (`.png` and `.pdf`), `report.html`, and `session_info.txt`. |

## Sections of `02_analysis.R`

Every section reads its inputs from disk and saves its outputs. To rerun one section on its own, first run the Config and Packages blocks at the top, then run that section.

1. Build the NTA data frame: census data, crashes, lanes, street km, and exclusions.
2. Model 1: casualties, plus a sensitivity model that adds the motorist casualty rate. Output: `table1_rate_ratios.csv`.
3. Model 2: lane × poverty and lane × % Black, fit as separate models. Output: `fig_interaction_*.png`.
4. Model 3: coverage benchmark (3a) and the demographic "who" model (3b). Output: `table2_coverage_odds_ratios.csv`.
5. Categories, demographic table, and map. Output: `table3_categories.csv` and `fig_coverage_map.*`.

The report (`output/report.html`) has a Measures table that defines every variable and gives its source. ACS values are survey estimates, not census counts. The bike commute share, in particular, is only a rough proxy for cycling: it counts where commuting cyclists live and leaves out delivery, errand, and recreational riding.

Comments marked `JUDGMENT NOTE:` flag choices that could reasonably go another way. Comments marked `HOW TO READ THIS:` explain the models and plots.

## Data sources (all public, no key needed)

| Data | Source | ID / file |
|---|---|---|
| 2020 NTA boundaries | NYC Open Data (NYC Planning) | `9nt8-h7nd` |
| Tract-to-NTA equivalency | NYC Open Data (NYC Planning) | `hm78-6dwm` |
| Motor Vehicle Collisions - Crashes | NYC Open Data (NYPD) | `h9gi-nx95` |
| Bike routes | NYC Open Data (NYC DOT) | `mzxg-pwib` |
| Street centerline | NYC Open Data (CSCL) | `inkn-q76z` |
| ACS 5-year, 2019-2023 | Census Bureau table-based summary files | tables B01003, B08301, B03002, C17002, B23025 |
| Jobs by workplace, 2022 | LEHD LODES8 WAC | `ny_wac_S000_JT00_2022.csv.gz` |

Before downloading, `01_pull_data.R` checks each NYC dataset's live name and columns and stops with a message if anything has changed. ACS data come from the bulk files because the Census API now rejects requests that have no key.

## Reference run (2026-09-29)

Tables mark significance with * p < .05, ** p < .01, *** p < .001. No model includes borough fixed effects.

Your counts should be close to these. The crash file is updated continually, so late reports can shift crash counts slightly.

| Check | Value |
|---|---|
| NTA boundaries / tract equivalency rows | 262 / 2,327 |
| Crashes pulled (cyclist or motorist casualty, 2019-2024) | 179,765 |
| Bike route segments / street segments | 29,695 / 99,359 |
| ACS tracts / LODES tracts | 2,327 / 2,303 |
| Weekday daytime crashes; dropped for no coordinates | 87,363; 8,738 |
| NTAs analyzed (65 non-residential dropped, 0 below pop cut) | 197 |
| Cyclist casualties in analysis | 14,339 |
| NTAs with zero protected lanes | 57 |
| Model 1 lane rate ratio (per 10 points, no borough effects) | 0.81 |
| Interaction p: lane × poverty / lane × % Black | 0.847 / 0.141 |
| Map categories (hot spot / HN-HC / LN-LC / LN-HC) | 49 / 49 / 50 / 49 |
