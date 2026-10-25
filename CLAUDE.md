# Notes for AI coding agents

Read `README.md` first. It lists the run order, the data sources, and a reference table of expected counts.

## To reproduce
1. Run `Rscript 01_pull_data.R`, then `Rscript 02_analysis.R`, then `Rscript 03_report.R`, from this folder. The last one writes `output/report.html`. No API keys are required. Do not add a Census API key requirement or switch to `tidycensus`. ACS data come from keyless bulk files on purpose.
2. Compare the console output and `data/raw/pull_log.csv` with the "Reference run" table in `README.md`. Small differences in crash counts are expected because the crash file is updated live. Large differences mean something upstream changed. Report them rather than silently changing the code.

## Ground rules
- `01_pull_data.R` only downloads and caches. `02_analysis.R` only reads from disk. `03_report.R` only formats saved outputs into HTML and never fits models. Keep that split.
- Every section in `02_analysis.R` reads its inputs from disk and saves its outputs. Keep it that way.
- Keep the analysis to what is there: negative binomial and quasibinomial GLMs. Do not add Bayesian models, multilevel models, bootstrapping, permutation tests, cross-validation, or spatial models unless a person asks.
- Keep the `JUDGMENT NOTE:` and `HOW TO READ THIS:` comments. The code is written to be read by someone who knows linear regression but not count models.
- If a NYC Open Data check in `01_pull_data.R` fails (dataset renamed or column missing), find the current dataset on data.cityofnewyork.us. Update the ID or column name, and note the change in README.md. Do not guess.
- Changing Config values (years, hours, `MIN_DAYTIME_POP`, `LANE_ASOF`, `COVERAGE_AXIS`) is fine. Rerun `02_analysis.R` afterward. Changing `CRASH_YEARS` beyond 2019-2024, `ACS_YEAR`, or `LODES_YEAR` requires the same edit in `01_pull_data.R` and a rerun of `01` with `REFRESH <- TRUE`.
