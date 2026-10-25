# =============================================================================
# 02_analysis.R
# Protected bike lanes, cyclist casualties, and coverage gaps across NYC
# neighborhoods (2020 Neighborhood Tabulation Areas, "NTAs").
#
# Reads only from data/raw/ (made by 01_pull_data.R). Nothing is downloaded.
# Each section reads its inputs from disk and saves its outputs, so after
# running the Config and Packages blocks, any single section can be rerun on
# its own. Plots are drawn from saved prediction tables, so they can be
# restyled without refitting models.
#
# Questions:
#   1. Do protected lanes, neighborhood poverty, and race predict daytime
#      cyclist casualty rates?                                    (Section 2)
#   2. Is the lane association equally strong regardless of poverty and
#      race?                                                      (Section 3)
#   3. Where is protected lane coverage lower than casualty risk would
#      warrant, and who lives there?                          (Sections 4-5)
# =============================================================================

# ---- Config -----------------------------------------------------------------
CRASH_YEARS     <- 2019:2024  # must lie inside the window pulled by 01
ACS_YEAR        <- 2023       # must match 01 (checked below)
LODES_YEAR      <- 2022       # must match 01 (checked below)
DAY_START_HOUR  <- 6          # daytime = 6:00 ...
DAY_END_HOUR    <- 19         # ... up to 18:59 (19:00 is excluded)
WEEKDAYS_ONLY   <- TRUE       # Monday-Friday only
MIN_DAYTIME_POP <- 5000       # NTAs with fewer daytime people are dropped
LANE_ASOF       <- as.Date("2021-12-31")  # lane network as it stood on this date (middle of crash window)
COVERAGE_AXIS   <- "gap"      # map categories: "gap" = coverage vs. need benchmark (Model 3a), "raw" = raw coverage

# ---- Packages ---------------------------------------------------------------
pkgs <- c("here", "sf", "dplyr", "tidyr", "readr", "ggplot2", "patchwork", "marginaleffects", "MASS")
missing_pkgs <- setdiff(pkgs, rownames(installed.packages()))
if (length(missing_pkgs)) install.packages(missing_pkgs, repos = "https://cloud.r-project.org")
invisible(lapply(setdiff(pkgs, "MASS"), library, character.only = TRUE))  # MASS is called as MASS::glm.nb so it does not mask dplyr::select

raw     <- function(f) here("data", "raw", f)
derived <- function(f) here("data", "derived", f)
out     <- function(f) here("output", f)
for (d in c(here("data", "derived"), here("output"))) dir.create(d, recursive = TRUE, showWarnings = FALSE)

if (!file.exists(raw("pull_log.csv"))) stop("Run 01_pull_data.R first.", call. = FALSE)
pull_log <- read_csv(raw("pull_log.csv"), show_col_types = FALSE)
if (pull_log$acs_year[1] != ACS_YEAR || pull_log$lodes_year[1] != LODES_YEAR)
  stop("ACS_YEAR or LODES_YEAR here differs from the years pulled in 01_pull_data.R.", call. = FALSE)

# Significance stars used in every table: * p < .05, ** p < .01, *** p < .001.
stars <- function(p) cut(p, c(-Inf, .001, .01, .05, Inf), labels = c("***", "**", "*", ""), right = FALSE) |> as.character()

NYC_CRS <- 2263  # NY State Plane Long Island, US feet: measures lengths correctly in NYC


# =============================================================================
# Section 1: Build the NTA data frame
# One row per NTA with casualties, lane coverage, and census measures.
# =============================================================================

nta <- readRDS(raw("nta_boundaries.rds")) |>
  st_transform(NYC_CRS) |>
  select(nta2020, ntaname, ntatype, borough = boroname)

# -- Census measures: tracts summed to NTAs, then turned into percentages ----
# Counts are summed first and percentages computed after, so large tracts
# weigh more than small ones (averaging tract percentages would not).
tract_nta <- readRDS(raw("tract_nta_equiv.rds"))
acs       <- readRDS(raw("acs_tracts.rds"))
lodes     <- readRDS(raw("lodes_tracts.rds"))

census_nta <- tract_nta |>
  left_join(acs, by = "geoid") |>
  left_join(lodes, by = "geoid") |>
  mutate(jobs = coalesce(jobs, 0)) |>  # tracts with no LODES record have no jobs
  group_by(nta2020 = ntacode) |>
  summarise(across(where(is.numeric), \(x) sum(x, na.rm = TRUE)), .groups = "drop") |>
  transmute(
    nta2020,
    residents        = B01003_E001,
    pct_black        = 100 * B03002_E004 / B03002_E001,  # non-Hispanic Black
    pct_hispanic     = 100 * B03002_E012 / B03002_E001,
    poverty          = 100 * (C17002_E002 + C17002_E003) / C17002_E001,
    # Bike commuters: ACS survey ESTIMATE (not a census count) of the share of
    # workers living here whose usual way to work is by bicycle. It misses
    # delivery riders counted under other modes, non-work and recreational
    # riding, and riders who live elsewhere; small counts carry wide margins
    # of error. A rough proxy for local cycling, not a measure of exposure.
    bike_commute_pct = 100 * B08301_E018 / B08301_E001,
    employed         = B23025_E004,
    jobs,
    # JUDGMENT NOTE: daytime population = residents - employed residents + jobs.
    # It counts workers, not tourists or shoppers. The alternative, residents
    # only, would make Midtown look extreme because few people live there.
    daytime_pop      = residents - employed + jobs
  )

# -- Crashes: weekday daytime, assigned to NTAs by point in polygon ----------
crashes <- readRDS(raw("crashes.rds")) |>
  mutate(
    date      = as.Date(substr(crash_date, 1, 10)),
    hour      = as.integer(sub(":.*", "", crash_time)),
    weekday   = as.integer(format(date, "%u")) <= 5,  # %u: 1 = Monday ... 7 = Sunday
    lat       = as.numeric(latitude),
    lon       = as.numeric(longitude),
    across(starts_with("number_of_"), as.numeric),
    cyclist_cas  = number_of_cyclist_injured + number_of_cyclist_killed,
    # JUDGMENT NOTE: motorist casualties come only from crashes with no cyclist
    # casualty, so no crash is counted on both sides. Including shared crashes
    # would slightly raise motorist counts where cycling crashes are common.
    motorist_cas = if_else(cyclist_cas == 0, number_of_motorist_injured + number_of_motorist_killed, 0)
  ) |>
  filter(as.integer(format(date, "%Y")) %in% CRASH_YEARS,
         hour >= DAY_START_HOUR, hour < DAY_END_HOUR,
         weekday | !WEEKDAYS_ONLY)

has_coords <- !is.na(crashes$lat) & crashes$lat != 0
message(sprintf("Weekday daytime crashes in window: %s; dropped for missing coordinates: %s",
                format(nrow(crashes), big.mark = ","), format(sum(!has_coords), big.mark = ",")))

crash_nta <- crashes[has_coords, ] |>
  st_as_sf(coords = c("lon", "lat"), crs = 4326) |>
  st_transform(NYC_CRS) |>
  st_join(nta["nta2020"], join = st_within)
message(sprintf("Crashes with coordinates outside every NTA (bad geocodes): %s",
                format(sum(is.na(crash_nta$nta2020)), big.mark = ",")))

crash_counts <- crash_nta |>
  st_drop_geometry() |>
  filter(!is.na(nta2020)) |>
  group_by(nta2020) |>
  summarise(casualties = sum(cyclist_cas), motorist_casualties = sum(motorist_cas), .groups = "drop")

# -- Protected lanes and street km -------------------------------------------
# A segment counts as protected if any of its direction fields says
# "Protected". This includes on-street protected lanes and off-street
# greenways (class I paths); it excludes painted lanes, sharrows, and signed
# routes.
# JUDGMENT NOTE: the network is fixed at LANE_ASOF, the middle of the crash
# window. Using today's network instead would credit lanes built after most
# of the crashes happened.
bike <- readRDS(raw("bike_routes.rds")) |>
  st_transform(NYC_CRS) |>
  mutate(instdate = as.Date(substr(instdate, 1, 10)),
         ret_date = as.Date(substr(ret_date, 1, 10)))
is_protected <- with(st_drop_geometry(bike),
  coalesce(ft_facilit == "Protected", FALSE) | coalesce(tf_facilit == "Protected", FALSE) |
  coalesce(ft2facilit == "Protected", FALSE) | coalesce(tf2facilit == "Protected", FALSE))
in_place <- with(bike, !is.na(instdate) & instdate <= LANE_ASOF & (is.na(ret_date) | ret_date > LANE_ASOF))
message(sprintf("Protected segments in place on %s: %s of %s segments",
                LANE_ASOF, format(sum(is_protected & in_place), big.mark = ","), format(nrow(bike), big.mark = ",")))

# Cut lines at NTA borders and sum the length falling in each NTA (feet -> km).
km_by_nta <- function(lines, name) {
  pieces <- st_intersection(st_sf(geometry = st_geometry(lines)), nta["nta2020"])
  pieces |>
    st_drop_geometry() |>
    mutate(km = as.numeric(st_length(pieces)) * 0.0003048) |>
    group_by(nta2020) |>
    summarise("{name}" := sum(km), .groups = "drop")
}
lane_km   <- km_by_nta(bike[is_protected & in_place, ], "protected_km")
street_km <- km_by_nta(readRDS(raw("street_centerline.rds")) |> st_transform(NYC_CRS), "street_km")

# -- Assemble, drop non-residential and small NTAs ---------------------------
nta_all <- nta |>
  left_join(census_nta, by = "nta2020") |>
  left_join(crash_counts, by = "nta2020") |>
  left_join(lane_km, by = "nta2020") |>
  left_join(street_km, by = "nta2020") |>
  mutate(across(c(casualties, motorist_casualties, protected_km), \(x) coalesce(x, 0)),
         # Lane coverage = protected km as a share of street km, in percent.
         # Off-street greenways can push this past 100 in a few waterfront NTAs,
         # so it is capped at 100.
         coverage_pct = pmin(100 * protected_km / street_km, 100))

# NTA type codes (NYC Planning): 0 = residential; 5-9 = Rikers Island,
# special areas (e.g., United Nations, rail yards), cemeteries, airports, parks.
drop_type <- nta_all$ntatype != "0"
drop_pop  <- !drop_type & (is.na(nta_all$daytime_pop) | nta_all$daytime_pop < MIN_DAYTIME_POP)
message("Dropped as parks, cemeteries, airports, or other non-residential areas (", sum(drop_type), "):\n  ",
        paste(nta_all$ntaname[drop_type], collapse = "; "))
message("Dropped for daytime population below ", MIN_DAYTIME_POP, " (", sum(drop_pop), "): ",
        paste(nta_all$ntaname[drop_pop], collapse = "; "))

nta_d <- nta_all |>
  filter(!drop_type, !drop_pop) |>
  mutate(
    borough     = factor(borough),
    lane10      = coverage_pct / 10,  # coverage in units of 10 percentage points
    # Standardized (z-score) versions: 1 unit = 1 standard deviation across NTAs.
    # Raw versions are kept for tables.
    z_poverty   = as.numeric(scale(poverty)),
    z_black     = as.numeric(scale(pct_black)),
    z_hispanic  = as.numeric(scale(pct_hispanic)),
    need        = 1000 * casualties / daytime_pop,           # cyclist casualties per 1,000 daytime population
    motorist_rate = 1000 * motorist_casualties / daytime_pop # same, for motorists
  )

stopifnot(!anyNA(st_drop_geometry(nta_d)[c("casualties", "coverage_pct", "poverty", "pct_black",
                                            "pct_hispanic", "bike_commute_pct", "street_km", "daytime_pop")]))
saveRDS(nta_d, derived("nta_analysis.rds"))
# Settings used, so the report (03_report.R) describes the measures accurately.
saveRDS(list(crash_years = CRASH_YEARS, day_start = DAY_START_HOUR, day_end = DAY_END_HOUR,
             weekdays_only = WEEKDAYS_ONLY, min_daytime_pop = MIN_DAYTIME_POP, lane_asof = LANE_ASOF,
             acs_year = ACS_YEAR, lodes_year = LODES_YEAR), derived("settings.rds"))
saveRDS(nta_all |> mutate(analyzed = nta2020 %in% nta_d$nta2020) |> select(nta2020, ntaname, analyzed),
        derived("nta_all_boundaries.rds"))

message(sprintf(paste0("\nAnalysis sample: %d NTAs | %s cyclist casualties | %d NTAs with zero casualties | ",
                       "%d NTAs with zero protected lanes"),
                nrow(nta_d), format(sum(nta_d$casualties), big.mark = ","),
                sum(nta_d$casualties == 0), sum(nta_d$protected_km == 0)))


# =============================================================================
# Section 2: Model 1, casualties (negative binomial)
# =============================================================================

nta_d <- readRDS(derived("nta_analysis.rds")) |> st_drop_geometry()

# HOW TO READ THIS: casualties are counts, so the model is a negative binomial
# regression (like a Poisson model, but it allows counts to vary more than a
# Poisson would). The offset, log(daytime population), turns it into a model
# of casualties per daytime person. exp(coefficient) is a rate ratio:
# 1.10 means a 10% higher casualty rate for a one-unit increase, 0.90 means
# 10% lower, 1.00 means no difference. One unit of lane coverage is 10
# percentage points; one unit of the z variables is one standard deviation.
#
# JUDGMENT NOTE: the lane coefficient may be null or positive, because lanes
# get built where cycling and crashes are already high. A single cross-section
# cannot separate that from any protective effect, so treat it as an
# association, not the effect of building lanes.
# JUDGMENT NOTE: no borough fixed effects. With them, estimates would compare
# NTAs only within the same borough, removing citywide differences (e.g.,
# Manhattan vs. Staten Island) that are part of the pattern of interest.
f_model1 <- casualties ~ lane10 + z_poverty + z_black + z_hispanic + bike_commute_pct +
  log(street_km) + offset(log(daytime_pop))
model1 <- MASS::glm.nb(f_model1, data = nta_d)

# Sensitivity: add the motorist casualty rate, logged because it is skewed
# (log(1 + rate) so an NTA with no motorist casualties stays in). It soaks up
# general traffic danger, so the remaining coefficients describe cyclist risk
# beyond what motor traffic alone would predict.
model1_sens <- MASS::glm.nb(update(f_model1, . ~ . + log1p(motorist_rate)), data = nta_d)

# Rate ratio table with 95% confidence intervals (Wald).
ratio_table <- function(model, label, exp_name = "rate_ratio") {
  est <- coef(model); se <- sqrt(diag(vcov(model)))
  tibble(term = names(est), model = label,
         !!exp_name := exp(est), ci_low = exp(est - 1.96 * se), ci_high = exp(est + 1.96 * se),
         p = 2 * pnorm(-abs(est / se))) |>
    filter(term != "(Intercept)")
}
term_labels <- c(lane10 = "Protected lane coverage (per 10 points)", z_poverty = "Poverty rate (z)",
                 z_black = "% Black (z)", z_hispanic = "% Hispanic (z)",
                 bike_commute_pct = "Bike commuters (% of workers)", `log(street_km)` = "Street km (log)",
                 `log1p(motorist_rate)` = "Motorist casualty rate (log)")
table1 <- bind_rows(ratio_table(model1, "Model 1"), ratio_table(model1_sens, "Model 1 + motorist rate")) |>
  mutate(term = term_labels[term],
         cell = sprintf("%.2f%s (%.2f, %.2f)", rate_ratio, stars(p), ci_low, ci_high)) |>
  select(term, model, cell) |>
  pivot_wider(names_from = model, values_from = cell)

saveRDS(list(model1 = model1, model1_sens = model1_sens), derived("models_section2.rds"))
write_csv(table1, out("table1_rate_ratios.csv"))
print(table1, n = Inf)


# =============================================================================
# Section 3: Model 2, does the lane association differ by poverty or race?
# =============================================================================

nta_d  <- readRDS(derived("nta_analysis.rds")) |> st_drop_geometry()
model1 <- readRDS(derived("models_section2.rds"))$model1

# HOW TO READ THIS: an interaction lets the lane association change with a
# neighborhood trait. A rate ratio above 1 on lane10:z_poverty means the lane
# association is more positive in poorer neighborhoods; below 1, more negative.
# Poverty and race are fit in separate models because they are highly
# correlated across NYC neighborhoods; together, neither could be told apart.
interaction_models <- list(
  z_poverty = MASS::glm.nb(update(formula(model1), . ~ . + lane10:z_poverty), data = nta_d),
  z_black   = MASS::glm.nb(update(formula(model1), . ~ . + lane10:z_black),   data = nta_d)
)

# Prediction tables. Predictions run across lane coverage (0 to its 95th
# percentile) at three levels of the moderator: its 10th, 50th, and 90th
# percentiles. (Percentiles, not +/-1 SD, because % Black is skewed and
# 1 SD below its mean is a negative percentage.) Daytime population is set to 1,000, so predictions
# read as casualties per 1,000 daytime population; other covariates are held
# at their means.
lane_grid <- seq(0, quantile(nta_d$lane10, 0.95), length.out = 40)
make_tables <- function(model, moderator) {
  mod_grid  <- seq(quantile(nta_d[[moderator]], 0.05), quantile(nta_d[[moderator]], 0.95), length.out = 40)
  mod_levels <- unname(quantile(nta_d[[moderator]], c(0.10, 0.50, 0.90)))
  grid_pred <- do.call(datagrid, c(list(model = model, lane10 = lane_grid, daytime_pop = 1000),
                                   setNames(list(mod_levels), moderator)))
  grid_cmp  <- do.call(datagrid, c(list(model = model, daytime_pop = 1000), setNames(list(mod_grid), moderator)))
  list(
    predictions = predictions(model, newdata = grid_pred) |> as_tibble() |>
      transmute(moderator_z = .data[[moderator]], coverage_pct = 10 * lane10, estimate, conf.low, conf.high),
    # Rate ratio for 10 more points of coverage at each value of the moderator.
    lane_effect = comparisons(model, variables = list(lane10 = 1), comparison = "ratio", newdata = grid_cmp) |>
      as_tibble() |> transmute(moderator_z = .data[[moderator]], estimate, conf.low, conf.high),
    mod_levels = mod_levels,
    p_interaction = summary(model)$coefficients[paste0("lane10:", moderator), "Pr(>|z|)"],
    raw_mean = mean(nta_d[[c(z_poverty = "poverty", z_black = "pct_black")[[moderator]]]]),
    raw_sd   = sd(nta_d[[c(z_poverty = "poverty", z_black = "pct_black")[[moderator]]]])
  )
}
interaction_tables <- lapply(names(interaction_models), \(m) make_tables(interaction_models[[m]], m)) |>
  setNames(names(interaction_models))
saveRDS(interaction_models, derived("models_section3.rds"))
saveRDS(interaction_tables, derived("interaction_tables.rds"))

# HOW TO READ THIS (plots): Panel A shows predicted casualties per 1,000
# daytime population across lane coverage, with one line per moderator level
# (10th, 50th, and 90th percentiles). Lines with different slopes
# mean the lane association differs by the moderator. Panel B shows the rate ratio for 10 more points of coverage at
# each moderator value (1 = no association). A flat line in Panel B means the
# lane association is the same at every level of the moderator.
# Every interaction is plotted, significant or not. A nonsignificant
# interaction means no detectable difference with about 200 neighborhoods,
# not proof that the association is equal everywhere.
plot_interaction <- function(tab, moderator_label) {
  raw_axis <- sec_axis(~ tab$raw_mean + tab$raw_sd * ., name = paste(moderator_label, "(raw %)"))
  level_labels <- sprintf(c("10th pct (%.1f%%)", "Median (%.1f%%)", "90th pct (%.1f%%)"),
                          tab$raw_mean + tab$raw_sd * tab$mod_levels)
  pred <- tab$predictions |>
    mutate(level = factor(match(moderator_z, tab$mod_levels), levels = 1:3, labels = level_labels))
  pA <- ggplot(pred, aes(coverage_pct, estimate, colour = level, fill = level)) +
    geom_ribbon(aes(ymin = conf.low, ymax = conf.high), alpha = 0.12, colour = NA) +
    geom_line(linewidth = 0.9) +
    scale_colour_manual(values = c("#9ecae1", "#4292c6", "#08306b"), aesthetics = c("colour", "fill")) +
    labs(x = "Protected lane coverage (% of street km)", y = "Predicted cyclist casualties\nper 1,000 daytime population",
         colour = moderator_label, fill = moderator_label, title = "A. Predicted casualty rate") +
    theme_minimal(base_size = 11) + theme(legend.position = "bottom")
  pB <- ggplot(tab$lane_effect, aes(moderator_z, estimate)) +
    geom_hline(yintercept = 1, linetype = "dashed", colour = "grey50") +
    geom_ribbon(aes(ymin = conf.low, ymax = conf.high), alpha = 0.2, fill = "grey40") +
    geom_line(linewidth = 0.9) +
    scale_x_continuous(sec.axis = raw_axis) +
    labs(x = paste(moderator_label, "(z)"), y = "Rate ratio for +10 points\nof lane coverage",
         title = "B. Lane association across the moderator") +
    theme_minimal(base_size = 11)
  (pA | pB) + plot_annotation(
    title = paste("Protected lane coverage x", moderator_label),
    subtitle = sprintf("Interaction p = %.3f (negative binomial, n = %d NTAs)", tab$p_interaction, nrow(nta_d)))
}

interaction_tables <- readRDS(derived("interaction_tables.rds"))
for (m in names(interaction_tables)) {
  label <- c(z_poverty = "Poverty rate", z_black = "% Black")[[m]]
  p <- plot_interaction(interaction_tables[[m]], label)
  ggsave(out(sprintf("fig_interaction_%s.png", sub("z_", "", m))), p, width = 10, height = 4.8, dpi = 300, bg = "white")
  message(sprintf("Interaction lane x %s: p = %.3f", label, interaction_tables[[m]]$p_interaction))
}


# =============================================================================
# Section 4: Model 3, where does coverage fall short of need?
# =============================================================================

nta_d <- readRDS(derived("nta_analysis.rds"))

# Need = observed weekday daytime cyclist casualties per 1,000 daytime
# population (built in Section 1).
# JUDGMENT NOTE: small NTAs give noisy rates. The MIN_DAYTIME_POP cut limits
# this; raising it trades noise for fewer neighborhoods.
#
# HOW TO READ THIS: coverage is a share between 0 and 1, so these are
# quasibinomial regressions (logistic regression for a proportion; "quasi"
# lets the spread be wider than a strict binomial). exp(coefficient) is an
# odds ratio: 1.10 means 10% higher odds of a street km being protected.
d4 <- st_drop_geometry(nta_d) |> mutate(coverage_share = coverage_pct / 100)

# 3a: the benchmark. Coverage predicted from need alone. The
# residual (observed minus predicted coverage, in percentage points) is the
# coverage gap; negative means less protection than need predicts.
model3a <- glm(coverage_share ~ need, family = quasibinomial, data = d4)

# 3b: the "who" model. Net of need, does coverage track poverty or race?
model3b <- glm(coverage_share ~ need + z_poverty + z_black + z_hispanic,
               family = quasibinomial, data = d4)

# JUDGMENT NOTE: the map uses 3a, not 3b. A benchmark that includes
# demographics would treat a poor, unprotected neighborhood as "expected"
# and hide exactly the gap in question.
nta_d$coverage_gap <- 100 * (d4$coverage_share - fitted(model3a))

# Odds ratios with 95% CIs (Wald, using the quasibinomial dispersion).
ratio_or <- function(model, label) {
  est <- coef(model); se <- sqrt(diag(vcov(model))); df <- df.residual(model)
  tibble(term = names(est), model = label, odds_ratio = exp(est),
         ci_low = exp(est - 1.96 * se), ci_high = exp(est + 1.96 * se), p = 2 * pt(-abs(est / se), df)) |>
    filter(term != "(Intercept)")
}
table2 <- bind_rows(ratio_or(model3a, "3a: need benchmark"), ratio_or(model3b, "3b: who")) |>
  mutate(term = recode(term, need = "Casualties per 1,000 daytime pop", z_poverty = "Poverty rate (z)",
                       z_black = "% Black (z)", z_hispanic = "% Hispanic (z)"),
         cell = sprintf("%.2f%s (%.2f, %.2f)", odds_ratio, stars(p), ci_low, ci_high)) |>
  select(term, model, cell) |>
  pivot_wider(names_from = model, values_from = cell)

saveRDS(list(model3a = model3a, model3b = model3b), derived("models_section4.rds"))
saveRDS(nta_d, derived("nta_with_gap.rds"))
write_csv(table2, out("table2_coverage_odds_ratios.csv"))
print(table2, n = Inf)


# =============================================================================
# Section 5: Categories, demographic table, and map
# =============================================================================

nta_g <- readRDS(derived("nta_with_gap.rds"))

# NTAs are split at the median of need and at the median of coverage.
# JUDGMENT NOTE: with COVERAGE_AXIS = "gap" (default), "low coverage" means a
# coverage gap below the median, i.e., less protection than need predicts
# (Model 3a). With "raw", it means raw coverage below the median, which
# ignores how much need each NTA has.
cov_measure <- if (COVERAGE_AXIS == "gap") nta_g$coverage_gap else nta_g$coverage_pct
category_levels <- c("High need / low coverage (hot spot)", "High need / high coverage",
                     "Low need / low coverage", "Low need / high coverage (exceptional service)")
nta_g <- nta_g |>
  mutate(category = factor(case_when(
    need >  median(need) & cov_measure <= median(cov_measure) ~ category_levels[1],
    need >  median(need)                                      ~ category_levels[2],
    cov_measure <= median(cov_measure)                        ~ category_levels[3],
    TRUE                                                      ~ category_levels[4]),
    levels = category_levels))
print(count(st_drop_geometry(nta_g), category))

table3 <- nta_g |>
  st_drop_geometry() |>
  group_by(category) |>
  summarise(ntas = n(), pct_black = mean(pct_black), pct_hispanic = mean(pct_hispanic),
            poverty = mean(poverty), daytime_pop = mean(daytime_pop),
            casualties_per_1000 = mean(need), coverage_pct = mean(coverage_pct), .groups = "drop") |>
  mutate(across(c(pct_black, pct_hispanic, poverty, casualties_per_1000, coverage_pct), \(x) round(x, 1)),
         daytime_pop = round(daytime_pop))
write_csv(table3, out("table3_categories.csv"))
print(table3)

# Map. Hot spots in strong red, other categories muted, NTAs outside the
# analysis (parks, cemeteries, airports, small NTAs) in light grey.
all_nta <- readRDS(derived("nta_all_boundaries.rds")) |>
  left_join(st_drop_geometry(nta_g)[c("nta2020", "category")], by = "nta2020")
map_obj <- ggplot(all_nta) +
  geom_sf(aes(fill = category), colour = "white", linewidth = 0.1) +
  scale_fill_manual(values = setNames(c("#c1272d", "#e7b3a8", "#d9d9d9", "#8fb3cc"), category_levels),
                    na.value = "#f4f4f4", na.translate = FALSE, drop = FALSE, name = NULL) +
  labs(title = "Protected bike lane coverage relative to cyclist casualty risk",
       subtitle = sprintf("NYC neighborhoods (2020 NTAs), weekday daytime casualties %d-%d; grey = not analyzed",
                          min(CRASH_YEARS), max(CRASH_YEARS))) +
  guides(fill = guide_legend(ncol = 2)) +
  theme_void(base_size = 11) + theme(legend.position = "bottom")
saveRDS(map_obj, derived("map_object.rds"))  # restyle by loading this and adding layers/themes

map_obj <- readRDS(derived("map_object.rds"))
ggsave(out("fig_coverage_map.png"), map_obj, width = 8, height = 8.5, dpi = 300, bg = "white")
ggsave(out("fig_coverage_map.pdf"), map_obj, width = 8, height = 8.5, bg = "white")
writeLines(capture.output(sessionInfo()), out("session_info.txt"))


# =============================================================================
# Limitations (keep in mind when reading any result above)
# - No direct bike counts: casualty rates are per daytime person, not per
#   cyclist or per km ridden. Bike commuting share is only a rough proxy for
#   how much cycling happens in an NTA.
# - Weekday daytime only (6:00-18:59); evening and weekend riding is excluded.
# - Association, not causation: lanes are placed where cycling and crashes
#   already are, and one cross-section cannot separate placement from effect.
# - Spatial dependence is not examined. Neighboring NTAs are not
#   independent, which can make standard errors too small and p values too
#   optimistic.
# - Crash locations come from police reports; crashes without usable
#   coordinates are dropped, and injury counts reflect reported injuries only.
# =============================================================================
