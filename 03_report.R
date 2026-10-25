# =============================================================================
# 03_report.R
# Builds output/report.html: one self-contained page with every table and
# figure from 02_analysis.R (images are embedded, so the file can be emailed
# or opened offline). Reads only from data/derived/ and output/.
# =============================================================================

# ---- Packages ---------------------------------------------------------------
pkgs <- c("here", "readr", "dplyr", "jsonlite")
missing_pkgs <- setdiff(pkgs, rownames(installed.packages()))
if (length(missing_pkgs)) install.packages(missing_pkgs, repos = "https://cloud.r-project.org")
invisible(lapply(pkgs, library, character.only = TRUE))
loadNamespace("MASS")  # registers the negative binomial summary methods; without it p values use the wrong test

out     <- function(f) here("output", f)
derived <- function(f) here("data", "derived", f)
if (!file.exists(derived("nta_with_gap.rds"))) stop("Run 02_analysis.R first.", call. = FALSE)

# ---- Inputs -----------------------------------------------------------------
nta    <- readRDS(derived("nta_with_gap.rds")) |> as.data.frame()
itabs  <- readRDS(derived("interaction_tables.rds"))
table1 <- read_csv(out("table1_rate_ratios.csv"), show_col_types = FALSE)
table2 <- read_csv(out("table2_coverage_odds_ratios.csv"), show_col_types = FALSE)
table3 <- read_csv(out("table3_categories.csv"), show_col_types = FALSE)
pull   <- read_csv(here("data", "raw", "pull_log.csv"), show_col_types = FALSE)

# ---- Helpers ----------------------------------------------------------------
esc <- function(x) { x <- gsub("&", "&amp;", x); x <- gsub("<", "&lt;", x); gsub(">", "&gt;", x) }
fmt <- function(x, d = 0) formatC(x, format = "f", digits = d, big.mark = ",")

html_table <- function(df, caption) {
  df[is.na(df)] <- ""
  head <- paste0("<th>", esc(names(df)), "</th>", collapse = "")
  rows <- apply(df, 1, function(r) paste0("<tr>", paste0("<td>", esc(r), "</td>", collapse = ""), "</tr>"))
  sprintf('<div class="table-wrap"><table><caption>%s</caption><thead><tr>%s</tr></thead><tbody>%s</tbody></table></div>',
          caption, head, paste(rows, collapse = ""))
}

embed_png <- function(f, alt) {
  b64 <- base64_enc(readBin(out(f), "raw", file.info(out(f))$size))
  sprintf('<figure class="plate"><img src="data:image/png;base64,%s" alt="%s"></figure>', gsub("\n", "", b64), esc(alt))
}

# ---- Key results, written from the saved models ------------------------------
# Significant estimates are reported with their exact value and p value;
# nonsignificant ones are described without numbers. Nothing here is typed in
# by hand, so the text updates whenever 02_analysis.R is rerun.
m2 <- readRDS(derived("models_section2.rds"))
m4 <- readRDS(derived("models_section4.rds"))
coef_p <- function(model, term) {
  ct <- summary(model)$coefficients
  list(ratio = exp(ct[term, 1]), p = ct[term, ncol(ct)])
}
fmt_p <- function(p) if (p < .001) "p < .001" else sprintf("p = %s", sub("^0", "", sprintf("%.3f", p)))
describe <- function(model, term, label, unit, ratio_name) {
  e <- coef_p(model, term)
  if (e$p >= .05) return(sprintf("%s was not associated with %s.", label, unit))
  sprintf("%s was associated with %s %s (%s %.2f, %s).", label,
          if (e$ratio > 1) "higher" else "lower", unit, ratio_name, e$ratio, fmt_p(e$p))
}
lane_main <- coef_p(m2$model1, "lane10")
lane_sens <- coef_p(m2$model1_sens, "lane10")
hot    <- table3$category == "High need / low coverage (hot spot)"
served <- table3$category == "High need / high coverage"
key_results <- c(
  paste(describe(m2$model1, "lane10", "Each 10 points of protected lane coverage",
                 "weekday daytime cyclist casualty rates", "rate ratio"),
        if (lane_sens$p < .05) sprintf("The association remained after adjusting for the motorist casualty rate (rate ratio %.2f, %s).",
                                       lane_sens$ratio, fmt_p(lane_sens$p))
        else "The association did not remain after adjusting for the motorist casualty rate."),
  paste(describe(m2$model1, "z_poverty", "Higher neighborhood poverty", "casualty rates", "rate ratio per SD"),
        describe(m2$model1, "z_black", "Higher % Black", "casualty rates", "rate ratio per SD"),
        describe(m2$model1, "z_hispanic", "Higher % Hispanic", "casualty rates", "rate ratio per SD")),
  sprintf("The lane association %s with poverty and %s with %% Black.",
          if (itabs$z_poverty$p_interaction < .05) sprintf("differed (%s)", fmt_p(itabs$z_poverty$p_interaction)) else "did not detectably differ",
          if (itabs$z_black$p_interaction < .05) sprintf("differed (%s)", fmt_p(itabs$z_black$p_interaction)) else "did not detectably differ"),
  paste("Net of casualty need:",
        describe(m4$model3b, "z_black", "Higher % Black", "protected coverage", "odds ratio per SD"),
        describe(m4$model3b, "z_hispanic", "Higher % Hispanic", "protected coverage", "odds ratio per SD"),
        describe(m4$model3b, "z_poverty", "Higher poverty", "protected coverage", "odds ratio per SD")),
  sprintf("Hot spot neighborhoods (high need, less coverage than need predicts) averaged %.1f%% Black, %.1f%% Hispanic, and %.1f%% in poverty, compared with %.1f%%, %.1f%%, and %.1f%% in neighborhoods with high need and high coverage.",
          table3$pct_black[hot], table3$pct_hispanic[hot], table3$poverty[hot],
          table3$pct_black[served], table3$pct_hispanic[served], table3$poverty[served])
)
key_html <- paste0("<li>", esc(key_results), "</li>", collapse = "")

# ---- Measures: what each variable is and where it comes from -----------------
cfg <- readRDS(derived("settings.rds"))
window <- sprintf("%s %d:00-%d:59, %d-%d", if (cfg$weekdays_only) "Weekdays" else "All days",
                  cfg$day_start, cfg$day_end - 1, min(cfg$crash_years), max(cfg$crash_years))
acs_span <- sprintf("ACS 5-year %d-%d", cfg$acs_year - 4, cfg$acs_year)
measures <- data.frame(
  Measure = c("Cyclist casualties", "Daytime population", "Protected lane coverage", "Street km",
              "Poverty rate", "% Black", "% Hispanic", "Bike commuters", "Motorist casualty rate",
              "Need", "Coverage gap"),
  Role = c("Outcome (Model 1, 2)", "Offset (exposure)", "Key predictor; outcome of Model 3",
           "Control", "Predictor", "Predictor", "Predictor", "Control", "Control (sensitivity model)",
           "Predictor in Model 3; map axis", "Map axis"),
  Definition = c(
    sprintf("Cyclists injured plus killed in police-reported crashes. %s. Crashes placed in NTAs by their coordinates.", window),
    "Residents minus employed residents plus jobs located in the NTA. Counts workers, not tourists, shoppers, or students.",
    sprintf("Km of protected bike lane (on-street protected lanes and off-street greenways) in place on %s, as a percentage of street km.", format(cfg$lane_asof)),
    "Km of ordinary street centerline (excludes highways, ramps, bridges, paths).",
    "Share of residents (for whom poverty status is determined) with family or individual income below the federal poverty line (survey estimate).",
    "Share of residents who are non-Hispanic Black (survey estimate).",
    "Share of residents who are Hispanic or Latino, any race (survey estimate).",
    "Share of employed residents whose usual way to work is by bicycle. A survey estimate, not a census count, and an incomplete measure of cycling: it describes where cyclists live, not where they ride; it covers commutes only, missing delivery, errand, and recreational riding; and small counts carry wide margins of error (about half of NYC tracts report zero). Used as a rough control, not as exposure.",
    "Motorist casualties per 1,000 daytime population, from crashes with no cyclist casualty, same time window.",
    "Observed cyclist casualties per 1,000 daytime population.",
    "Observed coverage minus coverage predicted from need (Model 3a), in percentage points. Negative = less protection than need predicts."),
  Source = c("NYC Open Data, Motor Vehicle Collisions - Crashes (NYPD)",
             sprintf("%s; LEHD LODES %d", acs_span, cfg$lodes_year),
             "NYC Open Data, NYC DOT Bike Routes; NYC street centerline", "NYC Open Data, street centerline (CSCL)",
             paste(acs_span, "(C17002)"), paste(acs_span, "(B03002)"), paste(acs_span, "(B03002)"),
             paste(acs_span, "(B08301)"), "NYC Open Data, Motor Vehicle Collisions - Crashes", "Derived", "Derived")
)

# ---- Key numbers ------------------------------------------------------------
crash_years <- pull$crash_years[1]
lane_cell   <- table1$`Model 1`[table1$term == "Protected lane coverage (per 10 points)"]
stats <- c(
  "Neighborhoods analyzed"        = fmt(nrow(nta)),
  "Cyclist casualties"            = fmt(sum(nta$casualties)),
  "NTAs with no protected lanes"  = fmt(sum(nta$protected_km == 0)),
  "Median protected coverage"     = paste0(fmt(median(nta$coverage_pct), 1), "%")
)
stat_html <- paste0('<div class="stat"><span class="stat-value">', stats, '</span><span class="stat-label">',
                    names(stats), "</span></div>", collapse = "")

table3_out <- table3 |>
  transmute(Category = category, NTAs = ntas, `% Black` = pct_black, `% Hispanic` = pct_hispanic,
            `Poverty %` = poverty, `Daytime pop (mean)` = fmt(daytime_pop),
            `Casualties per 1,000` = casualties_per_1000, `Coverage %` = coverage_pct)

# ---- Page -------------------------------------------------------------------
page <- paste0('<meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>NYC Bike Lane Coverage</title>
<link rel="preconnect" href="https://fonts.googleapis.com">
<link rel="stylesheet" href="https://fonts.googleapis.com/css2?family=Barlow+Condensed:wght@500;600&family=Source+Sans+3:wght@400;600&family=IBM+Plex+Mono:wght@400;500&display=swap">
<style>
/* Layout: one reading column; tables and figures sit on white plates so the R graphics read in both themes. */
:root {
  --bg: #f3f5f3; --fg: #1b2124; --muted: #56615f; --rule: #d3dad6;
  --lane: #1f7a4d; --hot: #b3262b; --plate: #ffffff;
  --display: "Barlow Condensed", "Arial Narrow", sans-serif;
  --body: "Source Sans 3", "Helvetica Neue", Arial, sans-serif;
  --mono: "IBM Plex Mono", ui-monospace, Menlo, monospace;
}
@media (prefers-color-scheme: dark) { :root:not([data-theme="light"]) {
  --bg: #111615; --fg: #e3e9e6; --muted: #9aa8a3; --rule: #2c3533; --lane: #4cbb82; --hot: #e5595e; --plate: #fbfcfb; color-scheme: dark } }
:root[data-theme="dark"] {
  --bg: #111615; --fg: #e3e9e6; --muted: #9aa8a3; --rule: #2c3533; --lane: #4cbb82; --hot: #e5595e; --plate: #fbfcfb; color-scheme: dark }
body { background: var(--bg); color: var(--fg); font: 400 1.0625rem/1.6 var(--body); margin: 0; }
main { max-width: 60rem; margin: 0 auto; padding-inline: 1rem; padding-block: 2.5rem 4rem; display: grid; gap: 2.75rem; }
header { display: grid; gap: .75rem; }
.eyebrow { font: 500 .75rem/1 var(--mono); letter-spacing: .08em; text-transform: uppercase; color: var(--lane); }
h1, h2 { font-family: var(--display); font-weight: 600; line-height: 1.05; text-wrap: balance; margin: 0; }
h1 { font-size: clamp(2.2rem, 6vw, 3.4rem); }
h2 { font-size: 1.9rem; }
p { margin: 0; max-width: 65ch; }
.lede { color: var(--muted); font-size: 1.125rem; }
/* The divider is a painted bike lane: green band with a dashed white edge line. */
.lane { height: 10px; background: var(--lane); border-radius: 2px;
  background-image: repeating-linear-gradient(90deg, rgba(255,255,255,.85) 0 18px, transparent 18px 30px);
  background-size: 100% 2px; background-repeat: no-repeat; background-position: 0 50%; }
section { display: grid; gap: 1rem; min-width: 0; }
.stats { display: grid; grid-template-columns: repeat(auto-fit, minmax(10.5rem, 1fr)); gap: 1rem; }
.stat { display: grid; gap: .25rem; border-top: 3px solid var(--lane); padding-top: .6rem; }
.stat-value { font: 600 2rem/1 var(--display); font-variant-numeric: tabular-nums; }
.stat-label { font-size: .875rem; color: var(--muted); }
.table-wrap { overflow-x: auto; background: var(--plate); color: #1b2124; border-radius: 4px; padding: .5rem .75rem; }
table { border-collapse: collapse; width: 100%; font: 400 .9rem/1.4 var(--mono); font-variant-numeric: tabular-nums; }
caption { text-align: left; font: 600 .95rem/1.3 var(--body); padding: .5rem 0 .75rem; color: #1b2124; }
th, td { text-align: left; padding: .4rem .75rem .4rem 0; border-bottom: 1px solid #dde3df; white-space: nowrap; }
th { font-weight: 500; color: #56615f; }
td:first-child { font-family: var(--body); white-space: normal; min-width: 14rem; }
.measures td { white-space: normal; font-family: var(--body); min-width: 9rem; }
.measures td:nth-child(3) { min-width: 22rem; }
.plate { margin: 0; background: var(--plate); border-radius: 4px; padding: .5rem; }
.plate img { display: block; width: 100%; height: auto; }
.note { font-size: .9rem; color: var(--muted); border-left: 3px solid var(--rule); padding-left: .9rem; }
.note strong { color: var(--fg); }
ul { margin: 0; padding-left: 1.2rem; max-width: 65ch; display: grid; gap: .4rem; }
footer { font: 400 .8rem/1.5 var(--mono); color: var(--muted); }
</style>
<main>
<header>
  <span class="eyebrow">NYC neighborhoods (2020 NTAs) &middot; weekday daytime, ', crash_years, '</span>
  <h1>Protected bike lanes, cyclist casualties, and coverage gaps</h1>
  <p class="lede">Three questions: do protected lanes, poverty, and race predict cyclist casualty rates; does the lane association vary with poverty or race; and where is protected coverage lower than casualty risk would warrant.</p>
</header>
<div class="stats">', stat_html, '</div>
<div class="lane" role="presentation"></div>

<section>
  <h2>Key results</h2>
  <ul>', key_html, '</ul>
  <p class="note">All results are cross-sectional associations across ', nrow(nta), ' neighborhoods, with no borough fixed effects.</p>
</section>

<section>
  <h2>Measures</h2>
  <p>Every measure is for a 2020 Neighborhood Tabulation Area (NTA). Census tract values are summed to NTAs before percentages are computed. ACS values are sample survey estimates with margins of error, not full counts.</p>',
  sub("<table>", '<table class="measures">', html_table(measures, "Measures used in the models"), fixed = TRUE),
'</section>

<section>
  <h2>1. Casualty rates</h2>
  <p>Negative binomial regression of cyclist casualties (injured plus killed) with an offset for daytime population, so each estimate is a rate ratio. A value of 1.10 means a 10% higher casualty rate per unit; 0.90 means 10% lower. The lane rate ratio per 10 points of coverage is ', esc(lane_cell), '.</p>',
  html_table(table1, "Table 1. Rate ratios (95% CI) for weekday daytime cyclist casualties. * p < .05, ** p < .01, *** p < .001"),
  '<p class="note"><strong>Association, not effect.</strong> Lanes are built where cycling and crashes are already common, and one cross-section cannot separate placement from any protective effect. The second column adds the motorist casualty rate as a control for general traffic danger.</p>
</section>

<section>
  <h2>2. Does the lane association vary?</h2>
  <p>Lane coverage interacted with poverty and with % Black in separate models, since the two are highly correlated. Panel A shows predicted casualties per 1,000 daytime population across lane coverage, at the 10th, 50th, and 90th percentiles of the moderator; panel B shows the rate ratio for 10 more points of coverage across the moderator. Interaction p values: poverty ',
  fmt(itabs$z_poverty$p_interaction, 3), ', % Black ', fmt(itabs$z_black$p_interaction, 3), '.</p>',
  embed_png("fig_interaction_poverty.png", "Interaction of lane coverage and poverty"),
  embed_png("fig_interaction_black.png", "Interaction of lane coverage and percent Black"),
  '<p class="note">A nonsignificant interaction means no detectable difference across about ', nrow(nta), ' neighborhoods, not proof that the association is equal everywhere.</p>
</section>

<section>
  <h2>3. Where coverage falls short</h2>
  <p>Quasibinomial models of protected coverage share, with odds ratios. Model 3a predicts coverage from need (casualties per 1,000 daytime population); its residual is the coverage gap. Model 3b adds poverty and race to ask whether coverage tracks demographics net of need.</p>',
  html_table(table2, "Table 2. Odds ratios (95% CI) for protected lane coverage share. * p < .05, ** p < .01, *** p < .001"),
'</section>

<section>
  <h2>4. Who lives in the gaps</h2>
  <p>NTAs split at the median of need and at the median of the coverage gap from Model 3a. Hot spots have above-median need and less protection than need predicts.</p>',
  embed_png("fig_coverage_map.png", "Map of NYC neighborhoods by need and coverage category"),
  html_table(table3_out, "Table 3. Neighborhood characteristics by category (means)"),
'</section>

<div class="lane" role="presentation"></div>
<section>
  <h2>Limitations</h2>
  <ul>
    <li>No direct bike counts: rates are per daytime person, not per cyclist or km ridden. The bike commute control is an incomplete survey estimate of where cyclists live, not a count of who rides where.</li>
    <li>Weekday daytime only (6:00-18:59).</li>
    <li>Cross-sectional association, not causation.</li>
    <li>Spatial dependence is not examined. Neighboring NTAs are not independent, so standard errors may be too small.</li>
    <li>Crashes without usable coordinates are dropped; injuries are police-reported.</li>
  </ul>
</section>
<footer>Generated ', format(Sys.Date()), ' by 03_report.R from 02_analysis.R outputs. Sources: NYC Open Data (crashes h9gi-nx95, bike routes mzxg-pwib, centerline inkn-q76z, NTAs 9nt8-h7nd), ACS 5-year ', pull$acs_year[1], ', LEHD LODES ', pull$lodes_year[1], '.</footer>
</main>
')

writeLines(page, out("report.html"))
message("Wrote output/report.html (", round(file.info(out("report.html"))$size / 1e6, 1), " MB)")
