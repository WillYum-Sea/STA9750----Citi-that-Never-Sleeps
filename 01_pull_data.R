# =============================================================================
# 01_pull_data.R
# Downloads every input and caches it in data/raw/. Nothing is analyzed here.
# Run from the project folder (the folder holding this file). No API keys are
# needed: NYC data come from the NYC Open Data portal, census data come from
# the Census Bureau's public bulk files.
#
# Each pull loads its cached .rds if it exists, otherwise downloads and saves
# it. Set REFRESH <- TRUE to force fresh downloads. Row counts are printed and
# written to data/raw/pull_log.csv so results can be compared across machines.
# =============================================================================

# ---- Config -----------------------------------------------------------------
CRASH_YEARS <- 2019:2024   # crash window pulled (analysis may use a subset)
ACS_YEAR    <- 2023        # ACS 5-year release (2023 = survey years 2019-2023)
LODES_YEAR  <- 2022        # LEHD LODES job counts (workplace area)
REFRESH     <- FALSE       # TRUE re-downloads everything

NYC_PORTAL   <- "https://data.cityofnewyork.us"
NYC_COUNTIES <- c("005", "047", "061", "081", "085")  # Bronx, Brooklyn, Manhattan, Queens, Staten Island

# ---- Packages ---------------------------------------------------------------
pkgs <- c("here", "sf", "dplyr", "readr", "jsonlite")
missing_pkgs <- setdiff(pkgs, rownames(installed.packages()))
if (length(missing_pkgs)) install.packages(missing_pkgs, repos = "https://cloud.r-project.org")
invisible(lapply(pkgs, library, character.only = TRUE))
options(timeout = 1800)  # large census files can take a few minutes

raw_dir <- here("data", "raw")
for (d in c(raw_dir, here("data", "derived"), here("output"))) dir.create(d, recursive = TRUE, showWarnings = FALSE)

# ---- Helpers ----------------------------------------------------------------

# Check a portal dataset against its live metadata before downloading it:
# the dataset ID must resolve to the expected name, and every column the
# analysis uses must exist. Stops with a plain message if not.
check_portal_dataset <- function(id, expected_name, needed_cols) {
  meta <- tryCatch(fromJSON(sprintf("%s/api/views/%s.json", NYC_PORTAL, id)),
                   error = function(e) stop("Could not reach NYC Open Data dataset ", id,
                                            ". Check the internet connection or whether the ID has changed.", call. = FALSE))
  if (!identical(meta$name, expected_name))
    stop(sprintf("Dataset %s is now named '%s', expected '%s'. Confirm it is still the right dataset.",
                 id, meta$name, expected_name), call. = FALSE)
  absent <- setdiff(needed_cols, meta$columns$fieldName)
  if (length(absent))
    stop(sprintf("Dataset %s is missing column(s): %s", id, paste(absent, collapse = ", ")), call. = FALSE)
  message("Verified: ", expected_name, " (", id, ")")
}

# Download a portal dataset in pages of 50,000 rows. Filters ($where) and
# column choices ($select) run on the server, so only needed rows arrive.
# fmt = "csv" returns a data frame, fmt = "geojson" returns an sf object.
portal_get <- function(id, select = NULL, where = NULL, order = ":id", fmt = c("csv", "geojson")) {
  fmt <- match.arg(fmt)
  page_size <- 50000
  pages <- list()
  offset <- 0
  repeat {
    query <- c(`$select` = select, `$where` = where, `$order` = order,
               `$limit` = page_size, `$offset` = offset)
    url <- sprintf("%s/resource/%s.%s?%s", NYC_PORTAL, id, fmt,
                   paste(names(query), vapply(query, URLencode, "", reserved = TRUE), sep = "=", collapse = "&"))
    tmp <- tempfile(fileext = paste0(".", fmt))
    # The portal occasionally times out on large pages, so retry a few times.
    for (attempt in 1:4) {
      ok <- tryCatch(download.file(url, tmp, quiet = TRUE, mode = "wb"), error = function(e) 1, warning = function(w) 1)
      if (ok == 0) break
      if (attempt == 4) stop("NYC Open Data request kept failing: ", url, call. = FALSE)
      Sys.sleep(10 * attempt)
    }
    page <- if (fmt == "csv") read_csv(tmp, col_types = cols(.default = "c"), progress = FALSE)
            else st_read(tmp, quiet = TRUE)
    pages[[length(pages) + 1]] <- page
    if (nrow(page) < page_size) break
    offset <- offset + page_size
  }
  bind_rows(pages)
}

# Load from cache, or run the download code and cache the result.
cached <- function(name, download_fn) {
  path <- file.path(raw_dir, paste0(name, ".rds"))
  if (file.exists(path) && !REFRESH) return(readRDS(path))
  obj <- download_fn()
  saveRDS(obj, path)
  obj
}

pull_log <- list()
log_rows <- function(name, n, note = "") {
  message(sprintf("  %-22s %9s rows %s", name, format(n, big.mark = ","), note))
  pull_log[[name]] <<- data.frame(dataset = name, rows = n, note = note, pulled = format(Sys.Date()))
}

# ---- 1. 2020 NTA boundaries (NYC Planning) ----------------------------------
nta <- cached("nta_boundaries", function() {
  check_portal_dataset("9nt8-h7nd", "2020 Neighborhood Tabulation Areas (NTAs)",
                       c("nta2020", "ntaname", "ntatype", "boroname", "the_geom"))
  portal_get("9nt8-h7nd", fmt = "geojson")
})
log_rows("nta_boundaries", nrow(nta))

# ---- 2. Tract-to-NTA equivalency (NYC Planning) -----------------------------
tract_nta <- cached("tract_nta_equiv", function() {
  check_portal_dataset("hm78-6dwm", "2020 Census Tracts to 2020 NTAs and CDTAs Equivalency",
                       c("geoid", "ntacode"))
  portal_get("hm78-6dwm", select = "geoid, ntacode")
})
log_rows("tract_nta_equiv", nrow(tract_nta))

# ---- 3. Motor Vehicle Collisions - Crashes (NYPD via NYC Open Data) --------
# Server-side filter: crash window, and only crashes with at least one cyclist
# or motorist injured or killed (the only crashes the analysis counts).
# Weekday and hour filters are applied later in 02, so they can change without
# re-downloading.
crashes <- cached("crashes", function() {
  check_portal_dataset("h9gi-nx95", "Motor Vehicle Collisions - Crashes",
                       c("collision_id", "crash_date", "crash_time", "latitude", "longitude",
                         "number_of_cyclist_injured", "number_of_cyclist_killed",
                         "number_of_motorist_injured", "number_of_motorist_killed"))
  # One request series per year keeps each query small enough for the server.
  bind_rows(lapply(CRASH_YEARS, function(yr) {
    message("  crashes ", yr, " ...")
    where <- sprintf(paste(
      "crash_date between '%d-01-01T00:00:00' and '%d-12-31T23:59:59' and",
      "(number_of_cyclist_injured > 0 or number_of_cyclist_killed > 0 or",
      "number_of_motorist_injured > 0 or number_of_motorist_killed > 0)"), yr, yr)
    portal_get("h9gi-nx95", where = where, order = "collision_id", select = paste(
      "collision_id, crash_date, crash_time, latitude, longitude,",
      "number_of_cyclist_injured, number_of_cyclist_killed,",
      "number_of_motorist_injured, number_of_motorist_killed"))
  }))
})
lat <- suppressWarnings(as.numeric(crashes$latitude))
no_coords <- sum(is.na(lat) | lat == 0)
log_rows("crashes", nrow(crashes),
         sprintf("(%s lack coordinates and will be dropped in 02)", format(no_coords, big.mark = ",")))

# ---- 4. NYC DOT bike routes -------------------------------------------------
# All segments are pulled, current and retired, so 02 can rebuild the network
# as it stood on any date. Protected segments are picked out in 02.
bike <- cached("bike_routes", function() {
  check_portal_dataset("mzxg-pwib", "New York City Bike Routes",
                       c("the_geom", "status", "facilitycl", "ft_facilit", "tf_facilit",
                         "ft2facilit", "tf2facilit", "onoffst", "instdate", "ret_date"))
  portal_get("mzxg-pwib", fmt = "geojson", select = paste(
    "the_geom, segmentid, status, facilitycl, ft_facilit, tf_facilit,",
    "ft2facilit, tf2facilit, onoffst, instdate, ret_date"))
})
log_rows("bike_routes", nrow(bike))
message("  Facility class counts (I = off-street path, II = lane, III = route, L = link):")
print(table(facility_class = bike$facilitycl, useNA = "ifany"))
message("  Direction-level facility types (a segment is 'protected' in 02 if any is 'Protected'):")
print(sort(table(c(bike$ft_facilit, bike$tf_facilit), useNA = "ifany"), decreasing = TRUE))

# ---- 5. Street centerline (NYC Planning / DoITT CSCL) -----------------------
# Only ordinary streets (rw_type = 1) are kept, server side. Highways, ramps,
# bridges, tunnels, paths, and driveways are excluded from street km.
streets <- cached("street_centerline", function() {
  check_portal_dataset("inkn-q76z", "Centerline", c("the_geom", "rw_type", "physicalid"))
  portal_get("inkn-q76z", fmt = "geojson", select = "the_geom, physicalid, rw_type",
             where = "rw_type = '1'")
})
log_rows("street_centerline", nrow(streets))

# ---- 6. ACS 5-year tract data (Census Bureau bulk summary files) -----------
# The Census API now requires a key, so this reads the public table-based
# summary files instead. Each file covers the whole country (40-120 MB); only
# NYC tracts are kept. Tables and cells used:
#   B01003_E001  total population
#   B08301_E001  workers 16+, B08301_E018 workers who bike to work
#   B03002_E001  total, _E004 non-Hispanic Black, _E012 Hispanic or Latino
#   C17002_E001  poverty universe, _E002 + _E003 income below the poverty line
#   B23025_E004  employed civilians 16+
acs <- cached("acs_tracts", function() {
  cells <- list(b01003 = "B01003_E001",
                b08301 = c("B08301_E001", "B08301_E018"),
                b03002 = c("B03002_E001", "B03002_E004", "B03002_E012"),
                c17002 = c("C17002_E001", "C17002_E002", "C17002_E003"),
                b23025 = "B23025_E004")
  nyc_tract_ids <- paste0("1400000US36", NYC_COUNTIES)
  tabs <- lapply(names(cells), function(tab) {
    url <- sprintf("https://www2.census.gov/programs-surveys/acs/summary_file/%d/table-based-SF/data/5YRData/acsdt5y%d-%s.dat",
                   ACS_YEAR, ACS_YEAR, tab)
    message("  downloading ACS table ", toupper(tab), " ...")
    tmp <- tempfile(fileext = ".dat")
    ok <- tryCatch(download.file(url, tmp, quiet = TRUE, mode = "wb"), error = function(e) 1)
    if (ok != 0) stop("Could not download ", url, ". Check ACS_YEAR; the Census file layout may have changed.", call. = FALSE)
    d <- read_delim(tmp, delim = "|", col_types = cols(.default = "c"), progress = FALSE)
    unlink(tmp)
    absent <- setdiff(cells[[tab]], names(d))
    if (length(absent)) stop("ACS table ", tab, " lacks column(s): ", paste(absent, collapse = ", "), call. = FALSE)
    d |>
      filter(substr(GEO_ID, 1, 14) %in% nyc_tract_ids) |>
      transmute(geoid = sub("^1400000US", "", GEO_ID), across(all_of(cells[[tab]]), as.numeric))
  })
  Reduce(function(a, b) full_join(a, b, by = "geoid"), tabs)
})
log_rows("acs_tracts", nrow(acs))

# ---- 7. LEHD LODES jobs by workplace tract ----------------------------------
# Workplace Area Characteristics, all jobs (S000, JT00). Block counts are
# summed to tracts (first 11 digits of the block code), NYC counties only.
lodes <- cached("lodes_tracts", function() {
  url <- sprintf("https://lehd.ces.census.gov/data/lodes/LODES8/ny/wac/ny_wac_S000_JT00_%d.csv.gz", LODES_YEAR)
  tmp <- tempfile(fileext = ".csv.gz")
  ok <- tryCatch(download.file(url, tmp, quiet = TRUE, mode = "wb"), error = function(e) 1)
  if (ok != 0) stop("Could not download ", url, ". Check LODES_YEAR.", call. = FALSE)
  read_csv(tmp, col_types = cols(w_geocode = "c", C000 = "d", .default = "-"), progress = FALSE) |>
    mutate(geoid = substr(w_geocode, 1, 11)) |>
    filter(substr(geoid, 3, 5) %in% NYC_COUNTIES) |>
    group_by(geoid) |>
    summarise(jobs = sum(C000), .groups = "drop")
})
log_rows("lodes_tracts", nrow(lodes))

# ---- Save the pull log -------------------------------------------------------
log_df <- bind_rows(pull_log) |>
  mutate(crash_years = paste(range(CRASH_YEARS), collapse = "-"), acs_year = ACS_YEAR, lodes_year = LODES_YEAR)
write_csv(log_df, file.path(raw_dir, "pull_log.csv"))
message("Done. Row counts saved to data/raw/pull_log.csv")
