## Refusals, warnings and edge cases of the Dynamic Fire calibration helpers. The happy paths are in
## test-calibrate_dynamic_fire.R; the shared fixtures in helper-calibration-fixtures.R.

## ---- pre-flight: one case per refusal or warning ----------------------------------------------

## Run the pre-flight on the default config and payload with `cfg` and `primary` merged in
## (utils::modifyList(), so a NULL removes an element).
.preflight_with <- function(
  cfg = list(),
  primary = list(),
  observed = list(),
  scratch_root = withr::local_tempdir(.local_envir = parent.frame())
) {
  obs <- .make_min_observed()
  obs$primary <- utils::modifyList(obs$primary, primary)
  obs <- utils::modifyList(obs, observed)
  .preflight_calibrate(
    cfg = utils::modifyList(.make_default_cfg(), cfg),
    par_names = .searchable_par_names(),
    template_dir = .make_min_template_dir(),
    observed = obs,
    scratch_root = scratch_root
  )
}

preflight_errors <- list(
  list(
    what = "an itermax below 1",
    cfg = list(itermax = 0L),
    regexp = "cfg\\$itermax must be >= 1; got 0"
  ),
  list(
    what = "an n_reps below 1",
    cfg = list(n_reps = 0L),
    regexp = "cfg\\$n_reps must be >= 1; got 0"
  ),
  list(
    what = "an unknown simulator",
    cfg = list(simulator = "sortie"),
    regexp = "Unknown simulator: sortie"
  ),
  list(
    what = "a payload missing a required field",
    primary = list(lambda_obs = NULL),
    regexp = "observed\\$primary is missing required fields: lambda_obs"
  ),
  list(
    what = "a lambda_obs that is not a numeric scalar",
    primary = list(lambda_obs = c(8, 9)),
    regexp = "lambda_obs must be a numeric scalar"
  ),
  list(
    what = "a lambda_obs given as text",
    primary = list(lambda_obs = "8.23"),
    regexp = "lambda_obs must be a numeric scalar"
  ),
  list(
    what = "per-cell severity scoring without the per-class counts",
    cfg = list(severity_weighting = "cell"),
    regexp = "severity_weighting is \"cell\".*by_class is not TRUE"
  ),
  list(
    what = "per-cell severity scoring with by_class switched off",
    cfg = list(severity_weighting = "cell", parse_options = list(by_class = FALSE)),
    regexp = "by_class is not TRUE"
  ),
  list(
    what = "an unknown severity weighting",
    cfg = list(severity_weighting = "fire"),
    regexp = "should be one of"
  )
)

for (case in preflight_errors) {
  test_that(paste("pre-flight refuses", case$what), {
    expect_error(
      .preflight_with(cfg = case$cfg %||% list(), primary = case$primary %||% list()),
      case$regexp
    )
  })
}

test_that("pre-flight accepts per-cell severity scoring once by_class is on", {
  expect_true(.preflight_with(
    cfg = list(severity_weighting = "cell", parse_options = list(by_class = TRUE))
  ))
})

preflight_warnings <- list(
  list(
    what = "area_fuel is weighted but the payload has no area by fuel",
    cfg = list(weights = c(count = 1, size = 1, area_fuel = 1)),
    regexp = "area_fuel'\\] > 0 but the observed payload is missing area_by_fuel_ha"
  ),
  list(
    what = "area_burned is weighted but the payload has no fire sizes",
    cfg = list(weights = c(count = 1, area_burned = 1)),
    primary = list(fire_sizes_ha = numeric(0)),
    observed = list(pixel_area_ha = 1),
    regexp = "fire_sizes_ha is empty"
  ),
  list(
    what = "area_burned is weighted but the payload has no cell area",
    cfg = list(weights = c(count = 1, area_burned = 1)),
    regexp = "observed\\$pixel_area_ha is NULL"
  )
)

for (case in preflight_warnings) {
  test_that(paste("pre-flight warns when", case$what), {
    expect_warning(
      res <- .preflight_with(
        cfg = case$cfg %||% list(),
        primary = case$primary %||% list(),
        observed = case$observed %||% list()
      ),
      case$regexp
    )
    ## a warning, not a refusal: the search can still run
    expect_true(res)
  })
}

test_that("pre-flight refuses a scratch root that does not exist", {
  missing_root <- fs::path(withr::local_tempdir(), "not-there")
  expect_error(.preflight_with(scratch_root = missing_root), "scratch_root does not exist")
})

test_that("pre-flight refuses a scratch root it cannot write to", {
  skip_on_os("windows")
  ro <- withr::local_tempdir()
  fs::file_chmod(ro, "a-w")
  withr::defer(fs::file_chmod(ro, "u+w"))
  skip_if(file.access(ro, 2L) == 0L, "the directory is still writable (running as root?)")
  ## R warns that it cannot open the probe file before the pre-flight turns that into its error
  expect_error(suppressWarnings(.preflight_with(scratch_root = ro)), "scratch_root is not writable")
})

test_that("pre-flight refuses LANDIS-II run locally when no console can be found", {
  local_mocked_bindings(landis_find = function(...) NULL)
  expect_error(
    .preflight_with(cfg = list(simulator = "landis", method = "local")),
    "landis_find\\(\\) did not .*return a usable Landis.Console.dll path"
  )
})

test_that("pre-flight refuses LANDIS-II in Docker when the docker CLI cannot run", {
  skip_on_os("windows")
  ## An empty PATH: the shell finds no `docker`, so `docker version` exits non-zero without
  ## touching any daemon.
  withr::local_envvar(PATH = withr::local_tempdir())
  expect_error(
    .preflight_with(cfg = list(simulator = "landis", method = "docker")),
    "`docker version` failed"
  )
})

test_that("pre-flight falls back to the platform's run method when none is configured", {
  skip_on_os("windows")
  withr::local_options(landisutils.run.method = NULL)
  withr::local_envvar(PATH = withr::local_tempdir())
  ## no cfg$method and no option: Docker on this platform, so the Docker check is the one that runs
  expect_error(
    .preflight_with(cfg = list(simulator = "landis", method = NULL)),
    "`docker version` failed"
  )
})

## ---- small parsers and guards -----------------------------------------------------------------

test_that("an ignition rate that is not a number cannot be scaled", {
  expect_error(
    .scale_num_fires(c(0.5, NA), 2),
    "cannot scale an ignition rate that is not a number"
  )
  expect_equal(.scale_num_fires(c(0.5, 4), 2), c(1, 8))
})

test_that("the cell area needs a scenario.txt with exactly one numeric CellLength", {
  dir <- withr::local_tempdir()
  expect_error(.scenario_pixel_area_ha(dir), "scenario.txt not found")

  writeLines(c("LandisData  \"Scenario\"", "CellLength    abc"), fs::path(dir, "scenario.txt"))
  expect_error(.scenario_pixel_area_ha(dir), "Expected one numeric CellLength")

  writeLines(c("CellLength    100", "CellLength    200"), fs::path(dir, "scenario.txt"))
  expect_error(.scenario_pixel_area_ha(dir), "Expected one numeric CellLength")

  writeLines("CellLength    0", fs::path(dir, "scenario.txt"))
  expect_error(.scenario_pixel_area_ha(dir), "Expected one numeric CellLength")
})

test_that(".mem_limit_to_gb() reads each unit docker --memory accepts, as docker does", {
  ## A bare number is bytes, as docker reads it.
  expect_equal(.mem_limit_to_gb("12"), 12 / 1024^3)
  expect_equal(.mem_limit_to_gb(as.character(2 * 1024^3)), 2)
  expect_equal(.mem_limit_to_gb("1073741824b"), 1)
  expect_equal(.mem_limit_to_gb("1024k"), 1 / 1024)
  expect_equal(.mem_limit_to_gb("1048576KB"), 1)
  expect_equal(.mem_limit_to_gb("2048mib"), 2)
  expect_equal(.mem_limit_to_gb("1536M"), 1.5)
  expect_equal(.mem_limit_to_gb("3gb"), 3)
  expect_equal(.mem_limit_to_gb("1.5G"), 1.5)
  expect_equal(.mem_limit_to_gb(" 8 g "), 8)
  ## Inf is the pool's "no limit"
  expect_identical(.mem_limit_to_gb(Inf), Inf)
})

test_that(".mem_limit_to_gb() refuses a unit docker --memory does not accept", {
  for (x in c("8x", "8 gigs", "2t", "8gg", "g", "1e9", "-8g", "8g8")) {
    expect_error(.mem_limit_to_gb(x), "mem_limit", info = x)
  }
})

test_that("fire_cohort_mortality() refuses a ground-fire share of the wrong type or length", {
  tab <- defaultFireDamageTable()
  expect_error(
    fire_cohort_mortality(c(1, 2), c(10, 20), 100, 1, tab, ground_fire_kill = "0.5"),
    "`ground_fire_kill` must be numeric"
  )
  expect_error(
    fire_cohort_mortality(c(1, 2, 3), c(10, 20, 30), 100, 1, tab, ground_fire_kill = c(0.1, 0.2)),
    "must have length 1 or the length of `severity` \\(3\\)"
  )
})

test_that(".read_fire_damage_table() skips malformed rows and stops at the next keyword", {
  f <- withr::local_tempfile(fileext = ".txt")
  writeLines(
    c(
      "FireDamageTable",
      ">> Cohort Age      FireSeverity -",
      "10%", ## one field: skipped
      "20%    abc", ## no difference: skipped
      "85%    0",
      "50%    -1",
      "MapNames    fire/severity-{timestep}.tif", ## a keyword ends the table
      "100%    2"
    ),
    f
  )
  expect_equal(.read_fire_damage_table(f), list(pct = c(50, 85), diff = c(-1, 0)))
})

test_that(".read_fuel_type_table() skips malformed rows and is NULL for a table with none", {
  f <- withr::local_tempfile(fileext = ".txt")
  writeLines(
    c(
      "FuelTypeTable",
      ">> Index Base Surface",
      "1    Conifer", ## two fields: skipped
      "2a    Conifer    C2", ## no integer index: skipped
      "3    Conifer    C3    1.0",
      "SeverityCalibrationFactor    1", ## a keyword ends the table
      "4    Open    O1a"
    ),
    f
  )
  expect_equal(.read_fuel_type_table(f), data.frame(Index = 3L, Base = "Conifer", Surface = "C3"))

  writeLines(c("FuelTypeTable", ">> Index Base Surface", ""), f)
  expect_null(.read_fuel_type_table(f))
})

test_that(".read_burned_area_by_fuel() is NULL with no fire directory or no burned cell", {
  expect_null(.read_burned_area_by_fuel(withr::local_tempdir(), pixel_area_ha = 1))

  dir <- withr::local_tempdir()
  fs::dir_create(fs::path(dir, "fire"))
  r <- terra::rast(nrows = 1, ncols = 3, xmin = 0, xmax = 3, ymin = 0, ymax = 1)
  ## inactive, then active but unburned: nothing burned on this timestep
  terra::values(r) <- c(0L, 1L, 1L)
  terra::writeRaster(r, fs::path(dir, "fire", "severity-1.tif"), datatype = "INT2S")
  terra::values(r) <- c(0L, 6L, 6L)
  terra::writeRaster(r, fs::path(dir, "fire", "FuelType-1.tif"), datatype = "INT2S")
  expect_null(.read_burned_area_by_fuel(dir, pixel_area_ha = 1))
})

## ---- parse_dynamic_fire_logs() ----------------------------------------------------------------

## A replicate directory holding the sample logs, with the event log's lines passed through `edit`.
.sample_log_rep <- function(edit = identity, env = parent.frame()) {
  rep_dir <- withr::local_tempdir(.local_envir = env)
  fs::dir_create(fs::path(rep_dir, "fire"))
  ev <- readLines(system.file(
    "testdata",
    "dynamic-fire-event-log-sample.csv",
    package = "landisutils"
  ))
  writeLines(edit(ev), fs::path(rep_dir, "fire", "dynamic-fire-event-log.csv"))
  fs::file_copy(
    system.file("testdata", "dynamic-fire-summary-log-sample.csv", package = "landisutils"),
    fs::path(rep_dir, "fire", "dynamic-fire-summary-log.csv")
  )
  rep_dir
}

test_that("parse_dynamic_fire_logs() refuses an event log without SitesChecked or DamagedSites", {
  rep_dir <- .sample_log_rep(function(ev) sub("DamagedSites", "Damaged", ev, fixed = TRUE))
  expect_error(parse_dynamic_fire_logs(rep_dir), "lacks SitesChecked or DamagedSites")
})

test_that("parse_dynamic_fire_logs() flags every event when the first fits neither relation", {
  ## DamagedSites is SitesChecked + 3 on the first event, so no relation can be taken from it.
  rep_dir <- .sample_log_rep(function(ev) {
    ev[2] <- sub(", 4.397769516728625, 538,", ", 4.397769516728625, 540,", ev[2], fixed = TRUE)
    ev
  })
  expect_warning(
    parse_dynamic_fire_logs(rep_dir),
    "consistently on 4 of 4 events \\(first at row 1\\)"
  )
})

## ---- patch_fire_config() refusals --------------------------------------------------------------

patch_errors <- list(
  list(
    what = "no SeverityCalibrationFactor line",
    edit = function(ln) ln[-1L],
    par = c(SeverityCalibrationFactor = 1.5),
    regexp = "Expected exactly one SeverityCalibrationFactor line .*\\(found 0\\)"
  ),
  list(
    what = "two SeverityCalibrationFactor lines",
    edit = function(ln) c(ln[1L], ln),
    par = c(SeverityCalibrationFactor = 1.5),
    regexp = "\\(found 2\\)"
  ),
  list(
    what = "no FireSizesTable",
    edit = function(ln) ln[!grepl("Fire Sizes", ln)],
    par = c(SumHiProp = 0.2),
    regexp = "Could not locate FireSizesTable header"
  ),
  list(
    what = "no FuelTypeTable",
    edit = function(ln) ln[ln != "FuelTypeTable"],
    par = c(SumHiProp = 0.2),
    regexp = "Could not locate FuelTypeTable header"
  ),
  list(
    what = "no FireDamageTable for a damage-age multiplier",
    edit = identity,
    par = c(DamageAgeMultiplier = 0.8),
    regexp = "Expected exactly one FireDamageTable header .*\\(found 0\\)"
  ),
  list(
    what = "a FireDamageTable without rows",
    edit = function(ln) c(ln, "", "FireDamageTable", ">> Cohort Age   FireSeverity", ""),
    par = c(DamageAgeMultiplier = 0.8),
    regexp = "FireDamageTable in .* has no data rows"
  )
)

for (case in patch_errors) {
  test_that(paste("patch_fire_config() refuses a config with", case$what), {
    d <- .mini_fire_txt(withr::local_tempdir())
    f <- fs::path(d, "dynamic-fire.txt")
    writeLines(case$edit(readLines(f)), f)
    before <- readLines(f)
    expect_error(patch_fire_config(d, case$par), case$regexp)
    ## nothing is written until every section has been patched
    expect_identical(readLines(f), before)
  })
}

test_that("patch_fire_config() refuses a trial directory without dynamic-fire.txt", {
  expect_error(
    patch_fire_config(withr::local_tempdir(), c(SumHiProp = 0.2)),
    "dynamic-fire.txt not found"
  )
})

## ---- per-zone count term ----------------------------------------------------------------------

## One calibrated zone `A` recorded over `length(n)` years.
.one_zone_observed <- function(n, sizes, ...) {
  list(
    zones = list(
      A = list(
        calibrated = TRUE,
        lambda_obs = sum(n) / length(n),
        n_fires_by_year = tibble::tibble(year = seq_along(n), n = as.integer(n)),
        fire_sizes_ha = sizes
      )
    ),
    zone_weights = c(A = 1),
    ...
  )
}

test_that("zone scoring refuses replicates whose events carry no fire region", {
  reps <- list(list(
    n_fires_by_year = tibble::tibble(year = 0:2, n_fires = c(0L, 1L, 1L)),
    events = tibble::tibble(year = 1:2, sites = c(3L, 3L))
  ))
  expect_error(
    .zone_loss_table(reps, .one_zone_observed(c(1, 1), c(3, 3))),
    "replicate\\(s\\) 1 carry events without a fire region"
  )
})

test_that("zone scoring takes a fire-free replicate as zero fires and applies the size floor", {
  observed <- .one_zone_observed(3, c(0.5, 2, 10), pixel_area_ha = 0.5, min_size_ha = 1)
  reps <- list(
    list(
      n_fires_by_year = tibble::tibble(year = 0:2, n_fires = c(0L, 2L, 1L)),
      ## 1, 4 and 20 cells of 0.5 ha
      events = tibble::tibble(eco = "A", year = c(1L, 1L, 2L), sites = c(1L, 4L, 20L))
    ),
    list(n_fires_by_year = tibble::tibble(year = 0:2, n_fires = 0L), events = NULL)
  )
  z <- .zone_loss_table(reps, observed)

  ## 3 fires over 2 scored years in one replicate, none in the other
  expect_equal(z$sim_rate, 0.75)
  ## a one-year record has no sd, so the Poisson floor sqrt(lambda) applies
  expect_equal(z$count_sd, sqrt(3))
  expect_equal(z$count_term, abs(0.75 - 3) / sqrt(3))
  ## the 0.5 ha fire is under the 1 ha floor on both sides
  expect_equal(z$sim_n, 2L)
  expect_equal(z$obs_n, 2L)
  expect_equal(c(z$sim_mean, z$obs_mean), c(6, 6))
})

## ---- area-by-fuel and severity terms when nothing usable burned ------------------------------

.events <- function(init_fuel = integer(0), sites = integer(0), mean_severity = numeric(0)) {
  tibble::tibble(
    year = rep(1L, length(sites)),
    init_fuel = as.integer(init_fuel),
    sites = as.integer(sites),
    mean_severity = as.numeric(mean_severity)
  )
}

test_that("the area-by-fuel term gives the no-fire penalty when nothing it can score burned", {
  observed <- list(
    primary = list(area_by_fuel_ha = tibble::tibble(base = "Conifer", area_ha = 10)),
    pixel_area_ha = 1
  )
  no_fire <- list(events = .events(), area_by_fuel_ha = NULL)
  ## cell attribution, but every replicate is fire-free
  expect_identical(.chi_sq_area_by_fuel(list(no_fire, no_fire), observed$primary, observed), 1.0)
  ## cell attribution where every burned cell has no base fuel type
  no_base <- list(
    events = .events(1L, 3L, 2),
    area_by_fuel_ha = tibble::tibble(
      fuel_code = 1L,
      fuel_index = 0L,
      base = NA_character_,
      cells = 3L,
      area_ha = 3
    )
  )
  expect_identical(.chi_sq_area_by_fuel(list(no_base), observed$primary, observed), 1.0)
  ## event attribution (no area_by_fuel_ha) where every fire started on fuel index 0
  index0 <- list(events = .events(0L, 3L, 2), area_by_fuel_ha = NULL)
  expect_identical(.chi_sq_area_by_fuel(list(index0, no_fire), observed$primary, observed), 1.0)
})

test_that("the area-by-fuel term stays finite when neither side has any area", {
  observed <- list(
    primary = list(area_by_fuel_ha = tibble::tibble(base = "Conifer", area_ha = 0)),
    pixel_area_ha = 1
  )
  ## a Conifer (index 1) fire of no cells, against an observed record of no area
  zero <- list(events = .events(1L, 0L, 2), area_by_fuel_ha = NULL)
  ## both sides are all-zero, so only the smoothing remains: one bin of alpha / (1 + alpha)
  expect_equal(.chi_sq_area_by_fuel(list(zero), observed$primary, observed), 0.01 / 1.01)
})

test_that("the severity term gives the no-fire penalty when nothing burned, by any weighting", {
  obs <- default_severity_prior_sturtevant2009()
  none <- list(events = .events())
  no_area <- list(events = .events(c(1L, 1L), c(0L, 0L), c(2, 4)))
  no_cells <- list(
    events = .events(),
    overstory_mortality = list(by_class = tibble::tibble(class = 3L, cells = 0L))
  )
  expect_identical(.chi_sq_severity(list(none, none), obs, "event"), 1.0)
  expect_identical(.chi_sq_severity(list(none, no_area), obs, "area"), 1.0)
  expect_identical(.chi_sq_severity(list(no_cells), obs, "cell"), 1.0)
})

test_that("the severity term ignores a fire-free replicate among ones that burned", {
  obs <- default_severity_prior_sturtevant2009()
  none <- list(events = .events())
  burned <- list(events = .events(c(1L, 1L, 1L), c(2L, 5L, 9L), c(1, 3, 5)))
  for (w in c("event", "area")) {
    expect_equal(
      .chi_sq_severity(list(burned, none), obs, w),
      .chi_sq_severity(list(burned), obs, w)
    )
  }
})

test_that("the mortality term contributes 0 when no replicate measured mortality", {
  reps <- list(
    list(overstory_mortality = NULL),
    list(overstory_mortality = list(burned_cells = 0L, high_cells = 0L, share = NA_real_))
  )
  obs <- list(primary = list(lambda_obs = 1, n_fires_by_year = NULL, mortality_share = 0.25))
  w <- c(count = 0, size = 0, size_tail = 0, area_fuel = 0, severity = 0, mortality = 1)
  expect_equal(loss_from_stats(reps, obs, weights = w)$components[["mortality"]], 0)
})

## ---- observed targets -------------------------------------------------------------------------

test_that("observed_fire_sizes() reads the point index from an older terra's `ID` column", {
  crs <- "EPSG:3005"
  pts <- terra::vect(
    data.frame(x = c(50, 5000), y = c(50, 5000), YEAR = 2010L, SIZE_HA = c(2, 3)),
    geom = c("x", "y"),
    crs = crs
  )
  poly <- terra::vect("POLYGON ((0 0, 100 0, 100 100, 0 100, 0 0))", crs = crs)
  poly$YEAR <- 2010L
  poly$SIZE_HA <- 40
  ## terra before 1.7-29 named the point index `ID`, not `id.y`
  local_mocked_bindings(
    extract = function(x, y, ...) {
      data.frame(ID = 1L, YEAR = 2010L, SIZE_HA = 40, .poly_row = 1L)
    },
    .package = "terra"
  )
  expect_equal(observed_fire_sizes(pts, poly), c(3, 40))
})

test_that("observed_fire_sizes() keeps the points' own sizes when the overlay fails", {
  pts <- terra::vect(
    data.frame(x = c(50, 5000), y = c(50, 5000), YEAR = 2010L, SIZE_HA = c(2, 3)),
    geom = c("x", "y"),
    crs = "EPSG:3005"
  )
  poly <- terra::vect("POLYGON ((0 0, 100 0, 100 100, 0 100, 0 0))", crs = "EPSG:3005")
  poly$YEAR <- 2010L
  poly$SIZE_HA <- 40
  local_mocked_bindings(extract = function(...) stop("overlay failed"), .package = "terra")
  expect_equal(observed_fire_sizes(pts, poly), c(2, 3))
})

test_that("a labelled fuel raster refuses a burned code its category table does not label", {
  expect_error(
    .check_observed_fuel_codes(
      c("1", "7"),
      fuel_code_to_base = c("1" = "Conifer"),
      fuel_code_labels = c("1" = "C-2"),
      fuel_label_to_base = c("C-2" = "Conifer")
    ),
    "code\\(s\\) 7 that its category table does not label"
  )
})

test_that("zone blocks need the zone field on the ignition points", {
  pts <- terra::vect(
    data.frame(x = 50, y = 50, YEAR = 2010L, SIZE_HA = 2),
    geom = c("x", "y"),
    crs = "EPSG:3005"
  )
  zones <- data.frame(EcoCode = 1L, EcoName = "A", calibrated = TRUE)
  expect_error(
    .observed_zone_blocks(pts, NULL, zones, "EcoCode", 2010L, 0, ignitions = pts),
    "`primary_points` has no `EcoCode` column"
  )
})

test_that("save_observed_fire_targets() summarises a secondary region, without area by fuel", {
  r <- terra::rast(nrows = 5, ncols = 5, xmin = 0, xmax = 500, ymin = 0, ymax = 500)
  terra::values(r) <- 2L
  pts <- terra::vect(
    data.frame(lon = 250, lat = 250, YEAR = 2010L, SIZE_HA = 5),
    geom = c("lon", "lat"),
    crs = terra::crs(r)
  )
  sec <- terra::vect(
    data.frame(lon = c(100, 400), lat = c(100, 400), YEAR = c(2010L, 2011L), SIZE_HA = c(8, 1.5)),
    geom = c("lon", "lat"),
    crs = terra::crs(r)
  )
  path <- save_observed_fire_targets(
    primary_points = pts,
    primary_polys = NULL,
    fire_years = 2010:2011,
    fuel_types_rast = r,
    path = withr::local_tempfile(fileext = ".rds"),
    secondary_points = sec,
    secondary_label = "FRT12"
  )
  p <- readRDS(path)
  expect_identical(p$secondary$ecoregion, "FRT12")
  expect_equal(p$secondary$lambda_obs, 1)
  expect_equal(p$secondary$n_fires_by_year$n, c(1L, 1L))
  expect_equal(p$secondary$fire_sizes_ha, c(1.5, 8))
  expect_null(p$secondary$area_by_fuel_ha)
  expect_identical(p$frt12, p$secondary)
})

## ---- calibration config patchers ---------------------------------------------------------------

test_that(".patch_forcs_for_calibration() needs one SpinUp section with a data row", {
  f <- withr::local_tempfile(fileext = ".txt")
  writeLines(c("LandisData  \"ForC Succession\"", "Timestep    1"), f)
  expect_error(
    .patch_forcs_for_calibration(f, sim_years = 5L),
    "one `SpinUp` section .*\\(found 0\\)"
  )

  writeLines(c("Timestep    1", "SpinUp", ">>  On/Off  Biomass", ">>  ------"), f)
  expect_error(.patch_forcs_for_calibration(f, sim_years = 5L), "SpinUp data row not found")
})

test_that(".patch_biomass_for_calibration() needs exactly one Timestep line", {
  f <- withr::local_tempfile(fileext = ".txt")
  writeLines(c("LandisData  \"Biomass Succession\"", "SeedingAlgorithm  WardSeedDispersal"), f)
  expect_error(
    .patch_biomass_for_calibration(f, sim_years = 5L),
    "one `Timestep` line .*\\(found 0\\)"
  )
  writeLines(c("Timestep    10", "Timestep    20"), f)
  expect_error(.patch_biomass_for_calibration(f, sim_years = 5L), "\\(found 2\\)")
})

## ---- simulators ---------------------------------------------------------------------------------

test_that("sim_mock() returns typed, empty events when no fire starts", {
  ## lambda is floored at 0.5, so a seed whose first Poisson draw is 0 gives a fire-free year
  seed <- Find(
    function(s) {
      set.seed(s)
      stats::rpois(1L, 0.5) == 0L
    },
    1:100
  )
  out <- sim_mock(0, par_names = "SeverityCalibrationFactor", sim_years = 1L, base_seed = seed)
  expect_identical(out$n_events, 0L)
  expect_identical(out$total_sites_burned, 0L)
  expect_identical(out$fire_sizes_ha, numeric(0))
  expect_identical(out$events$year, integer(0))
  expect_identical(out$events$eco, character(0))
  expect_identical(out$events$init_fuel, integer(0))
  expect_identical(out$events$mean_severity, numeric(0))
})

## A trial template that sim_landis() can stage: the mini fire config and a scenario.txt with a cell
## size and a seed line for landis_replicate().
.sim_template <- function(env = parent.frame()) {
  tmpl <- .mini_fire_txt(withr::local_tempdir(.local_envir = env))
  writeLines(
    c("LandisData  \"Scenario\"", "CellLength    100", ">> RandomNumberSeed    1"),
    fs::path(tmpl, "scenario.txt")
  )
  tmpl
}

## Stand in for one LANDIS-II run: record which runner was used and the trial's patched severity
## factor, then leave the sample fire logs where the run would have written them.
.fake_runner <- function(seen, how) {
  function(scenario_dir, scenario_file = "scenario.txt", ...) {
    seen$runner <- c(seen$runner, how)
    seen$sev <- grep(
      "^SeverityCalibrationFactor",
      readLines(fs::path(scenario_dir, "dynamic-fire.txt")),
      value = TRUE
    )
    fs::dir_create(fs::path(scenario_dir, "fire"))
    for (f in c("event", "summary")) {
      fs::file_copy(
        system.file(
          "testdata",
          sprintf("dynamic-fire-%s-log-sample.csv", f),
          package = "landisutils"
        ),
        fs::path(scenario_dir, "fire", sprintf("dynamic-fire-%s-log.csv", f))
      )
    }
    invisible(0L)
  }
}

test_that("sim_landis() without a pool runs the trial locally, then removes its scratch", {
  seen <- new.env(parent = emptyenv())
  local_mocked_bindings(
    landis_run_local = .fake_runner(seen, "local"),
    landis_run_docker = .fake_runner(seen, "docker")
  )
  scratch <- withr::local_tempdir()
  res <- sim_landis(
    par_vec = 1.5,
    par_names = "SeverityCalibrationFactor",
    paths = list(scenario_template = .sim_template(), scratch_root = scratch),
    sim_years = 6L,
    base_seed = 1L,
    method = "local",
    parse_timeout_sec = NULL
  )
  expect_identical(seen$runner, "local")
  ## the unnamed candidate took its name from par_names and was patched into the trial's config
  expect_identical(seen$sev, "SeverityCalibrationFactor    1.5")
  expect_equal(res$fire_sizes_ha, c(3, 3, 49, 537))
  expect_length(fs::dir_ls(scratch, regexp = "dynfire_trial_"), 0L)
})

test_that("sim_landis() without a pool or a method runs in a one-off Docker container", {
  skip_on_os("windows")
  withr::local_options(landisutils.run.method = NULL)
  seen <- new.env(parent = emptyenv())
  local_mocked_bindings(
    landis_run_local = .fake_runner(seen, "local"),
    landis_run_docker = .fake_runner(seen, "docker")
  )
  res <- sim_landis(
    par_vec = c(SeverityCalibrationFactor = 0.8),
    paths = list(scenario_template = .sim_template(), scratch_root = withr::local_tempdir()),
    sim_years = 6L,
    base_seed = 1L,
    parse_timeout_sec = NULL
  )
  expect_identical(seen$runner, "docker")
  expect_identical(res$n_events, 4L)
})

## ---- the search driver --------------------------------------------------------------------------

## A one-parameter search small enough to finish in a few seconds: NP = 10 meets DEoptim's 10 x npar
## advisory, and two generations of the mock simulator reach every line under test. `out_dir`
## defaults to a new temporary directory.
.one_par_search <- function(cfg = list(), out_dir = NULL, env = parent.frame()) {
  observed <- list(
    primary = list(
      lambda_obs = 4,
      n_fires_by_year = tibble::tibble(year = 1:10, n = rep(c(3L, 5L), 5L)),
      fire_sizes_ha = c(5, 10, 20, 40, 80)
    )
  )
  obs_path <- withr::local_tempfile(fileext = ".rds", .local_envir = env)
  saveRDS(observed, obs_path)
  scen_dir <- withr::local_tempdir(.local_envir = env)
  writeLines("LandisData  \"Scenario\"", fs::path(scen_dir, "scenario.txt"))
  base <- list(
    lower = c(SeverityCalibrationFactor = 0.5),
    upper = c(SeverityCalibrationFactor = 2),
    NP = 10L,
    itermax = 2L,
    n_reps = 1L,
    sim_years = 3L,
    weights = c(count = 1, size = 1),
    n_cores = 1L,
    parallel = FALSE,
    simulator = "mock",
    base_seed = 1L,
    trace = FALSE
  )
  for (nm in names(cfg)) {
    base[nm] <- list(cfg[[nm]])
  }
  list(
    run = function() {
      calibrate_dynamic_fire(
        observed_targets_path = obs_path,
        scenario_template = as.character(fs::path(scen_dir, "scenario.txt")),
        cfg = base,
        out_dir = if (is.null(out_dir)) withr::local_tempdir(.local_envir = env) else out_dir
      )
    },
    scen_dir = scen_dir
  )
}

test_that("calibrate_dynamic_fire() forwards a NULL parse limit, and 600 s when it is unset", {
  skip_if_not_installed("DEoptim")
  real_sim_mock <- sim_mock
  seen <- new.env(parent = emptyenv())
  local_mocked_bindings(sim_mock = function(..., parse_timeout_sec) {
    seen$limits <- c(seen$limits, list(parse_timeout_sec))
    real_sim_mock(...)
  })

  seen$limits <- list()
  suppressMessages(.one_par_search(list(parse_timeout_sec = NULL))$run())
  expect_gt(length(seen$limits), 0L)
  expect_true(all(vapply(seen$limits, is.null, logical(1))))

  seen$limits <- list()
  suppressMessages(.one_par_search()$run())
  expect_true(all(vapply(seen$limits, identical, logical(1), 600)))
})

test_that("calibrate_dynamic_fire() caps the warm pool at what the host's RAM can grant", {
  skip_if_not_installed("DEoptim")
  local_mocked_bindings(.available_ram_gb = function() 64)
  msgs <- capture_messages(.one_par_search(list(
    n_cores = 4L,
    mem_limit = "48g",
    mem_fraction = 0.85
  ))$run())
  expect_match(
    msgs,
    "RAM-capping warm pool 4 -> 1 container\\(s\\) \\(64 GiB avail x 0.85 / 48 GiB",
    all = FALSE
  )
  expect_match(msgs, "n_cores=1", all = FALSE)
})

test_that("calibrate_dynamic_fire() dispatches trials to the R reimplementation stub", {
  skip_if_not_installed("DEoptim")
  withr::local_options(landisutils.run.method = NULL)
  expect_error(
    suppressMessages(.one_par_search(list(simulator = "r_reimpl", method = NULL))$run()),
    "sim_r_reimpl\\(\\) not yet implemented"
  )
})

test_that("calibrate_dynamic_fire() dispatches trials to LANDIS-II with the configured method", {
  skip_if_not_installed("DEoptim")
  seen <- new.env(parent = emptyenv())
  local_mocked_bindings(
    landis_find = function(...) "/opt/landis/Landis.Console.dll",
    sim_landis = function(..., method) {
      seen$method <- method
      stop("LANDIS-II trial reached", call. = FALSE)
    }
  )
  search <- .one_par_search(list(simulator = "landis", method = "local"))
  ## a LANDIS-II search needs every input file of the template, not just scenario.txt
  for (f in fs::dir_ls(.make_min_template_dir())) {
    dest <- fs::path(search$scen_dir, fs::path_file(f))
    if (!fs::file_exists(dest)) {
      fs::file_copy(f, dest)
    }
  }
  expect_error(suppressMessages(search$run()), "LANDIS-II trial reached")
  expect_identical(seen$method, "local")
})

test_that("calibrate_dynamic_fire() runs a one-generation search", {
  skip_if_not_installed("DEoptim")
  ## DEoptim 2.2-8 stores one population more than it reads back when asked to store from
  ## generation 1, and a 1-generation run then fails on `1:0`.
  for (npar in 1:2) {
    pars <- c("SeverityCalibrationFactor", "IgnProb_Deciduous")[seq_len(npar)]
    search <- .one_par_search(list(
      lower = stats::setNames(rep(0.5, npar), pars),
      upper = stats::setNames(rep(2, npar), pars),
      NP = 10L * npar,
      itermax = 1L
    ))
    res <- suppressMessages(search$run())
    expect_identical(res$deoptim$optim$iter, 1L)
    expect_named(res$best_params, pars)
    trace <- utils::read.csv(res$trace_path)
    expect_identical(trace$generation, 1L)
    expect_equal(trace$best_value, res$objective)
  }
})

test_that("calibrate_dynamic_fire() runs a five-generation search", {
  skip_if_not_installed("DEoptim")
  ## Storing every fifth generation from the first, DEoptim stored one population of a 5-generation
  ## run and read back none.
  res <- suppressMessages(.one_par_search(list(itermax = 5L))$run())
  expect_identical(res$deoptim$optim$iter, 5L)
  expect_length(res$deoptim$member$bestvalit, 5L)
})

test_that("calibrate_dynamic_fire() searches on the cluster cfg$nodes starts, then stops it", {
  skip_if_not_installed("DEoptim")
  seen <- new.env(parent = emptyenv())
  local_mocked_bindings(
    .available_ram_gb = function() NA_real_,
    .start_calibration_cluster = function(...) {
      seen$args <- list(...)
      list(cl = NULL, total = 3L)
    },
    .stop_calibration_cluster = function(multi) {
      seen$stopped <- multi$total
      invisible(NULL)
    }
  )
  res <- suppressMessages(.one_par_search(list(
    nodes = c(nodeA = 2L, nodeB = 1L),
    parallel = TRUE,
    n_cores = 2L,
    mem_limit = "4g"
  ))$run())
  expect_identical(seen$args$nodes, c(nodeA = 2L, nodeB = 1L))
  ## DEoptim dispatches NP tasks a generation, so no more workers than that
  expect_identical(seen$args$max_workers, 10L)
  expect_identical(seen$args$mem_limit, "4g")
  ## the mock simulator needs no containers on the workers
  expect_false(seen$args$start_pools)
  expect_identical(seen$args$cores_per_worker, 1)
  expect_identical(seen$args$cpu_fraction, 0.85)
  expect_identical(seen$stopped, 3L)
  expect_true(is.finite(res$objective))
})

test_that("calibrate_dynamic_fire() runs parallel LANDIS-II trials on a warm pool", {
  skip_if_not_installed("DEoptim")
  local_fake_bin("docker") ## for the pre-flight's `docker version`
  seen <- new.env(parent = emptyenv())
  local_mocked_bindings(
    .available_ram_gb = function() NA_real_,
    landis_pool_start = function(...) {
      seen$pool_args <- list(...)
      structure(
        list(
          names = c("c1", "c2"),
          scratch_root = list(...)$scratch_root,
          image = "img:tag",
          digest = "sha256:0123"
        ),
        class = "landis_pool"
      )
    },
    landis_pool_stop = function(pool) {
      seen$stopped <- pool$image
      invisible(NULL)
    },
    ## each trial runs in a forked worker, which inherits this binding
    sim_landis = function(par_vec, par_names, paths, sim_years, base_seed, ...) {
      sim_mock(par_vec, par_names = par_names, sim_years = sim_years, base_seed = base_seed)
    }
  )
  search <- .one_par_search(list(
    simulator = "landis",
    method = "docker",
    parallel = TRUE,
    n_cores = 2L,
    image = "img:tag",
    mem_limit = "4g"
  ))
  for (f in fs::dir_ls(.make_min_template_dir())) {
    dest <- fs::path(search$scen_dir, fs::path_file(f))
    if (!fs::file_exists(dest)) {
      fs::file_copy(f, dest)
    }
  }
  res <- suppressMessages(search$run())
  expect_identical(seen$pool_args$n, 2L)
  expect_identical(seen$pool_args$image, "img:tag")
  expect_identical(seen$pool_args$mem_limit, "4g")
  expect_identical(seen$stopped, "img:tag")
  expect_identical(res$pool_image, "img:tag")
  expect_identical(res$pool_digest, "sha256:0123")
  ## every trial was scored, in the forked workers
  expect_true(is.finite(res$objective))
  expect_gt(nrow(utils::read.csv(res$trial_trace_path)), 0L)
})

test_that("a search resumed at itermax evaluates nothing and records no trial trace", {
  skip_if_not_installed("DEoptim")
  out_dir <- withr::local_tempdir()
  ## the launch that wrote the checkpoint left its trace directory empty
  fs::dir_create(fs::path(out_dir, "trial_trace_20261101_000000_hostA_1"))
  saveRDS(
    list(
      pop = matrix(1, 10L, 1L),
      fingerprint = "another run",
      eval_fingerprint = "another config",
      gens_done = 2L,
      bestval_history = c(2, 1),
      best_mem = 1.25,
      best_val = 1,
      trace_dirs = "trial_trace_20261101_000000_hostA_1"
    ),
    fs::path(out_dir, "checkpoint.rds")
  )
  local_mocked_bindings(sim_mock = function(...) stop("trial ran", call. = FALSE))
  expect_warning(
    res <- suppressMessages(.one_par_search(
      list(checkpoint_every = 1L, resume = "force"),
      out_dir = out_dir
    )$run()),
    "took the checkpoint of a finished search run under another configuration"
  )
  expect_identical(res$trial_trace_path, NA_character_)
  expect_identical(res$best_params, c(SeverityCalibrationFactor = 1.25))
  expect_identical(res$objective, 1)
  expect_equal(utils::read.csv(res$trace_path)$best_value, c(2, 1))
})

test_that("run_calibration_validation() gives each replicate a 600 s parse limit unless cfg sets one", {
  seen <- new.env(parent = emptyenv())
  scratch <- withr::local_tempdir()
  obs <- withr::local_tempfile(fileext = ".rds")
  saveRDS(list(pixel_area_ha = 1), obs)
  local_mocked_bindings(
    landis_pool_start = function(...) list(scratch_root = scratch, image = "img", digest = "dig"),
    landis_pool_stop = function(...) invisible(NULL),
    sim_landis = function(..., parse_timeout_sec) {
      seen$limits <- c(seen$limits, list(parse_timeout_sec))
      list(n_events = 0L)
    },
    loss_from_stats = function(...) 0
  )
  run <- function(cfg) {
    run_calibration_validation(
      scenario_template = fs::path(scratch, "scenario.txt"),
      best_params = c(NumFires = 1),
      observed_targets_path = obs,
      cfg = cfg,
      n_reps = 1L,
      scratch_root = scratch
    )
  }
  run(list(sim_years = 1L))
  expect_identical(seen$limits, list(600))
  seen$limits <- NULL
  run(list(sim_years = 1L, parse_timeout_sec = NULL))
  expect_identical(seen$limits, list(NULL))
})

## A template whose scenario.txt sets 100 m cells (1 ha), and observed targets built on cells of
## `pixel_area_ha`.
.grid_fixture <- function(pixel_area_ha, env = parent.frame()) {
  tmpl <- withr::local_tempdir(.local_envir = env)
  writeLines(c("LandisData  \"Scenario\"", "CellLength    100"), fs::path(tmpl, "scenario.txt"))
  observed <- .make_min_observed()
  observed$pixel_area_ha <- pixel_area_ha
  obs_path <- withr::local_tempfile(fileext = ".rds", .local_envir = env)
  saveRDS(observed, obs_path)
  list(scen_txt = as.character(fs::path(tmpl, "scenario.txt")), obs_path = obs_path)
}

test_that("calibrate_dynamic_fire() refuses observed targets from another grid before any trial", {
  skip_if_not_installed("DEoptim")
  local_mocked_bindings(
    .preflight_calibrate = function(...) stop("pre-flight reached", call. = FALSE),
    sim_mock = function(...) stop("trial ran", call. = FALSE)
  )
  run <- function(fx) {
    calibrate_dynamic_fire(fx$obs_path, fx$scen_txt, .make_default_cfg(), withr::local_tempdir())
  }
  ## 120 m cells against the scenario's 100 m
  expect_error(
    run(.grid_fixture(1.44)),
    "built on 1.44 ha cells but the scenario's CellLength gives 1 ha"
  )
  ## matching cells pass the check
  expect_error(run(.grid_fixture(1)), "pre-flight reached")
})

test_that("run_calibration_validation() refuses observed targets from another grid before its pool", {
  seen <- new.env(parent = emptyenv())
  local_mocked_bindings(
    landis_pool_start = function(...) {
      seen$pool <- TRUE
      stop("pool started", call. = FALSE)
    },
    sim_landis = function(...) {
      seen$sim <- TRUE
      stop("replicate ran", call. = FALSE)
    }
  )
  run <- function(fx) {
    run_calibration_validation(
      scenario_template = fx$scen_txt,
      best_params = c(SeverityCalibrationFactor = 1),
      observed_targets_path = fx$obs_path,
      cfg = list(sim_years = 1L),
      n_reps = 1L,
      scratch_root = withr::local_tempdir()
    )
  }
  expect_error(
    run(.grid_fixture(1.44)),
    "built on 1.44 ha cells but the scenario's CellLength gives 1 ha"
  )
  expect_null(seen$pool)
  expect_null(seen$sim)
  expect_error(run(.grid_fixture(1)), "pool started")
})

## ---- checkpointed search ------------------------------------------------------------------------

test_that("the checkpointed search stops once the best value stalls for steptol generations", {
  skip_if_not_installed("DEoptim")
  out_dir <- withr::local_tempdir()
  cfg <- list(
    checkpoint_every = 5L,
    itermax = 20L,
    reltol = 1e-3,
    steptol = 2L,
    lower = c(a = 0),
    upper = c(a = 1),
    NP = 10L
  )
  control_args <- list(NP = 10L, itermax = 20L, strategy = 3L, trace = FALSE, reltol = 1e-3)
  msgs <- capture_messages(
    res <- .run_deoptim_checkpointed(
      objfn = function(p) 1, ## flat: the best never improves
      cfg = cfg,
      par_names = "a",
      control_args = control_args,
      eval_cache = new.env(parent = emptyenv()),
      eval_fp = "fp",
      out_dir = out_dir,
      trace_dir = out_dir
    )
  )
  ## the first block is cut to end at generation steptol + 1, the first the test can judge
  expect_match(msgs, "checkpoint at generation 3/20", all = FALSE)
  expect_match(msgs, "early stop at generation 3", all = FALSE)
  expect_length(res$member$bestvalit, 3L)
  expect_identical(res$optim$bestval, 1)
  ## the checkpoint stays for calibrate_dynamic_fire() to delete once it has written the
  ## traces, and so does the anytime best
  expect_true(fs::file_exists(fs::path(out_dir, "checkpoint.rds")))
  expect_identical(readRDS(fs::path(out_dir, "best_params_so_far.rds"))$gens_done, 3L)
})

test_that("resuming a checkpoint that already reached itermax returns it without searching", {
  out_dir <- withr::local_tempdir()
  saveRDS(
    list(
      pop = matrix(0.5, 10L, 1L),
      fingerprint = "another run",
      eval_fingerprint = "another config",
      gens_done = 4L,
      bestval_history = c(3, 2, 2, 1),
      best_mem = 0.25,
      best_val = 1,
      trace_dirs = "trial_trace_20261101_000000_hostA_1"
    ),
    fs::path(out_dir, "checkpoint.rds")
  )
  cfg <- list(
    checkpoint_every = 2L,
    itermax = 4L,
    steptol = 25L,
    resume = "force",
    lower = c(a = 0),
    upper = c(a = 1),
    NP = 10L
  )
  calls <- 0L
  expect_warning(
    msgs <- capture_messages(
      res <- .run_deoptim_checkpointed(
        objfn = function(p) {
          calls <<- calls + 1L
          0
        },
        cfg = cfg,
        par_names = "a",
        control_args = list(NP = 10L, trace = FALSE),
        eval_cache = new.env(parent = emptyenv()),
        eval_fp = "fp",
        out_dir = out_dir,
        trace_dir = out_dir
      )
    ),
    "no generation ran under this one"
  )
  expect_identical(calls, 0L)
  expect_match(msgs, "RESUMING from generation 4", all = FALSE)
  expect_s3_class(res, "DEoptim")
  expect_identical(res$member$bestvalit, c(3, 2, 2, 1))
  expect_identical(res$optim$bestmem, 0.25)
  expect_identical(res$optim$bestval, 1)
  expect_true(fs::file_exists(fs::path(out_dir, "checkpoint.rds")))
})

test_that("a checkpoint that cannot be read stops the search, unless it is begun anew", {
  skip_if_not_installed("DEoptim")
  out_dir <- withr::local_tempdir()
  ckpt <- fs::path(out_dir, "checkpoint.rds")
  search <- function(resume) {
    .run_deoptim_checkpointed(
      objfn = function(p) 1,
      cfg = list(
        checkpoint_every = 1L,
        itermax = 1L,
        resume = resume,
        lower = c(a = 0),
        upper = c(a = 1),
        NP = 10L
      ),
      par_names = "a",
      control_args = list(NP = 10L, strategy = 3L, trace = FALSE),
      eval_cache = new.env(parent = emptyenv()),
      eval_fp = "fp",
      out_dir = out_dir,
      trace_dir = out_dir
    )
  }
  ## a file that is not an RDS, worth reading again, and one that holds something other than a
  ## checkpoint, which is not
  cases <- list(
    list(
      write = function() writeLines("not a checkpoint", ckpt),
      says = "could not read the checkpoint .*checkpoint[.]rds .*Launch again to retry"
    ),
    list(
      write = function() saveRDS(1, ckpt),
      says = "checkpoint[.]rds holds no checkpoint[.] To start"
    )
  )
  for (case in cases) {
    case$write()
    before <- unname(tools::md5sum(ckpt))
    for (resume in c("auto", "force")) {
      err <- expect_error(suppressMessages(search(resume)), case$says)
      expect_match(conditionMessage(err), "move the file out of out_dir")
      expect_identical(unname(tools::md5sum(ckpt)), before)
    }
  }
  expect_no_match(conditionMessage(err), "Launch again")
  expect_length(fs::dir_ls(out_dir, regexp = "checkpoint_stale"), 0L)
  ## "never" archives it, and the search starts fresh
  msgs <- capture_messages(search("never"))
  expect_match(msgs, "could not read the checkpoint [(]it holds no checkpoint[)]", all = FALSE)
  expect_match(msgs, "archived to checkpoint_stale_[0-9_]+[.]rds and starting fresh", all = FALSE)
  stale <- fs::dir_ls(out_dir, regexp = "checkpoint_stale_[0-9_]+[.]rds$")
  expect_length(stale, 1L)
  expect_identical(readRDS(stale), 1)
  expect_identical(readRDS(ckpt)$gens_done, 1L)
})

test_that("resume = \"force\" takes a first-block checkpoint only of the same loss configuration", {
  skip_if_not_installed("DEoptim")
  ## a launch stopped in its first block, under "never", with other bounds; its loss
  ## configuration is this one's or another
  force <- function(eval_fingerprint) {
    out_dir <- withr::local_tempdir(.local_envir = parent.frame())
    saveRDS(
      list(
        pop = NULL,
        fingerprint = "other bounds",
        eval_fingerprint = eval_fingerprint,
        gens_done = 0L,
        bestval_history = numeric(0),
        best_mem = NULL,
        best_val = Inf,
        par_names = "a",
        trace_dirs = "trial_trace_20261101_000000_hostA_1",
        trace_dirs_incomplete = FALSE,
        clean_slate = TRUE
      ),
      fs::path(out_dir, "checkpoint.rds")
    )
    own <- fs::dir_create(fs::path(out_dir, "trial_trace_20261223_000000_hostA_2"))
    msgs <- capture_messages(
      res <- .run_deoptim_checkpointed(
        objfn = function(p) 1,
        cfg = list(
          checkpoint_every = 1L,
          itermax = 1L,
          resume = "force",
          lower = c(a = 0),
          upper = c(a = 1),
          NP = 10L
        ),
        par_names = "a",
        control_args = list(NP = 10L, strategy = 3L, trace = FALSE),
        eval_cache = new.env(parent = emptyenv()),
        eval_fp = "fp",
        out_dir = out_dir,
        trace_dir = own
      )
    )
    list(
      msgs = msgs,
      trace_dirs = attr(res, "trace_dirs"),
      st = readRDS(fs::path(out_dir, "checkpoint.rds")),
      stale = fs::dir_ls(out_dir, regexp = "checkpoint_stale_[0-9_]+[.]rds$")
    )
  }
  ## another loss configuration: nothing to take, so it is archived
  other <- force("another config")
  expect_match(
    other$msgs,
    "has nothing to take from it; archived to checkpoint_stale_",
    all = FALSE
  )
  expect_false(any(grepl("RESUMING", other$msgs)))
  expect_identical(other$trace_dirs, "trial_trace_20261223_000000_hostA_2")
  expect_false(other$st$clean_slate)
  expect_identical(other$st$gens_done, 1L)
  expect_length(other$stale, 1L)
  ## the same one: its trials are this search's, so its directory stays in the lineage
  same <- force("fp")
  expect_match(same$msgs, "RESUMING a search stopped in its first block", all = FALSE)
  expect_identical(
    same$trace_dirs,
    c("trial_trace_20261101_000000_hostA_1", "trial_trace_20261223_000000_hostA_2")
  )
  expect_true(same$st$clean_slate)
  expect_length(same$stale, 0L)
})

test_that("a checkpoint that cannot be read stops calibrate_dynamic_fire() before it sets up", {
  skip_if_not_installed("DEoptim")
  out_dir <- withr::local_tempdir()
  writeLines("not a checkpoint", fs::path(out_dir, "checkpoint.rds"))
  search <- .one_par_search(list(checkpoint_every = 1L), out_dir = out_dir)
  expect_error(suppressMessages(search$run()), "could not read the checkpoint")
  expect_length(fs::dir_ls(out_dir, regexp = "trial_trace_"), 0L)
})

test_that("a search whose trace write fails keeps its checkpoint, and the next call only writes", {
  skip_if_not_installed("DEoptim")
  ## a search that runs to itermax, and one that stops early at generation 2
  for (cfg in list(
    list(checkpoint_every = 1L),
    list(checkpoint_every = 1L, itermax = 5L, steptol = 1L, reltol = 1e6)
  )) {
    out_dir <- withr::local_tempdir()
    search <- .one_par_search(cfg, out_dir = out_dir)
    local({
      local_mocked_bindings(.merge_trial_trace = function(...) stop("disk full", call. = FALSE))
      expect_error(suppressMessages(search$run()), "disk full")
    })
    expect_true(fs::file_exists(fs::path(out_dir, "checkpoint.rds")))
    gens <- readRDS(fs::path(out_dir, "checkpoint.rds"))$gens_done
    expect_identical(gens, 2L)
    trials <- sum(vapply(
      fs::dir_ls(out_dir, recurse = TRUE, regexp = "worker_[^/]*[.]csv$"),
      function(f) nrow(utils::read.csv(f)),
      integer(1)
    ))
    expect_gt(trials, 0L)
    ran <- 0L
    local({
      local_mocked_bindings(sim_mock = function(...) {
        ran <<- ran + 1L
        stop("trial ran", call. = FALSE)
      })
      res <- suppressMessages(search$run())
      expect_identical(nrow(utils::read.csv(res$trial_trace_path)), trials)
      expect_length(res$deoptim$member$bestvalit, gens)
      expect_identical(
        res$objective,
        readRDS(fs::path(out_dir, "best_params_so_far.rds"))$objective
      )
    })
    expect_identical(ran, 0L)
    expect_false(fs::file_exists(fs::path(out_dir, "checkpoint.rds")))
  }
})

test_that("a checkpoint that cannot be deleted keeps the trace directories for the next call", {
  skip_if_not_installed("DEoptim")
  out_dir <- withr::local_tempdir()
  ck <- fs::file_create(fs::path(out_dir, "checkpoint.rds"))
  local({
    local_mocked_bindings(
      file_delete = function(...) stop("stale file handle", call. = FALSE),
      .package = "fs"
    )
    expect_warning(
      expect_false(.drop_checkpoint(out_dir)),
      "could not delete .*checkpoint[.]rds [(]stale file handle[)]"
    )
  })
  expect_true(.drop_checkpoint(out_dir))
  expect_false(fs::file_exists(ck))
  expect_true(.drop_checkpoint(out_dir))

  workers <- function() fs::dir_ls(out_dir, recurse = TRUE, regexp = "worker_[^/]*[.]csv$")
  search <- .one_par_search(list(checkpoint_every = 1L), out_dir = out_dir)
  first <- local({
    local_mocked_bindings(.drop_checkpoint = function(out_dir) FALSE)
    suppressMessages(search$run())
  })
  expect_true(fs::file_exists(fs::path(out_dir, "checkpoint.rds")))
  expect_gt(length(workers()), 0L)
  ## the next call resumes the finished search, merges the same trials again and tidies
  ran <- 0L
  second <- local({
    local_mocked_bindings(sim_mock = function(...) {
      ran <<- ran + 1L
      stop("trial ran", call. = FALSE)
    })
    suppressMessages(search$run())
  })
  expect_identical(ran, 0L)
  expect_identical(
    utils::read.csv(second$trial_trace_path),
    utils::read.csv(first$trial_trace_path)
  )
  expect_false(fs::file_exists(fs::path(out_dir, "checkpoint.rds")))
  expect_length(workers(), 0L)
})

test_that("the eval cache folds only fingerprinted rows of its own config", {
  out_dir <- withr::local_tempdir()
  ## written before trial traces carried a fingerprint: skipped whole
  writeLines(c("par_a,total", "0.5,1"), fs::path(out_dir, "worker_hostA_1.csv"))
  writeLines(
    c(
      "par_a,total,eval_fp",
      sprintf("%s,2,fp", .fmt_par(0.25)),
      sprintf("%s,3,another config", .fmt_par(0.75))
    ),
    fs::path(out_dir, "worker_hostA_2.csv")
  )
  cache <- .load_eval_cache(out_dir, "a", "fp")
  expect_identical(ls(cache), .par_key(0.25))
  expect_identical(cache[[.par_key(0.25)]], 2)
})

test_that("resume = \"never\" keeps an earlier run's losses out after the first block too", {
  skip_if_not_installed("DEoptim")
  ## A trace an earlier run left under out_dir, with this run's fingerprint: the losses of an
  ## earlier version's loss code look like this, because the fingerprint does not see the code.
  search <- function(resume) {
    out_dir <- withr::local_tempdir(.local_envir = parent.frame())
    old <- fs::dir_create(fs::path(out_dir, "trial_trace_20260101_000000"))
    writeLines(
      c("par_a,total,eval_fp", sprintf("%s,-99,fp", .fmt_par(0.25))),
      fs::path(old, "worker_hostA_1.csv")
    )
    trace_dir <- fs::dir_create(fs::path(out_dir, "trial_trace_20261222_000000"))
    cache <- new.env(parent = emptyenv())
    suppressMessages(.run_deoptim_checkpointed(
      objfn = function(p) 1,
      cfg = list(
        checkpoint_every = 1L,
        itermax = 2L,
        resume = resume,
        lower = c(a = 0),
        upper = c(a = 1),
        NP = 10L
      ),
      par_names = "a",
      control_args = list(NP = 10L, strategy = 3L, trace = FALSE),
      eval_cache = cache,
      eval_fp = "fp",
      out_dir = out_dir,
      trace_dir = trace_dir
    ))
    cache
  }
  expect_null(search("never")[[.par_key(0.25)]])
  ## without "never" the scan between blocks reads all of out_dir, as it should
  expect_identical(search("auto")[[.par_key(0.25)]], -99)
})

test_that("a trial trace that cannot be read is left in place and named", {
  out_dir <- withr::local_tempdir()
  dir <- fs::dir_create(fs::path(out_dir, "trial_trace_20261222_101500_hostA_1"))
  ## a garbled row, with more fields than the header
  bad <- fs::path(dir, "worker_hostA_1.csv")
  writeLines(c("par_SeverityCalibrationFactor,total,eval_fp", "0.5,1,fp,x,y"), bad)
  expect_warning(
    expect_null(.merge_trial_trace(dir, out_dir, "fp")),
    "could not read 1 trial-trace file.*left in place: .*worker_hostA_1[.]csv$"
  )
  expect_length(fs::dir_ls(out_dir, regexp = "trial_trace_.*[.]csv$"), 0L)
  expect_identical(as.character(fs::dir_ls(dir)), as.character(bad))
  ## the cache scan skips it without a word
  expect_silent(cache <- .load_eval_cache(out_dir, "SeverityCalibrationFactor", "fp"))
  expect_length(ls(cache), 0L)
  ## a lineage directory moved out of `out_dir` by hand is named
  expect_warning(
    expect_null(.merge_trial_trace(fs::path(out_dir, "moved"), out_dir, "fp")),
    "1 trial-trace director[(]ies[)] of the launches this search continues are no longer.*moved"
  )
})

test_that("a merged trace that cannot be written leaves no file behind", {
  out_dir <- withr::local_tempdir()
  dir <- fs::dir_create(fs::path(out_dir, "trial_trace_20261222_101500_hostA_1"))
  .write_trial_trace_row(
    dir,
    c(a = 0.5),
    "a",
    total = 1,
    components = c(count = 1),
    weights = c(count = 1),
    eval_fp = "fp"
  )
  local({
    local_mocked_bindings(
      file_move = function(...) stop("disk full", call. = FALSE),
      .package = "fs"
    )
    expect_error(.merge_trial_trace(dir, out_dir, "fp"), "disk full")
  })
  ## no merged trace and no temporary file; the worker file is untouched
  expect_identical(as.character(fs::dir_ls(out_dir, all = TRUE)), as.character(dir))
  expect_length(fs::dir_ls(dir), 1L)
})

test_that("a worker file's last row cut short is left out and kept, and the rest is merged", {
  out_dir <- withr::local_tempdir()
  dir <- fs::dir_create(fs::path(out_dir, "trial_trace_20261222_101500_hostA_1"))
  for (v in c(0.5, 0.7)) {
    .write_trial_trace_row(
      dir,
      c(a = v),
      "a",
      total = 1,
      components = c(count = 1),
      weights = c(count = 1),
      eval_fp = "fp"
    )
  }
  ## a launch stopped while writing its third row, after the fingerprint
  worker <- fs::dir_ls(dir)
  cat("2026-12-22T10:15:00.000-0800,1,0.9,1,fp,0.", file = worker, append = TRUE)
  ## workers stopped after writing the header, while writing it, and before it
  empty <- fs::dir_create(fs::path(out_dir, "trial_trace_20261222_101600_hostA_2"))
  writeLines("wall_clock_iso,pid,par_a,total,eval_fp", fs::path(empty, "worker_hostA_2.csv"))
  cat("wall_clock_iso,pid,par", file = fs::path(empty, "worker_hostA_3.csv"))
  fs::file_create(fs::path(empty, "worker_hostA_4.csv"))
  expect_silent(cache <- .load_eval_cache(out_dir, "a", "fp"))
  expect_setequal(ls(cache), vapply(c(0.5, 0.7), .par_key, character(1)))
  ## the two cut lines are named, and no file is unreadable
  warns <- capture_warnings(merged <- .merge_trial_trace(c(dir, empty), out_dir, "fp"))
  expect_length(warns, 1L)
  expect_match(
    warns,
    "the last line of 2 trial-trace file[(]s[)] was cut short.*left in place: .*worker_hostA_3"
  )
  expect_identical(utils::read.csv(merged)$par_a, c(0.5, 0.7))
  ## the files with a cut line stay, with their directories; the others are deleted
  expect_identical(as.character(fs::dir_ls(dir)), as.character(worker))
  expect_identical(as.character(fs::path_file(fs::dir_ls(empty))), "worker_hostA_3.csv")
  expect_true(any(grepl("0.9,1,fp,0.", readLines(worker, warn = FALSE), fixed = TRUE)))
})

test_that("the cache recognises a fingerprint that looks like a number", {
  out_dir <- withr::local_tempdir()
  dir <- fs::dir_create(fs::path(out_dir, "trial_trace_20261222_101500_hostA_1"))
  fps <- c(lead = "0123456789012345", e = "1234567890e12345")
  for (k in seq_along(fps)) {
    .write_trial_trace_row(
      dir,
      c(a = k / 4),
      "a",
      total = k,
      components = c(count = 1),
      weights = c(count = 1),
      eval_fp = fps[[k]]
    )
  }
  ## a file written before the fingerprint, which has no `eval_fp` column to read as text
  utils::write.csv(
    data.frame(par_a = 0.75, total = 3),
    fs::path(dir, "worker_99.csv"),
    row.names = FALSE
  )
  for (k in seq_along(fps)) {
    expect_silent(cache <- .load_eval_cache(out_dir, "a", fps[[k]]))
    expect_identical(cache[[.par_key(k / 4)]], as.numeric(k))
  }
})

test_that("a search resumed from a checkpoint merges the trials of the launches it continues", {
  skip_if_not_installed("DEoptim")
  first <- suppressMessages(.one_par_search()$run())
  fp <- unique(utils::read.csv(first$trial_trace_path, colClasses = "character")$eval_fp)
  expect_length(fp, 1L)
  ## An interrupted launch of the same search: its checkpoint after generation 1, and its trace
  ## directory with one trial at a value the searches here do not draw. A second unfinished
  ## directory on the same fingerprint is not in the checkpoint's lineage.
  interrupted <- function(out_dir, lineage = TRUE) {
    saveRDS(
      list(
        pop = matrix(seq(0.6, 1.9, length.out = 10L), 10L, 1L),
        fingerprint = digest::digest(
          list("SeverityCalibrationFactor", 0.5, 2, 10L),
          algo = "xxhash64"
        ),
        eval_fingerprint = fp,
        gens_done = 1L,
        bestval_history = 1,
        best_mem = 1,
        best_val = 1,
        par_names = "SeverityCalibrationFactor",
        trace_dirs = if (lineage) "trial_trace_20261101_000000_hostA_1"
      ),
      fs::path(out_dir, "checkpoint.rds")
    )
    for (d in c("trial_trace_20261101_000000_hostA_1", "trial_trace_20261031_000000_hostB_2")) {
      .write_trial_trace_row(
        fs::dir_create(fs::path(out_dir, d)),
        c(SeverityCalibrationFactor = if (grepl("hostA", d)) 0.123 else 0.456),
        "SeverityCalibrationFactor",
        total = 5,
        components = c(count = 1, size = 1),
        weights = c(count = 1, size = 1),
        eval_fp = fp
      )
    }
    fs::path(
      out_dir,
      c("trial_trace_20261101_000000_hostA_1", "trial_trace_20261031_000000_hostB_2")
    )
  }
  trace_pars <- function(res) utils::read.csv(res$trial_trace_path)$par_SeverityCalibrationFactor

  out_dir <- withr::local_tempdir()
  left <- interrupted(out_dir)
  resumed <- suppressMessages(.one_par_search(list(checkpoint_every = 1L), out_dir = out_dir)$run())
  expect_true(0.123 %in% trace_pars(resumed))
  expect_false(0.456 %in% trace_pars(resumed))
  expect_false(fs::dir_exists(left[[1]]))
  expect_true(fs::dir_exists(left[[2]]))

  ## a checkpoint an earlier version wrote lists no trace directories: the trace holds the
  ## trials from the first launch that resumes it on, and every launch after it says so too
  out_dir <- withr::local_tempdir()
  left <- interrupted(out_dir, lineage = FALSE)
  run <- .one_par_search(list(checkpoint_every = 1L), out_dir = out_dir)$run
  local({
    ## a launch that fails at the end, so the checkpoint is kept for the next
    local_mocked_bindings(.merge_trial_trace = function(...) stop("disk full", call. = FALSE))
    expect_warning(
      expect_error(suppressMessages(run()), "disk full"),
      "first written by an earlier landisutils"
    )
  })
  expect_true(readRDS(fs::path(out_dir, "checkpoint.rds"))$trace_dirs_incomplete)
  expect_warning(old <- suppressMessages(run()), "first written by an earlier landisutils")
  expect_false(any(c(0.123, 0.456) %in% trace_pars(old)))
  expect_true(all(fs::dir_exists(left)))

  ## resume = "never" continues nothing and archives the checkpoint it finds, and a search
  ## without checkpoints resumes nothing and leaves it alone
  for (cfg in list(list(checkpoint_every = 1L, resume = "never"), list())) {
    out_dir <- withr::local_tempdir()
    left <- interrupted(out_dir)
    res <- suppressMessages(.one_par_search(cfg, out_dir = out_dir)$run())
    expect_false(any(c(0.123, 0.456) %in% trace_pars(res)))
    expect_true(all(fs::dir_exists(left)))
    expect_length(
      fs::dir_ls(out_dir, regexp = "checkpoint_stale_[0-9_]+[.]rds$"),
      if (length(cfg) > 0L) 1L else 0L
    )
  }
})

test_that("a search stopped in its first block is continued by the next launch", {
  skip_if_not_installed("DEoptim")
  out_dir <- withr::local_tempdir()
  search <- .one_par_search(list(checkpoint_every = 1L), out_dir = out_dir)
  real_mock <- sim_mock
  local({
    n <- 0L
    local_mocked_bindings(sim_mock = function(...) {
      n <<- n + 1L
      if (n > 5L) {
        stop("simulated interruption", call. = FALSE)
      }
      real_mock(...)
    })
    expect_error(suppressMessages(search$run()), "simulated interruption")
  })
  ck <- readRDS(fs::path(out_dir, "checkpoint.rds"))
  expect_identical(ck$gens_done, 0L)
  first_dir <- fs::path(out_dir, ck$trace_dirs)
  first <- utils::read.csv(fs::dir_ls(first_dir, glob = "*.csv"))$par_SeverityCalibrationFactor
  expect_length(first, 5L)
  msgs <- capture_messages(res <- search$run())
  expect_match(msgs, "RESUMING a search stopped in its first block", all = FALSE)
  expect_true(all(first %in% utils::read.csv(res$trial_trace_path)$par_SeverityCalibrationFactor))
  expect_false(fs::dir_exists(first_dir))
})

test_that("a search begun with resume = \"never\" keeps its clean slate when it is resumed", {
  skip_if_not_installed("DEoptim")
  search <- function(clean_slate) {
    out_dir <- withr::local_tempdir(.local_envir = parent.frame())
    ## an earlier run's trace under this fingerprint, and the resumed search's own
    old <- fs::dir_create(fs::path(out_dir, "trial_trace_20260101_000000_hostA_1"))
    writeLines(
      c("par_a,total,eval_fp", sprintf("%s,-99,fp", .fmt_par(0.25))),
      fs::path(old, "worker_hostA_1.csv")
    )
    mine <- fs::dir_create(fs::path(out_dir, "trial_trace_20261222_000000_hostA_2"))
    writeLines(
      c("par_a,total,eval_fp", sprintf("%s,7,fp", .fmt_par(0.5))),
      fs::path(mine, "worker_hostA_2.csv")
    )
    cfg <- list(checkpoint_every = 1L, itermax = 2L, lower = c(a = 0), upper = c(a = 1), NP = 10L)
    saveRDS(
      list(
        pop = matrix(seq(0.05, 0.95, length.out = 10L), 10L, 1L),
        fingerprint = digest::digest(
          list("a", as.numeric(cfg$lower), as.numeric(cfg$upper), as.integer(cfg$NP)),
          algo = "xxhash64"
        ),
        eval_fingerprint = "fp",
        gens_done = 1L,
        bestval_history = 1,
        best_mem = 0.5,
        best_val = 1,
        par_names = "a",
        ## the first launch's directory was moved away by hand
        trace_dirs = c("trial_trace_20261221_000000_hostA_9", as.character(fs::path_file(mine))),
        trace_dirs_incomplete = FALSE,
        clean_slate = clean_slate
      ),
      fs::path(out_dir, "checkpoint.rds")
    )
    ## what calibrate_dynamic_fire() loads under resume = "auto": all of out_dir
    cache <- .load_eval_cache(out_dir, "a", "fp")
    suppressMessages(.run_deoptim_checkpointed(
      objfn = function(p) 1,
      cfg = cfg,
      par_names = "a",
      control_args = list(NP = 10L, strategy = 3L, trace = FALSE),
      eval_cache = cache,
      eval_fp = "fp",
      out_dir = out_dir,
      trace_dir = fs::dir_create(fs::path(out_dir, "trial_trace_20261223_000000_hostA_3"))
    ))
    cache
  }
  ## the cache scans skip the missing directory without a word (the merge at the end names it)
  expect_no_warning(clean <- search(TRUE))
  expect_null(clean[[.par_key(0.25)]])
  expect_identical(clean[[.par_key(0.5)]], 7)
  expect_identical(search(FALSE)[[.par_key(0.25)]], -99)
  expect_identical(search(FALSE)[[.par_key(0.5)]], 7)
})

test_that("merging takes rows on the search's fingerprint only, in time order", {
  out_dir <- withr::local_tempdir()
  put <- function(dir, file, ...) {
    fs::dir_create(fs::path(out_dir, dir))
    utils::write.csv(data.frame(...), fs::path(out_dir, dir, file), row.names = FALSE)
    fs::path(out_dir, dir)
  }
  ## an earlier launch of this search across the autumn clock change: 01:50 CDT is 06:50 UTC,
  ## 01:10 CST is 07:10 UTC, so sorting the stamps as text would put the second row first
  ## A fingerprint of digits with a leading zero, which read.csv() would take for a number that
  ## no longer matches, and a parameter value that needs all 17 digits (.fmt_par()), which
  ## write.csv() would round to 15.
  fp <- "0123456789012345"
  exact <- sprintf("%.17g", 0.1 + 0.2)
  early <- put(
    "trial_trace_20261031_220000_hostA_11",
    "worker_hostA_11.csv",
    wall_clock_iso = c("2026-11-01T01:50:00.000-0500", "2026-11-01T01:10:00.000-0600"),
    par_a = c(exact, "2"),
    total = c(1, 2),
    eval_fp = fp
  )
  ## this launch, with a loss component the earlier one did not have
  own <- put(
    "trial_trace_20261101_090000_hostA_12",
    "worker_hostA_12.csv",
    wall_clock_iso = "2026-11-01T09:00:00.000-0600",
    par_a = 3,
    total = 3,
    eval_fp = fp,
    comp_new = 0.5
  )
  ## another configuration's unfinished launch, and one written before the fingerprint
  other <- put(
    "trial_trace_20261020_100000_hostB_13",
    "worker_hostB_13.csv",
    wall_clock_iso = "2026-10-20T10:00:00.000-0500",
    par_a = 9,
    total = 9,
    eval_fp = "other"
  )
  legacy <- put(
    "trial_trace_20260811_110021",
    "worker_99.csv",
    wall_clock_iso = "2026-08-11T11:00:21.000-0500",
    par_a = 8,
    total = 8
  )

  expect_warning(
    path <- .merge_trial_trace(c(early, own, other, legacy), out_dir, fp),
    "2 trial-trace file[(]s[)] of the launches this search continues hold rows under another"
  )
  merged <- utils::read.csv(path)
  expect_identical(merged$par_a, c(0.1 + 0.2, 2, 3))
  expect_equal(merged$comp_new, c(NA, NA, 0.5))
  ## what was merged is gone; the other configuration's and the legacy files are untouched
  expect_false(fs::dir_exists(early))
  expect_false(fs::dir_exists(own))
  expect_true(fs::file_exists(fs::path(other, "worker_hostB_13.csv")))
  expect_true(fs::file_exists(fs::path(legacy, "worker_99.csv")))
})

test_that("a failure tidying the trace directories warns and keeps the merged trace", {
  out_dir <- withr::local_tempdir()
  dir <- fs::dir_create(fs::path(out_dir, "trial_trace_20261222_101500_hostA_1"))
  utils::write.csv(
    data.frame(
      wall_clock_iso = "2026-12-22T10:15:00.000-0600",
      par_a = 1,
      total = 1,
      eval_fp = "fp"
    ),
    fs::path(dir, "worker_hostA_1.csv"),
    row.names = FALSE
  )
  local_mocked_bindings(file_delete = function(...) stop("stale file handle"), .package = "fs")
  expect_warning(
    path <- .merge_trial_trace(dir, out_dir, "fp"),
    "could not tidy the trial-trace directories: stale file handle"
  )
  expect_identical(utils::read.csv(path)$par_a, 1L)
})
