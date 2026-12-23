## Tests for the Dynamic Fire calibration pure-data helpers (Phase 8a).
## Fixtures under inst/testdata/ are sampled from real LANDIS-II rep01 outputs; the shared ones
## built in R (.searchable_par_names(), .make_min_template_dir(), ...) are in
## helper-calibration-fixtures.R.

test_that("calibration_par_names() is the canonical 12-entry vector", {
  nm <- calibration_par_names()
  expect_type(nm, "character")
  expect_length(nm, 12L)
  expect_setequal(
    nm,
    c(
      "SeverityCalibrationFactor",
      "SpHiProp",
      "SumHiProp",
      "FallHiProp",
      "IgnProb_Conifer",
      "IgnProb_ConiferPlantation",
      "IgnProb_Deciduous",
      "IgnProb_Slash",
      "IgnProb_Open",
      "NumFires",
      "NumFiresMultiplier",
      "DamageAgeMultiplier"
    )
  )
})

test_that("parse_dynamic_fire_logs() reads sample event + summary logs", {
  rep_dir <- withr::local_tempdir()
  fs::dir_create(fs::path(rep_dir, "fire"))
  fs::file_copy(
    system.file("testdata", "dynamic-fire-event-log-sample.csv", package = "landisutils"),
    fs::path(rep_dir, "fire", "dynamic-fire-event-log.csv")
  )
  fs::file_copy(
    system.file("testdata", "dynamic-fire-summary-log-sample.csv", package = "landisutils"),
    fs::path(rep_dir, "fire", "dynamic-fire-summary-log.csv")
  )

  parsed <- parse_dynamic_fire_logs(rep_dir, pixel_area_ha = 1)

  expect_named(
    parsed,
    c(
      "n_fires_by_year",
      "fire_sizes_ha",
      "events",
      "total_sites_burned",
      "n_events",
      "area_by_fuel_ha",
      "overstory_mortality"
    )
  )
  expect_s3_class(parsed$n_fires_by_year, "tbl_df")
  expect_named(parsed$n_fires_by_year, c("year", "n_fires"))
  ## The sample log spans Time 0-6 and its Time 0 row is LANDIS's initial state, not a simulated
  ## year. It must not survive parsing: left in, it is an extra row in the rate denominator and an
  ## extra zero in every count distribution. The fixture has carried that row all along and nothing
  ## asserted on it, which is how a 16x error in the count component sat behind a green suite --
  ## every OTHER fixture is modelled on sim_mock(), which correctly starts at year 1.
  expect_equal(min(parsed$n_fires_by_year$year), 1L)
  expect_equal(nrow(parsed$n_fires_by_year), 6L)
  expect_false(0L %in% parsed$n_fires_by_year$year)
  ## sample has 4 events. Sizes come from SitesChecked (537, 3, 49, 3): the log's DamagedSites
  ## (538, 4, 50, 4) is one more than the burned cells on every event.
  expect_equal(parsed$n_events, 4L)
  expect_equal(parsed$fire_sizes_ha, c(3, 3, 49, 537))
  expect_equal(parsed$total_sites_burned, 537L + 3L + 49L + 3L)
  ## MeanSeverity is divided by DamagedSites, so it is rescaled onto the burned cells: the
  ## three-cell fires logged at 0.75 are three cells at severity 1.
  expect_equal(parsed$events$mean_severity[parsed$events$sites == 3L], c(1, 1))
  expect_equal(
    parsed$events$mean_severity[parsed$events$sites == 537L],
    4.397769516728625 * 538 / 537
  )
  ## eco column trimmed of leading/trailing whitespace
  expect_equal(unique(parsed$events$eco), "FRU59")
  ## no severity-*.tif / FuelType-*.tif in the test fixture -> area_by_fuel_ha NULL
  expect_null(parsed$area_by_fuel_ha)
})

test_that("parse_dynamic_fire_logs() warns when DamagedSites is not SitesChecked + 1", {
  rep_dir <- withr::local_tempdir()
  fs::dir_create(fs::path(rep_dir, "fire"))
  ev <- readLines(system.file(
    "testdata",
    "dynamic-fire-event-log-sample.csv",
    package = "landisutils"
  ))
  ## Make the second event log as many damaged sites as it checked.
  ev[3] <- sub(", 3, 0, 0.75, 4,", ", 3, 0, 0.75, 3,", ev[3], fixed = TRUE)
  writeLines(ev, fs::path(rep_dir, "fire", "dynamic-fire-event-log.csv"))
  fs::file_copy(
    system.file("testdata", "dynamic-fire-summary-log-sample.csv", package = "landisutils"),
    fs::path(rep_dir, "fire", "dynamic-fire-summary-log.csv")
  )

  expect_warning(parse_dynamic_fire_logs(rep_dir), "consistently on 1 of 4 events")
})

test_that("parse_dynamic_fire_logs() reads a log with DamagedSites fixed to SitesChecked", {
  rep_dir <- withr::local_tempdir()
  fs::dir_create(fs::path(rep_dir, "fire"))
  ev <- readLines(system.file(
    "testdata",
    "dynamic-fire-event-log-sample.csv",
    package = "landisutils"
  ))
  ## As a fixed extension writes it: DamagedSites equals SitesChecked, and MeanSeverity is the
  ## mean over the burned cells.
  ev[2] <- sub(", 537, 335, 4.397769516728625, 538,", ", 537, 335, 4.4, 537,", ev[2], fixed = TRUE)
  ev[c(3, 5)] <- sub(", 3, 0, 0.75, 4,", ", 3, 0, 1, 3,", ev[c(3, 5)], fixed = TRUE)
  ev[4] <- sub(", 49, 0, 3.38, 50,", ", 49, 0, 3.45, 49,", ev[4], fixed = TRUE)
  writeLines(ev, fs::path(rep_dir, "fire", "dynamic-fire-event-log.csv"))
  fs::file_copy(
    system.file("testdata", "dynamic-fire-summary-log-sample.csv", package = "landisutils"),
    fs::path(rep_dir, "fire", "dynamic-fire-summary-log.csv")
  )

  expect_no_warning(parsed <- parse_dynamic_fire_logs(rep_dir))
  expect_equal(parsed$fire_sizes_ha, c(3, 3, 49, 537))
  expect_equal(parsed$events$mean_severity, c(4.4, 1, 3.45, 1))
})

test_that("parse_dynamic_fire_logs() warns on a log mixing the two DamagedSites relations", {
  rep_dir <- withr::local_tempdir()
  fs::dir_create(fs::path(rep_dir, "fire"))
  ev <- readLines(system.file(
    "testdata",
    "dynamic-fire-event-log-sample.csv",
    package = "landisutils"
  ))
  ## First event fixed (equal), the other three as published (+ 1).
  ev[2] <- sub(", 4.397769516728625, 538,", ", 4.4, 537,", ev[2], fixed = TRUE)
  writeLines(ev, fs::path(rep_dir, "fire", "dynamic-fire-event-log.csv"))
  fs::file_copy(
    system.file("testdata", "dynamic-fire-summary-log-sample.csv", package = "landisutils"),
    fs::path(rep_dir, "fire", "dynamic-fire-summary-log.csv")
  )

  expect_warning(
    parse_dynamic_fire_logs(rep_dir),
    "consistently on 3 of 4 events \\(first at row 2\\)"
  )
})

test_that("the cell area comes from the scenario's CellLength and must agree with it", {
  dir <- withr::local_tempdir()
  writeLines(c("LandisData  \"Scenario\"", "CellLength    120"), fs::path(dir, "scenario.txt"))

  expect_equal(.resolve_pixel_area_ha(dir), 1.44)
  expect_equal(.resolve_pixel_area_ha(dir, 1.44), 1.44)
  ## The drivers never passed one, so every trial on a 120 m grid was scored in cells.
  expect_snapshot(error = TRUE, .resolve_pixel_area_ha(dir, 1))
})

test_that("observed targets built on a different grid are refused", {
  dir <- withr::local_tempdir()
  writeLines(c("LandisData  \"Scenario\"", "CellLength    120"), fs::path(dir, "scenario.txt"))

  expect_invisible(.check_observed_pixel_area(list(pixel_area_ha = 1.44), dir))
  expect_snapshot(error = TRUE, .check_observed_pixel_area(list(pixel_area_ha = 1), dir))

  ## A mock template with no CellLength has no grid to disagree with.
  mock <- withr::local_tempdir()
  writeLines("LandisData  \"Scenario\"", fs::path(mock, "scenario.txt"))
  expect_null(.check_observed_pixel_area(list(pixel_area_ha = 1), mock))
})

test_that("parse_dynamic_fire_logs() errors clearly when logs are missing", {
  rep_dir <- withr::local_tempdir()
  expect_error(parse_dynamic_fire_logs(rep_dir), "Dynamic Fire logs not found")
})

test_that("parse_dynamic_fire_logs() populates area_by_fuel_ha from severity x FuelType rasters", {
  ## Set up a synthetic rep_dir with paired severity + FuelType maps so the
  ## internal .read_burned_area_by_fuel() helper has something to read.
  rep_dir <- withr::local_tempdir()
  fs::dir_create(fs::path(rep_dir, "fire"))
  fs::file_copy(
    system.file("testdata", "dynamic-fire-event-log-sample.csv", package = "landisutils"),
    fs::path(rep_dir, "fire", "dynamic-fire-event-log.csv")
  )
  fs::file_copy(
    system.file("testdata", "dynamic-fire-summary-log-sample.csv", package = "landisutils"),
    fs::path(rep_dir, "fire", "dynamic-fire-summary-log.csv")
  )
  ## The run's own FuelTypeTable, which names each fuel-type index's base type.
  fs::file_copy(
    system.file("testdata", "dynamic-fire-sample.txt", package = "landisutils"),
    fs::path(rep_dir, "dynamic-fire.txt")
  )

  ## 10x10 fuel grid: half Conifer, half Open. Dynamic Fuels writes the fuel-type index + 1, so
  ## index 1 (C1, Conifer) is 2 on the map and index 16 (O1a, Open) is 17.
  fuel_mat <- matrix(rep(c(rep(2L, 5L), rep(17L, 5L)), 10L), nrow = 10L, byrow = TRUE)
  fuel_r <- terra::rast(fuel_mat, extent = terra::ext(0, 100, 0, 100))

  ## Timestep 1: 6 cells burn -- 4 Conifer, 2 Open.
  sev1_mat <- matrix(0L, 10L, 10L)
  sev1_mat[1L, 1L:4L] <- 3L ## 4 Conifer cells (cols 1-4 in row 1)
  sev1_mat[1L, 6L:7L] <- 2L ## 2 Open cells (cols 6-7 in row 1)
  sev1 <- terra::rast(sev1_mat, extent = terra::ext(0, 100, 0, 100))
  terra::writeRaster(sev1, fs::path(rep_dir, "fire", "severity-1.tif"), overwrite = TRUE)
  terra::writeRaster(fuel_r, fs::path(rep_dir, "fire", "FuelType-1.tif"), overwrite = TRUE)

  ## Timestep 2: 3 more cells burn, all Open.
  sev2_mat <- matrix(0L, 10L, 10L)
  sev2_mat[2L, 8L:10L] <- 4L ## 3 Open cells in row 2 (cols 8-10)
  sev2 <- terra::rast(sev2_mat, extent = terra::ext(0, 100, 0, 100))
  terra::writeRaster(sev2, fs::path(rep_dir, "fire", "severity-2.tif"), overwrite = TRUE)
  terra::writeRaster(fuel_r, fs::path(rep_dir, "fire", "FuelType-2.tif"), overwrite = TRUE)

  parsed <- parse_dynamic_fire_logs(rep_dir, pixel_area_ha = 0.01)
  abf <- parsed$area_by_fuel_ha
  expect_false(is.null(abf))
  expect_named(abf, c("fuel_code", "fuel_index", "base", "cells", "area_ha"))
  expect_equal(abf$fuel_index, abf$fuel_code - 1L)
  expect_equal(abf$base, c("Conifer", "Open"))
  expect_equal(abf$cells[abf$fuel_code == 2L], 4L)
  expect_equal(abf$cells[abf$fuel_code == 17L], 5L) ## 2 + 3
  ## Cell-timestep accounting (not unique cells): each cell-burn counts once
  expect_equal(sum(abf$cells), 9L)
  expect_equal(sum(abf$area_ha), 9L * 0.01)
})

test_that("the burned area by fuel reads the fuel codes from a `label` column too", {
  rep_dir <- withr::local_tempdir()
  fs::dir_create(fs::path(rep_dir, "fire"))
  fs::file_copy(
    system.file("testdata", "dynamic-fire-sample.txt", package = "landisutils"),
    fs::path(rep_dir, "dynamic-fire.txt")
  )
  ext <- terra::ext(0, 20, 0, 20)
  ## two Conifer cells (map value 2) burn, one Open cell (17) is active but unburned
  fuel <- terra::rast(matrix(c(2L, 2L, 17L, 17L), 2L, byrow = TRUE), extent = ext)
  sev <- terra::rast(matrix(c(3L, 4L, 1L, 0L), 2L, byrow = TRUE), extent = ext)
  terra::writeRaster(sev, fs::path(rep_dir, "fire", "severity-1.tif"))
  terra::writeRaster(fuel, fs::path(rep_dir, "fire", "FuelType-1.tif"))
  ## as terra::freq() names the column for a raster it reads as categorical
  real_freq <- terra::freq
  local_mocked_bindings(
    freq = function(x, ...) {
      f <- real_freq(x, ...)
      names(f)[names(f) == "value"] <- "label"
      f
    },
    .package = "terra"
  )
  abf <- .read_burned_area_by_fuel(rep_dir, pixel_area_ha = 0.5)
  expect_identical(abf$fuel_code, 2L)
  expect_identical(abf$base, "Conifer")
  expect_identical(abf$cells, 2L)
  expect_equal(abf$area_ha, 1)
})

test_that("parse_dynamic_fire_logs() excludes severity == 1 cells (active-but-unburned)", {
  ## Regression for the "whole-landscape mis-attribution" bug: Dynamic Fire
  ## severity encodes 0 = inactive, 1 = active-but-unburned this timestep,
  ## 2 = burned with no cohort damaged, and severity + 2 for a damaged cell. The helper must use
  ## `severity > 1` (NOT `> 0`); otherwise it counts every active cell as
  ## burned and trains `L_area_fuel` against landscape-fuel composition
  ## rather than burned area. Same `> 1` convention as the projects that
  ## consume these outputs.
  rep_dir <- withr::local_tempdir()
  fs::dir_create(fs::path(rep_dir, "fire"))
  fs::file_copy(
    system.file("testdata", "dynamic-fire-event-log-sample.csv", package = "landisutils"),
    fs::path(rep_dir, "fire", "dynamic-fire-event-log.csv")
  )
  fs::file_copy(
    system.file("testdata", "dynamic-fire-summary-log-sample.csv", package = "landisutils"),
    fs::path(rep_dir, "fire", "dynamic-fire-summary-log.csv")
  )
  fs::file_copy(
    system.file("testdata", "dynamic-fire-sample.txt", package = "landisutils"),
    fs::path(rep_dir, "dynamic-fire.txt")
  )

  ## 4x4 fuel grid: all Conifer (map value 2, fuel-type index 1).
  fuel_r <- terra::rast(matrix(rep(2L, 16L), nrow = 4L), extent = terra::ext(0, 40, 0, 40))

  ## Severity layout (4 rows x 4 cols):
  ##   Row 1: [1 1 1 1]   <- 4 active-but-unburned
  ##   Row 2: [1 1 1 1]   <- 4 active-but-unburned
  ##   Row 3: [1 1 1 3]   <- 3 active-but-unburned, 1 BURNED (class 3)
  ##   Row 4: [2 4 0 0]   <- 2 BURNED (class 2, 4), 2 inactive
  ## With the bug (`> 0`): 14 cells counted (all active = 11 + 3 burned).
  ## With the fix (`> 1`):  3 cells counted (only true burns).
  sev_mat <- matrix(0L, 4L, 4L)
  sev_mat[1L, ] <- 1L
  sev_mat[2L, ] <- 1L
  sev_mat[3L, 1L:3L] <- 1L
  sev_mat[3L, 4L] <- 3L
  sev_mat[4L, 1L] <- 2L
  sev_mat[4L, 2L] <- 4L
  sev_r <- terra::rast(sev_mat, extent = terra::ext(0, 40, 0, 40))
  terra::writeRaster(sev_r, fs::path(rep_dir, "fire", "severity-1.tif"), overwrite = TRUE)
  terra::writeRaster(fuel_r, fs::path(rep_dir, "fire", "FuelType-1.tif"), overwrite = TRUE)

  parsed <- parse_dynamic_fire_logs(rep_dir, pixel_area_ha = 1.0)
  expect_equal(sum(parsed$area_by_fuel_ha$cells), 3L)
  expect_equal(parsed$area_by_fuel_ha$cells[parsed$area_by_fuel_ha$fuel_code == 2L], 3L)
})

test_that("parse_dynamic_fire_logs() area_by_fuel_ha is NULL when FuelType companion is absent", {
  rep_dir <- withr::local_tempdir()
  fs::dir_create(fs::path(rep_dir, "fire"))
  fs::file_copy(
    system.file("testdata", "dynamic-fire-event-log-sample.csv", package = "landisutils"),
    fs::path(rep_dir, "fire", "dynamic-fire-event-log.csv")
  )
  fs::file_copy(
    system.file("testdata", "dynamic-fire-summary-log-sample.csv", package = "landisutils"),
    fs::path(rep_dir, "fire", "dynamic-fire-summary-log.csv")
  )
  ## Severity tif present but no companion FuelType tif -> attribution falls
  ## back to NULL (legacy event-based attribution kicks in downstream).
  sev_r <- terra::rast(matrix(0L, 5L, 5L), extent = terra::ext(0, 50, 0, 50))
  terra::values(sev_r)[1L] <- 3L
  terra::writeRaster(sev_r, fs::path(rep_dir, "fire", "severity-1.tif"), overwrite = TRUE)

  parsed <- parse_dynamic_fire_logs(rep_dir)
  expect_null(parsed$area_by_fuel_ha)
})

## A `dynamic-fire.txt` holding just a FuelTypeTable, written by the package's own writer.
.fuel_type_table_txt <- function(ftt = defaultFuelTypeTable()) {
  c(
    "LandisData  \"Dynamic Fire System\"",
    "",
    as.character(insertFuelTypeTable(ftt)),
    "SeverityCalibrationFactor    1"
  )
}

## A replicate directory with one timestep's severity and FuelType maps, in one row of cells so the
## reader's vertical flip cannot reorder them, and a `dynamic-fire.txt` when `fire_txt` is given.
.mk_fuel_rep <- function(sev, fuel, fire_txt = NULL, env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = env)
  fs::dir_create(fs::path(dir, "fire"))
  r <- terra::rast(nrows = 1, ncols = length(sev), xmin = 0, xmax = length(sev), ymin = 0, ymax = 1)
  terra::values(r) <- sev
  terra::writeRaster(r, fs::path(dir, "fire", "severity-1.tif"), datatype = "INT2S")
  terra::values(r) <- fuel
  terra::writeRaster(r, fs::path(dir, "fire", "FuelType-1.tif"), datatype = "INT2S")
  if (!is.null(fire_txt)) {
    writeLines(fire_txt, fs::path(dir, "dynamic-fire.txt"))
  }
  dir
}

test_that(".read_fuel_type_table() reads back the table insertFuelTypeTable() writes", {
  f <- withr::local_tempfile(fileext = ".txt")
  writeLines(.fuel_type_table_txt(), f)
  ftt <- .read_fuel_type_table(f)
  expect_equal(ftt$Index, defaultFuelTypeTable()$Index)
  expect_equal(ftt$Base, defaultFuelTypeTable()$Base)
  expect_equal(ftt$Surface, defaultFuelTypeTable()$Surface)
  sample_txt <- system.file("testdata", "dynamic-fire-sample.txt", package = "landisutils")
  expect_equal(nrow(.read_fuel_type_table(sample_txt)), 17L)

  writeLines(c("LandisData  \"Dynamic Fire System\"", "", "SeverityCalibrationFactor    1"), f)
  expect_null(.read_fuel_type_table(f))

  ## Index 0 is the extension's "no fuel type", and a NoFuel base says the same; an index the
  ## table does not list has no base either.
  ftt <- data.frame(Index = c(0L, 1L, 2L), Base = c("Conifer", "NoFuel", "Open"))
  expect_equal(.fuel_index_base(c(0L, 1L, 2L, 99L), ftt), c(NA, NA, "Open", NA))
})

test_that("FuelType map values are read as fuel-type index + 1, through the run's own table", {
  ## A table whose index 5 is Deciduous, where defaultFuelTypeTable() has C5, a Conifer: the base
  ## must come from the table the run used. The BC provincial code table, which the simulated side
  ## was once read through, calls map value 6 C-6 and so ConiferPlantation.
  ftt <- defaultFuelTypeTable()
  ftt$Base[ftt$Index == 5] <- "Deciduous"
  ## Map values: 6 is index 5, 1 is an active cell with no fuel type, 0 is an inactive cell.
  ## Severity values above 1 are burned; the fourth cell is active and unburned.
  rep_dir <- .mk_fuel_rep(
    sev = c(3L, 4L, 2L, 1L, 0L),
    fuel = c(6L, 6L, 1L, 6L, 0L),
    fire_txt = .fuel_type_table_txt(ftt)
  )

  expect_no_warning(out <- .read_burned_area_by_fuel(rep_dir, pixel_area_ha = 1.44))
  expect_named(out, c("fuel_code", "fuel_index", "base", "cells", "area_ha"))
  expect_equal(out$fuel_code, c(1L, 6L))
  expect_equal(out$fuel_index, c(0L, 5L))
  expect_equal(out$base, c(NA, "Deciduous"))
  expect_equal(out$cells, c(1L, 2L))
  expect_equal(out$area_ha, c(1, 2) * 1.44)
})

test_that("a replicate without a FuelTypeTable falls back to the default table, with a warning", {
  rep_dir <- .mk_fuel_rep(sev = c(3L, 3L, 5L), fuel = c(6L, 9L, 9L))
  expect_warning(
    out <- .read_burned_area_by_fuel(rep_dir, pixel_area_ha = 1),
    "No FuelTypeTable could be read"
  )
  ## Indices 5 and 8: C5 and D1 in defaultFuelTypeTable().
  expect_equal(out$base, c("Conifer", "Deciduous"))
  expect_equal(out$cells, c(1L, 2L))
})

test_that("a burned fuel-type index the run's table does not list warns and gets no base", {
  rep_dir <- .mk_fuel_rep(sev = c(3L, 3L), fuel = c(31L, 6L), fire_txt = .fuel_type_table_txt())
  expect_warning(
    out <- .read_burned_area_by_fuel(rep_dir, pixel_area_ha = 1),
    "index\\(es\\) 30 that the run's FuelTypeTable does not list"
  )
  expect_equal(out$fuel_code, c(6L, 31L))
  expect_equal(out$base, c("Conifer", NA))
})

test_that(".chi_sq_area_by_fuel prefers cell-based attribution when available, falls back when not", {
  ## Two minimal reps: rep1 has area_by_fuel_ha (cell-based), rep2 does not.
  ## When ANY rep is missing the field, fallback to legacy event-based.
  rep_cells <- list(
    n_fires_by_year = tibble::tibble(year = 1:5, n_fires = rep(1L, 5L)),
    fire_sizes_ha = c(10, 20, 30, 40, 50),
    events = tibble::tibble(
      year = 1:5,
      eco = "MOCK",
      init_fuel = c(1L, 1L, 1L, 1L, 1L), ## all conifer ignition
      sites = c(10L, 20L, 30L, 40L, 50L),
      mean_severity = c(2, 3, 2, 3, 2)
    ),
    area_by_fuel_ha = tibble::tibble(
      fuel_code = c(2L, 17L), ## map values: indices 1 (C1) and 16 (O1a)
      fuel_index = c(1L, 16L),
      base = c("Conifer", "Open"),
      cells = c(80L, 70L),
      area_ha = c(80, 70) ## cell-based: events spread into Open (not just ignition fuel)
    )
  )
  rep_no_cells <- rep_cells
  rep_no_cells$area_by_fuel_ha <- NULL

  observed <- list(
    primary = list(
      area_by_fuel_ha = tibble::tibble(base = c("Conifer", "Open"), area_ha = c(60, 90))
    ),
    fuel_code_to_base = c("1" = "Conifer", "13" = "Open"),
    pixel_area_ha = 1
  )

  loss_cell <- .chi_sq_area_by_fuel(list(rep_cells), observed$primary, observed)
  loss_legacy <- .chi_sq_area_by_fuel(list(rep_no_cells), observed$primary, observed)
  ## With cell-based attribution, both Conifer and Open get nonzero sim mass
  ## (80/150 and 70/150), reasonably close to obs (60/150 and 90/150).
  ## With legacy event-based, ALL sim mass is Conifer (1/1 and 0/1), maximally
  ## mismatched against obs Conifer/Open split -> larger chi-sq.
  expect_lt(loss_cell, loss_legacy)
})

test_that(".chi_sq_area_by_fuel uses cell-based path when some reps have 0 events (area_by_fuel_ha = NULL)", {
  ## Regression for the v0.0.52/0.0.53 gate bug: the old gate
  ## `all(has_cell_attr)` was strict-NULL, so any zero-event rep (which
  ## correctly returns area_by_fuel_ha = NULL because no severity/FuelType
  ## tifs are written) flipped the whole trial into the legacy event-based
  ## fallback. In low-fire-rate calibrations (e.g. one fire regime unit with
  ## ~1 event per rep-year), most trials had at least one zero-event rep,
  ## so cell-based attribution NEVER engaged in practice. Worse, the gate
  ## was stochastic: a trial where all reps fired returned a tiny chi-sq
  ## via the cell path; a trial where any rep didn't fire jumped to the
  ## legacy path with a 100x larger chi-sq. DEoptim's loss surface
  ## ratcheted on this stochastic gate flip rather than on parameter
  ## response.
  ##
  ## Fix: a zero-event rep with NULL area_by_fuel_ha is still
  ## "cell-attribution-capable" -- it just has nothing to contribute.
  ## Drop those reps before binding; only fall back when a rep HAS events
  ## but is missing area_by_fuel_ha (mock simulator, Dynamic Fuels
  ## disabled).
  rep_with_fires <- list(
    n_fires_by_year = tibble::tibble(year = 1:3, n_fires = c(0L, 1L, 0L)),
    fire_sizes_ha = 30,
    events = tibble::tibble(
      year = 2L,
      eco = "MOCK",
      init_fuel = 1L,
      sites = 30L,
      mean_severity = 2
    ),
    area_by_fuel_ha = tibble::tibble(
      fuel_code = 2L,
      fuel_index = 1L,
      base = "Conifer",
      cells = 30L,
      area_ha = 30
    )
  )
  rep_zero_fires <- list(
    n_fires_by_year = tibble::tibble(year = 1:3, n_fires = c(0L, 0L, 0L)),
    fire_sizes_ha = numeric(0),
    events = tibble::tibble(
      year = integer(0),
      eco = character(0),
      init_fuel = integer(0),
      sites = integer(0),
      mean_severity = numeric(0)
    ),
    area_by_fuel_ha = NULL ## correctly NULL: no fires -> no severity tifs
  )
  observed <- list(
    primary = list(area_by_fuel_ha = tibble::tibble(base = "Conifer", area_ha = 25)),
    fuel_code_to_base = c("1" = "Conifer"),
    pixel_area_ha = 1
  )

  ## Mixed reps: one with fires (area_by_fuel_ha populated), one with zero
  ## fires (area_by_fuel_ha NULL). New gate accepts both as cell-capable;
  ## old gate would have fallen back to legacy.
  mixed <- .chi_sq_area_by_fuel(list(rep_with_fires, rep_zero_fires), observed$primary, observed)

  ## Reference: pure cell-based call with only the firing rep. Should
  ## match exactly -- the zero-fire rep contributes nothing.
  ref <- .chi_sq_area_by_fuel(list(rep_with_fires), observed$primary, observed)
  expect_equal(mixed, ref, tolerance = 1e-12)

  ## Sanity: both should be small (sim and obs are both 100% Conifer over
  ## the union of bases -- Laplace smoothing keeps it nonzero but tiny).
  expect_lt(mixed, 0.05)
})

test_that(".chi_sq_area_by_fuel falls back to legacy when reps have events but no area_by_fuel_ha", {
  ## Complement of the previous test: a rep that ran but didn't emit
  ## area_by_fuel_ha (e.g. payload from landisutils < 0.0.52, mock
  ## simulator, or Dynamic Fuels disabled) should still trigger the
  ## legacy fallback -- not be silently dropped.
  rep_events_no_cells <- list(
    events = tibble::tibble(
      year = 1L,
      eco = "MOCK",
      init_fuel = 1L,
      sites = 10L,
      mean_severity = 2
    ),
    area_by_fuel_ha = NULL ## has events but missing cell-based summary
  )
  observed <- list(
    primary = list(area_by_fuel_ha = tibble::tibble(base = "Conifer", area_ha = 5)),
    fuel_code_to_base = c("1" = "Conifer"),
    pixel_area_ha = 1
  )
  ## Should compute via legacy event-based path, not return the
  ## "no fires" penalty 1.0.
  result <- .chi_sq_area_by_fuel(list(rep_events_no_cells), observed$primary, observed)
  expect_true(is.finite(result))
  expect_lt(result, 1.0) ## not the no-fires penalty
})

test_that(".chi_sq_area_by_fuel scores replicates by their own base, not the observed code table", {
  rep <- list(
    events = tibble::tibble(
      year = 1L,
      eco = "MOCK",
      init_fuel = 5L,
      sites = 100L,
      mean_severity = 2
    ),
    area_by_fuel_ha = tibble::tibble(
      fuel_code = 6L,
      fuel_index = 5L,
      base = "Conifer",
      cells = 100L,
      area_ha = 100
    )
  )
  observed <- list(
    primary = list(area_by_fuel_ha = tibble::tibble(base = "Conifer", area_ha = 100, cells = 100L)),
    ## Read through this table, map value 6 is C-6 and so ConiferPlantation: the old defect, which
    ## scored a landscape burning only C-5 against itself as a complete mismatch.
    fuel_code_to_base = bc_fuel_code_to_base(),
    pixel_area_ha = 1
  )
  expect_lt(.chi_sq_area_by_fuel(list(rep), observed$primary, observed), 0.05)
})

test_that(".chi_sq_area_by_fuel decodes a replicate parsed before 0.0.168, warning once", {
  pre <- list(
    events = tibble::tibble(
      year = 1L,
      eco = "MOCK",
      init_fuel = 5L,
      sites = 150L,
      mean_severity = 2
    ),
    ## As landisutils < 0.0.168 wrote it: the raw FuelType map value, and no base.
    area_by_fuel_ha = tibble::tibble(
      fuel_code = c(6L, 9L),
      cells = c(100L, 50L),
      area_ha = c(100, 50)
    )
  )
  post <- pre
  post$area_by_fuel_ha$base <- c("Conifer", "Deciduous") ## indices 5 (C5) and 8 (D1)
  observed <- list(
    primary = list(
      area_by_fuel_ha = tibble::tibble(base = c("Conifer", "Deciduous"), area_ha = c(60, 40))
    ),
    fuel_code_to_base = bc_fuel_code_to_base(),
    pixel_area_ha = 1
  )

  ## Another test in this process may already have raised the once-per-session warning.
  rm(list = ls(.warned_once), envir = .warned_once)
  expect_warning(
    loss_pre <- .chi_sq_area_by_fuel(list(pre), observed$primary, observed),
    "parsed before landisutils 0.0.168"
  )
  expect_equal(loss_pre, .chi_sq_area_by_fuel(list(post), observed$primary, observed))
  ## Rescoring the same payload, as every candidate or figure does, stays quiet.
  expect_no_warning(.chi_sq_area_by_fuel(list(pre), observed$primary, observed))
})

test_that("the legacy InitFuel attribution reads the index through the default FuelTypeTable", {
  ## InitFuel is a fuel-type index with no offset; 16 is O1a, an Open fuel. The BC code table has
  ## no code 16, so read through it the event vanished and the trial scored the no-fire penalty.
  rep <- list(
    events = tibble::tibble(
      year = 1L,
      eco = "MOCK",
      init_fuel = 16L,
      sites = 10L,
      mean_severity = 2
    ),
    area_by_fuel_ha = NULL
  )
  observed <- list(
    primary = list(area_by_fuel_ha = tibble::tibble(base = "Open", area_ha = 10)),
    fuel_code_to_base = bc_fuel_code_to_base(),
    pixel_area_ha = 1
  )
  expect_lt(.chi_sq_area_by_fuel(list(rep), observed$primary, observed), 0.05)
})

test_that("patch_fire_config() rewrites SeverityCalibrationFactor / HiProp / IgnProb", {
  scenario_dir <- withr::local_tempdir()
  fs::file_copy(
    system.file("testdata", "dynamic-fire-sample.txt", package = "landisutils"),
    fs::path(scenario_dir, "dynamic-fire.txt")
  )

  cand <- c(
    SeverityCalibrationFactor = 1.7,
    SpHiProp = 0.42,
    SumHiProp = 0.63,
    FallHiProp = 0.17,
    IgnProb_Conifer = 0.8,
    IgnProb_ConiferPlantation = 1.2,
    IgnProb_Deciduous = 1.0,
    IgnProb_Slash = 0.5,
    IgnProb_Open = 1.5
  )

  out_path <- patch_fire_config(scenario_dir, cand)
  expect_true(fs::file_exists(out_path))
  patched <- readLines(out_path)

  ## (1) SeverityCalibrationFactor scalar line replaced
  sev_line <- grep("^SeverityCalibrationFactor", patched, value = TRUE)
  expect_length(sev_line, 1L)
  expect_match(sev_line, "SeverityCalibrationFactor\\s+1\\.7")

  ## (2) FireSizesTable: first data row should have SpHiProp/SumHiProp/FallHiProp
  ##     in columns 8/11/14
  fs_hdr <- grep(">>\\s+Fire Sizes", patched)
  i <- fs_hdr + 1L
  while (grepl("^[[:space:]]*>>", patched[i]) || !nzchar(trimws(patched[i]))) {
    i <- i + 1L
  }
  parts <- strsplit(trimws(patched[i]), "\\s+")[[1]]
  expect_equal(as.numeric(parts[8L]), 0.42)
  expect_equal(as.numeric(parts[11L]), 0.63)
  expect_equal(as.numeric(parts[14L]), 0.17)

  ## (3) FuelTypeTable: IgnProb (col 4) = clamp(default * multiplier, [0, 1]).
  ## Conifer rows had IgnProb = 1.0 -> 0.8 (cand for Conifer = 0.8; no clamp).
  ## ConiferPlantation row (C6) had 1.0 -> 1.2, clamped to 1.0.
  ## Deciduous row (D1) had 0.5 -> 0.5 (cand = 1.0; no clamp).
  ## Open rows had 1.0 -> 1.5, clamped to 1.0.
  ftt_hdr <- grep("^FuelTypeTable[[:space:]]*$", patched)
  j <- ftt_hdr + 1L
  while (grepl("^[[:space:]]*>>", patched[j]) || !nzchar(trimws(patched[j]))) {
    j <- j + 1L
  }
  ## row 1: Conifer C1 -> IgnProb = 0.8
  row1 <- strsplit(trimws(patched[j]), "\\s+")[[1]]
  expect_equal(row1[2L], "Conifer")
  expect_equal(as.numeric(row1[4L]), 0.8)
  ## look ahead for the ConiferPlantation, Deciduous, and Open rows
  saw_cp <- FALSE
  saw_open <- FALSE
  for (k in seq(j, j + 16L)) {
    if (k > length(patched) || !nzchar(trimws(patched[k]))) {
      break
    }
    pk <- strsplit(trimws(patched[k]), "\\s+")[[1]]
    if (length(pk) >= 4L && identical(pk[2L], "ConiferPlantation")) {
      expect_equal(as.numeric(pk[4L]), 1.0) ## 1.0 * 1.2 -> clamped
      saw_cp <- TRUE
    }
    if (length(pk) >= 4L && identical(pk[2L], "Deciduous")) {
      expect_equal(as.numeric(pk[4L]), 0.5)
    }
    if (length(pk) >= 4L && identical(pk[2L], "Open")) {
      expect_equal(as.numeric(pk[4L]), 1.0) ## 1.0 * 1.5 -> clamped
      saw_open <- TRUE
    }
  }
  expect_true(saw_cp)
  expect_true(saw_open)
  ## All emitted IgnProb values must be parseable and within [0, 1]
  emitted <- numeric()
  for (k in seq(j, j + 16L)) {
    if (k > length(patched) || !nzchar(trimws(patched[k]))) {
      break
    }
    pk <- strsplit(trimws(patched[k]), "\\s+")[[1]]
    if (length(pk) >= 4L) {
      emitted <- c(emitted, as.numeric(pk[4L]))
    }
  }
  expect_true(all(emitted >= 0 & emitted <= 1))
})

test_that("patch_fire_config() writes a calibrated NumFires into the fire-size table", {
  scenario_dir <- withr::local_tempdir()
  fs::file_copy(
    system.file("testdata", "dynamic-fire-sample.txt", package = "landisutils"),
    fs::path(scenario_dir, "dynamic-fire.txt")
  )

  patched <- readLines(patch_fire_config(scenario_dir, c(NumFires = 1.75)))
  fs_hdr <- grep(">>\\s+Fire Sizes", patched)
  i <- fs_hdr + 1L
  while (grepl("^[[:space:]]*>>", patched[i]) || !nzchar(trimws(patched[i]))) {
    i <- i + 1L
  }
  parts <- strsplit(trimws(patched[i]), "\\s+")[[1]]

  ## NumFires is the last of the row's 16 fields; nothing else moves.
  expect_length(parts, 16L)
  expect_equal(as.numeric(parts[16L]), 1.75)
  expect_equal(as.numeric(parts[8L]), 0.50)
})

test_that("apply_calibrated_num_fires() replaces the rate only when it is calibrated", {
  fst <- data.frame(EcoCode = 1L, EcoName = "TEST", NumFires = 0.87)

  expect_equal(apply_calibrated_num_fires(fst, c(NumFires = 2.4))$NumFires, 2.4)
  ## A vector without it leaves the observed rate in place.
  expect_equal(apply_calibrated_num_fires(fst, c(SeverityCalibrationFactor = 1))$NumFires, 0.87)
})

## A multi-ecoregion FireSizesTable, because the whole point of the multiplier is what it does to
## rates that DIFFER between ecoregions -- a single-row fixture cannot tell the two forms apart.
.multi_zone_fire_txt <- function(dir) {
  writeLines(
    c(
      "SeverityCalibrationFactor    1",
      "",
      ">>   Fire Sizes",
      ">> EcoCode EcoName Mu Sigma Max SpFMCLo SpFMCHi SpHiProp SumFMCLo SumFMCHi SumHiProp FallFMCLo FallFMCHi FallHiProp OpenFuelIndex NumFires",
      "1    FRT10    4.67    2.10    4139    117    120    0.5    88    119    0.5    120    120    0.5    14    0.5",
      "2    FRT12    3.78    2.79    410352    118    120    0.5    88    119    0.5    120    120    0.5    14    16",
      "",
      "FuelTypeTable",
      ">> Index Base Surface IgnProb a b c q BUI maxBE CBH",
      "1    Conifer    C1    1.0    1    2    3    4    5    6    7"
    ),
    file.path(dir, "dynamic-fire.txt")
  )
  dir
}

.num_fires <- function(dir_or_path) {
  p <- if (fs::is_dir(dir_or_path)) file.path(dir_or_path, "dynamic-fire.txt") else dir_or_path
  ln <- readLines(p)
  rows <- grep("^[0-9]+ +FRT", ln, value = TRUE)
  vapply(
    rows,
    function(r) as.numeric(strsplit(trimws(r), "\\s+")[[1]][16L]),
    numeric(1),
    USE.NAMES = FALSE
  )
}

test_that("patch_fire_config() scales each ecoregion's own rate by NumFiresMultiplier", {
  d <- .multi_zone_fire_txt(withr::local_tempdir())
  expect_equal(.num_fires(d), c(0.5, 16))

  patched <- patch_fire_config(d, c(NumFiresMultiplier = 1.5))

  expect_equal(.num_fires(patched), c(0.75, 24))
  ## the ratio between ecoregions survives, which is what the absolute form destroys
  expect_equal(.num_fires(patched)[2L] / .num_fires(patched)[1L], 32)
})

test_that("patch_fire_config()'s absolute NumFires flattens the ecoregions, as documented", {
  d <- .multi_zone_fire_txt(withr::local_tempdir())

  expect_equal(.num_fires(patch_fire_config(d, c(NumFires = 3))), c(3, 3))
})

test_that("scaling a trial is deterministic rather than compounding across trials", {
  ## patch_fire_config() patches in place and callers pass a fresh copy of the template per trial,
  ## so the same multiplier must give the same rate however many trials have been run.
  a <- patch_fire_config(.multi_zone_fire_txt(withr::local_tempdir()), c(NumFiresMultiplier = 2))
  b <- patch_fire_config(.multi_zone_fire_txt(withr::local_tempdir()), c(NumFiresMultiplier = 2))

  expect_equal(.num_fires(a), .num_fires(b))
  expect_equal(.num_fires(a), c(1, 32))
})

test_that("apply_calibrated_num_fires() scales a production table by the multiplier", {
  fst <- data.frame(EcoCode = 1:4, NumFires = c(0.5733333, 16.9733333, 8.2133333, 2))

  out <- apply_calibrated_num_fires(fst, c(NumFiresMultiplier = 1.25))

  expect_equal(out$NumFires, fst$NumFires * 1.25)
  ## and the relative structure, stated as the property rather than as four numbers
  expect_equal(out$NumFires / sum(out$NumFires), fst$NumFires / sum(fst$NumFires))
})

test_that("a multiplier of 1 is an identity, so an uncalibrated run is unchanged", {
  fst <- data.frame(EcoCode = 1:2, NumFires = c(0.5, 16))

  expect_equal(apply_calibrated_num_fires(fst, c(NumFiresMultiplier = 1))$NumFires, c(0.5, 16))
  expect_equal(
    apply_calibrated_num_fires(fst, c(SeverityCalibrationFactor = 1))$NumFires,
    c(0.5, 16)
  )
})

test_that("the two ignition-rate forms cannot be calibrated together", {
  fst <- data.frame(EcoCode = 1L, NumFires = 0.87)
  both <- c(NumFires = 2, NumFiresMultiplier = 1.5)

  expect_error(apply_calibrated_num_fires(fst, both), "cannot both be calibrated")
  expect_error(
    patch_fire_config(.multi_zone_fire_txt(withr::local_tempdir()), both),
    "cannot both be calibrated"
  )
})

test_that("NumFiresMultiplier rejects a multiplier that is not a non-negative number", {
  fst <- data.frame(EcoCode = 1L, NumFires = 0.87)

  expect_error(apply_calibrated_num_fires(fst, c(NumFiresMultiplier = -1)), "non-negative")
  expect_error(apply_calibrated_num_fires(fst, c(NumFiresMultiplier = Inf)), "non-negative")
  expect_error(apply_calibrated_num_fires(fst, c(NumFiresMultiplier = NA_real_)), "non-negative")
})

test_that("NumFiresMultiplier is a calibratable parameter name", {
  expect_true("NumFiresMultiplier" %in% calibration_par_names())
  ## patch_fire_config() rejects anything outside that set, so the two must agree
  expect_silent(patch_fire_config(
    .multi_zone_fire_txt(withr::local_tempdir()),
    c(NumFiresMultiplier = 1)
  ))
})

test_that("patch_fire_config() scales the damage table's age column, leaving the severities", {
  scenario_dir <- withr::local_tempdir()
  fs::file_copy(
    system.file("testdata", "dynamic-fire-sample.txt", package = "landisutils"),
    fs::path(scenario_dir, "dynamic-fire.txt")
  )

  patched <- readLines(patch_fire_config(scenario_dir, c(DamageAgeMultiplier = 0.2)))
  rows <- patched[seq(grep("^FireDamageTable", patched) + 4L, length.out = 4L)]
  parts <- strsplit(trimws(rows), "\\s+")

  ## 20/50/85/100 scaled by 0.2 and rounded.
  expect_equal(vapply(parts, \(x) x[1L], character(1)), c("4%", "10%", "17%", "20%"))
  ## The severity-minus-tolerance column is an integer and must not move.
  expect_equal(vapply(parts, \(x) as.numeric(x[2L]), numeric(1)), c(-2, -1, 0, 1))
})

test_that("patch_fire_config() keeps the scaled age column strictly increasing", {
  scenario_dir <- withr::local_tempdir()
  fs::file_copy(
    system.file("testdata", "dynamic-fire-sample.txt", package = "landisutils"),
    fs::path(scenario_dir, "dynamic-fire.txt")
  )

  ## Rounding 20/50/85/100 by 0.02 would give 0/1/2/2 -- a zero row and a repeat, both of
  ## which make a row unreachable.
  patched <- readLines(patch_fire_config(scenario_dir, c(DamageAgeMultiplier = 0.02)))
  rows <- patched[seq(grep("^FireDamageTable", patched) + 4L, length.out = 4L)]
  pcts <- vapply(strsplit(trimws(rows), "\\s+"), \(x) as.numeric(sub("%$", "", x[1L])), numeric(1))

  expect_equal(pcts, c(1, 2, 3, 4))
})

test_that("patch_fire_config() refuses a damage-age multiplier that is negative or too large", {
  scenario_dir <- withr::local_tempdir()
  fs::file_copy(
    system.file("testdata", "dynamic-fire-sample.txt", package = "landisutils"),
    fs::path(scenario_dir, "dynamic-fire.txt")
  )

  expect_snapshot(error = TRUE, patch_fire_config(scenario_dir, c(DamageAgeMultiplier = -0.5)))
  expect_snapshot(error = TRUE, patch_fire_config(scenario_dir, c(DamageAgeMultiplier = 1.5)))
})

test_that("apply_calibrated_damage_age() scales the age column only when calibrated", {
  tbl <- defaultFireDamageTable()

  out <- apply_calibrated_damage_age(tbl, c(DamageAgeMultiplier = 0.2))
  expect_equal(out[[1L]], c(4L, 10L, 17L, 20L))
  ## The severity-minus-tolerance column is untouched.
  expect_equal(out[[2L]], tbl[[2L]])

  ## A vector without it leaves the table as it was.
  expect_equal(apply_calibrated_damage_age(tbl, c(NumFires = 2))[[1L]], tbl[[1L]])
})

test_that("apply_calibrated_damage_age() agrees with the config patch it mirrors", {
  scenario_dir <- withr::local_tempdir()
  fs::file_copy(
    system.file("testdata", "dynamic-fire-sample.txt", package = "landisutils"),
    fs::path(scenario_dir, "dynamic-fire.txt")
  )
  patched <- readLines(patch_fire_config(scenario_dir, c(DamageAgeMultiplier = 0.37)))
  rows <- patched[seq(grep("^FireDamageTable", patched) + 4L, length.out = 4L)]
  from_text <- vapply(
    strsplit(trimws(rows), "\\s+"),
    \(x) as.integer(sub("%$", "", x[1L])),
    integer(1)
  )

  from_df <- apply_calibrated_damage_age(defaultFireDamageTable(), c(DamageAgeMultiplier = 0.37))[[
    1L
  ]]

  expect_equal(from_text, from_df)
})

test_that("patch_fire_config() rejects par_vec with wrong names", {
  scenario_dir <- withr::local_tempdir()
  fs::file_copy(
    system.file("testdata", "dynamic-fire-sample.txt", package = "landisutils"),
    fs::path(scenario_dir, "dynamic-fire.txt")
  )
  bad <- c(SeverityCalibrationFactor = 1, NotARealParam = 2)
  expect_error(patch_fire_config(scenario_dir, bad))
})

test_that("apply_calibrated_ignprob() multiplies by base-type multipliers", {
  ft <- defaultFuelTypeTable()
  cand <- c(
    SeverityCalibrationFactor = 1,
    SpHiProp = 0,
    SumHiProp = 0,
    FallHiProp = 0,
    IgnProb_Conifer = 0.8,
    IgnProb_ConiferPlantation = 1.2,
    IgnProb_Deciduous = 0.5,
    IgnProb_Slash = 1.5,
    IgnProb_Open = 0.0
  )
  out <- apply_calibrated_ignprob(ft, cand)

  ## row-wise: out$IgnProb == pmin(pmax(ft$IgnProb * multiplier[ft$Base], 0), 1)
  ## Clamping kicks in for ConiferPlantation (1.0 * 1.2 -> 1.0) and Slash
  ## (1.0 * 1.5 -> 1.0); others stay within [0, 1] and clamp is a no-op.
  expect_equal(out$IgnProb[ft$Base == "Conifer"], ft$IgnProb[ft$Base == "Conifer"] * 0.8)
  expect_equal(
    out$IgnProb[ft$Base == "ConiferPlantation"],
    pmin(ft$IgnProb[ft$Base == "ConiferPlantation"] * 1.2, 1)
  )
  expect_equal(out$IgnProb[ft$Base == "Deciduous"], ft$IgnProb[ft$Base == "Deciduous"] * 0.5)
  expect_equal(out$IgnProb[ft$Base == "Slash"], pmin(ft$IgnProb[ft$Base == "Slash"] * 1.5, 1))
  expect_equal(out$IgnProb[ft$Base == "Open"], rep(0, sum(ft$Base == "Open")))
  ## non-IgnProb columns untouched
  expect_equal(out$a, ft$a)
  expect_equal(out$Base, ft$Base)
})

test_that("apply_calibrated_ignprob() clamps to LANDIS-II's [0, 1] range", {
  ## LANDIS-II Dynamic Fire's parser rejects IgnProb outside [0, 1] with
  ## "Value must be between 0 and 1.0", so the helper must clamp.
  ft <- defaultFuelTypeTable()
  cand <- c(
    SeverityCalibrationFactor = 1,
    SpHiProp = 0,
    SumHiProp = 0,
    FallHiProp = 0,
    IgnProb_Conifer = 5, ## way above 1/default_IgnProb
    IgnProb_ConiferPlantation = 5,
    IgnProb_Deciduous = 5,
    IgnProb_Slash = 5,
    IgnProb_Open = 5
  )
  out <- apply_calibrated_ignprob(ft, cand)
  expect_true(all(out$IgnProb >= 0))
  expect_true(all(out$IgnProb <= 1))
  ## upper boundary actually reached
  expect_true(any(out$IgnProb == 1))
})

test_that("apply_calibrated_hi_prop() overwrites the three HiProp columns", {
  fst <- tibble::tibble(
    EcoCode = 1:2,
    EcoName = c("A", "B"),
    SpHiProp = c(0.5, 0.5),
    SumHiProp = c(0.5, 0.5),
    FallHiProp = c(0.5, 0.5),
    NumFires = c(10, 5)
  )
  cand <- c(
    SeverityCalibrationFactor = 1,
    SpHiProp = 0.42,
    SumHiProp = 0.63,
    FallHiProp = 0.17,
    IgnProb_Conifer = 1,
    IgnProb_ConiferPlantation = 1,
    IgnProb_Deciduous = 1,
    IgnProb_Slash = 1,
    IgnProb_Open = 1
  )
  out <- apply_calibrated_hi_prop(fst, cand)
  expect_equal(out$SpHiProp, c(0.42, 0.42))
  expect_equal(out$SumHiProp, c(0.63, 0.63))
  expect_equal(out$FallHiProp, c(0.17, 0.17))
  ## non-HiProp columns untouched
  expect_equal(out$EcoCode, fst$EcoCode)
  expect_equal(out$NumFires, fst$NumFires)
})

test_that("loss_from_stats() Tier 1 returns finite count + size components", {
  ## one fake replicate: 3 sim fires of various sizes over 10 years
  rep1 <- list(
    n_fires_by_year = tibble::tibble(year = 1:10, n_fires = c(0, 1, 0, 0, 1, 0, 1, 0, 0, 0)),
    fire_sizes_ha = c(10, 50, 200)
  )
  observed <- list(
    fru59 = list(
      lambda_obs = 0.3,
      n_fires_by_year = tibble::tibble(year = 1:74, n = sample.int(5, 74, replace = TRUE)),
      fire_sizes_ha = c(1, 5, 20, 80, 300, 1000)
    )
  )
  loss <- loss_from_stats(list(rep1), observed)
  expect_named(loss, c("total", "components", "weights", "severity_weighting", "zones"))
  expect_named(
    loss$components,
    c("count", "size", "size_tail", "area_fuel", "severity", "mortality", "area_burned", "size_p99")
  )
  expect_null(loss$zones)
  expect_true(is.finite(loss$total))
  expect_true(loss$components[["count"]] >= 0)
  expect_true(loss$components[["size"]] >= 0 && loss$components[["size"]] <= 1)
  expect_true(loss$components[["size_tail"]] >= 0) ## |log10 sim_q95 - log10 obs_q95|, or 0 if n < 20
  expect_equal(loss$components[["area_fuel"]], 0)
  expect_equal(loss$components[["severity"]], 0)
})

## Two replicates over scored years 1-4 (the year-0 row is dropped) and a payload WITHOUT zones,
## built so every component can be derived by hand: the simulated sizes are the observed ones, so
## `size` is 0, and both samples are under 20 fires, so `size_tail` is 0.
.nz_fixture <- function() {
  reps <- list(
    list(
      n_fires_by_year = tibble::tibble(year = 0:4, n_fires = c(0L, 1L, 0L, 2L, 1L)),
      fire_sizes_ha = c(2, 4),
      events = tibble::tibble(eco = "A", year = c(1L, 3L, 3L, 4L), sites = c(3L, 3L, 3L, 3L))
    ),
    list(
      n_fires_by_year = tibble::tibble(year = 0:4, n_fires = c(0L, 2L, 1L, 1L, 0L)),
      fire_sizes_ha = 6,
      events = tibble::tibble(eco = "A", year = c(1L, 1L, 2L, 3L), sites = c(5L, 5L, 5L, 5L))
    )
  )
  observed <- list(
    primary = list(
      lambda_obs = 1.5,
      n_fires_by_year = tibble::tibble(year = 1:4, n = c(1L, 2L, 1L, 2L)),
      fire_sizes_ha = c(2, 4, 6)
    ),
    pixel_area_ha = 1
  )
  list(reps = reps, observed = observed)
}

test_that("loss_from_stats() scores a payload without zones exactly as before", {
  fx <- .nz_fixture()
  loss <- loss_from_stats(
    fx$reps,
    fx$observed,
    weights = c(count = 2, size = 1, size_tail = 1, area_burned = 1)
  )
  ## both replicates average 1 fire a year against an observed 1.5, sd(1, 2, 1, 2)
  expect_equal(loss$components[["count"]], 0.5 / sd(c(1, 2, 1, 2)))
  expect_equal(loss$components[["size"]], 0)
  expect_equal(loss$components[["size_tail"]], 0)
  ## 12 and 20 cells of 1 ha over 4 years: 4 ha/yr against 1.5 fires x 4 ha
  expect_equal(loss$components[["area_burned"]], abs(log10(4 / 6)))
  expect_equal(loss$total, 2 * 0.5 / sd(c(1, 2, 1, 2)) + abs(log10(4 / 6)))
})

## Two zones over scored years 1-4. Zone A records 2 fires every year (8 ignitions) and is
## simulated at 8 and 6 fires; one more zone-A fire burns in year 0, which is not scored. Zone B
## records 0, 1, 0, 1 (2 ignitions) and is simulated at 0 and 2. `with_c` adds an uncalibrated
## zone C with fires on both sides.
.zone_fixture <- function(with_c = FALSE) {
  ev <- function(eco, year, sites) {
    tibble::tibble(eco = eco, year = as.integer(year), sites = as.integer(sites))
  }
  rep1_events <- ev("A", c(0, 1, 1, 2, 2, 3, 3, 4, 4), 2)
  rep2_events <- rbind(ev("A", c(1, 1, 2, 2, 3, 4), 2), ev("B", c(2, 4), 3))
  if (with_c) {
    rep1_events <- rbind(rep1_events, ev("C", 1:4, 1))
  }
  rep_of <- function(events) {
    list(
      n_fires_by_year = tibble::tibble(
        year = 0:4,
        n_fires = vapply(0:4, function(y) sum(events$year == y), integer(1))
      ),
      fire_sizes_ha = sort(as.numeric(events$sites)),
      events = events
    )
  }
  zone <- function(name, n, sizes, calibrated = TRUE) {
    list(
      ecoregion = name,
      calibrated = calibrated,
      n_years = 4L,
      n_ignitions = sum(n),
      lambda_obs = sum(n) / 4,
      n_fires_by_year = tibble::tibble(year = 1:4, n = as.integer(n)),
      fire_sizes_ha = sizes
    )
  }
  zones <- list(A = zone("A", c(2, 2, 2, 2), 1:8), B = zone("B", c(0, 1, 0, 1), c(2, 10)))
  weights <- c(A = 0.8, B = 0.2)
  if (with_c) {
    zones$C <- zone("C", c(1, 1, 1, 1), c(1, 1, 1, 1), calibrated = FALSE)
    weights <- c(weights, C = 0)
  }
  list(
    reps = list(rep_of(rep1_events), rep_of(rep2_events)),
    observed = list(
      primary = list(
        lambda_obs = 2.5,
        n_fires_by_year = tibble::tibble(year = 1:4, n = c(2L, 3L, 2L, 3L)),
        fire_sizes_ha = c(1:8, 2, 10)
      ),
      zones = zones,
      zone_weights = weights,
      pixel_area_ha = 1
    )
  )
}

test_that("count is the fire-share-weighted sum of per-zone terms", {
  fx <- .zone_fixture()
  loss <- loss_from_stats(fx$reps, fx$observed, weights = c(count = 2))
  term_a <- 0.25 / sqrt(2) ## simulated 1.75 a year against 2; sd 0 floored at sqrt(2)
  term_b <- 0.25 / sqrt(0.5) ## simulated 0.25 against 0.5; sd 0.577 floored at sqrt(0.5)
  expect_equal(loss$zones$zone, c("A", "B"))
  expect_equal(loss$zones$count_term, c(term_a, term_b))
  expect_equal(loss$components[["count"]], 0.8 * term_a + 0.2 * term_b)
  expect_equal(loss$total, 2 * (0.8 * term_a + 0.2 * term_b))
})

test_that("an uncalibrated zone is reported but does not score", {
  loss_ab <- loss_from_stats(.zone_fixture()$reps, .zone_fixture()$observed)
  fx <- .zone_fixture(with_c = TRUE)
  loss <- loss_from_stats(fx$reps, fx$observed)
  expect_equal(loss$zones$zone, c("A", "B", "C"))
  expect_equal(loss$zones$weight[loss$zones$zone == "C"], 0)
  expect_false(loss$zones$calibrated[loss$zones$zone == "C"])
  expect_gt(loss$zones$count_term[loss$zones$zone == "C"], 0)
  expect_equal(loss$components[["count"]], loss_ab$components[["count"]])
})

test_that("a zone with no observed fires never divides by zero", {
  fx <- .zone_fixture()
  fx$observed$zones$D <- list(
    ecoregion = "D",
    calibrated = TRUE,
    n_years = 4L,
    n_ignitions = 0L,
    lambda_obs = 0,
    n_fires_by_year = tibble::tibble(year = 1:4, n = rep(0L, 4)),
    fire_sizes_ha = numeric(0)
  )
  fx$observed$zone_weights <- c(fx$observed$zone_weights, D = 0)
  d_events <- tibble::tibble(eco = "D", year = c(1L, 2L), sites = c(1L, 1L))
  fx$reps[[1]]$events <- rbind(fx$reps[[1]]$events, d_events)
  loss <- loss_from_stats(fx$reps, fx$observed)
  d <- loss$zones[loss$zones$zone == "D", ]
  expect_equal(d$count_sd, 1)
  expect_equal(d$count_term, 0.25) ## 2 fires over 4 years in one of two reps
})

test_that("a simulated fire in a region the payload does not name is an error", {
  fx <- .zone_fixture()
  fx$reps[[2]]$events$eco[[1]] <- "FRT13-hi"
  expect_snapshot(loss_from_stats(fx$reps, fx$observed), error = TRUE)
})

test_that("size_p99 compares 99th percentiles once both samples hold 100 fires", {
  p99_for <- function(n) {
    reps <- list(list(
      n_fires_by_year = tibble::tibble(year = 1:10, n_fires = rep(1L, 10)),
      fire_sizes_ha = as.numeric(seq_len(n))
    ))
    observed <- list(
      primary = list(
        lambda_obs = 1,
        n_fires_by_year = tibble::tibble(year = 1:10, n = rep(1L, 10)),
        fire_sizes_ha = 2 * seq_len(n)
      )
    )
    loss_from_stats(reps, observed)$components[["size_p99"]]
  }
  expect_equal(p99_for(100), log10(2))
  expect_equal(p99_for(99), 0)
})

test_that("zone diagnostics report each side's quantiles", {
  fx <- .zone_fixture()
  z <- loss_from_stats(fx$reps, fx$observed)$zones
  a <- z[z$zone == "A", ]
  b <- z[z$zone == "B", ]
  expect_equal(a$obs_q95, stats::quantile(1:8, 0.95, type = 7, names = FALSE))
  expect_equal(a$obs_median, 4.5)
  expect_equal(a$sim_n, 14) ## the year-0 fire is not scored
  expect_equal(a$sim_q95, 2)
  expect_equal(b$sim_q95, 3)
  expect_equal(b$obs_p99, stats::quantile(c(2, 10), 0.99, type = 7, names = FALSE))
  ## simulated 8 x 2 ha and 6 x 2 ha over 4 years against 2 fires a year of mean 4.5 ha
  expect_equal(a$area_ratio, mean(c(16, 12) / 4) / (2 * 4.5))
})

test_that("bc_fuel_code_to_base() maps the 13 BC FUEL_TYPE_CD levels", {
  m <- bc_fuel_code_to_base()
  expect_length(m, 13L)
  expect_setequal(names(m), as.character(1:13))
  ## Conifers are codes 1-5, 7, 9
  expect_true(all(m[as.character(c(1, 2, 3, 4, 5, 7, 9))] == "Conifer"))
  expect_equal(m[["6"]], "ConiferPlantation")
  expect_equal(m[["8"]], "Deciduous")
  expect_true(is.na(m[["10"]])) ## non-fuel
  expect_equal(m[["11"]], "Open")
  expect_true(all(m[as.character(c(12, 13))] == "Slash"))
})

test_that("save_observed_fire_targets() writes a payload with expected shape", {
  ## Build a tiny synthetic landscape + NFDB.
  ## Raster: 10x10 grid, fuel codes 2 (Conifer C-2) on left half, 8 (Deciduous) on right.
  r <- terra::rast(nrows = 10, ncols = 10, xmin = 0, xmax = 1000, ymin = 0, ymax = 1000)
  terra::values(r) <- rep(c(rep(2L, 5), rep(8L, 5)), 10)

  ## Two synthetic ignition points: one in conifer, one in deciduous.
  pts <- terra::vect(
    data.frame(
      lon = c(250, 750, 300),
      lat = c(500, 500, 200),
      YEAR = c(2010L, 2015L, 2020L),
      SIZE_HA = c(5.0, 100.0, 0.5)
    ),
    geom = c("lon", "lat"),
    crs = terra::crs(r)
  )
  ## One synthetic fire polygon (matches the 100ha fire, deciduous side).
  poly_df <- data.frame(
    geom = "POLYGON ((600 400, 900 400, 900 600, 600 600, 600 400))",
    YEAR = 2015L,
    SIZE_HA = 100.0
  )
  polys <- terra::vect(poly_df$geom, crs = terra::crs(r))
  polys$YEAR <- 2015L
  polys$SIZE_HA <- 100.0

  out_path <- withr::local_tempfile(fileext = ".rds")
  result_path <- save_observed_fire_targets(
    primary_points = pts,
    primary_polys = polys,
    fire_years = 2010L:2020L,
    fuel_types_rast = r,
    path = out_path,
    primary_label = "TEST_REGION"
  )
  expect_true(fs::file_exists(result_path))

  payload <- readRDS(result_path)
  expect_named(
    payload,
    c(
      "primary",
      "secondary",
      "fru59",
      "frt12",
      "fuel_code_to_base",
      "fuel_code_labels",
      "fire_years_range",
      "fire_years",
      "pixel_area_ha",
      "min_size_ha",
      "computed_at",
      "notes",
      "record",
      "zones",
      "zone_weights"
    )
  )
  ## Primary summary checks
  p <- payload$primary
  expect_equal(p$ecoregion, "TEST_REGION")
  expect_equal(p$n_ignitions, 3L)
  expect_equal(p$n_polys, 1L)
  expect_equal(p$lambda_obs, 3 / 11) ## 3 fires over 11 years
  ## fire_sizes_ha: NBAC-backfilled-with-NFDB. Per-point treatment:
  ##   * (250,500, 2010, 5.0) -- no polygon at this location -> keep NFDB 5.0
  ##   * (750,500, 2015, 100.0) -- inside the 2015 polygon (year matches);
  ##     NBAC's SIZE_HA = 100.0 swaps in (same value here; the point of the
  ##     swap is the more accurate measurement, not necessarily a different
  ##     number)
  ##   * (300,200, 2020, 0.5) -- no polygon at this location, kept at NFDB
  ##     0.5 but dropped by the default `min_size_ha = 1.0` floor
  expect_equal(p$fire_sizes_ha, sort(c(5.0, 100.0)))
  ## area_by_fuel_ha: polygon overlaps deciduous cells only (codes 8)
  expect_s3_class(p$area_by_fuel_ha, "tbl_df")
  expect_true("Deciduous" %in% p$area_by_fuel_ha$base)
  ## An integer-coded raster is decoded by code, and the payload says so.
  expect_null(payload$fuel_code_labels)
  expect_equal(payload$fuel_code_to_base, bc_fuel_code_to_base())

  ## Secondary stays NULL when no secondary inputs supplied
  expect_null(payload$secondary)
  expect_null(payload$frt12)
  ## Aliases populated
  expect_identical(payload$fru59, payload$primary)
})

test_that("save_observed_fire_targets() backfills NBAC with NFDB (year-aligned point-in-polygon)", {
  ## Regression for the silent NFDB-vs-NBAC switch bug: before this fix the
  ## function used "polygons IF supplied, else points" -- so the moment any
  ## NBAC polygons were passed, ALL NFDB sizes were dropped (including for
  ## pre-NBAC years and small fires NBAC does not map). New behaviour:
  ## start from NFDB sizes and swap in NBAC sizes only where a polygon in
  ## the SAME calendar year contains the NFDB ignition point.
  r <- terra::rast(nrows = 10, ncols = 10, xmin = 0, xmax = 1000, ymin = 0, ymax = 1000)
  terra::values(r) <- 1L
  ## Four NFDB ignition points:
  ##   pt1: 2010, inside the 2010 polygon         -> SWAP to NBAC SIZE_HA
  ##   pt2: 2015, NOT inside any polygon          -> KEEP NFDB SIZE_HA
  ##   pt3: 2010, inside the 2020 polygons bbox   -> KEEP NFDB SIZE_HA (year mismatch)
  ##        (550 m from the 2010 polygon, too far to be a second fire in it)
  ##   pt4: 1965, before NBAC coverage entirely   -> KEEP NFDB SIZE_HA
  pts <- terra::vect(
    data.frame(
      lon = c(250, 750, 950, 100),
      lat = c(250, 750, 250, 100),
      YEAR = c(2010L, 2015L, 2010L, 1965L),
      SIZE_HA = c(5.0, 50.0, 7.0, 12.0)
    ),
    geom = c("lon", "lat"),
    crs = terra::crs(r)
  )
  ## Two NBAC polygons in distinct years:
  ##   * 2010: covers (200,200)-(400,400) -- contains pt1, sizes upgraded to 25
  ##   * 2020: covers (920,200)-(1000,300) -- bbox contains pt3 but year mismatches
  poly_2010 <- terra::vect(
    "POLYGON ((200 200, 400 200, 400 400, 200 400, 200 200))",
    crs = terra::crs(r)
  )
  poly_2010$YEAR <- 2010L
  poly_2010$SIZE_HA <- 25.0
  poly_2020 <- terra::vect(
    "POLYGON ((920 200, 1000 200, 1000 300, 920 300, 920 200))",
    crs = terra::crs(r)
  )
  poly_2020$YEAR <- 2020L
  poly_2020$SIZE_HA <- 999.0
  polys <- rbind(poly_2010, poly_2020)

  out_path <- withr::local_tempfile(fileext = ".rds")
  save_observed_fire_targets(
    primary_points = pts,
    primary_polys = polys,
    fire_years = 1965L:2020L,
    fuel_types_rast = r,
    path = out_path,
    primary_label = "BACKFILL_TEST",
    min_size_ha = 0
  )
  p <- readRDS(out_path)$primary
  ## Expected: pt1 SIZE_HA upgraded 5 -> 25 (NBAC swap); pt2 keeps 50;
  ## pt3 keeps 7 (year mismatch); pt4 keeps 12 (pre-NBAC).
  expect_equal(p$fire_sizes_ha, sort(c(25.0, 50.0, 7.0, 12.0)))
})

## A minimal replicate directory: one row of cells, so the reader's vertical flip cannot
## reorder them, plus the five files the mortality calculation reads.
.mk_mortality_rep <- function(
  severity,
  ground_fire_kill = NULL,
  log_line = NULL,
  env = parent.frame()
) {
  dir <- withr::local_tempdir(.local_envir = env)
  fs::dir_create(fs::path(dir, "fire"))
  fs::file_copy(
    system.file("testdata", "dynamic-fire-sample.txt", package = "landisutils"),
    fs::path(dir, "dynamic-fire.txt")
  )
  writeLines(
    c(
      "LandisData  \"Species\"",
      ">> SpeciesCode  Longevity  SexualMaturity",
      "   Hw      650      20       50      1398      0.0       0        0      none",
      "   At      200      10       30       200      0.0       0        0      resprout"
    ),
    fs::path(dir, "species.txt")
  )
  spp <- data.frame(SpeciesCode = c("Hw", "At"), FireTolerance = c(1L, 1L))
  if (!is.null(ground_fire_kill)) {
    spp$GroundFireKill <- ground_fire_kill
  }
  utils::write.csv(spp, fs::path(dir, "DynamicFire_Spp_Table.csv"), row.names = FALSE)
  if (!is.null(log_line)) {
    writeLines(
      c("2026-11-02 17:13:19,100 -    Reading in something", log_line, "more"),
      fs::path(dir, "Landis-log.txt")
    )
  }
  ## Map code 1's dominant cohort is young (300 of 650 years), code 2's is old (640).
  utils::write.csv(
    data.frame(
      MapCode = c(1L, 1L, 2L),
      SpeciesName = c("Hw", "At", "Hw"),
      CohortAge = c(300L, 10L, 640L),
      CohortBiomass = c(100, 5, 100)
    ),
    fs::path(dir, "initial-communities.csv"),
    row.names = FALSE
  )
  ic <- terra::rast(nrows = 1, ncols = 4, xmin = 0, xmax = 4, ymin = 0, ymax = 1)
  terra::values(ic) <- c(1L, 1L, 2L, 2L)
  terra::writeRaster(ic, fs::path(dir, "initial-communities.tif"), datatype = "INT2S")
  for (i in seq_along(severity)) {
    sv <- terra::rast(ic)
    terra::values(sv) <- severity[[i]]
    terra::writeRaster(sv, fs::path(dir, "fire", sprintf("severity-%d.tif", i)), datatype = "INT2S")
  }
  dir
}

test_that("landis_overstory_mortality_share() counts cells that lost their dominant cohort", {
  ## Severity map values are severity + 2, so 3 is class 1 and 1 is active-but-unburned.
  ## Class 1 minus tolerance 1 = 0, which the damage table caps at 85 % of longevity: map code
  ## 1's dominant cohort (46 %) dies, code 2's (98 %) survives.
  dir <- .mk_mortality_rep(list(c(3L, 3L, 3L, 1L)))
  m <- landis_overstory_mortality_share(dir)

  expect_equal(m$burned_cells, 3L)
  expect_equal(m$high_cells, 2L)
  expect_equal(m$share, 2 / 3)
})

test_that("landis_overstory_mortality_share() scores a ground-fire kill share", {
  ## Every dominant cohort is Hw, so class 1 cells score the species' value, not 0 or 1.
  dir <- .mk_mortality_rep(
    list(c(3L, 3L, 3L, 1L)),
    ground_fire_kill = c(0.4, NA),
    log_line = "2026-11-02 17:13:20,382 -    Ground-fire kill: Hw 0.4"
  )
  m <- landis_overstory_mortality_share(dir, by_class = TRUE)

  expect_equal(m$burned_cells, 3L)
  expect_equal(m$share, 0.4)
  expect_equal(sum(m$by_class$cells), 3L)
})

test_that("landis_overstory_mortality_share() compares the logged value as a number", {
  dir <- .mk_mortality_rep(
    list(c(3L, 3L, 3L, 1L)),
    ground_fire_kill = c(0.35, NA),
    log_line = "   Ground-fire kill: At 0.1, Hw 0.35000000000000003"
  )
  expect_equal(landis_overstory_mortality_share(dir)$share, 0.35)
})

test_that("landis_overstory_mortality_share() stops when the log does not show the kill applied", {
  msg <- "the species table sets GroundFireKill but Landis-log.txt does not say the extension applied it"
  no_line <- .mk_mortality_rep(list(c(3L, 3L, 3L, 1L)), ground_fire_kill = c(0.4, NA))
  expect_error(landis_overstory_mortality_share(no_line), msg, fixed = TRUE)

  other_line <- .mk_mortality_rep(
    list(c(3L, 3L, 3L, 1L)),
    ground_fire_kill = c(0.4, NA),
    log_line = "   Ground-fire kill: Hw 0.5"
  )
  expect_error(landis_overstory_mortality_share(other_line), msg, fixed = TRUE)

  missing_sp <- .mk_mortality_rep(
    list(c(3L, 3L, 3L, 1L)),
    ground_fire_kill = c(0.4, 0.2),
    log_line = "   Ground-fire kill: Hw 0.4"
  )
  expect_error(landis_overstory_mortality_share(missing_sp), msg, fixed = TRUE)
})

test_that("landis_overstory_mortality_share() reads the species file scenario.txt names", {
  ## REGRESSION. The share used to be read from a hardcoded `species.txt`, which `writeSpecies()`
  ## never produces -- it names the file `species-core.txt` -- so the all-files guard returned NULL
  ## for every replicate this package writes, and the component scored a structural zero: identical
  ## for all parameters, which left `DamageAgeMultiplier` with no gradient through its only route
  ## into the loss. A completed 25-generation search (2026-10-09) had comp_mortality exactly 0 in
  ## all 519 evaluations. The fixture above writes `species.txt` because it was modelled on the
  ## LANDIS-II example, which is why the suite never caught it.
  dir <- .mk_mortality_rep(list(c(3L, 3L, 3L, 1L)))
  fs::file_move(fs::path(dir, "species.txt"), fs::path(dir, "species-core.txt"))
  writeLines(
    c("LandisData  Scenario", "   Species    species-core.txt"),
    fs::path(dir, "scenario.txt")
  )

  m <- landis_overstory_mortality_share(dir)

  expect_equal(m$burned_cells, 3L)
  expect_equal(m$share, 2 / 3)
})

test_that("landis_overstory_mortality_share() falls back to species.txt without a directive", {
  ## The LANDIS-II examples ship `species.txt` and no `Species` directive to read, so the old name
  ## has to keep working -- the fix resolves the name, it does not replace one guess with another.
  dir <- .mk_mortality_rep(list(c(3L, 3L, 3L, 1L)))
  expect_false(fs::file_exists(fs::path(dir, "scenario.txt")))

  expect_equal(landis_overstory_mortality_share(dir)$share, 2 / 3)
})

test_that("landis_overstory_mortality_share() reads the CSV dynamic-fire.txt names", {
  ## REGRESSION, and the SAME defect one file over. 0.0.171 resolved the core species file but left
  ## `DynamicFire_Spp_Table.csv` hardcoded, and `DynamicFire$new()` writes that table as
  ## `dynamic-fire-species.csv` -- recording the name in its own `Species_CSV_File` directive. So the
  ## all-files guard went on returning NULL for every scenario this package writes, and
  ## `comp_mortality` was STILL exactly zero through a 10-replicate baseline validation run on
  ## 2026-10-20 specifically to measure it: `overstory_mortality` was NULL in all 10 replicates while
  ## the core species file resolved correctly. Both names are now read from their directives.
  ##
  ## The fixture writes the sample config's name, which is why the suite caught neither: a fixture
  ## modelled on the upstream example does not exercise what this package's own writers produce.
  dir <- .mk_mortality_rep(list(c(3L, 3L, 3L, 1L)))
  fs::file_move(
    fs::path(dir, "DynamicFire_Spp_Table.csv"),
    fs::path(dir, "dynamic-fire-species.csv")
  )
  txt <- readLines(fs::path(dir, "dynamic-fire.txt"))
  writeLines(
    sub("^(\\s*Species_CSV_File\\s+).*$", "\\1dynamic-fire-species.csv", txt),
    fs::path(dir, "dynamic-fire.txt")
  )

  m <- landis_overstory_mortality_share(dir)

  expect_equal(m$burned_cells, 3L)
  expect_equal(m$share, 2 / 3)
})

test_that("landis_overstory_mortality_share() falls back to DynamicFire_Spp_Table.csv", {
  ## The LANDIS-II examples name it that and ship no directive to read, so the old name has to keep
  ## working here too -- the fix resolves the name rather than replacing one guess with another.
  dir <- .mk_mortality_rep(list(c(3L, 3L, 3L, 1L)))
  txt <- readLines(fs::path(dir, "dynamic-fire.txt"))
  writeLines(txt[!grepl("Species_CSV_File", txt)], fs::path(dir, "dynamic-fire.txt"))

  expect_equal(landis_overstory_mortality_share(dir)$share, 2 / 3)
})

test_that("landis_overstory_mortality_share() kills everything at severity 5", {
  ## The extension kills all cohorts at severity 5 whatever their tolerance, so the old cohort
  ## that survived class 1 dies here.
  dir <- .mk_mortality_rep(list(c(1L, 1L, 7L, 7L)))
  m <- landis_overstory_mortality_share(dir)

  expect_equal(m$burned_cells, 2L)
  expect_equal(m$share, 1)
})

test_that("landis_overstory_mortality_share() returns NULL without severity maps", {
  dir <- .mk_mortality_rep(list())
  expect_null(landis_overstory_mortality_share(dir))
})

test_that("landis_overstory_mortality_share() scores no mortality where nothing was damaged", {
  ## Map value 2 is a burned cell in which the extension damaged NO cohort. It counts as
  ## burned, but never as a lost dominant cohort -- re-deriving one from the damage table
  ## would invent a severity of 0 the map does not record.
  dir <- .mk_mortality_rep(list(c(2L, 2L, 2L, 2L)))
  m <- landis_overstory_mortality_share(dir)

  expect_equal(m$burned_cells, 4L)
  expect_equal(m$high_cells, 0L)
  expect_equal(m$share, 0)
})

test_that("the mortality loss component is the relative gap to the observed share", {
  reps <- list(
    list(overstory_mortality = list(burned_cells = 10L, high_cells = 4L, share = 0.4)),
    list(overstory_mortality = list(burned_cells = 10L, high_cells = 6L, share = 0.6))
  )
  obs <- list(primary = list(lambda_obs = 1, n_fires_by_year = NULL, mortality_share = 0.25))
  w <- c(count = 0, size = 0, size_tail = 0, area_fuel = 0, severity = 0, mortality = 1)

  ## mean(0.4, 0.6) = 0.5 against 0.25 observed
  expect_equal(loss_from_stats(reps, obs, weights = w)$components[["mortality"]], 1)

  ## No observed share means the component cannot be computed, so it contributes nothing.
  obs$primary$mortality_share <- NULL
  expect_equal(loss_from_stats(reps, obs, weights = w)$components[["mortality"]], 0)
})

test_that("observed_fire_sizes() gives one size per point, upgraded by same-year polygons", {
  crs <- "EPSG:3005"
  pts <- terra::vect(
    data.frame(
      lon = c(250, 750, 750),
      lat = c(250, 750, 250),
      YEAR = c(2010L, 2015L, 2010L),
      SIZE_HA = c(5.0, 50.0, 0.5)
    ),
    geom = c("lon", "lat"),
    crs = crs
  )
  poly <- terra::vect("POLYGON ((200 200, 400 200, 400 400, 200 400, 200 200))", crs = crs)
  poly$YEAR <- 2010L
  poly$SIZE_HA <- 25.0

  ## The mapped fire takes the polygon's size and is counted once, not twice.
  expect_equal(observed_fire_sizes(pts, poly), c(0.5, 25.0, 50.0))
  expect_equal(observed_fire_sizes(pts), c(0.5, 5.0, 50.0))
  expect_equal(observed_fire_sizes(pts, poly, min_size_ha = 1), c(25.0, 50.0))
})

## Fixtures for the merged-feature tests, in BC Albers metres: square polygon parts as WKT
## (lower-left corner and side), one fire-perimeter feature made of such parts, and ignition points.
.square <- function(x0, y0, side) {
  sprintf(
    "((%1$.1f %2$.1f, %3$.1f %2$.1f, %3$.1f %4$.1f, %1$.1f %4$.1f, %1$.1f %2$.1f))",
    x0,
    y0,
    x0 + side,
    y0 + side
  )
}
.fire_feature <- function(squares, year, size_ha) {
  v <- terra::vect(sprintf("MULTIPOLYGON (%s)", paste(squares, collapse = ", ")), crs = "EPSG:3005")
  v$YEAR <- as.integer(year)
  v$SIZE_HA <- size_ha
  v
}
.ignitions <- function(x, y, year, size_ha) {
  terra::vect(
    data.frame(x = x, y = y, YEAR = as.integer(year), SIZE_HA = size_ha),
    geom = c("x", "y"),
    crs = "EPSG:3005"
  )
}

test_that("observed_fire_sizes() gives each of two fires in one polygon its own part", {
  ## A 100 ha part and a 25 ha part, 9 km apart, mapped as one feature whose SIZE_HA (120) covers
  ## both. The fire in the small part started outside the region, so it is in `ignitions` only.
  feat <- .fire_feature(c(.square(1.2e6, 1e6, 1000), .square(1.21e6, 1e6, 500)), 2018, 120)
  pts <- .ignitions(1.2e6 + 500, 1e6 + 500, 2018, 90)
  ign <- rbind(pts, .ignitions(1.21e6 + 250, 1e6 + 250, 2018, 30))
  expect_equal(observed_fire_sizes(pts, feat, ignitions = ign), 100, tolerance = 1e-6)
  expect_equal(observed_fire_sizes(ign, feat), c(25, 100), tolerance = 1e-6)
  ## A spot fire under `ignition_min_ha` inside the large part is not another fire.
  spot <- rbind(ign, .ignitions(1.2e6 + 100, 1e6 + 100, 2018, 0.5))
  expect_equal(observed_fire_sizes(pts, feat, ignitions = spot), 100, tolerance = 1e-6)
  ## The caller's polygons are not modified.
  expect_named(feat, c("YEAR", "SIZE_HA"))
  ## Without the other fire's ignition nothing disputes the feature, hence the whole record.
  expect_equal(observed_fire_sizes(pts, feat), 120)
})

test_that("observed_fire_sizes() sizes a point from the polygon that holds it, in any row", {
  ## The merged feature above, 50 km east, now the second of two same-year features. The first, a
  ## 16 ha fire that holds no ignition, must not size the point.
  feats <- rbind(
    .fire_feature(.square(1.2e6, 1e6, 400), 2015, 16),
    .fire_feature(c(.square(1.25e6, 1e6, 1000), .square(1.26e6, 1e6, 500)), 2015, 120)
  )
  pts <- .ignitions(1.25e6 + 500, 1e6 + 500, 2015, 90)
  expect_equal(observed_fire_sizes(pts, feats), 120)
  ign <- rbind(pts, .ignitions(1.26e6 + 250, 1e6 + 250, 2015, 30))
  expect_equal(observed_fire_sizes(pts, feats, ignitions = ign), 100, tolerance = 1e-6)
})

test_that("observed_fire_sizes() keeps each fire's own size when fires share a polygon", {
  ## One part holding two fires' ignitions: neither fire's area can be told apart.
  feat <- .fire_feature(.square(1.2e6, 1e6, 400), 2009, 15.26)
  pts <- .ignitions(1.2e6 + c(100, 300), 1e6 + c(100, 300), 2009, c(11.5, 4.0))
  expect_equal(observed_fire_sizes(pts, feat), c(4.0, 11.5))
  ## Two parts 100 m apart, one fire in each, are grouped as one fire and so shared.
  feat2 <- .fire_feature(.square(1.2e6 + c(0, 500), 1e6, 400), 2009, 30)
  pts2 <- .ignitions(1.2e6 + c(100, 700), 1e6 + 200, 2009, c(11.5, 4.0))
  expect_equal(observed_fire_sizes(pts2, feat2), c(4.0, 11.5))
})

test_that("observed_fire_sizes() counts an ignition just outside a polygon as another fire", {
  ## A mapped perimeter need not hold its own ignition: the second fire's lies 50 m outside.
  feat <- .fire_feature(.square(1.2e6, 1e6, 400), 2009, 17.57)
  pts <- .ignitions(1.2e6 + 200, 1e6 + 200, 2009, 15)
  near <- rbind(pts, .ignitions(1.2e6 + 450, 1e6 + 200, 2009, 2.5))
  expect_equal(observed_fire_sizes(pts, feat, ignitions = near), 15)
  ## 600 m away, beyond `conflict_m`, it does not dispute the polygon.
  far <- rbind(pts, .ignitions(1.2e6 + 1000, 1e6 + 200, 2009, 2.5))
  expect_equal(observed_fire_sizes(pts, feat, ignitions = far), 17.57)
})

test_that("observed_fire_sizes() counts an ignition of exactly `ignition_min_ha` as another fire", {
  ## The second fire above, 50 m outside the polygon, at the default `ignition_min_ha` of 1 ha.
  feat <- .fire_feature(.square(1.2e6, 1e6, 400), 2009, 17.57)
  pts <- .ignitions(1.2e6 + 200, 1e6 + 200, 2009, 15)
  near <- rbind(pts, .ignitions(1.2e6 + 450, 1e6 + 200, 2009, 1))
  expect_equal(observed_fire_sizes(pts, feat, ignitions = near), 15)
})

test_that("observed_fire_sizes() lets an ignition outside a fire's group dispute the group", {
  ## Parts of 16 and 4 ha, 400 m apart, so two groups. The other fire's ignition lies 0.1 m
  ## outside the far part and 399.9 m from the near one: it disputes the near part's group as
  ## well, so the fire keeps its own size.
  feat <- .fire_feature(c(.square(1.2e6, 1e6, 400), .square(1.2e6 + 800, 1e6, 200)), 2009, 17.57)
  pts <- .ignitions(1.2e6 + 200, 1e6 + 200, 2009, 15)
  near <- rbind(pts, .ignitions(1.2e6 + 799.9, 1e6 + 100, 2009, 2.5))
  expect_equal(observed_fire_sizes(pts, feat, ignitions = near), 15)
  ## On the far side of that part, 600 m from the near one, it disputes only the far group.
  far <- rbind(pts, .ignitions(1.2e6 + 1000.1, 1e6 + 100, 2009, 2.5))
  expect_equal(observed_fire_sizes(pts, feat, ignitions = far), 16, tolerance = 1e-6)
})

test_that("observed_fire_sizes() keeps every part of a fire mapped in several parts", {
  ## Three 9 ha parts of one fire, 400 m apart. With no other ignition near, the fire keeps the
  ## whole polygon's SIZE_HA however far apart its parts lie.
  spread <- .fire_feature(.square(1.2e6 + c(0, 700, 1400), 1e6, 300), 2009, 26)
  pts <- .ignitions(1.2e6 + 150, 1e6 + 150, 2009, 30)
  ign <- rbind(pts, .ignitions(1.2e6 + 5000, 1e6 + 5000, 2009, 4))
  expect_equal(observed_fire_sizes(pts, spread, ignitions = ign), 26)
  ## The same fire with its parts 150 m apart, in a feature that also maps another fire 3 km away:
  ## it takes all three of its parts, not only the part holding its ignition.
  merged <- .fire_feature(
    c(.square(1.2e6 + c(0, 450, 900), 1e6, 300), .square(1.2e6 + 4200, 1e6, 500)),
    2009,
    50
  )
  other <- rbind(pts, .ignitions(1.2e6 + 4450, 1e6 + 250, 2009, 20))
  expect_equal(observed_fire_sizes(pts, merged, ignitions = other), 27, tolerance = 1e-6)
})

test_that("observed_fire_sizes() counts only other ignitions of the polygon's year", {
  feat <- .fire_feature(.square(1.2e6, 1e6, 500), 2010, 25)
  pts <- .ignitions(1.2e6 + 100, 1e6 + 100, 2010, 5)
  ## A fire the next year inside the same polygon is not a second fire in it.
  next_year <- rbind(pts, .ignitions(1.2e6 + 400, 1e6 + 400, 2011, 8))
  expect_equal(observed_fire_sizes(pts, feat, ignitions = next_year), 25)
  same_year <- rbind(pts, .ignitions(1.2e6 + 400, 1e6 + 400, 2010, 8))
  expect_equal(observed_fire_sizes(pts, feat, ignitions = same_year), 5)
  ## A polygon of another year never sizes a point.
  expect_equal(observed_fire_sizes(.ignitions(1.2e6 + 100, 1e6 + 100, 2011, 5), feat), 5)
})

test_that("observed_fire_sizes() refuses `ignitions` that leave out a point it sizes", {
  feat <- .fire_feature(.square(1.2e6, 1e6, 500), 2010, 25)
  pts <- .ignitions(1.2e6 + 100, 1e6 + 100, 2010, 5)
  elsewhere <- .ignitions(1.2e6 + 5000, 1e6 + 5000, 2010, 8)
  expect_error(observed_fire_sizes(pts, feat, ignitions = elsewhere), "not in `ignitions`")
  ## A point of exactly `ignition_min_ha` must be in `ignitions` as well.
  one_ha <- .ignitions(1.2e6 + 100, 1e6 + 100, 2010, 1)
  expect_error(observed_fire_sizes(one_ha, feat, ignitions = elsewhere), "not in `ignitions`")
})

test_that("observed_fire_sizes() refuses `ignitions` without `SIZE_HA` or `YEAR`", {
  feat <- .fire_feature(.square(1.2e6, 1e6, 400), 2009, 17.57)
  pts <- .ignitions(1.2e6 + 200, 1e6 + 200, 2009, 15)
  no_year <- pts
  no_year$YEAR <- NULL
  no_size <- pts
  no_size$SIZE_HA <- NULL
  msg <- "needs `SIZE_HA` and `YEAR` columns"
  expect_error(observed_fire_sizes(pts, feat, ignitions = no_year), msg, fixed = TRUE)
  expect_error(observed_fire_sizes(pts, feat, ignitions = no_size), msg, fixed = TRUE)
})

test_that("observed_fire_sizes() measures distances in metres in any CRS", {
  ## Another fire's ignition 300 m outside the polygon disputes it. One 400 m east and 400 m north
  ## of its corner, 566 m away, does not, though it lies in the extent widened by 500 m. In US
  ## survey feet the polygon's extent is in feet; lon/lat has no linear unit.
  feat <- .fire_feature(.square(1.2e6, 1e6, 400), 2009, 17.57)
  pts <- .ignitions(1.2e6 + 200, 1e6 + 200, 2009, 15)
  near <- rbind(pts, .ignitions(1.2e6 + 700, 1e6 + 200, 2009, 2.5))
  corner <- rbind(pts, .ignitions(1.2e6 + 800, 1e6 + 800, 2009, 2.5))
  sizes_in <- function(crs, ign) {
    to <- function(v) terra::project(v, crs)
    observed_fire_sizes(to(pts), to(feat), ignitions = to(ign))
  }
  us_ft <- paste(
    "+proj=aea +lat_0=45 +lon_0=-126 +lat_1=50 +lat_2=58.5 +x_0=1000000 +y_0=0",
    "+datum=NAD83 +units=us-ft +no_defs"
  )
  expect_equal(sizes_in("EPSG:3005", near), 15)
  expect_equal(sizes_in("EPSG:3005", corner), 17.57)
  expect_equal(sizes_in(us_ft, near), 15)
  expect_equal(sizes_in(us_ft, corner), 17.57)
  expect_equal(sizes_in("EPSG:4326", near), 15)
  expect_equal(sizes_in("EPSG:4326", corner), 17.57)
  ## A CRS that states no unit is taken to be in metres (terra warns that it is unknown).
  no_crs <- function(v) {
    terra::crs(v) <- ""
    v
  }
  expect_equal(
    suppressWarnings(observed_fire_sizes(no_crs(pts), no_crs(feat), ignitions = no_crs(near))),
    15
  )
})

test_that("observed_fire_sizes() refuses a missing or negative threshold", {
  feat <- .fire_feature(c(.square(1.2e6, 1e6, 1000), .square(1.21e6, 1e6, 500)), 2018, 120)
  pts <- .ignitions(1.2e6 + 500, 1e6 + 500, 2018, 90)
  ign <- rbind(pts, .ignitions(1.21e6 + 250, 1e6 + 250, 2018, 30))
  sizes <- function(...) observed_fire_sizes(pts, feat, ignitions = ign, ...)
  expect_equal(sizes(), 100, tolerance = 1e-6)
  ## A missing `ignition_min_ha` would count no ignition, giving back the whole feature's 120 ha.
  expect_error(sizes(ignition_min_ha = NA_real_), "ignition_min_ha")
  expect_error(sizes(ignition_min_ha = -1), "ignition_min_ha")
  expect_error(sizes(conflict_m = NA_real_), "conflict_m")
  expect_error(sizes(conflict_m = -1), "conflict_m")
  expect_error(sizes(part_gap_m = NA_real_), "part_gap_m")
  expect_error(sizes(part_gap_m = -1), "part_gap_m")
})

test_that("save_observed_fire_targets() passes `ignitions` to the size rule", {
  r <- terra::rast(
    nrows = 10,
    ncols = 110,
    xmin = 1.2e6,
    xmax = 1.211e6,
    ymin = 1e6,
    ymax = 1.001e6,
    crs = "EPSG:3005"
  )
  terra::values(r) <- 2L
  feat <- .fire_feature(c(.square(1.2e6, 1e6, 1000), .square(1.21e6, 1e6, 500)), 2018, 120)
  pts <- .ignitions(1.2e6 + 500, 1e6 + 500, 2018, 90)
  ign <- rbind(pts, .ignitions(1.21e6 + 250, 1e6 + 250, 2018, 30))
  sizes <- function(ignitions) {
    path <- withr::local_tempfile(fileext = ".rds")
    save_observed_fire_targets(pts, feat, 2018L, r, path, ignitions = ignitions)
    readRDS(path)$primary$fire_sizes_ha
  }
  expect_equal(sizes(ign), 100, tolerance = 1e-6)
  expect_equal(sizes(NULL), 120)
})

## --- per-zone observed blocks -------------------------------------------------------------------
.zone_rast <- function() {
  r <- terra::rast(
    nrows = 10,
    ncols = 110,
    xmin = 1.2e6,
    xmax = 1.211e6,
    ymin = 1e6,
    ymax = 1.001e6,
    crs = "EPSG:3005"
  )
  terra::values(r) <- 2L
  r
}
## One fire per element, each at its own spot, carrying its zone code in `EcoCode`.
.zone_points <- function(
  code,
  year,
  size_ha = 5,
  x = 1.2e6 + 50 + 100 * seq_along(code),
  y = 1e6 + 500
) {
  p <- .ignitions(x, y, year, size_ha)
  p$EcoCode <- as.integer(code)
  p
}
.zone_table <- function(n = 3L, calibrated = c(TRUE, TRUE, FALSE, TRUE)) {
  data.frame(
    EcoCode = seq_len(n),
    EcoName = c("A", "B", "C", "D")[seq_len(n)],
    calibrated = calibrated[seq_len(n)]
  )
}
.zone_payload <- function(points, zones, polys = NULL, fire_years = 2001:2002, ...) {
  path <- withr::local_tempfile(fileext = ".rds")
  save_observed_fire_targets(points, polys, fire_years, .zone_rast(), path, zones = zones, ...)
  readRDS(path)
}

test_that("save_observed_fire_targets() writes one block per zone, keyed by zone name", {
  p <- .zone_payload(
    .zone_points(c(1, 1, 2, 3), c(2001, 2002, 2001, 2002)),
    .zone_table(),
    record = "hrv"
  )
  expect_named(p$zones, c("A", "B", "C"))
  expect_equal(p$zones$A$lambda_obs, 1)
  expect_equal(p$zones$A$n_fires_by_year$n, c(1L, 1L))
  expect_equal(p$zones$A$fire_sizes_ha, c(5, 5))
  expect_equal(p$zones$B$lambda_obs, 0.5)
  expect_equal(p$zones$C$lambda_obs, 0.5)
  expect_false(p$zones$C$calibrated)
  expect_identical(p$record, "hrv")
})

test_that("zone weights are each calibrated zone's share of calibrated fires", {
  p <- .zone_payload(.zone_points(c(1, 1, 2, 3), c(2001, 2002, 2001, 2002)), .zone_table())
  expect_equal(p$zone_weights, c(A = 2 / 3, B = 1 / 3, C = 0))
})

test_that("a zone with no fires has rate 0 and weight 0", {
  p <- .zone_payload(.zone_points(c(1, 1, 2, 3), c(2001, 2002, 2001, 2002)), .zone_table(4L))
  expect_equal(p$zones$D$lambda_obs, 0)
  expect_equal(p$zones$D$n_fires_by_year$n, c(0L, 0L))
  expect_equal(p$zone_weights, c(A = 2 / 3, B = 1 / 3, C = 0, D = 0))
})

test_that("each zone's sizes use the whole ignition record for the merge test", {
  ## The two-part feature of the `ignitions` test above: the zone-A fire's part is 100 ha, and the
  ## other part holds a zone-B fire. Sized against zone A's points alone, the zone-A fire would take
  ## the whole feature's 120 ha.
  feat <- .fire_feature(c(.square(1.2e6, 1e6, 1000), .square(1.21e6, 1e6, 500)), 2018, 120)
  pts <- .zone_points(
    c(1, 2),
    2018,
    size_ha = c(90, 30),
    x = c(1.2e6 + 500, 1.21e6 + 250),
    y = c(1e6 + 500, 1e6 + 250)
  )
  p <- .zone_payload(pts, .zone_table(2L), polys = feat, fire_years = 2018L)
  expect_equal(p$zones$A$fire_sizes_ha, 100, tolerance = 1e-6)
})

test_that("each zone's sizes use the caller's `ignitions` when given", {
  ## The zone-A fire is the region's only point. The fire in the feature's other part started
  ## outside the region, so only `ignitions` holds it, and it still disputes the feature.
  feat <- .fire_feature(c(.square(1.2e6, 1e6, 1000), .square(1.21e6, 1e6, 500)), 2018, 120)
  pts <- .zone_points(1, 2018, size_ha = 90, x = 1.2e6 + 500, y = 1e6 + 500)
  ign <- rbind(
    .ignitions(1.2e6 + 500, 1e6 + 500, 2018, 90),
    .ignitions(1.21e6 + 250, 1e6 + 250, 2018, 30)
  )
  p <- .zone_payload(pts, .zone_table(1L), polys = feat, fire_years = 2018L, ignitions = ign)
  expect_equal(p$zones$A$fire_sizes_ha, 100, tolerance = 1e-6)
  ## without them nothing disputes the feature, so the fire takes the whole of it
  p <- .zone_payload(pts, .zone_table(1L), polys = feat, fire_years = 2018L)
  expect_equal(p$zones$A$fire_sizes_ha, 120)
})

test_that("the primary block is unchanged by zones", {
  pts <- .zone_points(c(1, 1, 2, 3), c(2001, 2002, 2001, 2002))
  with_zones <- .zone_payload(pts, .zone_table())
  without <- .zone_payload(pts, NULL)
  expect_identical(with_zones$primary, without$primary)
  expect_null(without$zones)
  expect_null(without$zone_weights)
})

test_that("an ignition in a zone the table does not name is an error", {
  pts <- .zone_points(c(1, 9), c(2001, 2002))
  expect_snapshot(.zone_payload(pts, .zone_table()), error = TRUE)
})

test_that("a zone name must be letters and digits", {
  zones <- .zone_table()
  zones$EcoName[[2]] <- "FRT13-hi"
  expect_snapshot(.zone_payload(.zone_points(c(1, 2), c(2001, 2002)), zones), error = TRUE)
})

test_that("no calibrated zone with fires is an error", {
  zones <- .zone_table(calibrated = c(FALSE, FALSE, FALSE))
  expect_snapshot(.zone_payload(.zone_points(c(1, 2), c(2001, 2002)), zones), error = TRUE)
})

test_that("save_observed_fire_targets() falls back to points' SIZE_HA when polys are not supplied", {
  ## Same synthetic landscape as the main payload-shape test, but with NO
  ## polygon input -- exercises the fallback branch in `.summarise()`.
  r <- terra::rast(nrows = 10, ncols = 10, xmin = 0, xmax = 1000, ymin = 0, ymax = 1000)
  terra::values(r) <- rep(c(rep(2L, 5), rep(8L, 5)), 10)
  pts <- terra::vect(
    data.frame(
      lon = c(250, 750, 300),
      lat = c(500, 500, 200),
      YEAR = c(2010L, 2015L, 2020L),
      SIZE_HA = c(5.0, 100.0, 0.5)
    ),
    geom = c("lon", "lat"),
    crs = terra::crs(r)
  )

  out_path <- withr::local_tempfile(fileext = ".rds")
  result_path <- save_observed_fire_targets(
    primary_points = pts,
    primary_polys = NULL,
    fire_years = 2010L:2020L,
    fuel_types_rast = r,
    path = out_path,
    primary_label = "TEST_REGION",
    ## Disable the 1-ha floor for this test so the 0.5-ha fixture survives
    ## (the default `min_size_ha = 1.0` would otherwise drop it).
    min_size_ha = 0
  )
  payload <- readRDS(result_path)
  p <- payload$primary
  expect_equal(p$n_polys, 0L)
  expect_equal(p$fire_sizes_ha, sort(c(0.5, 5.0, 100.0)))
  expect_null(p$area_by_fuel_ha) ## skipped when no polys are supplied
  ## min_size_ha is round-tripped in the payload for symmetric loss truncation
  expect_equal(payload$min_size_ha, 0)
})

test_that("save_observed_fire_targets() accepts a custom fuel_code_to_base mapping", {
  r <- terra::rast(nrows = 5, ncols = 5, xmin = 0, xmax = 500, ymin = 0, ymax = 500)
  terra::values(r) <- 1L ## all the same custom code
  pts <- terra::vect(
    data.frame(lon = 250, lat = 250, YEAR = 2010L, SIZE_HA = 1.0),
    geom = c("lon", "lat"),
    crs = terra::crs(r)
  )
  polys <- terra::vect(
    "POLYGON ((100 100, 400 100, 400 400, 100 400, 100 100))",
    crs = terra::crs(r)
  )
  polys$YEAR <- 2010L
  polys$SIZE_HA <- 9.0
  custom_map <- c("1" = "Open") ## custom: code 1 -> Open
  out_path <- withr::local_tempfile(fileext = ".rds")
  save_observed_fire_targets(
    primary_points = pts,
    primary_polys = polys,
    fire_years = 2010L:2015L,
    fuel_types_rast = r,
    path = out_path,
    fuel_code_to_base = custom_map
  )
  payload <- readRDS(out_path)
  expect_equal(payload$primary$area_by_fuel_ha$base, "Open")
  expect_equal(payload$fuel_code_to_base, custom_map)
})

## The 14 BC fuel types in factor-level order. `terra::rasterize()` of a factor field codes them
## from 0: 0 = B71_S-2 through 13 = W.
.bc_fuel_labels <- c(
  "B71_S-2",
  "C-2",
  "C-3",
  "C-4",
  "C-5",
  "C-6",
  "C-7",
  "D-1/2",
  "M-1/2",
  "N",
  "O-1a/b",
  "S-1",
  "S-3",
  "W"
)

## A 10 x 10 raster of 100 m cells coded that way, two columns per fuel type: D-1/2, O-1a/b, W,
## M-1/2 and B71_S-2. `labelled = FALSE` drops the labels, as GeoTIFF storage can.
.mk_bc_fuel_rast <- function(labelled = TRUE) {
  r <- terra::rast(nrows = 10, ncols = 10, xmin = 0, xmax = 1000, ymin = 0, ymax = 1000)
  terra::values(r) <- rep(rep(c(7L, 10L, 13L, 8L, 0L), each = 2L), 10L)
  if (labelled) {
    r <- terra::categories(
      r,
      layer = 1,
      value = data.frame(id = 0:13, FUEL_TYPE_CD = .bc_fuel_labels)
    )
  }
  r
}

## One ignition and one same-year perimeter spanning `xmax` metres from the raster's left edge.
.one_fire <- function(r, xmax) {
  pts <- terra::vect(
    data.frame(lon = 50, lat = 50, YEAR = 2010L, SIZE_HA = 10),
    geom = c("lon", "lat"),
    crs = terra::crs(r)
  )
  poly <- terra::vect(
    sprintf("POLYGON ((0 0, %1$g 0, %1$g %2$g, 0 %2$g, 0 0))", xmax, terra::ymax(r)),
    crs = terra::crs(r)
  )
  poly$YEAR <- 2010L
  poly$SIZE_HA <- 10
  list(points = pts, polys = poly)
}

test_that("bc_fuel_label_to_base() maps the 14 BC FUEL_TYPE_CD labels", {
  m <- bc_fuel_label_to_base()
  expect_setequal(names(m), .bc_fuel_labels)
  expect_true(all(m[c("B71_S-2", "C-2", "C-3", "C-4", "C-5", "C-7", "M-1/2")] == "Conifer"))
  expect_equal(m[["C-6"]], "ConiferPlantation")
  expect_equal(m[["D-1/2"]], "Deciduous")
  expect_equal(m[["O-1a/b"]], "Open")
  expect_true(all(m[c("S-1", "S-3")] == "Slash"))
  expect_true(all(is.na(m[c("N", "W")])))
  ## The same fuel types as the code table, in its order, so the two decodings agree.
  expect_equal(unname(m[names(m) != "W"]), unname(bc_fuel_code_to_base()))
})

test_that("save_observed_fire_targets() decodes a categorical fuel raster by label", {
  r <- .mk_bc_fuel_rast()
  ## The perimeter covers the first eight columns: D-1/2, O-1a/b, W and M-1/2, 20 cells each.
  fire <- .one_fire(r, xmax = 800)
  out_path <- withr::local_tempfile(fileext = ".rds")
  save_observed_fire_targets(
    primary_points = fire$points,
    primary_polys = fire$polys,
    fire_years = 2010L:2015L,
    fuel_types_rast = r,
    path = out_path
  )
  payload <- readRDS(out_path)

  ## Through the 1-based code table these codes read as C-7 (Conifer), D-1/2 (Deciduous), S-3
  ## (Slash) and N (dropped); and with the labels left on, `freq()` returned labels, which became
  ## NA codes and dropped everything.
  expect_equal(
    as.data.frame(payload$primary$area_by_fuel_ha),
    data.frame(
      base = c("Conifer", "Deciduous", "Open"),
      area_ha = c(20, 20, 20),
      cells = c(20L, 20L, 20L)
    )
  )
  expect_equal(unname(payload$fuel_code_labels), .bc_fuel_labels)
  expect_equal(
    payload$fuel_code_to_base[c("0", "7", "8", "10", "13")],
    c("0" = "Conifer", "7" = "Deciduous", "8" = "Conifer", "10" = "Open", "13" = NA)
  )
})

test_that("save_observed_fire_targets() refuses unlabelled codes its code table does not list", {
  ## The same raster with its labels lost: codes 0..13 against a table keyed 1..13. Its B71_S-2
  ## cells (code 0) burn, and nothing in the table describes them.
  r <- .mk_bc_fuel_rast(labelled = FALSE)
  fire <- .one_fire(r, xmax = 1000)
  out_path <- withr::local_tempfile(fileext = ".rds")
  expect_error(
    save_observed_fire_targets(
      primary_points = fire$points,
      primary_polys = fire$polys,
      fire_years = 2010L:2015L,
      fuel_types_rast = r,
      path = out_path
    ),
    "code\\(s\\) 0 that `fuel_code_to_base` does not list"
  )
  expect_false(fs::file_exists(out_path))
})

test_that("save_observed_fire_targets() refuses a burned label its label table does not list", {
  r <- terra::rast(nrows = 2, ncols = 2, xmin = 0, xmax = 200, ymin = 0, ymax = 200)
  terra::values(r) <- c(0L, 0L, 1L, 1L)
  r <- terra::categories(r, layer = 1, value = data.frame(id = 0:1, FUEL_TYPE_CD = c("C-1", "C-2")))
  fire <- .one_fire(r, xmax = 200)
  expect_error(
    save_observed_fire_targets(
      primary_points = fire$points,
      primary_polys = fire$polys,
      fire_years = 2010L:2015L,
      fuel_types_rast = r,
      path = withr::local_tempfile(fileext = ".rds")
    ),
    "no entry for the fuel type label\\(s\\) 'C-1'"
  )
})

test_that(".patch_forcs_for_calibration() rewrites Timestep + SpinUp", {
  fixture <- system.file("testdata", "forc-succession-sample.txt", package = "landisutils")
  tmp <- withr::local_tempfile(fileext = ".txt")
  fs::file_copy(fixture, tmp)
  landisutils:::.patch_forcs_for_calibration(tmp, sim_years = 10L)
  patched <- readLines(tmp)

  ts_line <- grep("^Timestep[[:space:]]", patched, value = TRUE)
  expect_length(ts_line, 1L)
  ## sim_years + 1 = 11
  expect_match(ts_line, "Timestep\\s+11")

  sp_idx <- grep("^SpinUp[[:space:]]*$", patched)
  data_idx <- sp_idx + 1L
  while (grepl("^[[:space:]]*>>", patched[data_idx])) {
    data_idx <- data_idx + 1L
  }
  ## SpinUp row patched to enable DOM spinup (Flag = 1) while keeping
  ## biomass spinup OFF (BiomassSpinUpFlag = 0): the snapshot IC has the
  ## cohort biomass already, but DOM pools must be equilibrated each run
  ## or Dynamic Fire's CohortMortality handler hits an NRE in ForCS's
  ## Soil.cs:DisturbanceImpactsBiomass (v0.0.28).
  expect_equal(trimws(patched[data_idx]), "1  0  1  20")
})

test_that(".patch_forcs_for_calibration() errors when expected sections are missing", {
  tmp <- withr::local_tempfile(fileext = ".txt")
  writeLines(c("LandisData  \"ForC Succession\"", ""), tmp)
  expect_error(landisutils:::.patch_forcs_for_calibration(tmp, sim_years = 10L), "Timestep")
})

test_that("write_landis_scenario_file() writes a syntactically clean scenario.txt", {
  dir <- withr::local_tempdir()
  ## fake inputs (below) are paths only; this test is about the text that gets written
  withr::local_options(landisutils.validate_scenario = FALSE)
  ## minimum-viable fake inputs (paths only -- the writer doesn't validate file
  ## contents, just relativises and references them)
  species <- fs::path(dir, "species.txt")
  fs::file_create(species)
  eco_txt <- fs::path(dir, "ecoregions.txt")
  eco_tif <- fs::path(dir, "ecoregions.tif")
  fs::file_create(eco_txt)
  fs::file_create(eco_tif)
  forcs <- fs::path(dir, "forc-succession.txt")
  fs::file_create(forcs)
  fire <- fs::path(dir, "dynamic-fire.txt")
  fs::file_create(fire)

  out <- write_landis_scenario_file(
    path = dir,
    duration = 5L,
    cell_length = 100L,
    species_file = species,
    ecoregions_files = c(eco_txt, eco_tif),
    succession_ext_files = c("ForC Succession" = forcs),
    disturbance_ext_files = c("Dynamic Fire System" = fire),
    other_ext_files = NULL,
    output_manifest = c("fire/dynamic-fire-event-log.csv")
  )
  expect_true(fs::file_exists(out))
  lines <- readLines(out)
  ## Sections we expect
  expect_true(any(grepl('LandisData\\s+"Scenario"', lines)))
  expect_true(any(grepl("^Duration\\s+5", lines)))
  expect_true(any(grepl("^CellLength\\s+100", lines)))
  expect_true(any(grepl('"ForC Succession"\\s+forc-succession.txt', lines)))
  expect_true(any(grepl('"Dynamic Fire System"\\s+dynamic-fire.txt', lines)))
  ## RandomNumberSeed is commented (allows per-rep seed override at run time)
  expect_true(any(grepl("^>>\\s+RandomNumberSeed", lines)))

  ## output_manifest.txt is written alongside
  manifest_path <- fs::path(dir, "output_manifest.txt")
  expect_true(fs::file_exists(manifest_path))
  expect_equal(readLines(manifest_path), "fire/dynamic-fire-event-log.csv")
})

test_that("sim_mock() returns parse_dynamic_fire_logs()-shaped output", {
  cand <- c(
    SeverityCalibrationFactor = 1.2,
    SpHiProp = 0.4,
    SumHiProp = 0.6,
    FallHiProp = 0.2,
    IgnProb_Conifer = 1,
    IgnProb_ConiferPlantation = 1,
    IgnProb_Deciduous = 1,
    IgnProb_Slash = 1,
    IgnProb_Open = 1
  )
  out <- sim_mock(par_vec = cand, sim_years = 5L, base_seed = 42L)
  expect_named(
    out,
    c(
      "n_fires_by_year",
      "fire_sizes_ha",
      "events",
      "total_sites_burned",
      "n_events",
      "area_by_fuel_ha"
    )
  )
  ## sim_mock doesn't run LANDIS -> no severity/FuelType rasters -> NULL
  expect_null(out$area_by_fuel_ha)
  expect_s3_class(out$n_fires_by_year, "tbl_df")
  expect_equal(nrow(out$n_fires_by_year), 5L)
  expect_true(is.numeric(out$fire_sizes_ha))
  ## deterministic given the seed
  out2 <- sim_mock(par_vec = cand, sim_years = 5L, base_seed = 42L)
  expect_equal(out$fire_sizes_ha, out2$fire_sizes_ha)
})

test_that("calibrate_dynamic_fire() runs end-to-end with sim_mock (no Docker)", {
  skip_if_not_installed("DEoptim")
  observed <- list(
    primary = list(
      lambda_obs = 4,
      n_fires_by_year = tibble::tibble(year = 1:20, n = sample.int(8, 20, replace = TRUE)),
      fire_sizes_ha = sort(stats::rlnorm(50, 3, 2))
    ),
    secondary = NULL
  )
  observed$fru59 <- observed$primary ## back-compat alias for loss_from_stats()
  obs_path <- withr::local_tempfile(fileext = ".rds")
  saveRDS(observed, obs_path)

  ## Minimal scenario.txt fixture for the path check inside calibrate_dynamic_fire()
  scen_dir <- withr::local_tempdir()
  scen_txt <- fs::path(scen_dir, "scenario.txt")
  writeLines(c("LandisData  \"Scenario\""), scen_txt)
  out_dir <- withr::local_tempdir()

  cfg <- list(
    lower = c(
      SeverityCalibrationFactor = 0.5,
      SpHiProp = 0,
      SumHiProp = 0,
      FallHiProp = 0,
      IgnProb_Conifer = 0,
      IgnProb_ConiferPlantation = 0,
      IgnProb_Deciduous = 0,
      IgnProb_Slash = 0,
      IgnProb_Open = 0
    ),
    upper = c(
      SeverityCalibrationFactor = 2.5,
      SpHiProp = 1,
      SumHiProp = 1,
      FallHiProp = 1,
      IgnProb_Conifer = 1.5,
      IgnProb_ConiferPlantation = 1.5,
      IgnProb_Deciduous = 1.5,
      IgnProb_Slash = 1.5,
      IgnProb_Open = 1.5
    ),
    NP = 6L,
    itermax = 2L,
    n_reps = 1L,
    sim_years = 5L,
    weights = c(count = 1, size = 1, area_fuel = 0, severity = 0),
    n_cores = 1L,
    parallel = FALSE,
    simulator = "mock",
    base_seed = 12345L,
    trace = FALSE
  )

  ## NP = 6 (set small above to keep this test fast) is below DEoptim's recommended 10 * npar, so
  ## DEoptim emits its standard advisory warning. Assert it explicitly so the expectation is encoded
  ## (and the suite stays warning-clean) rather than letting it bubble up as an uncaught test warning.
  expect_warning(
    res <- calibrate_dynamic_fire(
      observed_targets_path = obs_path,
      scenario_template = scen_txt,
      cfg = cfg,
      out_dir = out_dir
    ),
    regexp = "ten times the length of the parameter vector"
  )

  expect_named(
    res,
    c(
      "best_params",
      "objective",
      "deoptim",
      "trace_path",
      "trial_trace_path",
      "cfg",
      "pool_image",
      "pool_digest"
    )
  )
  ## The searched set is whatever cfg's bounds name, not the whole catalogue.
  expect_equal(length(res$best_params), length(cfg$lower))
  expect_setequal(names(res$best_params), names(cfg$lower))
  expect_true(is.finite(res$objective))
  expect_true(fs::file_exists(res$trace_path))
  ## No pool was started (mock simulator)
  expect_true(is.na(res$pool_image))
})

test_that("calibrate_dynamic_fire() forwards reltol/steptol to DEoptim.control", {
  skip_if_not_installed("DEoptim")
  observed <- list(
    primary = list(
      lambda_obs = 4,
      n_fires_by_year = tibble::tibble(year = 1:20, n = sample.int(8, 20, replace = TRUE)),
      fire_sizes_ha = sort(stats::rlnorm(50, 3, 2))
    ),
    secondary = NULL
  )
  observed$fru59 <- observed$primary
  obs_path <- withr::local_tempfile(fileext = ".rds")
  saveRDS(observed, obs_path)

  scen_dir <- withr::local_tempdir()
  scen_txt <- fs::path(scen_dir, "scenario.txt")
  writeLines(c("LandisData  \"Scenario\""), scen_txt)

  base_cfg <- list(
    lower = c(
      SeverityCalibrationFactor = 0.5,
      SpHiProp = 0,
      SumHiProp = 0,
      FallHiProp = 0,
      IgnProb_Conifer = 0,
      IgnProb_ConiferPlantation = 0,
      IgnProb_Deciduous = 0,
      IgnProb_Slash = 0,
      IgnProb_Open = 0
    ),
    upper = c(
      SeverityCalibrationFactor = 2.5,
      SpHiProp = 1,
      SumHiProp = 1,
      FallHiProp = 1,
      IgnProb_Conifer = 1.5,
      IgnProb_ConiferPlantation = 1.5,
      IgnProb_Deciduous = 1.5,
      IgnProb_Slash = 1.5,
      IgnProb_Open = 1.5
    ),
    NP = 6L,
    itermax = 2L,
    n_reps = 1L,
    sim_years = 5L,
    weights = c(count = 1, size = 1, area_fuel = 0, severity = 0),
    n_cores = 1L,
    parallel = FALSE,
    simulator = "mock",
    base_seed = 12345L,
    trace = FALSE
  )

  ## Default path: cfg omits reltol/steptol -> defaults applied (reltol = 1e-3,
  ## steptol = 25). Verify via the startup-message tag rather than try to coax
  ## a stochastic mock objective into triggering steptol.
  expect_message(
    suppressWarnings(calibrate_dynamic_fire(
      observed_targets_path = obs_path,
      scenario_template = scen_txt,
      cfg = base_cfg,
      out_dir = withr::local_tempdir()
    )),
    regexp = "reltol=0\\.001.*steptol=25"
  )

  ## Caller overrides flow through verbatim.
  cfg_custom <- c(base_cfg, list(reltol = 0.05, steptol = 7L))
  expect_message(
    suppressWarnings(calibrate_dynamic_fire(
      observed_targets_path = obs_path,
      scenario_template = scen_txt,
      cfg = cfg_custom,
      out_dir = withr::local_tempdir()
    )),
    regexp = "reltol=0\\.05.*steptol=7"
  )
})

test_that("calibrate_dynamic_fire() rejects unknown simulator names", {
  skip_if_not_installed("DEoptim")
  observed <- list(
    primary = list(
      lambda_obs = 1,
      n_fires_by_year = tibble::tibble(year = 1:5, n = 1L:5L),
      fire_sizes_ha = c(1, 2, 3)
    ),
    fru59 = list(
      lambda_obs = 1,
      n_fires_by_year = tibble::tibble(year = 1:5, n = 1L:5L),
      fire_sizes_ha = c(1, 2, 3)
    )
  )
  obs_path <- withr::local_tempfile(fileext = ".rds")
  saveRDS(observed, obs_path)
  scen_dir <- withr::local_tempdir()
  scen_txt <- fs::path(scen_dir, "scenario.txt")
  writeLines("x", scen_txt)
  out_dir <- withr::local_tempdir()
  cfg <- list(
    lower = setNames(rep(0, length(.searchable_par_names())), .searchable_par_names()),
    upper = setNames(rep(1, length(.searchable_par_names())), .searchable_par_names()),
    NP = 4L,
    itermax = 1L,
    n_reps = 1L,
    sim_years = 2L,
    n_cores = 1L,
    parallel = FALSE,
    simulator = "not-a-simulator",
    base_seed = 1L
  )
  expect_error(calibrate_dynamic_fire(obs_path, scen_txt, cfg, out_dir), "Unknown simulator")
})

test_that("loss_from_stats() handles empty-fires reps with a finite penalty", {
  rep_empty <- list(
    n_fires_by_year = tibble::tibble(year = 1:10, n_fires = rep(0L, 10L)),
    fire_sizes_ha = numeric(0)
  )
  observed <- list(
    fru59 = list(
      lambda_obs = 8.23,
      n_fires_by_year = tibble::tibble(year = 1:74, n = sample.int(20, 74, replace = TRUE)),
      fire_sizes_ha = c(1, 5, 20, 80, 300)
    )
  )
  loss <- loss_from_stats(list(rep_empty), observed)
  expect_true(is.finite(loss$total))
  expect_equal(loss$components[["size"]], 1.0)
  expect_equal(loss$components[["size_tail"]], 0.0) ## degenerate -> 0
})

test_that("loss_from_stats() symmetrically truncates sim_sizes at observed$min_size_ha", {
  ## Sim has many sub-1-ha events; obs is left-censored at 1.0 ha. Without the
  ## symmetric truncation, sim's CDF starts at 0 (tiny fires) while obs's
  ## starts at 1.0, producing an artificial KS gap from sampling truncation
  ## rather than from a real distributional difference.
  set.seed(1L)
  big_obs <- sort(stats::rlnorm(200, meanlog = 3, sdlog = 1.5))
  big_obs <- big_obs[big_obs >= 1]
  rep_truncated_sim <- list(
    n_fires_by_year = tibble::tibble(year = 1:30, n_fires = rep(7L, 30L)),
    fire_sizes_ha = sort(c(stats::rlnorm(200, 3, 1.5), runif(50, 0.05, 0.99)))
  )
  observed_with_floor <- list(
    fru59 = list(
      lambda_obs = 7,
      n_fires_by_year = tibble::tibble(year = 1:74, n = sample.int(20, 74, replace = TRUE)),
      fire_sizes_ha = big_obs
    ),
    min_size_ha = 1.0
  )
  observed_no_floor <- observed_with_floor
  observed_no_floor$min_size_ha <- 0
  loss_floored <- loss_from_stats(list(rep_truncated_sim), observed_with_floor)
  loss_unfloored <- loss_from_stats(list(rep_truncated_sim), observed_no_floor)
  ## With the symmetric floor active, the artificial sampling-truncation gap
  ## (sim has sub-1-ha tail; obs does not) is removed -> KS should be smaller.
  expect_lt(loss_floored$components[["size"]], loss_unfloored$components[["size"]])
})

test_that("loss_from_stats() L_size_tail is 0 when sim_q95 ~ obs_q95 and grows with log-scale gap", {
  ## sim and obs from the SAME distribution -> tail term should be ~0.
  set.seed(2L)
  sim_sizes <- sort(stats::rlnorm(300, 3, 1.2))
  obs_sizes <- sort(stats::rlnorm(120, 3, 1.2))
  rep_same <- list(
    n_fires_by_year = tibble::tibble(year = 1:30, n_fires = rep(10L, 30L)),
    fire_sizes_ha = sim_sizes
  )
  observed_same <- list(
    fru59 = list(
      lambda_obs = 10,
      n_fires_by_year = tibble::tibble(year = 1:74, n = rep(10L, 74L)),
      fire_sizes_ha = obs_sizes
    )
  )
  loss_same <- loss_from_stats(list(rep_same), observed_same)
  expect_lt(loss_same$components[["size_tail"]], 0.3) ## within ~2x at q95

  ## sim has 10x larger upper tail -> tail term ~ log10(10) = 1.
  sim_sizes_big <- sort(stats::rlnorm(300, 3 + log(10), 1.2))
  rep_big <- list(
    n_fires_by_year = tibble::tibble(year = 1:30, n_fires = rep(10L, 30L)),
    fire_sizes_ha = sim_sizes_big
  )
  loss_big <- loss_from_stats(list(rep_big), observed_same)
  expect_gt(loss_big$components[["size_tail"]], 0.7)
})

test_that(".chi_sq_severity Laplace smoothing prevents empty-obs-bin blowup", {
  ## Observed concentrated in classes 2-3; sim puts mass in EMPTY class 5.
  ## Under the old `pmax(obs_p, 1e-6)`, even 5% sim mass in class 5 produced
  ## ~ 0.05^2 / 1e-6 = ~2500 chi-sq, dominating everything else. Smoothing
  ## with alpha=0.01 caps that at ~ 0.05^2 / 0.01 = 0.25.
  ## Use loss_from_stats() to exercise the smoothed path end-to-end.
  rep1 <- list(
    n_fires_by_year = tibble::tibble(year = 1:10, n_fires = rep(5L, 10L)),
    fire_sizes_ha = c(10, 50, 200),
    events = data.frame(
      init_fuel = 1L,
      sites = 5L,
      mean_severity = c(1.8, 2.2, 4.8) ## 4.8 -> bin "5"; bin 5 is EMPTY in obs
    )
  )
  observed <- list(
    fru59 = list(
      lambda_obs = 0.5,
      n_fires_by_year = tibble::tibble(year = 1:74, n = sample.int(5, 74, replace = TRUE)),
      fire_sizes_ha = c(1, 5, 20, 80, 300),
      severity_dist = c("1" = 0, "2" = 0.4, "3" = 0.5, "4" = 0.1, "5" = 0)
    )
  )
  loss <- loss_from_stats(
    list(rep1),
    observed,
    weights = c(count = 0, size = 0, size_tail = 0, area_fuel = 0, severity = 1)
  )
  ## Even though sim puts mass in obs's empty class 5, the chi-sq stays
  ## bounded (< 100; in practice ~few-to-tens).
  expect_true(is.finite(loss$components[["severity"]]))
  expect_lt(loss$components[["severity"]], 100)
})

## ---- Tier 2 ----------------------------------------------------------------

test_that("default_severity_prior_sturtevant2009() returns a 5-element vector that sums to 1", {
  p <- default_severity_prior_sturtevant2009()
  expect_named(p, c("1", "2", "3", "4", "5"))
  expect_equal(sum(p), 1, tolerance = 1e-9)
  expect_true(all(p > 0))
})

test_that("L_area_fuel activates when observed has area_by_fuel_ha + fuel_code_to_base", {
  rep1 <- list(
    n_fires_by_year = tibble::tibble(year = 1:10, n_fires = c(0, 1, 1, 0, 1, 0, 0, 1, 0, 0)),
    fire_sizes_ha = c(10, 50, 200, 100),
    events = tibble::tibble(
      year = c(2L, 3L, 5L, 8L),
      eco = "MOCK",
      init_fuel = c(2L, 2L, 8L, 2L), ## 3x Conifer (C-2), 1x Deciduous (D-1/2)
      sites = c(10L, 50L, 200L, 100L),
      mean_severity = c(2.0, 3.0, 4.0, 1.0)
    )
  )
  observed <- list(
    primary = list(
      lambda_obs = 4,
      n_fires_by_year = tibble::tibble(year = 1:74, n = sample.int(8, 74, replace = TRUE)),
      fire_sizes_ha = sort(stats::rlnorm(50, 3, 2)),
      area_by_fuel_ha = tibble::tibble(
        base = c("Conifer", "Deciduous"),
        area_ha = c(150, 50),
        cells = c(150L, 50L)
      ),
      severity_dist = NULL
    ),
    fuel_code_to_base = bc_fuel_code_to_base(),
    pixel_area_ha = 1.0
  )
  loss <- loss_from_stats(list(rep1), observed, weights = c(area_fuel = 1))
  expect_true(is.finite(loss$components[["area_fuel"]]))
  expect_true(loss$components[["area_fuel"]] >= 0)
  expect_equal(loss$total, loss$components[["area_fuel"]])
})

test_that("L_area_fuel contributes 0 when fuel_code_to_base is missing", {
  rep1 <- list(
    n_fires_by_year = tibble::tibble(year = 1:5, n_fires = c(0, 1, 0, 0, 0)),
    fire_sizes_ha = 10,
    events = tibble::tibble(year = 2L, eco = "X", init_fuel = 2L, sites = 10L, mean_severity = 2.0)
  )
  observed <- list(
    primary = list(
      lambda_obs = 1,
      n_fires_by_year = tibble::tibble(year = 1:5, n = 1L:5L),
      fire_sizes_ha = c(1, 5),
      area_by_fuel_ha = tibble::tibble(base = "Conifer", area_ha = 10, cells = 10L)
    )
    ## fuel_code_to_base intentionally absent
  )
  loss <- loss_from_stats(list(rep1), observed, weights = c(area_fuel = 1))
  expect_equal(loss$components[["area_fuel"]], 0)
})

test_that("L_severity activates when observed$primary$severity_dist is non-NULL", {
  rep1 <- list(
    n_fires_by_year = tibble::tibble(year = 1:5, n_fires = c(0, 2, 0, 1, 0)),
    fire_sizes_ha = c(20, 30, 80),
    events = tibble::tibble(
      year = c(2L, 2L, 4L),
      eco = "MOCK",
      init_fuel = 2L,
      sites = c(20L, 30L, 80L),
      mean_severity = c(1.0, 3.0, 5.0)
    )
  )
  observed <- list(
    primary = list(
      lambda_obs = 1,
      n_fires_by_year = tibble::tibble(year = 1:74, n = sample.int(5, 74, replace = TRUE)),
      fire_sizes_ha = c(5, 10, 30, 60, 120),
      severity_dist = default_severity_prior_sturtevant2009()
    )
  )
  loss <- loss_from_stats(list(rep1), observed, weights = c(severity = 1))
  expect_true(is.finite(loss$components[["severity"]]))
  expect_true(loss$components[["severity"]] >= 0)
})

## The fixture below is built so the three weightings MUST disagree: one tiny fire that crowns and
## one large fire that barely burns. Counted per fire they are 50/50; counted by the area they
## burned the gentle fire is 99% of the distribution. A weighting that is read but not applied, or
## applied to the wrong column, therefore cannot reproduce these numbers.
##
## Expected values are the documented formula worked by hand, not a second call into the package:
## collapse to (low, medium, high), Laplace-smooth the observed side by alpha = 0.01 over 3 bins,
## then sum((sim - obs_s)^2 / obs_s). With a flat observed prior of 0.2 per class the smoothed
## reference is (0.398058, 0.203883, 0.398058).
.sev_fixture <- function(by_class = NULL) {
  rep1 <- list(
    n_fires_by_year = tibble::tibble(year = 1:5, n_fires = c(0, 1, 0, 1, 0)),
    fire_sizes_ha = c(1, 99),
    events = tibble::tibble(
      year = c(2L, 4L),
      eco = "MOCK",
      init_fuel = 2L,
      sites = c(1L, 99L),
      mean_severity = c(5.0, 1.0)
    )
  )
  if (!is.null(by_class)) {
    rep1$overstory_mortality <- list(
      burned_cells = sum(by_class$cells),
      high_cells = 0L,
      share = 0,
      by_class = by_class
    )
  }
  rep1
}

.sev_observed <- list(
  primary = list(
    lambda_obs = 1,
    n_fires_by_year = tibble::tibble(year = 1:10, n = rep(1L, 10)),
    fire_sizes_ha = c(5, 10, 30, 60, 120),
    severity_dist = c("1" = 0.2, "2" = 0.2, "3" = 0.2, "4" = 0.2, "5" = 0.2)
  )
)

test_that("severity_weighting decides what one unit of the distribution is", {
  by_class <- tibble::tibble(
    timestep = c(1L, 1L),
    MapCode = c(1L, 1L),
    class = c(1L, 5L),
    cells = c(90L, 10L)
  )

  per_event <- loss_from_stats(
    list(.sev_fixture()),
    .sev_observed,
    weights = c(severity = 1),
    severity_weighting = "event"
  )
  per_area <- loss_from_stats(
    list(.sev_fixture()),
    .sev_observed,
    weights = c(severity = 1),
    severity_weighting = "area"
  )
  per_cell <- loss_from_stats(
    list(.sev_fixture(by_class)),
    .sev_observed,
    weights = c(severity = 1),
    severity_weighting = "cell"
  )

  expect_equal(per_event$components[["severity"]], 0.256098, tolerance = 1e-5)
  expect_equal(per_area$components[["severity"]], 1.462454, tolerance = 1e-5)
  expect_equal(per_cell$components[["severity"]], 1.060000, tolerance = 1e-5)

  ## Each result says how it was counted, so a stored fit can be compared with another.
  expect_identical(per_event$severity_weighting, "event")
  expect_identical(per_area$severity_weighting, "area")
  expect_identical(per_cell$severity_weighting, "cell")
})

test_that("severity_weighting defaults to the historical per-event counting", {
  explicit <- loss_from_stats(
    list(.sev_fixture()),
    .sev_observed,
    weights = c(severity = 1),
    severity_weighting = "event"
  )
  defaulted <- loss_from_stats(list(.sev_fixture()), .sev_observed, weights = c(severity = 1))
  expect_equal(
    defaulted$components[["severity"]],
    explicit$components[["severity"]],
    tolerance = 1e-12
  )
  expect_identical(defaulted$severity_weighting, "event")
})

test_that("severity_weighting honours the option when no argument is given", {
  withr::local_options(landisutils.calibration.severity_weighting = "area")
  l <- loss_from_stats(list(.sev_fixture()), .sev_observed, weights = c(severity = 1))
  expect_equal(l$components[["severity"]], 1.462454, tolerance = 1e-5)
  expect_identical(l$severity_weighting, "area")
})

test_that("the search passes cfg$parse_options to every trial", {
  ## Regression. `severity_weighting = "cell"` reads per-class counts that only a parse with
  ## `by_class = TRUE` collects, and a replicate is parsed once and then deleted. The pre-flight
  ## checks the CONFIG, so a search could satisfy it and then fail on its first evaluation because
  ## nothing carried the setting from cfg into the trial's parse. That is a multi-day run dying
  ## minutes after launch, and it passed every other test in this file.
  skip_if_not_installed("DEoptim")
  seen <- new.env(parent = emptyenv())
  seen$opts <- "never called"
  orig <- sim_mock
  local_mocked_bindings(sim_mock = function(..., parse_options = NULL) {
    seen$opts <- parse_options
    orig(...)
  })

  observed <- list(
    primary = list(
      lambda_obs = 4,
      n_fires_by_year = tibble::tibble(year = 1:20, n = sample.int(8, 20, replace = TRUE)),
      fire_sizes_ha = sort(stats::rlnorm(50, 3, 2))
    )
  )
  observed$fru59 <- observed$primary
  obs_path <- withr::local_tempfile(fileext = ".rds")
  saveRDS(observed, obs_path)

  scen_dir <- withr::local_tempdir()
  writeLines(c("LandisData  \"Scenario\""), fs::path(scen_dir, "scenario.txt"))

  cfg <- list(
    lower = c(SeverityCalibrationFactor = 0.5, IgnProb_Deciduous = 0),
    upper = c(SeverityCalibrationFactor = 2.5, IgnProb_Deciduous = 1.5),
    NP = 6L,
    itermax = 2L,
    n_reps = 1L,
    sim_years = 5L,
    weights = c(count = 1),
    n_cores = 1L,
    parallel = FALSE,
    simulator = "mock",
    base_seed = 12345L,
    trace = FALSE,
    parse_options = list(by_class = TRUE)
  )

  suppressWarnings(calibrate_dynamic_fire(
    scenario_template = fs::path(scen_dir, "scenario.txt"),
    observed_targets_path = obs_path,
    out_dir = withr::local_tempdir(),
    cfg = cfg
  ))
  expect_identical(seen$opts, list(by_class = TRUE))
})

test_that("severity_weighting 'cell' errors when no replicate carries by_class", {
  ## Scoring per event instead would answer a different question in silence, and the empty-run
  ## sentinel would read as a perfect fit, so this is the one case that stops rather than degrades.
  expect_snapshot(
    error = TRUE,
    loss_from_stats(
      list(.sev_fixture()),
      .sev_observed,
      weights = c(severity = 1),
      severity_weighting = "cell"
    )
  )
})

test_that("L_severity contributes 0 when severity_dist is NULL", {
  rep1 <- list(
    n_fires_by_year = tibble::tibble(year = 1:3, n_fires = c(0, 1, 0)),
    fire_sizes_ha = 50,
    events = tibble::tibble(year = 2L, eco = "X", init_fuel = 2L, sites = 50L, mean_severity = 3.0)
  )
  observed <- list(
    primary = list(
      lambda_obs = 0.3,
      n_fires_by_year = tibble::tibble(year = 1:3, n = c(0L, 1L, 0L)),
      fire_sizes_ha = c(5, 10, 30)
      ## severity_dist absent (effectively NULL)
    )
  )
  loss <- loss_from_stats(list(rep1), observed, weights = c(severity = 1))
  expect_equal(loss$components[["severity"]], 0)
})

## ---- 9c: pre-flight checks -------------------------------------------------
## (the remaining cases are table-driven in test-calibrate_dynamic_fire_errors.R)

test_that("pre-flight: lower >= upper errors with the offending parameter names", {
  cfg <- .make_default_cfg()
  cfg$lower[["SpHiProp"]] <- 0.8
  cfg$upper[["SpHiProp"]] <- 0.5
  expect_error(
    landisutils:::.preflight_calibrate(
      cfg = cfg,
      par_names = .searchable_par_names(),
      template_dir = .make_min_template_dir(),
      observed = .make_min_observed(),
      scratch_root = withr::local_tempdir()
    ),
    "SpHiProp"
  )
})

test_that("pre-flight: NP < 4 errors", {
  cfg <- .make_default_cfg()
  cfg$NP <- 3L
  expect_error(
    landisutils:::.preflight_calibrate(
      cfg = cfg,
      par_names = .searchable_par_names(),
      template_dir = .make_min_template_dir(),
      observed = .make_min_observed(),
      scratch_root = withr::local_tempdir()
    ),
    "NP must be >= 4"
  )
})

test_that("pre-flight: all-zero weights errors", {
  cfg <- .make_default_cfg()
  cfg$weights <- c(count = 0, size = 0, area_fuel = 0, severity = 0)
  expect_error(
    landisutils:::.preflight_calibrate(
      cfg = cfg,
      par_names = .searchable_par_names(),
      template_dir = .make_min_template_dir(),
      observed = .make_min_observed(),
      scratch_root = withr::local_tempdir()
    ),
    "all zero"
  )
})

test_that("pre-flight: missing scenario template files surfaces a clear error", {
  cfg <- .make_default_cfg()
  bad_dir <- withr::local_tempdir()
  ## intentionally don't populate with the required files
  expect_error(
    landisutils:::.preflight_calibrate(
      cfg = cfg,
      par_names = .searchable_par_names(),
      template_dir = bad_dir,
      observed = .make_min_observed(),
      scratch_root = withr::local_tempdir()
    ),
    "missing required files"
  )
})

test_that("pre-flight: observed payload missing $primary errors", {
  cfg <- .make_default_cfg()
  bad_obs <- list(some_other_key = TRUE)
  expect_error(
    landisutils:::.preflight_calibrate(
      cfg = cfg,
      par_names = .searchable_par_names(),
      template_dir = .make_min_template_dir(),
      observed = bad_obs,
      scratch_root = withr::local_tempdir()
    ),
    "primary"
  )
})

test_that("pre-flight: severity weight > 0 with NULL severity_dist warns", {
  cfg <- .make_default_cfg()
  cfg$weights <- c(count = 1, size = 1, area_fuel = 0, severity = 1)
  expect_warning(
    landisutils:::.preflight_calibrate(
      cfg = cfg,
      par_names = .searchable_par_names(),
      template_dir = .make_min_template_dir(),
      observed = .make_min_observed(),
      scratch_root = withr::local_tempdir()
    ),
    "severity_dist is NULL"
  )
})

test_that("pre-flight: passes cleanly with a fully-populated minimal config", {
  cfg <- .make_default_cfg()
  expect_silent(landisutils:::.preflight_calibrate(
    cfg = cfg,
    par_names = .searchable_par_names(),
    template_dir = .make_min_template_dir(),
    observed = .make_min_observed(),
    scratch_root = withr::local_tempdir()
  ))
})

test_that("pre-flight: accepts size_tail as a known weight component (regression v0.0.51-v0.0.54)", {
  ## v0.0.51 added size_tail to loss_from_stats() but the preflight
  ## whitelist was not updated until v0.0.55. Until then, every
  ## calibration ran with size_tail silently stripped from cfg$weights
  ## (effective weight = 0), so DEoptim was optimising against a
  ## different loss surface than the project intended. One project's
  ## 2026-06-25 re-calibration burned 9h on this -- after the cell-gate
  ## fix landed but with size_tail still stripped.
  cfg <- .make_default_cfg()
  cfg$weights <- c(count = 1, size = 1, size_tail = 1, area_fuel = 0, severity = 0)
  expect_silent(landisutils:::.preflight_calibrate(
    cfg = cfg,
    par_names = .searchable_par_names(),
    template_dir = .make_min_template_dir(),
    observed = .make_min_observed(),
    scratch_root = withr::local_tempdir()
  ))
})

test_that("pre-flight: genuinely-unknown weight names still trigger the unrecognised-components warning", {
  cfg <- .make_default_cfg()
  cfg$weights <- c(count = 1, size = 1, area_fuel = 0, severity = 0, made_up_term = 1)
  expect_warning(
    landisutils:::.preflight_calibrate(
      cfg = cfg,
      par_names = .searchable_par_names(),
      template_dir = .make_min_template_dir(),
      observed = .make_min_observed(),
      scratch_root = withr::local_tempdir()
    ),
    "unrecognised components.*made_up_term"
  )
})

## ---- 9e: override slots on build_calibration_scenario_template -------------

test_that("build_calibration_scenario_template() overrides replace specific template files", {
  ## the template files below are text stubs named .tif/.csv; this test is about which file lands
  ## where, not about whether the scenario would run
  withr::local_options(landisutils.validate_scenario = FALSE)
  template_dir <- withr::local_tempdir()
  template_files <- c(
    "scenario.txt",
    "forc-succession.txt",
    "dynamic-fire.txt",
    "dynamic-fuels.txt",
    "species.txt",
    "ecoregions.txt",
    "ecoregions.tif",
    "initial-communities.csv",
    "initial-communities.tif",
    "ground_slope.tif",
    "uphill_slope_azimuth.tif",
    "fire-ecoregions.tif",
    "initial_weather_database.csv",
    "DynamicFire_Spp_Table.csv"
  )
  for (f in template_files) {
    writeLines("template-content", fs::path(template_dir, f))
  }
  ## forc-succession.txt needs SpinUp + Timestep lines for the patcher
  writeLines(
    c(
      "LandisData  \"ForC Succession\"",
      "Timestep    1",
      "SpinUp",
      ">>  On/Off  Biomass    Tolerance  Max",
      ">>  Flag    Spin-up    %          Iterations",
      ">>          Flag",
      ">>  ----------------------------------------",
      "1  1  1  20"
    ),
    fs::path(template_dir, "forc-succession.txt")
  )

  snap_csv <- withr::local_tempfile(fileext = ".csv")
  writeLines("snap-csv-content", snap_csv)
  snap_tif <- withr::local_tempfile(fileext = ".tif")
  writeLines("snap-tif-content", snap_tif)

  override_slope <- withr::local_tempfile(fileext = ".tif")
  writeLines("CUSTOM-SLOPE-CONTENT", override_slope)

  out_dir <- withr::local_tempdir()
  build_calibration_scenario_template(
    out_dir = out_dir,
    template_dir = template_dir,
    snapshot_ic_csv = snap_csv,
    snapshot_ic_tif = snap_tif,
    sim_years = 5L,
    cell_length = 100L,
    overrides = list(ground_slope.tif = override_slope)
  )

  expect_equal(readLines(fs::path(out_dir, "ground_slope.tif")), "CUSTOM-SLOPE-CONTENT")
  expect_equal(readLines(fs::path(out_dir, "uphill_slope_azimuth.tif")), "template-content")
})

test_that("build_calibration_scenario_template() rejects unknown override keys", {
  template_dir <- withr::local_tempdir()
  for (f in c("scenario.txt", "forc-succession.txt", "ground_slope.tif")) {
    writeLines("x", fs::path(template_dir, f))
  }
  snap_csv <- withr::local_tempfile(fileext = ".csv")
  writeLines("x", snap_csv)
  snap_tif <- withr::local_tempfile(fileext = ".tif")
  writeLines("x", snap_tif)
  expect_error(
    build_calibration_scenario_template(
      out_dir = withr::local_tempdir(),
      template_dir = template_dir,
      snapshot_ic_csv = snap_csv,
      snapshot_ic_tif = snap_tif,
      cell_length = 100L,
      overrides = list(notarealfile.tif = "/tmp/whatever")
    ),
    "Unknown override target"
  )
})

test_that("build_calibration_scenario_template() rejects missing override source files", {
  template_dir <- withr::local_tempdir()
  for (f in c("scenario.txt", "forc-succession.txt", "ground_slope.tif")) {
    writeLines("x", fs::path(template_dir, f))
  }
  snap_csv <- withr::local_tempfile(fileext = ".csv")
  writeLines("x", snap_csv)
  snap_tif <- withr::local_tempfile(fileext = ".tif")
  writeLines("x", snap_tif)
  expect_error(
    build_calibration_scenario_template(
      out_dir = withr::local_tempdir(),
      template_dir = template_dir,
      snapshot_ic_csv = snap_csv,
      snapshot_ic_tif = snap_tif,
      cell_length = 100L,
      overrides = list(ground_slope.tif = "/no/such/file.tif")
    ),
    "Override for"
  )
})

test_that("save_observed_fire_targets() stores severity_dist on primary when supplied", {
  r <- terra::rast(nrows = 5, ncols = 5, xmin = 0, xmax = 500, ymin = 0, ymax = 500)
  terra::values(r) <- 2L ## Conifer C-2
  pts <- terra::vect(
    data.frame(lon = 250, lat = 250, YEAR = 2010L, SIZE_HA = 1.0),
    geom = c("lon", "lat"),
    crs = terra::crs(r)
  )
  polys <- terra::vect(
    "POLYGON ((100 100, 400 100, 400 400, 100 400, 100 100))",
    crs = terra::crs(r)
  )
  polys$YEAR <- 2010L
  polys$SIZE_HA <- 9.0
  out_path <- withr::local_tempfile(fileext = ".rds")
  save_observed_fire_targets(
    primary_points = pts,
    primary_polys = polys,
    fire_years = 2010L:2015L,
    fuel_types_rast = r,
    path = out_path,
    severity_dist = default_severity_prior_sturtevant2009()
  )
  payload <- readRDS(out_path)
  expect_equal(payload$primary$severity_dist, default_severity_prior_sturtevant2009())
})

test_that(".calibration_succession_backend detects ForCS vs Biomass Succession", {
  d <- withr::local_tempdir()
  ## Biomass Succession backend
  writeLines("LandisData  \"Biomass Succession\"", fs::path(d, "biomass-succession.txt"))
  bk <- .calibration_succession_backend(d)
  expect_equal(bk$name, "Biomass Succession")
  expect_equal(bk$file, "biomass-succession.txt")
  expect_length(bk$logs, 0L) ## no fixed-name succession logs needed for Biomass

  ## ForCS backend (takes precedence + carries the ForCS logs)
  writeLines("LandisData  \"ForC Succession\"", fs::path(d, "forc-succession.txt"))
  bk2 <- .calibration_succession_backend(d)
  expect_equal(bk2$name, "ForC Succession")
  expect_true("log_Summary.csv" %in% bk2$logs)
})

test_that(".calibration_succession_backend errors when no succession config is present", {
  ## regexp (not snapshot): the error message embeds the temp dir path, which is non-deterministic.
  d <- withr::local_tempdir()
  expect_error(.calibration_succession_backend(d), "no recognised succession config")
})

test_that(".patch_biomass_for_calibration freezes the succession Timestep past sim_years", {
  f <- fs::path(withr::local_tempdir(), "biomass-succession.txt")
  writeLines(
    c(
      "LandisData  \"Biomass Succession\"",
      "",
      "Timestep    20",
      "",
      "SeedingAlgorithm  WardSeedDispersal"
    ),
    f
  )
  .patch_biomass_for_calibration(f, sim_years = 10L)
  ts <- grep("^Timestep", readLines(f), value = TRUE)
  expect_equal(ts, "Timestep    11") ## sim_years + 1 -> succession never executes during calibration
})

test_that(".calibration_species_file() reads the scenario's Species directive", {
  dir <- withr::local_tempdir()
  writeLines(
    c(
      "LandisData Scenario",
      "Species    species-core.txt  >> the core species file",
      "Duration 10"
    ),
    fs::path(dir, "scenario.txt")
  )
  expect_equal(.calibration_species_file(dir), fs::path(dir, "species-core.txt"))
})

test_that(".calibration_species_file() falls back to species.txt when the directive/file is absent", {
  dir <- withr::local_tempdir()
  writeLines(c("LandisData Scenario", "Duration 10"), fs::path(dir, "scenario.txt"))
  expect_equal(.calibration_species_file(dir), fs::path(dir, "species.txt"))
  dir2 <- withr::local_tempdir() ## no scenario.txt at all
  expect_equal(.calibration_species_file(dir2), fs::path(dir2, "species.txt"))
})

test_that(".calibration_directive_file() reads a directive from any config + strips comments", {
  dir <- withr::local_tempdir()
  writeLines(
    c(
      "LandisData \"Dynamic Fire System\"",
      "InitialWeatherDatabase    initial-weather-database.csv  >> hyphenated names",
      "Species_CSV_File    dynamic-fire-species.csv"
    ),
    fs::path(dir, "dynamic-fire.txt")
  )
  expect_equal(
    .calibration_directive_file(
      dir,
      "dynamic-fire.txt",
      "InitialWeatherDatabase",
      "initial_weather_database.csv"
    ),
    fs::path(dir, "initial-weather-database.csv")
  )
  expect_equal(
    .calibration_directive_file(
      dir,
      "dynamic-fire.txt",
      "Species_CSV_File",
      "DynamicFire_Spp_Table.csv"
    ),
    fs::path(dir, "dynamic-fire-species.csv")
  )
})

test_that(".calibration_directive_file() falls back to the default when directive/config absent", {
  dir <- withr::local_tempdir()
  writeLines("LandisData \"Dynamic Fire System\"", fs::path(dir, "dynamic-fire.txt"))
  expect_equal(
    .calibration_directive_file(
      dir,
      "dynamic-fire.txt",
      "InitialWeatherDatabase",
      "initial_weather_database.csv"
    ),
    fs::path(dir, "initial_weather_database.csv")
  )
  dir2 <- withr::local_tempdir() ## no config file at all
  expect_equal(
    .calibration_directive_file(
      dir2,
      "dynamic-fire.txt",
      "InitialWeatherDatabase",
      "initial_weather_database.csv"
    ),
    fs::path(dir2, "initial_weather_database.csv")
  )
})

test_that(".calibration_required_files() resolves backend/scenario names (Biomass Succession)", {
  dir <- withr::local_tempdir()
  writeLines(
    c("LandisData Scenario", "   Species   species-core.txt"),
    fs::path(dir, "scenario.txt")
  )
  writeLines("LandisData \"Biomass Succession\"", fs::path(dir, "biomass-succession.txt"))
  writeLines(
    c(
      "LandisData \"Dynamic Fire System\"",
      "InitialWeatherDatabase   initial-weather-database.csv",
      "Species_CSV_File   dynamic-fire-species.csv"
    ),
    fs::path(dir, "dynamic-fire.txt")
  )
  expect_setequal(
    .calibration_required_files(dir, "landis"),
    c(
      "scenario.txt",
      "biomass-succession.txt",
      "dynamic-fire.txt",
      "dynamic-fuels.txt",
      "species-core.txt",
      "ecoregions.txt",
      "ecoregions.tif",
      "initial-communities.csv",
      "initial-communities.tif",
      "ground_slope.tif",
      "uphill_slope_azimuth.tif",
      "fire-ecoregions.tif",
      "initial-weather-database.csv",
      "dynamic-fire-species.csv"
    )
  )
})

test_that(".calibration_required_files() keeps the legacy names (ForC Succession, defaults)", {
  dir <- withr::local_tempdir()
  writeLines(c("LandisData Scenario", "   Species   species.txt"), fs::path(dir, "scenario.txt"))
  writeLines("LandisData \"ForC Succession\"", fs::path(dir, "forc-succession.txt"))
  writeLines("LandisData \"Dynamic Fire System\"", fs::path(dir, "dynamic-fire.txt"))
  expect_setequal(
    .calibration_required_files(dir, "landis"),
    c(
      "scenario.txt",
      "forc-succession.txt",
      "dynamic-fire.txt",
      "dynamic-fuels.txt",
      "species.txt",
      "ecoregions.txt",
      "ecoregions.tif",
      "initial-communities.csv",
      "initial-communities.tif",
      "ground_slope.tif",
      "uphill_slope_azimuth.tif",
      "fire-ecoregions.tif",
      "initial_weather_database.csv",
      "DynamicFire_Spp_Table.csv"
    )
  )
})

test_that(".calibration_required_files() needs only scenario.txt for non-landis simulators", {
  expect_equal(.calibration_required_files(withr::local_tempdir(), "mock"), "scenario.txt")
})

test_that(".mem_limit_to_gb() parses docker --memory strings", {
  expect_equal(.mem_limit_to_gb("8g"), 8)
  expect_equal(.mem_limit_to_gb("16gib"), 16)
  expect_equal(.mem_limit_to_gb("512m"), 0.5)
  expect_identical(.mem_limit_to_gb(NULL), NA_real_)
  expect_identical(.mem_limit_to_gb(""), NA_real_)
})

test_that(".ram_pool_cap() caps the pool by the RAM budget", {
  ## district-scale worker (22 GiB) on a 1007 GiB host: floor(1007 * 0.85 / 22) = 38
  expect_equal(.ram_pool_cap(90, mem_per_worker_gb = 22, mem_fraction = 0.85, avail_gb = 1007), 38L)
  ## small worker (8 GiB) leaves headroom -> requested count unchanged
  expect_equal(.ram_pool_cap(90, mem_per_worker_gb = 8, mem_fraction = 0.85, avail_gb = 1007), 90L)
  ## the floor never drops below one container
  expect_equal(.ram_pool_cap(90, mem_per_worker_gb = 2000, mem_fraction = 0.85, avail_gb = 100), 1L)
})

test_that(".ram_pool_cap() is a no-op when RAM or the per-worker estimate is unknown", {
  expect_equal(.ram_pool_cap(90, mem_per_worker_gb = NA_real_, avail_gb = 1007), 90L)
  expect_equal(.ram_pool_cap(90, mem_per_worker_gb = 22, avail_gb = NA_real_), 90L)
  expect_equal(.ram_pool_cap(90, mem_per_worker_gb = 0, avail_gb = 1007), 90L)
})


## ---- checkpoint / resume / memoization (opt-in via cfg$checkpoint_every) ------------------------

.mk_ckpt_fixture <- function(envir = parent.frame()) {
  observed <- .make_min_observed()
  observed$fru59 <- observed$primary
  dir <- withr::local_tempdir(.local_envir = envir)
  obs_path <- fs::path(dir, "obs.rds")
  saveRDS(observed, obs_path)
  scen_txt <- fs::path(dir, "scenario.txt")
  writeLines("LandisData  \"Scenario\"", scen_txt)
  list(obs_path = obs_path, scen_txt = scen_txt)
}

.mk_ckpt_cfg <- function(...) {
  utils::modifyList(.make_default_cfg(), utils::modifyList(list(NP = 6L, itermax = 2L), list(...)))
}

test_that("eval cache round-trips a trial-trace row at full precision (fingerprint-scoped)", {
  par_names <- calibration_par_names()
  dir <- withr::local_tempdir()
  tt <- fs::dir_create(fs::path(dir, "trial_trace_20260101_000000"))
  pv <- stats::setNames(c(1.234567890123, rep(1, length(par_names) - 1L)), par_names)
  comps <- c(count = 1, size = 1, size_tail = 0, area_fuel = 0, severity = 0)
  landisutils:::.write_trial_trace_row(
    tt,
    pv,
    par_names,
    total = 3.14159265358979,
    comps,
    comps,
    eval_fp = "eval-fp-A"
  )
  ## matching fingerprint -> cache hit at full precision
  cache <- landisutils:::.load_eval_cache(dir, par_names, "eval-fp-A")
  expect_equal(cache[[landisutils:::.par_key(pv)]], 3.14159265358979)
  ## different fingerprint (e.g. a prior run with different weights / observations)
  ## -> the stale row is NOT folded in, so it cannot poison the new run's objective
  other <- landisutils:::.load_eval_cache(dir, par_names, "eval-fp-B")
  expect_null(other[[landisutils:::.par_key(pv)]])
  expect_length(ls(other), 0L)
  ## resume = "never" -> clean slate even when a matching-fingerprint row exists
  fresh <- landisutils:::.load_eval_cache(dir, par_names, "eval-fp-A", resume = "never")
  expect_length(ls(fresh), 0L)
})

test_that("searches never share a trace directory and never overwrite a trace CSV", {
  par_names <- calibration_par_names()
  out_dir <- withr::local_tempdir()
  t0 <- as.POSIXct("2026-12-22 10:15:00", tz = "UTC")
  stamp <- "20261222_101500"

  ## The trace directory carries the host and process id, so a search started in the same
  ## second on another host or by another process gets a directory of its own ...
  d1 <- landisutils:::.new_trial_trace_dir(out_dir, t0)
  expect_true(fs::dir_exists(d1))
  expect_identical(
    fs::path_file(d1),
    sprintf("trial_trace_%s_%s_%d", stamp, landisutils:::.host_tag(), Sys.getpid())
  )
  local_mocked_bindings(.host_tag = function() "otherhost")
  d_other <- landisutils:::.new_trial_trace_dir(out_dir, t0)
  expect_identical(
    fs::path_file(d_other),
    sprintf("trial_trace_%s_otherhost_%d", stamp, Sys.getpid())
  )
  ## ... and a directory already there is never reused, since the merge reads every worker
  ## file in it. A file in the way is skipped too (a dangling link: below); a directory that
  ## cannot be made stops.
  expect_identical(landisutils:::.new_trial_trace_dir(out_dir, t0), fs::path(paste0(d_other, "_2")))
  fs::file_create(paste0(d_other, "_3"))
  expect_identical(landisutils:::.new_trial_trace_dir(out_dir, t0), fs::path(paste0(d_other, "_4")))
  expect_error(
    landisutils:::.new_trial_trace_dir(fs::path(out_dir, "missing"), t0),
    "Cannot create"
  )

  ## The merged CSV keeps the name the cache scan matches, takes a suffix when the name is
  ## taken, and the suffixed file is still read back into the cache.
  pv <- stats::setNames(rep(1, length(par_names)), par_names)
  comps <- c(count = 1, size = 1, size_tail = 0, area_fuel = 0, severity = 0)
  landisutils:::.write_trial_trace_row(d1, pv, par_names, 7, comps, comps, eval_fp = "fp")
  c1 <- landisutils:::.merge_trial_trace(d1, out_dir, "fp", t0)
  expect_identical(fs::path_file(c1), sprintf("trial_trace_%s.csv", stamp))
  expect_false(fs::dir_exists(d1))
  d2 <- landisutils:::.new_trial_trace_dir(out_dir, t0)
  landisutils:::.write_trial_trace_row(d2, pv * 2, par_names, 9, comps, comps, eval_fp = "fp")
  c2 <- landisutils:::.merge_trial_trace(d2, out_dir, "fp", t0)
  expect_identical(fs::path_file(c2), sprintf("trial_trace_%s_2.csv", stamp))
  expect_identical(nrow(utils::read.csv(c1)), 1L)
  cache <- landisutils:::.load_eval_cache(out_dir, par_names, "fp")
  expect_equal(cache[[landisutils:::.par_key(pv * 2)]], 9)

  ## The DEoptim trace and an archived stale checkpoint take the same suffix.
  fs::file_create(fs::path(out_dir, sprintf("deoptim_trace_%s.csv", stamp)))
  expect_identical(
    fs::path_file(landisutils:::.search_file_path(out_dir, "deoptim_trace", time = t0)),
    sprintf("deoptim_trace_%s_2.csv", stamp)
  )
  fs::file_create(fs::path(out_dir, sprintf("checkpoint_stale_%s.rds", stamp)))
  expect_identical(
    fs::path_file(landisutils:::.search_file_path(
      out_dir,
      "checkpoint_stale",
      ext = "rds",
      time = t0
    )),
    sprintf("checkpoint_stale_%s_2.rds", stamp)
  )

  ## A dangling link in the way of the trace directory is skipped like a file.
  skip_on_os("windows")
  fs::link_create(fs::path(out_dir, "gone"), paste0(d_other, "_5"))
  expect_identical(landisutils:::.new_trial_trace_dir(out_dir, t0), fs::path(paste0(d_other, "_6")))
})

test_that(".eval_fingerprint changes iff a loss-affecting input changes", {
  par_names <- calibration_par_names()
  obs <- list(primary = list(lambda_obs = 8.23, fire_sizes_ha = c(1, 2, 3)))
  base <- list(
    par_names = par_names,
    weights = c(count = 2, size = 1, area_fuel = 0, severity = 0),
    n_reps = 10L,
    sim_years = 30L,
    base_seed = 12345L,
    simulator_name = "landis",
    method = "docker",
    image = "img:v1",
    observed = obs
  )
  fp <- function(x) do.call(landisutils:::.eval_fingerprint, x)
  fp0 <- fp(base)
  ## stable under weight input ORDER (loss uses weights by name)
  reordered <- base
  reordered$weights <- c(size = 1, severity = 0, count = 2, area_fuel = 0)
  expect_identical(fp(reordered), fp0)
  ## changes when any loss-affecting input changes
  for (mut in list(
    within(base, weights[["count"]] <- 3),
    within(base, n_reps <- 5L),
    within(base, sim_years <- 10L),
    within(base, base_seed <- 999L),
    within(base, image <- "img:v2"),
    within(base, method <- "local"),
    within(base, observed$primary$lambda_obs <- 9.1),
    within(base, template_digest <- "some-other-template")
  )) {
    expect_false(fp(mut) == fp0)
  }
})

test_that(".eval_fingerprint ignores when and how the observed targets were described", {
  base <- list(
    par_names = calibration_par_names(),
    weights = c(count = 2, size = 1, area_fuel = 0, severity = 0),
    n_reps = 10L,
    sim_years = 30L,
    base_seed = 12345L,
    simulator_name = "landis",
    method = "docker",
    image = "img:v1",
    observed = list(
      primary = list(lambda_obs = 8.23),
      computed_at = as.POSIXct("2026-11-16 18:16:00", tz = "UTC"),
      notes = "built once"
    )
  )
  rebuilt <- base
  rebuilt$observed$computed_at <- as.POSIXct("2026-11-20 15:20:00", tz = "UTC")
  rebuilt$observed$notes <- "built again"
  fp <- function(x) do.call(landisutils:::.eval_fingerprint, x)
  expect_identical(fp(rebuilt), fp(base))
})

test_that("observed targets rebuilt from the same inputs keep the eval fingerprint", {
  r <- terra::rast(nrows = 10, ncols = 10, xmin = 0, xmax = 1000, ymin = 0, ymax = 1000)
  terra::values(r) <- rep(c(rep(2L, 5), rep(8L, 5)), 10)
  pts <- terra::vect(
    data.frame(lon = c(250, 750), lat = c(500, 500), YEAR = c(2010L, 2015L), SIZE_HA = c(5, 100)),
    geom = c("lon", "lat"),
    crs = terra::crs(r)
  )
  polys <- terra::vect(
    "POLYGON ((600 400, 900 400, 900 600, 600 600, 600 400))",
    crs = terra::crs(r)
  )
  polys$YEAR <- 2015L
  polys$SIZE_HA <- 100
  build <- function() {
    readRDS(save_observed_fire_targets(
      primary_points = pts,
      primary_polys = polys,
      fire_years = 2010L:2020L,
      fuel_types_rast = r,
      path = withr::local_tempfile(fileext = ".rds"),
      primary_label = "TEST_REGION"
    ))
  }
  fp <- function(observed) {
    landisutils:::.eval_fingerprint(
      par_names = calibration_par_names(),
      weights = c(count = 1),
      n_reps = 1L,
      sim_years = 10L,
      base_seed = 1L,
      simulator_name = "landis",
      method = "docker",
      image = "img:v1",
      observed = observed
    )
  }
  first <- build()
  second <- build()
  expect_false(identical(first$computed_at, second$computed_at))
  expect_identical(fp(second), fp(first))
})

test_that("save_observed_fire_targets() writes the same bytes twice when computed_at = NULL", {
  ## A {targets} file target hashes the file's bytes, and a timestamp inside it makes every
  ## rebuild look like a change to whatever depends on the file.
  r <- terra::rast(nrows = 10, ncols = 10, xmin = 0, xmax = 1000, ymin = 0, ymax = 1000)
  terra::values(r) <- rep(c(rep(2L, 5), rep(8L, 5)), 10)
  pts <- terra::vect(
    data.frame(lon = c(250, 750), lat = c(500, 500), YEAR = c(2010L, 2015L), SIZE_HA = c(5, 100)),
    geom = c("lon", "lat"),
    crs = terra::crs(r)
  )
  polys <- terra::vect(
    "POLYGON ((600 400, 900 400, 900 600, 600 600, 600 400))",
    crs = terra::crs(r)
  )
  polys$YEAR <- 2015L
  polys$SIZE_HA <- 100
  build <- function(path, ...) {
    save_observed_fire_targets(
      primary_points = pts,
      primary_polys = polys,
      fire_years = 2010L:2020L,
      fuel_types_rast = r,
      path = path,
      primary_label = "TEST_REGION",
      ...
    )
  }
  a <- build(withr::local_tempfile(fileext = ".rds"), computed_at = NULL)
  ## past a whole second, so a stamp at one-second resolution would differ too
  Sys.sleep(1.1)
  b <- build(withr::local_tempfile(fileext = ".rds"), computed_at = NULL)
  expect_identical(unname(tools::md5sum(a)), unname(tools::md5sum(b)))
  expect_null(readRDS(a)$computed_at)
  expect_true("computed_at" %in% names(readRDS(a)))

  ## the default still stamps the time
  expect_s3_class(readRDS(build(withr::local_tempfile(fileext = ".rds")))$computed_at, "POSIXct")

  ## a date or a string would be stored as given and read back as something else
  path <- withr::local_tempfile(fileext = ".rds")
  expect_error(build(path, computed_at = "2026-12-16"), "must be POSIXct or NULL")
  expect_false(file.exists(path))
})

test_that(".scenario_template_digest() tracks file CONTENTS, not names or mtimes", {
  ## One root for the whole test, so every staged template outlives the digest call that reads it.
  root <- withr::local_tempdir()
  n <- 0L
  mk <- function(duration, extra = NULL) {
    n <<- n + 1L
    d <- fs::dir_create(fs::path(root, paste0("tmpl", n)))
    writeLines(c("LandisData Scenario", paste("Duration", duration)), fs::path(d, "scenario.txt"))
    writeLines("LandisData 'Dynamic Fire System'", fs::path(d, "dynamic-fire.txt"))
    if (!is.null(extra)) {
      writeLines(extra, fs::path(d, "extra.csv"))
    }
    d
  }

  a <- mk(10)
  b <- mk(10)
  ## Same contents, different directories and mtimes -> same digest. The template is rewritten on
  ## every build, so a timestamp-sensitive digest would throw away a valid cache each time.
  expect_identical(
    landisutils:::.scenario_template_digest(a),
    landisutils:::.scenario_template_digest(b)
  )

  ## THE REGRESSION: a template differing only in the run Duration must NOT hash the same. Before
  ## 0.0.75 the fingerprint carried only cfg$sim_years -- which does not set Duration -- so losses
  ## from a 10-year template were served from cache to a 30-year run.
  expect_false(identical(
    landisutils:::.scenario_template_digest(mk(10)),
    landisutils:::.scenario_template_digest(mk(30))
  ))

  ## An added input file changes it too (initial communities, weather db, fuel tables, ...).
  expect_false(identical(
    landisutils:::.scenario_template_digest(a),
    landisutils:::.scenario_template_digest(mk(10, extra = "MapCode,SpeciesName"))
  ))

  ## No template (mock / non-Docker simulators) contributes nothing rather than erroring.
  expect_null(landisutils:::.scenario_template_digest(NULL))
  ## Both warn on the way to NULL, deliberately: a template the fingerprint
  ## cannot see means cached losses would survive a template change. Assert the
  ## warning rather than letting it escape, which left it in the suite's output
  ## where a real regression would be harder to spot.
  expect_warning(
    expect_null(landisutils:::.scenario_template_digest(fs::path(root, "does-not-exist"))),
    "neither a directory nor a file"
  )
  expect_warning(
    expect_null(landisutils:::.scenario_template_digest(fs::dir_create(fs::path(root, "empty")))),
    "contains no files"
  )
})

test_that("calibrate_dynamic_fire() refuses a config that bounds both ignition-rate forms", {
  skip_if_not_installed("DEoptim")
  fx <- .mk_ckpt_fixture()
  cfg <- .mk_ckpt_cfg()
  ## the default fixture already bounds NumFires, so adding the multiplier makes it carry both
  cfg$lower[["NumFiresMultiplier"]] <- 0.5
  cfg$upper[["NumFiresMultiplier"]] <- 2

  ## refused on the CONFIG, before any simulation starts, rather than once per trial
  expect_error(
    calibrate_dynamic_fire(fx$obs_path, fx$scen_txt, cfg, withr::local_tempdir()),
    "cannot both be calibrated"
  )
})

test_that("calibrate_dynamic_fire() writes checkpoint artefacts and a full trajectory when checkpointing", {
  skip_if_not_installed("DEoptim")
  fx <- .mk_ckpt_fixture()
  out_dir <- withr::local_tempdir()
  suppressWarnings(
    res <- calibrate_dynamic_fire(
      fx$obs_path,
      fx$scen_txt,
      .mk_ckpt_cfg(checkpoint_every = 1L, itermax = 3L),
      out_dir
    )
  )
  expect_named(
    res,
    c(
      "best_params",
      "objective",
      "deoptim",
      "trace_path",
      "trial_trace_path",
      "cfg",
      "pool_image",
      "pool_digest"
    )
  )
  ## trajectory spans all generations; checkpoint removed on clean completion
  expect_length(res$deoptim$member$bestvalit, 3L)
  expect_false(fs::file_exists(fs::path(out_dir, "checkpoint.rds")))
  ## anytime best-params written every block and left as an artefact
  so_far <- readRDS(fs::path(out_dir, "best_params_so_far.rds"))
  expect_equal(so_far$gens_done, 3L)
  expect_setequal(names(so_far$best_params), .searchable_par_names())
})

test_that("calibrate_dynamic_fire() checkpoints on interruption and resumes to completion", {
  skip_if_not_installed("DEoptim")
  fx <- .mk_ckpt_fixture()
  out_dir <- withr::local_tempdir()
  cfg <- .mk_ckpt_cfg(checkpoint_every = 1L, itermax = 10L)

  ## phase 1: error the simulator partway so a checkpoint is left behind
  real_mock <- sim_mock
  n <- 0L
  testthat::local_mocked_bindings(sim_mock = function(...) {
    n <<- n + 1L
    if (n > 20L) {
      stop("simulated interruption")
    }
    real_mock(...)
  })
  suppressWarnings(try(
    calibrate_dynamic_fire(fx$obs_path, fx$scen_txt, cfg, out_dir),
    silent = TRUE
  ))
  expect_true(fs::file_exists(fs::path(out_dir, "checkpoint.rds")))
  ck <- readRDS(fs::path(out_dir, "checkpoint.rds"))
  expect_gte(ck$gens_done, 1L)
  expect_equal(nrow(ck$pop), cfg$NP)

  ## phase 2: resume with a healthy simulator; run continues to itermax
  testthat::local_mocked_bindings(sim_mock = real_mock)
  expect_message(
    suppressWarnings(res <- calibrate_dynamic_fire(fx$obs_path, fx$scen_txt, cfg, out_dir)),
    "RESUMING from generation"
  )
  expect_length(res$deoptim$member$bestvalit, 10L)
  expect_false(fs::file_exists(fs::path(out_dir, "checkpoint.rds")))
})

test_that("calibrate_dynamic_fire() archives a fingerprint-mismatched checkpoint and starts fresh", {
  skip_if_not_installed("DEoptim")
  fx <- .mk_ckpt_fixture()
  out_dir <- withr::local_tempdir()
  saveRDS(
    list(
      pop = matrix(0.5, 6, length(.searchable_par_names())),
      fingerprint = "not-a-match",
      gens_done = 1L,
      bestval_history = 1,
      best_mem = rep(0.5, length(.searchable_par_names())),
      best_val = 1,
      par_names = .searchable_par_names()
    ),
    fs::path(out_dir, "checkpoint.rds")
  )
  suppressWarnings(
    res <- calibrate_dynamic_fire(
      fx$obs_path,
      fx$scen_txt,
      .mk_ckpt_cfg(checkpoint_every = 1L, itermax = 2L),
      out_dir
    )
  )
  expect_length(fs::dir_ls(out_dir, regexp = "checkpoint_stale_.*\\.rds$"), 1L)
  expect_length(res$deoptim$member$bestvalit, 2L)
})

test_that("calibrate_dynamic_fire() archives a checkpoint whose loss-config fingerprint differs", {
  skip_if_not_installed("DEoptim")
  fx <- .mk_ckpt_fixture()
  out_dir <- withr::local_tempdir()
  cfg <- .mk_ckpt_cfg(checkpoint_every = 1L, itermax = 2L)
  ## Build a checkpoint whose POPULATION fingerprint matches cfg (so the geometry
  ## gate alone would have resumed it) but whose loss-config fingerprint does not
  ## -- the scenario the fix guards against: same bounds/NP, changed weights/obs.
  pop_fp <- digest::digest(
    list(.searchable_par_names(), as.numeric(cfg$lower), as.numeric(cfg$upper), as.integer(cfg$NP)),
    algo = "xxhash64"
  )
  saveRDS(
    list(
      pop = matrix(0.5, cfg$NP, length(.searchable_par_names())),
      fingerprint = pop_fp,
      eval_fingerprint = "stale-loss-config",
      gens_done = 1L,
      bestval_history = 1,
      best_mem = rep(0.5, length(.searchable_par_names())),
      best_val = 1,
      par_names = .searchable_par_names()
    ),
    fs::path(out_dir, "checkpoint.rds")
  )
  suppressWarnings(res <- calibrate_dynamic_fire(fx$obs_path, fx$scen_txt, cfg, out_dir))
  expect_length(fs::dir_ls(out_dir, regexp = "checkpoint_stale_.*\\.rds$"), 1L)
  expect_length(res$deoptim$member$bestvalit, 2L)
})

test_that("calibrate_dynamic_fire() writes no checkpoint files when checkpoint_every is unset", {
  skip_if_not_installed("DEoptim")
  fx <- .mk_ckpt_fixture()
  out_dir <- withr::local_tempdir()
  suppressWarnings(
    res <- calibrate_dynamic_fire(fx$obs_path, fx$scen_txt, .mk_ckpt_cfg(itermax = 2L), out_dir)
  )
  expect_false(fs::file_exists(fs::path(out_dir, "checkpoint.rds")))
  expect_false(fs::file_exists(fs::path(out_dir, "best_params_so_far.rds")))
  expect_length(res$deoptim$member$bestvalit, 2L)
})

test_that("the best after each DEoptim generation includes the last generation", {
  skip_if_not_installed("DEoptim")
  ## DEoptim's member$bestvalit holds the best of the population ENTERING each generation, so a
  ## trace built from it sits one generation late and never shows the last one. A search in 2026-11
  ## found its best (0.0455) in its final generation while its trace ended at 0.064.
  evals <- numeric(0)
  f <- function(x) {
    v <- sum((x - 0.3)^2)
    evals[[length(evals) + 1L]] <<- v
    v
  }
  withr::local_seed(3L)
  res <- DEoptim::DEoptim(
    f,
    lower = c(-1, -1),
    upper = c(1, 1),
    control = DEoptim::DEoptim.control(NP = 20L, itermax = 3L, trace = FALSE)
  )
  ## DEoptim evaluates the initial population, then NP trials in each generation
  after_each <- cummin(vapply(split(evals, rep(0:3, each = 20L)), min, numeric(1)))[-1L]
  expect_equal(landisutils:::.deoptim_best_by_generation(res), unname(after_each))
  expect_equal(tail(landisutils:::.deoptim_best_by_generation(res), 1L), res$optim$bestval)
  ## the fixture must tell the two apart: its last generation improved, so DEoptim's own history
  ## ends above the search's best
  expect_gt(tail(res$member$bestvalit, 1L), res$optim$bestval)
})

test_that("both search paths write the best after each generation, ending at the search's best", {
  skip_if_not_installed("DEoptim")
  fx <- .mk_ckpt_fixture()
  for (cfg in list(.mk_ckpt_cfg(itermax = 2L), .mk_ckpt_cfg(checkpoint_every = 1L, itermax = 2L))) {
    out_dir <- withr::local_tempdir()
    suppressWarnings(res <- calibrate_dynamic_fire(fx$obs_path, fx$scen_txt, cfg, out_dir))
    tr <- utils::read.csv(res$trace_path)
    ## renamed from `iter`, so a reader can tell this trace from the lagged one earlier versions wrote
    expect_named(tr, c("generation", "best_value"))
    expect_equal(tr$generation, 1:2)
    expect_equal(tr$best_value, res$deoptim$member$bestvalit)
    expect_equal(tail(tr$best_value, 1L), res$objective)
  }
})

test_that("the warm pool is capped against the GRANTED container limit, not the estimate", {
  ## Regression: the cap divided by cfg$mem_per_worker_gb while each container was granted 1.25x that
  ## as --memory, so the pool over-subscribed the host by 25%. Observed on a 1007 GiB node: 27
  ## containers admitted at 30.3 GiB/worker, each granted 38 GiB = 1026 GiB.
  est <- 30.3
  granted <- .mem_limit_to_gb(sprintf("%dg", max(8L, ceiling(est * 1.25)))) ## 38
  expect_equal(granted, 38)

  ## capping on the estimate over-subscribes ...
  on_estimate <- .ram_pool_cap(90L, est, 0.85, avail_gb = 987)
  expect_gt(on_estimate * granted, 987)

  ## ... capping on the granted limit does not, and stays within the fraction
  on_granted <- .ram_pool_cap(90L, granted, 0.85, avail_gb = 987)
  expect_lte(on_granted * granted, 0.85 * 987)
  expect_equal(on_granted, 22L)

  ## an explicit mem_limit is honoured as the divisor
  expect_equal(.ram_pool_cap(90L, .mem_limit_to_gb("50g"), 1, avail_gb = 1000), 20L)
  ## never returns 0 workers, even when one container cannot fit
  expect_equal(.ram_pool_cap(90L, 2000, 0.85, avail_gb = 987), 1L)
})

test_that("cfg$retries reaches landis_pool_exec and defaults to fail-fast", {
  ## Signature guard: the pooled path must expose `retries`, and its default must stay 0 so
  ## existing callers keep fail-fast semantics.
  expect_true("retries" %in% names(formals(sim_landis)))
  expect_identical(eval(formals(sim_landis)$retries), 0L)

  ## The value must actually be FORWARDED. Stub landis_pool_exec inside the package namespace and
  ## record what it receives -- a `retries` argument that is accepted and then dropped on the way to
  ## the exec is precisely the bug this guards, and a formals check alone would not catch it.
  seen <- new.env(parent = emptyenv())
  local_mocked_bindings(
    ## Stub the staging steps that need a real scenario, so this exercises the ARGUMENT PATH rather
    ## than re-testing config patching.
    patch_fire_config = function(...) invisible(NULL),
    landis_replicate = function(...) invisible(NULL),
    landis_pool_exec = function(..., retries = 0L) {
      seen$retries <- retries
      stop("stop after capture", call. = FALSE)
    }
  )
  tmpl <- withr::local_tempdir()
  file.create(fs::path(tmpl, "dynamic-fire.txt"))
  ## sim_landis reads the cell area from the template's CellLength before anything else.
  writeLines("CellLength    100", fs::path(tmpl, "scenario.txt"))
  ## sim_landis asserts the pool's bind-mount root IS the scratch root, so the container can see the
  ## trial dir; the fake pool must therefore carry the same path.
  scratch <- withr::local_tempdir()
  fake_pool <- structure(list(names = "c1", scratch_root = scratch), class = "landis_pool")
  suppressMessages(try(
    sim_landis(
      par_vec = stats::setNames(rep(0.5, length(.searchable_par_names())), .searchable_par_names()),
      paths = list(scenario_template = tmpl, scratch_root = scratch),
      sim_years = 1L,
      base_seed = 1L,
      pool = fake_pool,
      pool_idx = 1L,
      retries = 2L
    ),
    silent = TRUE
  ))
  expect_identical(seen$retries, 2L)
})

test_that(".scenario_template_digest() accepts the scenario FILE, not just its directory", {
  ## The regression: callers pass ".../scenario.txt", but this required a directory and so
  ## returned NULL on every real call. The template then contributed nothing to the eval
  ## fingerprint, and a rebuilt template's losses were replayed from the memoization cache.
  d <- withr::local_tempdir()
  writeLines("Duration 30", file.path(d, "scenario.txt"))
  writeLines("Mu 1.797", file.path(d, "dynamic-fire.txt"))

  by_dir <- .scenario_template_digest(d)
  by_file <- .scenario_template_digest(file.path(d, "scenario.txt"))

  expect_type(by_dir, "character")
  expect_identical(by_file, by_dir)
})

test_that(".scenario_template_digest() changes when any template file changes", {
  d <- withr::local_tempdir()
  writeLines("Duration 30", file.path(d, "scenario.txt"))
  writeLines("Mu 2.541  Sigma 2.598  Max 1050000", file.path(d, "dynamic-fire.txt"))
  before <- .scenario_template_digest(file.path(d, "scenario.txt"))

  ## Exactly the edit that must invalidate the cache: refitting the fire-size distribution.
  writeLines("Mu 1.797  Sigma 1.436  Max 2370", file.path(d, "dynamic-fire.txt"))
  after <- .scenario_template_digest(file.path(d, "scenario.txt"))

  expect_false(identical(before, after))
})

## Where this R collates C.UTF-8 by ICU, C and C.UTF-8 order these names differently. R on Windows
## collates with ICU only when R_ICU_LOCALE is set, and an LC_ALL of C makes R collate by bytes
## whatever Sys.setlocale() says; there the two agree and nothing can be told apart.
skip_unless_collations_differ <- function(x) {
  testthat::skip_on_os("windows")
  for (loc in c("C", "C.UTF-8")) {
    old <- Sys.getlocale("LC_COLLATE")
    ok <- suppressWarnings(Sys.setlocale("LC_COLLATE", loc))
    Sys.setlocale("LC_COLLATE", old)
    skip_if(identical(ok, ""), paste("collation locale", loc, "is not available"))
  }
  skip_if(
    identical(withr::with_collate("C", sort(x)), withr::with_collate("C.UTF-8", sort(x))),
    "C and C.UTF-8 collate these names alike here"
  )
}

test_that(".scenario_template_digest() is the same under byte and ICU collation", {
  ## both names are in a real template
  skip_unless_collations_differ(c("output_manifest.txt", "output-biomass-community.txt"))
  d <- withr::local_tempdir()
  writeLines("Duration 30", file.path(d, "scenario.txt"))
  writeLines("a", file.path(d, "output_manifest.txt"))
  writeLines("b", file.path(d, "output-biomass-community.txt"))
  expect_identical(
    withr::with_collate("C", .scenario_template_digest(d)),
    withr::with_collate("C.UTF-8", .scenario_template_digest(d))
  )
})

test_that(".eval_fingerprint() orders the loss weights the same under byte and ICU collation", {
  ## a name the loss does not know is kept in the weights, with a warning elsewhere
  w <- c(size = 1, "size-extra" = 0.5, size_tail = 1)
  skip_unless_collations_differ(names(w))
  fp <- function() {
    .eval_fingerprint(
      par_names = "NumFiresMultiplier",
      weights = w,
      n_reps = 2L,
      sim_years = 10L,
      base_seed = 1L,
      simulator_name = "mock",
      method = "docker",
      image = "img",
      observed = list(a = 1)
    )
  }
  expect_identical(withr::with_collate("C", fp()), withr::with_collate("C.UTF-8", fp()))
})

test_that(".scenario_template_digest() ignores GDAL .aux.xml sidecars", {
  d <- withr::local_tempdir()
  writeLines("Duration 30", file.path(d, "scenario.txt"))
  writeLines("raster bytes", file.path(d, "ecoregions.tif"))
  before <- .scenario_template_digest(d)

  writeLines("<PAMDataset/>", file.path(d, "ecoregions.tif.aux.xml"))
  expect_identical(.scenario_template_digest(d), before)

  ## the raster itself still counts
  writeLines("other raster bytes", file.path(d, "ecoregions.tif"))
  expect_false(identical(.scenario_template_digest(d), before))
})

test_that(".scenario_template_digest() ignores the landisutils version stamp", {
  ## A template rebuilt under another landisutils version differs only in the stamp that opens
  ## each file landisutils writes, and LANDIS-II reads that line as a comment, so the losses cached
  ## against the old build still hold. landis_rep_is_current() accepts replicates on the same rule.
  write_stamped <- function(path, version, body) {
    local_mocked_bindings(landisutilsVersion = function() package_version(version))
    writeLines(c(insertLandisData("Scenario"), body), path)
  }
  d <- withr::local_tempdir()
  write_stamped(file.path(d, "scenario.txt"), "0.0.189", "Duration 30")
  write_stamped(file.path(d, "dynamic-fire.txt"), "0.0.189", "Mu 1.797")
  writeLines("raster bytes", file.path(d, "ecoregions.tif"))
  before <- .scenario_template_digest(d)

  write_stamped(file.path(d, "scenario.txt"), "0.0.212.9001", "Duration 30")
  expect_identical(.scenario_template_digest(d), before)

  ## what follows the stamp still counts
  write_stamped(file.path(d, "dynamic-fire.txt"), "0.0.212.9001", "Mu 1.436")
  expect_false(identical(.scenario_template_digest(d), before))

  ## and so does the stamp's presence. A file that opens with the stamp less its version is not
  ## stamped (.landisutils_stamp() needs a version), and is exactly what a stamped file would
  ## digest as if the version were cut out of its bytes.
  write_stamped(file.path(d, "dynamic-fire.txt"), "0.0.189", "Mu 1.797")
  stamped <- readLines(file.path(d, "scenario.txt"))
  unversioned <- sub("[0-9.]+[)]$", ")", stamped[[1]])
  writeLines(c(unversioned, stamped[-1]), file.path(d, "scenario.txt"))
  expect_true(is.na(.landisutils_stamp(file.path(d, "scenario.txt"))))
  expect_false(identical(.scenario_template_digest(d), before))
})

test_that(".scenario_template_digest() warns instead of silently returning NULL", {
  ## A fixed literal path, not a tempfile: the path appears in the warning and therefore in the
  ## snapshot, so it has to be stable across runs and machines.
  expect_snapshot(x <- .scenario_template_digest("/nonexistent/scenario-template"))
  expect_null(x)
})

## Severity is scored on the three categories the observation distinguishes, not five ----------

.fake_reps_sev <- function(mean_sevs) {
  list(list(events = data.frame(mean_severity = mean_sevs)))
}

test_that(".chi_sq_severity() collapses to 3 classes by default", {
  ## The observed reference is 3-class at source and spread onto 1-5 by a trapezoid kernel, so
  ## classes 1|2 and 4|5 are equal by construction. A simulator that puts its low-severity mass
  ## entirely in class 1 rather than splitting it must NOT be penalised for that.
  obs <- c(`1` = 0.405, `2` = 0.405, `3` = 0.044, `4` = 0.073, `5` = 0.073)
  split_low <- .fake_reps_sev(c(rep(1, 405), rep(2, 405), rep(3, 44), rep(4, 73), rep(5, 73)))
  all_in_1 <- .fake_reps_sev(c(rep(1, 810), rep(3, 44), rep(4, 73), rep(5, 73)))

  ## Both have identical low/medium/high aggregates, so both must score the same.
  expect_equal(.chi_sq_severity(split_low, obs), .chi_sq_severity(all_in_1, obs), tolerance = 1e-8)
})

test_that(".chi_sq_severity() still penalises a genuine low/med/high disagreement", {
  obs <- c(`1` = 0.225, `2` = 0.225, `3` = 0.326, `4` = 0.112, `5` = 0.112)
  matching <- .fake_reps_sev(c(rep(1, 225), rep(2, 225), rep(3, 326), rep(4, 112), rep(5, 112)))
  too_low <- .fake_reps_sev(c(rep(1, 890), rep(3, 80), rep(4, 30)))
  expect_lt(.chi_sq_severity(matching, obs), .chi_sq_severity(too_low, obs))
})

test_that("the 5-class form is still reachable for comparison", {
  obs <- c(`1` = 0.405, `2` = 0.405, `3` = 0.044, `4` = 0.073, `5` = 0.073)
  split_low <- .fake_reps_sev(c(rep(1, 405), rep(2, 405), rep(3, 44), rep(4, 73), rep(5, 73)))
  all_in_1 <- .fake_reps_sev(c(rep(1, 810), rep(3, 44), rep(4, 73), rep(5, 73)))
  withr::local_options(landisutils.calibration.severity_classes = 5L)
  ## Under 5-class scoring the within-low shape IS charged, which is the behaviour being replaced.
  expect_false(isTRUE(all.equal(.chi_sq_severity(split_low, obs), .chi_sq_severity(all_in_1, obs))))
})

## A parameter SUBSET is allowed; absent names keep the template's value --------------------
## (.mini_fire_txt() is in helper-calibration-fixtures.R)

.hiprops <- function(dir) {
  ln <- readLines(file.path(dir, "dynamic-fire.txt"))
  row <- ln[grepl("^1 +FRU59", ln)]
  p <- strsplit(trimws(row), "\\s+")[[1]]
  as.numeric(p[c(8L, 11L, 14L)])
}

test_that("patch_fire_config() accepts a subset and leaves absent parameters alone", {
  d <- .mini_fire_txt(withr::local_tempdir())
  ## The 7-parameter set: SpHiProp / FallHiProp dropped because FMC is capped at 120 outside
  ## summer, making them incapable of changing any outcome.
  patch_fire_config(d, c(SumHiProp = 0.25, IgnProb_Conifer = 0.5))
  expect_equal(.hiprops(d), c(0.5, 0.25, 0.5)) ## Sp and Fall untouched at the template's 0.5
})

test_that("patch_fire_config() still patches every parameter it IS given", {
  d <- .mini_fire_txt(withr::local_tempdir())
  patch_fire_config(d, c(SpHiProp = 0.1, SumHiProp = 0.2, FallHiProp = 0.3))
  expect_equal(.hiprops(d), c(0.1, 0.2, 0.3))
})

test_that("patch_fire_config() rejects an unknown or empty parameter vector", {
  d <- .mini_fire_txt(withr::local_tempdir())
  expect_error(patch_fire_config(d, c(NotAParameter = 1)))
  expect_error(patch_fire_config(d, stats::setNames(numeric(0), character(0))))
})


test_that("calibrate_dynamic_fire() accepts a parameter SUBSET in cfg$lower/upper", {
  ## The regression: a strict setequal() against calibration_par_names() at the entry point meant a
  ## 7-parameter config errored before the first trial, even though patch_fire_config() had already
  ## been taught to leave unnamed fields at their template value.
  skip_if_not_installed("DEoptim")
  observed <- list(
    primary = list(
      lambda_obs = 4,
      n_fires_by_year = tibble::tibble(year = 1:20, n = sample.int(8, 20, replace = TRUE)),
      fire_sizes_ha = sort(stats::rlnorm(50, 3, 2))
    ),
    secondary = NULL
  )
  observed$fru59 <- observed$primary
  obs_path <- withr::local_tempfile(fileext = ".rds")
  saveRDS(observed, obs_path)
  scen_dir <- withr::local_tempdir()
  writeLines("LandisData  \"Scenario\"", fs::path(scen_dir, "scenario.txt"))

  cfg <- list(
    ## SpHiProp / FallHiProp deliberately absent: inert where FMC is capped at 120 outside summer.
    lower = c(
      SeverityCalibrationFactor = 0.5,
      SumHiProp = 0,
      IgnProb_Conifer = 0,
      IgnProb_ConiferPlantation = 0,
      IgnProb_Deciduous = 0,
      IgnProb_Slash = 0,
      IgnProb_Open = 0
    ),
    upper = c(
      SeverityCalibrationFactor = 2.5,
      SumHiProp = 1,
      IgnProb_Conifer = 1.5,
      IgnProb_ConiferPlantation = 1.5,
      IgnProb_Deciduous = 1.5,
      IgnProb_Slash = 1.5,
      IgnProb_Open = 1.5
    ),
    NP = 14L,
    itermax = 2L,
    n_reps = 1L,
    sim_years = 5L,
    weights = c(count = 1, size = 1, area_fuel = 0, severity = 0),
    n_cores = 1L,
    parallel = FALSE,
    simulator = "mock",
    base_seed = 12345L,
    trace = FALSE
  )

  res <- suppressWarnings(suppressMessages(calibrate_dynamic_fire(
    observed_targets_path = obs_path,
    scenario_template = fs::path(scen_dir, "scenario.txt"),
    cfg = cfg,
    out_dir = withr::local_tempdir()
  )))
  expect_length(res$best_params, 7L)
  expect_setequal(names(res$best_params), names(cfg$lower))
  expect_true(is.finite(res$objective))
})

test_that("apply_calibrated_hi_prop() accepts a parameter subset", {
  ## The regression: a calibration that drops a degenerate season writes a best_params.rds without
  ## it, and `[[` on an atomic vector raises a subscript error for the missing name rather than
  ## returning NULL. That aborted the next PRODUCTION scenario build with "subscript out of bounds",
  ## before any calibration could start -- the fourth site of this assumption after the fuel-base
  ## multipliers, the entry-point check and sim_mock.
  tbl <- data.frame(SpHiProp = 0.5, SumHiProp = 0.5, FallHiProp = 0.5)
  out <- apply_calibrated_hi_prop(tbl, c(SpHiProp = 0.1, SumHiProp = 0.2))

  expect_equal(out$SpHiProp, 0.1)
  expect_equal(out$SumHiProp, 0.2)
  ## the uncalibrated season keeps its TEMPLATE value
  expect_equal(out$FallHiProp, 0.5)
})

test_that("apply_calibrated_ignprob() leaves uncalibrated bases at their template value", {
  tbl <- data.frame(Base = c("Conifer", "Deciduous", "Open"), IgnProb = c(1.0, 0.5, 0.8))
  ## Only the two bases the landscape can produce are calibrated.
  out <- apply_calibrated_ignprob(tbl, c(IgnProb_Conifer = 0.5, IgnProb_Deciduous = 2.0))

  expect_equal(out$IgnProb[1], 0.5) ## 1.0 * 0.5
  expect_equal(out$IgnProb[2], 1.0) ## 0.5 * 2.0
  expect_equal(out$IgnProb[3], 0.8) ## untouched: multiplier defaults to 1
})

test_that("apply_calibrated_ignprob() still clamps to the [0, 1] LANDIS-II range", {
  tbl <- data.frame(Base = "Conifer", IgnProb = 0.9)
  expect_equal(apply_calibrated_ignprob(tbl, c(IgnProb_Conifer = 2.0))$IgnProb, 1.0)
})

test_that(".stop_on_failed_reps() catches a replicate that DIED as well as one that errored", {
  ## The premise, measured rather than assumed: mclapply reports the two failure modes
  ## differently, and a `try-error`-only test sees only one of them.
  ok <- list(n_fires_by_year = tibble::tibble(year = 1L, n_fires = 0L), fire_sizes_ha = numeric(0))
  errored <- try(stop("replicate blew up"), silent = TRUE)

  expect_silent(.stop_on_failed_reps(list(ok, ok), 2L))

  ## A dead child comes back NULL. This is the case that used to slip through.
  expect_error(
    .stop_on_failed_reps(list(ok, NULL, ok), 3L),
    "1 returned no result at all \\(replicate\\(s\\) 2\\)"
  )
  expect_error(.stop_on_failed_reps(list(ok, NULL), 2L), "OOM kill")

  ## An R-level error still reports its message.
  expect_error(.stop_on_failed_reps(list(errored, ok), 2L), "replicate blew up")

  ## Both together: the count is the union, and both modes are described.
  err <- tryCatch(.stop_on_failed_reps(list(errored, NULL, ok, NULL), 4L), error = function(e) {
    conditionMessage(e)
  })
  expect_match(err, "3 of 4 validation replicate\\(s\\) failed")
  expect_match(err, "1 errored")
  expect_match(err, "2 returned no result at all \\(replicate\\(s\\) 2, 4\\)")
})

test_that("mclapply() really does return NULL for a child that dies", {
  ## Documents the premise the guard above rests on. If a future R release reported a dead
  ## child differently, this fails and the guard needs revisiting.
  skip_on_os("windows") ## mclapply is fork-only
  res <- suppressWarnings(parallel::mclapply(
    1:2,
    function(i) {
      if (i == 1L) {
        tools::pskill(Sys.getpid(), tools::SIGKILL)
      }
      "ok"
    },
    mc.cores = 2,
    mc.preschedule = FALSE
  ))
  ## NULL, not a try-error -- which is exactly why a try-error-only guard missed it.
  expect_null(res[[1L]])
  expect_identical(res[[2L]], "ok")
})

test_that(".fork_lapply() and .fork_cluster() collect NNG garbage before they fork", {
  ## A child that finalizes an inherited NNG context dies with SIGILL, as every replicate did
  ## after crew tasks had left contexts behind. Each child collects garbage first thing, so
  ## without the parent's collection both would die here.
  skip_on_os("windows") ## fork-only
  skip_if_not_installed("nanonext")
  leave_nng_garbage <- function() {
    s <- nanonext::socket("req")
    nanonext::context(s)
    invisible(NULL)
  }
  child <- function(i) {
    gc()
    i
  }

  leave_nng_garbage()
  res <- suppressWarnings(.fork_lapply(1:2, child, mc.cores = 2L, mc.preschedule = FALSE))
  expect_identical(res, list(1L, 2L))

  leave_nng_garbage()
  cl <- .fork_cluster(2L)
  on.exit(parallel::stopCluster(cl), add = TRUE)
  expect_identical(parallel::parLapply(cl, 1:2, child), list(1L, 2L))
})

test_that("loss_from_stats() refuses a reps list holding a dead replicate", {
  observed <- list(
    fru59 = list(
      lambda_obs = 0.3,
      n_fires_by_year = tibble::tibble(year = 1:10, n = rep(1L, 10)),
      fire_sizes_ha = c(1, 5, 20)
    )
  )
  rep1 <- list(
    n_fires_by_year = tibble::tibble(year = 1:10, n_fires = rep(0L, 10)),
    fire_sizes_ha = numeric(0)
  )
  ## Previously this reached the component arithmetic and failed with "missing value where
  ## TRUE/FALSE needed", which pointed at this function rather than at the dead replicate.
  expect_error(loss_from_stats(list(rep1, NULL), observed), "element\\(s\\) 2 are not")
  expect_error(loss_from_stats(list(NULL), observed), "process died without returning")
  ## The valid case is unaffected.
  expect_true(is.finite(loss_from_stats(list(rep1), observed)$total))
})


## ---------------------------------------------------------------------------------------------
## L_area_burned
## ---------------------------------------------------------------------------------------------

## Observed side shared by the area-burned tests: 1,000 ha over 10 years = 100 ha/yr.
.ab_observed <- function(...) {
  utils::modifyList(
    list(
      pixel_area_ha = 2, ## deliberately NOT 1, so a missing conversion shows up
      primary = list(
        ## 4 fires over 10 years = 0.4/yr, and 0.4 * mean(c(100, 200, 300, 400)) = 100 ha/yr.
        ## The count target and the size sample describe the SAME fires here, which is the
        ## ordinary case; `.ab_observed_borrowed()` below is the case where they do not.
        lambda_obs = 0.4,
        n_years = 10,
        n_fires_by_year = tibble::tibble(year = 1:10, n = rep(0L, 10)),
        fire_sizes_ha = c(100, 200, 300, 400)
      )
    ),
    list(...)
  )
}

## One replicate over 10 scored years whose events burn `cells` cells in total.
.ab_rep <- function(cells, years = 1:10) {
  tibble_years <- tibble::tibble(year = years, n_fires = rep(1L, length(years)))
  list(
    n_fires_by_year = tibble_years,
    fire_sizes_ha = as.numeric(cells) * 2,
    events = tibble::tibble(
      year = rep(years[years > 0L][1], length(cells)),
      sites = as.integer(cells)
    )
  )
}

test_that("loss_from_stats() scores annual area burned as a log10 ratio", {
  observed <- .ab_observed()

  ## 500 cells x 2 ha / 10 years = 100 ha/yr, exactly the observed rate
  matched <- loss_from_stats(list(.ab_rep(c(300, 200))), observed)
  expect_equal(matched$components[["area_burned"]], 0)

  ## 5,000 cells x 2 ha / 10 years = 1,000 ha/yr, ten times the observed rate
  tenfold <- loss_from_stats(list(.ab_rep(c(3000, 2000))), observed)
  expect_equal(tenfold$components[["area_burned"]], 1)

  ## and it is symmetric in the ratio: a tenth scores the same as ten times
  tenth <- loss_from_stats(list(.ab_rep(c(30, 20))), observed)
  expect_equal(tenth$components[["area_burned"]], 1)
})

test_that("loss_from_stats() leaves area_burned unweighted by default", {
  observed <- .ab_observed()
  loss <- loss_from_stats(list(.ab_rep(c(3000, 2000))), observed)
  expect_equal(loss$weights[["area_burned"]], 0)
  ## the component is non-zero, so a non-zero default weight would show up in the total
  expect_gt(loss$components[["area_burned"]], 0)
  ## and the total is exactly the OTHER components' weighted sum
  others <- setdiff(names(loss$components), "area_burned")
  expect_equal(loss$total, sum(loss$weights[others] * loss$components[others]))

  weighted <- loss_from_stats(
    list(.ab_rep(c(3000, 2000))),
    observed,
    weights = c(count = 0, size = 0, size_tail = 0, area_burned = 1)
  )
  expect_equal(weighted$total, 1)
})

test_that(".weight_gt0() tolerates a component the caller never named", {
  ## `cfg$weights` is whatever the caller passed, so every coherence check in
  ## .preflight_calibrate() reads a name that may be absent. `w[nm]` returns a named NA there,
  ## not NULL, so the `%||%` form those checks used evaluated to NA and the enclosing `if`
  ## failed with "missing value where TRUE/FALSE needed".
  w <- c(count = 1, size = 1)
  expect_true(is.na(unname(w["area_burned"]) > 0)) ## the trap being guarded against
  expect_false(.weight_gt0(w, "area_burned"))
  expect_false(.weight_gt0(w, "severity"))
  expect_true(.weight_gt0(w, "count"))
  expect_false(.weight_gt0(c(count = 0), "count"))
  expect_false(.weight_gt0(c(count = NA_real_), "count"))
})

test_that("loss_from_stats() counts area only over the years the count component scores", {
  ## A year-0 event with an enormous burn, and a year-0 row in n_fires_by_year. Both must be
  ## ignored: `.drop_initial_timestep()` defines the scored years for `count`, and `area_burned`
  ## must use the same ones or the two components divide by different denominators.
  rep_with_year0 <- list(
    n_fires_by_year = tibble::tibble(year = 0:10, n_fires = rep(1L, 11)),
    fire_sizes_ha = c(9999, 300, 200) * 2,
    events = tibble::tibble(year = c(0L, 1L, 2L), sites = c(9999L, 300L, 200L))
  )
  loss <- loss_from_stats(list(rep_with_year0), .ab_observed())
  ## (300 + 200) cells x 2 ha / 10 scored years = 100 ha/yr == observed
  expect_equal(loss$components[["area_burned"]], 0)
})

test_that("loss_from_stats() converts burned cells with the observed cell area", {
  ## Same replicate, two payloads differing only in cell area. At 2 ha/cell it matches; at
  ## 1 ha/cell it burns half as much, so the component becomes |log10(0.5)|.
  rep1 <- .ab_rep(c(300, 200))
  expect_equal(loss_from_stats(list(rep1), .ab_observed())$components[["area_burned"]], 0)
  expect_equal(
    loss_from_stats(list(rep1), .ab_observed(pixel_area_ha = 1))$components[["area_burned"]],
    abs(log10(0.5))
  )
})

## A payload whose size sample covers a WIDER area than its count target. Per-fire sizes are
## scarce where fire counts are not, so a small study area may borrow sizes from a wider region
## while counting ignitions only within itself. Same mean fire size as `.ab_observed()`, five times
## as many fires in the sample, so `sum(fire_sizes_ha) / n_years` is five times the true rate.
.ab_observed_borrowed <- function() {
  o <- .ab_observed()
  o$primary$fire_sizes_ha <- rep(c(100, 200, 300, 400), 5) ## 20 fires, sum 5000, mean unchanged
  o
}

test_that("loss_from_stats() takes the observed rate from lambda_obs, not from the size sample's span", {
  ## The size sample spans a wider area than the counts, so sum(sizes)/n_years = 5000/10 = 500
  ## would be the WIDER region's annual area, while the landscape being simulated burns 100.
  obs <- .ab_observed_borrowed()
  expect_equal(sum(obs$primary$fire_sizes_ha) / obs$primary$n_years, 500) ## the wrong target
  expect_equal(obs$primary$lambda_obs * mean(obs$primary$fire_sizes_ha), 100) ## the right one

  ## a replicate burning exactly the right 100 ha/yr must score 0
  matched <- loss_from_stats(list(.ab_rep(c(300, 200))), obs)
  expect_equal(matched$components[["area_burned"]], 0)

  ## under the summed form it would have scored |log10(100/500)|, a target 5x too high
  expect_gt(abs(log10(100 / 500)), 0.69)
  expect_false(isTRUE(all.equal(matched$components[["area_burned"]], abs(log10(100 / 500)))))

  ## and borrowing sizes must not change the score at all, since the mean is the same
  expect_equal(
    matched$components[["area_burned"]],
    loss_from_stats(list(.ab_rep(c(300, 200))), .ab_observed())$components[["area_burned"]]
  )
})

test_that("loss_from_stats() contributes 0 when lambda_obs cannot give a rate", {
  obs <- .ab_observed()
  obs$primary$lambda_obs <- 0
  expect_equal(loss_from_stats(list(.ab_rep(c(3000, 2000))), obs)$components[["area_burned"]], 0)
})

test_that("loss_from_stats() gives a replicate set that burns nothing a finite area_burned", {
  rep_empty <- list(
    n_fires_by_year = tibble::tibble(year = 1:10, n_fires = rep(0L, 10)),
    fire_sizes_ha = numeric(0),
    events = tibble::tibble(year = integer(0), sites = integer(0))
  )
  loss <- loss_from_stats(list(rep_empty), .ab_observed())
  expect_true(is.finite(loss$components[["area_burned"]]))
  expect_equal(loss$components[["area_burned"]], 3.0)
})

test_that("loss_from_stats() contributes 0 when the payload cannot supply an annual rate", {
  ## no fire sizes
  obs_no_sizes <- .ab_observed()
  obs_no_sizes$primary$fire_sizes_ha <- NULL
  expect_equal(
    loss_from_stats(list(.ab_rep(c(3000, 2000))), obs_no_sizes)$components[["area_burned"]],
    0
  )

  ## n_years is no longer consulted at all: the rate comes from lambda_obs and the mean size
  obs_no_years <- .ab_observed()
  obs_no_years$primary$n_years <- NULL
  expect_equal(
    suppressWarnings(loss_from_stats(list(.ab_rep(c(3000, 2000))), obs_no_years)$components[[
      "area_burned"
    ]]),
    1
  )
})

test_that("loss_from_stats() averages the annual rate across replicates", {
  observed <- .ab_observed()
  ## 100 ha/yr and 1,000 ha/yr average to 550 ha/yr, not to the geometric mean of the ratios
  loss <- loss_from_stats(list(.ab_rep(c(300, 200)), .ab_rep(c(3000, 2000))), observed)
  expect_equal(loss$components[["area_burned"]], abs(log10(550 / 100)))
})

## Stand-in parsers are given `baseenv()` so the child need not load landisutils to run them: a
## closure made in the test environment carries the package namespace, and loading it takes
## longer than the short limits these tests use.

test_that(".parse_rep_isolated() returns the parser's value and re-signals its warnings", {
  parser <- function(rep_dir, pixel_area_ha) {
    warning("DamagedSites check")
    list(rep_dir = rep_dir, area = pixel_area_ha)
  }
  environment(parser) <- baseenv()
  expect_warning(
    out <- .parse_rep_isolated("somewhere", pixel_area_ha = 4, timeout_sec = 60, parser = parser),
    "DamagedSites check"
  )
  expect_identical(out, list(rep_dir = "somewhere", area = 4))
})

test_that(".parse_rep_isolated() kills a parse that hangs, retries it, and logs the attempt", {
  ## `rep_dir` doubles as a flag file: the first attempt records its pid and hangs, the second parses.
  flag <- withr::local_tempfile()
  log <- withr::local_tempfile()
  parser <- function(rep_dir, pixel_area_ha) {
    if (!file.exists(rep_dir)) {
      writeLines(as.character(Sys.getpid()), rep_dir)
      Sys.sleep(600)
    }
    "parsed"
  }
  environment(parser) <- baseenv()
  expect_message(
    out <- .parse_rep_isolated(
      flag,
      1,
      timeout_sec = 15,
      retries = 1L,
      parser = parser,
      log_path = log
    ),
    "attempt 1 of 2"
  )
  expect_identical(out, "parsed")
  ## The hung child is gone, not left spinning.
  pid <- as.integer(readLines(flag))
  Sys.sleep(0.5)
  expect_false(tryCatch(ps::ps_is_running(ps::ps_handle(pid)), error = function(e) FALSE))
  ## A cured hang still leaves a record, since worker output goes to /dev/null.
  logged <- readLines(log)
  expect_length(logged, 1L)
  expect_match(logged, "attempt 1 of 2.*retryable")
})

test_that(".parse_rep_isolated() survives a parse whose process dies", {
  flag <- withr::local_tempfile()
  parser <- function(rep_dir, pixel_area_ha) {
    if (!file.exists(rep_dir)) {
      file.create(rep_dir)
      tools::pskill(Sys.getpid(), tools::SIGKILL)
    }
    "parsed"
  }
  environment(parser) <- baseenv()
  out <- suppressMessages(.parse_rep_isolated(
    flag,
    1,
    timeout_sec = 60,
    retries = 1L,
    parser = parser
  ))
  expect_identical(out, "parsed")
})

test_that(".parse_rep_isolated() does not retry an error the parser raises", {
  calls <- withr::local_tempfile()
  parser <- function(rep_dir, pixel_area_ha) {
    cat("call\n", file = rep_dir, append = TRUE)
    stop("Dynamic Fire logs not found")
  }
  environment(parser) <- baseenv()
  expect_error(
    suppressMessages(.parse_rep_isolated(
      calls,
      1,
      timeout_sec = 60,
      retries = 2L,
      parser = parser
    )),
    "Dynamic Fire logs not found"
  )
  expect_length(readLines(calls), 1L)
})

test_that(".parse_rep_isolated() fails, naming the replicate, once its attempts are spent", {
  parser <- function(rep_dir, pixel_area_ha) Sys.sleep(600)
  environment(parser) <- baseenv()
  expect_error(
    suppressMessages(.parse_rep_isolated(
      "rep-x",
      1,
      timeout_sec = 2,
      retries = 1L,
      parser = parser
    )),
    "parsing rep-x failed 2 time"
  )
})

## The real parser in a child needs an installed landisutils of THIS version; skip elsewhere
## (e.g. under load_all with a different version installed).
.skip_unless_child_has_this_landisutils <- function() {
  child <- callr::r(
    function() {
      tryCatch(as.character(utils::packageVersion("landisutils")), error = function(e) {
        NA_character_
      })
    },
    user_profile = FALSE
  )
  skip_if_not(
    identical(child, as.character(utils::packageVersion("landisutils"))),
    "a child process cannot load this version of landisutils"
  )
}

.fixture_rep_dir <- function(env = parent.frame()) {
  rep_dir <- withr::local_tempdir(.local_envir = env)
  fs::dir_create(fs::path(rep_dir, "fire"))
  for (f in c("event", "summary")) {
    fs::file_copy(
      system.file(
        "testdata",
        sprintf("dynamic-fire-%s-log-sample.csv", f),
        package = "landisutils"
      ),
      fs::path(rep_dir, "fire", sprintf("dynamic-fire-%s-log.csv", f))
    )
  }
  rep_dir
}

test_that("the real parser gives the same result in a child process as in this one", {
  .skip_unless_child_has_this_landisutils()
  rep_dir <- .fixture_rep_dir()
  expect_identical(
    .parse_rep_isolated(rep_dir, 1, timeout_sec = 120),
    parse_dynamic_fire_logs(rep_dir, 1)
  )
})

test_that("the real parser's DamagedSites warning is carried back from the child", {
  .skip_unless_child_has_this_landisutils()
  rep_dir <- .fixture_rep_dir()
  f <- fs::path(rep_dir, "fire", "dynamic-fire-event-log.csv")
  ev <- readLines(f)
  ev[3] <- sub(", 3, 0, 0.75, 4,", ", 3, 0, 0.75, 3,", ev[3], fixed = TRUE)
  writeLines(ev, f)
  expect_warning(.parse_rep_isolated(rep_dir, 1, timeout_sec = 120), "not SitesChecked \\+ 1")
})

test_that("sim_landis() forwards the parse limit, and NULL parses in-process", {
  seen <- new.env(parent = emptyenv())
  local_mocked_bindings(
    patch_fire_config = function(...) invisible(NULL),
    landis_replicate = function(...) invisible(NULL),
    landis_pool_exec = function(...) invisible(NULL),
    .parse_rep_isolated = function(rep_dir, pixel_area_ha, timeout_sec, retries, log_path, ...) {
      seen$isolated <- list(timeout_sec = timeout_sec, retries = retries, log_path = log_path)
      list(n_events = 0L)
    },
    parse_dynamic_fire_logs = function(rep_dir, pixel_area_ha = 1) {
      seen$in_process <- TRUE
      list(n_events = 0L)
    }
  )
  tmpl <- withr::local_tempdir()
  file.create(fs::path(tmpl, "dynamic-fire.txt"))
  writeLines("CellLength    100", fs::path(tmpl, "scenario.txt"))
  scratch <- withr::local_tempdir()
  fake_pool <- structure(list(names = "c1", scratch_root = scratch), class = "landis_pool")
  run <- function(...) {
    sim_landis(
      par_vec = stats::setNames(rep(0.5, length(.searchable_par_names())), .searchable_par_names()),
      paths = list(scenario_template = tmpl, scratch_root = scratch),
      sim_years = 1L,
      base_seed = 1L,
      pool = fake_pool,
      pool_idx = 1L,
      ...
    )
  }
  run(parse_timeout_sec = 5, parse_retries = 1L)
  expect_identical(seen$isolated$timeout_sec, 5)
  expect_identical(seen$isolated$retries, 1L)
  expect_match(as.character(seen$isolated$log_path), "parse_failures\\.log$")
  expect_null(seen$in_process)

  run(parse_timeout_sec = NULL)
  expect_true(seen$in_process)
})

test_that("both calibration drivers take the parse limit from cfg, and can switch it off", {
  for (fn in list(calibrate_dynamic_fire, run_calibration_validation)) {
    ## .body_src() drops covr's instrumentation (helper-source.R), which splits the `if` below.
    src <- paste(.body_src(fn), collapse = " ")
    ## deparse() wraps long lines, so every gap between tokens may be any run of whitespace.
    ## covr >= 4.1.0 also braces the first branch of an `if` with an `else` (r-lib/covr#776), and
    ## the brace it adds cannot be told from one in the source, so it stays: allow an optional `{`.
    expect_match(
      src,
      'parse_timeout_sec\\s*=\\s*if\\s*\\(\\s*"parse_timeout_sec"\\s*%in%\\s*names\\(cfg\\)\\s*\\)\\s*\\{?\\s*cfg\\$parse_timeout_sec'
    )
  }
})

test_that("fire_cohort_mortality equals fire_cohort_killed without a share", {
  tab <- defaultFireDamageTable()
  sev <- c(0, 1, 2, 3, 4, 5, NA)
  expect_identical(
    fire_cohort_mortality(sev, 100, 300, 3, tab),
    as.numeric(fire_cohort_killed(sev, 100, 300, 3, tab))
  )
})

test_that("a share replaces the table below severity 5, at any age", {
  tab <- defaultFireDamageTable()
  m <- fire_cohort_mortality(
    c(0, 1, 4, 5),
    c(10, 600, 600, 600),
    650,
    1,
    tab,
    ground_fire_kill = 0.3
  )
  expect_equal(m, c(0, 0.3, 0.3, 1))
  expect_equal(fire_cohort_mortality(c(1, 5), 600, 650, 1, tab, ground_fire_kill = 0), c(0, 1))
})

test_that("a vector share applies per element and NA falls back to the table", {
  tab <- defaultFireDamageTable()
  m <- fire_cohort_mortality(c(1, 1, 5), 100, 300, 3, tab, ground_fire_kill = c(0.4, NA, NA))
  expect_equal(m, c(0.4, as.numeric(fire_cohort_killed(1, 100, 300, 3, tab)), 1))
})

test_that("ground_fire_kill outside [0, 1] stops", {
  expect_error(fire_cohort_mortality(1, 10, 650, 1, defaultFireDamageTable(), 1.2), "0 and 1")
  expect_error(fire_cohort_mortality(1, 10, 650, 1, defaultFireDamageTable(), -0.1), "0 and 1")
})

.gfk_trial_dir <- function(gfk_col = NULL) {
  d <- withr::local_tempdir(.local_envir = parent.frame())
  fs::file_copy(
    system.file("testdata", "dynamic-fire-sample.txt", package = "landisutils"),
    fs::path(d, "dynamic-fire.txt")
  )
  spp <- data.frame(
    SpeciesCode = c("Hw", "At", "Cw"),
    FireTolerance = c(1L, 2L, 3L),
    Note = c("a", "b", "c")
  )
  if (!is.null(gfk_col)) {
    spp$GroundFireKill <- gfk_col
  }
  utils::write.csv(spp, fs::path(d, "DynamicFire_Spp_Table.csv"), row.names = FALSE, quote = FALSE)
  d
}

test_that("ground_fire_kill_par_names() prefixes the species codes", {
  expect_equal(
    ground_fire_kill_par_names(c("Hw", "Cw")),
    c("GroundFireKill_Hw", "GroundFireKill_Cw")
  )
})

test_that("patch_fire_config() writes GroundFireKill for the named species only", {
  d <- .gfk_trial_dir()
  patch_fire_config(d, c(DamageAgeMultiplier = 0.5, GroundFireKill_Hw = 0.35))
  csv <- fs::path(d, "DynamicFire_Spp_Table.csv")
  expect_equal(
    readLines(csv),
    c("SpeciesCode,FireTolerance,Note,GroundFireKill", "Hw,1,a,0.35", "At,2,b,", "Cw,3,c,")
  )
  gfk <- landisutils:::.read_ground_fire_kill(csv)
  expect_equal(gfk[["Hw"]], 0.35, tolerance = 1e-9)
  expect_true(all(is.na(gfk[c("At", "Cw")])))
  ## the other parameter is applied as before
  expect_match(
    paste(readLines(fs::path(d, "dynamic-fire.txt")), collapse = "\n"),
    "FireDamageTable"
  )
})

test_that("patch_fire_config() replaces an existing GroundFireKill column", {
  d <- .gfk_trial_dir(gfk_col = c(0.9, 0.1, 0.2))
  patch_fire_config(d, c(GroundFireKill_Hw = 0, GroundFireKill_Cw = 0.5))
  expect_equal(
    readLines(fs::path(d, "DynamicFire_Spp_Table.csv")),
    c("SpeciesCode,FireTolerance,Note,GroundFireKill", "Hw,1,a,0", "At,2,b,", "Cw,3,c,0.5")
  )
})

test_that("patch_fire_config() stops on an unknown species code or a value outside [0, 1]", {
  d <- .gfk_trial_dir()
  expect_error(patch_fire_config(d, c(GroundFireKill_HW = 0.3)), "HW")
  expect_error(patch_fire_config(d, c(GroundFireKill_Hw = 1.2)), "0 and 1")
  expect_error(patch_fire_config(d, c(GroundFireKill_Hw = -0.1)), "0 and 1")
})

test_that("patch_fire_config() leaves the species CSV byte-identical without a GroundFireKill name", {
  d <- .gfk_trial_dir(gfk_col = c(0.9, 0.1, 0.2))
  csv <- fs::path(d, "DynamicFire_Spp_Table.csv")
  before <- readBin(csv, "raw", file.size(csv))
  patch_fire_config(d, c(DamageAgeMultiplier = 0.5))
  expect_identical(readBin(csv, "raw", file.size(csv)), before)
})

test_that("patch_fire_config() finds the species CSV through Species_CSV_File", {
  d <- .gfk_trial_dir()
  fs::file_move(fs::path(d, "DynamicFire_Spp_Table.csv"), fs::path(d, "dynamic-fire-species.csv"))
  txt <- readLines(fs::path(d, "dynamic-fire.txt"))
  writeLines(
    sub("^(\\s*Species_CSV_File\\s+).*$", "\\1dynamic-fire-species.csv", txt),
    fs::path(d, "dynamic-fire.txt")
  )
  patch_fire_config(d, c(GroundFireKill_At = 0.2))
  expect_equal(readLines(fs::path(d, "dynamic-fire-species.csv"))[3], "At,2,b,0.2")
})
