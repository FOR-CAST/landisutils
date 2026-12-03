## climr monthly fetch and assembly, with climr::downscale() and get_elevation_rast() mocked
## (fixtures in helper-climate-fixtures.R). Argument validation that needs no fetch is tested in
## test-climate.R.

## Stand-in for climr::downscale(): one row per cell for the reference period (values -1, which
## must never reach the cache) and one for the requested year. A monthly code `<base>_<MM>` is
## 10 x cell id + month; in projection mode each GCM adds its position in `gcms` minus 1.
fake_downscale <- function(log, drop = character()) {
  function(xyz, vars, ...) {
    args <- list(xyz = xyz, vars = vars, ...)
    climate_log_call(log, args)
    year <- if (is.null(args$gcms)) args$obs_years else args$gcm_ssp_years
    gcm <- if (is.null(args$gcms)) NA_character_ else args$gcms
    rows <- expand.grid(
      id = xyz$id,
      GCM = gcm,
      PERIOD = c("1961_1990", as.character(year)),
      stringsAsFactors = FALSE
    )
    for (code in setdiff(vars, drop)) {
      month <- as.integer(sub(".*_", "", code))
      offset <- if (is.null(args$gcms)) 0 else match(rows$GCM, args$gcms) - 1
      rows[[code]] <- ifelse(rows$PERIOD == "1961_1990", -1, 10 * rows$id + month + offset)
    }
    if (is.null(args$gcms)) {
      rows$GCM <- NULL
      rows$DATASET <- NA_character_
    } else {
      rows$SSP <- args$ssps
      rows$RUN <- "ensembleMean"
    }
    rows
  }
}

xyz_fixture <- function() {
  data.frame(lon = c(-122.875, -122.375), lat = c(53.75, 53.75), elev = c(100, 300), id = c(1, 3))
}

test_that(".climr_scenario_tag names the cache", {
  expect_identical(.climr_scenario_tag(NULL, NULL, 0L, "climatena"), "obs_climatena")
  expect_identical(
    .climr_scenario_tag(c("G1", "G2"), c("ssp245", "ssp370"), 2L, "climatena"),
    "gcm_ssp245-ssp370_run2"
  )
})

test_that(".climr_build_xyz lists every cell with its elevation and ecoregion", {
  skip_if_not_installed("sf")

  local_mocked_bindings(
    get_elevation_rast = function(studyArea, z = 9, ...) climate_fixture_elev(),
    .package = "landisutils"
  )

  loc <- .climr_build_xyz(climate_fixture_study_area(), id = "PolyID", batch_size = 3, z = 6)

  expect_named(loc, c("xyz", "eco_lookup"))
  expect_named(loc$xyz, c("lon", "lat", "elev", "id"))
  expect_setequal(loc$xyz$id, 1:8)
  expect_equal(loc$xyz$elev, 100 * loc$xyz$id)
  expect_true(all(loc$xyz$lon > -123 & loc$xyz$lon < -122))
  expect_true(all(loc$xyz$lat > 53 & loc$xyz$lat < 54))
  expect_setequal(loc$eco_lookup$id[loc$eco_lookup$EcoID == "A"], climate_fixture_cells$A)
  expect_setequal(loc$eco_lookup$id[loc$eco_lookup$EcoID == "B"], climate_fixture_cells$B)
})

test_that("get_clim_monthly_climr writes each variable and year once, without the reference period", {
  skip_if_not_installed("arrow")
  skip_if_not_installed("climr")

  tmp <- withr::local_tempdir()
  log <- climate_call_log()
  local_mocked_bindings(downscale = fake_downscale(log), .package = "climr")

  fetch <- function(vars) {
    get_clim_monthly_climr(
      year = 2001,
      xyz = xyz_fixture(),
      vars = vars,
      studyArea_hash = "sa1",
      path = tmp
    )
  }
  out <- fetch(c("prcp", "tmax"))

  expect_identical(
    tidy_path(out),
    tidy_path(file.path(tmp, "Climr_Monthly", "sa1", "obs_climatena"))
  )
  args <- log$args[[1]]
  expect_identical(args$obs_years, 2001)
  expect_identical(args$obs_ts_dataset, "climatena")
  expect_null(args$gcms)
  expect_setequal(args$vars, c(sprintf("PPT_%02d", 1:12), sprintf("Tmax_%02d", 1:12)))
  expect_true(dir.exists(file.path(out, "Variable=PPT", "Year=2001")))
  expect_true(dir.exists(file.path(out, "Variable=Tmax", "Year=2001")))

  cached <- arrow::open_dataset(out, format = "csv") |> dplyr::collect()
  expect_equal(nrow(cached), 2 * 12 * 2) ## cells x months x variables
  expect_false(any(cached$Value == -1)) ## reference-period rows filtered out
  expect_setequal(cached$Month, 1:12)
  ppt <- cached[cached$Variable == "PPT" & cached$id == 3 & cached$Month == 7, ]
  expect_equal(ppt$Value, 37)

  ## cached variables are not fetched again; only the new one is requested
  fetch(c("prcp", "tmax"))
  expect_equal(log$n, 1L)
  fetch(c("prcp", "tmin"))
  expect_equal(log$n, 2L)
  expect_setequal(log$args[[2]]$vars, sprintf("Tmin_%02d", 1:12))
})

test_that("get_clim_monthly_climr keeps GCM and SSP in projection mode", {
  skip_if_not_installed("arrow")
  skip_if_not_installed("climr")

  tmp <- withr::local_tempdir()
  log <- climate_call_log()
  local_mocked_bindings(downscale = fake_downscale(log), .package = "climr")

  out <- get_clim_monthly_climr(
    year = 2041,
    xyz = xyz_fixture(),
    vars = "tmin",
    studyArea_hash = "sa1",
    path = tmp,
    gcms = c("G1", "G2"),
    ssps = "ssp245",
    max_run = 0L
  )

  expect_identical(
    tidy_path(out),
    tidy_path(file.path(tmp, "Climr_Monthly", "sa1", "gcm_ssp245_run0"))
  )
  args <- log$args[[1]]
  expect_identical(args$gcms, c("G1", "G2"))
  expect_identical(args$ssps, "ssp245")
  expect_identical(args$gcm_ssp_years, 2041)
  expect_identical(args$max_run, 0L)
  expect_true(args$ensemble_mean)
  expect_null(args$obs_years)

  cached <- arrow::open_dataset(out, format = "csv") |> dplyr::collect()
  expect_setequal(cached$GCM, c("G1", "G2"))
  expect_setequal(cached$SSP, "ssp245")
  expect_false("RUN" %in% names(cached))
  expect_equal(nrow(cached), 2 * 2 * 12) ## cells x GCMs x months
})

test_that("get_clim_monthly_climr rejects projections without SSPs and incomplete climr output", {
  skip_if_not_installed("arrow")
  skip_if_not_installed("climr")

  tmp <- withr::local_tempdir()
  log <- climate_call_log()
  local_mocked_bindings(downscale = fake_downscale(log, drop = "Tmax_12"), .package = "climr")

  expect_error(
    get_clim_monthly_climr(2041, xyz_fixture(), "tmax", "sa1", path = tmp, gcms = "G1"),
    "`ssps` must be supplied",
    fixed = TRUE
  )
  expect_equal(log$n, 0L)

  expect_error(
    get_clim_monthly_climr(2001, xyz_fixture(), "tmax", "sa1", path = tmp),
    "missing expected variable column(s): Tmax_12",
    fixed = TRUE
  )
  expect_false(dir.exists(file.path(tmp, "Climr_Monthly", "sa1", "obs_climatena", "Variable=Tmax")))
})

## ---- assemble_climate_library_file_monthly_climr() --------------------------------------------

## January 2001 for cells 1-4; cells 1-2 in "A", 3-4 in "B". Written the way
## get_clim_monthly_climr() writes them, with extra GCM/SSP columns in projection mode.
write_climr_dataset <- function(dir, gcms = NULL) {
  rows <- expand.grid(
    id = 1:4,
    Variable = c("PPT", "Tave", "Tmax"),
    GCM = if (is.null(gcms)) NA_character_ else gcms,
    stringsAsFactors = FALSE
  )
  rows$Year <- 2001L
  rows$Month <- 1L
  rows$Value <- 10 * rows$id + if (is.null(gcms)) 0 else 2 * (match(rows$GCM, gcms) - 1)
  if (is.null(gcms)) {
    rows$GCM <- NULL
    groups <- c("Variable", "Year")
  } else {
    rows$SSP <- "ssp245"
    groups <- c("Variable", "Year", "GCM", "SSP")
  }
  arrow::write_dataset(
    dplyr::group_by(rows, dplyr::across(dplyr::all_of(groups))),
    dir,
    format = "csv"
  )
  dir
}

eco_lookup_fixture <- data.frame(id = 1:4, EcoID = c("A", "A", "B", "B"))

test_that("assemble_climate_library_file_monthly_climr averages cells by ecoregion and converts PPT", {
  skip_if_not_installed("arrow")

  ds <- write_climr_dataset(withr::local_tempdir())
  out <- assemble_climate_library_file_monthly_climr(
    ds,
    vars = c("prcp", "temp"),
    eco_lookup_fixture
  )

  expect_s3_class(out, "tbl_df")
  expect_named(out, c("Year", "Month", "Variable", "A", "B"))
  ## Tmax is in the store but was not asked for
  expect_setequal(out$Variable, c("precip", "temp"))
  row <- function(v) unlist(out[out$Variable == v, c("A", "B")], use.names = FALSE)
  expect_equal(row("precip"), c(15, 35) / 10) ## mm -> cm
  expect_equal(row("temp"), c(15, 35))
})

test_that("assemble_climate_library_file_monthly_climr averages over GCMs in projection mode", {
  skip_if_not_installed("arrow")

  ds <- write_climr_dataset(withr::local_tempdir(), gcms = c("G1", "G2"))
  out <- assemble_climate_library_file_monthly_climr(ds, vars = "tmax", eco_lookup_fixture)

  expect_equal(nrow(out), 1L)
  ## G2 is G1 + 2, so the ensemble mean is G1 + 1
  expect_equal(unlist(out[, c("A", "B")], use.names = FALSE), c(16, 36))
})

test_that("assemble_climate_library_file_monthly_climr errors on an empty selection or bad lookup", {
  skip_if_not_installed("arrow")

  ds <- write_climr_dataset(withr::local_tempdir())
  expect_error(
    assemble_climate_library_file_monthly_climr(ds, vars = "rh", eco_lookup_fixture),
    "no climr partitions found",
    fixed = TRUE
  )
  expect_error(
    assemble_climate_library_file_monthly_climr(ds, vars = "prcp", data.frame(id = 1:4)),
    "EcoID",
    fixed = TRUE
  )
})

## ---- prep_monthly_weather_climr(): end to end -------------------------------------------------

test_that("prep_monthly_weather_climr fetches each year once and returns ecoregion means", {
  skip_if_not_installed("arrow")
  skip_if_not_installed("climr")
  skip_if_not_installed("elevatr")
  skip_if_not_installed("furrr")
  skip_if_not_installed("future")
  skip_if_not_installed("purrr")
  skip_if_not_installed("sf")

  cache <- local_climate_test_cache("test_prep_climr_")
  withr::local_options(climr.cache.path = NULL)
  future::plan("sequential")

  log <- climate_call_log()
  climr_cache <- character()
  fake <- fake_downscale(log)
  local_mocked_bindings(
    get_elevation_rast = function(studyArea, z = 9, ...) climate_fixture_elev(),
    .package = "landisutils"
  )
  local_mocked_bindings(
    downscale = function(...) {
      climr_cache <<- c(climr_cache, getOption("climr.cache.path"))
      fake(...)
    },
    .package = "climr"
  )

  run <- function(years) {
    prep_monthly_weather_climr(
      vars = c("prcp", "tmax"),
      years = years,
      studyArea = climate_fixture_study_area(),
      id = "PolyID",
      z = 6
    )
  }
  out <- run(2001:2002)

  ## one climr call per year, against every cell, with climr's cache inside the package cache
  expect_equal(log$n, 2L)
  expect_setequal(log$args[[1]]$xyz$id, 1:8)
  expect_identical(unique(climr_cache), file.path(cache, "climr"))
  expect_null(getOption("climr.cache.path"))

  expect_s3_class(out, "tbl_df")
  expect_named(out, c("Year", "Month", "Variable", "A", "B"))
  expect_equal(nrow(out), 2 * 12 * 2) ## years x months x variables
  jul <- out[out$Year == 2002 & out$Month == 7, ]
  expect_equal(
    unlist(jul[jul$Variable == "precip", c("A", "B")]),
    climate_fixture_eco_mean(function(id) (10 * id + 7) / 10)
  )
  expect_equal(
    unlist(jul[jul$Variable == "Tmax", c("A", "B")]),
    climate_fixture_eco_mean(function(id) 10 * id + 7)
  )

  ## a later call for one year reads the cache and returns that year only
  out01 <- run(2001)
  expect_equal(log$n, 2L)
  expect_equal(out01, out[out$Year == 2001, ])
})

test_that("prep_monthly_weather_climr leaves a caller's climr cache path alone", {
  skip_if_not_installed("arrow")
  skip_if_not_installed("climr")
  skip_if_not_installed("elevatr")
  skip_if_not_installed("furrr")
  skip_if_not_installed("future")
  skip_if_not_installed("sf")

  local_climate_test_cache("test_prep_climr_opt_")
  own <- withr::local_tempdir()
  withr::local_options(climr.cache.path = own)
  future::plan("sequential")

  seen <- NULL
  fake <- fake_downscale(climate_call_log())
  local_mocked_bindings(
    get_elevation_rast = function(studyArea, z = 9, ...) climate_fixture_elev(),
    .package = "landisutils"
  )
  local_mocked_bindings(
    downscale = function(...) {
      seen <<- getOption("climr.cache.path")
      fake(...)
    },
    .package = "climr"
  )

  prep_monthly_weather_climr(
    vars = "tmin",
    years = 2001,
    studyArea = climate_fixture_study_area(),
    id = "PolyID"
  )
  expect_identical(seen, own)
})

test_that("prep_monthly_weather_climr rejects an unknown variable", {
  skip_if_not_installed("arrow")
  skip_if_not_installed("climr")
  skip_if_not_installed("elevatr")
  skip_if_not_installed("furrr")
  skip_if_not_installed("sf")

  expect_error(
    prep_monthly_weather_climr(
      vars = c("prcp", "snow"),
      years = 2001,
      studyArea = climate_fixture_study_area(),
      id = "PolyID"
    ),
    "unknown climr monthly variable(s): snow",
    fixed = TRUE
  )
})
