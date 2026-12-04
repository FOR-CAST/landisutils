## NOTE: the reference values below were captured from a live BioSIM FWI_Daily call
## (RNCan/BioSimClient_R @ 7d8c28d, 2026-08-11) for a single cell at
## lat 56.34408, lon -129.1691, elev 1284.474 m, year 1991. `returned` is what BioSIM
## reported; `expected` is the FWI System's own ISI equation evaluated on the FFMC and
## WS in the same record. They differ only in the sign of the exponent.

test_that("repair_fwi_exponent recovers BioSIM's sign-dropped exponents", {
  ffmc <- c(17.16240, 5.85462, 1.79614)
  ws <- c(8.96132, 8.76132, 13.86130)
  returned <- c(649936, 18141300, 149181000)

  ## the FWI System's ISI equation, evaluated independently of cffdrs
  m <- 147.2 * (101 - ffmc) / (59.5 + ffmc)
  expected <- 0.208 * exp(0.05039 * ws) * 91.9 * exp(-0.1386 * m) * (1 + m^5.31 / 4.93e7)

  expect_equal(repair_fwi_exponent(returned), expected, tolerance = 1e-5)
})

test_that("repair_fwi_exponent leaves valid values untouched", {
  ## spans the full legitimate range of every FWI System code and index
  valid <- c(0, 1e-4, 0.5, 19.84, 95.08, 101, 144.8, 772, 1932.9, 9999.9)
  expect_identical(repair_fwi_exponent(valid), valid)

  ## NA propagates rather than erroring or being repaired
  expect_identical(repair_fwi_exponent(c(1, NA, 3)), c(1, NA, 3))
  expect_identical(repair_fwi_exponent(NA_real_), NA_real_)
  expect_identical(repair_fwi_exponent(numeric(0)), numeric(0))
})

test_that("repair_fwi_exponent lands every repaired value below the artifact threshold", {
  ## The artifact only arises for values BioSIM formats in scientific notation, i.e.
  ## below 1e-4, so a correct repair can never produce a value at or above that. This
  ## makes the repair idempotent: a second application changes nothing.
  artifacts <- c(1e5, 6.49936e5, 1.8141e7, 9.99992e9)
  repaired <- repair_fwi_exponent(artifacts)

  expect_true(all(repaired < 1e-4))
  expect_identical(repair_fwi_exponent(repaired), repaired)
})

test_that("repair_fwi_exponent rejects non-numeric input", {
  expect_error(repair_fwi_exponent("649936"))
})

test_that("repair_fwi_daily repairs the codes and re-derives the indices", {
  ## row 1-2: real corrupt ISI/FWI records from a live fetch (FFMC/DMC/DC clean)
  ## row 3:   clean record
  ## row 4:   real corrupt DMC (true 9.14847e-05), which must not reach buildup_index()
  x <- data.frame(
    FFMC = c(17.16240, 1.79614, 60, 17.16240),
    DMC = c(1.14745, 0, 40, 914847),
    DC = c(96.4630, 91.8443, 300, 200),
    ISI = c(649936, 149181000, 3, 5),
    BUI = c(2.2286250, 0, 30, 25),
    FWI = c(3026.811, 21822.165, 8, 9),
    WS = c(8.96132, 13.86130, 12, 9)
  )
  out <- repair_fwi_daily(x)

  expect_equal(out$DMC[[4]], 9.14847e-05, tolerance = 1e-8)
  expect_true(all(out$ISI < 100))
  expect_true(all(out$FWI < 200))
  ## the clean record keeps BioSIM's own BUI, which recomputing reproduces
  expect_equal(out$BUI[[3]], 60, tolerance = 1e-6)
  ## unrelated columns are carried through untouched
  expect_identical(out$WS, x$WS)
})

test_that("repair_fwi_daily validates and reports out-of-range values", {
  x <- data.frame(FFMC = 60, DMC = 40, DC = 300, WS = 12)
  expect_silent(repair_fwi_daily(x))

  ## too large to be valid, too small to be the exponent artifact
  bad <- data.frame(FFMC = 500, DMC = 40, DC = 300, WS = 12)
  expect_error(repair_fwi_daily(bad), "outside physical bounds")
  expect_no_error(repair_fwi_daily(bad, validate = FALSE))
})

test_that("repair_fwi_daily requires the columns it repairs from", {
  expect_error(repair_fwi_daily(data.frame(FFMC = 60)), "needs column")
})

## ---- get_elevation_rast(): elevatr::get_elev_raster() mocked ----------------------------------

test_that("get_elevation_rast fetches in lon/lat and returns elevatr's raster as a SpatRaster", {
  skip_if_not_installed("elevatr")
  skip_if_not_installed("sf")

  tmp <- withr::local_tempdir()
  elev <- climate_fixture_elev()
  log <- climate_call_log()
  ## elevatr returns a raster::RasterLayer, which get_elevation_rast() passes to terra::rast();
  ## a GeoTIFF path reads the same way and needs no raster package
  elev_file <- file.path(tmp, "elev.tif")
  terra::writeRaster(elev, elev_file)
  local_mocked_bindings(
    get_elev_raster = function(locations, ...) {
      climate_log_call(log, c(list(locations = locations), list(...)))
      elev_file
    },
    .package = "elevatr"
  )

  sa <- sf::st_transform(climate_fixture_study_area(), 3005)
  tiles <- file.path(tmp, "tiles")
  out <- get_elevation_rast(sa, z = 5, tmp_dir = tiles)

  expect_s4_class(out, "SpatRaster")
  expect_equal(terra::values(out, mat = FALSE), terra::values(elev, mat = FALSE))

  expect_equal(log$n, 1L)
  args <- log$args[[1]]
  expect_s3_class(args$locations, "sf")
  expect_equal(sf::st_crs(args$locations)$epsg, 4326L)
  expect_identical(args$src, "aws")
  expect_identical(args$z, 5)
  expect_identical(args$tmp_dir, tiles)
  expect_false(args$verbose)
  expect_true(dir.exists(tiles))
})

test_that("get_elevation_rast takes a SpatVector and keeps tiles in the package cache", {
  skip_if_not_installed("elevatr")
  skip_if_not_installed("sf")

  cache <- withr::local_tempdir()
  withr::local_options(landisutils.cache.path = cache)
  log <- climate_call_log()
  elev_file <- file.path(withr::local_tempdir(), "elev.tif")
  terra::writeRaster(climate_fixture_elev(), elev_file)
  local_mocked_bindings(
    get_elev_raster = function(locations, ...) {
      climate_log_call(log, c(list(locations = locations), list(...)))
      elev_file
    },
    .package = "elevatr"
  )

  get_elevation_rast(terra::vect(climate_fixture_study_area()))

  args <- log$args[[1]]
  expect_s3_class(args$locations, "sf")
  expect_identical(args$z, 9)
  expect_identical(args$tmp_dir, file.path(cache, "elevatr_tiles"))
  expect_true(dir.exists(file.path(cache, "elevatr_tiles")))
})

## ---- get_clim_daily(): .biosim_generate_weather() mocked --------------------------------------

test_that("get_clim_daily writes one partition per year and batch, then reuses it", {
  skip_if_not_installed("BioSIM")
  skip_if_not_installed("arrow")

  tmp <- withr::local_tempdir()
  log <- climate_call_log()
  local_mocked_bindings(.biosim_generate_weather = fake_biosim_daily(log), .package = "landisutils")

  loc <- climate_fixture_locations(batch_id = 2)
  fetch <- function(rcp = "RCP45") {
    get_clim_daily(
      list(loc),
      year = 2001,
      studyArea_hash = "sa1",
      path = tmp,
      rcp = rcp,
      clim_model = "GCM4"
    )
  }
  out <- fetch()

  expect_identical(
    tidy_path(out),
    tidy_path(file.path(
      tmp,
      "ClimaticEx_Daily",
      "sa1",
      "RCP45_GCM4",
      "YEAR=2001",
      "BatchID=2",
      "part-0.csv"
    ))
  )
  expect_true(file.exists(out))

  expect_equal(log$n, 1L)
  args <- log$args[[1]]
  expect_identical(args$modelNames, "ClimaticEx_Daily")
  expect_identical(c(args$fromYr, args$toYr), c(2001, 2001))
  expect_identical(args$id, loc$ID)
  expect_identical(args$latDeg, loc$Latitude)
  expect_identical(args$longDeg, loc$Longitude)
  expect_identical(args$elevM, loc$Elevation)
  expect_identical(args$rcp, "RCP45")
  expect_identical(args$climModel, "GCM4")
  expect_null(args$additionalParms)

  ## BioSIM's columns are renamed, dates derived, and the ecoregion joined by cell
  csv <- utils::read.csv(out)
  expect_false(any(c("KeyID", "Year", "Month", "Day") %in% names(csv)))
  expect_true(all(c("CellID", "DATE", "ID", "MONTH", "DAY", "JULIAN_DAY", "EcoID") %in% names(csv)))
  feb <- csv[csv$MONTH == 2, ]
  expect_equal(unique(feb$DATE), "2001-02-01")
  expect_equal(unique(feb$JULIAN_DAY), 32)
  expect_equal(unique(feb$ID), "2001_32")
  expect_equal(csv$EcoID[csv$CellID == 3], c("B", "B"))
  expect_equal(csv$Prcp[csv$CellID == 3 & csv$MONTH == 1], 4)

  ## a second call finds the partition and does not fetch again
  md5 <- unname(tools::md5sum(out))
  expect_identical(fetch(), out)
  expect_equal(log$n, 1L)
  expect_identical(unname(tools::md5sum(out)), md5)

  ## another scenario is cached separately
  out85 <- fetch(rcp = "RCP85")
  expect_equal(log$n, 2L)
  expect_match(out85, file.path("RCP85_GCM4", "YEAR=2001"), fixed = TRUE)
  expect_true(file.exists(out85))
})

test_that("get_clim_daily turns BioSIM's -9999 into NA before the range checks", {
  skip_if_not_installed("BioSIM")
  skip_if_not_installed("arrow")

  tmp <- withr::local_tempdir()
  fake <- fake_biosim_daily(climate_call_log())
  local_mocked_bindings(
    .biosim_generate_weather = function(...) {
      res <- fake(...)
      d <- res$ClimaticEx_Daily
      ## a negative precipitation would fail the range check if the sentinel survived
      d$Prcp[d$KeyID == 1 & d$Month == 1] <- -9999
      d$Tmin[d$KeyID == 3 & d$Month == 2] <- -9999
      res$ClimaticEx_Daily <- d
      res
    },
    .package = "landisutils"
  )

  out <- get_clim_daily(list(climate_fixture_locations()), 2001, "sa1", path = tmp)
  csv <- utils::read.csv(out)

  expect_true(is.na(csv$Prcp[csv$CellID == 1 & csv$MONTH == 1]))
  expect_true(is.na(csv$Tmin[csv$CellID == 3 & csv$MONTH == 2]))
  expect_equal(sum(is.na(csv$Prcp)) + sum(is.na(csv$Tmin)), 2L)
})

test_that("get_clim_daily rejects out-of-range weather and mixed batches", {
  skip_if_not_installed("BioSIM")
  skip_if_not_installed("arrow")

  tmp <- withr::local_tempdir()
  fake <- fake_biosim_daily(climate_call_log())
  local_mocked_bindings(
    .biosim_generate_weather = function(...) {
      res <- fake(...)
      res$ClimaticEx_Daily$RelH[1] <- 150
      res
    },
    .package = "landisutils"
  )

  expect_error(
    get_clim_daily(list(climate_fixture_locations()), 2001, "sa1", path = tmp),
    "RelH <= 100",
    fixed = TRUE
  )
  expect_length(list.files(tmp, pattern = "\\.csv$", recursive = TRUE), 0L)

  mixed <- climate_fixture_locations()
  mixed$BatchID <- c(0, 1)
  expect_error(
    get_clim_daily(list(mixed), 2001, "sa1", path = tmp),
    "length(batch_id) == 1L",
    fixed = TRUE
  )
})

## ---- get_fwi_daily(): .biosim_generate_weather() mocked ---------------------------------------

## Two July days per cell. ISI carries BioSIM's exponent artifact everywhere; cell 1's second-day
## DMC carries it too (true value 9.14847e-05); cell 3's second day was not modelled.
fake_biosim_fwi <- function(log, rh = 40) {
  function(...) {
    args <- list(...)
    climate_log_call(log, args)
    d <- expand.grid(KeyID = args$id, Day = c(1L, 2L))
    d$Year <- args$fromYr
    d$Month <- 7L
    d$Tair <- 20
    d$RH <- rh
    d$WS <- 10
    d$WD <- 200
    d$Prcp <- 0
    d$FFMC <- 85
    d$DMC <- 20
    d$DC <- 200
    d$ISI <- 649936
    d$BUI <- 30
    d$FWI <- 12
    d$DSR <- 1
    d$DMC[d$KeyID == 1 & d$Day == 2] <- 914847
    d$FWI[d$KeyID == 3 & d$Day == 2] <- -9999
    list(FWI_Daily = d)
  }
}

test_that("get_fwi_daily repairs, re-derives and caches one partition per year and batch", {
  skip_if_not_installed("BioSIM")
  skip_if_not_installed("arrow")
  skip_if_not_installed("cffdrs")

  tmp <- withr::local_tempdir()
  log <- climate_call_log()
  local_mocked_bindings(.biosim_generate_weather = fake_biosim_fwi(log), .package = "landisutils")

  loc <- climate_fixture_locations()
  params <- list(FFMC = 85)
  out <- get_fwi_daily(list(loc), year = 2001, studyArea_hash = "sa1", params = params, path = tmp)

  expect_identical(
    tidy_path(out),
    tidy_path(file.path(tmp, "FWI_Daily", "sa1", "YEAR=2001", "BatchID=0", "part-0.csv"))
  )
  args <- log$args[[1]]
  expect_identical(args$modelNames, "FWI_Daily")
  expect_identical(args$id, loc$ID)
  expect_identical(args$additionalParms, list(FWI_Daily = params))

  csv <- utils::read.csv(out)
  ## the unmodelled record is dropped, DSR is dropped, columns renamed
  expect_equal(nrow(csv), 3L)
  expect_false("DSR" %in% names(csv))
  expect_false(any(c("KeyID", "Year", "Month", "Day") %in% names(csv)))
  expect_equal(unique(csv$JULIAN_DAY[csv$DAY == 1]), 182)
  expect_equal(sort(unique(csv$EcoID)), c("A", "B"))

  ## DMC repaired in place; ISI re-derived from FFMC and WS by the FWI System equation (cffdrs's
  ## implementation agrees with it to 0.1 %)
  expect_equal(csv$DMC[csv$CellID == 1 & csv$DAY == 2], 9.14847e-05, tolerance = 1e-8)
  m <- 147.2 * (101 - 85) / (59.5 + 85)
  isi <- 0.208 * exp(0.05039 * 10) * 91.9 * exp(-0.1386 * m) * (1 + m^5.31 / 4.93e7)
  expect_equal(csv$ISI, rep(isi, 3), tolerance = 0.01)
  expect_true(all(csv$FWI < 200))

  ## cached: no second fetch
  expect_identical(get_fwi_daily(list(loc), 2001, "sa1", params = params, path = tmp), out)
  expect_equal(log$n, 1L)
})

test_that("get_fwi_daily rejects relative humidity above 100", {
  skip_if_not_installed("BioSIM")
  skip_if_not_installed("arrow")
  skip_if_not_installed("cffdrs")

  tmp <- withr::local_tempdir()
  local_mocked_bindings(
    .biosim_generate_weather = fake_biosim_fwi(climate_call_log(), rh = 120),
    .package = "landisutils"
  )

  expect_error(
    get_fwi_daily(list(climate_fixture_locations()), 2001, "sa1", path = tmp),
    "RH <= 100",
    fixed = TRUE
  )
})

## ---- prep_daily_weather(): end to end with both external calls mocked -------------------------

test_that("prep_daily_weather fetches each batch and year once and returns ecoregion means", {
  skip_if_not_installed("BioSIM")
  skip_if_not_installed("arrow")
  skip_if_not_installed("elevatr")
  skip_if_not_installed("furrr")
  skip_if_not_installed("future")
  skip_if_not_installed("purrr")
  skip_if_not_installed("sf")

  local_climate_test_cache("test_prep_daily_")
  future::plan("sequential")

  elev_log <- climate_call_log()
  log <- climate_call_log()
  local_mocked_bindings(
    get_elevation_rast = function(studyArea, z = 9, ...) {
      climate_log_call(elev_log, list(z = z))
      climate_fixture_elev()
    },
    .biosim_generate_weather = fake_biosim_daily(log),
    .package = "landisutils"
  )

  run <- function(years) {
    prep_daily_weather(
      vars = c("prcp", "ws"),
      years = years,
      studyArea = climate_fixture_study_area(),
      id = "PolyID",
      batch_size = 4,
      z = 6,
      rcp = "RCP85",
      clim_model = "Hadley"
    )
  }
  out <- run(2001:2002)

  expect_equal(elev_log$args[[1]]$z, 6)
  ## 8 cells in batches of up to 4 make 3 batches; 3 batches x 2 years = 6 fetches
  expect_equal(log$n, 6L)
  fetched <- unlist(lapply(log$args, `[[`, "id"))
  expect_equal(as.vector(table(fetched)), rep(2L, 8))
  expect_true(all(vapply(log$args, function(a) a$climModel == "Hadley", logical(1))))

  expect_s3_class(out, "tbl_df")
  expect_named(out, c("Year", "Month", "Day", "Variable", "A", "B"))
  expect_equal(nrow(out), 2 * 2 * 2) ## years x days x variables
  expect_setequal(out$Variable, c("precip", "windSpeed"))

  ## fake Prcp is cell id + month in mm; LANDIS-II wants cm
  feb <- out[out$Year == 2002 & out$Month == 2 & out$Variable == "precip", ]
  expect_equal(unlist(feb[, c("A", "B")]), (climate_fixture_eco_mean(identity) + 2) / 10)
  ## fake WndS is 3.6 x cell id in km/h; LANDIS-II wants m/s
  ws <- out[out$Year == 2001 & out$Month == 1 & out$Variable == "windSpeed", ]
  expect_equal(unlist(ws[, c("A", "B")]), climate_fixture_eco_mean(identity))

  ## a later call for one year reads the cache and returns that year only
  out01 <- run(2001)
  expect_equal(log$n, 6L)
  expect_equal(out01, out[out$Year == 2001, ])
})

test_that("prep_daily_weather rejects an unknown variable", {
  skip_if_not_installed("BioSIM")
  skip_if_not_installed("arrow")
  skip_if_not_installed("elevatr")
  skip_if_not_installed("furrr")
  skip_if_not_installed("sf")

  expect_error(
    prep_daily_weather(
      vars = c("prcp", "snow"),
      years = 2001,
      studyArea = climate_fixture_study_area(),
      id = "PolyID"
    ),
    "unknown daily climate variable(s): snow",
    fixed = TRUE
  )
})

## ---- assemble_climate_library_file() and the Social-Climate-Fire wrapper ----------------------

## Two days, two cells per ecoregion, written the way get_clim_daily() writes them.
write_daily_dataset <- function(dir, drop = character()) {
  d <- data.frame(
    YEAR = 2001L,
    BatchID = 0L,
    MONTH = 1L,
    DAY = rep(c(1L, 2L), each = 4),
    EcoID = rep(c("A", "A", "B", "B"), 2),
    Prcp = c(10, 30, NA, 40, 0, 2, 4, 6), ## mm
    Tmin = c(-1, -3, -5, -7, 1, 3, 5, 7),
    Tmax = 10,
    Tair = 5,
    RelH = 50,
    WndS = c(36, 72, 18, 18, 0, 0, 0, 0), ## km/h
    WndD = 90,
    SRad = 200
  )
  d <- d[, setdiff(names(d), drop)]
  arrow::write_dataset(dplyr::group_by(d, YEAR, BatchID), dir, format = "csv")
  dir
}

biosim_daily_vars <- c("Prcp", "Tmin", "Tmax", "Tair", "RelH", "WndS", "WndD", "SRad")

test_that("assemble_climate_library_file converts units and pivots by ecoregion", {
  skip_if_not_installed("arrow")

  ds <- write_daily_dataset(withr::local_tempdir())
  out <- assemble_climate_library_file(ds, vars = c("Prcp", "Tmin", "WndS"))

  expect_s3_class(out, "tbl_df")
  expect_named(out, c("Year", "Month", "Day", "Variable", "A", "B"))
  expect_equal(nrow(out), 2 * 3) ## days x variables
  expect_equal(out$Day, rep(c(1, 2), each = 3))

  day1 <- out[out$Day == 1, ]
  row <- function(v) unlist(day1[day1$Variable == v, c("A", "B")], use.names = FALSE)
  expect_equal(row("precip"), c(2, 4)) ## mm -> cm; the NA cell is left out of B's mean
  expect_equal(row("windSpeed"), c(15, 5)) ## km/h -> m/s
  expect_equal(row("Tmin"), c(-2, -6)) ## unconverted

  all8 <- assemble_climate_library_file(ds, vars = biosim_daily_vars)
  expect_setequal(
    all8$Variable,
    c("precip", "Tmin", "Tmax", "temp", "RH", "windSpeed", "windDirection", "SWR")
  )
})

test_that("assemble_climate_library_file_scf renames variables and changes nothing else", {
  skip_if_not_installed("arrow")

  ds <- write_daily_dataset(withr::local_tempdir())
  landis <- assemble_climate_library_file(ds, vars = biosim_daily_vars)
  scf <- assemble_climate_library_file_scf(ds, vars = biosim_daily_vars)

  expect_setequal(
    scf$Variable,
    c("precip", "mintemp", "maxtemp", "temp", "rh", "windspeed", "winddirection", "swr")
  )
  expect_equal(scf$Variable[landis$Variable == "Tmin"], c("mintemp", "mintemp"))
  expect_equal(
    scf[, c("Year", "Month", "Day", "A", "B")],
    landis[, c("Year", "Month", "Day", "A", "B")]
  )
})

test_that("assemble_climate_library_file rejects unknown variables and missing columns", {
  skip_if_not_installed("arrow")

  ds <- write_daily_dataset(withr::local_tempdir(), drop = "SRad")

  expect_error(
    assemble_climate_library_file(ds, vars = c("Prcp", "Snow")),
    "unknown BioSIM variable(s): Snow",
    fixed = TRUE
  )
  expect_error(
    assemble_climate_library_file(ds, vars = c("Prcp", "SRad")),
    "missing expected column(s): SRad",
    fixed = TRUE
  )
  expect_error(
    assemble_climate_library_file(ds, vars = "Prcp", id_col = "Zone"),
    "missing expected column(s): Zone",
    fixed = TRUE
  )
})

## ---- .biosim_generate_weather(): stagger and timeout branches ---------------------------------
## (the plain retry and give-up paths are tested in test-climate_data.R)

test_that(".biosim_generate_weather staggers the first request", {
  skip_if_not_installed("BioSIM")

  withr::local_options(
    landisutils.biosim.request_delay = c(0.3, 0.3),
    landisutils.biosim.max_attempts = 1L,
    landisutils.biosim.timeout = Inf
  )
  local_mocked_bindings(generateWeather = function(...) list(ok = TRUE), .package = "BioSIM")

  elapsed <- system.time(res <- .biosim_generate_weather(modelNames = "X"))[["elapsed"]]
  expect_equal(res, list(ok = TRUE))
  ## The 0.3 s stagger has measured as just under 0.29 s on Windows, whose timer is coarser than
  ## the 10 ms margin this once allowed. 0.25 s still separates a stagger from none (~0 s).
  expect_gte(elapsed, 0.25)
})

test_that(".biosim_generate_weather with a timeout retries a failed child and reports its error", {
  withr::local_options(
    landisutils.biosim.request_delay = c(0, 0),
    landisutils.biosim.backoff_base = 0.001,
    landisutils.biosim.max_attempts = 2L,
    landisutils.biosim.timeout = 30
  )
  children <- 0L
  local_mocked_bindings(
    r = function(...) {
      children <<- children + 1L
      stop("socket closed")
    },
    .package = "callr"
  )

  expect_error(
    suppressMessages(.biosim_generate_weather(modelNames = "X")),
    "failed after 2 attempts: socket closed",
    fixed = TRUE
  )
  ## one fresh child per attempt
  expect_equal(children, 2L)
})
