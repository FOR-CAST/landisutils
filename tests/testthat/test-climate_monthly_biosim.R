## Monthly BioSIM fetch and assembly, with .biosim_generate_weather() and get_elevation_rast()
## mocked (fixtures in helper-climate-fixtures.R). The shared global per-cell store is tested in
## test-climate_monthly_global_cache.R.

test_that(".wind_dir_circular_mean averages directions on the circle", {
  deg_cols <- paste0("W", seq(0, 350, by = 10))
  freq <- matrix(0, nrow = 4, ncol = 36, dimnames = list(NULL, deg_cols))
  freq[1, "W90"] <- 1
  freq[2, c("W350", "W10")] <- 1 ## arithmetic mean 180, circular mean 0
  ## row 3: no wind recorded
  freq[4, "W180"] <- 2
  freq[4, "W0"] <- NA ## NA counts as zero

  expect_equal(.wind_dir_circular_mean(freq), c(90, 0, NA, 180), tolerance = 1e-9)
})

test_that(".fetch_clim_monthly_batch merges climate and wind and turns -9999 into NA", {
  skip_if_not_installed("BioSIM")

  log <- climate_call_log()
  fake <- fake_biosim_monthly(log)
  local_mocked_bindings(
    .biosim_generate_weather = function(...) {
      res <- fake(...)
      res$Climatic_Monthly$TotalPrcp[1] <- -9999
      wind <- res$ClimaticWind_Monthly
      wind$WindSpeed[wind$KeyID == 3 & wind$Month == 2] <- -9999
      res$ClimaticWind_Monthly <- wind
      res
    },
    .package = "landisutils"
  )

  loc <- climate_fixture_locations()
  out <- .fetch_clim_monthly_batch(loc, year = 2001, rcp = "RCP45", clim_model = "RCM4")

  args <- log$args[[1]]
  expect_identical(args$modelNames, c("Climatic_Monthly", "ClimaticWind_Monthly"))
  expect_identical(c(args$fromYr, args$toYr), c(2001, 2001))
  expect_identical(args$id, loc$ID)
  expect_identical(args$elevM, loc$Elevation)
  expect_identical(args$rcp, "RCP45")
  expect_identical(args$climModel, "RCM4")

  expect_true(all(c("CellID", "YEAR", "MONTH", "WndS", "WndD") %in% names(out)))
  expect_false(any(c("KeyID", "Year", "Month") %in% names(out)))
  expect_equal(nrow(out), 4L) ## 2 cells x 2 months

  ## sentinels become NA (a -9999 precipitation would otherwise fail the range check)
  expect_equal(sum(is.na(out$TotalPrcp)), 1L)
  expect_equal(sum(is.na(out$WndS)), 1L)
  expect_true(is.na(out$WndS[out$CellID == 3 & out$MONTH == 2]))

  ## wind from 90 degrees in January; from 350 and 10 equally in February
  expect_equal(out$WndD[out$MONTH == 1], c(90, 90), tolerance = 1e-9)
  expect_equal(out$WndD[out$MONTH == 2], c(0, 0), tolerance = 1e-9)
  expect_equal(out$WndS[out$CellID == 3 & out$MONTH == 1], 3.6 * 3)
})

test_that(".fetch_clim_monthly_batch rejects relative humidity above 100", {
  skip_if_not_installed("BioSIM")

  fake <- fake_biosim_monthly(climate_call_log())
  local_mocked_bindings(
    .biosim_generate_weather = function(...) {
      res <- fake(...)
      res$Climatic_Monthly$MeanRelH[1] <- 120
      res
    },
    .package = "landisutils"
  )

  expect_error(
    .fetch_clim_monthly_batch(climate_fixture_locations(), 2001, "RCP45", "RCM4"),
    "MeanRelH <= 100",
    fixed = TRUE
  )
})

test_that("get_clim_monthly writes one partition per year and batch, then reuses it", {
  skip_if_not_installed("BioSIM")
  skip_if_not_installed("arrow")

  tmp <- withr::local_tempdir()
  log <- climate_call_log()
  local_mocked_bindings(
    .biosim_generate_weather = fake_biosim_monthly(log),
    .package = "landisutils"
  )

  loc <- climate_fixture_locations(batch_id = 1)
  fetch <- function() {
    get_clim_monthly(
      list(loc),
      year = 2001,
      studyArea_hash = "sa1",
      path = tmp,
      rcp = "CONSTANT_CLIMATE",
      clim_model = "GCM4"
    )
  }
  out <- fetch()

  expect_identical(
    tidy_path(out),
    tidy_path(file.path(
      tmp,
      "Climatic_Monthly",
      "sa1",
      "CONSTANT_CLIMATE_GCM4",
      "YEAR=2001",
      "BatchID=1",
      "part-0.csv"
    ))
  )
  expect_true(file.exists(out))
  expect_identical(log$args[[1]]$rcp, "CONSTANT_CLIMATE")

  csv <- utils::read.csv(out)
  expect_true(all(c("ID", "CellID", "MONTH", "EcoID", "WndS", "WndD") %in% names(csv)))
  expect_setequal(csv$ID, c("2001_1", "2001_2"))
  expect_equal(csv$EcoID[csv$CellID == 1], c("A", "A"))
  expect_equal(csv$EcoID[csv$CellID == 3], c("B", "B"))

  ## a second call finds the partition and does not fetch again
  md5 <- unname(tools::md5sum(out))
  expect_identical(fetch(), out)
  expect_equal(log$n, 1L)
  expect_identical(unname(tools::md5sum(out)), md5)

  mixed <- loc
  mixed$BatchID <- c(0, 1)
  expect_error(
    get_clim_monthly(list(mixed), 2001, "sa1", path = tmp),
    "length(batch_id) == 1L",
    fixed = TRUE
  )
})

## ---- assemble_climate_library_file_monthly() --------------------------------------------------

## One month, cells 1-2 in "A" and 3-4 in "B", written the way get_clim_monthly() writes them.
monthly_dataset_rows <- function() {
  data.frame(
    YEAR = 2001L,
    BatchID = 0L,
    MONTH = 1L,
    CellID = 1:4,
    EcoID = c("A", "A", "B", "B"),
    TotalPrcp = c(10, 30, NA, 40), ## mm
    MeanTmin = c(-1, -3, -5, -7),
    MeanTmax = 10,
    MeanTair = 5,
    MeanRelH = 50,
    TotalRadiation = 200,
    WndS = c(36, 72, 18, 18), ## km/h
    WndD = 90
  )
}

test_that("assemble_climate_library_file_monthly converts units and pivots by ecoregion", {
  skip_if_not_installed("arrow")

  ds <- withr::local_tempdir()
  arrow::write_dataset(dplyr::group_by(monthly_dataset_rows(), YEAR, BatchID), ds, format = "csv")

  out <- assemble_climate_library_file_monthly(ds, vars = c("TotalPrcp", "MeanTmin", "WndS"))

  expect_s3_class(out, "tbl_df")
  expect_named(out, c("Year", "Month", "Variable", "A", "B"))
  expect_equal(nrow(out), 3L)
  row <- function(v) unlist(out[out$Variable == v, c("A", "B")], use.names = FALSE)
  expect_equal(row("precip"), c(2, 4)) ## mm -> cm, NA left out of the mean
  expect_equal(row("windSpeed"), c(15, 5)) ## km/h -> m/s
  expect_equal(row("Tmin"), c(-2, -6))

  all8 <- assemble_climate_library_file_monthly(
    ds,
    vars = c(
      "TotalPrcp",
      "MeanTmin",
      "MeanTmax",
      "MeanTair",
      "MeanRelH",
      "TotalRadiation",
      "WndS",
      "WndD"
    )
  )
  expect_setequal(
    all8$Variable,
    c("precip", "Tmin", "Tmax", "temp", "RH", "SWR", "windSpeed", "windDirection")
  )
})

test_that("assemble_climate_library_file_monthly joins ecoregions and filters cells for a shared store", {
  skip_if_not_installed("arrow")

  ## the global store is climate-only: no EcoID, no BatchID
  rows <- monthly_dataset_rows()
  rows$EcoID <- NULL
  rows$BatchID <- NULL
  ds <- withr::local_tempdir()
  arrow::write_dataset(dplyr::group_by(rows, YEAR), ds, format = "csv")

  ## this study area holds cells 2 and 4 only, in ecoregions "X" and "Y"
  out <- assemble_climate_library_file_monthly(
    ds,
    vars = "MeanTmin",
    cell_eco = data.frame(CellID = c(2L, 4L), EcoID = c("X", "Y")),
    cell_ids = c(2L, 4L)
  )

  expect_named(out, c("Year", "Month", "Variable", "X", "Y"))
  expect_equal(unlist(out[, c("X", "Y")], use.names = FALSE), c(-3, -7))
})

test_that("assemble_climate_library_file_monthly rejects unknown variables and missing columns", {
  skip_if_not_installed("arrow")

  rows <- monthly_dataset_rows()
  rows$TotalRadiation <- NULL
  ds <- withr::local_tempdir()
  arrow::write_dataset(dplyr::group_by(rows, YEAR, BatchID), ds, format = "csv")

  expect_error(
    assemble_climate_library_file_monthly(ds, vars = c("TotalPrcp", "Snow")),
    "unknown BioSIM variable(s): Snow",
    fixed = TRUE
  )
  expect_error(
    assemble_climate_library_file_monthly(ds, vars = "TotalRadiation"),
    "missing expected column(s): TotalRadiation",
    fixed = TRUE
  )
})

## ---- prep_monthly_weather_biosim(): per-study-area path, end to end ---------------------------

test_that("prep_monthly_weather_biosim fetches each batch and year once and returns ecoregion means", {
  skip_if_not_installed("BioSIM")
  skip_if_not_installed("arrow")
  skip_if_not_installed("elevatr")
  skip_if_not_installed("purrr")
  skip_if_not_installed("sf")

  local_climate_test_cache("test_prep_monthly_biosim_")

  elev_log <- climate_call_log()
  log <- climate_call_log()
  local_mocked_bindings(
    get_elevation_rast = function(studyArea, z = 9, ...) {
      climate_log_call(elev_log, list(z = z))
      climate_fixture_elev()
    },
    .biosim_generate_weather = fake_biosim_monthly(log),
    .package = "landisutils"
  )

  run <- function(years) {
    prep_monthly_weather_biosim(
      vars = c("prcp", "ws", "wnddir"),
      years = years,
      studyArea = climate_fixture_study_area(),
      id = "PolyID",
      batch_size = 4,
      z = 7
    )
  }
  out <- run(2001:2002)

  expect_equal(elev_log$args[[1]]$z, 7)
  expect_equal(log$n, 3L * 2L) ## 3 batches x 2 years
  expect_equal(as.vector(table(unlist(lapply(log$args, `[[`, "id")))), rep(2L, 8))

  expect_s3_class(out, "tbl_df")
  expect_named(out, c("Year", "Month", "Variable", "A", "B"))
  expect_equal(nrow(out), 2 * 2 * 3) ## years x months x variables
  expect_setequal(out$Variable, c("precip", "windSpeed", "windDirection"))

  ## fake TotalPrcp is 10 x cell id + month, in mm; LANDIS-II wants cm
  feb <- out[out$Year == 2002 & out$Month == 2 & out$Variable == "precip", ]
  expect_equal(
    unlist(feb[, c("A", "B")]),
    climate_fixture_eco_mean(function(id) (10 * id + 2) / 10)
  )
  ## fake WindSpeed is 3.6 x cell id, in km/h
  ws <- out[out$Year == 2001 & out$Month == 1 & out$Variable == "windSpeed", ]
  expect_equal(unlist(ws[, c("A", "B")]), climate_fixture_eco_mean(identity))
  wd <- out[out$Month == 1 & out$Variable == "windDirection", ]
  expect_equal(unlist(wd[, c("A", "B")], use.names = FALSE), rep(90, 4), tolerance = 1e-9)

  ## a later call for one year reads the cache and returns that year only
  out01 <- run(2001)
  expect_equal(log$n, 6L)
  expect_equal(out01, out[out$Year == 2001, ])
})

test_that("prep_monthly_weather_biosim with a reference grid skips a year whose cells are cached", {
  skip_if_not_installed("BioSIM")
  skip_if_not_installed("arrow")
  skip_if_not_installed("purrr")
  skip_if_not_installed("sf")

  local_climate_test_cache("test_prep_monthly_refgrid_")
  log <- climate_call_log()
  local_mocked_bindings(
    .biosim_generate_weather = fake_biosim_monthly(log),
    .package = "landisutils"
  )

  run <- function() {
    prep_monthly_weather_biosim(
      vars = c("prcp", "tmin"),
      years = 2001,
      studyArea = climate_fixture_study_area(),
      id = "PolyID",
      ref_grid = climate_fixture_elev()
    )
  }
  out <- run()
  expect_equal(log$n, 1L)
  ## the grid's cell numbers are the global ids, its values the elevations sent to BioSIM
  expect_setequal(log$args[[1]]$id, 1:8)
  expect_equal(log$args[[1]]$elevM, 100 * log$args[[1]]$id)

  expect_identical(run(), out)
  expect_equal(log$n, 1L)

  jan <- out[out$Month == 1 & out$Variable == "Tmin", ]
  expect_equal(unlist(jan[, c("A", "B")]), climate_fixture_eco_mean(function(id) -id))
})

test_that("prep_monthly_weather_biosim rejects an unknown variable", {
  skip_if_not_installed("BioSIM")
  skip_if_not_installed("arrow")
  skip_if_not_installed("elevatr")
  skip_if_not_installed("sf")

  expect_error(
    prep_monthly_weather_biosim(
      vars = c("prcp", "snow"),
      years = 2001,
      studyArea = climate_fixture_study_area(),
      id = "PolyID"
    ),
    "unknown monthly climate variable(s): snow",
    fixed = TRUE
  )
})
