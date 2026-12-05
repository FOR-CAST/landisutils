## TerraClim monthly fetch and assembly, with climateR::getTerraClim() mocked (fixtures in
## helper-climate-fixtures.R). The zonal summary runs for real on the mocked raster.

## Stand-in for climateR::getTerraClim(): a list holding one 12-layer SpatRaster on the fixture
## grid, layers named as climateR names them. Layer m holds 10 x cell number + m, plus 100 for
## "tmax", so an ecoregion's mean is 10 x its mean cell number + m.
fake_terraclim <- function(log) {
  function(AOI, varname, startDate, endDate, ...) {
    climate_log_call(
      log,
      list(AOI = AOI, varname = varname, startDate = startDate, endDate = endDate, ...)
    )
    year <- substr(startDate, 1, 4)
    r <- terra::rast(climate_fixture_elev(), nlyrs = 12)
    offset <- if (varname == "tmax") 100 else 0
    terra::values(r) <- outer(10 * seq_len(terra::ncell(r)), 1:12, `+`) + offset
    names(r) <- sprintf("%s_%s-%02d-01_total", varname, year, 1:12)
    stats::setNames(list(r), varname)
  }
}

test_that("get_clim_monthly_terraclim summarises one variable-year by ecoregion", {
  skip_if_not_installed("arrow")
  skip_if_not_installed("climateR")
  skip_if_not_installed("zonal")
  skip_if_not_installed("sf")

  tmp <- withr::local_tempdir()
  log <- climate_call_log()
  local_mocked_bindings(getTerraClim = fake_terraclim(log), .package = "climateR")

  sa <- climate_fixture_study_area()
  out <- get_clim_monthly_terraclim(
    var = "ppt",
    year = 2001,
    studyArea = sa,
    id = "PolyID",
    studyArea_hash = "sa1",
    path = tmp
  )

  expect_identical(
    tidy_path(out),
    tidy_path(file.path(tmp, "TerraClim_Monthly", "sa1", "Variable=ppt", "Year=2001", "part-0.csv"))
  )
  args <- log$args[[1]]
  expect_identical(args$varname, "ppt")
  expect_identical(as.character(args$startDate), "2001-01-01")
  expect_identical(as.character(args$endDate), "2001-12-31")
  expect_identical(args$AOI, sa)

  cached <- arrow::open_dataset(file.path(tmp, "TerraClim_Monthly", "sa1"), format = "csv") |>
    dplyr::collect()
  expect_setequal(names(cached), c("EcoID", "Month", "Value", "Variable", "Year"))
  expect_equal(nrow(cached), 2 * 12) ## ecoregions x months
  expect_setequal(cached$Variable, "ppt")
  expect_setequal(cached$Year, 2001)
  mar <- cached[cached$Month == 3, ]
  expect_equal(
    mar$Value[order(mar$EcoID)],
    unname(climate_fixture_eco_mean(function(id) 10 * id + 3))
  )
})

test_that("get_clim_monthly_terraclim reuses its cached partition", {
  ## The cache check must spell the year partition as arrow writes it, after the column the
  ## dataset is grouped by (`Year=`); with `YEAR=` it never hit on a case-sensitive file system.
  skip_if_not_installed("arrow")
  skip_if_not_installed("climateR")
  skip_if_not_installed("zonal")
  skip_if_not_installed("sf")

  tmp <- withr::local_tempdir()
  log <- climate_call_log()
  local_mocked_bindings(getTerraClim = fake_terraclim(log), .package = "climateR")

  fetch <- function() {
    get_clim_monthly_terraclim("ppt", 2001, climate_fixture_study_area(), "PolyID", "sa1", tmp)
  }
  out <- fetch()
  expect_true(file.exists(out))
  expect_identical(fetch(), out)
  expect_equal(log$n, 1L)
})

## ---- assemble_climate_library_file_monthly_terraclim() ----------------------------------------

## January and February 2001 (or the given months) for ecoregions "A" and "B", written the way
## get_clim_monthly_terraclim() writes them.
write_terraclim_dataset <- function(dir, vars = c("ppt", "tmax", "aet"), months = 1:2) {
  rows <- expand.grid(
    EcoID = c("A", "B"),
    Month = months,
    Variable = vars,
    stringsAsFactors = FALSE
  )
  rows$Year <- 2001L
  rows$Value <- 10 * match(rows$EcoID, c("A", "B")) + rows$Month
  arrow::write_dataset(dplyr::group_by(rows, Variable, Year), dir, format = "csv")
  dir
}

test_that("assemble_climate_library_file_monthly_terraclim converts and renames for LANDIS-II", {
  skip_if_not_installed("arrow")

  ds <- write_terraclim_dataset(withr::local_tempdir())
  out <- assemble_climate_library_file_monthly_terraclim(ds, vars = c("ppt", "tmax"))

  expect_s3_class(out, "tbl_df")
  expect_setequal(names(out), c("Year", "Month", "Variable", "A", "B"))
  expect_equal(nrow(out), 2 * 2) ## months x variables; aet is in the store but not asked for
  expect_setequal(out$Variable, c("precip", "Tmax"))
  expect_equal(out$Month, c(1, 1, 2, 2))

  feb <- out[out$Month == 2, ]
  expect_equal(unlist(feb[feb$Variable == "precip", c("A", "B")], use.names = FALSE), c(1.2, 2.2))
  expect_equal(unlist(feb[feb$Variable == "Tmax", c("A", "B")], use.names = FALSE), c(12, 22))
})

test_that("assemble_climate_library_file_monthly_terraclim puts Year, Month and Variable first", {
  ## The Climate Library rejects a monthly climate file whose header does not begin
  ## "Year,Month,Variable"; arrow reads the partition columns Variable and Year last.
  skip_if_not_installed("arrow")

  tmp <- withr::local_tempdir()
  vars <- c("ppt", "tmax", "tmin")
  ds <- write_terraclim_dataset(file.path(tmp, "ds"), vars = vars, months = 1:12)
  out <- assemble_climate_library_file_monthly_terraclim(ds, vars = vars)
  expect_named(out, c("Year", "Month", "Variable", "A", "B"))

  csv <- writeClimateData(out, file.path(tmp, "climate.csv"))
  lines <- readLines(csv)
  expect_identical(lines[1], "Year,Month,Variable,A,B")
  expect_contains(lines, "2001,1,precip,1.1,2.1")
})

test_that("assemble_climate_library_file_monthly_terraclim errors on an empty selection", {
  skip_if_not_installed("arrow")

  ds <- write_terraclim_dataset(withr::local_tempdir(), vars = c("ppt", "swe"))
  expect_error(
    assemble_climate_library_file_monthly_terraclim(ds, vars = "tmin"),
    "no TerraClim partitions found",
    fixed = TRUE
  )
  ## swe is a TerraClim variable with no LANDIS-II Climate Library name
  expect_error(
    assemble_climate_library_file_monthly_terraclim(ds, vars = "swe"),
    "unknown mapping for climate variable swe",
    fixed = TRUE
  )
})

## ---- prep_monthly_weather(): end to end -------------------------------------------------------

test_that("prep_monthly_weather fetches each variable and year and returns ecoregion means", {
  skip_if_not_installed("arrow")
  skip_if_not_installed("climateR")
  skip_if_not_installed("furrr")
  skip_if_not_installed("future")
  skip_if_not_installed("purrr")
  skip_if_not_installed("zonal")
  skip_if_not_installed("sf")

  local_climate_test_cache("test_prep_terraclim_")
  future::plan("sequential")

  log <- climate_call_log()
  local_mocked_bindings(getTerraClim = fake_terraclim(log), .package = "climateR")

  run <- function(years) {
    prep_monthly_weather(
      vars = c("ppt", "tmax"),
      years = years,
      studyArea = climate_fixture_study_area(),
      id = "PolyID"
    )
  }
  out <- run(2001:2002)

  expect_equal(log$n, 2L * 2L) ## variables x years
  expect_setequal(
    vapply(log$args, function(a) paste(a$varname, a$startDate), character(1)),
    c("ppt 2001-01-01", "ppt 2002-01-01", "tmax 2001-01-01", "tmax 2002-01-01")
  )

  expect_s3_class(out, "tbl_df")
  expect_setequal(names(out), c("Year", "Month", "Variable", "A", "B"))
  expect_equal(nrow(out), 2 * 12 * 2) ## years x months x variables
  expect_setequal(out$Variable, c("precip", "Tmax"))

  jun <- out[out$Year == 2002 & out$Month == 6, ]
  expect_equal(
    unlist(jun[jun$Variable == "precip", c("A", "B")]),
    climate_fixture_eco_mean(function(id) (10 * id + 6) / 10) ## mm -> cm
  )
  expect_equal(
    unlist(jun[jun$Variable == "Tmax", c("A", "B")]),
    climate_fixture_eco_mean(function(id) 10 * id + 106)
  )

  ## a later call for one year returns that year only, from the cache
  out01 <- run(2001)
  expect_equal(out01, out[out$Year == 2001, ])
  expect_equal(log$n, 2L * 2L)
})
