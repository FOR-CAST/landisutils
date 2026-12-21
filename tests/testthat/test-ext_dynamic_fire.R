## A 12 x 12 DEM on 100 m cells that rises 10 m per cell to the east: a uniform slope of
## atan(0.1) = 5.71 degrees, facing west, so its uphill azimuth is due east (90 degrees).
.east_rising_dem <- function() {
  r <- terra::rast(
    nrows = 12L,
    ncols = 12L,
    xmin = 0,
    xmax = 1200,
    ymin = 0,
    ymax = 1200,
    crs = "EPSG:3005"
  )
  terra::values(r) <- rep(seq(0, 110, by = 10), times = 12L)
  r
}

## elevatr::get_elev_raster() returns a raster::RasterLayer, which prepTopographyFile() passes
## to terra::rast(). The mock cannot return the SpatRaster itself: terra::rast() on a SpatRaster
## returns an empty template, and every output cell would be 0. It returns the DEM as a GeoTIFF
## path instead, which terra::rast() reads with its values, as it does a RasterLayer.
.mock_elevatr <- function(dem, env = parent.frame()) {
  seen <- new.env()
  dem_file <- file.path(withr::local_tempdir(.local_envir = env), "dem.tif")
  terra::writeRaster(dem, dem_file)
  testthat::local_mocked_bindings(
    get_elev_raster = function(locations, z, ...) {
      seen$class <- class(locations)
      seen$z <- z
      dem_file
    },
    .package = "elevatr",
    .env = env
  )
  seen
}

test_that("prepTopographyFile writes slope as signed 16-bit degrees with flat edges", {
  skip_if_not_installed("elevatr")
  dem <- .east_rising_dem()
  seen <- .mock_elevatr(dem)
  tmp <- withr::local_tempdir("test_DynamicFire_topo_")

  f <- prepGroundSlopeFile(aoi = dem, path = tmp)

  testthat::expect_equal(f, file.path(tmp, "ground_slope.tif"))
  testthat::expect_equal(seen$z, 10)
  out <- terra::rast(f)
  testthat::expect_equal(terra::datatype(out), "INT2S")
  testthat::expect_true(terra::compareGeom(out, dem, stopOnError = FALSE))
  m <- terra::as.matrix(out, wide = TRUE)
  ## terrain() leaves the outer ring NaN; it must be written as 0, not the INT2S NoData value
  testthat::expect_false(anyNA(m))
  testthat::expect_true(all(c(m[1, ], m[12, ], m[, 1], m[, 12]) == 0))
  ## interior: atan(0.1) in degrees, truncated to an integer
  testthat::expect_true(all(m[2:11, 2:11] == 5))
})

test_that("prepTopographyFile turns aspect into the uphill azimuth LANDIS-II expects", {
  skip_if_not_installed("elevatr")
  dem <- .east_rising_dem()
  .mock_elevatr(dem)
  tmp <- withr::local_tempdir("test_DynamicFire_topo_")

  f <- prepUphillAzimuthMap(aoi = dem, path = tmp, filename = "azimuth.tif")

  testthat::expect_equal(f, file.path(tmp, "azimuth.tif"))
  m <- terra::as.matrix(terra::rast(f), wide = TRUE)
  ## the slope faces west (aspect 270); uphill is east
  testthat::expect_true(all(m[2:11, 2:11] %in% 89:90))
  testthat::expect_equal(stats::median(m[2:11, 2:11]), 90)
})

test_that("prepTopographyFile passes a SpatVector area of interest to elevatr as sf", {
  skip_if_not_installed("elevatr")
  dem <- .east_rising_dem()
  seen <- .mock_elevatr(dem)
  tmp <- withr::local_tempdir("test_DynamicFire_topo_")
  aoi <- terra::as.polygons(terra::ext(dem), crs = "EPSG:3005")

  f <- prepTopographyFile(aoi, type = "slope", path = tmp, filename = "slope.tif")

  testthat::expect_true("sf" %in% seen$class)
  testthat::expect_true(file.exists(f))
  testthat::expect_equal(terra::datatype(terra::rast(f)), "INT2S")
})

test_that("prepTopographyFile refuses an unknown terrain type or a missing directory", {
  skip_if_not_installed("elevatr")
  dem <- .east_rising_dem()
  tmp <- withr::local_tempdir("test_DynamicFire_topo_")

  testthat::expect_error(
    prepTopographyFile(dem, type = "curvature", path = tmp, filename = "x.tif"),
    "allowed_types"
  )
  testthat::expect_error(
    prepTopographyFile(dem, type = "slope", path = file.path(tmp, "nope"), filename = "x.tif"),
    "dir.exists(path)",
    fixed = TRUE
  )
  testthat::expect_error(
    prepTopographyFile(NULL, type = "slope", path = tmp, filename = "x.tif"),
    "is.null(aoi)",
    fixed = TRUE
  )
})

test_that("topography files are written under the keywords Dynamic Fire reads", {
  testthat::expect_identical(
    as.character(insertGroundSlopeFile("topo/ground_slope.tif")),
    c("GroundSlopeFile    topo/ground_slope.tif", "")
  )
  testthat::expect_identical(
    as.character(insertUphillSlopeAzimuthMap("topo/uphill_slope_azimuth.tif")),
    c("UphillSlopeAzimuthMap    topo/uphill_slope_azimuth.tif", "")
  )
})

test_that("dynamic ecoregion and weather tables pair each year with its file", {
  eco <- prepDynamicEcoregionTable(year = c(10L, 20L), filename = c("eco-10.tif", "eco-20.tif"))
  testthat::expect_equal(
    eco,
    data.frame(Year = c(10L, 20L), FileName = c("eco-10.tif", "eco-20.tif"))
  )
  testthat::expect_error(
    prepDynamicEcoregionTable(year = c(10L, 20L), filename = "eco-10.tif"),
    "length(year) == length(filename)",
    fixed = TRUE
  )

  wx <- prepDynamicWeatherTable(year = 5L, filename = "weather-5.csv")
  testthat::expect_equal(wx, data.frame(Year = 5L, FileName = "weather-5.csv"))
  testthat::expect_error(
    prepDynamicWeatherTable(year = 1:2, filename = character(0)),
    "length(year) == length(filename)",
    fixed = TRUE
  )
})

test_that("insertFuelTypeTable writes the default CFFBPS table when given none", {
  lines <- as.character(insertFuelTypeTable())

  testthat::expect_equal(lines[[1L]], "FuelTypeTable")
  testthat::expect_equal(
    lines[[4L]],
    ">> Index    Base    Surface    IgnProb    a    b    c    q    BUI    maxBE    CBH"
  )
  ## 6 header lines, one row per default fuel type, and a trailing blank
  testthat::expect_length(lines, 6L + nrow(defaultFuelTypeTable()) + 1L)
  testthat::expect_identical(lines, as.character(insertFuelTypeTable(defaultFuelTypeTable())))
  testthat::expect_error(
    insertFuelTypeTable(defaultFuelTypeTable()[, 1:10]),
    "FuelTypeTable must have the 11 columns of defaultFuelTypeTable()",
    fixed = TRUE
  )
})

test_that("DynamicFire accepts a NULL species table", {
  tmp <- withr::local_tempdir("test_DynamicFire_spp_")
  spp <- file.path(tmp, "spp.csv")

  ext <- DynamicFire$new(
    path = tmp,
    Timestep = 1L,
    BuildUpIndex = FALSE,
    SeverityCalibrationFactor = 1,
    Species_CSV_File = spp
  )
  testthat::expect_equal(ext$Species_CSV_File, "spp.csv")

  ext$Species_CSV_File <- NULL
  testthat::expect_null(ext$Species_CSV_File)
})

test_that("DynamicFire lists its two logs as outputs, relative to the scenario", {
  tmp <- withr::local_tempdir("test_DynamicFire_outputs_")
  ext <- DynamicFire$new(
    path = tmp,
    Timestep = 1L,
    BuildUpIndex = FALSE,
    SeverityCalibrationFactor = 1,
    Species_CSV_File = file.path(tmp, "spp.csv")
  )

  testthat::expect_identical(
    as.character(ext$output_files),
    c(file.path("fire", "log.csv"), file.path("fire", "summary-log.csv"))
  )
  testthat::expect_error(ext$output_files <- "x.csv", "read-only")
})

## A DynamicFire that write() accepts, its input files present under `tmp`.
.writable_dynamic_fire <- function(tmp, ...) {
  inputs <- file.path(tmp, c("eco.tif", "slope.tif", "azimuth.tif", "weather.csv", "spp.csv"))
  purrr::walk(inputs, \(f) writeLines("", f))
  DynamicFire$new(
    path = tmp,
    Timestep = 1L,
    Species_CSV_File = inputs[5],
    EventSizeType = "size_based",
    BuildUpIndex = "yes",
    WeatherRandomizer = 0L,
    FireSizesTable = prepFireSizesTable(),
    InitialFireEcoregionsMap = inputs[1],
    GroundSlopeFile = inputs[2],
    UphillSlopeAzimuthMap = inputs[3],
    SeasonTable = data.frame(
      Name = c("Spring", "Summer", "Fall"),
      LeafStatus = c("LeafOff", "LeafOn", "LeafOff"),
      PropFire = c(0.25, 0.5, 0.25),
      PercentCuring = c(50, 51, 100),
      DayLengthProp = 1
    ),
    InitialWeatherDatabase = inputs[4],
    FuelTypeTable = defaultFuelTypeTable(),
    SeverityCalibrationFactor = 1,
    FireDamageTable = defaultFireDamageTable(),
    ...
  )
}

test_that("write() stages each file the dynamic ecoregion and weather tables name", {
  tmp <- withr::local_tempdir("test_DynamicFire_dyn_tables_")
  dir.create(file.path(tmp, "periods"))
  maps <- file.path(tmp, "periods", c("eco-P1.tif", "eco-P2.tif"))
  wx <- file.path(tmp, "weather-P1.csv")
  purrr::walk(c(maps, wx), \(f) writeLines("", f))

  ext <- .writable_dynamic_fire(
    tmp,
    DynamicEcoregionTable = prepDynamicEcoregionTable(year = c(2L, 16L), filename = maps),
    DynamicWeatherTable = prepDynamicWeatherTable(year = 2L, filename = wx)
  )
  ## stored relative to the scenario directory, as every other file field is
  testthat::expect_identical(
    ext$DynamicEcoregionTable$FileName,
    c("periods/eco-P1.tif", "periods/eco-P2.tif")
  )
  testthat::expect_identical(ext$DynamicWeatherTable$FileName, "weather-P1.csv")

  ext$write()
  testthat::expect_contains(
    ext$files,
    c("periods/eco-P1.tif", "periods/eco-P2.tif", "weather-P1.csv")
  )
  txt <- readLines(file.path(tmp, ext$files[1]))
  testthat::expect_match(txt, "^\\s*2\\s+periods/eco-P1\\.tif$", all = FALSE)
  testthat::expect_match(txt, "^\\s*16\\s+periods/eco-P2\\.tif$", all = FALSE)
  testthat::expect_match(txt, "^\\s*2\\s+weather-P1\\.csv$", all = FALSE)
})

test_that("write() stages nothing more when the dynamic tables are empty or unset", {
  tmp <- withr::local_tempdir("test_DynamicFire_dyn_empty_")
  ext <- .writable_dynamic_fire(tmp, DynamicEcoregionTable = prepDynamicEcoregionTable())
  ext$write()
  testthat::expect_setequal(
    ext$files,
    c("dynamic-fire.txt", "slope.tif", "eco.tif", "azimuth.tif", "weather.csv", "spp.csv")
  )
})

test_that("DynamicFire needs its species table to write", {
  tmp <- withr::local_tempdir("test_DynamicFire_spp_required_")
  ext <- .writable_dynamic_fire(tmp)
  ext$Species_CSV_File <- NULL
  testthat::expect_error(ext$write(), "Species_CSV_File", fixed = TRUE)
})

test_that("a dynamic table naming a file outside the scenario directory is refused", {
  tmp <- withr::local_tempdir("test_DynamicFire_dyn_outside_")
  elsewhere <- withr::local_tempfile(fileext = ".tif")
  writeLines("", elsewhere)
  ext <- .writable_dynamic_fire(tmp)

  testthat::expect_error(
    ext$DynamicEcoregionTable <- prepDynamicEcoregionTable(year = 2L, filename = elsewhere),
    "DynamicEcoregionTable.*must be under `path`"
  )
  testthat::expect_error(
    ext$DynamicWeatherTable <- prepDynamicWeatherTable(year = 2L, filename = elsewhere),
    "DynamicWeatherTable.*must be under `path`"
  )
  testthat::expect_error(ext$DynamicWeatherTable <- data.frame(Year = 2L), "Year.*FileName")
})

## The FireSizes columns, in the order Dynamic Fire reads them.
.fire_sizes_cols <- c(
  "EcoCode",
  "EcoName",
  "Mu",
  "Sigma",
  "Max",
  "SpFMCLo",
  "SpFMCHi",
  "SpHiProp",
  "SumFMCLo",
  "SumFMCHi",
  "SumHiProp",
  "FallFMCLo",
  "FallFMCHi",
  "FallHiProp",
  "OpenFuelIndex",
  "NumFires"
)

test_that("prepFireSizesTable with no table returns the empty template", {
  tmpl <- testthat::expect_silent(prepFireSizesTable())

  testthat::expect_s3_class(tmpl, "data.frame")
  testthat::expect_identical(nrow(tmpl), 0L)
  testthat::expect_named(tmpl, .fire_sizes_cols)
})

test_that("prepFireSizesTable puts a table's columns in the order Dynamic Fire reads them", {
  ## NOTE: first row of the FireSizes table in the Core8 Dynamic Fire test input,
  ## <https://github.com/LANDIS-II-Foundation/Extension-Dynamic-Fire-System/blob/master/testings/Core8-DynamicFire4.1/dynamic-fire_SetUpFire.txt>,
  ## except Mu, which is negative here: the extension accepts any Mu but 0.
  row <- tibble::tibble(
    NumFires = 0.5,
    OpenFuelIndex = 2,
    FallHiProp = 0.50,
    FallFMCHi = 120,
    FallFMCLo = 120,
    SumHiProp = 0.50,
    SumFMCHi = 120,
    SumFMCLo = 92,
    SpHiProp = 0.50,
    SpFMCHi = 100,
    SpFMCLo = 85,
    Max = 50,
    Sigma = 0.1,
    Mu = -2.5,
    EcoName = "fire1",
    EcoCode = 1,
    note = "dropped"
  )

  out <- testthat::expect_silent(prepFireSizesTable(row))
  testthat::expect_named(out, .fire_sizes_cols)
  testthat::expect_identical(out$Mu, -2.5)
  testthat::expect_identical(out$EcoName, "fire1")
})

test_that("prepFireSizesTable names every required column a table lacks", {
  row <- as.data.frame(stats::setNames(as.list(seq_along(.fire_sizes_cols)), .fire_sizes_cols))
  testthat::expect_error(
    prepFireSizesTable(row[, setdiff(.fire_sizes_cols, c("Sigma", "NumFires"))]),
    "missing.*Sigma, NumFires"
  )
})

## NOTE: the first row of each season in the Core8 Dynamic Fire weather database,
## <https://github.com/LANDIS-II-Foundation/Extension-Dynamic-Fire-System/blob/master/testings/Core8-DynamicFire4.0/dynamic-fire_WeatherData.csv>.
.core8_weather <- function() {
  data.frame(
    FFMC = c(82.75, 90.43, 88.05),
    BUI = c(5.25, 23.11, 33.54),
    WSV = c(48, 32, 10),
    WindDir = c(250, 250, 50),
    FWIBin = c(1, 1, 2),
    Season = c("Spring", "Summer", "Fall"),
    Ecoregion = "All"
  )
}

test_that("prepInitialWeatherDatabase writes numbers its columns read back as numbers", {
  tmp <- withr::local_tempdir("test_DynamicFire_weather_")

  f <- testthat::expect_silent(prepInitialWeatherDatabase(.core8_weather(), tmp, "weather.csv"))

  testthat::expect_identical(f, file.path(tmp, "weather.csv"))
  ## WSV keeps its decimal point, so the parser types the column as numbers, not whole numbers
  testthat::expect_identical(
    readLines(f),
    c(
      "\"FFMC\",\"BUI\",\"WSV\",\"WindDir\",\"FWIBin\",\"Season\",\"Ecoregion\"",
      "82.75,5.25,48.0,250,1,\"Spring\",\"All\"",
      "90.43,23.11,32.0,250,1,\"Summer\",\"All\"",
      "88.05,33.54,10.0,50,2,\"Fall\",\"All\""
    )
  )
})

test_that("prepInitialWeatherDatabase refuses a database Dynamic Fire cannot read", {
  tmp <- withr::local_tempdir("test_DynamicFire_weather_")
  wx <- .core8_weather()

  testthat::expect_error(
    prepInitialWeatherDatabase(wx[setdiff(names(wx), "FWIBin")], tmp),
    "columns missing: FWIBin"
  )
  na <- wx
  na$BUI[2] <- NA
  testthat::expect_error(prepInitialWeatherDatabase(na, tmp), "BUI must not be NA: row 2")
  frac <- wx
  frac$WindDir[1] <- 250.5
  testthat::expect_error(
    prepInitialWeatherDatabase(frac, tmp),
    "WindDir must be a whole number: row 1 (250.5)",
    fixed = TRUE
  )
  text <- wx
  text$WSV <- as.character(text$WSV)
  testthat::expect_error(prepInitialWeatherDatabase(text, tmp), "columns must be numbers: WSV")
  ## a DataTable finds a column ignoring case
  testthat::expect_silent(prepInitialWeatherDatabase(stats::setNames(wx, tolower(names(wx))), tmp))
})

test_that("insertFireSizesTable writes whole numbers without an exponent", {
  ## NOTE: the first row of the FireSizes table in the Core8 Dynamic Fire test input,
  ## <https://github.com/LANDIS-II-Foundation/Extension-Dynamic-Fire-System/blob/master/testings/Core8-DynamicFire4.0/dynamic-fire_SetUpFire.txt>,
  ## with Max raised to 100000, which R would otherwise format as 1e+05.
  row <- data.frame(
    EcoCode = 1,
    EcoName = "fire1",
    Mu = 4.0,
    Sigma = 0.1,
    Max = 100000,
    SpFMCLo = 85,
    SpFMCHi = 100,
    SpHiProp = 0.50,
    SumFMCLo = 92,
    SumFMCHi = 120,
    SumHiProp = 0.50,
    FallFMCLo = 120,
    FallFMCHi = 120,
    FallHiProp = 0.50,
    OpenFuelIndex = 2,
    NumFires = 0.5
  )
  out <- as.character(insertFireSizesTable(row))
  testthat::expect_identical(
    out[[5L]],
    "1    fire1    4    0.1    100000    85    100    0.5    92    120    0.5    120    120    0.5    2    0.5"
  )
  row$Mu <- NA
  testthat::expect_error(insertFireSizesTable(row), "Mu must not be NA: row 1", fixed = TRUE)
})

test_that("DynamicFire defaults EventSizeType and leaves out an unset WeatherRandomizer", {
  tmp <- withr::local_tempdir("test_DynamicFire_optional_")
  ext <- .writable_dynamic_fire(tmp)
  ext$EventSizeType <- NULL
  ext$WeatherRandomizer <- NULL
  testthat::expect_identical(ext$EventSizeType, "size_based")
  testthat::expect_null(ext$WeatherRandomizer)

  ext$write()
  txt <- readLines(file.path(tmp, ext$files[1]))
  testthat::expect_match(txt, "^EventSizeType\\s+size_based$", all = FALSE)
  testthat::expect_false(any(grepl("WeatherRandomizer", txt)))
})

test_that("DynamicFire refuses scalars LANDIS-II would read differently or not at all", {
  tmp <- withr::local_tempdir("test_DynamicFire_scalars_")
  ext <- .writable_dynamic_fire(tmp)
  testthat::expect_error(
    ext$WeatherRandomizer <- 2.5,
    "WeatherRandomizer must be a whole number from 0 to 4; got 2.5",
    fixed = TRUE
  )
  testthat::expect_error(ext$WeatherRandomizer <- NA, "got NA", fixed = TRUE)
  testthat::expect_error(
    ext$SeverityCalibrationFactor <- NA_real_,
    "SeverityCalibrationFactor must be a number of 0 or more; got NA",
    fixed = TRUE
  )
  testthat::expect_error(
    ext$SeverityCalibrationFactor <- Inf,
    "SeverityCalibrationFactor must be a finite number of 0 or more; got Inf",
    fixed = TRUE
  )
  testthat::expect_error(
    ext$EventSizeType <- "size",
    "EventSizeType must be size_based or duration_based; got 'size'",
    fixed = TRUE
  )
})

test_that("DynamicFire takes the Core8 FireDamageTable and refuses one the parser rejects", {
  tmp <- withr::local_tempdir("test_DynamicFire_damage_")
  ext <- .writable_dynamic_fire(tmp)
  ## NOTE: defaultFireDamageTable() is the FireDamageTable of the Core8 Dynamic Fire test input,
  ## <https://github.com/LANDIS-II-Foundation/Extension-Dynamic-Fire-System/blob/master/testings/Core8-DynamicFire4.0/dynamic-fire_SetUpFire.txt>.
  ext$FireDamageTable <- defaultFireDamageTable()
  testthat::expect_identical(ext$FireDamageTable, defaultFireDamageTable())

  age <- data.frame(Age = c(0, 50, 50, 120), Diff = -2:1)
  testthat::expect_error(
    ext$FireDamageTable <- age,
    "Age must be a number above 0 and at most 100: row 1 (0), row 4 (120)",
    fixed = TRUE
  )
  testthat::expect_error(
    ext$FireDamageTable <- age,
    "Age must be greater than the row before it: row 3 (50 after 50)",
    fixed = TRUE
  )
  diff <- data.frame(Age = c(20, 50, 85, 100), Diff = c(-5, -1.5, -2, 5))
  testthat::expect_error(
    ext$FireDamageTable <- diff,
    "Diff must be a whole number from -4 to 4: row 1 (-5), row 2 (-1.5), row 4 (5)",
    fixed = TRUE
  )
  testthat::expect_error(
    ext$FireDamageTable <- diff,
    "Diff must be greater than the row before it: row 3 (-2 after -1.5)",
    fixed = TRUE
  )
  testthat::expect_error(
    ext$FireDamageTable <- defaultFireDamageTable()[0, ],
    "FireDamageTable needs at least one row"
  )
  testthat::expect_error(
    ext$FireDamageTable <- data.frame(Age = 20),
    "FireDamageTable must have 2 columns"
  )
})

test_that("DynamicFire MapNames must hold the {timestep} placeholder", {
  tmp <- withr::local_tempdir("test_DynamicFire_mapnames_")
  ext <- .writable_dynamic_fire(tmp)
  testthat::expect_error(
    ext$MapNames <- "fire/severity.tif",
    "MapNames must contain the literal `{timestep}` placeholder.",
    fixed = TRUE
  )
  ext$MapNames <- "fire/severity-{timestep}.tif"
  testthat::expect_identical(ext$MapNames, "fire/severity-{timestep}.tif")
})

## NOTE: the FireSizes table of the Core8 Dynamic Fire test input,
## <https://github.com/LANDIS-II-Foundation/Extension-Dynamic-Fire-System/blob/master/testings/Core8-DynamicFire4.0/dynamic-fire_SetUpFire.txt>.
.core8_fire_sizes <- function() {
  data.frame(
    EcoCode = 1:3,
    EcoName = c("fire1", "fire2", "fire3"),
    Mu = c(4.0, 4.5, 5.0),
    Sigma = c(0.1, 0.3, 0.5),
    Max = c(50, 50, 50),
    SpFMCLo = c(85, 85, 85),
    SpFMCHi = c(100, 105, 110),
    SpHiProp = c(0.50, 0.70, 0.60),
    SumFMCLo = c(92, 94, 90),
    SumFMCHi = c(120, 120, 120),
    SumHiProp = c(0.50, 0.40, 0.70),
    FallFMCLo = c(120, 120, 120),
    FallFMCHi = c(120, 120, 120),
    FallHiProp = c(0.50, 0.50, 0.50),
    OpenFuelIndex = c(2, 2, 16),
    NumFires = c(0.5, 0.2, 0.1)
  )
}

test_that("DynamicFire stores a FireSizes table in the order Dynamic Fire reads it", {
  tmp <- withr::local_tempdir("test_DynamicFire_sizes_")
  ext <- .writable_dynamic_fire(tmp)
  ext$FireSizesTable <- rev(.core8_fire_sizes())
  testthat::expect_named(ext$FireSizesTable, .fire_sizes_cols)
  testthat::expect_error(ext$FireSizesTable <- .core8_fire_sizes()[, -4], "missing.*Sigma")
})

test_that("DynamicFire refuses FireSizes values Dynamic Fire rejects or divides by", {
  tmp <- withr::local_tempdir("test_DynamicFire_sizes_bad_")
  ext <- .writable_dynamic_fire(tmp)
  bad <- .core8_fire_sizes()
  bad$EcoCode[3] <- 1
  bad$EcoName[1] <- "fire 1"
  bad$Mu[2] <- 0
  bad$Sigma[2] <- -0.1
  bad$Max[1] <- 50.5
  bad$SpFMCLo[2] <- -1
  bad$SpHiProp[3] <- 1.5
  bad$OpenFuelIndex[3] <- 2.5
  bad$NumFires[1] <- -1

  err <- testthat::expect_error(ext$FireSizesTable <- bad, "FireSizesTable that LANDIS-II")
  msg <- conditionMessage(err)
  for (want in c(
    "EcoCode listed twice: 1",
    "EcoName must be one word: 'fire 1'",
    "Mu must be a number other than 0 (the extension divides by it): fire2 (0)",
    "Sigma must be a number of 0 or more: fire2 (-0.1)",
    "Max must be a whole number of 0 or more: fire 1 (50.5)",
    "SpFMCLo must be a whole number of 0 or more: fire2 (-1)",
    "SpHiProp must be a number from 0 to 1: fire3 (1.5)",
    "OpenFuelIndex must be a whole number: fire3 (2.5)",
    "NumFires must be a number of 0 or more: fire 1 (-1)"
  )) {
    testthat::expect_match(msg, want, fixed = TRUE)
  }
  bad <- .core8_fire_sizes()
  bad$EcoName[3] <- "fire1"
  testthat::expect_error(ext$FireSizesTable <- bad, "EcoName listed twice: fire1", fixed = TRUE)
})

test_that("dynamic tables need increasing whole years from 1 and a file name", {
  tmp <- withr::local_tempdir("test_DynamicFire_dyn_years_")
  maps <- file.path(tmp, c("eco-a.tif", "eco-b.tif"))
  purrr::walk(maps, \(f) writeLines("", f))
  ext <- .writable_dynamic_fire(tmp)

  testthat::expect_error(
    ext$DynamicEcoregionTable <- prepDynamicEcoregionTable(year = c(16L, 2L), filename = maps),
    "Year must be greater than the Year before it: 2 (after 16)",
    fixed = TRUE
  )
  testthat::expect_error(
    ext$DynamicEcoregionTable <- prepDynamicEcoregionTable(year = c(0, 2.5), filename = maps),
    "Year must be a whole number of 1 or more: 0, 2.5",
    fixed = TRUE
  )
  testthat::expect_error(
    ext$DynamicWeatherTable <- data.frame(Year = 2L, FileName = NA_character_),
    "FileName must name a file: Year 2",
    fixed = TRUE
  )
})

test_that("DynamicFire writes the slope and azimuth maps together or not at all", {
  tmp <- withr::local_tempdir("test_DynamicFire_topo_pair_")
  ext <- .writable_dynamic_fire(tmp)
  ext$UphillSlopeAzimuthMap <- NULL
  testthat::expect_error(ext$write(), "GroundSlopeFile and UphillSlopeAzimuthMap", fixed = TRUE)

  ext <- .writable_dynamic_fire(tmp)
  ext$GroundSlopeFile <- NULL
  testthat::expect_error(ext$write(), "GroundSlopeFile and UphillSlopeAzimuthMap", fixed = TRUE)

  ext$UphillSlopeAzimuthMap <- NULL
  ext$write()
  txt <- readLines(file.path(tmp, ext$files[1]))
  testthat::expect_false(any(grepl("GroundSlopeFile|UphillSlopeAzimuthMap", txt)))
})

test_that("insertFuelTypeTable refuses fuel types Dynamic Fire cannot store or read", {
  ## columns are read by position, as the parser reads them
  ft <- stats::setNames(defaultFuelTypeTable(), toupper(names(defaultFuelTypeTable())))
  ft$INDEX[17] <- 100
  ft$INDEX[2] <- 1
  ft$BASE[3] <- "conifer"
  ft$SURFACE[4] <- "C8"
  ft$A[5] <- 30.5
  ft$MAXBE[6] <- 0.5
  ft$CBH[7] <- 101

  err <- testthat::expect_error(insertFuelTypeTable(ft), "FuelTypeTable that LANDIS-II")
  for (want in c(
    "Index must be a whole number from 1 to 99: 100",
    "Index listed twice: 1",
    "Base must be one of Conifer, ConiferPlantation, Deciduous, Open, NoFuel, Slash: Index 3 (conifer)",
    "Surface must be one of C1-C7, D1, S1-S3, M1-M4, O1a, O1b: Index 4 (C8)",
    "a must be a whole number from 0 to 1000: Index 5 (30.5)",
    "maxBE must be a number from 0.9 to 2: Index 6 (0.5)",
    "CBH must be a whole number from 0 to 100: Index 7 (101)"
  )) {
    testthat::expect_match(conditionMessage(err), want, fixed = TRUE)
  }
  tmp <- withr::local_tempdir("test_DynamicFire_fuels_")
  ext <- .writable_dynamic_fire(tmp)
  testthat::expect_error(ext$FuelTypeTable <- ft, "Index listed twice: 1", fixed = TRUE)
})

test_that("insertSeasonTable refuses proportions that sum to 0", {
  season <- data.frame(
    Name = c("Spring", "Summer", "Fall"),
    LeafStatus = c("LeafOff", "LeafOn", "LeafOff"),
    PropFire = 0,
    PercentCuring = c(50, 51, 100),
    DayLengthProp = 1
  )
  testthat::expect_error(
    insertSeasonTable(season),
    "SeasonTable PropFire must sum to more than 0",
    fixed = TRUE
  )
})

testthat::test_that("prepInitialWeatherDatabase accepts a data.table", {
  tmp <- withr::local_tempdir("test_DynamicFire_weather_dt_")
  wx <- .core8_weather()
  f_df <- prepInitialWeatherDatabase(wx, tmp, "df.csv")
  f_dt <- prepInitialWeatherDatabase(data.table::as.data.table(wx), tmp, "dt.csv")
  testthat::expect_identical(readLines(f_dt), readLines(f_df))
})
