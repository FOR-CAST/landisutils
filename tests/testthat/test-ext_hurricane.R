testthat::test_that("Hurricane extension is properly created", {
  ## NOTE: reference values from the LANDIS-II Core8 / Biomass Hurricane v3 test input:
  ## testing/Core8-Hurricane3.0/Hurricane_v3.txt
  ## <https://github.com/LANDIS-II-Foundation/Extension-Biomass-Hurricane/tree/master/testing/Core8-Hurricane3.0>

  tmp_pth <- withr::local_tempdir("test_Hurricane_")

  occurrence <- data.frame(
    Storms = 0:8,
    Probability = c(0.05, 0.15, 0.22, 0.22, 0.17, 0.10, 0.05, 0.03, 0.01)
  )

  exposure <- data.frame(
    Degree = c(135L, 180L, 225L),
    MapName = c("test_135_wind_fix.tif", "test_180_wind_fix.tif", "test_225_wind_fix.tif")
  )

  default_curve <- defaultHurricaneMortalityCurve()
  vulns <- lapply(c("MountainHemlock", "SitkaSpruce", "WesternHemlock"), function(sp) {
    windSpeedVulnerability(species = sp, maxAge = 800, mortality = default_curve)
  })

  ext <- Hurricane$new(
    path = tmp_pth,
    Timestep = 1L,
    InputUnitsEnglish = FALSE,
    HurricaneRandomNumberSeed = 1974L,
    StormOccurrenceProbabilities = occurrence,
    LowBoundLandfallWindSpeed = 51,
    ModeLandfallWindSpeed = 165,
    HighBoundLandfallWindSpeed = 161,
    CoastalSlope = -0.903,
    MeanStormIntersectionX = 417.618,
    MeanStormIntersectionY = 105.420,
    LandfallSigma = 1,
    StormDirectionMu = 204.4397,
    StormDirectionSigma = 71.06188,
    MinimumWindSpeedforDamage = 60,
    ExposureMaps = exposure,
    WindSpeedVulnerabilities = vulns,
    LogFile = "hurricane-log.csv",
    WindReductionTableCSV = "EvennessWindReductions.csv"
  )
  ext$write()

  testthat::expect_true(all(file.exists(file.path(tmp_pth, ext$files))))

  contents <- readLines(file.path(tmp_pth, ext$files[1]))
  testthat::expect_true(any(grepl("^LandisData\\s+\"Hurricane\"", contents)))
  testthat::expect_true(any(grepl("^Timestep\\s+1", contents)))
  testthat::expect_true(any(grepl("^InputUnitsEnglish\\s+N$", contents)))
  testthat::expect_true(any(grepl("^HurricaneRandomNumberSeed\\s+1974", contents)))
  testthat::expect_true(any(grepl("^StormOccurrenceProbabilities", contents)))
  testthat::expect_true(any(grepl("^CoastalSlope\\s+-0\\.903", contents)))
  testthat::expect_true(any(grepl("^ExposureMaps", contents)))
  testthat::expect_true(any(grepl("test_135_wind_fix\\.tif", contents)))
  testthat::expect_true(any(grepl("^WindSpeedVulnerabilities", contents)))
  testthat::expect_true(any(grepl("MountainHemlock\\s+800\\s+60:0\\.05", contents)))
  testthat::expect_true(any(grepl("^MapNames\\s+hurricane/max-windspeed-", contents)))

  withr::deferred_run()
})

testthat::test_that("Hurricane rejects bad StormOccurrenceProbabilities (sum != 1)", {
  tmp_pth <- withr::local_tempdir("test_Hurricane_")

  bad_occ <- data.frame(Storms = 0:1, Probability = c(0.5, 0.3))
  testthat::expect_error(Hurricane$new(
    path = tmp_pth,
    Timestep = 1L,
    StormOccurrenceProbabilities = bad_occ
  ))

  withr::deferred_run()
})

testthat::test_that("windSpeedVulnerability rejects malformed mortality vector", {
  testthat::expect_error(windSpeedVulnerability(
    species = "abiebals",
    maxAge = 100,
    mortality = c(0.1, 0.5)
  ))
  testthat::expect_error(windSpeedVulnerability(
    species = "abiebals",
    maxAge = 100,
    mortality = c("60" = 1.5)
  ))
})

testthat::test_that("Hurricane writes English units as Y, and takes one vulnerability or NULL", {
  tmp_pth <- withr::local_tempdir("test_Hurricane_setters_")
  vuln <- windSpeedVulnerability(
    species = "acerrubr",
    maxAge = 100,
    mortality = defaultHurricaneMortalityCurve()
  )

  ext <- Hurricane$new(
    path = tmp_pth,
    Timestep = 1L,
    InputUnitsEnglish = TRUE,
    WindSpeedVulnerabilities = vuln,
    WindReductionTableCSV = file.path(tmp_pth, "reductions.csv")
  )
  testthat::expect_identical(ext$InputUnitsEnglish, "Y")
  testthat::expect_identical(ext$WindSpeedVulnerabilities, list(vuln))
  testthat::expect_identical(ext$WindReductionTableCSV, "reductions.csv")

  ext$InputUnitsEnglish <- "no"
  testthat::expect_identical(ext$InputUnitsEnglish, "N")
  ext$WindSpeedVulnerabilities <- NULL
  testthat::expect_identical(ext$WindSpeedVulnerabilities, list())
  ext$WindReductionTableCSV <- NULL
  testthat::expect_null(ext$WindReductionTableCSV)
  testthat::expect_error(ext$WindSpeedVulnerabilities <- list("x"), "WindSpeedVulnerability")
})

## the Core8 setup from the first test, with fields replaced by `...`
.hu_core8 <- function(path, ...) {
  args <- list(
    path = path,
    Timestep = 1L,
    InputUnitsEnglish = FALSE,
    HurricaneRandomNumberSeed = 1974L,
    StormOccurrenceProbabilities = data.frame(
      Storms = 0:8,
      Probability = c(0.05, 0.15, 0.22, 0.22, 0.17, 0.10, 0.05, 0.03, 0.01)
    ),
    LowBoundLandfallWindSpeed = 51,
    ModeLandfallWindSpeed = 165,
    HighBoundLandfallWindSpeed = 161,
    CoastalSlope = -0.903,
    MeanStormIntersectionX = 417.618,
    MeanStormIntersectionY = 105.420,
    LandfallSigma = 1,
    StormDirectionMu = 204.4397,
    StormDirectionSigma = 71.06188,
    MinimumWindSpeedforDamage = 60,
    ExposureMaps = data.frame(Degree = 135L, MapName = "test_135_wind_fix.tif"),
    WindSpeedVulnerabilities = list(windSpeedVulnerability(
      species = "SitkaSpruce",
      maxAge = 800,
      mortality = defaultHurricaneMortalityCurve()
    )),
    LogFile = "hurricane-log.csv"
  )
  over <- list(...)
  args[names(over)] <- over ## not modifyList(), which would merge the vulnerability lists
  do.call(Hurricane$new, args)
}

testthat::test_that("Hurricane numbers are ones its parser reads", {
  ## Extension-Biomass-Hurricane a6afe3f src/InputParameterParser.cs:57, :85-95, :137 read the seed,
  ## the landfall wind speeds and MinimumWindSpeedforDamage as ints, the rest as doubles
  tmp_pth <- withr::local_tempdir("test_Hurricane_")
  ext <- .hu_core8(tmp_pth)

  for (fld in c(
    "LowBoundLandfallWindSpeed",
    "ModeLandfallWindSpeed",
    "HighBoundLandfallWindSpeed",
    "MinimumWindSpeedforDamage"
  )) {
    testthat::expect_error(
      ext[[fld]] <- 51.5,
      paste(fld, "must be a whole number from 0 to 2147483647; got 51.5"),
      fixed = TRUE
    )
  }
  for (fld in c(
    "CoastalSlope",
    "MeanStormIntersectionX",
    "MeanStormIntersectionY",
    "LandfallSigma",
    "StormDirectionMu",
    "StormDirectionSigma"
  )) {
    testthat::expect_error(ext[[fld]] <- Inf, paste(fld, "must be a finite number"), fixed = TRUE)
  }
  testthat::expect_error(
    ext$HurricaneRandomNumberSeed <- 0,
    "HurricaneRandomNumberSeed must be a whole number from 1 to 2147483647; got 0",
    fixed = TRUE
  )

  ## no seed: the line is left out (it was stored as integer(0) and failed at write time)
  ext$HurricaneRandomNumberSeed <- NULL
  testthat::expect_null(ext$HurricaneRandomNumberSeed)
  ext$write()
  contents <- readLines(file.path(tmp_pth, ext$files[1]))
  testthat::expect_false(any(grepl("HurricaneRandomNumberSeed", contents)))
})

testthat::test_that("Hurricane landfall wind speeds are ones its draw can return", {
  ## Extension-Biomass-Hurricane a6afe3f src/HurricaneEvent.cs:407-431 redraws a storm's landfall
  ## speed, round(adjust * lognormal(0, 0.4)) + Low with adjust = (Mode - Low) / exp(-0.16), until
  ## one is at or below High
  tmp_pth <- withr::local_tempdir("test_Hurricane_")

  testthat::expect_error(
    .hu_core8(tmp_pth, HighBoundLandfallWindSpeed = 52)$write(),
    paste0(
      "LowBound/Mode/HighBoundLandfallWindSpeed (51, 165, 52) would hang the run: Hurricane ",
      "redraws each storm's landfall wind speed until one is at or below ",
      "HighBoundLandfallWindSpeed, and with these values about 1 draw in"
    ),
    fixed = TRUE
  )
  testthat::expect_error(
    .hu_core8(tmp_pth, HighBoundLandfallWindSpeed = 40)$write(),
    "and with these values no draw is",
    fixed = TRUE
  )
  testthat::expect_error(
    .hu_core8(tmp_pth, ModeLandfallWindSpeed = 40)$write(),
    paste0(
      "ModeLandfallWindSpeed (40) must be at least LowBoundLandfallWindSpeed (51): ",
      "below it, Hurricane draws landfall wind speeds under the low bound"
    ),
    fixed = TRUE
  )

  ## below one draw in a million each storm is slow, as Dynamic Fire's fire sizes warn
  testthat::expect_warning(
    .hu_core8(tmp_pth, HighBoundLandfallWindSpeed = 67)$write(),
    paste0(
      "LowBound/Mode/HighBoundLandfallWindSpeed (51, 165, 67): a landfall wind speed at or below ",
      "HighBoundLandfallWindSpeed is drawn less than once in a million tries, so each storm takes ",
      "that many draws"
    ),
    fixed = TRUE
  )

  ## Mode at Low draws Low every time: fine unless High is below it
  testthat::expect_no_error(.hu_core8(tmp_pth, ModeLandfallWindSpeed = 51)$write())
  testthat::expect_error(
    .hu_core8(tmp_pth, ModeLandfallWindSpeed = 51, HighBoundLandfallWindSpeed = 50)$write(),
    "and with these values no draw is",
    fixed = TRUE
  )

  ## Mode above High is fine: Core8 uses 51, 165, 161
  testthat::expect_no_error(.hu_core8(tmp_pth)$write())
})

testthat::test_that("Hurricane storm counts and exposure maps are ones its parser and run accept", {
  ## Extension-Biomass-Hurricane a6afe3f src/InputParameterParser.cs:66-79 reads the storm count as
  ## an int and discards it: src/PlugIn.cs:147-163 counts storms by row, from 0.
  ## src/InputParameterParser.cs:145-157 reads each degree as an int into a dictionary (no repeats);
  ## src/HurricaneEvent.cs:96-108 looks every site up in the exposure maps.
  tmp_pth <- withr::local_tempdir("test_Hurricane_")
  ext <- .hu_core8(tmp_pth)

  testthat::expect_error(
    ext$StormOccurrenceProbabilities <- data.frame(Storms = c(0, 1.5), Probability = c(0.5, 0.5)),
    paste0(
      "StormOccurrenceProbabilities that LANDIS-II would reject:\n",
      "  Storms must be whole numbers: 1.5"
    ),
    fixed = TRUE
  )
  ## numbered otherwise, the run goes on with counts from the row order
  testthat::expect_warning(
    ext$StormOccurrenceProbabilities <- data.frame(Storms = 1:3, Probability = c(0.5, 0.3, 0.2)),
    paste0(
      "StormOccurrenceProbabilities: Storms (1, 2, 3) are not 0, 1, 2, ... in order; Hurricane ",
      "ignores the column and counts storms by row, so these rows give 0, 1, 2 storms a year"
    ),
    fixed = TRUE
  )
  testthat::expect_error(
    ext$ExposureMaps <- data.frame(
      Degree = c(135, 180.5, 135),
      MapName = c("a.tif", "b.tif", "c.tif")
    ),
    paste0(
      "ExposureMaps that LANDIS-II would reject:\n",
      "  Degree must be a whole number: 180.5\n",
      "  Degree listed more than once: 135"
    ),
    fixed = TRUE
  )
  testthat::expect_error(
    ext$ExposureMaps <- data.frame(Degree = integer(0), MapName = character(0)),
    "at least one map is needed (Hurricane reads every site's exposure from them): none given",
    fixed = TRUE
  )

  ## tables are written with whole numbers as integers
  ext$StormOccurrenceProbabilities <- data.frame(Storms = c(0, 1), Probability = c(0.75, 0.25))
  ext$ExposureMaps <- data.frame(Degree = 135, MapName = "a.tif")
  ext$write()
  contents <- readLines(file.path(tmp_pth, ext$files[1]))
  testthat::expect_true(all(c("0\t0.75", "1\t0.25", "135\ta.tif") %in% contents))
})

testthat::test_that("Hurricane vulnerability rows keep their fields apart", {
  ## Extension-Biomass-Hurricane a6afe3f src/InputParameterParser.cs:170-209: species, maximum age
  ## (an int), then speed:probability pairs, separated by white space
  tmp_pth <- withr::local_tempdir("test_Hurricane_")
  testthat::expect_error(windSpeedVulnerability(
    "SitkaSpruce",
    60.5,
    defaultHurricaneMortalityCurve()
  ))

  vuln <- windSpeedVulnerability(
    species = "AVeryLongSpeciesNameIndeed",
    maxAge = 1234567,
    mortality = c("60" = 0.00001, "75" = 0.18)
  )
  ext <- .hu_core8(tmp_pth, WindSpeedVulnerabilities = list(vuln))
  ext$write()
  contents <- readLines(file.path(tmp_pth, ext$files[1]))
  testthat::expect_true(
    "   AVeryLongSpeciesNameIndeed    1234567    60:0.00001    75:0.18" %in% contents
  )
})

testthat::test_that("Hurricane warns when English units leave the damage threshold in mph", {
  ## Extension-Biomass-Hurricane a6afe3f: src/PlugIn.cs:102-108 and
  ## src/InputParameterParser.cs:195-198 convert the landfall and vulnerability wind speeds from
  ## mph, but :137-140 reads MinimumWindSpeedforDamage as is, in km/h; it takes effect only when it
  ## is below the lowest vulnerability wind speed
  tmp_pth <- withr::local_tempdir("test_Hurricane_")

  testthat::expect_warning(
    .hu_core8(tmp_pth, InputUnitsEnglish = TRUE)$write(),
    paste0(
      "MinimumWindSpeedforDamage (60) is read in km/h even with InputUnitsEnglish = yes ",
      "(Hurricane converts only the landfall and vulnerability wind speeds from mph)"
    ),
    fixed = TRUE
  )
  ## at or above the lowest vulnerability speed (60 mph = 96.56 km/h), LANDIS-II lowers it to that
  testthat::expect_no_warning(.hu_core8(
    tmp_pth,
    InputUnitsEnglish = TRUE,
    MinimumWindSpeedforDamage = 97
  )$write())
  testthat::expect_no_warning(.hu_core8(tmp_pth)$write())
})

testthat::test_that("Hurricane tables may be data.tables", {
  tmp_pth <- withr::local_tempdir("test_Hurricane_")
  ext <- .hu_core8(
    tmp_pth,
    StormOccurrenceProbabilities = data.table::data.table(
      Storms = 0:1,
      Probability = c(0.75, 0.25)
    ),
    ExposureMaps = data.table::data.table(Degree = 135L, MapName = "a.tif")
  )
  ext$write()
  contents <- readLines(file.path(tmp_pth, ext$files[1]))
  testthat::expect_true(all(c("0\t0.75", "1\t0.25", "135\ta.tif") %in% contents))
})
