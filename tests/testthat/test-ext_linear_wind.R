testthat::test_that("Linear Wind inputs are properly created", {
  ## NOTE: reference values from the LANDIS-II Core v8 / Linear Wind v3 test input:
  ## testing/Core8-LinearWind3.0/LinearWind_Input.txt
  ## <https://github.com/LANDIS-II-Foundation/Extension-LinearWind/tree/master/testing/Core8-LinearWind3.0>

  tmp_pth <- withr::local_tempdir("test_LinearWind_")

  eco_mods <- data.frame(Ecoregion = "101", Modifier = -0.5)

  ext_wind <- LinearWind$new(
    path = tmp_pth,
    Timestep = 10L,
    NumEventsMean = 8.4,
    NumEventsStDev = 0.08,
    TornadoLengthLambda = 25.75,
    TornadoLengthAlpha = 26.5,
    TornadoWidth = 0.420,
    TornadoIntensityTable = c(0, 5, 20, 50, 25),
    TornadoProp = 0.76,
    DerechoLengthLambda = 178.0,
    DerechoLengthAlpha = 3.6,
    DerechoWidth = 40.000,
    DerechoIntensityTable = c(5, 15, 50, 25, 5),
    PropIntensityVar = 0.65,
    WindDirectionTable = c(0, 30, 60, 10),
    EcoregionModifiers = eco_mods,
    IntensityMapNames = "linearwind/intensity-{timestep}.tif",
    SeverityMapNames = "linearwind/severity-{timestep}.tif",
    LogFile = "linearwind/linearwind-event-log.csv"
  )

  ext_wind$write()

  testthat::expect_true(all(file.exists(file.path(tmp_pth, ext_wind$files))))

  contents <- readLines(file.path(tmp_pth, ext_wind$files[1]))
  testthat::expect_true(any(grepl("^LandisData\\s+\"Linear Wind\"", contents)))
  testthat::expect_true(any(grepl("^Timestep\\s+10", contents)))
  testthat::expect_true(any(grepl("^NumEventsMean\\s+8\\.4", contents)))
  testthat::expect_true(any(grepl("^NumEventsStDev\\s+0\\.08", contents)))
  testthat::expect_true(any(grepl("^TornadoLengthLambda\\s+25\\.75", contents)))
  testthat::expect_true(any(grepl("^TornadoLengthAlpha\\s+26\\.5", contents)))
  testthat::expect_true(any(grepl("^TornadoWidth\\s+0\\.42", contents)))
  testthat::expect_true(any(grepl("^TornadoIntensityTable", contents)))
  testthat::expect_true(any(grepl("^TornadoProp\\s+0\\.76", contents)))
  testthat::expect_true(any(grepl("^DerechoLengthLambda\\s+178", contents)))
  testthat::expect_true(any(grepl("^DerechoLengthAlpha\\s+3\\.6", contents)))
  testthat::expect_true(any(grepl("^DerechoWidth\\s+40", contents)))
  testthat::expect_true(any(grepl("^DerechoIntensityTable", contents)))
  testthat::expect_true(any(grepl("^PropIntensityVar\\s+0\\.65", contents)))
  testthat::expect_true(any(grepl("^WindDirectionTable", contents)))
  testthat::expect_true(any(grepl("N-S", contents)))
  testthat::expect_true(any(grepl("^EcoregionModifiers", contents)))
  testthat::expect_true(any(grepl("\\b101\\b", contents)))
  testthat::expect_true(any(grepl("^WindSeverities", contents)))
  testthat::expect_true(any(grepl("0% to 20%", contents)))
  testthat::expect_true(any(grepl("linearwind/intensity-\\{timestep\\}", contents)))
  testthat::expect_true(any(grepl("linearwind/severity-\\{timestep\\}", contents)))
  testthat::expect_true(any(grepl("linearwind-event-log\\.csv", contents)))

  withr::deferred_run()
})

testthat::test_that("Linear Wind rejects intensity tables that do not sum to 100", {
  tmp_pth <- withr::local_tempdir("test_LinearWind_")

  testthat::expect_error(LinearWind$new(
    path = tmp_pth,
    Timestep = 10L,
    NumEventsMean = 0.5,
    NumEventsStDev = 0.1,
    TornadoLengthLambda = 25,
    TornadoLengthAlpha = 1.2,
    TornadoWidth = 0.4,
    TornadoIntensityTable = c(10, 10, 10, 10, 10), ## sums to 50, not 100
    TornadoProp = 0.7,
    DerechoLengthLambda = 160,
    DerechoLengthAlpha = 50,
    DerechoWidth = 40,
    DerechoIntensityTable = c(5, 15, 50, 25, 5),
    PropIntensityVar = 0.5,
    WindDirectionTable = c(25, 25, 25, 25)
  ))

  withr::deferred_run()
})

testthat::test_that("Linear Wind rejects WindDirectionTable that does not sum to 100", {
  tmp_pth <- withr::local_tempdir("test_LinearWind_")

  testthat::expect_error(LinearWind$new(
    path = tmp_pth,
    Timestep = 10L,
    NumEventsMean = 0.5,
    NumEventsStDev = 0.1,
    TornadoLengthLambda = 25,
    TornadoLengthAlpha = 1.2,
    TornadoWidth = 0.4,
    TornadoIntensityTable = c(0, 5, 20, 50, 25),
    TornadoProp = 0.7,
    DerechoLengthLambda = 160,
    DerechoLengthAlpha = 50,
    DerechoWidth = 40,
    DerechoIntensityTable = c(5, 15, 50, 25, 5),
    PropIntensityVar = 0.5,
    WindDirectionTable = c(10, 20, 30, 20) ## sums to 80
  ))

  withr::deferred_run()
})

testthat::test_that("Linear Wind rejects WindSeverities not in decreasing order", {
  tmp_pth <- withr::local_tempdir("test_LinearWind_")

  bad_severities <- data.frame(
    Severity = c(1L, 2L, 3L), ## increasing, not decreasing
    LowerAge = c(0L, 50L, 85L),
    UpperAge = c(50L, 85L, 100L),
    WindspeedMortalityThreshold = c(0.1, 0.5, 0.9)
  )

  testthat::expect_error(LinearWind$new(
    path = tmp_pth,
    Timestep = 10L,
    NumEventsMean = 0.5,
    NumEventsStDev = 0.1,
    TornadoLengthLambda = 25,
    TornadoLengthAlpha = 1.2,
    TornadoWidth = 0.4,
    TornadoIntensityTable = c(0, 5, 20, 50, 25),
    TornadoProp = 0.7,
    DerechoLengthLambda = 160,
    DerechoLengthAlpha = 50,
    DerechoWidth = 40,
    DerechoIntensityTable = c(5, 15, 50, 25, 5),
    PropIntensityVar = 0.5,
    WindDirectionTable = c(0, 30, 60, 10),
    WindSeverities = bad_severities
  ))

  withr::deferred_run()
})

testthat::test_that("an empty ecoregion-modifier table writes the header alone", {
  out <- as.character(insertLinearWindEcoregionModifiers(NULL))

  testthat::expect_identical(
    out,
    c("EcoregionModifiers", ">> Ecoregion    Modifier", ">> ---------    --------", "")
  )
  empty <- data.frame(Ecoregion = character(0), Modifier = numeric(0))
  testthat::expect_identical(as.character(insertLinearWindEcoregionModifiers(empty)), out)
})

## a valid Linear Wind setup, from the Core8 test input cited at the top of this file
.lw_core8 <- function(path) {
  LinearWind$new(
    path = path,
    Timestep = 10L,
    NumEventsMean = 8.4,
    NumEventsStDev = 0.08,
    TornadoLengthLambda = 25.75,
    TornadoLengthAlpha = 26.5,
    TornadoWidth = 0.420,
    TornadoIntensityTable = c(0, 5, 20, 50, 25),
    TornadoProp = 0.76,
    DerechoLengthLambda = 178.0,
    DerechoLengthAlpha = 3.6,
    DerechoWidth = 40.000,
    DerechoIntensityTable = c(5, 15, 50, 25, 5),
    PropIntensityVar = 0.65,
    WindDirectionTable = c(0, 30, 60, 10)
  )
}

testthat::test_that("Linear Wind percentages add to exactly 100 the way LANDIS-II adds them", {
  ## Extension-LinearWind fde2947 src/InputParameterParser.cs:76-93, :117-134, :143-161 add the
  ## percentages in order, as doubles, and stop unless the total is exactly 100
  tmp_pth <- withr::local_tempdir("test_LinearWind_")
  ext <- .lw_core8(tmp_pth)

  third <- "33.3333333333333, 33.3333333333333, 33.3333333333333"
  testthat::expect_error(
    ext$TornadoIntensityTable <- c(100 / 3, 100 / 3, 100 / 3, 0, 0),
    paste0(
      "TornadoIntensityTable percentages, added in order as written, do not come to exactly 100 ",
      "(LANDIS-II stops on that): ",
      third,
      ", 0, 0"
    ),
    fixed = TRUE
  )
  testthat::expect_error(
    ext$DerechoIntensityTable <- c(0, 0, 100 / 3, 100 / 3, 100 / 3),
    "DerechoIntensityTable percentages, added in order as written",
    fixed = TRUE
  )
  testthat::expect_error(
    ext$WindDirectionTable <- c(100 / 3, 100 / 3, 100 / 3, 0),
    "WindDirectionTable percentages, added in order as written",
    fixed = TRUE
  )
  testthat::expect_error(
    ext$WindDirectionTable <- c(50, 50, -10, 10),
    "WindDirectionTable must be 4 numbers from 0 to 100; got 50, 50, -10, 10",
    fixed = TRUE
  )
})

testthat::test_that("Linear Wind ecoregion modifiers and severities are ones its parser reads", {
  ## Extension-LinearWind fde2947 src/InputParameterParser.cs:180-189 (each ecoregion once, as one
  ## word), :207-288 (severities 5 down to 1 over age bands from 0% to 100% that meet end to end)
  tmp_pth <- withr::local_tempdir("test_LinearWind_")
  ext <- .lw_core8(tmp_pth)

  testthat::expect_error(
    ext$EcoregionModifiers <- data.frame(
      Ecoregion = c("101", "101", "a b"),
      Modifier = c(-0.5, 0.2, 1.5)
    ),
    paste0(
      "EcoregionModifiers that LANDIS-II would reject:\n",
      "  Ecoregion must be one word: 'a b'\n",
      "  Ecoregion listed more than once: 101\n",
      "  Modifier must be from -1 to 1: a b (1.5)"
    ),
    fixed = TRUE
  )
  testthat::expect_error(
    ext$WindSeverities <- transform(
      defaultLinearWindSeverities(),
      Severity = 1:5,
      WindspeedMortalityThreshold = c(0.8, 0.75, 1.2, 0.5, 0.4)
    ),
    paste0(
      "WindSeverities that LANDIS-II would reject:\n",
      "  Severity must be 5, 4, 3, 2, 1 in that order: 1, 2, 3, 4, 5\n",
      "  WindspeedMortalityThreshold must be from 0 to 1: severity 3 (1.2)"
    ),
    fixed = TRUE
  )

  ## numbers are written as LANDIS-II reads them: no exponent
  ext$EcoregionModifiers <- data.frame(Ecoregion = "101", Modifier = 1e-5)
  ext$write()
  contents <- readLines(file.path(tmp_pth, ext$files[1]))
  testthat::expect_true("101    0.00001" %in% contents)
  testthat::expect_true("    5    0% to 20%    0.8" %in% contents)
  testthat::expect_true("       25    >> 1.0" %in% contents)
})

testthat::test_that("Linear Wind tables may be data.tables", {
  tmp_pth <- withr::local_tempdir("test_LinearWind_")
  ext <- .lw_core8(tmp_pth)
  ext$EcoregionModifiers <- data.table::data.table(Ecoregion = "101", Modifier = -0.5)
  ext$WindSeverities <- data.table::as.data.table(defaultLinearWindSeverities())
  ext$write()
  contents <- readLines(file.path(tmp_pth, ext$files[1]))
  testthat::expect_true(all(c("101    -0.5", "    5    0% to 20%    0.8") %in% contents))
})
