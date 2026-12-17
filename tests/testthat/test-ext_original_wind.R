testthat::test_that("Original Wind inputs are properly created", {
  ## NOTE: reference values from the LANDIS-II Core v8 / Original Wind v4.0 test input:
  ## testings/Core8-OriginalWind4.0/original-wind.txt
  ## <https://github.com/LANDIS-II-Foundation/Extension-Base-Wind/tree/master/testings/Core8-OriginalWind4.0>

  tmp_pth <- withr::local_tempdir("test_OriginalWind_")

  wep <- tibble::tribble(
    ~Ecoregion , ~MaxSize , ~MeanSize , ~MinSize , ~WindRotationPeriod ,
    "101"      ,      400 ,       100 ,        4 , 100L                ,
    "102"      ,      600 ,       200 ,        6 ,  50L
  )

  ext_wind <- OriginalWind$new(
    path = tmp_pth,
    Timestep = 5L,
    WindEventParametersTable = wep,
    MapNames = "outputs-wind/severity-{timestep}.tif",
    SummaryLogFile = "outputs-wind/wind-summary-log.csv",
    EventLogFile = "outputs-wind/wind-events-log.csv"
  )

  ext_wind$write()

  testthat::expect_true(all(file.exists(file.path(tmp_pth, ext_wind$files))))

  contents <- readLines(file.path(tmp_pth, ext_wind$files[1]))
  testthat::expect_true(any(grepl("^LandisData\\s+\"Original Wind\"", contents)))
  testthat::expect_true(any(grepl("^Timestep\\s+5", contents)))
  testthat::expect_true(any(grepl("\\b101\\b", contents)))
  testthat::expect_true(any(grepl("\\b102\\b", contents)))
  testthat::expect_true(any(grepl("^WindSeverities", contents)))
  testthat::expect_true(any(grepl("0% to 20%", contents)))
  testthat::expect_true(any(grepl("outputs-wind/severity-\\{timestep\\}", contents)))
  testthat::expect_true(any(grepl("wind-summary-log\\.csv", contents)))
  testthat::expect_true(any(grepl("wind-events-log\\.csv", contents)))

  withr::deferred_run()
})

testthat::test_that("Original Wind rejects invalid WindEventParametersTable", {
  tmp_pth <- withr::local_tempdir("test_OriginalWind_")

  bad_min_gt_max <- data.frame(
    Ecoregion = "Eco1",
    MaxSize = 10,
    MeanSize = 5,
    MinSize = 20,
    WindRotationPeriod = 50L
  )

  testthat::expect_error(OriginalWind$new(
    path = tmp_pth,
    Timestep = 10L,
    WindEventParametersTable = bad_min_gt_max
  ))

  withr::deferred_run()
})

testthat::test_that("Original Wind rejects MapNames without {timestep}", {
  tmp_pth <- withr::local_tempdir("test_OriginalWind_")

  wep <- data.frame(
    Ecoregion = "Eco1",
    MaxSize = 100,
    MeanSize = 10,
    MinSize = 1,
    WindRotationPeriod = 50L
  )

  testthat::expect_error(OriginalWind$new(
    path = tmp_pth,
    Timestep = 10L,
    WindEventParametersTable = wep,
    MapNames = "outputs-wind/severity.tif" ## missing {timestep}
  ))

  withr::deferred_run()
})

testthat::test_that("Original Wind rejects WindSeverities not in decreasing order", {
  tmp_pth <- withr::local_tempdir("test_OriginalWind_")

  wep <- data.frame(
    Ecoregion = "Eco1",
    MaxSize = 100,
    MeanSize = 10,
    MinSize = 1,
    WindRotationPeriod = 50L
  )

  bad_severities <- data.frame(
    Severity = c(1L, 2L, 3L), ## increasing, not decreasing
    LowerAge = c(0L, 50L, 85L),
    UpperAge = c(50L, 85L, 100L),
    MortalityProbability = c(0.1, 0.5, 0.9)
  )

  testthat::expect_error(OriginalWind$new(
    path = tmp_pth,
    Timestep = 10L,
    WindEventParametersTable = wep,
    WindSeverities = bad_severities
  ))

  withr::deferred_run()
})

testthat::test_that("Original Wind event parameters are ones its parser and run accept", {
  ## Extension-Base-Wind 84ab061 src/InputParameterParser.cs:45-87 (sizes as doubles, the rotation
  ## period as an int, each ecoregion once); src/Event.cs:143-145, 161 divide by both
  ## RotationPeriod and MeanSize
  tmp_pth <- withr::local_tempdir("test_OriginalWind_")
  wep <- data.frame(
    Ecoregion = c("101", "102", "102", "a b"),
    MaxSize = c(400, 600, 600, 10),
    MeanSize = c(0, 200, 200, 20),
    MinSize = c(0, 6, 6, 1),
    WindRotationPeriod = c(100.5, 0, 50, 50)
  )
  testthat::expect_error(
    OriginalWind$new(path = tmp_pth, Timestep = 5L, WindEventParametersTable = wep),
    paste0(
      "WindEventParametersTable that LANDIS-II would reject:\n",
      "  Ecoregion must be one word: 'a b'\n",
      "  Ecoregion listed more than once: 102\n",
      "  sizes must have MinSize <= MeanSize <= MaxSize: a b (1, 20, 10)\n",
      "  MeanSize must be above 0 (Original Wind divides by it): 101 (0)\n",
      "  WindRotationPeriod must be a whole number of 1 or more (Original Wind divides by it): ",
      "101 (100.5), 102 (0)"
    ),
    fixed = TRUE
  )

  ## numbers are written as LANDIS-II reads them: no exponent, no decimals on whole numbers
  ok <- data.frame(
    Ecoregion = "101",
    MaxSize = 1e5,
    MeanSize = 100,
    MinSize = 4,
    WindRotationPeriod = 1e5
  )
  ext <- OriginalWind$new(path = tmp_pth, Timestep = 5L, WindEventParametersTable = ok)
  ext$write()
  contents <- readLines(file.path(tmp_pth, ext$files[1]))
  testthat::expect_true("101    100000    100    4    100000" %in% contents)
})

testthat::test_that("Original Wind severities run 5 to 1 over contiguous age bands", {
  ## Extension-Base-Wind 84ab061 src/InputParameterParser.cs:101-173 (severity numbers 5 down to 1;
  ## the first band starts at 0%, each starts where the one before ends, the last ends at 100%),
  ## src/Severity.cs:128-146 (ages 0-100%, probability 0-1)
  tmp_pth <- withr::local_tempdir("test_OriginalWind_")
  wep <- data.frame(
    Ecoregion = "101",
    MaxSize = 400,
    MeanSize = 100,
    MinSize = 4,
    WindRotationPeriod = 100L
  )
  ext <- OriginalWind$new(path = tmp_pth, Timestep = 5L, WindEventParametersTable = wep)
  testthat::expect_error(
    ext$WindSeverities <- data.frame(
      Severity = c(4L, 3L, 2L, 1L),
      LowerAge = c(5, 20, 60, 85),
      UpperAge = c(20, 50, 85, 90),
      MortalityProbability = c(0.05, 0.1, 1.5, 0.95)
    ),
    paste0(
      "WindSeverities that LANDIS-II would reject:\n",
      "  Severity must be 5, 4, 3, 2, 1 in that order: 4, 3, 2, 1\n",
      "  the first LowerAge must be 0: severity 4 (5)\n",
      "  each LowerAge must equal the UpperAge before it: severity 2 (60, after 50)\n",
      "  the last UpperAge must be 100: severity 1 (90)\n",
      "  MortalityProbability must be from 0 to 1: severity 2 (1.5)"
    ),
    fixed = TRUE
  )
  testthat::expect_error(
    ext$WindSeverities <- transform(defaultWindSeverities(), LowerAge = c(0, 20, 50, 90, 85)),
    paste0(
      "  ages must be from 0 to 100, with LowerAge <= UpperAge: severity 2 (90 to 85)\n",
      "  each LowerAge must equal the UpperAge before it: severity 2 (90, after 70)"
    ),
    fixed = TRUE
  )

  testthat::expect_error(
    ext$WindSeverities <- defaultWindSeverities()[0, ],
    "  Severity must be 5, 4, 3, 2, 1 in that order: none given",
    fixed = TRUE
  )

  ## a fractional band is written as given
  sev <- defaultWindSeverities()
  sev$UpperAge[1] <- sev$LowerAge[2] <- 12.5
  ext$WindSeverities <- sev
  ext$write()
  contents <- readLines(file.path(tmp_pth, ext$files[1]))
  testthat::expect_true("    5    0% to 12.5%    0.05" %in% contents)
  testthat::expect_true("    4    12.5% to 50%    0.1" %in% contents)
})

testthat::test_that("prepWindEventParametersTable keeps the five parameter columns, in order", {
  eco <- data.frame(
    WindRotationPeriod = c(500, 600),
    Ecoregion = c("eco1", "eco2"),
    Notes = "from the calibration",
    MinSize = 1,
    MeanSize = 10,
    MaxSize = 100
  )

  out <- prepWindEventParametersTable(eco)

  testthat::expect_named(
    out,
    c("Ecoregion", "MaxSize", "MeanSize", "MinSize", "WindRotationPeriod")
  )
  testthat::expect_equal(out$Ecoregion, c("eco1", "eco2"))
  testthat::expect_equal(out$WindRotationPeriod, c(500, 600))
  testthat::expect_error(
    prepWindEventParametersTable(eco[, -1]),
    "all(c(\"Ecoregion\"",
    fixed = TRUE
  )
  testthat::expect_error(prepWindEventParametersTable(as.list(eco)), "is.data.frame", fixed = TRUE)
})

testthat::test_that("Original Wind tables may be data.tables", {
  tmp_pth <- withr::local_tempdir("test_OriginalWind_")
  wep <- data.table::data.table(
    Ecoregion = c("101", "102"),
    MaxSize = c(400, 600),
    MeanSize = c(100, 200),
    MinSize = c(4, 6),
    WindRotationPeriod = c(100L, 50L)
  )
  ext <- OriginalWind$new(
    path = tmp_pth,
    Timestep = 5L,
    WindEventParametersTable = wep,
    WindSeverities = data.table::as.data.table(defaultWindSeverities())
  )
  ext$write()
  contents <- readLines(file.path(tmp_pth, ext$files[1]))
  testthat::expect_true(all(
    c("102    600    200    6    50", "    5    0% to 20%    0.05") %in% contents
  ))
})
