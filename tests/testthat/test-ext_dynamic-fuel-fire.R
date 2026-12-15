testthat::test_that("Dynamic Fuel & Fire inputs are properly created", {
  tmp_pth <- withr::local_tempdir("test_DynamicFireFuels_")

  ## NOTE: all sample values from Dynamic Fire v4.0 test files (for LANDIS-II v8)
  ## <https://github.com/LANDIS-II-Foundation/Extension-Dynamic-Fire-System/blob/master/testings/Core8-DynamicFire4.1/dynamic-fire_SetUpFire.txt>

  fire_sizes <- tibble::tribble(
    ~EcoCode , ~EcoName , ~Mu , ~Sigma , ~Max , ~SpFMCLo , ~SpFMCHi , ~SpHiProp , ~SumFMCLo , ~SumFMCHi , ~SumHiProp , ~FallFMCLo , ~FallFMCHi , ~FallHiProp , ~OpenFuelIndex , ~NumFires ,
           1 , "fire1"  , 4.0 , 0.1    ,   50 ,       85 ,      100 , 0.50      ,        92 ,       120 , 0.50       ,        120 ,        120 , 0.50        ,              2 , 0.5       ,
           2 , "fire2"  , 4.5 , 0.3    ,   50 ,       85 ,      105 , 0.70      ,        94 ,       120 , 0.40       ,        120 ,        120 , 0.50        ,              2 , 0.2       ,
           3 , "fire3"  , 5.0 , 0.5    ,   50 ,       85 ,      110 , 0.60      ,        90 ,       120 , 0.70       ,        120 ,        120 , 0.50        ,             16 , 0.1       ,
  )

  dyn_ecoregion <- prepDynamicEcoregionTable() ## optional

  season <- tibble::tribble(
    ~Name    , ~LeafStatus , ~PropFire , ~PercentCuring , ~DayLengthProp ,
    "Spring" , "LeafOff"   , 0.20      ,             50 , 1.0            ,
    "Summer" , "LeafOn"    , 0.50      ,             51 , 1.0            ,
    "Fall"   , "LeafOff"   , 0.30      ,            100 , 1.0
  )

  fuel_type <- defaultFuelTypeTable()

  fire_damage <- defaultFireDamageTable()

  log_file <- file.path(tmp_pth, "fire/dynamic-fire-event-log.csv")
  sum_log_file <- file.path(tmp_pth, "fire/summary-log.csv")

  ## these files don't need to be functional, just need to exist
  ifrm_file <- file.path(tmp_pth, "Ecoregions.tif")
  gs_file <- file.path(tmp_pth, "GroundSlope.tif")
  ua_file <- file.path(tmp_pth, "UphillSlope.tif")
  iwdb_file <- file.path(tmp_pth, "dynamic-fire_WeatherData.csv")
  spp_csv <- file.path(tmp_pth, "DynamicFire_Spp_Table.csv")

  all_files <- c(ifrm_file, gs_file, ua_file, iwdb_file, spp_csv)
  purrr::walk2(.x = rep("", length(all_files)), .y = all_files, .f = writeLines)

  ## create the dynamic fire extension config object
  ext_dyn_fire <- DynamicFire$new(
    path = tmp_pth,
    Timestep = 10,
    Species_CSV_File = spp_csv,
    EventSizeType = "size_based",
    BuildUpIndex = "yes",
    WeatherRandomizer = 0L,
    FireSizesTable = fire_sizes,
    InitialFireEcoregionsMap = ifrm_file,
    DynamicEcoregionTable = dyn_ecoregion, ## optional
    GroundSlopeFile = gs_file,
    UphillSlopeAzimuthMap = ua_file,
    SeasonTable = season,
    InitialWeatherDatabase = iwdb_file,
    DynamicWeatherTable = NULL, ## not used
    FuelTypeTable = fuel_type,
    SeverityCalibrationFactor = 1.0,
    FireDamageTable = fire_damage,
    MapNames = NULL, # use default
    LogFile = log_file,
    SummaryLogFile = sum_log_file
  )

  ext_dyn_fire$write()

  testthat::expect_true(all(file.exists(file.path(tmp_pth, ext_dyn_fire$files))))
  testthat::expect_contains(ext_dyn_fire$files, basename(iwdb_file))

  ## NOTE: all sample values from Dynamic Fuels v4.0 test files (for LANDIS-II v8)
  ## <https://github.com/LANDIS-II-Foundation/Extension-Dynamic-Fire-System/blob/master/testings/Core8-DynamicFire4.1/dynamic-fire_SetUpFuel.txt>

  spp_fuel_coeffs <- tibble::tribble(
    ~Species   , ~FuelCoefficient ,
    "abiebals" , 1.00             ,
    "acerrubr" , 0.50             ,
    "acersacc" , 1.00             ,
    "betualle" , 1.00             ,
    "fraxamer" , 1.00             ,
    "piceglau" , 1.00             ,
    "pinubank" , 1.00             ,
    "pinuresi" , 1.00             ,
    "pinustro" , 1.00             ,
    "poputrem" , 1.00             ,
    "querelli" , 1.00             ,
    "querrubr" , 1.00             ,
    "thujocci" , 1.00             ,
    "tiliamer" , 1.00
  )

  fuel_types <- tibble::tribble(
    ~FuelType , ~BaseFuel           , ~AgeMin , ~AgeMax , ~Species                                                                                                         ,
            1 , "Conifer"           ,       0 ,     900 , list("thujocci")                                                                                                 ,
            2 , "Conifer"           ,       0 ,     500 , list("piceglau", "abiebals")                                                                                     ,
            3 , "Conifer"           ,      41 ,     100 , list("pinubank")                                                                                                 ,
            4 , "Conifer"           ,       0 ,      40 , list("pinubank")                                                                                                 ,
           16 , "Open"              ,       0 ,      20 , list("pinustro", "pinuresi")                                                                                     ,
            5 , "Conifer"           ,      20 ,     400 , list("pinustro", "pinuresi")                                                                                     ,
            6 , "ConiferPlantation" ,       0 ,     100 , list("piceglau", "-abiebals", "-pinubank", "-pinustro")                                                          ,
            8 , "Deciduous"         ,       0 ,     300 , list("acerrubr", "acersacc", "betualle", "fraxamer", "poputrem", "betupapy", "querelli", "querrubr", "tiliamer")
  )

  ## Three fields per the user guide (2.8): fuel type index, duration in years, and the
  ## trigger -- a harvest prescription name or a FireSeverityN / WindSeverityN keyword.
  disturb_conv <- tibble::tribble(
    ~Fuel , ~Duration , ~Prescription    ,
       14 ,        20 , "WindSeverity3"  ,
       13 ,        20 , "MaxAgeClearcut" ,
       15 ,        20 , "WindSeverity5"
  )

  ## create the dynamic fuels extension config object
  ext_dyn_fuel <- DynamicFuels$new(
    path = tmp_pth,
    Timestep = 10,
    SpeciesFuelCoefficients = spp_fuel_coeffs,
    HardwoodMaximum = 15L,
    DeadFirMaxAge = 15L, ## not needed w/o BDA extension
    FuelTypes = fuel_types,
    EcoregionTable = data.frame(FuelType = integer(0), Ecoregion = character(0)),
    DisturbanceConversionTable = disturb_conv,
    MapFileNames = NULL, ## use default
    PctConiferFileName = NULL, ## use default
    PctDeadFirFileName = NULL ## use default
  )

  ext_dyn_fuel$write()

  testthat::expect_true(all(file.exists(file.path(tmp_pth, ext_dyn_fuel$files))))

  withr::deferred_run()
})

testthat::test_that("insertSeasonTable quantises ProportionFire to dyadic 1/128 (float-exact sum 1.0)", {
  ## The Dynamic Fire System reads ProportionFire as single-precision float and rejects the table
  ## ("Season Probabilities don't add to 1.0") unless the values sum to 1.0 with ~zero tolerance.
  ## Arbitrary decimals (e.g. NFDB counts / total) fail; insertSeasonTable() must quantise them to
  ## dyadic 1/128 fractions, which are float-exact and sum to exactly 1.0.
  season <- tibble::tribble(
    ~Name    , ~LeafStatus , ~PropFire , ~PercentCuring , ~DayLengthProp ,
    "Spring" , "LeafOff"   , 0.5357    ,             50 , 1.0            ,
    "Summer" , "LeafOn"    , 0.4345    ,             51 , 1.0            ,
    "Fall"   , "LeafOff"   , 0.0298    ,            100 , 1.0
  )

  lines <- insertSeasonTable(season)
  rows <- grep("^(Spring|Summer|Fall)\\b", lines, value = TRUE)
  props <- as.numeric(vapply(strsplit(trimws(rows), "\\s+"), `[`, character(1L), 3L))

  testthat::expect_length(props, 3L)
  testthat::expect_equal(sum(props), 1.0) ## exact dyadic sum
  testthat::expect_equal(props * 128, round(props * 128)) ## each value is k/128
})

testthat::test_that("the Dynamic Fuels table templates are accepted by DynamicFuels", {
  tmp_pth <- withr::local_tempdir("test_DynamicFuels_templates_")

  fuel_types <- testthat::expect_silent(prepFuelTypesTable())
  conversion <- testthat::expect_silent(prepDisturbanceConversionTable())
  testthat::expect_identical(nrow(fuel_types), 0L)
  testthat::expect_identical(nrow(conversion), 0L)

  ext <- DynamicFuels$new(
    path = tmp_pth,
    SpeciesFuelCoefficients = data.frame(Species = character(0), FuelCoefficient = numeric(0)),
    FuelTypes = fuel_types,
    DisturbanceConversionTable = conversion
  )
  testthat::expect_identical(ext$FuelTypes, fuel_types)
  testthat::expect_identical(ext$DisturbanceConversionTable, conversion)
})

testthat::test_that("DynamicFuels builds and writes with its default tables", {
  ## The extension's InputParametersParser.cs reads the species coefficient rows, with no keyword
  ## and possibly none, up to HardwoodMaximum, and requires the FuelTypes and
  ## DisturbanceConversionTable keywords, each with zero or more rows.
  tmp_pth <- withr::local_tempdir("test_DynamicFuels_defaults_")
  ext <- DynamicFuels$new(path = tmp_pth)

  testthat::expect_identical(nrow(ext$SpeciesFuelCoefficients), 0L)
  testthat::expect_identical(ext$FuelTypes, prepFuelTypesTable())
  testthat::expect_identical(ext$DisturbanceConversionTable, prepDisturbanceConversionTable())

  ext$write()
  lines <- trimws(readLines(file.path(tmp_pth, ext$files[[1L]])))
  data_lines <- lines[nzchar(lines) & !startsWith(lines, ">>")]
  keyword <- sub("\\s.*$", "", data_lines)
  ## no coefficient row between Timestep and HardwoodMaximum
  testthat::expect_identical(match("HardwoodMaximum", keyword), match("Timestep", keyword) + 1L)
  ## the two required tables are written, empty
  testthat::expect_identical(keyword[match("FuelTypes", keyword) + 1L], "EcoregionTable")
  testthat::expect_identical(
    keyword[match("DisturbanceConversionTable", keyword) + 1L],
    "MapFileNames"
  )
})

testthat::test_that("the Dynamic Fuels tables are written without exponents and refuse NA", {
  out <- as.character(insertDisturbanceConversionTable(data.frame(
    Fuel = 2,
    Duration = 100000,
    Prescription = "FireSeverity3"
  )))
  testthat::expect_identical(out[[4L]], "2    100000    FireSeverity3")
  testthat::expect_error(
    insertEcoregionTable(data.frame(FuelType = 1, Ecoregion = NA)),
    "Ecoregion must not be NA: row 1",
    fixed = TRUE
  )
  testthat::expect_identical(
    as.character(insertSpeciesFuelCoefficients(data.frame(Species = "pinubank", Coef = 0.5)))[[4L]],
    "pinubank    0.5"
  )
})

testthat::test_that("DynamicFuels refuses species coefficients its parser rejects", {
  tmp_pth <- withr::local_tempdir("test_DynamicFuels_coefficients_")
  ext <- DynamicFuels$new(path = tmp_pth)
  bad <- data.frame(
    Species = c("abiebals", "abiebals", "acer rubr"),
    FuelCoefficient = c(1, NA, 0.5)
  )
  testthat::expect_error(
    ext$SpeciesFuelCoefficients <- bad,
    "Species listed twice: abiebals",
    fixed = TRUE
  )
  testthat::expect_error(
    ext$SpeciesFuelCoefficients <- bad,
    "Species must be one word: row 3 (acer rubr)",
    fixed = TRUE
  )
  testthat::expect_error(
    ext$SpeciesFuelCoefficients <- bad,
    "FuelCoefficient must be a number: row 2 (NA)",
    fixed = TRUE
  )
  testthat::expect_error(
    ext$SpeciesFuelCoefficients <- data.frame(Species = "abiebals"),
    "SpeciesFuelCoefficients must have 2 columns"
  )
})

testthat::test_that("DynamicFuels refuses scalars its parser rejects or would read differently", {
  tmp_pth <- withr::local_tempdir("test_DynamicFuels_scalars_")
  ext <- DynamicFuels$new(path = tmp_pth)
  testthat::expect_error(
    ext$DeadFirMaxAge <- 150,
    "DeadFirMaxAge must be a whole number from 0 to 100; got 150",
    fixed = TRUE
  )
  testthat::expect_error(
    ext$DeadFirMaxAge <- 15.5,
    "DeadFirMaxAge must be a whole number from 0 to 100; got 15.5",
    fixed = TRUE
  )
  ## as.integer() would have written 2
  testthat::expect_error(
    ext$HardwoodMaximum <- 2.5,
    "HardwoodMaximum must be a whole number from 0 to 100; got 2.5",
    fixed = TRUE
  )
})

testthat::test_that("DynamicFuels refuses fuel types its parser rejects", {
  tmp_pth <- withr::local_tempdir("test_DynamicFuels_types_")
  ext <- DynamicFuels$new(path = tmp_pth)
  ## NOTE: rows 2 and 6 of the FuelTypes table in the Core8 Dynamic Fuels test input,
  ## <https://github.com/LANDIS-II-Foundation/Extension-Dynamic-Biomass-Fuels/blob/master/testings/Core8-DynamicFuels4.0/dynamic-fire_SetUpFuel.txt>,
  ## are accepted
  core8 <- tibble::tribble(
    ~FuelType , ~BaseFuel           , ~AgeMin , ~AgeMax , ~Species                                                ,
            2 , "Conifer"           ,       0 ,     500 , list("piceglau", "abiebals")                            ,
            6 , "ConiferPlantation" ,       0 ,     100 , list("piceglau", "-abiebals", "-pinubank", "-pinustro")
  )
  ext$FuelTypes <- core8
  testthat::expect_identical(ext$FuelTypes, core8)

  bad <- tibble::tribble(
    ~FuelType , ~BaseFuel , ~AgeMin , ~AgeMax , ~Species                      ,
          100 , "Conifer" ,  0      ,     500 , list("piceglau")              ,
            2 , "conifer" , 10      ,       5 , list("piceglau", "-piceglau") ,
            2 , "Open"    , -1.5    ,      20 , list("-")                     ,
            3 , "Open"    ,  0      ,      20 , list()
  )
  for (msg in c(
    "FuelType must be a whole number from 1 to 99: row 1 (100)",
    "FuelType listed twice: 2",
    paste0(
      "BaseFuel must be one of Conifer, ConiferPlantation, Deciduous, Open, NoFuel, Slash: ",
      "FuelType 2 (conifer)"
    ),
    "AgeMin must be a whole number of 0 or more: FuelType 2 (-1.5)",
    "AgeMax must be a whole number no less than AgeMin: FuelType 2 (10 to 5)",
    "Species listed twice in a row: FuelType 2 (piceglau)",
    "Species must name a species after \"-\": FuelType 2",
    "Species must list at least one species: FuelType 3"
  )) {
    testthat::expect_error(ext$FuelTypes <- bad, msg, fixed = TRUE)
  }
})

testthat::test_that("DynamicFuels refuses ecoregion and conversion rows its parser rejects", {
  tmp_pth <- withr::local_tempdir("test_DynamicFuels_tables_")
  ext <- DynamicFuels$new(path = tmp_pth)

  eco <- data.frame(FuelType = c(2, 2, 3), Ecoregion = c("eco1", "eco2 eco2", ""))
  for (msg in c(
    paste0(
      "FuelType listed twice (Dynamic Fuels keeps only the last row; list its ecoregions in one ",
      "row, separated by spaces): 2"
    ),
    "Ecoregion listed twice in a row: FuelType 2 (eco2)",
    "Ecoregion must name at least one ecoregion: FuelType 3"
  )) {
    testthat::expect_error(ext$EcoregionTable <- eco, msg, fixed = TRUE)
  }
  testthat::expect_error(
    ext$EcoregionTable <- cbind(eco, Extra = 1),
    "EcoregionTable must have 2 columns: fuel type, then ecoregion names",
    fixed = TRUE
  )

  conv <- data.frame(Fuel = c(1, 14), Duration = c(20, 0), Prescription = c("WindSeverity3", " "))
  for (msg in c(
    "Fuel must be a whole number from 2 to 100: row 1 (1)",
    "Duration must be a whole number of 1 or more: row 2 (0)",
    "Prescription must name a prescription or severity: row 2"
  )) {
    testthat::expect_error(ext$DisturbanceConversionTable <- conv, msg, fixed = TRUE)
  }
})

testthat::test_that("DynamicFuels write() needs each EcoregionTable fuel type in FuelTypes", {
  tmp_pth <- withr::local_tempdir("test_DynamicFuels_write_")
  ext <- DynamicFuels$new(
    path = tmp_pth,
    FuelTypes = tibble::tribble(
      ~FuelType , ~BaseFuel , ~AgeMin , ~AgeMax , ~Species         ,
              2 , "Conifer" ,       0 ,     500 , list("piceglau")
    ),
    EcoregionTable = data.frame(FuelType = c(2, 7), Ecoregion = c("eco1", "eco2"))
  )
  testthat::expect_error(
    ext$write(),
    paste0(
      "EcoregionTable fuel types not in FuelTypes (Dynamic Fuels stops with \"was not previously ",
      "listed\"): 7"
    ),
    fixed = TRUE
  )
})
