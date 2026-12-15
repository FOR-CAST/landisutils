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
