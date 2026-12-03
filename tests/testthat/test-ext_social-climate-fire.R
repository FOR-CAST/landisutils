testthat::test_that("Social-Climate-Fire inputs are properly created", {
  ## NOTE: all sample values from SCRAPPLE v3.0 test files (for LANDIS-II v7)
  ## <https://github.com/LANDIS-II-Foundation/Extension-Social-Climate-Fire/blob/master/Testing/Core7-SCRAPPLE3.0/scrapple.txt>
  ##
  ## The citation formerly named Core7-SCRAPPLE3.2, which does not exist upstream (Testing/ holds
  ## 1.0, 2.0, 2.6 and 3.0). Corrected to 3.0 by matching content, not by inference: the ignition
  ## and spread coefficients below (0.0059, 0.00050, -0.000010, -0.0002200) all appear in that file.
  ##
  ## TODO: this is a v7 reference, contrary to the Core8 convention the other ext tests follow.
  ## The v8 equivalent is Testing/Core8-SocialClimateFire4.3/Social-Climate-Fire-Inputs.txt
  ## (the config was renamed). Re-deriving these values against it is a separate change -- the
  ## numbers here would move, so it is not a citation edit.

  tmp_pth <- withr::local_tempdir("example_SocialClimateFire_")

  species_table <- tibble::tribble(
    ~SpeciesCode , ~AgeDBH , ~MaximumBarkThickness ,
    "PinuJeff"   ,     100 ,                    10 ,
    "PinuLamb"   ,     100 ,                    10 ,
    "CaloDecu"   ,     100 ,                    10 ,
    "AbieConc"   ,     100 ,                    10 ,
    "AbieMagn"   ,     100 ,                    10 ,
    "PinuCont"   ,     100 ,                    10 ,
    "PinuMont"   ,     100 ,                    10 ,
    "TsugMert"   ,     100 ,                    10 ,
    "PinuAlbi"   ,     100 ,                    10 ,
    "PopuTrem"   ,     100 ,                    10 ,
    "NonnResp"   ,     100 ,                    10 ,
    "NonnSeed"   ,     100 ,                    10 ,
    "FixnResp"   ,     100 ,                    10 ,
    "FixnSeed"   ,     100 ,                    10
  )

  species_file <- prepSpeciesData(
    df = species_table,
    type = "fire",
    path = tmp_pth,
    filename = "SCRPPLE_Spp_Table.csv"
  )

  ## don't need working files, they just need to exist
  acc_ign_map <- file.path(tmp_pth, "Accidental_Ignition_Map.img")
  ltg_ign_map <- file.path(tmp_pth, "Lightning_Ignition_Map.img")
  rx_ign_map <- file.path(tmp_pth, "Lightning_Ignition_Map.img")

  acc_supp_map <- file.path(tmp_pth, "suppress3.img")
  ltg_supp_map <- file.path(tmp_pth, "suppress3.img")
  rx_supp_map <- file.path(tmp_pth, "suppress3.img")

  gs_file <- file.path(tmp_pth, "GroundSlope.gis")
  ua_file <- file.path(tmp_pth, "UphillSlope.gis")
  cm_file <- file.path(tmp_pth, "random9.img")

  rx_zones <- file.path(tmp_pth, "fire-zones.gis") ## optional

  ## fmt: table
  raster_files <- c(
    acc_ign_map  , ltg_ign_map  , rx_ign_map  ,
    acc_supp_map , ltg_supp_map , rx_supp_map ,
    gs_file      , ua_file      , cm_file     ,
    rx_zones
  )
  purrr::walk2(.x = rep("", length(raster_files)), .y = raster_files, .f = writeLines)

  ltg_ign_coeffs <- c(-8.5, 0.03)
  acc_ign_coeffs <- c(-8.5, 0.03)

  ltg_ign_zip_coeffs <- c(-8.5, 0.03)
  acc_ign_zip_coeffs <- c(-8.5, 0.03)

  max_spread_area_coeffs <- c(10, -2.5, -2.5)

  spread_prob_coeffs <- c(-1.79, 0.06, -0.915, 0.0126)

  ## fmt: table
  site_mortality_coeffs <- c(
     0.0059     , 0.00050 , -0.000010 , -0.0002200 ,
    -0.00000050 , 0.00000 ,  0.00000
  )

  cohort_mortality_coeffs <- c(-0.703, -0.9908, 0.009)

  ladder_fuel_species <- c("AbieConc", "AbieMagn", "PinuJeff", "PinuCont")

  suppression_table <- tibble::tribble(
    ~IgnitionType , ~Mapcode , ~Suppress_Category_0 , ~FWI_Break_1 , ~Suppress_Category_1 , ~FWI_Break_2 , ~Suppress_Category_2 ,
    "Accidental"  ,        1 ,                   10 ,           20 ,                   20 ,           30 ,                    0 ,
    "Accidental"  ,        2 ,                   30 ,           20 ,                   95 ,           30 ,                   10 ,
    "Accidental"  ,        3 ,                   95 ,           20 ,                   95 ,           30 ,                   75 ,
    "Lightning"   ,        1 ,                   10 ,           20 ,                   20 ,           30 ,                    0 ,
    "Lightning"   ,        2 ,                   30 ,           20 ,                   95 ,           30 ,                   10 ,
    "Lightning"   ,        3 ,                   95 ,           20 ,                   95 ,           30 ,                   75 ,
    "Rx"          ,        1 ,                   10 ,           20 ,                   20 ,           30 ,                    0 ,
    "Rx"          ,        2 ,                   30 ,           20 ,                   95 ,           30 ,                   10 ,
    "Rx"          ,        3 ,                   95 ,           20 ,                   95 ,           30 ,                   75
  )

  suppression_file <- prepSuppression_CSV_File(
    suppression_table,
    path = tmp_pth,
    filename = "Example_Suppression_Input.csv"
  )

  deadwood <- tibble::tribble(
    ~species   , ~age ,
    "PinuJeff" ,   22 ,
    "CaloDecu" ,   33 ,
    "PinuCont" ,   38 ,
    "PinuLamb" ,   27 ,
    "AbieMagn" ,   28 ,
    "AbieConc" ,   29
  )

  ext_social_climate_fire <- SocialClimateFire$new(
    path = tmp_pth,
    Timestep = 1,
    TimeZeroPET = NULL, ## optional
    TimeZeroCWD = NULL, ## optional
    Species_CSV_File = species_file,

    ## ignition maps
    AccidentalIgnitionsMap = acc_ign_map,
    DynamicAccidentalIgnitionMaps = NULL, ## optional
    LightningIgnitionsMap = ltg_ign_map,
    DynamicLightningIgnitionMaps = NULL, ## optional
    RxIgnitionsMap = rx_ign_map,
    DynamicRxIgnitionMaps = NULL, ## optional

    ## suppression maps
    AccidentalSuppressionMap = acc_supp_map,
    LightningSuppressionMap = ltg_supp_map,
    RxSuppressionMap = rx_supp_map,
    DynamicAccidentalSuppressionMaps = NULL, ## optional

    ## topography files
    GroundSlopeMap = gs_file,
    UphillSlopeAzimuthMap = ua_file,
    ClayMap = cm_file,

    ## ignition model coefficients
    LightningIgnitionsCoeffs = ltg_ign_coeffs,
    AccidentalIgnitionsCoeffs = acc_ign_coeffs,
    IgnitionDistribution = "ZeroInflatedPoisson",
    LightningIgnitionsBinomialCoeffs = ltg_ign_zip_coeffs,
    AccidentalIgnitionsBinomialCoeffs = acc_ign_zip_coeffs,
    MaximumFineFuels = 500.0,

    ## prescribed fire burn window parameters
    MaximumRxWindSpeed = 80.0,
    MaximumRxFireWeatherIndex = 80.0, ## optional
    MinimumRxFireWeatherIndex = 1.0, ## optional
    MaximumRxTemperature = 35.0, ## optional
    MinimumRxRelativeHumidity = 22.0, ## optional
    MaximumRxFireIntensity = 1,
    NumberRxAnnualFires = 10,
    NumberRxDailyFires = 1,
    FirstDayRxFires = 2,
    LastDayRxFires = 300,
    TargetRxSize = 40,
    RxZonesMap = rx_zones, ## optional

    MaximumSpreadAreaCoeffs = max_spread_area_coeffs,
    SpreadProbabilityCoeffs = spread_prob_coeffs,
    SiteMortalityCoeffs = site_mortality_coeffs,
    CohortMortalityCoeffs = cohort_mortality_coeffs,

    LadderFuelMaxAge = 40, ## TODO
    LadderFuelSpeciesList = ladder_fuel_species,
    SuppressionMaxWindSpeed = 100,
    Suppression_CSV_File = suppression_file,
    DeadWoodTable = deadwood
  )

  ext_social_climate_fire$write()

  testthat::expect_true(all(file.exists(file.path(tmp_pth, ext_social_climate_fire$files))))

  withr::deferred_run()
})

testthat::test_that("insertDeadWoodTable with no table writes the keyword alone", {
  testthat::expect_identical(as.character(insertDeadWoodTable()), c("DeadWoodTable", ""))
  testthat::expect_identical(as.character(insertDeadWoodTable(NA)), c("DeadWoodTable", ""))
})

## A SocialClimateFire whose constructor sets only `path`, so one field can be tested on its own
## without the full set of required inputs.
.bare_scf <- function(env = parent.frame()) {
  R6::R6Class(
    "BareSocialClimateFire",
    inherit = SocialClimateFire,
    public = list(initialize = function(path) {
      self$path <- path
      invisible(self)
    })
  )$new(withr::local_tempdir("test_SocialClimateFire_", .local_envir = env))
}

testthat::test_that("the Dynamic*Maps fields keep a data.frame of years and files", {
  scf <- .bare_scf()
  maps <- data.frame(
    Year = c(10L, 20L),
    FileName = file.path(scf$path, c("ign-10.tif", "ign-20.tif"))
  )
  ## kept relative to the extension's directory, as every other map path is
  rel <- data.frame(Year = c(10L, 20L), FileName = c("ign-10.tif", "ign-20.tif"))
  none <- data.frame(Year = integer(0), FileName = character(0))
  fields <- c(
    "DynamicAccidentalIgnitionMaps",
    "DynamicLightningIgnitionMaps",
    "DynamicRxIgnitionMaps",
    "DynamicAccidentalSuppressionMaps"
  )

  for (f in fields) {
    scf[[f]] <- maps
    testthat::expect_identical(scf[[f]], rel, info = f)
    ## an empty table is a table too, not a missing value
    scf[[f]] <- none[0L, ]
    testthat::expect_identical(scf[[f]], none, info = f)
    scf[[f]] <- NULL
    testthat::expect_identical(scf[[f]], none, info = f)
    scf[[f]] <- NA
    testthat::expect_identical(scf[[f]], none, info = f)
    testthat::expect_error(scf[[f]] <- "maps.txt", "data.frame", info = f)
  }

  scf$DynamicLightningIgnitionMaps <- maps
  out <- insertDynamicTable("DynamicLightningIgnitionMaps", scf$DynamicLightningIgnitionMaps)
  testthat::expect_identical(as.character(out[4:5]), c("10    ign-10.tif", "20    ign-20.tif"))
})

testthat::test_that("DeadWoodTable and RxZonesMap fall back to empty values when unset", {
  scf <- .bare_scf()
  none <- data.frame(Species = character(0), Age = integer(0))

  scf$DeadWoodTable <- NULL
  testthat::expect_identical(scf$DeadWoodTable, none)
  scf$DeadWoodTable <- NA
  testthat::expect_identical(scf$DeadWoodTable, none)
  testthat::expect_error(scf$DeadWoodTable <- "deadwood.csv", "data.frame")
  testthat::expect_error(scf$DeadWoodTable <- data.frame(a = 1, b = 2, c = 3), "ncol")

  deadwood <- data.frame(Species = c("PinuJeff", "CaloDecu"), Age = c(22L, 33L))
  scf$DeadWoodTable <- deadwood
  testthat::expect_identical(
    as.character(insertDeadWoodTable(scf$DeadWoodTable)),
    c("DeadWoodTable", "PinuJeff    22", "CaloDecu    33", "")
  )

  scf$RxZonesMap <- NULL
  testthat::expect_true(is.na(scf$RxZonesMap))
  scf$RxZonesMap <- file.path(scf$path, "fire-zones.tif")
  testthat::expect_identical(as.character(scf$RxZonesMap), "fire-zones.tif")
})

testthat::test_that("write() puts each Dynamic*Maps table where the parser reads it and stages its maps", {
  ## The extension's InputParameterParser.cs reads each table, when present, after its static map
  ## and until the next keyword: the three ignition tables before LightningIgnitionsMap,
  ## RxIgnitionsMap and AccidentalSuppressionMap, and the suppression table after RxSuppressionMap
  ## and before GroundSlopeMap.
  tmp_pth <- withr::local_tempdir("test_SocialClimateFire_dynamic_")
  maps <- c("acc-10.tif", "ltg-10.tif", "rx-10.tif", "supp-10.tif", "supp-20.tif")
  for (f in maps) {
    writeLines("", file.path(tmp_pth, f))
  }
  table_of <- function(year, file) data.frame(Year = year, FileName = file.path(tmp_pth, file))

  ext <- .scf_writable(
    tmp_pth,
    DynamicAccidentalIgnitionMaps = table_of(10L, maps[[1L]]),
    DynamicLightningIgnitionMaps = table_of(10L, maps[[2L]]),
    DynamicRxIgnitionMaps = table_of(10L, maps[[3L]]),
    DynamicAccidentalSuppressionMaps = table_of(c(10L, 20L), maps[4:5])
  )
  ext$write()

  lines <- trimws(readLines(file.path(tmp_pth, ext$files[[1L]])))
  keyword <- sub("\\s.*$", "", lines)
  at <- function(x) match(x, keyword)
  order <- c(
    "AccidentalIgnitionsMap",
    "DynamicAccidentalIgnitionMaps",
    "LightningIgnitionsMap",
    "DynamicLightningIgnitionMaps",
    "RxIgnitionsMap",
    "DynamicRxIgnitionMaps",
    "AccidentalSuppressionMap",
    "LightningSuppressionMap",
    "RxSuppressionMap",
    "DynamicAccidentalSuppressionMaps",
    "GroundSlopeMap"
  )
  testthat::expect_false(anyNA(at(order)))
  testthat::expect_false(is.unsorted(at(order)))

  ## the suppression table's rows sit between its keyword and GroundSlopeMap, with relative paths
  rows <- lines[seq(at("DynamicAccidentalSuppressionMaps") + 1L, at("GroundSlopeMap") - 1L)]
  rows <- rows[nzchar(rows) & !startsWith(rows, ">>")]
  testthat::expect_identical(rows, c("10    supp-10.tif", "20    supp-20.tif"))

  ## every map a table names is registered, so it is staged with the scenario
  testthat::expect_true(all(maps %in% ext$files))
})
