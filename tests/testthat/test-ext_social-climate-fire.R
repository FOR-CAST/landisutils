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
  testthat::expect_error(
    scf$DeadWoodTable <- data.frame(a = 1, b = 2, c = 3),
    "DeadWoodTable must have 2 columns: species and minimum age",
    fixed = TRUE
  )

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

## NOTE: the tests below take their values from the Core8 input,
## Testing/Core8-SocialClimateFire4.0/Social-Climate-Fire-Inputs.txt
## <https://github.com/LANDIS-II-Foundation/Extension-Social-Climate-Fire/tree/master/Testing/Core8-SocialClimateFire4.0>

testthat::test_that("SocialClimateFire refuses coefficients and scalars its parser cannot read", {
  ext <- .scf_writable(withr::local_tempdir("test_SCF_scalars_"))
  for (case in list(
    list(
      "LightningIgnitionsCoeffs",
      c(-8.5, NA),
      "LightningIgnitionsCoeffs must be 2 finite numbers; got -8.5, NA"
    ),
    list(
      "AccidentalIgnitionsCoeffs",
      -8.5,
      "AccidentalIgnitionsCoeffs must be 2 finite numbers; got -8.5"
    ),
    list(
      "MaximumSpreadAreaCoeffs",
      c(100, 0.5, Inf),
      "MaximumSpreadAreaCoeffs must be 3 finite numbers"
    ),
    list(
      "SpreadProbabilityCoeffs",
      c(-1.79, 0.06, -0.915),
      "SpreadProbabilityCoeffs must be 4 finite numbers"
    ),
    list(
      "SiteMortalityCoeffs",
      c("0.0059", "0.0005", "-0.00001", "-0.00022", "-0.0000005", "0", "0"),
      "SiteMortalityCoeffs must be 7 finite numbers"
    ),
    list(
      "CohortMortalityCoeffs",
      c(-0.703, -0.9908, NA),
      "CohortMortalityCoeffs must be 3 finite numbers"
    ),
    list(
      "LightningIgnitionsBinomialCoeffs",
      c(-8.5, NA),
      "LightningIgnitionsBinomialCoeffs must be 2 finite numbers"
    ),
    list(
      "MaximumFineFuels",
      0,
      "MaximumFineFuels must be a number above 0 (fine fuels are divided by it); got 0"
    ),
    list("MaximumRxWindSpeed", "80.0", "MaximumRxWindSpeed must be a number; got 80.0"),
    list("MaximumRxTemperature", "hot", "MaximumRxTemperature must be a number; got hot"),
    list("TimeZeroPET", "high", "TimeZeroPET must be a number; got high"),
    list("TimeZeroCWD", "low", "TimeZeroCWD must be a number; got low"),
    list("MaximumRxFireIntensity", 1.5, "MaximumRxFireIntensity must be a whole number; got 1.5"),
    list("NumberRxAnnualFires", 10.5, "NumberRxAnnualFires must be a whole number; got 10.5"),
    list("NumberRxDailyFires", 1.5, "NumberRxDailyFires must be a whole number; got 1.5"),
    list("FirstDayRxFires", 2.5, "FirstDayRxFires must be a whole number; got 2.5"),
    list("LastDayRxFires", 300.5, "LastDayRxFires must be a whole number; got 300.5"),
    list("TargetRxSize", 40.5, "TargetRxSize must be a whole number; got 40.5"),
    list("LadderFuelMaxAge", 40.5, "LadderFuelMaxAge must be a whole number; got 40.5"),
    list(
      "SuppressionMaxWindSpeed",
      100.5,
      "SuppressionMaxWindSpeed must be a whole number; got 100.5"
    )
  )) {
    testthat::expect_error(ext[[case[[1L]]]] <- case[[2L]], case[[3L]], fixed = TRUE)
  }
  ## the parser reads none of R's "Inf" or "-Inf" (Library-Utilities 1293ebe,
  ## src/input/InputValues.cs:22-36)
  for (f in c(
    "TimeZeroPET",
    "TimeZeroCWD",
    "MaximumRxWindSpeed",
    "MaximumRxFireWeatherIndex",
    "MinimumRxFireWeatherIndex",
    "MaximumRxTemperature",
    "MinimumRxRelativeHumidity"
  )) {
    testthat::expect_error(
      ext[[f]] <- Inf,
      paste0(f, " must be a finite number; got Inf"),
      fixed = TRUE
    )
  }
  for (f in c(
    "MaximumRxFireIntensity",
    "NumberRxAnnualFires",
    "NumberRxDailyFires",
    "FirstDayRxFires",
    "LastDayRxFires",
    "TargetRxSize",
    "LadderFuelMaxAge",
    "SuppressionMaxWindSpeed"
  )) {
    testthat::expect_error(
      ext[[f]] <- -Inf,
      paste0(f, " must be a finite whole number; got -Inf"),
      fixed = TRUE
    )
  }

  ## unset optional values stay unset, and the binomial pair may be left as NA under Poisson
  ext$MaximumRxTemperature <- NULL
  testthat::expect_identical(ext$MaximumRxTemperature, NA_real_)
  ext$LightningIgnitionsBinomialCoeffs <- c(NA, NA)
  testthat::expect_identical(ext$LightningIgnitionsBinomialCoeffs, c(NA, NA))
})

testthat::test_that("a MaximumRxFireIntensity outside 1 to 10 warns", {
  ext <- .scf_writable(withr::local_tempdir("test_SCF_rx_intensity_"))
  ext$MaximumRxFireIntensity <- 1 ## the Core8 value
  testthat::expect_warning(
    ext$MaximumRxFireIntensity <- 0,
    paste0(
      "MaximumRxFireIntensity of 0 is outside 1 to 10, the range of fire intensity: Social Climate ",
      "Fire caps prescribed fires at 0 (it keeps the value in a byte)"
    ),
    fixed = TRUE
  )
  testthat::expect_warning(
    ext$MaximumRxFireIntensity <- -1,
    "caps prescribed fires at 255",
    fixed = TRUE
  )
})

testthat::test_that("SocialClimateFire write() needs AccidentalSuppressionMap and an Rx window with days", {
  ext <- .scf_writable(withr::local_tempdir("test_SCF_write_"))
  ext$AccidentalSuppressionMap <- NULL
  testthat::expect_error(ext$write(), "AccidentalSuppressionMap", fixed = TRUE)

  ext <- .scf_writable(withr::local_tempdir("test_SCF_rx_window_"))
  ext$NumberRxAnnualFires <- 10
  ext$FirstDayRxFires <- 300
  ext$LastDayRxFires <- 2
  testthat::expect_warning(
    ext$write(),
    paste0(
      "FirstDayRxFires (300) and LastDayRxFires (2) leave no day for prescribed fires: Social ",
      "Climate Fire starts them on days FirstDayRxFires to LastDayRxFires - 1, of days 0 to 363"
    ),
    fixed = TRUE
  )
  ext$NumberRxAnnualFires <- 0
  testthat::expect_no_warning(ext$write())
})

testthat::test_that("the binomial coefficients are written under ZeroInflatedPoisson only", {
  tmp_pth <- withr::local_tempdir("test_SCF_binomial_")
  conf <- file.path(tmp_pth, "social-climate-fire.txt")
  ext <- .scf_writable(tmp_pth)
  ext$write()
  testthat::expect_no_match(readLines(conf), "Binomial")

  ext$LightningIgnitionsBinomialCoeffs <- c(-8.5, 0.03)
  testthat::expect_warning(
    ext$write(),
    paste0(
      "IgnitionDistribution is Poisson, so the binomial coefficients are not written: Social ",
      "Climate Fire reads them only under ZeroInflatedPoisson"
    ),
    fixed = TRUE
  )
  testthat::expect_no_match(readLines(conf), "Binomial")

  ext$IgnitionDistribution <- "ZeroInflatedPoisson"
  testthat::expect_error(
    ext$write(),
    paste0(
      "IgnitionDistribution ZeroInflatedPoisson needs LightningIgnitionsBinomialCoeffs and ",
      "AccidentalIgnitionsBinomialCoeffs, 2 finite numbers each"
    ),
    fixed = TRUE
  )
  ext$AccidentalIgnitionsBinomialCoeffs <- c(-8.5, 0.03)
  ext$write()
  x <- readLines(conf)
  testthat::expect_identical(
    grep("Binomial", x, value = TRUE),
    c(
      "LightningIgnitionsBinomialB0    -8.5",
      "LightningIgnitionsBinomialB1    0.03",
      "AccidentalIgnitionsBinomialB0    -8.5",
      "AccidentalIgnitionsBinomialB1    0.03"
    )
  )
})

testthat::test_that("prepSuppression_CSV_File refuses rows Social Climate Fire would reject", {
  tmp_pth <- withr::local_tempdir("test_SCF_suppression_")
  core8 <- .core8_suppression()
  f <- testthat::expect_no_condition(prepSuppression_CSV_File(core8, tmp_pth))
  ## the FWI breaks are doubles, written with a decimal point so the CSVParser does not type them
  ## Int32 from the first 5 rows and then stop at a later fraction (see .as_landis_double())
  testthat::expect_identical(readLines(f)[2L], "\"Accidental\",1,10,20.0,20,30.0,0")
  frac <- core8
  frac$FWI_Break_1[9L] <- 20.5
  f <- prepSuppression_CSV_File(frac, tmp_pth)
  testthat::expect_identical(readLines(f)[10L], "\"Rx\",3,95,20.5,95,30.0,75")
  ## the parser lowers each ignition type, and reads Prescribed as Rx
  ok <- core8
  ok$IgnitionType <- rep(c("accidental", "LIGHTNING", "Prescribed"), each = 3L)
  testthat::expect_no_condition(prepSuppression_CSV_File(ok, tmp_pth))

  testthat::expect_error(
    prepSuppression_CSV_File(as.matrix(core8), tmp_pth),
    "Suppression table must be a data.frame",
    fixed = TRUE
  )
  testthat::expect_error(
    prepSuppression_CSV_File(core8[, -6L], tmp_pth),
    paste0(
      "Suppression table must have each of the columns IgnitionType, MapCode, FWI_Break_1, ",
      "FWI_Break_2, Suppress_Category_0, Suppress_Category_1, Suppress_Category_2 once, in any ",
      "case (Social Climate Fire reads them by name); missing: FWI_Break_2"
    ),
    fixed = TRUE
  )
  testthat::expect_error(
    prepSuppression_CSV_File(cbind(core8, MapCode = 1L), tmp_pth),
    "given more than once: MapCode",
    fixed = TRUE
  )

  bad <- core8
  bad$IgnitionType[4L] <- "Lightening"
  bad$Mapcode[1:2] <- c(4, 1.5)
  bad$FWI_Break_1[3L] <- -1
  bad$Suppress_Category_0[5L] <- 101
  bad$Suppress_Category_2[6L] <- 50.5
  bad$IgnitionType[9L] <- "Prescribed"
  bad$Mapcode[9L] <- 2L ## row 8 is Rx 2
  err <- testthat::expect_error(prepSuppression_CSV_File(bad, tmp_pth))
  testthat::expect_identical(
    conditionMessage(err),
    paste0(
      "Suppression table that LANDIS-II would reject:\n",
      "  MapCode must be a whole number from 0 to 3: row 1 (4), row 2 (1.5)\n",
      "  FWI_Break_1 must be a number of 0 or more: row 3 (-1)\n",
      "  Suppress_Category_0 must be a whole number from 0 to 100: row 5 (101)\n",
      "  Suppress_Category_2 must be a whole number from 0 to 100: row 6 (50.5)\n",
      "  IgnitionType must be Accidental, Lightning, Rx or Prescribed, in any case: row 4 ",
      "(Lightening)\n",
      "  each IgnitionType and MapCode pair must be listed once: row 9 (Prescribed 2)"
    )
  )

  flip <- core8
  flip[1L, c("FWI_Break_1", "FWI_Break_2")] <- c(30, 20)
  testthat::expect_warning(
    prepSuppression_CSV_File(flip, tmp_pth),
    paste0(
      "FWI_Break_1 above FWI_Break_2, so Social Climate Fire never uses Suppress_Category_1: ",
      "row 1 (30 > 20)"
    ),
    fixed = TRUE
  )
})

testthat::test_that("LadderFuelSpeciesList and DeadWoodTable refuse rows the parser cannot read", {
  scf <- .bare_scf()
  ## the parser splits the list on white space, as Core8 writes it on one line
  scf$LadderFuelSpeciesList <- c("AbieConc AbieMagn", "PinuJeff", "PinuCont")
  testthat::expect_identical(
    scf$LadderFuelSpeciesList,
    c("AbieConc", "AbieMagn", "PinuJeff", "PinuCont")
  )
  scf$LadderFuelSpeciesList <- NULL
  testthat::expect_null(scf$LadderFuelSpeciesList)
  testthat::expect_error(
    scf$LadderFuelSpeciesList <- c("AbieConc", NA),
    "LadderFuelSpeciesList that LANDIS-II would reject:\n  species must not be NA: item 2",
    fixed = TRUE
  )
  testthat::expect_error(
    scf$LadderFuelSpeciesList <- c("AbieConc PinuJeff", "AbieConc"),
    paste0(
      "  species listed more than once (Social Climate Fire stops with \"appears more than ",
      "once\"): AbieConc"
    ),
    fixed = TRUE
  )

  core8 <- .core8_dead_wood()
  scf$DeadWoodTable <- core8
  testthat::expect_identical(
    as.character(insertDeadWoodTable(scf$DeadWoodTable))[2:3],
    c("PinuJeff    22", "CaloDecu    33")
  )
  bad <- core8
  bad$Species[2L] <- "Calo Decu"
  bad$Age[3:4] <- c(38.5, NA)
  testthat::expect_error(
    scf$DeadWoodTable <- bad,
    paste0(
      "DeadWoodTable that LANDIS-II would reject:\n",
      "  species must be one word: 'Calo Decu'\n",
      "  Age must be a whole number: PinuCont (38.5), PinuLamb (NA)"
    ),
    fixed = TRUE
  )
  testthat::expect_warning(
    scf$DeadWoodTable <- rbind(core8, data.frame(Species = "PinuJeff", Age = 40L)),
    paste0(
      "DeadWoodTable lists a species more than once, so Social Climate Fire counts each killed ",
      "cohort as dead wood once per row it matches: PinuJeff"
    ),
    fixed = TRUE
  )
  neg <- core8
  neg$Age[1L] <- -5L
  testthat::expect_warning(
    scf$DeadWoodTable <- neg,
    "DeadWoodTable ages below 0 count every cohort of the species, as 0 does: PinuJeff (-5)",
    fixed = TRUE
  )
})

testthat::test_that("the Dynamic*Maps tables refuse years the parser would reject", {
  scf <- .bare_scf()
  for (f in c(
    "DynamicAccidentalIgnitionMaps",
    "DynamicLightningIgnitionMaps",
    "DynamicRxIgnitionMaps",
    "DynamicAccidentalSuppressionMaps"
  )) {
    testthat::expect_error(
      scf[[f]] <- data.frame(Year = 0L, FileName = file.path(scf$path, "a.tif")),
      "Year must be a whole number of 1 or more: 0",
      fixed = TRUE,
      info = f
    )
    ## Core8 lists DynamicRxIgnitionMaps years 3, 5 and 13
    testthat::expect_error(
      scf[[f]] <- data.frame(Year = c(5L, 3L), FileName = file.path(scf$path, c("a.tif", "b.tif"))),
      "Year must be greater than the Year before it: 3 (after 5)",
      fixed = TRUE,
      info = f
    )
    testthat::expect_error(
      scf[[f]] <- data.frame(Year = 3L, FileName = file.path(dirname(scf$path), "a.tif")),
      "every FileName must be under `path`",
      fixed = TRUE,
      info = f
    )
  }
})

testthat::test_that("prepSuppression_CSV_File accepts a data.table", {
  tmp_pth <- withr::local_tempdir("test_SCF_suppression_dt_")
  core8 <- .core8_suppression()
  f_df <- prepSuppression_CSV_File(core8, tmp_pth, "df.csv")
  f_dt <- prepSuppression_CSV_File(data.table::as.data.table(core8), tmp_pth, "dt.csv")
  testthat::expect_identical(readLines(f_dt), readLines(f_df))
})
