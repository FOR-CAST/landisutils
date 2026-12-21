testthat::test_that("NECN Succession inputs are properly created", {
  ## NOTE: reference values from the LANDIS-II Core v8 / NECN Succession v8 test input:
  ## testing/Core8-NECN8-Landscape/NECN_LTB_landscape.txt
  ## <https://github.com/LANDIS-II-Foundation/Extension-NECN-Succession/tree/master/testing/Core8-NECN8-Landscape>

  tmp_pth <- withr::local_tempdir("test_NECNSuccession_")

  ## stub input files -- the scaffolding only checks that referenced paths exist,
  ## not that their contents are valid LANDIS-II files.
  touch <- function(name) {
    f <- file.path(tmp_pth, name)
    writeLines("", f)
    f
  }

  ic_csv <- touch("Initial_Community_Landscape.csv")
  ic_map <- touch("initial-communities.tif")
  climate_cfg <- touch("climate-generator-baseline.txt")
  species_csv <- touch("NECN_Spp_Table.csv")

  ## Soil / initial SOM / dead-wood map filenames from the upstream reference.
  soil_map_names <- list(
    SoilDepthMapName = "random110.tif",
    SoilDrainMapName = "constantpoint75.tif",
    SoilBaseFlowMapName = "constantpoint4.tif",
    SoilStormFlowMapName = "constantpoint4.tif",
    SoilFieldCapacityMapName = "random_point1_point2.tif",
    SoilWiltingPointMapName = "random_point05_point099.tif",
    SoilPercentClayMapName = "random_point01_point5.tif",
    SoilPercentSandMapName = "random_point01_point5.tif",
    InitialSOM1CsurfMapName = "random110.tif",
    InitialSOM1NsurfMapName = "random6.tif",
    InitialSOM1CsoilMapName = "random110.tif",
    InitialSOM1NsoilMapName = "random9.tif",
    InitialSOM2CMapName = "random4500.tif",
    InitialSOM2NMapName = "random145.tif",
    InitialSOM3CMapName = "random1294.tif",
    InitialSOM3NMapName = "random50.tif",
    InitialDeadWoodSurfaceMapName = "random110.tif",
    InitialDeadCoarseRootsMapName = "random50.tif"
  )
  soil_map_files <- lapply(soil_map_names, touch)

  ## FireReductionParameters from the upstream reference (3 severity classes).
  fire_params <- tibble::tribble(
    ~FireSeverity , ~CoarseDebrisReduction , ~FineLitterReduction , ~CohortWoodReduction , ~CohortLeafReduction , ~SOMReduction ,
    1L            , 0.0                    , 0.5                  , 0.05                 , 0.85                 , 0.1           ,
    2L            , 0.5                    , 0.75                 , 0.15                 , 0.95                 , 0.5           ,
    3L            , 1.0                    , 1.0                  , 0.35                 , 1.0                  , 0.75
  )

  ## HarvestReductionParameters from the upstream NECN reference. Note: the
  ## v8 user guide §2.35 documents 4 numeric columns, but the runtime NECN
  ## parser requires 5 numeric (including SOMReduction) -- trust the parser.
  harvest_params <- tibble::tribble(
    ~PrescriptionName , ~DeadWoodReduction , ~DeadLitterReduction , ~SOMReduction , ~CohortWoodRemoval , ~CohortLeafRemoval ,
    "MaxAgeClearcut"  , 0.5                , 0.15                 , 0.2           , 0.8                , 0.15               ,
    "PatchCutting"    , 1.0                , 1.0                  , 1.0           , 1.0                , 1.0
  )

  ext_necn <- NECNSuccession$new(
    path = tmp_pth,
    Timestep = 5L,
    SeedingAlgorithm = "WardSeedDispersal",
    InitialCommunitiesCSV = ic_csv,
    InitialCommunitiesMap = ic_map,
    ClimateConfigFile = climate_cfg,
    SoilMaps = soil_map_files,
    CalibrateMode = FALSE,
    SmokeModelOutputs = FALSE,
    WaterDecayFunction = "Ratio",
    ProbabilityEstablishAdjust = 1.0,
    InitialMineralN = 2.0,
    InitialFineFuels = 0.99,
    AtmosphericNSlope = 0.05,
    AtmosphericNIntercept = 0.05,
    Latitude = 44.0,
    DenitrificationRate = 0.001,
    DecayRateSurf = 0.01,
    DecayRateSOM1 = 0.01,
    DecayRateSOM2 = 0.2,
    DecayRateSOM3 = 0.001,
    SpeciesParameters = species_csv,
    FireReductionParameters = fire_params,
    HarvestReductionParameters = harvest_params
  )

  ext_necn$write()

  testthat::expect_true(all(file.exists(file.path(tmp_pth, ext_necn$files))))

  contents <- readLines(file.path(tmp_pth, ext_necn$files[1]))
  testthat::expect_true(any(grepl("^LandisData\\s+\"NECN Succession\"", contents)))
  testthat::expect_true(any(grepl("^Timestep\\s+5", contents)))
  testthat::expect_true(any(grepl("^SeedingAlgorithm\\s+\"?WardSeedDispersal", contents)))
  testthat::expect_true(any(grepl("^InitialCommunitiesCSV", contents)))
  testthat::expect_true(any(grepl("^InitialCommunitiesMap", contents)))
  testthat::expect_true(any(grepl("^ClimateConfigFile", contents)))
  testthat::expect_true(any(grepl("^SoilDepthMapName", contents)))
  testthat::expect_true(any(grepl("^InitialSOM1CsurfMapName", contents)))
  testthat::expect_true(any(grepl("^InitialDeadCoarseRootsMapName", contents)))
  testthat::expect_true(any(grepl("^WaterDecayFunction\\s+\"?Ratio", contents)))
  testthat::expect_true(any(grepl("^InitialMineralN\\s+2", contents)))
  testthat::expect_true(any(grepl("^AtmosphericNSlope\\s+0\\.05", contents)))
  testthat::expect_true(any(grepl("^Latitude\\s+44", contents)))
  testthat::expect_true(any(grepl("^DenitrificationRate\\s+0\\.001", contents)))
  testthat::expect_true(any(grepl("^DecayRateSurf\\s+0\\.01", contents)))
  testthat::expect_true(any(grepl("^DecayRateSOM3\\s+0\\.001", contents)))
  testthat::expect_true(any(grepl("^SpeciesParameters", contents)))
  testthat::expect_true(any(grepl("^FireReductionParameters", contents)))
  testthat::expect_true(any(grepl("^HarvestReductionParameters", contents)))

  withr::deferred_run()
})

testthat::test_that("NECN Succession OutputMaps names are one word, with or without `{timestep}`", {
  ## NECN writes its maps to fixed paths every succession timestep and ignores these names and
  ## frequencies (Extension-NECN-Succession@2b3aa3e, src/PlugIn.cs:224, src/Outputs.cs:591-720), so
  ## any one-word name parses and none is required to hold `{timestep}`.
  tmp_pth <- withr::local_tempdir("test_NECNSuccession_OutputMaps_")

  ext <- NECNSuccession$new(path = tmp_pth)

  testthat::expect_error(
    ext$OutputMaps <- list(ANPPMapName = "NECN ANPP.tif", ANPPMapFrequency = 10L),
    "OutputMaps$ANPPMapName must be one word; got NECN ANPP.tif",
    fixed = TRUE
  )
  testthat::expect_error(
    ext$OutputMaps <- list(ANPPMapName = "NECN/ANPP.tif", ANPPMapFrequency = Inf),
    "OutputMaps$ANPPMapFrequency must be a finite whole number of 1 or more; got Inf",
    fixed = TRUE
  )

  valid_maps <- list(
    ANPPMapName = "NECN/ANPP.tif",
    ANPPMapFrequency = 10L,
    SoilCarbonMapName = "NECN/SoilC-{timestep}.tif",
    SoilCarbonMapFrequency = 10L
  )
  ext$OutputMaps <- valid_maps
  testthat::expect_identical(ext$OutputMaps, valid_maps)

  withr::deferred_run()
})

## A writable NECN extension with every required input stubbed in `dir`; `...` adds or
## overrides constructor arguments.
.necn_ext <- function(dir, ...) {
  touch <- function(name) {
    f <- file.path(dir, name)
    writeLines("", f)
    f
  }
  soil <- stats::setNames(
    lapply(.necnSoilMapKeys, function(k) touch(paste0(k, ".tif"))),
    .necnSoilMapKeys
  )
  args <- list(
    path = dir,
    Timestep = 5L,
    InitialCommunitiesCSV = touch("ic.csv"),
    InitialCommunitiesMap = touch("ic.tif"),
    ClimateConfigFile = touch("climate.txt"),
    SoilMaps = soil,
    InitialMineralN = 2,
    InitialFineFuels = 0.99,
    AtmosphericNSlope = 0.05,
    AtmosphericNIntercept = 0.05,
    Latitude = 44,
    DenitrificationRate = 0.001,
    DecayRateSurf = 0.01,
    DecayRateSOM1 = 0.01,
    DecayRateSOM2 = 0.2,
    DecayRateSOM3 = 0.001,
    SpeciesParameters = touch("spp.csv"),
    FireReductionParameters = prepNECNFireReductionParameters()
  )
  extra <- list(...)
  args[names(extra)] <- extra
  do.call(NECNSuccession$new, args)
}

testthat::test_that("NECN Succession writes its optional inputs in the parser's order", {
  ## NOTE: no Core8 NECN input sets the overrides or output maps. The override values are the
  ## commented-out ones in testing/NECN_Grasses_treesOnly/ini/NECN-succession_onecell_original67.txt
  ## <https://github.com/LANDIS-II-Foundation/Extension-NECN-Succession/tree/master/testing/NECN_Grasses_treesOnly/ini>;
  ## the keyword order is Extension-NECN-Succession@2b3aa3e, src/utility/InputParameterParser.cs.
  tmp_pth <- withr::local_tempdir("test_NECNSuccession_optional_")
  maps <- file.path(tmp_pth, c("slope.tif", "aspect.tif", "swa.tif"))
  drought <- file.path(tmp_pth, "drought.csv")
  for (f in c(maps, drought)) {
    writeLines("", f)
  }

  ## every list given out of the parser's order
  ext <- .necn_ext(
    tmp_pth,
    OptionalClimateMaps = list(
      SlopeMapName = maps[[1]],
      AspectMapName = maps[[2]],
      NormalSWAMapName = maps[[3]]
    ),
    GrassThresholdMultiplier = 2.5,
    OutputMaps = list(
      TotalCMapName = "NECN/TotalC-{timestep}.tif",
      TotalCMapFrequency = 10L,
      ANPPMapFrequency = 10L,
      ANPPMapName = "NECN/ANPP-{timestep}.tif"
    ),
    CreateInputCommunityMaps = TRUE,
    InputCommunityMapFrequency = 20L,
    VariableOverrides = list(
      WaterLossFactor2Override = 0.5,
      StormFlowOverride = 0.2,
      WaterLossFactor1Override = 0.5
    ),
    DroughtMortalityParameters = drought
  )
  testthat::expect_identical(
    ext$OptionalClimateMaps,
    list(SlopeMapName = "slope.tif", AspectMapName = "aspect.tif", NormalSWAMapName = "swa.tif")
  )
  ext$write()

  lines <- readLines(file.path(tmp_pth, ext$files[1]))
  testthat::expect_true(all(
    c(
      "SlopeMapName    slope.tif",
      "NormalSWAMapName    swa.tif",
      "GrassThresholdMultiplier    2.5",
      "CreateInputCommunityMaps    yes",
      "InputCommunityMapFrequency    20",
      "StormFlowOverride    0.2",
      "WaterLossFactor1Override    0.5",
      "ANPPMapName    NECN/ANPP-{timestep}.tif",
      "TotalCMapFrequency    10",
      "DroughtMortalityParameters    drought.csv"
    ) %in%
      lines
  ))
  keys <- c(
    "NormalSWAMapName",
    "SlopeMapName",
    "AspectMapName",
    "CalibrateMode",
    "DecayRateSOM3",
    "GrassThresholdMultiplier",
    "CreateInputCommunityMaps",
    "InputCommunityMapFrequency",
    "StormFlowOverride",
    "WaterLossFactor1Override",
    "WaterLossFactor2Override",
    "ANPPMapName",
    "ANPPMapFrequency",
    "TotalCMapName",
    "TotalCMapFrequency",
    "SpeciesParameters",
    "DroughtMortalityParameters",
    "FireReductionParameters",
    "HarvestReductionParameters"
  )
  first <- sub("[[:space:]].*$", "", lines)
  testthat::expect_identical(first[first %in% keys], keys)
  testthat::expect_true(all(c("slope.tif", "aspect.tif", "swa.tif", "drought.csv") %in% ext$files))
})

testthat::test_that("NECN Succession leaves out the optional inputs it was not given", {
  tmp_pth <- withr::local_tempdir("test_NECNSuccession_minimal_")
  ext <- .necn_ext(tmp_pth)
  ext$write()

  lines <- readLines(file.path(tmp_pth, ext$files[1]))
  testthat::expect_false(any(grepl(
    "^(SlopeMapName|GrassThresholdMultiplier|CreateInputCommunityMaps|InputCommunityMapFrequency|StormFlowOverride|ANPPMapName|DroughtMortalityParameters)",
    lines
  )))
  ## the parser reads the harvest table's keyword unconditionally (InputParameterParser.cs:628),
  ## so it is written with no rows when there is no table
  at <- grep("^HarvestReductionParameters$", lines)
  testthat::expect_length(at, 1L)
  testthat::expect_false(any(grepl("^[^>[:space:]]", lines[-seq_len(at)])))
})

testthat::test_that("NECN Succession refuses optional-map and override keys it does not know", {
  tmp_pth <- withr::local_tempdir("test_NECNSuccession_keys_")
  ext <- NECNSuccession$new(path = tmp_pth)

  testthat::expect_error(
    ext$OptionalClimateMaps <- list(ElevationMapName = "elev.tif"),
    ".necnOptionalClimateMapKeys",
    fixed = TRUE
  )
  testthat::expect_error(
    ext$OptionalClimateMaps <- list("slope.tif"),
    "is.null(names(value))",
    fixed = TRUE
  )
  testthat::expect_error(
    ext$VariableOverrides <- list(Stormflow = 0.4, WaterFactor1 = 0.8),
    "VariableOverrides: unknown names Stormflow, WaterFactor1; NECN reads StormFlowOverride,",
    fixed = TRUE
  )
  testthat::expect_error(
    ext$VariableOverrides <- list(StormFlowOverride = "a"),
    "VariableOverrides$StormFlowOverride must be a number; got a",
    fixed = TRUE
  )
  testthat::expect_error(
    ext$VariableOverrides <- list(StormFlowOverride = -Inf),
    "VariableOverrides$StormFlowOverride must be a finite number; got -Inf",
    fixed = TRUE
  )

  ext$DroughtMortalityParameters <- file.path(tmp_pth, "drought.csv")
  testthat::expect_equal(ext$DroughtMortalityParameters, "drought.csv")
  ext$DroughtMortalityParameters <- NULL
  testthat::expect_null(ext$DroughtMortalityParameters)
})

testthat::test_that("prepNECNFireReductionParameters supplies five classes and bounds every reduction", {
  def <- prepNECNFireReductionParameters()
  testthat::expect_s3_class(def, "data.frame")
  testthat::expect_false(inherits(def, "data.table"))
  testthat::expect_identical(def$FireSeverity, 1:5)
  testthat::expect_equal(def$SOMReduction, c(0, 0.05, 0.10, 0.15, 0.20))
  ## the default table is one the writer accepts
  testthat::expect_identical(
    as.character(insertNECNFireReductionParameters(def))[[1L]],
    "FireReductionParameters"
  )

  own <- data.frame(
    FireSeverity = c(1, 2),
    CoarseDebrisReduction = c(0, 0.5),
    FineLitterReduction = c(0.5, 1),
    CohortWoodReduction = c(0.05, 0.15),
    CohortLeafReduction = c(0.85, 0.95),
    SOMReduction = c(0.1, 0.5)
  )
  out <- prepNECNFireReductionParameters(own)
  testthat::expect_identical(out$FireSeverity, 1:2)
  testthat::expect_equal(out$CohortLeafReduction, c(0.85, 0.95))

  own$SOMReduction[2] <- 1.2
  testthat::expect_error(prepNECNFireReductionParameters(own), "df[[col]] <= 1", fixed = TRUE)
})

## Library-Initial-Community 5dc6dd2 DatasetParser.cs:80-85: the v8 initial-communities library,
## which NECN Succession reads, refuses a file whose extension is not ".csv" (case-sensitive).
testthat::test_that("NECNSuccession refuses an initial communities file that is not .csv", {
  tmp <- withr::local_tempdir()
  ext <- NECNSuccession$new(path = tmp)
  testthat::expect_error(ext$InitialCommunitiesCSV <- "initial-communities.txt", "must end in .csv")
  testthat::expect_error(ext$InitialCommunitiesCSV <- "initial-communities.CSV", "must end in .csv")
  ext$InitialCommunitiesCSV <- file.path(tmp, "initial-communities.csv")
  testthat::expect_identical(ext$InitialCommunitiesCSV, "initial-communities.csv")
})

## Rules below are Extension-NECN-Succession@2b3aa3e: src/utility/InputParameterParser.cs,
## InputParameters.cs, FireEffects.cs and HarvestEffects.cs.

testthat::test_that("NECN output maps come in name and frequency pairs", {
  tmp_pth <- withr::local_tempdir("test_NECNSuccession_outputmaps_")
  ext <- NECNSuccession$new(path = tmp_pth)

  testthat::expect_error(
    ext$OutputMaps <- list(ANPPMapName = "NECN/ANPP-{timestep}.tif", ANEEMapFrequency = 10L),
    "OutputMaps entries come in name and frequency pairs; missing: ANPPMapFrequency, ANEEMapName",
    fixed = TRUE
  )
  testthat::expect_error(
    ext$OutputMaps <- list(ANPPMapName = "NECN/ANPP-{timestep}.tif", ANPPMapFrequency = 0L),
    "OutputMaps$ANPPMapFrequency must be a whole number of 1 or more; got 0",
    fixed = TRUE
  )
  maps <- list(
    SoilCarbonMapName = "NECN/SOC-{timestep}.tif",
    SoilCarbonMapFrequency = 10L,
    SoilNitrogenMapName = "NECN/SON-{timestep}.tif",
    SoilNitrogenMapFrequency = 10L
  )
  ext$OutputMaps <- maps
  testthat::expect_identical(ext$OutputMaps, maps)
})

testthat::test_that("NECN input community maps need a frequency of 1 or more", {
  tmp_pth <- withr::local_tempdir("test_NECNSuccession_icmaps_")
  ext <- .necn_ext(tmp_pth, CreateInputCommunityMaps = TRUE)
  testthat::expect_error(
    ext$write(),
    "CreateInputCommunityMaps needs InputCommunityMapFrequency",
    fixed = TRUE
  )
  testthat::expect_error(
    ext$InputCommunityMapFrequency <- 0,
    "InputCommunityMapFrequency must be a whole number of 1 or more; got 0",
    fixed = TRUE
  )
  testthat::expect_error(
    ext$InputCommunityMapFrequency <- Inf,
    "InputCommunityMapFrequency must be a finite whole number of 1 or more; got Inf",
    fixed = TRUE
  )
  ext$InputCommunityMapFrequency <- 10L
  testthat::expect_identical(ext$InputCommunityMapFrequency, 10L)
})

testthat::test_that("NECN scalar parameters are held to the parser's ranges", {
  tmp_pth <- withr::local_tempdir("test_NECNSuccession_ranges_")
  ext <- NECNSuccession$new(path = tmp_pth)
  bad <- list(
    Latitude = list(71, "Latitude must be a number from 0 to 70; got 71"),
    ProbabilityEstablishAdjust = list(
      1.5,
      "ProbabilityEstablishAdjust must be a number from 0 to 1"
    ),
    InitialMineralN = list(5001, "InitialMineralN must be a number from 0 to 5000"),
    InitialFineFuels = list(1.5, "InitialFineFuels must be a number from 0 to 1"),
    AtmosphericNSlope = list(-1.5, "AtmosphericNSlope must be a number from -1 to 2"),
    AtmosphericNIntercept = list(2.5, "AtmosphericNIntercept must be a number from -1 to 2"),
    DenitrificationRate = list(-0.1, "DenitrificationRate must be a number from 0 to 1"),
    DecayRateSurf = list(11, "DecayRateSurf must be a number from 0 to 10"),
    DecayRateSOM1 = list(c(1, 2), "DecayRateSOM1 must be a number from 0 to 10; got 1, 2"),
    DecayRateSOM2 = list(1.5, "DecayRateSOM2 must be a number from 0 to 1"),
    DecayRateSOM3 = list("a", "DecayRateSOM3 must be a number from 0 to 1; got a"),
    GrassThresholdMultiplier = list(11, "GrassThresholdMultiplier must be a number from 0 to 10")
  )
  for (field in names(bad)) {
    testthat::expect_error(
      ext[[field]] <- bad[[field]][[1]],
      bad[[field]][[2]],
      fixed = TRUE,
      info = field
    )
  }
  ## the surface and SOM1 decay rates go up to 10
  ext$DecayRateSurf <- 5
  ext$DecayRateSOM1 <- 10
  testthat::expect_identical(c(ext$DecayRateSurf, ext$DecayRateSOM1), c(5, 10))
})

testthat::test_that("NECN fire reductions need severities 1 to 10, once each, and fractions", {
  df <- prepNECNFireReductionParameters()
  df$FireSeverity[2:3] <- c(11L, 1L)
  df$SOMReduction[4] <- 1.5

  err <- testthat::expect_error(insertNECNFireReductionParameters(df))
  testthat::expect_match(
    err$message,
    "severity must be a whole number from 1 to 10: 11",
    fixed = TRUE
  )
  testthat::expect_match(err$message, "severity listed twice: 1", fixed = TRUE)
  testthat::expect_match(
    err$message,
    "reductions must be numbers from 0 to 1: severity 4 (1.5)",
    fixed = TRUE
  )

  df <- prepNECNFireReductionParameters()
  df <- rbind(df, transform(df[5, ], FireSeverity = 10L))
  testthat::expect_match(insertNECNFireReductionParameters(df), "^10    ", all = FALSE)
})

testthat::test_that("NECN harvest reductions need one-word names and fractions", {
  df <- data.frame(
    PrescriptionName = c("MaxAgeClearcut", "Patch Cutting"),
    DeadWoodReduction = c(0.5, 1),
    DeadLitterReduction = c(0.15, 1),
    SOMReduction = c(0.2, 1.2),
    CohortWoodRemoval = c(0.8, 1),
    CohortLeafRemoval = c(0.15, 1)
  )
  err <- testthat::expect_error(insertNECNHarvestReductionParameters(df))
  testthat::expect_match(
    err$message,
    "prescription names must be one word: 'Patch Cutting'",
    fixed = TRUE
  )
  testthat::expect_match(
    err$message,
    "reductions and removals must be numbers from 0 to 1: Patch Cutting (1.2)",
    fixed = TRUE
  )
  testthat::expect_identical(
    insertNECNHarvestReductionParameters(NULL)[[1]],
    glue::glue("HarvestReductionParameters")
  )
})

testthat::test_that("NECN N deposition is from the climate library, or slope and intercept", {
  ## both -1: deposition from the climate library; otherwise intercept + slope * precipitation,
  ## which must not go negative (Main.cs:79-89)
  tmp_pth <- withr::local_tempdir("test_NECNSuccession_ndep_")
  testthat::expect_error(
    .necn_ext(tmp_pth, AtmosphericNSlope = -1)$write(),
    paste0(
      "AtmosphericNSlope and AtmosphericNIntercept must both be -1 (N deposition from the climate ",
      "library) or both 0 or more; got slope -1, intercept 0.05"
    ),
    fixed = TRUE
  )
  testthat::expect_error(
    .necn_ext(tmp_pth, AtmosphericNIntercept = -0.5)$write(),
    "got slope 0.05, intercept -0.5",
    fixed = TRUE
  )
  ext <- .necn_ext(tmp_pth, AtmosphericNSlope = -1, AtmosphericNIntercept = -1)
  ext$write()
  testthat::expect_true("AtmosphericNSlope    -1" %in% readLines(file.path(tmp_pth, ext$files[1])))
})

testthat::test_that("NECN reduction tables accept a data.table", {
  fire <- prepNECNFireReductionParameters()
  testthat::expect_identical(
    insertNECNFireReductionParameters(data.table::as.data.table(fire)),
    insertNECNFireReductionParameters(fire)
  )
  harvest <- data.frame(
    PrescriptionName = c("CC", "PC"),
    DeadWoodReduction = c(0.5, 0.2),
    DeadLitterReduction = c(0.15, 0.1),
    SOMReduction = c(0.2, 0),
    CohortWoodRemoval = c(0.8, 0.3),
    CohortLeafRemoval = c(0.15, 0.05)
  )
  testthat::expect_identical(
    insertNECNHarvestReductionParameters(data.table::as.data.table(harvest)),
    insertNECNHarvestReductionParameters(harvest)
  )
})
