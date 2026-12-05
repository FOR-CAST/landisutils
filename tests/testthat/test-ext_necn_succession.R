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

testthat::test_that("NECN Succession OutputMaps require `{timestep}` placeholder", {
  ## Per user guide section 2.29, optional output map filenames must contain
  ## the literal `{timestep}` placeholder so LANDIS-II writes one map per
  ## simulation year.
  tmp_pth <- withr::local_tempdir("test_NECNSuccession_OutputMaps_")

  ext <- NECNSuccession$new(path = tmp_pth)

  ## Missing placeholder -> should error.
  testthat::expect_error(
    ext$OutputMaps <- list(ANPPMapName = "NECN/ANPP.tif"),
    "`\\{timestep\\}` placeholder"
  )

  ## With placeholder -> should succeed and round-trip.
  valid_maps <- list(
    ANPPMapName = "NECN/ANPP-{timestep}.tif",
    ANPPMapFrequency = 10L,
    SoilCarbonMapName = "NECN/SoilC-{timestep}.tif"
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

testthat::test_that("NECN Succession writes and registers its optional inputs", {
  tmp_pth <- withr::local_tempdir("test_NECNSuccession_optional_")
  slope <- file.path(tmp_pth, "slope.tif")
  aspect <- file.path(tmp_pth, "aspect.tif")
  drought <- file.path(tmp_pth, "drought.csv")
  for (f in c(slope, aspect, drought)) {
    writeLines("", f)
  }

  ext <- .necn_ext(
    tmp_pth,
    OptionalClimateMaps = list(SlopeMapName = slope, AspectMapName = aspect),
    GrassThresholdMultiplier = 2.5,
    OutputMaps = list(ANPPMapName = "NECN/ANPP-{timestep}.tif", ANPPMapFrequency = 10L),
    CreateInputCommunityMaps = TRUE,
    VariableOverrides = list(Stormflow = 0.4, WaterFactor1 = 0.8),
    DroughtMortalityParameters = drought
  )
  testthat::expect_identical(
    ext$OptionalClimateMaps,
    list(SlopeMapName = "slope.tif", AspectMapName = "aspect.tif")
  )
  ext$write()

  lines <- readLines(file.path(tmp_pth, ext$files[1]))
  testthat::expect_true(all(
    c(
      "SlopeMapName    slope.tif",
      "AspectMapName    aspect.tif",
      "GrassThresholdMultiplier    2.5",
      "ANPPMapName    NECN/ANPP-{timestep}.tif",
      "ANPPMapFrequency    10",
      "CreateInputCommunityMaps    yes",
      "Stormflow    0.4",
      "WaterFactor1    0.8",
      "DroughtMortalityParameters    drought.csv"
    ) %in%
      lines
  ))
  ## overrides and the drought file come after the decay rates and before the fire table
  testthat::expect_lt(grep("^DecayRateSOM3", lines), grep("^Stormflow", lines))
  testthat::expect_lt(
    grep("^DroughtMortalityParameters", lines),
    grep("^FireReductionParameters", lines)
  )
  testthat::expect_true(all(c("slope.tif", "aspect.tif", "drought.csv") %in% ext$files))
})

testthat::test_that("NECN Succession leaves out the optional inputs it was not given", {
  tmp_pth <- withr::local_tempdir("test_NECNSuccession_minimal_")
  ext <- .necn_ext(tmp_pth)
  ext$write()

  lines <- readLines(file.path(tmp_pth, ext$files[1]))
  testthat::expect_false(any(grepl(
    "^(SlopeMapName|GrassThresholdMultiplier|CreateInputCommunityMaps|Stormflow|DroughtMortalityParameters|HarvestReductionParameters)",
    lines
  )))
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
    ext$VariableOverrides <- list(WaterFactor3 = 1),
    ".necnVariableOverrideKeys",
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
