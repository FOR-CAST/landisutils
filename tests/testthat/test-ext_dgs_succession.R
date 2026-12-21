testthat::test_that("DGS Succession inputs are properly created", {
  ## NOTE: reference values from the LANDIS-II Core v8 / DGS Succession v2.0 test input:
  ## testing/Core8-DGS_version2.0/DGS_Succession_AKinput_020725.txt
  ## <https://github.com/LANDIS-II-Foundation/Extension-DGS-Succession/tree/master/testing/Core8-DGS_version2.0>

  tmp_pth <- withr::local_tempdir("test_DGSSuccession_")

  ## stub input files -- the scaffolding only checks that referenced paths exist,
  ## not that their contents are valid LANDIS-II files.
  touch <- function(name) {
    f <- file.path(tmp_pth, name)
    writeLines("", f)
    f
  }

  ic_csv <- touch("initial-communities.csv")
  ic_map <- touch("initial-communities.tif")
  climate_cfg <- touch("climate-generator-baseline.txt")
  shaw_gipl_cfg <- touch("ShawGiplConfig.txt")
  species_csv <- touch("DGS_Spp_Table.csv")

  shaw_gipl_files <- vapply(
    c(
      "ListThus.csv",
      "ShawGeneralInputs.csv",
      "ShawPlantTypes.csv",
      "ShawSoilTypes.csv",
      "GiplProperties.csv",
      "Unfrozen.txt"
    ),
    touch,
    character(1),
    USE.NAMES = FALSE
  )

  soil_map_names <- list(
    SoilDepthMapName = "soil_depth.tif",
    SoilDrainMapName = "soil_drain.tif",
    SoilBaseFlowMapName = "soil_baseflow.tif",
    SoilStormFlowMapName = "soil_stormflow.tif",
    SoilFieldCapacityMapName = "soil_fieldcap.tif",
    SoilWiltingPointMapName = "soil_wiltpt.tif",
    SoilPercentSandMapName = "soil_sand.tif",
    SoilPercentClayMapName = "soil_clay.tif",
    SoilBulkDensityMapName = "soil_bulkdens.tif",
    SoilParticleDensityMapName = "soil_partdens.tif",
    InitialSOC_PrimaryMapName = "initial_soc.tif",
    InitialSON_PrimaryMapName = "initial_son.tif",
    InitialDeadWoodSurfaceMapName = "initial_deadwood_surf.tif",
    InitialDeadCoarseRootsMapName = "initial_deadwood_roots.tif"
  )
  soil_map_files <- lapply(soil_map_names, touch)

  fire_params <- prepDGSFireReductionParameters()

  ## HarvestReductionParameters from the upstream Core8 single-cell test input
  ## (Clearcut prescription); the parser requires 6 columns including SOMReduction.
  harvest_params <- tibble::tribble(
    ~PrescriptionName , ~DeadWoodReduction , ~DeadLitterReduction , ~SOMReduction , ~CohortWoodRemoval , ~CohortLeafRemoval ,
    "Clearcut"        , 0.0                , 0.01                 , 0.02          , 0.85               , 0.15
  )

  ext_dgs <- DGSSuccession$new(
    path = tmp_pth,
    Timestep = 1L,
    CalibrateMode = FALSE,
    ClimateConfigFile = climate_cfg,
    AtmosphericNSlope = 0.0008,
    AtmosphericNIntercept = 0.003,
    InitialCommunities = ic_csv,
    InitialCommunitiesMap = ic_map,
    Latitude = 65.6,
    ShawGiplConfigFile = shaw_gipl_cfg,
    ShawGiplFiles = shaw_gipl_files,
    SoilMaps = soil_map_files,
    InitialFineFuels = 0.1,
    InitialMineralN = 1.697,
    DenitrificationRate = 0.001,
    WaterDecayFunction = "Linear",
    DammMcNIPParameters = defaultDGSDammMcNIPParameters(),
    SeedingAlgorithm = "WardSeedDispersal",
    ProbabilityEstablishAdjust = 0.4,
    SpeciesParameters = species_csv,
    FireReductionParameters = fire_params,
    HarvestReductionParameters = harvest_params
  )

  ext_dgs$write()

  testthat::expect_true(all(file.exists(file.path(tmp_pth, ext_dgs$files))))

  contents <- readLines(file.path(tmp_pth, ext_dgs$files[1]))
  testthat::expect_true(any(grepl("^LandisData\\s+\"DGS Succession\"", contents)))
  testthat::expect_true(any(grepl("^Timestep\\s+1", contents)))
  testthat::expect_true(any(grepl("^CalibrateMode\\s+\"?no", contents)))
  testthat::expect_true(any(grepl("^ClimateConfigFile", contents)))
  testthat::expect_true(any(grepl("^AtmosphericNSlope\\s+0\\.0008", contents)))
  testthat::expect_true(any(grepl("^AtmosphericNIntercept\\s+0\\.003", contents)))
  testthat::expect_true(any(grepl("^InitialCommunities\\s", contents)))
  testthat::expect_true(any(grepl("^InitialCommunitiesMap", contents)))
  testthat::expect_true(any(grepl("^Latitude\\s+65", contents)))
  testthat::expect_true(any(grepl("^ShawGiplConfigFile", contents)))
  testthat::expect_true(any(grepl("^SoilDepthMapName", contents)))
  testthat::expect_true(any(grepl("^SoilBulkDensityMapName", contents)))
  testthat::expect_true(any(grepl("^SoilParticleDensityMapName", contents)))
  testthat::expect_true(any(grepl("^InitialSOC_PrimaryMapName", contents)))
  testthat::expect_true(any(grepl("^InitialSON_PrimaryMapName", contents)))
  testthat::expect_true(any(grepl("^InitialDeadWoodSurfaceMapName", contents)))
  testthat::expect_true(any(grepl("^InitialDeadCoarseRootsMapName", contents)))
  testthat::expect_true(any(grepl("^InitialFineFuels\\s+0\\.1", contents)))
  testthat::expect_true(any(grepl("^InitialMineralN\\s+1\\.697", contents)))
  testthat::expect_true(any(grepl("^DenitrificationRate\\s+0\\.001", contents)))
  testthat::expect_true(any(grepl("^WaterDecayFunction\\s+\"?Linear", contents)))
  testthat::expect_true(any(grepl("^InitialMicrobialC", contents)))
  testthat::expect_true(any(grepl("^ActEnergyDOCUptake", contents)))
  testthat::expect_true(any(grepl("^CarbonUseEfficiency", contents)))
  testthat::expect_true(any(grepl("^FractionLitterToDOC", contents)))
  ## SoilMoistureA/B intentionally not written (commented out in DGS parser)
  testthat::expect_false(any(grepl("^SoilMoistureA", contents)))
  testthat::expect_false(any(grepl("^SoilMoistureB", contents)))
  testthat::expect_true(any(grepl("^SeedingAlgorithm\\s+\"?WardSeedDispersal", contents)))
  testthat::expect_true(any(grepl("^ProbabilityEstablishAdjust\\s+0\\.4", contents)))
  testthat::expect_true(any(grepl("^SpeciesParameters", contents)))
  testthat::expect_true(any(grepl("^FireReductionParameters", contents)))
  testthat::expect_true(any(grepl("^HarvestReductionParameters", contents)))

  ## SHAW/GIPL companion files were registered with the extension
  testthat::expect_true(all(basename(shaw_gipl_files) %in% basename(ext_dgs$files)))

  withr::deferred_run()
})

testthat::test_that("DGSSuccession$new validates inputs", {
  tmp_pth <- withr::local_tempdir("test_DGSSuccession_validate_")

  ## Bad seeding algorithm
  testthat::expect_error(
    DGSSuccession$new(path = tmp_pth, SeedingAlgorithm = "BogusDispersal"),
    regexp = "WardSeedDispersal"
  )

  ## Bad WaterDecayFunction
  testthat::expect_error(DGSSuccession$new(path = tmp_pth, WaterDecayFunction = "Quadratic"))

  ## SoilMaps must use only allowed keys
  testthat::expect_error(DGSSuccession$new(
    path = tmp_pth,
    SoilMaps = list(NotARealMap = "foo.tif")
  ))

  ## DammMcNIPParameters must use only allowed keys
  testthat::expect_error(DGSSuccession$new(
    path = tmp_pth,
    DammMcNIPParameters = list(NotAParam = 1)
  ))

  ## write() requires all DAMM-McNiP keys; missing one should fail
  ext <- DGSSuccession$new(
    path = tmp_pth,
    DammMcNIPParameters = defaultDGSDammMcNIPParameters()[-1]
  )
  testthat::expect_error(ext$write())

  withr::deferred_run()
})

testthat::test_that("prepDGSFireReductionParameters returns valid defaults", {
  df <- prepDGSFireReductionParameters()

  testthat::expect_s3_class(df, "data.frame")
  testthat::expect_named(
    df,
    c(
      "FireSeverity",
      "CoarseDebrisReduction",
      "FineLitterReduction",
      "CohortWoodReduction",
      "CohortLeafReduction",
      "OrganicHorizonReduction"
    )
  )
  testthat::expect_type(df$FireSeverity, "integer")
  testthat::expect_true(all(df$FireSeverity >= 1L & df$FireSeverity <= 10L))
})

testthat::test_that("prepDGSFireReductionParameters takes a table and bounds its severities", {
  own <- data.frame(
    FireSeverity = c(1, 2),
    CoarseDebrisReduction = c(0, 0.5),
    FineLitterReduction = c(0.5, 1),
    CohortWoodReduction = c(0.05, 0.15),
    CohortLeafReduction = c(0.85, 0.95),
    OrganicHorizonReduction = c(0.1, 0.5)
  )
  out <- prepDGSFireReductionParameters(own)

  testthat::expect_false(inherits(out, "data.table"))
  testthat::expect_identical(out$FireSeverity, 1:2)
  testthat::expect_equal(out$OrganicHorizonReduction, c(0.1, 0.5))

  own$FireSeverity[2] <- 11
  testthat::expect_error(prepDGSFireReductionParameters(own), "<= 10L", fixed = TRUE)
})

## Library-Initial-Community 5dc6dd2 DatasetParser.cs:80-85: the v8 initial-communities library,
## which DGS Succession reads, refuses a file whose extension is not ".csv" (case-sensitive).
testthat::test_that("DGSSuccession refuses an initial communities file that is not .csv", {
  tmp <- withr::local_tempdir()
  ext <- DGSSuccession$new(path = tmp)
  testthat::expect_error(ext$InitialCommunities <- "initial-communities.txt", "must end in .csv")
  testthat::expect_error(ext$InitialCommunities <- "initial-communities.CSV", "must end in .csv")
  ext$InitialCommunities <- file.path(tmp, "initial-communities.csv")
  testthat::expect_identical(ext$InitialCommunities, "initial-communities.csv")
})

## A writable DGS extension with every required input stubbed in `dir`, using the Core8 values of
## the first test; `...` adds or overrides constructor arguments.
.dgs_ext <- function(dir, ...) {
  touch <- function(name) {
    f <- file.path(dir, name)
    writeLines("", f)
    f
  }
  soil <- stats::setNames(
    lapply(.dgsSoilMapKeys, function(k) touch(paste0(k, ".tif"))),
    .dgsSoilMapKeys
  )
  args <- list(
    path = dir,
    ClimateConfigFile = touch("climate.txt"),
    AtmosphericNSlope = 0.0008,
    AtmosphericNIntercept = 0.003,
    InitialCommunities = touch("ic.csv"),
    InitialCommunitiesMap = touch("ic.tif"),
    Latitude = 65.6,
    ShawGiplConfigFile = touch("ShawGiplConfig.txt"),
    SoilMaps = soil,
    InitialFineFuels = 0.1,
    InitialMineralN = 1.697,
    DenitrificationRate = 0.001,
    DammMcNIPParameters = defaultDGSDammMcNIPParameters(),
    SpeciesParameters = touch("spp.csv"),
    FireReductionParameters = prepDGSFireReductionParameters()
  )
  extra <- list(...)
  args[names(extra)] <- extra
  do.call(DGSSuccession$new, args)
}

testthat::test_that("DGS scalars must be in the ranges its parser accepts", {
  ## Extension-DGS-Succession@dde2677, src/utility/InputParameters.cs:94, :640-667, :819-822
  tmp_pth <- withr::local_tempdir("test_DGSSuccession_ranges_")
  ext <- DGSSuccession$new(path = tmp_pth)
  bad <- list(
    Latitude = list(81, "Latitude must be a number from 0 to 80; got 81"),
    InitialMineralN = list(51, "InitialMineralN must be a number from 0 to 50"),
    AtmosphericNSlope = list(-1.5, "AtmosphericNSlope must be a number from -1 to 2"),
    AtmosphericNIntercept = list(2.5, "AtmosphericNIntercept must be a number from -1 to 2"),
    ProbabilityEstablishAdjust = list(
      1.5,
      "ProbabilityEstablishAdjust must be a number from 0 to 1"
    ),
    InitialFineFuels = list(1.5, "InitialFineFuels must be a number from 0 to 1"),
    DenitrificationRate = list("a", "DenitrificationRate must be a number from 0 to 1; got a")
  )
  for (field in names(bad)) {
    testthat::expect_error(
      ext[[field]] <- bad[[field]][[1]],
      bad[[field]][[2]],
      fixed = TRUE,
      info = field
    )
  }
})

testthat::test_that("DGS N deposition is from the climate library, or slope and intercept", {
  ## both -1: deposition from the climate library; otherwise intercept + slope * precipitation,
  ## which must not go negative (src/Main.cs:99-108)
  tmp_pth <- withr::local_tempdir("test_DGSSuccession_ndep_")
  testthat::expect_error(
    .dgs_ext(tmp_pth, AtmosphericNIntercept = -1)$write(),
    paste0(
      "AtmosphericNSlope and AtmosphericNIntercept must both be -1 (N deposition from the climate ",
      "library) or both 0 or more; got slope 0.0008, intercept -1"
    ),
    fixed = TRUE
  )
  ext <- .dgs_ext(tmp_pth, AtmosphericNSlope = -1, AtmosphericNIntercept = -1)
  ext$write()
  testthat::expect_true("AtmosphericNSlope    -1" %in% readLines(file.path(tmp_pth, ext$files[1])))
})

testthat::test_that("DGS DAMM-McNiP parameters must be numbers in the parser's ranges", {
  ## src/utility/InputParameterParser.cs:195-293; src/utility/InputParameters.cs:671-806
  tmp_pth <- withr::local_tempdir("test_DGSSuccession_damm_")
  p <- defaultDGSDammMcNIPParameters()
  p$CarbonUseEfficiency <- 0.95
  testthat::expect_error(
    DGSSuccession$new(path = tmp_pth, DammMcNIPParameters = p),
    "DammMcNIPParameters$CarbonUseEfficiency must be a number from 0 to 0.9; got 0.95",
    fixed = TRUE
  )
  p <- defaultDGSDammMcNIPParameters()
  p$ExpConstSOMDepoly <- NA
  testthat::expect_error(
    DGSSuccession$new(path = tmp_pth, DammMcNIPParameters = p),
    "DammMcNIPParameters$ExpConstSOMDepoly must be a number from 0 to 200000000000; got NA",
    fixed = TRUE
  )
})

testthat::test_that("DGS fire reductions need severities 1 to 10, once each, and fractions", {
  ## src/utility/InputParameterParser.cs:716-760 (the table holds 10, InputParameters.cs:107)
  df <- prepDGSFireReductionParameters()
  df$FireSeverity[2:3] <- c(11L, 1L)
  df$OrganicHorizonReduction[4] <- 1.5

  err <- testthat::expect_error(insertDGSFireReductionParameters(df))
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
})

testthat::test_that("DGS harvest reductions need one-word names and fractions, and a keyword", {
  ## the parser reads the HarvestReductionParameters keyword even with no rows
  ## (src/utility/InputParameterParser.cs:764)
  df <- data.frame(
    PrescriptionName = c("Clearcut", "Patch Cutting"),
    DeadWoodReduction = c(0, 1),
    DeadLitterReduction = c(0.01, 1),
    SOMReduction = c(0.02, 1.2),
    CohortWoodRemoval = c(0.85, 1),
    CohortLeafRemoval = c(0.15, 1)
  )
  err <- testthat::expect_error(insertDGSHarvestReductionParameters(df))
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

  tmp_pth <- withr::local_tempdir("test_DGSSuccession_harvest_")
  ext <- .dgs_ext(tmp_pth)
  ext$write()
  out <- readLines(file.path(tmp_pth, ext$files[1]))
  testthat::expect_identical(utils::tail(out[nzchar(out)], 4L)[[1]], "HarvestReductionParameters")
})

testthat::test_that("DGS reduction tables name the columns they are missing", {
  fire <- prepDGSFireReductionParameters()
  testthat::expect_error(
    insertDGSFireReductionParameters(fire[names(fire) != "OrganicHorizonReduction"]),
    "columns missing: OrganicHorizonReduction",
    fixed = TRUE
  )
  harvest <- data.frame(
    PrescriptionName = "MaxAgeClearcut",
    DeadWoodReduction = 0.5,
    DeadLitterReduction = 0.15,
    SOMReduction = 0.2,
    CohortWoodRemoval = 0.8,
    CohortLeafRemoval = 0.15
  )
  testthat::expect_error(
    insertDGSHarvestReductionParameters(harvest[-2]),
    "columns missing: DeadWoodReduction",
    fixed = TRUE
  )
})

testthat::test_that("DGS reduction tables accept a data.table", {
  fire <- prepDGSFireReductionParameters()
  testthat::expect_identical(
    insertDGSFireReductionParameters(data.table::as.data.table(fire)),
    insertDGSFireReductionParameters(fire)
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
    insertDGSHarvestReductionParameters(data.table::as.data.table(harvest)),
    insertDGSHarvestReductionParameters(harvest)
  )
})
