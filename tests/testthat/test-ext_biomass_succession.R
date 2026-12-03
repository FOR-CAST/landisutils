testthat::test_that("Biomass Succession inputs are properly created", {
  ## NOTE: all sample values from Biomass Succession v7.0/7.1 test files (for LANDIS-II v8)
  ## <https://github.com/LANDIS-II-Foundation/Extension-Biomass-Succession/blob/master/testings/CoreV8.0-BiomassSuccession7.0/biomass-succession.txt>

  tmp_pth <- withr::local_tempdir("test_BiomassSuccession_")

  min_rel_b <- tibble::tribble(
    ~ShadeClass , ~Eco1 , ~Eco2  , ## TODO adjust colnames
    NA_integer_ , "101" , "102"  ,
    1L          , "25%" , "25%"  ,
    2L          , "45%" , "45%"  ,
    3L          , "56%" , "56%"  ,
    4L          , "70%" , "70%"  ,
    5L          , "90%" , "90% "
  )

  suff_light <- tibble::tribble(
    ~class , ~X0 , ~X1 , ~X2  , ~X3  , ~X4  , ~X5  ,
    1L     , 1.0 , 0.5 , 0.25 , 0.0  , 0.0  , 0.0  ,
    2L     , 1.0 , 1.0 , 0.5  , 0.25 , 0.0  , 0.0  ,
    3L     , 1.0 , 1.0 , 1.0  , 0.5  , 0.25 , 0.0  ,
    4L     , 1.0 , 1.0 , 1.0  , 1.0  , 0.5  , 0.25 ,
    5L     , 0.1 , 0.5 , 1.0  , 1.0  , 1.0  , 1.0
  )

  erp_df <- tibble::tribble(
    ~ecoregion , ~AET ,
    "101"      ,  600 ,
    "102"      ,  600
  )

  frp_df <- tibble::tribble(
    ~Severity , ~WoodLitterReduct , ~LitterReduct ,
    1L        , 0.0               , 0.5           ,
    2L        , 0.0               , 0.75          ,
    3L        , 0.0               , 1.0
  )

  hrp_df <- tibble::tribble(
    ~Name            , ~WoodLitterReduct , ~LitterReduct , ~CohortWoodRemoval , ~CohortLeafRemoval ,
    "MaxAgeClearcut" , 0.5               , 0.15          , 0.8                , 0.0                ,
    "PatchCutting"   , 1.0               , 1.0           , 1.0                , 0.0
  )

  ## don't need to function; just need to exist
  clim_file <- file.path(tmp_pth, "biomass-succession_ClimateGenerator.txt")
  init_comm_files <- c(
    file.path(tmp_pth, "biomass-succession_InitialCommunities.csv"),
    file.path(tmp_pth, "initial-communities.tif")
  )
  spp_file <- file.path(tmp_pth, "SpeciesData.csv")
  spperd_file <- file.path(tmp_pth, "SppEcoregionData.csv")
  all_files <- c(clim_file, init_comm_files, spp_file, spperd_file)
  purrr::walk2(.x = rep("", length(all_files)), .y = all_files, .f = writeLines)

  ## create the Biomass Succession extension config object
  ext_biomass_succession <- BiomassSuccession$new(
    path = tmp_pth,
    Timestep = 10,
    SeedingAlgorithm = "WardSeedDispersal",
    InitialCommunitiesFiles = init_comm_files,
    ClimateConfigFile = clim_file,
    CalibrateMode = NULL, ## optional
    SpinupCohorts = FALSE, ## optional; v7.1
    SpinupMortalityFraction = 0.05, ## v7.1
    MinRelativeBiomass = min_rel_b,
    SufficientLight = suff_light,
    SpeciesDataFile = spp_file,
    EcoregionParameters = erp_df,
    SpeciesEcoregionDataFile = spperd_file,
    FireReductionParameters = frp_df,
    HarvestReductionParameters = hrp_df
  )

  ext_biomass_succession$write()

  testthat::expect_true(all(file.exists(file.path(tmp_pth, ext_biomass_succession$files))))

  withr::deferred_run()
})

testthat::test_that("SpinupCohorts / SpinupMortalityFraction are optional (omitted when NULL)", {
  ## The Core8 CoreV8.0-BiomassSuccession7.0 grammar has no Spinup* keywords; the v8 parser aborts on
  ## them. They must therefore be written only when explicitly set (they remain available for v7.1).
  tmp_pth <- withr::local_tempdir("test_BiomassSuccession_spinup_")

  min_rel_b <- tibble::tribble(
    ~ShadeClass , ~Eco1 ,
    NA_integer_ , "101" ,
    1L          , "25%"
  )
  suff_light <- tibble::tribble(
    ~class , ~X0 , ~X1 , ~X2  , ~X3 , ~X4 , ~X5 ,
    1L     , 1.0 , 0.5 , 0.25 , 0.0 , 0.0 , 0.0
  )
  frp_df <- tibble::tribble(
    ~Severity , ~WoodLitterReduct , ~LitterReduct ,
    1L        , 0.0               , 0.5
  )
  hrp_df <- tibble::tribble(
    ~Name            , ~WoodLitterReduct , ~LitterReduct , ~CohortWoodRemoval , ~CohortLeafRemoval ,
    "MaxAgeClearcut" , 0.5               , 0.15          , 0.8                , 0.0
  )

  mk <- function(spinup_cohorts, spinup_mort) {
    BiomassSuccession$new(
      path = tmp_pth,
      Timestep = 10,
      InitialCommunitiesFiles = file.path(tmp_pth, "ic.csv"),
      ClimateConfigFile = file.path(tmp_pth, "climate.txt"),
      SpinupCohorts = spinup_cohorts,
      SpinupMortalityFraction = spinup_mort,
      MinRelativeBiomass = min_rel_b,
      SufficientLight = suff_light,
      SpeciesDataFile = file.path(tmp_pth, "spp.csv"),
      EcoregionParameters = tibble::tibble(ecoregion = "101", AET = 600),
      SpeciesEcoregionDataFile = file.path(tmp_pth, "sppeco.csv"),
      FireReductionParameters = frp_df,
      HarvestReductionParameters = hrp_df
    )
  }

  ## referenced input files must exist (add_file() checks); contents are irrelevant here
  ref_files <- file.path(tmp_pth, c("ic.csv", "climate.txt", "spp.csv", "sppeco.csv"))
  purrr::walk2(.x = rep("", length(ref_files)), .y = ref_files, .f = writeLines)

  ## NULL (default) -> Spinup* lines absent
  mk(NULL, NULL)$write()
  omitted <- readLines(file.path(tmp_pth, "biomass-succession.txt"))
  testthat::expect_length(grep("Spinup", omitted), 0L)

  ## explicitly set -> both lines present
  mk(FALSE, 0.05)$write()
  present <- readLines(file.path(tmp_pth, "biomass-succession.txt"))
  testthat::expect_length(grep("^SpinupCohorts", present), 1L)
  testthat::expect_length(grep("^SpinupMortalityFraction", present), 1L)
})

test_that("prepMinRelativeBiomass -> insertMinRelativeBiomass retains every ecoregion (no leading-ecoregion drop)", {
  ## Regression: insertMinRelativeBiomass() formats via .collapseRow(df, i) = df[i, -1], dropping the
  ## first column. prepMinRelativeBiomass() must therefore emit a leading LABEL column, else the first
  ## ECOREGION is silently dropped from the table header and every shade-class row (observed: a Biomass
  ## Succession run aborting with "Minimum relative biomass has not been defined for ecoregion 1").
  df <- data.frame(ecoregionGroup = 1:4, X1 = 0.15, X2 = 0.25, X3 = 0.35, X4 = 0.45, X5 = 0.55)
  out <- prepMinRelativeBiomass(df)
  hdr <- insertMinRelativeBiomass(out)[[4]] ## the ecoregion-id header line
  toks <- suppressWarnings(as.integer(strsplit(trimws(hdr), "\\s+")[[1]]))
  testthat::expect_setequal(toks[!is.na(toks)], 1:4)
})

test_that("prepMinRelativeBiomass handles a single-ecoregion landscape", {
  ## Regression: apply() over a one-row data.frame drops to a vector, so the ecoregion code was
  ## recycled across the five shade classes -- the table declared ecoregion 1 five times and had one
  ## shade row, and LANDIS-II aborted with "The ecoregion 1 appears more than once".
  df <- data.frame(ecoregionGroup = 1L, X1 = 0.15, X2 = 0.25, X3 = 0.35, X4 = 0.45, X5 = 0.55)
  out <- prepMinRelativeBiomass(df)

  testthat::expect_equal(nrow(out), 6L) ## the ecoregion header row + 5 shade classes
  testthat::expect_equal(unname(unlist(out[, -1L])), c("1", "15%", "25%", "35%", "45%", "55%"))

  hdr <- insertMinRelativeBiomass(out)[[4]]
  toks <- suppressWarnings(as.integer(strsplit(trimws(hdr), "\\s+")[[1]]))
  testthat::expect_equal(toks[!is.na(toks)], 1L)
})

test_that("prepMinRelativeBiomass rejects an unexpected schema", {
  testthat::expect_snapshot(
    error = TRUE,
    prepMinRelativeBiomass(data.frame(ecoregion = 1L, shade1 = 0.15))
  )
})

test_that("prepEcoregionParameters gives each ecoregion its mean annual total AET", {
  ## monthly AET by ecoregion: annual totals are 30 and 70 for "101", 3 and 8.5 for "102"
  df <- data.frame(
    Year = rep(2001:2002, each = 2L),
    Month = rep(1:2, 2L),
    `101` = c(10, 20, 30, 40),
    `102` = c(1, 2, 3, 5.5),
    check.names = FALSE
  )
  out <- prepEcoregionParameters(df)

  testthat::expect_named(out, c("Ecoregions", "AET"))
  testthat::expect_equal(out$Ecoregions, c("101", "102"))
  ## means 50 and 5.75, rounded to whole millimetres
  testthat::expect_equal(out$AET, c(50, 6))
})

test_that("prepSpeciesEcoregionDataFile renames, orders and completes the table", {
  tmp_pth <- withr::local_tempdir("test_BiomassSuccession_sppeco_")
  df <- data.frame(
    speciesCode = c("abiebals", "piceglau", "pinubank"),
    maxB = c(25000, 30000, 20000),
    ecoregionGroup = factor(c("eco_b", "eco_a", "eco_a")),
    year = c(0, 0, 0),
    establishprob = c(0.5, 0.2, NA),
    maxANPP = c(800, 900, 700)
  )

  f <- prepSpeciesEcoregionDataFile(df, tmp_pth)

  testthat::expect_equal(f, file.path(tmp_pth, "species-ecoregion.csv"))
  out <- utils::read.csv(f)
  testthat::expect_named(
    out,
    c(
      "Year",
      "EcoregionName",
      "SpeciesCode",
      "ProbEstablish",
      "ProbMortality",
      "ANPPmax",
      "BiomassMax"
    )
  )
  ## the row with a missing value is dropped, not written as NA
  testthat::expect_equal(out$SpeciesCode, c("abiebals", "piceglau"))
  ## factor ecoregions are written by label, not by integer code
  testthat::expect_equal(out$EcoregionName, c("eco_b", "eco_a"))
  testthat::expect_equal(out$ProbMortality, c(0, 0))
  testthat::expect_equal(out$BiomassMax, c(25000, 30000))
  testthat::expect_type(out$Year, "integer")
})

test_that("prepFireReductionParameters supplies defaults and bounds the reductions", {
  def <- prepFireReductionParameters()
  testthat::expect_s3_class(def, "data.frame")
  testthat::expect_false(inherits(def, "data.table"))
  testthat::expect_identical(def$FireSeverity, 1:5)
  testthat::expect_equal(def$LitterReduction, c(0, 0.25, 0.5, 0.75, 1))
  testthat::expect_equal(def$WoodReduction, rep(0, 5L))

  own <- prepFireReductionParameters(data.frame(
    FireSeverity = c(1, 2),
    WoodReduction = c(0.1, 0.2),
    LitterReduction = c(0.5, 1)
  ))
  testthat::expect_identical(own$FireSeverity, 1:2)
  testthat::expect_equal(own$WoodReduction, c(0.1, 0.2))

  testthat::expect_error(
    prepFireReductionParameters(data.frame(
      FireSeverity = 1,
      WoodReduction = 1.5,
      LitterReduction = 0.5
    )),
    "WoodReduction"
  )
  testthat::expect_error(
    prepFireReductionParameters(data.frame(
      FireSeverity = 1,
      WoodReduction = 0,
      LitterReduction = -0.1
    )),
    "LitterReduction"
  )
})

test_that("prepHarvestReductionParameters supplies defaults and bounds the removals", {
  def <- prepHarvestReductionParameters()
  testthat::expect_s3_class(def, "data.frame")
  testthat::expect_false(inherits(def, "data.table"))
  testthat::expect_equal(def$PrescriptionName, c("MaxAgeClearcut", "PatchCutting"))
  testthat::expect_equal(def$CohortWoodRemoval, c(0.8, 1.0))

  hr <- data.frame(
    PrescriptionName = "Thin",
    DeadWoodReduction = 0.2,
    DeadLitterReduction = 0.1,
    CohortWoodRemoval = 0.4,
    CohortLeafRemoval = 0
  )
  testthat::expect_equal(prepHarvestReductionParameters(hr), hr)

  hr$CohortLeafRemoval <- 2
  testthat::expect_error(prepHarvestReductionParameters(hr), "CohortLeafRemoval")
})
