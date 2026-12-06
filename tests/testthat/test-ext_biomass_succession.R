## Core8 tables from biomass-succession.txt (see the NOTE in the first test). The rules below are
## those of Extension-Biomass-Succession@7802869, src/utility/InputParameterParser.cs and
## InputParameters.cs; MinRelativeBiomass values are Library-Utilities Percentages (1293ebe,
## src/Percentage.cs), which must end in "%".
.biomass_tables <- function() {
  list(
    MinRelativeBiomass = tibble::tribble(
      ~ShadeClass , ~Eco1 , ~Eco2 ,
      NA_integer_ , "101" , "102" ,
      1L          , "25%" , "25%" ,
      2L          , "45%" , "45%" ,
      3L          , "56%" , "56%" ,
      4L          , "70%" , "70%" ,
      5L          , "90%" , "90%"
    ),
    SufficientLight = tibble::tribble(
      ~class , ~X0 , ~X1 , ~X2  , ~X3  , ~X4  , ~X5  ,
      1L     , 1.0 , 0.5 , 0.25 , 0.0  , 0.0  , 0.0  ,
      2L     , 1.0 , 1.0 , 0.5  , 0.25 , 0.0  , 0.0  ,
      3L     , 1.0 , 1.0 , 1.0  , 0.5  , 0.25 , 0.0  ,
      4L     , 1.0 , 1.0 , 1.0  , 1.0  , 0.5  , 0.25 ,
      5L     , 0.1 , 0.5 , 1.0  , 1.0  , 1.0  , 1.0
    ),
    EcoregionParameters = tibble::tribble(
      ~ecoregion , ~AET , "101" , 600 , "102" , 600
    ),
    FireReductionParameters = tibble::tribble(
      ~Severity , ~WoodLitterReduct , ~LitterReduct ,
      1L        , 0.0               , 0.5           ,
      2L        , 0.0               , 0.75          ,
      3L        , 0.0               , 1.0
    ),
    HarvestReductionParameters = tibble::tribble(
      ~Name            , ~WoodLitterReduct , ~LitterReduct , ~CohortWoodRemoval , ~CohortLeafRemoval ,
      "MaxAgeClearcut" , 0.5               , 0.15          , 0.8                , 0.0                ,
      "PatchCutting"   , 1.0               , 1.0           , 1.0                , 0.0
    )
  )
}

## A BiomassSuccession object with the Core8 tables and stub input files; arguments replace fields
## (NULL unsets one). Not modifyList(), which would merge a replacement table column by column.
.biomass_ext <- function(tmp, ...) {
  f <- file.path(tmp, c("climate.txt", "ic.csv", "ic.tif", "spp.csv", "sppeco.csv"))
  for (x in f) {
    writeLines("", x)
  }
  args <- c(
    list(
      path = tmp,
      InitialCommunitiesFiles = f[2:3],
      ClimateConfigFile = f[1],
      SpeciesDataFile = f[4],
      SpeciesEcoregionDataFile = f[5]
    ),
    .biomass_tables()
  )
  over <- list(...)
  for (nm in names(over)) {
    args[nm] <- list(over[[nm]])
  }
  do.call(BiomassSuccession$new, args)
}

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
  ## The v8 parser reads both as optional (InputParameterParser.cs:96-106), and the Core8 test input
  ## leaves them out, so they are written only when set.
  tmp_pth <- withr::local_tempdir("test_BiomassSuccession_spinup_")

  tbl <- .biomass_tables()

  mk <- function(spinup_cohorts, spinup_mort) {
    BiomassSuccession$new(
      path = tmp_pth,
      Timestep = 10,
      InitialCommunitiesFiles = file.path(tmp_pth, c("ic.csv", "ic.tif")),
      ClimateConfigFile = file.path(tmp_pth, "climate.txt"),
      SpinupCohorts = spinup_cohorts,
      SpinupMortalityFraction = spinup_mort,
      MinRelativeBiomass = tbl$MinRelativeBiomass,
      SufficientLight = tbl$SufficientLight,
      SpeciesDataFile = file.path(tmp_pth, "spp.csv"),
      EcoregionParameters = tbl$EcoregionParameters,
      SpeciesEcoregionDataFile = file.path(tmp_pth, "sppeco.csv"),
      FireReductionParameters = tbl$FireReductionParameters,
      HarvestReductionParameters = tbl$HarvestReductionParameters
    )
  }

  ## referenced input files must exist (add_file() checks); contents are irrelevant here
  ref_files <- file.path(tmp_pth, c("ic.csv", "ic.tif", "climate.txt", "spp.csv", "sppeco.csv"))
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
    establishprob = c(0.5, 0.2, 0.1),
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
  ## factor ecoregions are written by label, not by integer code
  testthat::expect_equal(out$EcoregionName, c("eco_b", "eco_a", "eco_a"))
  testthat::expect_equal(out$ProbMortality, c(0, 0, 0))
  testthat::expect_equal(out$BiomassMax, c(25000, 30000, 20000))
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

test_that("BiomassSuccession$write() stops when a required input is not set", {
  tmp <- withr::local_tempdir()
  expect_no_error(.biomass_ext(tmp)$write())

  ext <- .biomass_ext(
    tmp,
    ClimateConfigFile = NULL,
    SpeciesDataFile = NULL,
    HarvestReductionParameters = NULL
  )
  expect_error(ext$write(), "required inputs not set: ClimateConfigFile, SpeciesDataFile$")
  ext <- .biomass_ext(tmp, InitialCommunitiesFiles = file.path(tmp, "ic.csv"))
  expect_error(
    ext$write(),
    "InitialCommunitiesFiles needs two files, the initial communities CSV and its map; got ic.csv",
    fixed = TRUE
  )

  ## with no harvest table the keyword is written with no rows, which the parser accepts
  ## (InputParameterParser.cs:323-358)
  ext <- .biomass_ext(tmp, HarvestReductionParameters = NULL)
  ext$write()
  out <- readLines(file.path(tmp, ext$files[1]))
  expect_equal(
    utils::tail(out[nzchar(out) & !startsWith(out, ">>")], 1L),
    "HarvestReductionParameters"
  )
})

test_that("the MinRelativeBiomass table is checked as Biomass Succession reads it", {
  mrb <- .biomass_tables()$MinRelativeBiomass
  expect_type(insertMinRelativeBiomass(mrb), "character")

  expect_error(insertMinRelativeBiomass(mrb[1:4, ]), "5 shade-class rows", fixed = TRUE)
  bad <- mrb
  bad[2, 2] <- "25"
  bad[4, 3] <- "120%"
  expect_error(
    insertMinRelativeBiomass(bad),
    "values must end in % and lie from 0% to 100%: class 1 101 (25), class 3 102 (120%)",
    fixed = TRUE
  )
  bad <- mrb
  bad[1, 3] <- "101"
  expect_error(insertMinRelativeBiomass(bad), "ecoregion named twice: 101", fixed = TRUE)
})

test_that("the SufficientLight table is checked as Biomass Succession reads it", {
  sl <- .biomass_tables()$SufficientLight
  expect_type(insertSufficientLight(sl), "character")

  expect_error(insertSufficientLight(sl[1:4, ]), "5 rows", fixed = TRUE)
  expect_error(insertSufficientLight(sl[, 1:6]), "7 columns", fixed = TRUE)
  bad <- sl
  bad[2, 3] <- 1.5
  bad[3, 4] <- NA
  expect_error(
    insertSufficientLight(bad),
    "probabilities must be numbers from 0 to 1: class 2 light 1 (1.5), class 3 light 2 (NA)",
    fixed = TRUE
  )
  bad <- sl
  bad$class <- c(1L, 3L, 2L, 4L, 5L)
  expect_error(insertSufficientLight(bad), "shade classes must be 1 to 5 in order", fixed = TRUE)
})

test_that("the EcoregionParameters table is checked as Biomass Succession reads it", {
  expect_type(insertEcoregionParameters(.biomass_tables()$EcoregionParameters), "character")

  ep <- tibble::tibble(ecoregion = c("101", "102"), AET = c(600.5, -1))
  expect_error(
    insertEcoregionParameters(ep),
    "AET must be a whole number from 0 to 10000: 101 (600.5), 102 (-1)",
    fixed = TRUE
  )
  ep <- tibble::tibble(ecoregion = c("101", "101"), AET = 600)
  expect_error(insertEcoregionParameters(ep), "ecoregion named twice: 101", fixed = TRUE)
  ep <- tibble::tibble(ecoregion = "101", AET = 600, x = 1)
  expect_error(insertEcoregionParameters(ep), "2 columns", fixed = TRUE)
})

test_that("the FireReductionParameters table is checked as Biomass Succession reads it", {
  expect_type(insertFireReductionParameters(.biomass_tables()$FireReductionParameters), "character")

  fr <- tibble::tibble(Severity = c(1, 1, 6), W = c(0, 1.2, 0), L = 0.5)
  expect_error(insertFireReductionParameters(fr), "from 1 to 5: 6", fixed = TRUE)
  expect_error(insertFireReductionParameters(fr), "severity listed twice: 1", fixed = TRUE)
  expect_error(
    insertFireReductionParameters(fr),
    "reductions must be numbers from 0 to 1: severity 1 (1.2)",
    fixed = TRUE
  )
  expect_error(insertFireReductionParameters(cbind(fr, x = 1)), "3 columns", fixed = TRUE)
})

test_that("the HarvestReductionParameters table is checked as Biomass Succession reads it", {
  hr <- .biomass_tables()$HarvestReductionParameters
  expect_type(insertHarvestReductionParameters(hr), "character")

  bad <- hr
  bad$Name[1] <- "Max Age"
  bad$CohortWoodRemoval[2] <- 1.5
  expect_error(
    insertHarvestReductionParameters(bad),
    "prescription names must be one word: 'Max Age'",
    fixed = TRUE
  )
  expect_error(
    insertHarvestReductionParameters(bad),
    "reductions and removals must be numbers from 0 to 1: PatchCutting (1.5)",
    fixed = TRUE
  )
  expect_error(insertHarvestReductionParameters(hr[, 1:4]), "5 columns", fixed = TRUE)
})

test_that("prepSpeciesEcoregionDataFile stops on values Biomass Succession mishandles", {
  tmp <- withr::local_tempdir()
  df <- data.frame(
    speciesCode = c("abiebals", "piceglau", "abiebals"),
    maxB = c(25000, 30000, 20000),
    ecoregionGroup = c("101", "101", "101"),
    year = c(0, 0, 10),
    establishprob = c(0.5, 1.2, NA),
    maxANPP = c(800, 900, 700)
  )
  expect_error(
    prepSpeciesEcoregionDataFile(df, tmp),
    "missing values: row 3 (ProbEstablish)",
    fixed = TRUE
  )
  expect_error(
    prepSpeciesEcoregionDataFile(df, tmp),
    "ProbEstablish must be from 0 to 1: row 2 (1.2)",
    fixed = TRUE
  )

  df$establishprob <- 0.5
  df$year <- c(10, 10, 20)
  expect_error(prepSpeciesEcoregionDataFile(df, tmp), "no rows for Year 0", fixed = TRUE)
  df$year <- c(0, 0, 0)
  expect_error(
    prepSpeciesEcoregionDataFile(df, tmp),
    "listed twice for one year and ecoregion: 0 101 abiebals",
    fixed = TRUE
  )
})

test_that("prepSpeciesEcoregionDataFile writes columns Biomass Succession types correctly", {
  ## CSVParser types each column from its first 5 rows, so whole-number probabilities would make an
  ## Int32 column; ANPPmax and BiomassMax are read with Convert.ToInt32.
  tmp <- withr::local_tempdir()
  df <- data.frame(
    speciesCode = c("abiebals", "piceglau"),
    maxB = c(25000.4, 30000),
    ecoregionGroup = "101",
    year = 0,
    establishprob = c(1, 0),
    maxANPP = c(800.6, 900)
  )
  lines <- readLines(prepSpeciesEcoregionDataFile(df, tmp))
  expect_equal(lines[2], '0,"101","abiebals",1.0,0.0,801,25000')
  expect_equal(lines[3], '0,"101","piceglau",0.0,0.0,900,30000')
})
