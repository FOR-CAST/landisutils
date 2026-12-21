testthat::test_that("Biomass Harvest inputs are properly created", {
  ## NOTE: reference values from the LANDIS-II Core v8 / Biomass Harvest v7 test input:
  ## testings/Core8-Harvest7.0/harvest_SetUp.txt
  ## <https://github.com/LANDIS-II-Foundation/Extension-Biomass-Harvest/tree/master/testings/Core8-Harvest7.0>

  tmp_pth <- withr::local_tempdir("test_BiomassHarvest_")

  ## the two input maps don't need to be valid rasters for this test;
  ## they only need to exist when `add_file()` is called at write time.
  mgmt_file <- file.path(tmp_pth, "harvest_Management_zones.tif")
  stands_file <- file.path(tmp_pth, "harvest_Stands.tif")
  purrr::walk(c(mgmt_file, stands_file), ~ writeLines("", .x))

  ## Single prescription from the upstream Core8-Harvest7.0 reference.
  rx_maxage <- harvestPrescription(
    name = "MaxAgeClearcut",
    StandRanking = "MaxCohortAge",
    SiteSelection = "Complete",
    CohortsRemoved = "ClearCut",
    MultipleRepeat = 20L
  )

  ## Additional prescription to exercise the SpeciesList / Economic / PatchCutting
  ## branches (not covered by the minimal upstream reference).
  econ_rank <- tibble::tribble(
    ~Species   , ~EconomicRank , ~MinimumAge ,
    "acersacc" , 100L          , 60L         ,
    "acerrubr" ,  50L          , 60L
  )
  species_list <- tibble::tribble(
    ~Species   , ~Cohorts            ,
    "abiebals" , "All"               ,
    "acersacc" , "AllExceptYoungest" ,
    "acerrubr" , "AllExceptYoungest" ,
    "pinubank" , "50"
  )
  rx_maple <- harvestPrescription(
    name = "MapleHarvest",
    StandRanking = "Economic",
    EconomicRankTable = econ_rank,
    MinimumAge = 20L,
    SiteSelection = "Complete",
    CohortsRemoved = "SpeciesList",
    SpeciesList = species_list
  )

  ## HarvestImplementations row from the upstream reference.
  impl <- tibble::tribble(
    ~MgmtArea , ~Prescription    , ~HarvestArea , ~BeginTime , ~EndTime ,
    1L        , "MaxAgeClearcut" , "10%"        ,  5L        ,  6L      ,
    1L        , "MapleHarvest"   , "5%"         , 10L        , 50L
  )

  ext_bh <- BiomassHarvest$new(
    path = tmp_pth,
    Timestep = 5L, ## upstream reference uses 5
    ManagementAreas = mgmt_file,
    Stands = stands_file,
    Prescriptions = list(rx_maxage, rx_maple),
    HarvestImplementations = impl,
    PrescriptionMaps = "harvest/biomass-harvest-prescripts-{timestep}.tif",
    BiomassMaps = "harvest/biomass-removed-{timestep}.tif",
    EventLog = file.path(tmp_pth, "harvest/biomass-harvest-event-log.csv"),
    SummaryLog = file.path(tmp_pth, "harvest/biomass-harvest-summary-log.csv")
  )

  ext_bh$write()

  testthat::expect_true(all(file.exists(file.path(tmp_pth, ext_bh$files))))

  contents <- readLines(file.path(tmp_pth, ext_bh$files[1]))
  ## NOTE: v7 user guide §3.1 says LandisData should be "Harvest", but the
  ## released v6.0 extension (shipping in the LANDIS-II v8 core) still requires
  ## "Biomass Harvest" and explicitly errors otherwise (verified against
  ## ghcr.io/landis-ii-foundation/landis-ii-v8-release:main).
  testthat::expect_true(any(grepl("^LandisData\\s+\"Biomass Harvest\"", contents)))
  testthat::expect_true(any(grepl("^Timestep\\s+5", contents)))
  testthat::expect_true(any(grepl("^ManagementAreas", contents)))
  testthat::expect_true(any(grepl("^Stands", contents)))
  testthat::expect_true(any(grepl("^Prescription\\s+MaxAgeClearcut", contents)))
  testthat::expect_true(any(grepl("^StandRanking\\s+MaxCohortAge", contents)))
  testthat::expect_true(any(grepl("^SiteSelection\\s+Complete", contents)))
  testthat::expect_true(any(grepl("^CohortsRemoved\\s+ClearCut", contents)))
  testthat::expect_true(any(grepl("^MultipleRepeat\\s+20", contents)))
  testthat::expect_true(any(grepl("^Prescription\\s+MapleHarvest", contents)))
  testthat::expect_true(any(grepl("^StandRanking\\s+Economic", contents)))
  testthat::expect_true(any(grepl("^CohortsRemoved\\s+SpeciesList", contents)))
  testthat::expect_true(any(grepl("^HarvestImplementations", contents)))
  testthat::expect_true(any(grepl("^\\s*1\\s+MaxAgeClearcut\\s+10%\\s+5\\s+6", contents)))
  testthat::expect_true(any(grepl(
    "^PrescriptionMaps\\s+harvest/biomass-harvest-prescripts-\\{timestep\\}\\.tif",
    contents
  )))
  testthat::expect_true(any(grepl(
    "^BiomassMaps\\s+harvest/biomass-removed-\\{timestep\\}\\.tif",
    contents
  )))
  testthat::expect_true(any(grepl(
    "^EventLog\\s+harvest/biomass-harvest-event-log\\.csv",
    contents
  )))
  testthat::expect_true(any(grepl(
    "^SummaryLog\\s+harvest/biomass-harvest-summary-log\\.csv",
    contents
  )))

  withr::deferred_run()
})

testthat::test_that("BiomassHarvest EventLog/SummaryLog defaults resolve under an absolute path", {
  ## Regression (0.0.64): the bare relative-string defaults were mangled by the
  ## `.relPath()` active binding when `path` was absolute, yielding broken
  ## `../../` log paths. The defaults must render scenario-relative.
  tmp_pth <- withr::local_tempdir("test_BiomassHarvest_default_logs_")

  mgmt_file <- file.path(tmp_pth, "mgmt.tif")
  stands_file <- file.path(tmp_pth, "stands.tif")
  purrr::walk(c(mgmt_file, stands_file), ~ writeLines("", .x))

  rx <- harvestPrescription(
    name = "CC",
    StandRanking = "MaxCohortAge",
    SiteSelection = "Complete",
    CohortsRemoved = "ClearCut"
  )
  impl <- tibble::tribble(
    ~MgmtArea , ~Prescription , ~HarvestArea , ~BeginTime , ~EndTime ,
    1L        , "CC"          , "10%"        , 0L         , 10L
  )

  ext_bh <- BiomassHarvest$new(
    path = tmp_pth,
    Timestep = 1L,
    ManagementAreas = mgmt_file,
    Stands = stands_file,
    Prescriptions = list(rx),
    HarvestImplementations = impl
    ## EventLog / SummaryLog omitted on purpose -> exercise the defaults
  )

  testthat::expect_equal(ext_bh$EventLog, "biomass-harvest/log.csv")
  testthat::expect_equal(ext_bh$SummaryLog, "biomass-harvest/summarylog.csv")

  ext_bh$write()
  contents <- readLines(file.path(tmp_pth, ext_bh$files[1]))
  testthat::expect_true(any(grepl("^EventLog\\s+biomass-harvest/log\\.csv", contents)))
  testthat::expect_true(any(grepl("^SummaryLog\\s+biomass-harvest/summarylog\\.csv", contents)))
  testthat::expect_false(any(grepl("\\.\\./", contents))) ## no broken ../ paths

  withr::deferred_run()
})

testthat::test_that("prescription keywords are written where the parser reads them", {
  ## Order read by Library-Harvest-Mgmt InputParametersParser.cs:
  ## ReadRankingMethod(), then ForestTypeTable, SiteSelection, ..., repeats.
  rx <- harvestPrescription(
    name = "Salvage",
    StandRanking = "TimeSinceDisturbance",
    TimeSinceLastFire = 5L,
    PresalvageYears = 3L,
    MinimumAge = 20L,
    MaximumAge = 200L,
    StandAdjacency = 10L,
    AdjacencyType = "TimeSinceLastHarvested",
    MinimumTimeSinceLastHarvest = 30L,
    SiteSelection = "PatchCutting",
    PatchPercentage = 87.5,
    PatchSize = 14,
    AllowOverlap = TRUE,
    CohortsRemoved = "ClearCut",
    MultipleRepeat = 20L,
    TimesToRepeat = 3L,
    RepeatExactCells = FALSE
  )
  lines <- trimws(insertPrescription(rx))
  keyword <- sub("[[:space:]].*$", "", lines)
  order_read <- c(
    "StandRanking",
    "PresalvageYears",
    "MinimumAge",
    "MaximumAge",
    "TimeSinceLastFire",
    "StandAdjacency",
    "AdjacencyType",
    "MinimumTimeSinceLastHarvest",
    "SiteSelection",
    "CohortsRemoved",
    "MultipleRepeat",
    "TimesToRepeat",
    "RepeatExactCells"
  )
  testthat::expect_identical(keyword[keyword %in% order_read], order_read)

  testthat::expect_identical(
    grep("^SiteSelection", lines, value = TRUE),
    "SiteSelection    PatchCutting    87.5%    14    AllowOverlap"
  )
  testthat::expect_false("AllowOverlap" %in% keyword)
})

testthat::test_that("site-selection flags are refused where the parser would reject them", {
  testthat::expect_snapshot(error = TRUE, {
    harvestPrescription(
      name = "CC",
      StandRanking = "MaxCohortAge",
      SiteSelection = "Complete",
      AllowOverlap = TRUE,
      CohortsRemoved = "ClearCut"
    )
  })
  testthat::expect_snapshot(error = TRUE, {
    harvestPrescription(
      name = "CC",
      StandRanking = "MaxCohortAge",
      SiteSelection = "PatchCutting",
      PatchPercentage = 50,
      PatchSize = 4,
      RepeatExactCells = FALSE,
      CohortsRemoved = "ClearCut"
    )
  })
})

testthat::test_that("a FireHazard ranking writes its fuel-type table under the ranking line", {
  fh <- data.frame(FuelType = c(1L, 2L), FuelTypeRank = c(10L, 50L))
  rx <- harvestPrescription(
    name = "Hazard",
    StandRanking = "FireHazard",
    FireHazardTable = fh,
    SiteSelection = "Complete",
    CohortsRemoved = "ClearCut"
  )
  lines <- as.character(insertPrescription(rx))

  i <- match("StandRanking    FireHazard", lines)
  testthat::expect_false(is.na(i))
  testthat::expect_identical(
    lines[i + 2:5],
    c(
      ">> Fuel Type Index    Fuel Type Rank",
      ">> ---------------    --------------",
      "1    10",
      "2    50"
    )
  )

  ## the table is required, with both columns
  testthat::expect_error(
    harvestPrescription(
      name = "Hazard",
      StandRanking = "FireHazard",
      SiteSelection = "Complete",
      CohortsRemoved = "ClearCut"
    ),
    "is.null(FireHazardTable)",
    fixed = TRUE
  )
  testthat::expect_error(
    harvestPrescription(
      name = "Hazard",
      StandRanking = "FireHazard",
      FireHazardTable = fh["FuelType"],
      SiteSelection = "Complete",
      CohortsRemoved = "ClearCut"
    ),
    "FuelTypeRank",
    fixed = TRUE
  )
})

testthat::test_that("stand-spread site selection writes its target sizes in order", {
  rx <- harvestPrescription(
    name = "Spread",
    StandRanking = "Random",
    SiteSelection = "PartialStandSpread",
    MinTargetSize = 1,
    MaxTargetSize = 40,
    CohortsRemoved = "ClearCut"
  )
  testthat::expect_identical(
    as.character(insertSiteSelection(rx)),
    c("SiteSelection    PartialStandSpread    1    40", "")
  )

  testthat::expect_error(
    harvestPrescription(
      name = "Spread",
      StandRanking = "Random",
      SiteSelection = "CompleteStandSpread",
      MinTargetSize = 40,
      MaxTargetSize = 1,
      CohortsRemoved = "ClearCut"
    ),
    "MaxTargetSize >= MinTargetSize",
    fixed = TRUE
  )
  testthat::expect_error(
    harvestPrescription(
      name = "Spread",
      StandRanking = "Random",
      SiteSelection = "CompleteStandSpread",
      CohortsRemoved = "ClearCut"
    ),
    "is.null(MinTargetSize)",
    fixed = TRUE
  )
})

testthat::test_that("patch cutting without AllowOverlap writes no trailing flag", {
  rx <- harvestPrescription(
    name = "Patch",
    StandRanking = "MaxCohortAge",
    SiteSelection = "PatchCutting",
    PatchPercentage = 10,
    PatchSize = 2,
    CohortsRemoved = "ClearCut"
  )
  testthat::expect_identical(
    as.character(insertSiteSelection(rx)),
    c("SiteSelection    PatchCutting    10%    2", "")
  )
})

testthat::test_that("a single-repeat entry writes its own cohort removal and planting", {
  sl <- data.frame(Species = c("abiebals", "pinubank"), Cohorts = c("All", "1-40"))
  rx <- harvestPrescription(
    name = "Shelterwood",
    StandRanking = "MaxCohortAge",
    TimeSinceLastWind = 15L,
    SiteSelection = "Complete",
    PreventEstablishment = TRUE,
    CohortsRemoved = "SpeciesList",
    SpeciesList = sl,
    Plant = c("pinubank", "piceglau"),
    SingleRepeat = 10,
    SingleRepeatCohortsRemoved = "SpeciesList",
    SingleRepeatSpeciesList = sl[1, ],
    SingleRepeatPlant = "abiebals"
  )
  lines <- as.character(insertPrescription(rx))

  testthat::expect_true("TimeSinceLastWind    15" %in% lines)
  testthat::expect_true("PreventEstablishment" %in% lines)
  testthat::expect_true("Plant    pinubank piceglau" %in% lines)
  i <- match("SingleRepeat    10", lines)
  testthat::expect_false(is.na(i))
  testthat::expect_identical(
    lines[i + 1:7],
    c(
      "",
      "CohortsRemoved    SpeciesList",
      ">> Species    Cohorts",
      ">> -------    ---------",
      "abiebals    All",
      "",
      "Plant    abiebals"
    )
  )
  ## PreventEstablishment comes before CohortsRemoved, the order the parser reads them in
  testthat::expect_lt(
    match("PreventEstablishment", lines),
    match("CohortsRemoved    SpeciesList", lines)
  )
  testthat::expect_false(any(grepl("^MultipleRepeat", lines)))
})

testthat::test_that("repeat and species-list arguments are validated", {
  args <- list(
    name = "R",
    StandRanking = "MaxCohortAge",
    SiteSelection = "Complete",
    CohortsRemoved = "ClearCut"
  )

  ## a repeat entry needs its own CohortsRemoved
  testthat::expect_error(
    do.call(harvestPrescription, c(args, SingleRepeat = 10)),
    "is.null(SingleRepeatCohortsRemoved)",
    fixed = TRUE
  )
  ## ... and a species list when that is SpeciesList
  testthat::expect_error(
    do.call(
      harvestPrescription,
      c(args, SingleRepeat = 10, SingleRepeatCohortsRemoved = "SpeciesList")
    ),
    "is.null(SingleRepeatSpeciesList)",
    fixed = TRUE
  )
  ## single and multiple repeats are exclusive
  testthat::expect_error(
    do.call(
      harvestPrescription,
      c(args, SingleRepeat = 10, SingleRepeatCohortsRemoved = "ClearCut", MultipleRepeat = 20)
    ),
    "is.null(SingleRepeat) || is.null(MultipleRepeat)",
    fixed = TRUE
  )
  ## SpeciesList removal needs the species list
  args$CohortsRemoved <- "SpeciesList"
  testthat::expect_error(do.call(harvestPrescription, args), "is.null(SpeciesList)", fixed = TRUE)
})

testthat::test_that("RepeatExactCells = FALSE is refused outside patch cutting", {
  testthat::expect_error(
    harvestPrescription(
      name = "CC",
      StandRanking = "MaxCohortAge",
      SiteSelection = "Complete",
      CohortsRemoved = "ClearCut",
      MultipleRepeat = 20L,
      RepeatExactCells = FALSE
    ),
    "`RepeatExactCells = FALSE` applies only to `SiteSelection = \"PatchCutting\"`",
    fixed = TRUE
  )
})

testthat::test_that("a forest-type table is written with its header and required columns", {
  ft <- data.frame(
    InclusionRule = c("Required", "Forbidden"),
    AgeRange = c("40-200", "1-40"),
    PercentCells = c("highest", "50"),
    Species = c("abiebals piceglau", "pinubank")
  )
  testthat::expect_identical(
    as.character(insertForestTypeTable(ft)),
    c(
      "ForestTypeTable",
      ">> InclusionRule    ageRange    percentCells    species",
      ">> -------------    --------    ------------    -------",
      "Required    40-200    highest    abiebals piceglau",
      "Forbidden    1-40    50    pinubank",
      ""
    )
  )
  testthat::expect_identical(insertForestTypeTable(NULL), character(0))
  testthat::expect_error(insertForestTypeTable(ft[, -4]), "all(c(\"InclusionRule\"", fixed = TRUE)
})

testthat::test_that("harvest implementations write only the time columns supplied", {
  base <- data.frame(MgmtArea = 1L, Prescription = "CC", HarvestArea = "10%")

  testthat::expect_identical(
    as.character(insertHarvestImplementations(base)),
    c(
      "HarvestImplementations",
      ">> Mgmt Area    Prescription    Harvest Area",
      ">> ---------    ------------    ------------",
      "1    CC    10%",
      ""
    )
  )

  begin <- as.character(insertHarvestImplementations(cbind(base, BeginTime = 5L)))
  testthat::expect_identical(
    begin[2:4],
    c(
      ">> Mgmt Area    Prescription    Harvest Area    Begin Time",
      ">> ---------    ------------    ------------    ----------",
      "1    CC    10%    5"
    )
  )

  testthat::expect_error(insertHarvestImplementations(base[, -3]), "colnames(df)", fixed = TRUE)
})

testthat::test_that("Prescriptions take one prescription, a list, or NULL, and nothing else", {
  tmp_pth <- withr::local_tempdir("test_BiomassHarvest_rx_")
  rx1 <- harvestPrescription(
    name = "A",
    StandRanking = "MaxCohortAge",
    SiteSelection = "Complete",
    CohortsRemoved = "ClearCut"
  )
  rx2 <- harvestPrescription(
    name = "B",
    StandRanking = "Random",
    SiteSelection = "Complete",
    CohortsRemoved = "PlantOnly",
    Plant = "pinubank"
  )

  ext <- BiomassHarvest$new(path = tmp_pth, Timestep = 1L, Prescriptions = rx1)
  testthat::expect_length(ext$Prescriptions, 1L)
  testthat::expect_identical(ext$Prescriptions[[1L]]$name, "A")

  ext$add_prescription(rx2)
  testthat::expect_identical(vapply(ext$Prescriptions, `[[`, "", "name"), c("A", "B"))
  testthat::expect_error(ext$add_prescription(list(name = "C")), "HarvestPrescription")

  ext$Prescriptions <- NULL
  testthat::expect_identical(ext$Prescriptions, list())
  testthat::expect_error(ext$Prescriptions <- list(rx1, "B"), "HarvestPrescription")
})

## Library-Harvest-Mgmt 49c6f81, src/InputParametersParser.cs: the ranking requirements are
## InputVar<ushort> (:373-470), MinTimeSinceDamage and the repeat values InputVar<int> (:237-296).
.rx_args <- list(
  name = "R",
  StandRanking = "MaxCohortAge",
  SiteSelection = "Complete",
  CohortsRemoved = "ClearCut"
)

testthat::test_that("prescription ages and years must be whole numbers LANDIS-II can read", {
  rx <- function(...) do.call(harvestPrescription, utils::modifyList(.rx_args, list(...)))
  testthat::expect_error(
    rx(MinimumAge = 5.5),
    "Prescription R: MinimumAge must be a whole number from 0 to 65535; got 5.5",
    fixed = TRUE
  )
  testthat::expect_error(
    rx(StandAdjacency = 70000, AdjacencyType = "StandAge"),
    "Prescription R: StandAdjacency must be a whole number from 0 to 65535; got 70000",
    fixed = TRUE
  )
  testthat::expect_error(
    rx(MinTimeSinceDamage = 1.5),
    "Prescription R: MinTimeSinceDamage must be a whole number",
    fixed = TRUE
  )
  testthat::expect_error(
    rx(MultipleRepeat = 7.5),
    "Prescription R: MultipleRepeat must be a whole number",
    fixed = TRUE
  )
  testthat::expect_error(
    rx(MultipleRepeat = 10, TimesToRepeat = 1),
    "Prescription R: TimesToRepeat must be a whole number from 2 to",
    fixed = TRUE
  )
  testthat::expect_error(
    rx(TimesToRepeat = 3),
    "Prescription R: TimesToRepeat is read only after MultipleRepeat",
    fixed = TRUE
  )
  testthat::expect_error(
    rx(MaximumAge = 20, MinimumAge = 30),
    "Prescription R: MaximumAge (20) is below MinimumAge (30)",
    fixed = TRUE
  )
})

testthat::test_that("PresalvageYears after an Economic or FireHazard table is refused", {
  ## the table is read until a name in a list that lacks PresalvageYears (parser :373-380, 482-496)
  testthat::expect_error(
    harvestPrescription(
      name = "R",
      StandRanking = "FireHazard",
      FireHazardTable = data.frame(FuelType = 1L, FuelTypeRank = 10L),
      PresalvageYears = 5L,
      SiteSelection = "Complete",
      CohortsRemoved = "ClearCut"
    ),
    "Prescription R: PresalvageYears cannot follow a FireHazard ranking table",
    fixed = TRUE
  )
})

testthat::test_that("stand-adjacency settings come together, and the set-aside warns", {
  rx <- function(...) do.call(harvestPrescription, utils::modifyList(.rx_args, list(...)))
  msg <- "Prescription R: StandAdjacency and AdjacencyType must be given together"
  testthat::expect_error(rx(StandAdjacency = 10), msg, fixed = TRUE)
  testthat::expect_error(rx(AdjacencyType = "StandAge"), msg, fixed = TRUE)
  testthat::expect_error(
    rx(AdjacencyNeighborSetAside = 10),
    "Prescription R: AdjacencyNeighborSetAside is read only after StandAdjacency",
    fixed = TRUE
  )
  ## HM src/ManagementArea.cs:358-387 compares the requirement's type name with a string it never
  ## equals, so the set-aside is never applied
  testthat::expect_warning(
    rx(StandAdjacency = 10, AdjacencyType = "StandAge", AdjacencyNeighborSetAside = 10),
    "Prescription R: AdjacencyNeighborSetAside has no effect",
    fixed = TRUE
  )
})

testthat::test_that("a TimeSinceDisturbance ranking takes either or both disturbance times", {
  rx <- function(...) {
    do.call(
      harvestPrescription,
      utils::modifyList(.rx_args, list(StandRanking = "TimeSinceDisturbance", ...))
    )
  }
  both <- rx(TimeSinceLastFire = 10, TimeSinceLastWind = 20)
  testthat::expect_identical(c(both$TimeSinceLastFire, both$TimeSinceLastWind), c(10, 20))
  testthat::expect_error(
    rx(),
    "Prescription R: a TimeSinceDisturbance ranking needs TimeSinceLastFire or TimeSinceLastWind",
    fixed = TRUE
  )
})

testthat::test_that("stand-spread sizes must be finite, with a maximum above 0", {
  rx <- function(...) {
    do.call(
      harvestPrescription,
      utils::modifyList(.rx_args, list(SiteSelection = "PartialStandSpread", ...))
    )
  }
  ## StandSpreading.cs:142-158: "Max target harvest size must be positive"
  testthat::expect_error(
    rx(MinTargetSize = 0, MaxTargetSize = 0),
    "MaxTargetSize > 0",
    fixed = TRUE
  )
  testthat::expect_error(
    rx(MinTargetSize = 1, MaxTargetSize = Inf),
    "is.finite(MaxTargetSize)",
    fixed = TRUE
  )
})

testthat::test_that("Plant lists each species once, and PlantOnly without Plant warns", {
  rx <- function(...) do.call(harvestPrescription, utils::modifyList(.rx_args, list(...)))
  ## SH src/BasicParameterParser.cs:377-415: "The species {0} appears more than once."
  testthat::expect_error(
    rx(Plant = c("abiebals pinubank", "abiebals")),
    "Prescription R: Plant lists a species more than once: abiebals",
    fixed = TRUE
  )
  testthat::expect_error(
    rx(
      SingleRepeat = 10,
      SingleRepeatCohortsRemoved = "ClearCut",
      SingleRepeatPlant = c("pinubank", "pinubank")
    ),
    "Prescription R: SingleRepeatPlant lists a species more than once: pinubank",
    fixed = TRUE
  )
  ## MultiSpeciesCohortSelector.cs:54-60: PlantOnly selects no cohorts, so without species to plant
  ## the prescription does nothing
  testthat::expect_warning(
    rx(CohortsRemoved = "PlantOnly"),
    "Prescription R: CohortsRemoved PlantOnly without Plant removes and plants nothing",
    fixed = TRUE
  )
  testthat::expect_warning(
    rx(SingleRepeat = 10, SingleRepeatCohortsRemoved = "PlantOnly"),
    "Prescription R: SingleRepeat CohortsRemoved PlantOnly without SingleRepeatPlant",
    fixed = TRUE
  )
  testthat::expect_no_warning(rx(CohortsRemoved = "PlantOnly", Plant = "pinubank"))
})

## HM src/InputParametersParser.cs:500-585 (economic and fire-hazard rows), :599-688 (forest-type
## rows); Library-Site-Harvest 525e886 src/BasicParameterParser.cs:105-262, 317-369 (species lists).
testthat::test_that("economic and fire-hazard tables are checked as the parser reads them", {
  rx <- function(...) do.call(harvestPrescription, utils::modifyList(.rx_args, list(...)))
  econ <- data.frame(
    Species = c("acersacc", "acersacc", "acerrubr"),
    EconomicRank = c(100, 150, 50),
    MinimumAge = c(60, 60, 5.5)
  )
  err <- tryCatch(rx(StandRanking = "Economic", EconomicRankTable = econ), error = conditionMessage)
  testthat::expect_match(err, "Prescription R tables that LANDIS-II would reject", fixed = TRUE)
  testthat::expect_match(err, "EconomicRankTable: species listed twice: acersacc", fixed = TRUE)
  testthat::expect_match(
    err,
    "EconomicRankTable: EconomicRank must be a whole number from 0 to 100: acersacc (150)",
    fixed = TRUE
  )
  testthat::expect_match(
    err,
    "EconomicRankTable: MinimumAge must be a whole number from 0 to 65535: acerrubr (5.5)",
    fixed = TRUE
  )
  testthat::expect_error(
    rx(StandRanking = "Economic", EconomicRankTable = econ[0, ]),
    "EconomicRankTable: no rows",
    fixed = TRUE
  )

  fh <- data.frame(FuelType = c(1, 1, 150), FuelTypeRank = c(10, 20, 101))
  err <- tryCatch(rx(StandRanking = "FireHazard", FireHazardTable = fh), error = conditionMessage)
  testthat::expect_match(err, "FireHazardTable: fuel type listed twice: 1", fixed = TRUE)
  testthat::expect_match(
    err,
    "FireHazardTable: FuelType must be a whole number from 0 to 149: 150",
    fixed = TRUE
  )
  testthat::expect_match(
    err,
    "FireHazardTable: FuelTypeRank must be a whole number from 0 to 100: 150 (101)",
    fixed = TRUE
  )
})

testthat::test_that("forest-type tables are checked as the parser reads them", {
  rx <- function(ft) do.call(harvestPrescription, c(.rx_args, list(ForestTypeTable = ft)))
  ft <- data.frame(
    InclusionRule = c("Required", "Forbidden", "Optional", "Optional"),
    AgeRange = c("40-200", "1-40", "10", "20-30"),
    PercentCells = c("highest", "50", "40%", "Highest"),
    Species = c("abiebals piceglau", "pinubank", "abiebals", "pinubank")
  )
  testthat::expect_s3_class(rx(ft), "HarvestPrescription")

  bad <- data.frame(
    InclusionRule = c("required", "Optional", "Required", "Required"),
    AgeRange = c("0-50", "50-10", "10-", "70000"),
    PercentCells = c("50.5", "120", "50", "50"),
    Species = c("abiebals abiebals", "pinubank", "abiebals", "pinubank")
  )
  err <- tryCatch(rx(bad), error = conditionMessage)
  testthat::expect_match(
    err,
    "ForestTypeTable: InclusionRule must be Optional, Required or Forbidden: row 1 (required)",
    fixed = TRUE
  )
  testthat::expect_match(
    err,
    "ForestTypeTable: AgeRange must be an age or a range a-b, 1 <= a <= b <= 65535: row 1 (0-50), row 2 (50-10), row 3 (10-), row 4 (70000)",
    fixed = TRUE
  )
  ## InclusionRule.cs:33-41 reads any other text as `highest`
  testthat::expect_match(
    err,
    "ForestTypeTable: PercentCells must be highest or a whole number from 0 to 100: row 1 (50.5), row 2 (120)",
    fixed = TRUE
  )
  testthat::expect_match(
    err,
    "ForestTypeTable: species listed twice in a row: row 1 (abiebals)",
    fixed = TRUE
  )
  testthat::expect_match(
    err,
    "ForestTypeTable: one Optional row, where LANDIS-II needs none or more than one",
    fixed = TRUE
  )
})

testthat::test_that("species-list cohorts are checked as the parser reads them", {
  ok <- landisutils:::.harvestCohortsOk
  for (x in c(
    "All",
    "AllExceptOldest",
    "1/3",
    "10",
    "10-50",
    "10-50(30%)",
    "10 (50%) 20-30 ( 25 % )",
    "1-65535(0%)"
  )) {
    testthat::expect_true(ok(x), label = x)
  }
  for (x in c(
    "all",
    "1/0",
    "All 10",
    "0",
    "50-10",
    "10-50 40",
    "10(150%)",
    "10 10",
    "10(50)",
    "abc",
    "",
    "70000"
  )) {
    testthat::expect_false(ok(x), label = x)
  }

  sl <- data.frame(Species = c("abiebals", "abiebals", "pinubank"), Cohorts = c("All", "10", "0"))
  err <- tryCatch(
    do.call(
      harvestPrescription,
      utils::modifyList(.rx_args, list(CohortsRemoved = "SpeciesList", SpeciesList = sl))
    ),
    error = conditionMessage
  )
  testthat::expect_match(err, "SpeciesList: species listed twice: abiebals", fixed = TRUE)
  testthat::expect_match(err, "SpeciesList: Cohorts LANDIS-II cannot read", fixed = TRUE)
  testthat::expect_match(err, "pinubank (0)", fixed = TRUE)
  testthat::expect_error(
    do.call(
      harvestPrescription,
      utils::modifyList(
        .rx_args,
        list(
          SingleRepeat = 10,
          SingleRepeatCohortsRemoved = "SpeciesList",
          SingleRepeatSpeciesList = sl[0, ]
        )
      )
    ),
    "SingleRepeatSpeciesList: no rows",
    fixed = TRUE
  )
})

## A BiomassHarvest in `dir`, with placeholder management-area and stand maps.
.bh_ext <- function(dir, rx = list(do.call(harvestPrescription, .rx_args)), impl = NULL, ...) {
  maps <- file.path(dir, c("mgmt.tif", "stands.tif"))
  for (f in maps) {
    writeLines("", f)
  }
  BiomassHarvest$new(
    path = dir,
    Timestep = 5L,
    ManagementAreas = maps[[1L]],
    Stands = maps[[2L]],
    Prescriptions = rx,
    HarvestImplementations = impl %||%
      data.frame(MgmtArea = 1L, Prescription = rx[[1L]]$name, HarvestArea = "10%"),
    ...
  )
}

## Library-Utilities 1293ebe src/OutputPath.cs:34-123 with HM src/MapNames.cs:14-34.
testthat::test_that("map templates need {timestep} and no other variable", {
  dir <- withr::local_tempdir("test_BiomassHarvest_maps_")
  testthat::expect_error(
    .bh_ext(dir, PrescriptionMaps = "harvest/rx.tif"),
    "PrescriptionMaps: the template must include {timestep}; got harvest/rx.tif",
    fixed = TRUE
  )
  testthat::expect_error(
    .bh_ext(dir, BiomassMaps = "harvest/{year}-{timestep}.tif"),
    "BiomassMaps: unknown template variable {year}",
    fixed = TRUE
  )
  ext <- .bh_ext(dir, PrescriptionMaps = "harvest/{LEFT-BRACE}rx-{timestep}.tif")
  testthat::expect_identical(ext$PrescriptionMaps, "harvest/{LEFT-BRACE}rx-{timestep}.tif")
  ## the parser requires PrescriptionMaps (InputParametersParser.cs:149-151); BiomassMaps is optional
  testthat::expect_error(ext$PrescriptionMaps <- NULL, "PrescriptionMaps is required", fixed = TRUE)
  ext$BiomassMaps <- NULL
  testthat::expect_null(ext$BiomassMaps)
})

testthat::test_that("logs need a path, and prescription names must be unique", {
  dir <- withr::local_tempdir("test_BiomassHarvest_names_")
  testthat::expect_error(
    .bh_ext(dir, EventLog = "  "),
    "EventLog must be a non-blank file path",
    fixed = TRUE
  )
  rx <- do.call(harvestPrescription, .rx_args)
  ## InputParametersParser.cs:217-220: "The name {0} was previously used on line {1}"
  testthat::expect_error(.bh_ext(dir, rx = list(rx, rx)), "repeated: R", fixed = TRUE)
  ext <- .bh_ext(dir)
  testthat::expect_error(ext$add_prescription(rx), "repeated: R", fixed = TRUE)
})

## InputParametersParser.cs:904-1030; UT src/Percentage.cs:105-118.
testthat::test_that("harvest implementations are checked as the parser reads them", {
  dir <- withr::local_tempdir("test_BiomassHarvest_impl_")
  impl <- data.frame(
    MgmtArea = c(70000, 1, 1, 2),
    Prescription = c("R", "Nope", "R", "R"),
    HarvestArea = c("0%", "150%", "10%", "20%Stands"),
    BeginTime = c(-1, 0, NA, 10),
    EndTime = c(10, 10, 20, 5)
  )
  err <- tryCatch(.bh_ext(dir, impl = impl)$write(), error = conditionMessage)
  testthat::expect_match(err, "HarvestImplementations that LANDIS-II would reject", fixed = TRUE)
  testthat::expect_match(
    err,
    "MgmtArea must be a whole number from 0 to 65535: row 1 (70000)",
    fixed = TRUE
  )
  testthat::expect_match(err, "Prescription not defined: row 2 (Nope)", fixed = TRUE)
  testthat::expect_match(err, "row 1 (0%), row 2 (150%)", fixed = TRUE)
  testthat::expect_match(
    err,
    "BeginTime must be a whole number of years, 0 or more: row 1 (-1), row 3 (NA)",
    fixed = TRUE
  )
  testthat::expect_match(
    err,
    "EndTime must be a whole number, BeginTime or more: row 4 (5)",
    fixed = TRUE
  )

  testthat::expect_error(
    .bh_ext(dir, impl = impl[3, c(1:3, 5)])$write(),
    "HarvestImplementations: an EndTime column needs a BeginTime column",
    fixed = TRUE
  )

  ok <- data.frame(MgmtArea = 1:2, Prescription = "R", HarvestArea = c(10, "20%Stands"))
  ext <- .bh_ext(dir, impl = ok)
  ext$write()
  lines <- readLines(file.path(dir, ext$files[1]))
  testthat::expect_true(all(c("1    R    10%", "2    R    20%Stands") %in% lines))
})

testthat::test_that("repeat intervals off the harvest timestep warn with the rounded interval", {
  dir <- withr::local_tempdir("test_BiomassHarvest_repeat_")
  rx <- do.call(harvestPrescription, c(.rx_args, list(MultipleRepeat = 7)))
  ## InputParametersParser.cs:874-891 rounds the interval up to a multiple of Timestep
  testthat::expect_warning(
    .bh_ext(dir, rx = list(rx))$write(),
    "Prescription R: MultipleRepeat 7 is not a multiple of Timestep 5; LANDIS-II rounds it up to 10",
    fixed = TRUE
  )
})

testthat::test_that("repeat settings do not carry over to later prescriptions", {
  ## InputParametersParser.cs:209-213, 277-306 keeps TimesToRepeat and RepeatExactCells from one
  ## MultipleRepeat prescription to the next that leaves them out
  dir <- withr::local_tempdir("test_BiomassHarvest_carry_")
  first <- harvestPrescription(
    name = "First",
    StandRanking = "MaxCohortAge",
    SiteSelection = "PatchCutting",
    PatchPercentage = 50,
    PatchSize = 4,
    CohortsRemoved = "ClearCut",
    MultipleRepeat = 10,
    TimesToRepeat = 3,
    RepeatExactCells = FALSE
  )
  later <- do.call(
    harvestPrescription,
    utils::modifyList(.rx_args, list(name = "Later", MultipleRepeat = 10))
  )

  block <- function(rx) {
    ext <- .bh_ext(dir, rx = rx)
    ext$write()
    lines <- trimws(readLines(file.path(dir, ext$files[1])))
    at <- grep("^Prescription +Later", lines)
    lines[at:length(lines)]
  }
  after <- block(list(first, later))
  testthat::expect_true(all(c("TimesToRepeat    -1", "RepeatExactCells    yes") %in% after))
  before <- block(list(later, first))
  testthat::expect_false(any(grepl("^TimesToRepeat    -1", before)))
})

testthat::test_that("harvest implementations accept a data.table", {
  df <- data.frame(MgmtArea = 1L, Prescription = "CC", HarvestArea = "10%", BeginTime = 5L)
  testthat::expect_identical(
    insertHarvestImplementations(data.table::as.data.table(df)),
    insertHarvestImplementations(df)
  )
})
