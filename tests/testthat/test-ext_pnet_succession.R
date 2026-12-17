testthat::test_that("PnET-Succession inputs are properly created", {
  ## NOTE: reference values from the LANDIS-II Core v8 / PnET-Succession example input:
  ## deploy/examples/biomass-Pnet-succession-example-v8/PnET-succession.txt
  ## <https://github.com/LANDIS-II-Foundation/Extension-PnET-Succession/tree/master/deploy/examples/biomass-Pnet-succession-example-v8>

  tmp_pth <- withr::local_tempdir("test_PnETSuccession_")

  ## stub map and community files in a temp directory -- only their paths are checked.
  ## The parameter files are the upstream example's, since $write() checks them together.
  ## NOTE: upstream reference uses ".gis" for raster inputs; we use ".tif" here.
  init_comm_csv <- file.path(tmp_pth, "initial-communities.csv")
  init_comm_map <- file.path(tmp_pth, "initial-communities.tif")
  spp_params <- file.path(tmp_pth, "PnETSpeciesParameters.txt")
  eco_params <- file.path(tmp_pth, "EcoregionParameters.txt")
  generic_params <- file.path(tmp_pth, "GenericPnETParameters.txt")
  outsites <- file.path(tmp_pth, "PNEToutputsites.txt")

  climate <- file.path(tmp_pth, "climate.txt") ## named by the fixture's EcoregionParameters
  stub_files <- c(init_comm_csv, init_comm_map, outsites, climate)
  purrr::walk2(.x = rep("", length(stub_files)), .y = stub_files, .f = writeLines)
  file.copy(pnet_fixture(basename(c(spp_params, eco_params, generic_params))), tmp_pth)

  ext_pnet <- PnETSuccession$new(
    path = tmp_pth,
    Timestep = 10L,
    StartYear = 2000L,
    SeedingAlgorithm = "WardSeedDispersal",
    Latitude = 42,
    PNEToutputsites = outsites,
    InitialCommunities = init_comm_csv,
    InitialCommunitiesMap = init_comm_map,
    PnETGenericParameters = generic_params,
    PnETSpeciesParameters = spp_params,
    EcoregionParameters = eco_params
  )

  ext_pnet$write()

  testthat::expect_true(all(file.exists(file.path(tmp_pth, ext_pnet$files))))
  testthat::expect_contains(ext_pnet$files, "climate.txt")
  testthat::expect_equal(ext_pnet$type, "succession")
  testthat::expect_equal(ext_pnet$SeedingAlgorithm, "WardSeedDispersal")

  written <- readLines(file.path(tmp_pth, ext_pnet$files[1]))
  testthat::expect_true(any(grepl('LandisData.*"PnET-Succession"', written)))
  testthat::expect_true(any(grepl("^Timestep\\s+10", written)))
  testthat::expect_true(any(grepl("^StartYear\\s+2000", written)))
  testthat::expect_true(any(grepl("^SeedingAlgorithm\\s+\"?WardSeedDispersal", written)))
  testthat::expect_true(any(grepl("^Latitude\\s+42", written)))
  testthat::expect_true(any(grepl("^PNEToutputsites\\s", written)))
  testthat::expect_true(any(grepl("^InitialCommunities\\s", written)))
  testthat::expect_true(any(grepl("^InitialCommunitiesMap\\s", written)))
  testthat::expect_true(any(grepl("^PnETGenericParameters\\s", written)))
  testthat::expect_true(any(grepl("^PnETSpeciesParameters\\s", written)))
  testthat::expect_true(any(grepl("^EcoregionParameters\\s", written)))

  withr::deferred_run()
})

testthat::test_that("PnET-Succession rejects invalid SeedingAlgorithm", {
  tmp_pth <- withr::local_tempdir("test_PnETSuccession_invalid_")

  testthat::expect_error(
    PnETSuccession$new(path = tmp_pth, SeedingAlgorithm = "bogus"),
    regexp = "WardSeedDispersal"
  )

  withr::deferred_run()
})

testthat::test_that("PnET-Succession CohortBinSize must be >= Timestep", {
  tmp_pth <- withr::local_tempdir("test_PnETSuccession_binsize_")

  testthat::expect_error(PnETSuccession$new(path = tmp_pth, Timestep = 10L, CohortBinSize = 5L))

  withr::deferred_run()
})

testthat::test_that("prepPnETGenericParameters writes a valid file", {
  tmp_pth <- withr::local_tempdir("test_PnETGeneric_")

  f <- prepPnETGenericParameters(
    params = list(MaxCanopyLayers = 4L, IMAX = 5L, Wythers = TRUE, MaxPest = 0.3),
    path = tmp_pth
  )

  testthat::expect_true(file.exists(f))
  written <- readLines(f)
  testthat::expect_true(any(grepl('LandisData.*"PnETGenericParameters"', written)))
  testthat::expect_true(any(grepl("^MaxCanopyLayers\\s+4", written)))
  testthat::expect_true(any(grepl("^Wythers\\s+true$", written)))
  testthat::expect_true(any(grepl("^MaxPest\\s+0\\.3", written)))

  testthat::expect_error(
    prepPnETGenericParameters(params = list(BogusParam = 1), path = tmp_pth),
    regexp = "BogusParam"
  )

  withr::deferred_run()
})

testthat::test_that("prepPnETSpeciesParameters validates columns", {
  tmp_pth <- withr::local_tempdir("test_PnETSpecies_")

  spp <- data.frame(
    SpeciesCode = c("abiebals", "acerrubr"),
    FolN = c(1.1, 2.1),
    SLWmax = c(170, 60),
    SLWDel = c(0, 0.2),
    TOfol = c(0.25, 1),
    AmaxA = c(5.3, -46),
    AmaxB = c(21.5, 71.9),
    HalfSat = c(154, 154),
    H3 = c(143, 147),
    H4 = c(5, 5),
    PsnAgeRed = c(2, 3),
    PsnTMin = c(19, 26),
    PsnTOpt = c(36, 40),
    k = c(0.5, 0.58),
    FracFol = c(0.07, 0.02),
    FrActWd = c(0.00004, 0.00004),
    stringsAsFactors = FALSE
  )

  f <- prepPnETSpeciesParameters(spp, path = tmp_pth)
  testthat::expect_true(file.exists(f))

  ## reject unknown column
  bad <- spp
  bad$WUEConst <- 0.1
  testthat::expect_error(prepPnETSpeciesParameters(bad, path = tmp_pth), regexp = "WUEConst")

  withr::deferred_run()
})

testthat::test_that("prepPnETEcoregionParameters validates columns", {
  tmp_pth <- withr::local_tempdir("test_PnETEcoregion_")

  eco <- data.frame(
    EcoregionName = c("eco1", "eco2"),
    SoilType = c("CLAY", "LOAM"),
    RootingDepth = c(1000L, 800L),
    PrecLossFrac = c(0.0, 0.1),
    EvapDepth = c(100L, 100L),
    LeakageFrac = c(1.0, 1.0),
    PrecIntConst = c(0.1, 0.1),
    SnowSublimFrac = c(0.15, 0.15),
    ClimateFileName = c("climate.txt", "climate.txt"),
    stringsAsFactors = FALSE
  )

  f <- prepPnETEcoregionParameters(eco, path = tmp_pth)
  testthat::expect_true(file.exists(f))

  ## reject missing required column
  missing <- eco[, setdiff(colnames(eco), "RootingDepth")]
  testthat::expect_error(
    prepPnETEcoregionParameters(missing, path = tmp_pth),
    regexp = "RootingDepth"
  )

  withr::deferred_run()
})

testthat::test_that("prepPnETDisturbanceReductions defaults match user-guide example", {
  tmp_pth <- withr::local_tempdir("test_PnETDistRed_")

  f <- prepPnETDisturbanceReductions(path = tmp_pth)
  testthat::expect_true(file.exists(f))

  written <- readLines(f)
  testthat::expect_true(any(grepl(
    "^DisturbanceReductions\\s+fire\\s+wind\\s+harvest\\s+bda",
    written
  )))
  testthat::expect_true(any(grepl("^WoodReduction\\s+0\\.33", written)))
  testthat::expect_true(any(grepl("^FolReduction\\s+1", written)))
  testthat::expect_true(any(grepl("^DeadWoodReduction\\s+0\\.7", written)))

  ## reject out-of-range values
  bad <- defaultPnETDisturbanceReductions()
  bad$fire[1L] <- 1.5
  testthat::expect_error(prepPnETDisturbanceReductions(bad, path = tmp_pth))

  withr::deferred_run()
})

testthat::test_that("prepPnETClimateFile writes header and rows", {
  tmp_pth <- withr::local_tempdir("test_PnETClimate_")

  ## NOTE: rows 1980-1 and 1980-2 of the example in section 6.1.1 of the PnET-Succession
  ## v6.0 user guide (deploy/docs/ in the upstream repository)
  clim <- data.frame(
    Year = 1980L,
    Month = 1:2,
    TMax = c(1.57, -0.37),
    TMin = c(-7.21, -9.99),
    PAR = c(496.07, 697.67),
    Prec = c(53.32, 47.78),
    CO2 = 338
  )

  f <- prepPnETClimateFile(clim, path = tmp_pth)
  testthat::expect_true(file.exists(f))
  written <- readLines(f)
  testthat::expect_match(written[1L], "^Year Month TMax TMin PAR Prec CO2$")
  testthat::expect_length(written, 3L) ## header + 2 obs
  testthat::expect_identical(written[3L], "1980 2 -0.37 -9.99 697.67 47.78 338")

  ## with optional O3
  clim$O3 <- c(0, 1.2)
  f2 <- prepPnETClimateFile(clim, path = tmp_pth, filename = "climate_o3.txt")
  testthat::expect_match(readLines(f2)[1L], "O3$")

  withr::deferred_run()
})

testthat::test_that("prepPNEToutputsites supports map and rowcol coords", {
  tmp_pth <- withr::local_tempdir("test_PNEToutputsites_")

  rc <- data.frame(Site = "Site1", Row = 9L, Column = 9L, stringsAsFactors = FALSE)
  f1 <- prepPNEToutputsites(rc, path = tmp_pth, coords = "rowcol", filename = "rc.txt")
  testthat::expect_true(any(grepl("^PNEToutputsites\\s+Row\\s+Column", readLines(f1))))

  mc <- data.frame(
    Site = "Site1",
    MapCoordinatesX = 650661.773,
    MapCoordinatesY = 533426.497,
    MapCoordinatesMaxX = 663025.658594,
    MapCoordinatesMaxY = 544946.023893,
    stringsAsFactors = FALSE
  )
  f2 <- prepPNEToutputsites(mc, path = tmp_pth, coords = "map", filename = "mc.txt")
  testthat::expect_true(any(grepl("^PNEToutputsites\\s+MapCoordinatesX", readLines(f2))))

  ## missing required column for the chosen form
  testthat::expect_error(
    prepPNEToutputsites(rc, path = tmp_pth, coords = "map"),
    regexp = "MapCoordinates"
  )

  withr::deferred_run()
})

testthat::test_that("PnET-Succession writes and registers its optional inputs", {
  tmp_pth <- withr::local_tempdir("test_PnETSuccession_optional_")
  stub <- function(name) {
    f <- file.path(tmp_pth, name)
    writeLines("", f)
    f
  }
  ## $write() checks the parameter files together; with a ClimateConfigFile, Latitude must be a
  ## single value, so it is set here rather than per ecoregion
  file.copy(pnet_fixture("PnETSpeciesParameters.txt"), file.path(tmp_pth, "spp.txt"))
  eco <- read_pnet_parameters(pnet_fixture("EcoregionParameters.txt"))$table
  prepPnETEcoregionParameters(eco, path = tmp_pth, filename = "eco.txt")

  ext_pnet <- PnETSuccession$new(
    path = tmp_pth,
    Timestep = 10L,
    StartYear = 2000L,
    Latitude = 42,
    InitialCommunities = stub("ic.csv"),
    InitialCommunitiesMap = stub("ic.tif"),
    LitterMap = stub("litter.tif"),
    WoodyDebrisMap = stub("woody.tif"),
    PnETSpeciesParameters = file.path(tmp_pth, "spp.txt"),
    EcoregionParameters = file.path(tmp_pth, "eco.txt"),
    DisturbanceReductions = stub("dist.txt"),
    ClimateConfigFile = stub("climate.txt"),
    SaxtonAndRawlsParameters = stub("saxton.txt"),
    CohortBinSize = 20
  )
  testthat::expect_identical(ext_pnet$CohortBinSize, 20L)
  ext_pnet$write()

  written <- readLines(file.path(tmp_pth, ext_pnet$files[1]))
  testthat::expect_true(all(
    c(
      "LitterMap    litter.tif",
      "WoodyDebrisMap    woody.tif",
      "DisturbanceReductions    dist.txt",
      "ClimateConfigFile    climate.txt",
      "SaxtonAndRawlsParameters    saxton.txt",
      "CohortBinSize    20"
    ) %in%
      written
  ))
  ## no generic parameters or output sites given, none written
  testthat::expect_false(any(grepl("^(PnETGenericParameters|PNEToutputsites)", written)))
  testthat::expect_setequal(
    ext_pnet$files,
    c(
      "pnet-succession.txt",
      "ic.csv",
      "ic.tif",
      "litter.tif",
      "woody.tif",
      "spp.txt",
      "eco.txt",
      "dist.txt",
      "climate.txt",
      "saxton.txt"
    )
  )

  ## each optional path can be unset again
  ext_pnet$LitterMap <- NULL
  ext_pnet$WoodyDebrisMap <- NULL
  ext_pnet$SaxtonAndRawlsParameters <- NULL
  ext_pnet$CohortBinSize <- NULL
  testthat::expect_null(ext_pnet$LitterMap)
  testthat::expect_null(ext_pnet$WoodyDebrisMap)
  testthat::expect_null(ext_pnet$SaxtonAndRawlsParameters)
  testthat::expect_null(ext_pnet$CohortBinSize)
})

testthat::test_that("prepPnETGenericParameters takes a two-column table as well as a list", {
  tmp_pth <- withr::local_tempdir("test_PnETGeneric_df_")

  f <- prepPnETGenericParameters(
    params = data.frame(parameter = c("MaxCanopyLayers", "MaxPest"), value = c(4, 0.3)),
    path = tmp_pth,
    filename = "generic.txt"
  )

  testthat::expect_equal(f, file.path(tmp_pth, "generic.txt"))
  written <- readLines(f)
  testthat::expect_true(all(c("MaxCanopyLayers  4", "MaxPest  0.3") %in% written))
  testthat::expect_error(
    prepPnETGenericParameters(params = data.frame(a = "IMAX", b = 5, c = 1), path = tmp_pth),
    "ncol(params) == 2L",
    fixed = TRUE
  )
})

testthat::test_that("prepPnETEcoregionParameters names a column it does not know", {
  tmp_pth <- withr::local_tempdir("test_PnETEcoregion_unknown_")
  eco <- data.frame(
    EcoregionName = "eco1",
    SoilType = "CLAY",
    RootingDepth = 1000L,
    PrecLossFrac = 0,
    EvapDepth = 100L,
    LeakageFrac = 1,
    PrecIntConst = 0.1,
    SnowSublimFrac = 0.15,
    SoilDepth = 2
  )

  testthat::expect_error(
    prepPnETEcoregionParameters(eco, path = tmp_pth),
    "unknown EcoregionParameters columns: SoilDepth"
  )
})

testthat::test_that("prepPnETGenericParameters writes booleans as true/false", {
  tmp_pth <- withr::local_tempdir("test_PnETGeneric_bool_")

  written <- readLines(prepPnETGenericParameters(list(Wythers = TRUE), path = tmp_pth))
  testthat::expect_match(written, "^Wythers\\s+true$", all = FALSE)
})

testthat::test_that("prepPnETGenericParameters writes keys in upstream casing", {
  tmp_pth <- withr::local_tempdir("test_PnETGeneric_case_")

  written <- readLines(prepPnETGenericParameters(list(dtemp = FALSE), path = tmp_pth))
  testthat::expect_match(written, "^DTemp\\s+false$", all = FALSE)
})

testthat::test_that("prepPnETGenericParameters accepts any species key and generic-only key", {
  tmp_pth <- withr::local_tempdir("test_PnETGeneric_keys_")
  params <- list(DNSC = 0.05, FracBelowG = 0.33, CO2AMaxBEff = 1, MaxCanopyLayers = 2L)

  f <- prepPnETGenericParameters(params, path = tmp_pth)
  testthat::expect_identical(read_pnet_parameters(f)$table$name, names(params))
})

testthat::test_that("prepPnETGenericParameters validates Parallel", {
  tmp_pth <- withr::local_tempdir("test_PnETGeneric_parallel_")

  testthat::expect_error(prepPnETGenericParameters(list(Parallel = 0), path = tmp_pth), "Parallel")
  for (v in list("true", "false", 4L)) {
    written <- readLines(prepPnETGenericParameters(list(Parallel = v), path = tmp_pth))
    testthat::expect_match(written, paste0("^Parallel\\s+", v, "$"), all = FALSE)
  }
})

testthat::test_that("PnET species and ecoregion writers round-trip the upstream v8 example", {
  tmp_pth <- withr::local_tempdir("test_PnET_roundtrip_")

  spp <- read_pnet_parameters(pnet_fixture("PnETSpeciesParameters.txt"))$table
  eco <- read_pnet_parameters(pnet_fixture("EcoregionParameters.txt"))$table

  spp2 <- read_pnet_parameters(prepPnETSpeciesParameters(spp, path = tmp_pth))$table
  eco2 <- read_pnet_parameters(prepPnETEcoregionParameters(eco, path = tmp_pth))$table

  ## the upstream file writes `k`; the writer uses the parser's own casing, `K`
  names(spp)[-1] <- .pnetKeyMatch(names(spp)[-1], .pnetSpeciesKeys)
  testthat::expect_equal(spp2, spp)
  testthat::expect_equal(eco2, eco)
  testthat::expect_identical(spp2$FrActWd[spp2$SpeciesCode == "thujocci"], 0.00006)
})

testthat::test_that("prepPnETSpeciesParameters writes small values in full", {
  tmp_pth <- withr::local_tempdir("test_PnETSpecies_small_")
  spp <- data.frame(SpeciesCode = "abiebals", FolN = 1.1, FrActWd = 0.000025)

  written <- readLines(prepPnETSpeciesParameters(spp, path = tmp_pth))
  testthat::expect_match(written, " 0.000025", fixed = TRUE, all = FALSE)
  testthat::expect_no_match(written, "e-", fixed = TRUE)
})

testthat::test_that("prepPnETSpeciesParameters errors on NA naming the cell", {
  tmp_pth <- withr::local_tempdir("test_PnETSpecies_na_")
  spp <- data.frame(SpeciesCode = c("abiebals", "acerrubr"), FolN = c(1.1, NA))

  testthat::expect_error(
    prepPnETSpeciesParameters(spp, path = tmp_pth),
    "FolN.*acerrubr|acerrubr.*FolN"
  )
})

testthat::test_that("prepPnETSpeciesParameters errors on whitespace in a value", {
  tmp_pth <- withr::local_tempdir("test_PnETSpecies_ws_")
  spp <- data.frame(SpeciesCode = "abiebals", FolN = 1.1, Lifeform = "tall tree")

  testthat::expect_error(prepPnETSpeciesParameters(spp, path = tmp_pth), "whitespace")
})

testthat::test_that("prepPnETSpeciesParameters accepts KWdLit and FolLignin; no longer requires H3", {
  tmp_pth <- withr::local_tempdir("test_PnETSpecies_cols_")
  spp <- data.frame(SpeciesCode = "abiebals", FolN = 1.1, KWdLit = 0.023, FolLignin = 0.2)

  testthat::expect_no_error(prepPnETSpeciesParameters(spp, path = tmp_pth))
})

testthat::test_that("prepPnETEcoregionParameters requires only SoilType, RootingDepth, PrecLossFrac", {
  tmp_pth <- withr::local_tempdir("test_PnETEcoregion_req_")
  eco <- data.frame(
    EcoregionName = "eco1",
    SoilType = "CLAY",
    RootingDepth = 1000,
    PrecLossFrac = 0
  )

  testthat::expect_no_error(prepPnETEcoregionParameters(eco, path = tmp_pth))
  testthat::expect_error(prepPnETEcoregionParameters(eco[, -4], path = tmp_pth), "PrecLossFrac")
})

testthat::test_that("prepPnETEcoregionParameters enforces upstream ranges", {
  tmp_pth <- withr::local_tempdir("test_PnETEcoregion_range_")
  eco <- data.frame(
    EcoregionName = "eco1",
    SoilType = "CLAY",
    RootingDepth = 1000,
    PrecLossFrac = 0
  )

  bad <- list(
    RootingDepth = 1001,
    PrecLossFrac = 1.2,
    Latitude = -5,
    PrecIntConst = 1.5,
    SnowSublimFrac = -0.1,
    LeakageFrac = 2,
    PrecipEvents = 0
  )
  for (k in names(bad)) {
    x <- eco
    x[[k]] <- bad[[k]]
    testthat::expect_error(prepPnETEcoregionParameters(x, path = tmp_pth), k)
  }
})

testthat::test_that("PnETSuccession Latitude rejects southern values", {
  tmp_pth <- withr::local_tempdir("test_PnETSuccession_lat_")

  testthat::expect_error(PnETSuccession$new(path = tmp_pth, Latitude = -10))
})

testthat::test_that("PnETSuccession$write() runs the cross-file check", {
  tmp_pth <- withr::local_tempdir("test_PnETSuccession_check_")
  stub <- function(name) {
    f <- file.path(tmp_pth, name)
    writeLines("", f)
    f
  }
  spp <- read_pnet_parameters(pnet_fixture("PnETSpeciesParameters.txt"))$table
  spp$FracBelowG <- 0.3
  fs <- prepPnETSpeciesParameters(spp, path = tmp_pth)
  fg <- file.path(tmp_pth, "GenericPnETParameters.txt")
  fe <- file.path(tmp_pth, "EcoregionParameters.txt")
  file.copy(pnet_fixture("GenericPnETParameters.txt"), fg)
  file.copy(pnet_fixture("EcoregionParameters.txt"), fe)
  stub("climate.txt")

  ext_pnet <- PnETSuccession$new(
    path = tmp_pth,
    StartYear = 2000L,
    Latitude = 42,
    InitialCommunities = stub("ic.csv"),
    InitialCommunitiesMap = stub("ic.tif"),
    PnETGenericParameters = fg,
    PnETSpeciesParameters = fs,
    EcoregionParameters = fe
  )
  testthat::expect_error(ext_pnet$write(), "FracBelowG")
})

pnet_climate_rows <- function() {
  data.frame(
    Year = 1980L,
    Month = 1:2,
    TMax = c(1.57, -0.37),
    TMin = c(-7.21, -9.99),
    PAR = c(496.07, 697.67),
    Prec = c(53.32, 47.78),
    CO2 = 338
  )
}

testthat::test_that("prepPnETClimateFile accepts lower-case column names", {
  tmp_pth <- withr::local_tempdir("test_PnETClimate_case_")
  clim <- pnet_climate_rows()
  names(clim) <- tolower(names(clim))

  written <- readLines(prepPnETClimateFile(clim, path = tmp_pth))
  testthat::expect_identical(written[1L], "Year Month TMax TMin PAR Prec CO2")
})

testthat::test_that("prepPnETClimateFile drops extra columns with a message", {
  tmp_pth <- withr::local_tempdir("test_PnETClimate_extra_")
  clim <- pnet_climate_rows()
  clim$station <- "a"

  testthat::expect_message(f <- prepPnETClimateFile(clim, path = tmp_pth), "station")
  testthat::expect_identical(readLines(f)[1L], "Year Month TMax TMin PAR Prec CO2")
})

testthat::test_that("prepPnETClimateFile rejects TMin > TMax", {
  tmp_pth <- withr::local_tempdir("test_PnETClimate_tmin_")
  clim <- pnet_climate_rows()
  clim$TMin[2] <- 5

  testthat::expect_error(prepPnETClimateFile(clim, path = tmp_pth), "TMin")
})

testthat::test_that("prepPnETClimateFile accepts a year range", {
  tmp_pth <- withr::local_tempdir("test_PnETClimate_range_")
  clim <- pnet_climate_rows()
  clim$Year <- "1700-1979"

  written <- readLines(prepPnETClimateFile(clim, path = tmp_pth))
  testthat::expect_match(written[2L], "^1700-1979 1 ")

  clim$Year <- "1700 to 1979"
  testthat::expect_error(prepPnETClimateFile(clim, path = tmp_pth), "Year")
})

testthat::test_that("prepPnETDisturbanceReductions rejects an unknown disturbance column", {
  tmp_pth <- withr::local_tempdir("test_PnETDistRed_cols_")
  bad <- defaultPnETDisturbanceReductions()
  bad$insects <- 0

  testthat::expect_error(
    prepPnETDisturbanceReductions(bad, path = tmp_pth),
    "fire, wind, bda, harvest",
    fixed = TRUE
  )
})

testthat::test_that("prepPnETDisturbanceReductions accepts a subset of pools", {
  tmp_pth <- withr::local_tempdir("test_PnETDistRed_pools_")
  df <- defaultPnETDisturbanceReductions()
  df <- df[df$Pool %in% c("FolReduction", "WoodReduction"), ]

  written <- readLines(prepPnETDisturbanceReductions(df, path = tmp_pth))
  testthat::expect_identical(
    grep("Reduction\\s", written, value = TRUE),
    c("WoodReduction  0.33  0  0.7  0", "FolReduction  1  0  0  0")
  )
})

testthat::test_that("defaultPnETSaxtonRawls matches upstream", {
  ## NOTE: reference values from upstream deploy/Defaults/SaxtonAndRawlsParameters.txt
  ## <https://github.com/LANDIS-II-Foundation/Extension-PnET-Succession/blob/a1b02ac0f28bd1843584fa7f16512e76b26295f8/deploy/Defaults/SaxtonAndRawlsParameters.txt>
  sr <- defaultPnETSaxtonRawls()

  testthat::expect_identical(
    names(sr),
    c("SoilCode", "Sand", "Clay", "PctOM", "DensFactor", "Gravel")
  )
  testthat::expect_identical(
    sr$SoilCode,
    c(
      "SAND",
      "LOSA",
      "SALO",
      "LOAM",
      "SILO",
      "SILT",
      "SNCL",
      "CLLO",
      "SLCL",
      "SACL",
      "SICL",
      "CLAY",
      "BEDR"
    )
  )
  testthat::expect_identical(
    unlist(sr[sr$SoilCode == "SILO", -1], use.names = FALSE),
    c(0.15, 0.18, 3.05, 1, 0)
  )
  testthat::expect_identical(
    unlist(sr[sr$SoilCode == "BEDR", -1], use.names = FALSE),
    c(0.1, 0.1, 1, 1, 1)
  )
})

testthat::test_that("prepPnETSaxtonRawlsParameters round-trips", {
  tmp_pth <- withr::local_tempdir("test_PnETSaxtonRawls_")

  f <- prepPnETSaxtonRawlsParameters(path = tmp_pth)
  testthat::expect_identical(basename(f), "SaxtonAndRawlsParameters.txt")
  testthat::expect_match(
    readLines(f),
    "^SaxtonAndRawlsParameters\\s+Sand\\s+Clay\\s+PctOM\\s+DensFactor\\s+Gravel$",
    all = FALSE
  )
  x <- read_pnet_parameters(f)
  testthat::expect_identical(x$type, "SaxtonAndRawlsParameters")
  testthat::expect_equal(x$table, defaultPnETSaxtonRawls())
})

testthat::test_that("prepPnETSaxtonRawlsParameters rejects Sand + Clay > 1", {
  tmp_pth <- withr::local_tempdir("test_PnETSaxtonRawls_bad_")
  sr <- defaultPnETSaxtonRawls()
  sr$Clay[1] <- 0.5

  testthat::expect_error(prepPnETSaxtonRawlsParameters(sr, path = tmp_pth), "SAND")
})

testthat::test_that("prepPnETSaxtonRawlsParameters rejects duplicate soil codes", {
  tmp_pth <- withr::local_tempdir("test_PnETSaxtonRawls_dup_")
  sr <- defaultPnETSaxtonRawls()
  sr$SoilCode[2] <- "SAND"

  testthat::expect_error(prepPnETSaxtonRawlsParameters(sr, path = tmp_pth), "SAND")
})

testthat::test_that("PnET writers keep full precision whatever getOption('digits')", {
  tmp_pth <- withr::local_tempdir("test_PnET_digits_")
  withr::local_options(digits = 3)
  spp <- data.frame(SpeciesCode = "abiebals", FolN = 1.2345, AmaxA = -46.0123)

  written <- readLines(prepPnETSpeciesParameters(spp, path = tmp_pth))
  testthat::expect_match(written, "abiebals  1.2345  -46.0123", fixed = TRUE, all = FALSE)
  fg <- prepPnETGenericParameters(list(MaintResp = 0.0012345), path = tmp_pth)
  testthat::expect_match(readLines(fg), "MaintResp  0.0012345", fixed = TRUE, all = FALSE)
})

testthat::test_that("PnET writers treat an empty string as a missing value", {
  tmp_pth <- withr::local_tempdir("test_PnET_empty_")
  spp <- data.frame(
    SpeciesCode = c("abiebals", "acerrubr"),
    FolN = 1.1,
    Lifeform = c("conifer", "")
  )

  testthat::expect_error(
    prepPnETSpeciesParameters(spp, path = tmp_pth),
    "Lifeform.*acerrubr|acerrubr.*Lifeform"
  )
  testthat::expect_error(
    prepPnETGenericParameters(list(ClimateFileName = ""), path = tmp_pth),
    "ClimateFileName"
  )
})

testthat::test_that("prepPnETGenericParameters refuses SpinupLayersRescale, a value not a key", {
  tmp_pth <- withr::local_tempdir("test_PnET_spinup_")

  testthat::expect_error(
    prepPnETGenericParameters(list(SpinupLayersRescale = 1), path = tmp_pth),
    "SpinupLayersRescale"
  )
  f <- prepPnETGenericParameters(
    list(InitialCommunitiesSpinup = "SpinupLayersRescale"),
    path = tmp_pth
  )
  testthat::expect_match(
    readLines(f),
    "InitialCommunitiesSpinup  SpinupLayersRescale",
    fixed = TRUE,
    all = FALSE
  )
})

testthat::test_that("prepPNEToutputsites errors on whitespace or NA", {
  tmp_pth <- withr::local_tempdir("test_PNEToutputsites_bad_")

  testthat::expect_error(
    prepPNEToutputsites(data.frame(Site = "cell 1", Row = 1L, Column = 1L), path = tmp_pth),
    "whitespace"
  )
  testthat::expect_error(
    prepPNEToutputsites(data.frame(Site = "cell1", Row = NA_integer_, Column = 1L), path = tmp_pth),
    "Row.*cell1|cell1.*Row"
  )
})

testthat::test_that("PnETSuccession$write() refuses a file path containing whitespace", {
  tmp_pth <- withr::local_tempdir("test_PnETSuccession_ws_")
  stub <- function(name) {
    f <- file.path(tmp_pth, name)
    writeLines("", f)
    f
  }
  ext_pnet <- PnETSuccession$new(
    path = tmp_pth,
    StartYear = 2000L,
    Latitude = 42,
    InitialCommunities = stub("initial communities.csv"),
    InitialCommunitiesMap = stub("ic.tif"),
    PnETSpeciesParameters = stub("spp.txt"),
    EcoregionParameters = stub("eco.txt")
  )

  testthat::expect_error(
    ext_pnet$write(),
    "InitialCommunities.*whitespace|whitespace.*InitialCommunities"
  )
})

testthat::test_that("prepPnETSpeciesParameters rejects repeated and missing id columns", {
  tmp_pth <- withr::local_tempdir("test_PnETSpecies_cols_")

  testthat::expect_error(
    prepPnETSpeciesParameters(data.frame(SpeciesCode = "a", FolN = 1, foln = 2), path = tmp_pth),
    "provided twice: FolN"
  )
  testthat::expect_error(
    prepPnETSpeciesParameters(data.frame(FolN = 1), path = tmp_pth),
    "missing required PnETSpeciesParameters columns: SpeciesCode"
  )
})

testthat::test_that("prepPnETSpeciesParameters writes a logical column as true/false", {
  tmp_pth <- withr::local_tempdir("test_PnETSpecies_logical_")
  spp <- data.frame(SpeciesCode = c("abiebals", "acerrubr"), PreventEstablishment = c(TRUE, FALSE))

  written <- readLines(prepPnETSpeciesParameters(spp, path = tmp_pth))
  testthat::expect_match(written, "abiebals  true", fixed = TRUE, all = FALSE)
  testthat::expect_match(written, "acerrubr  false", fixed = TRUE, all = FALSE)
})

testthat::test_that("prepPnETGenericParameters rejects values the parser cannot read", {
  tmp_pth <- withr::local_tempdir("test_PnETGeneric_bad_")
  gen <- function(...) prepPnETGenericParameters(list(...), path = tmp_pth)

  testthat::expect_error(gen(MaintResp = NA), "MaintResp must be a single non-missing value")
  testthat::expect_error(gen(Wythers = 1), "Wythers must be TRUE or FALSE")
  testthat::expect_error(gen(MaintResp = TRUE), "MaintResp is not a true/false parameter")
  testthat::expect_error(gen(ClimateFileName = "my climate.txt"), "contains whitespace")
  testthat::expect_error(gen(MaintResp = 1, maintresp = 2), "provided twice: MaintResp")
})

testthat::test_that("prepPnETDisturbanceReductions rejects repeated columns and unknown pools", {
  tmp_pth <- withr::local_tempdir("test_PnETDistRed_bad_")
  dr <- defaultPnETDisturbanceReductions()

  dup <- dr
  dup$Fire <- dup$fire
  testthat::expect_error(prepPnETDisturbanceReductions(dup, path = tmp_pth), "provided twice")

  bad <- dr
  bad$Pool[1L] <- "LeafReduction"
  testthat::expect_error(prepPnETDisturbanceReductions(bad, path = tmp_pth), "Pool values")
})

testthat::test_that("prepPnETClimateFile rejects repeated, missing and out-of-range columns", {
  tmp_pth <- withr::local_tempdir("test_PnETClimate_bad_")
  clim <- pnet_climate_rows()

  dup <- clim
  dup$tmax <- dup$TMax
  testthat::expect_error(prepPnETClimateFile(dup, path = tmp_pth), "provided twice: TMax")
  testthat::expect_error(
    prepPnETClimateFile(clim[names(clim) != "CO2"], path = tmp_pth),
    "missing climate columns: CO2"
  )
  hot <- clim
  hot$TMax[1L] <- 90
  testthat::expect_error(prepPnETClimateFile(hot, path = tmp_pth), "TMax must lie from -80 to 80")
})

testthat::test_that("prepPnETSaxtonRawlsParameters rejects missing columns and bad fractions", {
  tmp_pth <- withr::local_tempdir("test_PnETSaxton_bad_")
  sr <- defaultPnETSaxtonRawls()

  testthat::expect_error(
    prepPnETSaxtonRawlsParameters(sr[names(sr) != "Gravel"], path = tmp_pth),
    "missing SaxtonAndRawlsParameters columns: Gravel"
  )
  sr$Gravel[1L] <- 1.5
  testthat::expect_error(
    prepPnETSaxtonRawlsParameters(sr, path = tmp_pth),
    "Gravel must lie from 0 to 1; not so for SAND"
  )
})

testthat::test_that("PnETSuccession$write() names a file it needs that does not exist", {
  tmp_pth <- withr::local_tempdir("test_PnETSuccession_absent_")
  stub <- function(name) {
    f <- file.path(tmp_pth, name)
    writeLines("", f)
    f
  }
  ext_pnet <- PnETSuccession$new(
    path = tmp_pth,
    StartYear = 2000L,
    Latitude = 42,
    InitialCommunities = stub("ic.csv"),
    InitialCommunitiesMap = stub("ic.tif"),
    PnETSpeciesParameters = stub("spp.txt"),
    EcoregionParameters = file.path(tmp_pth, "EcoregionParameters.txt")
  )

  testthat::expect_error(ext_pnet$write(), "not found: EcoregionParameters")
  testthat::expect_false(file.exists(file.path(tmp_pth, ext_pnet$files[1])))
})

## Library-Initial-Community 5dc6dd2 DatasetParser.cs:80-85: the v8 initial-communities library,
## which PnET Succession reads, refuses a file whose extension is not ".csv" (case-sensitive).
testthat::test_that("PnETSuccession refuses an initial communities file that is not .csv", {
  tmp <- withr::local_tempdir()
  ext <- PnETSuccession$new(path = tmp)
  testthat::expect_error(ext$InitialCommunities <- "initial-communities.txt", "must end in .csv")
  testthat::expect_error(ext$InitialCommunities <- "initial-communities.CSV", "must end in .csv")
  ext$InitialCommunities <- file.path(tmp, "initial-communities.csv")
  testthat::expect_identical(ext$InitialCommunities, "initial-communities.csv")
})

testthat::test_that("PnETSuccession StartYear must be a whole year from 1 to 9999", {
  tmp <- withr::local_tempdir("test_PnETSuccession_startyear_")

  for (y in list(0, 10000, 2000.5, "2000.5", "abc", c(2000, 2001))) {
    testthat::expect_error(
      PnETSuccession$new(path = tmp, StartYear = y),
      "StartYear must be a whole number from 1 to 9999"
    )
  }
  testthat::expect_error(
    PnETSuccession$new(path = tmp, StartYear = "abc"),
    "StartYear must be a whole number from 1 to 9999; got 'abc'",
    fixed = TRUE
  )
  testthat::expect_identical(PnETSuccession$new(path = tmp, StartYear = 2000)$StartYear, 2000L)
  testthat::expect_identical(PnETSuccession$new(path = tmp, StartYear = "2000")$StartYear, 2000L)
})

testthat::test_that("PnETSuccession$write() registers the climate files and needs them", {
  tmp <- withr::local_tempdir("test_PnETSuccession_climate_files_")
  stub <- function(name) {
    f <- file.path(tmp, name)
    writeLines("", f)
    f
  }
  file.copy(pnet_fixture(c("PnETSpeciesParameters.txt", "GenericPnETParameters.txt")), tmp)
  eco <- read_pnet_parameters(pnet_fixture("EcoregionParameters.txt"))$table
  eco$ClimateFileName <- c("clim1.txt", "clim2.txt")
  fe <- prepPnETEcoregionParameters(eco, path = tmp)
  new_ext <- function() {
    PnETSuccession$new(
      path = tmp,
      StartYear = 2000L,
      Latitude = 42,
      InitialCommunities = stub("ic.csv"),
      InitialCommunitiesMap = stub("ic.tif"),
      PnETGenericParameters = file.path(tmp, "GenericPnETParameters.txt"),
      PnETSpeciesParameters = file.path(tmp, "PnETSpeciesParameters.txt"),
      EcoregionParameters = fe
    )
  }

  ## a per-ecoregion file may be an inactive ecoregion's, which PnET-Succession never reads: the
  ## validator, which knows the active ecoregions, checks those
  stub("clim1.txt")
  files <- new_ext()$write()$files
  testthat::expect_contains(files, "clim1.txt")
  testthat::expect_false("clim2.txt" %in% files)
  stub("clim2.txt")
  testthat::expect_contains(new_ext()$write()$files, c("clim1.txt", "clim2.txt"))

  ## one file for every ecoregion must exist
  eco$ClimateFileName <- "clim3.txt"
  prepPnETEcoregionParameters(eco[1, ], path = tmp)
  testthat::expect_error(new_ext()$write(), "climate files not found: clim3.txt", fixed = TRUE)
})

testthat::test_that("prepPnETClimateFile refuses negative ozone and reversed year ranges", {
  tmp <- withr::local_tempdir("test_PnETClimate_o3_years_")
  clim <- pnet_climate_rows()
  clim$O3 <- c(0, -1)
  testthat::expect_error(prepPnETClimateFile(clim, path = tmp), "O3 must be 0 or more")

  clim <- pnet_climate_rows()
  clim$Year <- c("1700-1979", "1979-1700")
  testthat::expect_error(
    prepPnETClimateFile(clim, path = tmp),
    "Year ranges must run from the earlier year to the later: 1979-1700"
  )
})

testthat::test_that("prepPNEToutputsites refuses sites PnET-Succession cannot place", {
  tmp <- withr::local_tempdir("test_PNEToutputsites_checks_")
  site <- function(...) prepPNEToutputsites(data.frame(...), path = tmp)

  testthat::expect_error(
    site(Site = c("a", "b"), Row = c(0, 1.5), Column = 1:2),
    "Row must be a whole number of 1 or more: a (0), b (1.5)",
    fixed = TRUE
  )
  testthat::expect_error(
    site(Site = c("a", "A"), Row = 1:2, Column = 1),
    "site names listed twice, ignoring case: A",
    fixed = TRUE
  )
  testthat::expect_error(
    site(Site = c("a", "b"), Row = 2, Column = 3),
    "sites on one cell, which PnET-Succession refuses: a, b (row 2, column 3)",
    fixed = TRUE
  )
  testthat::expect_error(
    prepPNEToutputsites(
      data.frame(
        Site = "a",
        MapCoordinatesX = 500,
        MapCoordinatesY = 10,
        MapCoordinatesMaxX = 500,
        MapCoordinatesMaxY = 600
      ),
      path = tmp,
      coords = "map"
    ),
    "MapCoordinatesX must be below MapCoordinatesMaxX: a (500, MaxX 500)",
    fixed = TRUE
  )
})

testthat::test_that("prepPNEToutputsites accepts a data.table", {
  tmp_pth <- withr::local_tempdir("test_PNEToutputsites_dt_")
  rc <- data.frame(Site = c("Site1", "Site2"), Row = c(9L, 3L), Column = c(9L, 4L))
  f_df <- prepPNEToutputsites(rc, path = tmp_pth, filename = "df.txt")
  f_dt <- prepPNEToutputsites(data.table::as.data.table(rc), path = tmp_pth, filename = "dt.txt")
  testthat::expect_identical(readLines(f_dt), readLines(f_df))
})
