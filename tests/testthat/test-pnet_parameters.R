## NOTE: reference values from the LANDIS-II PnET-Succession v8 example input, copied
## verbatim into fixtures/pnet-v8-example/ (see the README there):
## deploy/examples/biomass-Pnet-succession-example-v8/
## <https://github.com/LANDIS-II-Foundation/Extension-PnET-Succession/tree/master/deploy/examples/biomass-Pnet-succession-example-v8>

testthat::test_that("read_pnet_parameters reads the upstream v8 species file", {
  x <- read_pnet_parameters(pnet_fixture("PnETSpeciesParameters.txt"))

  testthat::expect_identical(x$type, "PnETSpeciesParameters")
  testthat::expect_identical(names(x$table)[1], "SpeciesCode")
  testthat::expect_identical(nrow(x$table), 16L)
  testthat::expect_contains(names(x$table), "KWdLit")
  testthat::expect_identical(x$table$FolN[x$table$SpeciesCode == "abiebals"], 1.1)
  testthat::expect_identical(x$table$FrActWd[x$table$SpeciesCode == "thujocci"], 0.00006)
})

testthat::test_that("read_pnet_parameters reads the generic file", {
  x <- read_pnet_parameters(pnet_fixture("GenericPnETParameters.txt"))

  testthat::expect_identical(x$type, "PnETGenericParameters")
  testthat::expect_identical(names(x$table), c("name", "value"))
  testthat::expect_identical(x$table$value[x$table$name == "MaintResp"], "0.005")
  testthat::expect_contains(x$table$name, "CO2AmaxBeff")
})

testthat::test_that("read_pnet_parameters reads the ecoregion file", {
  x <- read_pnet_parameters(pnet_fixture("EcoregionParameters.txt"))

  testthat::expect_identical(x$type, "EcoregionParameters")
  testthat::expect_identical(names(x$table)[1], "EcoregionName")
  testthat::expect_identical(x$table$SoilType, c("CLAY", "SAND"))
  testthat::expect_identical(x$table$RootingDepth, c(1000, 800))
})

testthat::test_that("read_pnet_parameters reads the main file", {
  x <- read_pnet_parameters(pnet_fixture("PnET-succession.txt"))

  testthat::expect_identical(x$type, "PnET-Succession")
  testthat::expect_identical(x$table$value[x$table$name == "Latitude"], "42")
  testthat::expect_identical(
    x$table$value[x$table$name == "InitialCommunities"],
    "./initial-communities.csv"
  )
})

testthat::test_that(".pnetKeyMatch is case-insensitive", {
  testthat::expect_identical(
    .pnetKeyMatch(c("co2amaxbeff", "frActWD", "bogus"), .pnetSpeciesKeys),
    c("CO2AMaxBEff", "FrActWd", NA)
  )
})

testthat::test_that("check_pnet_parameters flags a key in both species and generic", {
  tmp <- withr::local_tempdir("test_check_pnet_dup_")
  spp <- read_pnet_parameters(pnet_fixture("PnETSpeciesParameters.txt"))$table
  spp$MaintResp <- 0.002
  fs <- prepPnETSpeciesParameters(spp, path = tmp, filename = "spp.txt")
  fg <- prepPnETGenericParameters(list(MaintResp = 0.002), path = tmp, filename = "gen.txt")

  err <- testthat::expect_error(check_pnet_parameters(species = fs, generic = fg))
  testthat::expect_match(conditionMessage(err), "MaintResp")
  testthat::expect_match(conditionMessage(err), "spp.txt", fixed = TRUE)
  testthat::expect_match(conditionMessage(err), "gen.txt", fixed = TRUE)
})

testthat::test_that("check_pnet_parameters is case-insensitive", {
  tmp <- withr::local_tempdir("test_check_pnet_case_")
  spp <- read_pnet_parameters(pnet_fixture("PnETSpeciesParameters.txt"))$table
  spp$MaintResp <- 0.002
  fs <- prepPnETSpeciesParameters(spp, path = tmp, filename = "spp.txt")
  fg <- file.path(tmp, "gen.txt")
  writeLines(
    c("LandisData  PnETGenericParameters", "PnETGenericParameters  Value", "maintresp  0.002"),
    fg
  )

  testthat::expect_error(check_pnet_parameters(species = fs, generic = fg), "MaintResp|maintresp")
})

testthat::test_that("check_pnet_parameters requires the no-default keys across files", {
  tmp <- withr::local_tempdir("test_check_pnet_required_")
  spp <- read_pnet_parameters(pnet_fixture("PnETSpeciesParameters.txt"))$table
  fs <- prepPnETSpeciesParameters(spp[names(spp) != "k"], path = tmp, filename = "spp.txt")
  fg <- prepPnETGenericParameters(list(K = 0.5), path = tmp, filename = "gen.txt")
  fg0 <- prepPnETGenericParameters(list(MaintResp = 0.002), path = tmp, filename = "gen0.txt")

  testthat::expect_identical(check_pnet_parameters(species = fs, generic = fg), TRUE)
  testthat::expect_error(check_pnet_parameters(species = fs, generic = fg0), "\\bK\\b")
})

testthat::test_that("check_pnet_parameters requires Latitude exactly once", {
  tmp <- withr::local_tempdir("test_check_pnet_latitude_")
  main <- pnet_fixture("PnET-succession.txt")
  eco <- read_pnet_parameters(pnet_fixture("EcoregionParameters.txt"))$table
  eco$Latitude <- 42
  fe <- prepPnETEcoregionParameters(eco, path = tmp, filename = "eco.txt")
  main0 <- file.path(tmp, "main0.txt")
  writeLines(grep("^Latitude", readLines(main, warn = FALSE), value = TRUE, invert = TRUE), main0)

  testthat::expect_error(check_pnet_parameters(main = main, ecoregion = fe), "Latitude")
  testthat::expect_error(
    check_pnet_parameters(
      main = main0,
      generic = pnet_fixture("GenericPnETParameters.txt"),
      ecoregion = pnet_fixture("EcoregionParameters.txt")
    ),
    "Latitude"
  )
  testthat::expect_identical(
    check_pnet_parameters(
      main = main,
      species = pnet_fixture("PnETSpeciesParameters.txt"),
      generic = pnet_fixture("GenericPnETParameters.txt"),
      ecoregion = pnet_fixture("EcoregionParameters.txt")
    ),
    TRUE
  )
})

testthat::test_that("check_pnet_parameters requires ClimateFileName unless climate_config", {
  tmp <- withr::local_tempdir("test_check_pnet_climate_")
  eco <- read_pnet_parameters(pnet_fixture("EcoregionParameters.txt"))$table
  fe <- prepPnETEcoregionParameters(eco[names(eco) != "ClimateFileName"], path = tmp)

  testthat::expect_error(check_pnet_parameters(ecoregion = fe), "ClimateFileName")
  testthat::expect_identical(check_pnet_parameters(ecoregion = fe, climate_config = TRUE), TRUE)
})

testthat::test_that("read_pnet_parameters keeps row names as written", {
  tmp <- withr::local_tempdir("test_read_pnet_names_")
  f <- file.path(tmp, "eco.txt")
  writeLines(
    c(
      "LandisData  EcoregionParameters",
      "EcoregionParameters  RootingDepth  SoilType  PrecLossFrac",
      "01  1000  CLAY  0.0",
      "02  800  SAND  0.0"
    ),
    f
  )
  testthat::expect_identical(read_pnet_parameters(f)$table$EcoregionName, c("01", "02"))
})

testthat::test_that("check_pnet_parameters finds ClimateFileName in the generic file", {
  tmp <- withr::local_tempdir("test_check_pnet_climate_generic_")
  eco <- read_pnet_parameters(pnet_fixture("EcoregionParameters.txt"))$table
  fe <- prepPnETEcoregionParameters(eco[names(eco) != "ClimateFileName"], path = tmp)
  fg <- prepPnETGenericParameters(list(ClimateFileName = "climate.txt"), path = tmp)

  testthat::expect_identical(check_pnet_parameters(generic = fg, ecoregion = fe), TRUE)
})

testthat::test_that("check_pnet_parameters skips set-nowhere checks when a named file is not given", {
  tmp <- withr::local_tempdir("test_check_pnet_unseen_")
  main0 <- file.path(tmp, "main0.txt")
  writeLines(
    grep(
      "^Latitude",
      readLines(pnet_fixture("PnET-succession.txt"), warn = FALSE),
      value = TRUE,
      invert = TRUE
    ),
    main0
  )

  ## the main file names generic and ecoregion files, either of which could set Latitude
  testthat::expect_identical(check_pnet_parameters(main = main0), TRUE)
  testthat::expect_identical(
    check_pnet_parameters(main = main0, generic = pnet_fixture("GenericPnETParameters.txt")),
    TRUE
  )
})

testthat::test_that("read_pnet_parameters rejects malformed files", {
  tmp <- withr::local_tempdir("test_read_pnet_bad_")
  write <- function(name, lines) {
    f <- file.path(tmp, name)
    writeLines(lines, f)
    f
  }

  testthat::expect_error(
    read_pnet_parameters(write("nolandis.txt", "EcoregionParameters  RootingDepth")),
    "LandisData"
  )
  testthat::expect_error(
    read_pnet_parameters(write("noheader.txt", c("LandisData  EcoregionParameters", "eco1  1000"))),
    "no header line"
  )
  testthat::expect_error(
    read_pnet_parameters(write(
      "dups.txt",
      c(
        "LandisData  EcoregionParameters",
        "EcoregionParameters  RootingDepth  rootingdepth",
        "eco1  1000  1000"
      )
    )),
    "provided twice: rootingdepth"
  )
  testthat::expect_error(
    read_pnet_parameters(write(
      "short.txt",
      c(
        "LandisData  EcoregionParameters",
        "EcoregionParameters  RootingDepth  SoilType",
        "eco1  1000"
      )
    )),
    "line\\(s\\) 3 do not"
  )
})

testthat::test_that("check_pnet_parameters takes values from read_pnet_parameters", {
  tmp <- withr::local_tempdir("test_check_pnet_read_")
  species <- read_pnet_parameters(pnet_fixture("PnETSpeciesParameters.txt"))
  generic <- read_pnet_parameters(prepPnETGenericParameters(
    list(MaintResp = 0.002, FolN = 1.5),
    path = tmp
  ))

  testthat::expect_error(
    check_pnet_parameters(species = species, generic = generic),
    "FolN is set in more than one file: species file, generic file"
  )
})
