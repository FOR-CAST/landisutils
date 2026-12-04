## NOTE: reference values from the LANDIS-II PnET-Succession v8 example input, copied
## verbatim into fixtures/pnet-v8-example/ (see the README there):
## deploy/examples/biomass-Pnet-succession-example-v8/
## <https://github.com/LANDIS-II-Foundation/Extension-PnET-Succession/tree/master/deploy/examples/biomass-Pnet-succession-example-v8>

pnet_fixture <- function(file) {
  testthat::test_path("fixtures", "pnet-v8-example", file)
}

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
