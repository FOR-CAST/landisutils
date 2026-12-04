## NOTE: fixtures are real PnET-Succession output from the package's writer-built test
## scenario (inst/integration-tests/build_scenarios.R, `pnet_test_cells__uclv2`); see
## fixtures/pnet-output/make-pnet-output-fixtures.R for how they were made.

testthat::test_that("read_pnet_site_output reads every site", {
  x <- read_pnet_site_output(pnet_output_run())

  testthat::expect_identical(names(x)[1:4], c("site", "time", "year", "month"))
  testthat::expect_identical(sort(unique(x$site)), c("cell1", "cell6"))
  testthat::expect_contains(names(x), c("tday", "wood", "lai", "water"))
  testthat::expect_in(x$month, 1:12)
  testthat::expect_type(x$year, "integer")
  testthat::expect_identical(anyDuplicated(names(x)), 0L)
})

testthat::test_that("read_pnet_site_output filters sites and names those present", {
  x <- read_pnet_site_output(pnet_output_run(), sites = "cell6")
  testthat::expect_identical(unique(x$site), "cell6")

  testthat::expect_error(
    read_pnet_site_output(pnet_output_run(), sites = "cell9"),
    "cell9.*cell1, cell6"
  )
})

testthat::test_that("read_pnet_site_output reads the Output/PNEToutputsites layout", {
  tmp <- withr::local_tempdir("pnet_output_sitesdir_")
  dir.create(file.path(tmp, "Output", "PNEToutputsites"), recursive = TRUE)
  file.copy(
    file.path(pnet_output_run(), "Output", "cell1"),
    file.path(tmp, "Output", "PNEToutputsites"),
    recursive = TRUE
  )

  testthat::expect_identical(unique(read_pnet_site_output(tmp)$site), "cell1")
})

testthat::test_that("read_pnet_site_output errors without PNEToutputsites", {
  testthat::expect_error(read_pnet_site_output(withr::local_tempdir()), "PNEToutputsites")
})

testthat::test_that("read_pnet_cohort_output parses names and drops the trailing column", {
  x <- read_pnet_cohort_output(pnet_output_run())

  testthat::expect_identical(
    names(x)[1:7],
    c("site", "species", "birth_year", "time", "year", "month", "age")
  )
  testthat::expect_in(x$species, c("acerrubr", "pinustro"))
  testthat::expect_false(any(names(x) == "" | grepl("^V[0-9]+$|^\\.\\.\\.[0-9]+$", names(x))))
  testthat::expect_contains(names(x), "fage")
  testthat::expect_identical(unique(x$birth_year), 1999L)

  y <- read_pnet_cohort_output(pnet_output_run(), sites = "cell1", species = "acerrubr")
  testthat::expect_identical(unique(y$site), "cell1")
  testthat::expect_identical(unique(y$species), "acerrubr")
})

testthat::test_that("read_pnet_cohort_output gives NA birth_year for Cohort_<sp>.csv", {
  run <- pnet_output_copy()
  site <- file.path(run, "Output", "cell1")
  file.copy(file.path(site, "Cohort_acerrubr_1999.csv"), file.path(site, "Cohort_acerrubr.csv"))
  n_spinup <- nrow(utils::read.csv(file.path(site, "Cohort_acerrubr.csv")))

  x <- read_pnet_cohort_output(run, sites = "cell1")
  testthat::expect_identical(sum(is.na(x$birth_year)), n_spinup)
  testthat::expect_identical(sum(x$birth_year %in% 1999L), n_spinup)
})

testthat::test_that("read_pnet_establishment reads the establishment tables", {
  x <- read_pnet_establishment(pnet_output_run())

  testthat::expect_identical(
    names(x),
    c("site", "year", "species", "pest", "fwater_avg", "frad_avg", "active_months", "est")
  )
  testthat::expect_identical(sort(unique(x$site)), c("cell1", "cell6"))
  testthat::expect_type(x$est, "logical")
})

testthat::test_that("pnet_output_units maps cleaned names to units", {
  u <- pnet_output_units()

  testthat::expect_named(u, c("file", "column", "units"))
  testthat::expect_identical(u$units[u$file == "Site.csv" & u$column == "wood"], "gDW")
  testthat::expect_identical(u$units[u$file == "Site.csv" & u$column == "tday"], "C")
  testthat::expect_false(any(u$units == "-"))
})

testthat::test_that("read_pnet_cohort_output names the species present", {
  testthat::expect_error(
    read_pnet_cohort_output(pnet_output_run(), species = "abiebals"),
    "abiebals.*acerrubr, pinustro"
  )
})

testthat::test_that("read_pnet_establishment skips a site without the table", {
  run <- pnet_output_copy()
  file.remove(file.path(run, "Output", "cell6", "Establishment.csv"))

  testthat::expect_identical(unique(read_pnet_establishment(run)$site), "cell1")
})
