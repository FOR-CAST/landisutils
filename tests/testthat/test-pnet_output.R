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
  testthat::expect_identical(unique(x$species[is.na(x$birth_year)]), "acerrubr")
})

testthat::test_that("read_pnet_cohort_output reads species codes with underscores", {
  run <- pnet_output_copy()
  site <- file.path(run, "Output", "cell1")
  src <- file.path(site, "Cohort_acerrubr_1999.csv")
  file.copy(src, file.path(site, c("Cohort_Pice_mar_1999.csv", "Cohort_Pice_mar.csv")))

  x <- read_pnet_cohort_output(run, sites = "cell1", species = "Pice_mar")
  testthat::expect_identical(unique(x$species), "Pice_mar")
  testthat::expect_setequal(x$birth_year, c(1999L, NA))
})

testthat::test_that("read_pnet_cohort_output names the f columns as the establishment table does", {
  x <- read_pnet_cohort_output(pnet_output_run())

  testthat::expect_contains(
    names(x),
    c("fwater", "frad", "fozone", "ftemp_psn", "ftemp_resp", "fage", "factive_biom")
  )
  testthat::expect_identical(anyDuplicated(names(x)), 0L)
})

testthat::test_that("read_pnet_site_output reads ecoregion and soil type as text", {
  x <- read_pnet_site_output(pnet_output_run())

  testthat::expect_type(x$ecoregion, "character")
  testthat::expect_type(x$soil_type, "character")
  testthat::expect_in(
    x$ecoregion,
    read_pnet_output_tables(pnet_output_run())$all_years_eco$ecoregion
  )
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

testthat::test_that("pnet_output_units gives the CohortBalance units", {
  u <- pnet_output_units()
  cb <- u[u$file == "CohortBalance", ]

  testthat::expect_identical(cb$units[cb$column == "litter"], "kgDW/m2")
  testthat::expect_identical(cb$units[cb$column == "average_water"], "mm/m")
  testthat::expect_setequal(
    cb$column,
    setdiff(
      names(read_pnet_output_tables(pnet_output_run())$cohort_balance),
      c("time", "n_cohorts", "average_age")
    )
  )
})

testthat::test_that("read_pnet_cohort_output names the species present", {
  testthat::expect_error(
    read_pnet_cohort_output(pnet_output_run(), species = "abiebals"),
    "abiebals.*acerrubr, pinustro"
  )
})

testthat::test_that("read_pnet_establishment keeps its columns when no site has the table", {
  run <- pnet_output_copy()
  file.remove(file.path(run, "Output", c("cell1", "cell6"), "Establishment.csv"))

  x <- read_pnet_establishment(run)
  testthat::expect_identical(nrow(x), 0L)
  testthat::expect_named(
    x,
    c("site", "year", "species", "pest", "fwater_avg", "frad_avg", "active_months", "est")
  )
})

testthat::test_that("PnET readers name a run directory that does not exist", {
  missing <- file.path(withr::local_tempdir(), "no-such-run")

  testthat::expect_error(read_pnet_site_output(missing), "run directory not found")
  testthat::expect_error(read_pnet_output_tables(missing), "run directory not found")
  testthat::expect_error(list_pnet_output_maps(missing), "run directory not found")
})

testthat::test_that("read_pnet_establishment skips a site without the table", {
  run <- pnet_output_copy()
  file.remove(file.path(run, "Output", "cell6", "Establishment.csv"))

  testthat::expect_identical(unique(read_pnet_establishment(run)$site), "cell1")
})

testthat::test_that("read_pnet_output_tables reads CohortBalance", {
  x <- read_pnet_output_tables(pnet_output_run())

  testthat::expect_named(
    x,
    c("cohort_balance", "establishment", "mortality", "all_years", "all_years_eco")
  )
  testthat::expect_identical(names(x$cohort_balance)[1:3], c("time", "n_cohorts", "average_age"))
  testthat::expect_contains(names(x$cohort_balance), c("average_wood_root", "sub_canopy_par"))
  testthat::expect_identical(x$cohort_balance$time, 0:5)
})

testthat::test_that("read_pnet_output_tables reshapes AllYears to long", {
  x <- read_pnet_output_tables(pnet_output_run())

  a <- x$all_years
  testthat::expect_named(a, c("keyword", "time", "species", "value", "units"))
  testthat::expect_identical(unique(a$keyword), "WoodBiomass")
  testthat::expect_setequal(a$species, c("acerrubr", "pinustro", "AllSpp"))
  testthat::expect_identical(unique(a$units), "g/m2")
  testthat::expect_equal(a$value[a$time == 5L & a$species == "AllSpp"], 48.375)

  e <- x$all_years_eco
  testthat::expect_named(e, c("keyword", "time", "ecoregion", "value"))
  testthat::expect_identical(unique(e$keyword), "WoodBiomass")
  testthat::expect_setequal(e$ecoregion, c(as.character(1:9), "none"))
  testthat::expect_equal(e$value[e$time == 5L & e$ecoregion == "1"], 43.10548)
})

testthat::test_that("read_pnet_output_tables reshapes the establishment and mortality tables", {
  x <- read_pnet_output_tables(pnet_output_run())

  testthat::expect_named(x$establishment, c("time", "method", "species", "n"))
  testthat::expect_setequal(x$establishment$species, c("acerrubr", "pinustro"))
  testthat::expect_named(x$mortality, c("time", "cause", "species", "n"))
  testthat::expect_setequal(
    x$mortality$cause,
    c("Succession", "Cold", "Harvest", "Fire", "Wind", "Other")
  )
  testthat::expect_type(x$mortality$n, "integer")
})

testthat::test_that("read_pnet_output_tables takes the config as a path or an object", {
  run <- pnet_output_run()
  x <- read_pnet_output_tables(run)

  y <- read_pnet_output_tables(run, config = file.path(run, "output-biomass-pnet.txt"))
  testthat::expect_identical(y, x)

  cfg <- OutputBiomassPnET$new(
    path = withr::local_tempdir(),
    Timestep = 1L,
    Outputs = list(LeafAreaIndex = "output/LeafAreaIndex/lai{timestep}.img")
  )
  z <- read_pnet_output_tables(run, config = cfg)
  testthat::expect_null(z$cohort_balance)
  testthat::expect_null(z$mortality)
  testthat::expect_identical(nrow(z$all_years), 0L)
})

testthat::test_that("read_pnet_output_tables names a configured table that is missing", {
  run <- pnet_output_copy()
  file.remove(file.path(run, "output", "MortalityTable.csv"))

  testthat::expect_error(read_pnet_output_tables(run), "MortalityTable.csv")
})

testthat::test_that("read_pnet_output_tables needs the Output-PnET input file", {
  testthat::expect_error(read_pnet_output_tables(withr::local_tempdir()), "output-biomass-pnet.txt")
  testthat::expect_error(
    read_pnet_output_tables(pnet_output_run(), config = 1),
    "OutputBiomassPnET"
  )
})

testthat::test_that("list_pnet_output_maps indexes the fixture map", {
  m <- list_pnet_output_maps(pnet_output_run())
  testthat::expect_named(m, c("keyword", "species", "timestep", "month", "path"))

  w <- m[m$keyword == "WoodBiomass", ]
  testthat::expect_identical(nrow(w), 1L)
  testthat::expect_identical(w$species, "AllSpecies")
  testthat::expect_identical(w$timestep, 5L)
  testthat::expect_identical(w$month, NA_integer_)
  testthat::expect_identical(file.exists(w$path), TRUE)

  n <- m[m$keyword == "MonthlyNetPsn", ]
  testthat::expect_identical(n$species, NA_character_)
  testthat::expect_identical(n$timestep, 5L)
  testthat::expect_identical(n$month, 7L)
})

testthat::test_that("read_landis_raster reads the listed map", {
  m <- list_pnet_output_maps(pnet_output_run())
  r <- read_landis_raster(m$path[m$keyword == "WoodBiomass"])

  testthat::expect_equal(terra::nlyr(r), 1)
  testthat::expect_equal(dim(r)[1:2], c(3, 3))
})

testthat::test_that("list_pnet_output_maps matches template text literally", {
  run <- withr::local_tempdir()
  map <- file.path(pnet_output_run(), "output", "WoodBiomass", "WoodBiomass-AllSpecies-5.img")
  dir.create(file.path(run, "out"))
  file.copy(map, file.path(run, "out", c("lai-3.v.img", "lai-4xv.img")))
  cfg <- OutputBiomassPnET$new(
    path = run,
    Timestep = 1L,
    Outputs = list(LeafAreaIndex = "out/lai-{timestep}.v.img")
  )

  m <- list_pnet_output_maps(run, config = cfg)
  testthat::expect_identical(m$path, file.path(run, "out/lai-3.v.img"))
  testthat::expect_identical(m$timestep, 3L)

  cfg$Outputs <- list(LeafAreaIndex = "none/lai-{timestep}.img")
  testthat::expect_identical(nrow(list_pnet_output_maps(run, config = cfg)), 0L)
})

testthat::test_that("list_pnet_output_maps reads the species from a map name", {
  run <- pnet_output_copy()
  wb <- file.path(run, "output", "WoodBiomass")
  file.copy(
    file.path(wb, "WoodBiomass-AllSpecies-5.img"),
    file.path(wb, "WoodBiomass-Pice_mar-5.img")
  )

  w <- list_pnet_output_maps(run)
  w <- w[w$keyword == "WoodBiomass", ]
  testthat::expect_identical(w$species, c("AllSpecies", "Pice_mar"))
  testthat::expect_identical(w$timestep, c(5L, 5L))
})

testthat::test_that("list_pnet_output_maps finds monthly maps of any extension", {
  run <- withr::local_tempdir()
  dir.create(file.path(run, "out"))
  file.copy(
    file.path(pnet_output_run(), "output", "MonthlyNetPsn", "netpsn-5jul.img"),
    file.path(run, "out", "netpsn-2mar.tif")
  )
  writeLines(
    c("LandisData  \"Output-PnET\"", "Timestep  1", "MonthlyNetPsn  out/netpsn-{timestep}.tif"),
    file.path(run, "output-biomass-pnet.txt")
  )

  m <- list_pnet_output_maps(run)
  testthat::expect_identical(m$timestep, 2L)
  testthat::expect_identical(m$month, 3L)
})

testthat::test_that("read_pnet_output_tables reads a CohortBalance named .txt", {
  run <- pnet_output_copy()
  cfg <- OutputBiomassPnET$new(
    path = run,
    Timestep = 1L,
    Outputs = list(CohortBalance = "output/TotalCohorts.txt")
  )

  testthat::expect_identical(read_pnet_output_tables(run, config = cfg)$cohort_balance$time, 0:5)
})

testthat::test_that("read_pnet_output_tables gives NA units where the file has none", {
  run <- pnet_output_copy()
  dir.create(file.path(run, "output", "EP"))
  writeLines(
    c("Time,acerrubr_,pinustro_,AllSpp_", "0,10,20,30"),
    file.path(run, "output", "EP", "ep--AllYears.csv")
  )
  cfg <- OutputBiomassPnET$new(
    path = run,
    Timestep = 1L,
    Outputs = list(EstablishmentProbability = "output/EP/ep-{species}-{timestep}.img")
  )

  a <- read_pnet_output_tables(run, config = cfg)$all_years
  testthat::expect_identical(a$species, c("acerrubr", "pinustro", "AllSpp"))
  testthat::expect_identical(a$units, rep(NA_character_, 3))
  testthat::expect_equal(a$value, c(10, 20, 30))
})

testthat::test_that("list_pnet_output_maps finds maps written to the run directory itself", {
  run <- withr::local_tempdir()
  file.copy(
    file.path(pnet_output_run(), "output", "WoodBiomass", "WoodBiomass-AllSpecies-5.img"),
    file.path(run, "lai-3.img")
  )
  cfg <- OutputBiomassPnET$new(
    path = run,
    Timestep = 1L,
    Outputs = list(LeafAreaIndex = "lai-{timestep}.img")
  )

  m <- list_pnet_output_maps(run, config = cfg)
  testthat::expect_identical(m$path, file.path(run, "lai-3.img"))
  testthat::expect_identical(m$timestep, 3L)
})
