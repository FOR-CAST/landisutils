testthat::test_that("PnET Biomass Output extension is properly created", {
  ## NOTE: reference values from the LANDIS-II PnET Output v4 example input:
  ## deploy/examples/OneCellSimulation/biomass.output.txt
  ## <https://github.com/LANDIS-II-Foundation/Extension-Output-Biomass-PnET/tree/master/deploy/examples/OneCellSimulation>
  ## (no `testings/Core8-*` directory exists for this extension upstream).

  tmp_pth <- withr::local_tempdir("test_OutputBiomassPnET_")

  ext <- OutputBiomassPnET$new(
    path = tmp_pth,
    Timestep = 1L,
    Species = "all",
    Outputs = list(
      WoodBiomass = "output/biomass/{species}/biomass-{timestep}.img",
      LeafAreaIndex = "output/lai-{timestep}.img",
      Water = "output/water-{timestep}.img"
    )
  )
  ext$write()

  testthat::expect_true(all(file.exists(file.path(tmp_pth, ext$files))))

  contents <- readLines(file.path(tmp_pth, ext$files[1]))
  testthat::expect_true(any(grepl("^LandisData\\s+\"Output-PnET\"", contents)))
  testthat::expect_true(any(grepl("^Timestep\\s+1", contents)))
  testthat::expect_true(any(grepl("^Species\\s+ALL", contents)))
  testthat::expect_true(any(grepl("^WoodBiomass\\s+output/biomass/", contents)))
  testthat::expect_true(any(grepl("^LeafAreaIndex\\s+output/lai-", contents)))
  testthat::expect_true(any(grepl("^Water\\s+output/water-", contents)))

  withr::deferred_run()
})

testthat::test_that("OutputBiomassPnET defaults populate the standard set", {
  defaults <- defaultPnETOutputFiles()
  testthat::expect_true(is.list(defaults))
  testthat::expect_true(all(names(defaults) %in% landisutils:::.pnetOutputKeywords))
  testthat::expect_identical(
    names(defaults),
    c("WoodBiomass", "LeafAreaIndex", "Water", "SubCanopyPAR", "AgeDistribution", "CohortBalance")
  )
  testthat::expect_identical(defaults$CohortBalance, "output/TotalCohorts.csv")
})

testthat::test_that("OutputBiomassPnET rejects unrecognized output keywords", {
  tmp_pth <- withr::local_tempdir("test_OutputBiomassPnET_")

  testthat::expect_error(OutputBiomassPnET$new(
    path = tmp_pth,
    Timestep = 1L,
    Outputs = list(NotARealField = "foo/{timestep}.img")
  ))

  withr::deferred_run()
})

testthat::test_that("OutputBiomassPnET lists named species, and Outputs can be emptied", {
  tmp_pth <- withr::local_tempdir("test_OutputBiomassPnET_species_")

  ext <- OutputBiomassPnET$new(
    path = tmp_pth,
    Timestep = 1L,
    Species = c("acerrubr", "querrubr"),
    Outputs = list(WoodBiomass = "output/biomass/{species}/biomass-{timestep}.img")
  )
  ext$write()

  ## the parser reads the first species on the Species line and each further one on its own line
  contents <- readLines(file.path(tmp_pth, ext$files[1]))
  i <- match("Species acerrubr", contents)
  testthat::expect_false(is.na(i))
  testthat::expect_identical(contents[i + 1L], "querrubr")

  ext$Outputs <- NULL
  testthat::expect_identical(ext$Outputs, list())
})

testthat::test_that("OutputBiomassPnET reproduces the upstream v8 example", {
  ## NOTE: reference input from the LANDIS-II PnET-Succession v8 example, copied to
  ## fixtures/pnet-v8-example/biomass.outputPnET.txt:
  ## <https://github.com/LANDIS-II-Foundation/Extension-PnET-Succession/tree/master/deploy/examples/biomass-Pnet-succession-example-v8>
  tmp_pth <- withr::local_tempdir("test_OutputBiomassPnET_v8_")
  fixture <- pnet_fixture("biomass.outputPnET.txt")
  tab <- read_pnet_parameters(fixture)$table
  outputs <- tab[!tab$name %in% c("Timestep", "Species"), ]
  testthat::expect_identical(nrow(outputs), 13L)

  ext <- OutputBiomassPnET$new(
    path = tmp_pth,
    Timestep = 10L,
    Species = "all",
    Outputs = stats::setNames(as.list(outputs$value), outputs$name)
  )
  ext$write()

  norm <- function(x) {
    x <- trimws(gsub("\\s+", " ", x))
    x <- x[nzchar(x) & !startsWith(x, ">>")]
    sub("^LandisData \"?([^\"]*)\"?$", "LandisData \\1", x)
  }
  testthat::expect_identical(
    norm(readLines(file.path(tmp_pth, ext$files[1]))),
    norm(readLines(fixture, warn = FALSE))
  )
})

testthat::test_that("OutputBiomassPnET rejects Biomass", {
  tmp_pth <- withr::local_tempdir("test_OutputBiomassPnET_biomass_")

  testthat::expect_error(
    OutputBiomassPnET$new(
      path = tmp_pth,
      Timestep = 1L,
      Outputs = list(Biomass = "b-{timestep}.img")
    ),
    "Biomass"
  )
})

testthat::test_that("OutputBiomassPnET rejects .tif map templates", {
  tmp_pth <- withr::local_tempdir("test_OutputBiomassPnET_tif_")

  testthat::expect_error(
    OutputBiomassPnET$new(
      path = tmp_pth,
      Timestep = 1L,
      Outputs = list(Water = "w-{timestep}.tif")
    ),
    ".img",
    fixed = TRUE
  )
})

testthat::test_that("OutputBiomassPnET rejects {month} placeholders", {
  tmp_pth <- withr::local_tempdir("test_OutputBiomassPnET_month_")

  testthat::expect_error(
    OutputBiomassPnET$new(
      path = tmp_pth,
      Timestep = 1L,
      Outputs = list(MonthlyAET = "aet-{timestep}-{month}.img")
    ),
    "{month}",
    fixed = TRUE
  )
})

testthat::test_that("OutputBiomassPnET requires -{timestep}.img for PET", {
  tmp_pth <- withr::local_tempdir("test_OutputBiomassPnET_pet_")

  testthat::expect_error(
    OutputBiomassPnET$new(
      path = tmp_pth,
      Timestep = 1L,
      Outputs = list(PET = "output/pet{timestep}.img")
    ),
    "PET"
  )
  testthat::expect_no_error(OutputBiomassPnET$new(
    path = tmp_pth,
    Timestep = 1L,
    Outputs = list(PET = "output/pet-{timestep}.img")
  ))
})

testthat::test_that("OutputBiomassPnET rejects repeated keywords, spaces and non-table files", {
  tmp_pth <- withr::local_tempdir("test_OutputBiomassPnET_bad_")
  out <- function(outputs) OutputBiomassPnET$new(path = tmp_pth, Timestep = 1L, Outputs = outputs)

  testthat::expect_error(
    out(list(Water = "w-{timestep}.img", Water = "x-{timestep}.img")),
    "given twice: Water"
  )
  testthat::expect_error(out(list(Water = "soil water-{timestep}.img")), "contains whitespace")
  testthat::expect_error(
    out(list(CohortBalance = "output/TotalCohorts.img")),
    "CohortBalance: a table"
  )
})
