## Every exported generator that inherits from LandisExtension.
.landis_extension_generators <- function() {
  ns <- asNamespace("landisutils")
  is_extension <- function(g) {
    while (inherits(g, "R6ClassGenerator")) {
      if (identical(g$classname, "LandisExtension")) {
        return(TRUE)
      }
      g <- g$get_inherit()
    }
    FALSE
  }
  nms <- sort(getNamespaceExports("landisutils"))
  gens <- mget(nms, envir = ns)
  Filter(
    function(g) {
      inherits(g, "R6ClassGenerator") && is_extension(g) && g$classname != "LandisExtension"
    },
    gens
  )
}

## An instance of `gen` made without running its constructor. The guards under test are active
## bindings, which every instance carries; several constructors also need extension-specific
## inputs (tables, rasters) that have nothing to do with them.
.bare_instance <- function(gen) {
  R6::R6Class(
    paste0("Bare", gen$classname),
    inherit = gen,
    public = list(initialize = function() invisible(self))
  )$new()
}

test_that("the extension classes are found", {
  gens <- .landis_extension_generators()
  ## a floor, not a count: adding an extension class must not fail this test
  expect_gte(length(gens), 25L)
  expect_true(all(c("BiomassSuccession", "DynamicFire", "OriginalFire") %in% names(gens)))
})

test_that("output_files, LandisData and scenarioName are read-only on every extension class", {
  for (nm in names(.landis_extension_generators())) {
    ext <- .bare_instance(getExportedValue("landisutils", nm))
    expect_error(ext$output_files <- "x.csv", "`output_files` is read-only", info = nm)
    expect_error(ext$LandisData <- "x", "`LandisData` is read-only", info = nm)
    expect_error(ext$scenarioName <- "x", "`scenarioName` is read-only", info = nm)
  }
})

test_that("a default-built extension lists its outputs relative to the scenario directory", {
  ## constructors that need extension-specific inputs (tables, rasters) beyond `path`
  needs_inputs <- c("DynamicFire", "ForCS", "SocialClimateFire")
  tmp_pth <- withr::local_tempdir("test_LandisExtension_outputs_")

  for (nm in setdiff(names(.landis_extension_generators()), needs_inputs)) {
    ## suppressWarnings(): two extensions warn that they are not yet updated for LANDIS-II v8
    ext <- suppressWarnings(getExportedValue("landisutils", nm)$new(path = tmp_pth))
    out <- ext$output_files
    ## NULL where the extension writes no log unless one is configured (Land Use Plus's SiteLog)
    expect_true(is.null(out) || is.character(out), info = nm)
    expect_false(anyNA(out), info = nm)
    expect_false(any(fs::is_absolute_path(out)), info = nm)
  }
})

test_that("a read-only assignment leaves the value unchanged", {
  tmp_pth <- withr::local_tempdir("test_LandisExtension_")
  ext <- OriginalWind$new(path = tmp_pth, Timestep = 10L)
  before <- ext$output_files

  expect_error(ext$output_files <- "x.csv", "read-only")
  expect_error(ext$LandisData <- "Base Wind", "read-only")
  expect_error(ext$scenarioName <- "Base Wind", "read-only")

  expect_identical(ext$output_files, before)
  expect_identical(ext$LandisData, "Original Wind")
  expect_identical(ext$scenarioName, "Original Wind")
})

test_that("the base class has no outputs and takes its scenario name from LandisData", {
  ext <- LandisExtension$new(LandisData = "Some Extension", type = "other", path = tempdir())

  expect_identical(ext$output_files, character(0))
  expect_identical(ext$scenarioName, "Some Extension")
  expect_error(ext$output_files <- "x.csv", "override in the subclass")
})

test_that("scenarioName differs from LandisData where the extension registers another name", {
  ext <- LandUsePlus$new(path = withr::local_tempdir("test_LandisExtension_lup_"))

  expect_identical(ext$LandisData, "Land Use")
  expect_identical(ext$scenarioName, "Land Use Change")
})

test_that("LandisScenario$list_extensions() returns the extensions of the given types", {
  tmp_pth <- withr::local_tempdir("test_list_extensions_")
  scen <- LandisScenario$new(
    path = tmp_pth,
    extensions = list(
      BiomassSuccession$new(path = tmp_pth),
      OriginalWind$new(path = tmp_pth, Timestep = 10L),
      OutputBiomass$new(path = tmp_pth),
      OriginalFire$new(path = tmp_pth, Timestep = 10L)
    )
  )

  expect_identical(unlist(scen$list_extensions("disturbance")), c("Original Wind", "Original Fire"))
  expect_identical(unlist(scen$list_extensions("succession")), "Biomass Succession")
  expect_identical(
    unlist(scen$list_extensions(c("succession", "other"))),
    c("Biomass Succession", "Output Biomass")
  )
  expect_null(unlist(scen$list_extensions("no-such-type")))
})

test_that("an extension Timestep must be a whole number of years, 1 or more", {
  ## every LANDIS-II extension reads Timestep as InputVar<int>: 5.5 fails the parse, where R once
  ## wrote 5
  tmp_pth <- withr::local_tempdir("test_LandisExtension_")
  expect_error(
    OriginalWind$new(path = tmp_pth, Timestep = 5.5),
    "Timestep must be a whole number from 1 to 2147483647; got 5.5",
    fixed = TRUE
  )
  expect_error(OriginalWind$new(path = tmp_pth, Timestep = 0), "Timestep must be", fixed = TRUE)
  expect_identical(OriginalWind$new(path = tmp_pth, Timestep = 10)$Timestep, 10L)
})
