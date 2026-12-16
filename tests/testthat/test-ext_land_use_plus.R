testthat::test_that("Land Use Plus extension is properly created", {
  ## NOTE: reference values from the LANDIS-II Core8 / Land Use Plus v4 test input:
  ## testing/Core8.0-LUC4.0/land-use-change-inputs.txt
  ## <https://github.com/LANDIS-II-Foundation/Extension-Land-Use-Plus/tree/master/testing/Core8.0-LUC4.0>

  tmp_pth <- withr::local_tempdir("test_LandUsePlus_")

  forest_lu <- landUseType(
    name = "forest",
    mapCode = 4L,
    allowHarvest = "no",
    changes = list(landCoverChange(type = "NoChange"))
  )

  fips_harvest_lu <- landUseType(
    name = "FIPSandHarvest",
    mapCode = 3L,
    allowHarvest = "yes",
    changes = list(
      landCoverChange(
        type = "RemoveTrees",
        repeatHarvest = TRUE,
        cohorts = list(
          cohortSelector(
            species = "acerrubr",
            ranges = data.frame(low = 1, high = 200, percent = 20)
          ),
          cohortSelector(
            species = "pinustro",
            ranges = data.frame(low = 50, high = 300, percent = 30)
          )
        )
      ),
      landCoverChange(
        type = "InsectDefoliation",
        cohorts = cohortSelector(
          species = "querrubr",
          ranges = data.frame(low = 1, high = 300, percent = 60)
        )
      )
    )
  )

  multi_range_lu <- landUseType(
    name = "FIPS",
    mapCode = 1L,
    allowHarvest = "yes",
    changes = list(landCoverChange(
      type = "InsectDefoliation",
      cohorts = list(
        cohortSelector(
          species = "querrubr",
          ranges = data.frame(low = 1, high = 300, percent = 75)
        ),
        cohortSelector(
          species = "pinustro",
          ranges = data.frame(low = c(1, 71), high = c(62, 200), percent = c(20, 25))
        )
      )
    ))
  )

  ext <- LandUsePlus$new(
    path = tmp_pth,
    Timestep = 1L,
    InputMaps = "landuse-{timestep}.tif",
    SiteLog = "land-use/site-log.csv",
    LandUses = list(forest_lu, fips_harvest_lu, multi_range_lu)
  )
  ext$write()

  testthat::expect_true(all(file.exists(file.path(tmp_pth, ext$files))))

  contents <- readLines(file.path(tmp_pth, ext$files[1]))
  testthat::expect_true(any(grepl("^LandisData\\s+\"Land Use\"", contents)))
  testthat::expect_true(any(grepl("^Timestep\\s+1", contents)))
  testthat::expect_true(any(grepl("^InputMaps\\s+landuse-\\{timestep\\}\\.tif$", contents)))
  testthat::expect_true(any(grepl("site-log\\.csv", contents)))

  testthat::expect_true(any(grepl("^LandUse\\s+\"forest\"", contents)))
  testthat::expect_true(any(grepl("^MapCode\\s+4", contents)))
  testthat::expect_true(any(grepl("^AllowHarvest\\?\\s+no", contents)))
  testthat::expect_true(any(grepl("^LandCoverChange\\s+NoChange", contents)))

  testthat::expect_true(any(grepl("^LandUse\\s+\"FIPSandHarvest\"", contents)))
  testthat::expect_true(any(grepl("^LandCoverChange\\s+RemoveTrees", contents)))
  testthat::expect_true(any(grepl("^RepeatHarvest\\?\\s+yes", contents)))
  testthat::expect_true(any(grepl("acerrubr 1-200\\(20%\\)", contents)))
  testthat::expect_true(any(grepl("pinustro 50-300\\(30%\\)", contents)))
  testthat::expect_true(any(grepl("^LandCoverChange\\s+InsectDefoliation", contents)))

  ## multi-range cohort selector
  testthat::expect_true(any(grepl("pinustro 1-62\\(20%\\) 71-200\\(25%\\)", contents)))

  withr::deferred_run()
})

testthat::test_that("LandUsePlus rejects duplicate LandUse names or mapCodes", {
  tmp_pth <- withr::local_tempdir("test_LandUsePlus_")

  lu1 <- landUseType(
    name = "forest",
    mapCode = 1L,
    allowHarvest = "no",
    changes = landCoverChange(type = "NoChange")
  )
  lu2 <- landUseType(
    name = "forest",
    mapCode = 2L,
    allowHarvest = "no",
    changes = landCoverChange(type = "NoChange")
  )

  ext <- LandUsePlus$new(path = tmp_pth, Timestep = 1L, LandUses = list(lu1, lu2))
  testthat::expect_error(ext$write())

  withr::deferred_run()
})

testthat::test_that("landCoverChange enforces type / cohort consistency", {
  testthat::expect_error(landCoverChange(type = "Foo"))
  testthat::expect_error(landCoverChange(
    type = "RemoveTrees" ## missing cohorts
  ))
  testthat::expect_error(landCoverChange(
    type = "NoChange",
    cohorts = cohortSelector("acerrubr", data.frame(low = 1, high = 10, percent = 50))
  ))
})

testthat::test_that("cohortSelector rejects bad ranges", {
  testthat::expect_error(cohortSelector(
    "acerrubr",
    data.frame(low = 100, high = 10, percent = 50) ## low > high
  ))
  testthat::expect_error(cohortSelector(
    "acerrubr",
    data.frame(low = 1, high = 10, percent = 150) ## percent out of range
  ))
})

testthat::test_that("LandUsePlus$InputMaps requires `{timestep}` and `.tif`", {
  tmp_pth <- withr::local_tempdir("test_LandUsePlus_")

  ## missing {timestep} placeholder
  testthat::expect_error(
    LandUsePlus$new(path = tmp_pth, Timestep = 1L, InputMaps = "landuse-0.tif"),
    "\\{timestep\\}"
  )

  ## missing .tif extension
  testthat::expect_error(
    LandUsePlus$new(path = tmp_pth, Timestep = 1L, InputMaps = "landuse-{timestep}.img"),
    "\\.tif"
  )
  testthat::expect_error(
    LandUsePlus$new(path = tmp_pth, Timestep = 1L, InputMaps = "landuse-{timestep}"),
    "\\.tif"
  )

  ## case-insensitive `.TIF` is accepted
  testthat::expect_no_error(LandUsePlus$new(
    path = tmp_pth,
    Timestep = 1L,
    InputMaps = "landuse-{timestep}.TIF"
  ))

  withr::deferred_run()
})

testthat::test_that("Land Use Plus writes external hooks, establishment, planting and one-age cohorts", {
  tmp_pth <- withr::local_tempdir("test_LandUsePlus_extras_")

  urban <- landUseType(
    name = "urban",
    mapCode = 2L,
    allowHarvest = "no",
    preventEstablishment = TRUE,
    changes = landCoverChange(
      type = "RemoveTrees",
      cohorts = cohortSelector("acerrubr", data.frame(low = 50, high = 50, percent = 100))
    ),
    plant = "querrubr"
  )
  forest <- landUseType(name = "forest", mapCode = 4L, changes = landCoverChange(type = "NoChange"))

  ext <- LandUsePlus$new(
    path = tmp_pth,
    Timestep = 1L,
    InputMaps = "landuse-{timestep}.tif",
    ExternalScript = "update_landuse.R",
    ExternalExecutable = "Rscript",
    LandUses = urban
  )
  testthat::expect_length(ext$LandUses, 1L)
  ext$add_land_use(forest)
  testthat::expect_error(ext$add_land_use(list(name = "x")), "LandUseType")
  ext$write()

  contents <- readLines(file.path(tmp_pth, ext$files[1]))
  testthat::expect_true(all(
    c(
      "ExternalScript    update_landuse.R",
      "ExternalExecutable    Rscript",
      "PreventEstablishment",
      "    acerrubr 50(100%)",
      "Plant            querrubr"
    ) %in%
      contents
  ))
  ## establishment and planting belong to the land use that asked for them
  testthat::expect_lt(match("PreventEstablishment", contents), grep("\"forest\"", contents))
  testthat::expect_equal(sum(contents == "PreventEstablishment"), 1L)

  testthat::expect_error(
    landUseType(
      name = "x",
      mapCode = 1L,
      changes = landCoverChange("NoChange"),
      plant = c("a", "b")
    ),
    "Land use x: plant needs a RemoveTrees or InsectDefoliation change last; got NoChange",
    fixed = TRUE
  )

  ext$LandUses <- NULL
  testthat::expect_identical(ext$LandUses, list())
})

.lu_sel <- function(species = "acerrubr", low = 1, high = 10, percent = 50) {
  cohortSelector(species, data.frame(low = low, high = high, percent = percent))
}

testthat::test_that("landUseType() map codes and names are ones LANDIS-II reads", {
  ## LUP 48bd05c src/ParameterParser.cs:97 reads MapCode as a ushort; 0 is an ordinary code
  nc <- landCoverChange("NoChange")
  testthat::expect_identical(landUseType("x", 0L, changes = nc)$mapCode, 0L)
  testthat::expect_identical(landUseType("x", 65535, changes = nc)$mapCode, 65535L)
  for (bad in list(-1, 1.5, 65536, NA)) {
    testthat::expect_error(
      landUseType("x", bad, changes = nc),
      "mapCode must be a whole number from 0 to 65535",
      fixed = TRUE
    )
  }
  testthat::expect_error(landUseType("a << b", 1L, changes = nc), "`<<` starts a comment")
  testthat::expect_error(landUseType("a\\", 1L, changes = nc), "backslash")
  lines <- insertLandUseType(landUseType("a \"b\"", 1L, changes = nc))
  testthat::expect_true("LandUse          \"a \\\"b\\\"\"" %in% lines)
})

testthat::test_that("a land use gives each change type once", {
  ## LUP src/ParameterParser.cs:143-150
  rt <- landCoverChange("RemoveTrees", cohorts = .lu_sel())
  testthat::expect_error(
    landUseType("x", 1L, changes = list(rt, landCoverChange("NoChange"), rt)),
    "Land use x: each change type once; repeated: RemoveTrees",
    fixed = TRUE
  )
})

testthat::test_that("plant belongs to a RemoveTrees or InsectDefoliation change", {
  ## LUP src/ParameterParser.cs:194, 207 read Plant straight after that change's cohort list
  testthat::expect_error(
    landCoverChange("NoChange", plant = "querrubr"),
    "plant needs a RemoveTrees or InsectDefoliation change",
    fixed = TRUE
  )
  rt <- landCoverChange("RemoveTrees", cohorts = .lu_sel(), plant = c("querrubr", "pinustro"))
  id <- landCoverChange("InsectDefoliation", cohorts = .lu_sel("querrubr"), plant = "acerrubr")
  lines <- as.character(insertLandUseType(landUseType("x", 1L, changes = list(rt, id))))
  at <- function(x) match(x, lines)
  testthat::expect_identical(
    at("Plant            querrubr pinustro"),
    at("LandCoverChange  RemoveTrees") + 3L
  )
  testthat::expect_identical(
    at("Plant            acerrubr"),
    at("LandCoverChange  InsectDefoliation") + 3L
  )

  ## landUseType(plant =) attaches to the last change
  id0 <- landCoverChange("InsectDefoliation", cohorts = .lu_sel("querrubr"))
  lu <- landUseType("x", 1L, changes = list(landCoverChange("NoChange"), id0), plant = "thujocci")
  testthat::expect_identical(lu$changes[[2]]$plant, "thujocci")
  testthat::expect_error(
    landUseType("x", 1L, changes = rt, plant = "thujocci"),
    "Land use x: give plant to landCoverChange() or landUseType(), not both",
    fixed = TRUE
  )

  ## SH 525e886 src/BasicParameterParser.cs:377-415 refuses a species twice
  testthat::expect_error(
    landCoverChange("RemoveTrees", cohorts = .lu_sel(), plant = "querrubr  querrubr"),
    "plant lists a species more than once: querrubr",
    fixed = TRUE
  )
  testthat::expect_error(
    landCoverChange("RemoveTrees", cohorts = .lu_sel(), plant = ""),
    "plant lists no species",
    fixed = TRUE
  )
})

testthat::test_that("a change lists each species once", {
  ## SH src/BasicParameterParser.cs:67-79
  testthat::expect_error(
    landCoverChange("InsectDefoliation", cohorts = list(.lu_sel(), .lu_sel(low = 20, high = 30))),
    "InsectDefoliation lists a species more than once: acerrubr",
    fixed = TRUE
  )
})

testthat::test_that("cohortSelector() ages are ones the age reader takes", {
  ## SH src/cohort-selection/AgeRangeParsing.cs:44-91, src/BasicParameterParser.cs:317-369
  msg <- "cohortSelector acerrubr: ages must be whole numbers with 1 <= low <= high <= 65535"
  for (r in list(c(0, 10), c(1.5, 10), c(1, 65536), c(NA, 10))) {
    testthat::expect_error(.lu_sel(low = r[1], high = r[2]), msg, fixed = TRUE)
  }
  testthat::expect_error(
    cohortSelector(
      "acerrubr",
      data.frame(low = numeric(0), high = numeric(0), percent = numeric(0))
    ),
    "cohortSelector acerrubr: ranges has no rows",
    fixed = TRUE
  )
  for (r in list(list(c(1, 10), c(20, 30)), list(c(5, 5), c(5, 5)), list(c(1, 5), c(10, 5)))) {
    testthat::expect_error(
      .lu_sel(low = r[[1]], high = r[[2]], percent = 50),
      "cohortSelector acerrubr: age ranges overlap",
      fixed = TRUE
    )
  }
  testthat::expect_error(.lu_sel(percent = NA), "percent must be from 0 to 100", fixed = TRUE)
  testthat::expect_no_error(.lu_sel(low = c(71, 1), high = c(200, 70), percent = c(25, 20)))
})

testthat::test_that("LandUsePlus settings are ones Land Use Plus reads", {
  tmp_pth <- withr::local_tempdir("test_LandUsePlus_")
  new <- function(...) LandUsePlus$new(path = tmp_pth, Timestep = 5L, ...)

  ## UT 1293ebe src/OutputPath.cs:39-54 refuses an unknown template variable
  testthat::expect_error(
    new(InputMaps = "lu-{year}-{timestep}.tif"),
    "unknown template variable {year}",
    fixed = TRUE
  )
  testthat::expect_error(
    new(InputMaps = 1),
    "InputMaps must be one file-name template",
    fixed = TRUE
  )

  ## LUP 48bd05c src/Parameters.cs:73-75, 91-93, 109-111 refuse empty values
  testthat::expect_error(new(SiteLog = "  "), "SiteLog must be a non-blank file path", fixed = TRUE)
  testthat::expect_error(
    new(ExternalScript = ""),
    "ExternalScript must be a non-blank",
    fixed = TRUE
  )
  testthat::expect_error(
    new(ExternalExecutable = NA_character_),
    "ExternalExecutable must be a non-blank",
    fixed = TRUE
  )

  ## LUP src/Pause.cs:24-40 runs the pause only with both
  nc <- landCoverChange("NoChange")
  lu <- landUseType("forest", 1L, changes = nc)
  testthat::expect_warning(
    new(ExternalScript = "a.R", LandUses = lu)$write(),
    "ExternalScript without ExternalExecutable: Land Use Plus runs no external script",
    fixed = TRUE
  )
  testthat::expect_warning(
    new(ExternalExecutable = "Rscript", LandUses = lu)$write(),
    "ExternalExecutable without ExternalScript: Land Use Plus runs no external script",
    fixed = TRUE
  )

  ## LUP src/ParameterParser.cs:107-125
  testthat::expect_error(
    new(LandUses = list(lu, landUseType("forest", 2L, changes = nc)))$write(),
    "Land use names must be unique; repeated: forest",
    fixed = TRUE
  )
  testthat::expect_error(
    new(LandUses = list(lu, landUseType("urban", 1L, changes = nc)))$write(),
    "Land use map codes must be unique; repeated: 1",
    fixed = TRUE
  )
})

testthat::test_that("LandUsePlus registers the land-use maps it finds", {
  ## LUP src/Main.cs:152-158 reads the map for each year it runs
  tmp_pth <- withr::local_tempdir("test_LandUsePlus_")
  dir.create(file.path(tmp_pth, "lu"))
  file.create(file.path(tmp_pth, "lu", c("landuse-0.tif", "landuse-5.tif", "landuse-x.tif")))
  ext <- LandUsePlus$new(
    path = tmp_pth,
    Timestep = 5L,
    InputMaps = "lu/landuse-{timestep}.tif",
    LandUses = landUseType("forest", 1L, changes = landCoverChange("NoChange"))
  )
  ext$write()
  testthat::expect_setequal(ext$files[-1], c("lu/landuse-0.tif", "lu/landuse-5.tif"))

  ## with `{timestep}` in the directory the maps are not looked for
  dir.create(file.path(tmp_pth, "lu-0"))
  file.create(file.path(tmp_pth, "lu-0", "landuse.tif"))
  ext <- LandUsePlus$new(
    path = tmp_pth,
    Timestep = 5L,
    InputMaps = "lu-{timestep}/landuse.tif",
    LandUses = landUseType("forest", 1L, changes = landCoverChange("NoChange"))
  )
  ext$write()
  testthat::expect_identical(ext$files, "land-use.txt")
})
