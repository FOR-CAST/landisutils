test_that("OutputCohortStats defaults to every statistic each block allows", {
  tmp_pth <- withr::local_tempdir("test_OutputCohortStats_")
  ## species named, statistics left to the defaults
  ext <- OutputCohortStats$new(
    path = tmp_pth,
    Timestep = 10L,
    SpeciesAgeStats = list(species = "acerrubr")
  )

  expect_identical(ext$SpeciesAgeStats$stats, c("MAX", "MIN", "AVG", "MED", "SD"))
  expect_identical(
    ext$SiteAgeStats$stats,
    c("MAX", "MIN", "AVG", "MED", "SD", "RICH", "EVEN", "COUNT")
  )
  expect_identical(ext$SiteSpeciesStats$stats, "RICH")

  ext$write()
  lines <- readLines(file.path(tmp_pth, ext$files[1]))
  i <- match("SiteAgeStats", lines)
  ## the block's MapNames line and its blank, then one statistic per line
  expect_identical(lines[i + 3:10], c("MAX", "MIN", "AVG", "MED", "SD", "RICH", "EVEN", "COUNT"))
  expect_identical(lines[match("SiteSpeciesStats", lines) + 3L], "RICH")
})

test_that("OutputCohortStats keeps the statistics it is given, upper-cased", {
  tmp_pth <- withr::local_tempdir("test_OutputCohortStats_")
  ext <- OutputCohortStats$new(
    path = tmp_pth,
    Timestep = 10L,
    SpeciesAgeStats = list(species = c("acerrubr", "querrubr"), stats = "max"),
    SiteAgeStats = list(stats = c("avg", "count"))
  )

  expect_identical(ext$SpeciesAgeStats$stats, "MAX")
  expect_identical(ext$SiteAgeStats$stats, c("AVG", "COUNT"))
  ## an unset block still takes its defaults
  expect_identical(ext$SiteSpeciesStats$stats, "RICH")

  ext$write()
  lines <- readLines(file.path(tmp_pth, ext$files[1]))
  expect_true("MAX    acerrubr  querrubr" %in% lines)
})

test_that("OutputCohortStats builds with its defaults and leaves out a block with no species", {
  tmp_pth <- withr::local_tempdir("test_OutputCohortStats_")
  ext <- OutputCohortStats$new(path = tmp_pth, Timestep = 10L)

  expect_null(ext$SpeciesAgeStats$species)
  expect_identical(ext$SpeciesAgeStats$stats, c("MAX", "MIN", "AVG", "MED", "SD"))

  ## the extension's parser refuses a statistic line that names no species, and every block is
  ## optional, so the species block is left out rather than written empty
  ext$write()
  lines <- readLines(file.path(tmp_pth, ext$files[1]))
  expect_false("SpeciesAgeStats" %in% lines)
  expect_false(any(grepl("{species}", lines, fixed = TRUE)))
  expect_true(all(c("SiteAgeStats", "SiteSpeciesStats") %in% lines))
})
