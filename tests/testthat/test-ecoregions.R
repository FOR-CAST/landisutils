## A 3 x 3 ecoregion map with one NA and one NaN cell, and its ecoregion table. `ecoregionGroup` is a
## factor, as LandR builds it: its integer codes are the map values and its labels the names.
.ecoregion_fixture <- function(vals = c(1, 1, 2, 2, NA, 1, 2, NaN, 1)) {
  r <- terra::rast(
    nrows = 3,
    ncols = 3,
    xmin = 0,
    xmax = 300,
    ymin = 0,
    ymax = 300,
    crs = "EPSG:3005"
  )
  terra::values(r) <- vals
  eco <- data.frame(active = c("yes", "yes"), ecoregionGroup = factor(c("1_01", "1_02")))
  list(eco = eco, map = r)
}

test_that("prepEcoregionsFiles() writes the table with a 'none' row for map code 0", {
  tmp_pth <- withr::local_tempdir("test_ecoregions_")
  fx <- .ecoregion_fixture()

  files <- prepEcoregionsFiles(fx$eco, fx$map, path = tmp_pth)

  expect_identical(basename(files), c("ecoregions.txt", "ecoregions.tif"))
  expect_true(all(file.exists(files)))

  contents <- readLines(files[1])
  expect_true(any(grepl("^LandisData\\s+\"Ecoregions\"$", contents)))
  rows <- grep("^\\s+(yes|no)\\s", contents, value = TRUE)
  expect_length(rows, 3L)
  ## map code from the factor's integer code, name and description from its label
  expect_identical(strsplit(trimws(rows[1]), "\\s+")[[1]], c("yes", "1", "\"1_01\"", "\"1_01\""))
  expect_identical(strsplit(trimws(rows[2]), "\\s+")[[1]], c("yes", "2", "\"1_02\"", "\"1_02\""))
  expect_match(rows[3], "^\\s+no\\s+0\\s+none\\s+\"non-forest or not in study area\"$")
})

test_that("prepEcoregionsFiles() writes NA and NaN cells as map code 0 in a LANDIS-readable type", {
  tmp_pth <- withr::local_tempdir("test_ecoregions_map_")
  fx <- .ecoregion_fixture()

  files <- prepEcoregionsFiles(fx$eco, fx$map, path = tmp_pth)

  out <- terra::rast(files[2])
  expect_identical(terra::datatype(out), "INT1U")
  expect_equal(terra::values(out, mat = FALSE), c(1, 1, 2, 2, 0, 1, 2, 0, 1))
})

test_that("prepEcoregionsFiles() widens the pixel type past 255 without going unsigned", {
  tmp_pth <- withr::local_tempdir("test_ecoregions_wide_")
  fx <- .ecoregion_fixture(vals = c(1, 300, 300, 1, 1, 1, 300, 1, 1))
  fx$eco <- data.frame(active = c("yes", "yes"), ecoregionGroup = c(1L, 300L))

  files <- prepEcoregionsFiles(fx$eco, fx$map, path = tmp_pth)

  expect_identical(terra::datatype(terra::rast(files[2])), "INT2S")
})

test_that("prepEcoregionsFiles() rejects a missing path and out-of-range map codes", {
  tmp_pth <- withr::local_tempdir("test_ecoregions_bad_")
  fx <- .ecoregion_fixture()

  expect_error(prepEcoregionsFiles(fx$eco, fx$map), "is.null\\(path\\)")

  neg <- .ecoregion_fixture(vals = c(1, -1, 2, 2, 1, 1, 2, 1, 1))
  expect_error(prepEcoregionsFiles(neg$eco, neg$map, path = tmp_pth), "er_range\\[1\\] >= 0")

  big <- .ecoregion_fixture(vals = c(1, 70000, 2, 2, 1, 1, 2, 1, 1))
  expect_error(prepEcoregionsFiles(big$eco, big$map, path = tmp_pth), "er_range\\[2\\] <= 65535")

  expect_false(file.exists(file.path(tmp_pth, "ecoregions.tif")))
})

## NOTE: the rules below are those of the LANDIS-II v8 core ecoregions parser, Library-Core branch
## v8 (6da4194): src/Implementation/ecoregions/DatasetParser.cs, EditableParameters.cs and
## InputGrid.cs.
test_that("prepEcoregionsFiles() stops on map codes with no row in the ecoregion table", {
  tmp_pth <- withr::local_tempdir("test_ecoregions_codes_")
  fx <- .ecoregion_fixture(vals = c(1, 1, 2, 3, NA, 1, 2, 5, 1))

  expect_error(
    prepEcoregionsFiles(fx$eco, fx$map, path = tmp_pth),
    "map codes with no row in the ecoregion table: 3, 5"
  )
  expect_false(file.exists(file.path(tmp_pth, "ecoregions.tif")))
})

test_that("prepEcoregionsFiles() stops on map codes the ecoregion table cannot hold", {
  tmp_pth <- withr::local_tempdir("test_ecoregions_mapcode_")
  fx <- .ecoregion_fixture()
  prep <- function(eco) prepEcoregionsFiles(eco, fx$map, path = tmp_pth)

  chr <- data.frame(active = c("yes", "yes"), ecoregionGroup = c("1_01", "1_02"))
  expect_error(prep(chr), "MapCode must be a whole number from 1 to 65535: 1_01 \\(NA\\)")

  zero <- data.frame(active = rep("yes", 3), ecoregionGroup = c(0L, 1L, 2L))
  expect_error(prep(zero), "MapCode must be a whole number from 1 to 65535: 0 \\(0\\)")

  dup <- data.frame(active = rep("yes", 3), ecoregionGroup = c(1L, 2L, 2L))
  expect_error(prep(dup), "MapCode is duplicated: 2")
})

test_that("prepEcoregionsFiles() stops on ecoregion names LANDIS-II rejects", {
  tmp_pth <- withr::local_tempdir("test_ecoregions_names_")
  fx <- .ecoregion_fixture()
  prep <- function(eco) prepEcoregionsFiles(eco, fx$map, path = tmp_pth)

  none <- data.frame(active = c("yes", "yes"), ecoregionGroup = factor(c("1_01", "none")))
  expect_error(prep(none), "Name 'none' is kept for map code 0: none")

  empty <- data.frame(active = c("yes", "yes"), ecoregionGroup = factor(c("1_01", " ")))
  expect_error(prep(empty), "Name must not be blank")
})

test_that("prepEcoregionsFiles() writes Active as yes or no", {
  tmp_pth <- withr::local_tempdir("test_ecoregions_active_")
  fx <- .ecoregion_fixture()
  fx$eco$active <- c(TRUE, FALSE)

  rows <- grep(
    "^\\s+(yes|no)\\s",
    readLines(prepEcoregionsFiles(fx$eco, fx$map, tmp_pth)[1]),
    value = TRUE
  )
  expect_identical(vapply(strsplit(trimws(rows), "\\s+"), `[`, "", 1), c("yes", "no", "no"))

  fx$eco$active <- c("yes", "maybe")
  expect_error(
    prepEcoregionsFiles(fx$eco, fx$map, tmp_pth),
    "Active must be yes or no: 1_02 \\(maybe\\)"
  )
})
