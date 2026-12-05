## A pixel group's biomass is its stand total per species. simplifyCohorts() merges many pixel groups
## into one community, and what has to survive that merge is the total -- not the mean of the cohorts
## that make it up. Until 0.0.128 each age class received its own copy of the mean cohort biomass, so
## a community's biomass grew with the number of age classes it happened to pool.

make_cohorts <- function(ages, B, pixelGroup = 1L, species = "Pinu_con", ecoregion = "e1") {
  data.table::data.table(
    pixelGroup = as.integer(pixelGroup),
    speciesCode = species,
    ecoregionGroup = ecoregion,
    age = as.integer(ages),
    B = as.numeric(B)
  )
}

## a 1-cell map is enough: the map is reclassified, not used in the biomass arithmetic
dummy_map <- function(pixelGroups) {
  r <- terra::rast(nrows = 1, ncols = length(pixelGroups), vals = as.integer(pixelGroups))
  terra::crs(r) <- "EPSG:3005"
  r
}

test_that("simplifyCohorts() conserves each species' stand biomass", {
  cd <- make_cohorts(ages = c(10, 30, 50, 70), B = c(20, 30, 40, 50))
  out <- simplifyCohorts(cd, dummy_map(1L), ageBin = 20)[[1]]

  expect_equal(sum(unique(out)$B), sum(cd$B), tolerance = 0.01)
})

test_that("conserved biomass does not scale with the number of age classes", {
  ## same stand total, split over two age classes and then over six
  few <- make_cohorts(ages = c(10, 90), B = c(60, 60))
  many <- make_cohorts(ages = seq(10, 210, by = 40), B = rep(20, 6))

  b_few <- sum(unique(simplifyCohorts(few, dummy_map(1L), ageBin = 20)[[1]])$B)
  b_many <- sum(unique(simplifyCohorts(many, dummy_map(1L), ageBin = 20)[[1]])$B)

  expect_equal(b_few, 120, tolerance = 0.01)
  expect_equal(b_many, 120, tolerance = 0.01)
})

test_that("merged pixel groups take the mean of their stand totals", {
  ## two pixel groups with the same species community, so they merge; totals 100 and 300
  cd <- rbind(
    make_cohorts(ages = c(10, 50), B = c(40, 60), pixelGroup = 1L),
    make_cohorts(ages = c(10, 50), B = c(120, 180), pixelGroup = 2L)
  )
  out <- simplifyCohorts(cd, dummy_map(1:2), ageBin = 20)[[1]]

  expect_equal(length(unique(out$pixelGroup)), 1L)
  expect_equal(sum(unique(out)$B), 200, tolerance = 0.01)
})

test_that("older age classes still carry more biomass than younger ones", {
  cd <- make_cohorts(ages = c(10, 50, 90), B = c(30, 30, 30))
  out <- unique(simplifyCohorts(cd, dummy_map(1L), ageBin = 20)[[1]])
  data.table::setorder(out, age)

  expect_equal(order(out$B), seq_len(nrow(out)))
})

test_that("a species with one age class keeps its whole total", {
  cd <- make_cohorts(ages = 50, B = 175)
  out <- unique(simplifyCohorts(cd, dummy_map(1L), ageBin = 20)[[1]])

  expect_equal(sum(out$B), 175, tolerance = 0.01)
})

## prepInitialCommunities() ----------------------------------------------------------------------

## pixel group 1 holds two species, one of them listed twice; pixel group 2 holds one
ic_cohorts <- function() {
  rbind(
    make_cohorts(ages = 50, B = 1000, pixelGroup = 1L, species = "Pinu_con"),
    make_cohorts(ages = 80, B = 2000, pixelGroup = 1L, species = "Pice_gla"),
    make_cohorts(ages = 30, B = 500, pixelGroup = 2L, species = "Popu_tre"),
    make_cohorts(ages = 50, B = 1000, pixelGroup = 1L, species = "Pinu_con")
  )
}

ic_map <- function(vals = c(1, 2, 2, NA)) {
  r <- terra::rast(nrows = 2, ncols = 2, vals = vals)
  terra::crs(r) <- "EPSG:3005"
  r
}

test_that("prepInitialCommunities() writes a sorted, deduplicated table led by MapCode 0", {
  tmp_pth <- withr::local_tempdir("test_prepIC_")

  files <- prepInitialCommunities(ic_cohorts(), ic_map(), tmp_pth)

  expect_identical(basename(files), c("initial-communities.csv", "initial-communities.tif"))
  expect_identical(
    readLines(files[1]),
    c(
      "MapCode,SpeciesName,CohortAge,CohortBiomass",
      "0,NA,0,0", ## LANDIS-II needs a row for map code 0
      "1,Pice_gla,80,2000",
      "1,Pinu_con,50,1000", ## the duplicate cohort is written once
      "2,Popu_tre,30,500"
    )
  )
})

test_that("prepInitialCommunities() writes an integer map with NAflag 0 in a LANDIS-readable type", {
  tmp_pth <- withr::local_tempdir("test_prepIC_map_")

  files <- prepInitialCommunities(ic_cohorts(), ic_map(c(1.0, 2.0, 2.0, NA)), tmp_pth)

  out <- terra::rast(files[2])
  expect_identical(terra::datatype(out), "INT1U")
  expect_equal(terra::values(out, mat = FALSE), c(1, 2, 2, NA))
})

test_that("prepInitialCommunities() widens the map type to Int32 past 32767", {
  tmp_pth <- withr::local_tempdir("test_prepIC_wide_")
  cd <- make_cohorts(ages = 50, B = 1000, pixelGroup = 40000L)

  files <- prepInitialCommunities(cd, ic_map(c(40000, 40000, NA, NA)), tmp_pth)

  expect_identical(terra::datatype(terra::rast(files[2])), "INT4S")
  expect_identical(readLines(files[1])[3], "40000,Pinu_con,50,1000")
})

test_that("prepInitialCommunities() rejects bad inputs before writing anything", {
  tmp_pth <- withr::local_tempdir("test_prepIC_bad_")

  ## both type checks are one stopifnot() expression, so they share its (truncated) message
  bad_type <- "^!is.null\\(cohortData\\) && is\\(cohortData, \"data.table\"\\)"
  ## a plain data.frame, not a data.table
  expect_error(prepInitialCommunities(as.data.frame(ic_cohorts()), ic_map(), tmp_pth), bad_type)
  ## a matrix, not a SpatRaster
  expect_error(prepInitialCommunities(ic_cohorts(), matrix(1:4, 2), tmp_pth), bad_type)
  ## map codes past 65535
  big <- make_cohorts(ages = 50, B = 1000, pixelGroup = 70000L)
  expect_error(prepInitialCommunities(big, ic_map(), tmp_pth), "<= 65535L")

  expect_length(list.files(tmp_pth), 0L)
})

## NOTE: the rules below are those of the LANDIS-II v8 initial-communities parser,
## Library-Initial-Community 5dc6dd2 (DatasetParser.cs), and of the succession extensions that read
## the map: DGS stops initialising sites at the first map code with no community
## (PlugIn.cs:608-613), ForC and PnET abort with "Unknown map code".
test_that("prepInitialCommunities() writes an empty community for map codes with no cohorts", {
  tmp_pth <- withr::local_tempdir("test_prepIC_empty_")

  files <- prepInitialCommunities(ic_cohorts(), ic_map(c(1, 2, 3, NA)), tmp_pth)

  expect_identical(
    readLines(files[1]),
    c(
      "MapCode,SpeciesName,CohortAge,CohortBiomass",
      "0,NA,0,0",
      "1,Pice_gla,80,2000",
      "1,Pinu_con,50,1000",
      "2,Popu_tre,30,500",
      "3,NA,0,0"
    )
  )
})

test_that("prepInitialCommunities() stops on cohorts LANDIS-II rejects", {
  tmp_pth <- withr::local_tempdir("test_prepIC_rows_")
  prep <- function(cd) prepInitialCommunities(cd, ic_map(), tmp_pth)
  edit <- function(col, value, i = 3L) {
    cd <- ic_cohorts()
    cd[[col]][i] <- value
    cd
  }

  expect_error(prep(edit("age", 0L)), "CohortAge must be 1 or more: 2 Popu_tre \\(0\\)")
  expect_error(prep(edit("age", NA)), "CohortAge is missing .*: 2 Popu_tre")
  expect_error(prep(edit("B", -5)), "CohortBiomass must be 0 or more: 2 Popu_tre \\(-5\\)")
  expect_error(prep(edit("B", NA)), "CohortBiomass is missing .*: 2 Popu_tre")
  expect_error(prep(edit("speciesCode", NA)), "SpeciesName is missing: 2")
  expect_error(
    prep(edit("B", 999, i = 4L)),
    "cohort listed twice with different biomass: 1 Pinu_con 50"
  )
  expect_length(list.files(tmp_pth), 0L)
})

test_that("insertInitialCommunities() requires a .csv community file", {
  expect_error(insertInitialCommunities(c("ic.txt", "ic.tif")), "must end in .csv")
  expect_error(insertInitialCommunities(c("ic.CSV", "ic.tif")), "must end in .csv")
  expect_match(insertInitialCommunities(c("ic.csv", "ic.tif"))[1], "ic.csv")
})
