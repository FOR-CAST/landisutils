test_that("succession species.csv writes double columns with a decimal point", {
  ## Biomass Succession infers each CSV column's type from the FIRST data row, so a whole number
  ## written bare types the column Int32 and later decimals abort the run at extension load.
  df <- data.frame(
    species = c("a", "b"),
    leaflongevity = c(3, 3),
    wooddecayrate = c(0.062, 0.062),
    mortalityshape = c(5, 7.5),
    growthcurve = c(0, 0.1),
    leafLignin = c(0.2, 0.2),
    shadetolerance = c(5L, 3L),
    firetolerance = c(1L, 2L),
    stringsAsFactors = FALSE
  )
  path <- withr::local_tempdir()
  out <- prepSpeciesData(df, type = "succession", path = path)
  lines <- readLines(out)

  expect_equal(lines[[2]], '"a",3.0,0.062,5.0,0.0,0.2,5,1')
  expect_equal(lines[[3]], '"b",3.0,0.062,7.5,0.1,0.2,3,2')
})

test_that("succession species.csv keeps 15 significant digits", {
  df <- data.frame(
    species = c("a", "b"),
    leaflongevity = c(3, 3),
    wooddecayrate = c(0.062, 0.062),
    mortalityshape = c(5, 7.5),
    growthcurve = c(0.123456789, 0.1),
    leafLignin = c(0.2, 0.2),
    shadetolerance = c(5L, 3L),
    firetolerance = c(1L, 2L),
    stringsAsFactors = FALSE
  )
  path <- withr::local_tempdir()
  lines <- readLines(prepSpeciesData(df, type = "succession", path = path))

  expect_equal(lines[[2]], '"a",3.0,0.062,5.0,0.123456789,0.2,5,1')
  expect_equal(lines[[3]], '"b",3.0,0.062,7.5,0.1,0.2,3,2')
})

test_that("integer-typed tolerance columns are not given a decimal point", {
  df <- data.frame(
    species = "a",
    leaflongevity = 3,
    wooddecayrate = 0.062,
    mortalityshape = 15,
    growthcurve = 1,
    leafLignin = 0.2,
    shadetolerance = 5L,
    firetolerance = 2L,
    stringsAsFactors = FALSE
  )
  path <- withr::local_tempdir()
  lines <- readLines(prepSpeciesData(df, type = "succession", path = path))

  expect_match(lines[[2]], ",5,2$")
})

## NOTE: core species values from the LANDIS-II Biomass Succession v8 test input,
## testings/CoreV8.0-BiomassSuccession7.0/Core_species_data.txt (commit 7802869):
## <https://github.com/LANDIS-II-Foundation/Extension-Biomass-Succession/blob/7802869231c7109ddc85ac7c9f92113bc5d6353f/testings/CoreV8.0-BiomassSuccession7.0/Core_species_data.txt>
## The rules are those of the v8 core species parser, Library-Core branch v8 (6da4194),
## src/Implementation/species/DatasetParser.cs and EditableParameters.cs.
core_species_df <- function() {
  data.frame(
    species = c("abiebals", "betupapy", "pinubank", "poputrem"),
    longevity = c(200, 200, 250, 150),
    sexualmature = c(25, 15, 5, 10),
    seeddistance_eff = c(60, 60, 16, 500),
    seeddistance_max = c(160, 5000, 32, 5000),
    resproutprob = c(0, 0.8, 0, 0.9),
    resproutage_min = c(0, 0, 0, 1),
    resproutage_max = c(0, 110, 0, 60),
    postfireregen = c("none", "resprout", "serotiny", "resprout")
  )
}

core_species_rows <- function(file) {
  x <- readLines(file)
  x <- x[!grepl("^(LandisData|>>|\\s*$)", x)]
  strsplit(trimws(x), "\\s+")
}

test_that("core species file writes the v8 example rows", {
  rows <- core_species_rows(prepSpeciesData(core_species_df(), "core", withr::local_tempdir()))

  expect_length(rows, 4L)
  expect_identical(rows[[1]], c("abiebals", "200", "25", "60", "160", "0", "0", "0", "none"))
  expect_identical(
    rows[[2]],
    c("betupapy", "200", "15", "60", "5000", "0.8", "0", "110", "resprout")
  )
  expect_identical(rows[[3]][9], "serotiny")
})

test_that("core species file writes numbers without scientific notation", {
  ## format() turns a whole column to exponents when that is shorter for every value
  df <- core_species_df()
  df$seeddistance_max <- 100000
  df$resproutprob[4] <- 0.00001
  rows <- core_species_rows(prepSpeciesData(df, "core", withr::local_tempdir()))

  expect_identical(vapply(rows, `[`, "", 5), rep("100000", 4))
  expect_identical(vapply(rows, `[`, "", 6), c("0", "0.8", "0", "0.00001"))
})

test_that("core species file accepts a universal seed distance and any case of regeneration", {
  df <- core_species_df()
  df$seeddistance_eff <- as.character(df$seeddistance_eff)
  df$seeddistance_eff[1] <- "uni"
  df$postfireregen[2] <- "Resprout"
  rows <- core_species_rows(prepSpeciesData(df, "core", withr::local_tempdir()))

  expect_identical(rows[[1]][4], "uni")
  expect_identical(rows[[2]][4], "60")
  expect_identical(rows[[2]][9], "resprout")
})

test_that("core species file stops on values the core parser rejects", {
  bad <- function(col, i, value) {
    df <- core_species_df()
    df[[col]][i] <- value
    df
  }
  core <- function(df) prepSpeciesData(df, "core", withr::local_tempdir())

  expect_error(core(bad("sexualmature", 1, 250)), "SexualMaturity.*Longevity.*abiebals")
  expect_error(core(bad("sexualmature", 1, -1)), "SexualMaturity.*abiebals")
  expect_error(core(bad("resproutage_max", 2, 300)), "SproutAgeMax.*Longevity.*betupapy")
  expect_error(core(bad("resproutage_min", 4, 70)), "SproutAgeMin.*SproutAgeMax.*poputrem")
  expect_error(core(bad("seeddistance_eff", 3, 40)), "SeedDispDistEff.*SeedDispDistMax.*pinubank")
  expect_error(core(bad("seeddistance_eff", 3, 0)), "SeedDispDistEff.*pinubank")
  expect_error(core(bad("longevity", 1, 200.5)), "Longevity.*whole.*abiebals")
  expect_error(core(bad("longevity", 1, NA)), "Longevity.*abiebals")
  expect_error(core(bad("resproutprob", 2, 1.5)), "VegReprodProb.*betupapy")
  expect_error(core(bad("postfireregen", 1, "fire")), "PostFireRegen.*abiebals")
  expect_error(core(bad("species", 2, "abiebals")), "duplicated.*abiebals")
  expect_error(core(bad("species", 2, "betu papy")), "betu papy")
})

test_that("core species file reports every problem in one error", {
  df <- core_species_df()
  df$sexualmature[1] <- 250
  df$postfireregen[3] <- "fire"

  expect_error(
    prepSpeciesData(df, "core", withr::local_tempdir()),
    "SexualMaturity must be <= Longevity: abiebals \\(250 > 200\\)\n.*PostFireRegen.*pinubank \\(fire\\)"
  )
})

test_that("core species file accepts a data.table", {
  dt <- data.table::as.data.table(core_species_df())
  rows <- core_species_rows(prepSpeciesData(dt, "core", withr::local_tempdir()))

  expect_identical(
    rows[[4]],
    c("poputrem", "150", "10", "500", "5000", "0.9", "1", "60", "resprout")
  )
})

## NOTE: the succession species.csv rules are those of Extension-Biomass-Succession@7802869,
## src/utility/InputParameters.cs:341-390 (VerifyRange, VerifyByteRange) and
## InputParameterParser.cs:216-223 (System.Convert.ToByte for the tolerances).
test_that("succession species file stops on values Biomass Succession rejects", {
  df <- data.frame(
    species = c("a", "b", "b"),
    leaflongevity = c(0.5, 3, 3),
    wooddecayrate = 0.062,
    mortalityshape = c(5, 30, 10),
    growthcurve = 0.1,
    leafLignin = c(0.2, 0.2, NA),
    shadetolerance = c(2.5, 3, 3),
    firetolerance = c(1, 6, 2),
    stringsAsFactors = FALSE
  )
  path <- withr::local_tempdir()
  err <- expect_error(prepSpeciesData(df, type = "succession", path = path), "succession species")
  for (msg in c(
    "SpeciesCode is duplicated: b",
    "LeafLongevity must be from 1 to 10: a (0.5)",
    "MortalityCurve must be from 5 to 25: b (30)",
    "LeafLignin is missing: b",
    "ShadeTolerance must be a whole number from 0 to 5: a (2.5)",
    "FireTolerance must be a whole number from 0 to 5: b (6)"
  )) {
    expect_match(conditionMessage(err), msg, fixed = TRUE)
  }
})

test_that("fire species.csv stops on values the fire extensions cannot read", {
  ## NOTE: rows from the Core8 Dynamic Fire species table,
  ## <https://github.com/LANDIS-II-Foundation/Extension-Dynamic-Fire-System/blob/master/testings/Core8-DynamicFire4.0/DynamicFire_Spp_Table.csv>
  df <- data.frame(species = c("abiebals", "acerrubr", "betualle"), firetolerance = c(1, 1, 2))
  dir <- withr::local_tempdir()
  fire <- function(x) prepSpeciesData(x, type = "fire", path = dir)

  expect_identical(readLines(fire(df))[[4L]], "\"betualle\",2")
  bad <- df
  bad$firetolerance[2] <- 1.5
  expect_error(fire(bad), "FireTolerance must be a whole number: acerrubr (1.5)", fixed = TRUE)
  bad <- df
  bad$firetolerance[3] <- NA
  expect_error(fire(bad), "FireTolerance is missing: betualle", fixed = TRUE)
  bad <- df
  bad$species[3] <- "abiebals"
  expect_error(fire(bad), "SpeciesCode is duplicated: abiebals", fixed = TRUE)
  expect_error(
    fire(df[, "species", drop = FALSE]),
    "FireTolerance (Dynamic Fire, Original Fire) or AgeDBH and MaximumBarkThickness",
    fixed = TRUE
  )
})

test_that("fire species.csv writes the Social Climate Fire columns as numbers with a decimal point", {
  ## NOTE: rows from the Core8 Social Climate Fire species table,
  ## <https://github.com/LANDIS-II-Foundation/Extension-Social-Climate-Fire/blob/master/Testing/Core8-SocialClimateFire4.0/Fire_Spp_Table.csv>,
  ## with one bark thickness made fractional
  df <- data.frame(
    SpeciesCode = c("PinuJeff", "PinuLamb"),
    AgeDBH = c(100, 100),
    MaximumBarkThickness = c(10, 10.5)
  )
  dir <- withr::local_tempdir()

  f <- prepSpeciesData(df, type = "fire", path = dir)
  expect_identical(
    readLines(f),
    c(
      '"SpeciesCode","AgeDBH","MaximumBarkThickness"',
      '"PinuJeff",100.0,10.0',
      '"PinuLamb",100.0,10.5'
    )
  )
  bad <- df
  bad$AgeDBH[1] <- -5
  expect_error(
    prepSpeciesData(bad, type = "fire", path = dir),
    "AgeDBH must be a number of 0 or more: PinuJeff (-5)",
    fixed = TRUE
  )
})
