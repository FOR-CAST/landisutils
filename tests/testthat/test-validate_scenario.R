## NOTE: the scenario fixture is built by local_landis_scenario() in helper-landis-maps.R, which
## writes REAL rasters and CSVs (not the zero-byte stubs the config-generation tests use), because
## these checks read pixel types, dimensions and map codes.

test_that("a clean scenario validates without problems", {
  skip_if_not_installed("terra")
  dir <- local_landis_scenario()

  expect_equal(validate_landis_scenario(dir, error = FALSE), character(0))
  expect_no_error(validate_landis_scenario(dir))
})

test_that("landis_directive() reads a directive, unquoted, ignoring comments", {
  tmp <- withr::local_tempfile(fileext = ".txt")
  writeLines(
    c(
      ">> InitialCommunitiesMap  commented-out.tif",
      'LandisData  "Biomass Succession"',
      "InitialCommunitiesMap   initial-communities.tif  >> trailing comment",
      'Species                 "species file.txt"'
    ),
    tmp
  )

  expect_equal(landis_directive(tmp, "InitialCommunitiesMap"), "initial-communities.tif")
  expect_equal(landis_directive(tmp, "Species"), "species file.txt")
  expect_equal(landis_directive(tmp, "Absent"), NA_character_)
  expect_equal(landis_directive(tmp, "Absent", default = "fallback.tif"), "fallback.tif")
  expect_equal(landis_directive("no-such-file.txt", "Species", default = "d.txt"), "d.txt")
})

test_that("yes/no values are read as LANDIS-II's Bool.ParseYesNo reads them", {
  expect_identical(
    .landis_yes_no(c("y", "YES", "n", "No", "-", "true", "false", "1", '"yes"', NA)),
    c(TRUE, TRUE, FALSE, FALSE, FALSE, NA, NA, NA, NA, NA)
  )
})

test_that("a yes/no setting is read as one word, quotes kept, and cut at <<", {
  ## Library-Utilities 1293ebe: ParseMethodWrapper.cs:37-44 reads it with ReadWord, which keeps
  ## quotes, and LineReader cuts each line at <<
  f <- withr::local_tempfile(fileext = ".txt")
  writeLines(c('A    "yes"', "B    yes << a note", "C    Y", "D    "), f)
  d <- c("A", "B", "C", "D", "E")
  expect_identical(landis_directive(f, "A", unquote = FALSE), '"yes"')
  expect_identical(
    vapply(d, function(x) .landis_yes_no_word(f, x), "", USE.NAMES = FALSE),
    c('"yes"', "yes", "Y", "", NA)
  )
  expect_identical(
    vapply(d, function(x) .landis_is_yes(f, x), NA, USE.NAMES = FALSE),
    c(FALSE, TRUE, TRUE, FALSE, FALSE)
  )
})

## --- the ecoregions file ----------------------------------------------------
##
## The core reads it with Library-Core's ecoregions DatasetParser (branch v8, 6da4194): Active with
## Bool.ParseYesNo, MapCode as a ushort, each MapCode and Name once, four columns; and every value
## on the ecoregions map must have a row (InputGrid.cs:49-57).

test_that("an ecoregion is active where Active reads y or yes, in any case", {
  eco <- withr::local_tempfile(fileext = ".txt")
  writeLines(
    c(
      'LandisData  "Ecoregions"',
      "Y 1 a x",
      "yes 2 b x",
      "N 3 c x",
      "- 4 d x",
      "No 5 e x",
      "yes 1,000 f x",
      "no 7 NA x"
    ),
    eco
  )
  expect_equal(
    .landis_ecoregion_table(eco),
    stats::setNames(c(TRUE, TRUE, FALSE, FALSE, FALSE, TRUE, FALSE), c(letters[1:6], "NA"))
  )
  expect_equal(.landis_active_codes(eco), c(1, 2, 1000))
})

test_that("map codes are read as LANDIS-II reads a ushort", {
  expect_equal(
    .landis_map_code(c("1", "+13", "1,000", "-0", "65535", "65536", "4.0", "-1", "1e3", '"5"', NA)),
    c(1, 13, 1000, 0, 65535, NA, NA, NA, NA, NA, NA)
  )
})

test_that("the ecoregions file is checked as LANDIS-II reads it", {
  skip_if_not_installed("terra")
  dir <- local_landis_scenario()
  eco <- fs::path(dir, "ecoregions.txt")
  writeLines(
    c(
      readLines(eco),
      "   true    3     eco3   third",
      "   no      4.0   eco4   fourth",
      "   no      70000 eco5   fifth",
      "   no      1     eco6   sixth",
      "   no      6     eco1   again",
      '   no      7     ""     blank',
      "   no      8     eco8",
      "   no      9     eco9   two words",
      "   no      10    eco10  note  << a comment",
      "   No      1,1   eco11  thousands",
      "   -       12    eco12  dash",
      "   N       +13   eco13  sign",
      '   "no"    14    eco14  quoted',
      '   no      "15"  eco15  quoted',
      "   << a line that is all comment",
      "   no      16    eco16  first<<note x",
      '   no      17    eco17  "a >> b"',
      "   no      18    eco18  desc >> note",
      "   no      19    NA     first",
      "   no      20    NA     second"
    ),
    eco
  )
  pre <- "ecoregions.txt: "
  expect_setequal(
    validate_landis_scenario(dir, error = FALSE),
    paste0(
      pre,
      c(
        'Active must be yes, y, no, n or -: eco3 (true), eco14 ("no")',
        'MapCode must be a whole number from 0 to 65535: eco4 (4.0), eco5 (70000), eco15 ("15")',
        "MapCode is duplicated: 1",
        "Name is duplicated: eco1, NA",
        'Name must not be blank: no 7 "" blank',
        "rows with fewer than 4 columns (Active, MapCode, Name, Description): no 8 eco8",
        paste0(
          "words after the Description column (quote a Description that has spaces): ",
          "no 9 eco9 two words, no 18 eco18 desc >> note"
        )
      )
    )
  )
})

test_that("an ecoregions row with a quote and no end quote is caught", {
  skip_if_not_installed("terra")
  dir <- local_landis_scenario()
  eco <- fs::path(dir, "ecoregions.txt")
  writeLines(c(readLines(eco), '   no      3     eco3   "third'), eco)

  expect <- 'ecoregions.txt: quoted values with no end quote: no 3 eco3 "third'
  expect_equal(validate_landis_scenario(dir, error = FALSE), expect)
  ## R's warning for an open quote is translated, so it cannot be what finds one
  withr::local_language("fr")
  expect_no_warning(problems <- validate_landis_scenario(dir, error = FALSE))
  expect_equal(problems, expect)
})

test_that("an ecoregions file with bytes that are not UTF-8 is still checked", {
  eco <- withr::local_tempfile(fileext = ".txt")
  latin1 <- as.raw(c(0xc9, 0x72, 0x61, 0x62, 0x6c, 0x65))
  writeBin(
    c(
      charToRaw('LandisData "Ecoregions"\n   yes 1 eco1 '),
      latin1,
      charToRaw("\n   yes 1 eco2 x\n")
    ),
    eco
  )
  refs <- data.frame(
    config = "scenario.txt",
    directive = "Ecoregions",
    value = "ecoregions.txt",
    abs = eco
  )
  expect_equal(
    .landis_check_ecoregions(refs, "scenario.txt"),
    "ecoregions.txt: MapCode is duplicated: 1"
  )
})

test_that("a scenario whose ecoregions file has bytes that are not UTF-8 validates", {
  skip_if_not_installed("terra")
  dir <- local_landis_scenario()
  latin1 <- as.raw(c(0xc9, 0x72, 0x61, 0x62, 0x6c, 0x65))
  con <- file(fs::path(dir, "ecoregions.txt"), open = "ab")
  writeBin(c(charToRaw("   no      3     eco3   "), latin1, charToRaw("\n")), con)
  close(con)

  expect_equal(validate_landis_scenario(dir, error = FALSE), character(0))
})

test_that("ecoregions map values are looked up as LANDIS-II reads them, modulo 65536", {
  skip_if_not_installed("terra")
  dir <- local_landis_scenario()
  m <- fs::path(dir, "ecoregions.tif")
  r <- terra::rast(m)
  v <- terra::values(r, mat = FALSE)
  v[v == 2] <- 65538
  v[which(v == 1)[[1L]]] <- 65539
  .landis_write_map(m, v, terra::nrow(r), terra::ncol(r), "INT4S")

  expect_equal(
    validate_landis_scenario(dir, error = FALSE),
    paste0(
      "ecoregions.txt: codes on the ecoregions map with no row (LANDIS-II stops with ",
      "\"Unknown map code for ecoregion\"): 65539 (read as 3)"
    )
  )
})

test_that("every code on the ecoregions map needs a row in the ecoregions file", {
  skip_if_not_installed("terra")
  dir <- local_landis_scenario()
  eco <- fs::path(dir, "ecoregions.txt")
  x <- readLines(eco)
  writeLines(x[!grepl("none", x)], eco)

  expect_equal(
    validate_landis_scenario(dir, error = FALSE),
    paste0(
      "ecoregions.txt: codes on the ecoregions map with no row (LANDIS-II stops with ",
      "\"Unknown map code for ecoregion\"): 0"
    )
  )
})

## --- the mirrored-map check -------------------------------------------------
##
## This is the check the whole exercise exists for. A vertically mirrored map has the right
## dimensions, the right values and the right totals, so nothing rejects it: LANDIS-II runs to
## completion with the vegetation displaced relative to the ecoregion, fire-region and topography
## maps. It cost a 25-generation Dynamic Fire calibration before landisutils 0.0.95 stopped
## producing one. Only per-cell content agreement finds it -- the file is north-up either way.

test_that("a vertically mirrored initial-communities map is caught", {
  skip_if_not_installed("terra")
  dir <- local_landis_scenario()
  ic <- fs::path(dir, "initial-communities.tif")

  r <- terra::rast(ic)
  terra::writeRaster(
    terra::flip(r, direction = "vertical"),
    ic,
    datatype = terra::datatype(r),
    overwrite = TRUE
  )

  problems <- validate_landis_scenario(dir, error = FALSE)
  expect_length(problems, 1L)
  expect_match(problems, "VERTICALLY MIRRORED")
  expect_match(problems, "initial-communities.tif", fixed = TRUE)
  expect_match(problems, "read_landis_raster", fixed = TRUE)
})

test_that("the orientation check exempts continuous maps", {
  skip_if_not_installed("terra")
  dir <- local_landis_scenario()
  slope <- fs::path(dir, "ground_slope.tif")

  ## Slope is legitimately 0 on active cells, so its non-zero mask is not a footprint and comparing
  ## it against the ecoregion mask is meaningless in EITHER orientation. Mirroring it must not be
  ## reported -- a false positive here would block every valid scenario.
  r <- terra::rast(slope)
  terra::writeRaster(
    terra::flip(r, direction = "vertical"),
    slope,
    datatype = terra::datatype(r),
    overwrite = TRUE
  )

  expect_equal(validate_landis_scenario(dir, error = FALSE), character(0))
})

## --- pixel type, existence, geometry ----------------------------------------

test_that("a pixel type LANDIS-II cannot read is caught", {
  skip_if_not_installed("terra")
  dir <- local_landis_scenario()
  eco <- fs::path(dir, "ecoregions.tif")

  ## INT4U is the tempting choice for positive map codes and is exactly the one that aborts the run
  ## at extension-init time, with empty stderr on the R side.
  r <- terra::rast(eco)
  .landis_write_map(
    eco,
    terra::values(r, mat = FALSE),
    nr = terra::nrow(r),
    nc = terra::ncol(r),
    datatype = "INT4U"
  )

  problems <- validate_landis_scenario(dir, error = FALSE)
  expect_match(problems, "INT4U", all = FALSE)
  expect_match(problems, "landis_datatype", all = FALSE, fixed = TRUE)
})

test_that("input maps in formats other than GeoTIFF and IMAGINE are checked too", {
  skip_if_not_installed("terra")
  dir <- local_landis_scenario()
  cfg <- fs::path(dir, "biomass-succession.txt")

  eco <- terra::rast(fs::path(dir, "ecoregions.tif"))
  terra::writeRaster(
    eco,
    fs::path(dir, "some-map.bin"),
    filetype = "ENVI",
    datatype = "INT4U",
    overwrite = TRUE
  )
  writeLines(c(readLines(cfg), "SomeMap     some-map.bin", "OtherMap    missing-map.gis"), cfg)

  problems <- validate_landis_scenario(dir, error = FALSE)
  expect_match(problems, "[SomeMap]: pixel type INT4U", all = FALSE, fixed = TRUE)
  expect_match(problems, "[OtherMap]: file not found: missing-map.gis", all = FALSE, fixed = TRUE)
})

test_that("missing and empty input files are caught", {
  skip_if_not_installed("terra")
  dir <- local_landis_scenario()
  fs::file_delete(fs::path(dir, "species.txt"))
  writeLines(character(0), fs::path(dir, "ecoregions.txt"))

  problems <- validate_landis_scenario(dir, error = FALSE)
  expect_match(problems, "file not found: species.txt", all = FALSE, fixed = TRUE)
  expect_match(problems, "file is empty: ecoregions.txt", all = FALSE, fixed = TRUE)
})

test_that("a map whose dimensions differ from the ecoregions map is caught", {
  skip_if_not_installed("terra")
  dir <- local_landis_scenario()
  ic <- fs::path(dir, "initial-communities.tif")
  .landis_write_map(ic, rep(c(1L, 2L, 3L), length.out = 12L), nr = 4L, nc = 3L)

  problems <- validate_landis_scenario(dir, error = FALSE)
  expect_match(problems, "map is 4x3 but the ecoregions map is 6x5", all = FALSE, fixed = TRUE)
})

test_that("files LANDIS-II writes are not reported as missing inputs", {
  skip_if_not_installed("terra")
  dir <- local_landis_scenario()

  ## fire/dynamic-fire-event-log.csv is in output_manifest.txt and does not exist yet; a
  ## `{timestep}` template names a file per output step. Neither is an input.
  writeLines(
    c(
      readLines(fs::path(dir, "biomass-succession.txt")),
      "MapNames    biomass/{species}-{timestep}.tif",
      "LogFile     biomass-succession-log.csv"
    ),
    fs::path(dir, "biomass-succession.txt")
  )

  expect_equal(validate_landis_scenario(dir, error = FALSE), character(0))
})

test_that("output maps LANDIS-II cannot create are caught", {
  skip_if_not_installed("terra")
  dir <- local_landis_scenario()

  ## The core creates output maps only for seven extensions, matched case-sensitively; input maps
  ## open by content, so `.tiff` is fine for an input.
  writeLines(
    c(
      readLines(fs::path(dir, "biomass-succession.txt")),
      "MapNames    biomass/{species}-{timestep}.tiff",
      "BiomassMaps biomass/total-{timestep}.TIF",
      "MapFileNames biomass/age-{timestep}.img",
      "LogFile     biomass-succession-log.csv"
    ),
    fs::path(dir, "biomass-succession.txt")
  )

  problems <- validate_landis_scenario(dir, error = FALSE)
  expect_length(problems, 2L)
  expect_match(
    problems[1],
    "[MapNames]: output map biomass/{species}-{timestep}.tiff",
    fixed = TRUE
  )
  expect_match(problems[2], "[BiomassMaps]: output map biomass/total-{timestep}.TIF", fixed = TRUE)
  expect_match(problems, ".bin, .bmp, .gis, .img, .ingr, .tif or .vrt", fixed = TRUE)
})

test_that("NECN output map names, which NECN never uses, are neither inputs nor checked outputs", {
  skip_if_not_installed("terra")
  dir <- local_landis_scenario()
  ## NECN writes its maps to fixed paths and ignores these names (Extension-NECN-Succession@2b3aa3e,
  ## src/Outputs.cs:591-720), so any one word is fine and none names a file to look for.
  writeLines(
    c(
      readLines(fs::path(dir, "biomass-succession.txt")),
      "ANPPMapName    anpp.tif",
      "ANPPMapFrequency    10",
      "TotalCMapName    totalc-{timestep}.asc",
      "TotalCMapFrequency    10"
    ),
    fs::path(dir, "biomass-succession.txt")
  )

  expect_equal(validate_landis_scenario(dir, error = FALSE), character(0))
})

## --- initial communities ----------------------------------------------------

test_that("unresolved initial-communities map codes are caught, but one empty community is not", {
  skip_if_not_installed("terra")
  dir <- local_landis_scenario()
  csv <- fs::path(dir, "initial-communities.csv")
  d <- data.table::fread(csv)

  ## dedup_community_snapshot() assigns ONE shared code to active cells that have no cohorts, and
  ## that code deliberately has no CSV rows. Dropping a single code must therefore be tolerated.
  data.table::fwrite(d[d$MapCode != 3L, ], csv)
  expect_equal(validate_landis_scenario(dir, error = FALSE), character(0))

  ## two unresolved codes is a genuinely incomplete CSV: LANDIS-II aborts with "Unknown map code"
  data.table::fwrite(d[d$MapCode == 1L, ], csv)
  problems <- validate_landis_scenario(dir, error = FALSE)
  expect_match(problems, "Unknown map code", all = FALSE, fixed = TRUE)
})

test_that("an oversized initial-communities CSV is caught", {
  skip_if_not_installed("terra")
  dir <- local_landis_scenario()

  ## the real case was a 1.5 GB per-pixel snapshot that exhausted the container's --memory inside
  ## the parser; the threshold is an argument so the test needn't write anything large
  problems <- validate_landis_scenario(dir, error = FALSE, max_ic_csv_mb = 0)
  expect_match(problems, "dedup_community_snapshot", all = FALSE, fixed = TRUE)
})

## --- per-extension contracts ------------------------------------------------
##
## These read the written configuration rather than the R6 object that produced it, because the
## Dynamic Fire calibration patches dynamic-fire.txt after the writer has run.

test_that("non-dyadic season proportions are caught", {
  skip_if_not_installed("terra")
  dir <- local_landis_scenario()
  fire <- fs::path(dir, "dynamic-fire.txt")

  ## 0.1 + 0.2 + 0.7 sums to 1 in double but not in the single precision the parser uses, so the
  ## run aborts with "Season Probabilities don't add to 1.0"
  writeLines(
    sub(
      "^Spring(.*)0\\.25",
      "Spring\\10.10",
      sub(
        "^Summer(.*)0\\.50",
        "Summer\\10.20",
        sub("^Fall(.*)0\\.25", "Fall\\10.70", readLines(fire))
      )
    ),
    fire
  )

  problems <- validate_landis_scenario(dir, error = FALSE)
  expect_match(problems, "not dyadic fractions", all = FALSE)
  expect_match(problems, "insertSeasonTable", all = FALSE, fixed = TRUE)
})

test_that("a fire-regions map that does not cover the core active mask is caught", {
  skip_if_not_installed("terra")
  dir <- local_landis_scenario()
  f <- fs::path(dir, "fire-ecoregions.tif")

  ## one active cell left without a fire region: LANDIS-II reads the raw 0, finds no matching row in
  ## the fire-size table and aborts with "Unknown map code"
  r <- terra::rast(f)
  v <- terra::values(r, mat = FALSE)
  v[which(v > 0)[[1L]]] <- 0L
  .landis_write_map(f, v, nr = terra::nrow(r), nc = terra::ncol(r))

  problems <- validate_landis_scenario(dir, error = FALSE)
  expect_match(problems, "1 cell\\(s\\) are active in the ecoregions map", all = FALSE)
  expect_match(problems, "Unknown map code", all = FALSE, fixed = TRUE)
})

## Replace the FireSizes rows of the fixture's dynamic-fire.txt with `rows`.
.set_fire_sizes <- function(dir, rows) {
  f <- fs::path(dir, "dynamic-fire.txt")
  x <- readLines(f)
  at <- grep("^1    fire1", x)
  writeLines(append(x[-at], rows, after = at - 1L), f)
}

test_that("a fire region where no fire size within Max can be drawn stops; a tight one warns", {
  skip_if_not_installed("terra")
  dir <- local_landis_scenario()
  row <- "1    fire1    4    0.1    %s    85    100    0.5    92    120    0.5    120    120    0.5    2    %s"
  ## fire2 is in the table but not on the map, so it never ignites
  off_map <- "2    fire2    4    0.1    0    85    100    0.5    92    120    0.5    120    120    0.5    2    0.5"

  .set_fire_sizes(dir, c(sprintf(row, 0, 0.5), off_map))
  expect_match(
    validate_landis_scenario(dir, error = FALSE),
    paste0(
      "dynamic-fire.txt [FireSizesTable]: fire regions where a size of Max or less is drawn less ",
      "than once in 1e9 tries, so the run hangs at their first fire: fire1 (Max 0)"
    ),
    all = FALSE,
    fixed = TRUE
  )

  ## exp(4 + 0.1 z) <= 33 for z <= -5.03: about 1 draw in 4 million
  .set_fire_sizes(dir, c(sprintf(row, 33, 0.5), off_map))
  expect_warning(
    problems <- validate_landis_scenario(dir, error = FALSE),
    "less than once in a million tries, so each fire there takes that many draws: fire1 (Max 33)",
    fixed = TRUE
  )
  expect_identical(problems, character(0))

  .set_fire_sizes(dir, c(sprintf(row, 0, 0), off_map))
  expect_identical(validate_landis_scenario(dir, error = FALSE), character(0))
})

test_that("fire-map codes with no FireSizes row are caught", {
  skip_if_not_installed("terra")
  dir <- local_landis_scenario()
  .set_fire_sizes(
    dir,
    "3    fire3    4    0.1    50    85    100    0.5    92    120    0.5    120    120    0.5    2    0.5"
  )
  expect_match(
    validate_landis_scenario(dir, error = FALSE),
    paste0(
      "dynamic-fire.txt [InitialFireEcoregionsMap]: codes on active cells with no FireSizesTable ",
      "row (LANDIS-II stops with \"Unknown map code\"): 1"
    ),
    all = FALSE,
    fixed = TRUE
  )
})

test_that("FireSizesTable rows without 16 values stop; a row with a << comment is not counted", {
  skip_if_not_installed("terra")
  dir <- local_landis_scenario()
  row <- "%d    fire%d    4    0.1    50    85    100    0.5    92    120    0.5    120    120    0.5    2"
  .set_fire_sizes(dir, paste(sprintf(row, 1L, 1L), "0.5    << the first Core8 row"))
  expect_identical(validate_landis_scenario(dir, error = FALSE), character(0))

  .set_fire_sizes(dir, c(sprintf(row, 1L, 1L), paste(sprintf(row, 2L, 2L), "0.5    1")))
  expect_match(
    validate_landis_scenario(dir, error = FALSE),
    paste0(
      "dynamic-fire.txt [FireSizesTable]: rows without 16 values, which Dynamic Fire stops on: ",
      "row 1 (15 values), row 2 (17 values)"
    ),
    all = FALSE,
    fixed = TRUE
  )
})

test_that("an empty FireSizesTable leaves every fire-map code without a row", {
  skip_if_not_installed("terra")
  dir <- local_landis_scenario()
  .set_fire_sizes(dir, character(0))
  expect_match(
    validate_landis_scenario(dir, error = FALSE),
    paste0(
      "dynamic-fire.txt [InitialFireEcoregionsMap]: codes on active cells with no FireSizesTable ",
      "row (LANDIS-II stops with \"Unknown map code\"): 1"
    ),
    all = FALSE,
    fixed = TRUE
  )
})

test_that("BuildUpIndex and InitialFireEcoregionsMap must be given a value", {
  skip_if_not_installed("terra")
  for (d in c("InitialFireEcoregionsMap", "BuildUpIndex")) {
    for (fn in list(
      function(x) sub(paste0("^", d, " .*"), d, x),
      function(x) sub(paste0("^", d, " .*"), paste0(d, "    "), x),
      function(x) x[!startsWith(x, d)]
    )) {
      dir <- local_landis_scenario()
      f <- fs::path(dir, "dynamic-fire.txt")
      writeLines(fn(readLines(f)), f)
      problems <- validate_landis_scenario(dir, error = FALSE)
      expect_match(
        problems,
        paste0("dynamic-fire.txt [", d, "]: no value given, which Dynamic Fire stops on"),
        all = FALSE,
        fixed = TRUE
      )
      expect_no_match(problems, "FireSizesTable")
      expect_no_match(problems, "must be yes")
    }
  }
  ## LANDIS-II cuts the line at <<, so a BuildUpIndex holding only a comment has no value
  dir <- local_landis_scenario()
  f <- fs::path(dir, "dynamic-fire.txt")
  writeLines(sub("^BuildUpIndex .*", "BuildUpIndex    << on", readLines(f)), f)
  expect_identical(
    validate_landis_scenario(dir, error = FALSE),
    "dynamic-fire.txt [BuildUpIndex]: no value given, which Dynamic Fire stops on"
  )
})

test_that("a fire map that is also the ecoregions map has its codes checked", {
  skip_if_not_installed("terra")
  dir <- local_landis_scenario()
  f <- fs::path(dir, "dynamic-fire.txt")
  x <- readLines(f)
  writeLines(sub("fire-ecoregions\\.tif$", "ecoregions.tif", x), f)
  expect_match(
    validate_landis_scenario(dir, error = FALSE),
    paste0(
      "dynamic-fire.txt [InitialFireEcoregionsMap]: codes on active cells with no FireSizesTable ",
      "row (LANDIS-II stops with \"Unknown map code\"): 2"
    ),
    all = FALSE,
    fixed = TRUE
  )
})

test_that("without an ecoregions map, fire-map codes are checked on every non-zero cell", {
  skip_if_not_installed("terra")
  dir <- local_landis_scenario()
  f <- fs::path(dir, "scenario.txt")
  writeLines(grep("^EcoregionsMap", readLines(f), value = TRUE, invert = TRUE), f)
  .set_fire_sizes(
    dir,
    "3    fire3    4    0.1    50    85    100    0.5    92    120    0.5    120    120    0.5    2    0.5"
  )
  expect_message(
    problems <- validate_landis_scenario(dir, error = FALSE),
    "no readable ecoregions map"
  )
  expect_match(
    problems,
    "dynamic-fire.txt [InitialFireEcoregionsMap]: codes on active cells with no FireSizesTable",
    all = FALSE,
    fixed = TRUE
  )
})

test_that("a fire map of another size or that cannot be read is reported once", {
  skip_if_not_installed("terra")
  dir <- local_landis_scenario()
  f <- fs::path(dir, "fire-ecoregions.tif")
  .landis_write_map(f, ifelse(as.vector(t(.landis_test_mask(7L, 5L))), 1L, 0L), 7L, 5L)
  problems <- validate_landis_scenario(dir, error = FALSE)
  expect_match(problems, "map is 7x5 but the ecoregions map is 6x5", all = FALSE, fixed = TRUE)
  expect_no_match(problems, "codes on active cells")

  writeLines("not a map", f)
  problems <- validate_landis_scenario(dir, error = FALSE)
  expect_match(problems, "cannot read map: fire-ecoregions.tif", all = FALSE, fixed = TRUE)
  expect_no_match(problems, "codes on active cells")
})

## Insert `lines` into the fixture's dynamic-fire.txt before the line matching `before`.
.add_fire_lines <- function(dir, lines, before = "^GroundSlopeFile") {
  f <- fs::path(dir, "dynamic-fire.txt")
  x <- readLines(f)
  writeLines(append(x, lines, after = grep(before, x)[[1L]] - 1L), f)
}

test_that("slope and azimuth values Dynamic Fire rejects on active cells are caught", {
  skip_if_not_installed("terra")
  dir <- local_landis_scenario()
  nr <- 6L
  nc <- 5L
  active <- as.vector(t(.landis_test_mask(nr, nc)))
  ## a negative slope and an azimuth above 360, on active cells only; inactive cells are not read
  slope <- ifelse(active, 5L, -9L)
  slope[which(active)[[2L]]] <- -3L
  ## LANDIS-II ignores the NoData flag, so it reads a NoData cell as its stored -32768
  slope[which(active)[[4L]]] <- NA
  .landis_write_map(fs::path(dir, "ground_slope.tif"), slope, nr, nc, datatype = "INT2S")
  azimuth <- ifelse(active, 90L, 999L)
  azimuth[which(active)[[3L]]] <- 400L
  .landis_write_map(fs::path(dir, "azimuth.tif"), azimuth, nr, nc, datatype = "INT2S")
  .add_fire_lines(dir, "UphillSlopeAzimuthMap    azimuth.tif", before = "^SeasonTable")

  problems <- validate_landis_scenario(dir, error = FALSE)
  expect_match(
    problems,
    paste0(
      "dynamic-fire.txt [GroundSlopeFile]: values below 0 on active cells (Dynamic Fire stops ",
      "with \"Ground Slope invalid map code\"): -32768, -3"
    ),
    all = FALSE,
    fixed = TRUE
  )
  expect_match(
    problems,
    "dynamic-fire.txt [UphillSlopeAzimuthMap]: values outside 0 to 360 on active cells",
    all = FALSE,
    fixed = TRUE
  )
  expect_no_match(problems, "999", fixed = TRUE)
})

test_that("a dynamic fire map with codes outside the FireSizes table is caught", {
  skip_if_not_installed("terra")
  dir <- local_landis_scenario()
  nr <- 6L
  nc <- 5L
  fire <- ifelse(as.vector(t(.landis_test_mask(nr, nc))), 5L, 0L)
  .landis_write_map(fs::path(dir, "fire-eco-2.tif"), fire, nr, nc)
  .add_fire_lines(dir, c("DynamicEcoregionTable", "2    fire-eco-2.tif", ""))

  expect_match(
    validate_landis_scenario(dir, error = FALSE),
    paste0(
      "dynamic-fire.txt [DynamicEcoregionTable]: fire-eco-2.tif: codes on active cells with no ",
      "FireSizesTable row (LANDIS-II stops with \"Unknown map code\"): 5"
    ),
    all = FALSE,
    fixed = TRUE
  )
})

test_that("dynamic files in years Dynamic Fire never reaches warn and are not read", {
  skip_if_not_installed("terra")
  dir <- local_landis_scenario()
  nr <- 6L
  nc <- 5L
  ## code 5 has no FireSizes row, but neither year is reached, so the map is never read
  fire <- ifelse(as.vector(t(.landis_test_mask(nr, nc))), 5L, 0L)
  .landis_write_map(fs::path(dir, "fire-eco-3.tif"), fire, nr, nc)
  .landis_write_map(fs::path(dir, "fire-eco-12.tif"), fire, nr, nc)
  f <- fs::path(dir, "dynamic-fire.txt")
  writeLines(sub("^Timestep    1$", "Timestep    2", readLines(f)), f)
  .add_fire_lines(
    dir,
    c("DynamicEcoregionTable", "3    fire-eco-3.tif", "12    fire-eco-12.tif", "")
  )

  expect_warning(
    problems <- validate_landis_scenario(dir, error = FALSE),
    paste0(
      "dynamic-fire.txt [DynamicEcoregionTable]: years Dynamic Fire never reaches (Timestep 2, ",
      "Duration 10), so their files are never read: 3, 12"
    ),
    fixed = TRUE
  )
  expect_identical(problems, character(0))
})

test_that("a fire region with code 0 is a fire region to Dynamic Fire", {
  skip_if_not_installed("terra")
  dir <- local_landis_scenario()
  nr <- 6L
  nc <- 5L
  active <- as.vector(t(.landis_test_mask(nr, nc)))
  fire <- ifelse(active, 1L, 0L)
  fire[which(active)[[1L]]] <- 0L
  .landis_write_map(fs::path(dir, "fire-ecoregions.tif"), fire, nr, nc)
  ## an active cell of code 0 with no row: reported once, as a cell with no fire region
  problems <- validate_landis_scenario(dir, error = FALSE)
  expect_match(problems, "1 cell(s) are active in the ecoregions map", all = FALSE, fixed = TRUE)
  expect_no_match(problems, "no FireSizesTable row", fixed = TRUE)

  ## Dynamic Fire reads code 0 on an active cell as a region when the table lists it
  ## (FireRegions.cs:36-52)
  .set_fire_sizes(
    dir,
    c(
      "0    fire0    4    0.1    50    85    100    0.5    92    120    0.5    120    120    0.5    2    0.5",
      "1    fire1    4    0.1    50    85    100    0.5    92    120    0.5    120    120    0.5    2    0.5"
    )
  )
  expect_identical(validate_landis_scenario(dir, error = FALSE), character(0))

  ## and a dynamic map with 0 on an active cell needs that row too
  dir <- local_landis_scenario()
  .landis_write_map(fs::path(dir, "fire-eco-2.tif"), fire, nr, nc)
  .add_fire_lines(dir, c("DynamicEcoregionTable", "2    fire-eco-2.tif", ""))
  expect_match(
    validate_landis_scenario(dir, error = FALSE),
    paste0(
      "dynamic-fire.txt [DynamicEcoregionTable]: fire-eco-2.tif: codes on active cells with no ",
      "FireSizesTable row (LANDIS-II stops with \"Unknown map code\"): 0"
    ),
    all = FALSE,
    fixed = TRUE
  )
})

## Swap the fixture's Dynamic Fire and Dynamic Fuels for an Original Fire laid out as the Core8 input
## (testings/Core8.0-OriginalFire5.0/original-fire.txt, Extension-Base-Fire@59a3f9a): its regions,
## curves and damage table, its fire map `ecoregions.tif` (codes 1 and 2 on active cells), and
## `lines` inserted before FuelCurveTable. `regions` replaces the region rows.
.add_original_fire <- function(
  dir,
  lines = character(0),
  regions = c(
    "    eco1       1    100    4    400    0.001    100",
    "    eco2       2    200    6    600    0.001     50"
  )
) {
  writeLines(
    c(
      'LandisData  "Original Fire"',
      "Timestep  5",
      "Species_CSV_File  original-fire-species.csv",
      regions,
      "InitialFireRegionsMap    ecoregions.tif",
      lines,
      "FuelCurveTable",
      "    eco1       10   20   50   70   120",
      "    eco2        5   15   20   -1    -1",
      "WindCurveTable",
      "    eco1       -1   -1    1   10   20",
      "    eco2        1    5   15   20   30",
      "FireDamageTable",
      "     20%               -2",
      "     50%               -1",
      "     85%                0",
      "    100%                1",
      "MapNames    fire/original-fire-severity-{timestep}.tif",
      "LogFile    fire/original-fire-log.csv",
      "SummaryLogFile    fire/original-fire-summary-log.csv"
    ),
    fs::path(dir, "original-fire.txt")
  )
  writeLines(
    c("SpeciesCode,FireTolerance", "abiebals,1", "picemari,2", "pinubank,3"),
    fs::path(dir, "original-fire-species.csv")
  )
  ## a second call rewrites the config only
  scen <- fs::path(dir, "scenario.txt")
  s <- readLines(scen)
  at <- grep("Dynamic Fire System|Dynamic Fuel System", s)
  if (length(at) > 0L) {
    s[[at[[1L]]]] <- '   "Original Fire"    original-fire.txt'
    writeLines(s[-at[-1L]], scen)
  }
  manifest <- fs::path(dir, "output_manifest.txt")
  writeLines(
    union(
      readLines(manifest),
      c("fire/original-fire-log.csv", "fire/original-fire-summary-log.csv")
    ),
    manifest
  )
  invisible(dir)
}

test_that("an Original Fire scenario laid out as Core8 validates", {
  skip_if_not_installed("terra")
  dir <- .add_original_fire(local_landis_scenario())
  expect_no_warning(problems <- validate_landis_scenario(dir, error = FALSE))
  expect_identical(problems, character(0))
})

test_that("Original Fire's Species_CSV_File and InitialFireRegionsMap must be given a value", {
  skip_if_not_installed("terra")
  for (d in c("Species_CSV_File", "InitialFireRegionsMap")) {
    dir <- .add_original_fire(local_landis_scenario())
    f <- fs::path(dir, "original-fire.txt")
    writeLines(sub(paste0("^", d, " .*"), d, readLines(f)), f)
    problems <- validate_landis_scenario(dir, error = FALSE)
    expect_match(
      problems,
      paste0("original-fire.txt [", d, "]: no value given, which Original Fire stops on"),
      all = FALSE,
      fixed = TRUE
    )
    expect_no_match(problems, "MapCode", fixed = TRUE)
  }
})

test_that("an Original Fire species table must list core species once, with whole tolerances", {
  skip_if_not_installed("terra")
  dir <- .add_original_fire(local_landis_scenario())
  writeLines(
    c("SpeciesCode,FireTolerance", "abiebals,1", "picemari,1.5", "acerrubr,1"),
    fs::path(dir, "original-fire-species.csv")
  )
  expect_warning(
    problems <- validate_landis_scenario(dir, error = FALSE),
    "core species with no row, which Original Fire gives values of 0: pinubank",
    fixed = TRUE
  )
  at <- "original-fire.txt [Species_CSV_File]: "
  expect_match(
    problems,
    paste0(at, "not in the core species file: acerrubr"),
    all = FALSE,
    fixed = TRUE
  )
  expect_match(
    problems,
    paste0(at, "FireTolerance must be a whole number: picemari (1.5)"),
    all = FALSE,
    fixed = TRUE
  )
})

test_that("Original Fire map codes on active cells must be region MapCodes, 0 included", {
  skip_if_not_installed("terra")
  nr <- 6L
  nc <- 5L
  active <- as.vector(t(.landis_test_mask(nr, nc)))
  fire <- ifelse(active, 1L, 0L)
  fire[which(active)[1:2]] <- c(0L, 3L)
  dir <- .add_original_fire(local_landis_scenario())
  .landis_write_map(fs::path(dir, "fire-regions.tif"), fire, nr, nc)
  f <- fs::path(dir, "original-fire.txt")
  writeLines(sub("ecoregions.tif", "fire-regions.tif", readLines(f), fixed = TRUE), f)
  msg <- paste0(
    "codes on active cells that are no fire region's MapCode (Original Fire stops with ",
    "\"mapCode = <code>\"): "
  )
  expect_match(
    validate_landis_scenario(dir, error = FALSE),
    paste0("original-fire.txt [InitialFireRegionsMap]: ", msg, "0, 3"),
    all = FALSE,
    fixed = TRUE
  )

  ## a region with MapCode 0 takes the active cells of code 0
  .add_original_fire(
    dir,
    regions = c(
      "    eco0       0    100    4    400    0.001    100",
      "    eco1       1    100    4    400    0.001    100",
      "    eco3       3    200    6    600    0.001     50"
    )
  )
  writeLines(sub("ecoregions.tif", "fire-regions.tif", readLines(f), fixed = TRUE), f)
  expect_no_match(validate_landis_scenario(dir, error = FALSE), "no fire region's MapCode")
})

test_that("Original Fire dynamic maps are checked in the years it reads them", {
  skip_if_not_installed("terra")
  nr <- 6L
  nc <- 5L
  fire <- ifelse(as.vector(t(.landis_test_mask(nr, nc))), 4L, 0L)
  dir <- local_landis_scenario()
  .landis_write_map(fs::path(dir, "fire-regions-5.tif"), fire, nr, nc)
  ## year 20 is the Core8 row, beyond the fixture's Duration of 10
  .add_original_fire(
    dir,
    c(
      "DynamicFireRegionTable    << Optional",
      "   5    fire-regions-5.tif",
      "   20    ecoregions.tif    << Optional"
    )
  )
  expect_warning(
    problems <- validate_landis_scenario(dir, error = FALSE),
    paste0(
      "original-fire.txt [DynamicFireRegionTable]: years Original Fire never reaches (Timestep 5, ",
      "Duration 10), so their files are never read: 20"
    ),
    fixed = TRUE
  )
  expect_identical(
    problems,
    paste0(
      "original-fire.txt [DynamicFireRegionTable]: fire-regions-5.tif: codes on active cells that ",
      "are no fire region's MapCode (Original Fire stops with \"mapCode = <code>\"): 4"
    )
  )
})

test_that("fuel types Dynamic Fire's table lacks warn", {
  skip_if_not_installed("terra")
  dir <- local_landis_scenario()
  f <- fs::path(dir, "dynamic-fire.txt")
  ## Dynamic Fuels assigns 2 and 3 (fixture FuelTypes) and converts to 4; the fire region opens to 16
  .set_fire_sizes(
    dir,
    "1    fire1    4    0.1    50    85    100    0.5    92    120    0.5    120    120    0.5    16    0.5"
  )
  writeLines(
    c(
      readLines(f),
      "FuelTypeTable",
      "2    Conifer    C2    1    110    0.0282    1.5    0.7    64    1.321    3",
      "",
      "SeverityCalibrationFactor    1"
    ),
    f
  )
  fuels <- fs::path(dir, "dynamic-fuels.txt")
  writeLines(
    c(readLines(fuels), "DisturbanceConversionTable", "4    20    FireSeverity5", ""),
    fuels
  )

  w <- character(0)
  problems <- withCallingHandlers(
    validate_landis_scenario(dir, error = FALSE),
    warning = function(cnd) {
      w <<- c(w, conditionMessage(cnd))
      invokeRestart("muffleWarning")
    }
  )
  expect_identical(problems, character(0))
  expect_match(
    w,
    paste0(
      "dynamic-fire.txt [FuelTypeTable]: fuel types dynamic-fuels.txt assigns that the table lacks ",
      "(Dynamic Fire gives such a site no fuel, or its region's OpenFuelIndex): 3, 4"
    ),
    all = FALSE,
    fixed = TRUE
  )
  expect_match(
    w,
    "dynamic-fire.txt [FuelTypeTable]: OpenFuelIndex values the table lacks (a fuel that never ignites): 16",
    all = FALSE,
    fixed = TRUE
  )
})

## Replace the rows of a weather database in the fixture, under the Core8 header.
.set_fire_weather <- function(dir, rows, file = "dynamic-fire-weather.csv") {
  writeLines(c("FFMC,BUI,WSV,WindDir,FWIBin,Season,Ecoregion", rows), fs::path(dir, file))
}

test_that("weather rows Dynamic Fire reads must be in range; rows it never reads are not checked", {
  skip_if_not_installed("terra")
  dir <- local_landis_scenario()
  .set_fire_weather(
    dir,
    c(
      ## fire1 has Spring rows of its own, so the All row is not read in Spring
      "82.75,5.25,48.0,250,1,Spring,fire1",
      "82.75,5.25,-1.0,250,1,Spring,All",
      ## it has no Summer rows, so the All ones are read; names match ignoring case
      "90.43,23.11,32.0,361,6,SUMMER,all",
      "100.5,33.54,10.0,50.5,2,Fall,FIRE1",
      ## a season Dynamic Fire does not have, and a region not in the FireSizes table
      "82.75,-5.0,48.0,250,1,Winter,All",
      "82.75,-5.0,48.0,250,1,Spring,fire9"
    )
  )

  problems <- validate_landis_scenario(dir, error = FALSE)
  at <- "dynamic-fire.txt [InitialWeatherDatabase]: "
  expect_match(
    problems,
    paste0(at, "WindDir must be a whole number from 0 to 360: row 3 (361), row 4 (50.5)"),
    all = FALSE,
    fixed = TRUE
  )
  expect_match(
    problems,
    paste0(at, "FWIBin must be a whole number from 1 to 5: row 3 (6)"),
    all = FALSE,
    fixed = TRUE
  )
  expect_match(
    problems,
    paste0(
      at,
      "FFMC above 100, where Dynamic Fire stops (the scale runs to 101; cap it with ",
      "pmin(FFMC, 100)): row 4 (100.5)"
    ),
    all = FALSE,
    fixed = TRUE
  )
  expect_no_match(problems, "WSV|BUI")
})

test_that("a weather value its column cannot store stops, in any row", {
  skip_if_not_installed("terra")
  dir <- local_landis_scenario()
  ## the first 5 rows type WSV as whole numbers and BUI as numbers; fire9 is no fire region, so its
  ## rows are never read, but they are still stored
  .set_fire_weather(
    dir,
    c(
      "82.75,5.25,48,250,1,Spring,All",
      "90.43,23.11,32,250,1,Summer,All",
      "88.05,33.54,10,50,2,Fall,All",
      "82.75,5.25,48,250,1,Spring,All",
      "82.75,5.25,48,250,1,Spring,All",
      "82.75,5.25,48.5,250,1,Spring,fire9",
      "82.75,NA,48,250,1,Spring,fire9"
    )
  )

  problems <- validate_landis_scenario(dir, error = FALSE)
  at <- "dynamic-fire.txt [InitialWeatherDatabase]: "
  expect_match(
    problems,
    paste0(
      at,
      "WSV is read as whole numbers, the type of its first 5 rows, so these cannot be stored: ",
      "row 6 (48.5)"
    ),
    all = FALSE,
    fixed = TRUE
  )
  expect_match(
    problems,
    paste0(
      at,
      "BUI is read as numbers, the type of its first 5 rows, so these cannot be stored: row 7 (NA)"
    ),
    all = FALSE,
    fixed = TRUE
  )
})

test_that("a fire region with fires needs weather rows in each season with fire", {
  skip_if_not_installed("terra")
  dir <- local_landis_scenario()
  fire1 <- "1    fire1    4    0.1    50    85    100    0.5    92    120    0.5    120    120    0.5    2    0.5"
  ## fire2 is in the table but not on the map; the parser checks it all the same
  fire2 <- "2    fire2    4    0.1    50    85    100    0.5    92    120    0.5    120    120    0.5    2    %s"
  .set_fire_sizes(dir, c(fire1, sprintf(fire2, 0.5)))
  ## no Fall rows for All: fire1 has its own, fire2 has none
  .set_fire_weather(
    dir,
    c(
      "82.75,5.25,48.0,250,1,Spring,All",
      "90.43,23.11,32.0,250,1,Summer,All",
      "88.05,33.54,10.0,50,2,Fall,fire1"
    )
  )

  expect_match(
    validate_landis_scenario(dir, error = FALSE),
    paste0(
      "dynamic-fire.txt [InitialWeatherDatabase]: fire regions and seasons with fire but no ",
      "weather rows of their own or All (Dynamic Fire stops with \"has fire probability > 0, but ",
      "0 weather records\"): fire2 in Fall"
    ),
    all = FALSE,
    fixed = TRUE
  )

  f <- fs::path(dir, "dynamic-fire.txt")
  x <- readLines(f)
  writeLines(sub("^2    fire2(.*)0\\.5$", "2    fire2\\10", x), f)
  expect_identical(validate_landis_scenario(dir, error = FALSE), character(0))

  x <- sub("^Spring    LeafOff    0.25", "Spring    LeafOff    0.50", x)
  x <- sub("^Fall      LeafOff    0.25", "Fall      LeafOff    0   ", x)
  writeLines(x, f)
  expect_identical(validate_landis_scenario(dir, error = FALSE), character(0))
})

test_that("a BUI that rounds to 0 warns where BuildUpIndex is yes", {
  skip_if_not_installed("terra")
  dir <- local_landis_scenario()
  .set_fire_weather(
    dir,
    c(
      "82.75,0.5,48.0,250,1,Spring,All",
      "90.43,23.11,32.0,250,1,Summer,All",
      "88.05,33.54,10.0,50,2,Fall,All"
    )
  )

  expect_warning(
    problems <- validate_landis_scenario(dir, error = FALSE),
    paste0(
      "dynamic-fire.txt [InitialWeatherDatabase]: BUI values that round to 0 where BuildUpIndex is ",
      "yes, so the build-up effect divides by 0 and fires in this weather spread at a rate of 0 or ",
      "NaN: row 1 (0.5)"
    ),
    fixed = TRUE
  )
  expect_identical(problems, character(0))

  f <- fs::path(dir, "dynamic-fire.txt")
  writeLines(sub("^BuildUpIndex    yes$", "BuildUpIndex    no", readLines(f)), f)
  expect_no_warning(problems <- validate_landis_scenario(dir, error = FALSE))
  expect_identical(problems, character(0))

  ## Dynamic Fire reads BuildUpIndex as a yes/no value (InputParameterParser.cs:73): `true` stops it
  writeLines(sub("^BuildUpIndex    no$", "BuildUpIndex    true", readLines(f)), f)
  expect_no_warning(problems <- validate_landis_scenario(dir, error = FALSE))
  expect_identical(
    problems,
    paste0(
      "dynamic-fire.txt: must be yes, y, no, n or - (Dynamic Fire stops on anything else): ",
      "BuildUpIndex (true)"
    )
  )
  ## it is read with its quotes, so a quoted yes stops it too
  writeLines(sub("^BuildUpIndex    true$", 'BuildUpIndex    "yes"', readLines(f)), f)
  expect_no_warning(problems <- validate_landis_scenario(dir, error = FALSE))
  expect_identical(
    problems,
    paste0(
      "dynamic-fire.txt: must be yes, y, no, n or - (Dynamic Fire stops on anything else): ",
      'BuildUpIndex ("yes")'
    )
  )
  ## and a << comment is cut off
  writeLines(sub('^BuildUpIndex    "yes"$', "BuildUpIndex    Y << on", readLines(f)), f)
  expect_warning(
    problems <- validate_landis_scenario(dir, error = FALSE),
    "BUI values that round to 0 where BuildUpIndex is yes",
    fixed = TRUE
  )
  expect_identical(problems, character(0))
})

test_that("each dynamic weather database Dynamic Fire reads is checked", {
  skip_if_not_installed("terra")
  dir <- local_landis_scenario()
  .set_fire_weather(
    dir,
    c("82.75,5.25,48.0,250,1,Spring,All", "90.43,23.11,32.0,250,1,Summer,All"),
    "weather-5.csv"
  )
  f <- fs::path(dir, "dynamic-fire.txt")
  writeLines(c(readLines(f), "DynamicWeatherTable", "5    weather-5.csv", ""), f)

  expect_match(
    validate_landis_scenario(dir, error = FALSE),
    paste0(
      "dynamic-fire.txt [DynamicWeatherTable]: weather-5.csv: fire regions and seasons with fire ",
      "but no weather rows of their own or All (Dynamic Fire stops with \"has fire probability > ",
      "0, but 0 weather records\"): fire1 in Fall"
    ),
    all = FALSE,
    fixed = TRUE
  )
})

test_that("a weather database without the columns Dynamic Fire reads stops", {
  skip_if_not_installed("terra")
  dir <- local_landis_scenario()
  f <- fs::path(dir, "dynamic-fire-weather.csv")
  at <- "dynamic-fire.txt [InitialWeatherDatabase]: "

  writeLines(c("BUI,WSV,WindDir,FWIBin,Season,Ecoregion", "5.25,48.0,250,1,Spring,All"), f)
  expect_match(
    validate_landis_scenario(dir, error = FALSE),
    paste0(at, "columns missing: FFMC"),
    all = FALSE,
    fixed = TRUE
  )

  ## the parser reads a blank first line as the header, so no column it selects on is there
  writeLines(c("", ""), f)
  expect_match(
    validate_landis_scenario(dir, error = FALSE),
    paste0(at, "columns missing: Ecoregion, Season, WSV, FFMC, BUI, WindDir, FWIBin"),
    all = FALSE,
    fixed = TRUE
  )

  writeLines(character(0), f)
  problems <- validate_landis_scenario(dir, error = FALSE)
  expect_match(problems, "file is empty: dynamic-fire-weather.csv", all = FALSE, fixed = TRUE)
  expect_no_match(problems, "columns missing")
})

test_that("a Dynamic Fire species table must list core species once, with whole tolerances", {
  skip_if_not_installed("terra")
  dir <- local_landis_scenario()
  writeLines(
    c(
      "SpeciesCode,FireTolerance",
      "abiebals,1",
      "abiebals,2",
      "picemari,1.5",
      "acerrubr,1",
      "pinubank,3"
    ),
    fs::path(dir, "dynamic-fire-species.csv")
  )

  problems <- validate_landis_scenario(dir, error = FALSE)
  at <- "dynamic-fire.txt [Species_CSV_File]: "
  expect_match(
    problems,
    paste0(at, "not in the core species file: acerrubr"),
    all = FALSE,
    fixed = TRUE
  )
  expect_match(problems, paste0(at, "species listed twice: abiebals"), all = FALSE, fixed = TRUE)
  expect_match(
    problems,
    paste0(at, "FireTolerance must be a whole number: picemari (1.5)"),
    all = FALSE,
    fixed = TRUE
  )
})

test_that("a core species missing from the Dynamic Fire species table warns", {
  skip_if_not_installed("terra")
  dir <- local_landis_scenario()
  writeLines(
    c("SpeciesCode,FireTolerance", "abiebals,1", "picemari,2"),
    fs::path(dir, "dynamic-fire-species.csv")
  )

  expect_warning(
    problems <- validate_landis_scenario(dir, error = FALSE),
    "core species with no row, which Dynamic Fire System gives values of 0: pinubank",
    fixed = TRUE
  )
  expect_identical(problems, character(0))
})

test_that("a modelled species with no fuel type is caught", {
  skip_if_not_installed("terra")
  dir <- local_landis_scenario()
  fuels <- fs::path(dir, "dynamic-fuels.txt")

  ## dropping a species from FuelTypes removes it from the fuels model silently -- nothing in the
  ## LANDIS-II logs says a species was left unparameterised
  writeLines(grep("pinubank", readLines(fuels), invert = TRUE, value = TRUE), fuels)

  problems <- validate_landis_scenario(dir, error = FALSE)
  expect_match(problems, "no fuel type", all = FALSE, fixed = TRUE)
  expect_match(problems, "pinubank", all = FALSE, fixed = TRUE)
})

## --- reporting --------------------------------------------------------------

test_that("validation reports every problem at once", {
  skip_if_not_installed("terra")
  dir <- local_landis_scenario()
  fs::file_delete(fs::path(dir, "species.txt"))
  writeLines(character(0), fs::path(dir, "ecoregions.txt"))

  ## a scenario with three defects should not cost three build cycles
  expect_gte(length(validate_landis_scenario(dir, error = FALSE)), 2L)
})

test_that("a missing scenario directory or scenario file is reported, not crashed on", {
  expect_match(
    validate_landis_scenario(fs::path(tempdir(), "no-such-dir"), error = FALSE),
    "scenario directory not found"
  )
  empty <- withr::local_tempdir()
  expect_match(validate_landis_scenario(empty, error = FALSE), "no scenario.txt", fixed = TRUE)
})

test_that("validate_landis_scenario() failure message lists the problems", {
  skip_if_not_installed("terra")
  dir <- local_landis_scenario()
  fs::file_delete(fs::path(dir, "species.txt"))

  expect_error(validate_landis_scenario(dir), "failed pre-flight validation")
  expect_error(validate_landis_scenario(dir), "species.txt", fixed = TRUE)
})

test_that("scenario builders validate by default and honour the opt-out", {
  skip_if_not_installed("terra")
  dir <- local_landis_scenario()
  fs::file_delete(fs::path(dir, "species.txt"))

  rebuild <- function(...) {
    write_landis_scenario_file(
      path = dir,
      duration = 10L,
      cell_length = 100L,
      species_file = fs::path(dir, "species.txt"),
      ecoregions_files = c(fs::path(dir, "ecoregions.txt"), fs::path(dir, "ecoregions.tif")),
      succession_ext_files = c("Biomass Succession" = fs::path(dir, "biomass-succession.txt")),
      ...
    )
  }
  ## species_file is gone: path_real() inside the writer fails before validation would run, so
  ## assert the opt-out plumbing on a scenario that is merely invalid, not unwritable
  fs::file_create(fs::path(dir, "species.txt"))
  writeLines(character(0), fs::path(dir, "ecoregions.txt"))

  expect_error(rebuild(), "failed pre-flight validation")
  expect_no_error(rebuild(validate = FALSE))

  withr::local_options(landisutils.validate_scenario = FALSE)
  expect_no_error(rebuild())
})

## --- raster formats other than GeoTIFF --------------------------------------
##
## LANDIS-II reads maps through GDAL and takes whatever GDAL opens. Restricting this to `.tif` did
## not merely skip a check: the ecoregions map went unfound, and the resulting complaint failed the
## whole scenario. That silently cut the integration harness from 9 scenarios to 2 -- with CI green
## throughout, because the harness dropped unbuildable scenarios and reported success on the rest.

test_that("an ERDAS IMAGINE (.img) scenario validates like a GeoTIFF one", {
  skip_if_not_installed("terra")
  dir <- withr::local_tempdir("test_img_")
  nr <- 4L
  nc <- 5L
  mask <- c(rep(TRUE, 12L), rep(FALSE, 8L))

  .landis_write_map(fs::path(dir, "ecoregion.img"), ifelse(mask, 1L, 0L), nr, nc)
  .landis_write_map(fs::path(dir, "initial-communities.img"), ifelse(mask, 2L, 0L), nr, nc)
  data.table::fwrite(
    data.frame(MapCode = 2L, SpeciesName = "abc", CohortAge = 10L, CohortBiomass = 5L),
    fs::path(dir, "initial-communities.csv")
  )
  writeLines(
    c('LandisData  "Ecoregions"', "  no 0 none x", "  yes 1 eco1 x"),
    fs::path(dir, "ecoregion.txt")
  )
  writeLines(c('LandisData  "Species"', "  abc 100"), fs::path(dir, "species.txt"))
  writeLines(
    c(
      'LandisData  "NECN Succession"',
      "Timestep 10",
      "InitialCommunities      initial-communities.csv",
      "InitialCommunitiesMap   initial-communities.img"
    ),
    fs::path(dir, "necn.txt")
  )
  write_landis_scenario_file(
    path = dir,
    duration = 10L,
    cell_length = 100L,
    species_file = fs::path(dir, "species.txt"),
    ecoregions_files = c(fs::path(dir, "ecoregion.txt"), fs::path(dir, "ecoregion.img")),
    succession_ext_files = c("NECN Succession" = fs::path(dir, "necn.txt")),
    validate = FALSE
  )

  expect_equal(validate_landis_scenario(dir, error = FALSE), character(0))
})

test_that("an unreadable ecoregions map is reported but does not fail the scenario", {
  skip_if_not_installed("terra")
  dir <- local_landis_scenario()
  ## a map this function cannot open is a gap in its own diagnostics, not proof the scenario is
  ## bad -- treating it as a failure is what broke the harness
  writeLines("not a raster", fs::path(dir, "ecoregions.tif"))

  problems <- validate_landis_scenario(dir, error = FALSE)
  expect_false(any(grepl("no readable ecoregions map", problems)))
  expect_match(problems, "cannot open map", all = FALSE)
})

test_that("a path under a not-yet-created output directory is not a missing input", {
  skip_if_not_installed("terra")
  dir <- local_landis_scenario()
  ## LANDIS-II creates its output tree at run time. An unlisted output directive
  ## (OutputsOfRoadNetworkMaps was one) previously failed the whole scenario and dropped it from
  ## the integration harness; the parent-directory rule is the backstop for the ones not enumerated.
  writeLines(
    c(
      readLines(fs::path(dir, "biomass-succession.txt")),
      "SomeUnlistedOutputDirective  output/disturbances/roads/roadNetwork.tif"
    ),
    fs::path(dir, "biomass-succession.txt")
  )

  expect_equal(validate_landis_scenario(dir, error = FALSE), character(0))
})

test_that("a genuinely missing input beside the scenario file is still caught", {
  skip_if_not_installed("terra")
  dir <- local_landis_scenario()
  ## the backstop must not swallow this: the parent directory (the scenario dir) exists
  writeLines(
    c(readLines(fs::path(dir, "biomass-succession.txt")), "SomeInput  definitely-absent.csv"),
    fs::path(dir, "biomass-succession.txt")
  )

  expect_match(
    validate_landis_scenario(dir, error = FALSE),
    "file not found: definitely-absent.csv",
    all = FALSE,
    fixed = TRUE
  )
})

test_that("row-less map codes on INACTIVE cells are not reported as missing communities", {
  skip_if_not_installed("terra")
  dir <- local_landis_scenario()

  ## Land-cover data preparation can write distinct non-vegetated land-cover codes -- herb, shrub,
  ## exposed land, water -- into the cells the ecoregion map calls inactive. None of them has CSV
  ## rows, because none of them is a community, and LANDIS-II never resolves a community for an
  ## inactive cell. Reading them as missing communities rejected production input that runs.
  eco <- terra::values(read_landis_raster(fs::path(dir, "ecoregions.tif")), mat = FALSE)
  eco[is.na(eco)] <- 0L
  ic_path <- fs::path(dir, "initial-communities.tif")
  ic <- terra::values(read_landis_raster(ic_path), mat = FALSE)
  ic[is.na(ic)] <- 0L

  inactive <- which(eco == 0L)
  expect_gt(length(inactive), 3L)
  ic[inactive] <- rep(c(6100L, 6200L, 7000L, 8000L), length.out = length(inactive))
  .landis_write_map(ic_path, ic, nr = 6L, nc = 5L)

  expect_equal(validate_landis_scenario(dir, error = FALSE), character(0))
})

test_that("row-less map codes on ACTIVE cells are still reported", {
  skip_if_not_installed("terra")
  dir <- local_landis_scenario()

  ## The guard that matters is unchanged: on an ACTIVE cell an unresolvable code is a genuinely
  ## missing community, and more than one of them means the CSV is incomplete.
  csv <- fs::path(dir, "initial-communities.csv")
  d <- data.table::fread(csv)
  data.table::fwrite(d[d$MapCode == 1L, ], csv)

  problems <- validate_landis_scenario(dir, error = FALSE)
  expect_match(problems, "Unknown map code", all = FALSE, fixed = TRUE)
})

## --- what the checks skip, and why --------------------------------------------

test_that("a scenario naming no input files validates, saying which checks it skipped", {
  dir <- withr::local_tempdir()
  writeLines(c("LandisData  \"Scenario\"", "Duration  10"), fs::path(dir, "scenario.txt"))
  expect_message(
    problems <- validate_landis_scenario(dir, error = FALSE),
    "no readable ecoregions map .* geometry and orientation checks skipped"
  )
  expect_identical(problems, character(0))
})

test_that("a missing ecoregions map is reported and the checks that need it are skipped", {
  skip_if_not_installed("terra")
  dir <- local_landis_scenario()
  fs::file_delete(fs::path(dir, "ecoregions.tif"))
  expect_message(
    problems <- validate_landis_scenario(dir, error = FALSE),
    "geometry and orientation checks skipped"
  )
  expect_match(problems, "\\[EcoregionsMap\\]: file not found: .*ecoregions\\.tif", all = FALSE)
})

test_that("a file listed in output_manifest.txt is not a missing input", {
  skip_if_not_installed("terra")
  dir <- local_landis_scenario()
  bs <- fs::path(dir, "biomass-succession.txt")
  writeLines(c(readLines(bs), "SomeInput  produced-later.csv"), bs)
  expect_match(
    validate_landis_scenario(dir, error = FALSE),
    "file not found: produced-later.csv",
    all = FALSE,
    fixed = TRUE
  )
  writeLines("produced-later.csv", fs::path(dir, "output_manifest.txt"))
  expect_equal(validate_landis_scenario(dir, error = FALSE), character(0))
})

test_that("a map that cannot be read is reported by the geometry check", {
  skip_if_not_installed("terra")
  dir <- local_landis_scenario()
  writeLines("not a raster", fs::path(dir, "ground_slope.tif"))
  expect_match(
    validate_landis_scenario(dir, error = FALSE),
    "[GroundSlopeFile]: cannot read map: ground_slope.tif",
    all = FALSE,
    fixed = TRUE
  )
})

test_that("the initial-communities check stops at a missing or unreadable input", {
  skip_if_not_installed("terra")
  dir <- local_landis_scenario()
  fs::file_delete(fs::path(dir, "initial-communities.csv"))
  problems <- validate_landis_scenario(dir, error = FALSE)
  expect_match(problems, "file not found: initial-communities.csv", all = FALSE, fixed = TRUE)
  expect_false(any(grepl("map code", problems, ignore.case = TRUE)))

  dir <- local_landis_scenario()
  writeLines("not a raster", fs::path(dir, "initial-communities.tif"))
  problems <- validate_landis_scenario(dir, error = FALSE)
  expect_match(problems, "cannot open map: initial-communities.tif", all = FALSE, fixed = TRUE)
  expect_false(any(grepl("map code", problems, ignore.case = TRUE)))
})

test_that("an initial-communities CSV without a MapCode column is caught", {
  skip_if_not_installed("terra")
  dir <- local_landis_scenario()
  data.table::fwrite(
    data.frame(Code = 1:3, SpeciesName = "abiebals"),
    fs::path(dir, "initial-communities.csv")
  )
  expect_match(
    validate_landis_scenario(dir, error = FALSE),
    "initial-communities CSV has no MapCode column: initial-communities.csv",
    all = FALSE,
    fixed = TRUE
  )
})

test_that("initial-communities CSV rows with no whole-number map code are caught", {
  skip_if_not_installed("terra")
  ## LANDIS-II reads the first line as the header and every later line as a row, a blank one
  ## included, and converts each map code to a whole number: an empty or text code stops the run,
  ## a fraction is rounded (Library-Initial-Community@5dc6dd2, CSVParser.cs:74-76, 170-182;
  ## DatasetParser.cs:100-103)
  dir <- local_landis_scenario()
  csv <- fs::path(dir, "initial-communities.csv")
  lines <- readLines(csv)
  writeLines(c(lines[1:2], "", lines[3:4], "  ", ",picemari,5,100", lines[5], "", ""), csv)
  pre <- paste0(
    "initial-communities CSV initial-communities.csv: blank lines or rows with no whole-number ",
    "map code, which LANDIS-II stops on or rounds: "
  )
  problems <- validate_landis_scenario(dir, error = FALSE)
  expect_contains(problems, paste0(pre, "3, 6, 7, 9, 10"))
  ## the other checks pass over those rows
  expect_no_match(problems, "species not in", fixed = TRUE)

  ## a blank first line is read as the header
  writeLines(c("", lines), csv)
  expect_contains(validate_landis_scenario(dir, error = FALSE), paste0(pre, "1"))

  ## a text code or a fraction, in a column read as text or as numbers
  writeLines(c(lines[1:2], "x,abiebals,10,500", "", "1.5,picemari,30,1200", lines[3:5]), csv)
  expect_contains(validate_landis_scenario(dir, error = FALSE), paste0(pre, "3, 4, 5"))
  writeLines(c(lines[1:2], "1.5,picemari,30,1200", lines[3:5]), csv)
  expect_contains(validate_landis_scenario(dir, error = FALSE), paste0(pre, "3"))

  writeLines(lines, csv)
  expect_no_match(validate_landis_scenario(dir, error = FALSE), "map code, which", fixed = TRUE)
})

test_that("blank lines at either end of a file are counted as LANDIS-II reads them", {
  f <- withr::local_tempfile(fileext = ".csv")
  edge <- function(text) {
    writeBin(charToRaw(text), f)
    unlist(.landis_csv_edge_blank_lines(f))
  }
  expect_equal(edge("a\nb\n"), c(lead = 0L, trail = 0L))
  expect_equal(edge("a\nb"), c(lead = 0L, trail = 0L))
  expect_equal(edge("a\nb  \n\n"), c(lead = 0L, trail = 1L))
  expect_equal(edge("a\nb\n  "), c(lead = 0L, trail = 1L))
  expect_equal(edge("a\r\nb\r\n\r\n\r\n"), c(lead = 0L, trail = 2L))
  expect_equal(edge("\n \na\nb\n"), c(lead = 2L, trail = 0L))
  ## only the last `bytes` bytes are read
  writeBin(charToRaw(paste0("a\n", strrep("x", 10000), "\n\n")), f)
  expect_equal(.landis_csv_edge_blank_lines(f, bytes = 16L)$trail, 1L)
})

test_that("an extension file with no LandisData line is passed over", {
  skip_if_not_installed("terra")
  dir <- local_landis_scenario()
  scen <- fs::path(dir, "scenario.txt")
  writeLines(c(readLines(scen), "   \"Other Extension\"    other.txt"), scen)
  writeLines("Timestep    1", fs::path(dir, "other.txt"))
  expect_equal(validate_landis_scenario(dir, error = FALSE), character(0))
})

test_that("a season proportion that is not a number is caught", {
  skip_if_not_installed("terra")
  dir <- local_landis_scenario()
  fire <- fs::path(dir, "dynamic-fire.txt")
  writeLines(sub("0.50", "half", readLines(fire), fixed = TRUE), fire)
  expect_match(
    validate_landis_scenario(dir, error = FALSE),
    "dynamic-fire.txt [SeasonTable]: ProportionFire is not numeric",
    all = FALSE,
    fixed = TRUE
  )
})

test_that("a fuel-type row without an age range covers no species", {
  skip_if_not_installed("terra")
  dir <- local_landis_scenario()
  fuels <- fs::path(dir, "dynamic-fuels.txt")
  writeLines(sub("0 to 900", "0-900", readLines(fuels), fixed = TRUE), fuels)
  problems <- validate_landis_scenario(dir, error = FALSE)
  expect_match(
    problems,
    "1 modelled species have no fuel type (pinubank)",
    all = FALSE,
    fixed = TRUE
  )
})

test_that("the fuel-type check needs the scenario's species file", {
  skip_if_not_installed("terra")
  dir <- local_landis_scenario()
  fuels <- fs::path(dir, "dynamic-fuels.txt")
  writeLines(grep("pinubank", readLines(fuels), invert = TRUE, value = TRUE), fuels)
  expect_match(.landis_check_dynamic_fuels(dir, "dynamic-fuels.txt"), "pinubank")
  scen <- fs::path(dir, "scenario.txt")
  writeLines(grep("^\\s*Species\\b", readLines(scen), invert = TRUE, value = TRUE), scen)
  expect_identical(.landis_check_dynamic_fuels(dir, "dynamic-fuels.txt"), character(0))
})

## A full Dynamic Fuels config for the fixture, with `rows` as its tables.
.write_dynamic_fuels <- function(dir, coefficients, types, ecoregions, conversion) {
  writeLines(
    c(
      'LandisData  "Dynamic Fuel System"',
      "Timestep    1",
      coefficients,
      "HardwoodMaximum    15",
      "DeadFirMaxAge    15",
      "FuelTypes",
      types,
      "EcoregionTable",
      ecoregions,
      "DisturbanceConversionTable",
      conversion,
      "MapFileNames    fire/FuelType-{timestep}.tif",
      "PctConiferFileName    fire/PctConifer-{timestep}.tif",
      "PctDeadFirFileName    fire/PctDeadFir-{timestep}.tif"
    ),
    fs::path(dir, "dynamic-fuels.txt")
  )
}

test_that("Dynamic Fuels names must be core species and ecoregions", {
  skip_if_not_installed("terra")
  dir <- local_landis_scenario()
  .write_dynamic_fuels(
    dir,
    c("abiebals    1.0", "acerrubr    0.5"),
    ## a species listed only with a leading `-` is still in the fuels model
    c(
      "2    Conifer    0 to 500    abiebals  -picemari  querrubr",
      "3    Conifer    0 to 900    pinubank"
    ),
    "2    eco1    eco9",
    "4    20    FireSeverity5"
  )

  problems <- validate_landis_scenario(dir, error = FALSE)
  expect_match(
    problems,
    paste0(
      "dynamic-fuels.txt [species fuel coefficients]: not in the core species file (Dynamic Fuels ",
      "stops with \"is not a species name\"): acerrubr"
    ),
    all = FALSE,
    fixed = TRUE
  )
  expect_match(
    problems,
    paste0(
      "dynamic-fuels.txt [FuelTypes]: not in the core species file (Dynamic Fuels stops with ",
      "\"is not a species name\"): querrubr"
    ),
    all = FALSE,
    fixed = TRUE
  )
  expect_match(
    problems,
    paste0(
      "dynamic-fuels.txt [EcoregionTable]: not in the core ecoregions file (Dynamic Fuels stops ",
      "with \"is not an ecoregion name\"): eco9"
    ),
    all = FALSE,
    fixed = TRUE
  )
  expect_no_match(problems, "modelled species have no fuel type")
})

test_that("Dynamic Fuels conversions that can never happen, or crash the fire step, warn", {
  skip_if_not_installed("terra")
  dir <- local_landis_scenario()
  .write_dynamic_fuels(
    dir,
    character(0),
    c("2    Conifer    0 to 500    abiebals  picemari", "100    Conifer    0 to 900    pinubank"),
    character(0),
    c("4    20    FireSeverity5  AspenClearcut  WindSeverity3", "100    20    FireSeverity4")
  )

  w <- character(0)
  problems <- withCallingHandlers(
    validate_landis_scenario(dir, error = FALSE),
    warning = function(cnd) {
      w <<- c(w, conditionMessage(cnd))
      invokeRestart("muffleWarning")
    }
  )
  expect_match(
    problems,
    paste0(
      "dynamic-fuels.txt [FuelTypes]: fuel types above 99, which Dynamic Fuels stops on at its ",
      "first time step (it holds 0 to 99): 100"
    ),
    all = FALSE,
    fixed = TRUE
  )
  expect_match(
    w,
    paste0(
      "dynamic-fuels.txt [DisturbanceConversionTable]: neither a fire or wind severity nor a ",
      "prescription of a harvest extension in the scenario, so they never convert a site: ",
      "AspenClearcut"
    ),
    all = FALSE,
    fixed = TRUE
  )
  expect_match(
    w,
    paste0(
      "dynamic-fire.txt [FuelTypeTable]: fuel types dynamic-fuels.txt converts sites to that ",
      "Dynamic Fire cannot hold (it holds 0 to 99), so the run stops at its next time step after ",
      "such a conversion: 100"
    ),
    all = FALSE,
    fixed = TRUE
  )
})

test_that(".landis_config_block() is empty without the file, the header, or a row after it", {
  f <- withr::local_tempfile(fileext = ".txt")
  expect_identical(.landis_config_block(f, "SeasonTable"), list())
  writeLines(c("LandisData  \"Dynamic Fire System\"", "SeasonTable"), f)
  expect_identical(.landis_config_block(f, "SeasonTable"), list())
  expect_identical(.landis_config_block(f, "FuelTypes"), list())
})

## The LANDIS-II v8 initial-communities parser (Library-Initial-Community 5dc6dd2, DatasetParser.cs:
## 120-129) rejects unknown species and silently shortens cohorts older than the species' Longevity.
test_that("initial-community species missing from the species file, or too old, are caught", {
  skip_if_not_installed("terra")
  dir <- local_landis_scenario()
  csv <- fs::path(dir, "initial-communities.csv")
  d <- data.table::fread(csv)
  d$SpeciesName[4] <- "zzz"
  d$CohortAge[3] <- 210L
  data.table::fwrite(d, csv)

  problems <- validate_landis_scenario(dir, error = FALSE)
  expect_match(problems, "species not in species.txt: zzz", all = FALSE, fixed = TRUE)
  expect_match(
    problems,
    "older than the species' Longevity: abiebals 210 > 200",
    all = FALSE,
    fixed = TRUE
  )
})

test_that("map codes with no community are caught for succession extensions that need them", {
  skip_if_not_installed("terra")
  dir <- local_landis_scenario()
  csv <- fs::path(dir, "initial-communities.csv")
  d <- data.table::fread(csv)
  data.table::fwrite(d[d$MapCode != 3L, ], csv)
  scen <- fs::path(dir, "scenario.txt")
  writeLines(sub('"Biomass Succession"', '"PnET-Succession"', readLines(scen)), scen)

  problems <- validate_landis_scenario(dir, error = FALSE)
  expect_match(problems, "PnET-Succession aborts", all = FALSE, fixed = TRUE)

  writeLines(sub('"PnET-Succession"', '"DGS Succession"', readLines(scen)), scen)
  problems <- validate_landis_scenario(dir, error = FALSE)
  expect_match(problems, "DGS Succession stops initialising sites", all = FALSE, fixed = TRUE)
})

test_that("the species checks are skipped without a species file or a known succession extension", {
  skip_if_not_installed("terra")
  dir <- local_landis_scenario()
  csv <- fs::path(dir, "initial-communities.csv")
  d <- data.table::fread(csv)
  d$SpeciesName[1] <- "notaspecies"
  data.table::fwrite(d, csv)
  scen <- fs::path(dir, "scenario.txt")
  lines <- readLines(scen)
  lines <- sub('"Biomass Succession"', '"Some Succession"', lines[!grepl("^Species\\b", lines)])
  writeLines(lines, scen)

  problems <- validate_landis_scenario(dir, error = FALSE)
  expect_equal(grep("initial-communities", problems, value = TRUE), character(0))
})

test_that("map codes above 65535 are caught for succession extensions that pack them in 16 bits", {
  skip_if_not_installed("terra")
  dir <- local_landis_scenario()
  tif <- fs::path(dir, "initial-communities.tif")
  r <- read_landis_raster(tif)
  r[r == 3] <- 70000L
  terra::writeRaster(r, tif, datatype = "INT4S", overwrite = TRUE)
  csv <- fs::path(dir, "initial-communities.csv")
  d <- data.table::fread(csv)
  d$MapCode[d$MapCode == 3L] <- 70000L
  data.table::fwrite(d, csv)

  ## Biomass Succession without spin-up reads the code in full
  expect_equal(validate_landis_scenario(dir, error = FALSE), character(0))
  ## SpinupCohorts is a yes/no value (Extension-Biomass-Succession e94a034,
  ## src/utility/InputParameterParser.cs:96-100): y spins up, which packs the codes
  bs <- fs::path(dir, "biomass-succession.txt")
  cat("SpinupCohorts    y\n", file = bs, append = TRUE)
  expect_match(
    validate_landis_scenario(dir, error = FALSE),
    "map codes above 65535",
    all = FALSE,
    fixed = TRUE
  )
  writeLines(sub("^SpinupCohorts    y$", "SpinupCohorts    true", readLines(bs)), bs)
  expect_identical(
    validate_landis_scenario(dir, error = FALSE),
    paste0(
      "biomass-succession.txt: must be yes, y, no, n or - (Biomass Succession stops on anything ",
      "else): SpinupCohorts (true)"
    )
  )
  writeLines(grep("^SpinupCohorts", readLines(bs), value = TRUE, invert = TRUE), bs)

  scen <- fs::path(dir, "scenario.txt")
  writeLines(sub('"Biomass Succession"', '"ForC Succession"', readLines(scen)), scen)
  problems <- validate_landis_scenario(dir, error = FALSE)
  expect_match(problems, "map codes above 65535", all = FALSE, fixed = TRUE)
})

## Climate files against the Climate Library (Library-Climate 39a520c, src/ClimateDataParser.cs:
## 47-67 header and ecoregion names, :113-118 and AnnualClimate.cs active ecoregions with no column)
.add_climate <- function(
  dir,
  header = "Year,Month,Variable,eco1,eco2",
  vars = c("Tmin", "Tmax", "precip"),
  series = "Monthly_RandomYears"
) {
  n_eco <- length(strsplit(header, ",")[[1]]) - 3L
  rows <- unlist(lapply(1:12, function(m) {
    paste0("2000,", m, ",", vars, ",", paste(rep("1", n_eco), collapse = ","))
  }))
  writeLines(c(header, rows), fs::path(dir, "climate.csv"))
  writeLines(
    c(
      'LandisData  "Climate Config"',
      paste("ClimateTimeSeries", series),
      "ClimateFile  climate.csv",
      paste("SpinUpClimateTimeSeries", series),
      "SpinUpClimateFile  climate.csv"
    ),
    fs::path(dir, "climate-config.txt")
  )
  bs <- fs::path(dir, "biomass-succession.txt")
  writeLines(c(readLines(bs), "ClimateConfigFile  climate-config.txt"), bs)
  invisible(dir)
}

test_that("climate files whose columns match the active ecoregions validate", {
  skip_if_not_installed("terra")
  dir <- .add_climate(local_landis_scenario())
  expect_equal(validate_landis_scenario(dir, error = FALSE), character(0))
})

test_that("climate files missing an active ecoregion or naming an unknown one are caught", {
  skip_if_not_installed("terra")
  dir <- .add_climate(local_landis_scenario(), header = "Year,Month,Variable,eco1,eco3")
  problems <- validate_landis_scenario(dir, error = FALSE)
  expect_match(
    problems,
    "climate.csv has no column for active ecoregion(s): eco2",
    all = FALSE,
    fixed = TRUE
  )
  expect_match(
    problems,
    "climate.csv columns that are not active ecoregions: eco3",
    all = FALSE,
    fixed = TRUE
  )
})

test_that("a climate file whose columns do not fit its time series is caught", {
  skip_if_not_installed("terra")
  dir <- .add_climate(local_landis_scenario(), series = "Daily_RandomYears")
  problems <- validate_landis_scenario(dir, error = FALSE)
  expect_match(
    problems,
    "Daily_RandomYears needs columns Year,Month,Day,Variable",
    all = FALSE,
    fixed = TRUE
  )
})

test_that("specific humidity without relative humidity needs AtmosphericPressure", {
  skip_if_not_installed("terra")
  dir <- .add_climate(local_landis_scenario(), vars = c("Tmin", "Tmax", "precip", "SH"))
  problems <- validate_landis_scenario(dir, error = FALSE)
  expect_match(problems, "AtmosphericPressure", all = FALSE, fixed = TRUE)

  cfg <- fs::path(dir, "climate-config.txt")
  writeLines(c(readLines(cfg), "AtmosphericPressure  95"), cfg)
  expect_equal(validate_landis_scenario(dir, error = FALSE), character(0))
})

test_that("a missing climate config is reported once and its contents are not checked", {
  skip_if_not_installed("terra")
  dir <- .add_climate(local_landis_scenario())
  fs::file_delete(fs::path(dir, "climate-config.txt"))

  problems <- validate_landis_scenario(dir, error = FALSE)
  expect_length(problems, 1L)
  expect_match(problems, "file not found: climate-config.txt", fixed = TRUE)
})

test_that("a climate config without spin-up climate validates", {
  skip_if_not_installed("terra")
  dir <- .add_climate(local_landis_scenario())
  cfg <- fs::path(dir, "climate-config.txt")
  writeLines(grep("^SpinUp", readLines(cfg), value = TRUE, invert = TRUE), cfg)

  expect_equal(validate_landis_scenario(dir, error = FALSE), character(0))
})

## Biomass Succession tables, written by the package's own insert*() and prep*() functions, appended
## to the fixture's stub biomass-succession.txt. Core8 values (see test-ext_biomass_succession.R),
## renamed to the fixture's ecoregions and species.
.add_biomass_tables <- function(dir) {
  pct <- c("25%", "45%", "56%", "70%", "90%")
  mrb <- data.frame(
    ShadeClass = c(NA, 1:5),
    E1 = c("eco1", pct),
    E2 = c("eco2", pct),
    stringsAsFactors = FALSE
  )
  sl <- data.frame(
    class = 1:5,
    X0 = c(1, 1, 1, 1, 0.1),
    X1 = c(0.5, 1, 1, 1, 0.5),
    X2 = c(0.25, 0.5, 1, 1, 1),
    X3 = c(0, 0.25, 0.5, 1, 1),
    X4 = c(0, 0, 0.25, 0.5, 1),
    X5 = c(0, 0, 0, 0.25, 1)
  )
  spp <- data.frame(
    SpeciesCode = c("abiebals", "picemari", "pinubank"),
    LeafLongevity = c(3, 3, 2),
    WoodDecayRate = 0.1,
    MortalityCurve = 10,
    GrowthCurve = 0.25,
    LeafLignin = 0.2,
    ShadeTolerance = c(5L, 4L, 1L),
    FireTolerance = c(1L, 2L, 3L)
  )
  utils::write.csv(spp, fs::path(dir, "biomass-species.csv"), row.names = FALSE)
  sppeco <- expand.grid(
    ecoregionGroup = c("eco1", "eco2"),
    speciesCode = spp$SpeciesCode,
    stringsAsFactors = FALSE
  )
  sppeco <- cbind(year = 0L, sppeco, establishprob = 0.5, maxANPP = 1000, maxB = 20000)
  prepSpeciesEcoregionDataFile(sppeco, dir)
  aet <- data.frame(Ecoregions = c("eco1", "eco2"), AET = c(600, 600))
  fire <- data.frame(Severity = 1:5, WoodLitterReduct = 0, LitterReduct = c(0.5, 0.75, 1, 1, 1))
  harvest <- data.frame(
    Name = c("MaxAgeClearcut", "Patch*"),
    WoodLitterReduct = c(0.5, 1),
    LitterReduct = c(0.15, 1),
    CohortWoodRemoval = c(0.8, 1),
    CohortLeafRemoval = 0
  )
  bs <- fs::path(dir, "biomass-succession.txt")
  writeLines(
    c(
      readLines(bs),
      "",
      insertMinRelativeBiomass(mrb),
      insertSufficientLight(sl),
      insertSpeciesDataFile("biomass-species.csv", core = FALSE),
      insertEcoregionParameters(aet),
      insertSpeciesEcoregionDataFile("species-ecoregion.csv"),
      insertFireReductionParameters(fire),
      insertHarvestReductionParameters(harvest)
    ),
    bs
  )
  invisible(dir)
}

.edit_lines <- function(file, pattern, replacement) {
  writeLines(sub(pattern, replacement, readLines(file)), file)
}

.edit_csv <- function(file, fn) {
  df <- utils::read.csv(file, colClasses = "character", check.names = FALSE)
  utils::write.csv(fn(df), file, row.names = FALSE)
}

test_that("Biomass Succession tables that agree with the core files validate", {
  skip_if_not_installed("terra")
  dir <- .add_biomass_tables(local_landis_scenario())
  expect_no_warning(problems <- validate_landis_scenario(dir, error = FALSE))
  expect_equal(problems, character(0))
})

test_that("a MinRelativeBiomass header that does not match the active ecoregions is caught", {
  skip_if_not_installed("terra")
  dir <- .add_biomass_tables(local_landis_scenario())
  eco <- fs::path(dir, "ecoregions.txt")
  writeLines(c(readLines(eco), "   no      3     eco3   third"), eco)
  bs <- fs::path(dir, "biomass-succession.txt")
  .edit_lines(bs, "^( +)eco1  eco2$", "\\1eco1  eco1  eco3  eco9")

  problems <- validate_landis_scenario(dir, error = FALSE)
  pre <- "biomass-succession.txt [MinRelativeBiomass]: "
  expect_match(problems, paste0(pre, "not in the ecoregions file: eco9"), all = FALSE, fixed = TRUE)
  expect_match(problems, paste0(pre, "inactive ecoregion: eco3"), all = FALSE, fixed = TRUE)
  expect_match(problems, paste0(pre, "ecoregion named twice: eco1"), all = FALSE, fixed = TRUE)
  expect_match(
    problems,
    paste0(pre, "no column for active ecoregion: eco2"),
    all = FALSE,
    fixed = TRUE
  )
})

test_that("Biomass species data that does not match the core species file is caught", {
  skip_if_not_installed("terra")
  dir <- .add_biomass_tables(local_landis_scenario())
  .edit_csv(fs::path(dir, "biomass-species.csv"), function(df) {
    df$SpeciesCode[[2]] <- "abiebals"
    df$ShadeTolerance[[3]] <- "0"
    rbind(df, transform(df[1, ], SpeciesCode = "tsugcana"))
  })

  problems <- validate_landis_scenario(dir, error = FALSE)
  pre <- "biomass-succession.txt [SpeciesDataFile]: "
  expect_match(
    problems,
    paste0(pre, "not in the core species file: tsugcana"),
    all = FALSE,
    fixed = TRUE
  )
  expect_match(problems, paste0(pre, "species listed twice: abiebals"), all = FALSE, fixed = TRUE)
  expect_match(problems, paste0(pre, "core species with no row"), all = FALSE, fixed = TRUE)
  expect_match(problems, "no row[^:]*: picemari", all = FALSE)
  expect_match(
    problems,
    paste0(pre, "ShadeTolerance is not a SufficientLight shade class"),
    all = FALSE,
    fixed = TRUE
  )
  expect_match(problems, "shade class[^:]*: pinubank \\(0\\)", all = FALSE)
})

test_that("Biomass ecoregion parameters need an AET above 0 for every active ecoregion", {
  skip_if_not_installed("terra")
  dir <- .add_biomass_tables(local_landis_scenario())
  bs <- fs::path(dir, "biomass-succession.txt")
  .edit_lines(bs, "^eco2  600$", "eco1  0")
  writeLines(sub("^eco1  600$", "eco9  600", readLines(bs)), bs)

  problems <- validate_landis_scenario(dir, error = FALSE)
  pre <- "biomass-succession.txt [EcoregionParameters]: "
  expect_match(problems, paste0(pre, "not in the ecoregions file: eco9"), all = FALSE, fixed = TRUE)
  expect_match(problems, "AET must be above 0", all = FALSE, fixed = TRUE)
  expect_match(problems, "eco1 \\(0\\), eco2 \\(missing\\)", all = FALSE)

  writeLines(c(readLines(bs)[!grepl("^eco9", readLines(bs))]), bs)
  .edit_lines(bs, "^eco1  0$", "eco1  600")
  writeLines(append(readLines(bs), "eco1  600", after = grep("^eco1  600$", readLines(bs))), bs)
  expect_match(
    validate_landis_scenario(dir, error = FALSE),
    paste0(pre, "ecoregion listed twice: eco1"),
    all = FALSE,
    fixed = TRUE
  )
})

test_that("a Biomass ecoregion row with a name and no AET is missing its AET", {
  skip_if_not_installed("terra")
  dir <- .add_biomass_tables(local_landis_scenario())
  bs <- fs::path(dir, "biomass-succession.txt")
  .edit_lines(bs, "^eco2  600$", "eco2")
  expect_match(
    validate_landis_scenario(dir, error = FALSE),
    paste0(
      "[EcoregionParameters]: AET must be above 0 for every active ecoregion (at 0, litter ",
      "grows instead of decaying): eco2 (missing)"
    ),
    all = FALSE,
    fixed = TRUE
  )
})

test_that("Biomass species-ecoregion rows must name known species and cover every pair", {
  skip_if_not_installed("terra")
  dir <- .add_biomass_tables(local_landis_scenario())
  f <- fs::path(dir, "species-ecoregion.csv")
  .edit_csv(f, function(df) {
    later <- transform(df, Year = "10")
    df$SpeciesCode[[1]] <- "tsugcana"
    df$EcoregionName[[2]] <- "eco9"
    rbind(df, later[-6, ])
  })

  problems <- validate_landis_scenario(dir, error = FALSE)
  pre <- "biomass-succession.txt [SpeciesEcoregionDataFile]: "
  expect_match(
    problems,
    paste0(pre, "species not in the core species file: tsugcana"),
    all = FALSE,
    fixed = TRUE
  )
  expect_match(
    problems,
    paste0(pre, "ecoregion not in the ecoregions file: eco9"),
    all = FALSE,
    fixed = TRUE
  )
  expect_match(
    problems,
    "Year 0 abiebals eco1, Year 0 abiebals eco2, Year 10 pinubank eco2",
    all = FALSE,
    fixed = TRUE
  )
})

test_that("Biomass fire reductions must cover the severities the fire extension writes", {
  skip_if_not_installed("terra")
  dir <- .add_biomass_tables(local_landis_scenario())
  bs <- fs::path(dir, "biomass-succession.txt")
  writeLines(grep("^[45]  0  1$", readLines(bs), value = TRUE, invert = TRUE), bs)

  expect_match(
    validate_landis_scenario(dir, error = FALSE),
    paste0(
      "biomass-succession.txt [FireReductionParameters]: no row for fire severity, which ",
      "Dynamic Fire System can write: 4, 5"
    ),
    all = FALSE,
    fixed = TRUE
  )

  ## without a fire extension, no fire row is needed
  scen <- fs::path(dir, "scenario.txt")
  writeLines(grep("Dynamic Fire System", readLines(scen), value = TRUE, invert = TRUE), scen)
  expect_equal(validate_landis_scenario(dir, error = FALSE), character(0))
})

## A harvest extension's prescriptions: each `defined` one, and a HarvestImplementations table that
## applies the `implemented` ones. Only an implemented prescription ever harvests.
.harvest_lines <- function(defined, implemented) {
  c(
    "Timestep  10",
    paste("Prescription ", defined),
    "HarvestImplementations",
    paste("1 ", implemented, " 5%")
  )
}

test_that("harvest prescriptions with no Biomass harvest-reduction row warn, as LANDIS-II does", {
  skip_if_not_installed("terra")
  dir <- .add_biomass_tables(local_landis_scenario())
  writeLines(
    c(
      'LandisData  "Biomass Harvest"',
      .harvest_lines(
        c("MaxAgeClearcut", "PatchCutting", "SelectiveThin", "Unused"),
        c("MaxAgeClearcut", "PatchCutting", "SelectiveThin")
      )
    ),
    fs::path(dir, "biomass-harvest.txt")
  )
  scen <- fs::path(dir, "scenario.txt")
  lines <- readLines(scen)
  at <- grep("Dynamic Fuel System", lines)
  writeLines(append(lines, '   "Biomass Harvest"    biomass-harvest.txt', after = at), scen)

  expect_warning(
    problems <- validate_landis_scenario(dir, error = FALSE),
    paste0(
      "biomass-succession.txt \\[HarvestReductionParameters\\]: no row for prescriptions in ",
      "biomass-harvest.txt[^:]*: SelectiveThin$"
    )
  )
  expect_equal(problems, character(0))
})

test_that("Biomass CSV files missing columns are caught, and empty ones reported only as empty", {
  skip_if_not_installed("terra")
  dir <- .add_biomass_tables(local_landis_scenario())
  .edit_csv(fs::path(dir, "biomass-species.csv"), function(df) df[names(df) != "ShadeTolerance"])
  .edit_csv(fs::path(dir, "species-ecoregion.csv"), function(df) df[names(df) != "BiomassMax"])

  problems <- validate_landis_scenario(dir, error = FALSE)
  expect_match(
    problems,
    "biomass-succession.txt [SpeciesDataFile]: columns missing: ShadeTolerance",
    all = FALSE,
    fixed = TRUE
  )
  expect_match(
    problems,
    "biomass-succession.txt [SpeciesEcoregionDataFile]: columns missing: BiomassMax",
    all = FALSE,
    fixed = TRUE
  )

  file.create(fs::path(dir, "species-ecoregion.csv"))
  problems <- validate_landis_scenario(dir, error = FALSE)
  expect_equal(
    grep("SpeciesEcoregionDataFile", problems, value = TRUE),
    "biomass-succession.txt [SpeciesEcoregionDataFile]: file is empty: species-ecoregion.csv"
  )
})

test_that("the Biomass checks need the core species and ecoregions files", {
  skip_if_not_installed("terra")
  dir <- .add_biomass_tables(local_landis_scenario())
  fs::file_delete(fs::path(dir, c("species.txt", "ecoregions.txt")))

  problems <- validate_landis_scenario(dir, error = FALSE)
  expect_equal(grep("^biomass-succession.txt", problems, value = TRUE), character(0))
})

## --- NECN Succession ----------------------------------------------------------

## The fixture's scenario, switched to NECN Succession written by NECNSuccession$write(). Species
## and drought rows are Core8 values for PinuJeff, PinuLamb and CaloDecu, renamed to the fixture's
## species: testing/Core8-NECN8-Landscape/NECN_Spp_Table.csv and
## testing/Core8-NECN8-SingleCell/necn_drought_params_example.csv
## <https://github.com/LANDIS-II-Foundation/Extension-NECN-Succession/tree/master/testing>.
## Soil map values follow the Core8 map names (random110.tif, constantpoint75.tif, ...).
.necn_species_csv <- c(
  paste0(
    "SpeciesCode,NitrogenFixer,GDDMinimum,GDDMaximum,MinJanuaryT,MaxDrought,LeafLongevity,",
    "Epicormic,LeafLignin,FineRootLignin,WoodLignin,CoarseRootLignin,LeafCN,FineRootCN,",
    "WoodCN,CoarseRootCN,FoliageLitterCN,MaximumANPP,MaximumBiomass,LightLAIShape,",
    "LightLAIScale,LightLAILocation,TemperatureCurve1,TemperatureCurve2,TemperatureCurve3,",
    "TemperatureCurve4,FractionANPPtoLeaf,LeafBiomassToLAI,KLAI,MaximumLAI,MoistureCurve1,",
    "MoistureCurve2,MoistureCurve3,MoistureCurve4,WoodDecayRate,MonthlyWoodMortality,",
    "LongevityMortalityShape,FoliageDropMonth,CoarseRootFraction,FineRootFraction,",
    "MinSoilDrain"
  ),
  paste0(
    "abiebals,FALSE,555,2149,-5,0.94,6,FALSE,0.28,0.2,0.25,0.25,48,48,250,167,100,200,",
    "30000,1,2,0,23,40,0.05,6,0.2,-0.8,10000,10,0,0.2,0.1,0,1,0.002,10,9,0.1,0.1,0.3"
  ),
  paste0(
    "picemari,FALSE,815,2866,-5,0.9,2.5,FALSE,0.17,0.2,0.25,0.25,53,53,278,185,100,150,",
    "40000,1,2,0,23,40,0.05,6,0.2,-0.8,10000,10,0,0.2,0.1,0,1,0.002,10,9,0.1,0.1,0.3"
  ),
  paste0(
    "pinubank,FALSE,837,2938,-18,0.99,4,FALSE,0.1,0.2,0.25,0.25,48,48,500,333,100,150,",
    "24000,4,4,0,23,40,0.05,6,0.2,-0.8,10000,10,0,0.2,0.1,0,1,0.002,10,9,0.1,0.1,0.3"
  )
)
.necn_drought_csv <- c(
  paste0(
    "SpeciesCode,CWDThreshold,MortalityAboveThreshold,CWDThreshold2,",
    "MortalityAboveThreshold2,Intercept,BetaAge,BetaTempAnom,BetaNormTemp,BetaSWAAnom,",
    "BetaBiomass,BetaCWDAnom,BetaNormCWD,IntxnCWD_Biomass,LagTemp,LagSWA,LagCWD"
  ),
  "abiebals,0,0,0,0,2.985263344,0.006527,0,0,0,-0.000052,-0.06431318,-0.011505619,0,0,0,7",
  "picemari,0,0,0,0,2.985263344,0.006527,0,0,0,-0.000052,-0.06431318,-0.011505619,0,0,0,7",
  "pinubank,0,0,0,0,1.937331756,0.008823,0,-0.14877527,0,-0.000011,-0.015261279,0,0,0,0,10"
)
.necn_soil_values <- c(
  SoilDepthMapName = 110,
  SoilDrainMapName = 0.75,
  SoilBaseFlowMapName = 0.4,
  SoilStormFlowMapName = 0.4,
  SoilFieldCapacityMapName = 0.15,
  SoilWiltingPointMapName = 0.075,
  SoilPercentSandMapName = 0.4,
  SoilPercentClayMapName = 0.2,
  InitialSOM1CsurfMapName = 110,
  InitialSOM1NsurfMapName = 6,
  InitialSOM1CsoilMapName = 110,
  InitialSOM1NsoilMapName = 9,
  InitialSOM2CMapName = 4500,
  InitialSOM2NMapName = 145,
  InitialSOM3CMapName = 1294,
  InitialSOM3NMapName = 50,
  InitialDeadWoodSurfaceMapName = 110,
  InitialDeadCoarseRootsMapName = 50
)

## a FLT4S map holding `value` on the fixture's active cells and 0 elsewhere
.write_necn_map <- function(file, value, nr = 6L, nc = 5L) {
  r <- terra::rast(
    nrows = nr,
    ncols = nc,
    xmin = 0,
    xmax = nc * 100,
    ymin = 0,
    ymax = nr * 100,
    crs = "EPSG:3005"
  )
  terra::values(r) <- ifelse(as.vector(t(.landis_test_mask(nr, nc))), value, 0)
  terra::writeRaster(r, file, datatype = "FLT4S", overwrite = TRUE)
  invisible(file)
}

## The fixture's scenario, switched to NECN Succession; `...` goes to NECNSuccession$new().
.add_necn <- function(dir, harvest = NULL, fire = prepNECNFireReductionParameters(), ...) {
  soil <- lapply(names(.necn_soil_values), function(k) {
    .write_necn_map(fs::path(dir, paste0(k, ".tif")), .necn_soil_values[[k]])
  })
  names(soil) <- names(.necn_soil_values)
  writeLines(.necn_species_csv, fs::path(dir, "necn-species.csv"))
  writeLines(.necn_drought_csv, fs::path(dir, "necn-drought.csv"))
  writeLines('LandisData  "Climate Config"', fs::path(dir, "climate-config.txt"))
  NECNSuccession$new(
    path = dir,
    Timestep = 5L,
    InitialCommunitiesCSV = fs::path(dir, "initial-communities.csv"),
    InitialCommunitiesMap = fs::path(dir, "initial-communities.tif"),
    ClimateConfigFile = fs::path(dir, "climate-config.txt"),
    SoilMaps = soil,
    InitialMineralN = 2,
    InitialFineFuels = 0.99,
    AtmosphericNSlope = 0.05,
    AtmosphericNIntercept = 0.05,
    Latitude = 44,
    DenitrificationRate = 0.001,
    DecayRateSurf = 0.01,
    DecayRateSOM1 = 0.01,
    DecayRateSOM2 = 0.2,
    DecayRateSOM3 = 0.001,
    SpeciesParameters = fs::path(dir, "necn-species.csv"),
    DroughtMortalityParameters = fs::path(dir, "necn-drought.csv"),
    FireReductionParameters = fire,
    HarvestReductionParameters = harvest,
    ...
  )$write()
  scen <- fs::path(dir, "scenario.txt")
  from <- '"Biomass Succession"( +)biomass-succession.txt'
  writeLines(sub(from, '"NECN Succession"\\1necn-succession.txt', readLines(scen)), scen)
  invisible(dir)
}

## add an extension's config to the fixture's scenario
.add_extension <- function(dir, name, file, lines) {
  writeLines(c(sprintf('LandisData  "%s"', name), lines), fs::path(dir, file))
  scen <- fs::path(dir, "scenario.txt")
  s <- readLines(scen)
  line <- sprintf('   "%s"    %s', name, file)
  writeLines(append(s, line, after = grep("Dynamic Fuel System", s)), scen)
}

## Swap the fixture's Dynamic Fire and Dynamic Fuels for a Social Climate Fire, on NECN with a fire
## table for severities 1 to 10, as Social Climate Fire writes them (Biomass Succession cannot hold
## those above 5). Its maps are real: ignition weights of 1, suppression codes 1 to 3 (those of the
## Core8 Example_Suppression_Input.csv, which it uses), slope 5, azimuth 90 and clay 20 on active
## cells. `edit` changes the extension before it is written.
.add_scf <- function(dir, edit = function(ext) NULL) {
  .add_necn(
    dir,
    fire = prepNECNFireReductionParameters(data.frame(
      FireSeverity = 1:10,
      CoarseDebrisReduction = 0.1,
      FineLitterReduction = 0.1,
      CohortWoodReduction = 0.1,
      CohortLeafReduction = 0.1,
      SOMReduction = 0.1
    ))
  )
  nr <- 6L
  nc <- 5L
  active <- as.vector(t(.landis_test_mask(nr, nc)))
  ext <- .scf_writable(dir)
  put <- function(file, v) .landis_write_map(fs::path(dir, file), ifelse(active, v, 0L), nr, nc)
  for (f in c("acc-ign.tif", "ltg-ign.tif", "rx-ign.tif")) {
    put(f, 1L)
  }
  for (f in c("acc-supp.tif", "ltg-supp.tif", "rx-supp.tif")) {
    put(f, rep(1:3, length.out = nr * nc))
  }
  put("slope.tif", 5L)
  put("azimuth.tif", 90L)
  put("clay.tif", 20L)
  writeLines(
    c(
      "SpeciesCode,AgeDBH,MaximumBarkThickness",
      "abiebals,100,10",
      "picemari,100,10",
      "pinubank,100,10"
    ),
    fs::path(dir, "spp.csv")
  )
  prepSuppression_CSV_File(.core8_suppression(), dir)
  ext$LadderFuelSpeciesList <- "abiebals"
  ext$DeadWoodTable <- data.frame(Species = "picemari", Age = 22L)
  edit(ext)
  ext$write()
  scen <- fs::path(dir, "scenario.txt")
  s <- readLines(scen)
  at <- grep("Dynamic Fire System|Dynamic Fuel System", s)
  s[[at[[1L]]]] <- '   "Social Climate Fire"    social-climate-fire.txt'
  writeLines(s[-at[-1L]], scen)
  invisible(dir)
}

test_that("a Social Climate Fire scenario whose inputs agree validates", {
  skip_if_not_installed("terra")
  dir <- .add_scf(local_landis_scenario())
  expect_no_warning(problems <- validate_landis_scenario(dir, error = FALSE))
  expect_identical(problems, character(0))
})

test_that("a Social Climate Fire suppression table is checked as the parser reads it", {
  skip_if_not_installed("terra")
  dir <- .add_scf(local_landis_scenario())
  ## the Core8 file as it is upstream, with whole-number breaks, then edited by hand
  core8 <- c(
    "IgnitionType,Mapcode,Suppress_Category_0,FWI_Break_1,Suppress_Category_1,FWI_Break_2,Suppress_Category_2",
    "Accidental,1,10,20,20,30,0",
    "Accidental,2,30,20,95,30,10",
    "Accidental,3,95,20,95,30,75",
    "Lightning,1,10,20,20,30,0",
    "Lightning,2,30,20,95,30,10",
    "Lightning,3,95,20,95,30,75",
    "Rx,1,10,20,20,30,0",
    "Rx,2,30,20,95,30,10",
    "Rx,3,95,20,95,30,75"
  )
  csv <- fs::path(dir, "suppression.csv")
  writeLines(core8, csv)
  expect_no_warning(expect_identical(validate_landis_scenario(dir, error = FALSE), character(0)))

  edited <- core8
  edited[[2L]] <- "Accidental,1,10,30,20,20,0"
  edited[[3L]] <- "Accidental,4,30,20,95,30,10"
  edited[[5L]] <- "Lightening,1,10,20,20,30,0"
  edited[[10L]] <- "Rx,3,95,20.5,95,30,75"
  writeLines(edited, csv)
  expect_warning(
    problems <- validate_landis_scenario(dir, error = FALSE),
    paste0(
      "social-climate-fire.txt [Suppression_CSV_File]: FWI_Break_1 above FWI_Break_2, so Social ",
      "Climate Fire never uses Suppress_Category_1: row 1 (30 > 20)"
    ),
    fixed = TRUE
  )
  at <- "social-climate-fire.txt [Suppression_CSV_File]: "
  for (p in c(
    "MapCode must be a whole number from 0 to 3: Accidental (4)",
    paste0(
      "FWI_Break_1 is read as whole numbers, the type of its first 5 rows, so these cannot be ",
      "stored: Rx (20.5)"
    ),
    "IgnitionType must be Accidental, Lightning, Rx or Prescribed, in any case: row 4 (Lightening)"
  )) {
    expect_match(problems, paste0(at, p), all = FALSE, fixed = TRUE)
  }

  ## without a column the rows cannot be keyed, so the maps' codes are not matched to them
  writeLines(vapply(strsplit(core8, ","), \(x) paste(x[-6L], collapse = ","), ""), csv)
  expect_no_warning(problems <- validate_landis_scenario(dir, error = FALSE))
  expect_identical(problems, paste0(at, "columns missing: FWI_Break_2"))
})

test_that("a Social Climate Fire map of another size is reported once", {
  skip_if_not_installed("terra")
  dir <- .add_scf(local_landis_scenario())
  .landis_write_map(fs::path(dir, "ltg-ign.tif"), rep(0.5, 35L), 7L, 5L, datatype = "FLT4S")
  expect_no_warning(problems <- validate_landis_scenario(dir, error = FALSE))
  expect_match(problems, "map is 7x5 but the ecoregions map is 6x5", all = FALSE, fixed = TRUE)
  expect_no_match(problems, "weights", fixed = TRUE)
})

test_that("without the core species file, Social Climate Fire species are not checked", {
  skip_if_not_installed("terra")
  dir <- .add_scf(local_landis_scenario(), function(ext) {
    ext$LadderFuelSpeciesList <- "acerrubr"
  })
  fs::file_delete(fs::path(dir, "species.txt"))
  problems <- validate_landis_scenario(dir, error = FALSE)
  expect_match(problems, "species.txt", all = FALSE, fixed = TRUE)
  expect_no_match(problems, "LadderFuelSpeciesList", fixed = TRUE)
})

test_that("Social Climate Fire suppression codes with no row for their ignition type warn", {
  skip_if_not_installed("terra")
  nr <- 6L
  nc <- 5L
  active <- which(as.vector(t(.landis_test_mask(nr, nc))))
  codes <- function(...) {
    v <- integer(nr * nc)
    v[active] <- 1L
    x <- c(...)
    v[active[seq_along(x)]] <- x
    v
  }
  dir <- local_landis_scenario()
  .add_scf(dir, function(ext) {
    .landis_write_map(fs::path(dir, "supp-2.tif"), codes(5L), nr, nc)
    ext$DynamicAccidentalSuppressionMaps <- data.frame(
      Year = 2L,
      FileName = fs::path(dir, "supp-2.tif")
    )
  })
  ## code 0 has no Accidental row in the Core8 table; 12 is read as Lightning's code 2
  .landis_write_map(fs::path(dir, "acc-supp.tif"), codes(0L, 12L), nr, nc)

  w <- capture_warnings(problems <- validate_landis_scenario(dir, error = FALSE))
  expect_identical(problems, character(0))
  none <- paste0(
    "codes on active cells with no Accidental row in Suppression_CSV_File, so Social Climate Fire ",
    "applies no suppression to accidental fires there (it logs \"DEFAULT NO SUPPRESSION\"): "
  )
  expect_identical(
    sort(w),
    sort(c(
      paste0("social-climate-fire.txt [AccidentalSuppressionMap]: ", none, "0"),
      paste0(
        "social-climate-fire.txt [AccidentalSuppressionMap]: codes on active cells that Social ",
        "Climate Fire reads as another ignition type's row of Suppression_CSV_File (it keys rows ",
        "by MapCode + 10 x ignition type): 12 (Lightning 2)"
      ),
      paste0("social-climate-fire.txt [DynamicAccidentalSuppressionMaps]: supp-2.tif: ", none, "5")
    ))
  )
})

test_that("Social Climate Fire ignition weights all below 1 warn, and unreached years warn", {
  skip_if_not_installed("terra")
  nr <- 6L
  nc <- 5L
  active <- as.vector(t(.landis_test_mask(nr, nc)))
  dir <- local_landis_scenario()
  .add_scf(dir, function(ext) {
    .landis_write_map(fs::path(dir, "ltg-20.tif"), ifelse(active, 1L, 0L), nr, nc)
    ext$DynamicLightningIgnitionMaps <- data.frame(
      Year = 20L,
      FileName = fs::path(dir, "ltg-20.tif")
    )
  })
  ## a probability surface: every weight truncates to 0, so no lightning fire starts
  .landis_write_map(
    fs::path(dir, "ltg-ign.tif"),
    ifelse(active, 0.5, 0),
    nr,
    nc,
    datatype = "FLT4S"
  )
  ## a map of zeros is a way to switch an ignition type off, and does not warn
  .landis_write_map(fs::path(dir, "acc-ign.tif"), integer(nr * nc), nr, nc)
  ## nor do prescribed-fire weights, with NumberRxAnnualFires 0
  .landis_write_map(fs::path(dir, "rx-ign.tif"), ifelse(active, 0.5, 0), nr, nc, datatype = "FLT4S")

  w <- capture_warnings(problems <- validate_landis_scenario(dir, error = FALSE))
  expect_identical(problems, character(0))
  expect_identical(
    sort(w),
    sort(c(
      paste0(
        "social-climate-fire.txt [LightningIgnitionsMap]: weights on active cells are all below 1 ",
        "(at most 0.5), and Social Climate Fire truncates them to whole numbers, so no lightning ",
        "fires start"
      ),
      paste0(
        "social-climate-fire.txt [DynamicLightningIgnitionMaps]: years Social Climate Fire never ",
        "reaches (Timestep 1, Duration 10), so their files are never read: 20"
      )
    ))
  )
})

test_that("Social Climate Fire species, ladder fuels and dead wood must agree with the core file", {
  skip_if_not_installed("terra")
  dir <- .add_scf(local_landis_scenario(), function(ext) {
    ext$LadderFuelSpeciesList <- c("abiebals", "acerrubr")
    ext$DeadWoodTable <- data.frame(Species = c("picemari", "tsugcana"), Age = c(250L, 10L))
  })
  writeLines(
    c(
      "SpeciesCode,AgeDBH,MaximumBarkThickness",
      "abiebals,-1,10",
      "picemari,100,10",
      "pinubank,100,10"
    ),
    fs::path(dir, "spp.csv")
  )
  ## the DeadWoodTable runs to the end of the file; a hand-edited row
  cat("pinubank  2.5\n", file = fs::path(dir, "social-climate-fire.txt"), append = TRUE)

  problems <- validate_landis_scenario(dir, error = FALSE)
  stops <- "(Social Climate Fire stops with \"is not a species name\")"
  for (p in c(
    "social-climate-fire.txt [Species_CSV_File]: AgeDBH must be a number of 0 or more: abiebals (-1)",
    paste("social-climate-fire.txt [LadderFuelSpeciesList]: not in the core species file", stops),
    paste("social-climate-fire.txt [DeadWoodTable]: not in the core species file", stops),
    paste0(
      "social-climate-fire.txt [DeadWoodTable]: ages not below the species' longevity (Social ",
      "Climate Fire stops with \"Value must be < species longevity\"): picemari (250, longevity 250)"
    ),
    paste0(
      "social-climate-fire.txt [DeadWoodTable]: minimum ages that are not whole numbers, which ",
      "Social Climate Fire stops on: pinubank (2.5)"
    )
  )) {
    expect_match(problems, p, all = FALSE, fixed = TRUE)
  }
  expect_match(problems, "acerrubr", all = FALSE, fixed = TRUE)
  expect_match(problems, "tsugcana", all = FALSE, fixed = TRUE)
})

test_that("slope, azimuth and clay values Social Climate Fire rejects on active cells are caught", {
  skip_if_not_installed("terra")
  nr <- 6L
  nc <- 5L
  active <- which(as.vector(t(.landis_test_mask(nr, nc))))
  map <- function(file, values, datatype = NULL) {
    v <- numeric(nr * nc)
    v[active] <- values[[1L]]
    v[active[seq_along(values)[-1L]]] <- values[-1L]
    .landis_write_map(fs::path(dir, file), v, nr, nc, datatype = datatype)
  }
  dir <- .add_scf(local_landis_scenario())
  map("slope.tif", c(5, -3), datatype = "INT2S")
  map("azimuth.tif", c(90, 400), datatype = "INT2S")
  map("clay.tif", c(20, -1, NaN), datatype = "FLT4S")

  problems <- validate_landis_scenario(dir, error = FALSE)
  at <- "social-climate-fire.txt "
  for (p in c(
    paste0(
      "[GroundSlopeMap]: values below 0 on active cells (Social Climate Fire stops with \"Ground ",
      "Slope invalid map code\"): -3"
    ),
    paste0(
      "[UphillSlopeAzimuthMap]: values outside 0 to 360 on active cells (Social Climate Fire stops ",
      "with \"Uphill slope azimuth invalid map code (<0 or >360)\"): 400"
    ),
    paste0(
      "[ClayMap]: values below 0 on active cells (Social Climate Fire stops with \"Ground Slope ",
      "invalid map code\"): -1"
    ),
    "[ClayMap]: NaN on 1 active cell(s), which passes Social Climate Fire's check and makes its site mortality NaN"
  )) {
    expect_match(problems, paste0(at, p), all = FALSE, fixed = TRUE)
  }
})

test_that("a NECN scenario whose inputs agree with the core files validates", {
  skip_if_not_installed("terra")
  dir <- .add_necn(local_landis_scenario())
  expect_no_warning(problems <- validate_landis_scenario(dir, error = FALSE))
  expect_equal(problems, character(0))
})

test_that("NECN species parameters must match the core species, with known columns in range", {
  skip_if_not_installed("terra")
  dir <- .add_necn(local_landis_scenario())
  .edit_csv(fs::path(dir, "necn-species.csv"), function(df) {
    df$SpeciesCode[[2]] <- "abiebals"
    df$GDDMinimum[[1]] <- "0"
    df$TemperatureCurve1[[3]] <- "5"
    df$Grass <- c("yes", "FALSE", "TRUE")
    df$Foo <- "1"
    df <- df[names(df) != "KLAI"]
    rbind(df, transform(df[3, ], SpeciesCode = "tsugcana"))
  })

  expect_warning(
    problems <- validate_landis_scenario(dir, error = FALSE),
    "necn-succession.txt [SpeciesParameters]: columns NECN does not read: Foo",
    fixed = TRUE
  )
  pre <- "necn-succession.txt [SpeciesParameters]: "
  for (p in c(
    "columns missing: KLAI",
    "not in the core species file: tsugcana",
    "species listed twice: abiebals",
    "core species with no row (their parameters default to 0): picemari",
    "GDDMinimum must be a whole number from 1 to 4000: abiebals (0)",
    "TemperatureCurve1 must be a number from 10 to 40: pinubank (5), tsugcana (5)",
    "Grass must be TRUE or FALSE: abiebals (yes)"
  )) {
    expect_match(problems, paste0(pre, p), all = FALSE, fixed = TRUE)
  }
})

test_that("a CSV column typed as whole numbers by its first five rows cannot hold a fraction", {
  ## LANDIS-II's CSVParser types each column from its first 5 rows
  ## (Extension-NECN-Succession@2b3aa3e, src/utility/CSVParser.cs:70-156), so a later value of
  ## another type cannot be stored
  spec <- data.frame(column = "LeafLignin", type = "num", lo = 0, hi = 0.4, required = TRUE)
  df <- data.frame(
    SpeciesCode = paste0("sp", 1:7),
    LeafLignin = c("0", "0", "0", "0", "0", "0.25", ""),
    Foo = "1"
  )
  out <- .landis_check_csv_columns(df, spec, "SpeciesCode")
  expect_match(
    out$problems,
    "LeafLignin must be a number from 0 to 0.4: sp7 ()",
    all = FALSE,
    fixed = TRUE
  )
  expect_match(
    out$problems,
    paste0(
      "LeafLignin is read as whole numbers, the type of its first 5 rows, so these cannot be ",
      "stored: sp6 (0.25)"
    ),
    all = FALSE,
    fixed = TRUE
  )
  expect_identical(out$unknown, "Foo")

  ## without the id column, rows are named by number
  out <- .landis_check_csv_columns(df[names(df) != "SpeciesCode"], spec, "SpeciesCode")
  expect_match(out$problems, "columns missing: SpeciesCode", all = FALSE, fixed = TRUE)
  expect_match(
    out$problems,
    "LeafLignin must be a number from 0 to 0.4: row 7 ()",
    all = FALSE,
    fixed = TRUE
  )
})

test_that("a blank line in a CSV that LANDIS-II reads is a problem", {
  skip_if_not_installed("terra")
  ## LANDIS-II reads a blank line as a row with no values and stops on its empty species code
  ## (Biomass InputParameterParser.cs:214-216, :455-461; NECN :429-431, :548-553, :713-719) or
  ## year (Biomass :258-260)
  blank <- function(file, after) {
    lines <- readLines(file)
    writeLines(append(lines, "", after = after), file)
  }
  dir <- .add_biomass_tables(local_landis_scenario())
  blank(fs::path(dir, "biomass-species.csv"), 2L)
  blank(fs::path(dir, "species-ecoregion.csv"), 1L)
  problems <- validate_landis_scenario(dir, error = FALSE)
  for (p in c(
    "biomass-succession.txt [SpeciesDataFile]: blank lines, which LANDIS-II stops on: 3",
    "biomass-succession.txt [SpeciesEcoregionDataFile]: blank lines, which LANDIS-II stops on: 2"
  )) {
    expect_match(problems, p, all = FALSE, fixed = TRUE)
  }

  dir <- .add_necn(local_landis_scenario())
  blank(fs::path(dir, "necn-species.csv"), 4L)
  blank(fs::path(dir, "necn-drought.csv"), 1L)
  problems <- validate_landis_scenario(dir, error = FALSE)
  for (p in c(
    "necn-succession.txt [SpeciesParameters]: blank lines, which LANDIS-II stops on: 5",
    "necn-succession.txt [DroughtMortalityParameters]: blank lines, which LANDIS-II stops on: 2"
  )) {
    expect_match(problems, p, all = FALSE, fixed = TRUE)
  }
})

test_that("NECN drought parameters must name NECN species and stay in range", {
  skip_if_not_installed("terra")
  dir <- .add_necn(local_landis_scenario())
  .edit_csv(fs::path(dir, "necn-drought.csv"), function(df) {
    df$LagCWD[[2]] <- "11"
    df$Foo <- "1"
    df <- df[names(df) != "BetaAge"]
    rbind(df, transform(df[1, ], SpeciesCode = "tsugcana"), df[3, ])
  })

  expect_warning(
    problems <- validate_landis_scenario(dir, error = FALSE),
    "necn-succession.txt [DroughtMortalityParameters]: columns NECN does not read: Foo",
    fixed = TRUE
  )
  pre <- "necn-succession.txt [DroughtMortalityParameters]: "
  for (p in c(
    "columns missing: BetaAge",
    "not in the species parameters: tsugcana",
    "species listed twice: pinubank",
    "LagCWD must be a whole number from 0 to 10: picemari (11)"
  )) {
    expect_match(problems, paste0(pre, p), all = FALSE, fixed = TRUE)
  }
})

test_that("NECN harvest reductions must have a row for every prescription", {
  skip_if_not_installed("terra")
  ## NECN trims spaces and `*` from both names and needs them equal (HarvestEffects.cs:199-211)
  harvest <- data.frame(
    PrescriptionName = c("MaxAgeClearcut", "Patch*"),
    DeadWoodReduction = c(0.5, 1),
    DeadLitterReduction = c(0.15, 1),
    SOMReduction = c(0.2, 1),
    CohortWoodRemoval = c(0.8, 1),
    CohortLeafRemoval = c(0.15, 1)
  )
  dir <- .add_necn(local_landis_scenario(), harvest = harvest)
  .add_extension(
    dir,
    "Biomass Harvest",
    "biomass-harvest.txt",
    .harvest_lines(
      c("MaxAgeClearcut", "PatchCutting", "Unused"),
      c("MaxAgeClearcut", "PatchCutting")
    )
  )

  expect_match(
    validate_landis_scenario(dir, error = FALSE),
    paste0(
      "necn-succession.txt [HarvestReductionParameters]: no row for prescriptions in ",
      "biomass-harvest.txt, which NECN stops the run on: PatchCutting"
    ),
    all = FALSE,
    fixed = TRUE
  )
  ## a prescription that is not implemented never harvests
  expect_no_match(validate_landis_scenario(dir, error = FALSE), "Unused", fixed = TRUE)
})

test_that("NECN fire reductions must cover the severities the fire extensions write", {
  skip_if_not_installed("terra")
  dir <- .add_necn(local_landis_scenario())
  necn <- fs::path(dir, "necn-succession.txt")
  writeLines(grep("^5    ", readLines(necn), value = TRUE, invert = TRUE), necn)
  pre <- "necn-succession.txt [FireReductionParameters]: no row for fire severity, which "
  expect_match(
    validate_landis_scenario(dir, error = FALSE),
    paste0(pre, "Dynamic Fire System can write: 5"),
    all = FALSE,
    fixed = TRUE
  )

  .add_extension(dir, "Social Climate Fire", "scrpple.txt", "Timestep  1")
  expect_match(
    validate_landis_scenario(dir, error = FALSE),
    paste0(pre, "Dynamic Fire System and Social Climate Fire can write: 5, 6, 7, 8, 9, 10"),
    all = FALSE,
    fixed = TRUE
  )
})

test_that("Biomass and ForC Succession cannot run with Social Climate Fire, which writes above 5", {
  skip_if_not_installed("terra")
  ## Social Climate Fire writes severities up to 10 (Extension-Social-Climate-Fire@a79e742,
  ## src/FireEvent.cs:349-350). Biomass Succession's table holds 1 to 5
  ## (Extension-Biomass-Succession@7802869, src/utility/InputParameters.cs:404) and ForC
  ## Succession's 5 intensities (Extension-ForCS-Succession, src/FireEffects.cs:15), so the first
  ## site that burns above 5 is an index error (Biomass src/PlugIn.cs:261-265, ForC src/Soil.cs:
  ## 879-892).
  msg <- paste0(
    ": fire extensions that write severities above 5, which %s cannot read (the run stops at the ",
    "first site that burns above 5; NECN and DGS Succession read 1 to 10): Social Climate Fire"
  )
  dir <- .add_biomass_tables(local_landis_scenario())
  expect_no_match(validate_landis_scenario(dir, error = FALSE), "above 5", fixed = TRUE)
  .add_extension(dir, "Social Climate Fire", "scrpple.txt", "Timestep  1")
  expect_match(
    validate_landis_scenario(dir, error = FALSE),
    paste0("biomass-succession.txt", sprintf(msg, "Biomass Succession")),
    all = FALSE,
    fixed = TRUE
  )

  ## the same scenario with ForC Succession
  writeLines(c('LandisData  "ForC Succession"', "Timestep  1"), fs::path(dir, "forc.txt"))
  scen <- fs::path(dir, "scenario.txt")
  from <- '"Biomass Succession"( +)biomass-succession.txt'
  writeLines(sub(from, '"ForC Succession"\\1forc.txt', readLines(scen)), scen)
  expect_match(
    validate_landis_scenario(dir, error = FALSE),
    paste0("forc.txt", sprintf(msg, "ForC Succession")),
    all = FALSE,
    fixed = TRUE
  )
})

test_that("NECN soil maps must hold values the parser accepts on active cells", {
  skip_if_not_installed("terra")
  dir <- .add_necn(local_landis_scenario())
  active <- which(as.vector(t(.landis_test_mask())))
  inactive <- which(!as.vector(t(.landis_test_mask())))
  set <- function(key, cells, values) {
    f <- fs::path(dir, paste0(key, ".tif"))
    r <- terra::rast(f)
    v <- terra::values(r, mat = FALSE)
    v[cells] <- values
    terra::values(r) <- v
    terra::writeRaster(r, paste0(f, ".new.tif"), datatype = "FLT4S", overwrite = TRUE)
    fs::file_move(paste0(f, ".new.tif"), f)
  }
  set("SoilDepthMapName", active[1:2], c(0.5, 301))
  set("InitialSOM1CsoilMapName", active[1], 1)
  set("SoilWiltingPointMapName", active[3:4], c(0.2, NA))
  set("SoilDrainMapName", inactive[1], 999)
  set("SoilPercentSandMapName", active[1:11], 1 + (1:11) / 10)

  problems <- validate_landis_scenario(dir, error = FALSE)
  pre <- "necn-succession.txt "
  expect_match(
    problems,
    paste0(
      pre,
      "[SoilDepthMapName]: 2 active cell(s) outside (0, 300] (LANDIS-II drops the fraction ",
      "first): 0.5, 301"
    ),
    all = FALSE,
    fixed = TRUE
  )
  expect_match(
    problems,
    paste0(pre, "[InitialSOM1CsoilMapName]: 1 active cell(s) outside (1, 15000]: 1"),
    all = FALSE,
    fixed = TRUE
  )
  expect_match(
    problems,
    paste0(pre, "[SoilWiltingPointMapName]: 1 active cell(s) outside [0, 0.75]: NaN"),
    all = FALSE,
    fixed = TRUE
  )
  expect_match(
    problems,
    paste0(
      pre,
      "[SoilWiltingPointMapName]: wilting point is not below field capacity on 1 active cell(s)"
    ),
    all = FALSE,
    fixed = TRUE
  )
  expect_match(
    problems,
    paste0(
      pre,
      "[SoilPercentSandMapName]: 11 active cell(s) outside [0, 1]: 1.1, 1.2, 1.3, 1.4, 1.5, 1.6, ",
      "1.7, 1.8, 1.9, 2, ..."
    ),
    all = FALSE,
    fixed = TRUE
  )
  expect_false(any(grepl("SoilDrainMapName", problems)))
})

test_that("a NECN storm flow map is not checked when StormFlowOverride replaces it", {
  skip_if_not_installed("terra")
  ## NECN reads the map only when the override is 0 or absent (ReadMaps.cs:94)
  dir <- .add_necn(local_landis_scenario())
  .write_necn_map(fs::path(dir, "SoilStormFlowMapName.tif"), 2)
  expect_match(
    validate_landis_scenario(dir, error = FALSE),
    "[SoilStormFlowMapName]: 14 active cell(s) outside [0, 1]: 2",
    all = FALSE,
    fixed = TRUE
  )

  dir <- .add_necn(local_landis_scenario(), VariableOverrides = list(StormFlowOverride = 0.5))
  .write_necn_map(fs::path(dir, "SoilStormFlowMapName.tif"), 2)
  expect_equal(validate_landis_scenario(dir, error = FALSE), character(0))
})

## --- DGS Succession -----------------------------------------------------------

## DGS has no upstream species CSV (its Core8 input, testing/Core8-DGS_version2.0, still has the old
## inline table), so the fixture reuses the NECN rows above for the columns the two share, takes
## AdvRoots and RootDepth from that Core8 table (BlackSpruce, WhiteSpruce, PaperBirch), and sets
## CompLimit, which no upstream input sets, inside its range.
.write_dgs_species <- function(file) {
  df <- utils::read.csv(text = .necn_species_csv, colClasses = "character", check.names = FALSE)
  df$MinSoilDrain <- NULL
  df$AdvRoots <- c("TRUE", "FALSE", "FALSE")
  df$RootDepth <- c("55", "100", "100")
  df$CompLimit <- "1"
  utils::write.csv(df, file, row.names = FALSE, quote = FALSE)
}

## soil values inside the ranges DGS reads (Extension-DGS-Succession@dde2677,
## src/utility/ReadMaps.cs)
.dgs_soil_values <- c(
  SoilDepthMapName = 110,
  SoilDrainMapName = 0.75,
  SoilBaseFlowMapName = 0.4,
  SoilStormFlowMapName = 0.4,
  SoilFieldCapacityMapName = 0.15,
  SoilWiltingPointMapName = 0.075,
  SoilPercentSandMapName = 0.4,
  SoilPercentClayMapName = 0.2,
  SoilBulkDensityMapName = 1.3,
  SoilParticleDensityMapName = 2.65,
  InitialSOC_PrimaryMapName = 4500,
  InitialSON_PrimaryMapName = 145,
  InitialDeadWoodSurfaceMapName = 110,
  InitialDeadCoarseRootsMapName = 50
)

## The fixture's scenario, switched to DGS Succession written by DGSSuccession$write(), with Output
## Biomass Reclass unless `reclass` is FALSE.
.add_dgs <- function(dir, harvest = NULL, reclass = TRUE) {
  soil <- lapply(names(.dgs_soil_values), function(k) {
    .write_necn_map(fs::path(dir, paste0(k, ".tif")), .dgs_soil_values[[k]])
  })
  names(soil) <- names(.dgs_soil_values)
  .write_dgs_species(fs::path(dir, "dgs-species.csv"))
  writeLines('LandisData  "Climate Config"', fs::path(dir, "climate-config.txt"))
  fs::dir_create(fs::path(dir, c("SHAW", "GIPL")))
  shaw <- c(
    ListThus = "SHAW/thus.csv",
    ShawGeneralInputs = "SHAW/general_input.txt",
    ShawPlantTypes = "SHAW/plants.csv",
    ShawSoilTypes = "SHAW/soils.csv",
    GiplProperties = "GIPL/properties.txt"
  )
  for (f in shaw) {
    writeLines("stub", fs::path(dir, f))
  }
  writeLines(
    c("#General Shaw Gipl Config File", paste(names(shaw), shaw, sep = "\t\t")),
    fs::path(dir, "ShawGiplConfig.txt")
  )
  DGSSuccession$new(
    path = dir,
    Timestep = 5L,
    ClimateConfigFile = fs::path(dir, "climate-config.txt"),
    AtmosphericNSlope = 0.0008,
    AtmosphericNIntercept = 0.003,
    InitialCommunities = fs::path(dir, "initial-communities.csv"),
    InitialCommunitiesMap = fs::path(dir, "initial-communities.tif"),
    Latitude = 65.6,
    ShawGiplConfigFile = fs::path(dir, "ShawGiplConfig.txt"),
    SoilMaps = soil,
    InitialFineFuels = 0.1,
    InitialMineralN = 1.697,
    DenitrificationRate = 0.001,
    DammMcNIPParameters = defaultDGSDammMcNIPParameters(),
    SpeciesParameters = fs::path(dir, "dgs-species.csv"),
    FireReductionParameters = prepDGSFireReductionParameters(),
    HarvestReductionParameters = harvest
  )$write()
  scen <- fs::path(dir, "scenario.txt")
  from <- '"Biomass Succession"( +)biomass-succession.txt'
  writeLines(sub(from, '"DGS Succession"\\1dgs-succession.txt', readLines(scen)), scen)
  if (reclass) {
    .add_extension(dir, "Output Biomass Reclass", "output-reclass.txt", "Timestep  10")
  }
  invisible(dir)
}

test_that("a DGS scenario whose inputs agree with the core files validates", {
  skip_if_not_installed("terra")
  dir <- .add_dgs(local_landis_scenario())
  expect_no_warning(problems <- validate_landis_scenario(dir, error = FALSE))
  expect_equal(problems, character(0))
})

test_that("DGS Succession needs Output Biomass Reclass in the scenario", {
  skip_if_not_installed("terra")
  ## DGS reads each site's forest type from the "Output.ForestType" site variable with no null check
  ## (src/PlugIn.cs:400-412); Output Biomass Reclass registers it
  dir <- .add_dgs(local_landis_scenario(), reclass = FALSE)
  expect_match(
    validate_landis_scenario(dir, error = FALSE),
    paste0(
      "dgs-succession.txt: DGS Succession reads each site's forest type from Output Biomass ",
      "Reclass, which is not in the scenario"
    ),
    all = FALSE,
    fixed = TRUE
  )
})

test_that("DGS species parameters must match the core species, with known columns in range", {
  skip_if_not_installed("terra")
  dir <- .add_dgs(local_landis_scenario())
  .edit_csv(fs::path(dir, "dgs-species.csv"), function(df) {
    df$SpeciesCode[[2]] <- "abiebals"
    df$CompLimit[[1]] <- "0"
    df$AdvRoots[[1]] <- "Y"
    df$Foo <- "1"
    df <- df[names(df) != "RootDepth"]
    rbind(df, transform(df[3, ], SpeciesCode = "tsugcana"))
  })

  expect_warning(
    problems <- validate_landis_scenario(dir, error = FALSE),
    "dgs-succession.txt [SpeciesParameters]: columns DGS does not read: Foo",
    fixed = TRUE
  )
  pre <- "dgs-succession.txt [SpeciesParameters]: "
  for (p in c(
    "columns missing: RootDepth",
    "not in the core species file: tsugcana",
    "species listed twice: abiebals",
    "core species with no row (their parameters default to 0): picemari",
    "CompLimit must be a number from 0.00000001 to 5: abiebals (0)",
    "AdvRoots must be TRUE or FALSE: abiebals (Y)"
  )) {
    expect_match(problems, paste0(pre, p), all = FALSE, fixed = TRUE)
  }
})

test_that("the CSV type check follows the parser that reads the file", {
  ## NECN's CSVParser has a TRUE/FALSE column type; the Library-Initial-Community@5dc6dd2 parser DGS
  ## uses has not (CSVParser.cs:60-110), so "TRUE" in a column of whole numbers cannot be stored
  spec <- data.frame(column = "AdvRoots", type = "bool", lo = -Inf, hi = Inf, required = TRUE)
  df <- data.frame(SpeciesCode = c("sp1", "sp2"), AdvRoots = c("1", "TRUE"))
  expect_match(
    .landis_check_csv_columns(df, spec, "SpeciesCode")$problems,
    paste0(
      "AdvRoots is read as TRUE or FALSE, the type of its first 5 rows, so these cannot be ",
      "stored: sp1 (1)"
    ),
    fixed = TRUE
  )
  expect_match(
    .landis_check_csv_columns(df, spec, "SpeciesCode", bools = FALSE)$problems,
    paste0(
      "AdvRoots is read as whole numbers, the type of its first 5 rows, so these cannot be ",
      "stored: sp2 (TRUE)"
    ),
    fixed = TRUE
  )

  ## a column of TRUE/FALSE is text to this parser, and Convert.ToBoolean("1") throws
  df <- data.frame(SpeciesCode = paste0("sp", 1:6), AdvRoots = c(rep(c("TRUE", "FALSE"), 2:3), "1"))
  expect_match(
    .landis_check_csv_columns(df, spec, "SpeciesCode", bools = FALSE)$problems,
    paste0(
      "AdvRoots is read as text, the type of its first 5 rows, so these cannot be read as TRUE or ",
      "FALSE: sp6 (1)"
    ),
    fixed = TRUE
  )
})

test_that("DGS fire reductions must cover the severities the fire extensions write", {
  skip_if_not_installed("terra")
  dir <- .add_dgs(local_landis_scenario())
  dgs <- fs::path(dir, "dgs-succession.txt")
  writeLines(grep("^5    ", readLines(dgs), value = TRUE, invert = TRUE), dgs)
  expect_match(
    validate_landis_scenario(dir, error = FALSE),
    paste0(
      "dgs-succession.txt [FireReductionParameters]: no row for fire severity, which Dynamic Fire ",
      "System can write: 5"
    ),
    all = FALSE,
    fixed = TRUE
  )
})

test_that("DGS warns on harvest prescriptions with no reduction row", {
  skip_if_not_installed("terra")
  ## DGS matches names exactly once trimmed of spaces, and for a prescription with no row it logs a
  ## line and applies no reductions (src/HarvestEffects.cs:178-191)
  harvest <- data.frame(
    PrescriptionName = c("MaxAgeClearcut", "Patch*"),
    DeadWoodReduction = c(0.5, 1),
    DeadLitterReduction = c(0.15, 1),
    SOMReduction = c(0.2, 1),
    CohortWoodRemoval = c(0.8, 1),
    CohortLeafRemoval = c(0.15, 1)
  )
  dir <- .add_dgs(local_landis_scenario(), harvest = harvest)
  .add_extension(
    dir,
    "Biomass Harvest",
    "biomass-harvest.txt",
    .harvest_lines(
      c("MaxAgeClearcut", "PatchCutting", "Unused"),
      c("MaxAgeClearcut", "PatchCutting")
    )
  )
  w <- capture_warnings(problems <- validate_landis_scenario(dir, error = FALSE))
  expect_equal(
    w,
    paste0(
      "dgs-succession.txt [HarvestReductionParameters]: no row for prescriptions in ",
      "biomass-harvest.txt; DGS only logs a line when they harvest and applies no reductions: ",
      "PatchCutting"
    )
  )
  expect_no_match(problems, "HarvestReductionParameters", fixed = TRUE)
})

test_that("the DGS SHAW/GIPL config names its five input files, and they exist", {
  skip_if_not_installed("terra")
  ## src/PlugIn.cs:942-966
  dir <- .add_dgs(local_landis_scenario())
  cfg <- fs::path(dir, "ShawGiplConfig.txt")
  writeLines(grep("^GiplProperties", readLines(cfg), value = TRUE, invert = TRUE), cfg)
  fs::file_delete(fs::path(dir, "SHAW/plants.csv"))

  problems <- validate_landis_scenario(dir, error = FALSE)
  pre <- "dgs-succession.txt [ShawGiplConfigFile]: "
  expect_match(problems, paste0(pre, "keys missing: GiplProperties"), all = FALSE, fixed = TRUE)
  expect_match(
    problems,
    paste0(pre, "files not found: ShawPlantTypes (SHAW/plants.csv)"),
    all = FALSE,
    fixed = TRUE
  )
})

test_that("DGS soil maps must hold values the parser accepts on active cells", {
  skip_if_not_installed("terra")
  dir <- .add_dgs(local_landis_scenario())
  active <- which(as.vector(t(.landis_test_mask())))
  set <- function(key, cells, values) {
    f <- fs::path(dir, paste0(key, ".tif"))
    r <- terra::rast(f)
    v <- terra::values(r, mat = FALSE)
    v[cells] <- values
    terra::values(r) <- v
    terra::writeRaster(r, paste0(f, ".new.tif"), datatype = "FLT4S", overwrite = TRUE)
    fs::file_move(paste0(f, ".new.tif"), f)
  }
  set("SoilBulkDensityMapName", active[1], 11)
  set("InitialSOC_PrimaryMapName", active[1], 1)
  ## DGS stops only when the wilting point is above field capacity (ReadMaps.cs:219-221)
  set("SoilWiltingPointMapName", active[2:3], c(0.15, 0.2))

  problems <- validate_landis_scenario(dir, error = FALSE)
  pre <- "dgs-succession.txt "
  for (p in c(
    "[SoilBulkDensityMapName]: 1 active cell(s) outside [0, 10]: 11",
    "[InitialSOC_PrimaryMapName]: 1 active cell(s) outside (1, 100000]: 1",
    "[SoilWiltingPointMapName]: wilting point is above field capacity on 1 active cell(s)"
  )) {
    expect_match(problems, paste0(pre, p), all = FALSE, fixed = TRUE)
  }
})

test_that("soil maps are read as stored, whatever value the map flags as NoData", {
  skip_if_not_installed("terra")
  ## LANDIS-II reads the stored values and ignores the NoData flag: Core8's DGS dead-wood map flags
  ## 255, the value its one active cell holds
  dir <- .add_dgs(local_landis_scenario())
  f <- fs::path(dir, "InitialDeadCoarseRootsMapName.tif")
  r <- terra::rast(f)
  terra::writeRaster(r, paste0(f, ".new.tif"), datatype = "FLT4S", NAflag = 50, overwrite = TRUE)
  fs::file_move(paste0(f, ".new.tif"), f)
  expect_true(anyNA(terra::values(terra::rast(f))))
  expect_equal(validate_landis_scenario(dir, error = FALSE), character(0))
})

test_that("CSV files are split as LANDIS-II's CSVParser splits them", {
  dir <- withr::local_tempdir()
  put <- function(name, bytes) {
    writeBin(bytes, fs::path(dir, name))
    name
  }
  ## one trailing comma on a line ends its last field (Library-Initial-Community@5dc6dd2,
  ## CSVParser.cs:18-35)
  df <- .landis_read_csv(dir, put("trail.csv", charToRaw("Year,Code\n0,a,\n0,b,\n")), TRUE)
  expect_equal(names(df), c("Year", "Code"))
  expect_equal(df$Code, c("a", "b"))
  ## the parser reads every line after the first as a row, a blank one included (CSVParser.cs:
  ## 89-101, 170-182); the file's line numbers of blank lines are kept for the checks
  df <- .landis_read_csv(dir, put("blank-rows.csv", charToRaw("Code\na\n\n  \nb\n\n")), TRUE)
  expect_equal(df$Code, c("a", "b"))
  expect_equal(attr(df, "blank_lines"), c(3L, 4L, 6L))
  ## a byte-order mark is not part of the first name
  bom <- as.raw(c(0xef, 0xbb, 0xbf))
  expect_equal(names(.landis_read_csv(dir, put("bom.csv", c(bom, charToRaw("Code\na\n"))))), "Code")
  ## a file of nothing but a byte-order mark or blank lines has no columns
  expect_equal(dim(.landis_read_csv(dir, put("bom-only.csv", bom))), c(0L, 0L))
  expect_equal(dim(.landis_read_csv(dir, put("blank.csv", charToRaw("\n\n")))), c(0L, 0L))
  ## text that is not UTF-8 is read, not an error
  latin1 <- c(charToRaw("Code,Esp"), as.raw(0xe8), charToRaw("ce\na,1\n"))
  df <- .landis_read_csv(dir, put("latin1.csv", latin1))
  expect_equal(df$Code, "a")
  expect_no_error(tolower(names(df)))
  ## a file R cannot read is skipped with a warning; Windows reports a directory's size as 0, so
  ## there it is skipped as an empty file
  skip_on_os("windows")
  fs::dir_create(fs::path(dir, "folder.csv"))
  expect_warning(
    expect_null(.landis_read_csv(dir, "folder.csv")),
    "folder.csv: cannot read as CSV",
    fixed = TRUE
  )
})

test_that("Biomass CSV columns are found whatever their case, as a .NET DataTable finds them", {
  skip_if_not_installed("terra")
  dir <- .add_biomass_tables(local_landis_scenario())
  lower <- function(df) stats::setNames(df, tolower(names(df)))
  .edit_csv(fs::path(dir, "biomass-species.csv"), lower)
  .edit_csv(fs::path(dir, "species-ecoregion.csv"), lower)
  expect_equal(validate_landis_scenario(dir, error = FALSE), character(0))
})

test_that("SHAW/GIPL config paths may be absolute", {
  skip_if_not_installed("terra")
  dir <- .add_dgs(local_landis_scenario())
  cfg <- fs::path(dir, "ShawGiplConfig.txt")
  ## forward slashes, so a Windows path's backslashes are not read as escapes by sub()
  abs <- gsub("\\", "/", dir, fixed = TRUE)
  writeLines(sub("\t\t(SHAW|GIPL)/", paste0("\t\t", abs, "/\\1/"), readLines(cfg)), cfg)
  expect_match(readLines(cfg), abs, all = FALSE, fixed = TRUE)
  expect_equal(validate_landis_scenario(dir, error = FALSE), character(0))
})

test_that("NECN and DGS tables are checked without the core species file or ecoregions map", {
  skip_if_not_installed("terra")
  for (succ in c("necn", "dgs")) {
    dir <- if (succ == "necn") {
      .add_necn(local_landis_scenario())
    } else {
      .add_dgs(local_landis_scenario())
    }
    .edit_csv(fs::path(dir, paste0(succ, "-species.csv")), function(df) {
      df$GDDMinimum[[1]] <- "0"
      df
    })
    .write_necn_map(fs::path(dir, "SoilDepthMapName.tif"), 0)
    fs::file_delete(fs::path(dir, c("species.txt", "ecoregions.tif")))

    expect_message(
      problems <- validate_landis_scenario(dir, error = FALSE),
      "no readable ecoregions map"
    )
    expect_match(problems, "file not found: species.txt", all = FALSE, fixed = TRUE)
    expect_match(
      problems,
      paste0(
        succ,
        "-succession.txt [SpeciesParameters]: GDDMinimum must be a whole number from 1 to 4000: ",
        "abiebals (0)"
      ),
      all = FALSE,
      fixed = TRUE
    )
    ## with no ecoregions map, no cell is known to be active
    expect_no_match(problems, "SoilDepthMapName", fixed = TRUE)
  }
})

test_that("maps stored south-up are read in the order LANDIS-II reads them", {
  skip_if_not_installed("terra")
  ## 4 x 3 cells with a south-up geotransform, holding 1..12 in file order
  expect_equal(.landis_raw_values(test_path("fixtures", "landis-output-south-up.tif")), 1:12)
  ## 15 x 1 cells with no geotransform, holding 3..17 in file order
  expect_equal(.landis_raw_values(test_path("fixtures", "landis-output-no-geotransform.tif")), 3:17)
})

## --- ForC Succession ------------------------------------------------------------------------------
##
## NOTE: rules from Extension-ForCS-Succession@ca3d760 (the release image's commit),
## src/utility/InputParameterParser.cs unless noted.

## A ForC Succession config for the fixture's three species on its two ecoregions, replacing Biomass
## Succession in the scenario.
.add_forc <- function(dir) {
  sp <- c("abiebals", "picemari", "pinubank")
  eco <- c("eco1", "eco2")
  g <- expand.grid(Ecoregion = eco, Species = sp, stringsAsFactors = FALSE)
  light <- data.frame(
    class = 1:5,
    X0 = c(1, 0.5, 0, 0, 0),
    X1 = c(0, 1, 0.5, 0, 0),
    X2 = c(0, 0, 1, 0.5, 0),
    X3 = c(0, 0, 0.5, 1, 0.5),
    X4 = c(0, 0, 0, 0, 1),
    X5 = c(0, 0, 0, 0, 0.5)
  )
  ForCS$new(
    path = dir,
    Timestep = 1,
    ForCSClimateFile = prepClimateFile(data.frame(Year = 0, Ecoregion = eco, AvgT = 5), path = dir),
    InitialCommunitiesFiles = fs::path(
      dir,
      c("initial-communities.csv", "initial-communities.tif")
    ),
    DisturbanceMatrixFile = prepDisturbanceMatrixFile(
      DisturbFireTransferDOM = data.frame(intensity = 1, from = 1, air = 0.5, dom = 0, fps = 0),
      DisturbOtherTransferDOM = data.frame(type = "wind", from = 8, air = 0, dom = 1, fps = 0),
      DisturbFireTransferBiomass = data.frame(intensity = 1, from = 1, air = 0, fps = 0, dom = 1),
      DisturbOtherTransferBiomass = data.frame(type = "wind", from = 1, air = 0, fps = 0, dom = 1),
      path = dir
    ),
    SnagFile = prepSnagFile(data.frame(sp = "pinubank", age = 40, tsd = 1, cause = "wind"), dir),
    OutputTables = data.frame(Biomass = 1, DOM_Pools = 1, Fluxes = 1, Summary = 1),
    ForCSMapControl = data.frame(a = 1, b = 1, c = 1, d = 1, e = 1, f = 1, g = 1),
    MapOutputInterval = 10,
    SpinUp = data.frame(Flag = 1, BiomassSpinUpFlag = 1, Tolerance = 1, MaxIter = 20),
    AvailableLightBiomass = data.frame(Class = 1:5, eco1 = c(30, 35, 55, 80, 100), eco2 = 50),
    LightEstablishmentTable = light,
    SpeciesParameters = data.frame(
      Species = sp,
      LeafLong = 3,
      MortalShape = 10,
      MerchMinAge = 5,
      MerchCurveA = 0.7546,
      MerchCurveB = 0.983,
      PropNonMerch = 0.25,
      GrowthShape = 0.9,
      ShadeTolerance = c(5L, 4L, 1L),
      FireTolerance = c(1L, 2L, 3L)
    ),
    DOMPools = data.frame(ID = 1:10, Name = paste("pool", 1:10), PropAir = 0.83),
    EcoSppDOMParameters = merge(
      g,
      data.frame(DOMPool = 1:10, DecayRate = 0.1, AmountT0 = 10, Q10 = 2)
    ),
    ForCSProportions = data.frame(a = 0.5, b = 0.5, c = 0.006, d = 0.032, e = 0.1),
    ANPPTimeSeries = cbind(Year = 0, g, ANPP = 648, `ANPP-Std` = 0.1),
    MaxBiomassTimeSeries = cbind(Year = 0, g, MaxBiomass = 15000),
    EstablishProbabilities = cbind(Year = 0, g, Probability = 0.1),
    RootDynamics = cbind(g, MinABio = 0, Ratio = 0.4, PropFine = 0.18, Fine = 0.6, Coarse = 0.02)
  )$write()
  scen <- fs::path(dir, "scenario.txt")
  from <- '"Biomass Succession"( +)biomass-succession.txt'
  writeLines(sub(from, '"ForC Succession"\\1forc-succession.txt', readLines(scen)), scen)
  invisible(dir)
}

test_that("a ForC scenario whose inputs agree with the core files validates", {
  skip_if_not_installed("terra")
  dir <- .add_forc(local_landis_scenario())
  expect_no_warning(problems <- validate_landis_scenario(dir, error = FALSE))
  expect_equal(problems, character(0))
})

test_that("ForC light and species tables must match the core files", {
  skip_if_not_installed("terra")
  dir <- .add_forc(local_landis_scenario())
  cfg <- fs::path(dir, "forc-succession.txt")
  ## the header names active ecoregions (:856-869); one with no column stops the run
  ## (PlugIn.cs:428-433)
  .edit_lines(cfg, "^   eco1   eco2$", "   eco1   eco3")
  ## core species, each once (:367-425); MerchMinAge above longevity only prints
  ## (InputParameters.cs:558-559)
  .edit_lines(cfg, "^picemari  ", "picemarx  ")
  .edit_lines(cfg, "^pinubank  3  10  5  ", "pinubank  3  10  150  ")

  expect_warning(
    problems <- validate_landis_scenario(dir, error = FALSE),
    "forc-succession.txt [SpeciesParameters]: MerchMinAge above the species' longevity, so no stems become merchantable: pinubank (150 > 100)",
    fixed = TRUE
  )
  expect_contains(
    problems,
    paste0(
      "forc-succession.txt [",
      c(
        "AvailableLightBiomass]: not in the ecoregions file: eco3",
        "AvailableLightBiomass]: no column for active ecoregion: eco2",
        "SpeciesParameters]: not in the core species file: picemarx",
        "SpeciesParameters]: core species with no row: picemari"
      )
    )
  )
})

test_that("ForC CSV tables need a row for every active ecoregion and species", {
  skip_if_not_installed("terra")
  dir <- .add_forc(local_landis_scenario())
  ## ForCS counts rows (:504-507), so a repeated row hides the missing one
  .edit_csv(fs::path(dir, "ForCS_EcoSppDOMParameters.csv"), function(df) {
    drop <- df$Ecoregion == "eco2" & df$Species == "abiebals" & df$DOMPool == "10"
    rbind(df[!drop, ], df[1, ])
  })
  ## a Year 0 row for each pair (:574-583)
  .edit_csv(fs::path(dir, "ForCS_ANPPTimeSeries.csv"), function(df) {
    df$Year[df$Ecoregion == "eco1" & df$Species == "picemari"] <- "10"
    df$Foo <- "1"
    df
  })
  .edit_csv(fs::path(dir, "ForCS_EstablishProbabilities.csv"), function(df) {
    df$Species[[1]] <- "tsugcana"
    df
  })

  expect_warning(
    problems <- validate_landis_scenario(dir, error = FALSE),
    "forc-succession.txt [ANPPTimeSeries]: columns ForC Succession does not read: Foo",
    fixed = TRUE
  )
  expect_contains(
    problems,
    paste0(
      "forc-succession.txt [",
      c(
        "EcoSppDOMParameters]: listed twice: eco1 abiebals pool 1",
        "EcoSppDOMParameters]: active ecoregion, species and pool with no row: eco2 abiebals pool 10",
        "ANPPTimeSeries]: active ecoregion and species with no Year 0 row: eco1 picemari",
        "EstablishProbabilities]: species not in the core species file: tsugcana",
        "EstablishProbabilities]: active ecoregion and species with no Year 0 row: eco1 abiebals"
      )
    )
  )
})

test_that("ForC inputs are not checked against core files that are missing", {
  ## the core-file checks report those files; nothing here can be compared
  expect_identical(.landis_check_forc_succession(tempdir(), "forc.txt", NA, NA), character(0))
})

test_that("ForC roots, climate and snags must match the core files", {
  skip_if_not_installed("terra")
  dir <- .add_forc(local_landis_scenario())
  ## a MinABio 0 row for each pair (:665-710)
  .edit_lines(fs::path(dir, "forc-succession.txt"), "^eco2  pinubank  0  ", "eco2  pinubank  100  ")
  ## a Year 0 row for each active ecoregion (EcoregionData.cs:182-213)
  .edit_lines(fs::path(dir, "ForCS_climate.txt"), "^0  eco2  5$", "5  eco2  5")
  ## core species (InputSnagParser.cs:80-82)
  .edit_lines(fs::path(dir, "ForCS_snags.txt"), "^pinubank  ", "pinubankx  ")

  expect_contains(
    validate_landis_scenario(dir, error = FALSE),
    paste0(
      "forc-succession.txt [",
      c(
        "RootDynamics]: active ecoregion and species with no MinABio 0 row: eco2 pinubank",
        "ForCSClimateFile ForCS_climate.txt]: active ecoregion with no Year 0 row: eco2",
        "SnagFile ForCS_snags.txt]: not in the core species file: pinubankx"
      )
    )
  )
})

## The fixture's scenario switched to PnET-Succession, with species and ecoregion tables that match
## its core files and a climate file that covers spin-up and the run. `species` and `climate` edit
## the tables before they are written; `...` goes to PnETSuccession$new().
.add_pnet <- function(dir, start_year = 2000L, species = identity, climate = identity, ...) {
  spp <- read_pnet_parameters(pnet_fixture("PnETSpeciesParameters.txt"))$table
  spp <- spp[rep(which(spp$SpeciesCode == "abiebals"), 3L), ]
  spp$SpeciesCode <- c("abiebals", "picemari", "pinubank")
  prepPnETSpeciesParameters(species(spp), path = dir, filename = "pnet-species.txt")
  file.copy(pnet_fixture("GenericPnETParameters.txt"), fs::path(dir, "pnet-generic.txt"))
  prepPnETEcoregionParameters(
    data.frame(
      EcoregionName = c("eco1", "eco2"),
      RootingDepth = 1000,
      SoilType = c("CLAY", "SAND"),
      PrecLossFrac = 0,
      ClimateFileName = "pnet-climate.txt"
    ),
    path = dir,
    filename = "pnet-ecoregions.txt"
  )
  prepPnETClimateFile(
    climate(data.frame(
      Year = "1900-2100",
      Month = 1:12,
      TMax = 20,
      TMin = 5,
      PAR = 800,
      Prec = 100,
      CO2 = 350
    )),
    path = dir,
    filename = "pnet-climate.txt"
  )
  PnETSuccession$new(
    path = dir,
    Timestep = 10L,
    StartYear = start_year,
    Latitude = 42,
    InitialCommunities = fs::path(dir, "initial-communities.csv"),
    InitialCommunitiesMap = fs::path(dir, "initial-communities.tif"),
    PnETGenericParameters = fs::path(dir, "pnet-generic.txt"),
    PnETSpeciesParameters = fs::path(dir, "pnet-species.txt"),
    EcoregionParameters = fs::path(dir, "pnet-ecoregions.txt"),
    ...
  )$write()
  scen <- fs::path(dir, "scenario.txt")
  from <- '"Biomass Succession"( +)biomass-succession.txt'
  writeLines(sub(from, '"PnET-Succession"\\1pnet-succession.txt', readLines(scen)), scen)
  invisible(dir)
}

.pnet_rewrite <- function(dir, file, type, fn) {
  f <- fs::path(dir, file)
  .pnetWriteTable(fn(read_pnet_parameters(f)$table), type, f)
}

test_that("a PnET scenario whose inputs agree with the core files validates", {
  skip_if_not_installed("terra")
  dir <- .add_pnet(local_landis_scenario())
  expect_no_warning(problems <- validate_landis_scenario(dir, error = FALSE))
  expect_equal(problems, character(0))
})

test_that("PnET species and ecoregion tables must name the core species and ecoregions", {
  skip_if_not_installed("terra")
  dir <- .add_pnet(local_landis_scenario())
  .pnet_rewrite(dir, "pnet-species.txt", "PnETSpeciesParameters", function(x) {
    x$SpeciesCode <- c("Abiebals", "picemari", "piceglau")
    x[c(1, 2, 2, 3), ]
  })
  .pnet_rewrite(dir, "pnet-ecoregions.txt", "EcoregionParameters", function(x) {
    x$EcoregionName <- c("Eco1", "eco3")
    x
  })

  p <- validate_landis_scenario(dir, error = FALSE)
  sp <- "pnet-succession.txt [PnETSpeciesParameters pnet-species.txt]: "
  eco <- "pnet-succession.txt [EcoregionParameters pnet-ecoregions.txt]: "
  expect_contains(
    p,
    c(
      paste0(sp, "not in the core species file: piceglau"),
      paste0(sp, "listed twice: picemari"),
      paste0(sp, "core species with no row, in matching case: abiebals, pinubank"),
      paste0(eco, "not in the ecoregions file: eco3"),
      paste0(eco, "active ecoregions with no row, in matching case: eco1, eco2")
    )
  )
})

test_that("a one-row PnET table, which applies to all, gives a warning", {
  skip_if_not_installed("terra")
  dir <- .add_pnet(local_landis_scenario())
  .pnet_rewrite(dir, "pnet-species.txt", "PnETSpeciesParameters", function(x) x[1, ])
  .pnet_rewrite(dir, "pnet-ecoregions.txt", "EcoregionParameters", function(x) x[1, ])

  w <- character(0)
  p <- withCallingHandlers(validate_landis_scenario(dir, error = FALSE), warning = function(cnd) {
    w <<- c(w, conditionMessage(cnd))
    invokeRestart("muffleWarning")
  })
  expect_equal(p, character(0))
  expect_match(
    w,
    "pnet-species.txt has one row, which PnET-Succession applies to all 3 species",
    all = FALSE
  )
  expect_match(
    w,
    "pnet-ecoregions.txt has one row, which PnET-Succession applies to all 2 active",
    all = FALSE
  )
})

test_that("PnET SoilType must be a soil code of the Saxton and Rawls table in use", {
  skip_if_not_installed("terra")
  dir <- .add_pnet(local_landis_scenario())
  .pnet_rewrite(dir, "pnet-ecoregions.txt", "EcoregionParameters", function(x) {
    x$SoilType <- c("clay", "SAND")
    x
  })
  expect_contains(
    validate_landis_scenario(dir, error = FALSE),
    paste(
      "pnet-succession.txt [EcoregionParameters pnet-ecoregions.txt]: SoilType is not a SoilCode",
      "of the default Saxton and Rawls table, in matching case: eco1 (clay)"
    )
  )

  sr <- defaultPnETSaxtonRawls()
  prepPnETSaxtonRawlsParameters(sr[sr$SoilCode != "SAND", ], path = dir, filename = "sr.txt")
  .add_pnet(dir, SaxtonAndRawlsParameters = fs::path(dir, "sr.txt"))
  expect_contains(
    validate_landis_scenario(dir, error = FALSE),
    paste(
      "pnet-succession.txt [EcoregionParameters pnet-ecoregions.txt]: SoilType is not a SoilCode",
      "of sr.txt, in matching case: eco2 (SAND)"
    )
  )
})

test_that("PnET climate files must exist and cover spin-up and the run", {
  skip_if_not_installed("terra")
  dir <- .add_pnet(local_landis_scenario(), climate = function(x) {
    rbind(transform(x, Year = "1960-2100"), transform(x, Year = "2000"))
  })

  ## the oldest initial cohort is 50, so spin-up starts in 1951; the run is 2000 to 2009
  expect_warning(
    p <- validate_landis_scenario(dir, error = FALSE),
    "[ClimateFileName pnet-climate.txt]: rows overlap, and PnET-Succession uses the first that matches: 2000-01",
    fixed = TRUE
  )
  expect_contains(
    p,
    paste0(
      "pnet-succession.txt [ClimateFileName pnet-climate.txt]: months with no climate row ",
      "(spin-up from 1951, run to 2009): 1951-01, 1951-02, 1951-03, 1951-04, 1951-05, 1951-06, ",
      "1951-07, 1951-08, 1951-09, 1951-10, ... (108 in all)"
    )
  )

  fs::file_delete(fs::path(dir, "pnet-climate.txt"))
  expect_contains(
    validate_landis_scenario(dir, error = FALSE),
    "pnet-succession.txt [ClimateFileName]: climate files not found: pnet-climate.txt"
  )
})

test_that("PnET StartYear must allow spin-up for the oldest initial cohort", {
  skip_if_not_installed("terra")
  dir <- .add_pnet(local_landis_scenario(), start_year = 40L, climate = function(x) {
    transform(x, Year = "0001-2100")
  })
  expect_contains(
    validate_landis_scenario(dir, error = FALSE),
    paste(
      "pnet-succession.txt [StartYear]: 40 is below the oldest initial cohort age, 50,",
      "so spin-up would start before year 1"
    )
  )
})

test_that("PnET climate with ozone needs O3StomataSens for every species", {
  skip_if_not_installed("terra")
  dir <- .add_pnet(local_landis_scenario(), climate = function(x) transform(x, O3 = 10))
  expect_contains(
    validate_landis_scenario(dir, error = FALSE),
    paste0(
      "pnet-succession.txt [O3StomataSens]: pnet-climate.txt has ozone, so each species needs ",
      "Sensitive, Sens, Tolerant, Tol, Intermediate or Int: abiebals (NA), picemari (NA), ",
      "pinubank (NA)"
    )
  )

  dir <- .add_pnet(
    local_landis_scenario(),
    climate = function(x) transform(x, O3 = 10),
    species = function(x) transform(x, O3StomataSens = "Sens")
  )
  expect_equal(validate_landis_scenario(dir, error = FALSE), character(0))
})

test_that("PnET output sites must be active cells of the map", {
  skip_if_not_installed("terra")
  dir <- local_landis_scenario()
  sites <- prepPNEToutputsites(
    data.frame(Site = c("ok", "inactive", "outside"), Row = c(1, 4, 7), Column = c(1, 1, 1)),
    path = dir,
    filename = "sites.txt"
  )
  .add_pnet(dir, PNEToutputsites = sites)
  p <- validate_landis_scenario(dir, error = FALSE)
  expect_contains(
    p,
    c(
      "pnet-succession.txt [PNEToutputsites sites.txt]: outside the 6 x 5 map: outside (row 7, column 1)",
      "pnet-succession.txt [PNEToutputsites sites.txt]: not an active cell: inactive (row 4, column 1)"
    )
  )
})

test_that("PnET litter and woody debris maps must hold values PnET-Succession accepts", {
  skip_if_not_installed("terra")
  dir <- local_landis_scenario()
  .write_necn_map(fs::path(dir, "litter.tif"), 6000.5)
  .write_necn_map(fs::path(dir, "woody.tif"), 100)
  .add_pnet(
    dir,
    LitterMap = fs::path(dir, "litter.tif"),
    WoodyDebrisMap = fs::path(dir, "woody.tif")
  )
  p <- validate_landis_scenario(dir, error = FALSE)
  expect_length(grep("WoodyDebrisMap", p), 0L)
  expect_contains(
    p,
    paste(
      "pnet-succession.txt [LitterMap]: 14 active cell(s) outside [0, 5176.124]",
      "(LANDIS-II drops the fraction first): 6000.5"
    )
  )
})

test_that("the validator reports PnET parameter values check_pnet_parameters refuses", {
  skip_if_not_installed("terra")
  dir <- .add_pnet(local_landis_scenario())
  writeLines(
    sub("^IMAX.*", "IMAX  0", readLines(fs::path(dir, "pnet-generic.txt"), warn = FALSE)),
    fs::path(dir, "pnet-generic.txt")
  )
  expect_match(
    validate_landis_scenario(dir, error = FALSE),
    "pnet-generic.txt: IMAX must be a whole number from 1 to 65535: 0",
    fixed = TRUE,
    all = FALSE
  )
})

test_that("PnET climate files of inactive ecoregions are not needed", {
  skip_if_not_installed("terra")
  dir <- .add_pnet(local_landis_scenario())
  .edit_lines(fs::path(dir, "ecoregions.txt"), "^   yes     2", "   no      2")
  .pnet_rewrite(dir, "pnet-ecoregions.txt", "EcoregionParameters", function(x) {
    x$ClimateFileName <- c("pnet-climate.txt", "missing.txt")
    x
  })
  expect_no_match(validate_landis_scenario(dir, error = FALSE), "missing.txt", fixed = TRUE)
})

test_that("PnET spin-up starts from initial ages capped below longevity", {
  skip_if_not_installed("terra")
  ## pinubank lives 100 years, so an age of 150 is read as 100 - Timestep = 90
  dir <- .add_pnet(local_landis_scenario(), start_year = 95L, climate = function(x) {
    transform(x, Year = "0006-2100")
  })
  .edit_csv(fs::path(dir, "initial-communities.csv"), function(x) {
    x$CohortAge[x$SpeciesName == "pinubank"] <- "150"
    x
  })
  p <- validate_landis_scenario(dir, error = FALSE)
  expect_match(p, "older than the species' Longevity", all = FALSE)
  expect_no_match(p, "StartYear|ClimateFileName")
})

test_that("PnET NoSpinup skips spin-up only for communities with biomass", {
  skip_if_not_installed("terra")
  dir <- .add_pnet(local_landis_scenario(), climate = function(x) transform(x, Year = "1960-2100"))
  writeLines(
    c(
      readLines(fs::path(dir, "pnet-generic.txt"), warn = FALSE),
      "InitialCommunitiesSpinup  NoSpinup"
    ),
    fs::path(dir, "pnet-generic.txt")
  )
  expect_equal(validate_landis_scenario(dir, error = FALSE), character(0))

  ## community 2, abiebals aged 50, gives no biomass, so its sites spin up from 1951
  .edit_csv(fs::path(dir, "initial-communities.csv"), function(x) {
    x$CohortBiomass[x$MapCode == "2"] <- "0"
    x
  })
  expect_match(
    validate_landis_scenario(dir, error = FALSE),
    "months with no climate row (spin-up from 1951, run to 2009): 1951-01",
    fixed = TRUE,
    all = FALSE
  )
})

test_that("the oldest PnET cohort is 0 where no community gives an age", {
  skip_if_not_installed("terra")
  dir <- local_landis_scenario()
  .edit_csv(fs::path(dir, "initial-communities.csv"), function(x) {
    x$CohortAge <- NA
    x
  })
  expect_no_warning(
    age <- .landis_pnet_oldest(
      fs::path(dir, "initial-communities.csv"),
      fs::path(dir, "initial-communities.tif"),
      fs::path(dir, "ecoregions.txt"),
      fs::path(dir, "ecoregions.tif")
    )
  )
  expect_equal(unname(age[c("eco1", "eco2")]), c(0, 0))
})

test_that("PnET climate a disturbance could read gives a warning", {
  skip_if_not_installed("terra")
  ## Dynamic Fire runs every year. A disturbed site regrows from StartYear + t - Timestep, so with
  ## Duration 18 a fire in year 18 reads 2008 to 2015, past the last full step's 2009.
  dir <- .add_pnet(local_landis_scenario(), climate = function(x) transform(x, Year = "1900-2012"))
  .edit_lines(fs::path(dir, "scenario.txt"), "^Duration.*", "Duration  18")
  late <- paste(
    "pnet-succession.txt [ClimateFileName pnet-climate.txt]: months with no climate row that",
    "PnET-Succession reads only if a disturbance regrows a site then: 2013-01"
  )
  expect_warning(p <- validate_landis_scenario(dir, error = FALSE), late, fixed = TRUE)
  expect_equal(p, character(0))

  ## without spin-up, a fire in year 1 reads 1991
  dir <- .add_pnet(local_landis_scenario(), climate = function(x) transform(x, Year = "2000-2100"))
  writeLines(
    c(
      readLines(fs::path(dir, "pnet-generic.txt"), warn = FALSE),
      "InitialCommunitiesSpinup  NoSpinup"
    ),
    fs::path(dir, "pnet-generic.txt")
  )
  expect_warning(
    p <- validate_landis_scenario(dir, error = FALSE),
    "regrows a site then: 1991-01",
    fixed = TRUE
  )
  expect_equal(p, character(0))
})

test_that("PnET ozone outside the years read needs no O3StomataSens", {
  skip_if_not_installed("terra")
  dir <- .add_pnet(local_landis_scenario(), climate = function(x) {
    rbind(transform(x, Year = "1900-2049", O3 = 0), transform(x, Year = "2050-2100", O3 = 10))
  })
  expect_equal(validate_landis_scenario(dir, error = FALSE), character(0))
})

test_that("PnET output sites are placed as PnET-Succession places them", {
  skip_if_not_installed("terra")
  dir <- local_landis_scenario()
  ## map coordinates win over Row and Column: row 1, column 1 is active, row 4 is not
  sites <- .pnetWriteTable(
    data.frame(
      Site = "a",
      Row = 4,
      Column = 1,
      MapCoordinatesX = 50,
      MapCoordinatesY = 550,
      MapCoordinatesMaxX = 500,
      MapCoordinatesMaxY = 600
    ),
    "PNEToutputsites",
    fs::path(dir, "sites.txt")
  )
  .add_pnet(dir, PNEToutputsites = sites)
  expect_equal(validate_landis_scenario(dir, error = FALSE), character(0))

  ## headers are matched in case; names are not
  .pnetWriteTable(data.frame(Site = c("a", "A"), row = 1, column = 1:2), "PNEToutputsites", sites)
  expect_contains(
    validate_landis_scenario(dir, error = FALSE),
    paste0(
      "pnet-succession.txt [PNEToutputsites sites.txt]: ",
      c(
        "site names listed twice, ignoring case: A",
        paste(
          "needs columns Row and Column, or MapCoordinatesX, MapCoordinatesY, MapCoordinatesMaxX",
          "and MapCoordinatesMaxY, in matching case"
        )
      )
    )
  )
})

test_that("PnET checks stop at the parameter files when a core file is missing", {
  skip_if_not_installed("terra")
  dir <- .add_pnet(local_landis_scenario())
  scen <- fs::path(dir, "scenario.txt")
  expect_identical(
    .landis_check_pnet_succession(dir, "pnet-succession.txt", scen, NA, NA, NA),
    character(0)
  )
})

test_that("a PnET ClimateFileName in the generic file applies to every ecoregion", {
  skip_if_not_installed("terra")
  dir <- .add_pnet(local_landis_scenario(), climate = function(x) transform(x, Year = "1960-2100"))
  .pnet_rewrite(dir, "pnet-ecoregions.txt", "EcoregionParameters", function(x) {
    x[names(x) != "ClimateFileName"]
  })
  writeLines(
    c(
      readLines(fs::path(dir, "pnet-generic.txt"), warn = FALSE),
      "ClimateFileName  pnet-climate.txt"
    ),
    fs::path(dir, "pnet-generic.txt")
  )
  expect_match(
    validate_landis_scenario(dir, error = FALSE),
    "[ClimateFileName pnet-climate.txt]: months with no climate row (spin-up from 1951",
    fixed = TRUE,
    all = FALSE
  )
})

test_that("PnET ozone is checked in every row when the years read are not known", {
  skip_if_not_installed("terra")
  ## StartYear below the oldest cohort leaves the years read unknown; a one-row species table
  ## applies to every species
  dir <- .add_pnet(
    local_landis_scenario(),
    start_year = 40L,
    climate = function(x) transform(x, Year = "0001-2100", O3 = 10),
    species = function(x) x[1, ]
  )
  p <- suppressWarnings(validate_landis_scenario(dir, error = FALSE))
  expect_contains(
    p,
    paste0(
      "pnet-succession.txt [O3StomataSens]: pnet-climate.txt has ozone, so each species needs ",
      "Sensitive, Sens, Tolerant, Tol, Intermediate or Int: abiebals (NA), picemari (NA), ",
      "pinubank (NA)"
    )
  )
})

test_that("PnET climate and cohort readers give up on files they cannot use", {
  skip_if_not_installed("terra")
  tmp <- withr::local_tempdir()
  f <- fs::path(tmp, "climate.txt")
  writeLines("Year Month TMax", f)
  expect_null(.landis_pnet_climate(f))
  writeLines(c("Month TMax", "1 20"), f)
  expect_null(.landis_pnet_climate(f))

  dir <- local_landis_scenario()
  ic <- fs::path(dir, "initial-communities.csv")
  args <- list(ic, fs::path(dir, "initial-communities.tif"), fs::path(dir, "ecoregions.txt"))
  oldest <- function(eco_map = fs::path(dir, "ecoregions.tif")) {
    unname(do.call(.landis_pnet_oldest, c(args, eco_map))[c("eco1", "eco2")])
  }
  expect_equal(oldest(fs::path(dir, "none.tif")), c(NA_real_, NA_real_))
  .landis_write_map(fs::path(dir, "small.tif"), rep(1L, 4L), 2L, 2L)
  expect_equal(oldest(fs::path(dir, "small.tif")), c(NA_real_, NA_real_))
  .edit_csv(ic, function(x) x[names(x) != "CohortAge"])
  expect_equal(oldest(), c(NA_real_, NA_real_))
})

test_that("PnET disturbance steps read the years PnET-Succession grows a site over", {
  expect_identical(.landis_pnet_disturbance_years(2000, 10, 10, numeric(0)), numeric(0))
  expect_identical(.landis_pnet_disturbance_years(2000, 10, 10, 20), numeric(0))
  ## a fire in year 3 grows its sites over 1993 to 1995, one in year 18 over 2008 to 2015
  expect_equal(.landis_pnet_disturbance_years(2000, 10, 3, 3), 1993:1995)
  expect_equal(range(.landis_pnet_disturbance_years(2000, 10, 18, 1)), c(1991, 2015))
})

## --- Biomass Harvest and Magic Harvest ----------------------------------------------------------

## A Biomass Harvest config in `dir`, listed after Dynamic Fuels. Management area 1 is the first map
## row, area 2 the next two (only the first three rows are active); each row is a stand unless
## `stands` gives the stand codes by cell.
.add_biomass_harvest <- function(
  dir,
  prescriptions = c(
    "Prescription    R",
    "StandRanking    MaxCohortAge",
    "SiteSelection    Complete",
    "CohortsRemoved    ClearCut"
  ),
  impl = "1    R    10%",
  stands = NULL
) {
  nr <- 6L
  nc <- 5L
  row <- rep(seq_len(nr), each = nc)
  .landis_write_map(
    fs::path(dir, "mgmt.tif"),
    ifelse(row == 1L, 1L, ifelse(row <= 3L, 2L, 0L)),
    nr,
    nc
  )
  .landis_write_map(fs::path(dir, "stands.tif"), stands %||% ifelse(row <= 3L, row, 0L), nr, nc)
  writeLines(
    c(
      'LandisData  "Biomass Harvest"',
      "Timestep    5",
      "ManagementAreas    mgmt.tif",
      "Stands    stands.tif",
      prescriptions,
      "HarvestImplementations",
      impl,
      "PrescriptionMaps    harvest/prescripts-{timestep}.tif",
      "EventLog    harvest/log.csv",
      "SummaryLog    harvest/summary.csv"
    ),
    fs::path(dir, "biomass-harvest.txt")
  )
  scen <- fs::path(dir, "scenario.txt")
  s <- readLines(scen)
  if (!any(grepl("biomass-harvest.txt", s, fixed = TRUE))) {
    s <- append(
      s,
      '   "Biomass Harvest"    biomass-harvest.txt',
      after = grep("Dynamic Fuel System", s)
    )
    writeLines(s, scen)
  }
  invisible(dir)
}

## The problems and warnings of validating `dir`.
.validate_with_warnings <- function(dir) {
  w <- character(0)
  p <- withCallingHandlers(validate_landis_scenario(dir, error = FALSE), warning = function(cnd) {
    w <<- c(w, conditionMessage(cnd))
    invokeRestart("muffleWarning")
  })
  list(problems = p, warnings = w)
}

test_that("a minimal Biomass Harvest scenario validates", {
  skip_if_not_installed("terra")
  dir <- .add_biomass_harvest(local_landis_scenario())
  expect_equal(.validate_with_warnings(dir), list(problems = character(0), warnings = character(0)))
})

test_that("species in Biomass Harvest tables must be in the species file", {
  skip_if_not_installed("terra")
  ## SH src/BasicParameterParser.cs:89-98, HM src/InputParametersParser.cs:500-688: "{0} is not a
  ## species name"
  dir <- .add_biomass_harvest(
    local_landis_scenario(),
    prescriptions = c(
      "Prescription    Econ",
      "StandRanking    Economic",
      ">> Species    Economic Rank    Minimum Age",
      "acersacc    100    60",
      "abiebals    50    60",
      "ForestTypeTable",
      "Required    10-50    highest    picemari querrubr",
      "SiteSelection    Complete",
      "CohortsRemoved    SpeciesList",
      "pinubank    All",
      "tsugcana    10",
      "Plant    betupapy abiebals"
    ),
    impl = "1    Econ    10%"
  )
  p <- validate_landis_scenario(dir, error = FALSE)
  expect_match(
    p,
    "biomass-harvest.txt: Prescription Econ [EconomicRankTable]: species not in the species file: acersacc",
    fixed = TRUE,
    all = FALSE
  )
  expect_match(
    p,
    "[ForestTypeTable]: species not in the species file: querrubr",
    fixed = TRUE,
    all = FALSE
  )
  expect_match(
    p,
    "[SpeciesList]: species not in the species file: tsugcana",
    fixed = TRUE,
    all = FALSE
  )
  expect_match(p, "[Plant]: species not in the species file: betupapy", fixed = TRUE, all = FALSE)
  expect_length(p, 4L)
})

test_that("a FireHazard ranking needs Dynamic Fuels", {
  skip_if_not_installed("terra")
  ## HM src/stand-ranking/FireRiskRank.cs:27-42 reads Dynamic Fuels' fuel type with no null check
  dir <- .add_biomass_harvest(
    local_landis_scenario(),
    prescriptions = c(
      "Prescription    Fuel",
      "StandRanking    FireHazard",
      "2    50",
      "SiteSelection    Complete",
      "CohortsRemoved    ClearCut"
    ),
    impl = "1    Fuel    10%"
  )
  expect_equal(validate_landis_scenario(dir, error = FALSE), character(0))
  scen <- fs::path(dir, "scenario.txt")
  writeLines(grep("Dynamic Fuel System", readLines(scen), value = TRUE, invert = TRUE), scen)
  expect_match(
    validate_landis_scenario(dir, error = FALSE),
    "biomass-harvest.txt: FireHazard ranking without Dynamic Fuel System",
    fixed = TRUE,
    all = FALSE
  )
})

test_that("prescriptions and implementations that never harvest warn", {
  skip_if_not_installed("terra")
  dir <- .add_biomass_harvest(
    local_landis_scenario(),
    prescriptions = c(
      "Prescription    Wind",
      "StandRanking    TimeSinceDisturbance",
      "TimeSinceLastWind    10",
      "SiteSelection    Complete",
      "CohortsRemoved    ClearCut",
      "Prescription    Salvage",
      "StandRanking    MaxCohortAge",
      "PresalvageYears    5",
      "MinimumAge    300",
      "SiteSelection    Complete",
      "CohortsRemoved    ClearCut"
    ),
    ## Timestep 5 and Duration 10: years 6-9 hold no harvest step, nor does 12 onward
    impl = c(
      "1    Wind    10%",
      "1    Salvage    10%    6    9",
      "2    Salvage    10%    12",
      "3    Wind    5%"
    )
  )
  v <- .validate_with_warnings(dir)
  expect_equal(v$problems, character(0))
  ## the fixture's Dynamic Fire System sets the time since the last fire, but no extension sets it for
  ## wind (HM src/stand-ranking/TimeSinceLastWind.cs:27-45) or BDA's next outbreak (Presalvage.cs)
  expect_match(v$warnings, "TimeSinceLastWind.*no wind extension.*: Wind$", all = FALSE)
  expect_match(v$warnings, "PresalvageYears.*no Climate BDA.*: Salvage$", all = FALSE)
  expect_match(
    v$warnings,
    "MinimumAge above every species' longevity \\(250\\).*: Salvage \\(300\\)$",
    all = FALSE
  )
  expect_match(
    v$warnings,
    "no harvest step.*: row 2 \\(Salvage, 6-9\\), row 3 \\(Salvage, 12-10\\)$",
    all = FALSE
  )
  ## HM src/ManagementAreas.cs:52-63: an area with no cells has no stands
  expect_match(
    v$warnings,
    "management areas in HarvestImplementations on no active cell.*: 3$",
    all = FALSE
  )
  expect_length(v$warnings, 5L)
})

test_that("implementations past Duration, or repeated, stop", {
  skip_if_not_installed("terra")
  ## HM src/InputParametersParser.cs:975-1039
  dir <- .add_biomass_harvest(
    local_landis_scenario(),
    impl = c("1    R    10%    0    20", "2    R    10%", "2    R    20%    0    10")
  )
  p <- validate_landis_scenario(dir, error = FALSE)
  expect_match(
    p,
    "EndTime after the scenario's Duration \\(10\\).*: row 1 \\(R\\) \\(20\\)$",
    all = FALSE
  )
  expect_match(
    p,
    "applied twice to a management area for the same years.*: row 3 \\(R\\)$",
    all = FALSE
  )
  expect_length(p, 2L)
})

test_that("a stand in two management areas with implementations stops", {
  skip_if_not_installed("terra")
  ## HM src/Stands.cs:46-61: "Stand {0} is in management areas {1} and {2}"
  one <- ifelse(rep(1:6, each = 5L) <= 3L, 7L, 0L)
  dir <- .add_biomass_harvest(
    local_landis_scenario(),
    impl = c("1    R    10%", "2    R    10%"),
    stands = one
  )
  expect_match(
    validate_landis_scenario(dir, error = FALSE),
    "stands in more than one management area.*: 7 \\(1 and 2\\)$",
    all = FALSE
  )
  ## sites of an area with no implementation are skipped
  .add_biomass_harvest(dir, impl = "1    R    10%", stands = one)
  expect_equal(validate_landis_scenario(dir, error = FALSE), character(0))
})

## A Land Use Plus config whose land-cover changes are `changes`, listed before or after Biomass
## Harvest.
.add_land_use <- function(dir, changes, first = TRUE) {
  writeLines(
    c('LandisData  "Land Use"', paste("LandCoverChange   ", changes)),
    fs::path(dir, "land-use.txt")
  )
  scen <- fs::path(dir, "scenario.txt")
  s <- grep("land-use.txt", readLines(scen), value = TRUE, invert = TRUE, fixed = TRUE)
  at <- grep("biomass-harvest.txt", s, fixed = TRUE)
  writeLines(append(s, '   "Land Use"    land-use.txt', after = if (first) at - 1L else at), scen)
  invisible(dir)
}

test_that("partial thinning stops when Land Use leaves its own age reader in place", {
  skip_if_not_installed("terra")
  ## Library-Biomass-Harvest db57937 src/PartialThinning.cs:22-31, 212-224 and Land Use Plus
  ## src/ParameterParser.cs:187, 202: the last InsectDefoliation change registers an age reader that
  ## drops Biomass Harvest's percentages, so its thinning removes whole cohorts
  dir <- .add_biomass_harvest(
    local_landis_scenario(),
    prescriptions = c(
      "Prescription    Thin",
      "StandRanking    MaxCohortAge",
      "SiteSelection    Complete",
      "CohortsRemoved    SpeciesList",
      "pinubank    10-50 (30%)"
    ),
    impl = "1    Thin    10%"
  )
  .add_land_use(dir, c("RemoveTrees", "InsectDefoliation"))
  expect_match(
    validate_landis_scenario(dir, error = FALSE),
    "biomass-harvest.txt: prescriptions that thin by percentage.*land-use.txt.*: Thin$",
    all = FALSE
  )
  .add_land_use(dir, c("InsectDefoliation", "RemoveTrees"))
  expect_equal(validate_landis_scenario(dir, error = FALSE), character(0))
  .add_land_use(dir, c("RemoveTrees", "InsectDefoliation"), first = FALSE)
  expect_equal(validate_landis_scenario(dir, error = FALSE), character(0))

  ## Magic Harvest re-reads the file after every extension has loaded
  writeLines(
    c(
      'LandisData  "Magic Harvest"',
      "Timestep    10",
      "HarvestExtensionParameterFile    biomass-harvest.txt",
      "ProcessToLaunch    echo",
      "ProcessArguments    {none}"
    ),
    fs::path(dir, "magic-harvest.txt")
  )
  scen <- fs::path(dir, "scenario.txt")
  writeLines(c(readLines(scen), '   "Magic Harvest"    magic-harvest.txt'), scen)
  expect_match(
    validate_landis_scenario(dir, error = FALSE),
    "prescriptions that thin by percentage.*Magic Harvest.*: Thin$",
    all = FALSE
  )
})

test_that("Magic Harvest needs a Biomass Harvest to run and to re-read", {
  skip_if_not_installed("terra")
  ## LANDIS-II-Magic-Harvest 4def8fc src/PlugIn.cs:94-100, 186-240
  dir <- local_landis_scenario()
  mh <- function(file, reinit = "false") {
    writeLines(
      c(
        'LandisData  "Magic Harvest"',
        "Timestep    10",
        paste("HarvestExtensionParameterFile   ", file),
        "ProcessToLaunch    echo",
        "ProcessArguments    {none}",
        paste("NoHarvestReInitialization   ", reinit)
      ),
      fs::path(dir, "magic-harvest.txt")
    )
  }
  mh("dynamic-fuels.txt")
  scen <- fs::path(dir, "scenario.txt")
  s <- readLines(scen)
  writeLines(
    append(s, '   "Magic Harvest"    magic-harvest.txt', after = grep("Dynamic Fuel System", s)),
    scen
  )
  p <- validate_landis_scenario(dir, error = FALSE)
  expect_match(
    p,
    "magic-harvest.txt: no Biomass Harvest in the scenario",
    fixed = TRUE,
    all = FALSE
  )
  expect_match(
    p,
    "magic-harvest.txt [HarvestExtensionParameterFile]: dynamic-fuels.txt is not a Biomass Harvest file",
    fixed = TRUE,
    all = FALSE
  )
  .add_biomass_harvest(dir)
  mh("biomass-harvest.txt")
  expect_equal(validate_landis_scenario(dir, error = FALSE), character(0))
  mh("dynamic-fuels.txt", reinit = "true")
  expect_equal(validate_landis_scenario(dir, error = FALSE), character(0))
})

test_that("a time since the last fire with no fire extension warns", {
  skip_if_not_installed("terra")
  ## HM src/stand-ranking/TimeSinceLastFire.cs:24-46 returns false without `Fire.TimeOfLastEvent`
  dir <- .add_biomass_harvest(
    local_landis_scenario(),
    prescriptions = c(
      "Prescription    Fire",
      "StandRanking    TimeSinceDisturbance",
      "TimeSinceLastFire    10",
      "SiteSelection    Complete",
      "CohortsRemoved    ClearCut"
    ),
    impl = "1    Fire    10%"
  )
  scen <- fs::path(dir, "scenario.txt")
  writeLines(grep("Dynamic Fire System", readLines(scen), value = TRUE, invert = TRUE), scen)
  v <- .validate_with_warnings(dir)
  expect_match(v$warnings, "TimeSinceLastFire but no fire extension.*: Fire$", all = FALSE)
})

## A Land Use Plus config and its maps for years 0, 5 and 10 (Duration 10), listed after Dynamic
## Fuels. `maps` holds the land-use code of each cell by year; NULL leaves that year's map out.
.add_land_use_plus <- function(dir, uses = NULL, maps = NULL) {
  nr <- 6L
  nc <- 5L
  act <- as.vector(t(.landis_test_mask(nr, nc)))
  ok <- ifelse(act, rep(c(1L, 2L), length.out = nr * nc), 0L)
  maps <- maps %||% list(`0` = ok, `5` = ok, `10` = ok)
  fs::dir_create(fs::path(dir, "lu"))
  for (y in names(maps)) {
    if (!is.null(maps[[y]])) {
      .landis_write_map(fs::path(dir, "lu", paste0("landuse-", y, ".tif")), maps[[y]], nr, nc)
    }
  }
  writeLines(
    c(
      'LandisData  "Land Use"',
      "Timestep    5",
      "InputMaps    lu/landuse-{timestep}.tif",
      uses %||%
        c(
          'LandUse    "forest"',
          "MapCode    1",
          "AllowHarvest?    yes",
          "LandCoverChange    NoChange",
          'LandUse    "cut"',
          "MapCode    2",
          "AllowHarvest?    yes",
          "LandCoverChange    RemoveTrees",
          "RepeatHarvest?    no",
          "    abiebals 1-50(50%)",
          "Plant    pinubank"
        )
    ),
    fs::path(dir, "land-use.txt")
  )
  scen <- fs::path(dir, "scenario.txt")
  s <- readLines(scen)
  at <- grep("dynamic-fuels.txt", s, fixed = TRUE)
  writeLines(append(s, '   "Land Use Change"    land-use.txt', after = at), scen)
  invisible(dir)
}

test_that("a Land Use Plus scenario validates", {
  skip_if_not_installed("terra")
  dir <- .add_land_use_plus(local_landis_scenario())
  expect_equal(.validate_with_warnings(dir), list(problems = character(0), warnings = character(0)))
})

test_that("Land Use Plus needs a readable map of its codes for every year it runs", {
  skip_if_not_installed("terra")
  ## LUP 48bd05c src/Main.cs:152-176 reads the map for year 0 and each Timestep, and stops on an
  ## active site whose code no land use has
  act <- as.vector(t(.landis_test_mask()))
  bad <- ifelse(act, 1L, 0L)
  bad[2] <- 7L
  dir <- .add_land_use_plus(local_landis_scenario(), maps = list(`0` = NULL, `5` = bad, `10` = bad))
  p <- validate_landis_scenario(dir, error = FALSE)
  expect_match(
    p,
    "land-use.txt: land-use maps not found: lu/landuse-0.tif (year 0)",
    fixed = TRUE,
    all = FALSE
  )
  expect_match(
    p,
    "land-use.txt: codes on active cells that no land use has: lu/landuse-5.tif (7), lu/landuse-10.tif (7)",
    fixed = TRUE,
    all = FALSE
  )

  ## a map of another size or pixel type
  dir <- .add_land_use_plus(local_landis_scenario())
  .landis_write_map(fs::path(dir, "lu", "landuse-5.tif"), rep(1L, 35), 7L, 5L)
  .landis_write_map(
    fs::path(dir, "lu", "landuse-10.tif"),
    ifelse(act, 1L, 0L),
    6L,
    5L,
    datatype = "INT2U"
  )
  writeLines("not a map", fs::path(dir, "lu", "landuse-0.tif"))
  p <- validate_landis_scenario(dir, error = FALSE)
  expect_match(
    p,
    paste0(
      "land-use maps whose size differs from the ecoregions map (6x5; LANDIS-II does not check ",
      "and reads land uses for the wrong cells): lu/landuse-5.tif (7x5)"
    ),
    fixed = TRUE,
    all = FALSE
  )
  expect_match(
    p,
    paste0(
      "land-use maps of a pixel type LANDIS-II cannot read: lu/landuse-0.tif (cannot be opened), ",
      "lu/landuse-10.tif (INT2U)"
    ),
    fixed = TRUE,
    all = FALSE
  )
})

test_that("Land Use Plus species must be in the species file", {
  skip_if_not_installed("terra")
  ## Library-Site-Harvest 525e886 src/BasicParameterParser.cs:89-98, 377-415
  dir <- .add_land_use_plus(
    local_landis_scenario(),
    uses = c(
      'LandUse    "cut"',
      "MapCode    1",
      "AllowHarvest?    yes",
      "LandCoverChange    InsectDefoliation",
      "    acersacc 1-50(50%) << not a core species",
      "Plant    querrubr pinubank",
      'LandUse    "other"',
      "MapCode    2",
      "AllowHarvest?    yes",
      "LandCoverChange    NoChange"
    )
  )
  expect_match(
    validate_landis_scenario(dir, error = FALSE),
    "land-use.txt: species not in the species file: acersacc, querrubr",
    fixed = TRUE,
    all = FALSE
  )
})

## A Forest Roads config and its rasters, listed after Dynamic Fuels. `elev`, `roads`, `fine` and
## `water` are cell values (row-major); `costs` and `fine_costs` are the cost-table rows. With
## `wood_flux`, the road type's ID (1) is the third column, after its flux range.
.add_forest_roads <- function(
  dir,
  elev = rep(100L, 30),
  roads = c(5L, 1L, rep(0L, 28)),
  fine = NULL,
  costs = c("0    10    0", "10    1000    5"),
  fine_costs = c("0    50    1"),
  water = NULL,
  wood_flux = FALSE
) {
  nr <- 6L
  nc <- 5L
  act <- as.vector(t(.landis_test_mask(nr, nc)))
  .landis_write_map(fs::path(dir, "zones.tif"), ifelse(act, 1L, 0L), nr, nc)
  .landis_write_map(fs::path(dir, "roads.tif"), roads, nr, nc)
  .landis_write_map(fs::path(dir, "elev.tif"), elev, nr, nc)
  if (!is.null(fine)) {
    .landis_write_map(fs::path(dir, "fine.tif"), fine, nr, nc)
  }
  if (!is.null(water)) {
    .landis_write_map(fs::path(dir, "water.tif"), water, nr, nc)
  }
  writeLines(
    c(
      'LandisData  "Forest Roads Simulation"',
      "Timestep    10",
      "HeuristicForNetworkConstruction    Closestfirst",
      "SkiddingDistance    100",
      "LoopingBehavior    no",
      "OutputsOfRoadNetworkMaps    roads/roadNetwork.tif",
      "OutputsOfRoadLog    roads/",
      "RasterOfBuildableZones    zones.tif",
      "InitialRoadNetworkMap    roads.tif",
      "DistanceCost    1",
      "CoarseElevationRaster    elev.tif",
      "CoarseElevationCosts",
      costs,
      paste("FineElevationRaster   ", if (is.null(fine)) "none" else "fine.tif"),
      if (!is.null(fine)) c("FineElevationCosts", fine_costs),
      if (is.null(water)) {
        "CoarseWaterRaster    none"
      } else {
        c("CoarseWaterRaster    water.tif", "CoarseWaterCost    1")
      },
      "FineWaterRaster    none",
      "SoilsRaster    none",
      "SimulationOfRoadAging    no",
      paste("SimulationOfWoodFlux   ", if (wood_flux) "yes" else "no"),
      "RoadTypes",
      if (wood_flux) "0    100    1    1    main" else "1    1    main",
      "RoadTypesForExitingWood",
      "5    mill"
    ),
    fs::path(dir, "roads.txt")
  )
  scen <- fs::path(dir, "scenario.txt")
  s <- readLines(scen)
  at <- grep("dynamic-fuels.txt", s, fixed = TRUE)
  writeLines(append(s, '   "Forest Roads Simulation"    roads.txt', after = at), scen)
  invisible(dir)
}

test_that("a Forest Roads scenario with Biomass Harvest validates", {
  skip_if_not_installed("terra")
  dir <- .add_forest_roads(.add_biomass_harvest(local_landis_scenario()))
  expect_equal(.validate_with_warnings(dir), list(problems = character(0), warnings = character(0)))
})

test_that("Forest Roads without a harvest extension, or with no exit road, is reported", {
  skip_if_not_installed("terra")
  ## FRS b2f1345 PlugIn.cs:97-103: no Harvest.TimeOfLastEvent, no roads; :105-111 stops without an
  ## exit road
  dir <- .add_forest_roads(local_landis_scenario(), roads = c(9L, 1L, rep(0L, 28)))
  v <- .validate_with_warnings(dir)
  expect_match(
    v$problems,
    "roads.txt: no cell of the initial road network holds an exit road ID (RoadTypesForExitingWood)",
    fixed = TRUE,
    all = FALSE
  )
  expect_match(
    v$warnings,
    "roads.txt: no Biomass Harvest, so Forest Roads builds no roads",
    fixed = TRUE,
    all = FALSE
  )
  expect_match(
    v$warnings,
    "roads.txt: road codes on active cells in neither RoadTypes nor RoadTypesForExitingWood, which Forest Roads reads as no road: 9",
    fixed = TRUE,
    all = FALSE
  )
})

test_that("Forest Roads elevation cost tables must cover the landscape", {
  skip_if_not_installed("terra")
  ## FRS MapManager.cs:277-345, ElevationCostRanges.cs:69-76: the lookup stops on a value outside
  ## every range. Cell (2, 2) is active with active neighbours; a step of 100 to (2, 3) is a slope
  ## of 100%
  elev <- rep(100L, 30)
  elev[8] <- 200L
  dir <- .add_forest_roads(
    .add_biomass_harvest(local_landis_scenario()),
    elev = elev,
    costs = c("0    10    0", "10    50    5")
  )
  expect_match(
    validate_landis_scenario(dir, error = FALSE),
    "roads.txt: CoarseElevationCosts: slopes (%) on buildable cells outside every range: 70.71, 100",
    fixed = TRUE,
    all = FALSE
  )
  ## a flat cell whose neighbours are all active has a slope of 0
  dir <- .add_forest_roads(
    .add_biomass_harvest(local_landis_scenario()),
    costs = c("5    1000    0")
  )
  expect_match(
    validate_landis_scenario(dir, error = FALSE),
    "roads.txt: CoarseElevationCosts: slopes (%) on buildable cells outside every range: 0",
    fixed = TRUE,
    all = FALSE
  )
  fine <- rep(10L, 30)
  fine[7] <- 60L
  dir <- .add_forest_roads(.add_biomass_harvest(local_landis_scenario()), fine = fine)
  expect_match(
    validate_landis_scenario(dir, error = FALSE),
    "roads.txt: FineElevationCosts: fine elevations on buildable cells outside every range: 60",
    fixed = TRUE,
    all = FALSE
  )
})

test_that("Forest Roads yes/no settings must be yes, y, no, n or -", {
  skip_if_not_installed("terra")
  dir <- .add_forest_roads(.add_biomass_harvest(local_landis_scenario()))
  f <- fs::path(dir, "roads.txt")
  x <- sub("^LoopingBehavior    no$", "LoopingBehavior    TRUE << loop", readLines(f))
  x <- sub("^SimulationOfRoadAging    no$", "SimulationOfRoadAging    -", x)
  writeLines(sub("^SimulationOfWoodFlux    no$", "SimulationOfWoodFlux    true", x), f)

  expect_match(
    .validate_with_warnings(dir)$problems,
    paste0(
      "roads.txt: must be yes, y, no, n or - (Forest Roads stops on anything else): ",
      "LoopingBehavior (TRUE), SimulationOfWoodFlux (true)"
    ),
    fixed = TRUE,
    all = FALSE
  )
  ## a blank value, or one holding only a comment, stops it too
  x <- sub("^LoopingBehavior .*", "LoopingBehavior    << loop", readLines(f))
  writeLines(sub("^SimulationOfRoadAging .*", "SimulationOfRoadAging    ", x), f)
  expect_match(
    .validate_with_warnings(dir)$problems,
    paste0(
      "roads.txt: no value given, which Forest Roads stops on: LoopingBehavior, ",
      "SimulationOfRoadAging"
    ),
    fixed = TRUE,
    all = FALSE
  )
})

test_that("Forest Roads checks read road IDs and coarse water as Forest Roads does", {
  skip_if_not_installed("terra")
  ## with wood flux the ID follows the flux range (FRS RoadCatalogue.cs:104-113): code 1 is a road
  dir <- .add_forest_roads(.add_biomass_harvest(local_landis_scenario()), wood_flux = TRUE)
  expect_equal(.validate_with_warnings(dir), list(problems = character(0), warnings = character(0)))
  ## Forest Roads reads it as a yes/no value (InputParametersParser.cs:238): Y is yes, and the line
  ## is cut at <<
  f <- fs::path(dir, "roads.txt")
  x <- readLines(f)
  writeLines(sub("^SimulationOfWoodFlux    yes$", "SimulationOfWoodFlux    Y << wood flux", x), f)
  expect_equal(.validate_with_warnings(dir), list(problems = character(0), warnings = character(0)))

  ## MapManager.cs:277-345 leaves out coarse-water cells: here the 3x3 block around the 100% step
  elev <- rep(100L, 30)
  elev[8] <- 200L
  water <- rep(0L, 30)
  water[c(2:4, 7:9, 12:14)] <- 1L
  dir <- .add_forest_roads(
    .add_biomass_harvest(local_landis_scenario()),
    elev = elev,
    costs = c("0    10    0", "10    50    5"),
    water = water
  )
  expect_equal(.validate_with_warnings(dir), list(problems = character(0), warnings = character(0)))
})

test_that("Forest Roads checks leave out maps and cost rows they cannot use", {
  skip_if_not_installed("terra")
  elev <- rep(100L, 30)
  elev[8] <- 200L
  costs <- c("0    10    0", "10    50    5")
  ## a missing road network and a buildable-zone map of another size: the map checks report them
  dir <- .add_forest_roads(
    .add_biomass_harvest(local_landis_scenario()),
    elev = elev,
    roads = c(9L, rep(0L, 29)),
    costs = costs
  )
  fs::file_delete(fs::path(dir, "roads.tif"))
  .landis_write_map(fs::path(dir, "zones.tif"), rep(1L, 35), 7L, 5L)
  p <- validate_landis_scenario(dir, error = FALSE)
  expect_match(p, "roads.tif", fixed = TRUE, all = FALSE)
  expect_match(p, "zones.tif", fixed = TRUE, all = FALSE)
  expect_length(grep("exit road|CoarseElevationCosts", p, value = TRUE), 0L)

  ## a cost table with a bound that is not a number is not checked, though slopes of 70.71 and 100
  ## are above its last upper bound
  dir <- .add_forest_roads(
    .add_biomass_harvest(local_landis_scenario()),
    elev = elev,
    costs = c("0    10    0", "ten    50    5")
  )
  p <- validate_landis_scenario(dir, error = FALSE)
  expect_length(grep("CoarseElevationCosts", p, value = TRUE), 0L)
})

test_that("Land Use Plus and Forest Roads map checks need a readable ecoregions map", {
  skip_if_not_installed("terra")
  act <- as.vector(t(.landis_test_mask()))
  bad <- ifelse(act, 7L, 0L)
  elev <- rep(100L, 30)
  elev[8] <- 200L
  dir <- .add_forest_roads(
    .add_land_use_plus(local_landis_scenario(), maps = list(`0` = bad, `5` = bad, `10` = bad)),
    elev = elev,
    roads = c(9L, rep(0L, 29)),
    costs = c("0    10    0", "10    50    5")
  )
  writeLines("not a map", fs::path(dir, "ecoregions.tif"))
  v <- .validate_with_warnings(dir)
  expect_length(grep("^(land-use|roads)[.]txt", v$problems, value = TRUE), 0L)
  expect_equal(v$warnings, "roads.txt: no Biomass Harvest, so Forest Roads builds no roads")
})

## Original Wind, Linear Wind and Hurricane configs, listed after Dynamic Fuels, with a Hurricane
## exposure map and wind-reduction CSV. `ow` replaces the Original Wind event rows, `lw` the Linear
## Wind ecoregion-modifier rows, `vuln` the Hurricane vulnerability rows, `exposure` the exposure
## map's values, `reductions` the CSV's lines and `speeds` the landfall wind speeds.
.add_winds <- function(
  dir,
  ow = NULL,
  lw = NULL,
  vuln = NULL,
  exposure = NULL,
  reductions = NULL,
  speeds = c(51, 165, 161)
) {
  act <- as.vector(t(.landis_test_mask()))
  exposure <- exposure %||% ifelse(act, 9L, 0L)
  type <- if (all(exposure == round(exposure))) "INT2S" else "FLT4S"
  .landis_write_map(fs::path(dir, "exposure-135.tif"), exposure, 6L, 5L, datatype = type)
  writeLines(
    reductions %||% c("RangeMaximum,FractionWindReduction", "0.5,0.1", "1,0.2"),
    fs::path(dir, "wind-reductions.csv")
  )
  severities <- c(
    "WindSeverities",
    "    5    0% to 20%    0.05",
    "    4    20% to 50%    0.1",
    "    3    50% to 70%    0.5",
    "    2    70% to 85%    0.85",
    "    1    85% to 100%    0.95",
    ""
  )
  writeLines(
    c(
      'LandisData  "Original Wind"',
      "Timestep    5",
      ">> Ecoregion    Max    Mean    Min    Rotation",
      ow %||% c("eco1    400    100    4    100", "eco2    600    200    6    50"),
      "",
      severities,
      "MapNames    wind/severity-{timestep}.tif"
    ),
    fs::path(dir, "original-wind.txt")
  )
  writeLines(
    c(
      'LandisData  "Linear Wind"',
      "Timestep    10",
      "WindDirectionTable",
      "    0    >> N-S",
      "    30    >> NE-SW",
      "    60    >> E-W",
      "    10    >> SE-NW",
      "",
      "EcoregionModifiers",
      ">> Ecoregion    Modifier",
      lw %||% "eco1    -0.5",
      "",
      severities,
      "LogFile    linearwind/log.csv"
    ),
    fs::path(dir, "linear-wind.txt")
  )
  writeLines(
    c(
      'LandisData  "Hurricane"',
      "Timestep    1",
      "StormOccurrenceProbabilities",
      "0\t0.5",
      "1\t0.5",
      "",
      paste("LowBoundLandfallWindSpeed   ", speeds[[1]]),
      paste("ModeLandfallWindSpeed   ", speeds[[2]]),
      paste("HighBoundLandfallWindSpeed   ", speeds[[3]]),
      "MinimumWindSpeedforDamage    60",
      "ExposureMaps  << table",
      "135\texposure-135.tif",
      "",
      "WindSpeedVulnerabilities",
      ">> Species    MaxAge    Mortality Probabilities (windspeed:probability)",
      vuln %||%
        c(
          "   abiebals    20    60:0.05    75:0.18",
          "   picemari    20    60:0.05",
          "   pinubank    20    60:0.05"
        ),
      "",
      "MapNames    hurricane/max-windspeed-{timestep}.tif",
      "LogFile    hurricane/log.csv",
      "WindReductionTableCSV    wind-reductions.csv"
    ),
    fs::path(dir, "hurricane.txt")
  )
  scen <- fs::path(dir, "scenario.txt")
  s <- readLines(scen)
  at <- grep("dynamic-fuels.txt", s, fixed = TRUE)
  writeLines(
    append(
      s,
      c(
        '   "Original Wind"    original-wind.txt',
        '   "Linear Wind"    linear-wind.txt',
        '   "Hurricane"    hurricane.txt'
      ),
      after = at
    ),
    scen
  )
  invisible(dir)
}

test_that("a scenario with both wind extensions and Hurricane validates", {
  skip_if_not_installed("terra")
  dir <- .add_winds(local_landis_scenario())
  expect_equal(.validate_with_warnings(dir), list(problems = character(0), warnings = character(0)))
})

test_that("Hurricane InputUnitsEnglish must be yes, y, no, n or -", {
  skip_if_not_installed("terra")
  ## Extension-Biomass-Hurricane d6451fd src/InputParameterParser.cs:53-55
  dir <- .add_winds(local_landis_scenario())
  f <- fs::path(dir, "hurricane.txt")
  x <- readLines(f)
  writeLines(append(x, "InputUnitsEnglish    true", after = 2L), f)
  expect_equal(
    .validate_with_warnings(dir),
    list(
      problems = paste0(
        "hurricane.txt: must be yes, y, no, n or - (Hurricane stops on anything else): ",
        "InputUnitsEnglish (true)"
      ),
      warnings = character(0)
    )
  )
  writeLines(append(x, "InputUnitsEnglish    Y << mph", after = 2L), f)
  expect_equal(.validate_with_warnings(dir), list(problems = character(0), warnings = character(0)))
  writeLines(append(x, "InputUnitsEnglish    ", after = 2L), f)
  expect_identical(
    validate_landis_scenario(dir, error = FALSE),
    "hurricane.txt: no value given, which Hurricane stops on: InputUnitsEnglish"
  )

  ## the run stops on the value before it draws a storm, and the units are unknown, so the landfall
  ## wind speeds are not checked
  dir <- .add_winds(local_landis_scenario(), speeds = c(51, 165, 40))
  f <- fs::path(dir, "hurricane.txt")
  writeLines(append(readLines(f), "InputUnitsEnglish    true", after = 2L), f)
  expect_identical(
    validate_landis_scenario(dir, error = FALSE),
    paste0(
      "hurricane.txt: must be yes, y, no, n or - (Hurricane stops on anything else): ",
      "InputUnitsEnglish (true)"
    )
  )
})

test_that("wind ecoregions must be in the ecoregions file, each once, and every mapped active one", {
  skip_if_not_installed("terra")
  ## Extension-Base-Wind 84ab061 src/InputParameterParser.cs:54-66 (names in the ecoregions file,
  ## each once); src/Event.cs:139-145 reads the parameters of every active site's ecoregion.
  ## Extension-LinearWind fde2947 src/InputParameterParser.cs:172-189.
  dir <- .add_winds(
    local_landis_scenario(),
    ow = c(
      "eco1    400    100    4    100",
      "eco3    600    200    6    50",
      "eco1    1    1    1    1"
    ),
    lw = c("eco3    0.5", "eco1    0.1", "eco1    0.2")
  )
  ## an active ecoregion with no cells on the map has no site to read parameters for
  eco <- fs::path(dir, "ecoregions.txt")
  writeLines(c(readLines(eco), "   yes     4     eco4   unmapped"), eco)
  p <- validate_landis_scenario(dir, error = FALSE)
  expect_match(
    p,
    "^original-wind.txt: no event-table row for active ecoregions on the map .*: eco2$",
    all = FALSE
  )
  for (msg in c(
    "original-wind.txt: event-table ecoregions not in the ecoregions file: eco3",
    "original-wind.txt: event-table ecoregions listed more than once: eco1",
    "linear-wind.txt [EcoregionModifiers]: ecoregions not in the ecoregions file: eco3",
    "linear-wind.txt [EcoregionModifiers]: ecoregions listed more than once: eco1"
  )) {
    expect_match(p, msg, fixed = TRUE, all = FALSE)
  }
})

test_that("Hurricane species, exposure maps and wind reductions are ones it reads", {
  skip_if_not_installed("terra")
  ## Extension-Biomass-Hurricane a6afe3f: src/InputParameterParser.cs:175, :250-258 (species in the
  ## species file); src/HurricaneWindMortalityTable.cs:23 (a species with no row stops the run at
  ## the first damaging storm, which looks up every cohort on every active site);
  ## src/PlugIn.cs:256-268 (exposure 0-9 on active sites);
  ## src/InputParameterParser.cs:225-238 and src/WindSpeedModificationTable.cs:35-55 (the two
  ## columns, as numbers of 0 or more)
  act <- as.vector(t(.landis_test_mask()))
  ## LANDIS-II reads exposure as whole numbers; fractions that round or truncate into 0-9 pass
  exposure <- ifelse(act, 9, 0)
  exposure[c(1, 2, 3, 4)] <- c(12, -1, 9.4, -0.4)
  dir <- .add_winds(
    local_landis_scenario(),
    vuln = c("   abiebals    800    60:0.05", "   querrubr    800    60:0.05"),
    exposure = exposure,
    reductions = c("RangeMaximum,Fraction", "0.5,0.1")
  )
  v <- .validate_with_warnings(dir)
  for (msg in c(
    "hurricane.txt [WindSpeedVulnerabilities]: species not in the species file: querrubr",
    "hurricane.txt [ExposureMaps]: values outside 0-9 on active cells: exposure-135.tif (-1, 12)",
    "hurricane.txt [WindReductionTableCSV]: columns missing: FractionWindReduction"
  )) {
    expect_match(v$problems, msg, fixed = TRUE, all = FALSE)
  }
  expect_match(
    v$warnings,
    paste0(
      "hurricane.txt [WindSpeedVulnerabilities]: no row for species picemari, pinubank; ",
      "Hurricane stops at the first damaging storm if any of their cohorts is on the landscape"
    ),
    fixed = TRUE,
    all = FALSE
  )

  dir <- .add_winds(
    local_landis_scenario(),
    reductions = c("RangeMaximum,FractionWindReduction", "0.5,-0.1", "1,0.2")
  )
  expect_match(
    validate_landis_scenario(dir, error = FALSE),
    "hurricane.txt [WindReductionTableCSV]: FractionWindReduction must be a number of 0 or more: 0.5 (-0.1)",
    fixed = TRUE,
    all = FALSE
  )
})

test_that("Hurricane vulnerability rows and wind reductions that kill nothing warn", {
  skip_if_not_installed("terra")
  ## Extension-Biomass-Hurricane a6afe3f src/HurricaneWindMortalityTable.cs:36-48 (a row applies to
  ## cohorts older than its age, and a row aged 0 to none); src/HurricaneEvent.cs:155-171, :211-226
  ## (every site's wind speed times the FractionWindReduction of the last row with RangeMaximum
  ## above 0, or 0 without one)
  rows <- c(
    "   abiebals    800    60:0.05",
    "   picemari    20    60:0.05",
    "   picemari    300    60:0.05",
    "   pinubank    100    60:0.05",
    "   pinubank    0    60:0.05"
  )
  ages <- paste0(
    "hurricane.txt [WindSpeedVulnerabilities]: species abiebals, pinubank have no row aged above 0 ",
    "and below their longevity; a row applies only to cohorts older than its age (and one aged 0 to ",
    "none), so Hurricane kills none of their cohorts"
  )
  reduce <- paste0(
    "hurricane.txt [WindReductionTableCSV]: Hurricane multiplies every site's wind speed by the ",
    "FractionWindReduction of the last row with RangeMaximum above 0, or by 0 if there is none; ",
    "here that is 0, so no storm does damage"
  )
  for (red in list(
    c("RangeMaximum,FractionWindReduction", "0,0.5"),
    c("RangeMaximum,FractionWindReduction", "0.5,0.3", "1,0", "0,0.4")
  )) {
    v <- .validate_with_warnings(.add_winds(local_landis_scenario(), vuln = rows, reductions = red))
    expect_equal(v$problems, character(0))
    expect_equal(v$warnings, c(ages, reduce))
  }
})

test_that("Hurricane landfall wind speeds that hang the run stop validation", {
  skip_if_not_installed("terra")
  ## Extension-Biomass-Hurricane a6afe3f src/HurricaneEvent.cs:400-431, as checked by Hurricane$write()
  p <- validate_landis_scenario(
    .add_winds(local_landis_scenario(), speeds = c(51, 165, 40)),
    error = FALSE
  )
  expect_match(
    p,
    "hurricane.txt: LowBound/Mode/HighBoundLandfallWindSpeed (51, 165, 40) would hang the run",
    fixed = TRUE,
    all = FALSE
  )
  v <- .validate_with_warnings(.add_winds(local_landis_scenario(), speeds = c(51, 165, 67)))
  expect_match(
    v$warnings,
    "hurricane.txt: LowBound/Mode/HighBoundLandfallWindSpeed (51, 165, 67): a landfall wind speed",
    fixed = TRUE,
    all = FALSE
  )
})
