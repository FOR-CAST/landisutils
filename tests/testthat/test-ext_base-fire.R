## Two adjacent 500 m square fire-regime polygons, carrying the columns prepFireRegionParametersTable()
## reads: FRT (region name), PolyID (map code), xBar (mean fire size in cells), cellSize (ha per
## cell), emfs_ha (maximum fire size), pIgnition and empiricalBurnRate (proportion burned per year).
.fire_regime_polys <- function() {
  square <- function(x0) {
    sf::st_polygon(list(rbind(c(x0, 0), c(x0 + 500, 0), c(x0 + 500, 500), c(x0, 500), c(x0, 0))))
  }
  sf::st_sf(
    FRT = c(3L, 5L),
    PolyID = c(1L, 2L),
    xBar = c(12.5, 4),
    cellSize = c(6.25, 6.25),
    emfs_ha = c(5000, 800),
    pIgnition = c(0.01, 0.002),
    empiricalBurnRate = c(0.008, 0.004),
    geometry = sf::st_sfc(square(0), square(500), crs = "EPSG:3005")
  )
}

## The polygons rasterized at 100 m onto a 10 x 6 grid whose top row lies outside both of them.
.fire_regions_raster <- function() {
  tmpl <- terra::rast(xmin = 0, xmax = 1000, ymin = 0, ymax = 600, res = 100, crs = "EPSG:3005")
  terra::rasterize(terra::vect(.fire_regime_polys()), tmpl, field = "PolyID", background = 0)
}

## the whitespace-separated fields of the one line in `lines` that starts with `key`
.row_fields <- function(lines, key) {
  row <- grep(paste0("^\\s*", key, "\\s"), lines, value = TRUE)
  testthat::expect_length(row, 1L)
  strsplit(trimws(row), "\\s+")[[1]]
}

testthat::test_that("prepFireRegionParametersTable() derives the table and appends MapCode 0", {
  testthat::skip_if_not_installed("sf")

  frp <- prepFireRegionParametersTable(.fire_regime_polys())

  testthat::expect_named(
    frp,
    c("FireRegionName", "MapCode", "MeanSize", "MinSize", "MaxSize", "IgnitionProb", "k")
  )
  testthat::expect_equal(as.character(frp$FireRegionName), c("FRT_3", "FRT_5", "FRT_0"))
  testthat::expect_equal(frp$MapCode, c(1, 2, 0))
  testthat::expect_equal(frp$MeanSize, c(12.5 * 6.25, 4 * 6.25, 0)) ## xBar cells x cell size
  testthat::expect_equal(frp$MinSize, c(6.25, 6.25, 0)) ## one cell
  testthat::expect_equal(frp$MaxSize, c(5000, 800, 0))
  testthat::expect_equal(frp$IgnitionProb, c(0.01, 0.002, 0))
  testthat::expect_equal(frp$k, c(125, 250, 0)) ## round(1 / burn rate)
})

testthat::test_that("defaultFuelCurveTable() gives one stand-replacing row per fire region", {
  frp <- data.frame(FireRegionName = c("FRT_3", "FRT_0"))
  fct <- defaultFuelCurveTable(frp)

  testthat::expect_equal(fct$FireRegionName, frp$FireRegionName)
  testthat::expect_equal(unname(as.matrix(fct[, paste0("S", 1:4)])), matrix(-1, 2, 4))
  testthat::expect_equal(fct$S5, c(15, 15))
})

testthat::test_that("prepInitialFireRegionsMap() writes a LANDIS-readable integer map with NAflag 0", {
  testthat::skip_if_not_installed("sf")

  tmp_pth <- withr::local_tempdir("test_Original_Fire_map_")
  f <- prepInitialFireRegionsMap(
    .fire_regions_raster(),
    file = file.path(tmp_pth, "fire-regions-map.tif")
  )

  testthat::expect_identical(f, file.path(tmp_pth, "fire-regions-map.tif"))
  out <- terra::rast(f)
  testthat::expect_identical(terra::datatype(out), "INT1U") ## GDAL Byte, not an unsigned 16/32
  v <- matrix(terra::values(out, mat = FALSE), nrow = 6, byrow = TRUE)
  testthat::expect_true(all(is.na(v[1, ]))) ## background 0 is the NoData value
  testthat::expect_true(all(v[2:6, 1:5] == 1))
  testthat::expect_true(all(v[2:6, 6:10] == 2))
})

testthat::test_that("insertWindCurveTable() writes the header alone when given NULL", {
  testthat::expect_equal(
    as.character(insertWindCurveTable(NULL)),
    c(
      "WindCurveTable",
      ">> Ecoregion    S5  S4  S3  S2  S1",
      ">> -------------------------------",
      ""
    )
  )

  wct <- data.frame(Ecoregion = "eco1", S5 = 1, S4 = 2, S3 = 3, S2 = 4, S1 = 5)
  testthat::expect_equal(
    .row_fields(insertWindCurveTable(wct), "eco1"),
    c("eco1", "1", "2", "3", "4", "5")
  )
})

testthat::test_that("Original Fire inputs are properly created", {
  testthat::skip_if_not_installed("sf")

  tmp_pth <- withr::local_tempdir("test_Original_Fire_")

  spp <- data.frame(species = c("Pinu_con", "Pice_gla"), firetolerance = c(2, 3))
  fire_spp_csv_file <- prepSpeciesData(spp, type = "fire", path = tmp_pth)

  frp_table <- prepFireRegionParametersTable(.fire_regime_polys())
  ifrm_file <- prepInitialFireRegionsMap(
    .fire_regions_raster(),
    file = file.path(tmp_pth, "fire-regions-map.tif")
  )

  ext_of <- OriginalFire$new(
    path = tmp_pth,
    DynamicFireRegionTable = NULL,
    FireRegionParametersTable = frp_table,
    FireDamageTable = defaultFireDamageTable(),
    FuelCurveTable = defaultFuelCurveTable(frp_table),
    InitialFireRegionsMap = ifrm_file,
    Species_CSV_File = fire_spp_csv_file,
    Timestep = 1,
    WindCurveTable = NULL
  )

  ## defaults: log paths relative to the scenario, and a {timestep} map pattern inside fire/
  testthat::expect_identical(ext_of$LogFile, "fire/log.csv")
  testthat::expect_identical(ext_of$SummaryLogFile, "fire/summary-log.csv")
  testthat::expect_identical(as.character(ext_of$MapNames), "fire/severity-{timestep}.tif")
  testthat::expect_identical(ext_of$output_files, c("fire/log.csv", "fire/summary-log.csv"))
  testthat::expect_error(ext_of$output_files <- "x.csv", "read-only")

  ext_of$write()

  testthat::expect_setequal(
    ext_of$files,
    c("original-fire.txt", "fire-regions-map.tif", "species-fire.csv")
  )
  testthat::expect_true(all(file.exists(file.path(tmp_pth, ext_of$files))))

  contents <- readLines(file.path(tmp_pth, "original-fire.txt"))
  testthat::expect_true(any(grepl("^LandisData\\s+\"Original Fire\"$", contents)))
  testthat::expect_true(any(grepl("^Timestep\\s+1$", contents)))
  testthat::expect_true(any(grepl("^Species_CSV_File\\s+species-fire\\.csv$", contents)))
  testthat::expect_true(any(grepl("^InitialFireRegionsMap\\s+fire-regions-map\\.tif$", contents)))
  testthat::expect_true(any(grepl("^MapNames\\s+fire/severity-\\{timestep\\}\\.tif$", contents)))
  testthat::expect_true(any(grepl("^LogFile\\s+fire/log\\.csv$", contents)))
  testthat::expect_true(any(grepl("^SummaryLogFile\\s+fire/summary-log\\.csv$", contents)))

  ## sections appear in the order the Original Fire parser reads them
  keys <- c(
    "^LandisData",
    "^Timestep",
    "^Species_CSV_File",
    "^>> Fire Region Parameters",
    "^InitialFireRegionsMap",
    "^DynamicFireRegionTable",
    "^FuelCurveTable",
    "^WindCurveTable",
    "^FireDamageTable",
    "^MapNames",
    "^LogFile",
    "^SummaryLogFile"
  )
  pos <- vapply(keys, function(k) grep(k, contents)[1], integer(1))
  testthat::expect_false(anyNA(pos))
  testthat::expect_false(is.unsorted(pos))

  ## one parameter row per fire region, MapCode 0 included, before the initial map
  frp_block <- contents[pos[["^>> Fire Region Parameters"]]:pos[["^InitialFireRegionsMap"]]]
  frt3 <- .row_fields(frp_block, "FRT_3")
  testthat::expect_length(frt3, 7L)
  testthat::expect_equal(as.numeric(frt3[-1]), c(1, 78.125, 6.25, 5000, 0.01, 125))
  testthat::expect_equal(
    as.numeric(.row_fields(frp_block, "FRT_5")[-1]),
    c(2, 25, 6.25, 800, 0.002, 250)
  )
  testthat::expect_equal(as.numeric(.row_fields(frp_block, "FRT_0")[-1]), rep(0, 6))

  ## fuel curve rows sit between the FuelCurveTable and WindCurveTable keywords, one per region
  fct_at <- grep("^FuelCurveTable$", contents)
  wct_at <- grep("^WindCurveTable$", contents)
  fct_rows <- grep("^FRT_", contents[(fct_at + 1):(wct_at - 1)], value = TRUE)
  testthat::expect_length(fct_rows, 3L)
  testthat::expect_equal(
    strsplit(fct_rows[1], "\\s+")[[1]],
    c("FRT_3", "-1", "-1", "-1", "-1", "15")
  )

  ## an empty WindCurveTable: its two comment lines, then the blank line closing the group
  testthat::expect_identical(contents[wct_at + 3], "")
  testthat::expect_identical(contents[wct_at + 4], "FireDamageTable")
})

testthat::test_that("Original Fire refuses to write without its required inputs", {
  tmp_pth <- withr::local_tempdir("test_Original_Fire_req_")

  ext_of <- OriginalFire$new(path = tmp_pth, Timestep = 1)
  testthat::expect_error(ext_of$write(), "FireRegionParametersTable")
  testthat::expect_false(file.exists(file.path(tmp_pth, "original-fire.txt")))

  testthat::expect_error(OriginalFire$new(path = NULL), "is.null\\(path\\)")
})

## The extension reads fire severity from the fuel curve, so a table without rows is not optional
## the way an empty WindCurveTable is.
testthat::test_that("insertFuelCurveTable() refuses NULL with a message naming the table", {
  testthat::expect_error(insertFuelCurveTable(NULL), "`FuelCurveTable` is required")

  fct <- data.frame(FireRegionName = "FRT_3", S1 = -1, S2 = -1, S3 = -1, S4 = -1, S5 = 15)
  testthat::expect_equal(
    .row_fields(insertFuelCurveTable(fct), "FRT_3"),
    c("FRT_3", "-1", "-1", "-1", "-1", "15")
  )
})

testthat::test_that("Original Fire refuses to write without a FuelCurveTable", {
  tmp_pth <- withr::local_tempdir("test_Original_Fire_fct_")
  file.create(file.path(tmp_pth, c("fire-regions-map.tif", "species-fire.csv")))
  frp <- data.frame(
    FireRegionName = "FRT_3",
    MapCode = 1,
    MeanSize = 78.125,
    MinSize = 6.25,
    MaxSize = 5000,
    IgnitionProb = 0.01,
    k = 125
  )

  ext_of <- OriginalFire$new(
    path = tmp_pth,
    Timestep = 1,
    Species_CSV_File = file.path(tmp_pth, "species-fire.csv"),
    FireRegionParametersTable = frp,
    InitialFireRegionsMap = file.path(tmp_pth, "fire-regions-map.tif")
  )
  testthat::expect_error(ext_of$write(), "`FuelCurveTable` is required")
  testthat::expect_false(file.exists(file.path(tmp_pth, "original-fire.txt")))

  ext_of$FuelCurveTable <- defaultFuelCurveTable(frp)
  ext_of$write()
  testthat::expect_true(file.exists(file.path(tmp_pth, "original-fire.txt")))
})
