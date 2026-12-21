testthat::test_that("Forest Roads Simulation extension is properly created", {
  ## NOTE: reference values from the LANDIS-II Forest Roads Simulation v2 example input:
  ## Examples/Core_v8_Example/input/disturbances/roads.txt
  ## <https://github.com/Klemet/LANDIS-II-Forest-Roads-Simulation-extension/tree/master/Examples/Core_v8_Example>
  ## (this extension is by Klemet; no Foundation `testings/Core8-*` directory exists.)

  tmp_pth <- withr::local_tempdir("test_ForestRoads_")

  ## write() registers every input raster it names via add_file(), which
  ## checks they exist under `path`; create stand-ins so the write() succeeds.
  rasters <- file.path(
    "input",
    "disturbances",
    c(
      "soils.tif",
      "roads.tif",
      "coarse_elevation.tif",
      "fine_elevation.tif",
      "coarse_water.tif",
      "fine_water.tif"
    )
  )
  dir.create(file.path(tmp_pth, "input", "disturbances"), recursive = TRUE)
  file.create(file.path(tmp_pth, rasters))

  coarse_costs <- list(
    elevationCostRange(0, 9, 0),
    elevationCostRange(9, 16, 1000),
    elevationCostRange(16, 41, 3000),
    elevationCostRange(41, 100, 10000)
  )

  fine_costs <- list(
    elevationCostRange(0, 5, 1),
    elevationCostRange(5, 8, 1.5),
    elevationCostRange(8, 1000, 2)
  )

  road_types <- list(
    roadType(
      id = 3L,
      name = "Tertiary",
      costMultiplier = 1.0,
      fluxMin = 0,
      fluxMax = 500,
      maxAge = 20L
    ),
    roadType(
      id = 2L,
      name = "Secondary",
      costMultiplier = 1.5,
      fluxMin = 500,
      fluxMax = 1500,
      maxAge = 30L
    ),
    roadType(
      id = 1L,
      name = "Primary",
      costMultiplier = 5.0,
      fluxMin = 1500,
      fluxMax = 100000,
      maxAge = 80L
    )
  )

  exit_road_types <- list(
    exitRoadType(id = 5L, name = "Sawmill"),
    exitRoadType(id = 6L, name = "MainRoadNetworkPaved")
  )

  ext <- ForestRoadsSimulation$new(
    path = tmp_pth,
    Timestep = 10L,
    HeuristicForNetworkConstruction = "Farthestfirst",
    SkiddingDistance = 150,
    LoopingBehavior = TRUE,
    LoopingMinDistance = 500,
    LoopingMaxDistance = 1200,
    LoopingMaxPercentageOfRoads = 10,
    LoopingMaxCost = 10,
    LoopingProbability = 16,
    RasterOfBuildableZones = "input/disturbances/soils.tif",
    InitialRoadNetworkMap = "input/disturbances/roads.tif",
    DistanceCost = 10000.6,
    CoarseElevationRaster = "input/disturbances/coarse_elevation.tif",
    CoarseElevationCosts = coarse_costs,
    FineElevationRaster = "input/disturbances/fine_elevation.tif",
    FineElevationCosts = fine_costs,
    CoarseWaterRaster = "input/disturbances/coarse_water.tif",
    CoarseWaterCost = 1000000,
    FineWaterRaster = "input/disturbances/fine_water.tif",
    FineWaterCost = 10000,
    SoilsRaster = NULL,
    SimulationOfRoadAging = TRUE,
    SimulationOfWoodFlux = TRUE,
    RoadTypes = road_types,
    RoadTypesForExitingWood = exit_road_types
  )
  ext$write()

  testthat::expect_true(all(file.exists(file.path(tmp_pth, ext$files))))
  ## every raster the file names is staged with it (SoilsRaster is unset)
  testthat::expect_setequal(ext$files[-1], rasters)

  contents <- readLines(file.path(tmp_pth, ext$files[1]))
  testthat::expect_true(any(grepl("^LandisData\\s+\"Forest Roads Simulation\"", contents)))
  testthat::expect_true(any(grepl("^Timestep\\s+10", contents)))
  testthat::expect_true(any(grepl("^HeuristicForNetworkConstruction\\s+Farthestfirst$", contents)))
  testthat::expect_true(any(grepl("^SkiddingDistance\\s+150", contents)))
  testthat::expect_true(any(grepl("^LoopingBehavior\\s+yes$", contents)))
  testthat::expect_true(any(grepl("^LoopingMinDistance\\s+500", contents)))
  testthat::expect_true(any(grepl("^LoopingProbability\\s+16", contents)))
  testthat::expect_true(any(grepl("^DistanceCost\\s+10000\\.6", contents)))
  testthat::expect_true(any(grepl("^CoarseElevationCosts", contents)))
  testthat::expect_true(any(grepl("^FineElevationCosts", contents)))
  testthat::expect_true(any(grepl("^CoarseWaterCost\\s+1000000", contents)))
  testthat::expect_true(any(grepl("^FineWaterCost\\s+10000", contents)))
  testthat::expect_true(any(grepl("^SoilsRaster\\s+none$", contents)))
  testthat::expect_true(any(grepl("^SimulationOfRoadAging\\s+yes$", contents)))
  testthat::expect_true(any(grepl("^SimulationOfWoodFlux\\s+yes$", contents)))
  testthat::expect_true(any(grepl("^RoadTypes", contents)))
  testthat::expect_true(any(grepl("Tertiary", contents)))
  testthat::expect_true(any(grepl("^RoadTypesForExitingWood", contents)))
  testthat::expect_true(any(grepl("Sawmill", contents)))
  testthat::expect_true(any(grepl("MainRoadNetworkPaved", contents)))

  withr::deferred_run()
})

testthat::test_that("ForestRoadsSimulation requires Looping* params when LoopingBehavior is on", {
  tmp_pth <- withr::local_tempdir("test_ForestRoads_")

  ext <- ForestRoadsSimulation$new(
    path = tmp_pth,
    Timestep = 10L,
    SkiddingDistance = 150,
    LoopingBehavior = TRUE,
    RasterOfBuildableZones = "z.tif",
    InitialRoadNetworkMap = "r.tif",
    DistanceCost = 1,
    CoarseElevationRaster = "ce.tif",
    CoarseElevationCosts = list(elevationCostRange(0, 100, 0)),
    RoadTypes = list(roadType(1L, "main", 1.0)),
    RoadTypesForExitingWood = list(exitRoadType(2L, "exit"))
  )
  ## missing LoopingMinDistance et al. -> error
  testthat::expect_error(ext$write())

  withr::deferred_run()
})

testthat::test_that("ForestRoadsSimulation write() stages each optional raster it names", {
  tmp_pth <- withr::local_tempdir("test_ForestRoads_")
  file.create(file.path(tmp_pth, c("z.tif", "r.tif", "fw.tif")))

  new_ext <- function(fine_water) {
    ForestRoadsSimulation$new(
      path = tmp_pth,
      Timestep = 1L,
      SkiddingDistance = 250,
      RasterOfBuildableZones = "z.tif",
      InitialRoadNetworkMap = "r.tif",
      DistanceCost = 1,
      CoarseElevationRaster = "NONE",
      CoarseElevationCosts = list(elevationCostRange(0, 100, 0)),
      CoarseWaterRaster = "none",
      FineWaterRaster = fine_water,
      FineWaterCost = 2,
      RoadTypes = list(roadType(1L, "main", 1.0)),
      RoadTypesForExitingWood = list(exitRoadType(2L, "exit"))
    )
  }

  ## a raster set to "none", in any case, is not staged; a named one is
  ext <- new_ext("fw.tif")
  ext$write()
  testthat::expect_identical(
    ext$files,
    c("forest-roads-simulation.txt", "z.tif", "r.tif", "fw.tif")
  )

  ## a named raster missing from `path` would leave the replicate without it
  testthat::expect_error(new_ext("missing.tif")$write())

  withr::deferred_run()
})

testthat::test_that("roadType validates flux/age coupling", {
  testthat::expect_error(roadType(id = 1L, name = "x", costMultiplier = 1.0, fluxMin = 100))
  testthat::expect_error(roadType(id = 1L, name = "has space", costMultiplier = 1.0))
})

testthat::test_that("elevationCostRange rejects upper < lower", {
  testthat::expect_error(elevationCostRange(lower = 100, upper = 10, value = 0))
})

testthat::test_that("HeuristicForNetworkConstruction validates and normalizes case", {
  tmp_pth <- withr::local_tempdir("test_ForestRoads_")

  ## user-guide spelling (mixed case) is accepted and stored canonically
  ext <- ForestRoadsSimulation$new(path = tmp_pth)
  testthat::expect_equal(ext$HeuristicForNetworkConstruction, "ClosestFirst")

  ext$HeuristicForNetworkConstruction <- "FarthestFirst"
  testthat::expect_equal(ext$HeuristicForNetworkConstruction, "FarthestFirst")

  ## upstream-example spelling (lowercase "first") is also accepted
  ext$HeuristicForNetworkConstruction <- "Farthestfirst"
  testthat::expect_equal(ext$HeuristicForNetworkConstruction, "FarthestFirst")

  ext$HeuristicForNetworkConstruction <- "random"
  testthat::expect_equal(ext$HeuristicForNetworkConstruction, "Random")

  ## anything else is rejected
  testthat::expect_error(ext$HeuristicForNetworkConstruction <- "Greedy", "must be one of")

  withr::deferred_run()
})

testthat::test_that("cost ranges and road types take one object, a list, or NULL", {
  tmp_pth <- withr::local_tempdir("test_ForestRoads_lists_")
  ext <- ForestRoadsSimulation$new(path = tmp_pth)
  rng <- elevationCostRange(0, 9, 0)
  rt <- roadType(id = 1L, name = "Primary", costMultiplier = 5)
  ex <- exitRoadType(id = 1L, name = "Primary")

  ext$CoarseElevationCosts <- rng
  testthat::expect_identical(ext$CoarseElevationCosts, list(rng))
  ext$CoarseElevationCosts <- NULL
  testthat::expect_identical(ext$CoarseElevationCosts, list())

  ext$FineElevationCosts <- rng
  testthat::expect_identical(ext$FineElevationCosts, list(rng))

  ext$RoadTypes <- rt
  testthat::expect_identical(ext$RoadTypes, list(rt))
  ext$RoadTypes <- NULL
  testthat::expect_identical(ext$RoadTypes, list())
  testthat::expect_error(ext$RoadTypes <- list(rng), "RoadType")

  ext$RoadTypesForExitingWood <- ex
  testthat::expect_identical(ext$RoadTypesForExitingWood, list(ex))
  ext$RoadTypesForExitingWood <- NULL
  testthat::expect_identical(ext$RoadTypesForExitingWood, list())
  testthat::expect_error(ext$RoadTypesForExitingWood <- list(rt), "ExitRoadType")
})

testthat::test_that("heuristics are written in the spelling the extension's parser reads", {
  testthat::expect_identical(
    vapply(
      c("Random", "ClosestFirst", "FarthestFirst", "Other"),
      .frsHeuristicForWrite,
      character(1),
      USE.NAMES = FALSE
    ),
    c("Random", "Closestfirst", "Farthestfirst", "Other")
  )
})

.fr_new <- function(dir, ...) {
  file.create(file.path(dir, c("z.tif", "r.tif")))
  args <- list(
    path = dir,
    Timestep = 10L,
    SkiddingDistance = 150,
    RasterOfBuildableZones = "z.tif",
    InitialRoadNetworkMap = "r.tif",
    DistanceCost = 1,
    CoarseElevationRaster = "none",
    CoarseElevationCosts = list(elevationCostRange(0, 100, 0)),
    RoadTypes = list(roadType(1L, "main", 1)),
    RoadTypesForExitingWood = list(exitRoadType(2L, "exit"))
  )
  dots <- list(...)
  args[names(dots)] <- dots
  do.call(ForestRoadsSimulation$new, args)
}

testthat::test_that("Forest Roads numbers are ones its parser reads", {
  ## FRS b2f1345 InputParametersParser.cs:61-91, 118-120, 208-223; InputParameters.cs setters
  dir <- withr::local_tempdir("test_ForestRoads_")
  int <- "must be a whole number from 0 to 2147483647"
  testthat::expect_error(
    .fr_new(dir, SkiddingDistance = 30.5),
    paste("SkiddingDistance", int),
    fixed = TRUE
  )
  testthat::expect_error(
    .fr_new(dir, LoopingMinDistance = -1),
    paste("LoopingMinDistance", int),
    fixed = TRUE
  )
  testthat::expect_error(
    .fr_new(dir, LoopingMaxDistance = 1.5),
    paste("LoopingMaxDistance", int),
    fixed = TRUE
  )
  testthat::expect_error(
    .fr_new(dir, LoopingMaxPercentageOfRoads = -5),
    paste("LoopingMaxPercentageOfRoads", int),
    fixed = TRUE
  )
  testthat::expect_error(
    .fr_new(dir, LoopingProbability = 2.5),
    paste("LoopingProbability", int),
    fixed = TRUE
  )
  testthat::expect_error(
    .fr_new(dir, CoarseWaterCost = 1.5),
    paste("CoarseWaterCost", int),
    fixed = TRUE
  )
  testthat::expect_error(
    .fr_new(dir, FineWaterCost = -1),
    paste("FineWaterCost", int),
    fixed = TRUE
  )
  testthat::expect_error(
    .fr_new(dir, LoopingMaxCost = -1),
    "LoopingMaxCost must be a finite number of 0 or more",
    fixed = TRUE
  )
  testthat::expect_error(
    .fr_new(dir, DistanceCost = Inf),
    "DistanceCost must be a finite number",
    fixed = TRUE
  )
})

testthat::test_that("Forest Roads looping, heuristic and map names that build nothing warn", {
  dir <- withr::local_tempdir("test_ForestRoads_")
  loop <- list(
    LoopingBehavior = TRUE,
    LoopingMinDistance = 500,
    LoopingMaxDistance = 1200,
    LoopingMaxPercentageOfRoads = 10,
    LoopingMaxCost = 10,
    LoopingProbability = 16
  )
  new <- function(...) do.call(.fr_new, utils::modifyList(c(list(dir = dir), loop), list(...)))
  testthat::expect_no_warning(new()$write())
  ## FRS DijkstraSearch.cs:392 divides by LoopingMaxCost
  testthat::expect_warning(
    new(LoopingMaxCost = 0)$write(),
    "LoopingMaxCost 0: Forest Roads builds no loops",
    fixed = TRUE
  )
  ## FRS DijkstraSearch.cs:392 and PlugIn.cs:224 compare both on 0-100
  testthat::expect_warning(
    new(LoopingProbability = 150)$write(),
    "LoopingProbability 150 acts as 100",
    fixed = TRUE
  )
  testthat::expect_warning(
    new(LoopingMaxPercentageOfRoads = 101)$write(),
    "LoopingMaxPercentageOfRoads 101 acts as 100",
    fixed = TRUE
  )
  ## FRS MapManager.cs:917-962: Random returns no sites
  testthat::expect_warning(
    new(HeuristicForNetworkConstruction = "Random")$write(),
    "HeuristicForNetworkConstruction Random: this Forest Roads release builds no roads with it",
    fixed = TRUE
  )
  ## FRS MapManager.cs:201-203 drops the last 4 characters and adds -<timestep>.tif
  testthat::expect_error(
    new(OutputsOfRoadNetworkMaps = "r.t"),
    "OutputsOfRoadNetworkMaps must have 4 characters or more",
    fixed = TRUE
  )
  testthat::expect_warning(
    new(OutputsOfRoadNetworkMaps = "roads/net.tiff")$write(),
    "OutputsOfRoadNetworkMaps does not end in .tif: Forest Roads writes roads/net.-<timestep>.tif",
    fixed = TRUE
  )
  testthat::expect_no_warning(new(OutputsOfRoadNetworkMaps = "roads/net.TIF")$write())
})

testthat::test_that("an optional Forest Roads raster set to none, in any case, is written none", {
  ## FRS MapManager.cs:95-110 skips only none, None and "", and opens a file named NONE
  dir <- withr::local_tempdir("test_ForestRoads_")
  ext <- .fr_new(
    dir,
    CoarseElevationRaster = "NONE",
    FineElevationRaster = "NoNe",
    SoilsRaster = "NONE"
  )
  testthat::expect_identical(
    c(ext$CoarseElevationRaster, ext$FineElevationRaster, ext$SoilsRaster),
    rep("none", 3)
  )
  ext$CoarseWaterRaster <- "None"
  ext$FineWaterRaster <- "NONE"
  testthat::expect_identical(c(ext$CoarseWaterRaster, ext$FineWaterRaster), c("none", "none"))
})

testthat::test_that("elevation cost ranges are whole, ascending and contiguous", {
  ## FRS InputParametersParser.cs:133-134, ElevationCostRanges.cs:51-63
  msg <- "elevationCostRange: lower and upper must be whole numbers with lower < upper"
  testthat::expect_error(elevationCostRange(5, 5, 0), msg, fixed = TRUE)
  testthat::expect_error(elevationCostRange(0.5, 5, 0), msg, fixed = TRUE)
  testthat::expect_error(
    elevationCostRange(0, 5, NA_real_),
    "elevationCostRange: value must be a finite number",
    fixed = TRUE
  )
  dir <- withr::local_tempdir("test_ForestRoads_")
  ext <- .fr_new(dir)
  testthat::expect_error(
    ext$CoarseElevationCosts <- list(elevationCostRange(0, 9, 0), elevationCostRange(10, 20, 1)),
    "CoarseElevationCosts: each range must start where the one before ends; got 0-9, 10-20",
    fixed = TRUE
  )
  testthat::expect_error(
    ext$FineElevationCosts <- list(elevationCostRange(5, 8, 1), elevationCostRange(0, 5, 1)),
    "FineElevationCosts: each range must start where the one before ends; got 5-8, 0-5",
    fixed = TRUE
  )
})

testthat::test_that("road types are ones the road catalogue accepts", {
  ## FRS RoadCatalogue.cs:63-66, 104-147
  testthat::expect_error(
    roadType(1L, "a", -1),
    "roadType a: costMultiplier must be a finite number of 0 or more",
    fixed = TRUE
  )
  testthat::expect_error(
    roadType(1L, "a", 1, fluxMin = -1, fluxMax = 5),
    "roadType a: flux must be 0 or more",
    fixed = TRUE
  )
  testthat::expect_error(
    roadType(1.5, "a", 1),
    "roadType a: id must be a whole number",
    fixed = TRUE
  )
  testthat::expect_error(
    roadType(1L, "a", 1, maxAge = 2.5),
    "roadType a: maxAge must be a whole number",
    fixed = TRUE
  )
  testthat::expect_error(
    exitRoadType(0, "x"),
    "exitRoadType x: id must be a whole number",
    fixed = TRUE
  )

  dir <- withr::local_tempdir("test_ForestRoads_")
  ext <- .fr_new(dir)
  testthat::expect_error(
    ext$RoadTypes <- list(roadType(1L, "a", 1), roadType(1L, "b", 2)),
    "RoadTypes: road IDs must be unique; repeated: 1",
    fixed = TRUE
  )
  testthat::expect_error(
    ext$RoadTypesForExitingWood <- list(exitRoadType(5L, "a"), exitRoadType(5L, "b")),
    "RoadTypesForExitingWood: road IDs must be unique; repeated: 5",
    fixed = TRUE
  )
  testthat::expect_error(
    ext$RoadTypes <- list(roadType(1L, "a", 2), roadType(2L, "b", 2)),
    "RoadTypes: costMultiplier must increase down the table; got 2, 2",
    fixed = TRUE
  )

  flux <- list(
    roadType(1L, "a", 1, fluxMin = 0, fluxMax = 500),
    roadType(3L, "b", 2, fluxMin = 600, fluxMax = 900)
  )
  testthat::expect_error(
    .fr_new(dir, SimulationOfWoodFlux = TRUE, RoadTypes = flux)$write(),
    "RoadTypes: with SimulationOfWoodFlux, each flux range must have upper > lower and start where the one before ends; got 0-500, 600-900",
    fixed = TRUE
  )
  testthat::expect_warning(
    .fr_new(dir, RoadTypesForExitingWood = list(exitRoadType(1L, "mill")))$write(),
    "road ID 1 is in both RoadTypes and RoadTypesForExitingWood",
    fixed = TRUE
  )
  testthat::expect_warning(
    .fr_new(
      dir,
      RoadTypes = list(roadType(1L, "a", 1), roadType(2L, "b", 2)),
      RoadTypesForExitingWood = list(exitRoadType(1L, "mill"), exitRoadType(2L, "port"))
    )$write(),
    "road IDs 1, 2 are in both RoadTypes and RoadTypesForExitingWood",
    fixed = TRUE
  )
})
