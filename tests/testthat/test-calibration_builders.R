## build_calibration_spinup_scenario(), build_calibration_scenario_template() and
## run_calibration_spinup(), on a template made of text stubs. Scenario validation is switched off,
## because the stubs named .tif are not rasters: these tests are about which file lands where and
## what the written configs say, not about whether LANDIS-II would run them. LANDIS-II itself is
## replaced by stubs that write what a run would leave behind.

## A production-style scenario directory: a ForCS config the calibration patcher can read, a
## Dynamic Fire config naming its weather database `initial-weather-database.csv` (the other
## spelling in use), and every other input as a stub.
.make_production_template <- function(env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = env)
  stubs <- c(
    "dynamic-fuels.txt",
    "species.txt",
    "ecoregions.txt",
    "ecoregions.tif",
    "initial-communities.csv",
    "initial-communities.tif",
    "ground_slope.tif",
    "uphill_slope_azimuth.tif",
    "fire-ecoregions.tif",
    "initial-weather-database.csv",
    "DynamicFire_Spp_Table.csv"
  )
  for (f in stubs) {
    writeLines("template-content", fs::path(dir, f))
  }
  writeLines("LandisData  \"Scenario\"", fs::path(dir, "scenario.txt"))
  writeLines(
    c(
      "LandisData  \"ForC Succession\"",
      "Timestep    1",
      "SpinUp",
      ">>  On/Off  Biomass    Tolerance  Max",
      ">>  ----------------------------------------",
      "1  1  1  20"
    ),
    fs::path(dir, "forc-succession.txt")
  )
  writeLines(
    c(
      "LandisData  \"Dynamic Fire System\"",
      "InitialWeatherDatabase    initial-weather-database.csv",
      "SeverityCalibrationFactor    1.648"
    ),
    fs::path(dir, "dynamic-fire.txt")
  )
  ## a replicate directory, which neither builder may copy
  fs::dir_create(fs::path(dir, "rep01"))
  writeLines("output", fs::path(dir, "rep01", "Landis-log.txt"))
  dir
}

## The spun-up snapshot, with a GDAL sidecar that must travel with the raster.
.make_snapshot <- function(env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = env)
  csv <- fs::path(dir, "community-input-file-0.csv")
  tif <- fs::path(dir, "output-community-0.tif")
  writeLines("snapshot-csv", csv)
  writeLines("snapshot-tif", tif)
  writeLines("snapshot-aux", paste0(tif, ".aux.xml"))
  list(csv = csv, tif = tif)
}

.baseline_fire_tables <- function() {
  list(
    baseline_fire_size_table = tibble::tribble(
      ~EcoCode , ~EcoName , ~Mu  , ~Sigma , ~Max , ~SpFMCLo , ~SpFMCHi , ~SpHiProp , ~SumFMCLo , ~SumFMCHi , ~SumHiProp , ~FallFMCLo , ~FallFMCHi , ~FallHiProp , ~OpenFuelIndex , ~NumFires ,
             1 , "FRU59"  , 0.05 , 2.07   ,  521 ,      120 ,      120 , 0.5       ,        88 ,       114 , 0.5        ,        120 ,        120 , 0.5         ,              2 , 3.769
    ),
    baseline_fuel_type_table = defaultFuelTypeTable(),
    baseline_fire_damage_table = defaultFireDamageTable(),
    baseline_seasons_sim_table = tibble::tribble(
      ~Name    , ~LeafStatus , ~PropFire , ~PercentCuring , ~DayLengthProp ,
      "Spring" , "LeafOff"   , 0.25      ,             50 , 1.0            ,
      "Summer" , "LeafOn"    , 0.50      ,             51 , 1.0            ,
      "Fall"   , "LeafOff"   , 0.25      ,            100 , 1.0
    )
  )
}

## Uncommented, non-blank lines of a LANDIS-II text file, trimmed.
.config_lines <- function(path) {
  ln <- trimws(readLines(path, warn = FALSE))
  ln[nzchar(ln) & !startsWith(ln, ">>")]
}

test_that("the calibration template writes a fresh, uncalibrated Dynamic Fire config", {
  withr::local_options(landisutils.validate_scenario = FALSE)
  tmpl <- .make_production_template()
  snap <- .make_snapshot()
  out_dir <- fs::path(withr::local_tempdir(), "template")

  scen <- do.call(
    build_calibration_scenario_template,
    c(
      list(
        out_dir = out_dir,
        template_dir = tmpl,
        snapshot_ic_csv = snap$csv,
        snapshot_ic_tif = snap$tif,
        sim_years = 10L,
        cell_length = 100L
      ),
      .baseline_fire_tables()
    )
  )

  expect_identical(
    as.character(scen),
    as.character(fs::path(fs::path_real(out_dir), "scenario.txt"))
  )
  fire <- .config_lines(fs::path(out_dir, "dynamic-fire.txt"))
  ## the baseline factor, not the production config's calibrated one
  expect_true("SeverityCalibrationFactor    1" %in% fire)
  expect_false(any(grepl("1.648", fire, fixed = TRUE)))
  expect_true("EventSizeType    size_based" %in% fire)
  ## inputs keep the names the production config gave them
  expect_true("InitialWeatherDatabase    initial-weather-database.csv" %in% fire)
  expect_true("GroundSlopeFile    ground_slope.tif" %in% fire)
  expect_true("LogFile    fire/dynamic-fire-event-log.csv" %in% fire)
  expect_true(any(grepl("^1\\s+FRU59\\s+0.05\\s+2.07\\s+521\\b", fire)))
  ## the spun-up snapshot replaces the production communities, sidecar included
  expect_identical(readLines(fs::path(out_dir, "initial-communities.csv")), "snapshot-csv")
  expect_identical(readLines(fs::path(out_dir, "initial-communities.tif")), "snapshot-tif")
  expect_identical(readLines(fs::path(out_dir, "initial-communities.tif.aux.xml")), "snapshot-aux")
  ## succession is frozen past the end of the run
  expect_true("Timestep    11" %in% .config_lines(fs::path(out_dir, "forc-succession.txt")))
  expect_false(fs::dir_exists(fs::path(out_dir, "rep01")))
})

test_that("the calibration template tracks the cohort snapshots its timestep emits", {
  withr::local_options(landisutils.validate_scenario = FALSE)
  snap <- .make_snapshot()
  out_dir <- fs::path(withr::local_tempdir(), "template")

  build_calibration_scenario_template(
    out_dir = out_dir,
    template_dir = .make_production_template(),
    snapshot_ic_csv = snap$csv,
    snapshot_ic_tif = snap$tif,
    sim_years = 10L,
    cell_length = 100L,
    community_output_timestep = 5
  )

  expect_true("Timestep    5" %in% .config_lines(fs::path(out_dir, "output-biomass-community.txt")))
  scenario <- .config_lines(fs::path(out_dir, "scenario.txt"))
  expect_true(any(grepl(
    "^\"Output Biomass Community\"\\s+output-biomass-community.txt$",
    scenario
  )))
  expect_true(any(grepl("^\"Dynamic Fire System\"\\s+dynamic-fire.txt$", scenario)))
  expect_true("Duration    10" %in% scenario)

  manifest <- readLines(fs::path(out_dir, "output_manifest.txt"))
  expect_true(all(sprintf("community-input-file-%d.csv", c(0L, 5L, 10L)) %in% manifest))
  expect_false(any(sprintf("community-input-file-%d.csv", c(1:4, 6:9)) %in% manifest))
  ## the map-code raster is written once, at year 0
  expect_true("output-community-0.tif" %in% manifest)
  expect_false(any(grepl("output-community-(5|10)\\.tif", manifest)))
  ## the ForCS logs and the fire logs are tracked as well
  expect_true(all(c("log_Pools.csv", "fire/dynamic-fire-summary-log.csv") %in% manifest))
  ## without baseline tables the production fire config is kept as it was
  expect_true(
    "SeverityCalibrationFactor    1.648" %in% .config_lines(fs::path(out_dir, "dynamic-fire.txt"))
  )
})

test_that("a raster override brings its GDAL sidecars with it", {
  withr::local_options(landisutils.validate_scenario = FALSE)
  snap <- .make_snapshot()
  src <- withr::local_tempdir()
  slope <- fs::path(src, "coarse-slope.tif")
  writeLines("override-slope", slope)
  writeLines("override-tfw", paste0(slope, ".tfw"))
  out_dir <- fs::path(withr::local_tempdir(), "template")

  build_calibration_scenario_template(
    out_dir = out_dir,
    template_dir = .make_production_template(),
    snapshot_ic_csv = snap$csv,
    snapshot_ic_tif = snap$tif,
    cell_length = 100L,
    overrides = list(ground_slope.tif = slope)
  )

  expect_identical(readLines(fs::path(out_dir, "ground_slope.tif")), "override-slope")
  expect_identical(readLines(fs::path(out_dir, "ground_slope.tif.tfw")), "override-tfw")
  expect_false(fs::file_exists(fs::path(out_dir, "ground_slope.tif.aux.xml")))
})

test_that("the spinup scenario runs succession alone and tracks the snapshot year it is read at", {
  withr::local_options(landisutils.validate_scenario = FALSE)
  tmpl <- .make_production_template()
  ## a Biomass Succession scenario, whose species file is named by the scenario
  fs::file_delete(fs::path(tmpl, "forc-succession.txt"))
  writeLines(
    c("LandisData  \"Biomass Succession\"", "Timestep    10"),
    fs::path(tmpl, "biomass-succession.txt")
  )
  fs::file_move(fs::path(tmpl, "species.txt"), fs::path(tmpl, "species-core.txt"))
  writeLines(
    c("LandisData  \"Scenario\"", "Species    species-core.txt"),
    fs::path(tmpl, "scenario.txt")
  )
  out_dir <- withr::local_tempdir()
  writeLines("stale", fs::path(out_dir, "stale.txt"))

  scen <- build_calibration_spinup_scenario(
    out_dir = out_dir,
    template_dir = tmpl,
    duration = 2L,
    community_output_year = 1L,
    cell_length = 100
  )

  expect_identical(
    as.character(scen),
    as.character(fs::path(fs::path_real(out_dir), "scenario.txt"))
  )
  ## the output directory is rebuilt, and replicate directories are not copied
  expect_false(fs::file_exists(fs::path(out_dir, "stale.txt")))
  expect_false(fs::dir_exists(fs::path(out_dir, "rep01")))

  scenario <- .config_lines(scen)
  expect_true("Duration    2" %in% scenario)
  expect_true("Species    species-core.txt" %in% scenario)
  expect_true(any(grepl("^\"Biomass Succession\"\\s+biomass-succession.txt$", scenario)))
  expect_true(any(grepl(
    "^\"Output Biomass Community\"\\s+output-biomass-community.txt$",
    scenario
  )))
  expect_false(any(grepl("Dynamic Fire", scenario)))
  expect_true("Timestep    1" %in% .config_lines(fs::path(out_dir, "output-biomass-community.txt")))
  ## Biomass Succession has no fixed-name logs; the snapshot raster is the year-0 one
  expect_identical(
    readLines(fs::path(out_dir, "output_manifest.txt")),
    c("community-input-file-1.csv", "output-community-0.tif")
  )
})

test_that("the spinup scenario cannot read a snapshot after the run ends", {
  expect_error(
    build_calibration_spinup_scenario(
      out_dir = withr::local_tempdir(),
      template_dir = .make_production_template(),
      duration = 1L,
      community_output_year = 2L,
      cell_length = 100
    ),
    "community_output_year <= duration"
  )
})

## A spinup scenario directory: just a scenario.txt whose seed line landis_replicate() rewrites.
.make_spinup_dir <- function(env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = env)
  writeLines(
    c("LandisData  \"Scenario\"", ">> RandomNumberSeed    4357"),
    fs::path(dir, "scenario.txt")
  )
  dir
}

## Stand in for LANDIS-II: record the call and write the two Output Biomass Community files.
.fake_spinup_run <- function(seen, how, write = TRUE) {
  function(scenario_dir, scenario_file = "scenario.txt", ...) {
    seen$runs <- c(seen$runs, list(c(list(how = how, scenario_dir = scenario_dir), list(...))))
    if (write) {
      writeLines("MapCode,SpeciesName", fs::path(scenario_dir, "community-input-file-0.csv"))
      writeLines("tif", fs::path(scenario_dir, "output-community-0.tif"))
    }
    invisible(0L)
  }
}

test_that("run_calibration_spinup() runs a fresh rep01 and returns its deduplicated snapshot", {
  skip_on_os("windows")
  ## no method given and none configured: Docker on this platform
  withr::local_options(landisutils.run.method = NULL)
  seen <- new.env(parent = emptyenv())
  local_mocked_bindings(
    landis_run_docker = .fake_spinup_run(seen, "docker"),
    landis_run_local = .fake_spinup_run(seen, "local"),
    dedup_community_snapshot = function(csv, tif, ...) {
      seen$dedup <- c(csv, tif)
      invisible(NULL)
    }
  )
  scen <- .make_spinup_dir()
  ## a replicate left by an earlier run is replaced, not reused
  fs::dir_create(fs::path(scen, "rep01"))
  writeLines("stale", fs::path(scen, "rep01", "stale.txt"))

  out <- run_calibration_spinup(scen, base_seed = 777L, image = "img:tag", pull = TRUE)

  rep01 <- fs::path(fs::path_real(scen), "rep01")
  expect_identical(out, as.character(fs::path(rep01, "community-input-file-0.csv")))
  expect_length(seen$runs, 1L)
  run <- seen$runs[[1L]]
  expect_identical(run$how, "docker")
  expect_identical(as.character(run$scenario_dir), as.character(rep01))
  expect_identical(run$image, "img:tag")
  expect_true(run$pull)
  expect_false(fs::file_exists(fs::path(rep01, "stale.txt")))
  expect_true(
    "RandomNumberSeed    777  << optional parameter" %in% readLines(fs::path(rep01, "scenario.txt"))
  )
  expect_identical(seen$dedup, c(out, as.character(fs::path(rep01, "output-community-0.tif"))))
})

test_that("run_calibration_spinup() runs locally when asked, and can keep the raw snapshot", {
  seen <- new.env(parent = emptyenv())
  local_mocked_bindings(
    landis_run_docker = .fake_spinup_run(seen, "docker"),
    landis_run_local = .fake_spinup_run(seen, "local"),
    dedup_community_snapshot = function(...) stop("dedup was not asked for")
  )
  out <- run_calibration_spinup(.make_spinup_dir(), method = "local", dedup = FALSE)
  expect_identical(seen$runs[[1L]]$how, "local")
  expect_identical(readLines(out), "MapCode,SpeciesName")
})

test_that("run_calibration_spinup() stops when the run wrote no snapshot", {
  seen <- new.env(parent = emptyenv())
  local_mocked_bindings(landis_run_local = .fake_spinup_run(seen, "local", write = FALSE))
  expect_error(
    run_calibration_spinup(.make_spinup_dir(), method = "local"),
    "did not produce expected Output Biomass Community files"
  )
})
