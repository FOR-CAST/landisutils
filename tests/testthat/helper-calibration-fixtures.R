## Fixtures shared by the Dynamic Fire calibration tests (test-calibrate_dynamic_fire*.R and
## test-calibration_builders.R).

## calibration_par_names() is a CATALOGUE: `NumFires` and `NumFiresMultiplier` are alternative ways
## to express the same ignition rate, so no one calibration may carry both. Fixtures that want
## "every searchable parameter" take the multiplier out; the multiplier has its own tests.
.searchable_par_names <- function() setdiff(calibration_par_names(), "NumFiresMultiplier")

## A template directory holding every file the pre-flight requires, as empty stubs.
.make_min_template_dir <- function() {
  dir <- withr::local_tempdir(.local_envir = parent.frame())
  files <- c(
    "scenario.txt",
    "forc-succession.txt",
    "dynamic-fire.txt",
    "dynamic-fuels.txt",
    "species.txt",
    "ecoregions.txt",
    "ecoregions.tif",
    "initial-communities.csv",
    "initial-communities.tif",
    "ground_slope.tif",
    "uphill_slope_azimuth.tif",
    "fire-ecoregions.tif",
    "initial_weather_database.csv",
    "DynamicFire_Spp_Table.csv"
  )
  for (f in files) {
    fs::file_create(fs::path(dir, f))
  }
  dir
}

.make_min_observed <- function() {
  list(
    primary = list(
      lambda_obs = 8.23,
      n_fires_by_year = tibble::tibble(year = 1:74, n = sample.int(20, 74, replace = TRUE)),
      fire_sizes_ha = sort(stats::rlnorm(50, 3, 2))
    ),
    fru59 = NULL ## set below
  )
}

.make_default_cfg <- function() {
  list(
    lower = stats::setNames(rep(0, length(.searchable_par_names())), .searchable_par_names()),
    upper = stats::setNames(rep(1, length(.searchable_par_names())), .searchable_par_names()),
    ## 10 * npar, so the NP advisory stays quiet in expect_silent()
    NP = 10L * length(.searchable_par_names()),
    itermax = 10L,
    n_reps = 1L,
    sim_years = 5L,
    weights = c(count = 1, size = 1, area_fuel = 0, severity = 0),
    simulator = "mock",
    method = "local",
    n_cores = 1L,
    parallel = FALSE,
    base_seed = 1L,
    trace = FALSE
  )
}

## A `dynamic-fire.txt` with one FireSizesTable row and two FuelTypeTable rows.
.mini_fire_txt <- function(dir) {
  writeLines(
    c(
      "SeverityCalibrationFactor    1",
      "",
      ">>   Fire Sizes",
      ">> EcoCode EcoName Mu Sigma Max SpFMCLo SpFMCHi SpHiProp SumFMCLo SumFMCHi SumHiProp FallFMCLo FallFMCHi FallHiProp OpenFuelIndex NumFires",
      "1    FRU59    1.8    1.4    2370    120    120    0.5    88    114    0.5    120    120    0.5    2    0.87",
      "",
      "FuelTypeTable",
      ">> Index Base Surface IgnProb a b c q BUI maxBE CBH",
      "1    Conifer    C1    1.0    1    2    3    4    5    6    7",
      "2    Open    O1a    1.0    1    2    3    4    5    6    7"
    ),
    file.path(dir, "dynamic-fire.txt")
  )
  dir
}
