# Changelog

## landisutils 0.0.192

### Reading outputs

- [`list_pnet_output_maps()`](https://for-cast.github.io/landisutils/reference/list_pnet_output_maps.md)
  lists the maps Output-PnET wrote in a run directory, with their output
  keyword, species, time step and month, by matching the file templates
  in the extension’s input file against the files present. Open them
  with
  [`read_landis_raster()`](https://for-cast.github.io/landisutils/reference/read_landis_raster.md).
- [`pnet_output_units()`](https://for-cast.github.io/landisutils/reference/pnet_output_units.md)
  gives the units in the headers of PnET-Succession’s site and cohort
  tables and of Output-PnET’s `CohortBalance` table, which the readers
  drop from column names. A name can have different units in different
  tables.
- [`read_pnet_cohort_output()`](https://for-cast.github.io/landisutils/reference/read_pnet_cohort_output.md),
  [`read_pnet_establishment()`](https://for-cast.github.io/landisutils/reference/read_pnet_establishment.md)
  and
  [`read_pnet_site_output()`](https://for-cast.github.io/landisutils/reference/read_pnet_site_output.md)
  read the monthly cohort and site tables, and the establishment tables
  (one row per succession time step and species), that PnET-Succession
  writes for the sites named in `PNEToutputsites`. They look in
  `Output/<site>/`, where the LANDIS-II v8 images write them, and in
  `Output/PNEToutputsites/<site>/`. Column names are snake_case without
  units; cohort rows carry the species and birth year from the file
  name.
- [`read_pnet_output_tables()`](https://for-cast.github.io/landisutils/reference/read_pnet_output_tables.md)
  reads the Output-PnET tables (`CohortBalance`, `EstablishmentTable`,
  `MortalityTable`) and the landscape summaries by species and means by
  ecoregion that some map outputs write beside their maps. All but
  `CohortBalance` are returned in long form.

## landisutils 0.0.191

- landisutils now requires R 4.4 or later. Several functions use `%||%`,
  which base R provides only from 4.4.0, so on R 4.2 and 4.3 they failed
  with “could not find function”. R CMD check now runs on every R
  version from that minimum up to the current release.

## landisutils 0.0.190

### Extension inputs

- [`check_pnet_parameters()`](https://for-cast.github.io/landisutils/reference/check_pnet_parameters.md)
  checks a PnET-Succession parameter set the way the extension reads it.
  The main, species, generic and ecoregion files share one set of
  parameter names, matched without regard to case, and a name set in two
  of them aborts the run (“provided twice”). The check reports such
  names, species parameters that have no default and are not set, and
  `Latitude` or (when no climate library is used) `ClimateFileName` set
  in none of the main, generic and ecoregion files.
  `PnETSuccession$write()` runs it on the parameter files its main file
  names, and stops before writing anything if a file it names does not
  exist.
- [`defaultPnETSaxtonRawls()`](https://for-cast.github.io/landisutils/reference/defaultPnETSaxtonRawls.md)
  returns PnET-Succession’s default Saxton and Rawls soil table, 13 soil
  classes from `SAND` to `BEDR`, and
  [`prepPnETSaxtonRawlsParameters()`](https://for-cast.github.io/landisutils/reference/prepPnETSaxtonRawlsParameters.md)
  writes it, or a table edited from it, for `PnETSuccession`’s
  `SaxtonAndRawlsParameters`.
- `OutputBiomassPnET` writes files Output-PnET v8 reads. Its output
  keywords now match the extension’s 43: `Biomass` and
  `BelowgroundBiomass`, which the extension rejects, are refused, and
  `Wood-RootBiomass` and `Wood-FoliageBiomass` are accepted. Species
  after the first are written one per line below the `Species` line; on
  the same line they aborted the run. File templates are checked when
  set: only `{species}` and `{timestep}` are filled in, maps must end in
  `.img`, and `PET`, `AETAvg`, `AnnualPsn`, `MonthlyNetPsn`, `Albedo`,
  `MonthlyActiveLayerDepth` and `MonthlyFrostDepth`, whose summary
  tables are named from the map file, must end in `-{timestep}.img` or
  `_{timestep}.img`.
  [`defaultPnETOutputFiles()`](https://for-cast.github.io/landisutils/reference/defaultPnETOutputFiles.md)
  uses the file names of the extension’s v8 example.
- `PnETSuccession`’s `Latitude` must be from 0 to 90; the extension
  rejects southern latitudes. `PnETSuccession$write()` stops on a file
  path containing whitespace. Such a path was written in quotes, but the
  extension splits each line of its main file on whitespace regardless
  of quotes, so the run aborted.
- [`prepPnETClimateFile()`](https://for-cast.github.io/landisutils/reference/prepPnETClimateFile.md)
  matches column names without regard to case, drops columns the
  extension does not read (with a message), and checks what the
  extension checks: `Year` is a four-digit year or a `YYYY-YYYY` range,
  `TMax` lies from -80 to 80, `TMin` from -80 to `TMax`, and no value is
  missing. A file breaking these rules used to be written, and the run
  aborted on reading it.
- [`prepPnETDisturbanceReductions()`](https://for-cast.github.io/landisutils/reference/prepPnETDisturbanceReductions.md)
  accepts only the disturbance types the extension knows, `fire`,
  `wind`, `bda` and `harvest` (in any case), and any subset of the five
  pools. Any other column name used to be written as a disturbance type,
  which aborted the run, and all five pools were required.
- [`prepPnETGenericParameters()`](https://for-cast.github.io/landisutils/reference/prepPnETGenericParameters.md),
  [`prepPnETSpeciesParameters()`](https://for-cast.github.io/landisutils/reference/prepPnETSpeciesParameters.md)
  and
  [`prepPnETEcoregionParameters()`](https://for-cast.github.io/landisutils/reference/prepPnETEcoregionParameters.md)
  write files PnET-Succession v8 reads, including the extension’s own v8
  example, which they refused. They accept every parameter name the
  extension reads, in any case, and write it in the extension’s
  spelling. Only parameters with no default are required: `FolN`,
  `SLWmax`, `TOfol`, `AmaxA`, `AmaxB`, `HalfSat`, `PsnTMin`, `PsnTOpt`
  and `K` for species, and `SoilType`, `RootingDepth` and `PrecLossFrac`
  for ecoregions. Logical values are written `true` and `false`; the
  generic writer wrote `yes` and `no`, which the extension cannot read.
  A name given twice, a missing or empty value, a value containing a
  space, or an ecoregion value outside the range the extension accepts
  now stops the writer; each used to be written and abort the run.
  Numbers are written in fixed notation to 15 significant digits,
  whatever `getOption("digits")` is.
- [`prepPNEToutputsites()`](https://for-cast.github.io/landisutils/reference/prepPNEToutputsites.md)
  stops on a missing or empty value, or a site name containing
  whitespace; each used to be written and abort the run.
- [`read_pnet_parameters()`](https://for-cast.github.io/landisutils/reference/read_pnet_parameters.md)
  reads any PnET-Succession input file (main, generic, species,
  ecoregion, Saxton and Rawls, disturbance reductions) into R, as name
  and value pairs or as a table with row names kept as written, so an
  existing parameter set can be edited and written back with the
  `prepPnET*()` writers.

## landisutils 0.0.189

### Calibration

- [`calibrate_dynamic_fire()`](https://for-cast.github.io/landisutils/reference/calibrate_dynamic_fire.md)
  and
  [`run_calibration_validation()`](https://for-cast.github.io/landisutils/reference/run_calibration_validation.md)
  now refuse observed targets built on a different cell size from the
  scenario, as intended since 0.0.159. Both passed the path to
  `scenario.txt` where the check takes its directory, so the check found
  no `scenario.txt` and passed every payload. A payload whose
  `pixel_area_ha` disagrees with the template’s `CellLength` now stops
  either function before its first simulation;
  [`run_calibration_validation()`](https://for-cast.github.io/landisutils/reference/run_calibration_validation.md)
  checks before it starts its pool, not after its replicates.
- [`calibrate_dynamic_fire()`](https://for-cast.github.io/landisutils/reference/calibrate_dynamic_fire.md)
  runs with `cfg$itermax` of 1 or 5. It asked DEoptim to store every
  fifth population from the first, which nothing read, and DEoptim 2.2-8
  reads back fewer stored populations than it writes. At `itermax` 1 or
  5 DEoptim stopped with an error, and at any other `itermax` above 5
  not divisible by 5 it wrote one population past the end of its buffer.
  No intermediate populations are stored now, so
  `deoptim$member$storepop` is empty. Checkpointed searches were not
  affected.
- The calibration pool’s RAM cap reads `cfg$mem_limit` as
  `docker --memory` does: a bare number is bytes, and `b`, `k`, `m` and
  `g` (optionally followed by `b` or `ib`, in any case) are binary
  multiples. Any other unit is an error. Before, an unknown unit and a
  bare number were both read as GiB, so `"1024k"` capped the pool as if
  each container needed 1024 GiB.

### Running LANDIS-II

- [`landis_run()`](https://for-cast.github.io/landisutils/reference/landis_run.md)
  passes the console it finds to
  [`landis_process()`](https://for-cast.github.io/landisutils/reference/landis_run.md)
  when `landis_console` is not given; it passed `NULL`.
- [`fps_run_docker()`](https://for-cast.github.io/landisutils/reference/fps_run_docker.md)
  defaults `console` to `"docker"`. The default was
  [`landis_find_docker()`](https://for-cast.github.io/landisutils/reference/landis_find_docker.md),
  the LANDIS-II console’s path inside the image, so a call that relied
  on it could not start a container.

### Extension inputs

- `DynamicFire$write()` adds every file its `DynamicEcoregionTable` and
  `DynamicWeatherTable` name to `files`, so they are staged with the
  scenario; before, only the initial fire-region map and weather
  database were. Their `FileName` paths are now stored relative to
  `path`, as every other file path is: give each as the R session sees
  it (absolute, or relative to the working directory), not as a bare
  name relative to the scenario. A file outside `path` is an error.
- `SocialClimateFire`’s `DynamicAccidentalIgnitionMaps`,
  `DynamicLightningIgnitionMaps`, `DynamicRxIgnitionMaps` and
  `DynamicAccidentalSuppressionMaps` accept a data.frame of `Year` and
  `FileName`, as documented; every data.frame was refused before.
  [`write()`](https://rdrr.io/r/base/write.html) now writes
  `DynamicAccidentalSuppressionMaps`, between `RxSuppressionMap` and
  `GroundSlopeMap` where the extension reads it; it was accepted but
  never written. Every map named in the four tables is added to `files`,
  so it is staged with the scenario, and their `FileName` paths are
  stored relative to `path`, as every other map path is.
- `DynamicFuels$new()` builds with its defaults. An unset
  `SpeciesFuelCoefficients`, `FuelTypes` or `DisturbanceConversionTable`
  is now an empty table, which the extension accepts, instead of an
  error.
- `OutputCohortStats$new()` works with its default `SpeciesAgeStats`.
  Without species, the `SpeciesAgeStats` block is left out of the
  written file, because the extension rejects a statistic line that
  names no species.
- [`prepFireSizesTable()`](https://for-cast.github.io/landisutils/reference/prepFireSizesTable.md),
  [`prepInitialWeatherDatabase()`](https://for-cast.github.io/landisutils/reference/prepInitialWeatherDatabase.md),
  [`prepFuelTypesTable()`](https://for-cast.github.io/landisutils/reference/prepFuelTypesTable.md)
  and
  [`prepDisturbanceConversionTable()`](https://for-cast.github.io/landisutils/reference/prepDisturbanceConversionTable.md)
  no longer stop in the debugger. `prepFireSizesTable(df)` returns `df`
  with the FireSizes columns in the order the extension reads them and
  errors naming any that are missing; with no `df` it returns the empty
  table.
  [`prepDisturbanceConversionTable()`](https://for-cast.github.io/landisutils/reference/prepDisturbanceConversionTable.md)
  names its first column `Fuel`, the name `DynamicFuels` requires (it
  was `FuelType`, which `DynamicFuels` refused).
- [`insertFuelCurveTable()`](https://for-cast.github.io/landisutils/reference/insertFuelCurveTable.md)
  and `OriginalFire$write()` stop with a clear error when
  `FuelCurveTable` is `NULL`; it failed inside
  [`apply()`](https://rdrr.io/r/base/apply.html) before. Original Fire
  sets fire severity from this table, so it is required (see
  [`defaultFuelCurveTable()`](https://for-cast.github.io/landisutils/reference/defaultFuelCurveTable.md)).
- [`prepClimateConfig()`](https://for-cast.github.io/landisutils/reference/prepClimateConfig.md)
  requires `ClimateTimeSeries` and `SpinUpClimateTimeSeries`. A missing
  one used to be left out of the config, which the Climate Library then
  failed to parse.
- [`prepClimateConfig()`](https://for-cast.github.io/landisutils/reference/prepClimateConfig.md)
  writes `FineFuelMoistureCode`, `DuffMoistureCode`, `DroughtCode`,
  `FirstDayFire` and `LastDayFire` as settings when `UsingFireClimate`
  is yes. They were always written as comments, so a config with
  `UsingFireClimate = TRUE` failed to parse; with “no” they are still
  written as comments.

### Climate data

- [`get_clim_monthly_terraclim()`](https://for-cast.github.io/landisutils/reference/get_clim_monthly_terraclim.md),
  and so
  [`prep_monthly_weather()`](https://for-cast.github.io/landisutils/reference/prep_climate_data.md),
  reuse their cached TerraClim downloads. The cache check looked for a
  `YEAR=<year>` directory while the data are written to `Year=<year>`,
  so on a case-sensitive file system every call downloaded again and
  returned a path that did not exist. Caches written by earlier versions
  are found.
- [`assemble_climate_library_file_monthly_terraclim()`](https://for-cast.github.io/landisutils/reference/assemble_climate_library_file_monthly_terraclim.md)
  and
  [`prep_monthly_weather()`](https://for-cast.github.io/landisutils/reference/prep_climate_data.md)
  return `Year`, `Month` and `Variable` as their first columns, as the
  BioSIM and climr assemblers do. They came out as `Month`, `Variable`,
  `Year`, and the Climate Library rejects a monthly climate file whose
  header does not begin `Year,Month,Variable`.
- A finite `landisutils.biosim.timeout` now ends a BioSIM request the
  server never answers. Each attempt runs in a child R process with its
  own J4R client and JVM, and at the limit the child and the JVM are
  killed and the attempt is retried. The limit used to be set with
  [`setTimeLimit()`](https://rdrr.io/r/base/setTimeLimit.html), which R
  checks only while it runs R code, not while J4R waits for the server’s
  reply, so a stalled request hung. A child costs a JVM start per
  attempt (a few seconds), so with the default limit (`Inf`) requests
  still run in the calling process.

### Provenance

- [`prov_stochasticity()`](https://for-cast.github.io/landisutils/reference/prov_stochasticity.md)
  writes the base seed in full; a seed of 1,000,000 was shown as
  `1e+06`.
- [`prov_run_resources()`](https://for-cast.github.io/landisutils/reference/prov_run_resources.md)
  reports `n/a` for elapsed time or peak memory when no resource log
  records it, instead of failing with “missing value where TRUE/FALSE
  needed”.
- [`prov_landis_container()`](https://for-cast.github.io/landisutils/reference/prov_landis_container.md)
  and
  [`prov_landis_versions()`](https://for-cast.github.io/landisutils/reference/prov_landis_versions.md)
  show `n/a` for an image name or console version that could not be
  found, instead of `NA`.

### Growth calibration

- [`growth_factorial_ratio_grid()`](https://for-cast.github.io/landisutils/reference/growth_factorial_ratio_grid.md)
  accepts a plain data.frame of current parameters when the grid sweeps
  no `anpp_prop`. It failed with “no applicable method for ‘mutate’”.
- [`plot_growth_calibration()`](https://for-cast.github.io/landisutils/reference/plot_growth_calibration.md)
  and
  [`plot_growth_candidate()`](https://for-cast.github.io/landisutils/reference/plot_growth_candidate.md)
  with `density = TRUE` leave out the density layer, with a warning
  saying why, when every plot weight is 0 or NA. Before, ggplot2 dropped
  it at build time with a warning that did not say why.

### Tests

- The test suite now covers 99.8 % of the package’s lines, up from 80.4
  %. The new tests run LANDIS-II, Docker, BioSIM, climr and TerraClim
  calls against fakes and mocks, so they need no network, image or
  console.

## landisutils 0.0.188

- [`landis_run_docker()`](https://for-cast.github.io/landisutils/reference/landis_run_docker.md)
  and
  [`tar_landis()`](https://for-cast.github.io/landisutils/reference/tar_landis.md)
  apply `mem_limit` to every run, the first included. Until now a
  replicate with no resource log from an earlier attempt ran with no
  cap, and
  [`tar_landis()`](https://for-cast.github.io/landisutils/reference/tar_landis.md)
  stages every attempt from a fresh copy, so under `work_root` (or
  `LANDIS_SCRATCH`) the cap was never applied. The default `mem_limit`
  is now `NULL` (no cap), so a caller that set none keeps running
  uncapped, as its first runs always did; one that set a cap now gets
  it.
- [`landis_run_docker()`](https://for-cast.github.io/landisutils/reference/landis_run_docker.md)
  gains `prior_rep_dir`, a second directory searched for an earlier
  attempt’s resource log;
  [`tar_landis()`](https://for-cast.github.io/landisutils/reference/tar_landis.md)
  passes the final replicate directory. A replicate killed at its cap is
  archived there with its peak, and its next attempt gets
  `peak * mem_margin`, as a rerun in place always did.

## landisutils 0.0.187

- [`calibrate_dynamic_fire()`](https://for-cast.github.io/landisutils/reference/calibrate_dynamic_fire.md)
  records the best objective value after each DEoptim generation, the
  last one included. DEoptim’s `member$bestvalit` holds the best of the
  population entering each generation, so the trace was one generation
  late and a search that improved in its final generation wrote a trace
  ending above its own best (`objective`). The trace CSV’s first column
  is renamed from `iter` to `generation`, so a reader can tell the
  corrected trace from one written by an earlier version. Early stopping
  now also sees the latest generation’s result.

## landisutils 0.0.186

- [`calibrate_dynamic_fire()`](https://for-cast.github.io/landisutils/reference/calibrate_dynamic_fire.md)
  resumes from its checkpoint after the observed targets are rebuilt
  from the same data. The evaluation fingerprint hashed the
  `computed_at` time that
  [`save_observed_fire_targets()`](https://for-cast.github.io/landisutils/reference/save_observed_fire_targets.md)
  stamps on its payload, so any rebuild rejected the checkpoint and the
  cached trial losses, and the search restarted at generation 1. The
  fingerprint now leaves out `computed_at` and `notes`. A checkpoint
  written by an earlier version does not match the new fingerprint, so
  upgrade between searches, not during one.

## landisutils 0.0.185

- `ForestRoadsSimulation$write()` registers every input raster the file
  names, not only `RasterOfBuildableZones` and `InitialRoadNetworkMap`:
  `CoarseElevationRaster`, `FineElevationRaster`, `CoarseWaterRaster`,
  `FineWaterRaster` and `SoilsRaster` too, unless set to `"none"` (in
  any case, as the extension reads it). Before, a scenario that used one
  was staged without it. A named raster that is not under `path` is now
  an error at write time.

## landisutils 0.0.184

- Dynamic Fire calibrations can score fire counts zone by zone, for a
  landscape divided into several fire regions. A landscape total can
  match while one zone burns too often and another too rarely, which in
  a range-of-variation study misplaces the stand ages.
- [`save_observed_fire_targets()`](https://for-cast.github.io/landisutils/reference/save_observed_fire_targets.md)
  gains `zones`, `zone_field` and `record`. With `zones` (each fire
  region’s `EcoCode`, `EcoName` and whether it is `calibrated`), the
  payload carries one observed block per zone in `$zones` and each
  calibrated zone’s share of the calibrated zones’ ignitions in
  `$zone_weights`. Each zone’s fire sizes are tested against the whole
  ignition record, so a perimeter shared with a fire in the next zone is
  still detected. An ignition in a zone the table does not name, or a
  zone name that is not letters and digits only, is an error.
- [`loss_from_stats()`](https://for-cast.github.io/landisutils/reference/loss_from_stats.md)
  scores `count` as the weighted sum of per-zone terms when the payload
  carries zones, each against the zone’s year-to-year sd floored at the
  Poisson sd `sqrt(lambda)`. A simulated fire belongs to the fire region
  its event log names; one in a region the payload does not name is an
  error. The result gains `zones`, a per-zone table of count terms and
  size diagnostics (NULL without zones), and a new component `size_p99`,
  the log10 gap between simulated and observed 99th-percentile fire
  sizes once both samples hold 100 fires (weight 0 by default). A
  payload without zones scores exactly as before.
- [`area_by_fuel_base()`](https://for-cast.github.io/landisutils/reference/area_by_fuel_base.md)
  and
  [`severity_cell_counts()`](https://for-cast.github.io/landisutils/reference/severity_cell_counts.md)
  are exported (formerly internal `.area_by_fuel_base()` and
  `.severity_cell_counts()`), so figures drawn outside the package
  decode fuel types and count severity the way the objective does.
- [`plot_calibration_fire_sizes()`](https://for-cast.github.io/landisutils/reference/plot_calibration_fire_sizes.md)
  gains `scale = "exceedance"` (the share of fires at least each size,
  log-log, with the observed 95th and 99th percentiles marked) and
  `by_zone`.
  [`plot_calibration_fire_counts()`](https://for-cast.github.io/landisutils/reference/plot_calibration_fire_counts.md)
  gains `by_zone`.
  [`plot_calibration_severity()`](https://for-cast.github.io/landisutils/reference/plot_calibration_severity.md)
  gains `weight_by = "cells"`.

## landisutils 0.0.183

- New calibration plots that take plain data frames and return a ggplot
  with no title, verdict or caption, so projects that score their
  calibrations differently can share them. Every check is optional: a
  reference can be a bare target value.
  - [`calibration_box_stats()`](https://for-cast.github.io/landisutils/reference/calibration_box_stats.md):
    box statistics with the whiskers at chosen quantiles (a check’s
    range, not 1.5 IQR), and the values beyond them. The quantiles are
    interpolated (type 7), not order statistics.
  - [`replicate_percentile()`](https://for-cast.github.io/landisutils/reference/replicate_percentile.md):
    the mid-rank percentile of a value among simulated replicates, ties
    counted as half.
  - [`plot_calibration_replicates()`](https://for-cast.github.io/landisutils/reference/plot_calibration_replicates.md):
    one box of per-replicate values with each reference value in a
    column beside it, labelled with its percentile among the replicates.
  - [`plot_calibration_groups()`](https://for-cast.github.io/landisutils/reference/plot_calibration_groups.md):
    an observed and a simulated box for each group, with diamonds at the
    values compared. A group with one observed value and no draws shows
    it as a point, with its interval as a bar when one is given.
  - [`plot_fire_regime_multipliers()`](https://for-cast.github.io/landisutils/reference/plot_fire_regime_multipliers.md):
    multipliers of a baseline fire regime (count, size, area) on a log
    scale, as steps through periods or as points across categories such
    as climate envelopes, with an optional second facet.

## landisutils 0.0.182

- `ForCS` writes the two optional spin-up inputs of ForCS 4.2.0, after
  `SpinUp`: `SpinUpReturnIntervals` (a table of return interval, cycle
  disturbance and last disturbance per ecoregion) and
  `SpinUpLastDisturbanceMap` (a GeoTIFF of codes that override the
  ecoregion’s last disturbance cell by cell, with its code table). New
  constructor arguments `SpinUpReturnIntervals`,
  `SpinUpLastDisturbanceMap` and `SpinUpLastDisturbanceCodes`, and new
  [`insertSpinUpReturnIntervals()`](https://for-cast.github.io/landisutils/reference/insertSpinUpReturnIntervals.md)
  and
  [`insertSpinUpLastDisturbanceMap()`](https://for-cast.github.io/landisutils/reference/insertSpinUpLastDisturbanceMap.md).
  A disturbance is `fire 1` to `fire 5` or a single word; ForCS’s
  two-word types (`land use`) cannot be written. Without these arguments
  the file is unchanged.

## landisutils 0.0.181

- New
  [`fire_cohort_mortality()`](https://for-cast.github.io/landisutils/reference/fire_cohort_mortality.md),
  the expected mortality of a cohort under Dynamic Fire’s optional
  per-species `GroundFireKill`: below severity 5 the species leaves the
  damage table and all its cohorts die together in a burned cell with
  that probability. Without a value it equals
  `as.numeric(fire_cohort_killed())`, which is unchanged.
  [`landis_dominant_cohorts()`](https://for-cast.github.io/landisutils/reference/landis_dominant_cohorts.md)
  gains a `ground_fire_kill` column, read from the species CSV (NA
  without a value or a column).
- [`landis_overstory_mortality_share()`](https://for-cast.github.io/landisutils/reference/landis_overstory_mortality_share.md)
  scores the share with
  [`fire_cohort_mortality()`](https://for-cast.github.io/landisutils/reference/fire_cohort_mortality.md),
  so a species’ `GroundFireKill` counts as its value at severity 1 to 4
  (`high_cells` is then the expected number of cells, possibly
  fractional). It stops unless `Landis-log.txt` carries the extension’s
  `Ground-fire kill:` line with each value of the species table,
  compared as numbers. A replicate without the column scores as before.
- [`patch_fire_config()`](https://for-cast.github.io/landisutils/reference/patch_fire_config.md)
  accepts `GroundFireKill_<code>` names (see new
  [`ground_fire_kill_par_names()`](https://for-cast.github.io/landisutils/reference/ground_fire_kill_par_names.md))
  and writes them to the `GroundFireKill` column of the species table
  the config names, with a blank for every other species, so a
  calibration trial can carry the extension’s per-species ground-fire
  kill. A code not in the table, or a value outside 0 to 1, stops.
  Without such a name the table is left untouched;
  [`calibration_par_names()`](https://for-cast.github.io/landisutils/reference/calibration_par_names.md)
  is unchanged.
- `plot_growth_calibration(density = TRUE)` sets an explicit `order` on
  its guides (“Reference” first, then “Weighted plot density”). ggplot2
  otherwise ordered them by an internal hash, so one species’ panel drew
  them the other way round from its siblings.
- [`extract_landscape_cohort_structures()`](https://for-cast.github.io/landisutils/reference/extract_landscape_cohort_structures.md)
  names its count column `n_cells`, not `n_communities`: it counts
  initial-community map codes, which before `CleanMapCodes()` is one
  grid cell each, not communities.
  [`read_landscape_cohort_structures()`](https://for-cast.github.io/landisutils/reference/read_landscape_cohort_structures.md)
  still reads a file written with the old name and returns it as
  `n_cells`.
- `plot_growth_candidate(candidate_curve = NULL)` no longer adds a
  legend key for a candidate line it does not draw.

## landisutils 0.0.180

- [`calibrate_dynamic_fire()`](https://for-cast.github.io/landisutils/reference/calibrate_dynamic_fire.md)
  passes `cfg$parse_options` to every trial’s parse. 0.0.179 added the
  pre-flight that rejects `severity_weighting = "cell"` without
  `parse_options$by_class`, but nothing then carried the setting from
  `cfg` into the trial, so a search could satisfy the pre-flight and
  fail on its first evaluation for want of the per-class counts – a
  multi-day run dying minutes after launch, and one that every other
  test in the suite passed.
- [`run_calibration_validation()`](https://for-cast.github.io/landisutils/reference/run_calibration_validation.md)’s
  `parse_options` defaults to `NULL`, which takes `cfg$parse_options`,
  instead of to an empty list. A validation scored with
  `cfg$severity_weighting = "cell"` needs the same per-class counts the
  search collected, and with the old default every caller had to repeat
  the setting at each call site and keep it in step with `cfg` by hand.
  Passing a list explicitly still overrides it.

## landisutils 0.0.179

- [`loss_from_stats()`](https://for-cast.github.io/landisutils/reference/loss_from_stats.md)
  gains `severity_weighting`, which chooses what one unit of the
  simulated severity distribution is. `"event"`, the default and the
  historical behaviour, gives every fire one vote whatever its size;
  `"area"` weights each fire’s mean severity by the area it burned;
  `"cell"` uses the severity of every burned cell, which also drops the
  per-fire averaging, so a fire that is half unburned and half crowning
  contributes to both tails instead of to the middle. The observed
  reference is a share of burned AREA, so `"event"` is the one setting
  known to compare unlike quantities, and it remains the default only
  because changing it changes which parameters a search prefers. The
  three are not small variations on each other: measured over 92
  replicates of one landscape the high class held 9 percent of the
  simulated distribution counted per event, 60 percent counted per area
  and 63 percent counted per cell, against 17 percent observed, and the
  chi-squared against the observation ran 0.39, 1.31 and 1.46. The
  setting used is returned as `severity_weighting` alongside `total`,
  `components` and `weights`, because a stored fit that does not say how
  its severity component was counted cannot be compared with another.
- [`calibrate_dynamic_fire()`](https://for-cast.github.io/landisutils/reference/calibrate_dynamic_fire.md)
  and
  [`run_calibration_validation()`](https://for-cast.github.io/landisutils/reference/run_calibration_validation.md)
  take the weighting from `cfg$severity_weighting`, falling back to
  `getOption("landisutils.calibration.severity_weighting", "event")`. It
  comes from `cfg` rather than the option alone because a PSOCK worker
  does not inherit the controller’s options, which would otherwise score
  the search on one weighting and the validation on another with nothing
  reporting the disagreement.
- [`calibrate_dynamic_fire()`](https://for-cast.github.io/landisutils/reference/calibrate_dynamic_fire.md)
  stops at its pre-flight when `cfg$severity_weighting` is `"cell"`
  while `cfg$parse_options$by_class` is not `TRUE`. Those per-class
  counts are collected only at parse time, and a replicate is parsed
  once and then deleted, so without the check a multi-day search either
  aborts minutes after launch or, where the severity weight is zero,
  runs to completion having never scored what was asked for.

## landisutils 0.0.178

- [`plot_growth_calibration()`](https://for-cast.github.io/landisutils/reference/plot_growth_calibration.md)
  and
  [`plot_growth_candidate()`](https://for-cast.github.io/landisutils/reference/plot_growth_candidate.md)
  key only the reference sources they draw. The “Reference” legend
  always listed SORTIE, TIPSY and VDYP, so a figure without a VDYP
  series showed a VDYP key with no line.
  [`scale_linetype_growth_reference()`](https://for-cast.github.io/landisutils/reference/scale_linetype_growth_reference.md)
  gains `sources`, which the two plots pass; each source keeps its
  linetype on every figure. `NULL`, the default, keys every source as
  before.

## landisutils 0.0.177

- [`write_fps_raw_out_parquet()`](https://for-cast.github.io/landisutils/reference/write_fps_raw_out_parquet.md)
  publishes a zero-row partition for a header-only `FPS_raw_out.csv`,
  which is FPSM’s output for a run that sends no carbon to the product
  sector, such as one with no harvest. It used to stop with “empty
  input”, so every replicate of a run that does not harvest errored, and
  a pipeline that skips errored branches could not tell those from a
  failed FPSM run. The replicate label now comes from the path, as the
  scenario’s did. A file with no header is still an error.
- [`read_fps_raw_out()`](https://for-cast.github.io/landisutils/reference/read_fps_raw_out.md)
  reads the six codes as integer and the two amounts as double, instead
  of letting
  [`utils::read.csv()`](https://rdrr.io/r/utils/read.table.html) guess.
  A header-only file used to read as logical columns, and an amount
  column whose values were all whole read as integer in one replicate
  and double in another, so the replicates’ partitions did not share a
  schema.

## landisutils 0.0.176

- [`landis_overstory_mortality_share()`](https://for-cast.github.io/landisutils/reference/landis_overstory_mortality_share.md)
  gains `by_class`, which adds the replicate’s burned cells counted by
  timestep, map code and severity class, as an integer tibble `by_class`
  (`timestep`, `MapCode`, `class`, `cells`). A burned cell with no map
  code is counted under an NA `MapCode`, and class 0 is a cell burned
  with no cohort damaged. Refitting the damage table needs these counts:
  with the dominant cohorts and the kill rule below, they let the share
  be recomputed at another damage table from the same severity maps.
  `FALSE`, the default, leaves the result as it was.
- New
  [`landis_dominant_cohorts()`](https://for-cast.github.io/landisutils/reference/landis_dominant_cohorts.md)
  returns, for each map code, the cohort that
  [`landis_overstory_mortality_share()`](https://for-cast.github.io/landisutils/reference/landis_overstory_mortality_share.md)
  scores: the largest-biomass cohort of a species with both a fire
  tolerance and a longevity, with ties going to the cohort listed first.
  It reads the same files, under the same directive-resolved names.
- New
  [`fire_cohort_killed()`](https://for-cast.github.io/landisutils/reference/fire_cohort_killed.md)
  exports the share’s kill rule: severity 5 kills, and severities 1 to 4
  kill a cohort whose age is at or below the damage table’s percentage
  of longevity for severity minus tolerance. The share now calls it.
  With `engine_rule = TRUE` (also a new argument of the share) the age
  test is made in single precision, as Dynamic Fire makes it, so a
  cohort exactly at a threshold can survive where the default test kills
  it.
- [`parse_dynamic_fire_logs()`](https://for-cast.github.io/landisutils/reference/parse_dynamic_fire_logs.md)
  gains `event_fields`, which appends five columns to `events`:
  `selected_size` (the log’s `SelectedSizeOrDuration`), `season` (the
  index in `FireSeason`, as `"0"`, `"1"` or `"2"`), `size_bin`
  (`SizeBin`), and `init_row` and `init_col` (`InitSiteRow` and
  `InitSiteColumn`). It also passes `by_class` and `engine_rule` to
  [`landis_overstory_mortality_share()`](https://for-cast.github.io/landisutils/reference/landis_overstory_mortality_share.md).
- [`sim_landis()`](https://for-cast.github.io/landisutils/reference/sim_landis.md),
  `.parse_rep_isolated()` and
  [`run_calibration_validation()`](https://for-cast.github.io/landisutils/reference/run_calibration_validation.md)
  gain `parse_options`, a list of those three options that every parse,
  in-process or in the isolated child, applies. It is needed because a
  replicate is deleted once parsed, so the options must be given before
  the run. A malformed list stops before anything is simulated.
- With every new option at its default, the output is 0.0.175’s for
  valid cohorts. The one change is in
  [`fire_cohort_killed()`](https://for-cast.github.io/landisutils/reference/fire_cohort_killed.md)
  and so in the share, for invalid cohorts. 0.0.175 killed a dominant
  cohort of age 0 when severity minus tolerance was below the table’s
  smallest difference, where
  [`fire_cohort_killed()`](https://for-cast.github.io/landisutils/reference/fire_cohort_killed.md)
  kills nothing. It returned an NA `high_cells` when a dominant cohort’s
  `CohortAge` was NA, and counted such a cohort as killed at class 5; a
  missing input now kills nothing. It also counted as killed a cohort at
  a class above 5 (map values of 8 or more, which the extension never
  writes); 0.0.176 kills none.

## landisutils 0.0.175

- [`landis_overstory_mortality_share()`](https://for-cast.github.io/landisutils/reference/landis_overstory_mortality_share.md)
  now resolves the Dynamic Fire per-species table from
  `dynamic-fire.txt`’s `Species_CSV_File` directive instead of a
  hardcoded `DynamicFire_Spp_Table.csv`, falling back to that name when
  no directive is present. `DynamicFire$new()` writes the table as
  `dynamic-fire-species.csv`, so the function’s all-files guard returned
  `NULL` for every scenario this package writes and the `mortality` loss
  component scored a STRUCTURAL ZERO – identical for every parameter
  set, leaving `DamageAgeMultiplier` with no gradient through its only
  route into the loss. This is the same defect 0.0.171 fixed for the
  core species file, one file over: it was still exactly zero through a
  10-replicate baseline validation run on 2026-10-20 to measure it, with
  `overstory_mortality` `NULL` in all ten replicates and the core
  species file resolving correctly. Both names now come from their
  directives, and the suite missed both because the test fixture is
  modelled on the upstream LANDIS-II example rather than on this
  package’s own writers.

## landisutils 0.0.174

- [`landis_run_docker()`](https://for-cast.github.io/landisutils/reference/landis_run_docker.md)
  no longer warns when a container exits between its liveness check and
  the `docker stats` poll that tracks peak memory. `docker stats` then
  exits 1, which [`system2()`](https://rdrr.io/r/base/system2.html)
  reported as a warning on the target; the poll now runs through
  [`processx::run()`](http://processx.r-lib.org/reference/run.md) and
  counts that sample as missing.
- [`plot_growth_structures()`](https://for-cast.github.io/landisutils/reference/plot_growth_structures.md)’s
  subtitle, with starting-age classes, says the spacing between lines is
  mostly stand age, not parameters. The parameter set also moves it, by
  less than the starting age does.

## landisutils 0.0.173

- [`landis_run_docker()`](https://for-cast.github.io/landisutils/reference/landis_run_docker.md)
  and
  [`fps_run_docker()`](https://for-cast.github.io/landisutils/reference/fps_run_docker.md)
  now record the image digest in `docker_image.log`. Since 0.0.19 they
  passed `docker image inspect` its `--format` template unquoted through
  [`system2()`](https://rdrr.io/r/base/system2.html), which runs a
  shell; the shell split the template at its spaces, the command failed,
  and every sidecar held only the note that the digest was unavailable.
  Both now quote every argument, in one shared helper.
- [`landis_image_info()`](https://for-cast.github.io/landisutils/reference/landis_image_info.md)
  reports a sidecar that holds only that note with
  `source = "recorded"`, not `"captured"`, and
  [`prov_landis_container()`](https://for-cast.github.io/landisutils/reference/prov_landis_container.md)
  labels it “recorded at run time; digest not captured”. It used to
  report the note itself as the image name and call the run captured.

## landisutils 0.0.172

- [`run_calibration_validation()`](https://for-cast.github.io/landisutils/reference/run_calibration_validation.md)
  and the single-host FORK cluster of
  [`calibrate_dynamic_fire()`](https://for-cast.github.io/landisutils/reference/calibrate_dynamic_fire.md)
  now run a garbage collection before they fork. A forked child inherits
  objects that are unreachable but not yet collected, and when one holds
  an NNG context or socket (crew and mirai leave one behind for every
  task), the child’s first garbage collection runs its finalizer and
  NNG’s fork guard kills the child with SIGILL. A validation that forked
  from a process which had run crew tasks lost all 40 replicates this
  way, and left their containers running. Collecting first runs those
  finalizers in the parent, where they are safe. `nanonext` joins
  Suggests, for the regression test.

## landisutils 0.0.171

- [`landis_overstory_mortality_share()`](https://for-cast.github.io/landisutils/reference/landis_overstory_mortality_share.md)
  reads the core species file under the name `scenario.txt` gives it,
  rather than a hardcoded `species.txt`. `writeSpecies()` names that
  file `species-core.txt`, so for every scenario this package writes the
  hardcoded name was absent, the function’s all-files guard returned
  `NULL`, and
  [`loss_from_stats()`](https://for-cast.github.io/landisutils/reference/loss_from_stats.md)
  scored the `mortality` component as 0. The zero was structural, not a
  fit: it was identical for every parameter set, so a parameter whose
  only route into the objective is that component had no gradient at
  all. On a completed 25-generation Dynamic Fire calibration
  (2026-10-09) `comp_mortality` was exactly 0 in all 519 evaluations and
  the share was `NULL` in all 20 validation replicates, leaving
  `DamageAgeMultiplier` at a rank correlation of -0.036 with the total
  loss. The name now comes from the `Species` directive, the same lookup
  the calibration scenario builder already used, and falls back to
  `species.txt` when there is no directive to read, so the LANDIS-II
  examples keep working. Any calibration fitted with
  `weights["mortality"] > 0` before this release scored one component
  fewer than it recorded; refit it.

## landisutils 0.0.170

- [`observed_fire_sizes()`](https://for-cast.github.io/landisutils/reference/observed_fire_sizes.md)
  no longer gives every same-year ignition inside a perimeter polygon
  the polygon’s whole `SIZE_HA`. NBAC maps some neighbouring fires of a
  year as parts of one feature, whose size is the area of them all, so
  each fire took the area of every fire mapped with it. In a 196-fire
  record from one BC fire regime unit (1991-2020), a fire whose own part
  is 521 ha entered at 2,673 ha, because its feature also holds a 2,370
  ha part 9.9 km away, burned by a fire that started 47 m outside the
  unit; five other fires took merged sizes, and corrected, the record’s
  mean falls from 27.8 to 15.6 ha. A point now takes the polygon’s
  `SIZE_HA` only when no other ignition of that year, of
  `ignition_min_ha` (1 ha) or more, lies inside the polygon or within
  `conflict_m` (500 m) of it. Otherwise the polygon’s parts are grouped,
  joining parts no more than `part_gap_m` (250 m) apart, and the point
  takes its own group’s area, measured from the geometry, when no other
  such ignition lies in or within `conflict_m` of that group, or keeps
  its own `SIZE_HA` when one does. A fire mapped in several parts with
  no other ignition near it keeps the whole polygon’s size, so a
  fragmented fire is not cut to the part holding its ignition. The other
  ignitions come from the new `ignitions` argument, which defaults to
  `points`: pass the whole point record, since a fire that burned into a
  region may have started outside it, and polygons not clipped to the
  region.
  [`save_observed_fire_targets()`](https://for-cast.github.io/landisutils/reference/save_observed_fire_targets.md)
  gains `ignitions` and passes it on for both ecoregions. Sizes change
  only where another such ignition lies in a polygon or within
  `conflict_m` of it, so one just outside the polygon counts too: a
  mapped perimeter need not contain the ignition of the fire it maps.
  `conflict_m` and `part_gap_m` are in metres whatever the CRS’s linear
  unit. Upgrading invalidates no `targets` target that calls either
  function, so rebuild those, and anything fitted to their sizes, by
  hand.

## landisutils 0.0.169

- A
  [`tar_landis()`](https://for-cast.github.io/landisutils/reference/tar_landis.md)
  replicate no longer stages, or hashes, other scenarios’ files. When a
  pattern maps over the scenario directory but not over the dependency
  targets, every branch receives every scenario’s files, and
  [`landis_dep_files()`](https://for-cast.github.io/landisutils/reference/landis_dep_files.md)
  staged one copy of each basename found in any of them, the replicate’s
  own first. A scenario without wind thus carried another scenario’s
  wind configuration, and adding a scenario to the fleet, or editing a
  file only another scenario reads, made the finished replicates of the
  others stale. A file inside a sibling of the replicate’s scenario
  directory is now taken to belong to another scenario and is not
  staged; files under the scenario directory, directly in its parent or
  outside it are staged as before, so inputs that scenarios share must
  not sit in a sibling directory. A replicate staged by an earlier
  version stays current while some scenario in the dependencies still
  has a file of each name it was given from another:
  [`landis_dep_files()`](https://for-cast.github.io/landisutils/reference/landis_dep_files.md)
  returns the files it leaves out as the attribute `"foreign"`, and
  [`landis_rep_is_current()`](https://for-cast.github.io/landisutils/reference/landis_rep_is_current.md)
  rebuilds the earlier hash from the replicate’s own files and the
  copies of those files found in the replicate directory. A change to
  the replicate’s own files still makes it stale, and a replicate whose
  own scenario file is missing from the dependencies is never accepted
  through the earlier hash. The command
  [`tar_landis()`](https://for-cast.github.io/landisutils/reference/tar_landis.md)
  generates is unchanged, so upgrading invalidates no target.

## landisutils 0.0.168

- The burned-area-by-base-fuel comparison,
  [`loss_from_stats()`](https://for-cast.github.io/landisutils/reference/loss_from_stats.md)’s
  `area_fuel` component and
  [`plot_calibration_area_by_fuel()`](https://for-cast.github.io/landisutils/reference/plot_calibration_area_by_fuel.md),
  misread fuel types on the simulated side. Dynamic Fuels writes each
  active cell of a `FuelType` map as its fuel-type index plus one, but
  the map values were read through `observed$fuel_code_to_base`, the
  code table of the observed fuel raster, so C-5 (map value 6) was
  scored as `ConiferPlantation`.
  [`parse_dynamic_fire_logs()`](https://for-cast.github.io/landisutils/reference/parse_dynamic_fire_logs.md)
  now returns `area_by_fuel_ha` with `fuel_index` (the map value minus
  one) and `base`, that index’s base fuel type in the run’s own
  `FuelTypeTable`, read from `dynamic-fire.txt`;
  [`defaultFuelTypeTable()`](https://for-cast.github.io/landisutils/reference/defaultFuelTypeTable.md)
  is used, with a warning, when the table cannot be read. `fuel_code`
  keeps the raw map value. Scoring and the figure use `base`. A
  replicate parsed by an earlier version has no `base`; its map values
  are decoded through
  [`defaultFuelTypeTable()`](https://for-cast.github.io/landisutils/reference/defaultFuelTypeTable.md),
  with a warning once per session. The fallback that attributes each
  fire to its ignition fuel reads the event log’s `InitFuel`, which is
  an index with no offset, through the same table.

- [`save_observed_fire_targets()`](https://for-cast.github.io/landisutils/reference/save_observed_fire_targets.md)
  decodes a categorical `fuel_types_rast` by category label, through the
  new `fuel_label_to_base` argument, default
  [`bc_fuel_label_to_base()`](https://for-cast.github.io/landisutils/reference/bc_fuel_label_to_base.md).
  It misread both forms of the raster
  [`terra::rasterize()`](https://rspatial.github.io/terra/reference/rasterize.html)
  makes from a factor field. With the labels attached,
  [`terra::freq()`](https://rspatial.github.io/terra/reference/freq.html)
  returned labels, which became missing codes and were dropped. With the
  labels lost, as in GeoTIFF storage, the codes are 0-based, and the
  1-based
  [`bc_fuel_code_to_base()`](https://for-cast.github.io/landisutils/reference/bc_fuel_code_to_base.md)
  read each class as the one before it: D-1/2 as Conifer, M-1/2 as
  Deciduous, water as Slash, and O-1a/b dropped. An integer-coded raster
  is still decoded by code, but a burned code missing from
  `fuel_code_to_base`, or a burned label missing from
  `fuel_label_to_base`, is now an error rather than a dropped cell. The
  payload’s `fuel_code_to_base` is the code mapping applied, and
  `fuel_code_labels` holds a categorical raster’s code-to-label table.
  `area_fuel` has weight 0 by default, so no fitted parameter changes
  unless a calibration weighted it; observed targets built from an
  unlabelled 0-based raster should be rebuilt from the labelled one.

## landisutils 0.0.167

- `ForCS` gains an optional `SpinupMortalityFraction`, written between
  `DisturbanceMatrixFile` (or `SnagFile`) and `ForCSOutput`, the order
  ForCS’s parser reads them in. ForCS removes that fraction of each
  cohort’s biomass as extra age-related mortality in every spin-up year
  and never after year 0, so it lowers spun-up live biomass while the
  dead-organic-matter spin-up still receives its inputs; the biomass
  spin-up flag must stay on. `NULL`, the default, omits the line, which
  ForCS reads as 0. Values outside `[0, 1)` are rejected.

## landisutils 0.0.166

- [`build_calibration_scenario_template()`](https://for-cast.github.io/landisutils/reference/build_calibration_scenario_template.md)
  gains `community_output_timestep`, which registers the Output Biomass
  Community extension at that timestep and adds the community snapshots
  it emits to the output manifest. `NULL`, the default, leaves the
  extension out, as before: the calibration’s objective is computed from
  the severity maps and the fire logs, and a per-year cohort snapshot
  for every trial of every generation is far more disk than the search
  needs. It is set when post-fire cohort state has to be inspected,
  which mortality derived from the severity maps and the damage table
  cannot show – that figure describes what the damage table specifies,
  not what the extension killed. The manifest names what the extension
  writes, measured on a 3-year run: a `community-input-file-<year>.csv`
  at year 0 and at each multiple of the timestep, and the map-code
  raster that keys them once, at year 0.

- [`build_calibration_spinup_scenario()`](https://for-cast.github.io/landisutils/reference/build_calibration_spinup_scenario.md)
  no longer names `output-community-<community_output_year>.tif` in its
  output manifest. The map-code raster is written once, at year 0,
  whatever year the snapshot is consumed at, so at any other year the
  manifest named a file the run never produces – and every manifest
  entry becomes a tracked file. Unchanged at the default
  `community_output_year = 0`.

## landisutils 0.0.165

- [`parse_dynamic_fire_logs()`](https://for-cast.github.io/landisutils/reference/parse_dynamic_fire_logs.md)
  also reads event logs from a Dynamic Fire build that counts
  `DamagedSites` correctly (Extension-Dynamic-Fire-System issue \#15),
  where `DamagedSites` equals `SitesChecked`. It warned on every event
  of such a log, because it accepted only the published extension’s
  `DamagedSites == SitesChecked + 1`. Either relation is now read,
  provided it holds on every event of the log; a log that mixes them, or
  holds neither, still warns. Sizes and `mean_severity` are unchanged
  for logs from the published extension.

## landisutils 0.0.164

- [`read_biomass_c_snapshots()`](https://for-cast.github.io/landisutils/reference/read_biomass_c_snapshots.md),
  and so
  [`write_biomass_c_snapshots_parquet()`](https://for-cast.github.io/landisutils/reference/write_biomass_c_snapshots_parquet.md),
  apply `cell_mask` inside Arrow as a semi-join, before the rows are
  collected. It was applied after `collect()`, and since the snapshot
  times span most of a `log_BiomassC.csv`, every cell was materialised
  first: about three times the rows of a core-area mask. On 400-year
  runs whose logs reach 27 GB, five replicates read at once exhausted a
  400 GB memory limit.

## landisutils 0.0.163

- [`harvestPrescription()`](https://for-cast.github.io/landisutils/reference/harvestPrescription.md)
  and `BiomassHarvest` write each prescription keyword where the Biomass
  Harvest parser reads it. The parser reads optional keywords once each,
  in a fixed sequence, so a keyword out of place is not skipped but
  stops LANDIS-II at start-up. Four were misplaced: `AllowOverlap` was
  written on a line of its own, but is read only as a trailing word on
  the `SiteSelection PatchCutting` line; `RepeatExactCells` was written
  after `SiteSelection`, but is read only after `MultipleRepeat` and
  `TimesToRepeat`; `PresalvageYears` was written after the
  `ForestTypeTable`, but is read immediately after the ranking method;
  and `TimeSinceLastFire` / `TimeSinceLastWind` were written beside
  `StandRanking`, which failed whenever `MinimumAge` or `MaximumAge` was
  also set, since the parser reads those first. None had been used in a
  run, so no written config that loaded is affected.
  [`harvestPrescription()`](https://for-cast.github.io/landisutils/reference/harvestPrescription.md)
  now refuses `AllowOverlap` without `PatchCutting`, and
  `RepeatExactCells` without `MultipleRepeat` or, when `FALSE`, without
  `PatchCutting`, which the parser would reject.

## landisutils 0.0.162

- [`sim_landis()`](https://for-cast.github.io/landisutils/reference/sim_landis.md)
  parses each finished replicate in a child R process under a wall-clock
  limit, `parse_timeout_sec` (default 600 s), and retries a parse that
  times out or whose process dies, `parse_retries` times (default 2). In
  one generation of 70 candidates x 20 replicates, run on PSOCK workers,
  one worker spun at 100% CPU for 58 hours without returning from the
  parse of a replicate that had finished normally, and another died at
  the same step. Both replicates re-parse in 16 s, so the fault is
  intermittent. The coordinator waits on every worker, so either failure
  stalled the whole search with nothing logged, and neither can be
  handled inside the worker: a spin in native code never reaches an
  interrupt check, and a crash ends the process. An error the parser
  itself raises is not retried, since the same files give the same
  error. The child starts without the user profile, is killed if its
  worker dies, and must load the same landisutils version as the worker.
  Each failed attempt is appended to `parse_failures.log` under the
  scratch root, because worker output goes to `/dev/null` and a hang
  that a retry cures would otherwise leave no trace. The parser’s
  warnings, including the `DamagedSites` check, are carried back from
  the child.
  [`calibrate_dynamic_fire()`](https://for-cast.github.io/landisutils/reference/calibrate_dynamic_fire.md)
  and
  [`run_calibration_validation()`](https://for-cast.github.io/landisutils/reference/run_calibration_validation.md)
  take the limit from `cfg$parse_timeout_sec`;
  `cfg["parse_timeout_sec"] <- list(NULL)` parses in the worker’s own
  process, as before. Like `trial_timeout_sec`, it enters neither
  checkpoint fingerprint. Starting the child and loading the package
  costs about 4 s per replicate, against minutes of simulation.

## landisutils 0.0.161

- [`loss_from_stats()`](https://for-cast.github.io/landisutils/reference/loss_from_stats.md)
  forms the observed annual area burned as
  `lambda_obs * mean(fire_sizes_ha)` rather than
  `sum(fire_sizes_ha) / n_years`. The two agree only when the size
  sample is every fire in the area and years the counts were taken over,
  and a payload may deliberately break that: per-fire sizes are scarce
  where fire counts are not, so a small study area may borrow its size
  sample from a wider region while counting ignitions only within
  itself. The summed form then returns the wider region’s annual area –
  on one such payload, 181.6 ha/yr against a landscape that burns 22.4,
  an 8.1x target that would have dragged the fitted ignition rate up to
  match an area the landscape does not contain. Where the two pools do
  agree the forms are numerically identical, so a payload whose sizes
  and counts come from the same fires is unaffected to the last digit.
  The component no longer reads `primary$n_years`, and its coherence
  warning now fires on an empty `fire_sizes_ha` rather than a missing
  year count. `area_burned` was released at weight 0 in 0.0.160 and no
  calibration is known to have weighted it, so no fitted result changes.

- The roxygen for `area_burned` now says to compute the
  `count`-versus-`area_burned` steepness factor for your own record
  rather than assuming it is large. It is roughly 3.4 on a record
  averaging 27.8 fires per year with a standard deviation of 18.9, but
  only 1.6 on a sparse record averaging 0.87 – a record whose annual
  counts are nearly Poisson has a small standard deviation to divide by,
  so the sparser the record, the less headroom this component has before
  it starts competing with the fire-count target.

## landisutils 0.0.160

- [`loss_from_stats()`](https://for-cast.github.io/landisutils/reference/loss_from_stats.md)
  gains an `area_burned` component, `|log10(area_sim / area_obs)|` on
  annual area burned. Nothing in the loss scored how much area burns:
  `area_fuel` scores how burned area is distributed across base fuel
  types, `count` and `size` score the number of fires and the shape of
  their size distribution, and a parameter set can satisfy all of them
  while burning several times too much or too little. On a
  range-of-variation study that is the quantity the exercise turns on,
  because annual area burned is what drives the seral-stage
  distribution. It is also the one area quantity measured to separate
  candidate fire-size tables: across two landscapes no distributional
  size statistic separated two real candidate tables by as much as one
  standard error, while annual area burned separated them by 3.4. A
  log10 ratio keeps the component scale-free, so one weight means the
  same thing on study areas whose burn rates differ by orders of
  magnitude. Simulated area is summed from each replicate’s events over
  the years `count` scores, so the two components always divide by the
  same denominator, and converted with `observed$pixel_area_ha`; a
  replicate set that burns nothing scores 3.0 rather than the infinite
  value `log10(0)` would give, which DEoptim could not rank. The default
  weight is 0, so an existing calibration is unchanged until its weights
  ask for the component, and
  [`calibrate_dynamic_fire()`](https://for-cast.github.io/landisutils/reference/calibrate_dynamic_fire.md)
  warns when a non-zero weight meets a payload that cannot supply an
  annual rate or is missing `pixel_area_ha`. Note that `area_burned` and
  `count` both move with the number of fires and so compete for the same
  lever: `count` is normalised by the observed year-to-year standard
  deviation, which makes it steeper by roughly
  `lambda_obs / sd(n_fires_obs) * ln(10)`, and above that ratio of
  weights the fitted fire count is pulled off its own target to
  compensate for a fire-size distribution the search cannot change.

## landisutils 0.0.159

- [`parse_dynamic_fire_logs()`](https://for-cast.github.io/landisutils/reference/parse_dynamic_fire_logs.md)
  takes each fire’s size from the event log’s `SitesChecked` instead of
  `DamagedSites`, and rescales `mean_severity` onto the same cells.
  Dynamic Fire logs `DamagedSites` as one more than the cells a fire
  burned, on every event: across 9,106 events it was never below 2, the
  1,118 fires that burned only their ignition cell all logged 2, and on
  372 timesteps with a single fire each the severity map’s burned cells
  matched `SitesChecked` exactly and `DamagedSites` minus one. Every
  simulated fire was therefore scored one cell too large, so a
  calibration could never produce a one-cell fire while the record it
  was fitted to was full of them; the size loss was inflated most at the
  small-fire end, where one cell is a large fraction of a fire.
  `MeanSeverity` is divided by the same inflated count, which put a
  one-cell fire at severity 3 into severity class 1 and moved 130 of 928
  checked fires into the wrong class. `total_sites_burned` falls by one
  cell per fire.
  [`sim_landis()`](https://for-cast.github.io/landisutils/reference/sim_landis.md)
  now converts cells to hectares with the cell area of the scenario it
  runs, read from `scenario.txt`’s `CellLength`. Neither
  [`calibrate_dynamic_fire()`](https://for-cast.github.io/landisutils/reference/calibrate_dynamic_fire.md)
  nor
  [`run_calibration_validation()`](https://for-cast.github.io/landisutils/reference/run_calibration_validation.md)
  passed `pixel_area_ha`, so it defaulted to 1 and every simulated fire
  on a grid other than 100 m was scored in cells against observed
  hectares. A caller-supplied value that disagrees with `CellLength` is
  now an error, and both drivers refuse observed targets built on a
  different cell size.
  [`parse_dynamic_fire_logs()`](https://for-cast.github.io/landisutils/reference/parse_dynamic_fire_logs.md)
  warns if a log breaks `DamagedSites == SitesChecked + 1`, the relation
  the correction was verified on. Direct callers of
  [`parse_dynamic_fire_logs()`](https://for-cast.github.io/landisutils/reference/parse_dynamic_fire_logs.md)
  still get its default `pixel_area_ha = 1`, so pass the cell area on a
  grid other than 100 m. Losses computed before this version are not
  comparable with losses computed after it, and `eval_fp` does not
  include the package version, so a checkpoint from an earlier version
  must not be resumed.

## landisutils 0.0.158

- [`calibration_par_names()`](https://for-cast.github.io/landisutils/reference/calibration_par_names.md)
  gains `NumFiresMultiplier`, which scales each fire ecoregion’s own
  ignition rate by a common factor instead of replacing every rate with
  one value. `NumFires`, added in 0.0.154, is right where the rate is a
  property of the landscape as a whole, but
  [`patch_fire_config()`](https://for-cast.github.io/landisutils/reference/patch_fire_config.md)
  writes that scalar into every ecoregion row, so a landscape whose
  ecoregions carry markedly different rates – 0.57 ignitions per year in
  one and 17 in another is a real case – loses that structure entirely
  by being calibrated. The correction being fitted is the gap between a
  count of observed FIRES and a count of ignitions, and that gap applies
  to every ecoregion alike, so a common factor expresses it where a
  common value does not.
  [`patch_fire_config()`](https://for-cast.github.io/landisutils/reference/patch_fire_config.md)
  and
  [`apply_calibrated_num_fires()`](https://for-cast.github.io/landisutils/reference/apply_calibrated_num_fires.md)
  share the scaling through one internal helper, so a calibration trial
  and the production table it is applied to cannot drift apart. The two
  forms are alternatives, not companions: supplying both is an error,
  raised where a caller first passes them – the bounds in
  [`calibrate_dynamic_fire()`](https://for-cast.github.io/landisutils/reference/calibrate_dynamic_fire.md)’s
  config, a trial’s parameter vector, or a production parameter vector.

- `ForCS`’s `MapOutputInterval` now accepts `0`, which writes no ForCS
  spatial maps – the only way to turn them off, and a value ForCS itself
  accepts. The setter required a positive value, so a configuration that
  asked for no maps could not be written at all:
  [`write()`](https://rdrr.io/r/base/write.html) never ran, and a
  pipeline wiring the ForCS config into a scenario file failed there
  instead. The four `ForCSOutput` log intervals are unchanged, because
  ForCS rejects `0` for those; a log can only be thinned, for instance
  to `9999`.

## landisutils 0.0.157

- Every extension’s log-file default is now a full path rather than a
  bare relative one, so the defaults are usable as written.
  `SummaryLogFile`, `EventLogFile`, `EventLog` and `LogFile` are stored
  through active bindings that apply `.relPath(value, self$path)`, so a
  default of `"wind/summary-log.csv"` was made relative a SECOND time:
  against a scenario directory of `LANDIS-II/ForCS_wind` it became
  `../../wind/summary-log.csv`, two levels above the replicate, and the
  extension wrote its log outside the run. Nothing caught it because no
  caller relied on the defaults – `BiomassHarvest` already built full
  paths in `initialize()`, and callers of the other extensions worked
  around it one call site at a time. Ten extensions and fourteen
  parameters were affected: `BiomassBrowse`, `ClimateBDA`,
  `DynamicFire`, `EDA`, `Hurricane`, `LinearWind`, `OriginalFire`,
  `OriginalWind`, `OutputLandscapeHabitat` and `RootRot`. A caller that
  already passes a full path is unaffected, and the written config is
  unchanged for every such caller.

## landisutils 0.0.156

- [`calibration_par_names()`](https://for-cast.github.io/landisutils/reference/calibration_par_names.md)
  gains `DamageAgeMultiplier`, and
  [`patch_fire_config()`](https://for-cast.github.io/landisutils/reference/patch_fire_config.md)
  scales the `FireDamageTable`’s cohort-age column by it, so the damage
  table can be calibrated. The paired severity-minus-tolerance column is
  deliberately left alone: the user guide (2.16.3) requires an integer
  there, which gives only a few reachable mortality levels and cannot be
  fitted, while the age column is a percentage of longevity (2.16.2) and
  scales smoothly. Scaled values are rounded to whole percentages and
  forced strictly increasing, since a row that does not exceed its
  predecessor can never be reached.

- New
  [`apply_calibrated_damage_age()`](https://for-cast.github.io/landisutils/reference/apply_calibrated_damage_age.md)
  applies a calibrated `DamageAgeMultiplier` to a production fire damage
  table, so a fitted table reaches the simulations it was fitted for; it
  leaves the table alone when the vector does not carry one. It and
  [`patch_fire_config()`](https://for-cast.github.io/landisutils/reference/patch_fire_config.md)
  share the scaling, so the calibration trial and the production config
  cannot drift apart.

- [`landis_overstory_mortality_share()`](https://for-cast.github.io/landisutils/reference/landis_overstory_mortality_share.md)
  no longer scores mortality on cells the extension burned without
  damaging any cohort. The severity map writes 2 for those cells and
  severity + 2 for damaged ones (user guide 3.1), so treating the value
  as severity + 2 throughout gave them a severity of 0 and then asked
  the damage table what a severity of 0 kills – inventing mortality
  against the extension’s own statement that nothing was killed. Such
  cells remain in the denominator, matching an observed reference that
  counts every assessed pixel inside a fire perimeter.

## landisutils 0.0.155

- `DynamicFuels`’s `DisturbanceConversionTable` now takes the three
  columns the Dynamic Fuels user guide (2.8) specifies – fuel type
  index, duration in years, and either a harvest prescription name or a
  `FireSeverityN` / `WindSeverityN` keyword – instead of four. The
  four-column form came from reading the written header’s “Fuel Type” as
  two columns, and survived because the table had only ever been empty:
  the first project to populate it could not write a config at all.

## landisutils 0.0.154

- New loss component `mortality`, with
  [`landis_overstory_mortality_share()`](https://for-cast.github.io/landisutils/reference/landis_overstory_mortality_share.md)
  behind it: the share of a replicate’s burned cells whose dominant
  cohort was killed, from the severity maps, the initial communities,
  the species tolerances and the fire damage table. It exists because
  the `severity` component compares quantities on different scales – an
  observed burn-severity class measures vegetation change, while the
  extension’s severity classes are crown fraction burned, and the two
  disagree wherever fire kills the canopy from the ground without
  crowning.
  [`save_observed_fire_targets()`](https://for-cast.github.io/landisutils/reference/save_observed_fire_targets.md)
  gains `mortality_share` to carry the observed side. Existing
  calibrations are unaffected: without an observed share the component
  contributes 0.

- [`calibration_par_names()`](https://for-cast.github.io/landisutils/reference/calibration_par_names.md)
  gains `NumFires`, and
  [`patch_fire_config()`](https://for-cast.github.io/landisutils/reference/patch_fire_config.md)
  writes it into the fire-size table, so the ignition rate can be
  calibrated. The Dynamic Fire System defines `NumFires` as the mean
  number of IGNITIONS per year, each of which becomes a fire only if the
  initiation probability of the fuel on its cell allows it, so a rate
  taken from a count of observed fires is systematically low as a count
  of ignitions. New
  [`apply_calibrated_num_fires()`](https://for-cast.github.io/landisutils/reference/apply_calibrated_num_fires.md)
  applies a calibrated rate to a production fire-size table, and leaves
  the table alone when the vector does not carry one.

- New
  [`observed_fire_sizes()`](https://for-cast.github.io/landisutils/reference/observed_fire_sizes.md)
  returns one size per ignition point: the point’s own `SIZE_HA`, or the
  `SIZE_HA` of a same-year perimeter polygon that contains it. This is
  the rule
  [`save_observed_fire_targets()`](https://for-cast.github.io/landisutils/reference/save_observed_fire_targets.md)
  already used for the calibration’s size target, now exported so that a
  fire-size distribution fitted from the same record uses the same
  sizes. Fitting to points and polygons bound as separate rows counts
  every mapped fire twice.

## landisutils 0.0.153

- [`run_calibration_validation()`](https://for-cast.github.io/landisutils/reference/run_calibration_validation.md)
  now fails with a message that names the failed replicates when a
  validation replicate’s process dies.
  [`parallel::mclapply()`](https://rdrr.io/r/parallel/mclapply.html)
  reports a replicate that raised an R error as a `try-error`, but one
  whose child process was killed comes back as `NULL` with only a
  warning; the guard tested for the first and not the second, so a dead
  replicate reached
  [`loss_from_stats()`](https://for-cast.github.io/landisutils/reference/loss_from_stats.md)
  and surfaced there as “missing value where TRUE/FALSE needed”, naming
  neither the replicate nor the cause. The error now distinguishes the
  two modes and points at an OOM kill, a segfault or a container fault
  rather than at an R error.
  [`loss_from_stats()`](https://for-cast.github.io/landisutils/reference/loss_from_stats.md)
  also rejects a `reps` list holding a non-list element, so any caller
  that maps replicates in parallel gets the same clear failure.

## landisutils 0.0.152

- [`fps_run_docker()`](https://for-cast.github.io/landisutils/reference/fps_run_docker.md)
  no longer fails on every non-empty `FPS_log.txt`. FPSM writes one
  benign message there, a missing substitution factor, which moves no
  carbon between pools; it is now reported without failing the run.
  Every other message still fails, including one this package does not
  recognise, so a message added by a future FPSM release cannot be waved
  through. The previous behaviour would have failed the first harvesting
  run against parameters whose substitution table does not cover every
  primary product, with an error saying carbon had been lost when none
  had.

## landisutils 0.0.151

- New script `inst/scripts/verify_candidate_loss.R` rescores a
  calibrating project’s stored
  [`run_calibration_validation()`](https://for-cast.github.io/landisutils/reference/run_calibration_validation.md)
  result under a candidate landisutils branch, tag or sha beside the
  installed version, and reports which loss components moved. The
  candidate is installed into a temporary library and each version is
  scored in its own R process, so neither the project library nor any
  checkout changes. Use it to measure what a loss-code change does to a
  calibration before adopting the release.

## landisutils 0.0.150

- [`tar_landis()`](https://for-cast.github.io/landisutils/reference/tar_landis.md)’s
  replicate input hash no longer depends on the collation locale of the
  R process computing it. It sorted dependency paths with
  [`sort()`](https://rdrr.io/r/base/sort.html), which collates with ICU
  in UTF-8 locales and by bytes under C/POSIX, so a worker in a
  different locale from the one that wrote `log/input_hash.json`
  re-simulated a finished replicate. The hash and the skip check now
  live in the exported
  [`landis_input_hash()`](https://for-cast.github.io/landisutils/reference/landis_input_hash.md)
  and
  [`landis_rep_is_current()`](https://for-cast.github.io/landisutils/reference/landis_rep_is_current.md);
  hashes written by earlier versions are still accepted, so upgrading
  does not re-run completed replicates (it does change every
  [`tar_landis()`](https://for-cast.github.io/landisutils/reference/tar_landis.md)
  command once, so `targets` re-dispatches each replicate, which then
  skips). Reproducing an ICU-sorted legacy hash unsets the `LC_ALL`
  environment variable and sets `LC_COLLATE` for the duration of the
  sort, because R collates by bytes while either pins `C`, whatever
  [`Sys.setlocale()`](https://rdrr.io/r/base/locales.html) says.

## landisutils 0.0.149

- [`plot_growth_structures()`](https://for-cast.github.io/landisutils/reference/plot_growth_structures.md)
  gains `regen_flags`, which marks the panels whose composition holds a
  species whose extra regeneration pathway cannot operate in the runs
  being plotted, and names the mechanism in the caption. LANDIS-II arms
  serotiny and resprouting ONLY from a disturbance-caused cohort death:
  `CheckForPostFireRegen()` and `CheckForResprouting()` are reachable
  only where the succession extension sees `disturbanceType != null`,
  and a cohort dying of longevity passes `null`. A calibration landscape
  that registers no disturbance extension therefore runs a serotinous or
  sprouting species with that pathway permanently inert, which is
  invisible in a carbon trajectory – the reader sees a species that
  “should” come back after fire, and no fire – and was being carried in
  the calling project’s prose, which a figure shared on its own does not
  travel with. Matching is on `species_set` and never on `composition`,
  which is a display label that would read `Hw x2` as a species named
  `Hw x2`; without that column the flags are ignored with a warning
  rather than mis-applied. Only the flagged species a figure actually
  shows are named, so the caption cannot send a reader looking for a
  panel that is not there.

## landisutils 0.0.148

- [`loss_from_stats()`](https://for-cast.github.io/landisutils/reference/loss_from_stats.md)
  validates `weights` instead of trusting it, closing the same class of
  silent wrong answer as the `lambda_obs` guard in 0.0.147. Passing
  `weights = NULL` left the internal weight vector at its zero
  initialisation – `w[names(NULL)] <- NULL` is a no-op – so the weighted
  total collapsed to 0 while every component was computed correctly,
  with no error and no warning. An unknown weight name was worse: it
  GREW the weight vector past the component vector, and the multiply
  then recycled across mismatched pairs, applying one component’s weight
  to another. Both now error, as does an unnamed or NA weight. The known
  component names are defined once as an internal constant shared with
  [`calibrate_dynamic_fire()`](https://for-cast.github.io/landisutils/reference/calibrate_dynamic_fire.md)’s
  `cfg$weights` check, so the two cannot drift apart – they did once
  before, when `size_tail` existed for four releases without being
  whitelisted and was silently stripped from every `cfg$weights`.

## landisutils 0.0.147

- [`loss_from_stats()`](https://for-cast.github.io/landisutils/reference/loss_from_stats.md)
  no longer counts the Dynamic Fire summary log’s initial timestep as a
  simulated year. The log reports `Time = 0` – the landscape’s initial
  state, written before any disturbance – which necessarily carries zero
  fires, so `n_fires_by_year` had `sim_years + 1` rows and every
  simulated annual rate was understated by
  `sim_years / (sim_years + 1)`. On a 10-year trial that is 9%, and it
  lands directly on the count component: measured against a downstream
  calibration’s 20 validation replicates, the simulated rate went from
  25.373 to 27.910 against an observed 27.760, and `L_count` fell from
  0.1264 to 0.0079 – a sixteenfold inflation that had made a
  well-matched ignition rate look like a 9% shortfall and pushed the
  search to pin both ignition multipliers at their bounds. **Loss values
  are not comparable across this change, and getting a clean slate needs
  more than deleting the checkpoint.** The evaluation fingerprint
  digests the calibration’s INPUTS – parameters, weights, replicate
  count, seed, simulator, image, observed targets, scenario template –
  but not the loss code and not the package version. This fix therefore
  leaves it byte-identical, so a checkpoint and its memoized trial-trace
  rows stay fingerprint-valid and are ACCEPTED into a post-fix run,
  serving pre-fix losses silently alongside correctly computed ones.
  Removing `checkpoint.rds` does not help, because the memoized losses
  live in the trial-trace and `worker_*.csv` files, which are folded in
  separately and recursively from `out_dir`. Start the next calibration
  with `resume = "never"`, which skips that step entirely.
- [`parse_dynamic_fire_logs()`](https://for-cast.github.io/landisutils/reference/parse_dynamic_fire_logs.md)
  drops that row at the source, so it never reaches any consumer. The
  correction is also applied defensively where the row is read, so
  summaries cached before this release are corrected on read rather than
  silently scoring wrong.
- [`plot_calibration_fire_counts()`](https://for-cast.github.io/landisutils/reference/plot_calibration_fire_counts.md)
  was affected by the same row and is fixed with it. One spurious zero
  per replicate both shifts the plotted mean down and, where annual
  counts are large, collapses the apparent spread – a zero is an extreme
  outlier there. On the same data the plotted standard deviation was 9.5
  against a true 5.2. The distortion scales with how far a zero sits
  from the mean, so it is worst exactly where the fire regime is most
  active.
- [`loss_from_stats()`](https://for-cast.github.io/landisutils/reference/loss_from_stats.md)
  validates `observed$primary$lambda_obs` instead of trusting it. When
  it was absent, `L_count` evaluated to `numeric(0)` and
  `c(count = numeric(0), size = ...)` silently DROPPED the element, so
  `components` came back one short, its names shifted by one, and the
  weighted total was computed from mismatched pairs – a wrong answer
  behind nothing louder than a recycling warning.
- [`apply_calibrated_ignprob()`](https://for-cast.github.io/landisutils/reference/apply_calibrated_ignprob.md)
  documents that multipliers above `1 / default` are inert. The product
  is clamped to LANDIS-II’s required `[0, 1]`, and the defaults are 1.0
  for every base but `Deciduous` (0.5), so a pinned multiplier is
  saturation rather than an estimate wanting a wider bound – widening it
  is a no-op.

## landisutils 0.0.146

- A family of diagnostic plots for a Dynamic Fire calibration, built on
  the objects the package already produces:
  [`plot_calibration_convergence()`](https://for-cast.github.io/landisutils/reference/plot_calibration_convergence.md),
  [`plot_calibration_loss()`](https://for-cast.github.io/landisutils/reference/plot_calibration_loss.md),
  [`plot_calibration_fire_sizes()`](https://for-cast.github.io/landisutils/reference/plot_calibration_fire_sizes.md),
  [`plot_calibration_fire_counts()`](https://for-cast.github.io/landisutils/reference/plot_calibration_fire_counts.md),
  [`plot_calibration_area_by_fuel()`](https://for-cast.github.io/landisutils/reference/plot_calibration_area_by_fuel.md),
  [`plot_calibration_severity()`](https://for-cast.github.io/landisutils/reference/plot_calibration_severity.md)
  and
  [`plot_calibration_severity_by_size()`](https://for-cast.github.io/landisutils/reference/plot_calibration_severity_by_size.md).
  Each returns a ggplot object rather than writing a file, and the
  titles are descriptive rather than conclusory – what a given gap means
  is a property of the landscape being calibrated, not of this package,
  so the interpretation stays with the caller. ggplot2 remains in
  Suggests; the plots check for it and fail with a clear message when it
  is absent.
- [`calibration_events()`](https://for-cast.github.io/landisutils/reference/calibration_events.md)
  pools the per-replicate fire-event logs into one data frame and adds
  each event’s burned area in hectares. It also documents that the event
  log’s `MeanSeverity` and `DamagedSites` are not on the same
  denominator, which is why the former can fall below 1.
- [`calibration_plot_palette()`](https://for-cast.github.io/landisutils/reference/calibration_plot_palette.md)
  exposes the colour roles the plots use, with checked per-role
  overrides (an unknown role is an error rather than a silent no-op).
  The defaults are separated for colour vision against each other and
  against the plot surface.
- [`plot_calibration_severity()`](https://for-cast.github.io/landisutils/reference/plot_calibration_severity.md)
  gains `weight_by`, because the choice is not cosmetic. The objective’s
  severity term counts fire EVENTS – one vote per fire, whatever its
  size – while an observed severity reference is almost always a share
  of burned AREA. Where severity rises with fire size, the two summaries
  of the same simulation can disagree about the DIRECTION of the error
  and not merely its size, so `weight_by = "area"` is the like-for-like
  comparison against an area-weighted reference; `"events"` is the
  default because it reproduces what was actually scored. Neither
  recovers within-fire variation, since both summarise a fire by its
  mean.
- [`plot_calibration_severity_by_size()`](https://for-cast.github.io/landisutils/reference/plot_calibration_severity_by_size.md)
  plots each simulated fire’s size against its severity and returns the
  per-size-class share of fires, share of area and mean severity as a
  `size_summary` attribute – the evidence for whether `weight_by`
  matters on a given landscape.

## landisutils 0.0.145

- [`plot_growth_candidate()`](https://for-cast.github.io/landisutils/reference/plot_growth_candidate.md)
  labels only the aesthetics a layer actually maps. `size`, `shape` and
  `linetype` were labelled unconditionally while all three are mapped
  conditionally – `size` on a binned series carrying `n`, `shape` on
  leading species outside density mode, `linetype` on reference curves
  being present – so ggplot2 reported “Ignoring unknown labels” on the
  builds that omit one. The mapped set is read off the layers rather
  than restated, so it cannot drift from the conditions that add them.

## landisutils 0.0.144

- [`plot_growth_candidate()`](https://for-cast.github.io/landisutils/reference/plot_growth_candidate.md)
  omits the binned points’ white outline in density mode rather than
  passing `colour = NULL`. A NULL fixed aesthetic still reaches the
  layer, so ggplot2 reported “Ignoring empty aesthetic: `colour`” on
  every density-mode build; the series is mapped on colour there and
  wants no fixed outline at all.

## landisutils 0.0.143

- [`growth_structure_cell_curves()`](https://for-cast.github.io/landisutils/reference/growth_structure_cell_curves.md)
  orders the `composition` label by the OLDEST cohort rather than
  alphabetically, so `Hw+Ba` and `Ba+Hw` are different mixtures instead
  of the same one. They are not interchangeable: measured on the
  Gitanyow landscape, the `Ba+Hw` pool carried 14,555 communities
  against 1,256 for `Hw+Ba`, so the single alphabetical panel was an
  average over two populations differing more than tenfold in extent.
  Ties break alphabetically, so equal starting ages give a deterministic
  order.
- A new `oldest_species` column records which species the cell’s oldest
  cohort belongs to, carried through
  [`growth_structure_summary()`](https://for-cast.github.io/landisutils/reference/growth_structure_summary.md)
  and
  [`growth_structure_cohort_table()`](https://for-cast.github.io/landisutils/reference/growth_structure_cohort_table.md).
- [`plot_growth_structures()`](https://for-cast.github.io/landisutils/reference/plot_growth_structures.md)
  selects a species’ panels on `oldest_species` instead of on mere
  presence, so a structure appears in exactly ONE species’ figure and
  the focal species always leads its own labels. Selecting on presence
  drew every mixture in both species’ figures as the same panel, which
  read as a duplicate. A summary built before `oldest_species` existed
  still plots, with the previous behaviour.

## landisutils 0.0.142

- new FPSM output helpers
  [`read_fps_raw_out()`](https://for-cast.github.io/landisutils/reference/read_fps_raw_out.md),
  [`fps_pools()`](https://for-cast.github.io/landisutils/reference/fps_pools.md),
  [`fps_stocks_by_pool()`](https://for-cast.github.io/landisutils/reference/fps_stocks_by_pool.md),
  [`write_fps_raw_out_parquet()`](https://for-cast.github.io/landisutils/reference/write_fps_raw_out_parquet.md)
  and
  [`open_fps_raw_out_dataset()`](https://for-cast.github.io/landisutils/reference/open_fps_raw_out_dataset.md),
  the counterparts to the ForCS `log_Summary` helpers and following the
  same read / atomic-publish / union-dataset shape.
- [`fps_pools()`](https://for-cast.github.io/landisutils/reference/fps_pools.md)
  drops the terminal simulation year by default. FPSM writes its annual
  end-of-year stock reports as types 4 and 5 up to the second-to-last
  year, then a different and partial residual set for the final year
  (types 1 and 2, decaying pools only), so carrying the final year into
  a stock series draws a collapse that did not happen. The cut is
  derived from the data – the last year carrying a type 4 or 5 report –
  not hard-coded.
- `rlang` is declared in `Suggests`.
  `tests/testthat/test-growth_structures.R` calls
  [`rlang::as_label()`](https://rlang.r-lib.org/reference/as_label.html),
  which `R CMD check` reports as an unstated dependency; the check
  workflow runs with `error_on = "warning"`, so this had been failing CI
  since 0.0.140 (9789252a, 2026-09-02). Unrelated to the FPSM work,
  fixed here because it blocks the same build.
- all FPSM amounts are reported as tonnes of carbon. FPSM sums
  `gC/m^2 * cell_length^2 * 1e-6` over cells with no division by area,
  so its output is an absolute landscape total despite the user guide
  labelling the columns `tC/ha`; the two coincide only for a 100 m cell.
  It reports carbon, never CO2e.

## landisutils 0.0.141

- new
  [`fps_run_docker()`](https://for-cast.github.io/landisutils/reference/fps_run_docker.md)
  and
  [`fps_output_files()`](https://for-cast.github.io/landisutils/reference/fps_output_files.md),
  for running the Forest Product Sector Module (FPSM) over a directory
  holding an FPSM configuration and the two ForCS flux logs it names.
  FPSM is not a running LANDIS-II extension – its `PlugIn.Run()` is an
  empty stub and the work happens in a console entry point – so it gets
  plain functions rather than a `LandisExtension` subclass, and the
  runner omits the version assertion, startup jitter, output streaming
  and post-completion watchdog that
  [`landis_run_docker()`](https://for-cast.github.io/landisutils/reference/landis_run_docker.md)
  needs. It keeps the image-digest capture, because that is what
  identifies the bytes that ran.
- [`fps_run_docker()`](https://for-cast.github.io/landisutils/reference/fps_run_docker.md)
  performs three pre-flight checks, each guarding a failure that is
  otherwise silent or obscure: the configured input filenames must exist
  case-exactly (the shipped FPSM examples name `log_fluxDOM.csv` beside
  `log_FluxDOM.csv`, which is harmless on Windows and fatal elsewhere);
  each flux log’s header must still match the column positions FPSM
  indexes, since it validates no headers and would read a reordered
  column as the wrong quantity; and a non-empty `FPS_log.txt` fails the
  run by default, because that file collects unallocated carbon among
  other non-fatal problems.

## landisutils 0.0.140

- [`growth_structure_summary()`](https://for-cast.github.io/landisutils/reference/growth_structure_summary.md)
  gains `start_age_breaks`, summarising WITHIN starting-age classes
  instead of pooling over them. A composition’s cells differ in two ways
  at once, the parameter combination and the ages the
  initial-communities map gave their cohorts, and the second dominates:
  measured on a 14,375-cell structure sweep, starting age explains 92 to
  99 percent of the within-composition variance against 0.2 to 3.3
  percent for the swept parameters. A band taken over the pool is
  therefore roughly ten times the parameter effect it is read as
  showing, and is mostly stand age wearing the parameters’ name. `NULL`
  (the default) pools as before.
- [`growth_structure_cell_curves()`](https://for-cast.github.io/landisutils/reference/growth_structure_cell_curves.md)
  carries `start_age`, the oldest cohort the cell begins with, which is
  what `start_age_breaks` bins. Existing callers are unaffected: it is
  an added column, and every downstream summarise names its grouping
  explicitly.
- [`plot_growth_structures()`](https://for-cast.github.io/landisutils/reference/plot_growth_structures.md)
  colours by `start_class` when the summary carries one, on a viridis
  ramp that DARKENS with starting age. Within a panel the previous
  `kind` colouring was constant, since a panel is one composition, so it
  only restated the facet strip. The ramp is truncated at 0.75 because
  viridis ends in a yellow that sits at 1.23:1 against a light page;
  multi-hue is a deliberate departure from one-hue-sequential, since
  eight steps of a single hue are not separable at panel size, and
  lightness stays monotone so the ordering survives in greyscale and
  under colour-vision deficiency. Ribbons are suppressed when
  stratified, as they already were for two variants.

## landisutils 0.0.139

- [`plot_growth_structures()`](https://for-cast.github.io/landisutils/reference/plot_growth_structures.md)
  gains `max_panels`, keeping only the compositions with the most cells
  behind them. A facet per composition is right when cells hold at most
  a couple of cohorts and a species appears in a handful of them; where
  cells carry ten to thirty age classes a species appears in over a
  hundred, and the panel renders as unreadable slivers with truncated
  facet strips and overlapping axis labels. `NULL` (the default) keeps
  all, so existing callers are unchanged. What was dropped is stated in
  the subtitle rather than left implied.

## landisutils 0.0.138

- [`tar_landis()`](https://for-cast.github.io/landisutils/reference/tar_landis.md)
  stages the RIGHT branch’s input files. When a pattern maps over
  `scenario_dir` but not over the dependency target, every branch
  receives all branches’ files, and the basename deduplication then has
  to choose; files under the branch’s own `scenario_dir` were ordered
  first so they would win. That prioritisation compared a `path_abs()`
  spelling against a `path_real()` one, so in any project reaching its
  LANDIS-II tree through a symlink the prefix test never matched, the
  ordering became a no-op, and EVERY branch staged the first-listed
  branch’s inputs. A two-batch run produced byte-identical outputs from
  two different landscapes while each branch’s own correct inputs sat
  unused on disk; the failure needs at least two branches to appear, so
  single-branch runs cannot surface it. Both sides are now resolved with
  `path_real()`.
- [`landis_dep_files()`](https://for-cast.github.io/landisutils/reference/landis_dep_files.md)
  is the resolution, pulled out of the
  [`bquote()`](https://rdrr.io/r/base/bquote.html) target command so it
  can be tested. The bug survived precisely because it was inline there,
  where no test could reach it. Exported (`@keywords internal`) because
  generated target code cannot reach an unexported name without `:::`;
  not part of the user-facing API.

## landisutils 0.0.137

- [`validate_landis_scenario()`](https://for-cast.github.io/landisutils/reference/validate_landis_scenario.md)
  scopes the initial-communities map-code check to cells the ecoregion
  map calls ACTIVE. A map code is only reachable where the cell is
  active, since LANDIS-II never resolves a community for an inactive
  one, so testing the whole raster read deliberate non-vegetated
  land-cover codes as missing communities and rejected input that runs.
  `landisbc` writes distinct herb, shrub, bryoid, exposed-land and water
  codes into inactive cells and none of them has CSV rows, because none
  of them is a community: measured on an 890,400-cell landscape, 140,597
  cells carry four such codes and not one is ecoregion-active, while
  both scenarios staged from that map run to completion. Without a
  readable ecoregions map it falls back to the whole raster, which can
  over-report but never under-report.
- This fix was written against 0.0.132 and stranded on an unpushed
  commit while the package moved on to 0.0.136, so it was absent from
  every released version. Restored here unchanged apart from a comment.

## landisutils 0.0.136

- [`write_growth_review_bundle()`](https://for-cast.github.io/landisutils/reference/write_growth_review_bundle.md)
  documents `density_min_plots`, `density_bins` and
  `density_points_max`. They were added with the hex density and left
  undocumented, which is an R CMD check WARNING; CI runs with
  `error_on = "warning"` and had been failing on it since 2026-08-25.
- Declares `count` as a global. It is computed by `stat_binhex()` and
  reached through `after_stat()`, so it never exists as a binding R CMD
  check can see.

## landisutils 0.0.135

- [`growth_structure_cell_curves()`](https://for-cast.github.io/landisutils/reference/growth_structure_cell_curves.md)
  COUNTS a repeated species in `composition` rather than repeating its
  name: `Hw` for one cohort, `Hw x3` for three. The repeated form was
  written for a design holding at most two cohorts; a structure design
  is capped on SPECIES, so a landscape whose cells carry a dozen age
  classes produced 255-character labels, unusable as a facet strip and
  near-unique per cell. The counted form has the same equivalence
  classes, so nothing regroups.
- A `species_set` column carries the species actually present, and
  [`plot_growth_structures()`](https://for-cast.github.io/landisutils/reference/plot_growth_structures.md)
  matches and counts species on it instead of parsing `composition`. The
  label carries counts now, so a bare species code no longer matches it;
  a summary without the column still falls back to `composition`.
- [`growth_structure_summary()`](https://for-cast.github.io/landisutils/reference/growth_structure_summary.md)
  and
  [`growth_structure_cohort_table()`](https://for-cast.github.io/landisutils/reference/growth_structure_cohort_table.md)
  carry `species_set` through. It is a function of `composition`, so no
  grouping changes.

## landisutils 0.0.134

- [`growth_structure_cell_curves()`](https://for-cast.github.io/landisutils/reference/growth_structure_cell_curves.md)
  gains `biomass`, because what `aboveground_c_mg_ha` MEANS differs by
  extension and cannot be detected from the data. A per-cell output log
  reports a whole-cell total that the per-cohort join then repeats, so
  it is de-duplicated (`"cell"`, the default, unchanged). A per-cohort
  community output reports each cohort’s own biomass, which has to be
  SUMMED (`"cohort"`). Getting it wrong is quiet rather than loud:
  de-duplicating per-cohort values keeps one row per DISTINCT VALUE, so
  a cell of 16 cohorts carrying 4 distinct biomasses reduces to 4 rows
  that are neither a total nor a trajectory.
- [`plot_growth_structures()`](https://for-cast.github.io/landisutils/reference/plot_growth_structures.md)
  no longer labels its categories in terms of two. A structure design is
  capped on SPECIES, not cohorts, so a one-species cell can carry a
  dozen age classes; the labels are now `single cohort`,
  `one species, multiple cohorts` and `multiple species`. The previous
  wording was correct only for a design that also happened to hold at
  most two cohorts.

## landisutils 0.0.133

- [`growth_structure_cell_curves()`](https://for-cast.github.io/landisutils/reference/growth_structure_cell_curves.md),
  [`growth_structure_summary()`](https://for-cast.github.io/landisutils/reference/growth_structure_summary.md),
  [`growth_structure_cohort_table()`](https://for-cast.github.io/landisutils/reference/growth_structure_cohort_table.md),
  [`plot_growth_structures()`](https://for-cast.github.io/landisutils/reference/plot_growth_structures.md)
  and
  [`read_landscape_cohort_structures()`](https://for-cast.github.io/landisutils/reference/read_landscape_cohort_structures.md)
  read a structure factorial back.
  [`growth_structure_design()`](https://for-cast.github.io/landisutils/reference/growth_structure_design.md)
  and
  [`growth_calibration_partition()`](https://for-cast.github.io/landisutils/reference/growth_calibration_partition.md)
  already BUILT the batched design here while every consumer reduced it
  downstream, which is what let the `map_code` renumbering be a trap
  rather than an invariant: the partitioner numbers `map_code` from 1
  WITHIN each batch, so grouping on it alone merges one cell per batch
  into a single fictional stand carrying more cohorts than any structure
  holds.
  [`growth_structure_cell_curves()`](https://for-cast.github.io/landisutils/reference/growth_structure_cell_curves.md)
  keys on `(batch, map_code)` and asserts `batch` is present, so the
  mistake is now an error in the package that creates the condition
  rather than a guard each caller has to rediscover. A single-batch run
  cannot surface it.
- A structure run’s curves carry one row per (cell, timestep, COHORT)
  because the design they join against is per cohort, while the biomass
  column is a whole-cell total, so a multi-cohort cell arrives with its
  trajectory repeated.
  [`growth_structure_cell_curves()`](https://for-cast.github.io/landisutils/reference/growth_structure_cell_curves.md)
  reduces that to one row per (cell, timestep) and attaches the cell’s
  composition as a sorted `+`-separated label, keeping a repeated
  species – two cohorts of one species is an age structure, not a
  monoculture, and collapsing to unique species would label it
  identically to a single-cohort cell.
- [`growth_fitting_windows()`](https://for-cast.github.io/landisutils/reference/growth_fitting_windows.md)
  gains `caps` and `cap_label`, an optional per-species upper bound on
  `mature_to` – e.g. the age at which an in-use reference curve
  plateaus, beyond which it carries no shape left to fit. The three
  sources now apply in increasing order of authority (derived, then
  `caps`, then `scoring`), because a hand-set bound is a constraint
  rather than a preference and must win over a cap as well as over the
  derived window. `window_source` reports which one the returned window
  came from. Previously a caller wanting a cap had to wrap this function
  and re-implement the entire `scoring` override, which is how one
  downstream copy came to carry a duplicate of it.
- [`plot_growth_structures()`](https://for-cast.github.io/landisutils/reference/plot_growth_structures.md)
  labels `linetype` only where a linetype is actually mapped. Labelling
  an aesthetic no layer uses makes ggplot2 report “Ignoring unknown
  labels” on every build.

## landisutils 0.0.132

- [`plot_growth_candidate()`](https://for-cast.github.io/landisutils/reference/plot_growth_candidate.md)
  gives a legend key only to series it actually draws. The colour scale
  carries `breaks` and `limits` so the fill and colour legends merge
  into one, and the cost of that is that a label left in the palette
  with no layer behind it renders as a key with no glyph. Both such
  labels can now be absent – `density = TRUE` replaces the per-plot
  points with a hex density carrying its own scale, and `binned = NULL`
  drops the binned series – so a bundle drawn both ways showed two
  legend entries for things not on the panel.
- `.growth_series_key()` builds the per-key styling FROM THE KEYS
  PRESENT rather than from a fixed order. With a shorter key set the
  fixed-length vectors failed inside the legend drawing with
  “replacement has 5 rows, data has 4”, which names neither layer nor
  scale.
- [`simplifyCohorts()`](https://for-cast.github.io/landisutils/reference/simplifyCohorts.md)
  CONSERVES biomass when it merges pixel groups. Each merged community
  now takes, per species, the mean of the stand totals of the pixel
  groups it pools, and divides that among the retained age classes in
  proportion to age. Previously every age class received its own scaled
  copy of the mean COHORT biomass, so a community’s biomass grew with
  the number of age classes pooled into it instead of being conserved;
  the signature was exact, with `sum(CohortBiomass)` equal to
  `max(CohortBiomass) * sum(age / max(age))` in 100% of species-in-cell
  cases. Measured on one landscape whose `cohortData` carries a median
  stand biomass of 119 t/ha against 116 t/ha observed, the initial
  communities built from it carried a median 440 t/ha and exceeded the
  succession extension’s own `maxB` by four to thirteen times; after the
  fix the same landscape gives 148 t/ha. Shares are computed over the
  DISTINCT retained age classes because
  [`prepInitialCommunities()`](https://for-cast.github.io/landisutils/reference/prepInitialCommunities.md)
  deduplicates its rows. Conservation is per merged community and the
  mean over pooled pixel groups is unweighted, so landscape biomass is
  conserved only up to that weighting.

## landisutils 0.0.131

- [`write_growth_review_bundle()`](https://for-cast.github.io/landisutils/reference/write_growth_review_bundle.md)
  writes a README describing what it ACTUALLY DREW. The panels vary with
  the arguments – points or a hex density, a binned series or none – and
  a fixed description drifts from them silently. It had been describing
  diamonds a caller could switch off by passing
  `reference_curves = NULL`, and a fitting-window rule of “0.45 x
  longevity” that stopped being how the cap is computed in 0.0.124,
  where it became the species’ own onset of age-related mortality.
- Where the binned series is not drawn, the README says so and points at
  `review-summary.csv` for the residual, rather than omitting it: the
  series is still what the score is computed against whether or not it
  is on the panel.

## landisutils 0.0.130

- `plot_growth_candidate(density = TRUE)` renders. 0.0.128 introduced
  the density and could not draw a bundle at all; 0.0.129 misdiagnosed
  the cause and moved the hexes to `alpha`, which did not fix it. The
  contended aesthetic is FILL: `stat_binhex()` maps
  `fill = after_stat(count)` through its DEFAULT aes, which passing a
  fixed `fill` argument does not unset, while the binned-median series
  maps `fill` to a discrete label so that its key merges with the colour
  legend. With both present ggplot2 applies the discrete scale to
  continuous counts and reports “continuous value supplied to a discrete
  scale”, naming neither layer. In density mode the binned series now
  takes a fixed fill and maps `colour` instead, which keeps its key and
  leaves `fill` to the hexes.
- The regression test BUILDS the plot rather than only constructing it.
  Both earlier releases passed their tests: a scale collision surfaces
  at render time, so a test that stops at the ggplot object cannot see
  it.

## landisutils 0.0.129

- Attempted fix for the 0.0.128 render failure by mapping the hex
  density on `alpha`. It did not work; see 0.0.130 for the actual cause.
  Superseded.

## landisutils 0.0.128

- [`plot_growth_candidate()`](https://for-cast.github.io/landisutils/reference/plot_growth_candidate.md)
  gains `density`, drawing the ground-plot cloud as a WEIGHTED hexagonal
  density with the best-matched plots kept over it.
  [`write_growth_review_bundle()`](https://for-cast.github.io/landisutils/reference/write_growth_review_bundle.md)
  turns it on per species at `density_min_plots` (500 by default), since
  a bundle routinely spans two orders of magnitude in plot count and the
  panels stop being readable well before the data run out: one
  landscape’s lodgepole pine carries 1,639 plots and the cloud is solid
  ink with a shape key per leading species. The density carries every
  plot AT ITS WEIGHT, via the `plot_weight` column, so nothing leaves
  the figure and the shading reads as evidence rather than as sampling
  effort; without that column it falls back to counts. NOTE this release
  could not render; fixed in 0.0.130.
- `density_points_max` replaces `density_point_weight` in
  [`plot_growth_calibration()`](https://for-cast.github.io/landisutils/reference/plot_growth_calibration.md),
  and is the rule in
  [`plot_growth_candidate()`](https://for-cast.github.io/landisutils/reference/plot_growth_candidate.md)
  too. A fraction of the maximum weight does not control how many points
  get drawn, because the weight distribution differs by species: at 60%
  of maximum – the old default – one species keeps 989 of its plots and
  another keeps 65, and the first buries the density it was meant to
  annotate. A count draws the same number whatever the shape of the
  distribution. This is a breaking rename for callers that set the old
  argument.
- The review bundle’s README names Biomass Succession rather than ForCS.
  It was a copied label; nothing in the bundle was ever ForCS-specific.

## landisutils 0.0.127

- [`read_landis_raster()`](https://for-cast.github.io/landisutils/reference/read_landis_raster.md)
  asks terra how it reads an ungeoreferenced file instead of assuming,
  which fixes LANDIS-II output rasters being returned VERTICALLY
  MIRRORED under terra 1.9-46 and later. LANDIS-II writes no
  geotransform, GDAL then reports the identity transform with a pixel
  height of `+1`, and every terra up to 1.9-34 honoured that by placing
  the first file row at the bottom – so this package flipped the rows
  back. terra 1.9-46 (2026-08-22) stopped doing so and returns those
  rows in file order, and the unconditional flip then introduced the
  very inversion it existed to remove. Nothing in the package had
  changed; the correction had simply become a corruption.
- The new behaviour is detected rather than gated on a version. Which
  terra release changed is not something this package can know, and a
  boundary guessed wrong fails identically but is harder to find. A
  15-row LANDIS-II community map whose codes run 3 to 17 down the file
  ships in `inst/testdata/` and is read once per session; the direction
  the values come back in is the answer. An explicit south-up
  geotransform is unaffected and still flips, which terra 1.9-46 did not
  change.
- The row-order test no longer asserts which direction terra reads in.
  That is terra’s business, not this package’s, and asserting it meant a
  terra release failed the suite of a package whose own behaviour was
  unchanged. The test now asserts the invariant that matters: what comes
  back is the order LANDIS-II wrote.

## landisutils 0.0.126

- [`plot_growth_calibration()`](https://for-cast.github.io/landisutils/reference/plot_growth_calibration.md)
  gains `density`, drawing the ground-plot cloud as a WEIGHTED hexagonal
  density with individual points kept only for the best-matched plots,
  instead of one point per plot. Off by default, so nothing changes for
  existing callers. It exists because the panels stop being readable
  well before the data run out: one landscape’s lodgepole pine carries
  3,106 plots and 57 BEC subzone legend keys, and the legend alone took
  a third of the figure while the cloud was solid ink. The density
  carries every plot, weighted, so nothing is dropped from view – what
  changes is that a thousand plots stop competing for the same ink and
  for a legend key each. Worth it only where the cloud is dense: a
  species with a hundred plots gets a sparse, blocky grid that says less
  than the points did, which is why the switch is the caller’s and not
  automatic.
- `density_bins` and `density_point_weight` control the grid resolution
  and which plots are still drawn individually (default: those at 60% of
  the species’ maximum weight or better). The per-plot colour and shape
  legends are dropped in density mode along with the points that fed
  them, and the manual shape scale with them, since a manual scale with
  no layer behind it warns about levels it cannot find.
- Requires ‘hexbin’, declared in Suggests and checked at call time.

## landisutils 0.0.125

- [`growth_bin_observations()`](https://for-cast.github.io/landisutils/reference/growth_bin_observations.md)
  DROPS a bin whose observations all carry zero weight, instead of
  emitting it with an `NA` value. The weighted quantile of an empty
  effective sample is `NA`, and such a bin is not a thin bin but an
  absent one – every observation in it was excluded by the weighting.
  Carrying it overstated `n_bins`, and because
  [`growth_reference_curves()`](https://for-cast.github.io/landisutils/reference/growth_reference_curves.md)
  takes the ground-plot LEVEL as a
  [`max()`](https://rdrr.io/r/base/Extremes.html) over the binned values
  inside the window, one valueless bin made the level `NA` and dropped
  every plot-scored series for that species. Latent until a window
  widened far enough to admit one: a species scored on plots alone then
  returned `n_series = 0` and an all-`NA` row, with nothing to say why.
- [`growth_reference_curves()`](https://for-cast.github.io/landisutils/reference/growth_reference_curves.md)
  computes that [`max()`](https://rdrr.io/r/base/Extremes.html) with
  `na.rm = TRUE` and returns `NA_real_` rather than `-Inf` when nothing
  survives, so a caller supplying its own binned series cannot
  reintroduce the same failure.

## landisutils 0.0.124

- [`growth_auto_window()`](https://for-cast.github.io/landisutils/reference/growth_auto_window.md)
  and
  [`growth_fitting_windows()`](https://for-cast.github.io/landisutils/reference/growth_fitting_windows.md)
  accept `mort_shp` and close each species’ window at that species’ own
  onset of age-related mortality, instead of at one fraction of
  longevity shared by every species. Biomass Succession defines
  `MortalityCurve` as a POSITION in the lifespan (v7 User Guide 2.12.4),
  so where a species leaves its plateau varies nearly twofold across the
  documented range – measured on one calibration, the departure from 95%
  of peak biomass ran 0.43-0.48 x longevity at `MortalityCurve` 10,
  0.63-0.70 at 15 and 0.82-0.84 at 25. A single fraction cannot separate
  a species that breaks up early from one that holds its stand almost to
  the end, which is the distinction the parameter exists to make. The
  `senescence_frac = 0.45` fallback remains for callers that do not
  supply `mort_shp`, but its default was calibrated against a
  parameterisation giving every species a `MortalityCurve` near 23 and
  does not generalise: on a set carrying 10s the earliest 95%-of-peak
  departure falls to 0.433, below the cap itself.
- [`growth_mortality_onset_frac()`](https://for-cast.github.io/landisutils/reference/growth_mortality_onset_frac.md)
  is new and exported: it inverts the User Guide’s definition of
  `MortalityCurve` to the fraction of lifespan at which age-related
  mortality begins. Callers were open-coding the same arithmetic.
- [`growth_auto_window()`](https://for-cast.github.io/landisutils/reference/growth_auto_window.md)
  no longer loses a year to floating-point representation error.
  `0.10 + (10 - 5) / 20 * 0.75` is 0.28749999999999998, so an onset
  landing mathematically on a whole year came out a hair below it and
  the inward rounding took the year before – a cap of 114 where 115 was
  meant.
