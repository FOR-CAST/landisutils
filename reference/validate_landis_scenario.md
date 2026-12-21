# Validate a generated LANDIS-II scenario directory before running it

Checks a fully assembled scenario directory for the input defects that
LANDIS-II either reports unhelpfully or does not report at all. It is a
pure-R guard: no Docker, no simulation. Run it once per scenario, not
once per replicate – replicates copy an already-validated directory.

## Usage

``` r
validate_landis_scenario(
  path,
  scenario_file = "scenario.txt",
  error = TRUE,
  max_ic_csv_mb = 200
)
```

## Arguments

- path:

  Character. Path to the assembled scenario directory.

- scenario_file:

  Character. Name of the master scenario file within `path`. Defaults to
  `"scenario.txt"`.

- error:

  Logical. When `TRUE` (default), stop with every problem found. When
  `FALSE`, return them instead – use this to survey scenarios without
  failing, e.g. when introducing a new check.

- max_ic_csv_mb:

  Numeric. Size above which an initial-communities CSV is reported. The
  LANDIS-II parser builds one `ExpandoObject` per row and costs a large
  multiple of the file size, so a per-pixel (undeduplicated) snapshot
  aborts with `System.OutOfMemoryException` before the simulation
  starts.

## Value

Invisibly, a character vector of problems – empty when the scenario is
clean. With `error = TRUE` a non-empty result is raised instead.

## Details

Checks performed:

- **Existence and non-emptiness** of every input file referenced by
  `scenario.txt` and by each extension configuration it names. Files
  LANDIS-II will *write* are excluded, via `output_manifest.txt` and an
  internal list of output-naming directives.

- **Pixel type** of every map: LANDIS-II opens rasters through
  `Landis.RasterIO.Gdal.GdalInputRaster.NewInputBand`, which accepts
  only GDAL `Byte`, `Int16`, `Int32`, `Float32` and `Float64`. See
  [`landis_datatype()`](https://for-cast.github.io/landisutils/reference/landis_datatype.md).

- **Dimensions**: every map must match the ecoregions map.

- **Orientation**: a map stored in the wrong row order relative to the
  ecoregions map is detected by comparing per-cell mask agreement
  against the agreement its vertically flipped self would achieve. See
  below.

- **Ecoregions file**, as LANDIS-II reads it: four columns per row, an
  unquoted `Active` value of yes, y, no, n or - (in any case), unquoted
  map codes that are whole numbers from 0 to 65535, no map code or name
  used twice, no blank name, no quote without an end quote, and a row
  for every value on the ecoregions map, inactive cells included.

- **Initial-communities integrity**: every map code present in the
  raster resolves to rows in the initial-communities CSV, allowing the
  one deliberately row-less empty-community code that
  [`dedup_community_snapshot()`](https://for-cast.github.io/landisutils/reference/dedup_community_snapshot.md)
  creates; and the CSV is small enough that the LANDIS-II parser will
  not exhaust the container's memory reading it.

- **Output map names**: LANDIS-II creates output maps only with the file
  extensions `.bin`, `.bmp`, `.gis`, `.img`, `.ingr`, `.tif` and `.vrt`,
  in lower case, so a map template ending in `.tiff` or `.TIF` would
  stop the run at its first output step.

- **Succession tables**: for Biomass, NECN and DGS Succession, the
  species, ecoregion, fire-reduction and harvest-reduction tables
  against the core species and ecoregions files and the scenario's fire
  and harvest extensions. For NECN and DGS, also the columns and values
  of the species file (and NECN's drought-mortality file), and the soil
  (and NECN's climate) map values on active cells. For DGS, also that
  the scenario includes Output Biomass Reclass, and that the SHAW/GIPL
  config names its five input files and they exist. Some findings are
  warnings rather than problems, as LANDIS-II runs on: a Biomass
  Succession or DGS harvest prescription with no reduction row, and a
  NECN or DGS file column that the extension does not read.

- **Harvest**: for Biomass Harvest, the species in its tables against
  the core species file; a `FireHazard` ranking without Dynamic Fuels;
  implementation years against `Duration`, and repeated implementations;
  stands that span two management areas; and percentage thinning that a
  Land Use Plus `InsectDefoliation` change would turn into whole-cohort
  removal. For Magic Harvest, that the scenario has a Biomass Harvest
  and that the file it re-reads is one. Prescriptions that would never
  harvest are warnings. For Land Use Plus, the species it names, and a
  land-use map for every year it runs: there, readable, the size of the
  ecoregions map, and holding only its map codes on active cells. For
  Forest Roads, an exit road in the initial road network, and elevation
  cost tables that cover the slopes and fine elevations of buildable
  cells; no Biomass Harvest, and road codes in neither road table, are
  warnings.

- **Wind and hurricanes**: for Original Wind and Linear Wind, the
  ecoregions their tables name, each once, and for Original Wind a row
  for every active ecoregion on the ecoregions map. For Hurricane, the
  species in its vulnerability table (a species with no row is a
  warning), exposure maps holding 0-9 on active cells, and the two
  columns of its wind-reduction table.

- **Yes/no settings**: Biomass Succession `SpinupCohorts`, Dynamic Fire
  `BuildUpIndex`, Hurricane `InputUnitsEnglish`, and Forest Roads
  `LoopingBehavior`, `SimulationOfRoadAging` and `SimulationOfWoodFlux`
  must be an unquoted yes, y, no, n or - (in any case), the only values
  LANDIS-II reads as yes or no.

## Detecting a mirrored map

A map written in the wrong row order is the most dangerous defect in
this set, because nothing rejects it: dimensions, values and totals are
all correct, and the run completes with the vegetation displaced
relative to the ecoregion, fire-region and topography maps. It cost a
25-generation Dynamic Fire calibration.

Orientation metadata cannot catch it. The mirrored map is written back
by `terra` and is north-up; only its *content* is reversed. So the check
compares content: for each code map, the fraction of cells whose
active/inactive state matches the ecoregions map, against the same
fraction for the map's flipped self. A correctly oriented map scores
higher as-is; a mirrored one scores higher flipped, and flipping swaps
the pair exactly. No absolute threshold is involved, which is what makes
this robust: it is two measurements of the same landscape rather than a
tuned constant.

Measured on two assembled production scenarios, as-is versus flipped:
initial communities 0.9720/0.7605 and 0.9798/0.4945; fire ecoregions
1.0000/0.7799 and 1.0000/0.4940.

Note this is deliberately NOT the stricter "every active cell carries a
map code". Measured on those same working scenarios, 10,897 and 95,063
active ecoregion cells carry no initial-communities code – they are
cells with no cohorts, which Biomass Succession handles – so the strict
form would reject valid production input.

Maps read through
[`read_landis_raster()`](https://for-cast.github.io/landisutils/reference/read_landis_raster.md),
never
[`terra::rast()`](https://rspatial.github.io/terra/reference/rast.html),
so the comparison is made in the row order LANDIS-II itself will read.

## See also

[`scenario()`](https://for-cast.github.io/landisutils/reference/scenario.md),
[`write_landis_scenario_file()`](https://for-cast.github.io/landisutils/reference/write_landis_scenario_file.md),
[`landis_datatype()`](https://for-cast.github.io/landisutils/reference/landis_datatype.md),
[`read_landis_raster()`](https://for-cast.github.io/landisutils/reference/read_landis_raster.md),
[`dedup_community_snapshot()`](https://for-cast.github.io/landisutils/reference/dedup_community_snapshot.md)

Other LANDIS-II execution helpers:
[`host_cpu_info()`](https://for-cast.github.io/landisutils/reference/host_cpu_info.md),
[`landis_archive_rep()`](https://for-cast.github.io/landisutils/reference/landis_archive_rep.md),
[`landis_assert_version()`](https://for-cast.github.io/landisutils/reference/landis_assert_version.md),
[`landis_find()`](https://for-cast.github.io/landisutils/reference/landis_find.md),
[`landis_find_docker()`](https://for-cast.github.io/landisutils/reference/landis_find_docker.md),
[`landis_pool_exec()`](https://for-cast.github.io/landisutils/reference/landis_pool_exec.md),
[`landis_pool_restart_one()`](https://for-cast.github.io/landisutils/reference/landis_pool_restart_one.md),
[`landis_pool_start()`](https://for-cast.github.io/landisutils/reference/landis_pool_start.md),
[`landis_pool_stop()`](https://for-cast.github.io/landisutils/reference/landis_pool_stop.md),
[`landis_replicate()`](https://for-cast.github.io/landisutils/reference/landis_replicate.md),
[`landis_run_docker()`](https://for-cast.github.io/landisutils/reference/landis_run_docker.md),
[`landis_run_local()`](https://for-cast.github.io/landisutils/reference/landis_run_local.md),
[`landis_target_version()`](https://for-cast.github.io/landisutils/reference/landis_target_version.md),
[`landis_version()`](https://for-cast.github.io/landisutils/reference/landis_version.md),
[`read_landis_resource_logs()`](https://for-cast.github.io/landisutils/reference/read_landis_resource_logs.md),
[`tar_landis()`](https://for-cast.github.io/landisutils/reference/tar_landis.md),
[`write_landis_scenario_file()`](https://for-cast.github.io/landisutils/reference/write_landis_scenario_file.md)

## Examples

``` r
if (FALSE) { # \dontrun{
validate_landis_scenario("LANDIS-II/hrv_biomass_fire/Chine")

## survey without failing, when introducing a new check
validate_landis_scenario(scenario_dir, error = FALSE)
} # }
```
