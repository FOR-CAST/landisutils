# Biomass Hurricane Extension

Biomass Hurricane Extension

## References

LANDIS-II Biomass Hurricane v3 Extension User Guide
<https://github.com/LANDIS-II-Foundation/Extension-Biomass-Hurricane/blob/master/docs/LANDIS-II%20Base%20Hurricane%20v3%20User%20Guide.pdf>

## See also

Other Hurricane helpers:
[`defaultHurricaneMortalityCurve()`](https://for-cast.github.io/landisutils/reference/defaultHurricaneMortalityCurve.md),
[`insertExposureMaps()`](https://for-cast.github.io/landisutils/reference/insertExposureMaps.md),
[`insertStormOccurrenceProbabilities()`](https://for-cast.github.io/landisutils/reference/insertStormOccurrenceProbabilities.md),
[`insertWindSpeedVulnerabilities()`](https://for-cast.github.io/landisutils/reference/insertWindSpeedVulnerabilities.md),
[`windSpeedVulnerability()`](https://for-cast.github.io/landisutils/reference/windSpeedVulnerability.md)

## Super class

[`LandisExtension`](https://for-cast.github.io/landisutils/reference/LandisExtension.md)
-\> `Hurricane`

## Active bindings

- `InputUnitsEnglish`:

  Character `"yes"` / `"no"`.

- `HurricaneRandomNumberSeed`:

  Integer.

- `StormOccurrenceProbabilities`:

  `data.frame` with columns `Storms`, `Probability`.

- `LowBoundLandfallWindSpeed`:

  Whole number.

- `ModeLandfallWindSpeed`:

  Whole number.

- `HighBoundLandfallWindSpeed`:

  Whole number.

- `CoastalSlope`:

  Numeric.

- `MeanStormIntersectionX`:

  Numeric.

- `MeanStormIntersectionY`:

  Numeric.

- `LandfallSigma`:

  Numeric.

- `StormDirectionMu`:

  Numeric.

- `StormDirectionSigma`:

  Numeric.

- `MinimumWindSpeedforDamage`:

  Whole number.

- `ExposureMaps`:

  `data.frame` with columns `Degree`, `MapName`.

- `WindSpeedVulnerabilities`:

  List of `WindSpeedVulnerability` objects.

- `MapNames`:

  Character. Output filename pattern; must contain `{timestep}`.
  Including `{stormNumber}` is recommended.

- `LogFile`:

  Character. Relative path; required, but unused by LANDIS-II.

- `WindReductionTableCSV`:

  Character. Relative path.

- `output_files`:

  Character vector of output files (relative paths from the scenario
  directory) that this extension is expected to produce at run time.
  Subclasses override this to return their extension-specific log files,
  event CSVs, etc. These paths are collected by
  [`scenario()`](https://for-cast.github.io/landisutils/reference/scenario.md)
  and written to `output_manifest.txt` so
  [`tar_landis()`](https://for-cast.github.io/landisutils/reference/tar_landis.md)
  can track them explicitly without relying on
  [`list.files()`](https://rdrr.io/r/base/list.files.html) discovery.

  Map files whose names depend on the timestep (e.g. `BiomassC-10.tif`)
  are NOT included here; they are discovered by
  [`tar_landis()`](https://for-cast.github.io/landisutils/reference/tar_landis.md)'s
  `output_dir` scan instead.

## Methods

### Public methods

- [`Hurricane$new()`](#method-Hurricane-initialize)

- [`Hurricane$write()`](#method-Hurricane-write)

- [`Hurricane$clone()`](#method-Hurricane-clone)

Inherited methods

- [`LandisExtension$add_file()`](https://for-cast.github.io/landisutils/reference/LandisExtension.html#method-add_file)

------------------------------------------------------------------------

### `Hurricane$new()`

#### Usage

    Hurricane$new(
      path,
      Timestep = NULL,
      InputUnitsEnglish = FALSE,
      HurricaneRandomNumberSeed = NULL,
      StormOccurrenceProbabilities = NULL,
      LowBoundLandfallWindSpeed = NULL,
      ModeLandfallWindSpeed = NULL,
      HighBoundLandfallWindSpeed = NULL,
      CoastalSlope = NULL,
      MeanStormIntersectionX = NULL,
      MeanStormIntersectionY = NULL,
      LandfallSigma = NULL,
      StormDirectionMu = NULL,
      StormDirectionSigma = NULL,
      MinimumWindSpeedforDamage = NULL,
      ExposureMaps = NULL,
      WindSpeedVulnerabilities = list(),
      MapNames = NULL,
      LogFile = NULL,
      WindReductionTableCSV = NULL
    )

#### Arguments

- `path`:

  Character. Directory path.

- `Timestep`:

  Integer. Years.

- `InputUnitsEnglish`:

  Logical (or `"yes"`/`"no"`). When `TRUE`, the landfall wind speeds and
  the `WindSpeedVulnerabilities` wind speeds are in mph; otherwise km/h.
  `MinimumWindSpeedforDamage` is in km/h either way.

- `HurricaneRandomNumberSeed`:

  Optional integer. Seed for the hurricane-specific RNG; lets hurricanes
  vary independently of the Core RNG. Omit to fall back to the Core
  seed.

- `StormOccurrenceProbabilities`:

  `data.frame` with columns `Storms` (whole numbers, `0, 1, 2, ...` in
  order) and `Probability` (numeric); the probabilities must sum to
  `1.0`. LANDIS-II counts storms by row, so other `Storms` values warn.

- `LowBoundLandfallWindSpeed, ModeLandfallWindSpeed, HighBoundLandfallWindSpeed`:

  Whole numbers. Landfall wind-speed distribution parameters (units per
  `InputUnitsEnglish`). `ModeLandfallWindSpeed` must be at least
  `LowBoundLandfallWindSpeed`, and `HighBoundLandfallWindSpeed` far
  enough above it that LANDIS-II's draw can return a speed.

- `CoastalSlope`:

  Numeric. Slope factor relative to landscape.

- `MeanStormIntersectionX, MeanStormIntersectionY`:

  Numeric. Mean storm-centre coordinates.

- `LandfallSigma`:

  Numeric. Variance of landfalls around the mean.

- `StormDirectionMu, StormDirectionSigma`:

  Numeric. Mean and standard deviation of storm direction (degrees).

- `MinimumWindSpeedforDamage`:

  Whole number. Damage threshold, in km/h even when `InputUnitsEnglish`
  is `TRUE` (LANDIS-II does not convert it); LANDIS-II lowers it to the
  smallest wind speed in `WindSpeedVulnerabilities`.

- `ExposureMaps`:

  `data.frame` with columns `Degree` (whole numbers, each once) and
  `MapName` (character); at least one row.

- `WindSpeedVulnerabilities`:

  List of `WindSpeedVulnerability` sub-objects (see
  [`windSpeedVulnerability()`](https://for-cast.github.io/landisutils/reference/windSpeedVulnerability.md)).

- `MapNames`:

  Character. Output filename pattern; must contain the literal
  `{timestep}`. Including `{stormNumber}` is recommended so per-storm
  maps within a timestep do not overwrite one another.

- `LogFile`:

  Character. Relative file path written to the `LogFile` line, which
  LANDIS-II requires but does not use: Hurricane always writes
  `hurricane-events-log.csv` and `hurricane-summary-log.csv` in the
  scenario directory. Defaults to `hurricane/hurricane-log.csv`.

- `WindReductionTableCSV`:

  Optional character. Relative path to a wind-reduction-factor CSV
  (links to the Output Cohort Statistics `Evenness` calculation). Omit
  to disable structure-based wind-speed reduction.

------------------------------------------------------------------------

### `Hurricane$write()`

Write extension inputs to disk

#### Usage

    Hurricane$write()

------------------------------------------------------------------------

### `Hurricane$clone()`

The objects of this class are cloneable with this method.

#### Usage

    Hurricane$clone(deep = FALSE)

#### Arguments

- `deep`:

  Whether to make a deep clone.
