# Prepare PnET-Succession Ecoregion Parameters file

Writes the PnET ecoregion parameters file (§9 of the user guide). One
row per active ecoregion. Required columns: `EcoregionName`, `SoilType`,
`RootingDepth`, `PrecLossFrac`. Other allowed columns, matched ignoring
case: `SoilType`, `RootingDepth`, `PrecLossFrac`, `Latitude`,
`ClimateFileName`, `LeakageFrac`, `RunoffCapture`, `PrecIntConst`,
`SnowSublimFrac`, `PrecipEvents`, `WinterSTD`, `MossDepth`, `EvapDepth`,
`FrostFactor`, `LeakageFrostDepth`. `ClimateFileName` is required when
the top-level `ClimateConfigFile` is not in use. Values must lie in the
ranges the extension enforces, e.g. `RootingDepth` 0 to 1000, `Latitude`
0 to 90 and `PrecipEvents` a whole number from 1 to 100.

## Usage

``` r
prepPnETEcoregionParameters(
  df = NULL,
  path,
  filename = "EcoregionParameters.txt"
)
```

## Arguments

- df:

  `data.frame` with one row per ecoregion. The first column must be
  `EcoregionName` (matching the ecoregion names in the LANDIS-II
  ecoregion input file).

- path:

  Character. Path specifying a directory to use for the scenario runs.

- filename:

  Character, specifying a filename (will be appended to `path`).

## Value

Character string(s) specifying suitable LANDIS-II input file(s), created
as a side effect of the function.

## See also

Other PnET Succession helpers:
[`PnETSuccession`](https://for-cast.github.io/landisutils/reference/PnETSuccession.md),
[`check_pnet_parameters()`](https://for-cast.github.io/landisutils/reference/check_pnet_parameters.md),
[`defaultPnETDisturbanceReductions()`](https://for-cast.github.io/landisutils/reference/defaultPnETDisturbanceReductions.md),
[`defaultPnETSaxtonRawls()`](https://for-cast.github.io/landisutils/reference/defaultPnETSaxtonRawls.md),
[`pnet_output_units()`](https://for-cast.github.io/landisutils/reference/pnet_output_units.md),
[`prepPNEToutputsites()`](https://for-cast.github.io/landisutils/reference/prepPNEToutputsites.md),
[`prepPnETClimateFile()`](https://for-cast.github.io/landisutils/reference/prepPnETClimateFile.md),
[`prepPnETDisturbanceReductions()`](https://for-cast.github.io/landisutils/reference/prepPnETDisturbanceReductions.md),
[`prepPnETGenericParameters()`](https://for-cast.github.io/landisutils/reference/prepPnETGenericParameters.md),
[`prepPnETSaxtonRawlsParameters()`](https://for-cast.github.io/landisutils/reference/prepPnETSaxtonRawlsParameters.md),
[`prepPnETSpeciesParameters()`](https://for-cast.github.io/landisutils/reference/prepPnETSpeciesParameters.md),
[`read_pnet_cohort_output()`](https://for-cast.github.io/landisutils/reference/read_pnet_cohort_output.md),
[`read_pnet_establishment()`](https://for-cast.github.io/landisutils/reference/read_pnet_establishment.md),
[`read_pnet_parameters()`](https://for-cast.github.io/landisutils/reference/read_pnet_parameters.md),
[`read_pnet_site_output()`](https://for-cast.github.io/landisutils/reference/read_pnet_site_output.md)
