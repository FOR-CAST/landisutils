# Prepare PnET-Succession Disturbance Reductions file

Writes the disturbance reductions file (§10 of the user guide), which
specifies how each disturbance partitions biomass into / out of the dead
pools. Rows are any of the five reductions in
[.pnetDisturbancePools](https://for-cast.github.io/landisutils/reference/dot-pnetDisturbancePools.md),
written in that order; the other columns are any of the disturbance
types the extension reads: `fire`, `wind`, `bda`, `harvest` (matched
ignoring case).

## Usage

``` r
prepPnETDisturbanceReductions(
  df = NULL,
  path,
  filename = "DisturbanceReductions.txt"
)
```

## Arguments

- df:

  `data.frame` whose first column is `Pool` (with values in
  [.pnetDisturbancePools](https://for-cast.github.io/landisutils/reference/dot-pnetDisturbancePools.md))
  and whose remaining columns are disturbance types. Use
  [`defaultPnETDisturbanceReductions()`](https://for-cast.github.io/landisutils/reference/defaultPnETDisturbanceReductions.md)
  for a starting point. Reduction values must be in `[0, 1]`.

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
[`prepPnETEcoregionParameters()`](https://for-cast.github.io/landisutils/reference/prepPnETEcoregionParameters.md),
[`prepPnETGenericParameters()`](https://for-cast.github.io/landisutils/reference/prepPnETGenericParameters.md),
[`prepPnETSaxtonRawlsParameters()`](https://for-cast.github.io/landisutils/reference/prepPnETSaxtonRawlsParameters.md),
[`prepPnETSpeciesParameters()`](https://for-cast.github.io/landisutils/reference/prepPnETSpeciesParameters.md),
[`read_pnet_cohort_output()`](https://for-cast.github.io/landisutils/reference/read_pnet_cohort_output.md),
[`read_pnet_establishment()`](https://for-cast.github.io/landisutils/reference/read_pnet_establishment.md),
[`read_pnet_parameters()`](https://for-cast.github.io/landisutils/reference/read_pnet_parameters.md),
[`read_pnet_site_output()`](https://for-cast.github.io/landisutils/reference/read_pnet_site_output.md)
