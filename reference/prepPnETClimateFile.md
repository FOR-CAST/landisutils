# Prepare PnET-Succession Climate input file

Writes a space-delimited PnET climate file containing monthly weather
observations (§6 of the user guide). This file is referenced from each
ecoregion (via `ClimateFileName`) when `ClimateConfigFile` is not in
use. The first line is a header; subsequent lines are monthly
observations in chronological order. Ozone (`O3`) is optional.

## Usage

``` r
prepPnETClimateFile(df = NULL, path, filename = "PnET_climate.txt")
```

## Arguments

- df:

  `data.frame` with columns `Year`, `Month`, `TMax`, `TMin`, `PAR`,
  `Prec`, `CO2`, and optionally `O3`, matched ignoring case; other
  columns are dropped with a message. `Year` may be a 4-digit integer or
  a range string of the form `"1700-1979"` (see §6.3.1), earlier year
  first. As the extension requires, `TMax` must lie from -80 to 80,
  `TMin` from -80 to `TMax`, and `O3` must be 0 or more. When any `O3`
  is above 0, every species needs an `O3StomataSens`.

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
[`prepPnETDisturbanceReductions()`](https://for-cast.github.io/landisutils/reference/prepPnETDisturbanceReductions.md),
[`prepPnETEcoregionParameters()`](https://for-cast.github.io/landisutils/reference/prepPnETEcoregionParameters.md),
[`prepPnETGenericParameters()`](https://for-cast.github.io/landisutils/reference/prepPnETGenericParameters.md),
[`prepPnETSaxtonRawlsParameters()`](https://for-cast.github.io/landisutils/reference/prepPnETSaxtonRawlsParameters.md),
[`prepPnETSpeciesParameters()`](https://for-cast.github.io/landisutils/reference/prepPnETSpeciesParameters.md),
[`read_pnet_cohort_output()`](https://for-cast.github.io/landisutils/reference/read_pnet_cohort_output.md),
[`read_pnet_establishment()`](https://for-cast.github.io/landisutils/reference/read_pnet_establishment.md),
[`read_pnet_parameters()`](https://for-cast.github.io/landisutils/reference/read_pnet_parameters.md),
[`read_pnet_site_output()`](https://for-cast.github.io/landisutils/reference/read_pnet_site_output.md)
