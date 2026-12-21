# Prepare PnET-Succession `PNEToutputsites` input file

Writes the `PNEToutputsites` input file (§12 of the user guide), which
lists individual sites at which detailed PnET output tables are
requested. Two coordinate forms are supported:

## Usage

``` r
prepPNEToutputsites(
  df = NULL,
  path,
  coords = c("rowcol", "map"),
  filename = "PNEToutputsites.txt"
)
```

## Arguments

- df:

  `data.frame` whose first column (`Site`) names each site, with the
  remaining columns matching `coords`. Site names must be distinct,
  ignoring case; `Row` and `Column` whole numbers of 1 or more, with no
  two sites on one cell; `MapCoordinatesX` and `MapCoordinatesY` below
  `MapCoordinatesMaxX` and `MapCoordinatesMaxY`.
  [`validate_landis_scenario()`](https://for-cast.github.io/landisutils/reference/validate_landis_scenario.md)
  checks that each site is an active cell of the map.

- path:

  Character. Path specifying a directory to use for the scenario runs.

- coords:

  Character, one of `"map"` or `"rowcol"`. Default `"rowcol"`.

- filename:

  Character, specifying a filename (will be appended to `path`).

## Value

Character string(s) specifying suitable LANDIS-II input file(s), created
as a side effect of the function.

## Details

- **map coordinates** (`coords = "map"`): four numeric columns
  `MapCoordinatesX`, `MapCoordinatesY`, `MapCoordinatesMaxX`,
  `MapCoordinatesMaxY`.

- **row/column coordinates** (`coords = "rowcol"`): two integer columns
  `Row`, `Column`.

## See also

Other PnET Succession helpers:
[`PnETSuccession`](https://for-cast.github.io/landisutils/reference/PnETSuccession.md),
[`check_pnet_parameters()`](https://for-cast.github.io/landisutils/reference/check_pnet_parameters.md),
[`defaultPnETDisturbanceReductions()`](https://for-cast.github.io/landisutils/reference/defaultPnETDisturbanceReductions.md),
[`defaultPnETSaxtonRawls()`](https://for-cast.github.io/landisutils/reference/defaultPnETSaxtonRawls.md),
[`pnet_output_units()`](https://for-cast.github.io/landisutils/reference/pnet_output_units.md),
[`prepPnETClimateFile()`](https://for-cast.github.io/landisutils/reference/prepPnETClimateFile.md),
[`prepPnETDisturbanceReductions()`](https://for-cast.github.io/landisutils/reference/prepPnETDisturbanceReductions.md),
[`prepPnETEcoregionParameters()`](https://for-cast.github.io/landisutils/reference/prepPnETEcoregionParameters.md),
[`prepPnETGenericParameters()`](https://for-cast.github.io/landisutils/reference/prepPnETGenericParameters.md),
[`prepPnETSaxtonRawlsParameters()`](https://for-cast.github.io/landisutils/reference/prepPnETSaxtonRawlsParameters.md),
[`prepPnETSpeciesParameters()`](https://for-cast.github.io/landisutils/reference/prepPnETSpeciesParameters.md),
[`read_pnet_cohort_output()`](https://for-cast.github.io/landisutils/reference/read_pnet_cohort_output.md),
[`read_pnet_establishment()`](https://for-cast.github.io/landisutils/reference/read_pnet_establishment.md),
[`read_pnet_parameters()`](https://for-cast.github.io/landisutils/reference/read_pnet_parameters.md),
[`read_pnet_site_output()`](https://for-cast.github.io/landisutils/reference/read_pnet_site_output.md)
