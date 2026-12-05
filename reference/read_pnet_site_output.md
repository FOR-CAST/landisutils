# Read PnET-Succession site output

Reads the monthly site tables (`Site.csv`) PnET-Succession writes for
each output site named in its `PNEToutputsites` file. They are looked
for in `Output/PNEToutputsites/<site>/`, where the PnET-Succession
source puts them, and then in `Output/<site>/`, where the released
LANDIS-II v8 images write them.

## Usage

``` r
read_pnet_site_output(run_dir, sites = NULL)
```

## Arguments

- run_dir:

  Path to the directory the scenario ran in.

- sites:

  Character. Output sites to read; `NULL` (the default) reads them all.
  Naming a site with no output is an error that lists the sites present.

## Value

A tibble with one row per site and month: `site`, then the table's
columns, beginning `time`, `year` and `month`. Column names are cleaned:
units are removed and names are converted to snake_case (`Tday(C)`
becomes `tday`, `PotentialEvaporation(mm)` becomes
`potential_evaporation`); see
[`pnet_output_units()`](https://for-cast.github.io/landisutils/reference/pnet_output_units.md)
for the units.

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
[`prepPnETEcoregionParameters()`](https://for-cast.github.io/landisutils/reference/prepPnETEcoregionParameters.md),
[`prepPnETGenericParameters()`](https://for-cast.github.io/landisutils/reference/prepPnETGenericParameters.md),
[`prepPnETSaxtonRawlsParameters()`](https://for-cast.github.io/landisutils/reference/prepPnETSaxtonRawlsParameters.md),
[`prepPnETSpeciesParameters()`](https://for-cast.github.io/landisutils/reference/prepPnETSpeciesParameters.md),
[`read_pnet_cohort_output()`](https://for-cast.github.io/landisutils/reference/read_pnet_cohort_output.md),
[`read_pnet_establishment()`](https://for-cast.github.io/landisutils/reference/read_pnet_establishment.md),
[`read_pnet_parameters()`](https://for-cast.github.io/landisutils/reference/read_pnet_parameters.md)
