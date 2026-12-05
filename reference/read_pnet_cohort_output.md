# Read PnET-Succession cohort output

Reads the monthly cohort tables PnET-Succession writes at each output
site: `Cohort_<species>_<birth year>.csv` for a cohort, and
`Cohort_<species>.csv` for a cohort created during spin-up, which has no
birth year. Sites are found as for
[`read_pnet_site_output()`](https://for-cast.github.io/landisutils/reference/read_pnet_site_output.md).
A species name ending in an underscore and digits cannot be told apart
from a birth year in a spin-up file name, and is read as one.

## Usage

``` r
read_pnet_cohort_output(run_dir, sites = NULL, species = NULL)
```

## Arguments

- run_dir:

  Path to the directory the scenario ran in.

- sites:

  Character. Output sites to read; `NULL` (the default) reads them all.
  Naming a site with no output is an error that lists the sites present.

- species:

  Character. Species to read; `NULL` (the default) reads them all.
  Naming a species with no cohort tables is an error that lists the
  species present.

## Value

A tibble with one row per cohort and month: `site`, `species`,
`birth_year` (integer; `NA` for spin-up cohorts), then the table's
columns, beginning `time`, `year`, `month` and `age`, with names cleaned
as in
[`read_pnet_site_output()`](https://for-cast.github.io/landisutils/reference/read_pnet_site_output.md).
Tables with no rows are skipped.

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
[`read_pnet_establishment()`](https://for-cast.github.io/landisutils/reference/read_pnet_establishment.md),
[`read_pnet_parameters()`](https://for-cast.github.io/landisutils/reference/read_pnet_parameters.md),
[`read_pnet_site_output()`](https://for-cast.github.io/landisutils/reference/read_pnet_site_output.md)
