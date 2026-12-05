# Read PnET-Succession establishment output

Reads the establishment tables (`Establishment.csv`) PnET-Succession
writes at each output site: for each succession time step and species,
the probability of establishment and the water and light terms it was
computed from. Sites are found as for
[`read_pnet_site_output()`](https://for-cast.github.io/landisutils/reference/read_pnet_site_output.md);
a site without the table is skipped.

## Usage

``` r
read_pnet_establishment(run_dir, sites = NULL)
```

## Arguments

- run_dir:

  Path to the directory the scenario ran in.

- sites:

  Character. Output sites to read; `NULL` (the default) reads them all.
  Naming a site with no output is an error that lists the sites present.

## Value

A tibble with columns `site`, `year` (the LANDIS-II time of the
succession time step, in years from the start of the run: with a 10-year
time step it runs 10, 20, ...; not the calendar year the site tables
carry), `species`, `pest`, `fwater_avg`, `frad_avg`, `active_months` and
`est` (logical: whether the species established).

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
[`read_pnet_parameters()`](https://for-cast.github.io/landisutils/reference/read_pnet_parameters.md),
[`read_pnet_site_output()`](https://for-cast.github.io/landisutils/reference/read_pnet_site_output.md)
