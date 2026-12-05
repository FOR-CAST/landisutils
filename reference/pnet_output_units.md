# Units of PnET-Succession and Output-PnET table columns

The units PnET-Succession gives in the column headers of its site and
cohort tables, and Output-PnET in the header of its `CohortBalance`
table, which
[`read_pnet_site_output()`](https://for-cast.github.io/landisutils/reference/read_pnet_site_output.md),
[`read_pnet_cohort_output()`](https://for-cast.github.io/landisutils/reference/read_pnet_cohort_output.md)
and
[`read_pnet_output_tables()`](https://for-cast.github.io/landisutils/reference/read_pnet_output_tables.md)
remove from the column names. A name can have different units in
different tables: `litter` is in gDW_m2 in `Site.csv` and in kgDW/m2 in
`CohortBalance`. Columns marked unitless (`(-)`) or with no units in
their header are not listed.

## Usage

``` r
pnet_output_units()
```

## Source

The headers as PnET-Succession v8 (PnETCohorts 2.4.2) writes them,
defined in `Library-PnET-Cohort/src/OutputHeaders.cs`
(<https://github.com/LANDIS-II-Foundation/Library-PnET-Cohort>), and the
`CohortBalance` header Output-PnET writes, defined in
`Extension-Output-Biomass-PnET/src/OutputAggregatedTable.cs`
(<https://github.com/LANDIS-II-Foundation/Extension-Output-Biomass-PnET>).

## Value

A tibble with columns `file` (`"Site.csv"`, `"Cohort_*.csv"` or
`"CohortBalance"`), `column` (the cleaned column name) and `units`.

## See also

Other PnET Succession helpers:
[`PnETSuccession`](https://for-cast.github.io/landisutils/reference/PnETSuccession.md),
[`check_pnet_parameters()`](https://for-cast.github.io/landisutils/reference/check_pnet_parameters.md),
[`defaultPnETDisturbanceReductions()`](https://for-cast.github.io/landisutils/reference/defaultPnETDisturbanceReductions.md),
[`defaultPnETSaxtonRawls()`](https://for-cast.github.io/landisutils/reference/defaultPnETSaxtonRawls.md),
[`prepPNEToutputsites()`](https://for-cast.github.io/landisutils/reference/prepPNEToutputsites.md),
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

Other PnET Output helpers:
[`OutputBiomassPnET`](https://for-cast.github.io/landisutils/reference/OutputBiomassPnET.md),
[`defaultPnETOutputFiles()`](https://for-cast.github.io/landisutils/reference/defaultPnETOutputFiles.md),
[`list_pnet_output_maps()`](https://for-cast.github.io/landisutils/reference/list_pnet_output_maps.md),
[`read_pnet_output_tables()`](https://for-cast.github.io/landisutils/reference/read_pnet_output_tables.md)

## Examples

``` r
u <- pnet_output_units()
u[u$column == "wood", ]
#> # A tibble: 2 × 3
#>   file         column units
#>   <chr>        <chr>  <chr>
#> 1 Site.csv     wood   gDW  
#> 2 Cohort_*.csv wood   gDW  
```
