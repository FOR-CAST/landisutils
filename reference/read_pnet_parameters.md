# Read a PnET-Succession parameter file

Reads any of the PnET-Succession input files in the format the extension
parses: the main input file, the generic, species and ecoregion
parameter files, the Saxton and Rawls soil table, the
disturbance-reductions table and the output-sites file. Lines starting
with `>>` and text after `<<` are comments.

## Usage

``` r
read_pnet_parameters(file)
```

## Arguments

- file:

  Path to the file.

## Value

A list with elements:

- `type`: the `LandisData` value, e.g. `"PnETSpeciesParameters"`;

- `table`: a tibble. For files of name and value pairs (the main and
  generic files) its columns are `name` and `value`, both character,
  with names as written. For row tables (species, ecoregion, Saxton and
  Rawls, disturbance reductions, output sites) the first column is named
  `SpeciesCode`, `EcoregionName`, `SoilCode`, `Pool` or `Site`, the
  others keep their header names, and columns whose values are all
  numbers are converted to double, except those PnET-Succession reads as
  text (e.g. `SoilType`, `ClimateFileName`) and whole-number columns
  (e.g. `PrecipEvents`) with a value written otherwise than as a whole
  number.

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
[`read_pnet_site_output()`](https://for-cast.github.io/landisutils/reference/read_pnet_site_output.md)

## Examples

``` r
f <- tempfile(fileext = ".txt")
writeLines(
  c(
    "LandisData  EcoregionParameters",
    "EcoregionParameters  RootingDepth  SoilType  PrecLossFrac",
    "eco1  1000  CLAY  0.0",
    "eco2  800  SAND  0.0"
  ),
  f
)
read_pnet_parameters(f)
#> $type
#> [1] "EcoregionParameters"
#> 
#> $table
#> # A tibble: 2 × 4
#>   EcoregionName RootingDepth SoilType PrecLossFrac
#>   <chr>                <dbl> <chr>           <dbl>
#> 1 eco1                  1000 CLAY                0
#> 2 eco2                   800 SAND                0
#> 
```
