# PnET-Succession starting parameters by shade class and leaf type

Looks up starting values for PnET species parameters in
[pnet_table1](https://for-cast.github.io/landisutils/reference/pnet_table1.md)
(Table 1 of the PnET-Succession user guide), by each species' shade
tolerance and leaf type. These are a starting point for calibration when
you have no measured values or other priors for a species. Replace any
column with your own values before passing the table to
[`prepPnETSpeciesParameters()`](https://for-cast.github.io/landisutils/reference/prepPnETSpeciesParameters.md).

## Usage

``` r
pnet_starting_params(
  species,
  shade,
  leaf,
  water_class = NULL,
  water_table = NULL
)
```

## Source

LANDIS-II PnET-Succession v6.0 User Guide (January 21, 2026), Table 1,
pp. 74–75, and section 8.13, p. 44; see
[pnet_table1](https://for-cast.github.io/landisutils/reference/pnet_table1.md).

## Arguments

- species:

  Character vector of unique species codes, written as the `SpeciesCode`
  column.

- shade:

  Each species' LANDIS-II shade tolerance code (`ShadeTolerance` in the
  core species file): a whole number from 1 (intolerant) to 5
  (tolerant). Fractional values are an error, not rounded.

- leaf:

  Each species' leaf type, `"deciduous"` or `"conifer"` (case is
  ignored).

- water_class:

  Optional character vector giving each species' water stress class,
  matching `water_table$class`.

- water_table:

  Optional `data.frame` with one row per water stress class: a `class`
  column and any of `H1`, `H2`, `H3` and `H4`, in metres of pressure
  head. Values must not decrease from `H1` to `H4`; columns not given
  are checked as the extension's defaults (0, 3.64, 150 and 150).

## Value

A
[`tibble::tibble()`](https://tibble.tidyverse.org/reference/tibble.html)
with one row per species, in input order, and columns `SpeciesCode`,
`HalfSat`, `FolN`, `SLWmax`, `FracFol`, `MaxFracFol`, `FracBelowG`,
`EstRad` and `BFolResp`, then the `H1` to `H4` columns `water_table`
has, if it is given.

## Details

`MaxFracFol` is set equal to `FracFol`, as Table 1 advises ("Start by
setting this equal to `FracFol` raise as needed").

Water stress parameters `H1` to `H4` are not in Table 1. Give each
species a class in `water_class` and the classes' values in
`water_table` to set them; otherwise the extension's defaults apply (0,
3.64, 150 and 150; guide section 8.13).

## See also

[`prepPnETSpeciesParameters()`](https://for-cast.github.io/landisutils/reference/prepPnETSpeciesParameters.md)
to write the PnET species file.

Other PnET calibration helpers:
[`pnet_senescence_start()`](https://for-cast.github.io/landisutils/reference/pnet_senescence_start.md),
[`pnet_starting_targets()`](https://for-cast.github.io/landisutils/reference/pnet_starting_targets.md),
[`pnet_table1`](https://for-cast.github.io/landisutils/reference/pnet_table1.md),
[`pnet_temperature_params()`](https://for-cast.github.io/landisutils/reference/pnet_temperature_params.md)

## Examples

``` r
p <- pnet_starting_params(
  c("Pice_mar", "Popu_tre"),
  shade = c(2L, 1L),
  leaf = c("conifer", "deciduous")
)
p
#> # A tibble: 2 × 9
#>   SpeciesCode HalfSat  FolN SLWmax FracFol MaxFracFol FracBelowG EstRad BFolResp
#>   <chr>         <dbl> <dbl>  <dbl>   <dbl>      <dbl>      <dbl>  <dbl>    <dbl>
#> 1 Pice_mar        244   1.7    225   0.065      0.065       0.31   0.9     0.105
#> 2 Popu_tre        275   2.9     90   0.018      0.018       0.29   0.87    0.11 

## replace a Table 1 value with a measured one
p$FolN[p$SpeciesCode == "Pice_mar"] <- 1.2

## water stress parameters by class
wt <- data.frame(class = c("dry", "wet"), H3 = c(150, 105), H4 = c(160, 145))
pnet_starting_params(
  c("Pice_mar", "Popu_tre"),
  shade = c(2L, 1L),
  leaf = c("conifer", "deciduous"),
  water_class = c("wet", "dry"),
  water_table = wt
)
#> # A tibble: 2 × 11
#>   SpeciesCode HalfSat  FolN SLWmax FracFol MaxFracFol FracBelowG EstRad BFolResp
#>   <chr>         <dbl> <dbl>  <dbl>   <dbl>      <dbl>      <dbl>  <dbl>    <dbl>
#> 1 Pice_mar        244   1.7    225   0.065      0.065       0.31   0.9     0.105
#> 2 Popu_tre        275   2.9     90   0.018      0.018       0.29   0.87    0.11 
#> # ℹ 2 more variables: H3 <dbl>, H4 <dbl>
```
