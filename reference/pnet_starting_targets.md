# PnET-Succession calibration targets by shade class

Looks up the calibration targets of Table 1 in
[pnet_table1](https://for-cast.github.io/landisutils/reference/pnet_table1.md)
for each species' shade tolerance: the upper limit for leaf area index
and the wood biomass to aim for at age 14. Like
[`pnet_starting_params()`](https://for-cast.github.io/landisutils/reference/pnet_starting_params.md),
these are a starting point when you have no measured values or other
priors; replace them with your own targets where you have them. They are
targets for checking calibration runs, not PnET parameters, so they are
not written to the species file.

## Usage

``` r
pnet_starting_targets(species, shade)
```

## Source

LANDIS-II PnET-Succession v6.0 User Guide (January 21, 2026), Table 1,
pp. 74–75; see
[pnet_table1](https://for-cast.github.io/landisutils/reference/pnet_table1.md).

## Arguments

- species:

  Character vector of unique species codes, written as the `SpeciesCode`
  column.

- shade:

  Each species' LANDIS-II shade tolerance code (`ShadeTolerance` in the
  core species file): a whole number from 1 (intolerant) to 5
  (tolerant). Fractional values are an error, not rounded.

## Value

A
[`tibble::tibble()`](https://tibble.tidyverse.org/reference/tibble.html)
with one row per species, in input order, and columns `SpeciesCode`,
`lai_max` (upper limit for leaf area index) and `wood_age14` (wood
biomass at age 14, g m-2).

## See also

Other PnET calibration helpers:
[`pnet_senescence_start()`](https://for-cast.github.io/landisutils/reference/pnet_senescence_start.md),
[`pnet_starting_params()`](https://for-cast.github.io/landisutils/reference/pnet_starting_params.md),
[`pnet_table1`](https://for-cast.github.io/landisutils/reference/pnet_table1.md),
[`pnet_temperature_params()`](https://for-cast.github.io/landisutils/reference/pnet_temperature_params.md)

## Examples

``` r
pnet_starting_targets(c("Pice_mar", "Abie_bal"), shade = c(2L, 5L))
#> # A tibble: 2 × 3
#>   SpeciesCode lai_max wood_age14
#>   <chr>         <dbl>      <dbl>
#> 1 Pice_mar        2.8        560
#> 2 Abie_bal        5          235
```
