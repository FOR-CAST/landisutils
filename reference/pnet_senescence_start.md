# PnET-Succession senescence starting values from longevity

Starting values for `PsnAgeRed` and `Longevity`, which together set how
photosynthesis declines with cohort age. PnET-Succession reduces
photosynthesis by

## Usage

``` r
pnet_senescence_start(species, typical_age, max_age = NULL, psn_age_red = NULL)
```

## Source

Age reduction: `Library-PnET-Cohort` `src/Cohort.cs`, line 294 (commit
`b45008f`),
<https://github.com/LANDIS-II-Foundation/Library-PnET-Cohort/blob/b45008f/src/Cohort.cs#L294>.
Senescence rule: C. Hardy, PnET-Succession calibration tool,
`calibrate_senescence()` in
`calibrationJupyterBook/StartingCalibrationTest/functionsForCalibration.py`,
lines 8330–8331 (commit `3eb0b2c`),
<https://github.com/Klemet/PnET-Succession_Calibration_Tool>.
Re-implemented here, not copied.

## Arguments

- species:

  Character vector of unique species codes, written as the `SpeciesCode`
  column.

- typical_age:

  Each species' typical lifespan, in years (Hardy's "typical
  mortality"): the age at which photosynthesis starts to decline.

- max_age:

  Each species' maximum age, in years (Hardy's "maximum mortality").
  Must be greater than `typical_age`.

- psn_age_red:

  A single `PsnAgeRed` value for all species, used instead of `max_age`.
  Give exactly one of `max_age` and `psn_age_red`.

## Value

A
[`tibble::tibble()`](https://tibble.tidyverse.org/reference/tibble.html)
with one row per species, in input order, and columns `SpeciesCode`,
`PsnAgeRed` and `Longevity` (integer years).

## Details

`fAge = max(0, 1 - (Age / Longevity)^PsnAgeRed)`

(`Library-PnET-Cohort`, `src/Cohort.cs`, line 294). Following the
analytical start of Clement Hardy's PnET-Succession calibration tool,
this function sets `fAge` to 0.9 at `typical_age`, where decline begins,
and to 0.6 at `max_age`, which Hardy's tool treats as the age of death:

- `PsnAgeRed = log(4) / log(max_age / typical_age)`;

- `Longevity = typical_age / 0.1^(1 / PsnAgeRed)`, rounded to whole
  years.

Alternatively, give one `psn_age_red` for all species; `Longevity` is
then set so that decline starts at `typical_age`. Hardy's tool goes on
to bound `PsnAgeRed` and refine both values by simulation; this function
gives only the analytical start.

In the model itself a cohort dies when its non-structural carbon falls
below 1% of its other biomass pools (guide section 8.14, p. 45), not at
a set `fAge`. The guide's calibration appendix (item 17, p. 75) notes
that leaf area declines once `fAge` falls below about 0.6.

`Longevity` is the age at which `fAge` reaches 0, so it is always
greater than `max_age`. Section 8.14 asks for longevity "under optimal
conditions because the various reduction factors will combine to almost
always result in cohort death prior to the specified longevity age".
`Longevity` belongs in the LANDIS-II core species file, not the PnET
species file; `PsnAgeRed` belongs in the PnET species file.

## See also

[`prepPnETSpeciesParameters()`](https://for-cast.github.io/landisutils/reference/prepPnETSpeciesParameters.md)
to write the PnET species file.

Other PnET calibration helpers:
[`pnet_starting_params()`](https://for-cast.github.io/landisutils/reference/pnet_starting_params.md),
[`pnet_starting_targets()`](https://for-cast.github.io/landisutils/reference/pnet_starting_targets.md),
[`pnet_table1`](https://for-cast.github.io/landisutils/reference/pnet_table1.md),
[`pnet_temperature_params()`](https://for-cast.github.io/landisutils/reference/pnet_temperature_params.md)

## Examples

``` r
pnet_senescence_start(
  c("Pice_mar", "Popu_tre"),
  typical_age = c(150, 80),
  max_age = c(250, 120)
)
#> # A tibble: 2 × 3
#>   SpeciesCode PsnAgeRed Longevity
#>   <chr>           <dbl>     <int>
#> 1 Pice_mar         2.71       350
#> 2 Popu_tre         3.42       157

pnet_senescence_start(c("Pice_mar", "Popu_tre"), c(150, 80), psn_age_red = 3)
#> # A tibble: 2 × 3
#>   SpeciesCode PsnAgeRed Longevity
#>   <chr>           <dbl>     <int>
#> 1 Pice_mar            3       323
#> 2 Popu_tre            3       172
```
