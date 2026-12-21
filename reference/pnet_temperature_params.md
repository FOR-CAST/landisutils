# PnET-Succession temperature parameters from range-edge Tday

Starting values for `PsnTMin`, `PsnTOpt` and `PsnTMax` from mean daytime
temperature (Tday) at each species' range edges and centre, following
the calibration appendix of the PnET-Succession user guide (steps 5 to
7, p. 72):

## Usage

``` r
pnet_temperature_params(
  species,
  tday_april_north,
  tday_july_centre,
  tday_july_south,
  opt_offset = 1.5,
  max_offset = 4
)
```

## Source

LANDIS-II PnET-Succession v6.0 User Guide (January 21, 2026), appendix
steps 5 to 7, p. 72, and sections 8.16 to 8.18, p. 45,
<https://github.com/LANDIS-II-Foundation/Extension-PnET-Succession/blob/a1b02ac/deploy/docs/LANDIS-II%20PnET-Succession%20v6.0%20User%20Guide%20Jan21%202026.pdf>.

## Arguments

- species:

  Character vector of unique species codes, written as the `SpeciesCode`
  column.

- tday_april_north:

  April mean daytime temperature (degrees C) at each species' northern
  range boundary.

- tday_july_centre:

  July mean daytime temperature (degrees C) at the centre of each
  species' range.

- tday_july_south:

  July mean daytime temperature (degrees C) at each species' southern
  range boundary.

- opt_offset:

  Degrees subtracted from `tday_july_centre` to give `PsnTOpt`. A single
  number.

- max_offset:

  Degrees added to `tday_july_south` to give `PsnTMax`. A single number.

## Value

A
[`tibble::tibble()`](https://tibble.tidyverse.org/reference/tibble.html)
with one row per species, in input order, and columns `SpeciesCode`,
`PsnTMin`, `PsnTOpt` and `PsnTMax` (degrees C). It is an error if
`PsnTOpt` is not above `PsnTMin` or `PsnTMax` is not above `PsnTOpt`
(sections 8.17 and 8.18).

## Details

- `PsnTMin` = April Tday at the northern range boundary / 4 (step 5);

- `PsnTOpt` = July Tday at the range centre - `opt_offset` (step 6:
  "subtracting a degree or two from the July Tday value");

- `PsnTMax` = July Tday at the southern range boundary + `max_offset`
  (step 7: "I typically add 4 degrees").

The primary rule of step 6 is the mean Tday of the three warmest months
at the range centre; pass that as `tday_july_centre` with
`opt_offset = 0` to use it. A negative April Tday gives a negative
`PsnTMin`, which the extension accepts. For the most realistic response
to high temperature, step 7 advises `DTemp = true` in the generic
parameters file. The guide notes that `PsnTMax` is typically not above
about 37 degrees C (section 8.18).

All three temperatures are Tday, not daily maxima: the extension
compares these parameters to Tday.

## See also

[`prepPnETSpeciesParameters()`](https://for-cast.github.io/landisutils/reference/prepPnETSpeciesParameters.md)
to write the PnET species file.

Other PnET calibration helpers:
[`pnet_senescence_start()`](https://for-cast.github.io/landisutils/reference/pnet_senescence_start.md),
[`pnet_starting_params()`](https://for-cast.github.io/landisutils/reference/pnet_starting_params.md),
[`pnet_starting_targets()`](https://for-cast.github.io/landisutils/reference/pnet_starting_targets.md),
[`pnet_table1`](https://for-cast.github.io/landisutils/reference/pnet_table1.md)

## Examples

``` r
pnet_temperature_params(
  c("Pice_mar", "Popu_tre"),
  tday_april_north = c(4, 6),
  tday_july_centre = c(18, 20),
  tday_july_south = c(24, 26)
)
#> # A tibble: 2 × 4
#>   SpeciesCode PsnTMin PsnTOpt PsnTMax
#>   <chr>         <dbl>   <dbl>   <dbl>
#> 1 Pice_mar        1      16.5      28
#> 2 Popu_tre        1.5    18.5      30
```
