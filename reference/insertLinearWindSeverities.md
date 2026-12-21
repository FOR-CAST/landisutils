# Specify the `WindSeverities` table for the Linear Wind extension

Specify the `WindSeverities` table for the Linear Wind extension

## Usage

``` r
insertLinearWindSeverities(df)
```

## Arguments

- df:

  `data.frame` with columns `Severity`, `LowerAge`, `UpperAge`,
  `WindspeedMortalityThreshold`, checked by `.checkWindSeverities()`:
  `Severity` 5, 4, 3, 2, 1 in that order, with age bands running from 0
  to 100 without gaps.

## Value

Character string(s) to write to the suitable LANDIS-II input file.

## See also

Other Linear Wind helpers:
[`LinearWind`](https://for-cast.github.io/landisutils/reference/LinearWind.md),
[`defaultLinearWindSeverities()`](https://for-cast.github.io/landisutils/reference/defaultLinearWindSeverities.md),
[`insertLinearWindEcoregionModifiers()`](https://for-cast.github.io/landisutils/reference/insertLinearWindEcoregionModifiers.md),
[`insertLinearWindIntensityTable()`](https://for-cast.github.io/landisutils/reference/insertLinearWindIntensityTable.md),
[`insertWindDirectionTable()`](https://for-cast.github.io/landisutils/reference/insertWindDirectionTable.md)
