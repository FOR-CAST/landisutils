# Specify the `WindSeverities` table for the Original Wind extension

Specify the `WindSeverities` table for the Original Wind extension

## Usage

``` r
insertWindSeverities(df)
```

## Arguments

- df:

  `data.frame` with columns `Severity`, `LowerAge`, `UpperAge`,
  `MortalityProbability`, checked by `.checkWindSeverities()`:
  `Severity` 5, 4, 3, 2, 1 in that order, with age bands running from 0
  to 100 without gaps.

## Value

Character string(s) to write to the suitable LANDIS-II input file.

## See also

Other Original Wind helpers:
[`OriginalWind`](https://for-cast.github.io/landisutils/reference/OriginalWind.md),
[`defaultWindSeverities()`](https://for-cast.github.io/landisutils/reference/defaultWindSeverities.md),
[`insertWindEventParametersTable()`](https://for-cast.github.io/landisutils/reference/insertWindEventParametersTable.md),
[`prepWindEventParametersTable()`](https://for-cast.github.io/landisutils/reference/prepWindEventParametersTable.md)
