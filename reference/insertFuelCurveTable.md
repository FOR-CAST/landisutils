# Specify Original Fire `FuelCurveTable`

The table is required: Original Fire sets the severity of a fire from
the time since the last fire in each fire region. Unlike
`WindCurveTable`, it cannot be left empty.

## Usage

``` r
insertFuelCurveTable(df)
```

## Arguments

- df:

  data.frame, e.g. from
  [`defaultFuelCurveTable()`](https://for-cast.github.io/landisutils/reference/defaultFuelCurveTable.md).

## Value

Character string(s) to write to the suitable LANDIS-II input file.

## See also

Other Original Fire helpers:
[`OriginalFire`](https://for-cast.github.io/landisutils/reference/OriginalFire.md),
[`defaultFuelCurveTable()`](https://for-cast.github.io/landisutils/reference/defaultFuelCurveTable.md),
[`insertFireRegionParametersTable()`](https://for-cast.github.io/landisutils/reference/insertFireRegionParametersTable.md),
[`insertWindCurveTable()`](https://for-cast.github.io/landisutils/reference/insertWindCurveTable.md),
[`prepFireRegionParametersTable()`](https://for-cast.github.io/landisutils/reference/prepFireRegionParametersTable.md),
[`prepInitialFireRegionsMap()`](https://for-cast.github.io/landisutils/reference/prepInitialFireRegionsMap.md)
