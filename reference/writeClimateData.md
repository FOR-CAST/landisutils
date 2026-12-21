# Write LANDIS-II Climate Input File to disk

Checks the table as the LANDIS-II Climate Library reads it, then writes
it with
[`utils::write.csv()`](https://rdrr.io/r/utils/write.table.html). The
columns must start `Year`, `Month`, `Variable` (monthly data) or `Year`,
`Month`, `Day`, `Variable` (daily data), followed by one column per
ecoregion. Each year needs 12 months (or 365 or 366 days); minimum and
maximum temperature and precipitation are needed at every time step, and
any other variable at every time step or none.

## Usage

``` r
writeClimateData(df, file)
```

## Arguments

- df:

  data.frame corresponding to Climate Input Data table

- file:

  Character, specifying the path to the file.

## Value

Character string(s) specifying suitable LANDIS-II input file(s), created
as a side effect of the function.
