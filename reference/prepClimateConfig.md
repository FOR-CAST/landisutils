# Create `ClimateConfigFile`

Create `ClimateConfigFile`

## Usage

``` r
prepClimateConfig(path, ...)
```

## Arguments

- path:

  Character. Path specifying a directory to use for the scenario runs.

- ...:

  additional climate config arguments:

  - `ClimateTimeSeries` (required);

  - `ClimateFile` (required);

  - `SpinUpClimateTimeSeries` (required);

  - `SpinUpClimateFile` (required);

  - `GenerateClimateOutputFiles`;

  - `UsingFireClimate`; when yes, the next five are written as settings,
    otherwise as comments, and `ClimateTimeSeries` must be a `Daily_`
    series (the Climate Library computes fire weather only from daily
    data);

  - `FineFuelMoistureCode` (a whole number from 0 to 102);

  - `DuffMoistureCode` (0 to 500);

  - `DroughtCode` (0 to 365);

  - `FirstDayFire` (day of year, 1 to 365);

  - `LastDayFire` (day of year, from `FirstDayFire` to 365);

  - `AtmosphericPressure` (kPa, a whole number from 30 to 120); written
    as a setting only when given. Give it when the climate file has
    specific humidity but no relative humidity: the library computes
    relative humidity from it.

## Value

`LandisClimateConfig` object

## See also

Used by succession extensions that share a top-level climate library:
[BiomassSuccession](https://for-cast.github.io/landisutils/reference/BiomassSuccession.md),
[DGSSuccession](https://for-cast.github.io/landisutils/reference/DGSSuccession.md),
[NECNSuccession](https://for-cast.github.io/landisutils/reference/NECNSuccession.md),
and (optionally)
[PnETSuccession](https://for-cast.github.io/landisutils/reference/PnETSuccession.md).
