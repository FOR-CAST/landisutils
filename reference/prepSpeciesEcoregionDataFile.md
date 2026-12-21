# Create Species Ecoregion Data File

Writes the species-ecoregion table Biomass Succession reads: `Year`,
`EcoregionName`, `SpeciesCode`, `ProbEstablish`, `ProbMortality`,
`ANPPmax` and `BiomassMax`. It stops on a missing value, a probability
outside 0 to 1, a negative maximum, a table with no rows for year 0, or
a species listed twice for one year and ecoregion. A pair with no row
would get no establishment or growth, with no error from LANDIS-II.
`ANPPmax` and `BiomassMax` are rounded to whole numbers, as LANDIS-II
reads them.

## Usage

``` r
prepSpeciesEcoregionDataFile(df, path)
```

## Arguments

- df:

  data.frame

- path:

  Character. Path specifying a directory to use for the scenario runs.

## Value

Character string(s) specifying suitable LANDIS-II input file(s), created
as a side effect of the function.

## See also

Other Biomass Succession helpers:
[`BiomassSuccession`](https://for-cast.github.io/landisutils/reference/BiomassSuccession.md),
[`insertEcoregionParameters()`](https://for-cast.github.io/landisutils/reference/insertEcoregionParameters.md),
[`insertFireReductionParameters()`](https://for-cast.github.io/landisutils/reference/insertFireReductionParameters.md),
[`insertHarvestReductionParameters()`](https://for-cast.github.io/landisutils/reference/insertHarvestReductionParameters.md),
[`insertMinRelativeBiomass()`](https://for-cast.github.io/landisutils/reference/insertMinRelativeBiomass.md),
[`insertSpeciesEcoregionDataFile()`](https://for-cast.github.io/landisutils/reference/insertSpeciesEcoregionDataFile.md),
[`insertSufficientLight()`](https://for-cast.github.io/landisutils/reference/insertSufficientLight.md),
[`prepEcoregionParameters()`](https://for-cast.github.io/landisutils/reference/prepEcoregionParameters.md),
[`prepFireReductionParameters()`](https://for-cast.github.io/landisutils/reference/prepFireReductionParameters.md),
[`prepHarvestReductionParameters()`](https://for-cast.github.io/landisutils/reference/prepHarvestReductionParameters.md),
[`prepMinRelativeBiomass()`](https://for-cast.github.io/landisutils/reference/prepMinRelativeBiomass.md)
