# Prepare PnET-Succession Species Parameters file

Writes the PnET species parameters file (§8 of the user guide). One row
per species, keyed by `SpeciesCode`. Allowed columns, matched ignoring
case and written in upstream casing: `AmaxA`, `AmaxB`, `AmaxFrac`,
`BFolResp`, `CFracBiomass`, `CO2AMaxBEff`, `CO2HalfSatEff`, `ColdTol`,
`DNSC`, `DVPD1`, `DVPD2`, `EstMoist`, `EstRad`, `FolLignin`, `FolN`,
`FolNShape`, `FracBelowG`, `FracFol`, `FracFolShape`, `FrActWd`, `H1`,
`H2`, `H3`, `H4`, `HalfSat`, `InitialNSC`, `K`, `KWdLit`, `LeafOnMinT`,
`Lifeform`, `MaintResp`, `MaxFolN`, `MaxFracFol`, `MaxLAI`, `MaxPest`,
`MossScalar`, `NSCReserve`, `O3GrowthSens`, `O3StomataSens`,
`PreventEstablishment`, `PsnAgeRed`, `PsnTMax`, `PsnTMin`, `PsnTOpt`,
`Q10`, `SLWDel`, `SLWmax`, `TOfol`, `TOroot`, `TOwood`. Unknown columns
trigger an error, as do missing values, values containing whitespace and
values the extension rejects or divides by: `HalfSat`, `DNSC`,
`CFracBiomass` and `FrActWd` must be above 0, `FracBelowG` below 1,
`MaxLAI` above 0 or -9999, `Lifeform` must name at most one of `dark`,
`light`, `decid`, `ground` and `open`, and `O3StomataSens` must be one
of `Sensitive`, `Sens`, `Tolerant`, `Tol`, `Intermediate`, `Int` or
`NA`. Columns may be left out when the generic parameters file sets
them; `FolN`, `SLWmax`, `TOfol`, `AmaxA`, `AmaxB`, `HalfSat`, `PsnTMin`,
`PsnTOpt`, `K` have no default and must be set in one of the two files.
[`check_pnet_parameters()`](https://for-cast.github.io/landisutils/reference/check_pnet_parameters.md)
checks values across the two files.

## Usage

``` r
prepPnETSpeciesParameters(
  df = NULL,
  path,
  filename = "PnETSpeciesParameters.txt"
)
```

## Arguments

- df:

  `data.frame` with one row per species. The first column must be
  `SpeciesCode` (species name as it appears in the LANDIS-II species
  file).

- path:

  Character. Path specifying a directory to use for the scenario runs.

- filename:

  Character, specifying a filename (will be appended to `path`).

## Value

Character string(s) specifying suitable LANDIS-II input file(s), created
as a side effect of the function.

## See also

Other PnET Succession helpers:
[`PnETSuccession`](https://for-cast.github.io/landisutils/reference/PnETSuccession.md),
[`check_pnet_parameters()`](https://for-cast.github.io/landisutils/reference/check_pnet_parameters.md),
[`defaultPnETDisturbanceReductions()`](https://for-cast.github.io/landisutils/reference/defaultPnETDisturbanceReductions.md),
[`defaultPnETSaxtonRawls()`](https://for-cast.github.io/landisutils/reference/defaultPnETSaxtonRawls.md),
[`pnet_output_units()`](https://for-cast.github.io/landisutils/reference/pnet_output_units.md),
[`prepPNEToutputsites()`](https://for-cast.github.io/landisutils/reference/prepPNEToutputsites.md),
[`prepPnETClimateFile()`](https://for-cast.github.io/landisutils/reference/prepPnETClimateFile.md),
[`prepPnETDisturbanceReductions()`](https://for-cast.github.io/landisutils/reference/prepPnETDisturbanceReductions.md),
[`prepPnETEcoregionParameters()`](https://for-cast.github.io/landisutils/reference/prepPnETEcoregionParameters.md),
[`prepPnETGenericParameters()`](https://for-cast.github.io/landisutils/reference/prepPnETGenericParameters.md),
[`prepPnETSaxtonRawlsParameters()`](https://for-cast.github.io/landisutils/reference/prepPnETSaxtonRawlsParameters.md),
[`read_pnet_cohort_output()`](https://for-cast.github.io/landisutils/reference/read_pnet_cohort_output.md),
[`read_pnet_establishment()`](https://for-cast.github.io/landisutils/reference/read_pnet_establishment.md),
[`read_pnet_parameters()`](https://for-cast.github.io/landisutils/reference/read_pnet_parameters.md),
[`read_pnet_site_output()`](https://for-cast.github.io/landisutils/reference/read_pnet_site_output.md)
