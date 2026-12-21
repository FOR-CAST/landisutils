# Prepare PnET-Succession Generic Parameters file

Writes a `PnETGenericParameters`-format text file (§7 of the user
guide). Any parameter omitted falls back to the defaults provided in
`PnETGenericDefaultParameters.txt` shipped with the extension. Names are
matched ignoring case. A species parameter set here applies to every
species: `AmaxA`, `AmaxB`, `AmaxFrac`, `BFolResp`, `CFracBiomass`,
`CO2AMaxBEff`, `CO2HalfSatEff`, `ColdTol`, `DNSC`, `DVPD1`, `DVPD2`,
`EstMoist`, `EstRad`, `FolLignin`, `FolN`, `FolNShape`, `FracBelowG`,
`FracFol`, `FracFolShape`, `FrActWd`, `H1`, `H2`, `H3`, `H4`, `HalfSat`,
`InitialNSC`, `K`, `KWdLit`, `LeafOnMinT`, `Lifeform`, `MaintResp`,
`MaxFolN`, `MaxFracFol`, `MaxLAI`, `MaxPest`, `MossScalar`,
`NSCReserve`, `O3GrowthSens`, `O3StomataSens`, `PreventEstablishment`,
`PsnAgeRed`, `PsnTMax`, `PsnTMin`, `PsnTOpt`, `Q10`, `SLWDel`, `SLWmax`,
`TOfol`, `TOroot`, `TOwood`. These are set only here: `MaxCanopyLayers`,
`LayerThreshRatio`, `IMAX`, `InitialCommunitiesSpinup`,
`MinFolRatioFactor`, `PressureHeadCalculationMethod`, `Wythers`,
`DTemp`, `SoilIceDepth`, `InvertPest`, `PARunits`, `SpinUpWaterStress`,
`PrecipEventsWithReplacement`, `Parallel`, `CohortStacking`,
`ETExtCoeff`, `RETCropCoeff`, `CanopySumScale`, `RefolMinimumTrigger`,
`RefolMaximum`, `RefolCost`, `NonRefolCost`. An ecoregion parameter set
here applies to every ecoregion: `SoilType`, `RootingDepth`,
`PrecLossFrac`, `Latitude`, `ClimateFileName`, `LeakageFrac`,
`RunoffCapture`, `PrecIntConst`, `SnowSublimFrac`, `PrecipEvents`,
`WinterSTD`, `MossDepth`, `EvapDepth`, `FrostFactor`,
`LeakageFrostDepth`.

## Usage

``` r
prepPnETGenericParameters(
  params = NULL,
  path,
  filename = "PnETGenericParameters.txt"
)
```

## Arguments

- params:

  Named list (or two-column `data.frame` with columns `name` and
  `value`) of generic-parameter settings. Names must be drawn from the
  allowed parameter lists above and are written in upstream casing.
  Values for `PreventEstablishment`, `Wythers`, `DTemp`, `SoilIceDepth`,
  `InvertPest`, `SpinUpWaterStress`, `PrecipEventsWithReplacement`,
  `CohortStacking` are written `true` or `false` via
  [`truefalse()`](https://for-cast.github.io/landisutils/reference/yesno.md);
  `Parallel` takes `TRUE`, `FALSE` or a whole number of threads \>= 1.
  Values must be ones the extension accepts: numbers in the ranges it
  enforces (e.g. `MaxCanopyLayers` a whole number from 0 to 20, `IMAX`
  from 1 to 65535), `PARunits` `umol` or `W/m2`, a `Lifeform` naming at
  most one of `dark`, `light`, `decid`, `ground` and `open`, and
  divisors such as `HalfSat`, `DNSC`, `CFracBiomass` and `FrActWd` above
  0.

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
[`prepPnETSaxtonRawlsParameters()`](https://for-cast.github.io/landisutils/reference/prepPnETSaxtonRawlsParameters.md),
[`prepPnETSpeciesParameters()`](https://for-cast.github.io/landisutils/reference/prepPnETSpeciesParameters.md),
[`read_pnet_cohort_output()`](https://for-cast.github.io/landisutils/reference/read_pnet_cohort_output.md),
[`read_pnet_establishment()`](https://for-cast.github.io/landisutils/reference/read_pnet_establishment.md),
[`read_pnet_parameters()`](https://for-cast.github.io/landisutils/reference/read_pnet_parameters.md),
[`read_pnet_site_output()`](https://for-cast.github.io/landisutils/reference/read_pnet_site_output.md)
