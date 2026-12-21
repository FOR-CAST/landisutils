# Check PnET-Succession parameter files against each other

PnET-Succession reads its main input file and its species, generic and
ecoregion parameter files into one set of parameters, with names
compared ignoring case. This makes the checks the extension makes across
those files, so a problem shows before a run rather than a few seconds
into one:

## Usage

``` r
check_pnet_parameters(
  main = NULL,
  species = NULL,
  generic = NULL,
  ecoregion = NULL,
  climate_config = FALSE
)
```

## Arguments

- main, species, generic, ecoregion:

  Each a path to that file, a value returned by
  [`read_pnet_parameters()`](https://for-cast.github.io/landisutils/reference/read_pnet_parameters.md),
  or `NULL` to leave the file out.

- climate_config:

  Logical. `TRUE` when the main file sets `ClimateConfigFile`, so the
  ecoregion file need not name climate files.

## Value

`invisible(TRUE)` if every check passes; otherwise an error listing
every problem found.

## Details

- a parameter set in more than one file (the extension stops with
  "provided twice");

- a parameter with no shipped default, `FolN`, `SLWmax`, `TOfol`,
  `AmaxA`, `AmaxB`, `HalfSat`, `PsnTMin`, `PsnTOpt`, `K`, set in neither
  the species nor the generic file (checked when `species` is given);

- `Latitude` set in none of the main, ecoregion and generic files
  (checked when `main` is given);

- `ClimateFileName` set in none of the main, ecoregion and generic files
  while `climate_config` is `FALSE` (checked when `ecoregion` is given);

- `Latitude` set per ecoregion while `climate_config` is `TRUE`: the
  climate library reads a single value;

- a value the extension cannot parse or rejects: a number where one is
  read (`true` or `false` for its switches), outside the range it
  enforces (e.g. `MaxCanopyLayers` a whole number from 0 to 20, `IMAX`
  from 1 to 65535, `Timestep` from 1 to 255, `StartYear` from 1 to
  9999), a whole number written with a decimal point or an exponent
  (`5.0`, `1e3`), `PARunits` other than `umol` or `W/m2`, or a
  `Lifeform` naming two of `dark`, `light`, `decid`, `ground` and
  `open`;

- a `SpinUpWaterStress` or `PrecipEventsWithReplacement` the extension
  would read as its default against what is written: it compares them,
  case included, with `true` or `yes`, and `false` or `no`;

- a value the extension divides by: `HalfSat`, `DNSC` and `CFracBiomass`
  of 0 or less, `FracBelowG` of 1 or more, `MaxLAI` of 0 or less other
  than -9999;

- for each species, `PsnTMin` not below `PsnTOpt`, `PsnTMax` not above
  it (unless -9999), or `FrActWd` of 0 or less where `MaxLAI` is -9999,
  taking each value from the species file, else the generic file, else
  the shipped default.

It warns when `H1 <= H2 <= H3 <= H4` does not hold for a species, as the
extension then builds its water-stress curve from values out of order;
on an unknown `InitialCommunitiesSpinup`, for which the extension uses
`SpinupLayers` where a community gives biomass; and on an unknown
`O3StomataSens`, which stops the extension only if the climate has
ozone.

The `Latitude` and `ClimateFileName` checks are skipped when `main`
names a generic or ecoregion file that is not given, since that file
could set the parameter.
[`validate_landis_scenario()`](https://for-cast.github.io/landisutils/reference/validate_landis_scenario.md)
also checks the files against the scenario's species, ecoregions, maps
and years.

## See also

Other PnET Succession helpers:
[`PnETSuccession`](https://for-cast.github.io/landisutils/reference/PnETSuccession.md),
[`defaultPnETDisturbanceReductions()`](https://for-cast.github.io/landisutils/reference/defaultPnETDisturbanceReductions.md),
[`defaultPnETSaxtonRawls()`](https://for-cast.github.io/landisutils/reference/defaultPnETSaxtonRawls.md),
[`pnet_output_units()`](https://for-cast.github.io/landisutils/reference/pnet_output_units.md),
[`prepPNEToutputsites()`](https://for-cast.github.io/landisutils/reference/prepPNEToutputsites.md),
[`prepPnETClimateFile()`](https://for-cast.github.io/landisutils/reference/prepPnETClimateFile.md),
[`prepPnETDisturbanceReductions()`](https://for-cast.github.io/landisutils/reference/prepPnETDisturbanceReductions.md),
[`prepPnETEcoregionParameters()`](https://for-cast.github.io/landisutils/reference/prepPnETEcoregionParameters.md),
[`prepPnETGenericParameters()`](https://for-cast.github.io/landisutils/reference/prepPnETGenericParameters.md),
[`prepPnETSaxtonRawlsParameters()`](https://for-cast.github.io/landisutils/reference/prepPnETSaxtonRawlsParameters.md),
[`prepPnETSpeciesParameters()`](https://for-cast.github.io/landisutils/reference/prepPnETSpeciesParameters.md),
[`read_pnet_cohort_output()`](https://for-cast.github.io/landisutils/reference/read_pnet_cohort_output.md),
[`read_pnet_establishment()`](https://for-cast.github.io/landisutils/reference/read_pnet_establishment.md),
[`read_pnet_parameters()`](https://for-cast.github.io/landisutils/reference/read_pnet_parameters.md),
[`read_pnet_site_output()`](https://for-cast.github.io/landisutils/reference/read_pnet_site_output.md)
