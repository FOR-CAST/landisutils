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
  while `climate_config` is `FALSE` (checked when `ecoregion` is given).

The last two are skipped when `main` names a generic or ecoregion file
that is not given, since that file could set the parameter.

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
