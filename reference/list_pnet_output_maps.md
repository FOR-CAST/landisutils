# List Output-PnET maps

Finds the maps the Output-PnET extension wrote, by matching each map
template in its input file against the files in `run_dir`. A template's
`{species}` is the species name, or `AllSpecies` for the total over
species; its `{timestep}` is the output time. The `Monthly*` outputs and
`Albedo` write one map per month, with the month's abbreviation (`jan`
to `dec`) added before the file extension. Open a listed map with
[`read_landis_raster()`](https://for-cast.github.io/landisutils/reference/read_landis_raster.md),
not
[`terra::rast()`](https://rspatial.github.io/terra/reference/rast.html),
which mirrors it vertically.

## Usage

``` r
list_pnet_output_maps(run_dir, config = NULL)
```

## Arguments

- run_dir:

  Path to the directory the scenario ran in.

- config:

  The Output-PnET input file: an
  [OutputBiomassPnET](https://for-cast.github.io/landisutils/reference/OutputBiomassPnET.md)
  object, or the path to its file. `NULL` (the default) reads
  `output-biomass-pnet.txt` in `run_dir`.

## Value

A tibble with one row per map: `keyword` (the output it belongs to),
`species` (`NA` where the map is not by species: the template has no
`{species}`, or the extension fills it with nothing, as it does for the
monthly maps and for outputs such as `Water` and `AgeDistribution`),
`timestep` (integer), `month` (integer, 1 to 12; `NA` for an annual map)
and `path`.

## See also

Other PnET Output helpers:
[`OutputBiomassPnET`](https://for-cast.github.io/landisutils/reference/OutputBiomassPnET.md),
[`defaultPnETOutputFiles()`](https://for-cast.github.io/landisutils/reference/defaultPnETOutputFiles.md),
[`pnet_output_units()`](https://for-cast.github.io/landisutils/reference/pnet_output_units.md),
[`read_pnet_output_tables()`](https://for-cast.github.io/landisutils/reference/read_pnet_output_tables.md)
