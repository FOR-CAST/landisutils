# Read Output-PnET summary tables

Reads the tables the Output-PnET extension writes over a run: the
landscape summary named by `CohortBalance`; the `EstablishmentTable` and
`MortalityTable` counts; and the landscape summaries by species
(`<name>AllYears.csv`) and means by ecoregion (`<name>AllYears-eco.csv`)
that some map outputs write beside their maps. File names are worked out
from the templates in the extension's input file, as the extension does.

## Usage

``` r
read_pnet_output_tables(run_dir, config = NULL)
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

A named list of tibbles:

- `cohort_balance`: one row per output time, with columns `time`,
  `n_cohorts`, `average_age` and landscape means, named by the rules of
  [`read_pnet_site_output()`](https://for-cast.github.io/landisutils/reference/read_pnet_site_output.md).
  Their units are in
  [`pnet_output_units()`](https://for-cast.github.io/landisutils/reference/pnet_output_units.md)
  and differ from the site table's for some names;

- `establishment`: `time`, `method` (`Plant`, `Serotiny`, `Resprout` or
  `Seed`), `species` and `n`, the number of sites where the species
  established that way since the previous output time;

- `mortality`: `time`, `cause` (`Succession`, `Cold`, `Harvest`, `Fire`,
  `Wind` or `Other`), `species` and `n`, the number of cohorts that died
  of that cause since the previous output time;

- `all_years`: `keyword`, `time`, `species`, `value` and `units` (`NA`
  where the file gives none): a landscape summary for each species, and
  in `"AllSpp"` the sum over species. Most are means over the active
  sites, but `CohortsPerSpecies` is a sum, `LeafAreaIndex` is a mean
  over the sites where the species has leaf area, and
  `EstablishmentProbability` is a percentage, with no units in its file;

- `all_years_eco`: `keyword`, `time`, `ecoregion` and `value`, the mean
  over the active sites in each ecoregion.

A table the input file does not ask for is `NULL`; one it asks for that
is not in `run_dir` is an error. `all_years` and `all_years_eco` hold
the map outputs whose summary files are present.

## Details

Only some map outputs write these summaries: the biomass, senescence,
NSC, leaf area, cohort count and establishment outputs write the species
file, and the biomass, senescence, AET, leaf area and water outputs the
ecoregion file. The other summary files Output-PnET writes (for `PET`,
`AETAvg`, `AnnualPsn`, `AgeDistribution` and the monthly outputs) are
not read.

## See also

Other PnET Output helpers:
[`OutputBiomassPnET`](https://for-cast.github.io/landisutils/reference/OutputBiomassPnET.md),
[`defaultPnETOutputFiles()`](https://for-cast.github.io/landisutils/reference/defaultPnETOutputFiles.md),
[`list_pnet_output_maps()`](https://for-cast.github.io/landisutils/reference/list_pnet_output_maps.md),
[`pnet_output_units()`](https://for-cast.github.io/landisutils/reference/pnet_output_units.md)
