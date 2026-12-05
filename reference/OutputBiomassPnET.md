# PnET Biomass Output Extension

Companion output extension to
[PnETSuccession](https://for-cast.github.io/landisutils/reference/PnETSuccession.md);
both share the same user guide. §11 of the v6.0 guide documents the
`LandisData "Output-PnET"` input file format and the supported output
keywords (e.g. `WoodBiomass`, `LeafAreaIndex`, the `Monthly*` keywords,
etc.); §11.5 covers the output-file-name templates and the `{species}` /
`{timestep}` placeholders. The keywords and template rules here follow
the extension's parser (Output-PnET 6.1), which differs from the guide
in places.

## References

LANDIS-II PnET-Succession v6.0 Extension User Guide (§11 covers the
Output-PnET input file)
<https://github.com/LANDIS-II-Foundation/Extension-Output-Biomass-PnET/blob/master/docs/LANDIS-II%20PnET-Succession%20v6.0%20User%20Guide%20Jan21%202026.pdf>

## See also

[PnETSuccession](https://for-cast.github.io/landisutils/reference/PnETSuccession.md)
(this extension's required succession backend; output fields here
consume PnET-specific cohort state).

Other PnET Output helpers:
[`defaultPnETOutputFiles()`](https://for-cast.github.io/landisutils/reference/defaultPnETOutputFiles.md),
[`list_pnet_output_maps()`](https://for-cast.github.io/landisutils/reference/list_pnet_output_maps.md),
[`pnet_output_units()`](https://for-cast.github.io/landisutils/reference/pnet_output_units.md),
[`read_pnet_output_tables()`](https://for-cast.github.io/landisutils/reference/read_pnet_output_tables.md)

## Super class

[`LandisExtension`](https://for-cast.github.io/landisutils/reference/LandisExtension.md)
-\> `OutputBiomassPnET`

## Active bindings

- `Species`:

  Character vector of species codes, or `"all"` / `"none"`.

- `Outputs`:

  Named list mapping LANDIS-II output keywords to file patterns.

## Methods

### Public methods

- [`OutputBiomassPnET$new()`](#method-OutputBiomassPnET-initialize)

- [`OutputBiomassPnET$write()`](#method-OutputBiomassPnET-write)

- [`OutputBiomassPnET$clone()`](#method-OutputBiomassPnET-clone)

Inherited methods

- [`LandisExtension$add_file()`](https://for-cast.github.io/landisutils/reference/LandisExtension.html#method-add_file)

------------------------------------------------------------------------

### `OutputBiomassPnET$new()`

#### Usage

    OutputBiomassPnET$new(path, Timestep = NULL, Species = "all", Outputs = NULL)

#### Arguments

- `path`:

  Character. Directory path.

- `Timestep`:

  Integer. Years between output snapshots.

- `Species`:

  Character vector of species codes, or `"all"` / `"none"`.

- `Outputs`:

  Named list mapping LANDIS-II output keywords (any of
  `Wood-RootBiomass`, `Wood-FoliageBiomass`, `WoodBiomass`,
  `WoodySenescence`, `FoliageSenescence`, `AET`, `AETAvg`,
  `LeafAreaIndex`, `Establishment`, `EstablishmentProbability`,
  `MonthlyNetPsn`, `MonthlyFolResp`, `MonthlyGrossPsn`,
  `MonthlyMaintResp`, `Albedo`, `MonthlyActiveLayerDepth`,
  `MonthlyFrostDepth`, `MonthlyAvgSnowPack`, `MonthlyAvgWater`,
  `MonthlyAvgLAI`, `MonthlyEvap`, `MonthlyInterception`,
  `MonthlyActualTrans`, `MonthlyLeakage`, `MonthlyRunoff`, `MonthlyAET`,
  `MonthlyPotentialEvap`, `MonthlyPotentialTrans`, `Water`,
  `SubCanopyPAR`, `RootBiomass`, `FoliageBiomass`, `CohortsPerSpecies`,
  `AnnualPsn`, `WoodyDebris`, `Litter`, `AgeDistribution`,
  `CohortBalance`, `EstablishmentTable`, `MortalityTable`, `NSC`, `PET`,
  `SiteMossDepth`) to character file templates. The only placeholders
  are `{species}` and `{timestep}`. Tables (`CohortBalance`,
  `EstablishmentTable`, `MortalityTable`) end in `.csv` or `.txt`; every
  other output is a map ending in `.img`, and `PET`, `AETAvg`,
  `AnnualPsn`, `MonthlyNetPsn`, `Albedo`, `MonthlyActiveLayerDepth`,
  `MonthlyFrostDepth` must end in `-{timestep}.img` or
  `_{timestep}.img`, from which the extension derives the name of its
  summary CSV. No whitespace. Use
  [`defaultPnETOutputFiles()`](https://for-cast.github.io/landisutils/reference/defaultPnETOutputFiles.md)
  for a sensible default set.

------------------------------------------------------------------------

### `OutputBiomassPnET$write()`

Write extension inputs to disk

#### Usage

    OutputBiomassPnET$write()

------------------------------------------------------------------------

### `OutputBiomassPnET$clone()`

The objects of this class are cloneable with this method.

#### Usage

    OutputBiomassPnET$clone(deep = FALSE)

#### Arguments

- `deep`:

  Whether to make a deep clone.
