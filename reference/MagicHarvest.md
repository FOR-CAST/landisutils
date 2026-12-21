# Magic Harvest Extension

Wraps an external script invocation that mutates a Biomass Harvest
parameter file at each timestep.

## References

LANDIS-II Magic Harvest v2 Extension User Guide
<https://github.com/Klemet/LANDIS-II-Magic-Harvest>

## Super class

[`LandisExtension`](https://for-cast.github.io/landisutils/reference/LandisExtension.md)
-\> `MagicHarvest`

## Active bindings

- `HarvestExtensionParameterFile`:

  Character. Path to the wrapped harvest extension's parameter file,
  relative to `path`.

- `ProcessToLaunch`:

  Character. Program name to execute.

- `ProcessArguments`:

  Character. Arguments passed to the process.

- `NoHarvestReInitialization`:

  Character `"true"` or `"false"` (set via logical or
  `"true"`/`"false"`). The Magic Harvest extension parser only accepts
  boolean tokens here, not `yes`/`no`.

## Methods

### Public methods

- [`MagicHarvest$new()`](#method-MagicHarvest-initialize)

- [`MagicHarvest$write()`](#method-MagicHarvest-write)

- [`MagicHarvest$clone()`](#method-MagicHarvest-clone)

Inherited methods

- [`LandisExtension$add_file()`](https://for-cast.github.io/landisutils/reference/LandisExtension.html#method-add_file)

------------------------------------------------------------------------

### `MagicHarvest$new()`

#### Usage

    MagicHarvest$new(
      path,
      Timestep = NULL,
      HarvestExtensionParameterFile = NULL,
      ProcessToLaunch = NULL,
      ProcessArguments = NULL,
      NoHarvestReInitialization = FALSE
    )

#### Arguments

- `path`:

  Character. Directory path.

- `Timestep`:

  Integer. Years between Magic Harvest invocations.

- `HarvestExtensionParameterFile`:

  Character. Path to the wrapped harvest extension's parameter file
  (e.g. a Biomass Harvest `.txt`), relative to `path`; an absolute path
  is written relative to `path`.

- `ProcessToLaunch`:

  Character. Program name to execute (e.g. `"python"`, `"Rscript"`);
  must be callable from the shell.

- `ProcessArguments`:

  Character. Arguments passed to the process; may contain a literal
  `{timestep}` placeholder. Use `""` or `"{none}"` for no arguments.

- `NoHarvestReInitialization`:

  Logical (or `"true"`/`"false"`). When `TRUE`, skips re-initialization
  of the wrapped harvest extension between timesteps. Optional; defaults
  to `FALSE`. LANDIS-II's Magic Harvest parser requires the literal
  token `true` or `false` here (not `yes`/`no`); see
  [`truefalse()`](https://for-cast.github.io/landisutils/reference/yesno.md).

------------------------------------------------------------------------

### `MagicHarvest$write()`

Write extension inputs to disk

#### Usage

    MagicHarvest$write()

------------------------------------------------------------------------

### `MagicHarvest$clone()`

The objects of this class are cloneable with this method.

#### Usage

    MagicHarvest$clone(deep = FALSE)

#### Arguments

- `deep`:

  Whether to make a deep clone.
