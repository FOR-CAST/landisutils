# Cohort Statistics Extension

Cohort Statistics Extension

## References

LANDIS-II Cohort Statistics v4 Extension User Guide
<https://github.com/LANDIS-II-Foundation/Extension-Output-Cohort-Statistics/blob/master/docs/LANDIS-II%20Cohort%20Statistics%20v4%20User%20Guide.pdf>

## Super class

[`LandisExtension`](https://for-cast.github.io/landisutils/reference/LandisExtension.md)
-\> `OutputCohortStats`

## Active bindings

- `SpeciesAgeStats`:

  Named character vector specifying the `stats` and `species`.

- `SpeciesAgeMapNames`:

  Character. File pattern for writing outputs to disk.

- `SiteAgeStats`:

  Named character vector specifying the `stats`.

- `SiteAgeMapNames`:

  Character. File pattern for writing outputs to disk.

- `SiteSpeciesStats`:

  Named character vector specifying the `stats`.

- `SiteSpeciesMapNames`:

  Character. File pattern for writing outputs to disk.

## Methods

### Public methods

- [`OutputCohortStats$new()`](#method-OutputCohortStats-initialize)

- [`OutputCohortStats$write()`](#method-OutputCohortStats-write)

- [`OutputCohortStats$clone()`](#method-OutputCohortStats-clone)

Inherited methods

- [`LandisExtension$add_file()`](https://for-cast.github.io/landisutils/reference/LandisExtension.html#method-add_file)

------------------------------------------------------------------------

### `OutputCohortStats$new()`

#### Usage

    OutputCohortStats$new(
      path = NULL,
      Timestep = 10L,
      SpeciesAgeMapNames = NULL,
      SpeciesAgeStats = list(species = NULL, stats = NULL),
      SiteAgeMapNames = NULL,
      SiteAgeStats = list(stats = NULL),
      SiteSpeciesMapNames = NULL,
      SiteSpeciesStats = list(stats = NULL)
    )

#### Arguments

- `path`:

  Character. Directory path.

- `Timestep`:

  Integer.

- `SpeciesAgeMapNames`:

  Character. File pattern for writing outputs to disk.

- `SpeciesAgeStats`:

  Named list specifying the `species` and `stats` (e.g.,
  `list(species = c("querrubr", "pinustro"), stats = c("MAX", "MIN"))`)
  Without `species` (the default) the block is left out of the written
  file, because the extension requires at least one species for each
  statistic.

- `SiteAgeMapNames`:

  Character. File pattern for writing outputs to disk.

- `SiteAgeStats`:

  Named list specifying the `stats` (e.g.,
  `list(stats = c("MAX", "RICH"))`)

- `SiteSpeciesMapNames`:

  Character. File pattern for writing outputs to disk.

- `SiteSpeciesStats`:

  Named list specifying the `stats` (e.g., `list(stats = c("RICH"))`).

------------------------------------------------------------------------

### `OutputCohortStats$write()`

Write extension inputs to disk

#### Usage

    OutputCohortStats$write()

------------------------------------------------------------------------

### `OutputCohortStats$clone()`

The objects of this class are cloneable with this method.

#### Usage

    OutputCohortStats$clone(deep = FALSE)

#### Arguments

- `deep`:

  Whether to make a deep clone.

## Examples

``` r
# cohort_statistics <- OutputCohortStats$new(
#   path = tempdir(),
#   Timestep = 10,
#   SpeciesAgeStats = list(species = c("querrubr", "pinustro"), stats = c("MAX")),
#   SiteAgeStats = list(stats = c("MAX", "MED", "SD", "RICH", "EVEN")),
#   SiteSpeciesStats = list(stats = c("RICH"))
# )
#
# cohort_statistics$write()
#
```
