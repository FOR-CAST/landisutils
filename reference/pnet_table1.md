# PnET-Succession starting values by shade class and leaf type

Table 1 of the PnET-Succession user guide: "General starting values for
calibration (in the absence of definitive empirical values)". Use these
when you have no measured values or other priors for a species. They are
a starting point only; the guide warns that some species need values
well away from them.
[`pnet_starting_params()`](https://for-cast.github.io/landisutils/reference/pnet_starting_params.md)
and
[`pnet_starting_targets()`](https://for-cast.github.io/landisutils/reference/pnet_starting_targets.md)
look up rows of this table for a set of species.

## Usage

``` r
pnet_table1
```

## Format

### `pnet_table1`

A tibble with 10 rows, one per shade class (5 to 1) and leaf type
(deciduous, then conifer), and 12 columns:

- `shade`:

  LANDIS-II shade tolerance code, 1 (intolerant) to 5 (tolerant).

- `shade_class`:

  The class name in Table 1.

- `leaf`:

  `"deciduous"` or `"conifer"`.

- `HalfSat`:

  Half-saturation light level for photosynthesis, in the PAR units of
  the climate file (guide section 8.12; Table 1 labels it "mmol").

- `FolN`:

  Foliar nitrogen, percent by weight.

- `SLWmax`:

  Specific leaf weight at the top of the canopy, g m-2 (approximate, per
  Table 1).

- `FracFol`:

  Foliage as a fraction of active woody biomass, per year.

- `FracBelowG`:

  Fraction of non-foliar biomass allocated below ground.

- `EstRad`:

  Scaling of light's effect on establishment, a proportion.

- `BFolResp`:

  Base foliar respiration as a fraction of maximum photosynthesis
  (`BFoliarResp` in Table 1).

- `lai_max`:

  Upper limit for leaf area index. Table 1 prints it as "\<5.0", "\<4.5"
  and so on. A calibration target, not the optional PnET parameter
  `MaxLAI`.

- `wood_age14`:

  Target wood biomass at age 14, g m-2. The guide says exceptionally
  slow-growing species should not be forced to meet it.

The other rows of Table 1 are left out. `MaxFracFol` reads "Start by
setting this equal to `FracFol` raise as needed", which
[`pnet_starting_params()`](https://for-cast.github.io/landisutils/reference/pnet_starting_params.md)
does. `CFracBiomass` has no firm values ("0.5??", "more study needed",
"0.45", "0.4??").

## Source

LANDIS-II PnET-Succession v6.0 User Guide (January 21, 2026), section
18, "Appendix. Calibration tips." (dated August 8, 2023; contacts Eric
Gustafson and Brian Sturtevant), Table 1, pp. 74–75,
<https://github.com/LANDIS-II-Foundation/Extension-PnET-Succession/blob/a1b02ac/deploy/docs/LANDIS-II%20PnET-Succession%20v6.0%20User%20Guide%20Jan21%202026.pdf>.
Two `FracFol` cells are misprinted: "0.014/0.055-" (somewhat tolerant)
is read as 0.014/0.055 and "0.017-0.065" (somewhat intolerant) as
0.017/0.065 (deciduous/conifer), so that the conifer values run from
0.05 to 0.07 in steps of 0.005.

## See also

Other PnET calibration helpers:
[`pnet_senescence_start()`](https://for-cast.github.io/landisutils/reference/pnet_senescence_start.md),
[`pnet_starting_params()`](https://for-cast.github.io/landisutils/reference/pnet_starting_params.md),
[`pnet_starting_targets()`](https://for-cast.github.io/landisutils/reference/pnet_starting_targets.md),
[`pnet_temperature_params()`](https://for-cast.github.io/landisutils/reference/pnet_temperature_params.md)
