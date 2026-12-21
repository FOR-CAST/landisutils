# Plot simulated replicates against reference values

One box of per-replicate values
([`calibration_box_stats()`](https://for-cast.github.io/landisutils/reference/calibration_box_stats.md):
quartiles and median, whiskers at `whiskers`, the replicates beyond them
as dots), with each reference beside it in a column of its own, labelled
with its value and its
[`replicate_percentile()`](https://for-cast.github.io/landisutils/reference/replicate_percentile.md)
among the replicates. Dashed lines at the whiskers' ends run across the
panel, labelled on its right-hand axis, so each reference reads against
them. Each reference's label stacks away from the nearer line, with room
added above or below the data for a reference beyond a line.

## Usage

``` r
plot_calibration_replicates(
  values,
  references = NULL,
  whiskers = c(0.05, 0.95),
  label = NULL,
  name = "Simulated",
  line_label = NULL,
  floor = NULL,
  sizes = NULL,
  legend = NULL,
  axis_label = NULL
)
```

## Arguments

- values:

  Numeric, one value per replicate.

- references:

  Optional data frame with `name` and `value`, one row per reference
  value (a recorded value, a target), in the order to draw them.
  Optional columns: `percentile`, the percentile to print instead of the
  computed one (`NA` leaves the percentile out of that reference's
  label), and `note`, a last line for the label (`NA` or `""` for none).

- whiskers:

  See
  [`calibration_box_stats()`](https://for-cast.github.io/landisutils/reference/calibration_box_stats.md).

- label:

  Optional function turning a value into its label text; the default
  prints three significant figures. Units are the caller's.

- name:

  The label of the replicates' column.

- line_label:

  Optional function turning a whisker end into the text of its
  right-hand axis label; defaults to `label`.

- floor:

  Optional lower bound of the vertical axis, such as 0 for a quantity
  that cannot be negative. The axis then starts there, with no break
  below it, and room is added below it only for a reference below the
  lower line. A replicate or reference below `floor` (beyond rounding)
  is an error. Without it the axis is fitted to the data.

- sizes:

  Optional named numeric overriding the default sizes: `reference` (the
  references' points, 4.2), `outlier` (the replicates beyond the
  whiskers, 2.4) and `text` (the references' labels, 3.5).

- legend:

  Optional named character, `simulated` and `reference`: draws a
  one-column legend with these labels for the replicates beyond the
  whiskers and the references' points. An entry shows only when its
  points are drawn. Without it there is no legend.

- axis_label:

  Optional function for the left axis's labels, such as
  [`scales::label_comma()`](https://scales.r-lib.org/reference/label_number.html);
  without it, ggplot2 formats them.

## Value

A ggplot object with no title or axis titles.

## Details

Whether the whiskers are an acceptance range or only a spread is the
caller's to say: a calibration that scores pooled statistics, not
replicates, should say the box is a spread.

The lines' labels are the y scale's secondary axis, so adding another y
scale to the plot drops them; format the left axis with `axis_label`
instead. Without `legend` the points' colours are fixed; with it, the
plot holds a colour scale for them. `floor` needs the scales package.

## See also

Other calibration plots:
[`calibration_box_stats()`](https://for-cast.github.io/landisutils/reference/calibration_box_stats.md),
[`calibration_events()`](https://for-cast.github.io/landisutils/reference/calibration_events.md),
[`calibration_plot_palette()`](https://for-cast.github.io/landisutils/reference/calibration_plot_palette.md),
[`plot_calibration_area_by_fuel()`](https://for-cast.github.io/landisutils/reference/plot_calibration_area_by_fuel.md),
[`plot_calibration_convergence()`](https://for-cast.github.io/landisutils/reference/plot_calibration_convergence.md),
[`plot_calibration_fire_counts()`](https://for-cast.github.io/landisutils/reference/plot_calibration_fire_counts.md),
[`plot_calibration_fire_sizes()`](https://for-cast.github.io/landisutils/reference/plot_calibration_fire_sizes.md),
[`plot_calibration_groups()`](https://for-cast.github.io/landisutils/reference/plot_calibration_groups.md),
[`plot_calibration_loss()`](https://for-cast.github.io/landisutils/reference/plot_calibration_loss.md),
[`plot_calibration_severity()`](https://for-cast.github.io/landisutils/reference/plot_calibration_severity.md),
[`plot_calibration_severity_by_size()`](https://for-cast.github.io/landisutils/reference/plot_calibration_severity_by_size.md),
[`plot_fire_regime_multipliers()`](https://for-cast.github.io/landisutils/reference/plot_fire_regime_multipliers.md),
[`replicate_percentile()`](https://for-cast.github.io/landisutils/reference/replicate_percentile.md)

## Examples

``` r
if (requireNamespace("ggplot2", quietly = TRUE)) {
  plot_calibration_replicates(
    c(3, 5, 6, 8, 9, 10, 11, 12, 14, 16, 20, 26, 39),
    data.frame(name = c("Record", "Target"), value = c(15.3, 13.5))
  )
}
```
