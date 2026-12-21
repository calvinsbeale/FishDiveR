# Plot the shapes of dives

`plot_dive_shapes` shows the percentage of dives that are V-shaped,
U-shaped and square (see
[`find_dives()`](https://calvinsbeale.github.io/FishDiveR/reference/find_dives.md)),
for each day, or for each cluster when given a results table. Above each
bar are the percentage of dives with wiggles and, in brackets, the
number of dives with a shape.

## Usage

``` r
plot_dive_shapes(dives, results = NULL)
```

## Arguments

- dives:

  The result of
  [`find_dives()`](https://calvinsbeale.github.io/FishDiveR/reference/find_dives.md),
  a list of them (e.g. for several tags), or a data frame of dives (its
  `dives`).

- results:

  Optional. A results table from
  [`results_table()`](https://calvinsbeale.github.io/FishDiveR/reference/results_table.md):
  the dives are then grouped by the cluster of their day.

## Value

A ggplot.

## Details

Only complete dives without long gaps, and with enough records for a
shape, are shown.

## Examples

``` r
filepath <- system.file("extdata", package = "FishDiveR")
archive_days <- readRDS(file.path(filepath, "data/archive_days.rds"))
dives <- find_dives(archive_days, tag_ID = "data", threshold = 10)
plot_dive_shapes(dives)

```
