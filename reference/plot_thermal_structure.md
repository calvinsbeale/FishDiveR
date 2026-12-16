# Plot the water column of a tag by day

`plot_thermal_structure` plots each day's temperature profile from
[`thermal_structure()`](https://calvinsbeale.github.io/FishDiveR/reference/thermal_structure.md),
with the mixed layer depth and thermocline, and optionally each day's
cluster.

## Usage

``` r
plot_thermal_structure(thermal, results = NULL, palette = "default")
```

## Arguments

- thermal:

  The result of
  [`thermal_structure()`](https://calvinsbeale.github.io/FishDiveR/reference/thermal_structure.md)
  for one tag.

- results:

  Optional. The results table from
  [`results_table()`](https://calvinsbeale.github.io/FishDiveR/reference/results_table.md),
  to show each day's cluster above the profiles.

- palette:

  The cluster colours, as in
  [`plot_cluster_TDR()`](https://calvinsbeale.github.io/FishDiveR/reference/plot_cluster_TDR.md).

## Value

A ggplot object.

## Examples

``` r
filepath <- system.file("extdata", package = "FishDiveR")
archive_days <- readRDS(file.path(filepath, "data/archive_days.rds"))
archive_days$temp <- 18 + 3.5 * (1 - tanh((archive_days$depth - 40) / 8))
thermal <- thermal_structure(archive_days, tag_ID = "data")
plot_thermal_structure(thermal)

```
