# Plot the diel vertical migration

`plot_dvm` plots each day's diel vertical migration from
[`twilight_stats()`](https://calvinsbeale.github.io/FishDiveR/reference/twilight_stats.md):
the difference in depth between the day and the night, coloured by its
type, or, with a results table, the percentage of the days in each
cluster of each type.

## Usage

``` r
plot_dvm(twilight, results = NULL)
```

## Arguments

- twilight:

  The result of
  [`twilight_stats()`](https://calvinsbeale.github.io/FishDiveR/reference/twilight_stats.md),
  or a list of them for several tags.

- results:

  Optional. The results table from
  [`results_table()`](https://calvinsbeale.github.io/FishDiveR/reference/results_table.md),
  to plot the types of the days in each cluster.

## Value

A ggplot object.

## Examples

``` r
filepath <- system.file("extdata", package = "FishDiveR")
archive_days <- readRDS(file.path(filepath, "data/archive_days.rds"))
gps <- file.path(filepath, "data/GPS.csv")
twilight <- twilight_stats(archive_days, tag_ID = "data", GPS = gps)
plot_dvm(twilight)

```
