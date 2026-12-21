# Plot the depth around dawn and dusk

`plot_twilight` plots the median depth around sunrise and sunset, from
[`twilight_stats()`](https://calvinsbeale.github.io/FishDiveR/reference/twilight_stats.md),
with dawn and dusk shaded, and optionally a line for each cluster.

## Usage

``` r
plot_twilight(twilight, results = NULL, palette = "default")
```

## Arguments

- twilight:

  The result of
  [`twilight_stats()`](https://calvinsbeale.github.io/FishDiveR/reference/twilight_stats.md),
  or a list of them for several tags.

- results:

  Optional. The results table from
  [`results_table()`](https://calvinsbeale.github.io/FishDiveR/reference/results_table.md),
  to plot the days of each cluster separately.

- palette:

  The cluster colours, as in
  [`plot_cluster_TDR()`](https://calvinsbeale.github.io/FishDiveR/reference/plot_cluster_TDR.md).

## Value

A ggplot object: the median, over days, of the mean depth in each bin
around sunrise (dawn) and sunset (dusk). The shading shows the median
length of dawn and dusk.

## Examples

``` r
filepath <- system.file("extdata", package = "FishDiveR")
archive_days <- readRDS(file.path(filepath, "data/archive_days.rds"))
gps <- file.path(filepath, "data/GPS.csv")
twilight <- twilight_stats(archive_days, tag_ID = "data", GPS = gps)
plot_twilight(twilight)

```
