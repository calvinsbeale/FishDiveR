# Plot the change points of a tag

`plot_change_points` plots the daily statistics of the result of
[`change_points()`](https://calvinsbeale.github.io/FishDiveR/reference/change_points.md)
over time, with each segment's mean and a dashed line at each change,
and the days coloured by cluster if the results had them.

## Usage

``` r
plot_change_points(changes, tag = NULL, palette = "default")
```

## Arguments

- changes:

  The result of
  [`change_points()`](https://calvinsbeale.github.io/FishDiveR/reference/change_points.md).

- tag:

  The tags to plot; by default all of them, side by side.

- palette:

  The cluster colours: "default" or "colourblind".

## Value

A ggplot object.

## Examples

``` r
filepath <- system.file("extdata", package = "FishDiveR")
kmeans_data <- readRDS(file.path(filepath, "data/5_k-means/combined_stats.rds"))
kmeans_result <- readRDS(file.path(filepath, "data/5_k-means/kmeans_result.rds"))
results <- results_table(kmeans_result, kmeans_data)
changes <- change_points(results, min_days = 3)
plot_change_points(changes)
```
