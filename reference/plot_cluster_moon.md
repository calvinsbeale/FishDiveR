# Clusters by moon phase

`plot_cluster_moon` plots the percentage of days (or windows) of each
moon phase in each cluster, from a results table with the moon (see
[`results_table()`](https://calvinsbeale.github.io/FishDiveR/reference/results_table.md)).

## Usage

``` r
plot_cluster_moon(results, palette = "default")
```

## Arguments

- results:

  A results table from
  [`results_table()`](https://calvinsbeale.github.io/FishDiveR/reference/results_table.md),
  with the moon's phase ('moon_phase_name').

- palette:

  The cluster colours, as in
  [`plot_cluster_TDR()`](https://calvinsbeale.github.io/FishDiveR/reference/plot_cluster_TDR.md).

## Value

A ggplot.

## Examples

``` r
# \donttest{
filepath <- system.file("extdata", package = "FishDiveR")
kmeans_data <- readRDS(file.path(filepath, "data/5_k-means/combined_stats.rds"))
kmeans_result <- readRDS(file.path(filepath, "data/5_k-means/kmeans_result.rds"))
results <- results_table(kmeans_result, kmeans_data, data_folder = filepath)
plot_cluster_moon(results)

# }
```
