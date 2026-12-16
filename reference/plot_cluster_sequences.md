# Plot how the clusters follow each other

`plot_cluster_sequences` plots the results of
[`cluster_sequences()`](https://calvinsbeale.github.io/FishDiveR/reference/cluster_sequences.md):
the chance of each cluster on the day after each cluster, or the
percentage of days in each cluster in each month.

## Usage

``` r
plot_cluster_sequences(
  sequences,
  type = c("transitions", "months"),
  palette = "default"
)
```

## Arguments

- sequences:

  The result of
  [`cluster_sequences()`](https://calvinsbeale.github.io/FishDiveR/reference/cluster_sequences.md).

- type:

  "transitions" (the default) or "months".

- palette:

  The cluster colours, as in
  [`plot_cluster_TDR()`](https://calvinsbeale.github.io/FishDiveR/reference/plot_cluster_TDR.md),
  for "months".

## Value

A ggplot.

## Examples

``` r
filepath <- system.file("extdata", package = "FishDiveR")
kmeans_data <- readRDS(file.path(filepath, "data/5_k-means/combined_stats.rds"))
kmeans_result <- readRDS(file.path(filepath, "data/5_k-means/kmeans_result.rds"))
sequences <- cluster_sequences(results_table(kmeans_result, kmeans_data))
plot_cluster_sequences(sequences)

plot_cluster_sequences(sequences, type = "months")
```
