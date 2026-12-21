# Plot the consistency between individuals

`plot_individual_consistency` shows the percentage of each tag's days in
each cluster, next to all tags together, with each tag's proportional
similarity index (PSi) above its bar (see
[`individual_consistency()`](https://calvinsbeale.github.io/FishDiveR/reference/individual_consistency.md)).

## Usage

``` r
plot_individual_consistency(consistency, palette = "default")
```

## Arguments

- consistency:

  The result of
  [`individual_consistency()`](https://calvinsbeale.github.io/FishDiveR/reference/individual_consistency.md).

- palette:

  The cluster colours: "default" or "colourblind".

## Value

A ggplot.

## Examples

``` r
filepath <- system.file("extdata", package = "FishDiveR")
kmeans_data <- readRDS(file.path(filepath, "data/5_k-means/combined_stats.rds"))
kmeans_result <- readRDS(file.path(filepath, "data/5_k-means/kmeans_result.rds"))
results <- results_table(kmeans_result, kmeans_data)
results$tag_ID[6:10] <- "data_2"
consistency <- individual_consistency(results, min_days = 3, n_sim = 199, seed = 1)
plot_individual_consistency(consistency)
```
