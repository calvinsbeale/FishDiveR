# Plot the differences between groups of tags

`plot_compare_groups` shows the result of
[`compare_groups()`](https://calvinsbeale.github.io/FishDiveR/reference/compare_groups.md):
the mean percentage of each group's tags' days in each cluster, or each
tag's mean of the daily statistics by group.

## Usage

``` r
plot_compare_groups(
  comparison,
  type = c("clusters", "statistics"),
  palette = "default"
)
```

## Arguments

- comparison:

  The result of
  [`compare_groups()`](https://calvinsbeale.github.io/FishDiveR/reference/compare_groups.md).

- type:

  "clusters" (the default) for each group's use of the clusters, or
  "statistics" for each tag's mean of the daily statistics, with the
  group means.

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
results$tag_ID <- paste0("tag_", rep(1:5, each = 2))
groups <- data.frame(tag_ID = paste0("tag_", 1:5), site = c("A", "A", "A", "B", "B"))
comparison <- compare_groups(results, groups, min_days = 2)
plot_compare_groups(comparison)

plot_compare_groups(comparison, type = "statistics")
```
