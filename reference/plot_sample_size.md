# Plot how many days and tags are needed

`plot_sample_size` plots the result of
[`sample_size()`](https://calvinsbeale.github.io/FishDiveR/reference/sample_size.md):
how close the time budget of blocks of consecutive days comes to the
whole record's, for each tag ("days"), or that of subsets of tags to all
tags' ("tags").

## Usage

``` r
plot_sample_size(needed, type = c("days", "tags"))
```

## Arguments

- needed:

  The result of
  [`sample_size()`](https://calvinsbeale.github.io/FishDiveR/reference/sample_size.md).

- type:

  "days" (the default) or "tags".

## Value

A ggplot object.

## Examples

``` r
filepath <- system.file("extdata", package = "FishDiveR")
kmeans_data <- readRDS(file.path(filepath, "data/5_k-means/combined_stats.rds"))
kmeans_result <- readRDS(file.path(filepath, "data/5_k-means/kmeans_result.rds"))
results <- results_table(kmeans_result, kmeans_data)
plot_sample_size(sample_size(results))
```
