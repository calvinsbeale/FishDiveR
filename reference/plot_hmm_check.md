# Plot the HMM check

`plot_hmm_check` plots the result of
[`hmm_check()`](https://calvinsbeale.github.io/FishDiveR/reference/hmm_check.md):
each tag's days coloured by their k-means cluster and their HMM state,
one above the other ("timeline"), or the percentage of each cluster's
days in each state ("agreement").

## Usage

``` r
plot_hmm_check(check, type = c("timeline", "agreement"), palette = "default")
```

## Arguments

- check:

  The result of
  [`hmm_check()`](https://calvinsbeale.github.io/FishDiveR/reference/hmm_check.md).

- type:

  "timeline" (the default) or "agreement".

- palette:

  The cluster colours, as in
  [`plot_cluster_TDR()`](https://calvinsbeale.github.io/FishDiveR/reference/plot_cluster_TDR.md).

## Value

A ggplot object.

## Examples

``` r
filepath <- system.file("extdata", package = "FishDiveR")
kmeans_data <- readRDS(file.path(filepath, "data/5_k-means/combined_stats.rds"))
kmeans_result <- readRDS(file.path(filepath, "data/5_k-means/kmeans_result.rds"))
check <- hmm_check(kmeans_result, kmeans_data)
plot_hmm_check(check)

plot_hmm_check(check, type = "agreement")
```
