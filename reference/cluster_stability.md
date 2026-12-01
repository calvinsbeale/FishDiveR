# Check how stable the clusters are on resampled days

`cluster_stability` runs k-means again on many random subsets of the
days and measures how often each cluster is found again. Each run's
clusters are matched to the clusters of all the days with
[`compare_clusters()`](https://calvinsbeale.github.io/FishDiveR/reference/compare_clusters.md),
so the same behaviour keeps the same number.

## Usage

``` r
cluster_stability(
  kmeans_data,
  k,
  kmeans_result = NULL,
  standardise = TRUE,
  nstart = 50,
  n_resamples = 100,
  fraction = 0.8,
  seed = NULL,
  output = FALSE,
  output_folder = NULL,
  palette = "default",
  verbose = FALSE
)
```

## Arguments

- kmeans_data:

  Data frame containing the combined PC scores and depth statistics to
  perform k-means on. Output from the 'combine_data()' function.

- k:

  Numerical. Value of k to use for analysis.

- kmeans_result:

  Optional. The k-means result of all the days, from
  [`k_clustering()`](https://calvinsbeale.github.io/FishDiveR/reference/k_clustering.md),
  to check. If NULL (the default), k-means is run on all the days first.

- standardise:

  TRUE or FALSE. Whether or not to standardise the data. Defaults to
  TRUE.

- nstart:

  Numerical. Value of nstart for k-means analysis.

- n_resamples:

  The number of resamples. Defaults to 100.

- fraction:

  The proportion of days in each resample. Defaults to 0.8.

- seed:

  Optional. A random seed, for repeatable results.

- output:

  TRUE or FALSE. Whether or not to output the results. Defaults to TRUE.

- output_folder:

  Output folder path. If `output = TRUE`, `output_folder` must be
  provided. Defaults to NULL.

- palette:

  Colours of the clusters: "default", the colours FishDiveR has always
  used; "colourblind", the Okabe-Ito colours, which people with colour
  blindness can tell apart, for up to 8 clusters, and the viridis
  colours for more; or a vector of at least as many colours as clusters.

- verbose:

  Logical. If TRUE, progress messages are shown. Defaults to FALSE.

## Value

A list of class 'cluster_stability':

- 'clusters' a data frame of each cluster's number of days, mean and
  standard deviation of its F1 score and Jaccard similarity over the
  runs, and its stability by Hennig's guide

- 'overall' the mean accuracy, mean F1 score and adjusted Rand index
  over the runs

- 'days' each day's tag, date, cluster, the number of runs that included
  it and the proportion of those in which it was in its own cluster

- 'runs' the scores of each run

- 'settings' the settings used If `output = TRUE`, the tables are saved
  as csv files, with a plot of the F1 scores, in the '5_k-means' folder
  as for
  [`k_clustering()`](https://calvinsbeale.github.io/FishDiveR/reference/k_clustering.md).

## Details

Each resample takes `fraction` of the days at random, without
replacement, and runs k-means with the same settings. For each cluster
it records the F1 score against the matched cluster, and the Jaccard
similarity of the cluster's days with the most similar cluster of the
run (as in Hennig 2007). Hennig's guide to mean Jaccard similarities:
below 0.5 the cluster has dissolved; 0.6 to 0.75 shows a pattern, but
which days belong to it is uncertain; above 0.75 the cluster is stable,
and above 0.85 highly stable.

Each day's agreement is the proportion of the runs that included it in
which it was put in its own cluster. Days with low agreement lie between
clusters.

Clusters that are stable at one k but split or merge at the next suggest
k is too high or too low, so it is worth checking the k values suggested
by
[`select_k()`](https://calvinsbeale.github.io/FishDiveR/reference/select_k.md).

## References

Hennig, C. (2007). Cluster-wise assessment of cluster stability.
Computational Statistics & Data Analysis, 52, 258-271.

## Examples

``` r
filepath <- system.file("extdata", package = "FishDiveR")
kmeans_data <- readRDS(file.path(filepath, "data/5_k-means/combined_stats.rds"))

stability <- cluster_stability(
  kmeans_data, k = 3, n_resamples = 10, nstart = 5, seed = 1, output = FALSE
)
stability
#> Stability of 3 clusters over 10 resamples of 80% of the days
#>  cluster days f1_mean f1_sd jaccard_mean jaccard_sd               stability
#>        1    5   1.000 0.000        1.000      0.000           highly stable
#>        2    2   0.704 0.232        0.533      0.350                unstable
#>        3    3   0.713 0.221        0.667      0.236 pattern, uncertain days
#> Mean accuracy 0.863, mean F1 0.812, mean adjusted Rand index 0.825
```
