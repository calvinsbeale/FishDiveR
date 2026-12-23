# Differences between groups of tags

`compare_groups` tests whether groups of tagged animals, such as females
and males, sites or seasons, use the clusters differently and differ in
their daily statistics, with each tag as the unit.

## Usage

``` r
compare_groups(
  results,
  groups,
  by = NULL,
  k = NULL,
  variables = c("depth.mean", "depth.sd", "depth.max", "mean.abs_vv",
    "surface_proportion"),
  n_perm = 999,
  min_days = 5,
  seed = NULL,
  output = FALSE,
  output_folder = NULL
)
```

## Arguments

- results:

  A results table from
  [`results_table()`](https://calvinsbeale.github.io/FishDiveR/reference/results_table.md),
  or a data frame of 'tag_ID', 'date_only', 'cluster' and, for windows,
  'window', with the daily statistics in `variables`.

- groups:

  The group of each tag: a data frame with a 'tag_ID' column and a
  column for each way of grouping the tags (e.g. 'sex' and 'site'), such
  as 'tag_groups.csv' in a project folder, or a vector of groups named
  by tag ID. Tags with no group (NA or empty) are left out.

- by:

  The column of `groups` to compare, if it has more than one.

- k:

  Optional. The number of clusters; by default the highest cluster
  number in `results`.

- variables:

  The daily statistics (columns of `results`) to compare. By default the
  mean, standard deviation and maximum depth, the mean absolute vertical
  speed and the proportion of time near the surface, of those in
  `results`. NULL or an empty vector compares none.

- n_perm:

  The number of random divisions of the tags into groups, where there
  are more than 10,000 (default 999).

- min_days:

  The fewest days with a cluster a tag needs (default 5).

- seed:

  Optional. A random seed, for repeatable results.

- output:

  Logical. If TRUE, the results are saved as csv files in
  `output_folder`: 'Group_tags_by_k=k.csv', 'Group_summary_by_k=k.csv'
  and 'Group_tests_by_k=k.csv', where by is the grouping. Defaults to
  FALSE.

- output_folder:

  The folder to save the csv files in, if `output = TRUE`.

## Value

A list of:

- tags: one row per tag: 'tag_ID', 'group', 'days', the percentage of
  its days in each cluster ('cluster_1', 'cluster_2', ...) and its mean
  of each statistic in `variables`.

- groups: one row per group: 'group', 'tags', 'days', and the mean of
  its tags' percentages and means.

- tests: one row for the clusters and one per statistic: 'test', 'tags',
  'statistic' (pseudo-F for the clusters, F for the statistics), 'r2',
  'p', 'min_p' (the smallest p the test could give) and 'exact' (whether
  every division of the tags was used).

- left_out: the tags left out, with the reason.

- settings: by, k, n_perm, min_days, seed, whether the results are
  windows, and the variables.

## Details

Days of the same animal aren't independent: an animal often keeps a
behaviour for several days, and its days are more alike than those of
different animals. Testing groups with each day as the unit treats a few
animals as many and finds differences too often. Here each tag counts
once: its percentage of days in each cluster, and its mean of each daily
statistic.

**Cluster use.** The difference between groups in the tags' percentages
of days in each cluster is tested by permutational multivariate analysis
of variance (PERMANOVA; Anderson 2001) on the Bray-Curtis dissimilarity
between tags, which for percentages is half the summed absolute
differences: 0 for two tags that use the clusters alike, 1 for two that
share none. Its pseudo-F compares the dissimilarity between groups with
that within them, and R squared is the share of the dissimilarity
between groups.

**Daily statistics.** For each statistic in `variables`, the tags' means
are compared by a one-way analysis of variance (F, and R squared, the
share of their variance between groups).

**p-values.** Each p-value is the share of ways of dividing the tags
into groups of the same sizes that give a statistic as high as the real
groups. Where there are up to 10,000 ways, all of them are used, and the
p-value is exact; otherwise `n_perm` random ones. With few tags there
are few ways, so p can't be small however different the groups are: with
3 tags in each of 2 groups there are 20 ways, and swapping the two
groups' names gives the same statistic, so the smallest p is 0.1. The
smallest p each test could give is in `min_p`.

Like
[`individual_consistency()`](https://calvinsbeale.github.io/FishDiveR/reference/individual_consistency.md),
this describes the clusters: it doesn't change them. Tags with fewer
than `min_days` days with a cluster, or without a group, are left out.

## References

Anderson, M. J. (2001). A new method for non-parametric multivariate
analysis of variance. Austral Ecology, 26, 32-46.

## See also

[`plot_compare_groups()`](https://calvinsbeale.github.io/FishDiveR/reference/plot_compare_groups.md)
to plot it.

## Examples

``` r
filepath <- system.file("extdata", package = "FishDiveR")
kmeans_data <- readRDS(file.path(filepath, "data/5_k-means/combined_stats.rds"))
kmeans_result <- readRDS(file.path(filepath, "data/5_k-means/kmeans_result.rds"))
results <- results_table(kmeans_result, kmeans_data)
# The example has one tag: each pair of days stands in for a tag
results$tag_ID <- paste0("tag_", rep(1:5, each = 2))
groups <- data.frame(tag_ID = paste0("tag_", 1:5), site = c("A", "A", "A", "B", "B"))
comparison <- compare_groups(results, groups, min_days = 2)
comparison$groups
#>   group tags days cluster_1 cluster_2 cluster_3 cluster_4 depth.mean depth.sd
#> 1     A    3    6         0         0  33.33333  66.66667   77.02517 68.90712
#> 2     B    2    4        50        25   0.00000  25.00000   88.18514 54.97747
#>   depth.max mean.abs_vv surface_proportion
#> 1   162.150  0.06730941         0.37754630
#> 2   179.475  0.22178906         0.03836806
comparison$tests
#>                 test tags  statistic         r2   p min_p exact
#> 1           clusters    5  6.2571429 0.67592593 0.1   0.1  TRUE
#> 2         depth.mean    5  0.2385310 0.07365408 0.7   0.1  TRUE
#> 3           depth.sd    5  0.4032687 0.11849451 0.8   0.1  TRUE
#> 4          depth.max    5  0.1460287 0.04641685 0.8   0.1  TRUE
#> 5        mean.abs_vv    5 85.7177448 0.96618489 0.1   0.1  TRUE
#> 6 surface_proportion    5  2.8113011 0.48376449 0.2   0.1  TRUE
```
