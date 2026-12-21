# Consistency between individuals

`individual_consistency` describes how the tagged animals differ from
each other: whether each one spends its days in the clusters as the
animals do together, or specialises in some of them, and how
consistently they differ in their daily statistics.

## Usage

``` r
individual_consistency(
  results,
  data_folder = NULL,
  k = NULL,
  variables = c("depth.mean", "depth.sd", "depth.max", "mean.abs_vv",
    "surface_proportion"),
  null = c("markov", "independent"),
  n_sim = 999,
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

- data_folder:

  Optional. The folder of the tags' outputs, for the order of the days
  (or windows) from each tag's archive (see
  [`cluster_sequences()`](https://calvinsbeale.github.io/FishDiveR/reference/cluster_sequences.md)).
  Needed for windows with `null = "markov"`.

- k:

  Optional. The number of clusters; by default the highest cluster
  number in `results`.

- variables:

  The daily statistics (columns of `results`) whose repeatability is
  measured. By default the mean, standard deviation and maximum depth,
  the mean absolute vertical speed and the proportion of time near the
  surface, of those in `results`. NULL or an empty vector measures none.

- null:

  "markov" (the default) or "independent": how the simulated days follow
  each other (see Details).

- n_sim:

  The number of simulations (default 999).

- min_days:

  The fewest days with a cluster a tag needs (default 5).

- seed:

  Optional. A random seed, for repeatable results.

- output:

  Logical. If TRUE, the results are saved as csv files in
  `output_folder`: 'Individual_clusters_k=k.csv',
  'Individual_consistency_k=k.csv' and, with variables,
  'Individual_repeatability_k=k.csv'. Defaults to FALSE.

- output_folder:

  The folder to save the csv files in, if `output = TRUE`.

## Value

A list of:

- tags: one row per tag: 'tag_ID', 'days', the percentage of its days in
  each cluster ('cluster_1', 'cluster_2', ...), 'clusters_used', 'psi'
  (its PSi), 'psi_expected' (the mean PSi of the simulations) and
  'psi_p'.

- summary: one row: 'tags', 'days', 'is' (IS), 'is_expected', 'is_p',
  'cramers_v', 'cramers_v_expected' and 'cramers_v_p'.

- repeatability: one row per variable: 'variable', 'tags', 'days', 'r'
  and its 95\\ fewer than 5 tags).

- left_out: the tags left out for too few days.

- settings: k, null, n_sim, min_days, seed, whether the results are
  windows, and whether the order came from the archives.

## Details

**Cluster use.** Each tag's use of the clusters is compared with all
tags together by its proportional similarity index (Bolnick et al.
2002): \$\$PS_i = 1 - 0.5 \sum_j \|p\_{ij} - q_j\|\$\$ where \\p\_{ij}\\
is the proportion of tag i's days in cluster j and \\q_j\\ that of all
tags' days. PSi is 1 for a tag that uses the clusters as all tags do,
and near 0 for one that uses clusters the others rarely use. The mean of
the tags' PSi, IS, is low when the animals specialise. Cramér's V
measures how strongly the cluster depends on the tag, from 0 (not at
all) to 1 (each tag has its own clusters).

**Testing them.** Tags with few days have a low PSi by chance, so each
value is compared with `n_sim` simulations in which every tag has its
number of days but the clusters of all tags together. Days in a row
aren't independent: an animal often keeps a behaviour for several days.
The default `null = "markov"` keeps this: each simulated tag's days
follow each other with the chances of each cluster after each other
cluster, from all tags together (see
[`cluster_sequences()`](https://calvinsbeale.github.io/FishDiveR/reference/cluster_sequences.md)).
`null = "independent"` draws each day independently, as in Bolnick et
al. (2002), which finds differences between animals too often when
behaviours last several days. The p-values are the share of simulations
with a PSi or IS as low, or a Cramér's V as high, as the tags'. What can
be shown depends on how often the animals change behaviour, not only on
how many days they were tagged: two animals that each change cluster
once in a month can't be told apart from chance, however different their
months look.

**Repeatability.** For each daily statistic in `variables`, the
repeatability is the share of its variance that is between tags rather
than between days of the same tag, from a one-way analysis of variance
(Lessells & Boag 1987; Nakagawa & Schielzeth 2010): 0 when the tags
don't differ, 1 when each tag's days are all alike. Its 95\\ comes from
resampling the tags (with at least 5 tags), as days of the same tag
aren't independent.

Like the cluster sequences, this describes the clusters: it doesn't
change them. Tags with fewer than `min_days` days with a cluster are
left out.

## References

Bolnick, D. I., Yang, L. H., Fordyce, J. A., Davis, J. M. & Svanbäck, R.
(2002). Measuring individual-level resource specialization. Ecology, 83,
2936-2941.

Lessells, C. M. & Boag, P. T. (1987). Unrepeatable repeatabilities: a
common mistake. The Auk, 104, 116-121.

Nakagawa, S. & Schielzeth, H. (2010). Repeatability for Gaussian and
non-Gaussian data: a practical guide for biologists. Biological Reviews,
85, 935-956.

## See also

[`plot_individual_consistency()`](https://calvinsbeale.github.io/FishDiveR/reference/plot_individual_consistency.md)
to plot it.

## Examples

``` r
filepath <- system.file("extdata", package = "FishDiveR")
kmeans_data <- readRDS(file.path(filepath, "data/5_k-means/combined_stats.rds"))
kmeans_result <- readRDS(file.path(filepath, "data/5_k-means/kmeans_result.rds"))
results <- results_table(kmeans_result, kmeans_data)
# The example has one tag: its first and last five days stand in for two
results$tag_ID[6:10] <- "data_2"
consistency <- individual_consistency(results, min_days = 3, n_sim = 199, seed = 1)
consistency$tags
#>   tag_ID days cluster_1 cluster_2 cluster_3 cluster_4 clusters_used psi
#> 1   data    5         0         0        40        60             2 0.7
#> 2 data_2    5        40        20         0        40             3 0.7
#>   psi_expected psi_p
#> 1    0.7643216 0.415
#> 2    0.7643216 0.415
consistency$summary
#>   tags days  is is_expected  is_p cramers_v cramers_v_expected cramers_v_p
#> 1    2   10 0.7   0.7643216 0.415 0.7211103          0.5585938       0.275
```
