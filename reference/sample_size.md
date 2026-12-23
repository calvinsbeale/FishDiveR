# How many days and tags are needed

`sample_size` measures how many days of a tag's record, and how many
tags, are needed to describe its time budget (the percentage of its days
in each cluster): how close the time budget of shorter records, or of
fewer tags, comes to that of the whole data.

## Usage

``` r
sample_size(
  results,
  target = 0.9,
  n_sets = 1000,
  seed = NULL,
  output = FALSE,
  output_folder = NULL
)
```

## Arguments

- results:

  A results table from
  [`results_table()`](https://calvinsbeale.github.io/FishDiveR/reference/results_table.md),
  with 'tag_ID', 'date_only' and 'cluster'.

- target:

  The PSi to reach (default 0.9).

- n_sets:

  For tags, the most subsets of each size (default 1000); where there
  are more, this many are drawn at random.

- seed:

  Optional. A seed for drawing the subsets of tags.

- output:

  Logical. If TRUE, the curves are saved as 'Sample_size_days.csv' (and
  'Sample_size_tags.csv') and the summary as 'Sample_size.csv' in
  `output_folder`. Defaults to FALSE.

- output_folder:

  The folder to save the csv files in, if `output = TRUE`.

## Value

A list of:

- days: one row per tag and block length: 'tag_ID', 'days' (the block
  length), 'blocks', 'psi' (the mean PSi), 'psi_low' and 'psi_high' (its
  5\\ clusters seen); and 'All tags', the mean of the tags' curves, for
  the lengths all tags reach.

- tags: with at least 3 tags, one row per number of tags: 'tags',
  'sets', 'psi', 'psi_low' and 'psi_high'; otherwise NULL.

- summary: one row per tag: 'tag_ID', 'days' (in its record),
  'days_needed' and 'days_needed_most' (NA where not reached), and
  'clusters' (seen in the record).

- tags_needed: with at least 3 tags, the tags needed for a mean PSi of
  `target`, and in 95\\

- settings: target, n_sets, seed, k and windowed.

## Details

The clusters of the days are kept as they are: the question is how well
fewer days describe the behaviours found, not whether k-means would find
them (see
[`cluster_stability()`](https://calvinsbeale.github.io/FishDiveR/reference/cluster_stability.md)
for that).

For days, each block of n consecutive days of a tag's record (every
starting day, so the result has no randomness) is compared with the
whole record by the proportional similarity index, PSi = 1 - 0.5 \* sum
\|p - q\| over the clusters, of the block's percentages p and the
record's q (1 for the same time budget, 0 for no cluster in common).
Blocks of consecutive days, rather than days drawn at random, are what a
shorter deployment would give, and include the runs of similar days a
real record has. The days needed is the shortest block whose mean PSi
reaches `target`, and the days needed in most blocks the shortest whose
5\\ record that long describes the time budget in 95\\

For tags, with at least 3, the time budget of each subset of m tags
(each tag counting equally) is compared with that of all tags, for all
subsets or, where there are more than `n_sets`, `n_sets` drawn at
random.

The comparison is with the data in hand, so it can only show whether the
time budget had settled before the end of the records: if the days
needed are close to the length of the record, longer records would
probably have changed it. Behaviour that changes with the season can't
be described by fewer days than a season, however many are recorded.

## See also

[`plot_sample_size()`](https://calvinsbeale.github.io/FishDiveR/reference/plot_sample_size.md)
to plot it.

## Examples

``` r
filepath <- system.file("extdata", package = "FishDiveR")
kmeans_data <- readRDS(file.path(filepath, "data/5_k-means/combined_stats.rds"))
kmeans_result <- readRDS(file.path(filepath, "data/5_k-means/kmeans_result.rds"))
results <- results_table(kmeans_result, kmeans_data)
needed <- sample_size(results)
needed$summary
#>   tag_ID days days_needed days_needed_most clusters
#> 1   data   10           9                9        4
```
