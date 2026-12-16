# How the clusters follow each other

`cluster_sequences` describes the order of the clusters in each tag's
record: how often each cluster is followed by each other on the next day
(or window), how long the animal stays in a cluster (runs of consecutive
days in the same cluster), and the clusters in each month. It describes
the sequence; it doesn't model it (for that, see e.g. hidden Markov
models).

## Usage

``` r
cluster_sequences(
  results,
  data_folder = NULL,
  k = NULL,
  output = FALSE,
  output_folder = NULL
)
```

## Arguments

- results:

  A results table from
  [`results_table()`](https://calvinsbeale.github.io/FishDiveR/reference/results_table.md),
  or a data frame of 'tag_ID', 'date_only', 'cluster' and, for windows,
  'window'.

- data_folder:

  Optional. The folder of the tags' outputs, for the order of the days
  (or windows) from each tag's archive. Needed for windows.

- k:

  Optional. The number of clusters; by default the highest cluster
  number in `results`.

- output:

  Logical. If TRUE, the results are saved as csv files in
  `output_folder`. Defaults to FALSE.

- output_folder:

  The folder to save the csv files in, if `output = TRUE`:
  'Cluster_transitions_k=k.csv', 'Cluster_runs_k=k.csv',
  'Cluster_persistence_k=k.csv' and 'Cluster_months_k=k.csv'.

## Value

A list of:

- transitions: a matrix of the number of times each cluster (rows) was
  followed by each cluster (columns) on the next day.

- probabilities: the same as proportions of each row: the chance of each
  cluster on the next day.

- runs: a data frame of each run: 'tag_ID', 'cluster', 'start' and 'end'
  (dates, with 'start_window' and 'end_window' for windows), 'length'
  (days or windows) and 'complete'.

- persistence: a data frame for each cluster of its 'days', 'runs',
  'complete_runs', 'mean_run' and 'median_run' (of complete runs),
  'longest_run' (of all runs), 'stay' (the chance of the same cluster on
  the next day) and 'stay_expected' (if days were independent).

- months: a data frame of each month's ('month', e.g. "2024-03") days in
  each cluster ('days') and their percentage of the month's days
  ('percent'), all tags together.

- settings: the number of clusters, whether the results are windows, and
  whether the order came from the archives.

## Details

Days (or windows) follow each other if they are next to each other in
the tag's record. A day without a cluster, e.g. left out for too few
records, breaks the sequence: no transition is counted across it and it
ends a run. The order of the days comes from each tag's archive in
`data_folder` (needed for windows); without it, days are consecutive if
their dates are.

A run is complete if a day of another cluster comes just before and just
after it. Runs at the start or end of a record, or next to a day without
a cluster, may have been longer, so the mean and median run lengths are
of complete runs only.

The chance of staying in a cluster (the same cluster on the next day) is
compared with the chance expected if the days' clusters were
independent: the cluster's share of all the days that follow another
day. Staying more often than expected shows that the behaviour persists
over days.

## See also

[`plot_cluster_sequences()`](https://calvinsbeale.github.io/FishDiveR/reference/plot_cluster_sequences.md)
to plot them.

## Examples

``` r
filepath <- system.file("extdata", package = "FishDiveR")
kmeans_data <- readRDS(file.path(filepath, "data/5_k-means/combined_stats.rds"))
kmeans_result <- readRDS(file.path(filepath, "data/5_k-means/kmeans_result.rds"))
results <- results_table(kmeans_result, kmeans_data)
sequences <- cluster_sequences(results)
sequences$probabilities
#>     to
#> from   1   2   3   4
#>    1 0.5 0.5 0.0 0.0
#>    2  NA  NA  NA  NA
#>    3 0.0 0.0 0.5 0.5
#>    4 0.2 0.0 0.2 0.6
sequences$persistence
#>   cluster days runs complete_runs mean_run median_run longest_run stay
#> 1       1    2    1             1        2          2           2  0.5
#> 2       2    1    1             0       NA         NA           1   NA
#> 3       3    2    1             1        2          2           2  0.5
#> 4       4    5    2             1        4          4           4  0.6
#>   stay_expected
#> 1     0.2222222
#> 2     0.1111111
#> 3     0.2222222
#> 4     0.4444444
```
