# Change points in each tag's behaviour

`change_points` finds the days on which each tag's daily statistics
shift to a new level and stay there, such as the start of a migration, a
change of habitat or the end of a season, and splits each tag's record
into segments between them.

## Usage

``` r
change_points(
  results,
  variables = c("depth.mean", "depth.sd", "depth.max", "mean.abs_vv",
    "surface_proportion"),
  penalty = 1,
  min_days = 5,
  output = FALSE,
  output_folder = NULL
)
```

## Arguments

- results:

  A results table from
  [`results_table()`](https://calvinsbeale.github.io/FishDiveR/reference/results_table.md),
  or a data frame of 'tag_ID', 'date_only' and the daily statistics in
  `variables`, and optionally 'cluster'. Days, not windows.

- variables:

  The daily statistics (columns of `results`) whose changes are found.
  By default the mean, standard deviation and maximum depth, the mean
  absolute vertical speed and the proportion of time near the surface,
  of those in `results`.

- penalty:

  A multiple of the penalty for each change (default 1, the Bayesian
  information criterion's). Higher finds fewer changes.

- min_days:

  The shortest segment, in days (default 5).

- output:

  Logical. If TRUE, the segments and changes are saved as
  'Change_points_segments.csv' and 'Change_points.csv' in
  `output_folder`. Defaults to FALSE.

- output_folder:

  The folder to save the csv files in, if `output = TRUE`.

## Value

A list of:

- changes: one row per change: 'tag_ID', 'date' (the first day of the
  new segment), 'days_before' and 'days_after' (the lengths of the
  segments either side), 'variable' (the statistic that shifted most, in
  units of its noise), 'before' and 'after' (its mean in the segments
  either side), 'shift' (in its noise units), and with clusters
  'cluster_before' and 'cluster_after' (each segment's most common
  cluster).

- segments: one row per segment: 'tag_ID', 'segment', 'start', 'end',
  'days', the mean of each statistic, and with clusters 'main_cluster'
  and the percentage of its days in each cluster ('cluster_1', ...).

- days: the days used, with their 'segment'.

- settings: variables, penalty, min_days and the tags too short for a
  change (fewer than twice `min_days` days).

## Details

Clusters say what each day looks like; change points say when a lasting
change began. For each tag, its days are put in date order and each
statistic in `variables` is scaled by its day-to-day noise: the median
absolute difference between consecutive days divided by \\0.6745
\sqrt{2}\\, which, unlike the standard deviation, isn't inflated by the
shifts being looked for. The changes in the mean of all the scaled
statistics together are then found by pruned exact linear time search
(PELT; Killick et al. 2012), which finds the segmentation minimising the
sum of squared differences from each segment's means plus a penalty for
each change. The penalty is `penalty` times the Bayesian information
criterion's, \\(p + 1) \log n\\ for p statistics and n days: a higher
`penalty` finds fewer changes. Segments are at least `min_days` days
long.

An animal often keeps a behaviour for several days, so its daily
statistics vary more slowly than independent noise, and short runs of
unusual days can be found as changes. A change point is a shift in the
average of the daily statistics, not a change of cluster: a record that
switches between two clusters every few days has no change point, while
one that moves from mostly one cluster to mostly another has one. A
change at the end of a record can also be the tag detaching (see
[`check_tag_fate()`](https://calvinsbeale.github.io/FishDiveR/reference/check_tag_fate.md)).
Days with a missing value in any of the statistics are left out, and
days missing from a record are skipped over, so a change can fall in a
gap.

## References

Killick, R., Fearnhead, P. & Eckley, I. A. (2012). Optimal detection of
changepoints with a linear computational cost. Journal of the American
Statistical Association, 107, 1590-1598.

## See also

[`plot_change_points()`](https://calvinsbeale.github.io/FishDiveR/reference/plot_change_points.md)
to plot them.

## Examples

``` r
filepath <- system.file("extdata", package = "FishDiveR")
kmeans_data <- readRDS(file.path(filepath, "data/5_k-means/combined_stats.rds"))
kmeans_result <- readRDS(file.path(filepath, "data/5_k-means/kmeans_result.rds"))
results <- results_table(kmeans_result, kmeans_data)
changes <- change_points(results, min_days = 3)
changes$changes
#>   tag_ID       date days_before days_after           variable     before
#> 1   data 2000-01-04           3          4 surface_proportion 0.68796296
#> 2   data 2000-01-08           4          3        mean.abs_vv 0.09308883
#>        after     shift cluster_before cluster_after
#> 1 0.06822917 -70.93765              3             4
#> 2 0.26460687  14.99320              4             1
changes$segments
#>   tag_ID segment      start        end days depth.mean depth.sd depth.max
#> 1   data       1 2000-01-01 2000-01-03    3   42.81887 38.49066  90.63333
#> 2   data       2 2000-01-04 2000-01-07    4  109.54283 97.64040 229.50000
#> 3   data       3 2000-01-08 2000-01-10    3   82.75456 42.43967 166.96667
#>   mean.abs_vv surface_proportion main_cluster cluster_1 cluster_2 cluster_3
#> 1  0.04161227         0.68796296            3   0.00000   0.00000  66.66667
#> 2  0.09308883         0.06822917            4   0.00000   0.00000   0.00000
#> 3  0.26460687         0.02731481            1  66.66667  33.33333   0.00000
#>   cluster_4
#> 1  33.33333
#> 2 100.00000
#> 3   0.00000
```
