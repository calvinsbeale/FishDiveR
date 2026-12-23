# One HTML file of the results

`results_report` writes the results of a clustering, or of days
classified with
[`classify_days()`](https://calvinsbeale.github.io/FishDiveR/reference/classify_days.md),
as one HTML file to share or keep with the analysis: the days of each
tag in each cluster, the mean of each statistic in each cluster, their
dives, water temperature and the moon, how the clusters follow each
other, the cluster stability, figures and the methods text, with a table
of each day's cluster. The figures are inside the file, so it can be
opened anywhere, e.g. sent by email, without the project folder.

## Usage

``` r
results_report(
  data_folder,
  tag_vector,
  kmeans_result = NULL,
  kmeans_data = NULL,
  seed = NULL,
  stability = NULL,
  GPS = NULL,
  moon = TRUE,
  sequences = TRUE,
  consistency = TRUE,
  groups = TRUE,
  changes = TRUE,
  preference = TRUE,
  hmm = TRUE,
  sample_size = TRUE,
  palette = "default",
  figures = c("tdr", "days", "stability", "wavelets"),
  title = "FishDiveR results",
  file = NULL,
  output = FALSE
)
```

## Arguments

- data_folder:

  The folder of the tags' outputs (the project folder).

- tag_vector:

  The tags analysed together.

- kmeans_result:

  Optional. The k-means result, or days classified with a saved model by
  [`classify_days()`](https://calvinsbeale.github.io/FishDiveR/reference/classify_days.md);
  if NULL, the k-means result saved in the '5_k-means' folder is used.

- kmeans_data:

  Optional. The data clustered, from
  [`combine_data()`](https://calvinsbeale.github.io/FishDiveR/reference/combine_data.md),
  or saved by
  [`classify_days()`](https://calvinsbeale.github.io/FishDiveR/reference/classify_days.md);
  if NULL, the data saved in the '5_k-means' folder is used.

- seed:

  Optional. The random seed set before k-means, to report it.

- stability:

  Optional. The result of
  [`cluster_stability()`](https://calvinsbeale.github.io/FishDiveR/reference/cluster_stability.md);
  if NULL, one saved for the same number of clusters is used, if any.

- GPS:

  Optional. The GPS csv file of each tag, named by tag ID, for the
  percentage of the night when the moon was up (see
  [`results_table()`](https://calvinsbeale.github.io/FishDiveR/reference/results_table.md)).

- moon:

  Logical. If TRUE (the default), the report has the moon phase of the
  days in each cluster (see
  [`moon_by_day()`](https://calvinsbeale.github.io/FishDiveR/reference/moon_by_day.md)).

- sequences:

  Logical. If TRUE (the default), the report has how the clusters follow
  each other (see
  [`cluster_sequences()`](https://calvinsbeale.github.io/FishDiveR/reference/cluster_sequences.md)).

- consistency:

  Logical. If TRUE (the default), the report has the consistency between
  individuals (see
  [`individual_consistency()`](https://calvinsbeale.github.io/FishDiveR/reference/individual_consistency.md)),
  for more than one tag.

- groups:

  Logical. If TRUE (the default), the report has the differences between
  groups of tags (see
  [`compare_groups()`](https://calvinsbeale.github.io/FishDiveR/reference/compare_groups.md))
  for each grouping in 'tag_groups.csv' in `data_folder` with at least 2
  groups.

- changes:

  If TRUE (the default), the report has the change points in each tag's
  behaviour (see
  [`change_points()`](https://calvinsbeale.github.io/FishDiveR/reference/change_points.md)),
  for days rather than windows, with its default settings; or a list of
  its `penalty` and `min_days`, e.g. `list(penalty = 2)`; or FALSE to
  leave them out.

- preference:

  If TRUE (the default), the report has the temperature preference (see
  [`temperature_preference()`](https://calvinsbeale.github.io/FishDiveR/reference/temperature_preference.md))
  of tags with a water column, by tag and by cluster, with its default
  class width; or a list of its `class_width`, e.g.
  `list(class_width = 2)`; or FALSE to leave it out.

- hmm:

  Logical. If TRUE (the default), the report has a check of the clusters
  with a hidden Markov model (see
  [`hmm_check()`](https://calvinsbeale.github.io/FishDiveR/reference/hmm_check.md)),
  for k-means results of days.

- sample_size:

  If TRUE (the default), the report has the days and tags needed to
  describe the time budgets (see
  [`sample_size()`](https://calvinsbeale.github.io/FishDiveR/reference/sample_size.md)),
  with its default target; or a list of its `target`, e.g.
  `list(target = 0.8)`; or FALSE to leave them out.

- palette:

  The cluster colours, as in
  [`plot_cluster_TDR()`](https://calvinsbeale.github.io/FishDiveR/reference/plot_cluster_TDR.md).

- figures:

  The figures to include: any of "tdr" (each tag's depth record by
  cluster), "days" (example days of each cluster), "stability" and
  "wavelets" (each tag's wavelet power spectrum).

- title:

  The report's title.

- file:

  Optional. The file to write the report to.

- output:

  Logical. If TRUE and `file` is NULL, the report is saved as
  'Results_report_k=k.html' in the '5_k-means' folder. Defaults to
  FALSE.

## Value

The HTML of the report, as a character string, invisibly if it was
written to a file.

## Details

The depth record of each tag, coloured by cluster, and the stability
plot are drawn for the report. The example days of each cluster and the
wavelet spectra are the figures already saved by
[`plot_clusters()`](https://calvinsbeale.github.io/FishDiveR/reference/plot_clusters.md)
and
[`create_wavelet()`](https://calvinsbeale.github.io/FishDiveR/reference/create_wavelet.md),
if any.

## Examples

``` r
# \donttest{
filepath <- system.file("extdata", package = "FishDiveR")
report <- results_report(filepath, "data", figures = "stability")
file <- file.path(tempdir(), "report.html")
writeLines(report, file)
# }
```
