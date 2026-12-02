# Classify the days of new tags with a saved cluster model

`classify_days` puts each day of the tags in `tag_vector` into the
cluster of a model from
[`cluster_model()`](https://calvinsbeale.github.io/FishDiveR/reference/cluster_model.md),
without clustering again. Each day's wavelet statistics are projected
onto the model's principal components, and with its depth statistics
standardised as the model's were, the day is put in the cluster with the
nearest centre, as k-means does.

## Usage

``` r
classify_days(
  model,
  tag_vector,
  data_folder,
  output = FALSE,
  output_folder = NULL,
  verbose = FALSE
)
```

## Arguments

- model:

  A model from
  [`cluster_model()`](https://calvinsbeale.github.io/FishDiveR/reference/cluster_model.md),
  or the path of a saved one.

- tag_vector:

  The tags to classify.

- data_folder:

  The folder holding each tag's folder.

- output:

  TRUE or FALSE. Save the classification in 'Classified/5_k-means' in
  `output_folder`: each day (`Classified_days_k=<k>.csv`), the days of
  each tag in each cluster (`Classified_summary_k=<k>.csv`), and, as for
  a k-means result, the result (`kmeans_result.rds`) and the days' depth
  statistics and principal component scores (`combined_stats.rds`).

- output_folder:

  The folder to save in.

- verbose:

  TRUE or FALSE. Report progress.

## Value

A list like that of
[`k_clustering()`](https://calvinsbeale.github.io/FishDiveR/reference/k_clustering.md),
with each day's 'cluster', 'distances' from its cluster centre, 'tag_ID'
and 'date_only', the model's 'centers', the days in each cluster
('size'), and 'days', a data frame of each day's tag, date, cluster,
distance, percentile and whether it is unusual.

## Details

The tags need their wavelet and depth statistics, from
[`create_wavelet_stats()`](https://calvinsbeale.github.io/FishDiveR/reference/create_wavelet_stats.md)
and
[`create_depth_stats()`](https://calvinsbeale.github.io/FishDiveR/reference/create_depth_stats.md),
made with the same settings as the model's tags: the same wavelet
periods (which is required), and ideally the same sampling interval (or
[`thin_archive()`](https://calvinsbeale.github.io/FishDiveR/reference/thin_archive.md)
interval), day definition, gap handling, surface threshold and day and
night. The function warns of any settings that differ from the model's.

A day is flagged as `unusual` when it is farther from its cluster's
centre than any of the model's own days in that cluster: it may be a
behaviour the model hasn't seen. `percentile` is the percentage of the
model's days in that cluster that are nearer the centre than it.

The cluster numbers are those of the model, so the result can be given
to
[`plot_cluster_TDR()`](https://calvinsbeale.github.io/FishDiveR/reference/plot_cluster_TDR.md),
[`plot_clusters()`](https://calvinsbeale.github.io/FishDiveR/reference/plot_clusters.md),
[`results_table()`](https://calvinsbeale.github.io/FishDiveR/reference/results_table.md)
and
[`methods_text()`](https://calvinsbeale.github.io/FishDiveR/reference/methods_text.md)
as `kmeans_result`, and compared with a new clustering by
[`compare_clusters()`](https://calvinsbeale.github.io/FishDiveR/reference/compare_clusters.md).

## Examples

``` r
filepath <- system.file("extdata", package = "FishDiveR")
model <- cluster_model(
  pc_results = readRDS(file.path(filepath, "data/4_PCA/pc_results.rds")),
  kmeans_data = readRDS(file.path(filepath, "data/5_k-means/combined_stats.rds")),
  kmeans_result = readRDS(file.path(filepath, "data/5_k-means/kmeans_result.rds")),
  data_folder = filepath
)

# Classify a tag with the model. Here it is the model's own tag, so each
# day is put in the cluster k-means found for it
classified <- classify_days(model, tag_vector = "data", data_folder = filepath)
classified$days
#>    tag_ID  date_only cluster     distance percentile unusual
#> 1    data 2000-01-01       4 1.314026e+00         40   FALSE
#> 2    data 2000-01-02       3 7.351071e-01          0   FALSE
#> 3    data 2000-01-03       3 7.351071e-01         50   FALSE
#> 4    data 2000-01-04       4 3.401857e-01          0   FALSE
#> 5    data 2000-01-05       4 1.159114e+00         20   FALSE
#> 6    data 2000-01-06       4 1.315211e+00         60   FALSE
#> 7    data 2000-01-07       4 1.582860e+00         80   FALSE
#> 8    data 2000-01-08       1 1.102468e+00          0   FALSE
#> 9    data 2000-01-09       1 1.102468e+00         50   FALSE
#> 10   data 2000-01-10       2 1.192093e-07        100    TRUE
```
