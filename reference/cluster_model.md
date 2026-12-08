# Save a clustering as a model to classify new tags

`cluster_model` keeps what is needed to put the days of other tags into
the clusters found by
[`k_clustering()`](https://calvinsbeale.github.io/FishDiveR/reference/k_clustering.md):
the principal components of the wavelet statistics from
[`pca_results()`](https://calvinsbeale.github.io/FishDiveR/reference/pca_results.md),
the standardisation of the k-means input and the cluster centres. Use
[`classify_days()`](https://calvinsbeale.github.io/FishDiveR/reference/classify_days.md)
to classify new tags with it.

## Usage

``` r
cluster_model(
  pc_results,
  kmeans_data,
  kmeans_result,
  data_folder = NULL,
  output = FALSE,
  output_folder = NULL,
  verbose = FALSE
)
```

## Arguments

- pc_results:

  The PCA of the wavelet statistics, from
  [`pca_results()`](https://calvinsbeale.github.io/FishDiveR/reference/pca_results.md).

- kmeans_data:

  The data clustered by
  [`k_clustering()`](https://calvinsbeale.github.io/FishDiveR/reference/k_clustering.md),
  from
  [`combine_data()`](https://calvinsbeale.github.io/FishDiveR/reference/combine_data.md).

- kmeans_result:

  The k-means result from
  [`k_clustering()`](https://calvinsbeale.github.io/FishDiveR/reference/k_clustering.md).

- data_folder:

  Optional. The folder holding each tag's folder, to keep the settings
  each tag was analysed with.

- output:

  TRUE or FALSE. Save the model as `cluster_model_k=<k>.rds`, in the
  same folder as the k-means results.

- output_folder:

  The folder to save it in, as given to
  [`k_clustering()`](https://calvinsbeale.github.io/FishDiveR/reference/k_clustering.md).

- verbose:

  TRUE or FALSE. Report progress.

## Value

A list of class 'FishDiveR_model' with:

- 'k' the number of clusters, 'tags' the tags of the model and 'days'
  the number of days clustered

- 'pca' the variables, centre, scale and loadings of the principal
  components

- 'kmeans' the variables, centre and scale used to standardise them, and
  the cluster 'centers'

- 'clusters' the days in each cluster and the largest distance of a day
  from its centre

- 'training' each day's tag, date, cluster and distance from its centre

- 'settings' each tag's settings, if `data_folder` was given

- 'version' the FishDiveR version and 'created' the date

## Details

The model is small (it holds no records or statistics of the days, only
each day's cluster and distance from its centre), so it can be shared,
e.g. with a paper, for others to classify their tags into the same
behaviours.

It also keeps the settings each tag of the model was analysed with (day
definition, wavelet periods, sampling interval, gap handling, surface
threshold and day and night), when `data_folder` is given, so that
[`classify_days()`](https://calvinsbeale.github.io/FishDiveR/reference/classify_days.md)
can warn when a new tag was analysed differently.

As a check, the model classifies its own days: each should be in the
cluster k-means put it in, as k-means puts each day in the cluster with
the nearest centre.

## Examples

``` r
filepath <- system.file("extdata", package = "FishDiveR")
model <- cluster_model(
  pc_results = readRDS(file.path(filepath, "data/4_PCA/pc_results.rds")),
  kmeans_data = readRDS(file.path(filepath, "data/5_k-means/combined_stats.rds")),
  kmeans_result = readRDS(file.path(filepath, "data/5_k-means/kmeans_result.rds")),
  data_folder = filepath
)
model
#> FishDiveR cluster model: 4 clusters of 10 days from 1 tag(s) (data)
#> 297 wavelet statistics in 3 principal components (91.7% of the variance), and 17 depth statistics
#> Made with FishDiveR 1.4.0.9000 on 2026-12-08
#>  cluster days max_distance
#>        1    2    1.1024675
#>        2    1    0.0000000
#>        3    2    0.7351071
#>        4    5    1.5828604
```
