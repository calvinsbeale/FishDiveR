# Write a methods paragraph for the analysis

`methods_text` writes a description of the analysis for a paper's
methods, from the settings saved by each step in the tags' output
folders, with references. Check and edit it before use: it describes
what was run, not why.

## Usage

``` r
methods_text(
  data_folder,
  tag_vector,
  kmeans_result = NULL,
  seed = NULL,
  stability = NULL,
  GPS = NULL,
  moon = TRUE,
  sequences = TRUE,
  consistency = TRUE,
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

- seed:

  Optional. The random seed set before k-means, to report it.

- stability:

  Optional. The result of
  [`cluster_stability()`](https://calvinsbeale.github.io/FishDiveR/reference/cluster_stability.md);
  if NULL, one saved for the same number of clusters is used, if any.

- GPS:

  Optional. The GPS csv file of each tag, named by tag ID, as given to
  [`results_table()`](https://calvinsbeale.github.io/FishDiveR/reference/results_table.md),
  to describe the moon.

- moon:

  Logical. If TRUE (the default), the moon's illumination and phase
  added by
  [`results_table()`](https://calvinsbeale.github.io/FishDiveR/reference/results_table.md)
  are described.

- sequences:

  Logical. If TRUE (the default), the sequence of clusters (see
  [`cluster_sequences()`](https://calvinsbeale.github.io/FishDiveR/reference/cluster_sequences.md))
  is described.

- consistency:

  Logical. If TRUE (the default), the consistency between individuals
  (see
  [`individual_consistency()`](https://calvinsbeale.github.io/FishDiveR/reference/individual_consistency.md))
  is described, for more than one tag.

- output:

  Logical. If TRUE, the text is saved as 'Methods.txt' in the
  '5_k-means' folder. Defaults to FALSE.

## Value

The methods text and references, as a character string.

## Examples

``` r
# \donttest{
filepath <- system.file("extdata", package = "FishDiveR")
cat(methods_text(file.path(filepath), "data"))
#> Depth records of 1 tag were analysed with the FishDiveR package (1.6.0.9000; Beale et al. 2026) in R (R Core Team 2026). A continuous wavelet transform (Morlet wavelet; WaveletComp, Roesch and Schmidbauer 2018) of each record was computed for periods from 5 min to 24 h, with 12 suboctaves. The wavelet power, amplitude and phase were summarised for each period and day, leaving out the power within the cone of influence of long gaps. Principal component analysis of the standardised daily wavelet statistics (mean amplitude, mean power, power variance at each period) kept 3 principal components, explaining 91.7% of the variance. The principal component scores and depth statistics of 10 days were standardised and clustered by k-means (Hartigan and Wong 1979) into 4 clusters. The sequence of clusters was described by the transitions between clusters on consecutive days, the chance of the same cluster on the next day compared with that expected if days were independent (the cluster's share of all days following another), and runs of consecutive days in the same cluster. A day without a cluster ended a run, and runs at the ends of a record or next to such a day were left out of the mean run length, as they may have been longer. The moon's illumination (the fraction of its disc lit) and phase at the middle of each day were calculated as in SunCalc (Agafonkin), with phases named from eight equal parts of the lunar cycle. The moon was not clustered: it describes the clusters.
#> 
#> References
#> Agafonkin, V. SunCalc. https://github.com/mourner/suncalc
#> Beale, C. S. (2026). FishDiveR: Classify Aquatic Animal Behaviours from Vertical Movement Data. R package version 1.6.0.9000.
#> Beale, C. S., et al. (2026). FishDiveR: wavelet analyses and machine learning provide robust classification of animal behaviour from time-depth data. Movement Ecology, 14, 8. https://doi.org/10.1186/s40462-025-00622-w
#> Hartigan, J. A., & Wong, M. A. (1979). Algorithm AS 136: A K-means clustering algorithm. Journal of the Royal Statistical Society Series C, 28, 100-108.
#> R Core Team (2026). R: A Language and Environment for Statistical Computing. R Foundation for Statistical Computing, Vienna, Austria.
#> Roesch, A., & Schmidbauer, H. (2018). WaveletComp: Computational Wavelet Analysis. R package version 1.1.
# }
```
