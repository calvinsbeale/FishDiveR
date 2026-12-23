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
  groups = TRUE,
  changes = TRUE,
  preference = TRUE,
  hmm = TRUE,
  sample_size = TRUE,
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

- groups:

  Logical. If TRUE (the default), the differences between groups of tags
  (see
  [`compare_groups()`](https://calvinsbeale.github.io/FishDiveR/reference/compare_groups.md))
  are described, for each grouping in 'tag_groups.csv' in `data_folder`
  with at least 2 groups.

- changes:

  If TRUE (the default), the change points in each tag's behaviour (see
  [`change_points()`](https://calvinsbeale.github.io/FishDiveR/reference/change_points.md))
  are described, for days rather than windows, with its default
  settings; or a list of its `penalty` and `min_days`, e.g.
  `list(penalty = 2)`; or FALSE to leave them out.

- preference:

  If TRUE (the default), the temperature preference (see
  [`temperature_preference()`](https://calvinsbeale.github.io/FishDiveR/reference/temperature_preference.md))
  is described, for tags with a water column, with its default class
  width; or a list of its `class_width`, e.g. `list(class_width = 2)`;
  or FALSE to leave it out.

- hmm:

  Logical. If TRUE (the default), the check of the clusters with a
  hidden Markov model (see
  [`hmm_check()`](https://calvinsbeale.github.io/FishDiveR/reference/hmm_check.md))
  is described, with its results, for k-means results of days.

- sample_size:

  If TRUE (the default), the days and tags needed to describe the time
  budgets (see
  [`sample_size()`](https://calvinsbeale.github.io/FishDiveR/reference/sample_size.md))
  are described, with its default target; or a list of its `target`,
  e.g. `list(target = 0.8)`; or FALSE to leave them out.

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
#> Depth records of 1 tag were analysed with the FishDiveR package (1.6.0.9000; Beale et al. 2026) in R (R Core Team 2026). A continuous wavelet transform (Morlet wavelet; WaveletComp, Roesch and Schmidbauer 2018) of each record was computed for periods from 5 min to 24 h, with 12 suboctaves. The wavelet power, amplitude and phase were summarised for each period and day, leaving out the power within the cone of influence of long gaps. Principal component analysis of the standardised daily wavelet statistics (mean amplitude, mean power, power variance at each period) kept 3 principal components, explaining 91.7% of the variance. The principal component scores and depth statistics of 10 days were standardised and clustered by k-means (Hartigan and Wong 1979) into 4 clusters. As a check on the clusters, a hidden Markov model (Langrock et al. 2012) with as many states as clusters was fitted to the principal components of the standardised data clustered that explained 90% of their variance, each state with an independent normal distribution for each, each tag's days a sequence broken where days were missing. It was fitted by the EM algorithm from the clusters, each day's most likely state found by the Viterbi algorithm, and the states compared with the clusters by the percentage of days in their cluster's state and the adjusted Rand index (Hubert and Arabie 1985). The model was compared with an independent mixture of the same distributions by the Bayesian information criterion. The states agreed with the clusters on 100% of days (adjusted Rand index 1.00), and the BIC did not favour the model with dependence between days (89.8 against 71.5). The days needed to describe each tag's time budget (the percentage of its days in each cluster) were found by comparing every block of consecutive days with the whole record by the proportional similarity index (PSi; Bolnick et al. 2002): the shortest block whose mean PSi reached 0.9, and whose 5% quantile did. The sequence of clusters was described by the transitions between clusters on consecutive days, the chance of the same cluster on the next day compared with that expected if days were independent (the cluster's share of all days following another), and runs of consecutive days in the same cluster. A day without a cluster ended a run, and runs at the ends of a record or next to such a day were left out of the mean run length, as they may have been longer. Lasting changes in each tag's behaviour were found as changes in the mean of the daily mean, standard deviation and maximum depth, mean absolute vertical speed and proportion of time near the surface, each scaled by its day-to-day noise (the median absolute difference between consecutive days, as a standard deviation), by pruned exact linear time search (PELT; Killick et al. 2012), minimising the squared differences from each segment's means plus a penalty of (p + 1) log(n) for each change, for p statistics and n days (the Bayesian information criterion), with segments of at least 5 days. The moon's illumination (the fraction of its disc lit) and phase at the middle of each day were calculated as in SunCalc (Agafonkin), with phases named from eight equal parts of the lunar cycle. The moon was not clustered: it describes the clusters.
#> 
#> References
#> Agafonkin, V. SunCalc. https://github.com/mourner/suncalc
#> Beale, C. S. (2026). FishDiveR: Classify Aquatic Animal Behaviours from Vertical Movement Data. R package version 1.6.0.9000.
#> Beale, C. S., et al. (2026). FishDiveR: wavelet analyses and machine learning provide robust classification of animal behaviour from time-depth data. Movement Ecology, 14, 8. https://doi.org/10.1186/s40462-025-00622-w
#> Bolnick, D. I., Yang, L. H., Fordyce, J. A., Davis, J. M., & Svanbäck, R. (2002). Measuring individual-level resource specialization. Ecology, 83, 2936-2941.
#> Hartigan, J. A., & Wong, M. A. (1979). Algorithm AS 136: A K-means clustering algorithm. Journal of the Royal Statistical Society Series C, 28, 100-108.
#> Hubert, L., & Arabie, P. (1985). Comparing partitions. Journal of Classification, 2, 193-218.
#> Killick, R., Fearnhead, P., & Eckley, I. A. (2012). Optimal detection of changepoints with a linear computational cost. Journal of the American Statistical Association, 107, 1590-1598.
#> Langrock, R., King, R., Matthiopoulos, J., Thomas, L., Fortin, D., & Morales, J. M. (2012). Flexible and practical modeling of animal telemetry data: hidden Markov models and extensions. Ecology, 93, 2336-2342.
#> R Core Team (2026). R: A Language and Environment for Statistical Computing. R Foundation for Statistical Computing, Vienna, Austria.
#> Roesch, A., & Schmidbauer, H. (2018). WaveletComp: Computational Wavelet Analysis. R package version 1.1.
# }
```
