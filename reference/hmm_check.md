# Check the clusters with a hidden Markov model

`hmm_check` fits a hidden Markov model with as many states as clusters
to the data k-means clustered, and compares its states with the
clusters: a check that the behaviours k-means found aren't an artefact
of treating each day as independent.

## Usage

``` r
hmm_check(
  kmeans_result,
  kmeans_data,
  variance = 0.9,
  min_sd = 0.1,
  max_iter = 500,
  tol = 1e-06,
  output = FALSE,
  output_folder = NULL
)
```

## Arguments

- kmeans_result:

  The result of
  [`k_clustering()`](https://calvinsbeale.github.io/FishDiveR/reference/k_clustering.md).

- kmeans_data:

  The data clustered, from
  [`combine_data()`](https://calvinsbeale.github.io/FishDiveR/reference/combine_data.md).

- variance:

  The share of the variance of the standardised data the principal
  components kept must explain (default 0.9).

- min_sd:

  Each state's least standard deviation of each component, as a share of
  the component's overall standard deviation (default 0.1).

- max_iter:

  The most iterations of the EM algorithm (default 500).

- tol:

  The EM algorithm stops when the log-likelihood rises by less than this
  (default 1e-6, relative).

- output:

  Logical. If TRUE, each day's state is saved as 'HMM_states_k=k.csv'
  and the agreement as 'HMM_check_k=k.csv' in `output_folder`. Defaults
  to FALSE.

- output_folder:

  The folder to save the csv files in, if `output = TRUE`.

## Value

A list of:

- days: one row per day: 'tag_ID', 'date_only', 'sequence', 'cluster',
  'state' (the HMM's most likely state), 'agree' (whether the state is
  the cluster's counterpart) and 'probability' (the chance of that state
  given all the data).

- clusters: one row per cluster: 'cluster', 'days', 'agree' (the
  percentage of its days in its state), 'state_days' (the days in its
  state), 'stay_kmeans' (the chance a day of the cluster is followed by
  another, from the clusters) and 'stay_hmm' (from the HMM's
  transitions), and 'duration_hmm' (the HMM's mean days in the state, 1
  / (1 - stay_hmm)); NA for a state no day is expected to follow.

- transitions: the HMM's chance of each state (columns) on the day after
  each state (rows).

- summary: one row: 'days', 'tags', 'sequences', 'components',
  'variance' (explained by them), 'agree' (\\ 'loglik_hmm', 'bic_hmm',
  'loglik_mixture', 'bic_mixture', 'iterations' and 'converged'.

- settings: k, variance, min_sd, max_iter, tol and standardise.

## Details

K-means treats each day on its own, but an animal's behaviour on one day
depends on the day before: it tends to stay in a behaviour for several
days. A hidden Markov model (HMM; Langrock et al. 2012) allows for this:
each day is in one of k hidden states, each with its own distribution of
the daily data, and the chance of each state depends on the state the
day before. If the HMM's states are much the same days as the clusters,
the clusters don't depend on treating days as independent.

The data are those k-means clustered: the numeric columns of
`kmeans_data`, standardised as k-means standardised them. These columns
are often strongly correlated (the daily depth statistics and the
principal component scores made from them), so they are turned into
their principal components, which are uncorrelated, and the first ones
explaining `variance` of the variance kept. Each state has a normal
distribution for each of these, independent within the state, with a
standard deviation of at least `min_sd` times the component's overall
standard deviation, so a state can't shrink onto a few identical days.

Each tag's days are a sequence, broken where days are missing. The model
is fitted by the EM (Baum-Welch) algorithm, starting from the clusters:
each state's means and standard deviations those of a cluster, and the
chances of moving between states those between the clusters on
consecutive days. So state j starts as cluster j and, unless the data
pull it elsewhere, stays its counterpart. Each day's most likely state
comes from the Viterbi algorithm. The same distributions are also fitted
without the dependence between days (an independent mixture), and the
two compared by the Bayesian information criterion (BIC): a lower BIC
for the HMM shows the behaviours persist from day to day more than
chance.

The agreement is the percentage of days whose state is their cluster's
counterpart, and the adjusted Rand index (Hubert and Arabie 1985), which
doesn't depend on the states' labels: 1 for the same groups of days,
about 0 for groups no more alike than chance. With few days, the model
has little to go on, and a state may merge with another.

## References

Langrock, R., King, R., Matthiopoulos, J., Thomas, L., Fortin, D., &
Morales, J. M. (2012). Flexible and practical modeling of animal
telemetry data: hidden Markov models and extensions. Ecology, 93,
2336-2342.

Hubert, L., & Arabie, P. (1985). Comparing partitions. Journal of
Classification, 2, 193-218.

## See also

[`plot_hmm_check()`](https://calvinsbeale.github.io/FishDiveR/reference/plot_hmm_check.md)
to plot it.

## Examples

``` r
filepath <- system.file("extdata", package = "FishDiveR")
kmeans_data <- readRDS(file.path(filepath, "data/5_k-means/combined_stats.rds"))
kmeans_result <- readRDS(file.path(filepath, "data/5_k-means/kmeans_result.rds"))
check <- hmm_check(kmeans_result, kmeans_data)
check$summary
#>   days tags sequences components variance agree adjusted_rand   loglik_hmm
#> 1   10    1         1          3 0.943014   100             1 -0.006384727
#>    bic_hmm loglik_mixture bic_mixture iterations converged
#> 1 89.81359      -4.688516    71.54683          3      TRUE
check$clusters
#>   cluster days agree state_days stay_kmeans stay_hmm duration_hmm
#> 1       1    2   100          2         0.5      0.5          2.0
#> 2       2    1   100          1          NA       NA           NA
#> 3       3    2   100          2         0.5      0.5          2.0
#> 4       4    5   100          5         0.6      0.6          2.5
```
