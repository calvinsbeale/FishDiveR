# Compare two clusterings of the same days

`compare_clusters` matches the cluster numbers of one clustering to
those of a reference, and measures how well they agree. K-means numbers
its clusters at random, so the same behaviour can be cluster 1 in one
run and cluster 3 in another. Each cluster is matched to the reference
cluster that gives the highest total F1 score over all clusters (as in
Beale et al. 2026), found exactly with the Hungarian algorithm.

## Usage

``` r
compare_clusters(reference, clusters)
```

## Arguments

- reference:

  The reference clustering: a k-means result from
  [`k_clustering()`](https://calvinsbeale.github.io/FishDiveR/reference/k_clustering.md),
  or a vector of cluster numbers.

- clusters:

  The clustering to compare: a k-means result, or a vector of cluster
  numbers for the same days. K-means results are matched by tag and date
  where both have them, so days left out of one are left out.

## Value

A list of class 'cluster_comparison':

- 'mapping' the reference cluster matched to each cluster of `clusters`
  (named by its own number)

- 'clusters' the cluster numbers of `clusters`, renumbered to match the
  reference

- 'confusion' the table of days in each reference cluster (rows) and
  renumbered cluster (columns)

- 'f1' the F1 score of each reference cluster

- 'accuracy', 'macro_f1' (the mean F1 score) and 'adjusted_rand'

- 'days' the number of days compared

## Details

Use it to compare any two clusterings of the same days, e.g. k-means on
records thinned to a coarser sampling interval with
[`thin_archive()`](https://calvinsbeale.github.io/FishDiveR/reference/thin_archive.md)
against the full records, or two values of k.

The F1 score of a cluster is the harmonic mean of its precision and
recall against the matched reference cluster: 1 when they hold exactly
the same days, 0 when they share none. Accuracy is the proportion of
days in the matched cluster. The adjusted Rand index (Hubert and Arabie
1985) needs no matching: 1 for the same clusters, about 0 for chance
agreement.

## Examples

``` r
reference <- c(1, 1, 1, 2, 2, 2, 3, 3, 3)
# The same clusters, numbered differently, with one day moved
other <- c(2, 2, 2, 3, 3, 1, 1, 1, 1)
cmp <- compare_clusters(reference, other)
cmp$mapping
#> 1 2 3 
#> 3 1 2 
cmp$f1
#>         1         2         3 
#> 1.0000000 0.8000000 0.8571429 
cmp
#> Comparison of two clusterings of 9 days
#> Matched clusters (cluster = reference cluster): 1 = 3, 2 = 1, 3 = 2
#> F1 score of each reference cluster: 1: 1.000, 2: 0.800, 3: 0.857
#> Accuracy 0.889, mean F1 0.886, adjusted Rand index 0.643
```
