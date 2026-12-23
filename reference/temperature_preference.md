# Temperature preference

`temperature_preference` measures whether the animal spent more or less
time at each temperature than the water column it moved through offered,
by Manly's selection ratios, for each tag or for the days of each
cluster.

## Usage

``` r
temperature_preference(
  thermal,
  results = NULL,
  by = c("tag", "cluster"),
  class_width = 1,
  n_boot = 999,
  alpha = 0.05,
  min_days = 5,
  seed = NULL,
  output = FALSE,
  output_folder = NULL
)
```

## Arguments

- thermal:

  The result of
  [`thermal_structure()`](https://calvinsbeale.github.io/FishDiveR/reference/thermal_structure.md)
  for a tag, or a list of them for several tags.

- results:

  Optional. A results table from
  [`results_table()`](https://calvinsbeale.github.io/FishDiveR/reference/results_table.md),
  with 'tag_ID', 'date_only' and 'cluster', for `by = "cluster"`.

- by:

  "tag" (the default), for each tag and, with more than one, all tags
  together; or "cluster", for the days of each cluster, all tags
  together.

- class_width:

  The width of the temperature classes, in degrees C (default 1).

- n_boot:

  The number of resamples for the confidence intervals (default 999).

- alpha:

  The error rate of the intervals, before the Bonferroni correction for
  the number of classes (default 0.05).

- min_days:

  The fewest days a group needs for confidence intervals (default 5);
  groups with fewer get the ratios without intervals or a preference.

- seed:

  Optional. A seed for the resampling, for the same intervals every
  time.

- output:

  Logical. If TRUE, the selection ratios are saved as
  'Temperature_preference_by_tag.csv' (or '\_by_cluster') in
  `output_folder`. Defaults to FALSE.

- output_folder:

  The folder to save the csv file in, if `output = TRUE`.

## Value

A list of:

- selection: one row per group and temperature class: 'group' (the tag,
  "All tags" or the cluster), 'class' (its lowest temperature),
  'temperature' (e.g. "18 to 19"), 'available' and 'used' (the
  percentages of the water available and of the time in the class),
  'ratio' (the selection ratio), 'lower' and 'upper' (its confidence
  interval), 'B' (the standardised ratio) and 'preference' ("selected",
  "avoided" or "none"; NA for groups with fewer than `min_days` days).

- groups: one row per group: 'group', 'tags', 'days', and 'resampled'
  ("days" or "tags and days").

- settings: by, class_width, n_boot, alpha, min_days, seed and the
  interval's Bonferroni-corrected coverage.

## Details

Each day's temperature profile from
[`thermal_structure()`](https://calvinsbeale.github.io/FishDiveR/reference/thermal_structure.md)
gives the water available to the animal: its depth bins from the
shallowest to the deepest it reached that day, each counted once, with
gaps of up to the profile's `max_gap` filled by interpolation. Its use
is the time it spent in each bin (its records). Both are put in
temperature classes `class_width` degrees wide, by each bin's median
temperature, and each day's proportions of use and availability in each
class found. Across days, and then across tags, each day and each tag
counts equally.

A class's selection ratio is its proportion of use divided by its
proportion of availability (Manly et al. 2002): above 1, the animal
spent more time at that temperature than the water column offered, below
1 less. The standardised ratios (B) sum to 1 across the classes, and
give the chance a class would be chosen were all equally available.
Consecutive records aren't independent, so the confidence intervals come
from resampling days (and, with at least 5 tags, tags then their days),
with a Bonferroni correction for the number of classes. A class is
"selected" where its interval is above 1 and "avoided" where it is below
1.

The water available is only what the animal reached each day, as the
profile covers only the depths it visited: the ratios show which of
those temperatures it spent its time at, not whether it avoided water it
never reached. Time at a temperature is also time at a depth, so a
preference may be for the depth, its light or its prey, rather than the
temperature itself. Classes rarely available have wide intervals.

## References

Manly, B. F. J., McDonald, L. L., Thomas, D. L., McDonald, T. L., &
Erickson, W. P. (2002). Resource selection by animals: statistical
design and analysis for field studies (2nd ed.). Kluwer Academic
Publishers.

## See also

[`plot_temperature_preference()`](https://calvinsbeale.github.io/FishDiveR/reference/plot_temperature_preference.md)
to plot them.

## Examples

``` r
# An example archive with temperature: 25 degrees C above a thermocline
# at about 40 m, and 18 degrees C below it
filepath <- system.file("extdata", package = "FishDiveR")
archive_days <- readRDS(file.path(filepath, "data/archive_days.rds"))
archive_days$temp <- 18 + 3.5 * (1 - tanh((archive_days$depth - 40) / 8))
thermal <- thermal_structure(archive_days, tag_ID = "data")
preference <- temperature_preference(thermal, class_width = 2, n_boot = 199, seed = 1)
preference$selection
#>   group class temperature  available      used     ratio     lower    upper
#> 1  data    18    18 to 20 51.5116361 44.686780 0.8675085 0.7776218 1.065331
#> 2  data    20    20 to 22  0.7693572  1.324130 1.7210858 1.6587908 1.784999
#> 3  data    22    22 to 24  0.6394871  1.311164 2.0503364 1.7925643 2.226648
#> 4  data    24    24 to 26 47.0795195 52.677926 1.1189138 0.9232123 1.317597
#>           B preference
#> 1 0.1506655       none
#> 2 0.2989115   selected
#> 3 0.3560944   selected
#> 4 0.1943286       none
```
