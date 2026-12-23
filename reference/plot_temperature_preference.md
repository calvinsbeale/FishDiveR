# Plot temperature preference

`plot_temperature_preference` plots the selection ratio of each
temperature class from
[`temperature_preference()`](https://calvinsbeale.github.io/FishDiveR/reference/temperature_preference.md),
with its confidence interval, for each tag or cluster: above the dashed
line at 1, the animal spent more time at that temperature than the water
column offered.

## Usage

``` r
plot_temperature_preference(preference)
```

## Arguments

- preference:

  The result of
  [`temperature_preference()`](https://calvinsbeale.github.io/FishDiveR/reference/temperature_preference.md).

## Value

A ggplot object.

## Examples

``` r
filepath <- system.file("extdata", package = "FishDiveR")
archive_days <- readRDS(file.path(filepath, "data/archive_days.rds"))
archive_days$temp <- 18 + 3.5 * (1 - tanh((archive_days$depth - 40) / 8))
thermal <- thermal_structure(archive_days, tag_ID = "data")
preference <- temperature_preference(thermal, class_width = 2, n_boot = 199, seed = 1)
plot_temperature_preference(preference)
```
