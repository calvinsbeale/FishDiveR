# Plot a tag's depth record with the periods found by check_tag_fate()

Each hour's range of depths, coloured by its median temperature if the
tag has temperature, with the periods found by
[`check_tag_fate()`](https://calvinsbeale.github.io/FishDiveR/reference/check_tag_fate.md)
shaded.

## Usage

``` r
plot_tag_fate(fate)
```

## Arguments

- fate:

  The result of
  [`check_tag_fate()`](https://calvinsbeale.github.io/FishDiveR/reference/check_tag_fate.md).

## Value

A ggplot object.

## Examples

``` r
filepath <- system.file("extdata", package = "FishDiveR")
archive_days <- readRDS(file.path(filepath, "data/archive_days.rds"))
plot_tag_fate(check_tag_fate(archive_days, tag_ID = "data"))

```
