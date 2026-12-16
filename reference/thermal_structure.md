# Describe the water column from a tag's temperature records

`thermal_structure` builds a temperature profile of the water column for
each day (or window) from the depths and temperatures a tag recorded,
and measures the mixed layer depth, the thermocline and the temperatures
the animal experienced.

## Usage

``` r
thermal_structure(
  archive,
  tag_ID,
  bin_width = 2,
  min_records = 3,
  reference_depth = 10,
  delta_t = 0.5,
  min_gradient = 0.05,
  max_gap = 10,
  output = FALSE,
  output_folder = NULL,
  verbose = FALSE
)
```

## Arguments

- archive:

  An archive from
  [`import_tag_data()`](https://calvinsbeale.github.io/FishDiveR/reference/import_tag_data.md)
  with a 'temp' column, i.e. imported with `temp_col`.

- tag_ID:

  Unique tag identification number in a vector of characters. E.g.
  "123456"

- bin_width:

  Depth of each bin of the profiles, in metres (default 2).

- min_records:

  The fewest records a bin needs to be in a profile (default 3).

- reference_depth:

  Depth in metres whose temperature the mixed layer depth is measured
  from (default 10), deep enough to avoid daily surface warming.

- delta_t:

  Difference from the temperature at the reference depth that marks the
  bottom of the mixed layer, in degrees C (default 0.5).

- min_gradient:

  The least change in temperature with depth, in degrees C per metre,
  that counts as a thermocline (default 0.05).

- max_gap:

  The largest gap between the bins of a profile to interpolate across,
  in metres (default 10).

- output:

  Logical. If TRUE, the profiles are saved as 'thermal_profiles.csv',
  the daily values as 'thermal_stats.csv' and the settings as
  'thermal_settings.rds', in the tag's '3_Stats' folder in
  `output_folder`. Defaults to FALSE.

- output_folder:

  Output folder path. If `output = TRUE`, `output_folder` must be
  provided. Defaults to NULL.

- verbose:

  Logical. If TRUE, progress messages are shown. Defaults to FALSE.

## Value

A list of:

- profiles: one row per depth bin of each day's profile: tag_ID,
  date_only (and window), depth (the middle of the bin), temp (the
  median temperature) and records.

- daily: one row per day (or window) analysed: tag_ID, date_only (and
  window), thermal_mean_temp (the mean temperature the animal
  experienced), thermal_ref_temp (at the reference depth),
  thermal_deep_temp (at the deepest bin), thermal_mld (the mixed layer
  depth, m), thermal_thermocline_depth (m), thermal_gradient_max (the
  steepest change, degrees C per m), thermal_shallowest and
  thermal_deepest (the depths of the profile's shallowest and deepest
  bins, m) and thermal_largest_gap (the largest gap between its bins,
  m).

- settings: bin_width, min_records, reference_depth, delta_t,
  min_gradient, max_gap and interval_s.

## Details

Each day's records are put in depth bins `bin_width` metres deep, and
each bin with at least `min_records` records gets their median
temperature: the day's profile. The median of the records in a bin, from
descents and ascents alike, lessens the lag of the tag's temperature
sensor. Filled records (see
[`regularise_archive()`](https://calvinsbeale.github.io/FishDiveR/reference/regularise_archive.md))
are left out.

The temperature at `reference_depth` is read from the profile,
interpolated between bins; a profile starting less than one bin below
the reference depth uses its shallowest bin. The mixed layer depth is
the first depth below it where the temperature differs from it by at
least `delta_t` (e.g. de Boyer Montégut et al. 2004), interpolated
between bins. Differences either way count, so a layer of colder water
over warmer is found too.

The thermocline depth is the depth of the steepest change in temperature
between adjacent bins of the profile (midway between them), if that
change is at least `min_gradient` degrees C per metre; the steepest
change is reported whether or not it is.

A profile has gaps at depths the animal passed through too quickly to
record, as on a fast dive. Values are interpolated across gaps of up to
`max_gap` metres, but not larger ones: the mixed layer depth is NA if
the temperature changes by `delta_t` across a larger gap, and the
steepest change is measured only between bins closer than that. It is
also NA where the animal didn't go deep enough to leave the mixed layer,
or shallow enough to reach the reference depth. Each day's largest gap
is reported, to filter profiles by.

The profile only covers the depths the animal visited, so it describes
the water it was in, not the whole water column. The water column is
described, not clustered:
[`results_table()`](https://calvinsbeale.github.io/FishDiveR/reference/results_table.md)
and
[`results_report()`](https://calvinsbeale.github.io/FishDiveR/reference/results_report.md)
add its daily values to the clusters found from the wavelet and depth
statistics.

## References

de Boyer Montégut, C., Madec, G., Fischer, A. S., Lazar, A., & Iudicone,
D. (2004). Mixed layer depth over the global ocean: An examination of
profile data and a profile-based climatology. Journal of Geophysical
Research, 109, C12003.

## Examples

``` r
# An example archive with temperature: 25 degrees C above a thermocline
# at about 40 m, and 18 degrees C below it
filepath <- system.file("extdata", package = "FishDiveR")
archive_days <- readRDS(file.path(filepath, "data/archive_days.rds"))
archive_days$temp <- 18 + 3.5 * (1 - tanh((archive_days$depth - 40) / 8))
thermal <- thermal_structure(archive_days, tag_ID = "data")
thermal$daily
#>    tag_ID  date_only thermal_mean_temp thermal_ref_temp thermal_deep_temp
#> 1    data 2000-01-01          21.48456         24.99611          18.00000
#> 2    data 2000-01-02          24.99954               NA          24.99908
#> 3    data 2000-01-03          24.99954               NA          24.99902
#> 4    data 2000-01-04          21.49387         24.99591          18.00000
#> 5    data 2000-01-05          21.48513         24.99597          18.00000
#> 6    data 2000-01-06          21.49402         24.99591          18.00000
#> 7    data 2000-01-07          21.49441         24.99591          18.00000
#> 8    data 2000-01-08          20.56391         24.99593          18.00000
#> 9    data 2000-01-09          20.68184         24.99585          18.00000
#> 10   data 2000-01-10          19.17323         24.99584          18.00000
#>    thermal_mld thermal_thermocline_depth thermal_gradient_max
#> 1           NA                        NA         0.0193095407
#> 2           NA                        NA         0.0001705442
#> 3           NA                        NA         0.0001998670
#> 4           NA                        NA         0.0266423876
#> 5           NA                        NA         0.0120326198
#> 6           NA                        NA         0.0155434468
#> 7           NA                        NA         0.0316255084
#> 8     29.68595                        38         0.4215015307
#> 9     29.64954                        42         0.4810889769
#> 10          NA                        NA         0.0121995608
#>    thermal_shallowest thermal_deepest thermal_largest_gap
#> 1                   1             257                 192
#> 2                   1               5                   0
#> 3                   1               5                   0
#> 4                   1             233                 158
#> 5                   1             247                 190
#> 6                   1             209                 152
#> 7                   1             211                 156
#> 8                   1             153                   4
#> 9                   1             157                   6
#> 10                  7             157                 106
```
