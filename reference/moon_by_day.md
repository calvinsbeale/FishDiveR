# The moon on each day of a tag

`moon_by_day` gives the moon's illumination and phase on each day (or
window) of an archive, and, from daily positions, the percentage of the
night when the moon was above the horizon.
[`results_table()`](https://calvinsbeale.github.io/FishDiveR/reference/results_table.md)
adds them to the results, to compare the clusters with the moon. The
moon is not clustered.

## Usage

``` r
moon_by_day(archive, GPS = NULL)
```

## Arguments

- archive:

  An archive from
  [`import_tag_data()`](https://calvinsbeale.github.io/FishDiveR/reference/import_tag_data.md)
  (archive_days.rds).

- GPS:

  Optional. A GPS csv file of daily positions, or a data frame of
  'date', 'lat' and 'lon', as for
  [`create_depth_stats()`](https://calvinsbeale.github.io/FishDiveR/reference/create_depth_stats.md).
  Missing days are filled along a straight line between the positions
  either side (see
  [`read_gps()`](https://calvinsbeale.github.io/FishDiveR/reference/read_gps.md)).

## Value

A data frame with a row per day (or window): 'date_only', 'window' (for
windows), 'moon_illumination', 'moon_phase' and 'moon_phase_name' (see
[`moon_phase()`](https://calvinsbeale.github.io/FishDiveR/reference/moon_phase.md)),
and with a GPS file 'moon_up_night_pct': the percentage of the night
when the moon was up.

## Details

Each day (or window) runs from its first record to the end of its last.
The illumination and phase are those at its middle (see
[`moon_phase()`](https://calvinsbeale.github.io/FishDiveR/reference/moon_phase.md)).

With a GPS file, the sun's and the moon's heights are worked out every
10 minutes of the day (or window) at the day's position. The night is
when the sun's centre is below the horizon, from sunset to sunrise
(0.833 degrees below, allowing for refraction and the sun's size), and
the moon is up when its centre is above the horizon (allowing for
refraction). A day (or window) with no night, such as a day window or a
day of midnight sun, has no value.

## Examples

``` r
filepath <- system.file("extdata", package = "FishDiveR")
archive <- readRDS(file.path(filepath, "data/archive_days.rds"))
moon <- moon_by_day(archive, GPS = file.path(filepath, "data/GPS.csv"))
head(moon)
#>    date_only moon_illumination moon_phase moon_phase_name moon_up_night_pct
#> 1 2000-01-01       0.234231733  0.8391926 waning crescent         35.211268
#> 2 2000-01-02       0.158302982  0.8697484 waning crescent         29.577465
#> 3 2000-01-03       0.095721938  0.8998753 waning crescent         23.943662
#> 4 2000-01-04       0.047897109  0.9297681 waning crescent         16.901408
#> 5 2000-01-05       0.016023795  0.9595983        new moon          9.859155
#> 6 2000-01-06       0.001165124  0.9891327        new moon          4.225352
```
