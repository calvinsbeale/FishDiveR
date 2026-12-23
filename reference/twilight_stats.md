# Depth and movement at dawn and dusk, and diel vertical migration

`twilight_stats` describes each day's dawn and dusk: the mean depth and
vertical speed at night, at dawn, in the day and at dusk, how far the
animal's depth changes across each dawn and dusk, and when that change
happens, relative to sunrise and sunset. It also gives each day's type
of diel vertical migration: normal (deeper by day), reverse (deeper by
night) or none.

## Usage

``` r
twilight_stats(
  archive,
  tag_ID,
  GPS = NULL,
  sunrise_time = NULL,
  sunset_time = NULL,
  twilight = "civil",
  twilight_minutes = 30,
  span_hours = 1,
  min_change = 10,
  min_records = 3,
  dvm_bin_minutes = 60,
  dvm_min_difference = 10,
  dvm_alpha = 0.05,
  dvm_min_bins = 3,
  output = FALSE,
  output_folder = NULL,
  verbose = FALSE
)
```

## Arguments

- archive:

  An archive from
  [`import_tag_data()`](https://calvinsbeale.github.io/FishDiveR/reference/import_tag_data.md).

- tag_ID:

  Unique tag identification number in a vector of characters. E.g.
  "123456"

- GPS:

  The path of a GPS csv file with a position for each day, as for
  [`create_depth_stats()`](https://calvinsbeale.github.io/FishDiveR/reference/create_depth_stats.md),
  or a data frame of 'date', 'lat' and 'lon'. Days missing from it are
  filled along a straight line between the positions either side (see
  [`read_gps()`](https://calvinsbeale.github.io/FishDiveR/reference/read_gps.md)).

- sunrise_time, sunset_time:

  Instead of a GPS file, fixed times of sunrise and sunset in the tag's
  time zone, e.g. "06:00:00" and "18:00:00".

- twilight:

  With a GPS file, when dawn starts and dusk ends: "civil" (the
  default), "nautical" or "astronomical" twilight, when the sun is 6, 12
  or 18 degrees below the horizon.

- twilight_minutes:

  With fixed times, the length of dawn and dusk in minutes (default 30).

- span_hours:

  Hours before and after each dawn and dusk to compare the mean depth
  over (default 1).

- min_change:

  The smallest change in depth across a dawn or dusk, in metres, to time
  (default 10).

- min_records:

  The fewest records a period, span or bin needs (default 3).

- dvm_bin_minutes:

  The length of the bins of records compared between the day and the
  night, in minutes (default 60).

- dvm_min_difference:

  The smallest difference in depth between the day and the night for a
  day to be a normal or reverse migration, in metres (default 10).

- dvm_alpha:

  The p-value below which the day and the night differ (default 0.05).

- dvm_min_bins:

  The fewest bins in the day and in the night for a day to have a type
  (default 3).

- output:

  Logical. If TRUE, the daily values are saved as 'twilight_stats.csv',
  the depth around each dawn and dusk as 'twilight_around.csv' and the
  settings as 'twilight_settings.rds', in the tag's '3_Stats' folder in
  `output_folder`. Defaults to FALSE.

- output_folder:

  Output folder path. If `output = TRUE`, `output_folder` must be
  provided. Defaults to NULL.

- verbose:

  Logical. If TRUE, progress messages are shown. Defaults to FALSE.

## Value

A list of:

- daily: one row per day analysed: tag_ID, date_only, the mean depth (m)
  of each period (twilight_night_depth, twilight_dawn_depth,
  twilight_day_depth and twilight_dusk_depth), their mean absolute
  vertical speed (m/s; twilight_night_vv and so on), the length of dawn
  and dusk (minutes; twilight_dawn_length and twilight_dusk_length), the
  change in depth across each (m, positive deeper; twilight_dawn_change
  and twilight_dusk_change) and its timing (minutes from sunrise or
  sunset; twilight_dawn_time and twilight_dusk_time), and the diel
  vertical migration: the difference in depth between the day and the
  night (m, positive deeper by day; dvm_difference), its p-value (dvm_p)
  and the type (dvm_type: "normal", "reverse" or "none").

- around: the mean depth in 10-minute bins (or bins of the sampling
  interval, if longer) around each dawn and dusk, for
  [`plot_twilight()`](https://calvinsbeale.github.io/FishDiveR/reference/plot_twilight.md):
  tag_ID, date_only, event ("dawn" or "dusk"), minutes (the middle of
  the bin, from sunrise or sunset), depth and records.

- settings: the settings used, with interval_s.

## Details

Dawn runs from the start of twilight to sunrise, and dusk from sunset to
the end of twilight. With a GPS file, they come from the sun's position
at each day's position: `twilight` sets how far below the horizon the
sun is when twilight starts and ends ("civil", 6 degrees, "nautical",
12, or "astronomical", 18). With fixed sunrise and sunset times instead,
dawn is the `twilight_minutes` before sunrise and dusk the
`twilight_minutes` after sunset. Each record is in the night, dawn, day
or dusk of its local date, in the tag's time zone. Where the sun doesn't
rise, set or reach the twilight's height, as near the poles, the date
has no dawn and dusk.

For each day, the mean depth and the mean absolute vertical speed
(between consecutive records) of each period are calculated from the
real records: filled records and long gaps (see
[`regularise_archive()`](https://calvinsbeale.github.io/FishDiveR/reference/regularise_archive.md))
are left out. A period with fewer than `min_records` records is NA.

The change across each dawn is the mean depth in the `span_hours` after
sunrise minus that in the `span_hours` before dawn starts, so a positive
change is a descent. The change across each dusk is the mean depth in
the `span_hours` after dusk ends minus that in the `span_hours` before
sunset. Where the change is at least `min_change` metres either way, its
timing is when the depth (after a running median of 3 records) first
passes halfway between the two means, in minutes from sunrise (for dawn)
or sunset (for dusk): negative before it, positive after. The timing is
NA if the depth was already past halfway at the start of the time looked
at, or crossed it in a gap.

**Diel vertical migration.** Each day's real records in the day (sunrise
to sunset) and at night (from the end of dusk to the start of dawn),
leaving out dawn and dusk, are averaged in bins of `dvm_bin_minutes`
(each with at least `min_records` records). Consecutive records are far
from independent, so the bins, not the records, are compared: by a
Wilcoxon rank-sum test of the day's bins against the night's.
'dvm_difference' is the median depth of the day's bins minus that of the
night's, so it is positive when the animal is deeper by day. The day's
type is "normal" where the day is deeper by at least
`dvm_min_difference` metres and p is below `dvm_alpha`, "reverse" where
the night is deeper by as much, and "none" otherwise; it is NA with
fewer than `dvm_min_bins` bins in the day or the night. A day in which
the animal moves between depths within the day and the night alike can
have a large difference by chance, and one migrating only part of the
way can be "none", so the difference is worth looking at as well as the
type. Hourly bins are still not fully independent, so p is a guide
rather than an exact test.

A dawn or dusk belongs to the day whose records include its sunrise or
sunset, so this works with days from noon to noon or in solar time, but
not with windows (see
[`import_tag_data()`](https://calvinsbeale.github.io/FishDiveR/reference/import_tag_data.md)'s
`window`). Twilight lasts about 20 to 70 minutes at civil twilight,
depending on the latitude and the season, so records every 5 minutes
give only a few records in each, and the timing can be no more precise
than the sampling interval.

Dawn and dusk are described, not clustered:
[`results_table()`](https://calvinsbeale.github.io/FishDiveR/reference/results_table.md)
and
[`results_report()`](https://calvinsbeale.github.io/FishDiveR/reference/results_report.md)
add each day's values to the clusters found from the wavelet and depth
statistics.

## Examples

``` r
filepath <- system.file("extdata", package = "FishDiveR")
archive_days <- readRDS(file.path(filepath, "data/archive_days.rds"))
gps <- file.path(filepath, "data/GPS.csv")
twilight <- twilight_stats(archive_days, tag_ID = "data", GPS = gps)
head(twilight$daily)
#>   tag_ID  date_only twilight_night_depth twilight_dawn_depth twilight_day_depth
#> 1   data 2000-01-01             12.18530          11.2130435         234.919210
#> 2   data 2000-01-02              1.38593           0.9136364           1.327248
#> 3   data 2000-01-03              1.36823           1.4782609           1.386376
#> 4   data 2000-01-04             11.95688          12.4500000         203.922480
#> 5   data 2000-01-05             11.95250          10.7782609         225.470981
#> 6   data 2000-01-06             12.37700          11.9636364         190.390463
#>   twilight_dusk_depth twilight_night_vv twilight_dawn_vv twilight_day_vv
#> 1           13.634783        0.07688670       0.07739130      0.10431426
#> 2            1.352174        0.01712305       0.01492424      0.01722525
#> 3            1.613636        0.01699445       0.02500000      0.01605359
#> 4           12.569565        0.07916036       0.05522727      0.10695731
#> 5           12.654545        0.07507060       0.07398551      0.10899410
#> 6           11.339130        0.08303580       0.07643939      0.10235241
#>   twilight_dusk_vv twilight_dawn_length twilight_dusk_length
#> 1       0.09159420             22.50000             22.51667
#> 2       0.01528986             22.50000             22.50000
#> 3       0.01863636             22.46667             22.48333
#> 4       0.12521739             22.45000             22.46667
#> 5       0.09000000             22.43333             22.43333
#> 6       0.08094203             22.43333             22.41667
#>   twilight_dawn_change twilight_dusk_change twilight_dawn_time
#> 1          207.0933333         -187.7650000          2.1746465
#> 2           -0.2366667            0.0150000                 NA
#> 3           -0.3300000           -0.2116667                 NA
#> 4          206.8633333         -143.3483333          0.8025294
#> 5          206.5116667         -164.8650000          0.2883485
#> 6          182.1700000         -133.6900000         -0.2327680
#>   twilight_dusk_time dvm_difference        dvm_p dvm_type
#> 1          -11.64940   229.68633333 2.492869e-05   normal
#> 2                 NA    -0.06916667 3.410678e-01     none
#> 3                 NA     0.07333333 1.000000e+00     none
#> 4          -13.14176   190.91250000 2.492869e-05   normal
#> 5          -13.41003   216.35916667 2.492869e-05   normal
#> 6          -14.04452   181.96166667 2.492869e-05   normal
```
