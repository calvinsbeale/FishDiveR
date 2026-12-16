# Find the dives of a depth record

`find_dives` finds each dive of an imported depth record, measures it,
and summarises the dives of each day.

## Usage

``` r
find_dives(
  archive,
  tag_ID,
  threshold = 5,
  bottom = 0.8,
  min_duration_s = NULL,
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

- threshold:

  Depth in metres a dive goes deeper than (default 5).

- bottom:

  The fraction of a dive's maximum depth from which its bottom phase
  starts (default 0.8).

- min_duration_s:

  The shortest dive kept, in seconds. NULL (the default) keeps dives of
  at least 2 records.

- output:

  Logical. If TRUE, the dives are saved as 'dives.csv', their daily
  summary as 'dive_stats.csv' and the settings as 'dive_settings.rds',
  in the tag's '3_Stats' folder in `output_folder`. Defaults to FALSE.

- output_folder:

  Output folder path. If `output = TRUE`, `output_folder` must be
  provided. Defaults to NULL.

- verbose:

  Logical. If TRUE, progress messages are shown. Defaults to FALSE.

## Value

A list of:

- dives: one row per dive: tag_ID, dive (its number), date_only (and
  window) of the day it starts in, start and end (times), duration_s,
  max_depth, mean_depth, bottom_s (bottom time), bottom_fraction (of the
  duration), descent_s, ascent_s, descent_rate and ascent_rate (m/s),
  surface_s (the surface interval after the dive), and complete and gap
  (whether it is complete, and has records in a long gap).

- daily: one row per day (or window) analysed: tag_ID, date_only (and
  window), dive_count (complete dives without long gaps), dive_time_pct
  (the percentage of time deeper than `threshold`), and the median dive
  duration (min), maximum depth (m), bottom fraction, descent and ascent
  rates (m/s) and surface interval (min), and the longest and deepest
  dive.

- settings: threshold, bottom, min_duration_s and interval_s.

## Details

A dive is a period deeper than `threshold`: it starts at the first
record deeper than it and ends at the last, and lasts from one to the
other, plus one sampling interval. Dives shorter than `min_duration_s`
are left out. Its bottom phase is from the first to the last record
deeper than `bottom` (by default 80\\ before it and the ascent after it,
and their rates are the change in depth over their time. The surface
interval is the time from the end of a dive to the start of the next.

Dives running into the start or end of the record are marked incomplete,
and those with records in gaps too long to fill (see
[`regularise_archive()`](https://calvinsbeale.github.io/FishDiveR/reference/regularise_archive.md))
are marked as such; both are listed, but left out of the daily
summaries, as is the surface interval before a dive that isn't complete.
Each dive belongs to the day (or window) it starts in.

Dives from the surface suit animals that return to it, such as
air-breathers, and fish that bask or feed near the surface. For animals
that stay deep, a deeper `threshold` finds excursions below that depth
instead. Correct the depths for any surface offset first (see
[`import_tag_data()`](https://calvinsbeale.github.io/FishDiveR/reference/import_tag_data.md)'s
`surface_offset`). Dives are measured, not clustered:
[`results_table()`](https://calvinsbeale.github.io/FishDiveR/reference/results_table.md)
and
[`results_report()`](https://calvinsbeale.github.io/FishDiveR/reference/results_report.md)
add their daily summaries to the clusters found from the wavelet and
depth statistics.

## Examples

``` r
filepath <- system.file("extdata", package = "FishDiveR")
archive_days <- readRDS(file.path(filepath, "data/archive_days.rds"))
dives <- find_dives(archive_days, tag_ID = "data", threshold = 10)
head(dives$dives)
#>   tag_ID dive  date_only               start                 end duration_s
#> 1   data    1 2000-01-01 2000-01-01 00:00:00 2000-01-01 00:03:00        240
#> 2   data    2 2000-01-01 2000-01-01 00:05:00 2000-01-01 00:06:00        120
#> 3   data    3 2000-01-01 2000-01-01 00:08:00 2000-01-01 00:17:00        600
#> 4   data    4 2000-01-01 2000-01-01 00:21:00 2000-01-01 00:26:00        360
#> 5   data    5 2000-01-01 2000-01-01 00:30:00 2000-01-01 00:32:00        180
#> 6   data    6 2000-01-01 2000-01-01 00:34:00 2000-01-01 00:36:00        180
#>   max_depth mean_depth bottom_s bottom_fraction descent_s ascent_s descent_rate
#> 1      16.5   14.00000      240       1.0000000         0        0           NA
#> 2      16.1   14.10000       60       0.5000000        60        0   0.06666667
#> 3      22.8   14.11000       60       0.1000000       240      300   0.03458333
#> 4      14.9   12.86667      360       1.0000000         0        0           NA
#> 5      18.5   16.06667      120       0.6666667         0       60           NA
#> 6      18.1   13.46667       60       0.3333333        60       60   0.11333333
#>   ascent_rate surface_s complete   gap
#> 1          NA        60    FALSE FALSE
#> 2          NA        60     TRUE FALSE
#> 3  0.03233333       180     TRUE FALSE
#> 4          NA       180     TRUE FALSE
#> 5  0.09333333        60     TRUE FALSE
#> 6  0.11833333        60     TRUE FALSE
dives$daily
#>    tag_ID  date_only dive_count dive_time_pct dive_duration_median_min
#> 1    data 2000-01-01        106      85.55556                        4
#> 2    data 2000-01-02          0       0.00000                       NA
#> 3    data 2000-01-03          0       0.00000                       NA
#> 4    data 2000-01-04        118      84.09722                        3
#> 5    data 2000-01-05        115      84.58333                        3
#> 6    data 2000-01-06        101      84.79167                        4
#> 7    data 2000-01-07        100      84.72222                        4
#> 8    data 2000-01-08         67      94.72222                        6
#> 9    data 2000-01-09         57      95.41667                        7
#> 10   data 2000-01-10          9      99.23611                       61
#>    dive_duration_max_min dive_depth_median dive_depth_max
#> 1                    725             17.30          262.2
#> 2                     NA                NA             NA
#> 3                     NA                NA             NA
#> 4                    727             17.15          238.3
#> 5                    723             17.30          252.5
#> 6                    737             17.20          210.2
#> 7                    727             17.00          217.0
#> 8                    736             50.70          181.3
#> 9                    419             49.40          161.6
#> 10                   343            141.80          146.8
#>    dive_bottom_fraction_median dive_descent_rate_median dive_ascent_rate_median
#> 1                    0.6666667               0.05166667              0.06416667
#> 2                           NA                       NA                      NA
#> 3                           NA                       NA                      NA
#> 4                    0.7750000               0.06500000              0.05500000
#> 5                    0.7500000               0.05750000              0.07500000
#> 6                    0.7500000               0.06166667              0.06000000
#> 7                    0.7386364               0.06666667              0.05166667
#> 8                    0.4666667               0.17458333              0.12777778
#> 9                    0.5405405               0.09083333              0.14750000
#> 10                   0.9230769               0.39333333              0.67527778
#>    dive_surface_median_min
#> 1                        2
#> 2                       NA
#> 3                       NA
#> 4                        1
#> 5                        2
#> 6                        2
#> 7                        2
#> 8                        1
#> 9                        1
#> 10                       1
```
