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
  shape_cutoffs = c(0.2, 0.5),
  wiggle_m = 1,
  min_shape_records = 10,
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

- shape_cutoffs:

  Two fractions of a dive's duration in its bottom phase: dives up to
  the first are V-shaped, up to the second U-shaped and above it square
  (default 0.2 and 0.5).

- wiggle_m:

  The smallest rise, and then fall, in metres in the bottom phase
  counted as a wiggle (default 1).

- min_shape_records:

  The fewest records a dive needs to be given a shape and its wiggles
  counted (default 10).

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
  surface_s (the surface interval after the dive), records (its number
  of records), shape ("V", "U" or "Square", or NA with too few records),
  wiggles (in its bottom phase, NA with too few records), and complete
  and gap (whether it is complete, and has records in a long gap).

- daily: one row per day (or window) analysed: tag_ID, date_only (and
  window), dive_count (complete dives without long gaps), dive_time_pct
  (the percentage of time deeper than `threshold`), and the median dive
  duration (min), maximum depth (m), bottom fraction, descent and ascent
  rates (m/s) and surface interval (min), and the longest and deepest
  dive; and of the dives with a shape, the percentage V-shaped
  (dive_v_pct), U-shaped (dive_u_pct) and square (dive_square_pct), the
  percentage with at least one wiggle (dive_wiggle_pct) and the mean
  number of wiggles a dive (dive_wiggles_mean).

- settings: threshold, bottom, min_duration_s, shape_cutoffs, wiggle_m,
  min_shape_records and interval_s.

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

Each dive's shape is set by the fraction of it spent in the bottom
phase, as in Wildlife Computers' Behavior Log: V-shaped up to the first
of `shape_cutoffs` (20\\ above it. Its wiggles are the times it rises
and then sinks again, each by at least `wiggle_m`, in its bottom phase:
small ups and downs at the bottom of a dive, which papers on seals,
seabirds and other divers often read as chasing prey. Dives with fewer
than `min_shape_records` records are too coarse to have a shape, and are
given none. The cut-offs match the Behavior Log's with the default
bottom phase (80\\ maximum depth); wiggles need depths measured to well
under `wiggle_m`. Shapes suggest behaviour rather than prove it: a flat
bottom can be resting on the seabed as well as feeding.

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
#>   ascent_rate surface_s records shape wiggles complete   gap
#> 1          NA        60       4  <NA>      NA    FALSE FALSE
#> 2          NA        60       2  <NA>      NA     TRUE FALSE
#> 3  0.03233333       180      10     V       0     TRUE FALSE
#> 4          NA       180       6  <NA>      NA     TRUE FALSE
#> 5  0.09333333        60       3  <NA>      NA     TRUE FALSE
#> 6  0.11833333        60       3  <NA>      NA     TRUE FALSE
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
#>    dive_surface_median_min dive_v_pct dive_u_pct dive_square_pct
#> 1                        2   40.00000    0.00000        60.00000
#> 2                       NA         NA         NA              NA
#> 3                       NA         NA         NA              NA
#> 4                        1    0.00000   25.00000        75.00000
#> 5                        2   14.28571   14.28571        71.42857
#> 6                        2   25.00000    0.00000        75.00000
#> 7                        2   11.11111   22.22222        66.66667
#> 8                        1   27.27273   36.36364        36.36364
#> 9                        1   15.00000   15.00000        70.00000
#> 10                       1    0.00000    0.00000       100.00000
#>    dive_wiggle_pct dive_wiggles_mean
#> 1         60.00000          45.80000
#> 2               NA                NA
#> 3               NA                NA
#> 4        100.00000          57.75000
#> 5         85.71429          31.71429
#> 6         75.00000          58.75000
#> 7         88.88889          39.33333
#> 8         72.72727          11.13636
#> 9         85.00000           9.75000
#> 10       100.00000          36.25000
```
