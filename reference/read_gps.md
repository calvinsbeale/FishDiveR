# Read a tag's daily GPS positions

`read_gps` reads and checks a csv file of one position per day, as used
by
[`create_depth_stats()`](https://calvinsbeale.github.io/FishDiveR/reference/create_depth_stats.md)
for sunrise and sunset times and by
[`import_tag_data()`](https://calvinsbeale.github.io/FishDiveR/reference/import_tag_data.md)
for local solar time.

## Usage

``` r
read_gps(GPS, fill = FALSE, max_gap_days = 7, verbose = FALSE)
```

## Arguments

- GPS:

  File path of the GPS csv file, or a data frame with the same columns.

- fill:

  Logical. If TRUE, fill gaps of up to `max_gap_days` days. Defaults to
  FALSE.

- max_gap_days:

  The longest gap, in days, to fill. Defaults to 7.

- verbose:

  Logical. If TRUE, progress messages are shown. Defaults to FALSE.

## Value

A data frame of 'date' (Date), 'lat', 'lon' and 'filled' (TRUE for
positions filled in a gap), one row per day from the first date to the
last. An attribute 'gaps' lists the gaps filled: their first and last
missing date, number of days, distance (km) and average speed (m/s).

## Details

The file needs a date column ('date') and latitude ('lat' or 'latitude')
and longitude ('lon' or 'longitude') columns, in any case. The format of
the dates is detected, e.g. 2000-01-31, 31/01/2000 or 01/31/2000.

Longitudes from 0 to 360 are converted to -180 to 180. Rows with no
latitude or longitude are treated as missing days. There must be no more
than one position for each date.

Days missing between the first and last date stop with an error, unless
`fill = TRUE`. Gaps of up to `max_gap_days` days are then filled along
the shortest path between the positions either side (a great circle), at
the same speed throughout, with a warning giving the average speed
needed. A further warning is given where that is above 2 m/s, which is
fast for most animals over several days and may show a wrong position.
Longer gaps stop with an error.

## Examples

``` r
filepath <- system.file("extdata", package = "FishDiveR")
gps <- read_gps(file.path(filepath, "data/GPS.csv"))
head(gps)
#>         date lat lon filled
#> 1 2000-01-01  -2   0  FALSE
#> 2 2000-01-02  -2   0  FALSE
#> 3 2000-01-03  -2   0  FALSE
#> 4 2000-01-04  -2   0  FALSE
#> 5 2000-01-05  -2   0  FALSE
#> 6 2000-01-06  -2   0  FALSE

# A gap of two days, filled along a straight line
gappy <- gps[-c(4, 5), ]
filled <- suppressWarnings(read_gps(gappy, fill = TRUE))
attr(filled, "gaps")
#>        first       last days distance_km speed_ms
#> 1 2000-01-04 2000-01-05    2           0        0
```
