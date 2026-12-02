# Create depth statistics

`create_depth_stats` creates the various daily and diel depth statistics
for each day

## Usage

``` r
create_depth_stats(
  archive,
  tag_ID,
  diel = FALSE,
  sunrise_time = NULL,
  sunset_time = NULL,
  GPS = FALSE,
  sunset_type = "sunset",
  sunrise_type = sunset_type,
  fill_gps = FALSE,
  surface_threshold = 7.5,
  output = FALSE,
  output_folder = NULL,
  verbose = FALSE
)
```

## Arguments

- archive:

  Data frame containing processed time series depth data

- tag_ID:

  Unique tag identification number in a vector of characters. E.g.
  "123456"

- diel:

  Include diel statistics when TRUE

- sunrise_time:

  Sunrise time (local time zone) in 24-hour clock. E.g. "05:45:00"

- sunset_time:

  Sunset time (local time zone) in 24-hour clock. E.g. "18:30:00"

- GPS:

  Either FALSE or the location of the GPS file containing columns
  'date', 'lat' (latitude) and 'lon' (longitude) if one exists, with one
  position per day. The format of the dates is detected, e.g.
  2000-01-31, 31/01/2000 or 01/31/2000, and longitudes may be from -180
  to 180 or 0 to 360. See
  [`read_gps()`](https://calvinsbeale.github.io/FishDiveR/reference/read_gps.md).

- sunset_type:

  With a GPS file, when night starts: 'sunset' (the sun sets below the
  horizon), 'civil' (the end of civil twilight, with the sun 6 degrees
  below the horizon), 'nautical' (12 degrees) or 'astronomical' (18
  degrees). Times are calculated as in the SunCalc library by Vladimir
  Agafonkin (<https://github.com/mourner/suncalc>).

- sunrise_type:

  With a GPS file, when night ends: 'sunrise' (the sun rises above the
  horizon), 'civil' (the start of civil twilight, with the sun 6 degrees
  below the horizon), 'nautical' (12 degrees) or 'astronomical' (18
  degrees). The same as `sunset_type` by default. ('sunrise' and
  'sunset' are the same for either argument.)

- fill_gps:

  Logical. With a GPS file, fill gaps of up to 7 days without a position
  along a straight line between the positions either side, at the same
  speed throughout. Defaults to FALSE, which stops with an error listing
  the missing days. See
  [`read_gps()`](https://calvinsbeale.github.io/FishDiveR/reference/read_gps.md).

- surface_threshold:

  Depth in metres above which a record counts as near the surface, for
  the proportion of time near the surface (and its diel difference).
  Defaults to 7.5, which suits large fish; shallower divers such as
  seabirds or turtles may need a smaller value.

- output:

  Logical. If TRUE, output is saved to `output_folder`. Defaults to
  FALSE.

- output_folder:

  Output folder path. If `output = TRUE`, `output_folder` must be
  provided. Defaults to NULL.

- verbose:

  Logical. If TRUE, progress messages are shown. Defaults to FALSE.

## Value

A set of statistics calculated daily for the depth data. If diel is
'TRUE', additional diel statistics will be returned. An attribute 'diel'
with value 'TRUE' is given when diel statistics are included.

## Details

With a GPS file, each record is day or night from the sun's position on
its calendar date. Near the poles the sun may not set, or not get far
enough below the horizon for the chosen type of twilight: such days are
all day where the sun stays above that height, and all night where it
stays below, with a warning. A day without both day and night records
(or spent at the surface) has diel differences of 0, as there is nothing
to compare.

Days are those of the archive (see the `day_start` and `solar_longitude`
options of
[`import_tag_data()`](https://calvinsbeale.github.io/FishDiveR/reference/import_tag_data.md)),
e.g. noon to noon.

## Examples

``` r
# Set file path
filepath <- system.file("extdata", package = "FishDiveR")

# Load archive_days
archive_days <- readRDS(file.path(filepath, "data/archive_days.rds"))

# Run create_depth_stats function
depthStats <- create_depth_stats(
  archive = archive_days,
  tag_ID = "data",
  diel = TRUE,
  sunrise_time = "06:00:00",
  sunset_time = "18:00:00",
  GPS = file.path(filepath, "data/GPS.csv"),
  sunrise_type = "civil",
  sunset_type = "civil",
  output = TRUE,
  output_folder = tempdir(),
  verbose = TRUE
)
#> Running create_depth_stats() on tag ID data
#> Reading in GPS locations. Night is from civil dusk to civil dawn.
#> GPS dates read as day month-name year, e.g. '01-Jan-2000'
#> Output folder: /tmp/RtmphRbpsX/data/3_Stats/data_depthStats.csv
```
