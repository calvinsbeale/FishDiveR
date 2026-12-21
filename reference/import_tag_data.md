# Load time-depth series data from csv file

`import_tag_data` processes the time-series depth data of marine animal
tags. Data to import should be a csv file with a 'date_time' column and
a depth column. Data is cropped by deployment and release times.

## Usage

``` r
import_tag_data(
  tag_ID,
  tag_deploy_UTC,
  tag_release_UTC,
  archive,
  date_time_col = 1,
  depth_col = 2,
  temp_col = NA,
  time_zone,
  date_format = NULL,
  max_fill_mins = 5,
  min_coverage = 70,
  skip = "auto",
  depth_sign = "auto",
  surface_offset = 0,
  day_start = 0,
  solar_longitude = NULL,
  window = "day",
  output = FALSE,
  output_folder = NULL,
  verbose = FALSE
)
```

## Arguments

- tag_ID:

  Unique tag identification number in a vector of characters. E.g.
  "123456"

- tag_deploy_UTC:

  UTC deployment time in the allowed `POSIXct` format: E.g. "2013-10-25
  02:46:00"

- tag_release_UTC:

  UTC release time in the allowed `POSIXct` format: E.g. "2014-04-23
  23:17:35"

- archive:

  File path of the time-series depth archive. E.g. ("C:/Tag
  data/123456/123456-Archive.csv"), or of a Wildlife Computers Series
  file (see Details).

- date_time_col:

  Column number of the date time series. Date-times are in UTC, and
  their format is detected (see `date_format`).

- depth_col:

  Column number of the depth series

- temp_col:

  (Optional) Column number of temperature series. For a Wildlife
  Computers Series file, set it to any number to read the 'Temperature'
  column.

- time_zone:

  Time zone of the data. E.g. "Asia/Tokyo"

- date_format:

  NULL (the default) to detect the format of the date-times, or a
  [`strptime()`](https://rdrr.io/r/base/strptime.html) format, e.g.
  "%d/%m/%Y %H:%M:%S". Not used for a Wildlife Computers Series file.
  Detected formats are dates as year-month-day, day/month/year,
  month/day/year or day month-name year (e.g. 2024-03-05, 05/03/2024 or
  05-Mar-2024), with times as hh:mm:ss or hh:mm, before or after the
  date, e.g. "00:01:00 01-Jan-2000" (Wildlife Computers) or
  "2000-01-01T00:01:00Z". Where no day is above 12, the order of day and
  month is taken from the spacing of the records.

- max_fill_mins:

  The longest gap, in minutes, to fill by interpolation for analysis
  (default 5, at most 360). See
  [`regularise_archive()`](https://calvinsbeale.github.io/FishDiveR/reference/regularise_archive.md).

- min_coverage:

  The percentage of a day's records that must be real (not filled) for
  the day to be analysed (default 70).

- skip:

  "auto" (the default) to find the column names below any lines of text
  at the top of the file (e.g. the tag's serial number and settings), or
  the number of lines to skip before the column names.

- depth_sign:

  "auto" (the default), "positive" or "negative": whether depths below
  the surface are recorded as positive or negative numbers. With "auto",
  depths are reversed if most of them are below 0, with a warning.
  Depths then above the surface (below 0, e.g. from the pressure sensor
  drifting) are set to 0 m; see Details.

- surface_offset:

  0 (the default) to leave the depths as recorded; a depth in metres to
  subtract from every depth, e.g. 1.5 if the tag read 1.5 m at the
  surface (or -0.8 if it read 0.8 m above it); or
  [`surface_drift()`](https://calvinsbeale.github.io/FishDiveR/reference/surface_drift.md),
  to estimate the offset as it drifts during the deployment, from the
  shallowest depths of each window of time. See Details.

- day_start:

  The hour each day starts: 0 (the default) for days from midnight to
  midnight, or 12 for days from noon to noon, which keep the nights of
  nocturnal animals whole. Each day is labelled with the date it starts
  on.

- solar_longitude:

  NULL (the default) for days in the tag's time zone, or for days in
  local solar time: a longitude (e.g. of the deployment), a data frame
  of 'date' and 'lon', or the path of a GPS csv file (as for
  [`create_depth_stats()`](https://calvinsbeale.github.io/FishDiveR/reference/create_depth_stats.md)).
  Days then start at solar midnight (or, with `day_start = 12`, solar
  noon) at each day's longitude, so they stay in step with the sun as
  the animal moves east or west.

- window:

  "day" (the default) to analyse whole days; a number of hours that
  divides a day evenly (e.g. 12 or 6), to split each day into windows of
  that length; or
  [`diel_windows()`](https://calvinsbeale.github.io/FishDiveR/reference/diel_windows.md),
  for windows from sunrise to sunset ("day") and sunset to sunrise
  ("night"), whose lengths change with the seasons. Each window is then
  analysed and clustered like a day: the archive and the statistics have
  a 'window' column with each window's label (its start time, e.g.
  "12:00", or "day" or "night") beside its date in 'date_only'. Diel
  statistics
  ([`create_depth_stats()`](https://calvinsbeale.github.io/FishDiveR/reference/create_depth_stats.md)'s
  `diel`) compare day and night within a day, so they can't be used with
  windows.

- output:

  Logical. If TRUE, output is saved to `output_folder`. Defaults to
  FALSE.

- output_folder:

  Output folder path. If `output = TRUE`, `output_folder` must be
  provided. Defaults to NULL.

- verbose:

  Logical. If TRUE, progress messages are shown. Defaults to FALSE.

## Value

A data frame of processed tag data. Columns kept are:

- 'date' a POSIXct date_time object in format "yyyy-mm-dd hh:mm:ss"

- 'depth' numerical depth data

- 'temp' numerical temperature data

- 'date_only' an as.Date version of the 'date' column

- 'window' with windows (see `window`), the label of each record's
  window

- 'filled' and 'long_gap', marking records filled by interpolation, and
  those in gaps too long to analyse

- An attribute 'time_zone' is added to the date frame containing the
  time zone of the 'date'

- The attributes of
  [`regularise_archive()`](https://calvinsbeale.github.io/FishDiveR/reference/regularise_archive.md),
  including each day's coverage and the gaps found

## Details

Data are cropped to full days from midnight to midnight in local time
based on the time zone supplied, or as set by `day_start` and
`solar_longitude`. All later steps use the same days. If
`output = TRUE`, the cropped data are saved as `archive_days.rds` in the
tag's folder within `output_folder`, with the settings used (archive,
deployment and release times, columns and time zone) in
`import_settings.rds`. The app uses these to warn when a tag's settings
have changed since it was imported.

The cropped data are then put on a regular time grid by
[`regularise_archive()`](https://calvinsbeale.github.io/FishDiveR/reference/regularise_archive.md),
as the wavelet analysis needs. Gaps of up to `max_fill_mins` are filled
by interpolation, with a warning. Longer gaps are filled only so that
the wavelet can run, and are left out of the statistics. Days with less
than `min_coverage` percent of their records are left out of the
statistics. The sampling check of the records before they were put on
the grid is kept as `attr(archive, "sampling_report")`.

With `surface_offset`, the depths are corrected for the depth the tag
reads at the surface (zero-offset correction): a fixed offset, or one
estimated as it drifts with
[`surface_drift()`](https://calvinsbeale.github.io/FishDiveR/reference/surface_drift.md).
Depths above the surface (below 0) are usually small errors of the
pressure sensor, and are set to 0 m. How many there were, and on which
days, is kept as `attr(archive, "depth_check")`. A warning is given if
more than 1\\ of records are above the surface, or any by more than 5 m,
which may show the sensor drifting.

A Wildlife Computers '-Series.csv' file, the depth time series of a
pop-up satellite archival tag (transmitted by satellite, or from the
Data Portal), is recognised by its column names and read with
[`read_psat_series()`](https://calvinsbeale.github.io/FishDiveR/reference/read_psat_series.md):
`date_time_col`, `depth_col` and `date_format` aren't used, and its
temperatures are read if `temp_col` is set. Its resolution is kept with
the import settings. Transmitted series are coarse and have gaps where
messages weren't received; see
[`read_psat_series()`](https://calvinsbeale.github.io/FishDiveR/reference/read_psat_series.md)
for the settings to check.

## Examples

``` r
# Set file path
filepath <- system.file("extdata", package = "FishDiveR")

# Run import_tag_data function on tag archive csv file
archive_days <- import_tag_data(
  tag_ID = "data",
  tag_deploy_UTC = "2000-01-01 00:00:00",
  tag_release_UTC = "2000-01-11 23:59:00",
  archive = file.path(filepath, "data/data-Archive.csv"),
  date_time_col = 1,
  depth_col = 2,
  temp_col = NA,
  time_zone = "Asia/Tokyo",
  output = TRUE,
  output_folder = tempdir(),
  verbose = TRUE
)
#> 
#> Tag ID = data
#> Date-times read as hh:mm:ss day month-name year: '00:00:00 01-Jan-2000' is 2000-01-01 00:00:00
#> Depth sampling interval is 60 seconds
#> No depths above the surface.
#> Mean depth = 75.5 SD = 81.9
#> Maximum depth = 256.6
#> Number of full days in dataset: 10
#> Regular grid: every 60 s, 14,400 records. Filled 0 records in short gaps; 0 in long gaps (not analysed). 10 of 10 days kept (at least 70% real records).
#> Output file: /tmp/Rtmpt3PvtV/data/archive_days.rds
```
