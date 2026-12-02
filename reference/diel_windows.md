# Windows from sunrise to sunset and from sunset to sunrise

`diel_windows` defines day and night windows, for
[`import_tag_data()`](https://calvinsbeale.github.io/FishDiveR/reference/import_tag_data.md)'s
`window`, so that the day and the night are analysed and clustered
separately. Each window runs from sunrise to sunset ("day") or sunset to
the next sunrise ("night"), so their lengths change with the seasons and
the animal's position. Each window is labelled with the date of its day:
a night with the date of the sunset it starts at.

## Usage

``` r
diel_windows(
  GPS = NULL,
  sunrise_time = NULL,
  sunset_time = NULL,
  sunrise_type = "sunrise",
  sunset_type = "sunset",
  fill_gps = FALSE
)
```

## Arguments

- GPS:

  The path of a GPS csv file with a position for each day, as for
  [`create_depth_stats()`](https://calvinsbeale.github.io/FishDiveR/reference/create_depth_stats.md),
  or a data frame of 'date', 'lat' and 'lon'.

- sunrise_time, sunset_time:

  Instead of a GPS file, fixed times of sunrise and sunset in the tag's
  time zone, e.g. "06:00:00" and "18:00:00".

- sunrise_type, sunset_type:

  With a GPS file, when night ends and starts: "sunrise" and "sunset"
  (the defaults), or at "civil", "nautical" or "astronomical" dawn and
  dusk (when the sun is 6, 12 or 18 degrees below the horizon).

- fill_gps:

  Logical. If TRUE, days missing from the GPS file are filled along a
  straight line between the positions either side (see
  [`read_gps()`](https://calvinsbeale.github.io/FishDiveR/reference/read_gps.md)).

## Value

A diel window definition, to give to
[`import_tag_data()`](https://calvinsbeale.github.io/FishDiveR/reference/import_tag_data.md).

## Details

Sunrise and sunset come from a GPS file of daily positions, or are fixed
times every day. With a GPS file, near the poles where the sun doesn't
rise or set (or reach the chosen height below the horizon), a calendar
date is all day or all night, as in
[`create_depth_stats()`](https://calvinsbeale.github.io/FishDiveR/reference/create_depth_stats.md).

## Examples

``` r
diel_windows(sunrise_time = "06:00:00", sunset_time = "18:00:00")
#> Diel windows: day from 06:00:00 to 18:00:00 and night from 18:00:00 to 06:00:00 

gps <- system.file("extdata", "data", "GPS.csv", package = "FishDiveR")
diel_windows(GPS = gps, sunset_type = "civil", sunrise_type = "civil")
#> Diel windows: day from civil dawn to civil dusk and night from civil dusk to civil dawn, at the GPS positions 
```
