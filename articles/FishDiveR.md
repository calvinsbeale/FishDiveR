# Getting started with FishDiveR

FishDiveR classifies the vertical movement behaviour of tagged aquatic
animals from their depth records. Each day of a record is summarised,
and days with similar diving patterns are grouped into behaviour
clusters. This vignette walks through the whole workflow on the example
tag that comes with the package, explaining what each step does and how
to choose its settings.

If you’d rather not write code, the same workflow is available as a
point-and-click app: see
[`vignette("app", package = "FishDiveR")`](https://calvinsbeale.github.io/FishDiveR/articles/app.md).
For long or high-frequency records, also read
[`vignette("large-records", package = "FishDiveR")`](https://calvinsbeale.github.io/FishDiveR/articles/large-records.md).

## How the method works

The unit of analysis is the day: each 24-hour period, midnight to
midnight in local time, becomes one row of data to cluster.

1.  **Wavelet analysis.** A continuous wavelet transform finds how
    strongly the depth record oscillates at each period (for example
    every 20 minutes, every 3 hours, once a day) at every point in time.
    Unlike a Fourier transform, it copes with behaviour that changes
    through the record.
2.  **Daily statistics.** The wavelet results are summarised for each
    day and each period (mean power, power variance, mean amplitude and
    so on). Separately, daily depth statistics are calculated from the
    depth record itself: mean and maximum depth, vertical speed, time
    near the surface and, optionally, differences between day and night.
3.  **Principal component analysis (PCA).** Neighbouring wavelet periods
    carry very similar information, so the many wavelet statistics are
    condensed into a few principal components.
4.  **K-means clustering.** The principal components and depth
    statistics are combined, and the days are grouped into *k* clusters
    of similar behaviour.

The method is described in detail in Beale et al. (2026), *Movement
Ecology* 14:8, <https://doi.org/10.1186/s40462-025-00622-w>.

## Setting up

Every step saves its results in a project folder, with one sub-folder
per tag (and a `Combined_tags` folder when several tags are analysed
together). Later steps read the earlier results from there. Here we use
a temporary folder; for your own data, use a permanent folder.

``` r

# Use rgl's off-screen device, as k_clustering() can draw a 3D plot
options(rgl.useNULL = TRUE)
library(FishDiveR)
#> FishDiveR version 1.6.0.9000. Facilitating classification of aquatic animal behaviours from vertical movement data.
#>  Type 'citation("FishDiveR")' for citing this R package in publications.

# Example data shipped with the package
example_folder <- system.file("extdata", package = "FishDiveR")

# Project folder for this vignette's results
project <- file.path(tempdir(), "FishDiveR-vignette")
dir.create(project, showWarnings = FALSE)
```

## 1. Import the depth record

[`import_tag_data()`](https://calvinsbeale.github.io/FishDiveR/reference/import_tag_data.md)
reads a csv archive with a date-time column and a depth column, crops it
to the deployment, and then to whole days (midnight to midnight) in the
local time zone. The cropped record is saved as `archive_days.rds` in
the tag’s folder.

Days can instead run from noon to noon (`day_start = 12`), which keeps
the nights of nocturnal animals whole, or in local solar time from the
animal’s longitude (`solar_longitude`). Lines of text above the column
names are skipped, depths recorded as negative numbers are reversed, and
depths above the surface are set to 0 m and reported in
`attr(archive_days, "depth_check")`. If the tag’s pressure sensor reads
the surface as deeper or shallower than 0 m, `surface_offset` corrects
the depths (zero-offset correction): give the offset in metres, or
[`surface_drift()`](https://calvinsbeale.github.io/FishDiveR/reference/surface_drift.md)
to estimate it as it drifts, from the shallowest depths of each day. The
estimate suits animals that reach the surface most days; for animals
that stay deep for days, use a fixed offset, such as what the tag read
on deck before deployment.

To classify behaviour over periods shorter than a day, `window` splits
each day into windows that are each analysed like a day: a number of
hours (`window = 6` for four windows a day), or
[`diel_windows()`](https://calvinsbeale.github.io/FishDiveR/reference/diel_windows.md)
for a day window from sunrise to sunset and a night window from sunset
to sunrise, from fixed times or the sun’s times at the GPS positions.
The later steps match each window by its date and its `window` label.
Diel depth statistics can’t be used with windows, and windows aren’t yet
in the app.

``` r

archive_days <- import_tag_data(
  tag_ID = "data",
  tag_deploy_UTC = "2000-01-01 00:00:00",
  tag_release_UTC = "2000-01-11 23:59:00",
  archive = file.path(example_folder, "data", "data-Archive.csv"),
  date_time_col = 1,
  depth_col = 2,
  time_zone = "UTC",
  output = TRUE,
  output_folder = project
)
head(archive_days)
#>                  date depth  date_only filled long_gap
#> 1 2000-01-01 00:00:00  13.9 2000-01-01  FALSE    FALSE
#> 2 2000-01-01 00:01:00  10.8 2000-01-01  FALSE    FALSE
#> 3 2000-01-01 00:02:00  16.5 2000-01-01  FALSE    FALSE
#> 4 2000-01-01 00:03:00  14.8 2000-01-01  FALSE    FALSE
#> 5 2000-01-01 00:04:00   4.7 2000-01-01  FALSE    FALSE
#> 6 2000-01-01 00:05:00  12.1 2000-01-01  FALSE    FALSE
```

A few things to check with your own data:

- **Time zone.** Days are split at local midnight, so give the time zone
  the animal was in. In time zones with daylight saving, days with a
  clock change have 23 or 25 hours: each day is analysed in full, and
  the example-day plots show it against the time since midnight.
- **Sampling interval and gaps.** The wavelet needs records a constant
  time apart, so
  [`import_tag_data()`](https://calvinsbeale.github.io/FishDiveR/reference/import_tag_data.md)
  puts the record on a regular time grid with
  [`regularise_archive()`](https://calvinsbeale.github.io/FishDiveR/reference/regularise_archive.md):
  - Gaps of up to `max_fill_mins` (5 minutes by default, at most 6
    hours) are filled by straight lines between the records either side,
    with a warning.
  - Longer gaps are filled only so that the wavelet can run. They are
    left out of the depth statistics, and
    [`create_wavelet_stats()`](https://calvinsbeale.github.io/FishDiveR/reference/create_wavelet_stats.md)
    leaves out the wavelet power within about 1.35 times each period of
    them: about 1.4 days either side for a 24 hour period.
  - Days with less than `min_coverage` (70% by default) real, unfilled
    records are left out of the statistics. A day with a 6 hour gap has
    75%.

  The check of the original records, from
  [`sampling_report()`](https://calvinsbeale.github.io/FishDiveR/reference/sampling_report.md),
  is kept as `attr(archive_days, "sampling_report")`: it shows any
  duplicate times, gaps and changes of sampling rate. Each day’s
  coverage is in `attr(archive_days, "day_coverage")`.
- **Date-time format.** Date-times are in UTC, and their format is
  detected: dates as year-month-day, day/month/year, month/day/year or
  day month-name year, with times as hh:mm:ss or hh:mm before or after
  the date, e.g. `00:01:00 01-Jan-2000` (Wildlife Computers),
  `2000-01-01 00:01:00` or `01/01/2000 00:01`. Where no day is above 12,
  the order of day and month is taken from the spacing of the records.
  `verbose = TRUE` reports the format found, and `date_format` sets it,
  e.g. `date_format = "%Y%m%d %H%M%S"`. Dates in GPS files are detected
  the same way.

[`plot_TDR()`](https://calvinsbeale.github.io/FishDiveR/reference/plot_TDR.md)
plots the depth record. Its `minmax_bins` option plots only the
shallowest and deepest record in each of that many time slices: much
faster than plotting every record, while keeping every dive’s extremes.

``` r

tdr <- plot_TDR(
  rds_file = "data/archive_days.rds",
  data_folder = project,
  minmax_bins = 2000,
  Y_lim = c(0, 300, 50),
  date_breaks = "2 day"
)
attr(tdr, "TDR_plot")
```

![Depth record of the example tag over ten days, with depth increasing
downwards.](FishDiveR_files/figure-html/plot-tdr-1.png)

If the tag was imported with a temperature column (`temp_col`),
`plot_TDR(colour_temp = TRUE)` colours the depth record by temperature.

[`plot_time_at()`](https://calvinsbeale.github.io/FishDiveR/reference/plot_time_at.md)
shows the percentage of time spent in each depth range, or with
`variable = "temp"` each temperature range. `by = "month"` gives one
histogram per month, and `by = "day"` a heat map of each day.

``` r

time_at_depth <- plot_time_at(archive_days, breaks = seq(0, 275, by = 25))
attr(time_at_depth, "time_at_plot")
```

![Percentage of time the example tag spent in each 25 m depth
range.](FishDiveR_files/figure-html/time-at-depth-1.png)

### Pop-up satellite tags

Most pop-up satellite archival tags are never recovered, so only the
depth time series they send by satellite is available, usually a record
every few minutes, with gaps where messages weren’t received.
[`import_tag_data()`](https://calvinsbeale.github.io/FishDiveR/reference/import_tag_data.md)
reads the ‘-Series.csv’ files of Wildlife Computers tags (e.g. MiniPAT
and sPAT) directly: give one as the `archive`, and its columns are found
by name, so the column numbers aren’t needed; set `temp_col` to any
number to read its temperatures.
[`read_psat_series()`](https://calvinsbeale.github.io/FishDiveR/reference/read_psat_series.md)
reads one on its own, with the resolution of each transmitted value
(‘DRange’), which can be several metres for deep records.

``` r

archive_days <- import_tag_data(
  tag_ID = "PSAT1",
  tag_deploy_UTC = "2016-08-07 08:10:00",
  tag_release_UTC = "2016-10-01 00:00:00",
  archive = "D:/Tags/PSAT1-Series.csv",
  temp_col = 1, # any number: reads the Temperature column
  time_zone = "UTC",
  max_fill_mins = 15, # fills gaps of up to two missing records every 5 minutes
  min_coverage = 50, # transmitted series often have fewer records a day
  output = TRUE,
  output_folder = project
)
```

Three settings matter more for transmitted series. `max_fill_mins` must
be longer than the sampling interval to fill any gap, and `min_coverage`
sets how many of each day’s records must have been received. The wavelet
can’t show periods shorter than twice the sampling interval, so set
`lower_period_mins` in
[`create_wavelet()`](https://calvinsbeale.github.io/FishDiveR/reference/create_wavelet.md)
to at least that, e.g. 10 minutes for records every 5 minutes. Other
tags’ files are imported by column number as usual; files with pressure
in decibars, such as Lotek PSAT dive logs, can be imported with the
pressure column as the depth (1 dbar is about 0.99 m of seawater).

### Checking the tag’s fate

Before analysis, check that the whole record is the animal’s. A tag that
comes off, or releases early, floats at the surface until it is due to
pop up; a dead animal may sink and lie on the bottom; and a tag eaten by
a warm-bodied predator, such as a lamnid shark or a marine mammal,
records the predator’s body temperature.
[`check_tag_fate()`](https://calvinsbeale.github.io/FishDiveR/reference/check_tag_fate.md)
looks for each of these: periods of at least a day with depths within 5
m, at the surface or deeper, and, with temperature, periods of at least
3 hours more than 2 °C warmer than any water the tag recorded on earlier
days.
[`plot_tag_fate()`](https://calvinsbeale.github.io/FishDiveR/reference/plot_tag_fate.md)
shows them on the record.

``` r

fate <- check_tag_fate(archive_days, tag_ID = "data", output = TRUE, output_folder = project)
fate
#> Tag data: 1 period to check:
#> - at the surface from 2000-01-02 00:00 UTC for 2 days, at 1.4 m (within 5 m)
#> Still periods the record goes on after are most likely the animal's own behaviour, such as resting at the surface or on the bottom.
plot_tag_fate(fate)
```

![The example tag's range of depths in each hour, with a period near the
surface shaded.](FishDiveR_files/figure-html/tag-fate-1.png)

These are signs to check, not proof: in the example, the period near the
surface is followed by more dives, so it is the animal’s own behaviour.
A period that lasts to the end of the record, or a warm period, gives a
suggested release time: if the plot agrees that the record after it
isn’t the animal’s, import the tag again with that release time.

## 2. Wavelet analysis

[`create_wavelet()`](https://calvinsbeale.github.io/FishDiveR/reference/create_wavelet.md)
runs the continuous wavelet transform over a range of periods, from
`lower_period_mins` up to `upper_period_hours`, with `suboctaves`
periods for each doubling of period.

- **Lower period.** The shortest cycle analysed. 5 minutes captures
  short dives, where the sampling interval allows; it must be at least
  twice the sampling interval. This example uses 30 minutes to keep the
  vignette quick.
- **Upper period.** The longest cycle analysed. 24 hours focuses on
  daily behaviour.
- **Sub-octaves.** 12 gives periods that include 24, 12 and 6 hours
  exactly, with 12 periods between each.

Use the same settings for all tags you will cluster together.

``` r

wavelet <- create_wavelet(
  archive = archive_days,
  tag_ID = "data",
  lower_period_mins = 30,
  upper_period_hours = 24,
  suboctaves = 12,
  output = TRUE,
  output_folder = project,
  plot_wavelet = TRUE,
  interactive_mode = FALSE
)
```

With `plot_wavelet = TRUE`, the power spectrum is saved in the tag’s
`2_Wavelet_Figures` folder. Red shows strong oscillation at that period
and time.

![Wavelet power spectrum of the example tag: time in days along the
bottom, period from 30 minutes to 24 hours up the
side.](FishDiveR_files/figure-html/data_wavelet_spectrum_no.p.png)

Wavelets of long, high-frequency records can need a lot of memory: a
year at 1-second sampling can need tens of gigabytes.
[`vignette("large-records", package = "FishDiveR")`](https://calvinsbeale.github.io/FishDiveR/articles/large-records.md)
explains how to estimate this and how to reduce it with
[`thin_archive()`](https://calvinsbeale.github.io/FishDiveR/reference/thin_archive.md).

## 3. Daily statistics

[`create_wavelet_stats()`](https://calvinsbeale.github.io/FishDiveR/reference/create_wavelet_stats.md)
summarises the wavelet for each day and period: mean and variance of the
amplitude, phase and power, and the mean squared power.

Wavelet power is too low near the start and end of a record, as it is
near a long gap. `mask_ends = TRUE` leaves it out in the same way, so
for a 24 hour upper period the first and last day or two are left out.
The days left out, and why, are in `attr(wave_stats, "dropped_days")`.

``` r

wave_stats <- create_wavelet_stats(wavelet, tag_ID = "data", output = TRUE, output_folder = project)
dim(wave_stats)
#> [1]  10 478
```

[`create_depth_stats()`](https://calvinsbeale.github.io/FishDiveR/reference/create_depth_stats.md)
calculates daily statistics from the full-resolution depth record: mean,
standard deviation, minimum and maximum depth, mean vertical speed,
maximum descent and ascent speeds, skewness and kurtosis of depth, and
the proportion of time near the surface.

With `diel = TRUE` it adds the differences between night and day in
these statistics, standardised by each day’s maximum depth. Sunrise and
sunset come from a GPS file with daily positions (columns `date`, `lat`
and `lon`), or from fixed `sunrise_time` and `sunset_time`. With a GPS
file, `sunset_type` sets when night starts and `sunrise_type` when it
ends: `"sunset"` and `"sunrise"` (the sun at the horizon, the default),
or `"civil"`, `"nautical"` or `"astronomical"` dusk and dawn (the sun 6,
12 or 18 degrees below the horizon). `sunrise_type` is the same as
`sunset_type` unless set, so `sunset_type = "civil"` below uses civil
dusk and dawn. Each tag is run on its own, so tags without a GPS file
can use fixed times while the others use their GPS files;
[`methods_text()`](https://calvinsbeale.github.io/FishDiveR/reference/methods_text.md)
says which tags used which.

Near the poles, days when the sun doesn’t reach the chosen height are
all day or all night, and have diel differences of 0. A GPS file needs
one position per day; `fill_gps = TRUE` fills gaps of up to 7 days along
a straight line, reporting the speed needed. `surface_threshold` sets
the depth counted as near the surface (7.5 m by default).

``` r

depth_stats <- create_depth_stats(
  archive = archive_days,
  tag_ID = "data",
  diel = TRUE,
  GPS = file.path(example_folder, "data", "GPS.csv"),
  sunset_type = "civil",
  output = TRUE,
  output_folder = project
)
names(depth_stats)
#>  [1] "date_only"          "depth.mean"         "depth.sd"          
#>  [4] "depth.min"          "depth.max"          "mean.abs_vv"       
#>  [7] "max.dsc_vv"         "max.asc_vv"         "skewness_depth"    
#> [10] "kurtosis_depth"     "surface_proportion" "st_mean_diff"      
#> [13] "st_sd_diff"         "st_range_diff"      "st_absVV_diff"     
#> [16] "st_dscVV_diff"      "st_ascVV_diff"      "surf_prop_diff"
```

### Dives

[`find_dives()`](https://calvinsbeale.github.io/FishDiveR/reference/find_dives.md)
finds each dive, a period deeper than `threshold`, and measures its
duration, maximum depth, bottom phase (deeper than 80% of its maximum
depth), descent and ascent rates, and the surface interval after it. It
also summarises each day’s dives. Dives are not clustered, but
[`results_table()`](https://calvinsbeale.github.io/FishDiveR/reference/results_table.md)
and
[`results_report()`](https://calvinsbeale.github.io/FishDiveR/reference/results_report.md)
add them to the clusters, to describe how the animal dives in each.
Dives from the surface suit animals that return to it; for animals that
stay deep, a deeper threshold finds excursions below it.

``` r

dives <- find_dives(archive_days, tag_ID = "data", threshold = 10, output = TRUE, output_folder = project)
head(dives$dives[, c("start", "duration_s", "max_depth", "bottom_fraction", "surface_s")])
#>                 start duration_s max_depth bottom_fraction surface_s
#> 1 2000-01-01 00:00:00        240      16.5       1.0000000        60
#> 2 2000-01-01 00:05:00        120      16.1       0.5000000        60
#> 3 2000-01-01 00:08:00        600      22.8       0.1000000       180
#> 4 2000-01-01 00:21:00        360      14.9       1.0000000       180
#> 5 2000-01-01 00:30:00        180      18.5       0.6666667        60
#> 6 2000-01-01 00:34:00        180      18.1       0.3333333        60
dives$daily[, c("date_only", "dive_count", "dive_duration_median_min", "dive_depth_median")]
#>     date_only dive_count dive_duration_median_min dive_depth_median
#> 1  2000-01-01        106                        4             17.30
#> 2  2000-01-02          0                       NA                NA
#> 3  2000-01-03          0                       NA                NA
#> 4  2000-01-04        118                        3             17.15
#> 5  2000-01-05        115                        3             17.30
#> 6  2000-01-06        101                        4             17.20
#> 7  2000-01-07        100                        4             17.00
#> 8  2000-01-08         67                        6             50.70
#> 9  2000-01-09         57                        7             49.40
#> 10 2000-01-10          9                       61            141.80
```

Each dive with at least 10 records (`min_shape_records`) is also given a
shape from the fraction of it spent in the bottom phase, as in Wildlife
Computers’ Behavior Log: V-shaped up to 20%, U-shaped up to 50% and
square above it (`shape_cutoffs`). Its wiggles are counted too: the
times its depth rises and then falls again by at least 1 m (`wiggle_m`)
in the bottom phase. Papers on seals, seabirds and other divers often
read V-shaped dives as travelling or searching, and U-shaped or square
dives with wiggles as feeding, but a flat bottom can also be resting on
the seabed, so shapes suggest behaviour rather than prove it. The daily
summary gives the percentage of each shape and of dives with wiggles,
and
[`plot_dive_shapes()`](https://calvinsbeale.github.io/FishDiveR/reference/plot_dive_shapes.md)
plots them by day, or by cluster given the results table.

``` r

dives$daily[, c("date_only", "dive_v_pct", "dive_u_pct", "dive_square_pct", "dive_wiggle_pct")]
#>     date_only dive_v_pct dive_u_pct dive_square_pct dive_wiggle_pct
#> 1  2000-01-01   40.00000    0.00000        60.00000        60.00000
#> 2  2000-01-02         NA         NA              NA              NA
#> 3  2000-01-03         NA         NA              NA              NA
#> 4  2000-01-04    0.00000   25.00000        75.00000       100.00000
#> 5  2000-01-05   14.28571   14.28571        71.42857        85.71429
#> 6  2000-01-06   25.00000    0.00000        75.00000        75.00000
#> 7  2000-01-07   11.11111   22.22222        66.66667        88.88889
#> 8  2000-01-08   27.27273   36.36364        36.36364        72.72727
#> 9  2000-01-09   15.00000   15.00000        70.00000        85.00000
#> 10 2000-01-10    0.00000    0.00000       100.00000       100.00000
plot_dive_shapes(dives)
```

![](FishDiveR_files/figure-html/dive-shapes-1.png)

With a record every minute, only 79 of the example’s 673 complete dives
have the 10 records needed for a shape: most of its dives below 10 m are
short. Of those 79, 63% are square and 82% have wiggles. Many are long
periods spent below 10 m rather than dives from the surface, which a
deeper threshold would separate.

### The water column

For tags with temperature (imported with `temp_col`),
[`thermal_structure()`](https://calvinsbeale.github.io/FishDiveR/reference/thermal_structure.md)
makes a temperature profile of the water column for each day, from the
median temperature at each depth, and measures the mixed layer depth
(where the temperature first differs from that at 10 m by 0.5 °C), the
thermocline (the steepest change in temperature with depth) and the
temperatures the animal experienced. The profile covers only the depths
the animal visited, and depths it passed through too fast to record
leave gaps: the mixed layer depth and thermocline aren’t measured across
gaps of more than 10 m. Like dives, the water column isn’t clustered,
but
[`results_table()`](https://calvinsbeale.github.io/FishDiveR/reference/results_table.md)
and
[`results_report()`](https://calvinsbeale.github.io/FishDiveR/reference/results_report.md)
add it to the clusters.

The example tag has no temperature, so here it is given a made-up water
column, 25 °C above a thermocline at 40 m and 18 °C below it. Its deep
dives pass through the thermocline too fast to record on most days, so
only those days with enough records there have a mixed layer depth.

``` r

with_temp <- archive_days
with_temp$temp <- 18 + 3.5 * (1 - tanh((with_temp$depth - 40) / 8))
thermal <- thermal_structure(with_temp, tag_ID = "data")
thermal$daily[, c("date_only", "thermal_mean_temp", "thermal_mld", "thermal_thermocline_depth", "thermal_largest_gap")]
#>     date_only thermal_mean_temp thermal_mld thermal_thermocline_depth
#> 1  2000-01-01          21.48456          NA                        NA
#> 2  2000-01-02          24.99954          NA                        NA
#> 3  2000-01-03          24.99954          NA                        NA
#> 4  2000-01-04          21.49387          NA                        NA
#> 5  2000-01-05          21.48513          NA                        NA
#> 6  2000-01-06          21.49402          NA                        NA
#> 7  2000-01-07          21.49441          NA                        NA
#> 8  2000-01-08          20.56391    29.68595                        38
#> 9  2000-01-09          20.68184    29.64954                        42
#> 10 2000-01-10          19.17323          NA                        NA
#>    thermal_largest_gap
#> 1                  192
#> 2                    0
#> 3                    0
#> 4                  158
#> 5                  190
#> 6                  152
#> 7                  156
#> 8                    4
#> 9                    6
#> 10                 106
plot_thermal_structure(thermal)
```

![](FishDiveR_files/figure-html/thermal-1.png)

[`temperature_preference()`](https://calvinsbeale.github.io/FishDiveR/reference/temperature_preference.md)
asks whether the animal spent more or less time at each temperature than
the water column it moved through offered. The water available each day
is the profile’s depth bins from the shallowest to the deepest it
reached, each counted once, and its use the time it spent in each; both
are put in temperature classes (1 °C by default). Manly’s selection
ratio (Manly et al. 2002, *Resource selection by animals*) is a class’s
share of the time divided by its share of the water: above 1, the animal
spent more time at that temperature than the water offered. Consecutive
records aren’t independent, so the intervals come from resampling days
(and, with at least 5 tags, tags), with a Bonferroni correction for the
number of classes, and a class is “selected” or “avoided” where its
interval is above or below 1. `by = "cluster"`, with the results table,
gives the ratios for the days of each cluster. The water available is
only what the animal reached, and time at a temperature is also time at
a depth, so a preference may be for the depth rather than the
temperature.

``` r

preference <- temperature_preference(thermal, seed = 1)
preference$selection[, c("temperature", "available", "used", "ratio", "lower", "upper", "preference")]
#>   temperature  available       used     ratio     lower    upper preference
#> 1    18 to 19 50.9987313 44.1434940 0.8655802 0.7675494 1.068652       none
#> 2    19 to 20  0.5129048  0.5432863 1.0592341 0.8832984 1.230716       none
#> 3    20 to 21  0.2564524  0.4180440 1.6301037 1.5457722 1.712300   selected
#> 4    21 to 22  0.5129048  0.9060858 1.7665769 1.6320361 1.904612   selected
#> 5    22 to 23  0.2564524  0.5505852 2.1469293 2.0333565 2.263452   selected
#> 6    23 to 24  0.3830347  0.7605785 1.9856647 1.5517721 2.208246   selected
#> 7    24 to 25 47.0795195 52.6779262 1.1189138 0.9327639 1.384343       none
plot_temperature_preference(preference)
```

![](FishDiveR_files/figure-html/temperature-preference-1.png)

The made-up water column’s temperature follows depth alone, so here the
ratios only show where the animal spent its time: more in the 20 to 24
°C classes of the thermocline than their thin share of the water column.

### Dawn and dusk

Many animals change depth at dawn and dusk.
[`twilight_stats()`](https://calvinsbeale.github.io/FishDiveR/reference/twilight_stats.md)
describes each day’s dawn (from the start of twilight to sunrise) and
dusk (from sunset to the end of twilight): the mean depth and vertical
speed at night, at dawn, in the day and at dusk, how far the depth
changes across each dawn and dusk (the mean depth in the hour after
minus that in the hour before, positive deeper), and, where it changes
by at least 10 m, when: the time the depth first passes halfway, in
minutes from sunrise or sunset (negative before). Dawn and dusk come
from a GPS file, with civil twilight (the sun 6 degrees below the
horizon) by default, or `"nautical"` or `"astronomical"`, or from fixed
`sunrise_time` and `sunset_time` with `twilight_minutes` of twilight.
Twilight is short, about 20 to 70 minutes, so records every few minutes
give only a few records in it, and the timing is no more precise than
the sampling interval. Days must be whole days, not windows. Like dives
and the water column, dawn and dusk aren’t clustered, but
[`results_table()`](https://calvinsbeale.github.io/FishDiveR/reference/results_table.md)
and
[`results_report()`](https://calvinsbeale.github.io/FishDiveR/reference/results_report.md)
add them to the clusters, and
[`plot_twilight()`](https://calvinsbeale.github.io/FishDiveR/reference/plot_twilight.md)
plots the depth around sunrise and sunset, for the days of each cluster
given the results table.

``` r

twilight <- twilight_stats(
  archive_days,
  tag_ID = "data",
  GPS = file.path(example_folder, "data", "GPS.csv")
)
twilight$daily[, c("date_only", "twilight_night_depth", "twilight_day_depth", "twilight_dawn_change", "twilight_dawn_time", "twilight_dusk_change", "twilight_dusk_time")]
#>     date_only twilight_night_depth twilight_day_depth twilight_dawn_change
#> 1  2000-01-01             12.18530         234.919210          207.0933333
#> 2  2000-01-02              1.38593           1.327248           -0.2366667
#> 3  2000-01-03              1.36823           1.386376           -0.3300000
#> 4  2000-01-04             11.95688         203.922480          206.8633333
#> 5  2000-01-05             11.95250         225.470981          206.5116667
#> 6  2000-01-06             12.37700         190.390463          182.1700000
#> 7  2000-01-07             12.09259         193.172480          183.7450000
#> 8  2000-01-08            101.27145          31.345504          -60.4950000
#> 9  2000-01-09            100.47700          30.375716          -79.2083333
#> 10 2000-01-10            117.70529         116.972752            3.7633333
#>    twilight_dawn_time twilight_dusk_change twilight_dusk_time
#> 1           2.1746465         -187.7650000          -11.64940
#> 2                  NA            0.0150000                 NA
#> 3                  NA           -0.2116667                 NA
#> 4           0.8025294         -143.3483333          -13.14176
#> 5           0.2883485         -164.8650000          -13.41003
#> 6          -0.2327680         -133.6900000          -14.04452
#> 7          -0.6797634         -137.7933333          -14.45254
#> 8          -5.7827905           57.4516667          -15.07997
#> 9          -1.6901042           48.6266667          -15.54891
#> 10                 NA            7.8150000                 NA
plot_twilight(twilight)
```

![](FishDiveR_files/figure-html/twilight-1.png)

On most days the example tag descends by about 180 to 210 m at dawn and
comes back up at dusk. On 8 and 9 January it does the reverse, rising by
60 to 80 m at dawn, and on 2, 3 and 10 January its changes are too small
to time. It moves within 6 minutes of sunrise, and 12 to 16 minutes
before sunset. Over all its days the plot mixes these behaviours; given
the results table, it plots the days of each cluster separately.

[`twilight_stats()`](https://calvinsbeale.github.io/FishDiveR/reference/twilight_stats.md)
also gives each day’s type of diel vertical migration. The day’s real
records in the day (sunrise to sunset) and at night (from the end of
dusk to the start of dawn), leaving out dawn and dusk, are averaged in
hourly bins, and the bins compared by a Wilcoxon rank-sum test:
consecutive records are far from independent, so comparing the records
themselves would find a difference on almost every day. `dvm_difference`
is the median depth of the day’s bins minus the night’s, positive when
deeper by day. A day is `"normal"` where the day is at least 10 m deeper
(`dvm_min_difference`) with p below 0.05 (`dvm_alpha`), `"reverse"`
where the night is as much deeper, and `"none"` otherwise. Hourly bins
aren’t fully independent either, so p is a guide rather than an exact
test, and the difference is worth looking at as well as the type.
[`plot_dvm()`](https://calvinsbeale.github.io/FishDiveR/reference/plot_dvm.md)
plots each day’s difference, coloured by its type, or, given the results
table, the types of the days in each cluster.

``` r

twilight$daily[, c("date_only", "dvm_difference", "dvm_p", "dvm_type")]
#>     date_only dvm_difference        dvm_p dvm_type
#> 1  2000-01-01   229.68633333 2.492869e-05   normal
#> 2  2000-01-02    -0.06916667 3.410678e-01     none
#> 3  2000-01-03     0.07333333 1.000000e+00     none
#> 4  2000-01-04   190.91250000 2.492869e-05   normal
#> 5  2000-01-05   216.35916667 2.492869e-05   normal
#> 6  2000-01-06   181.96166667 2.492869e-05   normal
#> 7  2000-01-07   184.49583333 3.167857e-05   normal
#> 8  2000-01-08   -70.13166667 1.006219e-04  reverse
#> 9  2000-01-09   -72.16871212 4.014238e-05  reverse
#> 10 2000-01-10     0.20500000 8.918355e-01     none
plot_dvm(twilight)
```

![](FishDiveR_files/figure-html/dvm-1.png)

The example tag is about 180 to 230 m deeper by day on five days, a
normal migration, and about 70 m deeper by night on 8 and 9 January, a
reverse one. On the other three days it is no deeper by day than by
night.

## 4. Principal component analysis

[`pca_data()`](https://calvinsbeale.github.io/FishDiveR/reference/pca_data.md)
collects the chosen wavelet statistics for the tags to analyse. Mean
power, power variance and mean amplitude are the defaults: they capture
the most variance in the fewest principal components.

``` r

pc_data <- pca_data(
  tag_vector = "data",
  data_folder = project,
  power_mean = TRUE,
  power_variance = TRUE,
  amplitude_mean = TRUE
)
```

Before choosing how many components to keep, look at the eigenvalues and
the cumulative variance they explain. Asking for up to 50 components
returns all of their eigenvalues.

``` r

all_pcs <- pca_results(pc_data, No_pcs = 50, plot_eigenvalues = FALSE, interactive_mode = FALSE)
round(head(all_pcs$eig, 8), 2)
#>        eigenvalue percentage of variance cumulative percentage of variance
#> comp 1     108.02                  52.95                             52.95
#> comp 2      55.82                  27.36                             80.31
#> comp 3      24.25                  11.89                             92.20
#> comp 4       8.77                   4.30                             96.50
#> comp 5       3.95                   1.94                             98.43
#> comp 6       1.80                   0.88                             99.32
#> comp 7       0.87                   0.43                             99.74
#> comp 8       0.32                   0.16                             99.90
```

Common choices are the components with eigenvalues of 1 or more, or
enough components to explain at least 70% of the variance. Here three
components explain over 90%.

``` r

pc_results <- pca_results(pc_data, No_pcs = 3, plot_eigenvalues = FALSE, interactive_mode = FALSE)
pc_scores <- pca_scores(pc_results, plot_loadings = FALSE)
```

[`combine_data()`](https://calvinsbeale.github.io/FishDiveR/reference/combine_data.md)
joins each day’s principal component scores with its depth statistics,
ready for clustering.

``` r

kmeans_data <- combine_data(tag_vector = "data", data_folder = project, pc_scores = pc_scores)
dim(kmeans_data)
#> [1] 10 22
```

## 5. Choose the number of clusters and cluster the days

[`select_k()`](https://calvinsbeale.github.io/FishDiveR/reference/select_k.md)
runs k-means for each number of clusters up to `Max.k`, and plots the
within-cluster sum of squares (A, the “elbow” plot) and the mean
silhouette width (B). Look for a number near the elbow, where more
clusters stop reducing the sum of squares by much, and where the
silhouette width is high. K-means starts from random cluster centres, so
set a seed for reproducible results.

``` r

set.seed(123)
select_k(kmeans_data, Max.k = 8, v_line = 4)
```

![Elbow plot of within-cluster sum of squares and plot of silhouette
width against the number of clusters, with a dashed line at four
clusters.](FishDiveR_files/figure-html/select-k-1.png)

[`k_clustering()`](https://calvinsbeale.github.io/FishDiveR/reference/k_clustering.md)
assigns each day to one of `k` clusters. With `output = TRUE` it also
saves a 3D plot of the first three principal components and figures of
each cluster’s mean variable values.

``` r

set.seed(123)
kmeans_result <- k_clustering(kmeans_data, k = 4, nstart = 50, output = FALSE)
table(Cluster = kmeans_result$cluster)
#> Cluster
#> 1 2 3 4 
#> 2 1 2 5
```

With only ten days, these clusters are just for illustration: real
analyses need many more days for meaningful clusters.

[`k_clustering()`](https://calvinsbeale.github.io/FishDiveR/reference/k_clustering.md)
and the plots below take `palette = "colourblind"` for colours that
people with colour blindness can tell apart.

### How stable are the clusters?

K-means numbers its clusters at random, so the same behaviour can be
cluster 1 in one run and cluster 3 in the next.
[`compare_clusters()`](https://calvinsbeale.github.io/FishDiveR/reference/compare_clusters.md)
matches the clusters of two runs by the highest total F1 score, e.g. to
compare clusters from records thinned with
[`thin_archive()`](https://calvinsbeale.github.io/FishDiveR/reference/thin_archive.md)
with those from the full records.
[`cluster_stability()`](https://calvinsbeale.github.io/FishDiveR/reference/cluster_stability.md)
uses it to rerun k-means on many random subsets of the days and see how
often each cluster is found again: mean Jaccard similarities above 0.75
suggest a stable cluster, and below 0.5 one that dissolves (Hennig
2007).

``` r

stability <- cluster_stability(kmeans_data, k = 4, kmeans_result = kmeans_result, n_resamples = 20, nstart = 10, seed = 1)
stability$clusters
#>   cluster days   f1_mean    f1_sd jaccard_mean jaccard_sd     stability
#> 1       1    2 1.0000000 0.000000        0.950  0.2236068 highly stable
#> 2       2    1 1.0000000 0.000000        0.850  0.3663475 highly stable
#> 3       3    2 1.0000000 0.000000        1.000  0.0000000 highly stable
#> 4       4    5 0.9458333 0.112374        0.915  0.1755443 highly stable
```

### A check with a hidden Markov model

K-means treats each day on its own, but an animal tends to stay in a
behaviour for several days.
[`hmm_check()`](https://calvinsbeale.github.io/FishDiveR/reference/hmm_check.md)
fits a hidden Markov model (Langrock et al. 2012, *Ecology*
93:2336-2342), which allows for each day’s behaviour depending on the
day before, with as many states as clusters, and compares its states
with the clusters. It is fitted to the principal components of the
standardised data k-means clustered that explain 90% of their variance,
starting from the clusters, so state 1 starts as cluster 1, and each
tag’s days are a sequence, broken where days are missing. The agreement
is the percentage of days in their cluster’s state, and the adjusted
Rand index (1 for the same groups of days, about 0 for chance). The same
states are also fitted without the dependence between days, and a lower
Bayesian information criterion (BIC) for the HMM shows the behaviours
persist from day to day more than chance. Where the two differ, neither
is necessarily right: the HMM uses the days either side, which helps
where behaviours last several days.

``` r

hmm <- hmm_check(kmeans_result, kmeans_data)
hmm$summary[, c("days", "components", "agree", "adjusted_rand", "bic_hmm", "bic_mixture")]
#>   days components agree adjusted_rand  bic_hmm bic_mixture
#> 1   10          3   100             1 82.44676       64.18
hmm$clusters
#>   cluster days agree state_days stay_kmeans stay_hmm duration_hmm
#> 1       1    2   100          2         0.5      0.5          2.0
#> 2       2    1   100          1          NA       NA           NA
#> 3       3    2   100          2         0.5      0.5          2.0
#> 4       4    5   100          5         0.6      0.6          2.5
plot_hmm_check(hmm)
```

![](FishDiveR_files/figure-html/hmm-check-1.png)

The HMM’s states are the same days as the clusters on all ten days. Ten
days are too few for the BIC to favour the dependence between days: the
HMM has 12 more values to estimate, the chances of moving between the
four states. With records of weeks or months, the check is more telling.

### How many days and tags are needed

[`sample_size()`](https://calvinsbeale.github.io/FishDiveR/reference/sample_size.md)
measures how many days of a record are needed to describe a tag’s time
budget, the percentage of its days in each cluster. Every block of
consecutive days is compared with the whole record by the proportional
similarity index (PSi; Bolnick et al. 2002, *Ecology* 83:2936-2941),
which is 1 for the same time budget and 0 for none in common. Blocks of
consecutive days are what a shorter deployment would give. The days
needed is the shortest block whose mean PSi reaches 0.9 (`target`), and
the days needed in most blocks the shortest that reaches it in 95% of
blocks. With at least 3 tags, it also compares the time budget of
subsets of tags with that of all tags, to show how many tags are needed.

It takes the results table from
[`results_table()`](https://calvinsbeale.github.io/FishDiveR/reference/results_table.md),
which gives each day’s cluster:

``` r

needed <- sample_size(results_table(kmeans_result, kmeans_data))
needed$summary
#>   tag_ID days days_needed days_needed_most clusters
#> 1   data   10           9                9        4
plot_sample_size(needed)
```

![](FishDiveR_files/figure-html/sample-size-1.png)

The example’s 10 days need 9 to reach a PSi of 0.9: its time budget
hadn’t settled before the end of the record, so a longer record would
probably have changed it. The comparison is only with the days in hand,
so it can show when a record is too short, but not that a long record is
long enough for behaviour that changes with the season.

## 6. Plot the results

[`plot_cluster_TDR()`](https://calvinsbeale.github.io/FishDiveR/reference/plot_cluster_TDR.md)
plots a tag’s depth record with each day coloured by its cluster.

``` r

plot_cluster_TDR(
  tag_ID = "data",
  data_folder = project,
  kmeans_result = kmeans_result,
  minmax_bins = 2000,
  Y_lim = c(0, 300, 50),
  date_breaks = "2 day"
)
```

![Depth record of the example tag with each day coloured by its
behaviour cluster.](FishDiveR_files/figure-html/cluster-tdr-1.png)

[`plot_clusters()`](https://calvinsbeale.github.io/FishDiveR/reference/plot_clusters.md)
plots the most typical days of each cluster: those closest to the
cluster’s centre. With `diel_shade = TRUE`, night is shaded grey. It
saves one figure per cluster and combined figures in the tag’s
`6_Cluster-plots` folder.

``` r

plots <- plot_clusters(
  tag_vector = "data",
  data_folder = project,
  kmeans_result = kmeans_result,
  No_days = 1,
  Y_lim = c(0, 300, 50),
  diel_shade = TRUE,
  dpi = 72,
  output = TRUE,
  output_folder = project
)
```

![The most typical day of each of the four clusters, stacked, with night
shaded grey.](FishDiveR_files/figure-html/Cluster_facet.png)

## Export the results

[`results_table()`](https://calvinsbeale.github.io/FishDiveR/reference/results_table.md)
gives one table with a row per day: tag, date, cluster, distance from
the cluster centre, depth statistics and principal component scores, and
optionally the coverage of each day, its position, its dives and the
moon (below).
[`methods_text()`](https://calvinsbeale.github.io/FishDiveR/reference/methods_text.md)
writes a methods paragraph from the settings each step saved, with
references, and
[`r_script()`](https://calvinsbeale.github.io/FishDiveR/reference/r_script.md)
writes the FishDiveR code that repeats the analysis with those settings,
e.g. for an analysis made in the app. The script is commented for
readers who don’t know FishDiveR, so it can be shared with a paper for
reviewers and readers to repeat the analysis.

``` r

results <- results_table(kmeans_result, kmeans_data, data_folder = project)
head(results[, 1:6])
#>   tag_ID  date_only cluster distance coverage depth.mean
#> 1   data 2000-01-01       4 1.380534      100 125.725347
#> 2   data 2000-01-02       3 0.735865      100   1.348264
#> 3   data 2000-01-03       3 0.735865      100   1.382986
#> 4   data 2000-01-04       4 0.328505      100 109.823333
#> 5   data 2000-01-05       4 1.204171      100 120.779583
#> 6   data 2000-01-06       4 1.369029      100 103.091528
```

### How the clusters follow each other

[`cluster_sequences()`](https://calvinsbeale.github.io/FishDiveR/reference/cluster_sequences.md)
describes the order of the clusters: the chance of each cluster on the
day after each cluster, runs of consecutive days in the same cluster,
and the clusters in each month. A day without a cluster breaks the
sequence, and runs at the ends of a record or next to such a day are
left out of the mean run length, as they may have been longer. A cluster
that follows itself more often than expected if days were independent
(`stay` against `stay_expected`) is a behaviour that persists over days.

``` r

sequences <- cluster_sequences(results, data_folder = project)
sequences$persistence
#>   cluster days runs complete_runs mean_run median_run longest_run stay
#> 1       1    2    1             1        2          2           2  0.5
#> 2       2    1    1             0       NA         NA           1   NA
#> 3       3    2    1             1        2          2           2  0.5
#> 4       4    5    2             1        4          4           4  0.6
#>   stay_expected
#> 1     0.2222222
#> 2     0.1111111
#> 3     0.2222222
#> 4     0.4444444
plot_cluster_sequences(sequences)
```

![](FishDiveR_files/figure-html/sequences-1.png)

### Consistency between individuals

With several tags,
[`individual_consistency()`](https://calvinsbeale.github.io/FishDiveR/reference/individual_consistency.md)
describes whether the animals use the clusters alike. Each tag’s
proportional similarity index (PSi; Bolnick et al. 2002, *Ecology*
83:2936-2941) compares its days in each cluster with all tags together:
1 if it uses the clusters as all tags do, and lower the more it
specialises. Their mean, IS, and Cramér’s V summarise all the tags. Tags
with few days have a low PSi by chance, so each is compared with
simulations in which each tag keeps its number of days and its days
follow each other with the chances of each cluster after each other
cluster of all tags together, so behaviours last about as long as in the
records. Animals often keep a behaviour for days, so what can be shown
depends on how often they change behaviour: two animals that each change
cluster once in a month can’t be told apart from chance, however
different their months look. It also gives the repeatability between
tags of daily statistics, the share of their variance between tags
rather than between days of the same tag.

The example has one tag, so here its first and last five days stand in
for two animals, to show the output.

``` r

two_tags <- results
two_tags$tag_ID[6:10] <- "data_2"
consistency <- individual_consistency(two_tags, seed = 1)
consistency$tags
#>   tag_ID days cluster_1 cluster_2 cluster_3 cluster_4 clusters_used psi
#> 1   data    5         0         0        40        60             2 0.7
#> 2 data_2    5        40        20         0        40             3 0.7
#>   psi_expected psi_p
#> 1    0.7616617 0.431
#> 2    0.7616617 0.431
consistency$summary
#>   tags days  is is_expected  is_p cramers_v cramers_v_expected cramers_v_p
#> 1    2   10 0.7   0.7616617 0.431 0.7211103          0.5538375       0.266
plot_individual_consistency(consistency)
```

![](FishDiveR_files/figure-html/consistency-1.png)

With five days each and few changes of behaviour, the two halves’
difference could be chance (`is_p`), as expected.

### Differences between groups

[`compare_groups()`](https://calvinsbeale.github.io/FishDiveR/reference/compare_groups.md)
tests whether groups of tags, such as females and males, sites or
seasons, use the clusters differently and differ in their daily
statistics. Days of the same animal aren’t independent, so each tag
counts once: cluster use is compared by PERMANOVA (Anderson 2001,
*Austral Ecology* 26:32-46) on the Bray-Curtis dissimilarities between
the tags’ percentages of days in each cluster, and each daily statistic
by a one-way analysis of variance of the tags’ means. The p-values come
from dividing the tags into groups of the same sizes in other ways, so
with few tags p can’t be small, however different the groups: with 3
tags in each of 2 groups it can’t be below 0.1. `min_p` gives the
smallest p each test could give. The groups can be kept in
`tag_groups.csv` in the project folder, with a `tag_ID` column and a
column for each grouping, and
[`results_report()`](https://calvinsbeale.github.io/FishDiveR/reference/results_report.md)
then has a section for each.

Here each pair of the example’s days stands in for a tag, and the first
three tags for one site, to show the output.

``` r

five_tags <- results
five_tags$tag_ID <- paste0("tag_", rep(1:5, each = 2))
groups <- data.frame(tag_ID = paste0("tag_", 1:5), site = c("A", "A", "A", "B", "B"))
comparison <- compare_groups(five_tags, groups, min_days = 2)
comparison$tests
#>                 test tags  statistic         r2   p min_p exact
#> 1           clusters    5  6.2571429 0.67592593 0.1   0.1  TRUE
#> 2         depth.mean    5  0.2385310 0.07365408 0.7   0.1  TRUE
#> 3           depth.sd    5  0.4032687 0.11849451 0.8   0.1  TRUE
#> 4          depth.max    5  0.1460287 0.04641685 0.8   0.1  TRUE
#> 5        mean.abs_vv    5 85.7177448 0.96618489 0.1   0.1  TRUE
#> 6 surface_proportion    5  2.8113011 0.48376449 0.2   0.1  TRUE
plot_compare_groups(comparison)
```

![](FishDiveR_files/figure-html/compare-groups-1.png)

There are only 10 ways to divide 5 tags into groups of 3 and 2, so no
p-value can be below 0.1.

### Change points

Clusters say what each day looks like;
[`change_points()`](https://calvinsbeale.github.io/FishDiveR/reference/change_points.md)
says when a lasting change began, such as the start of a migration, a
change of habitat or the end of a season. Each tag’s daily statistics
are scaled by their day-to-day noise (the median absolute difference
between consecutive days, which, unlike the standard deviation, isn’t
inflated by the changes), and the days on which their mean shifts are
found by PELT (pruned exact linear time; Killick et al. 2012, *Journal
of the American Statistical Association* 107:1590-1598). PELT finds the
segments that fit best, with a penalty for each change: `penalty`
multiplies the Bayesian information criterion’s, so a higher one finds
fewer changes, and no segment is shorter than `min_days` (5 by default).
A change is a shift in the average of the statistics, not of the
cluster: a record that switches between two clusters every few days has
none, while one that moves from mostly one cluster to mostly another has
one. An animal often keeps a behaviour for a few days, so short runs of
unusual days can also be found as changes: look at the plot.
[`results_report()`](https://calvinsbeale.github.io/FishDiveR/reference/results_report.md)
and
[`methods_text()`](https://calvinsbeale.github.io/FishDiveR/reference/methods_text.md)
include them, for days rather than windows.

``` r

changes <- change_points(results, min_days = 3)
changes$changes
#>   tag_ID       date days_before days_after           variable     before
#> 1   data 2000-01-04           3          4 surface_proportion 0.68796296
#> 2   data 2000-01-08           4          3        mean.abs_vv 0.09308883
#>        after     shift cluster_before cluster_after
#> 1 0.06822917 -70.93765              3             4
#> 2 0.26460687  14.99320              4             1
plot_change_points(changes)
```

![](FishDiveR_files/figure-html/change-points-1.png)

The example tag’s ten days have two changes: from 4 January it spends 7%
of its time near the surface, against 69% over the first three days,
moving mostly from cluster 3 to 4, and from 8 January its mean vertical
speed nearly triples, moving mostly to cluster 1.

### The moon

Many species dive differently with the moon. With `data_folder`,
[`results_table()`](https://calvinsbeale.github.io/FishDiveR/reference/results_table.md)
adds the moon’s illumination (the fraction of its disc lit) and phase at
the middle of each day, and with each tag’s GPS file the percentage of
the night when the moon was above the horizon (see
[`moon_by_day()`](https://calvinsbeale.github.io/FishDiveR/reference/moon_by_day.md)).
The moon isn’t clustered: it describes the clusters, and
[`plot_cluster_moon()`](https://calvinsbeale.github.io/FishDiveR/reference/plot_cluster_moon.md)
shows the percentage of days of each phase in each cluster.
`moon = FALSE` leaves it out.

``` r

results <- results_table(
  kmeans_result, kmeans_data,
  data_folder = project,
  GPS = c(data = file.path(example_folder, "data", "GPS.csv"))
)
results[, c("date_only", "cluster", "moon_illumination", "moon_phase_name", "moon_up_night_pct")]
#>     date_only cluster moon_illumination moon_phase_name moon_up_night_pct
#> 1  2000-01-01       4       0.234231733 waning crescent         35.211268
#> 2  2000-01-02       3       0.158302982 waning crescent         29.577465
#> 3  2000-01-03       3       0.095721938 waning crescent         23.943662
#> 4  2000-01-04       4       0.047897109 waning crescent         16.901408
#> 5  2000-01-05       4       0.016023795        new moon          9.859155
#> 6  2000-01-06       4       0.001165124        new moon          4.225352
#> 7  2000-01-07       4       0.004241437        new moon          7.042254
#> 8  2000-01-08       1       0.025933589        new moon         14.084507
#> 9  2000-01-09       1       0.066517647 waxing crescent         18.571429
#> 10 2000-01-10       2       0.125656781 waxing crescent         25.714286
plot_cluster_moon(results)
```

![](FishDiveR_files/figure-html/moon-1.png)

[`results_report()`](https://calvinsbeale.github.io/FishDiveR/reference/results_report.md)
puts the results in one HTML file to share or keep: the days of each tag
in each cluster, the mean of each statistic in each cluster, their dives
and the moon, how the clusters follow each other, the cluster stability,
the depth record of each tag by cluster, the example days and wavelet
spectra already saved, the methods text and each day’s cluster. The
figures are inside the file, so it opens in any web browser without the
project folder, e.g. sent by email.

``` r

results_report(project, "data", kmeans_result = kmeans_result, kmeans_data = kmeans_data, output = TRUE)
```

## Analysing several tags together

Clustering several tags together finds behaviours shared between
individuals. Run steps 1 to 3 for each tag with the same project folder
and wavelet settings, then pass all the tag IDs to
[`pca_data()`](https://calvinsbeale.github.io/FishDiveR/reference/pca_data.md)
and
[`combine_data()`](https://calvinsbeale.github.io/FishDiveR/reference/combine_data.md):

``` r

tags <- c("tag_A", "tag_B", "tag_C")
pc_data <- pca_data(tag_vector = tags, data_folder = project, output = TRUE, output_folder = project)
# ... pca_results() and pca_scores() as above ...
kmeans_data <- combine_data(tag_vector = tags, data_folder = project, pc_scores = pc_scores)
```

Results for several tags are saved in the project’s `Combined_tags`
folder, and
[`plot_clusters()`](https://calvinsbeale.github.io/FishDiveR/reference/plot_clusters.md)
takes the same `tag_vector`. Tags analysed together should have the same
wavelet settings, and ideally the same sampling interval (see
[`thin_archive()`](https://calvinsbeale.github.io/FishDiveR/reference/thin_archive.md)).

## Classifying new tags with a saved model

Clustering again whenever a tag is added can change the clusters and
their numbers. Instead,
[`cluster_model()`](https://calvinsbeale.github.io/FishDiveR/reference/cluster_model.md)
keeps a clustering as a model: the principal components of the wavelet
statistics, the standardisation of the k-means input and the cluster
centres.
[`classify_days()`](https://calvinsbeale.github.io/FishDiveR/reference/classify_days.md)
then puts each day of new tags into the model’s clusters, as k-means
would: it projects the day’s wavelet statistics onto the model’s
principal components and finds the nearest cluster centre. New tags get
the same behaviour classes, and a model can be shared, e.g. with a
paper, for others to classify their tags.

``` r

model <- cluster_model(pc_results, kmeans_data, kmeans_result, data_folder = project)
model
#> FishDiveR cluster model: 4 clusters of 10 days from 1 tag(s) (data)
#> 204 wavelet statistics in 3 principal components (92.2% of the variance), and 17 depth statistics
#> Made with FishDiveR 1.6.0.9000 on 2026-12-23
#>  cluster days max_distance
#>        1    2     1.135856
#>        2    1     0.000000
#>        3    2     0.735865
#>        4    5     1.600147

# Classify a tag. Here it is the model's own tag, so each day is put back in
# the cluster k-means found for it
classified <- classify_days(model, tag_vector = "data", data_folder = project)
classified$days[, c("tag_ID", "date_only", "cluster", "unusual")]
#>    tag_ID  date_only cluster unusual
#> 1    data 2000-01-01       4   FALSE
#> 2    data 2000-01-02       3   FALSE
#> 3    data 2000-01-03       3   FALSE
#> 4    data 2000-01-04       4   FALSE
#> 5    data 2000-01-05       4   FALSE
#> 6    data 2000-01-06       4   FALSE
#> 7    data 2000-01-07       4    TRUE
#> 8    data 2000-01-08       1    TRUE
#> 9    data 2000-01-09       1    TRUE
#> 10   data 2000-01-10       2   FALSE
```

The new tags need their wavelet and depth statistics (steps 1 to 3),
made with the same wavelet periods as the model’s tags, and ideally the
same sampling (or thinning) interval, day definition, gap filling,
surface threshold and day and night:
[`classify_days()`](https://calvinsbeale.github.io/FishDiveR/reference/classify_days.md)
warns of any that differ. With `output = TRUE`,
[`cluster_model()`](https://calvinsbeale.github.io/FishDiveR/reference/cluster_model.md)
saves the model as `cluster_model_k=4.rds` beside the k-means results,
and
[`classify_days()`](https://calvinsbeale.github.io/FishDiveR/reference/classify_days.md)
saves its results in a `Classified` folder. Its result can be given to
[`plot_cluster_TDR()`](https://calvinsbeale.github.io/FishDiveR/reference/plot_cluster_TDR.md),
[`plot_clusters()`](https://calvinsbeale.github.io/FishDiveR/reference/plot_clusters.md),
[`results_table()`](https://calvinsbeale.github.io/FishDiveR/reference/results_table.md),
[`methods_text()`](https://calvinsbeale.github.io/FishDiveR/reference/methods_text.md)
and
[`r_script()`](https://calvinsbeale.github.io/FishDiveR/reference/r_script.md)
like a k-means result.

A model only knows the behaviours of its own tags. A day of a behaviour
it hasn’t seen is still put in the nearest cluster, but is flagged as
`unusual` when it is farther from that cluster’s centre than any day of
the model. Many unusual days suggest clustering the new tags with the
model’s tags instead.

## Citation

If you use FishDiveR, please cite:

    Beale C, Hounslow J, Beer A, Braccini M, Erdmann M, Harry A, Loneragan
    N, Meekan M, Newman S, Righton D, Runtuboy F, Travers M, Wright S,
    Gleiss A (2026). "FishDiveR: wavelet analyses and machine learning
    provide robust classification of animal behaviour from time-depth
    data." _Movement Ecology_, *14*(1), 8. doi:10.1186/s40462-025-00622-w
    <https://doi.org/10.1186/s40462-025-00622-w>.
