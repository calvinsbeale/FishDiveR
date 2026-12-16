# The moon's phase and illumination

`moon_phase` gives the fraction of the moon's disc that is lit and its
phase at the given times, as seen from the centre of the Earth, which is
within a small fraction of what is seen anywhere on it. The calculations
follow SunCalc (Agafonkin; <https://github.com/mourner/suncalc>), from
the formulas at <https://aa.quae.nl/en/reken/hemelpositie.html>, with
the times of new and full moon within a few hours.

## Usage

``` r
moon_phase(time)
```

## Arguments

- time:

  Times, as POSIXct, or dates (taken at noon UTC).

## Value

A data frame of:

- time: the times given (POSIXct).

- illumination: the fraction of the moon's disc lit, from 0 (new moon)
  to 1 (full moon).

- phase: the position in the lunar cycle, from 0 to 1: 0 (and 1) at new
  moon, 0.25 at first quarter, 0.5 at full moon and 0.75 at last
  quarter. As 0 and 1 are the same, average it as an angle, not a
  number.

- phase_name: the phase as a name, from eight equal parts of the cycle
  centred on new moon, first quarter, full moon and last quarter: "new
  moon", "waxing crescent", "first quarter", "waxing gibbous", "full
  moon", "waning gibbous", "last quarter" or "waning crescent".

## See also

[`moon_by_day()`](https://calvinsbeale.github.io/FishDiveR/reference/moon_by_day.md)
for each day (or window) of a tag.

## Examples

``` r
# Around the total solar eclipse of 8 April 2024 (a new moon) and a month
moon_phase(as.POSIXct(c("2024-04-08 18:00", "2024-04-15 19:00", "2024-04-23 23:00"), tz = "UTC"))
#>                  time illumination       phase    phase_name
#> 1 2024-04-08 18:00:00 7.693396e-05 0.002791996      new moon
#> 2 2024-04-15 19:00:00 4.980064e-01 0.249365427 first quarter
#> 3 2024-04-23 23:00:00 9.996619e-01 0.494146386     full moon

moon_phase(as.Date("2024-01-01") + 0:6)
#>                  time illumination     phase      phase_name
#> 1 2024-01-01 12:00:00    0.7341901 0.6724189  waning gibbous
#> 2 2024-01-02 12:00:00    0.6480968 0.7021413    last quarter
#> 3 2024-01-03 12:00:00    0.5558461 0.7321865    last quarter
#> 4 2024-01-04 12:00:00    0.4601030 0.7627131    last quarter
#> 5 2024-01-05 12:00:00    0.3639724 0.7938517    last quarter
#> 6 2024-01-06 12:00:00    0.2710526 0.8256982 waning crescent
#> 7 2024-01-07 12:00:00    0.1854030 0.8583074 waning crescent
```
