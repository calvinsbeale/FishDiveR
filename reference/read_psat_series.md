# Read the depth time series of a pop-up satellite archival tag

`read_psat_series` reads a Wildlife Computers '-Series.csv' file: the
depth (and temperature) time series of a pop-up satellite archival tag
such as a MiniPAT or sPAT, as sent by satellite or downloaded from the
Wildlife Computers Data Portal.
[`import_tag_data()`](https://calvinsbeale.github.io/FishDiveR/reference/import_tag_data.md)
reads these files itself when given one as its `archive`, so this is
only needed to look at one first.

## Usage

``` r
read_psat_series(file, verbose = FALSE)
```

## Arguments

- file:

  Path of a Wildlife Computers '-Series.csv' file of one tag.

- verbose:

  Logical. If TRUE, a summary of the file is shown. Defaults to FALSE.

## Value

A data frame in time order with 'date' (POSIXct, UTC), 'depth' (m),
'temp' (degrees C, if the file has temperatures), 'depth_range' and
'temp_range' (the plus or minus of each value) and 'source' (as in the
file, e.g. "Transmission"), with the tag's ID ('DeployID', or else
'Ptt') and instrument as the attributes 'tag' and 'instrument'.

## Details

The columns are found by name: each record's time from 'Day' and 'Time'
(in UTC), its depth from 'Depth', and its temperature from
'Temperature'. 'DRange' and 'TRange' are kept: each transmitted value is
known to within plus or minus this, as values are compressed to be sent
by satellite, so deep records are coarser. Records without a depth are
left out, and a second record at the same time (e.g. the same message
received twice) is left out.

Transmitted series are coarse (one record every few minutes) and have
gaps where messages weren't received.
[`import_tag_data()`](https://calvinsbeale.github.io/FishDiveR/reference/import_tag_data.md)
puts them on a regular time grid as for any record, filling gaps of up
to `max_fill_mins`; days with less than `min_coverage` of their records
are left out. The wavelet can't show periods shorter than twice the
sampling interval, so choose a lower period of at least that in
[`create_wavelet()`](https://calvinsbeale.github.io/FishDiveR/reference/create_wavelet.md),
e.g. 10 minutes for records every 5 minutes.

Other tags' files can be imported by column number as usual. Files with
pressure in decibars instead of depth, such as Lotek PSAT dive logs, can
be imported with the pressure column as the depth: 1 dbar is about 1 m
of seawater (0.99 m).

## Examples

``` r
# A Series file of three records, as from the Wildlife Computers Data Portal
file <- tempfile(fileext = ".csv")
writeLines(c(
  paste0(
    "DeployID,Ptt,DepthSensor,Source,Instr,Day,Time,LocationQuality,Latitude,",
    "Longitude,Depth,DRange,Temperature,TRange"
  ),
  "15P1019,104659,,Transmission,MiniPAT,07-Aug-2016,08:10:00,,,,105.0,14.00,14.2,0.25",
  "15P1019,104659,,Transmission,MiniPAT,07-Aug-2016,08:15:00,,,,85.0,7.25,14.2,0.25",
  "15P1019,104659,,Transmission,MiniPAT,07-Aug-2016,08:20:00,,,,72.0,7.25,14.2,0.25"
), file)
read_psat_series(file, verbose = TRUE)
#> Wildlife Computers Series file of tag 15P1019: 3 records from 2016-08-07 08:10 to 2016-08-07 08:20 UTC, every 5 min (100% of the records at that interval).
#> Depths known to within +/- 7.25 m (median), up to +/- 14 m.
#>                  date depth temp depth_range temp_range       source
#> 1 2016-08-07 08:10:00   105 14.2       14.00       0.25 Transmission
#> 2 2016-08-07 08:15:00    85 14.2        7.25       0.25 Transmission
#> 3 2016-08-07 08:20:00    72 14.2        7.25       0.25 Transmission
```
