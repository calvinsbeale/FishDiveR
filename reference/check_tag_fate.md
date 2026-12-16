# Check a depth record for signs of the tag's fate

`check_tag_fate` looks through a tag's depth (and temperature) record
for periods that may not be the animal's own behaviour: the tag floating
at the surface, staying at one depth, or warmer than the water. Check
these before analysis, and leave out the records after them by setting
an earlier release time in
[`import_tag_data()`](https://calvinsbeale.github.io/FishDiveR/reference/import_tag_data.md).

## Usage

``` r
check_tag_fate(
  archive,
  tag_ID,
  still_range = 5,
  still_hours = 24,
  surface_depth = 2,
  warm_margin = 2,
  warm_hours = 3,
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

- still_range:

  Depth range in metres within which the depth counts as not changing
  (default 5).

- still_hours:

  The fewest hours in a row for a period at the surface or still at
  depth (default 24).

- surface_depth:

  A still period with a median depth no deeper than this, in metres, is
  at the surface (default 2).

- warm_margin:

  How much warmer, in degrees C, than any water recorded on earlier days
  counts as warm (default 2).

- warm_hours:

  The fewest hours in a row for a warm period (default 3).

- output:

  Logical. If TRUE, the result is saved as 'tag_fate.rds', and its
  periods as 'tag_fate.csv', in the tag's folder in `output_folder`.
  Defaults to FALSE.

- output_folder:

  Output folder path. If `output = TRUE`, `output_folder` must be
  provided. Defaults to NULL.

- verbose:

  Logical. If TRUE, progress messages are shown. Defaults to FALSE.

## Value

A list of class 'FishDiveR_fate':

- events: one row per period flagged: tag_ID, type ("at the surface",
  "still at depth" or "warm"), start and end (times), hours,
  depth_median, depth_range, temp_median, temp_water (for warm periods,
  the warmest water recorded before), and to_end (whether it lasts to
  the end of the record).

- hourly: the hourly summary checked: time (the start of each hour),
  records, depth_min, depth_max, depth_median, temp_median and the type
  of any period it is in.

- suggested_release: the start of the earliest period that lasts to the
  end of the record, or of the first warm period, or NA if none.

- settings: the settings used, the tag ID, the hours checked and the
  time zone.

## Details

The real records (not filled, see
[`regularise_archive()`](https://calvinsbeale.github.io/FishDiveR/reference/regularise_archive.md))
are summarised for each hour. A period is flagged as:

- **at the surface**: at least `still_hours` hours in a row whose depths
  stay within `still_range` metres of each other, with a median no
  deeper than `surface_depth`. A tag that has come off, or released
  early, floats at the surface until it is due to pop up; most pop-up
  satellite tags are shed before then (Musyl et al. 2011).

- **still at depth**: the same, deeper than `surface_depth`. A dead
  animal may sink and lie on the bottom (Musyl et al. 2011), as may a
  shed tag that doesn't float; some animals also rest on the bottom.

- **warm**: at least `warm_hours` hours in a row in which every
  temperature is more than `warm_margin` degrees C warmer than any the
  tag recorded on earlier days (hours already flagged as warm aren't
  counted as water). A tag eaten by a warm-bodied predator, such as a
  lamnid shark or a marine mammal, records its body temperature, warmer
  than the water and not changing with depth; Kerstetter et al. (2004)
  describe predation seen in the records of satellite tags. Moving into
  warmer water can do this too, and a cold-blooded predator's body is as
  cold as the water, so this finds only some predation. Needs
  temperature.

These are signs to check, not proof: look at each period in the record
(see
[`plot_tag_fate()`](https://calvinsbeale.github.io/FishDiveR/reference/plot_tag_fate.md)).
A period that lasts to the end of the record suggests the record after
its start isn't the animal's, and so does any warm period:
`suggested_release` is the earliest such start, to use as the release
time if the check agrees.

## References

Kerstetter, D. W., Polovina, J. J., & Graves, J. E. (2004). Evidence of
shark predation and scavenging on fishes equipped with pop-up satellite
archival tags. Fishery Bulletin, 102(4), 750-756.

Musyl, M. K., Domeier, M. L., Nasby-Lucas, N., Brill, R. W., McNaughton,
L. M., Swimmer, J. Y., Lutcavage, M. S., Wilson, S. G., Galuardi, B., &
Liddle, J. B. (2011). Performance of pop-up satellite archival tags.
Marine Ecology Progress Series, 433, 1-28.

## Examples

``` r
filepath <- system.file("extdata", package = "FishDiveR")
archive_days <- readRDS(file.path(filepath, "data/archive_days.rds"))
check_tag_fate(archive_days, tag_ID = "data")
#> Tag data: 1 period to check:
#> - at the surface from 2000-01-02 00:00 UTC for 2 days, at 1.4 m (within 5 m)
#> Still periods the record goes on after are most likely the animal's own behaviour, such as resting at the surface or on the bottom.
```
