# Estimate a drifting surface offset of the depths

`surface_drift` is used as
[`import_tag_data()`](https://calvinsbeale.github.io/FishDiveR/reference/import_tag_data.md)'s
`surface_offset`, to correct the depths for drift of the tag's pressure
sensor (zero-offset correction): the depth the tag reads at the surface,
which can move away from 0 m over a deployment.

## Usage

``` r
surface_drift(hours = 24, bounds = c(-5, 2), quantile = 0.02)
```

## Arguments

- hours:

  Length of each window, in hours (default 24).

- bounds:

  The shallowest and deepest depths, in metres, that a window's surface
  reading can be (default -5 to 2). Readings outside them are taken to
  show the animal didn't reach the surface in that window.

- quantile:

  The quantile of each window's depths taken as its surface reading
  (default 0.02, the 2nd percentile), between 0 and 0.5.

## Value

A setting for
[`import_tag_data()`](https://calvinsbeale.github.io/FishDiveR/reference/import_tag_data.md)'s
`surface_offset`.

## Details

The record is split into windows of `hours`, from its first record. Each
window's surface reading is the `quantile` of its depths, after a
running median of 3 records removes single-record spikes. It is kept
only if it is between `bounds`: a window where the animal didn't come
near the surface has none. The offset is interpolated linearly between
the middles of the windows that have one, and kept constant before the
first and after the last, then subtracted from the depths. Depths then
above the surface are set to 0 m, as without a correction.

This suits animals that reach the surface in most windows, such as
air-breathers, or fish that bask or feed at the surface. For animals
that stay deep for days, a window's shallowest depths are not the
surface, and `bounds` decide whether they are taken as it: keep the
upper bound small, or use a fixed offset instead (e.g. the depth the tag
read on deck before deployment). The windows, and the offset found in
each, are kept in the imported archive's
`attr(archive, "depth_check")$surface_offset`.

See Luque and Fried (2011) for zero-offset correction of dive records,
and the 'diveMove' package for other methods.

## References

Luque, S. P., & Fried, R. (2011). Recursive filtering for zero offset
correction of diving depth time series with GNU R package diveMove. PLoS
ONE, 6(1), e15850.
[doi:10.1371/journal.pone.0015850](https://doi.org/10.1371/journal.pone.0015850)

## Examples

``` r
surface_drift()
#> Surface offset estimated in 24 h windows: the 2nd percentile of each window's depths, where between -5 and 2 m 
surface_drift(hours = 12, bounds = c(-3, 1))
#> Surface offset estimated in 12 h windows: the 2nd percentile of each window's depths, where between -3 and 1 m 
```
