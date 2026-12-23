# One table of the results, with a row per day

`results_table` puts each day's cluster together with its tag, date,
distance from the cluster centre, depth statistics and principal
component scores, and optionally its position and the proportion of its
records that were real, ready for further statistics.

## Usage

``` r
results_table(
  kmeans_result,
  kmeans_data,
  data_folder = NULL,
  GPS = NULL,
  moon = TRUE,
  output = FALSE,
  output_folder = NULL
)
```

## Arguments

- kmeans_result:

  The k-means result, from
  [`k_clustering()`](https://calvinsbeale.github.io/FishDiveR/reference/k_clustering.md),
  or days classified with a saved model by
  [`classify_days()`](https://calvinsbeale.github.io/FishDiveR/reference/classify_days.md).

- kmeans_data:

  The data clustered, from
  [`combine_data()`](https://calvinsbeale.github.io/FishDiveR/reference/combine_data.md).

- data_folder:

  Optional. The folder of the tags' outputs, to add each day's coverage
  (the percentage of its records that were real, not filled), its dives,
  for tags whose dives were found by
  [`find_dives()`](https://calvinsbeale.github.io/FishDiveR/reference/find_dives.md),
  its water column, for tags with
  [`thermal_structure()`](https://calvinsbeale.github.io/FishDiveR/reference/thermal_structure.md),
  its dawn and dusk, for tags with
  [`twilight_stats()`](https://calvinsbeale.github.io/FishDiveR/reference/twilight_stats.md),
  and the moon.

- GPS:

  Optional. The GPS csv file of each tag, as a character vector named by
  tag ID, to add each day's position ('lat', 'lon', and 'gps_filled' for
  positions filled in a gap), and the percentage of the night when the
  moon was up. See
  [`read_gps()`](https://calvinsbeale.github.io/FishDiveR/reference/read_gps.md).

- moon:

  Logical. If TRUE (the default) and `data_folder` is given, the moon's
  illumination and phase on each day are added, and with a GPS file the
  percentage of the night when the moon was up (see
  [`moon_by_day()`](https://calvinsbeale.github.io/FishDiveR/reference/moon_by_day.md)).

- output:

  Logical. If TRUE, the table is saved as a csv file in `output_folder`.
  Defaults to FALSE.

- output_folder:

  The folder to save the table in, if `output = TRUE`.

## Value

A data frame with a row per day: 'tag_ID', 'date_only', 'cluster',
'distance' (from the cluster centre, in the standardised units
clustered), optionally 'coverage', 'lat', 'lon' and 'gps_filled', then
the depth statistics and principal component scores, and optionally the
daily dive summary of
[`find_dives()`](https://calvinsbeale.github.io/FishDiveR/reference/find_dives.md)
(its columns starting 'dive\_'), the water column of
[`thermal_structure()`](https://calvinsbeale.github.io/FishDiveR/reference/thermal_structure.md)
(its columns starting 'thermal\_'), dawn and dusk of
[`twilight_stats()`](https://calvinsbeale.github.io/FishDiveR/reference/twilight_stats.md)
(its columns starting 'twilight\_', and the diel vertical migration,
starting 'dvm\_') and the moon ('moon_illumination', 'moon_phase',
'moon_phase_name' and, with GPS files, 'moon_up_night_pct'; see
[`moon_by_day()`](https://calvinsbeale.github.io/FishDiveR/reference/moon_by_day.md)).

## Examples

``` r
filepath <- system.file("extdata", package = "FishDiveR")
kmeans_data <- readRDS(file.path(filepath, "data/5_k-means/combined_stats.rds"))
kmeans_result <- readRDS(file.path(filepath, "data/5_k-means/kmeans_result.rds"))
head(results_table(kmeans_result, kmeans_data))
#>   tag_ID  date_only cluster  distance depth.mean    depth.sd depth.min
#> 1   data 2000-01-01       4 1.3140265 125.725347 113.6545207         0
#> 2   data 2000-01-02       3 0.7351071   1.348264   0.9045387         0
#> 3   data 2000-01-03       3 0.7351071   1.382986   0.9129343         0
#> 4   data 2000-01-04       4 0.3401857 109.823333  98.1515929         0
#> 5   data 2000-01-05       4 1.1591143 120.779583 108.9017853         0
#> 6   data 2000-01-06       4 1.3152112 103.091528  90.9173418         0
#>   depth.max mean.abs_vv max.dsc_vv max.asc_vv skewness_depth kurtosis_depth
#> 1     262.2  0.09105671 2.75000000  2.7500000    0.006644514       1.015766
#> 2       4.7  0.01711227 0.07166667  0.1183333    0.335364378       2.576435
#> 3       5.0  0.01666782 0.07500000  0.0800000    0.392540376       2.831805
#> 4     238.3  0.09369907 2.75000000  2.7500000    0.015059871       1.027938
#> 5     252.5  0.09257292 2.75000000  2.7500000    0.004616597       1.013530
#> 6     210.2  0.09274769 2.75000000  2.7500000    0.002706015       1.012453
#>   surface_proportion st_mean_diff   st_sd_diff st_range_diff st_absVV_diff
#> 1         0.06388889 -0.799437030 -0.216069221   -0.88558352 -1.005915e-04
#> 2         1.00000000  0.014814352 -0.001683102   -0.06382979  4.238772e-06
#> 3         1.00000000 -0.005455421  0.002653172    0.02000000  1.207562e-04
#> 4         0.07152778 -0.759162638 -0.202992871   -0.88627780 -1.127787e-04
#> 5         0.06666667 -0.796710713 -0.212298681   -0.89900990 -1.281325e-04
#> 6         0.06319444 -0.797754284 -0.210084153   -0.87202664 -8.540743e-05
#>   st_dscVV_diff st_ascVV_diff surf_prop_diff       PC1        PC2        PC3
#> 1  -0.009369438  -0.009337656      0.1142191 -8.372222  15.124284  4.4811575
#> 2  -0.003546099   0.012765957      0.0000000 -3.518815 -14.458047 -0.5181685
#> 3   0.001333333   0.003333333      0.0000000 -3.065793 -14.560971 -2.1191507
#> 4  -0.010232200  -0.010253182      0.1306555 -6.556154   7.559620 -2.3966214
#> 5  -0.009775578  -0.009848185      0.1200655 -5.595800   9.049037 -6.7465604
#> 6  -0.011489058  -0.011457342      0.1208909 -4.625508   2.684293 -6.7870909
```
