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
#> FishDiveR version 1.4.0.9000. Facilitating classification of aquatic animal behaviours from vertical movement data.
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
`attr(archive_days, "depth_check")`.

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
the cluster centre, depth statistics and principal component scores
(and, optionally, the coverage of each day and its position).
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

[`results_report()`](https://calvinsbeale.github.io/FishDiveR/reference/results_report.md)
puts the results in one HTML file to share or keep: the days of each tag
in each cluster, the mean of each statistic in each cluster, the cluster
stability, the depth record of each tag by cluster, the example days and
wavelet spectra already saved, the methods text and each day’s cluster.
The figures are inside the file, so it opens in any web browser without
the project folder, e.g. sent by email.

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
#> Made with FishDiveR 1.4.0.9000 on 2026-12-08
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
