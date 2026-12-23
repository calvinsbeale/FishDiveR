# Using the FishDiveR app

The FishDiveR app runs the whole workflow, from importing tags to
plotting behaviour clusters, without writing code. It runs in your web
browser but entirely on your own computer, so your data never leave your
machine.

This vignette explains how the app is organised and what each step does.
The methods behind each step are explained in
[`vignette("FishDiveR")`](https://calvinsbeale.github.io/FishDiveR/articles/FishDiveR.md).

## Starting the app

The app needs three extra packages. Install them once:

``` r

install.packages(c("shiny", "bslib", "DT"))
```

Then start the app:

``` r

FishDiveR::run_app()
```

It opens in your web browser. To open a project folder straight away,
give its path:

``` r

FishDiveR::run_app(project_folder = "C:/Tag data/My project")
```

To stop the app, close the browser tab and press Esc in the R console
(or click the red stop sign in RStudio).

### Without R: the Windows app

A test version of the app is available as a standalone app for 64-bit
Windows 10 and 11. It includes R and every package it needs, so you
don’t need to install R. Download it from
<https://calvinbeale.co.uk/fishdiver/app/>. It installs for your user
only, with no administrator rights needed, and adds FishDiveR to the
Start menu. The app opens in your web browser, as above, and closing its
browser tab stops it a few seconds later.

The installer isn’t code signed yet, so Windows may show “Windows
protected your PC” when you run it. Click **More info**, then **Run
anyway**.

## Projects and the folder layout

Everything in the app happens in a **project folder**. The app saves
each step’s results there, in the same layout the FishDiveR functions
use when `output_folder` is the project folder. You can move between the
app and R code at any point.

    My project/
      tag_metadata.csv        <- the tag table
      237522/                 <- one folder per tag
        archive_days.rds      <- imported depth record
        1_Wavelets/           <- wavelet and its settings
        2_Wavelet_Figures/    <- wavelet spectrum figures
        3_Stats/              <- daily wavelet and depth statistics
      333237/
        ...
      Combined_tags/          <- results for several tags analysed together
        4_PCA/                <- PCA results and figures
        5_k-means/            <- combined data, k-means results and figures
        6_Cluster-plots.K=4/  <- example days of each cluster

When a PCA is run on a single tag, its `4_PCA`, `5_k-means` and
`6_Cluster-plots` folders are in that tag’s folder instead of
`Combined_tags`.

## The tag table

The tags in a project are listed in a tag table, saved as
`tag_metadata.csv`. You can add tags one at a time in step 1, or load a
whole table from a csv file with these columns:

| Column | Required | Description |
|----|----|----|
| `tag_ID` | Yes | Unique ID of the tag, e.g. `237522` |
| `archive` | Yes | Path of the tag’s csv archive |
| `tag_deploy_UTC` | Yes | Deployment time in UTC, `yyyy-mm-dd hh:mm:ss` (other formats, such as `25/10/2013 02:46:00`, are converted) |
| `tag_release_UTC` | Yes | Release time in UTC, in the same format |
| `time_zone` | Yes | Local time zone, e.g. `Asia/Tokyo` (see [`OlsonNames()`](https://rdrr.io/r/base/timezones.html)) |
| `date_time_col` | No | Column number of the date-time. Defaults to 1 |
| `depth_col` | No | Column number of the depth. Defaults to 2 |
| `temp_col` | No | Column number of the temperature, if any |
| `GPS` | No | Path of a GPS csv file (`date`, `lat`, `lon`) for day and night times |

For example:

    tag_ID,archive,tag_deploy_UTC,tag_release_UTC,time_zone,GPS
    237522,D:/Tags/237522-Archive.csv,2023-06-01 04:30:00,2023-06-30 12:00:00,Australia/Perth,D:/Tags/237522-GPS.csv
    333237,D:/Tags/333237-Archive.csv,2023-07-02 05:10:00,2023-09-01 08:45:00,Australia/Perth,

Each tag is checked as it is added: that its files exist, its times are
in the right format and in order, and its time zone is recognised.

The archive can also be a Wildlife Computers ‘-Series.csv’ file, the
depth time series a pop-up satellite archival tag sends by satellite.
Its columns are found by name, so the column numbers aren’t used; set
any temperature column to read its temperatures. Transmitted series are
coarse and have gaps: in step 2, set the gaps to fill longer than the
sampling interval and lower the minimum coverage if few messages were
received, and in step 3 choose a lower period of at least twice the
sampling interval (e.g. 10 minutes for records every 5 minutes).

## The seven steps

The steps are tabs along the top of the app, in workflow order. The
**Next** button at the bottom right of each step moves on to the next
one.

Each step shows a hint of what to do next, from the results already in
the project. Each step’s settings are saved in `FishDiveR_settings.txt`
in the project folder as you change them, and set again when you open
the project.

### 1. Project & tags

Open or create the project folder, then add tags with the form, load a
tag table csv, or add the example tag to try things out. Select a tag in
the table to edit or remove it. Removing a tag from the table keeps its
results in the project folder.

**Run steps 2 to 4** imports the tags, makes their wavelets, then their
daily statistics, one step after another, in the background: start it
and leave it, e.g. over lunch. Each step uses its own current settings,
so check the settings in steps 2 to 4 first, such as thinning for
high-frequency records. Each step only runs for the tags it hasn’t been
run for, so after a stop, Run steps 2 to 4 carries on where it left off.
If a step’s settings can’t be used, e.g. diel statistics from GPS files
for a tag without one, it stops at that step and says why.

Below the column numbers, the form shows how the archive’s date-times
will be read, e.g. “day/month/year hh:mm:ss: ‘25/10/2013 02:46:00’ is
2013-10-25 02:46:00”. The format is detected from the archive (see
[`?import_tag_data`](https://calvinsbeale.github.io/FishDiveR/reference/import_tag_data.md));
if it can’t be, check the date-time column number. Tags whose date-times
can’t be read are flagged in the table’s Check column.

For the deployment and release times, type only the digits: the dashes,
space and colons of `yyyy-mm-dd hh:mm:ss` are added as you type, and
dates pasted with other separators, such as `2024/3/5 8:30`, are tidied.
Or pick them: a calendar opens as soon as you click or tab into the box,
on the years, then the months, then the days. Once the date is picked or
typed, a clock follows, to click the hour, then the minute, then the
second. The calendar and clock buttons beside the box open them too. A
date without a time is taken as `00:00:00`, and an impossible date or
time is marked in red. The fixed sunrise and sunset times in step 4 have
the same clock.

### 2. Import

Import some or all of the tags. Each archive is cropped to whole local
days between deployment and release, put on a regular time grid, and
saved in the tag’s folder. The log shows each tag’s messages, including
warnings about gaps.

Two settings above the table control the gaps:

- **Fill gaps up to (min)** (5 by default, at most 360): gaps up to this
  long are filled by straight lines between the records either side and
  analysed. Longer gaps are left out of the statistics, as is the
  wavelet power near them: about 1.35 times each period either side, so
  about 1.4 days for a 24 hour period.
- **Keep days with at least (%)** (70 by default): days with less than
  this percentage of real, unfilled records are left out of the
  statistics. A day with a 6 hour gap has 75%.

Three more settings: **Days run from** midnight to midnight or noon to
noon (which keeps the nights of nocturnal animals whole); **Time of
day** in the tag’s time zone or in local solar time from the tag’s GPS
file; and whether **Depths below the surface are** positive or negative
numbers (detected by default). **Surface offset** corrects the depths
for the depth the tag reads at the surface (zero-offset correction):
**Fixed offset** subtracts one depth from every record, and **Estimate
drift** takes each window’s surface reading from its shallowest depths,
if it is within the range set, and subtracts it, interpolated between
windows. Use the estimate only for animals that reach the surface in
most windows. The sampling check lists the windows without a surface
reading in range. Depths above the surface are then set to 0 m, and the
log reports how many there were.

**Analyse** chooses whole days (the default) or shorter windows, each
analysed and clustered like a day, to find behaviour that changes within
a day: windows of 12, 8, 6, 4, 3, 2 or 1 hours, or **Day and night
separately**, with a window from sunrise to sunset and another from
sunset to the next sunrise. Day and night windows take their times from
each tag’s GPS file, at sunrise and sunset or civil, nautical or
astronomical dawn and dusk, or from fixed times for all tags; **Tags
without a GPS file use fixed times** uses fixed times for just those
tags. Their lengths change with the seasons, and each night has the date
it starts on. Diel statistics in step 4 can’t be used with windows, and
tags can only be clustered together if all are imported with the same
windows. See
[`import_tag_data()`](https://calvinsbeale.github.io/FishDiveR/reference/import_tag_data.md)
and
[`diel_windows()`](https://calvinsbeale.github.io/FishDiveR/reference/diel_windows.md).

Changing any of these marks imported tags **Outdated** until they are
re-imported. The **Days kept** column shows how many of each tag’s days
(or windows) will be analysed.

If you change a tag’s archive, deployment or release time, columns or
time zone after importing it, the imported record no longer matches its
settings. Step 1 warns when you save the tag and in the table’s Check
column, and step 2 marks the tag **Outdated** and lists what changed.
Re-import it to use the new settings.

The **Sampling** column checks each imported tag for a constant sampling
interval, e.g. “Regular (5 s)” or “Irregular: 1 duplicate, 2 gaps”.
Select a tag to see its full sampling check, from
[`sampling_report()`](https://calvinsbeale.github.io/FishDiveR/reference/sampling_report.md)
on the original records: where any duplicate times, gaps or changes of
sampling rate are, and which days have fewer records than expected.
Below it are the gaps that were filled, the longer gaps left out, and
the days left out.

The depth record of any imported tag can then be plotted. Set the points
to plot, dates and axes, then click **Create plot**. Plots of large
records can take a while, so the plot only redraws when you click.
**Fast preview** plots the shallowest and deepest record in each of
2,000 time slices, which keeps every dive’s extremes and plots long
deployments in about a second. **Colour by temperature** colours the
record from blue (cold) to red (warm), for tags imported with a
temperature column.

The **Time at depth & temperature** tab shows the percentage of time a
tag spent in each depth or temperature range, for the whole record, each
month, or as a heat map of each day. Leave the range width blank for
about 12 ranges of round values, or set your own, e.g. 25 m or 1 °C.
Plots can be saved to the tag’s folder.

The **Tag fate** tab checks a tag’s record for periods that may not be
the animal’s own behaviour: the tag floating at the surface after coming
off, staying at one depth (a dead animal on the bottom), or warmer than
the water (eaten by a warm-bodied predator). It lists the periods found,
shades them on a plot of the record, and saves the check with the tag
for the methods text. If the record after a period isn’t the animal’s,
set an earlier release time in step 1 and import the tag again.

### 3. Wavelets

Set the lower period, upper period and sub-octaves, then run the wavelet
for selected tags or all tags. The tag table shows each tag’s records,
sampling interval and **estimated memory**, and the settings of any
existing wavelet. A warning appears if a selected tag’s wavelet may need
more than half of your computer’s memory, or if the lower period is
shorter than twice a tag’s sampling interval, the shortest period its
record can show.

To cut memory and run time, tick **Thin records before the wavelet** and
choose an interval. Select tags in the table to see a suggested interval
for them, with the memory it would save; **Use this suggestion** fills
it in. Open **How thinning works** for a full explanation, and see
[`vignette("large-records", package = "FishDiveR")`](https://calvinsbeale.github.io/FishDiveR/articles/large-records.md).

The spectrum panel shows each tag’s wavelet power spectrum or mean power
by period. **Redraw figures** redraws them from the saved wavelet
without recalculating it.

A long record’s wavelet file can be many gigabytes. Untick **Keep each
tag’s wavelet** to keep only its daily wavelet statistics, made straight
away with step 4’s setting for the ends of each tag, and its figures.
The table shows these wavelets as “statistics only”. The statistics can
still be used with any choice of statistics in step 5, but making them
again with other settings, or redrawing the figures, needs the wavelet
made again.

### 4. Daily stats

Create the daily wavelet and depth statistics. Diel (day and night)
statistics use each tag’s GPS file, or fixed sunrise and sunset times
for all tags. With GPS files, tick **Tags without a GPS file use fixed
times** to use fixed times for just those tags; the table’s **Day/night
from** column and the methods text say which tags used which. With GPS
files, choose when night starts and ends: at sunset and sunrise, or at
civil, nautical or astronomical dusk and dawn (when the sun is 6, 12 or
18 degrees below the horizon). The start and end can be chosen
separately. **Fill gaps of up to 7 days in GPS files** fills missing
days along a straight line, with the speed needed in the log. Days near
the poles when the sun doesn’t reach the chosen height are all day or
all night. **Near the surface: shallower than (m)** sets the depth
counted as near the surface (7.5 m by default; less for shallow divers
such as seabirds and turtles). The table shows how many days each tag’s
statistics cover. The wavelet statistics can cover fewer days than the
depth statistics, as they also leave out days near long gaps; days are
matched by date for clustering. **Leave out wavelet power near the start
and end of each tag** treats the ends of each record like gaps, leaving
out about the first and last 1.4 days for a 24 hour upper period. Tick
**Find dives** to find each dive, a period deeper than the depth set,
and measure it (see
[`?find_dives`](https://calvinsbeale.github.io/FishDiveR/reference/find_dives.md)):
the table’s **Dives** column counts them, and the results table and
report in step 7 add each day’s dives and the dives of each cluster.
Each dive is also given a shape from the percentage of it spent in the
bottom phase: V-shaped up to **V-shaped up to (%)**, square above
**Square above (%)**, and U-shaped between (20% and 50% by default, as
in Wildlife Computers’ Behavior Log). Its wiggles are counted too: the
times its depth rises and then falls again by at least **Wiggle size
(m)** in the bottom phase. Dives with fewer records than **Records for a
shape** are given none. Dives are not clustered. For tags with
temperature, tick **Describe the water column** to make each day’s
temperature profile and measure the mixed layer depth, the thermocline
and the temperature the animal experienced (see
[`?thermal_structure`](https://calvinsbeale.github.io/FishDiveR/reference/thermal_structure.md)),
with the depth bins, the records a bin needs, the reference depth, the
change that ends the mixed layer, the least change that counts as a
thermocline, and the largest gap in a profile to measure across. The
water column isn’t clustered either. Tick **Describe dawn, dusk and
migration** to describe each day’s dawn and dusk (see
[`?twilight_stats`](https://calvinsbeale.github.io/FishDiveR/reference/twilight_stats.md)):
the mean depth and vertical speed at night, at dawn, in the day and at
dusk, how far the depth changes across each dawn and dusk, and when, in
minutes from sunrise or sunset, and each day’s diel vertical migration:
normal (deeper by day), reverse (deeper by night) or none, from the
day’s and the night’s records averaged in bins of **Migration bins
(min)**, which must differ by at least **Smallest migration (m)**. Dawn
and dusk come from each tag’s GPS file, with the twilight chosen (civil,
nautical or astronomical), or from the fixed sunrise and sunset times
set there and the fixed twilight’s length for tags without one.
**Compare over (h)** sets how long before and after each dawn and dusk
the mean depths are compared over, and **Smallest change to time (m)**
the smallest change in depth that is timed. Tags imported with windows
are skipped, and dawn and dusk aren’t clustered. Select a tag to view
its statistics, its dives by day, with a plot of their shapes, each
dive, its water column, plotted by day, or its dawn, dusk and migration,
with the depth around sunrise and sunset.

### 5. PCA

Choose the tags to analyse together, the wavelet statistics to include,
and whether to standardise. **Calculate eigenvalues** shows the variance
each component explains and suggests how many to keep: those with
eigenvalues of 1 or more, or more if needed to reach 70% of the
variance. Choose the number of components, then **Run PCA**. The results
are combined with the depth statistics, ready for clustering. The PCA
figures can be viewed on the right.

### 6. Clustering

Choose the PCA results to cluster. **Plot elbow and silhouette** helps
choose the number of clusters. **Run k-means** clusters the days and
shows:

- an interactive 3D plot of the days on the first three principal
  components, coloured by cluster (drag to rotate, scroll to zoom);
  without the optional ‘rgl’ package, a plot of the first two components
  instead,
- the mean standardised value of each variable in each cluster,
- how many days of each tag are in each cluster.

A random seed makes the clusters the same each time.

Each k-means run also saves its model (`cluster_model_k=4.rds` for 4
clusters, in the `5_k-means` folder). The **Classify new tags** tab puts
the days of tags into the clusters of a saved model, from this project
or another, without clustering again (see
[`classify_days()`](https://calvinsbeale.github.io/FishDiveR/reference/classify_days.md)).
The tags need their wavelet and daily statistics from steps 3 and 4,
made with the same wavelet periods as the model’s tags; settings that
differ from the model’s are reported in the log. The tab shows the days
of each tag in each cluster, and how many are unusual: farther from
their cluster’s centre than any day of the model. The classified days
appear in step 7 as **Classified with a saved model**.

**Cluster colours** can be the usual FishDiveR colours or colour-blind
friendly ones, for every cluster plot. The **Stability** tab reruns
k-means on random subsets of the days and shows how often each cluster
is found again: its mean F1 score and Jaccard similarity, with a guide
to what they mean. While it runs, the panel shows the resample it is on
and about how long is left.

### 7. Results

Plot each tag’s depth record with days coloured by cluster, and the most
typical days of each cluster, optionally with night shaded. The time
taken to make the example-day plots is shown under **Create plots**.
**How the clusters follow each other** plots the chance of each cluster
on the day after each cluster, or the clusters in each month, with each
cluster’s runs of consecutive days and how often it follows itself
compared with chance (see
[`?cluster_sequences`](https://calvinsbeale.github.io/FishDiveR/reference/cluster_sequences.md));
the runs and transitions can be downloaded. **Consistency between
individuals**, for results with more than one tag, plots each tag’s days
in each cluster next to all tags together, with each tag’s proportional
similarity index (PSi: 1 if it uses the clusters as all tags together
do, lower the more it specialises), compared with simulations in which
behaviours last about as long as in the records, and the repeatability
between tags of the daily depth statistics (see
[`?individual_consistency`](https://calvinsbeale.github.io/FishDiveR/reference/individual_consistency.md));
each tag’s values can be downloaded. **Differences between groups**
tests whether groups of tags, such as females and males, sites or
seasons, use the clusters differently and differ in their daily
statistics, with each tag as the unit (see
[`?compare_groups`](https://calvinsbeale.github.io/FishDiveR/reference/compare_groups.md)):
add a grouping, type each tag’s group in the table, and choose the
grouping to compare. The groups are saved in `tag_groups.csv` in the
project folder, and the report has a section for each grouping. **How
many days and tags are needed** shows how close the time budget of
shorter blocks of each record, or of fewer tags, comes to that of the
whole data, and how many days or tags reach a chosen similarity (see
[`?sample_size`](https://calvinsbeale.github.io/FishDiveR/reference/sample_size.md)).
**Check with a hidden Markov model** fits a model that allows for each
day depending on the day before, with as many states as clusters, and
shows each day’s cluster and state, or each cluster’s days in each
state, with the agreement and whether the behaviours persist from day to
day more than chance (see
[`?hmm_check`](https://calvinsbeale.github.io/FishDiveR/reference/hmm_check.md)).
**Change points** finds the days on which each tag’s daily statistics
shift to a new level and stay there, such as the start of a migration
(see
[`?change_points`](https://calvinsbeale.github.io/FishDiveR/reference/change_points.md)),
and plots a tag’s statistics with each segment’s mean; **Penalty**
(higher finds fewer changes) and **Shortest segment (days)** are used by
the report, methods text and R script too, and the changes and segments
can be downloaded. **Clusters by moon phase** shows the percentage of
days of each phase of the moon in each cluster, to see whether a
behaviour follows the moon. **Water column by cluster** plots a tag’s
daily temperature profiles, with the mixed layer depth, the thermocline
and each day’s cluster, for tags whose water column was described in
step 4. **Temperature preference** plots Manly’s selection ratio of each
temperature class, the share of the time at it divided by its share of
the water the animal reached, with its interval, for each tag or the
days of each cluster (see
[`?temperature_preference`](https://calvinsbeale.github.io/FishDiveR/reference/temperature_preference.md));
its **Class width** is used by the report, methods text and R script
too. **Dive shapes by cluster** plots the percentage of the dives in
each cluster that are V-shaped, U-shaped and square, with the percentage
with wiggles, for tags whose dives were found in step 4. **Dawn and dusk
by cluster** plots the median depth around sunrise and sunset of the
days in each cluster, with dawn and dusk shaded, for tags whose dawn and
dusk were described in step 4. **Diel vertical migration by cluster**
plots the percentage of the days in each cluster with a normal, reverse
or no migration.

**Results table, methods and report** downloads one table with a row per
day (tag, date, cluster, position, statistics, principal component
scores, dives, the water column, dawn and dusk and the moon), a methods
paragraph describing the settings used, with references, and an R script
of the FishDiveR code that repeats the analysis with those settings
(from
[`r_script()`](https://calvinsbeale.github.io/FishDiveR/reference/r_script.md)).
The script is commented for readers who don’t know FishDiveR,
e.g. reviewers of a paper: it says what each step does and what its
settings mean, checks the FishDiveR version, makes the main figures, and
runs on another computer by changing two folder paths at the top. Keep
it with your results, share it with a paper, or use it to carry on in R.
**Add the moon** (ticked by default) adds each day’s moon illumination
and phase to the table, methods text, script and report and, for tags
with a GPS file, the percentage of the night when the moon was up (see
[`?moon_by_day`](https://calvinsbeale.github.io/FishDiveR/reference/moon_by_day.md));
the moon isn’t clustered.

**Download report (HTML)** downloads the results as one HTML file to
share or keep (from
[`results_report()`](https://calvinsbeale.github.io/FishDiveR/reference/results_report.md)):
the days of each tag in each cluster, the mean of each statistic in each
cluster, their dives, water temperature and the moon, how the clusters
follow each other, the cluster stability, each tag’s depth record by
cluster, the example days and wavelet spectra made so far, the methods
text and each day’s cluster. The figures are inside the file, so it
opens in any web browser without the project folder.

## Tips

- Long steps run in a separate R process, so the rest of the app can be
  used meanwhile, e.g. to look at the results of tags already done. A
  panel in the bottom left shows which tag is being processed and for
  how long. **Stop** finishes the tag it is on, then stops. On the last
  tag, or clicked again, it offers **Stop now**, which ends the step at
  once, part way through a tag, so run that tag again. Only one step
  runs at a time. This needs the ‘callr’ package (installed with
  ‘devtools’); without it, steps run in the app as before, under a
  progress bar, and the app can’t be used until they finish.
- File and folder **Browse** windows open on your computer, in front of
  the browser. A message in the app shows while one is open.
- Results are saved as each step runs, so you can close the app and pick
  up later by opening the same project folder.
