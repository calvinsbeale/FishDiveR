# Changelog

## FishDiveR 1.7.1

- The slowest tests are skipped on CRAN, to shorten its checks. The
  package is otherwise the same as 1.7.0.

## FishDiveR 1.7.0

### Dawn and dusk

- New
  [`twilight_stats()`](https://calvinsbeale.github.io/FishDiveR/reference/twilight_stats.md)
  describes each day’s dawn and dusk: the mean depth and mean absolute
  vertical speed of the real records at night, at dawn, in the day and
  at dusk, how far the depth changes across each dawn and dusk (the mean
  depth in the hour after minus the hour before, by default; positive
  deeper), and, where it changes by at least 10 m, when: the time the
  depth first passes halfway, in minutes from sunrise or sunset. Dawn
  runs from the start of twilight to sunrise and dusk from sunset to the
  end of twilight, from each day’s GPS position (civil, nautical or
  astronomical twilight) or from fixed sunrise and sunset times with a
  set length of twilight. A dawn or dusk belongs to the day whose
  records include its sunrise or sunset, so it works with days from noon
  to noon or in solar time, but not with windows.
- New
  [`plot_twilight()`](https://calvinsbeale.github.io/FishDiveR/reference/plot_twilight.md)
  plots the median depth around sunrise and sunset, with dawn and dusk
  shaded, for one tag or several, and for the days of each cluster given
  the results table.
- Dawn and dusk are described, not clustered.
  [`results_table()`](https://calvinsbeale.github.io/FishDiveR/reference/results_table.md)
  adds each day’s values (its columns starting `twilight_`),
  [`results_report()`](https://calvinsbeale.github.io/FishDiveR/reference/results_report.md)
  has a table of dawn and dusk in each cluster with the plot, and
  [`methods_text()`](https://calvinsbeale.github.io/FishDiveR/reference/methods_text.md)
  and
  [`r_script()`](https://calvinsbeale.github.io/FishDiveR/reference/r_script.md)
  include them.
- In the app, step 4 has **Describe dawn, dusk and migration**, with its
  settings, a **Dawn/dusk** column in the tag table, and the values and
  plot in its viewer. Step 7 has a **Dawn and dusk by cluster** plot.

### Dive shapes

- [`find_dives()`](https://calvinsbeale.github.io/FishDiveR/reference/find_dives.md)
  now gives each dive a shape from the fraction of its duration in the
  bottom phase, as in Wildlife Computers’ Behavior Log: V-shaped up to
  20%, U-shaped up to 50% and square above it (new `shape_cutoffs`
  argument). It also counts each dive’s wiggles: the times its depth
  rises and then falls again by at least 1 m (new `wiggle_m`) in the
  bottom phase. Dives with fewer than 10 records (new
  `min_shape_records`) are too coarse for a shape and are given none.
  Each dive has new `records`, `shape` and `wiggles` columns, and the
  daily summary has the percentages of dives that are V-shaped, U-shaped
  and square and that have wiggles, and the mean number of wiggles.
- New
  [`plot_dive_shapes()`](https://calvinsbeale.github.io/FishDiveR/reference/plot_dive_shapes.md)
  plots the percentage of dives of each shape, with the percentage with
  wiggles, for each day, or for each cluster given the results table.
- [`results_table()`](https://calvinsbeale.github.io/FishDiveR/reference/results_table.md)
  adds the new daily columns,
  [`results_report()`](https://calvinsbeale.github.io/FishDiveR/reference/results_report.md)
  adds the shapes to its table of dives in each cluster with the plot,
  and
  [`methods_text()`](https://calvinsbeale.github.io/FishDiveR/reference/methods_text.md)
  and
  [`r_script()`](https://calvinsbeale.github.io/FishDiveR/reference/r_script.md)
  include them.
- In the app, step 4 has the shape and wiggle settings under **Find
  dives**, and a plot of dive shapes by day above the dives by day. Step
  7 has a **Dive shapes by cluster** plot.

### Consistency between individuals

- New
  [`individual_consistency()`](https://calvinsbeale.github.io/FishDiveR/reference/individual_consistency.md)
  describes whether the tagged animals use the clusters alike. Each
  tag’s proportional similarity index (PSi; Bolnick et al. 2002)
  compares its days in each cluster with all tags together: 1 if it uses
  the clusters as all tags do, lower the more it specialises. Their mean
  (IS) and Cramér’s V summarise all tags. Each is compared with
  simulations in which each tag keeps its number of days and, by
  default, its days follow each other with the chances of each cluster
  after each other cluster, so behaviours last about as long as in the
  records (`null = "independent"` draws each day independently). It also
  measures the repeatability between tags of daily statistics (by
  default the mean, standard deviation and maximum depth, the mean
  absolute vertical speed and the proportion of time near the surface),
  from a one-way analysis of variance, with 95% confidence intervals
  from resampling the tags where there are at least 5. Tags with fewer
  than 5 days with a cluster are left out.
- New
  [`plot_individual_consistency()`](https://calvinsbeale.github.io/FishDiveR/reference/plot_individual_consistency.md)
  plots each tag’s days in each cluster, next to all tags together, with
  each tag’s PSi.
- With more than one tag,
  [`results_report()`](https://calvinsbeale.github.io/FishDiveR/reference/results_report.md)
  has a section on consistency between individuals with the plot, and
  [`methods_text()`](https://calvinsbeale.github.io/FishDiveR/reference/methods_text.md)
  and
  [`r_script()`](https://calvinsbeale.github.io/FishDiveR/reference/r_script.md)
  include it (new `consistency` argument to leave it out).
- In the app, step 7 has a **Consistency between individuals** card,
  with the plot, each tag’s PSi and the repeatability of the daily
  statistics.

### Differences between groups

- New
  [`compare_groups()`](https://calvinsbeale.github.io/FishDiveR/reference/compare_groups.md)
  tests whether groups of tags, such as females and males, sites or
  seasons, use the clusters differently and differ in their daily
  statistics, with each tag as the unit, as days of the same animal
  aren’t independent. Cluster use is compared by PERMANOVA
  (Anderson 2001) on the Bray-Curtis dissimilarities between the tags’
  percentages of days in each cluster, and each daily statistic by a
  one-way analysis of variance of the tags’ means. The p-values come
  from dividing the tags into groups of the same sizes in every possible
  way where there are up to 10,000 ways, otherwise in 999 random ways,
  and the smallest p each test could give is shown, as with few tags p
  can’t be small however different the groups.
- New
  [`plot_compare_groups()`](https://calvinsbeale.github.io/FishDiveR/reference/plot_compare_groups.md)
  plots each group’s use of the clusters, or each tag’s mean of the
  daily statistics by group.
- The groups are kept in `tag_groups.csv` in the project folder: a
  `tag_ID` column and one column per grouping.
  [`results_report()`](https://calvinsbeale.github.io/FishDiveR/reference/results_report.md)
  has a section for each grouping with at least 2 groups, and
  [`methods_text()`](https://calvinsbeale.github.io/FishDiveR/reference/methods_text.md)
  and
  [`r_script()`](https://calvinsbeale.github.io/FishDiveR/reference/r_script.md)
  include them (new `groups` argument to leave them out).
- In the app, step 7 has a **Differences between groups** card, where
  you add groupings and type each tag’s group, with the plots and tests.

### Diel vertical migration

- [`twilight_stats()`](https://calvinsbeale.github.io/FishDiveR/reference/twilight_stats.md)
  also gives each day’s type of diel vertical migration: `"normal"`
  (deeper by day), `"reverse"` (deeper by night) or `"none"`. The day’s
  real records in the day (sunrise to sunset) and at night (from the end
  of dusk to the start of dawn), leaving out dawn and dusk, are averaged
  in hourly bins (`dvm_bin_minutes`), and the bins, rather than the
  records, which aren’t independent, are compared by a Wilcoxon rank-sum
  test. A day is a normal or reverse migration where the median depths
  of the day’s and the night’s bins differ by at least 10 m
  (`dvm_min_difference`) with p below 0.05 (`dvm_alpha`). New daily
  columns `dvm_difference` (day minus night, m), `dvm_p` and `dvm_type`.
- New
  [`plot_dvm()`](https://calvinsbeale.github.io/FishDiveR/reference/plot_dvm.md)
  plots each day’s difference coloured by its type, or, given the
  results table, the percentage of the days in each cluster of each
  type.
- [`results_table()`](https://calvinsbeale.github.io/FishDiveR/reference/results_table.md)
  adds the new columns,
  [`results_report()`](https://calvinsbeale.github.io/FishDiveR/reference/results_report.md)
  adds the types to its table of dawn and dusk in each cluster with the
  plot, and
  [`methods_text()`](https://calvinsbeale.github.io/FishDiveR/reference/methods_text.md)
  and
  [`r_script()`](https://calvinsbeale.github.io/FishDiveR/reference/r_script.md)
  include them.
- In the app, step 4’s **Describe dawn, dusk and migration** also has
  **Migration bins (min)** and **Smallest migration (m)**, and a plot of
  each day’s migration for the tag shown. Step 7 has a **Diel vertical
  migration by cluster** plot.

### Change points

- New
  [`change_points()`](https://calvinsbeale.github.io/FishDiveR/reference/change_points.md)
  finds the days on which each tag’s daily statistics shift to a new
  level and stay there, such as the start of a migration, a change of
  habitat or the end of a season, and splits each record into segments
  between them. The statistics are scaled by their day-to-day noise and
  the changes in their mean found by PELT (Killick et al. 2012), with a
  penalty for each change (`penalty`, a multiple of the Bayesian
  information criterion’s) and segments of at least `min_days` days.
  Each change gives the statistic that shifted most and the main cluster
  either side; each segment, its means and its days in each cluster.
- New
  [`plot_change_points()`](https://calvinsbeale.github.io/FishDiveR/reference/plot_change_points.md)
  plots a tag’s daily statistics with each segment’s mean and the
  changes.
- [`results_report()`](https://calvinsbeale.github.io/FishDiveR/reference/results_report.md)
  has a section on change points, and
  [`methods_text()`](https://calvinsbeale.github.io/FishDiveR/reference/methods_text.md)
  and
  [`r_script()`](https://calvinsbeale.github.io/FishDiveR/reference/r_script.md)
  include them; their new `changes` argument takes the settings, or
  FALSE to leave them out. Change points need days, not windows.
- In the app, step 7 has a **Change points** card, with the penalty and
  shortest segment, which the report, methods text and R script also
  use.

### Temperature preference

- New
  [`temperature_preference()`](https://calvinsbeale.github.io/FishDiveR/reference/temperature_preference.md)
  measures whether the animal spent more or less time at each
  temperature than the water column it moved through offered, by Manly’s
  selection ratios (Manly et al. 2002), for each tag (and all tags
  together) or for the days of each cluster. The water available each
  day is the depth bins of its temperature profile from
  [`thermal_structure()`](https://calvinsbeale.github.io/FishDiveR/reference/thermal_structure.md),
  from the shallowest to the deepest reached, each counted once; its use
  is the time in each. Both are put in temperature classes
  (`class_width`, 1 °C by default). The intervals come from resampling
  days (and, with at least 5 tags, tags), with a Bonferroni correction,
  and each class is selected, avoided or neither.
- New
  [`plot_temperature_preference()`](https://calvinsbeale.github.io/FishDiveR/reference/plot_temperature_preference.md)
  plots each class’s selection ratio with its interval, for each tag or
  cluster.
- [`read_thermal()`](https://calvinsbeale.github.io/FishDiveR/reference/read_thermal.md)
  is exported, to read a tag’s saved water column.
- [`results_report()`](https://calvinsbeale.github.io/FishDiveR/reference/results_report.md)
  has a section on temperature preference, by tag and by cluster, and
  [`methods_text()`](https://calvinsbeale.github.io/FishDiveR/reference/methods_text.md)
  and
  [`r_script()`](https://calvinsbeale.github.io/FishDiveR/reference/r_script.md)
  include it; their new `preference` argument takes the class width, or
  FALSE to leave it out.
- In the app, step 7 has a **Temperature preference** card, for each tag
  or each cluster, with the class width, which the report, methods text
  and R script also use.

### A check with a hidden Markov model

- New
  [`hmm_check()`](https://calvinsbeale.github.io/FishDiveR/reference/hmm_check.md)
  fits a hidden Markov model (Langrock et al. 2012), which allows for
  each day’s behaviour depending on the day before, with as many states
  as clusters, and compares its states with the k-means clusters: a
  check that the clusters don’t depend on treating days as independent.
  It is fitted by the EM algorithm to the principal components of the
  standardised data k-means clustered that explain 90% of their variance
  (`variance`), starting from the clusters, with each tag’s days a
  sequence broken where days are missing, and each day’s state found by
  the Viterbi algorithm. It gives the agreement (the percentage of days
  in their cluster’s state, and the adjusted Rand index), each state’s
  chance of lasting another day and mean duration, and the BIC of the
  model against the same states without dependence between days.
- New
  [`plot_hmm_check()`](https://calvinsbeale.github.io/FishDiveR/reference/plot_hmm_check.md)
  plots each day’s cluster and state, or each cluster’s days in each
  state.
- [`results_report()`](https://calvinsbeale.github.io/FishDiveR/reference/results_report.md)
  has a section on the check, and
  [`methods_text()`](https://calvinsbeale.github.io/FishDiveR/reference/methods_text.md)
  and
  [`r_script()`](https://calvinsbeale.github.io/FishDiveR/reference/r_script.md)
  include it; their new `hmm` argument leaves it out. The check needs
  days, not windows, and k-means results rather than classified days.
- In the app, step 7 has a **Check with a hidden Markov model** card.

### How many days and tags are needed

- New
  [`sample_size()`](https://calvinsbeale.github.io/FishDiveR/reference/sample_size.md)
  measures how many days of a record, and how many tags, are needed to
  describe the time budget (the percentage of days in each cluster).
  Every block of consecutive days of each tag is compared with the whole
  record by the proportional similarity index (Bolnick et al. 2002),
  giving the shortest block whose mean PSi reaches `target` (0.9 by
  default), and the shortest that reaches it in 95% of blocks. With at
  least 3 tags, the time budget of subsets of tags is compared with that
  of all tags in the same way. The comparison is with the records in
  hand, so where the days needed are close to a record’s length, a
  longer record would probably have changed its time budget.
- New
  [`plot_sample_size()`](https://calvinsbeale.github.io/FishDiveR/reference/plot_sample_size.md)
  plots the PSi against the number of days, or of tags.
- [`results_report()`](https://calvinsbeale.github.io/FishDiveR/reference/results_report.md)
  has a section on the days and tags needed, and
  [`methods_text()`](https://calvinsbeale.github.io/FishDiveR/reference/methods_text.md)
  and
  [`r_script()`](https://calvinsbeale.github.io/FishDiveR/reference/r_script.md)
  include it; their new `sample_size` argument takes the target, or
  FALSE to leave it out.
- In the app, step 7 has a **How many days and tags are needed** card,
  with the target, which the report, methods text and R script also use.

### Bug fixes

- [`classify_days()`](https://calvinsbeale.github.io/FishDiveR/reference/classify_days.md)
  no longer flags one of the model’s own days as unusual, or gives it
  too high a percentile, because of rounding when its distance is
  recalculated. This happened on some systems, such as Macs, when
  classifying the same days the model was made from.

## FishDiveR 1.6.0

### Correcting the surface offset

- [`import_tag_data()`](https://calvinsbeale.github.io/FishDiveR/reference/import_tag_data.md)
  has a new `surface_offset` argument, to correct the depths for the
  depth the tag reads at the surface, which can drift during a
  deployment (zero-offset correction). It takes a fixed offset in metres
  to subtract from every depth, e.g. what the tag read on deck, or the
  new
  [`surface_drift()`](https://calvinsbeale.github.io/FishDiveR/reference/surface_drift.md),
  which estimates the offset as it drifts: each window of time’s surface
  reading is the 2nd percentile of its depths (after a running median of
  3 records), kept if it is between -5 and 2 m, then interpolated
  between windows and subtracted. Windows where the animal didn’t reach
  the surface get the offset of the windows either side, with a warning
  if that is most of them. The default, 0, leaves the depths as
  recorded, as before.
- The windows and the offset found in each are kept in
  `attr(archive, "depth_check")$surface_offset`, and the setting with
  the import settings.
  [`methods_text()`](https://calvinsbeale.github.io/FishDiveR/reference/methods_text.md)
  and
  [`r_script()`](https://calvinsbeale.github.io/FishDiveR/reference/r_script.md)
  include it, and
  [`classify_days()`](https://calvinsbeale.github.io/FishDiveR/reference/classify_days.md)
  warns if a tag’s surface offset differs from the model’s tags’.
- In the app, step 2 has a **Surface offset** setting (none, a fixed
  offset, or estimated drift with its window and range), and the
  sampling check of each tag lists the windows without a surface
  reading.

### Dives

- New
  [`find_dives()`](https://calvinsbeale.github.io/FishDiveR/reference/find_dives.md)
  finds each dive of a depth record, a period deeper than a threshold (5
  m by default), and measures its duration, maximum and mean depth,
  bottom phase (from the first to the last record deeper than 80% of its
  maximum depth), descent and ascent times and rates, and the surface
  interval after it. Dives running into the ends of the record, or with
  records in long gaps, are marked and left out of the daily summary:
  each day’s number of dives, percentage of time deeper than the
  threshold, and median dive duration, maximum depth, bottom phase
  fraction, descent and ascent rates and surface interval. For animals
  that stay deep, a deeper threshold finds excursions below it.
- Dives are described, not clustered.
  [`results_table()`](https://calvinsbeale.github.io/FishDiveR/reference/results_table.md)
  adds each day’s dive summary (its columns starting `dive_`),
  [`results_report()`](https://calvinsbeale.github.io/FishDiveR/reference/results_report.md)
  has a table of the dives in each cluster, and
  [`methods_text()`](https://calvinsbeale.github.io/FishDiveR/reference/methods_text.md)
  and
  [`r_script()`](https://calvinsbeale.github.io/FishDiveR/reference/r_script.md)
  include them.
- In the app, step 4 has **Find dives**, with the dive depth, bottom
  phase and shortest dive, a **Dives** column in the tag table, and the
  daily summary and each dive in its viewer.

### The moon

- New
  [`moon_phase()`](https://calvinsbeale.github.io/FishDiveR/reference/moon_phase.md)
  gives the fraction of the moon’s disc lit and its phase (0 to 1, with
  a name from eight equal parts of the cycle: new moon, waxing crescent,
  first quarter and so on) at any times. New
  [`moon_by_day()`](https://calvinsbeale.github.io/FishDiveR/reference/moon_by_day.md)
  gives them at the middle of each day (or window) of a tag and, from a
  GPS file, the percentage of the night (sun below the horizon) when the
  moon was above the horizon, every 10 minutes. The calculations follow
  SunCalc, as the sunrise and sunset times do, so no package is added.
- The moon is described, not clustered.
  [`results_table()`](https://calvinsbeale.github.io/FishDiveR/reference/results_table.md)
  has a new `moon` argument, `TRUE` by default: with `data_folder` it
  adds each day’s `moon_illumination`, `moon_phase`, `moon_phase_name`
  and, with GPS files, `moon_up_night_pct`. New
  [`plot_cluster_moon()`](https://calvinsbeale.github.io/FishDiveR/reference/plot_cluster_moon.md)
  plots the percentage of days of each phase in each cluster.
  [`results_report()`](https://calvinsbeale.github.io/FishDiveR/reference/results_report.md)
  has a table and this plot of the moon in each cluster, and
  [`methods_text()`](https://calvinsbeale.github.io/FishDiveR/reference/methods_text.md)
  and
  [`r_script()`](https://calvinsbeale.github.io/FishDiveR/reference/r_script.md)
  describe it; all three take `GPS` and `moon`.
- In the app, step 7 has a **Clusters by moon phase** plot, and **Add
  the moon** adds it to the results table, methods text, R script and
  report.

### How the clusters follow each other

- New
  [`cluster_sequences()`](https://calvinsbeale.github.io/FishDiveR/reference/cluster_sequences.md)
  describes the order of the clusters in each tag’s record: the number
  of times each cluster is followed by each other on the next day (or
  window) and the chance of each, runs of consecutive days in the same
  cluster, and the days in each cluster in each month. A day without a
  cluster breaks the sequence. Runs at the ends of a record, or next to
  a day without a cluster, are marked incomplete, as they may have been
  longer, and left out of the mean and median run length. Each cluster’s
  chance of the same cluster on the next day is given with the chance
  expected if days were independent, to show whether a behaviour
  persists. The order of windows comes from each tag’s archive. With
  `output = TRUE` it saves the transitions, runs, persistence and months
  as csv files.
- New
  [`plot_cluster_sequences()`](https://calvinsbeale.github.io/FishDiveR/reference/plot_cluster_sequences.md)
  plots the chance of each cluster on the next day, or the clusters in
  each month.
- [`results_report()`](https://calvinsbeale.github.io/FishDiveR/reference/results_report.md)
  has a section on how the clusters follow each other, and
  [`methods_text()`](https://calvinsbeale.github.io/FishDiveR/reference/methods_text.md)
  describes it; both take `sequences = FALSE` to leave it out.
  [`r_script()`](https://calvinsbeale.github.io/FishDiveR/reference/r_script.md)
  includes it.
- In the app, step 7 has a **How the clusters follow each other** card,
  with both plots, the persistence of each cluster, and the runs and
  transitions to download.

### The water column

- New
  [`thermal_structure()`](https://calvinsbeale.github.io/FishDiveR/reference/thermal_structure.md)
  describes the water column from a tag’s temperature records: for each
  day (or window), a temperature profile from the median temperature of
  the real records in each depth bin (2 m by default, with at least 3
  records), the mixed layer depth (the first depth below 10 m where the
  temperature differs from that at 10 m by at least 0.5 degrees C,
  interpolated between bins; differences either way count), the
  thermocline (the depth of the steepest change in temperature, if at
  least 0.05 degrees C per m), the temperatures at the reference depth
  and the deepest depth, and the mean temperature the animal
  experienced. Depths an animal passes through too fast to record leave
  gaps in a profile: the mixed layer depth and thermocline aren’t
  measured across gaps of more than 10 m, and each day’s largest gap is
  given. All the settings can be changed. The profile covers only the
  depths the animal visited.
- New
  [`plot_thermal_structure()`](https://calvinsbeale.github.io/FishDiveR/reference/plot_thermal_structure.md)
  plots each day’s profile with the mixed layer depth and thermocline
  and, given the results table, each day’s cluster above.
- The water column is described, not clustered.
  [`results_table()`](https://calvinsbeale.github.io/FishDiveR/reference/results_table.md)
  adds each day’s values (its columns starting `thermal_`),
  [`results_report()`](https://calvinsbeale.github.io/FishDiveR/reference/results_report.md)
  has a table of the water column in each cluster with each tag’s
  profiles by cluster, and
  [`methods_text()`](https://calvinsbeale.github.io/FishDiveR/reference/methods_text.md)
  and
  [`r_script()`](https://calvinsbeale.github.io/FishDiveR/reference/r_script.md)
  include it.
- In the app, step 4 has **Describe the water column** for tags with
  temperature, with its settings, a **Water column** column in the tag
  table, and the profiles and daily values in its viewer. Step 7 has a
  **Water column by cluster** plot.

### Pop-up satellite tags

- [`import_tag_data()`](https://calvinsbeale.github.io/FishDiveR/reference/import_tag_data.md)
  reads Wildlife Computers ‘-Series.csv’ files, the depth (and
  temperature) time series of pop-up satellite archival tags such as the
  MiniPAT and sPAT, as transmitted by satellite or from the Data Portal.
  They are recognised by their column names: the date-times come from
  the ‘Day’ and ‘Time’ columns and the depths from ‘Depth’, so the
  column numbers aren’t needed, and the temperatures are read if
  `temp_col` is set. A repeated record at the same time is left out.
- New
  [`read_psat_series()`](https://calvinsbeale.github.io/FishDiveR/reference/read_psat_series.md)
  reads a Series file on its own, keeping each value’s resolution
  (‘DRange’ and ‘TRange’: transmitted values are compressed, so deep
  records can be known only to within several metres). The resolution is
  kept with the import settings, and
  [`methods_text()`](https://calvinsbeale.github.io/FishDiveR/reference/methods_text.md)
  describes the tags’ Series files and their resolution.
  [`r_script()`](https://calvinsbeale.github.io/FishDiveR/reference/r_script.md)
  imports them without column numbers.
- Files with pressure in decibars instead of depth, such as Lotek PSAT
  dive logs, can be imported with the pressure column as the depth (1
  dbar is about 0.99 m of seawater).
- [`create_wavelet()`](https://calvinsbeale.github.io/FishDiveR/reference/create_wavelet.md)
  now warns when the lower period is shorter than twice the sampling
  interval, the shortest period a record can show (it warned only below
  the sampling interval), e.g. below 10 minutes for records every 5
  minutes. Step 3 of the app says so too, with the shortest lower period
  to choose.
- In the app, step 1 says when a tag’s archive is a Series file, read by
  its column names.

### Checking a tag’s fate

- New
  [`check_tag_fate()`](https://calvinsbeale.github.io/FishDiveR/reference/check_tag_fate.md)
  looks through a tag’s record for periods that may not be the animal’s
  own behaviour, to check before analysis: the tag floating at the
  surface after coming off or releasing early, staying at one depth (a
  dead animal, or a shed tag, on the bottom), or warmer than any water
  it recorded on earlier days (eaten by a warm-bodied predator). It
  summarises the real records of each hour, and flags periods of at
  least `still_hours` (24) with depths within `still_range` (5 m), at
  the surface if no deeper than `surface_depth` (2 m), and, with
  temperature, periods of at least `warm_hours` (3) in which every
  temperature is more than `warm_margin` (2 °C) warmer. A period that
  lasts to the end of the record, or any warm period, gives a suggested
  release time, to set if the check agrees. These are signs, not proof:
  animals also rest at the surface or on the bottom.
- New
  [`plot_tag_fate()`](https://calvinsbeale.github.io/FishDiveR/reference/plot_tag_fate.md)
  plots each hour’s range of depths, coloured by temperature, with the
  periods found shaded.
- The check is saved with the tag as ‘tag_fate.rds’ and ‘tag_fate.csv’.
  [`methods_text()`](https://calvinsbeale.github.io/FishDiveR/reference/methods_text.md)
  describes it, with references to Musyl et al. (2011) and Kerstetter et
  al. (2004), and
  [`r_script()`](https://calvinsbeale.github.io/FishDiveR/reference/r_script.md)
  runs it after the import.
- In the app, step 2 has a **Tag fate** tab with the settings, the
  periods found, the plot and Save PNG.

### Bug fixes

- [`methods_text()`](https://calvinsbeale.github.io/FishDiveR/reference/methods_text.md)
  described the moon even without a clustering; it now does so only with
  one, as the moon describes the clusters.
- [`create_depth_stats()`](https://calvinsbeale.github.io/FishDiveR/reference/create_depth_stats.md)
  with diel statistics and `output = TRUE` saved the tag’s archive again
  without its temperature column, so after the daily statistics (step 4
  in the app) a tag had lost its temperature for time at temperature,
  colouring by temperature and the water column. It now keeps it. Import
  tags that lost it again, then make their daily statistics again.

## FishDiveR 1.5.0

### Classifying new tags with a saved model

- New
  [`cluster_model()`](https://calvinsbeale.github.io/FishDiveR/reference/cluster_model.md)
  keeps a clustering as a model: the principal components of the wavelet
  statistics, the standardisation of the k-means input, the cluster
  centres, and the settings each tag was analysed with. It holds no
  records or statistics, only each day’s cluster and distance from its
  centre, so it is small (19 KB for 173 days of 3 tags) and can be
  shared, e.g. with a paper.
- New
  [`classify_days()`](https://calvinsbeale.github.io/FishDiveR/reference/classify_days.md)
  puts each day of other tags into a model’s clusters: it projects the
  day’s wavelet statistics onto the model’s principal components and,
  with its depth statistics standardised as in the model, finds the
  nearest cluster centre, as k-means does. New tags get the same
  behaviour classes and cluster numbers. A day farther from its
  cluster’s centre than any day of the model is flagged as `unusual`. It
  stops if a tag’s wavelet periods differ from the model’s, and warns of
  other settings that differ (sampling interval, day definition, gap
  filling, surface threshold, day and night).
- The result of
  [`classify_days()`](https://calvinsbeale.github.io/FishDiveR/reference/classify_days.md)
  works like a k-means result in
  [`plot_cluster_TDR()`](https://calvinsbeale.github.io/FishDiveR/reference/plot_cluster_TDR.md),
  [`plot_clusters()`](https://calvinsbeale.github.io/FishDiveR/reference/plot_clusters.md)
  (which saves its figures in the `Classified` folder),
  [`results_table()`](https://calvinsbeale.github.io/FishDiveR/reference/results_table.md),
  [`methods_text()`](https://calvinsbeale.github.io/FishDiveR/reference/methods_text.md)
  (which describes the classification),
  [`r_script()`](https://calvinsbeale.github.io/FishDiveR/reference/r_script.md)
  (which classifies with the model file instead of running the PCA and
  k-means) and
  [`compare_clusters()`](https://calvinsbeale.github.io/FishDiveR/reference/compare_clusters.md).
- In the app, each k-means run in step 6 saves its model, and the new
  **Classify new tags** tab classifies the project’s tags with a saved
  model. The classified days appear in step 7, with their results table,
  plots, methods text and R script.

### Keeping only the daily statistics

- [`create_wavelet()`](https://calvinsbeale.github.io/FishDiveR/reference/create_wavelet.md)
  has a new `save_wavelet` option. With `save_wavelet = FALSE` the
  wavelet isn’t saved, only its figures, to save disk space: make its
  statistics with
  [`create_wavelet_stats()`](https://calvinsbeale.github.io/FishDiveR/reference/create_wavelet_stats.md)
  straight away from the wavelet it returns. Redrawing its figures, or
  making its statistics again with other settings, needs it made again.
- In the app, untick **Keep each tag’s wavelet** in step 3 to make each
  tag’s daily wavelet statistics with its wavelet and keep only them.
  Step 4 keeps them, and says when its settings need the wavelet made
  again.

### One-file HTML report

- New
  [`results_report()`](https://calvinsbeale.github.io/FishDiveR/reference/results_report.md)
  writes the results as one HTML file to share or keep: the days of each
  tag in each cluster, the mean of each statistic in each cluster, the
  cluster stability, each tag’s depth record by cluster, the example
  days and wavelet spectra already saved, the methods text and each
  day’s cluster. The figures are inside the file, so it opens in any web
  browser without the project folder. It works for days classified with
  a saved model too.
- In the app, step 7 has a **Download report (HTML)** button, and the R
  script from
  [`r_script()`](https://calvinsbeale.github.io/FishDiveR/reference/r_script.md)
  makes the report at its end.

### Windows shorter than a day

- [`import_tag_data()`](https://calvinsbeale.github.io/FishDiveR/reference/import_tag_data.md)
  has a new `window` argument, to split each day into shorter windows
  that are each analysed like a day: a number of hours that divides the
  day evenly (1, 2, 3, 4, 6, 8 or 12), or the new
  [`diel_windows()`](https://calvinsbeale.github.io/FishDiveR/reference/diel_windows.md)
  for a day window from sunrise to sunset and a night window from sunset
  to sunrise.
  [`diel_windows()`](https://calvinsbeale.github.io/FishDiveR/reference/diel_windows.md)
  takes fixed times, or a GPS file for the sun’s times at the animal’s
  position, with sunrise, civil, nautical or astronomical twilight. Each
  record gets a `window` column (e.g. `"12:00"`, or `"day"` and
  `"night"`), and `date_only` is the date of the day the window belongs
  to (for diel windows, the local date it starts on). Near the poles, a
  date the sun doesn’t rise or set is one day or one night window.
- The wavelet and depth statistics, PCA, k-means, cluster stability,
  [`results_table()`](https://calvinsbeale.github.io/FishDiveR/reference/results_table.md),
  [`results_report()`](https://calvinsbeale.github.io/FishDiveR/reference/results_report.md),
  [`methods_text()`](https://calvinsbeale.github.io/FishDiveR/reference/methods_text.md),
  [`r_script()`](https://calvinsbeale.github.io/FishDiveR/reference/r_script.md),
  [`cluster_model()`](https://calvinsbeale.github.io/FishDiveR/reference/cluster_model.md)
  and
  [`classify_days()`](https://calvinsbeale.github.io/FishDiveR/reference/classify_days.md)
  match each tag’s days by date and window.
  [`plot_cluster_TDR()`](https://calvinsbeale.github.io/FishDiveR/reference/plot_cluster_TDR.md)
  colours each window by its cluster, and
  [`plot_clusters()`](https://calvinsbeale.github.io/FishDiveR/reference/plot_clusters.md)
  plots the example windows of each cluster against the time since each
  window started.
- Diel depth statistics (`diel = TRUE`) can’t be used with windows, as
  they compare the day and the night within each day; with
  [`diel_windows()`](https://calvinsbeale.github.io/FishDiveR/reference/diel_windows.md)
  the day and the night are already analysed separately. Tags with
  windows and tags with whole days can’t be combined, and a cluster
  model of windows only classifies windows.
- In the app, **Analyse** in step 2 chooses whole days, windows of 1 to
  12 hours, or day and night separately, from each tag’s GPS file or
  fixed times. Step 4 says when diel statistics can’t be used, and when
  some tags have windows and others don’t.

### Other changes

- [`plot_clusters()`](https://calvinsbeale.github.io/FishDiveR/reference/plot_clusters.md)
  no longer needs `output_folder` when `output = FALSE`: its figures go
  to a temporary folder.
- The standalone Windows app’s installer is built by GitHub Actions from
  the source on GitHub (`.github/workflows/windows-installer.yaml`), so
  it can be code signed. Pushing a version tag puts the installer on
  that version’s GitHub release.
- The README and
  [`vignette("app")`](https://calvinsbeale.github.io/FishDiveR/articles/app.md)
  describe the standalone Windows app and how to install it.

## FishDiveR 1.4.0

### Highlights

- Records with gaps, duplicate times or changes of sampling rate are put
  on a regular time grid, with short gaps filled and long ones left out
  of the statistics
  ([`regularise_archive()`](https://calvinsbeale.github.io/FishDiveR/reference/regularise_archive.md)).
- Days can run from noon to noon, and in local solar time from a GPS
  track
  ([`import_tag_data()`](https://calvinsbeale.github.io/FishDiveR/reference/import_tag_data.md)’s
  `day_start` and `solar_longitude`).
- Date-time formats are detected, depths recorded as negative numbers
  are found, and lines of text above the column names are skipped.
- New
  [`cluster_stability()`](https://calvinsbeale.github.io/FishDiveR/reference/cluster_stability.md)
  and
  [`compare_clusters()`](https://calvinsbeale.github.io/FishDiveR/reference/compare_clusters.md)
  show how robust each cluster is, and match clusterings to each other.
- New
  [`results_table()`](https://calvinsbeale.github.io/FishDiveR/reference/results_table.md),
  [`methods_text()`](https://calvinsbeale.github.io/FishDiveR/reference/methods_text.md)
  and
  [`r_script()`](https://calvinsbeale.github.io/FishDiveR/reference/r_script.md)
  give one table of results, a methods paragraph, and an R script that
  repeats the analysis, commented for readers and reviewers of a paper.
- Wavelets are made and saved in about half the time, take about a third
  less disk space, and load faster.
- The app runs long steps in the background, with a Stop button, can run
  steps 2 to 4 for every tag with one click, and keeps each project’s
  settings.
- Fewer dependencies: 26 packages are installed with FishDiveR, down
  from 128.

### Results to make again

Results made with earlier versions in these cases change, so make them
again: - Diel statistics from fixed `sunrise_time` and `sunset_time` for
tags in a different time zone from the computer (they were read in the
computer’s time zone). - Diel statistics with `sunset_type` set to
`"civil"`, `"nautical"` or `"astronomical"` (the times were one step
out). The default is unchanged. - Diel statistics for records with a day
of maximum depth 0 m, which shifted later days’ diel statistics. -
Wavelet statistics, PCA and clusters of records with gaps or clock
changes, as days are now found by date. -
[`plot_clusters()`](https://calvinsbeale.github.io/FishDiveR/reference/plot_clusters.md)
and
[`plot_cluster_TDR()`](https://calvinsbeale.github.io/FishDiveR/reference/plot_cluster_TDR.md)
of results where any day was left out, which gave days the wrong
cluster.

### Running the analysis

- In the app, **Run steps 2 to 4** (step 1) imports the tags, makes
  their wavelets, then their daily statistics, one step after another in
  the background, each with that step’s current settings. It only runs
  each step for the tags not done yet, so after a stop it carries on
  where it left off, and stops at a step whose settings need attention.
- Long steps (import, wavelets, daily statistics, PCA, k-means, cluster
  stability and example-day plots) run in a separate R process, so the
  app can be used while they run. A panel shows the tag being processed,
  the time taken, and for cluster stability the resample and time left,
  with a **Stop** button that stops after the current tag, or at once.
  Each tag’s log appears as it finishes, and a large wavelet’s memory is
  released when it ends. Needs the suggested ‘callr’ package; without
  it, steps run in the app as before.
  `options(FishDiveR.background = FALSE)` turns it off.
- [`create_wavelet()`](https://calvinsbeale.github.io/FishDiveR/reference/create_wavelet.md)
  leaves out the `Wave` and `Ampl` matrices of the WaveletComp object,
  which FishDiveR doesn’t use (`Ampl` is the square root of `Power`),
  and saves the wavelet uncompressed, as it hardly compresses. For 29
  days at 1 s sampling thinned to 5 s, the wavelet step took 45 s
  instead of 92 s, the file was 1.2 GB instead of 1.9 GB, loading it for
  the daily statistics took 4 s instead of 11 s, and the statistics were
  identical. New `full_wavelet = TRUE` keeps the whole object, e.g. for
  [`WaveletComp::reconstruct()`](https://rdrr.io/pkg/WaveletComp/man/reconstruct.html).
  Wavelets saved by earlier versions still work.
- The app’s wavelet step is much faster for long records: it no longer
  prints the whole wavelet to a hidden log after making it, which took
  almost 6 minutes for a 530 MB wavelet (87 days at 1 minute sampling),
  against 8 seconds to make it.
- Each step’s settings are saved in `FishDiveR_settings.txt` in the
  project folder when changed, and restored when the project is opened,
  and each step shows a hint of what to do next.
- The deployment and release times in the app’s step 1, and the fixed
  sunrise and sunset times in step 4, are typed as digits only, with
  separators added as you type, and calendar and clock pickers.

### Results and reproducibility

- New
  [`results_table()`](https://calvinsbeale.github.io/FishDiveR/reference/results_table.md)
  gives one table with a row per day: tag, date, cluster, distance from
  the cluster centre, coverage, position, depth statistics and principal
  component scores.
- New
  [`methods_text()`](https://calvinsbeale.github.io/FishDiveR/reference/methods_text.md)
  writes a methods paragraph from the settings saved by each step, with
  references.
  [`create_depth_stats()`](https://calvinsbeale.github.io/FishDiveR/reference/create_depth_stats.md),
  [`create_wavelet_stats()`](https://calvinsbeale.github.io/FishDiveR/reference/create_wavelet_stats.md)
  and
  [`import_tag_data()`](https://calvinsbeale.github.io/FishDiveR/reference/import_tag_data.md)
  now save their settings for it, and
  [`k_clustering()`](https://calvinsbeale.github.io/FishDiveR/reference/k_clustering.md)
  keeps its settings in the result (`$settings`).
- New
  [`r_script()`](https://calvinsbeale.github.io/FishDiveR/reference/r_script.md)
  writes the FishDiveR code that repeats an analysis, from the same
  saved settings, e.g. to repeat an analysis made in the app, to share
  with a paper, or to carry it on in R. It is commented for readers who
  don’t know FishDiveR: what the analysis does and how to run the
  script, then what each step does and what its settings mean. Paths to
  the tags’ files are relative to one folder set at the top, it checks
  the FishDiveR version, makes the main figures, and ends with
  [`sessionInfo()`](https://rdrr.io/r/utils/sessionInfo.html). Settings
  that weren’t saved are marked for you to fill in.
- In the app, step 7 has downloads of the results table, the methods
  text and the R script.

### Defining a day

- [`import_tag_data()`](https://calvinsbeale.github.io/FishDiveR/reference/import_tag_data.md)
  has new `day_start` and `solar_longitude` arguments. `day_start = 12`
  gives days from noon to noon, which keep the nights of nocturnal and
  crepuscular animals whole. `solar_longitude` (a longitude, a data
  frame of daily longitudes, or a GPS file) gives days in local solar
  time, from solar midnight at each day’s longitude, so days stay in
  step with the sun as an animal moves east or west, including across
  the date line. Each day is labelled with the date it starts on.
  [`regularise_archive()`](https://calvinsbeale.github.io/FishDiveR/reference/regularise_archive.md),
  [`create_wavelet_stats()`](https://calvinsbeale.github.io/FishDiveR/reference/create_wavelet_stats.md),
  [`create_depth_stats()`](https://calvinsbeale.github.io/FishDiveR/reference/create_depth_stats.md)
  and
  [`plot_clusters()`](https://calvinsbeale.github.io/FishDiveR/reference/plot_clusters.md)
  use the same days. In the app, step 2 has **Days run from** and **Time
  of day** settings.

### Depth checks and file headers

- [`import_tag_data()`](https://calvinsbeale.github.io/FishDiveR/reference/import_tag_data.md)
  checks the depths. With the new `depth_sign = "auto"`, a record whose
  depths are mostly below 0 is taken to record depth as negative numbers
  and is reversed, with a warning; `"positive"` or `"negative"` sets it.
  Depths above the surface (below 0, e.g. from sensor drift) are still
  set to 0 m, but are now reported: how many, how shallow and on which
  days, in `attr(archive, "depth_check")`, with a warning if more than
  1% of records or any by more than 5 m. In the app, step 2 has a
  **Depths below the surface are** setting.
- [`import_tag_data()`](https://calvinsbeale.github.io/FishDiveR/reference/import_tag_data.md)
  finds the column names below lines of text at the top of a file
  (e.g. a tag’s serial number and settings), which were read as data
  before. Event notes without a depth just below the column names, as
  some tags write, are kept as data rows. New `skip` sets the number of
  lines instead.

### Daily statistics

- In the app, step 4’s new **Tags without a GPS file use fixed times**
  uses fixed sunrise and sunset times for the tags without a GPS file,
  while the others use theirs. Before, diel statistics needed GPS files
  for all tags or fixed times for all.
  [`methods_text()`](https://calvinsbeale.github.io/FishDiveR/reference/methods_text.md)
  says which tags used which.
- New `surface_threshold` in
  [`create_depth_stats()`](https://calvinsbeale.github.io/FishDiveR/reference/create_depth_stats.md)
  sets the depth counted as near the surface (7.5 m by default, as
  before). In the app, it is in step 4.
- New
  [`read_gps()`](https://calvinsbeale.github.io/FishDiveR/reference/read_gps.md)
  reads and checks a GPS file. More than one position on a date is an
  error. Longitudes from 0 to 360 are converted to -180 to 180. Missing
  days are an error, unless `fill = TRUE` (`fill_gps` in
  [`create_depth_stats()`](https://calvinsbeale.github.io/FishDiveR/reference/create_depth_stats.md),
  and a step 4 option in the app): gaps of up to 7 days are then filled
  along the great circle between the positions either side at constant
  speed, with a warning giving the average speed needed, and a further
  warning above 2 m/s.
- Polar day and night: where the sun doesn’t reach the chosen sunset or
  sunrise type,
  [`create_depth_stats()`](https://calvinsbeale.github.io/FishDiveR/reference/create_depth_stats.md)
  now treats the day as all day (the sun stays above that height) or all
  night (it stays below), with a warning, rather than stopping. Days
  without both day and night records have diel differences of 0, as days
  spent at the surface already did.

### Records with gaps

- New
  [`regularise_archive()`](https://calvinsbeale.github.io/FishDiveR/reference/regularise_archive.md)
  puts a depth record on a regular time grid from local midnight, as the
  wavelet analysis needs. Duplicate times, times out of order and
  changes of sampling rate are resolved. Gaps of up to `max_fill_mins`
  (5 minutes by default, at most 6 hours) are filled by linear
  interpolation, with a warning. Longer gaps are filled only so that the
  wavelet can run, and marked in a `long_gap` column. Each day’s
  coverage by real records is recorded, and days below `min_coverage`
  (70% by default) are left out of the statistics.
- [`import_tag_data()`](https://calvinsbeale.github.io/FishDiveR/reference/import_tag_data.md)
  now runs
  [`regularise_archive()`](https://calvinsbeale.github.io/FishDiveR/reference/regularise_archive.md),
  with new `max_fill_mins` and `min_coverage` arguments. Imported
  records have `filled` and `long_gap` columns, and keep the
  [`sampling_report()`](https://calvinsbeale.github.io/FishDiveR/reference/sampling_report.md)
  of the original records as an attribute. This replaces the warning
  about a non-constant sampling interval.
- [`create_wavelet_stats()`](https://calvinsbeale.github.io/FishDiveR/reference/create_wavelet_stats.md)
  now finds each day by its local date, rather than counting a day’s
  worth of records from the start, so gaps no longer shift later days.
  Wavelet power within the e-folding time of each scale of a long gap
  (about 1.35 times the period either side; Torrence & Compo 1998) is
  left out, and days with too little valid power at any period are left
  out. Power is rescaled to the variance of the real records. New
  `mask_ends` treats the start and end of the record the same way. The
  days left out, and why, are in the attribute `dropped_days`.
- [`create_depth_stats()`](https://calvinsbeale.github.io/FishDiveR/reference/create_depth_stats.md)
  leaves out records filled in long gaps and days below the coverage
  threshold, and no longer measures vertical speed across a gap.
- The PCA scores now keep each row’s tag and date, and
  [`combine_data()`](https://calvinsbeale.github.io/FishDiveR/reference/combine_data.md)
  matches the depth statistics to them by date, as the wavelet
  statistics can leave out days that the depth statistics keep.
- [`thin_archive()`](https://calvinsbeale.github.io/FishDiveR/reference/thin_archive.md)
  keeps the gap flags and day coverage.
  [`plot_TDR()`](https://calvinsbeale.github.io/FishDiveR/reference/plot_TDR.md)
  breaks the line at long gaps, and
  [`plot_time_at()`](https://calvinsbeale.github.io/FishDiveR/reference/plot_time_at.md)
  leaves out their filled values.
- [`k_clustering()`](https://calvinsbeale.github.io/FishDiveR/reference/k_clustering.md)
  now keeps each day’s date (`date_only`) with its tag, and
  [`plot_clusters()`](https://calvinsbeale.github.io/FishDiveR/reference/plot_clusters.md)
  and
  [`plot_cluster_TDR()`](https://calvinsbeale.github.io/FishDiveR/reference/plot_cluster_TDR.md)
  match clusters to days by date. Before, they matched them in order,
  which gave days the wrong cluster when any day had been left out. Days
  not clustered are grey in
  [`plot_cluster_TDR()`](https://calvinsbeale.github.io/FishDiveR/reference/plot_cluster_TDR.md).
  Older k-means results without dates are matched in order as before.
- [`plot_clusters()`](https://calvinsbeale.github.io/FishDiveR/reference/plot_clusters.md)
  and
  [`plot_cluster_TDR()`](https://calvinsbeale.github.io/FishDiveR/reference/plot_cluster_TDR.md)
  break the line at long gaps.
- In the app, step 2 has the gap fill limit and day coverage settings, a
  **Days kept** column, and lists the gaps filled and days left out for
  the selected tag. Tags imported before gaps were filled, or with other
  gap settings, are marked **Outdated**. Step 4 has the option to leave
  out wavelet power near the start and end of each tag.

### Date formats

- [`import_tag_data()`](https://calvinsbeale.github.io/FishDiveR/reference/import_tag_data.md)
  now detects the format of the archive’s date-times, rather than
  reading only `00:01:00 01-Jan-2000`. Dates can be year-month-day,
  day/month/year, month/day/year or day month-name year, separated by
  `-`, `/`, `.` or spaces, with times as hh:mm:ss (with optional decimal
  seconds) or hh:mm before or after the date, including ISO 8601
  (`2000-01-01T00:01:00Z`). Where no day is above 12, the order of day
  and month is taken from the spacing of the records. New `date_format`
  sets the format instead. Date-times that can’t be read are left out
  with a warning.
- [`create_depth_stats()`](https://calvinsbeale.github.io/FishDiveR/reference/create_depth_stats.md)
  detects the format of dates in GPS files the same way. Before, it used
  the first of day/month/year, year/month/day and month/day/year that
  read any date, so could read month/day dates as day/month.
- Month names are read in English whatever the computer’s language.
- In the app, step 1 shows how the chosen archive’s date-times will be
  read, and the Check column flags archives whose date-times can’t be
  read. Deployment and release times in other formats in a loaded tag
  table, e.g. `25/10/2013 02:46:00`, are converted to yyyy-mm-dd
  hh:mm:ss.

### Daylight saving and time zones

- Days with a clock change are now 23 or 25 hours long throughout: in
  [`regularise_archive()`](https://calvinsbeale.github.io/FishDiveR/reference/regularise_archive.md)’s
  day coverage, and in
  [`create_wavelet_stats()`](https://calvinsbeale.github.io/FishDiveR/reference/create_wavelet_stats.md),
  which before split them into 24 hour blocks.
- [`plot_clusters()`](https://calvinsbeale.github.io/FishDiveR/reference/plot_clusters.md)
  now plots each example day against the time since its local midnight,
  so a day with a clock change runs 23 or 25 hours instead of repeating
  or skipping an hour of clock time. Times are taken in each tag’s own
  time zone, so tags from different time zones plot correctly together.
- [`create_depth_stats()`](https://calvinsbeale.github.io/FishDiveR/reference/create_depth_stats.md)
  with fixed `sunrise_time` and `sunset_time` now reads them in the
  tag’s time zone. Before, they were read in the computer’s time zone,
  which shifted day and night for tags in other time zones (e.g. by 9
  hours for a tag in Tokyo analysed on a computer in the UK). Diel
  statistics from fixed times should be made again. Times from GPS files
  were not affected.

### Day and night times from GPS

- [`create_depth_stats()`](https://calvinsbeale.github.io/FishDiveR/reference/create_depth_stats.md)‘s
  `sunset_type` took the wrong times from ’suncalc’: `"civil"` used
  sunrise and sunset, `"nautical"` used civil dawn and dusk, and
  `"astronomical"` used astronomical dawn but nautical dusk. `"civil"`,
  `"nautical"` and `"astronomical"` now use dawn and dusk with the sun
  6, 12 and 18 degrees below the horizon. The new default, `"sunset"`,
  uses sunrise and sunset, so gives the same results as the old default
  (`"civil"`). Diel statistics made with `sunset_type` set explicitly
  should be made again.
- New `sunrise_type` sets when night ends separately from when it starts
  (`sunset_type`), e.g. from civil dusk to sunrise. It is the same as
  `sunset_type` unless set.
- Where the sun doesn’t set, or doesn’t get far enough below the horizon
  for the type chosen (at high latitudes),
  [`create_depth_stats()`](https://calvinsbeale.github.io/FishDiveR/reference/create_depth_stats.md)
  now says so, rather than that the GPS dates don’t match the tag’s.
- In the app, step 4 has separate **Night starts at** and **Night ends
  at** choices for GPS-based times, with a help tip for each, in place
  of the single sunrise and sunset type.

### Cluster stability and comparing clusterings

- New
  [`compare_clusters()`](https://calvinsbeale.github.io/FishDiveR/reference/compare_clusters.md)
  matches the cluster numbers of one clustering to a reference by the
  highest total F1 score (found exactly with the Hungarian algorithm),
  and gives each cluster’s F1 score, the accuracy and the adjusted Rand
  index. K-means results are matched by tag and date, so it can compare,
  e.g., clusters from records thinned with
  [`thin_archive()`](https://calvinsbeale.github.io/FishDiveR/reference/thin_archive.md)
  with those from the full records.
- New
  [`cluster_stability()`](https://calvinsbeale.github.io/FishDiveR/reference/cluster_stability.md)
  reruns k-means on many random subsets of the days, matches each run’s
  clusters to the clusters of all the days, and reports each cluster’s
  mean F1 score and Jaccard similarity (with Hennig’s 2007 guide to
  stability), and each day’s agreement. In the app, step 6 has a
  **Stability** tab.
- New **Cluster colours** setting in the app’s step 6, used by every
  cluster plot: the colours FishDiveR has always used, or colour-blind
  friendly colours.
  [`k_clustering()`](https://calvinsbeale.github.io/FishDiveR/reference/k_clustering.md),
  [`plot_cluster_TDR()`](https://calvinsbeale.github.io/FishDiveR/reference/plot_cluster_TDR.md),
  [`plot_clusters()`](https://calvinsbeale.github.io/FishDiveR/reference/plot_clusters.md)
  and
  [`cluster_stability()`](https://calvinsbeale.github.io/FishDiveR/reference/cluster_stability.md)
  have a new `palette` argument: `"default"`, `"colourblind"` (Okabe-Ito
  for up to 8 clusters, viridis for more) or a vector of colours.

### Fewer dependencies

- FishDiveR no longer needs ‘FactoMineR’, ‘Rfast’, ‘moments’,
  ‘colorspace’, ‘suncalc’, ‘dplyr’ or ‘tidyr’, and ‘rgl’ and ‘geometry’
  are now optional, which cuts the packages installed with it from 128
  to 26. Their calculations are now in FishDiveR, and give the same
  results:
  - [`pca_results()`](https://calvinsbeale.github.io/FishDiveR/reference/pca_results.md)
    runs the PCA itself, with the same scaling and component signs as
    [`FactoMineR::PCA()`](https://rdrr.io/pkg/FactoMineR/man/PCA.html),
    and returns the same form of result (class “PCA”), so saved results
    from earlier versions still work. Results agree with ‘FactoMineR’ to
    within rounding (about 1e-10), and clusters are unchanged. With one
    component, the component’s sign no longer depends on the random
    seed. The PCA is run once rather than twice, which is faster for
    large sets of tags.
  - [`select_k()`](https://calvinsbeale.github.io/FishDiveR/reference/select_k.md)
    measures the distances between days once with
    [`stats::dist()`](https://rdrr.io/r/stats/dist.html), rather than
    for each k, for the silhouette widths.
  - [`create_depth_stats()`](https://calvinsbeale.github.io/FishDiveR/reference/create_depth_stats.md)
    calculates skewness and kurtosis, and sunrise, sunset and twilight
    from GPS positions (from the SunCalc library by Vladimir Agafonkin).
    Times are identical to ‘suncalc’‘s, except that a time 2 days from
    the UTC date is now found where ’suncalc’ gave none (e.g. in time
    zones 14 hours ahead of UTC far east of the date line).
  - Cluster colours come from
    [`grDevices::hcl.colors()`](https://rdrr.io/r/grDevices/palettes.html),
    which gives the same colours.
  - ‘rgl’ and ‘geometry’ are needed only for the 3D cluster plot and its
    polygons. Without them,
    [`k_clustering()`](https://calvinsbeale.github.io/FishDiveR/reference/k_clustering.md)
    skips the 3D plot with a message, and the app shows the days on the
    first two principal components instead.
- [`k_clustering()`](https://calvinsbeale.github.io/FishDiveR/reference/k_clustering.md)’s
  `cluster_means` is now a data frame rather than a tibble.
- FishDiveR now needs R 3.6.0 or later.

### Fixes

- [`create_depth_stats()`](https://calvinsbeale.github.io/FishDiveR/reference/create_depth_stats.md)
  with `diel = TRUE`: a day with a maximum depth of 0 m was left out of
  the diel statistics, which then shifted every later day’s diel
  statistics onto the wrong date. Such days now have diel differences of
  0, and diel statistics are matched to days by date.
- [`create_depth_stats()`](https://calvinsbeale.github.io/FishDiveR/reference/create_depth_stats.md)
  with `diel = TRUE` no longer needs an `output_folder` when
  `output = FALSE`.
- [`plot_clusters()`](https://calvinsbeale.github.io/FishDiveR/reference/plot_clusters.md)
  with several tags: tags with and without diel times can now be plotted
  together (days without times are not shaded, with a message), and days
  of different tags on the same date now have their own panels instead
  of sharing one.
- `pca_results(verbose = TRUE)` reports the variance kept rounded to one
  decimal place.

## FishDiveR 1.3.0

CRAN release: 2026-11-07

### New features

- New
  [`plot_time_at()`](https://calvinsbeale.github.io/FishDiveR/reference/plot_time_at.md)
  plots time at depth or time at temperature: the percentage of time in
  each depth or temperature range, for the whole record, each month, or
  as a heat map of each day. It returns the table of percentages, with
  the plot attached. In the app, step 2 has a new “Time at depth &
  temperature” tab.
- [`plot_TDR()`](https://calvinsbeale.github.io/FishDiveR/reference/plot_TDR.md)
  has a new `colour_temp` argument to colour the depth record by
  temperature, from blue (cold) to red (warm). The app’s depth record
  plot has a “Colour by temperature” option. Both need the tag imported
  with its temperature column.
- The app’s date breaks now include “28 day” and “2 month”, and records
  of over 400 days default to “2 month”.
- [`import_tag_data()`](https://calvinsbeale.github.io/FishDiveR/reference/import_tag_data.md)
  with `output = TRUE` now also saves the settings it used (archive,
  deployment and release times, columns and time zone) as
  `import_settings.rds` in the tag’s folder. The app uses this to warn
  when a tag’s settings change after it was imported: step 1 shows a
  warning when the tag is saved and in its Check column, and step 2
  marks the tag “Outdated” and lists what changed until it is
  re-imported. For tags imported before the settings were saved, the app
  checks the temperature column and time zone against the imported
  record itself.
- `import_tag_data(verbose = TRUE)` now reports the mean, minimum and
  maximum temperature when a temperature column is imported.
- The app’s table of tags in step 1 has a Temperature column, ticked for
  tags imported with temperature data.
- Printing a
  [`sampling_report()`](https://calvinsbeale.github.io/FishDiveR/reference/sampling_report.md)
  now lists each irregularity and incomplete day with its times, up to
  `max_rows` of each (5 by default; 20 in the app), and no longer rounds
  nearly regular records up to “100%” of intervals.

## FishDiveR 1.2.0 (not released on CRAN; included in 1.3.0)

### Breaking change

- [`create_wavelet()`](https://calvinsbeale.github.io/FishDiveR/reference/create_wavelet.md)
  no longer has the `allow_irregular_sampling` argument (it was not
  functional), and no longer stops on non-constant sampling intervals.

### New features

- New
  [`run_app()`](https://calvinsbeale.github.io/FishDiveR/reference/run_app.md)
  opens a point-and-click app for FishDiveR that runs locally in your
  browser (in development). It manages a project folder and a table of
  tags, and covers the whole workflow: importing tags, plotting their
  depth records, the wavelet analysis (with memory estimates and
  optional thinning), daily statistics, PCA across tags, choosing k and
  k-means clustering (with an interactive 3D view), and plotting depth
  records by cluster and example days from each cluster. Needs the
  ‘shiny’, ‘bslib’ and ‘DT’ packages.
- New
  [`thin_archive()`](https://calvinsbeale.github.io/FishDiveR/reference/thin_archive.md)
  block-averages a depth record to a longer sampling interval (e.g. 1 s
  to 15 s) before
  [`create_wavelet()`](https://calvinsbeale.github.io/FishDiveR/reference/create_wavelet.md),
  cutting the wavelet’s memory and run time for long, high-frequency
  records. In the app, step 3 has a thinning option with a suggested
  interval based on the lower period.
- [`create_wavelet()`](https://calvinsbeale.github.io/FishDiveR/reference/create_wavelet.md)
  now records the wavelet’s sampling interval as `sampling_s` in
  `wavelet_meta`, and with `load_existing_wavelet = TRUE` uses the saved
  wavelet’s own sampling interval for the figures.
- [`plot_TDR()`](https://calvinsbeale.github.io/FishDiveR/reference/plot_TDR.md)
  now attaches its ggplot to the returned data as the attribute
  `TDR_plot`.
- [`plot_TDR()`](https://calvinsbeale.github.io/FishDiveR/reference/plot_TDR.md)
  has a new `minmax_bins` argument for fast plotting of large archives:
  it plots only the shallowest and deepest record in each of that many
  time bins, keeping dive extremes that `every_nth` can miss.
  [`plot_cluster_TDR()`](https://calvinsbeale.github.io/FishDiveR/reference/plot_cluster_TDR.md)
  has the same argument.
- New
  [`sampling_report()`](https://calvinsbeale.github.io/FishDiveR/reference/sampling_report.md)
  checks a depth record for a constant sampling interval and reports any
  irregularities: duplicate times, gaps, changes of sampling rate, short
  intervals, times out of order, and days with fewer records than
  expected. In the app, step 2 shows each imported tag’s sampling check.
- [`import_tag_data()`](https://calvinsbeale.github.io/FishDiveR/reference/import_tag_data.md)
  now warns if the sampling interval is not constant, listing the
  intervals detected and their record counts, and suggests
  [`sampling_report()`](https://calvinsbeale.github.io/FishDiveR/reference/sampling_report.md)
  for details.

### Fixes

- [`create_wavelet()`](https://calvinsbeale.github.io/FishDiveR/reference/create_wavelet.md):
  the wavelet power spectrum figure no longer has its end cut off for
  long, high-frequency records (e.g. 29 days at 1 s). Records with
  millions of samples are now thinned for drawing only; the saved
  wavelet is unchanged. Redraw existing figures with
  `load_existing_wavelet = TRUE`.
- [`k_clustering()`](https://calvinsbeale.github.io/FishDiveR/reference/k_clustering.md)
  with `polygon = TRUE` no longer fails when a cluster’s points are flat
  in PC1 to PC3 (e.g. duplicate days); that cluster is drawn without a
  polygon.
- [`plot_clusters()`](https://calvinsbeale.github.io/FishDiveR/reference/plot_clusters.md)
  with `diel_shade = TRUE`: night is now shaded with one rectangle per
  night period, drawn beneath the depth line, instead of one
  semi-transparent rectangle per depth record drawn on top. Shading is
  now about as fast as no shading (e.g. 8 s instead of 19 minutes for 2
  days per cluster at 1 s sampling), night-time dives are no longer
  hidden, and the shade no longer varies with sampling rate or
  `every_nth`.

### Docs/Infra

- New vignettes: “Getting started with FishDiveR” (the full workflow on
  the example data), “Using the FishDiveR app”, and “Large,
  high-frequency records” (memory, thinning and fast plotting).
- Citation updated to the published article, with all 14 authors: Beale
  et al. (2026), *Movement Ecology* 14:8
  <https://doi.org/10.1186/s40462-025-00622-w>.
- New package website at <https://calvinsbeale.github.io/FishDiveR/>,
  rebuilt automatically on every push to main. More about FishDiveR,
  including a tutorial and analysis services, at
  <https://calvinbeale.co.uk/fishdiver/>.
- README updated for the CRAN release; added CRAN badges.
- Documentation rebuilt with roxygen2 8.1.1.

## FishDiveR 1.1.0 — 2026-01-26

CRAN release: 2026-01-26

- First release on CRAN.

## FishDiveR 1.0.0.0

### Changes in version 1.0.0.0

Added optional X-axis limits for TDR plots

## FishDiveR 1.0.1 — 2025-09-25

### Breaking change

- [`select_k()`](https://calvinsbeale.github.io/FishDiveR/reference/select_k.md)
  now returns a single **ggplot** object (a
  [`cowplot::plot_grid`](https://wilkelab.org/cowplot/reference/plot_grid.html))
  instead of a list. Update downstream code/tests accordingly.

### Fixes

- Silenced R CMD check NOTE by replacing data.table `.(...)` with
  `list(...)` in
  [`create_depth_stats()`](https://calvinsbeale.github.io/FishDiveR/reference/create_depth_stats.md).
- Ensured reproducibility in
  [`select_k()`](https://calvinsbeale.github.io/FishDiveR/reference/select_k.md)
  by using
  [`withr::local_seed()`](https://withr.r-lib.org/reference/with_seed.html).

### Docs/Infra

- Rebuilt documentation; `RoxygenNote` updated to 7.3.3.
- Tests updated to check for `ggplot` return class.
- Vignettes refreshed.
