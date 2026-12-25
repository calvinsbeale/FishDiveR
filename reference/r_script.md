# Write an R script of the analysis

`r_script` writes the FishDiveR code that repeats an analysis, with the
settings each step saved in the tags' output folders: the same settings
[`methods_text()`](https://calvinsbeale.github.io/FishDiveR/reference/methods_text.md)
describes. Use it to repeat an analysis made in the app
([`run_app()`](https://calvinsbeale.github.io/FishDiveR/reference/run_app.md)),
to share with a paper so that readers and reviewers can repeat it, or as
a start for scripting, e.g. to change a setting for every tag.

## Usage

``` r
r_script(
  data_folder,
  tag_vector,
  kmeans_result = NULL,
  seed = NULL,
  GPS = NULL,
  moon = TRUE,
  changes = TRUE,
  preference = TRUE,
  hmm = TRUE,
  sample_size = TRUE,
  output = FALSE
)
```

## Arguments

- data_folder:

  The folder of the tags' outputs (the project folder).

- tag_vector:

  The tags analysed together.

- kmeans_result:

  Optional. The k-means result, or days classified with a saved model by
  [`classify_days()`](https://calvinsbeale.github.io/FishDiveR/reference/classify_days.md);
  if NULL, the k-means result saved in the '5_k-means' folder is used.

- seed:

  Optional. The random seed set before k-means, to report it.

- GPS:

  Optional. GPS file paths named by tag ID, for local solar time and
  diel statistics. Defaults to those in the project's
  'tag_metadata.csv', if any.

- moon:

  Logical. If FALSE, the script leaves the moon out of the results
  table, methods text and report (see
  [`results_table()`](https://calvinsbeale.github.io/FishDiveR/reference/results_table.md)).

- changes:

  If TRUE (the default), the script finds the change points in each
  tag's behaviour (see
  [`change_points()`](https://calvinsbeale.github.io/FishDiveR/reference/change_points.md)),
  for days rather than windows; or a list of its `penalty` and
  `min_days`, e.g. `list(penalty = 2)`; or FALSE to leave them out.

- preference:

  If TRUE (the default), the script measures the temperature preference
  (see
  [`temperature_preference()`](https://calvinsbeale.github.io/FishDiveR/reference/temperature_preference.md))
  of tags with a water column; or a list of its `class_width`, e.g.
  `list(class_width = 2)`; or FALSE to leave it out.

- hmm:

  Logical. If TRUE (the default), the script checks the clusters with a
  hidden Markov model (see
  [`hmm_check()`](https://calvinsbeale.github.io/FishDiveR/reference/hmm_check.md)),
  for k-means results of days.

- sample_size:

  If TRUE (the default), the script finds the days and tags needed to
  describe the time budgets (see
  [`sample_size()`](https://calvinsbeale.github.io/FishDiveR/reference/sample_size.md));
  or a list of its `target`, e.g. `list(target = 0.8)`; or FALSE to
  leave them out.

- output:

  Logical. If TRUE, the script is saved as 'FishDiveR_script.R' in the
  folder of the tags' PCA and k-means results ('Combined_tags' for more
  than one tag, 'Classified' for days classified with a saved model).
  Defaults to FALSE.

## Value

The script, as a character string.

## Details

The script is commented for readers who don't know FishDiveR: a header
says what the analysis does and how to run the script, and each step
says what it does and what its settings mean. File paths are written
relative to one folder of the tags' original files, set at the top, so
the script runs on another computer by changing that line and the
results folder. It checks the FishDiveR version, makes the main figures
with FishDiveR's default settings (figures' settings aren't saved), and
ends with
[`utils::sessionInfo()`](https://rdrr.io/r/utils/sessionInfo.html).
Steps not run yet are left out.

Settings that a step didn't save, e.g. from results made before
FishDiveR 1.4.0, are marked in the script with "CHECK" for you to fill
in.

For days classified with a saved model
([`classify_days()`](https://calvinsbeale.github.io/FishDiveR/reference/classify_days.md)),
the script classifies the tags with the model file instead of running
the PCA and k-means.

## Examples

``` r
filepath <- system.file("extdata", package = "FishDiveR")
cat(r_script(filepath, "data"))
#> # ==============================================================================
#> # FishDiveR analysis of tag data
#> # ==============================================================================
#> #
#> # This script repeats an analysis of animal diving behaviour with the FishDiveR
#> # R package (Beale et al. 2026, Movement Ecology 14: 8,
#> # https://doi.org/10.1186/s40462-025-00622-w), with the settings each step
#> # used. It was written by FishDiveR's r_script() on 2026-12-25 with FishDiveR
#> # 1.7.1, from the settings saved with the results.
#> #
#> # What it does:
#> # 1. Imports each tag's depth record: whole days between deployment and
#> #    release, on a regular time grid.
#> # 2. Calculates a continuous wavelet transform of each record, which shows how
#> #    strongly depth varies at each period, e.g. dives every few minutes or a
#> #    daily vertical migration.
#> # 3. Summarises each day of each tag with wavelet statistics (at each period)
#> #    and depth statistics.
#> # 4. Reduces the wavelet statistics of all days to a few principal components
#> #    (PCA).
#> # 5. Groups the days into clusters of similar behaviour with k-means, from the
#> #    principal components and depth statistics, and tests how stable the
#> #    clusters are.
#> # 6. Writes a table of each day's cluster and statistics, a methods paragraph,
#> #    and figures.
#> #
#> # To run it:
#> # 1. Install R and FishDiveR 1.7.1 (see the version check below).
#> # 2. Set raw_data to the folder of the tags' original files and project to a
#> #    folder for the results (both under 'Folders' below).
#> # 3. Run the whole script, e.g. with source(). The wavelet step of long, finely
#> #    sampled records can take minutes and several GB of memory per tag.
#> #
#> # Each function's help page explains its settings in full, e.g.
#> # ?create_wavelet. Settings that weren't saved with the results are marked
#> # CHECK, to fill in before running.
#> 
#> library(FishDiveR)
#> 
#> ## FishDiveR version ----
#> 
#> # Results can differ between FishDiveR versions (see its NEWS), so check this
#> # is the version the script was written with.
#> # To install it:
#> # remotes::install_github("calvinsbeale/FishDiveR@v1.7.1")
#> if (packageVersion("FishDiveR") != "1.7.1") {
#>   warning("This script was written with FishDiveR 1.7.1, but ", packageVersion("FishDiveR"), " is installed: results may differ.")
#> }
#> 
#> ## Folders ----
#> 
#> # The results, with a sub-folder per tag. Running the script writes over
#> # results already there: to keep them, use a new folder.
#> project <- "/home/runner/work/_temp/Library/FishDiveR/extdata"
#> 
#> ## Each tag: import, wavelet and daily statistics ----
#> 
#> # For each tag in turn:
#> # - import_tag_data() reads the depth record and crops it to whole days between
#> #   deployment and release.
#> # - create_wavelet() calculates the wavelet transform and saves it with figures
#> #   of its power.
#> # - create_wavelet_stats() summarises the wavelet power, amplitude and phase at
#> #   each period for each day.
#> # - create_depth_stats() calculates each day's depth statistics.
#> 
#> ### Tag data ----
#> 
#> # CHECK: the import settings weren't saved. Fill these in (see ?import_tag_data)
#> archive_days <- import_tag_data(
#>   tag_ID = "data",
#>   tag_deploy_UTC = "CHECK",
#>   tag_release_UTC = "CHECK",
#>   archive = "CHECK",
#>   time_zone = "CHECK",
#>   output = TRUE,
#>   output_folder = project,
#>   verbose = TRUE
#> )
#> 
#> # Wavelet: a continuous wavelet transform (Morlet wavelet, from the WaveletComp
#> # package) for periods from 5 min to 24 h, with 12 sub-octaves (periods in each
#> # doubling of the period).
#> wavelet <- create_wavelet(
#>   archive = archive_days,
#>   tag_ID = "data",
#>   lower_period_mins = 5,
#>   upper_period_hours = 24,
#>   suboctaves = 12,
#>   output = TRUE,
#>   output_folder = project,
#>   verbose = TRUE,
#>   plot_wavelet = TRUE,
#>   interactive_mode = FALSE
#> )
#> 
#> # CHECK: wavelet statistics settings weren't saved (see ?create_wavelet_stats)
#> wave_stats <- create_wavelet_stats(
#>   wavelet = wavelet,
#>   tag_ID = "data",
#>   output = TRUE,
#>   output_folder = project,
#>   verbose = TRUE
#> )
#> 
#> # Free the wavelet's memory before the next tag
#> rm(wavelet)
#> 
#> # CHECK: the depth statistics settings weren't saved (see ?create_depth_stats)
#> depth_stats <- create_depth_stats(
#>   archive = archive_days,
#>   tag_ID = "data",
#>   output = TRUE,
#>   output_folder = project,
#>   verbose = TRUE
#> )
#> 
#> ## Principal component analysis (PCA) ----
#> 
#> # pca_data() collects the wavelet statistics of every day of the tag: mean
#> # power, power variance and mean amplitude, at each period.
#> # pca_results() reduces them to principal components, after scaling each
#> # statistic to unit variance (standardise = TRUE), and keeps the first 3, which
#> # explain 91.7% of the variance.
#> # pca_scores() gives each day's score on each kept component.
#> # combine_data() adds each day's depth statistics to its scores, for clustering.
#> tags <- "data"
#> pc_data <- pca_data(
#>   tag_vector = tags,
#>   data_folder = project,
#>   phase_mean = FALSE,
#>   phase_variance = FALSE,
#>   power_mean = TRUE,
#>   power_variance = TRUE,
#>   mean_sq_power = FALSE,
#>   amplitude_mean = TRUE,
#>   amplitude_variance = FALSE,
#>   output = TRUE,
#>   output_folder = project,
#>   verbose = TRUE
#> )
#> pc_results <- pca_results(
#>   pc_data = pc_data,
#>   standardise = TRUE,
#>   No_pcs = 3,
#>   output = TRUE,
#>   output_folder = project,
#>   verbose = TRUE,
#>   interactive_mode = FALSE
#> )
#> pc_scores <- pca_scores(
#>   pc_results = pc_results,
#>   output = TRUE,
#>   output_folder = project,
#>   verbose = TRUE
#> )
#> kmeans_data <- combine_data(
#>   tag_vector = tags,
#>   data_folder = project,
#>   pc_scores = pc_scores,
#>   output = TRUE,
#>   output_folder = project,
#>   verbose = TRUE
#> )
#> 
#> ## K-means clustering ----
#> 
#> # select_k() plots the elbow (within-cluster sum of squares) and mean
#> # silhouette width for up to 15 clusters, which help choose the number of
#> # clusters.
#> select_k(
#>   kmeans_data = kmeans_data,
#>   output = TRUE,
#>   output_folder = project,
#>   verbose = TRUE
#> )
#> 
#> # CHECK: the k-means settings weren't saved
#> # k_clustering() groups the days into 4 clusters with k-means, from their
#> # principal component scores and depth statistics (each scaled to unit
#> # variance). set.seed() makes the random starts, and so the clusters and their
#> # numbers, the same each time.
#> # CHECK: no random seed given, so the clusters may be numbered differently
#> kmeans_result <- k_clustering(
#>   kmeans_data = kmeans_data,
#>   k = 4,
#>   output = TRUE,
#>   output_folder = project,
#>   verbose = TRUE
#> )
#> 
#> ## Results ----
#> 
#> # results_table() writes one table with a row for each day: tag, date, cluster,
#> # statistics, principal component scores, dives and the water column (if found)
#> # and the moon's illumination and phase. The moon isn't clustered: it describes
#> # the clusters.
#> # methods_text() writes a methods paragraph describing the settings used, with
#> # references, for a paper's methods section.
#> results <- results_table(
#>   kmeans_result = kmeans_result,
#>   kmeans_data = kmeans_data,
#>   data_folder = project,
#>   output = TRUE,
#>   output_folder = project
#> )
#> # cluster_sequences() describes how the clusters follow each other: the chance
#> # of each cluster on the next day, runs of days in the same cluster, and the
#> # clusters in each month.
#> sequences <- cluster_sequences(
#>   results = results,
#>   data_folder = project,
#>   output = TRUE,
#>   output_folder = project
#> )
#> sequences
#> 
#> # change_points() finds the days on which each tag's daily statistics shift to
#> # a new level and stay there, such as the start of a migration, and splits each
#> # record into segments between them. A higher penalty finds fewer.
#> changes <- change_points(
#>   results = results,
#>   output = TRUE,
#>   output_folder = project
#> )
#> changes$changes
#> 
#> # sample_size() finds how many days of each record, and how many tags, are
#> # needed to describe the time budgets (the percentage of days in each cluster):
#> # how close blocks of consecutive days come to the whole record.
#> needed <- sample_size(
#>   results = results,
#>   seed = 1,
#>   output = TRUE,
#>   output_folder = project
#> )
#> needed$summary
#> 
#> # hmm_check() fits a hidden Markov model, which allows for each day depending
#> # on the day before, with as many states as clusters, and compares its states
#> # with the clusters.
#> hmm <- hmm_check(
#>   kmeans_result = kmeans_result,
#>   kmeans_data = kmeans_data,
#>   output = TRUE,
#>   output_folder = project
#> )
#> hmm$summary
#> hmm$clusters
#> 
#> methods <- methods_text(
#>   data_folder = project,
#>   tag_vector = tags,
#>   kmeans_result = kmeans_result,
#>   output = TRUE
#> )
#> cat(methods)
#> 
#> ## Figures ----
#> 
#> # Figures' settings aren't saved with the results, so these use FishDiveR's
#> # defaults, with the depth axis from 0 m to below the deepest record. See
#> # ?plot_cluster_TDR and ?plot_clusters to change them, and ?plot_TDR and
#> # ?plot_time_at for more figures.
#> 
#> # Depth axis from 0 m to below the deepest record of the tags, in round steps
#> depth_axis <- function(tags) {
#>   max_depth <- max(sapply(tags, function(tag) {
#>     max(readRDS(file.path(project, tag, "archive_days.rds"))$depth, na.rm = TRUE)
#>   }))
#>   step <- if (max_depth <= 100) 10 else if (max_depth <= 500) 50 else 100
#>   c(0, ceiling(max_depth / step) * step, step)
#> }
#> 
#> # Each tag's depth record, with each day coloured by its cluster
#> for (tag in tags) {
#>   plot_cluster_TDR(
#>     tag_ID = tag,
#>     data_folder = project,
#>     kmeans_result = kmeans_result,
#>     Y_lim = depth_axis(tag),
#>     output = TRUE,
#>     output_folder = project
#>   )
#> }
#> 
#> # The most typical day of each cluster (the day nearest its centre)
#> plot_clusters(
#>   tag_vector = tags,
#>   data_folder = project,
#>   kmeans_result = kmeans_result,
#>   Y_lim = depth_axis(tags),
#>   output = TRUE,
#>   output_folder = project
#> )
#> 
#> # The chance of each cluster on the next day, and the clusters in each month
#> plot_cluster_sequences(sequences)
#> plot_cluster_sequences(sequences, type = "months")
#> 
#> # How close blocks of days, and subsets of tags, come to the time budget
#> plot_sample_size(needed)
#> 
#> # Each day's cluster and HMM state, and each cluster's days in each state
#> plot_hmm_check(hmm)
#> plot_hmm_check(hmm, type = "agreement")
#> 
#> # Each tag's daily statistics, with the change points
#> for (tag in tags) print(plot_change_points(changes, tag = tag))
#> 
#> # The percentage of days of each moon phase in each cluster
#> plot_cluster_moon(results)
#> 
#> # results_report() writes one HTML file to share or keep, with the results, the
#> # figures above and the methods text, saved in the '5_k-means' folder.
#> results_report(
#>   data_folder = project,
#>   tag_vector = tags,
#>   kmeans_result = kmeans_result,
#>   kmeans_data = kmeans_data,
#>   output = TRUE
#> )
#> 
#> ## Session information ----
#> 
#> # The versions of R and of the packages used, to report with the results
#> sessionInfo()
```
