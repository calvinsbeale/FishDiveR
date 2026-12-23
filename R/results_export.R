#' One table of the results, with a row per day
#'
#' `results_table` puts each day's cluster together with its tag, date,
#' distance from the cluster centre, depth statistics and principal component
#' scores, and optionally its position and the proportion of its records that
#' were real, ready for further statistics.
#'
#' @param kmeans_result The k-means result, from [k_clustering()], or days
#'   classified with a saved model by [classify_days()].
#' @param kmeans_data The data clustered, from [combine_data()].
#' @param data_folder Optional. The folder of the tags' outputs, to add each
#'   day's coverage (the percentage of its records that were real, not filled),
#'   its dives, for tags whose dives were found by [find_dives()], its water
#'   column, for tags with [thermal_structure()], its dawn and dusk, for
#'   tags with [twilight_stats()], and the moon.
#' @param GPS Optional. The GPS csv file of each tag, as a character vector
#'   named by tag ID, to add each day's position ('lat', 'lon', and
#'   'gps_filled' for positions filled in a gap), and the percentage of the
#'   night when the moon was up. See [read_gps()].
#' @param moon Logical. If TRUE (the default) and `data_folder` is given, the
#'   moon's illumination and phase on each day are added, and with a GPS file
#'   the percentage of the night when the moon was up (see [moon_by_day()]).
#' @param output Logical. If TRUE, the table is saved as a csv file in
#'   \code{output_folder}. Defaults to FALSE.
#' @param output_folder The folder to save the table in, if
#'   \code{output = TRUE}.
#'
#' @returns A data frame with a row per day: 'tag_ID', 'date_only', 'cluster',
#'   'distance' (from the cluster centre, in the standardised units clustered),
#'   optionally 'coverage', 'lat', 'lon' and 'gps_filled', then the depth
#'   statistics and principal component scores, and optionally the daily dive
#'   summary of [find_dives()] (its columns starting 'dive_'), the water
#'   column of [thermal_structure()] (its columns starting 'thermal_'), dawn and
#'   dusk of [twilight_stats()] (its columns starting 'twilight_', and the
#'   diel vertical migration, starting 'dvm_') and the moon
#'   ('moon_illumination', 'moon_phase', 'moon_phase_name' and, with GPS
#'   files, 'moon_up_night_pct'; see [moon_by_day()]).
#'
#' @export
#'
#' @examples
#' filepath <- system.file("extdata", package = "FishDiveR")
#' kmeans_data <- readRDS(file.path(filepath, "data/5_k-means/combined_stats.rds"))
#' kmeans_result <- readRDS(file.path(filepath, "data/5_k-means/kmeans_result.rds"))
#' head(results_table(kmeans_result, kmeans_data))
results_table <- function(kmeans_result, kmeans_data, data_folder = NULL, GPS = NULL, moon = TRUE, output = FALSE, output_folder = NULL) {
  if (!is.list(kmeans_result) || is.null(kmeans_result$cluster)) stop("kmeans_result must be a k-means result from k_clustering().")
  if (!is.data.frame(kmeans_data)) stop("kmeans_data must be a data frame.")
  if (length(kmeans_result$cluster) != nrow(kmeans_data)) {
    stop("kmeans_result has ", length(kmeans_result$cluster), " days, but kmeans_data has ", nrow(kmeans_data), ".")
  }
  if (isTRUE(output) && is.null(output_folder)) stop("When output = TRUE, output_folder must be provided.")
  if (!is.logical(moon) || length(moon) != 1 || is.na(moon)) stop("moon must be TRUE or FALSE.")
  if (!is.null(GPS) && is.null(names(GPS))) stop("GPS must be named by tag ID, e.g. c(tag1 = \"GPS1.csv\").")
  # A tag's GPS file, if it has one that exists
  gps_file <- function(tag) {
    file <- if (!is.null(GPS) && tag %in% names(GPS)) GPS[[tag]]
    if (is.null(file) || is.na(file) || !nzchar(file) || !file.exists(file)) NULL else file
  }

  data <- as.data.frame(kmeans_data)
  tag_ID <- if ("tag_ID" %in% names(data)) as.character(data$tag_ID) else as.character(kmeans_result$tag_ID)
  date_only <- if ("date_only" %in% names(data)) as.Date(data$date_only) else as.Date(kmeans_result$date_only)
  out <- data.frame(
    tag_ID = tag_ID,
    date_only = date_only,
    window = if ("window" %in% names(data)) as.character(data$window) else NA_character_,
    cluster = unname(kmeans_result$cluster),
    distance = if (!is.null(kmeans_result$distances)) kmeans_result$distances else NA_real_,
    stringsAsFactors = FALSE
  )

  windowed <- !all(is.na(out$window))
  if (!windowed) out$window <- NULL
  key <- paste(out$tag_ID, out$date_only)
  moon_days <- list()
  if (!is.null(data_folder)) {
    out$coverage <- NA_real_
    for (tag in unique(out$tag_ID)) {
      file <- file.path(data_folder, tag, "archive_days.rds")
      if (!file.exists(file)) next
      archive <- readRDS(file)
      if (moon) moon_days[[tag]] <- moon_by_day(archive, GPS = gps_file(tag))
      coverage <- attr(archive, "day_coverage")
      rm(archive)
      if (is.null(coverage)) next
      rows <- out$tag_ID == tag
      out$coverage[rows] <- coverage$coverage[match(
        window_key(out$date_only[rows], out$window[rows]), window_key(coverage$date, coverage$window)
      )]
    }
  }
  if (!is.null(GPS)) {
    out$lat <- out$lon <- NA_real_
    out$gps_filled <- NA
    for (tag in intersect(names(GPS), unique(out$tag_ID))) {
      file <- gps_file(tag)
      if (is.null(file)) next
      gps <- suppressWarnings(read_gps(file, fill = TRUE, max_gap_days = Inf))
      rows <- out$tag_ID == tag
      at <- match(out$date_only[rows], gps$date)
      out$lat[rows] <- gps$lat[at]
      out$lon[rows] <- gps$lon[at]
      out$gps_filled[rows] <- gps$filled[at]
    }
    out <- out[c(setdiff(names(out), c("lat", "lon", "gps_filled")), "lat", "lon", "gps_filled")]
  }

  stats <- data[setdiff(names(data), c("tag_ID", "date_only", "window"))]
  out <- cbind(out, stats)
  # Each day's dives, for tags whose dives were found
  dive_stats <- if (!is.null(data_folder)) read_dive_stats(data_folder, unique(out$tag_ID))
  if (!is.null(dive_stats)) {
    dive_cols <- grep("^dive_", names(dive_stats), value = TRUE)
    dive_key <- paste(dive_stats$tag_ID, if (windowed) window_key(dive_stats$date_only, dive_stats$window) else format(dive_stats$date_only))
    out_key <- paste(out$tag_ID, if (windowed) window_key(out$date_only, out$window) else format(out$date_only))
    at <- match(out_key, dive_key)
    for (col in dive_cols) out[[col]] <- dive_stats[[col]][at]
  }
  # Each day's water column, for tags with thermal_structure()
  thermal_stats <- if (!is.null(data_folder)) read_thermal_stats(data_folder, unique(out$tag_ID))
  if (!is.null(thermal_stats)) {
    thermal_cols <- grep("^thermal_", names(thermal_stats), value = TRUE)
    thermal_key <- paste(thermal_stats$tag_ID, if (windowed) window_key(thermal_stats$date_only, thermal_stats$window) else format(thermal_stats$date_only))
    out_key <- paste(out$tag_ID, if (windowed) window_key(out$date_only, out$window) else format(out$date_only))
    at <- match(out_key, thermal_key)
    for (col in thermal_cols) out[[col]] <- as.numeric(thermal_stats[[col]][at])
  }
  # Each day's dawn and dusk, for tags with twilight_stats() (days, not windows)
  twilight_days <- if (!is.null(data_folder) && !windowed) read_twilight_stats(data_folder, unique(out$tag_ID))
  if (!is.null(twilight_days)) {
    twilight_cols <- grep("^(twilight|dvm)_", names(twilight_days), value = TRUE)
    at <- match(paste(out$tag_ID, format(out$date_only)), paste(twilight_days$tag_ID, format(twilight_days$date_only)))
    for (col in twilight_cols) {
      out[[col]] <- if (col == "dvm_type") as.character(twilight_days[[col]][at]) else as.numeric(twilight_days[[col]][at])
    }
  }
  # The moon on each day, for tags with an archive
  if (length(moon_days) > 0) {
    moon_cols <- c("moon_illumination", "moon_phase", "moon_phase_name")
    if (any(vapply(moon_days, function(m) "moon_up_night_pct" %in% names(m), logical(1)))) moon_cols <- c(moon_cols, "moon_up_night_pct")
    out[moon_cols] <- NA
    out$moon_phase_name <- NA_character_
    for (tag in names(moon_days)) {
      m <- moon_days[[tag]]
      rows <- which(out$tag_ID == tag)
      at <- match(
        if (windowed) window_key(out$date_only[rows], out$window[rows]) else format(out$date_only[rows]),
        if (windowed && "window" %in% names(m)) window_key(m$date_only, m$window) else format(m$date_only)
      )
      for (col in intersect(moon_cols, names(m))) out[[col]][rows] <- m[[col]][at]
    }
    for (col in setdiff(moon_cols, "moon_phase_name")) out[[col]] <- as.numeric(out[[col]])
  }
  rownames(out) <- NULL
  if (isTRUE(output)) {
    dir.create(output_folder, recursive = TRUE, showWarnings = FALSE)
    k <- n_clusters(kmeans_result)
    utils::write.csv(out, file.path(output_folder, paste0("Results_by_day_k=", k, ".csv")), row.names = FALSE)
  }
  out
}

#' Write a methods paragraph for the analysis
#'
#' `methods_text` writes a description of the analysis for a paper's methods,
#' from the settings saved by each step in the tags' output folders, with
#' references. Check and edit it before use: it describes what was run, not
#' why.
#'
#' @param data_folder The folder of the tags' outputs (the project folder).
#' @param tag_vector The tags analysed together.
#' @param kmeans_result Optional. The k-means result, or days classified with
#'   a saved model by [classify_days()]; if NULL, the k-means result saved
#'   in the '5_k-means' folder is used.
#' @param seed Optional. The random seed set before k-means, to report it.
#' @param stability Optional. The result of [cluster_stability()]; if NULL,
#'   one saved for the same number of clusters is used, if any.
#' @param GPS Optional. The GPS csv file of each tag, named by tag ID, as
#'   given to [results_table()], to describe the moon.
#' @param moon Logical. If TRUE (the default), the moon's illumination and
#'   phase added by [results_table()] are described.
#' @param sequences Logical. If TRUE (the default), the sequence of clusters
#'   (see [cluster_sequences()]) is described.
#' @param consistency Logical. If TRUE (the default), the consistency
#'   between individuals (see [individual_consistency()]) is described, for
#'   more than one tag.
#' @param groups Logical. If TRUE (the default), the differences between
#'   groups of tags (see [compare_groups()]) are described, for each grouping
#'   in 'tag_groups.csv' in `data_folder` with at least 2 groups.
#' @param changes If TRUE (the default), the change points in each tag's
#'   behaviour (see [change_points()]) are described, for days rather than
#'   windows, with its default settings; or a list of its `penalty` and
#'   `min_days`, e.g. `list(penalty = 2)`; or FALSE to leave them out.
#' @param preference If TRUE (the default), the temperature preference (see
#'   [temperature_preference()]) is described, for tags with a water column,
#'   with its default class width; or a list of its `class_width`, e.g.
#'   `list(class_width = 2)`; or FALSE to leave it out.
#' @param hmm Logical. If TRUE (the default), the check of the clusters
#'   with a hidden Markov model (see [hmm_check()]) is described, with its
#'   results, for k-means results of days.
#' @param sample_size If TRUE (the default), the days and tags needed to
#'   describe the time budgets (see [sample_size()]) are described, with its
#'   default target; or a list of its `target`, e.g. `list(target = 0.8)`; or
#'   FALSE to leave them out.
#' @param output Logical. If TRUE, the text is saved as 'Methods.txt' in the
#'   '5_k-means' folder. Defaults to FALSE.
#'
#' @returns The methods text and references, as a character string.
#'
#' @export
#'
#' @examples
#' \donttest{
#' filepath <- system.file("extdata", package = "FishDiveR")
#' cat(methods_text(file.path(filepath), "data"))
#' }
methods_text <- function(data_folder, tag_vector, kmeans_result = NULL, seed = NULL, stability = NULL, GPS = NULL, moon = TRUE, sequences = TRUE, consistency = TRUE, groups = TRUE, changes = TRUE, preference = TRUE, hmm = TRUE, sample_size = TRUE, output = FALSE) {
  if (!is.character(tag_vector) || length(tag_vector) == 0) stop("tag_vector must be a character vector of tag IDs.")
  group <- if (length(tag_vector) > 1) "Combined_tags" else tag_vector
  read_if <- function(...) {
    file <- file.path(...)
    if (file.exists(file)) readRDS(file) else NULL
  }
  per_tag <- function(...) lapply(stats::setNames(tag_vector, tag_vector), function(tag) read_if(data_folder, tag, ...))
  import <- per_tag("import_settings.rds")
  wavelet <- per_tag("1_Wavelets", "wavelet_meta.rds")
  wave_stats <- per_tag("3_Stats", "wavelet_stats_settings.rds")
  depth <- per_tag("3_Stats", "depth_stats_settings.rds")
  dive_settings <- per_tag("3_Stats", "dive_settings.rds")
  thermal_settings <- per_tag("3_Stats", "thermal_settings.rds")
  twilight_settings <- per_tag("3_Stats", "twilight_settings.rds")
  fates <- read_fates(data_folder, tag_vector)
  # Days classified with a saved model (see classify_days()) have the
  # model's PCA and clusters
  classified <- inherits(kmeans_result, "FishDiveR_classified")
  if (classified) group <- "Classified"
  pca <- if (!classified) read_if(data_folder, group, "4_PCA", "pc_results.rds")
  if (is.null(kmeans_result)) kmeans_result <- read_if(data_folder, group, "5_k-means", "kmeans_result.rds")

  # Values of a setting across tags, e.g. "5" or "5 to 10"
  values <- function(settings, name, fmt = format) {
    v <- unlist(lapply(settings, function(s) if (!is.null(s[[name]])) fmt(s[[name]])))
    if (length(v) == 0) return(NA_character_)
    v <- unique(v)
    if (length(v) == 1) v else paste(paste(v[-length(v)], collapse = ", "), "and", v[length(v)])
  }
  known <- function(x) length(x) == 1 && !is.na(x)
  n <- length(tag_vector)
  refs <- c(
    beale = "Beale, C. S., et al. (2026). FishDiveR: wavelet analyses and machine learning provide robust classification of animal behaviour from time-depth data. Movement Ecology, 14, 8. https://doi.org/10.1186/s40462-025-00622-w",
    fishdiver = paste0("Beale, C. S. (", format(Sys.Date(), "%Y"), "). FishDiveR: Classify Aquatic Animal Behaviours from Vertical Movement Data. R package version ", utils::packageVersion("FishDiveR"), "."),
    r = paste0("R Core Team (", R.version$year, "). R: A Language and Environment for Statistical Computing. R Foundation for Statistical Computing, Vienna, Austria.")
  )
  used <- c("fishdiver", "beale", "r")
  text <- character()

  # Days split into windows (see import_tag_data()'s window)
  window_settings <- lapply(import, function(s) s$window)
  window_settings <- window_settings[!vapply(window_settings, function(w) is.null(w) || identical(w, "day"), logical(1))]
  windowed <- length(window_settings) > 0
  unit <- if (windowed) "window" else "day"

  # Import
  text <- c(text, paste0(
    "Depth records of ", n, " tag", if (n > 1) "s", " were analysed with the FishDiveR package (", utils::packageVersion("FishDiveR"),
    "; Beale et al. 2026) in R (R Core Team ", R.version$year, ")."
  ))
  if (any(!vapply(import, is.null, logical(1)))) {
    day_text <- {
      day_start <- values(import, "day_start")
      solar <- any(vapply(import, function(s) !is.null(s$solar_longitude), logical(1)))
      hour <- if (identical(day_start, "12")) "noon to noon" else if (identical(day_start, "0") || is.na(day_start)) "midnight to midnight" else paste0("starting at ", day_start, ":00")
      paste0(hour, if (solar) " in local solar time (solar midnight from each day's longitude)" else " in local time")
    }
    describe_setting <- function(w) {
      if (is.numeric(w)) return(paste0(w, "-hour windows"))
      if (identical(w$source, "fixed")) {
        return(paste0("a day window from ", w$sunrise_time, " to ", w$sunset_time, " and a night window from ", w$sunset_time, " to ", w$sunrise_time, " local time"))
      }
      paste0(
        "a day window from ", sun_type_label(w$sunrise_type, "sunrise"), " to ", sun_type_label(w$sunset_type, "sunset"),
        " and a night window from ", sun_type_label(w$sunset_type, "sunset"), " to ", sun_type_label(w$sunrise_type, "sunrise"),
        ", at daily positions (sun position as in SunCalc; Agafonkin)"
      )
    }
    window_text <- if (windowed) paste(unique(vapply(window_settings, describe_setting, character(1))), collapse = "; ")
    if (windowed && any(vapply(window_settings, function(w) is.list(w) && identical(w$source, "GPS"), logical(1)))) {
      refs <- c(refs, suncalc = "Agafonkin, V. SunCalc. https://github.com/mourner/suncalc")
      used <- c(used, "suncalc")
    }
    interval <- values(import, "interval_s", function(x) format_seconds(x))
    fill <- values(import, "max_fill_mins")
    coverage <- values(import, "min_coverage")
    kept <- sum(unlist(lapply(import, `[[`, "days_kept")))
    total <- sum(unlist(lapply(import, `[[`, "days_total")))
    above <- unlist(lapply(import, function(s) s$depth_check$above_surface))
    flipped <- sum(vapply(import, function(s) identical(s$depth_check$sign, "negative"), logical(1)))
    offset_text <- surface_offset_methods(import)
    if (isTRUE(attr(offset_text, "drift"))) {
      refs <- c(refs, luque = "Luque, S. P., & Fried, R. (2011). Recursive filtering for zero offset correction of diving depth time series with GNU R package diveMove. PLoS ONE, 6(1), e15850. https://doi.org/10.1371/journal.pone.0015850")
      used <- c(used, "luque")
    }
    text <- c(text, paste0(
      if (windowed) paste0("Each day was split into ", window_text, ". Records were cropped to full windows between deployment and release") else paste0("Records were cropped to full days (", day_text, ") between deployment and release"),
      if (known(interval)) paste0(", and put on a regular time grid at the sampling interval (", interval, ")") else "",
      ". ",
      if (known(fill)) paste0("Gaps of up to ", fill, " min were filled by linear interpolation; longer gaps were left out of the statistics", if (known(coverage)) paste0(", and ", unit, "s with less than ", coverage, "% of their records were left out"), ". ") else "",
      if (total > 0) paste0(kept, " of ", total, " ", unit, "s were kept. ") else "",
      if (flipped > 0) paste0("Depths recorded as negative numbers were reversed for ", flipped, " tag", if (flipped > 1) "s", ". ") else "",
      if (nzchar(offset_text)) paste0(offset_text, " ") else "",
      if (length(above) > 0 && sum(above) > 0) {
        paste0(format(sum(above), big.mark = ","), " depth records above the surface", if (nzchar(offset_text)) " after this correction" else " (pressure sensor error)", " were set to 0 m.")
      } else {
        ""
      }
    ))
  }

  # Pop-up satellite tags' Series files
  psat_text <- psat_methods(import)
  if (nzchar(psat_text)) text <- c(text, psat_text)

  # Checks of the tags' fate
  fate_text <- fate_methods(fates)
  if (nzchar(fate_text)) {
    text <- c(text, fate_text)
    refs <- c(refs, musyl = paste0(
      "Musyl, M. K., Domeier, M. L., Nasby-Lucas, N., Brill, R. W., McNaughton, L. M., Swimmer, J. Y., Lutcavage, M. S., Wilson, S. G., ",
      "Galuardi, B., & Liddle, J. B. (2011). Performance of pop-up satellite archival tags. Marine Ecology Progress Series, 433, 1-28. ",
      "https://doi.org/10.3354/meps09202"
    ))
    used <- c(used, "musyl")
    if (grepl("Kerstetter", fate_text, fixed = TRUE)) {
      refs <- c(refs, kerstetter = paste0(
        "Kerstetter, D. W., Polovina, J. J., & Graves, J. E. (2004). Evidence of shark predation and scavenging on fishes equipped ",
        "with pop-up satellite archival tags. Fishery Bulletin, 102(4), 750-756."
      ))
      used <- c(used, "kerstetter")
    }
  }

  # Wavelets
  if (any(!vapply(wavelet, is.null, logical(1)))) {
    lp <- values(wavelet, "LP")
    up <- values(wavelet, "UP", function(x) format(x * 24))
    so <- values(wavelet, "SO")
    mask <- any(vapply(wave_stats, function(s) isTRUE(s$mask_ends), logical(1)))
    text <- c(text, paste0(
      "A continuous wavelet transform (Morlet wavelet; WaveletComp, Roesch and Schmidbauer 2018) of each record was computed for periods from ",
      lp, " min to ", up, " h, with ", so, " suboctaves. The wavelet power, amplitude and phase were summarised for each period and ", unit, ", ",
      "leaving out the power within the cone of influence of long gaps", if (mask) " and of the ends of each record" else "", "."
    ))
    refs <- c(refs, waveletcomp = "Roesch, A., & Schmidbauer, H. (2018). WaveletComp: Computational Wavelet Analysis. R package version 1.1.")
    used <- c(used, "waveletcomp")
  }

  # Depth statistics
  if (any(!vapply(depth, is.null, logical(1)))) {
    surface <- values(depth, "surface_threshold")
    diel <- any(vapply(depth, function(s) isTRUE(s$diel), logical(1)))
    # Tags may use GPS positions or fixed times for day and night
    source_of <- vapply(depth, function(s) if (is.null(s$diel_source)) "none" else s$diel_source, character(1))
    gps_tags <- depth[source_of == "GPS"]
    fixed_tags <- depth[source_of == "fixed"]
    mixed <- length(gps_tags) > 0 && length(fixed_tags) > 0
    tag_list <- function(x) {
      ids <- names(x)
      paste0(if (length(ids) > 1) "tags " else "tag ", if (length(ids) == 1) ids else paste(paste(ids[-length(ids)], collapse = ", "), "and", ids[length(ids)]))
    }
    diel_text <- if (!diel) {
      ""
    } else {
      gps_text <- if (length(gps_tags) > 0) {
        set_type <- values(gps_tags, "sunset_type", function(x) sun_type_label(x, "sunset"))
        rise_type <- values(gps_tags, "sunrise_type", function(x) sun_type_label(x, "sunrise"))
        filled <- sum(unlist(lapply(gps_tags, `[[`, "gps_days_filled")))
        polar <- Reduce(`+`, lapply(gps_tags, function(s) if (is.null(s$polar_days)) c(0, 0) else s$polar_days))
        refs <- c(refs, suncalc = "Agafonkin, V. SunCalc. https://github.com/mourner/suncalc")
        used <- c(used, "suncalc")
        paste0(
          "with night from ", set_type, " to ", rise_type, ", from daily positions (sun position as in SunCalc; Agafonkin)",
          if (mixed) paste0(" for ", tag_list(gps_tags)) else "",
          if (filled > 0) paste0("; ", filled, " missing daily positions were filled along a great circle at constant speed") else "",
          if (sum(polar) > 0) paste0("; ", polar[1], " days without night and ", polar[2], " without day had diel differences of 0") else ""
        )
      }
      fixed_text <- if (length(fixed_tags) > 0) {
        paste0(
          "with day from ", values(fixed_tags, "sunrise_time"), " to ", values(fixed_tags, "sunset_time"), " local time",
          if (mixed) paste0(" for ", tag_list(fixed_tags), ", which had no positions") else ""
        )
      }
      paste0(
        " Diel differences (night minus day, standardised by each day's maximum depth) were calculated ",
        paste(c(gps_text, fixed_text), collapse = ", and "), "."
      )
    }
    text <- c(text, paste0(
      if (windowed) "Depth statistics of each window were the mean, standard deviation, minimum and maximum depth, mean absolute vertical velocity, " else "Daily depth statistics were the mean, standard deviation, minimum and maximum depth, mean absolute vertical velocity, ",
      "maximum descent and ascent rates, skewness and kurtosis of depth, and the proportion of time shallower than ", surface, " m.",
      diel_text
    ))
  }

  # Dives
  dive_text <- dive_methods(dive_settings, windowed)
  if (nzchar(dive_text)) text <- c(text, dive_text)

  # The water column
  thermal_text <- thermal_methods(thermal_settings, windowed)
  if (nzchar(thermal_text)) {
    text <- c(text, thermal_text)
    refs <- c(refs, deboyer = paste0(
      "de Boyer Mont", intToUtf8(233), "gut, C., Madec, G., Fischer, A. S., Lazar, A., & Iudicone, D. (2004). Mixed layer depth over the ",
      "global ocean: An examination of profile data and a profile-based climatology. Journal of Geophysical Research, 109, C12003. ",
      "https://doi.org/10.1029/2004JC002378"
    ))
    used <- c(used, "deboyer")
    preference_set <- preference_settings(preference)
    if (!is.null(preference_set) && !is.null(kmeans_result)) {
      text <- c(text, preference_methods(preference_set$class_width, windowed))
      refs <- c(refs, manly = "Manly, B. F. J., McDonald, L. L., Thomas, D. L., McDonald, T. L., & Erickson, W. P. (2002). Resource selection by animals: statistical design and analysis for field studies (2nd ed.). Kluwer Academic Publishers.")
      used <- c(used, "manly")
    }
  }

  # Dawn and dusk
  twilight_text <- if (!windowed) twilight_methods(twilight_settings) else ""
  if (nzchar(twilight_text)) text <- c(text, twilight_text)

  # PCA
  if (!is.null(pca)) {
    kept_pcs <- ncol(pca$var$coord)
    variance <- pca$eig[kept_pcs, 3]
    stats_used <- unique(gsub("^p[0-9]+_", "", rownames(pca$var$coord)))
    stats_used <- tolower(gsub("_", " ", wavelet_stat_names(stats_used)))
    text <- c(text, paste0(
      "Principal component analysis of the ", if (isTRUE(pca$call$scale.unit)) "standardised " else "",
      if (windowed) "wavelet statistics of each window (" else "daily wavelet statistics (", paste(stats_used, collapse = ", "), " at each period) kept ", kept_pcs,
      " principal component", if (kept_pcs > 1) "s", ", explaining ", round(variance, 1), "% of the variance."
    ))
  }

  # Classification with a saved model
  if (classified) {
    m <- kmeans_result$settings$model
    d <- kmeans_result$days
    stats_used <- tolower(gsub("_", " ", wavelet_stat_names(m$wavelet_stats)))
    model_tags <- if (length(m$tags) == 1) paste("tag", m$tags) else paste0("tags ", paste(m$tags[-length(m$tags)], collapse = ", "), " and ", m$tags[length(m$tags)])
    text <- c(text, paste0(
      "The ", nrow(d), " days were classified into the ", kmeans_result$settings$k, " clusters of a cluster model of ",
      m$days, " days from ", model_tags, " (FishDiveR ", m$version, "). The model was made by principal component analysis of the ",
      if (isTRUE(m$pca_standardise)) "standardised " else "", "daily wavelet statistics (", paste(stats_used, collapse = ", "),
      " at each period), keeping ", m$n_pcs, " principal component", if (m$n_pcs > 1) "s", " (", round(m$variance, 1),
      "% of the variance), and k-means clustering (Hartigan and Wong 1979) of the ",
      if (isTRUE(m$standardise)) "standardised " else "", "principal component scores and depth statistics. ",
      "Each day's wavelet statistics were projected onto the model's principal components and, with its depth statistics",
      if (isTRUE(m$standardise)) " standardised as in the model" else "", ", the day was put in the cluster with the nearest centre ",
      "(Euclidean distance). ", if (sum(d$unusual) == 0) "None" else sum(d$unusual), " of the ", nrow(d),
      " days ", if (sum(d$unusual) == 1) "was" else "were", " farther from their cluster's centre than any day of the model."
    ))
    refs <- c(refs, kmeans = "Hartigan, J. A., & Wong, M. A. (1979). Algorithm AS 136: A K-means clustering algorithm. Journal of the Royal Statistical Society Series C, 28, 100-108.")
    used <- c(used, "kmeans")
  }

  # K-means
  if (!is.null(kmeans_result) && !classified) {
    k <- n_clusters(kmeans_result)
    s <- kmeans_result$settings
    text <- c(text, paste0(
      "The principal component scores and depth statistics of ", length(kmeans_result$cluster), " ", unit, "s were ",
      if (is.null(s) || isTRUE(s$standardise)) "standardised and " else "",
      "clustered by k-means (Hartigan and Wong 1979) into ", k, " clusters",
      if (!is.null(s)) paste0(", with ", s$nstart, " random starts") else "",
      if (!is.null(seed)) paste0(" (random seed ", seed, ")") else "", "."
    ))
    refs <- c(refs, kmeans = "Hartigan, J. A., & Wong, M. A. (1979). Algorithm AS 136: A K-means clustering algorithm. Journal of the Royal Statistical Society Series C, 28, 100-108.")
    used <- c(used, "kmeans")
    if (is.null(stability)) stability <- read_if(data_folder, group, "5_k-means", paste0("cluster_stability_k=", k, ".rds"))
    if (!is.null(stability)) {
      st <- stability$settings
      text <- c(text, paste0(
        "Cluster stability was assessed by repeating k-means on ", st$n_resamples, " random subsets of ", round(100 * st$fraction),
        "% of the days, matching clusters to those of all the days by the highest total F1 score (Hungarian algorithm). ",
        "Mean F1 scores of the clusters ranged from ", round(min(stability$clusters$f1_mean), 2), " to ", round(max(stability$clusters$f1_mean), 2),
        ", and mean Jaccard similarities (Hennig 2007) from ", round(min(stability$clusters$jaccard_mean), 2), " to ",
        round(max(stability$clusters$jaccard_mean), 2), "."
      ))
      refs <- c(refs, hennig = "Hennig, C. (2007). Cluster-wise assessment of cluster stability. Computational Statistics & Data Analysis, 52, 258-271.")
      used <- c(used, "hennig")
    }
  }

  # A check of the clusters with a hidden Markov model (see hmm_check())
  if (isTRUE(hmm) && !is.null(kmeans_result) && !classified && !windowed) {
    kmeans_data <- read_if(data_folder, group, "5_k-means", "combined_stats.rds")
    check <- if (!is.null(kmeans_data)) tryCatch(hmm_check(kmeans_result, kmeans_data), error = function(e) NULL)
    text <- c(text, hmm_methods(check))
    refs <- c(
      refs,
      langrock = "Langrock, R., King, R., Matthiopoulos, J., Thomas, L., Fortin, D., & Morales, J. M. (2012). Flexible and practical modeling of animal telemetry data: hidden Markov models and extensions. Ecology, 93, 2336-2342.",
      hubert = "Hubert, L., & Arabie, P. (1985). Comparing partitions. Journal of Classification, 2, 193-218."
    )
    used <- c(used, "langrock", "hubert")
  }

  # The days and tags needed (see sample_size())
  sample_set <- sample_size_settings(sample_size)
  if (!is.null(sample_set) && !is.null(kmeans_result)) {
    text <- c(text, sample_size_methods(sample_set$target, windowed, length(unique(tag_vector))))
    refs <- c(refs, bolnick = "Bolnick, D. I., Yang, L. H., Fordyce, J. A., Davis, J. M., & Svanb\u00e4ck, R. (2002). Measuring individual-level resource specialization. Ecology, 83, 2936-2941.")
    used <- c(used, "bolnick")
  }

  # The sequence of clusters (see cluster_sequences())
  if (isTRUE(sequences) && !is.null(kmeans_result)) text <- c(text, sequence_methods(windowed))

  # Consistency between individuals (see individual_consistency())
  if (isTRUE(consistency) && !is.null(kmeans_result) && length(unique(tag_vector)) > 1) {
    text <- c(text, consistency_methods(windowed))
    refs <- c(
      refs,
      bolnick = "Bolnick, D. I., Yang, L. H., Fordyce, J. A., Davis, J. M., & Svanb\u00e4ck, R. (2002). Measuring individual-level resource specialization. Ecology, 83, 2936-2941.",
      lessells = "Lessells, C. M., & Boag, P. T. (1987). Unrepeatable repeatabilities: a common mistake. The Auk, 104, 116-121."
    )
    used <- c(used, "bolnick", "lessells")
  }

  # Differences between groups of tags (see compare_groups())
  tag_groups <- if (isTRUE(groups) && !is.null(kmeans_result)) read_tag_groups(data_folder, tag_vector)
  if (!is.null(tag_groups)) {
    text <- c(text, group_methods(attr(tag_groups, "groupings"), windowed))
    refs <- c(refs, anderson = "Anderson, M. J. (2001). A new method for non-parametric multivariate analysis of variance. Austral Ecology, 26, 32-46.")
    used <- c(used, "anderson")
  }

  # Change points in each tag's behaviour (see change_points())
  change_set <- change_settings(changes)
  if (!is.null(change_set) && !is.null(kmeans_result) && !windowed) {
    text <- c(text, change_methods(penalty = change_set$penalty, min_days = change_set$min_days))
    refs <- c(refs, killick = "Killick, R., Fearnhead, P., & Eckley, I. A. (2012). Optimal detection of changepoints with a linear computational cost. Journal of the American Statistical Association, 107, 1590-1598.")
    used <- c(used, "killick")
  }

  # The moon on each day, added by results_table()
  has_archive <- file.exists(file.path(data_folder, tag_vector, "archive_days.rds"))
  if (isTRUE(moon) && any(has_archive) && !is.null(kmeans_result)) {
    gps_tags <- tag_vector[has_archive & vapply(tag_vector, function(tag) {
      file <- if (!is.null(GPS) && tag %in% names(GPS)) GPS[[tag]]
      !is.null(file) && !is.na(file) && nzchar(file) && file.exists(file)
    }, logical(1))]
    text <- c(text, moon_methods(windowed, gps_tags, sum(has_archive)))
    refs <- c(refs, suncalc = "Agafonkin, V. SunCalc. https://github.com/mourner/suncalc")
    used <- c(used, "suncalc")
  }

  result <- paste0(
    gsub("  +", " ", paste(trimws(text), collapse = " ")), "\n\nReferences\n",
    paste(sort(unname(refs[unique(used)])), collapse = "\n"), "\n"
  )
  if (isTRUE(output)) {
    folder <- file.path(data_folder, group, "5_k-means")
    dir.create(folder, recursive = TRUE, showWarnings = FALSE)
    writeLines(result, file.path(folder, "Methods.txt"))
  }
  result
}
