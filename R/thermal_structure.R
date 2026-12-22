#' Describe the water column from a tag's temperature records
#'
#' `thermal_structure` builds a temperature profile of the water column for
#' each day (or window) from the depths and temperatures a tag recorded, and
#' measures the mixed layer depth, the thermocline and the temperatures the
#' animal experienced.
#'
#' @details
#' Each day's records are put in depth bins \code{bin_width} metres deep, and
#' each bin with at least \code{min_records} records gets their median
#' temperature: the day's profile. The median of the records in a bin, from
#' descents and ascents alike, lessens the lag of the tag's temperature
#' sensor. Filled records (see [regularise_archive()]) are left out.
#'
#' The temperature at \code{reference_depth} is read from the profile,
#' interpolated between bins; a profile starting less than one bin below the
#' reference depth uses its shallowest bin. The mixed layer depth is the
#' first depth below it where the temperature differs from it by at least
#' \code{delta_t} (e.g. de Boyer Montégut et al. 2004), interpolated
#' between bins. Differences either way count, so a layer of colder water
#' over warmer is found too.
#'
#' The thermocline depth is the depth of the steepest change in temperature
#' between adjacent bins of the profile (midway between them), if that change
#' is at least \code{min_gradient} degrees C per metre; the steepest change is
#' reported whether or not it is.
#'
#' A profile has gaps at depths the animal passed through too quickly to
#' record, as on a fast dive. Values are interpolated across gaps of up to
#' \code{max_gap} metres, but not larger ones: the mixed layer depth is NA if
#' the temperature changes by \code{delta_t} across a larger gap, and the
#' steepest change is measured only between bins closer than that. It is
#' also NA where the animal didn't go deep enough to leave the mixed layer,
#' or shallow enough to reach the reference depth. Each day's largest gap is
#' reported, to filter profiles by.
#'
#' The profile only covers the depths the animal visited, so it describes the
#' water it was in, not the whole water column. The water column is
#' described, not clustered: [results_table()] and [results_report()] add
#' its daily values to the clusters found from the wavelet and depth
#' statistics.
#'
#' @inheritParams find_dives
#' @param archive An archive from [import_tag_data()] with a 'temp' column,
#'   i.e. imported with \code{temp_col}.
#' @param bin_width Depth of each bin of the profiles, in metres (default 2).
#' @param min_records The fewest records a bin needs to be in a profile
#'   (default 3).
#' @param reference_depth Depth in metres whose temperature the mixed layer
#'   depth is measured from (default 10), deep enough to avoid daily surface
#'   warming.
#' @param delta_t Difference from the temperature at the reference depth that
#'   marks the bottom of the mixed layer, in degrees C (default 0.5).
#' @param min_gradient The least change in temperature with depth, in degrees
#'   C per metre, that counts as a thermocline (default 0.05).
#' @param max_gap The largest gap between the bins of a profile to
#'   interpolate across, in metres (default 10).
#' @param output Logical. If TRUE, the profiles are saved as
#'   'thermal_profiles.csv', the daily values as 'thermal_stats.csv' and the
#'   settings as 'thermal_settings.rds', in the tag's '3_Stats' folder in
#'   \code{output_folder}. Defaults to FALSE.
#'
#' @returns A list of:
#'   * profiles: one row per depth bin of each day's profile: tag_ID,
#'     date_only (and window), depth (the middle of the bin), temp (the median
#'     temperature) and records.
#'   * daily: one row per day (or window) analysed: tag_ID, date_only (and
#'     window), thermal_mean_temp (the mean temperature the animal
#'     experienced), thermal_ref_temp (at the reference depth),
#'     thermal_deep_temp (at the deepest bin), thermal_mld (the mixed layer
#'     depth, m), thermal_thermocline_depth (m), thermal_gradient_max (the
#'     steepest change, degrees C per m), thermal_shallowest and
#'     thermal_deepest (the depths of the profile's shallowest and deepest
#'     bins, m) and thermal_largest_gap (the largest gap between its bins,
#'     m).
#'   * settings: bin_width, min_records, reference_depth, delta_t,
#'     min_gradient, max_gap and interval_s.
#'
#' @references de Boyer Montégut, C., Madec, G., Fischer, A. S., Lazar, A.,
#'   & Iudicone, D. (2004). Mixed layer depth over the global ocean: An
#'   examination of profile data and a profile-based climatology. Journal of
#'   Geophysical Research, 109, C12003.
#'
#' @export
#'
#' @examples
#' # An example archive with temperature: 25 degrees C above a thermocline
#' # at about 40 m, and 18 degrees C below it
#' filepath <- system.file("extdata", package = "FishDiveR")
#' archive_days <- readRDS(file.path(filepath, "data/archive_days.rds"))
#' archive_days$temp <- 18 + 3.5 * (1 - tanh((archive_days$depth - 40) / 8))
#' thermal <- thermal_structure(archive_days, tag_ID = "data")
#' thermal$daily
#'
thermal_structure <- function(archive,
                              tag_ID,
                              bin_width = 2,
                              min_records = 3,
                              reference_depth = 10,
                              delta_t = 0.5,
                              min_gradient = 0.05,
                              max_gap = 10,
                              output = FALSE,
                              output_folder = NULL,
                              verbose = FALSE) {
  if (!is.data.frame(archive) || !all(c("date", "depth", "date_only") %in% names(archive))) {
    stop("archive must be an archive from import_tag_data(), with 'date', 'depth' and 'date_only' columns.")
  }
  if (!"temp" %in% names(archive) || all(is.na(archive$temp))) {
    stop("archive has no temperature data: import the tag with temp_col in import_tag_data().")
  }
  if (!is.character(tag_ID) || length(tag_ID) != 1) stop("tag_ID must be a character string.")
  positive <- function(x) is.numeric(x) && length(x) == 1 && !is.na(x) && x > 0
  if (!positive(bin_width)) stop("bin_width must be a depth in metres above 0.")
  if (!positive(min_records) || min_records != floor(min_records)) stop("min_records must be a whole number of 1 or more.")
  if (!is.numeric(reference_depth) || length(reference_depth) != 1 || is.na(reference_depth) || reference_depth < 0) {
    stop("reference_depth must be a depth in metres of 0 or more.")
  }
  if (!positive(delta_t)) stop("delta_t must be a temperature difference above 0, e.g. 0.5.")
  if (!is.numeric(min_gradient) || length(min_gradient) != 1 || is.na(min_gradient) || min_gradient < 0) {
    stop("min_gradient must be a change in temperature per metre of 0 or more, e.g. 0.05.")
  }
  if (!positive(max_gap) || max_gap < bin_width) stop("max_gap must be a depth in metres of at least bin_width.")
  if (isTRUE(output) && is.null(output_folder)) stop("When output = TRUE, output_folder must be provided.")

  interval <- attr(archive, "interval_s")
  coverage <- attr(archive, "day_coverage")
  archive <- as.data.frame(archive)
  if (is.null(interval)) interval <- if (nrow(archive) > 1) stats::median(diff(as.numeric(archive$date))) else NA_real_
  windowed <- "window" %in% names(archive)
  key_of <- function(date, window) if (windowed) window_key(date, window) else format(as.Date(date))

  # The days (or windows) analysed, in time order
  days <- if (!is.null(coverage)) {
    coverage <- coverage[coverage$kept, , drop = FALSE]
    data.frame(date_only = as.Date(coverage$date), window = if (windowed) coverage$window else NA_character_, stringsAsFactors = FALSE)
  } else {
    unique(data.frame(date_only = as.Date(archive$date_only), window = if (windowed) archive$window else NA_character_, stringsAsFactors = FALSE))
  }
  day_key <- key_of(days$date_only, days$window)

  # Real records with a temperature
  real <- !is.na(archive$temp) & !is.na(archive$depth)
  if ("filled" %in% names(archive)) real <- real & !archive$filled
  if ("long_gap" %in% names(archive)) real <- real & !archive$long_gap
  d <- data.table::data.table(
    day = key_of(archive$date_only[real], if (windowed) archive$window[real]),
    bin = floor(pmax(archive$depth[real], 0) / bin_width),
    temp = archive$temp[real]
  )
  d <- d[d$day %in% day_key]
  mean_temp <- d[, list(mean_temp = mean(temp)), by = "day"]
  prof <- d[, list(temp = stats::median(temp), records = .N), by = c("day", "bin")]
  prof <- prof[prof$records >= min_records]
  data.table::setorderv(prof, c("day", "bin"))
  prof$depth <- (prof$bin + 0.5) * bin_width

  # Each day's measures from its profile
  rows <- split(seq_len(nrow(prof)), factor(prof$day, levels = day_key))
  measures <- t(vapply(rows, function(i) {
    profile_measures(prof$depth[i], prof$temp[i], reference_depth, delta_t, min_gradient, bin_width, max_gap)
  }, numeric(8)))
  daily <- data.frame(
    tag_ID = rep(tag_ID, length(day_key)),
    date_only = days$date_only,
    window = days$window,
    thermal_mean_temp = mean_temp$mean_temp[match(day_key, mean_temp$day)],
    thermal_ref_temp = measures[, "ref_temp"],
    thermal_deep_temp = measures[, "deep_temp"],
    thermal_mld = measures[, "mld"],
    thermal_thermocline_depth = measures[, "thermocline_depth"],
    thermal_gradient_max = measures[, "gradient_max"],
    thermal_shallowest = measures[, "shallowest"],
    thermal_deepest = measures[, "deepest"],
    thermal_largest_gap = measures[, "largest_gap"],
    stringsAsFactors = FALSE
  )
  if (!windowed) daily$window <- NULL
  rownames(daily) <- NULL

  at <- match(prof$day, day_key)
  profiles <- data.frame(
    tag_ID = rep(tag_ID, nrow(prof)),
    date_only = days$date_only[at],
    window = days$window[at],
    depth = prof$depth,
    temp = prof$temp,
    records = prof$records,
    stringsAsFactors = FALSE
  )
  if (!windowed) profiles$window <- NULL

  settings <- list(
    bin_width = bin_width, min_records = min_records, reference_depth = reference_depth,
    delta_t = delta_t, min_gradient = min_gradient, max_gap = max_gap, interval_s = interval
  )
  unit <- if (windowed) "windows" else "days"
  if (verbose) {
    with_profile <- sum(!is.na(daily$thermal_deepest))
    message(
      "Temperature profiles for ", with_profile, " of ", nrow(daily), " ", unit, "; mixed layer depth found for ",
      sum(!is.na(daily$thermal_mld)), " and a thermocline for ", sum(!is.na(daily$thermal_thermocline_depth)), "."
    )
    if (any(!is.na(daily$thermal_mld))) {
      message(
        "Median mixed layer depth ", round(stats::median(daily$thermal_mld, na.rm = TRUE), 1), " m; median temperature at ",
        reference_depth, " m ", round(stats::median(daily$thermal_ref_temp, na.rm = TRUE), 1), " ", intToUtf8(176), "C."
      )
    }
  }

  if (isTRUE(output)) {
    folder <- file.path(output_folder, tag_ID, "3_Stats")
    dir.create(folder, recursive = TRUE, showWarnings = FALSE)
    utils::write.csv(profiles, file.path(folder, "thermal_profiles.csv"), row.names = FALSE)
    utils::write.csv(daily, file.path(folder, "thermal_stats.csv"), row.names = FALSE)
    saveRDS(c(settings, list(
      days = nrow(daily), profiles = sum(!is.na(daily$thermal_deepest)),
      mld = sum(!is.na(daily$thermal_mld)), thermocline = sum(!is.na(daily$thermal_thermocline_depth))
    )), file.path(folder, "thermal_settings.rds"))
    if (verbose) message("Output files: ", folder, "/thermal_profiles.csv and thermal_stats.csv")
  }

  list(profiles = profiles, daily = daily, settings = settings)
}

#' The measures of one profile: depths z (increasing) and temperatures t of
#' its bins
#' @noRd
profile_measures <- function(z, t, reference_depth, delta_t, min_gradient, bin_width, max_gap) {
  out <- c(
    shallowest = NA_real_, deepest = NA_real_, ref_temp = NA_real_, deep_temp = NA_real_,
    mld = NA_real_, thermocline_depth = NA_real_, gradient_max = NA_real_, largest_gap = NA_real_
  )
  n <- length(z)
  if (n == 0) return(out)
  out[c("shallowest", "deepest", "deep_temp")] <- c(z[1], z[n], t[n])
  # Gaps are the depth between bins, beyond their own width
  out["largest_gap"] <- if (n >= 2) max(diff(z)) - bin_width else 0

  # The steepest change between adjacent bins, not across large gaps
  if (n >= 2) {
    dz <- diff(z)
    g <- abs(diff(t) / dz)
    g[dz > max_gap] <- NA
    if (any(!is.na(g))) {
      i <- which.max(g)
      out["gradient_max"] <- g[i]
      if (g[i] >= min_gradient) out["thermocline_depth"] <- (z[i] + z[i + 1]) / 2
    }
  }

  # The temperature at the reference depth, then the first depth below it
  # that differs by delta_t
  starts_below <- z[1] >= reference_depth
  ref <- if (starts_below) {
    if (z[1] - reference_depth <= bin_width) t[1] else NA_real_
  } else if (reference_depth > z[n]) {
    NA_real_
  } else {
    above <- max(which(z <= reference_depth))
    if (z[above] == reference_depth) t[above] else if (z[above + 1] - z[above] > max_gap) NA_real_ else stats::approx(z, t, xout = reference_depth)$y
  }
  if (is.na(ref)) return(out)
  out["ref_temp"] <- ref
  below <- if (starts_below) seq_len(n)[-1] else which(z > reference_depth)
  zz <- c(if (starts_below) z[1] else reference_depth, z[below])
  dd <- c(0, abs(t[below] - ref))
  j <- which(dd >= delta_t)[1]
  # Not across a large gap: the change could be anywhere in it
  if (!is.na(j) && zz[j] - zz[j - 1] <= max_gap) {
    out["mld"] <- zz[j - 1] + (delta_t - dd[j - 1]) / (dd[j] - dd[j - 1]) * (zz[j] - zz[j - 1])
  }
  out
}

#' Plot the water column of a tag by day
#'
#' `plot_thermal_structure` plots each day's temperature profile from
#' [thermal_structure()], with the mixed layer depth and thermocline, and
#' optionally each day's cluster.
#'
#' @param thermal The result of [thermal_structure()] for one tag.
#' @param results Optional. The results table from [results_table()], to show
#'   each day's cluster above the profiles.
#' @param palette The cluster colours, as in [plot_cluster_TDR()].
#'
#' @returns A ggplot object.
#'
#' @export
#'
#' @examples
#' filepath <- system.file("extdata", package = "FishDiveR")
#' archive_days <- readRDS(file.path(filepath, "data/archive_days.rds"))
#' archive_days$temp <- 18 + 3.5 * (1 - tanh((archive_days$depth - 40) / 8))
#' thermal <- thermal_structure(archive_days, tag_ID = "data")
#' plot_thermal_structure(thermal)
#'
plot_thermal_structure <- function(thermal, results = NULL, palette = "default") {
  if (!is.list(thermal) || !all(c("profiles", "daily", "settings") %in% names(thermal))) {
    stop("thermal must be the result of thermal_structure().")
  }
  profiles <- thermal$profiles
  daily <- thermal$daily
  if (length(unique(daily$tag_ID)) > 1) stop("thermal must be the result of thermal_structure() for one tag.")
  if (nrow(profiles) == 0) stop("No temperature profiles to plot: no depth bin had enough records.")
  windowed <- "window" %in% names(daily)
  key_of <- function(date, window) if (windowed) window_key(date, window) else format(as.Date(date))

  # Each day's position: windows share their day, in order
  day_key <- key_of(daily$date_only, daily$window)
  in_day <- stats::ave(seq_along(day_key), format(daily$date_only), FUN = seq_along)
  per_day <- stats::ave(seq_along(day_key), format(daily$date_only), FUN = length)
  daily$x <- as.numeric(daily$date_only) + (in_day - 0.5) / per_day - 0.5
  daily$w <- 1 / per_day
  at <- match(key_of(profiles$date_only, profiles$window), day_key)
  profiles$x <- daily$x[at]
  profiles$w <- daily$w[at]
  bin_width <- thermal$settings$bin_width

  lines <- rbind(
    data.frame(x = daily$x, depth = daily$thermal_mld, line = "Mixed layer depth"),
    data.frame(x = daily$x, depth = daily$thermal_thermocline_depth, line = "Thermocline")
  )
  lines$line <- factor(lines$line, levels = c("Mixed layer depth", "Thermocline"))
  date_labels <- function(x) format(as.Date(x, origin = "1970-01-01"), "%d %b %Y")

  p <- ggplot2::ggplot(profiles, ggplot2::aes(x = x, y = depth)) +
    ggplot2::geom_tile(ggplot2::aes(fill = temp, width = w), height = bin_width) +
    temperature_scale("fill") +
    ggplot2::geom_line(data = lines, ggplot2::aes(linetype = line), na.rm = TRUE) +
    ggplot2::geom_point(data = lines, ggplot2::aes(shape = line), size = 1, na.rm = TRUE) +
    ggplot2::scale_linetype_manual(values = c("Mixed layer depth" = "solid", "Thermocline" = "22"), drop = FALSE, name = NULL) +
    ggplot2::scale_shape_manual(values = c("Mixed layer depth" = 16, "Thermocline" = 1), drop = FALSE, name = NULL) +
    ggplot2::scale_y_reverse() +
    ggplot2::scale_x_continuous(labels = date_labels) +
    ggplot2::labs(x = NULL, y = "Depth (m)", fill = temperature_label, title = paste("Water column of tag", daily$tag_ID[1])) +
    ggplot2::theme_bw()

  if (!is.null(results)) {
    if (!is.data.frame(results) || !all(c("tag_ID", "date_only", "cluster") %in% names(results))) {
      stop("results must be a results table from results_table().")
    }
    k <- max(results$cluster, na.rm = TRUE)
    res <- results[results$tag_ID == daily$tag_ID[1], , drop = FALSE]
    res_key <- key_of(res$date_only, if (windowed && "window" %in% names(res)) res$window)
    daily$cluster <- res$cluster[match(day_key, res_key)]
    strip <- daily[!is.na(daily$cluster), , drop = FALSE]
    if (nrow(strip) > 0) {
      top <- -0.04 * max(profiles$depth + bin_width / 2)
      strip$cluster <- factor(strip$cluster, levels = seq_len(k))
      p <- p +
        ggplot2::geom_segment(
          data = strip,
          ggplot2::aes(x = x - w / 2, xend = x + w / 2, y = top, yend = top, colour = cluster),
          linewidth = 3, lineend = "butt", inherit.aes = FALSE
        ) +
        ggplot2::scale_colour_manual(values = cluster_palette(k, palette), drop = FALSE, name = "Cluster")
    }
  }
  p
}

#' Read a tag's saved water column
#'
#' `read_thermal` reads the files [thermal_structure()] saved with
#' `output = TRUE` in a tag's '3_Stats' folder.
#'
#' @param data_folder The folder with a sub-folder for each tag, as given to
#'   [thermal_structure()] as `output_folder`.
#' @param tag The tag ID.
#'
#' @returns The result of [thermal_structure()] (profiles, daily and
#'   settings), or NULL if the tag has none.
#' @export
#'
#' @examples
#' filepath <- system.file("extdata", package = "FishDiveR")
#' archive_days <- readRDS(file.path(filepath, "data/archive_days.rds"))
#' archive_days$temp <- 18 + 3.5 * (1 - tanh((archive_days$depth - 40) / 8))
#' folder <- file.path(tempdir(), "read_thermal_example")
#' thermal_structure(archive_days, tag_ID = "data", output = TRUE, output_folder = folder)
#' thermal <- read_thermal(folder, "data")
#' head(thermal$profiles)
#' unlink(folder, recursive = TRUE)
read_thermal <- function(data_folder, tag) {
  folder <- file.path(data_folder, tag, "3_Stats")
  files <- file.path(folder, c("thermal_profiles.csv", "thermal_stats.csv", "thermal_settings.rds"))
  if (!all(file.exists(files))) return(NULL)
  read <- function(file) {
    x <- utils::read.csv(file, stringsAsFactors = FALSE)
    x$tag_ID <- as.character(x$tag_ID)
    x$date_only <- as.Date(x$date_only)
    if ("window" %in% names(x)) x$window <- as.character(x$window)
    x
  }
  list(profiles = read(files[1]), daily = read(files[2]), settings = readRDS(files[3]))
}

#' Daily thermal values of tags, from their thermal_stats.csv files, or NULL
#' if none has any
#' @noRd
read_thermal_stats <- function(data_folder, tags) {
  rows <- lapply(tags, function(tag) {
    file <- file.path(data_folder, tag, "3_Stats", "thermal_stats.csv")
    if (!file.exists(file)) return(NULL)
    x <- utils::read.csv(file, stringsAsFactors = FALSE)
    x$tag_ID <- as.character(x$tag_ID)
    x$date_only <- as.Date(x$date_only)
    x
  })
  rows <- rows[!vapply(rows, is.null, logical(1))]
  if (length(rows) == 0) return(NULL)
  cols <- unique(unlist(lapply(rows, names)))
  rows <- lapply(rows, function(x) {
    x[setdiff(cols, names(x))] <- NA
    x[cols]
  })
  do.call(rbind, rows)
}

#' The methods text on the water column, from the tags' thermal settings (a
#' named list by tag, NULL for tags without), or "" for none
#' @noRd
thermal_methods <- function(thermal, windowed = FALSE) {
  thermal <- thermal[!vapply(thermal, is.null, logical(1))]
  if (length(thermal) == 0) return("")
  values <- function(name) {
    v <- unique(unlist(lapply(thermal, function(s) if (!is.null(s[[name]])) format(s[[name]]))))
    if (length(v) == 0) NA_character_ else and_list(v)
  }
  unit <- if (windowed) "window" else "day"
  total <- sum(unlist(lapply(thermal, `[[`, "days")))
  profiles <- sum(unlist(lapply(thermal, `[[`, "profiles")))
  mld <- sum(unlist(lapply(thermal, `[[`, "mld")))
  n <- length(thermal)
  paste0(
    "For ", if (n == 1) "the tag" else paste(n, "tags"), " with temperature, a temperature profile of the water column was made for each ", unit,
    " from the median temperature of the real records in ", values("bin_width"), " m depth bins with at least ", values("min_records"),
    " records. The mixed layer depth was the first depth below ", values("reference_depth"), " m where the temperature differed from that at ",
    values("reference_depth"), " m by at least ", values("delta_t"), " ", intToUtf8(176), "C (de Boyer Mont", intToUtf8(233), "gut et al. 2004), ",
    "and the thermocline depth the depth of the steepest change in temperature between adjacent bins, if at least ",
    values("min_gradient"), " ", intToUtf8(176), "C per m, both interpolated between bins, but not across gaps of more than ",
    values("max_gap"), " m in a profile. Of ", total, " ", unit, "s, ", profiles, " had a profile and ", mld, " a mixed layer depth (",
    "the others had profiles that didn't reach the reference depth or leave the mixed layer, or that left it across a larger gap). ",
    "The profiles cover only the depths the ", if (n == 1) "animal" else "animals", " visited. The water column was described, not clustered."
  )
}

#' Each cluster's water column: from the thermal columns of the results
#' table, or NULL without any
#' @noRd
cluster_thermal_summary <- function(days, k) {
  if (!"thermal_mean_temp" %in% names(days)) return(NULL)
  cluster <- factor(days$cluster, levels = seq_len(k))
  med <- function(x) {
    v <- tapply(x, cluster, function(y) if (all(is.na(y))) NA_real_ else stats::median(y, na.rm = TRUE))
    as.numeric(v)
  }
  count <- function(x) as.numeric(tapply(!is.na(x), cluster, sum))
  data.frame(
    cluster = seq_len(k),
    days = as.numeric(table(cluster)),
    profiles = count(days$thermal_deepest),
    mean_temp = med(days$thermal_mean_temp),
    ref_temp = med(days$thermal_ref_temp),
    deep_temp = med(days$thermal_deep_temp),
    mld_days = count(days$thermal_mld),
    mld = med(days$thermal_mld),
    thermocline_depth = med(days$thermal_thermocline_depth),
    gradient_max = med(days$thermal_gradient_max),
    deepest = med(days$thermal_deepest)
  )
}
