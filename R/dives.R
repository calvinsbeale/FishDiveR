#' Find the dives of a depth record
#'
#' `find_dives` finds each dive of an imported depth record, measures it, and
#' summarises the dives of each day.
#'
#' @details
#' A dive is a period deeper than \code{threshold}: it starts at the first
#' record deeper than it and ends at the last, and lasts from one to the
#' other, plus one sampling interval. Dives shorter than \code{min_duration_s}
#' are left out. Its bottom phase is from the first to the last record deeper
#' than \code{bottom} (by default 80\%) of its maximum depth: the descent is
#' before it and the ascent after it, and their rates are the change in
#' depth over their time. The surface interval is the time from the end of a
#' dive to the start of the next.
#'
#' Dives running into the start or end of the record are marked incomplete,
#' and those with records in gaps too long to fill (see
#' [regularise_archive()]) are marked as such; both are listed, but left out
#' of the daily summaries, as is the surface interval before a dive that
#' isn't complete. Each dive belongs to the day (or window) it starts in.
#'
#' Each dive's shape is set by the fraction of it spent in the bottom phase,
#' as in Wildlife Computers' Behavior Log: V-shaped up to the first of
#' \code{shape_cutoffs} (20\%), U-shaped up to the second (50\%) and square
#' above it. Its wiggles are the times it rises and then sinks again, each by
#' at least \code{wiggle_m}, in its bottom phase: small ups and downs at the
#' bottom of a dive, which papers on seals, seabirds and other divers often
#' read as chasing prey. Dives with fewer than \code{min_shape_records}
#' records are too coarse to have a shape, and are given none. The cut-offs
#' match the Behavior Log's with the default bottom phase (80\% of the
#' maximum depth); wiggles need depths measured to well under
#' \code{wiggle_m}. Shapes suggest behaviour rather than prove it: a flat
#' bottom can be resting on the seabed as well as feeding.
#'
#' Dives from the surface suit animals that return to it, such as
#' air-breathers, and fish that bask or feed near the surface. For animals
#' that stay deep, a deeper \code{threshold} finds excursions below that
#' depth instead. Correct the depths for any surface offset first (see
#' [import_tag_data()]'s `surface_offset`). Dives are measured, not
#' clustered: [results_table()] and [results_report()] add their daily
#' summaries to the clusters found from the wavelet and depth statistics.
#'
#' @inheritParams create_depth_stats
#' @param archive An archive from [import_tag_data()].
#' @param threshold Depth in metres a dive goes deeper than (default 5).
#' @param bottom The fraction of a dive's maximum depth from which its bottom
#'   phase starts (default 0.8).
#' @param min_duration_s The shortest dive kept, in seconds. NULL (the
#'   default) keeps dives of at least 2 records.
#' @param shape_cutoffs Two fractions of a dive's duration in its bottom
#'   phase: dives up to the first are V-shaped, up to the second U-shaped and
#'   above it square (default 0.2 and 0.5).
#' @param wiggle_m The smallest rise, and then fall, in metres in the bottom
#'   phase counted as a wiggle (default 1).
#' @param min_shape_records The fewest records a dive needs to be given a
#'   shape and its wiggles counted (default 10).
#' @param output Logical. If TRUE, the dives are saved as 'dives.csv', their
#'   daily summary as 'dive_stats.csv' and the settings as
#'   'dive_settings.rds', in the tag's '3_Stats' folder in
#'   \code{output_folder}. Defaults to FALSE.
#'
#' @returns A list of:
#'   * dives: one row per dive: tag_ID, dive (its number), date_only (and
#'     window) of the day it starts in, start and end (times), duration_s,
#'     max_depth, mean_depth, bottom_s (bottom time), bottom_fraction (of the
#'     duration), descent_s, ascent_s, descent_rate and ascent_rate (m/s),
#'     surface_s (the surface interval after the dive), records (its number
#'     of records), shape ("V", "U" or "Square", or NA with too few records),
#'     wiggles (in its bottom phase, NA with too few records), and complete
#'     and gap (whether it is complete, and has records in a long gap).
#'   * daily: one row per day (or window) analysed: tag_ID, date_only (and
#'     window), dive_count (complete dives without long gaps), dive_time_pct
#'     (the percentage of time deeper than \code{threshold}), and the median
#'     dive duration (min), maximum depth (m), bottom fraction, descent and
#'     ascent rates (m/s) and surface interval (min), and the longest and
#'     deepest dive; and of the dives with a shape, the percentage V-shaped
#'     (dive_v_pct), U-shaped (dive_u_pct) and square (dive_square_pct), the
#'     percentage with at least one wiggle (dive_wiggle_pct) and the mean
#'     number of wiggles a dive (dive_wiggles_mean).
#'   * settings: threshold, bottom, min_duration_s, shape_cutoffs, wiggle_m,
#'     min_shape_records and interval_s.
#'
#' @export
#'
#' @examples
#' filepath <- system.file("extdata", package = "FishDiveR")
#' archive_days <- readRDS(file.path(filepath, "data/archive_days.rds"))
#' dives <- find_dives(archive_days, tag_ID = "data", threshold = 10)
#' head(dives$dives)
#' dives$daily
#'
find_dives <- function(archive,
                       tag_ID,
                       threshold = 5,
                       bottom = 0.8,
                       min_duration_s = NULL,
                       shape_cutoffs = c(0.2, 0.5),
                       wiggle_m = 1,
                       min_shape_records = 10,
                       output = FALSE,
                       output_folder = NULL,
                       verbose = FALSE) {
  if (!is.data.frame(archive) || !all(c("date", "depth", "date_only") %in% names(archive))) {
    stop("archive must be an archive from import_tag_data(), with 'date', 'depth' and 'date_only' columns.")
  }
  if (!is.character(tag_ID) || length(tag_ID) != 1) stop("tag_ID must be a character string.")
  if (!is.numeric(threshold) || length(threshold) != 1 || is.na(threshold) || threshold < 0) {
    stop("threshold must be a depth in metres of 0 or more.")
  }
  if (!is.numeric(bottom) || length(bottom) != 1 || is.na(bottom) || bottom <= 0 || bottom >= 1) {
    stop("bottom must be a fraction of the maximum depth, above 0 and below 1, e.g. 0.8.")
  }
  if (!is.null(min_duration_s) && (!is.numeric(min_duration_s) || length(min_duration_s) != 1 || is.na(min_duration_s) || min_duration_s < 0)) {
    stop("min_duration_s must be NULL or a number of seconds of 0 or more.")
  }
  if (!is.numeric(shape_cutoffs) || length(shape_cutoffs) != 2 || anyNA(shape_cutoffs) || shape_cutoffs[1] <= 0 ||
    shape_cutoffs[2] >= 1 || shape_cutoffs[1] >= shape_cutoffs[2]) {
    stop("shape_cutoffs must be two increasing fractions of the dive above 0 and below 1, e.g. c(0.2, 0.5).")
  }
  if (!is.numeric(wiggle_m) || length(wiggle_m) != 1 || is.na(wiggle_m) || wiggle_m <= 0) {
    stop("wiggle_m must be a depth in metres above 0.")
  }
  if (!is.numeric(min_shape_records) || length(min_shape_records) != 1 || is.na(min_shape_records) ||
    min_shape_records < 2 || min_shape_records != floor(min_shape_records)) {
    stop("min_shape_records must be a whole number of records of 2 or more.")
  }
  if (isTRUE(output) && is.null(output_folder)) stop("When output = TRUE, output_folder must be provided.")

  archive <- as.data.frame(archive)
  n <- nrow(archive)
  times <- as.numeric(archive$date)
  interval <- attr(archive, "interval_s")
  if (is.null(interval)) interval <- if (n > 1) stats::median(diff(times)) else NA_real_
  if (is.null(min_duration_s)) min_duration_s <- 2 * interval
  windowed <- "window" %in% names(archive)
  long_gap <- if ("long_gap" %in% names(archive)) archive$long_gap else rep(FALSE, n)
  depth <- archive$depth

  # Runs of records deeper than the threshold
  deep <- depth > threshold
  runs <- rle(deep)
  ends <- cumsum(runs$lengths)
  starts <- ends - runs$lengths + 1
  first <- starts[runs$values]
  last <- ends[runs$values]
  duration <- times[last] - times[first] + interval
  keep <- duration >= min_duration_s
  first <- first[keep]
  last <- last[keep]

  dives <- if (length(first) == 0) {
    empty_dives(tag_ID, windowed, attr(archive$date, "tzone"))
  } else {
    # Measure every dive at once: each record of a dive gets its dive number
    id <- rep(seq_along(first), last - first + 1)
    idx <- unlist(lapply(seq_along(first), function(i) first[i]:last[i]), use.names = FALSE)
    d <- data.table::data.table(id = id, idx = idx, depth = depth[idx], gap = long_gap[idx])
    m <- d[, {
      max_d <- max(depth)
      in_bottom <- which(depth >= bottom * max_d)
      list(
        max_depth = max_d,
        mean_depth = mean(depth),
        bottom_first = idx[in_bottom[1]],
        bottom_last = idx[in_bottom[length(in_bottom)]],
        wiggles = count_wiggles(depth[in_bottom[1]:in_bottom[length(in_bottom)]], wiggle_m),
        gap = any(gap)
      )
    }, by = id]
    data.table::setorder(m, id)
    descent_s <- times[m$bottom_first] - times[first]
    ascent_s <- times[last] - times[m$bottom_last]
    start <- archive$date[first]
    end <- archive$date[last]
    surface_s <- c(times[first[-1]] - times[last[-length(last)]] - interval, NA_real_)
    out <- data.frame(
      tag_ID = tag_ID,
      dive = seq_along(first),
      date_only = archive$date_only[first],
      window = if (windowed) archive$window[first] else NA_character_,
      start = start,
      end = end,
      duration_s = times[last] - times[first] + interval,
      max_depth = m$max_depth,
      mean_depth = m$mean_depth,
      bottom_s = times[m$bottom_last] - times[m$bottom_first] + interval,
      descent_s = descent_s,
      ascent_s = ascent_s,
      descent_rate = ifelse(descent_s > 0, (depth[m$bottom_first] - depth[first]) / descent_s, NA_real_),
      ascent_rate = ifelse(ascent_s > 0, (depth[m$bottom_last] - depth[last]) / ascent_s, NA_real_),
      surface_s = surface_s,
      complete = first > 1 & last < n,
      gap = m$gap,
      stringsAsFactors = FALSE
    )
    out$bottom_fraction <- out$bottom_s / out$duration_s
    out$records <- last - first + 1L
    shaped <- out$records >= min_shape_records
    out$shape <- ifelse(
      shaped,
      ifelse(out$bottom_fraction > shape_cutoffs[2], "Square", ifelse(out$bottom_fraction > shape_cutoffs[1], "U", "V")),
      NA_character_
    )
    out$wiggles <- ifelse(shaped, m$wiggles, NA_integer_)
    out <- out[, dive_columns]
    if (!windowed) out$window <- NULL
    out
  }

  # The surface interval before an incomplete dive or one with a long gap
  # isn't known either
  usable <- dives$complete & !dives$gap
  if (nrow(dives) > 1) {
    next_ok <- c(usable[-1], FALSE)
    dives$surface_s[!next_ok] <- NA_real_
  }

  daily <- daily_dives(archive, dives, usable, threshold, tag_ID, windowed)
  settings <- list(
    threshold = threshold, bottom = bottom, min_duration_s = min_duration_s, shape_cutoffs = shape_cutoffs,
    wiggle_m = wiggle_m, min_shape_records = min_shape_records, interval_s = interval
  )
  shaped <- usable & !is.na(dives$shape)

  if (verbose) {
    message(
      "Dives deeper than ", threshold, " m (at least ", format_seconds(min_duration_s), "): ", format(nrow(dives), big.mark = ","),
      ", of which ", format(sum(usable), big.mark = ","), " complete and without long gaps",
      if (nrow(daily) > 0) paste0(", over ", nrow(daily), if (windowed) " windows" else " days") else "", "."
    )
    if (sum(usable) > 0) {
      message(
        "Median dive: ", round(stats::median(dives$duration_s[usable]) / 60, 1), " min, to ",
        round(stats::median(dives$max_depth[usable]), 1), " m. Longest ", round(max(dives$duration_s[usable]) / 60, 1),
        " min; deepest ", round(max(dives$max_depth[usable]), 1), " m."
      )
    }
    if (sum(usable) > 0) {
      pct <- function(x) paste0(round(100 * mean(x)), "%")
      message(
        if (sum(shaped) == 0) {
          paste0("No dive had the ", min_shape_records, " records needed for a shape.")
        } else {
          paste0(
            "Shapes of ", format(sum(shaped), big.mark = ","), " dives with at least ", min_shape_records, " records: ",
            pct(dives$shape[shaped] == "V"), " V, ", pct(dives$shape[shaped] == "U"), " U, ",
            pct(dives$shape[shaped] == "Square"), " square; ", pct(dives$wiggles[shaped] > 0), " with wiggles."
          )
        }
      )
    }
  }

  if (isTRUE(output)) {
    folder <- file.path(output_folder, tag_ID, "3_Stats")
    dir.create(folder, recursive = TRUE, showWarnings = FALSE)
    written <- dives
    tz <- attr(archive$date, "tzone")
    written$start <- format(written$start, "%Y-%m-%d %H:%M:%S")
    written$end <- format(written$end, "%Y-%m-%d %H:%M:%S")
    utils::write.csv(written, file.path(folder, "dives.csv"), row.names = FALSE)
    utils::write.csv(daily, file.path(folder, "dive_stats.csv"), row.names = FALSE)
    saveRDS(c(settings, list(time_zone = if (is.null(tz)) "UTC" else tz, dives = nrow(dives), usable = sum(usable), shaped = sum(shaped))),
      file.path(folder, "dive_settings.rds"))
    if (verbose) message("Output files: ", folder, "/dives.csv and dive_stats.csv")
  }

  list(dives = dives, daily = daily, settings = settings)
}

#' A data frame of no dives, with the columns of find_dives()
#' @noRd
empty_dives <- function(tag_ID, windowed, tz) {
  tz <- if (is.null(tz)) "UTC" else tz
  out <- data.frame(
    tag_ID = character(), dive = integer(), date_only = as.Date(character()), window = character(),
    start = as.POSIXct(character(), tz = tz), end = as.POSIXct(character(), tz = tz),
    duration_s = numeric(), max_depth = numeric(), mean_depth = numeric(), bottom_s = numeric(),
    bottom_fraction = numeric(), descent_s = numeric(), ascent_s = numeric(), descent_rate = numeric(),
    ascent_rate = numeric(), surface_s = numeric(), records = integer(), shape = character(), wiggles = integer(),
    complete = logical(), gap = logical(),
    stringsAsFactors = FALSE
  )
  out <- out[, dive_columns]
  if (!windowed) out$window <- NULL
  out
}

#' The columns of find_dives()'s dives, in order
#' @noRd
dive_columns <- c(
  "tag_ID", "dive", "date_only", "window", "start", "end", "duration_s", "max_depth", "mean_depth",
  "bottom_s", "bottom_fraction", "descent_s", "ascent_s", "descent_rate", "ascent_rate", "surface_s",
  "records", "shape", "wiggles", "complete", "gap"
)

#' The wiggles in a dive's bottom phase: the times its depth rises and then
#' falls again, each by at least size metres. Turns are found as a zigzag:
#' a turn counts once the depth has moved back from it by at least size.
#' @noRd
count_wiggles <- function(depth, size) {
  depth <- depth[!is.na(depth)]
  n <- length(depth)
  if (n < 3) return(0L)
  wiggles <- 0L
  dir <- 0L # 1 sinking, -1 rising, 0 not yet known
  lo <- hi <- ext <- depth[1]
  for (i in 2:n) {
    v <- depth[i]
    if (dir == 0L) {
      lo <- min(lo, v)
      hi <- max(hi, v)
      if (hi - lo >= size) {
        dir <- if (v == hi) 1L else -1L
        ext <- v
      }
    } else if (dir == 1L) {
      if (v > ext) {
        ext <- v
      } else if (ext - v >= size) {
        dir <- -1L
        ext <- v
      }
    } else {
      if (v < ext) {
        ext <- v
      } else if (v - ext >= size) {
        # Rose by at least size, and has now sunk by at least size
        wiggles <- wiggles + 1L
        dir <- 1L
        ext <- v
      }
    }
  }
  wiggles
}

#' The daily summary of find_dives(): one row per day (or window) analysed
#' @noRd
daily_dives <- function(archive, dives, usable, threshold, tag_ID, windowed) {
  key_of <- function(date, window) if (windowed) window_key(date, window) else format(as.Date(date))
  coverage <- attr(archive, "day_coverage")
  days <- if (!is.null(coverage)) {
    coverage <- coverage[coverage$kept, , drop = FALSE]
    data.frame(date_only = coverage$date, window = if (windowed) coverage$window else NA_character_, stringsAsFactors = FALSE)
  } else {
    u <- unique(data.frame(date_only = archive$date_only, window = if (windowed) archive$window else NA_character_, stringsAsFactors = FALSE))
    u
  }
  day_key <- key_of(days$date_only, days$window)

  # Time deeper than the threshold, from the records outside long gaps
  real <- if ("long_gap" %in% names(archive)) !archive$long_gap else rep(TRUE, nrow(archive))
  record_key <- key_of(archive$date_only, if (windowed) archive$window else NULL)
  pct <- tapply(archive$depth[real] > threshold, record_key[real], mean) * 100

  ok <- dives[usable, , drop = FALSE]
  dive_key <- if (nrow(ok) > 0) key_of(ok$date_only, if (windowed) ok$window else NULL) else character()
  by_day <- function(x, fun) {
    out <- rep(NA_real_, length(day_key))
    if (length(x) == 0) return(out)
    v <- tapply(x, dive_key, function(y) {
      y <- y[!is.na(y)]
      if (length(y) == 0) NA_real_ else fun(y)
    })
    out[day_key %in% names(v)] <- v[day_key[day_key %in% names(v)]]
    out
  }
  count <- as.integer(table(factor(dive_key, levels = day_key)))

  daily <- data.frame(
    tag_ID = rep(tag_ID, length(day_key)),
    date_only = as.Date(days$date_only),
    window = days$window,
    dive_count = count,
    dive_time_pct = unname(as.numeric(pct[day_key])),
    dive_duration_median_min = by_day(ok$duration_s, stats::median) / 60,
    dive_duration_max_min = by_day(ok$duration_s, max) / 60,
    dive_depth_median = by_day(ok$max_depth, stats::median),
    dive_depth_max = by_day(ok$max_depth, max),
    dive_bottom_fraction_median = by_day(ok$bottom_fraction, stats::median),
    dive_descent_rate_median = by_day(ok$descent_rate, stats::median),
    dive_ascent_rate_median = by_day(ok$ascent_rate, stats::median),
    dive_surface_median_min = by_day(ok$surface_s, stats::median) / 60,
    stringsAsFactors = FALSE
  )
  # Shapes, as percentages of the dives with a shape
  shape <- if ("shape" %in% names(ok)) ok$shape else rep(NA_character_, nrow(ok))
  wiggles <- if ("wiggles" %in% names(ok)) ok$wiggles else rep(NA_real_, nrow(ok))
  pct_of <- function(hit) by_day(ifelse(is.na(shape), NA_real_, 100 * hit), mean)
  daily$dive_v_pct <- pct_of(shape %in% "V")
  daily$dive_u_pct <- pct_of(shape %in% "U")
  daily$dive_square_pct <- pct_of(shape %in% "Square")
  daily$dive_wiggle_pct <- pct_of(!is.na(wiggles) & wiggles > 0)
  daily$dive_wiggles_mean <- by_day(as.numeric(wiggles), mean)
  if (!windowed) daily$window <- NULL
  rownames(daily) <- NULL
  daily
}

#' Daily dive summaries of tags, from their dive_stats.csv files, or NULL if
#' none has any
#' @noRd
read_dive_stats <- function(data_folder, tags) {
  rows <- lapply(tags, function(tag) {
    file <- file.path(data_folder, tag, "3_Stats", "dive_stats.csv")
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

#' Dives of tags, from their dives.csv files, or NULL if none has any
#' @noRd
read_dives <- function(data_folder, tags) {
  rows <- lapply(tags, function(tag) {
    file <- file.path(data_folder, tag, "3_Stats", "dives.csv")
    if (!file.exists(file)) return(NULL)
    x <- utils::read.csv(file, stringsAsFactors = FALSE)
    if (nrow(x) == 0) return(NULL)
    x$tag_ID <- as.character(x$tag_ID)
    x$date_only <- as.Date(x$date_only)
    if (!"window" %in% names(x)) x$window <- NA_character_
    x
  })
  rows <- rows[!vapply(rows, is.null, logical(1))]
  if (length(rows) == 0) return(NULL)
  do.call(rbind, rows)
}

#' The methods text on dives, from the tags' dive settings (a named list by
#' tag, NULL for tags without dives), or "" for none
#' @noRd
dive_methods <- function(dives, windowed = FALSE) {
  dives <- dives[!vapply(dives, is.null, logical(1))]
  if (length(dives) == 0) return("")
  values <- function(name, fmt = format) {
    v <- unique(unlist(lapply(dives, function(s) if (!is.null(s[[name]])) fmt(s[[name]]))))
    if (length(v) == 0) NA_character_ else if (length(v) == 1) v else paste(paste(v[-length(v)], collapse = ", "), "and", v[length(v)])
  }
  threshold <- values("threshold")
  bottom <- values("bottom", function(x) format(100 * x))
  shortest <- values("min_duration_s", format_seconds)
  total <- sum(unlist(lapply(dives, `[[`, "dives")))
  usable <- sum(unlist(lapply(dives, `[[`, "usable")))
  unit <- if (windowed) "window" else "day"
  paste0(
    "Dives were periods deeper than ", threshold, " m lasting at least ", shortest, ". Each dive's bottom phase ran from the ",
    "first to the last record deeper than ", bottom, "% of its maximum depth, with the descent before it and the ascent ",
    "after it, and its surface interval was the time to the next dive. Of ", format(total, big.mark = ","), " dives, ",
    format(usable, big.mark = ","), " were complete and without long gaps, and were summarised for each ", unit,
    " by their median duration, maximum depth, bottom-phase fraction of the duration, descent and ascent rates and ",
    "surface interval, with the percentage of time deeper than ", threshold, " m.",
    dive_shape_methods(dives, unit),
    " Dives were described, not clustered."
  )
}

#' The methods text on dive shapes, or "" for dive settings saved before
#' shapes were added
#' @noRd
dive_shape_methods <- function(dives, unit) {
  with_shapes <- vapply(dives, function(s) !is.null(s$shape_cutoffs), logical(1))
  if (!any(with_shapes)) return("")
  dives <- dives[with_shapes]
  pct <- function(i) values_of(dives, function(s) format(100 * s$shape_cutoffs[i]))
  records <- values_of(dives, function(s) format(s$min_shape_records))
  wiggle <- values_of(dives, function(s) format(s$wiggle_m))
  shaped <- sum(unlist(lapply(dives, function(s) if (is.null(s$shaped)) 0 else s$shaped)))
  paste0(
    " Each dive of at least ", records, " records was given a shape from the percentage of its duration in the ",
    "bottom phase, as in Wildlife Computers' Behavior Log: V-shaped up to ", pct(1), "%, U-shaped up to ", pct(2),
    "% and square above it, and its wiggles were counted: the times its depth rose and then fell again by at least ",
    wiggle, " m in the bottom phase. Of the complete dives, ", format(shaped, big.mark = ","), " had a shape, and each ",
    unit,
    "'s percentages of V-shaped, U-shaped and square dives and of dives with wiggles were added to its summary."
  )
}

#' The distinct values of a setting across tags, as text: "a", "a and b" or
#' "a, b and c"
#' @noRd
values_of <- function(settings, fmt) {
  v <- unique(unlist(lapply(settings, fmt)))
  if (length(v) == 0) NA_character_ else if (length(v) == 1) v else paste(paste(v[-length(v)], collapse = ", "), "and", v[length(v)])
}

#' Each cluster's dives: from the daily dive summaries of the days in the
#' results table, or NULL without any
#' @noRd
cluster_dive_summary <- function(days, data_folder, k) {
  if (is.null(data_folder)) return(NULL)
  dives <- read_dives(data_folder, unique(days$tag_ID))
  if (is.null(dives)) return(NULL)
  cluster <- dive_clusters(dives, days)
  ok <- !is.na(cluster) & as.logical(dives$complete) & !as.logical(dives$gap)
  dives <- dives[ok, , drop = FALSE]
  cluster <- factor(cluster[ok], levels = seq_len(k))
  days_in <- table(factor(days$cluster, levels = seq_len(k)))
  med <- function(x, scale = 1) {
    v <- tapply(x, cluster, function(y) if (all(is.na(y))) NA_real_ else stats::median(y, na.rm = TRUE))
    as.numeric(v) / scale
  }
  counts <- as.numeric(table(cluster))
  time_deep <- if ("dive_time_pct" %in% names(days)) as.numeric(tapply(days$dive_time_pct, factor(days$cluster, levels = seq_len(k)), mean, na.rm = TRUE)) else rep(NA_real_, k)
  data.frame(
    cluster = seq_len(k),
    days = as.numeric(days_in),
    dives = counts,
    dives_per_day = counts / pmax(as.numeric(days_in), 1),
    duration_min = med(dives$duration_s, 60),
    max_depth = med(dives$max_depth),
    bottom_fraction = med(dives$bottom_fraction),
    descent_rate = med(dives$descent_rate),
    ascent_rate = med(dives$ascent_rate),
    surface_min = med(dives$surface_s, 60),
    time_deep_pct = time_deep,
    shape_summary(dives, cluster)
  )
}

#' The cluster of each dive's day (or window) in a results table, or NA
#' @noRd
dive_clusters <- function(dives, days) {
  windowed <- "window" %in% names(days)
  if (windowed && !"window" %in% names(dives)) dives$window <- NA_character_
  key <- function(tag, date, window) paste(tag, if (windowed) window_key(date, window) else format(as.Date(date)))
  days$cluster[match(key(dives$tag_ID, dives$date_only, dives$window), key(days$tag_ID, days$date_only, days$window))]
}

#' The shapes of dives in each group: the number with a shape, the
#' percentages V-shaped, U-shaped, square and with wiggles, and the mean
#' number of wiggles
#' @noRd
shape_summary <- function(dives, group) {
  shape <- if ("shape" %in% names(dives)) as.character(dives$shape) else rep(NA_character_, nrow(dives))
  wiggles <- if ("wiggles" %in% names(dives)) as.numeric(dives$wiggles) else rep(NA_real_, nrow(dives))
  shape[shape %in% ""] <- NA
  has <- !is.na(shape)
  mean_of <- function(x) as.numeric(tapply(x[has], group[has], mean))
  data.frame(
    shaped = as.numeric(table(group[has])),
    v_pct = mean_of(100 * (shape == "V")),
    u_pct = mean_of(100 * (shape == "U")),
    square_pct = mean_of(100 * (shape == "Square")),
    wiggle_pct = mean_of(100 * (wiggles > 0)),
    wiggles_mean = mean_of(wiggles)
  )
}

#' Plot the shapes of dives
#'
#' `plot_dive_shapes` shows the percentage of dives that are V-shaped,
#' U-shaped and square (see [find_dives()]), for each day, or for each cluster
#' when given a results table. Above each bar are the percentage of dives with
#' wiggles and, in brackets, the number of dives with a shape.
#'
#' Only complete dives without long gaps, and with enough records for a
#' shape, are shown.
#'
#' @param dives The result of [find_dives()], a list of them (e.g. for
#'   several tags), or a data frame of dives (its `dives`).
#' @param results Optional. A results table from [results_table()]: the dives
#'   are then grouped by the cluster of their day.
#'
#' @returns A ggplot.
#' @export
#'
#' @examples
#' filepath <- system.file("extdata", package = "FishDiveR")
#' archive_days <- readRDS(file.path(filepath, "data/archive_days.rds"))
#' dives <- find_dives(archive_days, tag_ID = "data", threshold = 10)
#' plot_dive_shapes(dives)
#'
plot_dive_shapes <- function(dives, results = NULL) {
  is_one <- function(x) is.list(x) && !is.data.frame(x) && all(c("dives", "daily", "settings") %in% names(x))
  if (is_one(dives)) {
    dives <- dives$dives
  } else if (is.list(dives) && !is.data.frame(dives) && length(dives) > 0 && all(vapply(dives, is_one, logical(1)))) {
    dives <- do.call(rbind, lapply(dives, function(x) {
      d <- x$dives
      if (!"window" %in% names(d)) d$window <- rep(NA_character_, nrow(d))
      d
    }))
  }
  if (!is.data.frame(dives) || !all(c("tag_ID", "date_only", "shape", "wiggles", "complete", "gap") %in% names(dives))) {
    stop("dives must be the result of find_dives(), a list of them, or its data frame of dives.")
  }
  dives <- dives[as.logical(dives$complete) & !as.logical(dives$gap) & !is.na(dives$shape) & dives$shape != "", , drop = FALSE]
  if (nrow(dives) == 0) stop("No complete dive has a shape to plot: dives need at least min_shape_records records.")

  if (!is.null(results)) {
    if (!is.data.frame(results) || !all(c("tag_ID", "date_only", "cluster") %in% names(results))) {
      stop("results must be a results table from results_table().")
    }
    k <- max(results$cluster, na.rm = TRUE)
    cluster <- dive_clusters(dives, results)
    dives <- dives[!is.na(cluster), , drop = FALSE]
    if (nrow(dives) == 0) stop("None of the dives' days are in the results table.")
    group <- factor(cluster[!is.na(cluster)], levels = seq_len(k))
    x_label <- "Cluster"
  } else {
    windowed <- "window" %in% names(dives) && any(!is.na(dives$window))
    label <- if (windowed) paste(format(as.Date(dives$date_only)), dives$window) else format(as.Date(dives$date_only))
    if (length(unique(dives$tag_ID)) > 1) label <- paste(dives$tag_ID, label)
    group <- factor(label, levels = unique(label[order(dives$tag_ID, as.Date(dives$date_only))]))
    x_label <- NULL
  }
  shapes <- c("V", "U", "Square")
  counts <- as.data.frame(table(group = group, shape = factor(dives$shape, levels = shapes)))
  totals <- tapply(counts$Freq, counts$group, sum)
  counts$pct <- ifelse(totals[counts$group] > 0, 100 * counts$Freq / totals[counts$group], 0)
  counts$shape <- factor(counts$shape, levels = rev(shapes))
  wiggly <- tapply(dives$wiggles > 0, group, mean)
  labels <- data.frame(
    group = factor(names(totals), levels = levels(group)),
    n = as.numeric(totals),
    text = ifelse(totals > 0, paste0(round(100 * as.numeric(wiggly)), "% (", as.numeric(totals), ")"), "")
  )
  tags <- unique(dives$tag_ID)

  p <- ggplot2::ggplot(counts, ggplot2::aes(x = group, y = pct, fill = shape)) +
    ggplot2::geom_col(width = 0.8) +
    ggplot2::geom_text(data = labels, ggplot2::aes(x = group, y = 104, label = text), inherit.aes = FALSE, size = 3) +
    ggplot2::scale_fill_manual(
      values = c(V = "#E69F00", U = "#56B4E9", Square = "#0072B2"),
      breaks = shapes, labels = c("V-shaped", "U-shaped", "Square"), name = "Shape"
    ) +
    ggplot2::scale_y_continuous(breaks = seq(0, 100, 25), limits = c(0, 108), expand = c(0, 0)) +
    ggplot2::labs(
      x = x_label, y = "Dives (%)",
      title = paste0("Dive shapes", if (length(tags) == 1) paste0(", tag ", tags) else ""),
      subtitle = "Above each bar: the percentage of dives with wiggles (and the number of dives with a shape)"
    ) +
    ggplot2::theme_bw()
  if (is.null(results) && nlevels(group) > 8) {
    p <- p + ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 90, hjust = 1, vjust = 0.5))
  }
  p
}
