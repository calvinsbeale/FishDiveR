#' Check a depth record for signs of the tag's fate
#'
#' `check_tag_fate` looks through a tag's depth (and temperature) record for
#' periods that may not be the animal's own behaviour: the tag floating at
#' the surface, staying at one depth, or warmer than the water. Check these
#' before analysis, and leave out the records after them by setting an
#' earlier release time in [import_tag_data()].
#'
#' @details
#' The real records (not filled, see [regularise_archive()]) are summarised
#' for each hour. A period is flagged as:
#'
#' * **at the surface**: at least \code{still_hours} hours in a row whose
#'   depths stay within \code{still_range} metres of each other, with a median
#'   no deeper than \code{surface_depth}. A tag that has come off, or released
#'   early, floats at the surface until it is due to pop up; most pop-up
#'   satellite tags are shed before then (Musyl et al. 2011).
#' * **still at depth**: the same, deeper than \code{surface_depth}. A dead
#'   animal may sink and lie on the bottom (Musyl et al. 2011), as may a shed
#'   tag that doesn't float; some animals also rest on the bottom.
#' * **warm**: at least \code{warm_hours} hours in a row in which every
#'   temperature is more than \code{warm_margin} degrees C warmer than any
#'   the tag recorded on earlier days (hours already flagged as warm aren't
#'   counted as water).
#'   A tag eaten by a warm-bodied predator, such as a lamnid shark or a
#'   marine mammal, records its body temperature, warmer than the water and
#'   not changing with depth; Kerstetter et al. (2004) describe predation
#'   seen in the records of satellite tags. Moving into warmer water can do
#'   this too, and a cold-blooded predator's body is as cold as the water, so
#'   this finds only some predation. Needs temperature.
#'
#' These are signs to check, not proof: look at each period in the record
#' (see [plot_tag_fate()]). A period that lasts to the end of the record
#' suggests the record after its start isn't the animal's, and so does any
#' warm period: `suggested_release` is the earliest such start, to use as the
#' release time if the check agrees.
#'
#' @inheritParams create_depth_stats
#' @param archive An archive from [import_tag_data()].
#' @param still_range Depth range in metres within which the depth counts as
#'   not changing (default 5).
#' @param still_hours The fewest hours in a row for a period at the surface
#'   or still at depth (default 24).
#' @param surface_depth A still period with a median depth no deeper than
#'   this, in metres, is at the surface (default 2).
#' @param warm_margin How much warmer, in degrees C, than any water recorded
#'   on earlier days counts as warm (default 2).
#' @param warm_hours The fewest hours in a row for a warm period (default 3).
#' @param output Logical. If TRUE, the result is saved as 'tag_fate.rds', and
#'   its periods as 'tag_fate.csv', in the tag's folder in
#'   \code{output_folder}. Defaults to FALSE.
#'
#' @returns A list of class 'FishDiveR_fate':
#'   * events: one row per period flagged: tag_ID, type ("at the surface",
#'     "still at depth" or "warm"), start and end (times), hours,
#'     depth_median, depth_range, temp_median, temp_water (for warm periods,
#'     the warmest water recorded before), and to_end (whether it lasts to
#'     the end of the record).
#'   * hourly: the hourly summary checked: time (the start of each hour),
#'     records, depth_min, depth_max, depth_median, temp_median and the type
#'     of any period it is in.
#'   * suggested_release: the start of the earliest period that lasts to the
#'     end of the record, or of the first warm period, or NA if none.
#'   * settings: the settings used, the tag ID, the hours checked and the time
#'     zone.
#'
#' @references Kerstetter, D. W., Polovina, J. J., & Graves, J. E. (2004).
#'   Evidence of shark predation and scavenging on fishes equipped with pop-up
#'   satellite archival tags. Fishery Bulletin, 102(4), 750-756.
#'
#'   Musyl, M. K., Domeier, M. L., Nasby-Lucas, N., Brill, R. W., McNaughton,
#'   L. M., Swimmer, J. Y., Lutcavage, M. S., Wilson, S. G., Galuardi, B., &
#'   Liddle, J. B. (2011). Performance of pop-up satellite archival tags.
#'   Marine Ecology Progress Series, 433, 1-28.
#'
#' @export
#'
#' @examples
#' filepath <- system.file("extdata", package = "FishDiveR")
#' archive_days <- readRDS(file.path(filepath, "data/archive_days.rds"))
#' check_tag_fate(archive_days, tag_ID = "data")
#'
check_tag_fate <- function(archive,
                           tag_ID,
                           still_range = 5,
                           still_hours = 24,
                           surface_depth = 2,
                           warm_margin = 2,
                           warm_hours = 3,
                           output = FALSE,
                           output_folder = NULL,
                           verbose = FALSE) {
  if (!is.data.frame(archive) || !all(c("date", "depth") %in% names(archive))) {
    stop("archive must be an archive from import_tag_data(), with 'date' and 'depth' columns.")
  }
  if (!is.character(tag_ID) || length(tag_ID) != 1) stop("tag_ID must be a character string.")
  number <- function(x, min = 0) is.numeric(x) && length(x) == 1 && !is.na(x) && x > min
  if (!number(still_range)) stop("still_range must be a depth range in metres above 0.")
  if (!number(still_hours)) stop("still_hours must be a number of hours above 0.")
  if (!is.numeric(surface_depth) || length(surface_depth) != 1 || is.na(surface_depth) || surface_depth < 0) {
    stop("surface_depth must be a depth in metres of 0 or more.")
  }
  if (!is.numeric(warm_margin) || length(warm_margin) != 1 || is.na(warm_margin) || warm_margin < 0) {
    stop("warm_margin must be a temperature difference of 0 or more.")
  }
  if (!number(warm_hours)) stop("warm_hours must be a number of hours above 0.")
  if (isTRUE(output) && is.null(output_folder)) stop("When output = TRUE, output_folder must be provided.")

  tz <- attr(archive$date, "tzone")
  if (is.null(tz) || !nzchar(tz)) tz <- "UTC"
  archive <- as.data.frame(archive)
  real <- !is.na(archive$depth)
  if ("filled" %in% names(archive)) real <- real & !archive$filled
  if ("long_gap" %in% names(archive)) real <- real & !archive$long_gap
  has_temp <- "temp" %in% names(archive) && any(!is.na(archive$temp[real]))

  # Each hour's records
  hour <- floor(as.numeric(archive$date[real]) / 3600)
  depth <- archive$depth[real]
  temp <- if (has_temp) archive$temp[real] else rep(NA_real_, length(depth))
  by_hour <- split(seq_along(hour), hour)
  h <- data.frame(
    hour = as.numeric(names(by_hour)),
    records = lengths(by_hour),
    depth_min = vapply(by_hour, function(i) min(depth[i]), numeric(1)),
    depth_max = vapply(by_hour, function(i) max(depth[i]), numeric(1)),
    depth_median = vapply(by_hour, function(i) stats::median(depth[i]), numeric(1)),
    temp_median = vapply(by_hour, function(i) if (all(is.na(temp[i]))) NA_real_ else stats::median(temp[i], na.rm = TRUE), numeric(1)),
    temp_min = vapply(by_hour, function(i) if (all(is.na(temp[i]))) NA_real_ else min(temp[i], na.rm = TRUE), numeric(1)),
    temp_max = vapply(by_hour, function(i) if (all(is.na(temp[i]))) NA_real_ else max(temp[i], na.rm = TRUE), numeric(1))
  )
  h <- h[order(h$hour), , drop = FALSE]
  rownames(h) <- NULL
  h$type <- NA_character_
  n <- nrow(h)
  events <- list()
  add_event <- function(type, i, j, temp_water = NA_real_) {
    rows <- i:j
    events[[length(events) + 1]] <<- data.frame(
      type = type,
      start_hour = h$hour[i],
      end_hour = h$hour[j] + 1,
      hours = h$hour[j] - h$hour[i] + 1,
      depth_median = stats::median(h$depth_median[rows]),
      depth_range = max(h$depth_max[rows]) - min(h$depth_min[rows]),
      temp_median = if (all(is.na(h$temp_median[rows]))) NA_real_ else stats::median(h$temp_median[rows], na.rm = TRUE),
      temp_water = temp_water,
      stringsAsFactors = FALSE
    )
    h$type[rows] <<- ifelse(is.na(h$type[rows]), type, paste(h$type[rows], type, sep = ", "))
  }

  # Periods within still_range: each run of consecutive hours is extended
  # while its depths stay within the range
  i <- 1
  while (i <= n) {
    lo <- h$depth_min[i]
    hi <- h$depth_max[i]
    j <- i
    while (j < n && h$hour[j + 1] == h$hour[j] + 1 && max(hi, h$depth_max[j + 1]) - min(lo, h$depth_min[j + 1]) <= still_range) {
      j <- j + 1
      lo <- min(lo, h$depth_min[j])
      hi <- max(hi, h$depth_max[j])
    }
    if (h$hour[j] - h$hour[i] + 1 >= still_hours) {
      surface <- stats::median(h$depth_median[i:j]) <= surface_depth
      add_event(if (surface) "at the surface" else "still at depth", i, j)
    }
    i <- j + 1
  }

  # Warm periods: warmer than any water recorded on earlier days, leaving out
  # hours already found to be warm
  if (has_temp && n > 0) {
    day <- floor(h$hour / 24)
    warm <- rep(FALSE, n)
    water <- rep(NA_real_, n)
    warmest <- NA_real_
    for (d in unique(day)) {
      rows <- which(day == d)
      if (!is.na(warmest)) {
        water[rows] <- warmest
        warm[rows] <- !is.na(h$temp_min[rows]) & h$temp_min[rows] > warmest + warm_margin
      }
      ok <- rows[!warm[rows] & !is.na(h$temp_max[rows])]
      if (length(ok) > 0) warmest <- max(warmest, h$temp_max[ok], na.rm = TRUE)
    }
    # Runs of consecutive warm hours: a gap starts a new run
    starts <- which(warm & !c(FALSE, warm[-n] & diff(h$hour) == 1))
    for (s in starts) {
      e <- s
      while (e < n && warm[e + 1] && h$hour[e + 1] == h$hour[e] + 1) e <- e + 1
      if (h$hour[e] - h$hour[s] + 1 >= warm_hours) add_event("warm", s, e, temp_water = water[s])
    }
  }

  as_time <- function(x) as.POSIXct(x * 3600, origin = "1970-01-01", tz = tz)
  last_hour <- if (n > 0) h$hour[n] else NA_real_
  events <- if (length(events) == 0) {
    data.frame(
      tag_ID = character(), type = character(), start = as_time(numeric()), end = as_time(numeric()), hours = numeric(),
      depth_median = numeric(), depth_range = numeric(), temp_median = numeric(), temp_water = numeric(), to_end = logical(),
      stringsAsFactors = FALSE
    )
  } else {
    e <- do.call(rbind, events)
    e <- e[order(e$start_hour), , drop = FALSE]
    data.frame(
      tag_ID = tag_ID, type = e$type, start = as_time(e$start_hour), end = as_time(e$end_hour), hours = e$hours,
      depth_median = e$depth_median, depth_range = e$depth_range, temp_median = e$temp_median, temp_water = e$temp_water,
      to_end = e$end_hour >= last_hour, stringsAsFactors = FALSE
    )
  }
  rownames(events) <- NULL
  if (!has_temp) events$temp_median <- events$temp_water <- NULL

  # The earliest start after which the record may not be the animal's
  suspect <- events$to_end | events$type == "warm"
  suggested_release <- if (any(suspect)) min(events$start[suspect]) else as_time(NA_real_)

  hourly <- data.frame(
    time = as_time(h$hour), records = h$records, depth_min = h$depth_min, depth_max = h$depth_max,
    depth_median = h$depth_median, temp_median = h$temp_median, type = h$type, stringsAsFactors = FALSE
  )
  if (!has_temp) hourly$temp_median <- NULL
  result <- structure(list(
    events = events,
    hourly = hourly,
    suggested_release = suggested_release,
    settings = list(
      tag_ID = tag_ID, still_range = still_range, still_hours = still_hours, surface_depth = surface_depth,
      warm_margin = warm_margin, warm_hours = warm_hours, temperature = has_temp, hours = n, time_zone = tz
    )
  ), class = "FishDiveR_fate")

  if (verbose) message(paste(fate_summary(result), collapse = "\n"))
  if (isTRUE(output)) {
    folder <- file.path(output_folder, tag_ID)
    dir.create(folder, recursive = TRUE, showWarnings = FALSE)
    saveRDS(result, file.path(folder, "tag_fate.rds"))
    written <- events
    written$start <- format(written$start, "%Y-%m-%d %H:%M:%S")
    written$end <- format(written$end, "%Y-%m-%d %H:%M:%S")
    utils::write.csv(written, file.path(folder, "tag_fate.csv"), row.names = FALSE)
  }
  result
}

#' Sentences describing a tag fate check
#' @noRd
fate_summary <- function(fate) {
  e <- fate$events
  s <- fate$settings
  tz <- s$time_zone
  when <- function(x) paste(format(x, "%Y-%m-%d %H:%M"), tz)
  span <- function(hours) if (hours >= 48) paste(signif(hours / 24, 2), "days") else paste(hours, "h")
  if (nrow(e) == 0) {
    return(paste0(
      "Tag ", s$tag_ID, ": no periods at the surface or still at depth for ", s$still_hours, " h or more",
      if (isTRUE(s$temperature)) paste0(", or warm for ", s$warm_hours, " h or more") else " (no temperature, so warm periods weren't checked)",
      "."
    ))
  }
  lines <- vapply(seq_len(nrow(e)), function(i) {
    paste0(
      "- ", e$type[i], " from ", when(e$start[i]), " for ", span(e$hours[i]),
      if (e$type[i] == "warm") {
        paste0(", at ", round(e$temp_median[i], 1), " ", intToUtf8(176), "C against water up to ", round(e$temp_water[i], 1), " ", intToUtf8(176), "C before")
      } else {
        paste0(", at ", round(e$depth_median[i], 1), " m (within ", round(e$depth_range[i], 1), " m)")
      },
      if (e$to_end[i]) ", to the end of the record" else ""
    )
  }, character(1))
  still_before <- any(e$type != "warm" & !e$to_end)
  c(
    paste0("Tag ", s$tag_ID, ": ", nrow(e), " period", if (nrow(e) > 1) "s", " to check:"),
    lines,
    if (still_before) "Still periods the record goes on after are most likely the animal's own behaviour, such as resting at the surface or on the bottom.",
    if (!is.na(fate$suggested_release)) {
      paste0(
        "The record after ", when(fate$suggested_release), " may not be the animal's. If the check agrees, set the release time to ",
        format(lubridate::with_tz(fate$suggested_release, "UTC"), "%Y-%m-%d %H:%M:%S"), " UTC (in step 1 of the app, or in import_tag_data()) and import it again."
      )
    }
  )
}

#' @export
print.FishDiveR_fate <- function(x, ...) {
  cat(fate_summary(x), sep = "\n")
  invisible(x)
}

#' Plot a tag's depth record with the periods found by check_tag_fate()
#'
#' Each hour's range of depths, coloured by its median temperature if the
#' tag has temperature, with the periods found by [check_tag_fate()] shaded.
#'
#' @param fate The result of [check_tag_fate()].
#'
#' @returns A ggplot object.
#'
#' @export
#'
#' @examples
#' filepath <- system.file("extdata", package = "FishDiveR")
#' archive_days <- readRDS(file.path(filepath, "data/archive_days.rds"))
#' plot_tag_fate(check_tag_fate(archive_days, tag_ID = "data"))
#'
plot_tag_fate <- function(fate) {
  if (!inherits(fate, "FishDiveR_fate")) stop("fate must be the result of check_tag_fate().")
  hourly <- fate$hourly
  if (nrow(hourly) == 0) stop("No records to plot.")
  hourly$end <- hourly$time + 3600
  colours <- c("at the surface" = "#56B4E9", "still at depth" = "#999999", "warm" = "#E69F00")
  p <- ggplot2::ggplot(hourly)
  if (nrow(fate$events) > 0) {
    events <- fate$events
    events$type <- factor(events$type, levels = names(colours))
    p <- p + ggplot2::geom_rect(
      data = events,
      ggplot2::aes(xmin = start, xmax = end, ymin = -Inf, ymax = Inf, fill = type),
      alpha = 0.35, inherit.aes = FALSE
    ) +
      ggplot2::scale_fill_manual(values = colours, drop = TRUE, name = "To check")
  }
  p <- if ("temp_median" %in% names(hourly)) {
    p + ggplot2::geom_linerange(ggplot2::aes(x = time, ymin = depth_min, ymax = depth_max, colour = temp_median), na.rm = TRUE) +
      temperature_scale() +
      ggplot2::labs(colour = temperature_label)
  } else {
    p + ggplot2::geom_linerange(ggplot2::aes(x = time, ymin = depth_min, ymax = depth_max), colour = "grey20", na.rm = TRUE)
  }
  p +
    ggplot2::scale_y_reverse() +
    ggplot2::labs(x = NULL, y = "Depth (m)", title = paste("Tag", fate$settings$tag_ID, "by hour")) +
    ggplot2::theme_bw()
}

#' The methods text on the tag fate checks of the tags (a named list of
#' check_tag_fate() results, NULL for tags without), or "" for none
#' @noRd
fate_methods <- function(fates) {
  fates <- fates[!vapply(fates, is.null, logical(1))]
  if (length(fates) == 0) return("")
  values <- function(name) and_list(unique(vapply(fates, function(f) format(f$settings[[name]]), character(1))))
  n <- length(fates)
  any_temp <- any(vapply(fates, function(f) isTRUE(f$settings$temperature), logical(1)))
  events <- do.call(rbind, lapply(fates, function(f) f$events[, c("tag_ID", "type")]))
  count <- function(type) sum(events$type == type)
  paste0(
    "Before analysis, ", if (n == 1) "the record was" else paste("the", n, "records were"), " checked for signs of the tag's fate ",
    "(Musyl et al. 2011): periods of at least ", values("still_hours"), " h with depths within ", values("still_range"), " m, ",
    "at the surface (median no deeper than ", values("surface_depth"), " m; a shed tag floating) or deeper (a dead animal or shed tag on the bottom)",
    if (any_temp) {
      paste0(
        ", and periods of at least ", values("warm_hours"), " h more than ", values("warm_margin"), " ", intToUtf8(176),
        "C warmer than any water recorded on earlier days (a tag eaten by a warm-bodied predator; Kerstetter et al. 2004)"
      )
    } else {
      ""
    },
    ". ",
    if (nrow(events) == 0) {
      "No such periods were found."
    } else {
      paste0(
        "Periods found: ", and_list(c(
          if (count("at the surface") > 0) paste(count("at the surface"), "at the surface"),
          if (count("still at depth") > 0) paste(count("still at depth"), "still at depth"),
          if (count("warm") > 0) paste(count("warm"), "warm")
        )), " (", and_list(unique(events$tag_ID)), ")."
      )
    }
  )
}

#' The tag fate checks saved for tags, as a named list (NULL for tags
#' without)
#' @noRd
read_fates <- function(data_folder, tags) {
  lapply(stats::setNames(tags, tags), function(tag) {
    file <- file.path(data_folder, tag, "tag_fate.rds")
    if (file.exists(file)) readRDS(file)
  })
}
