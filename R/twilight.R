#' Depth and movement at dawn and dusk, and diel vertical migration
#'
#' `twilight_stats` describes each day's dawn and dusk: the mean depth and
#' vertical speed at night, at dawn, in the day and at dusk, how far the
#' animal's depth changes across each dawn and dusk, and when that change
#' happens, relative to sunrise and sunset. It also gives each day's type of
#' diel vertical migration: normal (deeper by day), reverse (deeper by night)
#' or none.
#'
#' @details
#' Dawn runs from the start of twilight to sunrise, and dusk from sunset to the
#' end of twilight. With a GPS file, they come from the sun's position at each
#' day's position: \code{twilight} sets how far below the horizon the sun is
#' when twilight starts and ends ("civil", 6 degrees, "nautical", 12, or
#' "astronomical", 18). With fixed sunrise and sunset times instead, dawn is
#' the \code{twilight_minutes} before sunrise and dusk the
#' \code{twilight_minutes} after sunset. Each record is in the night, dawn,
#' day or dusk of its local date, in the tag's time zone. Where the sun
#' doesn't rise, set or reach the twilight's height, as near the poles, the
#' date has no dawn and dusk.
#'
#' For each day, the mean depth and the mean absolute vertical speed (between
#' consecutive records) of each period are calculated from the real records:
#' filled records and long gaps (see [regularise_archive()]) are left out. A
#' period with fewer than \code{min_records} records is NA.
#'
#' The change across each dawn is the mean depth in the \code{span_hours}
#' after sunrise minus that in the \code{span_hours} before dawn starts, so a
#' positive change is a descent. The change across each dusk is the mean depth
#' in the \code{span_hours} after dusk ends minus that in the
#' \code{span_hours} before sunset. Where the change is at least
#' \code{min_change} metres either way, its timing is when the depth (after a
#' running median of 3 records) first passes halfway between the two means,
#' in minutes from sunrise (for dawn) or sunset (for dusk): negative before
#' it, positive after. The timing is NA if the depth was already past halfway
#' at the start of the time looked at, or crossed it in a gap.
#'
#' **Diel vertical migration.** Each day's real records in the day (sunrise
#' to sunset) and at night (from the end of dusk to the start of dawn), leaving
#' out dawn and dusk, are averaged in bins of \code{dvm_bin_minutes} (each
#' with at least \code{min_records} records). Consecutive records are far from
#' independent, so the bins, not the records, are compared: by a Wilcoxon
#' rank-sum test of the day's bins against the night's. 'dvm_difference' is
#' the median depth of the day's bins minus that of the night's, so it is
#' positive when the animal is deeper by day. The day's type is "normal"
#' where the day is deeper by at least \code{dvm_min_difference} metres and
#' p is below \code{dvm_alpha}, "reverse" where the night is deeper by as
#' much, and "none" otherwise; it is NA with fewer than \code{dvm_min_bins}
#' bins in the day or the night. A day in which the animal moves between
#' depths within the day and the night alike can have a large difference by
#' chance, and one migrating only part of the way can be "none", so the
#' difference is worth looking at as well as the type. Hourly bins are still
#' not fully independent, so p is a guide rather than an exact test.
#'
#' A dawn or dusk belongs to the day whose records include its sunrise or
#' sunset, so this works with days from noon to noon or in solar time, but not
#' with windows (see [import_tag_data()]'s \code{window}). Twilight lasts
#' about 20 to 70 minutes at civil twilight, depending on the latitude and the
#' season, so records every 5 minutes give only a few records in each, and the
#' timing can be no more precise than the sampling interval.
#'
#' Dawn and dusk are described, not clustered: [results_table()] and
#' [results_report()] add each day's values to the clusters found from the
#' wavelet and depth statistics.
#'
#' @inheritParams find_dives
#' @param GPS The path of a GPS csv file with a position for each day, as for
#'   [create_depth_stats()], or a data frame of 'date', 'lat' and 'lon'. Days
#'   missing from it are filled along a straight line between the positions
#'   either side (see [read_gps()]).
#' @param sunrise_time,sunset_time Instead of a GPS file, fixed times of
#'   sunrise and sunset in the tag's time zone, e.g. "06:00:00" and "18:00:00".
#' @param twilight With a GPS file, when dawn starts and dusk ends: "civil"
#'   (the default), "nautical" or "astronomical" twilight, when the sun is 6,
#'   12 or 18 degrees below the horizon.
#' @param twilight_minutes With fixed times, the length of dawn and dusk in
#'   minutes (default 30).
#' @param span_hours Hours before and after each dawn and dusk to compare the
#'   mean depth over (default 1).
#' @param min_change The smallest change in depth across a dawn or dusk, in
#'   metres, to time (default 10).
#' @param min_records The fewest records a period, span or bin needs (default
#'   3).
#' @param dvm_bin_minutes The length of the bins of records compared between
#'   the day and the night, in minutes (default 60).
#' @param dvm_min_difference The smallest difference in depth between the day
#'   and the night for a day to be a normal or reverse migration, in metres
#'   (default 10).
#' @param dvm_alpha The p-value below which the day and the night differ
#'   (default 0.05).
#' @param dvm_min_bins The fewest bins in the day and in the night for a day
#'   to have a type (default 3).
#' @param output Logical. If TRUE, the daily values are saved as
#'   'twilight_stats.csv', the depth around each dawn and dusk as
#'   'twilight_around.csv' and the settings as 'twilight_settings.rds', in the
#'   tag's '3_Stats' folder in \code{output_folder}. Defaults to FALSE.
#'
#' @returns A list of:
#'   * daily: one row per day analysed: tag_ID, date_only, the mean depth (m)
#'     of each period (twilight_night_depth, twilight_dawn_depth,
#'     twilight_day_depth and twilight_dusk_depth), their mean absolute
#'     vertical speed (m/s; twilight_night_vv and so on), the length of dawn
#'     and dusk (minutes; twilight_dawn_length and twilight_dusk_length), the
#'     change in depth across each (m, positive deeper; twilight_dawn_change
#'     and twilight_dusk_change) and its timing (minutes from sunrise or
#'     sunset; twilight_dawn_time and twilight_dusk_time), and the diel
#'     vertical migration: the difference in depth between the day and the
#'     night (m, positive deeper by day; dvm_difference), its p-value (dvm_p)
#'     and the type (dvm_type: "normal", "reverse" or "none").
#'   * around: the mean depth in 10-minute bins (or bins of the sampling
#'     interval, if longer) around each dawn and dusk, for
#'     [plot_twilight()]: tag_ID, date_only, event ("dawn" or "dusk"),
#'     minutes (the middle of the bin, from sunrise or sunset), depth and
#'     records.
#'   * settings: the settings used, with interval_s.
#'
#' @export
#'
#' @examples
#' filepath <- system.file("extdata", package = "FishDiveR")
#' archive_days <- readRDS(file.path(filepath, "data/archive_days.rds"))
#' gps <- file.path(filepath, "data/GPS.csv")
#' twilight <- twilight_stats(archive_days, tag_ID = "data", GPS = gps)
#' head(twilight$daily)
#'
twilight_stats <- function(archive,
                           tag_ID,
                           GPS = NULL,
                           sunrise_time = NULL,
                           sunset_time = NULL,
                           twilight = "civil",
                           twilight_minutes = 30,
                           span_hours = 1,
                           min_change = 10,
                           min_records = 3,
                           dvm_bin_minutes = 60,
                           dvm_min_difference = 10,
                           dvm_alpha = 0.05,
                           dvm_min_bins = 3,
                           output = FALSE,
                           output_folder = NULL,
                           verbose = FALSE) {
  if (!is.data.frame(archive) || !all(c("date", "depth", "date_only") %in% names(archive))) {
    stop("archive must be an archive from import_tag_data(), with 'date', 'depth' and 'date_only' columns.")
  }
  if (!inherits(archive$date, "POSIXct")) stop("The archive's 'date' column must be date-times (POSIXct).")
  if ("window" %in% names(archive)) {
    stop(
      "Dawn and dusk are compared within each day, so they can't be used with windows ",
      "(see import_tag_data()'s window). Import the tag with days instead."
    )
  }
  if (!is.character(tag_ID) || length(tag_ID) != 1) stop("tag_ID must be a character string.")
  positive <- function(x) is.numeric(x) && length(x) == 1 && !is.na(x) && x > 0
  if (!positive(span_hours)) stop("span_hours must be a number of hours above 0.")
  if (!is.numeric(min_change) || length(min_change) != 1 || is.na(min_change) || min_change < 0) {
    stop("min_change must be a depth in metres of 0 or more.")
  }
  if (!positive(min_records) || min_records != floor(min_records)) stop("min_records must be a whole number of 1 or more.")
  if (!positive(dvm_bin_minutes)) stop("dvm_bin_minutes must be a number of minutes above 0.")
  if (!is.numeric(dvm_min_difference) || length(dvm_min_difference) != 1 || is.na(dvm_min_difference) || dvm_min_difference < 0) {
    stop("dvm_min_difference must be a depth in metres of 0 or more.")
  }
  if (!is.numeric(dvm_alpha) || length(dvm_alpha) != 1 || is.na(dvm_alpha) || dvm_alpha <= 0 || dvm_alpha >= 1) {
    stop("dvm_alpha must be a p-value between 0 and 1, e.g. 0.05.")
  }
  if (!positive(dvm_min_bins) || dvm_min_bins < 2 || dvm_min_bins != floor(dvm_min_bins)) stop("dvm_min_bins must be a whole number of 2 or more.")
  if (isTRUE(output) && is.null(output_folder)) stop("When output = TRUE, output_folder must be provided.")
  use_gps <- !is.null(GPS) && !isFALSE(GPS)
  if (use_gps) {
    if (!is.null(sunrise_time) || !is.null(sunset_time)) stop("Give either a GPS file or fixed sunrise and sunset times, not both.")
    if (!(is.character(twilight) && length(twilight) == 1 && twilight %in% c("civil", "nautical", "astronomical"))) {
      stop("twilight must be 'civil', 'nautical' or 'astronomical'.")
    }
  } else {
    if (is.null(sunrise_time) || is.null(sunset_time)) stop("Give a GPS file, or both sunrise_time and sunset_time.")
    is_time <- function(x) is.character(x) && length(x) == 1 && grepl("^\\d{2}:\\d{2}:\\d{2}$", x)
    if (!is_time(sunrise_time) || !is_time(sunset_time)) stop("sunrise_time and sunset_time must be times such as \"06:00:00\".")
    if (clock_seconds(sunrise_time) >= clock_seconds(sunset_time)) stop("sunrise_time must be before sunset_time.")
    if (!positive(twilight_minutes)) stop("twilight_minutes must be a number of minutes above 0.")
  }

  tz <- attr(archive, "time_zone")
  if (is.null(tz) || !is.character(tz) || length(tz) != 1 || is.na(tz) || !nzchar(tz)) tz <- attr(archive$date, "tzone")
  if (is.null(tz) || !nzchar(tz[1])) tz <- "UTC"
  tz <- tz[1]
  interval <- attr(archive, "interval_s")
  coverage <- attr(archive, "day_coverage")
  archive <- as.data.frame(archive)
  if (is.unsorted(archive$date)) archive <- archive[order(archive$date), , drop = FALSE]
  if (is.null(interval) || !is.finite(interval)) {
    interval <- if (nrow(archive) > 1) stats::median(diff(as.numeric(archive$date))) else NA_real_
  }
  span <- span_hours * 3600

  # The days analysed
  days <- if (!is.null(coverage)) {
    as.Date(coverage$date[coverage$kept])
  } else {
    unique(as.Date(archive$date_only))
  }
  day_key <- format(days)

  # Dawn start, sunrise, sunset and dusk end on each local date (seconds)
  local <- as.Date(format(archive$date, "%Y-%m-%d", tz = tz))
  dates <- seq(min(local) - 1, max(local) + 1, by = "day")
  gps_file <- NULL
  if (use_gps) {
    gps <- if (is.data.frame(GPS)) {
      if (!all(c("date", "lat", "lon") %in% names(GPS))) stop("GPS must have 'date', 'lat' and 'lon' columns.")
      data.frame(date = as.Date(GPS$date), lat = GPS$lat, lon = GPS$lon)
    } else {
      gps_file <- GPS
      suppressWarnings(read_gps(GPS, fill = TRUE, max_gap_days = Inf))
    }
    gps <- gps[stats::complete.cases(gps[c("date", "lat", "lon")]), , drop = FALSE]
    if (nrow(gps) == 0) stop("The GPS file has no positions.")
    events <- c(
      dawn = c(civil = "dawn", nautical = "nauticalDawn", astronomical = "nightEnd")[[twilight]],
      sunrise = "sunrise", sunset = "sunset",
      dusk = c(civil = "dusk", nautical = "nauticalDusk", astronomical = "night")[[twilight]]
    )
    sun <- sunlight_times(gps$date, gps$lat, gps$lon, tz = tz, events = unname(events))
    at <- match(dates, sun$date)
    ev <- data.frame(
      date = dates,
      dawn = as.numeric(sun[[events[["dawn"]]]])[at],
      sunrise = as.numeric(sun$sunrise)[at],
      sunset = as.numeric(sun$sunset)[at],
      dusk = as.numeric(sun[[events[["dusk"]]]])[at]
    )
  } else {
    at_time <- function(time) as.numeric(as.POSIXct(paste(format(dates), time), format = "%Y-%m-%d %H:%M:%S", tz = tz))
    ev <- data.frame(date = dates, sunrise = at_time(sunrise_time), sunset = at_time(sunset_time))
    ev$dawn <- ev$sunrise - twilight_minutes * 60
    ev$dusk <- ev$sunset + twilight_minutes * 60
  }
  ev$valid <- stats::complete.cases(ev[c("dawn", "sunrise", "sunset", "dusk")]) &
    ev$dawn < ev$sunrise & ev$sunrise < ev$sunset & ev$sunset < ev$dusk
  ev$valid[is.na(ev$valid)] <- FALSE

  # Real records, with their period and vertical speed
  t <- as.numeric(archive$date)
  depth <- archive$depth
  real <- !is.na(depth)
  if ("filled" %in% names(archive)) real <- real & !archive$filled
  if ("long_gap" %in% names(archive)) real <- real & !archive$long_gap
  rec_key <- format(as.Date(archive$date_only))
  i <- which(real)
  vv <- rep(NA_real_, length(t))
  if (length(i) > 1) {
    dt <- diff(t[i])
    ok <- is.finite(interval) & dt > 0 & dt <= 1.5 * interval
    vv[i[-1][ok]] <- abs(diff(depth[i]))[ok] / dt[ok]
  }
  e <- match(local, ev$date)
  has_ev <- ev$valid[e]
  period <- ifelse(
    !has_ev, NA_character_,
    ifelse(t < ev$dawn[e], "night",
      ifelse(t < ev$sunrise[e], "dawn",
        ifelse(t < ev$sunset[e], "day",
          ifelse(t < ev$dusk[e], "dusk", "night")
        )
      )
    )
  )
  bin_dvm <- dvm_bin_minutes * 60
  d <- data.table::data.table(day = rec_key[real], period = period[real], depth = depth[real], vv = vv[real], bin = floor(t[real] / bin_dvm))
  d <- d[!is.na(d$period) & d$day %in% day_key]
  by_period <- d[, list(depth = mean(depth), vv = if (all(is.na(vv))) NA_real_ else mean(vv, na.rm = TRUE), n = .N), by = c("day", "period")]
  by_period[by_period$n < min_records, c("depth", "vv") := list(NA_real_, NA_real_)]

  daily <- data.frame(tag_ID = rep(tag_ID, length(days)), date_only = days, stringsAsFactors = FALSE)
  for (p in c("night", "dawn", "day", "dusk")) {
    rows <- by_period[by_period$period == p]
    at <- match(day_key, rows$day)
    daily[[paste0("twilight_", p, "_depth")]] <- rows$depth[at]
  }
  for (p in c("night", "dawn", "day", "dusk")) {
    rows <- by_period[by_period$period == p]
    at <- match(day_key, rows$day)
    daily[[paste0("twilight_", p, "_vv")]] <- rows$vv[at]
  }
  for (col in c("dawn_length", "dusk_length", "dawn_change", "dusk_change", "dawn_time", "dusk_time")) {
    daily[[paste0("twilight_", col)]] <- NA_real_
  }

  # Diel vertical migration: the day's bins of records against the night's
  bins <- d[d$period %in% c("day", "night"), list(depth = mean(depth), n = .N), by = c("day", "period", "bin")]
  bins <- bins[bins$n >= min_records]
  dvm <- dvm_by_day(bins, day_key, dvm_min_bins, dvm_min_difference, dvm_alpha)
  daily$dvm_difference <- dvm$difference
  daily$dvm_p <- dvm$p
  daily$dvm_type <- dvm$type

  # Each dawn and dusk: its day, change and timing, and the depth around it
  rt <- t[real]
  rd <- depth[real]
  rk <- rec_key[real]
  in_span <- function(from, to) {
    lo <- findInterval(from, rt, left.open = TRUE) + 1
    hi <- findInterval(to, rt, left.open = TRUE)
    if (hi < lo) integer() else lo:hi
  }
  bin_s <- max(600, if (is.finite(interval)) interval else 0)
  around <- list()
  valid <- ev[ev$valid, , drop = FALSE]
  for (j in seq_len(nrow(valid))) {
    for (event in c("dawn", "dusk")) {
      ref <- if (event == "dawn") valid$sunrise[j] else valid$sunset[j]
      if (length(rt) == 0 || ref < rt[1] || ref > rt[length(rt)]) next
      key <- rk[max(1, findInterval(ref, rt))]
      row <- match(key, day_key)
      if (is.na(row)) next
      if (event == "dawn") {
        start <- valid$dawn[j]
        end <- valid$sunrise[j]
        before <- in_span(start - span, start)
        after <- in_span(end, end + span)
      } else {
        start <- valid$sunset[j]
        end <- valid$dusk[j]
        before <- in_span(start - span, start)
        after <- in_span(end, end + span)
      }
      if (!is.na(daily[[paste0("twilight_", event, "_length")]][row])) next
      daily[[paste0("twilight_", event, "_length")]][row] <- (end - start) / 60
      all_i <- in_span(start - span, end + span)
      if (length(all_i) > 0) {
        bin <- floor((rt[all_i] - ref) / bin_s)
        b <- data.table::data.table(bin = bin, depth = rd[all_i])[, list(depth = mean(depth), records = .N), by = "bin"]
        around[[length(around) + 1]] <- data.frame(
          tag_ID = tag_ID, date_only = days[row], event = event,
          minutes = (b$bin + 0.5) * bin_s / 60, depth = b$depth, records = b$records,
          stringsAsFactors = FALSE
        )
      }
      if (length(before) < min_records || length(after) < min_records) next
      m_before <- mean(rd[before])
      m_after <- mean(rd[after])
      change <- m_after - m_before
      daily[[paste0("twilight_", event, "_change")]][row] <- change
      if (abs(change) < min_change || change == 0) next
      z <- rd[all_i]
      if (length(z) >= 3) z <- as.numeric(stats::runmed(z, 3, endrule = "keep"))
      f <- sign(change) * (z - (m_before + m_after) / 2)
      k <- which(f >= 0)[1]
      if (is.na(k) || k == 1) next
      tt <- rt[all_i]
      if (is.finite(interval) && tt[k] - tt[k - 1] > 1.5 * interval) next
      cross <- tt[k - 1] + (0 - f[k - 1]) / (f[k] - f[k - 1]) * (tt[k] - tt[k - 1])
      daily[[paste0("twilight_", event, "_time")]][row] <- (cross - ref) / 60
    }
  }
  around <- if (length(around) > 0) {
    do.call(rbind, around)
  } else {
    data.frame(tag_ID = character(), date_only = as.Date(character()), event = character(), minutes = numeric(), depth = numeric(), records = integer())
  }
  rownames(daily) <- NULL
  rownames(around) <- NULL

  settings <- list(
    source = if (use_gps) "GPS" else "fixed",
    GPS = gps_file,
    twilight = if (use_gps) twilight,
    sunrise_time = if (!use_gps) sunrise_time,
    sunset_time = if (!use_gps) sunset_time,
    twilight_minutes = if (!use_gps) twilight_minutes,
    span_hours = span_hours, min_change = min_change, min_records = min_records,
    dvm_bin_minutes = dvm_bin_minutes, dvm_min_difference = dvm_min_difference, dvm_alpha = dvm_alpha, dvm_min_bins = dvm_min_bins,
    interval_s = interval, time_zone = tz
  )
  counts <- list(
    days = nrow(daily),
    dawn_changes = sum(!is.na(daily$twilight_dawn_change)),
    dusk_changes = sum(!is.na(daily$twilight_dusk_change)),
    dawn_moves = sum(abs(daily$twilight_dawn_change) >= min_change, na.rm = TRUE),
    dusk_moves = sum(abs(daily$twilight_dusk_change) >= min_change, na.rm = TRUE),
    dawn_times = sum(!is.na(daily$twilight_dawn_time)),
    dusk_times = sum(!is.na(daily$twilight_dusk_time)),
    dvm_typed = sum(!is.na(daily$dvm_type)),
    dvm_normal = sum(daily$dvm_type %in% "normal"),
    dvm_reverse = sum(daily$dvm_type %in% "reverse"),
    dvm_none = sum(daily$dvm_type %in% "none")
  )
  if (verbose) {
    message(
      "Dawn and dusk on ", sum(!is.na(daily$twilight_dawn_length) | !is.na(daily$twilight_dusk_length)), " of ", nrow(daily), " days. ",
      "Depth changed by at least ", min_change, " m across ", counts$dawn_moves, " dawns and ", counts$dusk_moves, " dusks."
    )
    message(
      "Diel vertical migration on ", counts$dvm_typed, " days: ", counts$dvm_normal, " normal (deeper by day), ",
      counts$dvm_reverse, " reverse (deeper by night) and ", counts$dvm_none, " none."
    )
    if (counts$dawn_times > 0 || counts$dusk_times > 0) {
      med <- function(x) if (all(is.na(x))) "NA" else round(stats::median(x, na.rm = TRUE))
      message(
        "Median timing: ", med(daily$twilight_dawn_time), " min from sunrise at dawn, ",
        med(daily$twilight_dusk_time), " min from sunset at dusk."
      )
    }
  }

  if (isTRUE(output)) {
    folder <- file.path(output_folder, tag_ID, "3_Stats")
    dir.create(folder, recursive = TRUE, showWarnings = FALSE)
    utils::write.csv(daily, file.path(folder, "twilight_stats.csv"), row.names = FALSE)
    utils::write.csv(around, file.path(folder, "twilight_around.csv"), row.names = FALSE)
    saveRDS(c(settings, counts), file.path(folder, "twilight_settings.rds"))
    if (verbose) message("Output files: ", folder, "/twilight_stats.csv and twilight_around.csv")
  }

  list(daily = daily, around = around, settings = settings)
}

#' The diel vertical migration of each day from bins of records (day, period,
#' bin, depth): the median depth of the day's bins minus the night's, the
#' Wilcoxon rank-sum p-value and the type
#' @noRd
dvm_by_day <- function(bins, day_key, min_bins, min_difference, alpha) {
  n <- length(day_key)
  out <- list(difference = rep(NA_real_, n), p = rep(NA_real_, n), type = rep(NA_character_, n))
  if (nrow(bins) == 0) return(out)
  by_day <- split(bins, bins$day)
  for (i in seq_len(n)) {
    b <- by_day[[day_key[i]]]
    if (is.null(b)) next
    day <- b$depth[b$period == "day"]
    night <- b$depth[b$period == "night"]
    if (length(day) < min_bins || length(night) < min_bins) next
    difference <- stats::median(day) - stats::median(night)
    p <- suppressWarnings(stats::wilcox.test(day, night, exact = FALSE)$p.value)
    if (!is.finite(p)) p <- 1
    out$difference[i] <- difference
    out$p[i] <- p
    out$type[i] <- if (p < alpha && difference >= min_difference) {
      "normal"
    } else if (p < alpha && difference <= -min_difference) {
      "reverse"
    } else {
      "none"
    }
  }
  out
}

#' Plot the depth around dawn and dusk
#'
#' `plot_twilight` plots the median depth around sunrise and sunset, from
#' [twilight_stats()], with dawn and dusk shaded, and optionally a line for
#' each cluster.
#'
#' @param twilight The result of [twilight_stats()], or a list of them for
#'   several tags.
#' @param results Optional. The results table from [results_table()], to plot
#'   the days of each cluster separately.
#' @param palette The cluster colours, as in [plot_cluster_TDR()].
#'
#' @returns A ggplot object: the median, over days, of the mean depth in each
#'   bin around sunrise (dawn) and sunset (dusk). The shading shows the median
#'   length of dawn and dusk.
#'
#' @export
#'
#' @examples
#' filepath <- system.file("extdata", package = "FishDiveR")
#' archive_days <- readRDS(file.path(filepath, "data/archive_days.rds"))
#' gps <- file.path(filepath, "data/GPS.csv")
#' twilight <- twilight_stats(archive_days, tag_ID = "data", GPS = gps)
#' plot_twilight(twilight)
#'
plot_twilight <- function(twilight, results = NULL, palette = "default") {
  is_one <- function(x) is.list(x) && all(c("daily", "around", "settings") %in% names(x))
  if (is_one(twilight)) twilight <- list(twilight)
  if (!is.list(twilight) || length(twilight) == 0 || !all(vapply(twilight, is_one, logical(1)))) {
    stop("twilight must be the result of twilight_stats(), or a list of them.")
  }
  around <- do.call(rbind, lapply(twilight, `[[`, "around"))
  daily <- do.call(rbind, lapply(twilight, `[[`, "daily"))
  if (is.null(around) || nrow(around) == 0) stop("No records around dawn or dusk to plot.")
  around$group <- "All days"
  k <- NULL
  if (!is.null(results)) {
    if (!is.data.frame(results) || !all(c("tag_ID", "date_only", "cluster") %in% names(results))) {
      stop("results must be a results table from results_table().")
    }
    k <- max(results$cluster, na.rm = TRUE)
    at <- match(paste(around$tag_ID, as.Date(around$date_only)), paste(results$tag_ID, as.Date(results$date_only)))
    around$group <- results$cluster[at]
    around <- around[!is.na(around$group), , drop = FALSE]
    if (nrow(around) == 0) stop("None of the days around dawn or dusk are in the results table.")
  }
  med <- stats::aggregate(depth ~ event + minutes + group, data = around, FUN = stats::median)
  labels <- c(dawn = "Dawn (minutes from sunrise)", dusk = "Dusk (minutes from sunset)")
  med$event <- factor(labels[med$event], levels = labels)
  shade_len <- function(x) if (all(is.na(x))) NA_real_ else stats::median(x, na.rm = TRUE)
  shade <- data.frame(
    event = factor(labels, levels = labels),
    xmin = c(-shade_len(daily$twilight_dawn_length), 0),
    xmax = c(0, shade_len(daily$twilight_dusk_length))
  )
  shade <- shade[stats::complete.cases(shade), , drop = FALSE]
  tags <- unique(daily$tag_ID)

  p <- ggplot2::ggplot(med, ggplot2::aes(x = minutes, y = depth)) +
    ggplot2::geom_rect(
      data = shade, ggplot2::aes(xmin = xmin, xmax = xmax, ymin = -Inf, ymax = Inf),
      fill = "grey80", alpha = 0.6, inherit.aes = FALSE
    ) +
    ggplot2::geom_vline(xintercept = 0, linetype = "22", colour = "grey40") +
    ggplot2::facet_wrap(~event, scales = "free_x") +
    ggplot2::scale_y_reverse() +
    ggplot2::labs(
      x = NULL, y = "Median depth (m)",
      title = paste0("Depth around dawn and dusk", if (length(tags) == 1) paste0(", tag ", tags) else "")
    ) +
    ggplot2::theme_bw()
  if (is.null(k)) {
    p + ggplot2::geom_line() + ggplot2::geom_point(size = 1)
  } else {
    med$group <- factor(med$group, levels = seq_len(k))
    p + ggplot2::geom_line(data = med, ggplot2::aes(colour = group)) +
      ggplot2::geom_point(data = med, ggplot2::aes(colour = group), size = 1) +
      ggplot2::scale_colour_manual(values = cluster_palette(k, palette), drop = FALSE, name = "Cluster")
  }
}

#' Plot the diel vertical migration
#'
#' `plot_dvm` plots each day's diel vertical migration from
#' [twilight_stats()]: the difference in depth between the day and the night,
#' coloured by its type, or, with a results table, the percentage of the days
#' in each cluster of each type.
#'
#' @param twilight The result of [twilight_stats()], or a list of them for
#'   several tags.
#' @param results Optional. The results table from [results_table()], to plot
#'   the types of the days in each cluster.
#'
#' @returns A ggplot object.
#'
#' @export
#'
#' @examples
#' filepath <- system.file("extdata", package = "FishDiveR")
#' archive_days <- readRDS(file.path(filepath, "data/archive_days.rds"))
#' gps <- file.path(filepath, "data/GPS.csv")
#' twilight <- twilight_stats(archive_days, tag_ID = "data", GPS = gps)
#' plot_dvm(twilight)
#'
plot_dvm <- function(twilight, results = NULL) {
  is_one <- function(x) is.list(x) && all(c("daily", "around", "settings") %in% names(x))
  if (is_one(twilight)) twilight <- list(twilight)
  if (!is.list(twilight) || length(twilight) == 0 || !all(vapply(twilight, is_one, logical(1)))) {
    stop("twilight must be the result of twilight_stats(), or a list of them.")
  }
  daily <- do.call(rbind, lapply(twilight, function(x) x$daily[intersect(c("tag_ID", "date_only", "dvm_difference", "dvm_type"), names(x$daily))]))
  if (!"dvm_type" %in% names(daily)) stop("twilight has no diel vertical migration: run twilight_stats() again with this version of FishDiveR.")
  daily$date_only <- as.Date(daily$date_only)
  daily$dvm_type <- as.character(daily$dvm_type)
  daily <- daily[!is.na(daily$dvm_type), , drop = FALSE]
  if (nrow(daily) == 0) stop("No days with a diel vertical migration type to plot.")
  types <- c(normal = "Normal (deeper by day)", reverse = "Reverse (deeper by night)", none = "None")
  colours <- stats::setNames(c("#2c7bb6", "#d7191c", "grey70"), types)
  daily$type <- factor(types[daily$dvm_type], levels = types)
  min_difference <- unique(unlist(lapply(twilight, function(x) x$settings$dvm_min_difference)))
  tags <- unique(daily$tag_ID)

  if (is.null(results)) {
    p <- ggplot2::ggplot(daily, ggplot2::aes(x = date_only, y = dvm_difference, fill = type)) +
      ggplot2::geom_hline(yintercept = 0, colour = "grey40") +
      ggplot2::geom_col(width = 0.8) +
      # A point for each day, so days without migration show too
      ggplot2::geom_point(ggplot2::aes(colour = type), size = 1.8, show.legend = FALSE) +
      ggplot2::scale_fill_manual(values = colours, drop = FALSE, name = "Migration") +
      ggplot2::scale_colour_manual(values = stats::setNames(c("#1f5a85", "#9e1114", "grey45"), types), drop = FALSE) +
      ggplot2::labs(
        x = NULL, y = "Day depth minus night depth (m)",
        title = paste0("Diel vertical migration", if (length(tags) == 1) paste0(", tag ", tags) else ""),
        subtitle = "Above 0: deeper by day; below 0: deeper by night"
      ) +
      ggplot2::theme_bw()
    if (length(min_difference) == 1 && min_difference > 0) {
      p <- p + ggplot2::geom_hline(yintercept = c(-1, 1) * min_difference, linetype = "22", colour = "grey50")
    }
    if (length(tags) > 1) p <- p + ggplot2::facet_wrap(~tag_ID, ncol = 1)
    return(p)
  }

  if (!is.data.frame(results) || !all(c("tag_ID", "date_only", "cluster") %in% names(results))) {
    stop("results must be a results table from results_table().")
  }
  at <- match(paste(daily$tag_ID, daily$date_only), paste(results$tag_ID, as.Date(results$date_only)))
  daily$cluster <- results$cluster[at]
  daily <- daily[!is.na(daily$cluster), , drop = FALSE]
  if (nrow(daily) == 0) stop("None of the days with a migration type are in the results table.")
  k <- max(results$cluster, na.rm = TRUE)
  counts <- as.data.frame(table(cluster = factor(daily$cluster, levels = seq_len(k)), type = daily$type))
  totals <- tapply(counts$Freq, counts$cluster, sum)
  counts$total <- as.numeric(totals[as.character(counts$cluster)])
  counts$pct <- ifelse(counts$total > 0, 100 * counts$Freq / counts$total, 0)
  counts$label <- ifelse(counts$Freq > 0 & counts$pct >= 8, paste0(round(counts$pct), "% (", counts$Freq, ")"), "")
  levels(counts$cluster) <- paste0("Cluster ", seq_len(k), "\n(", as.numeric(totals), ifelse(as.numeric(totals) == 1, " day)", " days)"))
  ggplot2::ggplot(counts, ggplot2::aes(x = cluster, y = pct, fill = type)) +
    ggplot2::geom_col(width = 0.7) +
    ggplot2::geom_text(ggplot2::aes(label = label), position = ggplot2::position_stack(vjust = 0.5), size = 3) +
    ggplot2::scale_fill_manual(values = colours, drop = FALSE, name = "Migration") +
    ggplot2::scale_y_continuous(breaks = seq(0, 100, 25), limits = c(0, 100.5), expand = c(0, 0)) +
    ggplot2::labs(x = NULL, y = "Days (%)", title = "Diel vertical migration by cluster") +
    ggplot2::theme_bw()
}

#' A tag's twilight_stats() result from its saved files, or NULL if it has
#' none
#' @noRd
read_twilight <- function(data_folder, tag) {
  folder <- file.path(data_folder, tag, "3_Stats")
  files <- file.path(folder, c("twilight_stats.csv", "twilight_around.csv", "twilight_settings.rds"))
  if (!all(file.exists(files))) return(NULL)
  read <- function(file) {
    x <- utils::read.csv(file, stringsAsFactors = FALSE)
    x$tag_ID <- as.character(x$tag_ID)
    x$date_only <- as.Date(x$date_only)
    x
  }
  list(daily = read(files[1]), around = read(files[2]), settings = readRDS(files[3]))
}

#' Daily twilight values of tags, from their twilight_stats.csv files, or
#' NULL if none has any
#' @noRd
read_twilight_stats <- function(data_folder, tags) {
  rows <- lapply(tags, function(tag) {
    file <- file.path(data_folder, tag, "3_Stats", "twilight_stats.csv")
    if (!file.exists(file)) return(NULL)
    x <- utils::read.csv(file, stringsAsFactors = FALSE)
    x$tag_ID <- as.character(x$tag_ID)
    x$date_only <- as.Date(x$date_only)
    x
  })
  rows <- rows[!vapply(rows, is.null, logical(1))]
  if (length(rows) == 0) return(NULL)
  do.call(rbind, rows)
}

#' The methods text on dawn and dusk, from the tags' twilight settings (a
#' named list by tag, NULL for tags without), or "" for none
#' @noRd
twilight_methods <- function(twilight) {
  twilight <- twilight[!vapply(twilight, is.null, logical(1))]
  if (length(twilight) == 0) return("")
  values <- function(settings, name) {
    v <- unique(unlist(lapply(settings, function(s) if (!is.null(s[[name]])) format(s[[name]]))))
    if (length(v) == 0) NA_character_ else and_list(v)
  }
  n <- length(twilight)
  gps <- twilight[vapply(twilight, function(s) identical(s$source, "GPS"), logical(1))]
  fixed <- twilight[vapply(twilight, function(s) identical(s$source, "fixed"), logical(1))]
  angles <- c(civil = 6, nautical = 12, astronomical = 18)
  sources <- c(
    if (length(gps) > 0) {
      types <- unique(unlist(lapply(gps, `[[`, "twilight")))
      paste0(
        if (length(fixed) > 0) paste0("for ", if (length(gps) == 1) "the tag" else "the tags", " with a GPS file, ") else "",
        "from ", and_list(types), " twilight (the sun between the horizon and ", and_list(angles[types]),
        " degrees below it) at each day's GPS position"
      )
    },
    if (length(fixed) > 0) {
      paste0(
        if (length(gps) > 0) "for the others, " else "",
        "as the ", values(fixed, "twilight_minutes"), " minutes before a fixed sunrise (", values(fixed, "sunrise_time"),
        ") and after a fixed sunset (", values(fixed, "sunset_time"), "), local time"
      )
    }
  )
  sum_of <- function(name) sum(unlist(lapply(twilight, `[[`, name)))
  min_change <- values(twilight, "min_change")
  span <- values(twilight, "span_hours")
  paste0(
    "Dawn (from the start of twilight to sunrise) and dusk (from sunset to the end of twilight) were defined ",
    paste(sources, collapse = "; "), ". For each day, the mean depth and the mean absolute vertical speed of the real records ",
    "at night, at dawn, in the day and at dusk were calculated (with at least ", values(twilight, "min_records"), " records). ",
    "The change in depth across each dawn was the mean depth in the ", span, " h after sunrise minus that in the ", span,
    " h before dawn, and across each dusk the mean depth in the ", span, " h after dusk minus that in the ", span,
    " h before sunset. Where it was at least ", min_change, " m, its timing was when the depth (after a running median of ",
    "3 records) first passed halfway between the two, in minutes from sunrise or sunset. Of ", sum_of("days"), " days, ",
    sum_of("dawn_moves"), " had a change of at least ", min_change, " m across dawn and ", sum_of("dusk_moves"),
    " across dusk.",
    dvm_methods(twilight),
    " Dawn and dusk were described, not clustered."
  )
}

#' The methods text on diel vertical migration, from the tags' twilight
#' settings, or "" for settings saved before it was added
#' @noRd
dvm_methods <- function(twilight) {
  twilight <- twilight[vapply(twilight, function(s) !is.null(s$dvm_min_difference), logical(1))]
  if (length(twilight) == 0) return("")
  values <- function(name) and_list(unique(vapply(twilight, function(s) format(s[[name]]), character(1))))
  sum_of <- function(name) sum(unlist(lapply(twilight, `[[`, name)))
  paste0(
    " Each day's diel vertical migration was classified from the mean depths of its real records in ", values("dvm_bin_minutes"),
    "-minute bins in the day (sunrise to sunset) and at night (the end of dusk to the start of dawn), leaving out dawn and dusk. ",
    "The bins of the day and the night, rather than the records, which are not independent, were compared by a Wilcoxon rank-sum test, ",
    "and a day was a normal migration where the median depth of its day bins was at least ", values("dvm_min_difference"),
    " m deeper than that of its night bins with p < ", values("dvm_alpha"), ", a reverse migration where the night was as much deeper, ",
    "and no migration otherwise (days with fewer than ", values("dvm_min_bins"), " bins in the day or the night were not classified). ",
    "Of ", sum_of("dvm_typed"), " days classified, ", sum_of("dvm_normal"), " were normal, ", sum_of("dvm_reverse"),
    " reverse and ", sum_of("dvm_none"), " without migration."
  )
}

#' Each cluster's dawn and dusk: from the twilight columns of the results
#' table, or NULL without any
#' @noRd
cluster_twilight_summary <- function(days, k) {
  if (!"twilight_day_depth" %in% names(days)) return(NULL)
  cluster <- factor(days$cluster, levels = seq_len(k))
  med <- function(x) {
    as.numeric(tapply(x, cluster, function(y) if (all(is.na(y))) NA_real_ else stats::median(y, na.rm = TRUE)))
  }
  count <- function(x) as.numeric(tapply(!is.na(x), cluster, sum))
  # The percentage of the days with a migration type that are of each type
  type_pct <- function(x, type) {
    if (is.null(x)) return(NA_real_)
    as.numeric(tapply(x, cluster, function(y) if (all(is.na(y))) NA_real_ else 100 * mean(y[!is.na(y)] == type)))
  }
  data.frame(
    cluster = seq_len(k),
    days = as.numeric(table(cluster)),
    with_twilight = count(days$twilight_dawn_length),
    night_depth = med(days$twilight_night_depth),
    dawn_depth = med(days$twilight_dawn_depth),
    day_depth = med(days$twilight_day_depth),
    dusk_depth = med(days$twilight_dusk_depth),
    dawn_change = med(days$twilight_dawn_change),
    dusk_change = med(days$twilight_dusk_change),
    dawn_timed = count(days$twilight_dawn_time),
    dawn_time = med(days$twilight_dawn_time),
    dusk_timed = count(days$twilight_dusk_time),
    dusk_time = med(days$twilight_dusk_time),
    dvm_typed = if ("dvm_type" %in% names(days)) count(days$dvm_type) else 0,
    dvm_normal = type_pct(days$dvm_type, "normal"),
    dvm_reverse = type_pct(days$dvm_type, "reverse"),
    dvm_none = type_pct(days$dvm_type, "none"),
    dvm_difference = if ("dvm_difference" %in% names(days)) med(days$dvm_difference) else NA_real_
  )
}
