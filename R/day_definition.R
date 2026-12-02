# How days are defined: when each day starts, in the tag's time zone or in
# local solar time. Used by import_tag_data(), regularise_archive(),
# create_wavelet_stats(), create_depth_stats() and the plots, so every step
# splits the record into the same days.
#
# A day definition is a list, kept as the "day_definition" attribute of an
# archive:
#   day_start  the hour each day starts: 0 (midnight, the default) or 12 (noon,
#              for noon-to-noon days)
#   solar      NULL for clock time in the tag's time zone; or the longitude for
#              local solar time: one number, or a data frame of 'date' and
#              'lon' (e.g. daily GPS positions). Days then start at solar
#              midnight (or solar noon), when the sun is lowest (or highest).
#   window     NULL to analyse whole days (the default); a number of hours
#              that divides a day evenly, to split each day into windows of
#              that length; or a diel_windows() definition, for windows from
#              sunrise to sunset ("day") and sunset to sunrise ("night").
# Each day is labelled with the date on which it starts. Windows are labelled
# with the date of the day they belong to and, in the 'window' column, the
# time they start (e.g. "12:00") or "day" or "night".

#' Check and tidy a day definition
#' @noRd
day_definition <- function(day_start = 0, solar = NULL, window = "day") {
  if (!is.numeric(day_start) || length(day_start) != 1 || is.na(day_start) ||
    day_start < 0 || day_start >= 24 || day_start != round(day_start)) {
    stop("day_start must be a whole hour from 0 to 23, e.g. 0 for midnight or 12 for noon.", call. = FALSE)
  }
  if (!is.null(solar)) {
    if (is.numeric(solar)) {
      if (length(solar) != 1 || is.na(solar) || solar < -180 || solar > 360) {
        stop("solar_longitude must be one longitude, from -180 to 180 (or 0 to 360).", call. = FALSE)
      }
      solar <- wrap_longitude(solar)
    } else if (is.data.frame(solar)) {
      if (!all(c("date", "lon") %in% names(solar)) || nrow(solar) == 0) {
        stop("solar_longitude must have 'date' and 'lon' columns.", call. = FALSE)
      }
      solar <- data.frame(date = as.Date(solar$date), lon = wrap_longitude(solar$lon))
      solar <- solar[!is.na(solar$date) & !is.na(solar$lon), , drop = FALSE]
      solar <- solar[order(solar$date), , drop = FALSE]
      if (nrow(solar) == 0) stop("solar_longitude has no dates with a longitude.", call. = FALSE)
    } else {
      stop("solar_longitude must be NULL, a longitude, or a data frame of 'date' and 'lon'.", call. = FALSE)
    }
  }
  window <- check_window(window)
  if (inherits(window, "FishDiveR_diel_windows") && (day_start != 0 || !is.null(solar))) {
    stop(
      "Diel windows follow the sun, so day_start and solar_longitude can't be used with them.",
      call. = FALSE
    )
  }
  list(day_start = day_start, solar = solar, window = window)
}

#' Check a window setting: NULL for whole days
#' @noRd
check_window <- function(window) {
  if (is.null(window) || identical(window, "day")) return(NULL)
  if (inherits(window, "FishDiveR_diel_windows")) return(window)
  if (is.numeric(window) && length(window) == 1 && !is.na(window)) {
    if (window == 24) return(NULL)
    if (window >= 1 && window < 24 && window == round(window) && 24 %% window == 0) return(window)
  }
  stop(
    "window must be \"day\", a number of hours that divides a day evenly (1, 2, 3, 4, 6, 8 or 12), ",
    "or diel_windows() for windows from sunrise to sunset and sunset to sunrise.",
    call. = FALSE
  )
}

#' Windows from sunrise to sunset and from sunset to sunrise
#'
#' `diel_windows` defines day and night windows, for [import_tag_data()]'s
#' `window`, so that the day and the night are analysed and clustered
#' separately. Each window runs from sunrise to sunset ("day") or sunset to the
#' next sunrise ("night"), so their lengths change with the seasons and the
#' animal's position. Each window is labelled with the date of its day: a
#' night with the date of the sunset it starts at.
#'
#' Sunrise and sunset come from a GPS file of daily positions, or are fixed
#' times every day. With a GPS file, near the poles where the sun doesn't rise
#' or set (or reach the chosen height below the horizon), a calendar date is
#' all day or all night, as in [create_depth_stats()].
#'
#' @param GPS The path of a GPS csv file with a position for each day, as for
#'   [create_depth_stats()], or a data frame of 'date', 'lat' and 'lon'.
#' @param sunrise_time,sunset_time Instead of a GPS file, fixed times of
#'   sunrise and sunset in the tag's time zone, e.g. "06:00:00" and "18:00:00".
#' @param sunrise_type,sunset_type With a GPS file, when night ends and starts:
#'   "sunrise" and "sunset" (the defaults), or at "civil", "nautical" or
#'   "astronomical" dawn and dusk (when the sun is 6, 12 or 18 degrees below
#'   the horizon).
#' @param fill_gps Logical. If TRUE, days missing from the GPS file are filled
#'   along a straight line between the positions either side (see
#'   [read_gps()]).
#'
#' @returns A diel window definition, to give to [import_tag_data()].
#'
#' @export
#'
#' @examples
#' diel_windows(sunrise_time = "06:00:00", sunset_time = "18:00:00")
#'
#' gps <- system.file("extdata", "data", "GPS.csv", package = "FishDiveR")
#' diel_windows(GPS = gps, sunset_type = "civil", sunrise_type = "civil")
diel_windows <- function(GPS = NULL,
                         sunrise_time = NULL,
                         sunset_time = NULL,
                         sunrise_type = "sunrise",
                         sunset_type = "sunset",
                         fill_gps = FALSE) {
  types <- c("sunrise", "sunset", "civil", "nautical", "astronomical")
  if (!is.null(GPS)) {
    if (!is.null(sunrise_time) || !is.null(sunset_time)) {
      stop("Give either a GPS file or fixed sunrise and sunset times, not both.", call. = FALSE)
    }
    if (!sunrise_type %in% types || !sunset_type %in% types) {
      stop("sunrise_type and sunset_type must be one of: ", paste(types, collapse = ", "), ".", call. = FALSE)
    }
    gps <- if (is.data.frame(GPS)) GPS else read_gps(GPS, fill = fill_gps)
    if (!all(c("date", "lat", "lon") %in% names(gps))) stop("GPS must have 'date', 'lat' and 'lon' columns.", call. = FALSE)
    gps <- data.frame(date = as.Date(gps$date), lat = gps$lat, lon = gps$lon)
    gps <- gps[stats::complete.cases(gps), , drop = FALSE]
    gps <- gps[order(gps$date), , drop = FALSE]
    if (nrow(gps) == 0) stop("The GPS file has no positions.", call. = FALSE)
    def <- list(
      source = "GPS", gps = gps, file = if (is.character(GPS)) GPS else NULL,
      sunrise_type = sunrise_type, sunset_type = sunset_type
    )
  } else {
    if (is.null(sunrise_time) || is.null(sunset_time)) {
      stop("Give a GPS file, or both sunrise_time and sunset_time.", call. = FALSE)
    }
    secs <- vapply(c(sunrise_time, sunset_time), clock_seconds, numeric(1))
    if (anyNA(secs)) stop("sunrise_time and sunset_time must be times such as \"06:00:00\".", call. = FALSE)
    if (secs[1] >= secs[2]) stop("sunrise_time must be before sunset_time.", call. = FALSE)
    def <- list(source = "fixed", sunrise_time = sunrise_time, sunset_time = sunset_time, secs = unname(secs))
  }
  structure(def, class = "FishDiveR_diel_windows")
}

#' @export
print.FishDiveR_diel_windows <- function(x, ...) {
  cat("Diel windows:", describe_window(x), "\n")
  invisible(x)
}

#' Seconds after midnight of a time such as "06:00" or "06:00:00", or NA
#' @noRd
clock_seconds <- function(time) {
  if (!is.character(time) || length(time) != 1 || !grepl("^[0-9]{1,2}:[0-9]{2}(:[0-9]{2})?$", time)) return(NA_real_)
  parts <- as.numeric(strsplit(time, ":", fixed = TRUE)[[1]])
  if (length(parts) == 2) parts <- c(parts, 0)
  if (parts[1] > 23 || parts[2] > 59 || parts[3] > 59) return(NA_real_)
  sum(parts * c(3600, 60, 1))
}

#' Short description of a window setting
#' @noRd
describe_window <- function(window) {
  if (is.null(window)) return("whole days")
  if (is.numeric(window)) return(paste0(window, "-hour windows"))
  if (window$source == "fixed") {
    return(paste0("day from ", window$sunrise_time, " to ", window$sunset_time, " and night from ", window$sunset_time, " to ", window$sunrise_time))
  }
  paste0(
    "day from ", sun_type_label(window$sunrise_type, "sunrise"), " to ", sun_type_label(window$sunset_type, "sunset"),
    " and night from ", sun_type_label(window$sunset_type, "sunset"), " to ", sun_type_label(window$sunrise_type, "sunrise"),
    ", at the GPS positions"
  )
}

#' The window setting of an archive, wavelet or day definition: NULL for whole
#' days
#' @noRd
get_window <- function(x) {
  def <- if (is.list(x) && "day_start" %in% names(x)) x else get_day_definition(x)
  def$window
}

#' A window setting to save with the import settings: "day", the hours, or
#' the diel window settings without the GPS positions
#' @noRd
window_setting <- function(window) {
  if (is.null(window)) return("day")
  if (is.numeric(window)) return(window)
  out <- unclass(window)
  out$gps <- NULL
  out$secs <- NULL
  c(list(type = "diel"), out)
}

#' Stop if a GPS file for diel windows doesn't cover the dates of a record
#' @noRd
check_window_gps <- function(window, times, time_zone) {
  if (!inherits(window, "FishDiveR_diel_windows") || window$source != "GPS") return(invisible())
  dates <- unique(as.Date(format(lubridate::with_tz(times, time_zone), "%Y-%m-%d")))
  # As in create_depth_stats(), the day either side of the GPS file takes the
  # nearest position, e.g. for the end of the last night
  missing <- sort(dates[dates < min(window$gps$date) - 1 | dates > max(window$gps$date) + 1])
  if (length(missing) > 0) {
    stop(
      "No GPS position for ", length(missing), " day(s) of the depth record, e.g. ", format(missing[1]),
      ". The GPS file runs from ", format(min(window$gps$date)), " to ", format(max(window$gps$date)), ".",
      call. = FALSE
    )
  }
  invisible()
}

#' Key of each window (or day): its date, and its window label if any
#' @noRd
window_key <- function(date, window = NULL) {
  date <- format(as.Date(date))
  if (is.null(window)) date else paste(date, window)
}

#' Day definition of an archive or wavelet, midnight to midnight clock time if
#' it has none
#' @noRd
get_day_definition <- function(x) {
  def <- attr(x, "day_definition")
  if (is.null(def)) list(day_start = 0, solar = NULL) else def
}

#' Whether a day definition is the default, midnight to midnight in clock time
#' @noRd
is_default_days <- function(def) {
  is.null(def) || (def$day_start == 0 && is.null(def$solar) && is.null(def$window))
}

#' Short description of a day definition, e.g. "noon to noon, local solar time"
#' @noRd
describe_days <- function(def) {
  if (is.null(def)) def <- list(day_start = 0, solar = NULL)
  hour <- if (def$day_start == 0) "midnight" else if (def$day_start == 12) "noon" else sprintf("%02d:00", def$day_start)
  clock <- if (is.null(def$solar)) {
    "in the tag's time zone"
  } else if (is.numeric(def$solar)) {
    paste0("in local solar time at longitude ", round(def$solar, 3))
  } else {
    "in local solar time from the daily GPS longitudes"
  }
  if (inherits(def$window, "FishDiveR_diel_windows")) return(describe_window(def$window))
  paste0(hour, " to ", hour, " ", clock, if (is.numeric(def$window)) paste0(", in ", describe_window(def$window)))
}

#' Longitudes from -180 to 180, from -180 to 360
#' @noRd
wrap_longitude <- function(lon) {
  ifelse(is.na(lon), NA_real_, ((lon + 180) %% 360) - 180)
}

#' Longitude on each date, for local solar time: interpolated between the dates
#' given (along the shorter way round), and the first or last beyond them.
#' Longitudes are not wrapped back to -180 to 180 after crossing the date line
#' (e.g. 170 then 190), so days stay about 24 hours long and keep counting on
#' from the first date, rather than repeating or skipping a date.
#' @noRd
solar_longitudes <- function(dates, solar) {
  if (is.numeric(solar)) return(rep(solar, length(dates)))
  lon <- solar$lon
  if (length(lon) == 1) return(rep(lon, length(dates)))
  # Unwrap across the date line before interpolating
  unwrapped <- lon[1] + cumsum(c(0, ((diff(lon) + 180) %% 360) - 180))
  stats::approx(as.numeric(solar$date), unwrapped, xout = as.numeric(dates), rule = 2, ties = mean)$y
}

#' Start time (seconds since 1970) of the day labelled with each date
#' @noRd
day_start_times <- function(dates, time_zone, def = NULL) {
  if (is.null(def)) def <- list(day_start = 0, solar = NULL)
  hour_times(dates, def$day_start, time_zone, def)
}

#' Time (seconds since 1970) of an hour of the day labelled with each date: in
#' the tag's time zone (as clock time, so days with a clock change are 23 or
#' 25 hours), or in local solar time. Hours past 24 are in the next day.
#' @noRd
hour_times <- function(dates, hours, time_zone, def) {
  dates <- as.Date(dates)
  if (is.null(def$solar)) {
    t <- as.POSIXct(as.numeric(dates) * 86400 + hours * 3600, origin = "1970-01-01", tz = "UTC")
    as.numeric(lubridate::force_tz(t, time_zone, roll_dst = "boundary"))
  } else {
    lon <- solar_longitudes(dates, def$solar)
    solar_noon(dates, lon) - 12 * 3600 + hours * 3600
  }
}

#' Start times (seconds since 1970) and labels of the windows of each date
#'
#' @returns A data frame of 'start', 'date' (the date of the day each window
#'   belongs to) and 'window' (its label), in time order.
#' @noRd
window_starts <- function(dates, time_zone, def) {
  window <- def$window
  if (is.numeric(window)) {
    offsets <- seq(0, 24 - window, by = window)
    hours <- def$day_start + offsets
    grid <- expand.grid(k = seq_along(offsets), d = seq_along(dates))
    out <- data.frame(
      start = hour_times(dates[grid$d], hours[grid$k], time_zone, def),
      date = dates[grid$d],
      window = sprintf("%02d:00", hours[grid$k] %% 24)
    )
    return(out)
  }
  out <- diel_events(dates, time_zone, window)
  out <- out[order(out$start, out$date), , drop = FALSE]
  # Two windows starting at the same time (e.g. where polar night ends at
  # midnight): the earlier one has no length and is left out
  empty <- c(out$start[-1] <= out$start[-nrow(out)], FALSE)
  out <- out[!empty, , drop = FALSE]
  rownames(out) <- NULL
  out
}

#' Starts of the diel windows of each local date: a day window at each
#' sunrise and a night window at each sunset
#'
#' Each window is labelled with the local date it starts on. The day and the
#' night can each cross midnight, e.g. where the tag's time zone is far from
#' its position. Near the poles, where the sun doesn't rise or set (or reach
#' the chosen height) on a date, the date is all day or all night, as in
#' create_depth_stats(): it has one window, from the start of the date.
#' @returns A data frame of 'start' (seconds since 1970), 'date' and 'window'.
#' @noRd
diel_events <- function(dates, time_zone, window) {
  window_frame <- function(start, date, label) data.frame(start = start, date = date, window = rep(label, length(start)))
  if (window$source == "fixed") {
    return(rbind(
      window_frame(hour_times(dates, window$secs[1] / 3600, time_zone, list()), dates, "day"),
      window_frame(hour_times(dates, window$secs[2] / 3600, time_zone, list()), dates, "night")
    ))
  }
  morning <- sun_morning_event(window$sunrise_type)
  evening <- sun_evening_event(window$sunset_type)
  # Each date's position, the nearest before the first or after the last
  gps <- window$gps
  lat <- stats::approx(as.numeric(gps$date), gps$lat, xout = as.numeric(dates), rule = 2, ties = mean)$y
  lon <- wrap_longitude(solar_longitudes(dates, data.frame(date = gps$date, lon = gps$lon)))
  sun <- sunlight_times(dates, lat, lon, tz = time_zone, events = unique(c(morning, evening)))
  rise <- as.numeric(sun[[morning]])
  set <- as.numeric(sun[[evening]])
  start_of_date <- hour_times(dates, 0, time_zone, list())

  # A date without the event: all day if the sun stays above its height (a
  # day window from the start of the date), all night if it stays below (a
  # night window), or neither, if it is only missing from this date because
  # it falls just before or after midnight
  side_rise <- rep(0L, length(dates))
  side_set <- rep(0L, length(dates))
  if (any(is.na(rise))) side_rise[is.na(rise)] <- sun_side(dates[is.na(rise)], lat[is.na(rise)], lon[is.na(rise)], morning)
  if (any(is.na(set))) side_set[is.na(set)] <- sun_side(dates[is.na(set)], lat[is.na(set)], lon[is.na(set)], evening)
  all_day <- is.na(rise) & side_rise > 0
  all_night <- is.na(set) & side_set < 0
  rbind(
    window_frame(rise[!is.na(rise)], dates[!is.na(rise)], "day"),
    window_frame(start_of_date[all_day], dates[all_day], "day"),
    window_frame(set[!is.na(set)], dates[!is.na(set)], "night"),
    window_frame(start_of_date[all_night], dates[all_night], "night")
  )
}

#' The sunlight_times() events for the end of night (morning) and its start
#' (evening), from sunrise_type and sunset_type
#' @noRd
sun_morning_event <- function(type) {
  c(sunrise = "sunrise", sunset = "sunrise", civil = "dawn", nautical = "nauticalDawn", astronomical = "nightEnd")[[type]]
}

#' @noRd
sun_evening_event <- function(type) {
  c(sunrise = "sunset", sunset = "sunset", civil = "dusk", nautical = "nauticalDusk", astronomical = "night")[[type]]
}

#' Day (or window) boundaries covering a time range
#'
#' @returns A list of 'start', the POSIXct start of each day from the day
#'   containing 'from' to the start of the day after the one containing 'to';
#'   'date', the date label of each day (one fewer); and, with windows (see
#'   day_definition()), 'window', the label of each window, with 'start' and
#'   'date' for the windows instead of the days.
#' @noRd
day_bounds <- function(from, to, time_zone, def = NULL) {
  from <- as.numeric(from)
  to <- as.numeric(to)
  first <- as.Date(as.POSIXct(from, origin = "1970-01-01", tz = "UTC")) - 2
  last <- as.Date(as.POSIXct(to, origin = "1970-01-01", tz = "UTC")) + 2
  # (Stored as doubles, as dates usually are, e.g. from as.Date())
  dates <- structure(as.double(seq(first, last, by = "day")), class = "Date")
  windowed <- !is.null(def$window)
  if (windowed) {
    w <- window_starts(dates, time_zone, def)
    starts <- w$start
    labels <- w$date
  } else {
    starts <- day_start_times(dates, time_zone, def)
    labels <- dates
  }
  # Solar days can't overlap or be out of order, even across the date line
  starts <- cummax(starts)
  i0 <- max(which(starts <= from))
  i1 <- min(which(starts > to))
  out <- list(
    start = as.POSIXct(starts[i0:i1], origin = "1970-01-01", tz = time_zone),
    date = labels[i0:(i1 - 1)]
  )
  if (windowed) out$window <- w$window[i0:(i1 - 1)]
  out
}

#' Date label of the day (or window) of each time
#' @noRd
day_of <- function(time, time_zone, def = NULL) {
  if (length(time) == 0) return(as.Date(character()))
  b <- day_bounds(min(time, na.rm = TRUE), max(time, na.rm = TRUE), time_zone, def)
  b$date[findInterval(as.numeric(time), as.numeric(b$start))]
}

#' Window label of each time, or NULL without windows
#' @noRd
window_of <- function(time, time_zone, def = NULL) {
  if (is.null(def$window)) return(NULL)
  if (length(time) == 0) return(character())
  b <- day_bounds(min(time, na.rm = TRUE), max(time, na.rm = TRUE), time_zone, def)
  b$window[findInterval(as.numeric(time), as.numeric(b$start))]
}
