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
# Each day is labelled with the date on which it starts.

#' Check and tidy a day definition
#' @noRd
day_definition <- function(day_start = 0, solar = NULL) {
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
  list(day_start = day_start, solar = solar)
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
  is.null(def) || (def$day_start == 0 && is.null(def$solar))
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
  paste(hour, "to", hour, clock)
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
  dates <- as.Date(dates)
  if (is.null(def$solar)) {
    t <- as.POSIXct(as.numeric(dates) * 86400 + def$day_start * 3600, origin = "1970-01-01", tz = "UTC")
    as.numeric(lubridate::force_tz(t, time_zone, roll_dst = "boundary"))
  } else {
    lon <- solar_longitudes(dates, def$solar)
    solar_noon(dates, lon) - 12 * 3600 + def$day_start * 3600
  }
}

#' Day boundaries covering a time range
#'
#' @returns A list of 'start', the POSIXct start of each day from the day
#'   containing 'from' to the start of the day after the one containing 'to';
#'   and 'date', the date label of each day (one fewer).
#' @noRd
day_bounds <- function(from, to, time_zone, def = NULL) {
  from <- as.numeric(from)
  to <- as.numeric(to)
  first <- as.Date(as.POSIXct(from, origin = "1970-01-01", tz = "UTC")) - 2
  last <- as.Date(as.POSIXct(to, origin = "1970-01-01", tz = "UTC")) + 2
  # (Stored as doubles, as dates usually are, e.g. from as.Date())
  dates <- structure(as.double(seq(first, last, by = "day")), class = "Date")
  starts <- day_start_times(dates, time_zone, def)
  # Solar days can't overlap or be out of order, even across the date line
  starts <- cummax(starts)
  i0 <- max(which(starts <= from))
  i1 <- min(which(starts > to))
  list(
    start = as.POSIXct(starts[i0:i1], origin = "1970-01-01", tz = time_zone),
    date = dates[i0:(i1 - 1)]
  )
}

#' Date label of the day of each time
#' @noRd
day_of <- function(time, time_zone, def = NULL) {
  if (length(time) == 0) return(as.Date(character()))
  b <- day_bounds(min(time, na.rm = TRUE), max(time, na.rm = TRUE), time_zone, def)
  b$date[findInterval(as.numeric(time), as.numeric(b$start))]
}
