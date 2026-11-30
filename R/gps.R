#' Read a tag's daily GPS positions
#'
#' `read_gps` reads and checks a csv file of one position per day, as used by
#' [create_depth_stats()] for sunrise and sunset times and by
#' [import_tag_data()] for local solar time.
#'
#' @details
#' The file needs a date column ('date') and latitude ('lat' or 'latitude') and
#' longitude ('lon' or 'longitude') columns, in any case. The format of the
#' dates is detected, e.g. 2000-01-31, 31/01/2000 or 01/31/2000.
#'
#' Longitudes from 0 to 360 are converted to -180 to 180. Rows with no
#' latitude or longitude are treated as missing days. There must be no more
#' than one position for each date.
#'
#' Days missing between the first and last date stop with an error, unless
#' \code{fill = TRUE}. Gaps of up to \code{max_gap_days} days are then filled
#' along the shortest path between the positions either side (a great circle),
#' at the same speed throughout, with a warning giving the average speed
#' needed. A further warning is given where that is above 2 m/s, which is fast
#' for most animals over several days and may show a wrong position. Longer
#' gaps stop with an error.
#'
#' @param GPS File path of the GPS csv file, or a data frame with the same
#'   columns.
#' @param fill Logical. If TRUE, fill gaps of up to \code{max_gap_days} days.
#'   Defaults to FALSE.
#' @param max_gap_days The longest gap, in days, to fill. Defaults to 7.
#' @param verbose Logical. If TRUE, progress messages are shown. Defaults to
#'   FALSE.
#'
#' @returns A data frame of 'date' (Date), 'lat', 'lon' and 'filled' (TRUE for
#'   positions filled in a gap), one row per day from the first date to the
#'   last. An attribute 'gaps' lists the gaps filled: their first and last
#'   missing date, number of days, distance (km) and average speed (m/s).
#'
#' @export
#'
#' @examples
#' filepath <- system.file("extdata", package = "FishDiveR")
#' gps <- read_gps(file.path(filepath, "data/GPS.csv"))
#' head(gps)
#'
#' # A gap of two days, filled along a straight line
#' gappy <- gps[-c(4, 5), ]
#' filled <- suppressWarnings(read_gps(gappy, fill = TRUE))
#' attr(filled, "gaps")
read_gps <- function(GPS, fill = FALSE, max_gap_days = 7, verbose = FALSE) {
  if (!is.logical(fill) || length(fill) != 1 || is.na(fill)) stop("fill must be TRUE or FALSE.")
  if (!is.numeric(max_gap_days) || length(max_gap_days) != 1 || is.na(max_gap_days) || max_gap_days < 1) {
    stop("max_gap_days must be a number of days, 1 or more.")
  }
  if (is.data.frame(GPS)) {
    gps <- data.table::as.data.table(GPS)
    what <- "GPS data"
  } else if (is.character(GPS) && length(GPS) == 1 && file.exists(GPS)) {
    gps <- data.table::fread(GPS)
    what <- "GPS file"
  } else {
    stop("GPS must be the path of a GPS csv file, or a data frame.")
  }

  # Find the date, latitude and longitude columns
  find_column <- function(possible_names) {
    match <- which(tolower(names(gps)) %in% possible_names)
    if (length(match) > 0) names(gps)[match[1]] else NULL
  }
  date_col <- find_column("date")
  lat_col <- find_column(c("lat", "latitude"))
  lon_col <- find_column(c("lon", "long", "longitude"))
  if (is.null(date_col) || is.null(lat_col) || is.null(lon_col)) {
    stop("The ", what, " needs 'date', 'lat' and 'lon' (or 'latitude' and 'longitude') columns.")
  }
  gps <- data.frame(date = gps[[date_col]], lat = gps[[lat_col]], lon = gps[[lon_col]])
  if (nrow(gps) == 0) stop("The ", what, " has no rows.")

  # Read the dates, detecting their format (see detect_date_format()), unless
  # they are already dates
  if (inherits(gps$date, c("Date", "IDate", "POSIXct"))) {
    gps$date <- as.Date(gps$date)
  } else {
    blank <- is.na(gps$date) | !nzchar(trimws(as.character(gps$date)))
    if (any(blank)) stop("The ", what, " has ", sum(blank), " row(s) with no date, e.g. row ", which(blank)[1], ".")
    detected <- detect_date_format(as.character(gps$date), type = "date", what = paste("date column of the", what))
    if (verbose) message("GPS dates read as ", detected$label, ", e.g. '", detected$example, "'")
    dates <- as.Date(parse_date_times(as.character(gps$date), detected$format))
    if (anyNA(dates)) {
      stop("Could not read every date in the ", what, ", e.g. '", gps$date[which(is.na(dates))[1]], "'.")
    }
    gps$date <- dates
  }
  if (anyNA(gps$date)) stop("The ", what, " has row(s) with no date, e.g. row ", which(is.na(gps$date))[1], ".")
  gps$lat <- suppressWarnings(as.numeric(gps$lat))
  gps$lon <- suppressWarnings(as.numeric(gps$lon))

  # One position per day
  dup <- unique(gps$date[duplicated(gps$date)])
  if (length(dup) > 0) {
    stop(
      "The ", what, " has more than one position for ", length(dup), " date(s), e.g. ",
      paste(utils::head(format(sort(dup)), 3), collapse = ", "),
      ". Give one position per day, e.g. the daily mean or the position nearest midday."
    )
  }

  # Rows without a position are missing days
  gps <- gps[order(gps$date), , drop = FALSE]
  no_position <- is.na(gps$lat) | is.na(gps$lon)
  gps <- gps[!no_position, , drop = FALSE]
  if (nrow(gps) == 0) stop("The ", what, " has no rows with a latitude and longitude.")

  bad_lat <- abs(gps$lat) > 90
  if (any(bad_lat)) stop("Latitudes must be from -90 to 90, e.g. ", gps$lat[bad_lat][1], " on ", format(gps$date[bad_lat][1]), ".")
  bad_lon <- gps$lon < -180 | gps$lon > 360
  if (any(bad_lon)) stop("Longitudes must be from -180 to 180, or 0 to 360, e.g. ", gps$lon[bad_lon][1], " on ", format(gps$date[bad_lon][1]), ".")
  if (any(gps$lon > 180)) {
    if (verbose) message("Longitudes from 0 to 360 converted to -180 to 180.")
    gps$lon <- wrap_longitude(gps$lon)
  }
  gps$filled <- FALSE

  # Days missing between the first and last positions
  steps <- as.numeric(diff(gps$date))
  gap_at <- which(steps > 1)
  gaps <- data.frame(
    first = gps$date[gap_at] + 1, last = gps$date[gap_at + 1] - 1, days = steps[gap_at] - 1,
    distance_km = numeric(length(gap_at)), speed_ms = numeric(length(gap_at))
  )
  if (nrow(gaps) == 0) {
    attr(gps, "gaps") <- gaps
    rownames(gps) <- NULL
    return(gps)
  }
  describe <- function(g) {
    paste0(format(g$first), if (g$days > 1) paste0(" to ", format(g$last)), " (", g$days, " day", if (g$days > 1) "s", ")")
  }
  gap_list <- vapply(seq_len(nrow(gaps)), function(i) describe(gaps[i, ]), character(1))
  shown <- function(x) paste0(paste(utils::head(x, 5), collapse = ", "), if (length(x) > 5) paste0(" and ", length(x) - 5, " more"))
  too_long <- gaps$days > max_gap_days
  if (!fill) {
    stop(
      "The ", what, " has no position for ", sum(gaps$days), " day(s): ", shown(gap_list), ". ",
      if (any(!too_long)) {
        paste0("Gaps of up to ", max_gap_days, " days can be filled along a straight line between the positions either side: set fill_gps = TRUE.")
      } else {
        "Add positions for these days."
      }
    )
  }
  if (any(too_long)) {
    stop(
      "The ", what, " has gap(s) longer than ", max_gap_days, " days, which are too long to fill: ",
      shown(gap_list[too_long]), ". Add positions for these days."
    )
  }

  # Fill each gap along the great circle between the positions either side,
  # at the same speed throughout
  filled <- lapply(seq_len(nrow(gaps)), function(i) {
    a <- gps[gap_at[i], ]
    b <- gps[gap_at[i] + 1, ]
    dates <- seq(gaps$first[i], gaps$last[i], by = "day")
    f <- as.numeric(dates - a$date) / as.numeric(b$date - a$date)
    pos <- great_circle_points(a$lat, a$lon, b$lat, b$lon, f)
    gaps$distance_km[i] <<- great_circle_km(a$lat, a$lon, b$lat, b$lon)
    gaps$speed_ms[i] <<- gaps$distance_km[i] * 1000 / (as.numeric(b$date - a$date) * 86400)
    data.frame(date = dates, lat = pos$lat, lon = pos$lon, filled = TRUE)
  })
  gps <- rbind(gps, do.call(rbind, filled))
  gps <- gps[order(gps$date), , drop = FALSE]
  rownames(gps) <- NULL

  speeds <- paste0(gap_list, ": ", format(round(gaps$distance_km, 1), nsmall = 1), " km at ", formatC(gaps$speed_ms, format = "f", digits = 2), " m/s")
  warning(
    "Filled ", sum(gaps$days), " missing GPS day(s) in ", nrow(gaps), " gap(s) along a straight line at the same speed throughout. ",
    "Average speed needed: ", paste(speeds, collapse = "; "), ".",
    call. = FALSE
  )
  fast <- gaps$speed_ms > 2
  if (any(fast)) {
    warning(
      "The positions either side of ", sum(fast), " gap(s) need an average speed above 2 m/s: ",
      paste(speeds[fast], collapse = "; "), ". Check these positions.",
      call. = FALSE
    )
  }
  attr(gps, "gaps") <- gaps
  gps
}

#' Great circle distance (km) between two positions
#' @noRd
great_circle_km <- function(lat1, lon1, lat2, lon2) {
  rad <- pi / 180
  dlat <- (lat2 - lat1) * rad
  dlon <- (lon2 - lon1) * rad
  a <- sin(dlat / 2)^2 + cos(lat1 * rad) * cos(lat2 * rad) * sin(dlon / 2)^2
  2 * 6371.0088 * asin(pmin(1, sqrt(a)))
}

#' Positions at fractions f of the way along the great circle from one
#' position to another
#' @noRd
great_circle_points <- function(lat1, lon1, lat2, lon2, f) {
  rad <- pi / 180
  to_xyz <- function(lat, lon) c(cos(lat * rad) * cos(lon * rad), cos(lat * rad) * sin(lon * rad), sin(lat * rad))
  p1 <- to_xyz(lat1, lon1)
  p2 <- to_xyz(lat2, lon2)
  angle <- acos(max(-1, min(1, sum(p1 * p2))))
  if (angle < 1e-12) return(data.frame(lat = rep(lat1, length(f)), lon = rep(lon1, length(f))))
  pts <- t(vapply(f, function(x) (sin((1 - x) * angle) * p1 + sin(x * angle) * p2) / sin(angle), numeric(3)))
  data.frame(
    lat = atan2(pts[, 3], sqrt(pts[, 1]^2 + pts[, 2]^2)) / rad,
    lon = atan2(pts[, 2], pts[, 1]) / rad
  )
}
