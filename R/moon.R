# The moon's phase, illumination and height above the horizon, to describe
# each day's cluster (see results_table()).
#
# The calculations follow SunCalc by Vladimir Agafonkin
# (https://github.com/mourner/suncalc), under the licence in sun_times.R.

# Days since noon UTC on 1 January 2000 (J2000) of times in seconds since 1970
j2000_days <- function(time) as.numeric(time) / 86400 - 0.5 + 2440588 - 2451545

# Right ascension and declination (radians) from ecliptic longitude and
# latitude (radians)
right_ascension <- function(l, b, e = 23.4397 * pi / 180) atan2(sin(l) * cos(e) - tan(b) * sin(e), cos(l))
declination <- function(l, b, e = 23.4397 * pi / 180) asin(sin(b) * cos(e) + cos(b) * sin(e) * sin(l))

# The sun's right ascension and declination on J2000 days d
sun_coords <- function(d) {
  rad <- pi / 180
  M <- rad * (357.5291 + 0.98560028 * d)
  C <- rad * (1.9148 * sin(M) + 0.02 * sin(2 * M) + 3e-04 * sin(3 * M))
  L <- M + C + rad * 102.9372 + pi
  list(ra = right_ascension(L, 0), dec = declination(L, 0))
}

# The moon's right ascension, declination and distance (km) on J2000 days d
moon_coords <- function(d) {
  rad <- pi / 180
  L <- rad * (218.316 + 13.176396 * d)
  M <- rad * (134.963 + 13.064993 * d)
  F <- rad * (93.272 + 13.229350 * d)
  l <- L + rad * 6.289 * sin(M)
  b <- rad * 5.128 * sin(F)
  list(ra = right_ascension(l, b), dec = declination(l, b), dist = 385001 - 20905 * cos(M))
}

# Height (degrees) above the horizon of a body at right ascension ra and
# declination dec, at each time (J2000 days d) and position
body_altitude <- function(d, lat, lon, ra, dec) {
  rad <- pi / 180
  H <- rad * (280.16 + 360.9856235 * d) - rad * -lon - ra
  phi <- rad * lat
  asin(sin(phi) * sin(dec) + cos(phi) * cos(dec) * cos(H)) / rad
}

# Height of the sun's centre (degrees) at each time (seconds since 1970) and
# position, without refraction: sunrise and sunset are at -0.833 degrees
#' @noRd
sun_altitude <- function(time, lat, lon) {
  d <- j2000_days(time)
  s <- sun_coords(d)
  body_altitude(d, lat, lon, s$ra, s$dec)
}

# Height of the moon's centre (degrees) at each time and position, with
# atmospheric refraction
#' @noRd
moon_altitude <- function(time, lat, lon) {
  d <- j2000_days(time)
  m <- moon_coords(d)
  h <- body_altitude(d, lat, lon, m$ra, m$dec) * pi / 180
  h0 <- pmax(h, 0)
  (h + 0.0002967 / tan(h0 + 0.00312536 / (h0 + 0.08901179))) * 180 / pi
}

# Names of the moon's phases: eight equal parts of the lunar cycle, centred on
# new moon, first quarter, full moon and last quarter
moon_phase_names <- c(
  "new moon", "waxing crescent", "first quarter", "waxing gibbous",
  "full moon", "waning gibbous", "last quarter", "waning crescent"
)

#' The moon's phase and illumination
#'
#' `moon_phase` gives the fraction of the moon's disc that is lit and its
#' phase at the given times, as seen from the centre of the Earth, which is
#' within a small fraction of what is seen anywhere on it. The calculations
#' follow SunCalc (Agafonkin; <https://github.com/mourner/suncalc>), from
#' the formulas at <https://aa.quae.nl/en/reken/hemelpositie.html>, with
#' the times of new and full moon within a few hours.
#'
#' @param time Times, as POSIXct, or dates (taken at noon UTC).
#'
#' @returns A data frame of:
#'   * time: the times given (POSIXct).
#'   * illumination: the fraction of the moon's disc lit, from 0 (new moon)
#'     to 1 (full moon).
#'   * phase: the position in the lunar cycle, from 0 to 1: 0 (and 1) at new
#'     moon, 0.25 at first quarter, 0.5 at full moon and 0.75 at last
#'     quarter. As 0 and 1 are the same, average it as an angle, not a
#'     number.
#'   * phase_name: the phase as a name, from eight equal parts of the cycle
#'     centred on new moon, first quarter, full moon and last quarter: "new
#'     moon", "waxing crescent", "first quarter", "waxing gibbous", "full
#'     moon", "waning gibbous", "last quarter" or "waning crescent".
#'
#' @seealso [moon_by_day()] for each day (or window) of a tag.
#'
#' @export
#'
#' @examples
#' # Around the total solar eclipse of 8 April 2024 (a new moon) and a month
#' moon_phase(as.POSIXct(c("2024-04-08 18:00", "2024-04-15 19:00", "2024-04-23 23:00"), tz = "UTC"))
#'
#' moon_phase(as.Date("2024-01-01") + 0:6)
moon_phase <- function(time) {
  if (inherits(time, "Date")) {
    time <- as.POSIXct(as.numeric(time) * 86400 + 12 * 3600, origin = "1970-01-01", tz = "UTC")
  }
  if (!inherits(time, "POSIXct")) stop("time must be POSIXct times or dates.")
  d <- j2000_days(time)
  s <- sun_coords(d)
  m <- moon_coords(d)
  sdist <- 149598000
  phi <- acos(pmin(1, pmax(-1, sin(s$dec) * sin(m$dec) + cos(s$dec) * cos(m$dec) * cos(s$ra - m$ra))))
  inc <- atan2(sdist * sin(phi), m$dist - sdist * cos(phi))
  angle <- atan2(cos(s$dec) * sin(s$ra - m$ra), sin(s$dec) * cos(m$dec) - cos(s$dec) * sin(m$dec) * cos(s$ra - m$ra))
  phase <- 0.5 + 0.5 * inc * ifelse(angle < 0, -1, 1) / pi
  phase <- phase %% 1
  name <- moon_phase_names[(floor((phase + 1 / 16) * 8) %% 8) + 1]
  data.frame(
    time = time,
    illumination = (1 + cos(inc)) / 2,
    phase = phase,
    phase_name = ifelse(is.na(phase), NA_character_, name),
    stringsAsFactors = FALSE
  )
}

#' The moon on each day of a tag
#'
#' `moon_by_day` gives the moon's illumination and phase on each day (or
#' window) of an archive, and, from daily positions, the percentage of the
#' night when the moon was above the horizon. [results_table()] adds them to
#' the results, to compare the clusters with the moon. The moon is not
#' clustered.
#'
#' @details
#' Each day (or window) runs from its first record to the end of its last.
#' The illumination and phase are those at its middle (see [moon_phase()]).
#'
#' With a GPS file, the sun's and the moon's heights are worked out every 10
#' minutes of the day (or window) at the day's position. The night is when
#' the sun's centre is below the horizon, from sunset to sunrise
#' (0.833 degrees below, allowing for refraction and the sun's size), and the
#' moon is up when its centre is above the horizon (allowing for
#' refraction). A day (or window) with no night, such as a day window or a
#' day of midnight sun, has no value.
#'
#' @param archive An archive from [import_tag_data()] (archive_days.rds).
#' @param GPS Optional. A GPS csv file of daily positions, or a data frame of
#'   'date', 'lat' and 'lon', as for [create_depth_stats()]. Missing days are
#'   filled along a straight line between the positions either side (see
#'   [read_gps()]).
#'
#' @returns A data frame with a row per day (or window): 'date_only',
#'   'window' (for windows), 'moon_illumination', 'moon_phase' and
#'   'moon_phase_name' (see [moon_phase()]), and with a GPS file
#'   'moon_up_night_pct': the percentage of the night when the moon was up.
#'
#' @export
#'
#' @examples
#' filepath <- system.file("extdata", package = "FishDiveR")
#' archive <- readRDS(file.path(filepath, "data/archive_days.rds"))
#' moon <- moon_by_day(archive, GPS = file.path(filepath, "data/GPS.csv"))
#' head(moon)
moon_by_day <- function(archive, GPS = NULL) {
  if (!is.data.frame(archive) || !all(c("date", "date_only") %in% names(archive))) {
    stop("archive must be an archive from import_tag_data(), with 'date' and 'date_only' columns.")
  }
  if (!inherits(archive$date, "POSIXct")) stop("The archive's 'date' column must be date-times (POSIXct).")
  windowed <- "window" %in% names(archive)
  interval <- attr(archive, "interval_s")
  if (is.null(interval) || !is.finite(interval)) interval <- stats::median(diff(as.numeric(archive$date[seq_len(min(nrow(archive), 1000))])))
  if (!is.finite(interval)) interval <- 0

  time <- as.numeric(archive$date)
  key <- if (windowed) window_key(archive$date_only, archive$window) else format(as.Date(archive$date_only))
  first <- which(!duplicated(key))
  start <- vapply(split(time, key), min, numeric(1))
  end <- vapply(split(time, key), max, numeric(1)) + interval
  keys <- key[first]
  out <- data.frame(date_only = as.Date(archive$date_only[first]), stringsAsFactors = FALSE)
  if (windowed) out$window <- as.character(archive$window[first])
  start <- start[keys]
  end <- end[keys]

  moon <- moon_phase(as.POSIXct((start + end) / 2, origin = "1970-01-01", tz = "UTC"))
  out$moon_illumination <- moon$illumination
  out$moon_phase <- moon$phase
  out$moon_phase_name <- moon$phase_name

  if (!is.null(GPS) && !isFALSE(GPS)) {
    gps <- suppressWarnings(read_gps(GPS, fill = TRUE, max_gap_days = Inf))
    at <- match(out$date_only, gps$date)
    step <- 600
    pct <- rep(NA_real_, nrow(out))
    has <- which(!is.na(at) & end > start)
    if (length(has) > 0) {
      # Times every 10 minutes through each day (or window), at their middles
      n <- pmax(1, round((end[has] - start[has]) / step))
      row <- rep(has, n)
      offset <- sequence(n) - 0.5
      t <- start[row] + offset * (end[row] - start[row]) / rep(n, n)
      lat <- gps$lat[at[row]]
      lon <- gps$lon[at[row]]
      night <- sun_altitude(t, lat, lon) < -0.833
      up <- night & moon_altitude(t, lat, lon) > 0
      nights <- tabulate(row[night], nbins = nrow(out))
      ups <- tabulate(row[up], nbins = nrow(out))
      pct[has] <- ifelse(nights[has] > 0, 100 * ups[has] / nights[has], NA_real_)
    }
    out$moon_up_night_pct <- pct
  }
  rownames(out) <- NULL
  out
}

#' Clusters by moon phase
#'
#' `plot_cluster_moon` plots the percentage of days (or windows) of each
#' moon phase in each cluster, from a results table with the moon (see
#' [results_table()]).
#'
#' @param results A results table from [results_table()], with the moon's
#'   phase ('moon_phase_name').
#' @param palette The cluster colours, as in [plot_cluster_TDR()].
#'
#' @returns A ggplot.
#'
#' @export
#'
#' @examples
#' \donttest{
#' filepath <- system.file("extdata", package = "FishDiveR")
#' kmeans_data <- readRDS(file.path(filepath, "data/5_k-means/combined_stats.rds"))
#' kmeans_result <- readRDS(file.path(filepath, "data/5_k-means/kmeans_result.rds"))
#' results <- results_table(kmeans_result, kmeans_data, data_folder = filepath)
#' plot_cluster_moon(results)
#' }
plot_cluster_moon <- function(results, palette = "default") {
  if (!is.data.frame(results) || !all(c("cluster", "moon_phase_name") %in% names(results))) {
    stop("results must be a results table from results_table() with the moon (give data_folder).")
  }
  results <- results[!is.na(results$moon_phase_name), , drop = FALSE]
  if (nrow(results) == 0) stop("No days with the moon's phase.")
  k <- max(results$cluster)
  windowed <- "window" %in% names(results)
  phase <- factor(results$moon_phase_name, levels = moon_phase_names)
  counts <- as.data.frame(table(phase = phase, cluster = factor(results$cluster, levels = seq_len(k))))
  totals <- as.data.frame(table(phase = phase))
  counts$pct <- 100 * counts$Freq / pmax(totals$Freq[match(counts$phase, totals$phase)], 1)
  totals$label <- paste0("n = ", totals$Freq)
  colours <- cluster_palette(k, palette)
  ggplot2::ggplot(counts, ggplot2::aes(x = phase, y = pct, fill = cluster)) +
    ggplot2::geom_col(width = 0.8) +
    ggplot2::geom_text(
      data = totals, ggplot2::aes(x = phase, y = 102, label = label),
      inherit.aes = FALSE, vjust = 0, size = 3
    ) +
    ggplot2::scale_fill_manual(values = unname(colours), name = "Cluster", drop = FALSE) +
    ggplot2::scale_y_continuous(limits = c(0, 108), breaks = seq(0, 100, 25), expand = c(0, 0)) +
    ggplot2::labs(x = "Moon phase", y = paste0("Percentage of ", if (windowed) "windows" else "days")) +
    ggplot2::theme_bw() +
    ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 30, hjust = 1), panel.grid.major.x = ggplot2::element_blank())
}

# Moon in each cluster, for the report: the days of each phase, the mean
# illumination and, with positions, the mean percentage of night with the
# moon up
#' @noRd
cluster_moon_summary <- function(days, k) {
  if (!"moon_phase_name" %in% names(days)) return(NULL)
  cluster <- factor(days$cluster, levels = seq_len(k))
  phase <- factor(days$moon_phase_name, levels = moon_phase_names)
  list(
    counts = unclass(table(phase, cluster)),
    illumination = as.numeric(tapply(days$moon_illumination, cluster, mean, na.rm = TRUE)),
    up = if ("moon_up_night_pct" %in% names(days)) as.numeric(tapply(days$moon_up_night_pct, cluster, mean, na.rm = TRUE))
  )
}

# Methods sentence for the moon
#' @noRd
moon_methods <- function(windowed = FALSE, gps_tags = character(), n_tags = 1) {
  unit <- if (windowed) "window" else "day"
  paste0(
    "The moon's illumination (the fraction of its disc lit) and phase at the middle of each ", unit,
    " were calculated as in SunCalc (Agafonkin), with phases named from eight equal parts of the lunar cycle",
    if (length(gps_tags) > 0) {
      paste0(
        ", and, from daily positions", if (length(gps_tags) < n_tags) paste0(" (", and_list(gps_tags), ")"),
        ", the percentage of the night (sun below the horizon) when the moon was above the horizon, from their heights every 10 minutes"
      )
    },
    ". The moon was not clustered: it describes the clusters."
  )
}
