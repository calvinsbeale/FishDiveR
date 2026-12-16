#' Create depth statistics
#'
#' `create_depth_stats` creates the various daily and diel depth statistics
#' for each day
#'
#' @name create_depth_stats
#'
#' @importFrom lubridate with_tz
#' @importFrom lubridate hour
#' @importFrom lubridate parse_date_time
#' @importFrom stats median
#' @importFrom stats quantile
#' @importFrom stats aggregate
#' @importFrom utils write.csv
#' @importFrom data.table setDT
#' @importFrom rlang :=
#'
#' @inheritParams import_tag_data
#' @param archive Data frame containing processed time series depth data
#' @param sunrise_time Sunrise time (local time zone) in 24-hour clock. E.g.
#'   "05:45:00"
#' @param sunset_time Sunset time (local time zone) in 24-hour clock. E.g.
#'   "18:30:00"
#' @param diel Include diel statistics when TRUE
#' @param GPS Either FALSE or the location of the GPS file containing columns
#'   'date', 'lat' (latitude) and 'lon' (longitude) if one exists, with one
#'   position per day. The format of the dates is detected, e.g. 2000-01-31,
#'   31/01/2000 or 01/31/2000, and longitudes may be from -180 to 180 or 0 to
#'   360. See [read_gps()].
#' @param sunset_type With a GPS file, when night starts: 'sunset' (the sun
#'   sets below the horizon), 'civil' (the end of civil twilight, with the sun
#'   6 degrees below the horizon), 'nautical' (12 degrees) or 'astronomical'
#'   (18 degrees). Times are calculated as in the SunCalc library by Vladimir
#'   Agafonkin (<https://github.com/mourner/suncalc>).
#' @param sunrise_type With a GPS file, when night ends: 'sunrise' (the sun
#'   rises above the horizon), 'civil' (the start of civil twilight, with the
#'   sun 6 degrees below the horizon), 'nautical' (12 degrees) or
#'   'astronomical' (18 degrees). The same as `sunset_type` by default.
#'   ('sunrise' and 'sunset' are the same for either argument.)
#' @param fill_gps Logical. With a GPS file, fill gaps of up to 7 days without
#'   a position along a straight line between the positions either side, at
#'   the same speed throughout. Defaults to FALSE, which stops with an error
#'   listing the missing days. See [read_gps()].
#' @param surface_threshold Depth in metres above which a record counts as
#'   near the surface, for the proportion of time near the surface (and its
#'   diel difference). Defaults to 7.5, which suits large fish; shallower
#'   divers such as seabirds or turtles may need a smaller value.
#'
#' @details
#' With a GPS file, each record is day or night from the sun's position on
#' its calendar date. Near the poles the sun may not set, or not get far
#' enough below the horizon for the chosen type of twilight: such days are all
#' day where the sun stays above that height, and all night where it stays
#' below, with a warning. A day without both day and night records (or spent
#' at the surface) has diel differences of 0, as there is nothing to compare.
#'
#' Days are those of the archive (see the \code{day_start} and
#' \code{solar_longitude} options of [import_tag_data()]), e.g. noon to noon.
#'
#' @returns A set of statistics calculated daily for the depth data. If diel
#'   is 'TRUE', additional diel statistics will be returned. An attribute
#'   'diel' with value 'TRUE' is given when diel statistics are included.
#'
#' @export
#'
#' @examples
#' # Set file path
#' filepath <- system.file("extdata", package = "FishDiveR")
#'
#' # Load archive_days
#' archive_days <- readRDS(file.path(filepath, "data/archive_days.rds"))
#'
#' # Run create_depth_stats function
#' depthStats <- create_depth_stats(
#'   archive = archive_days,
#'   tag_ID = "data",
#'   diel = TRUE,
#'   sunrise_time = "06:00:00",
#'   sunset_time = "18:00:00",
#'   GPS = file.path(filepath, "data/GPS.csv"),
#'   sunrise_type = "civil",
#'   sunset_type = "civil",
#'   output = TRUE,
#'   output_folder = tempdir(),
#'   verbose = TRUE
#' )
#'
# Function to create the depth statistics on the daily time frame
create_depth_stats <- function(archive,
                               tag_ID,
                               diel = FALSE,
                               sunrise_time = NULL,
                               sunset_time = NULL,
                               GPS = FALSE,
                               sunset_type = "sunset",
                               sunrise_type = sunset_type,
                               fill_gps = FALSE,
                               surface_threshold = 7.5,
                               output = FALSE,
                               output_folder = NULL,
                               verbose = FALSE) {
  if (verbose) message(paste0("Running create_depth_stats() on tag ID ", tag_ID))
  # Check format of inputs, on error stop
  if (!is.data.frame(archive)) {
    stop("archive must be a data frame.")
  }
  if (!is.character(tag_ID) || length(tag_ID) != 1) {
    stop("tag_ID must be a character string.")
  }
  if (!is.logical(diel) || length(diel) != 1) {
    stop("diel must be TRUE or FALSE.")
  }
  # With windows (see import_tag_data()), each window is summarised like a day
  windowed <- "window" %in% names(archive)
  if (windowed && isTRUE(diel)) {
    stop(
      "Diel statistics compare the day and the night within each day, so they can't be used with windows ",
      "(see import_tag_data()'s window). Use diel = FALSE: with diel_windows(), the day and the night are ",
      "already analysed separately."
    )
  }
  if (!is.null(sunrise_time) && !grepl("^\\d{2}:\\d{2}:\\d{2}$", sunrise_time)) {
    stop("sunrise_time must be a string in 'HH:MM:SS' format.")
  }
  if (!is.null(sunset_time) && !grepl("^\\d{2}:\\d{2}:\\d{2}$", sunset_time)) {
    stop("sunset_time must be a string in 'HH:MM:SS' format.")
  }
  sun_types <- c("sunrise", "sunset", "civil", "nautical", "astronomical")
  if (!is.null(sunset_type) && !(length(sunset_type) == 1 && sunset_type %in% sun_types)) {
    stop("sunset_type must be one of 'sunset', 'civil', 'nautical' or 'astronomical'.")
  }
  if (!is.null(sunrise_type) && !(length(sunrise_type) == 1 && sunrise_type %in% sun_types)) {
    stop("sunrise_type must be one of 'sunrise', 'civil', 'nautical' or 'astronomical'.")
  }
  # Test for GPS
  use_gps <- !is.null(GPS) && !isFALSE(GPS)
  if (use_gps && !(is.data.frame(GPS) || (is.character(GPS) && length(GPS) == 1 && file.exists(GPS)))) {
    stop("GPS must be either FALSE or a valid file path to a CSV file.")
  }
  if (!is.logical(fill_gps) || length(fill_gps) != 1 || is.na(fill_gps)) {
    stop("fill_gps must be TRUE or FALSE.")
  }
  if (!is.numeric(surface_threshold) || length(surface_threshold) != 1 || is.na(surface_threshold) || surface_threshold < 0) {
    stop("surface_threshold must be a depth in metres, 0 or more.")
  }
  # Additional check for diel == TRUE and no GPS
  if (diel == TRUE && !use_gps && (is.null(sunrise_time) || is.null(sunset_time))) {
    stop("Please input either a GPS file or both sunrise_time and sunset_time.")
  }
  if (isTRUE(output) && is.null(output_folder)) {
    stop("When output = TRUE, output_folder must be provided.")
  }

  # Save time zone attribute
  time_zone <- attr(archive, "time_zone")

  if (is.null(time_zone) || !is.character(time_zone) || length(time_zone) != 1 || is.na(time_zone)) {
    stop("archive must have a valid 'time_zone' attribute (single character string).")
  }

  # Keep the archive's attributes from regularise_archive(), to save them again
  original <- archive

  # Keep only 'date', 'depth' , and 'date_only' columns, the gap flags and
  # any temperature, as the archive is saved again with diel statistics
  gap_cols <- intersect(c("filled", "long_gap"), names(archive))
  temp_col <- intersect("temp", names(archive))
  archive <- as.data.frame(archive)[c("date", "depth", if (length(temp_col) > 0) temp_col, "date_only", if (windowed) "window", gap_cols)]
  by_cols <- c("date_only", if (windowed) "window")

  # Convert to data.table for efficiency
  data.table::setDT(archive)

  # Create date_tz_adjusted
  archive[, date_tz_adjusted := as.Date(format(lubridate::with_tz(date, tzone = time_zone), "%Y-%m-%d"))]

  # Create vertical velocity in ms, between consecutive records only: not
  # across a gap, or the filled values of a long gap
  secs <- as.numeric(archive$date)
  sampling_interval <- attr(original, "interval_s")
  if (is.null(sampling_interval)) sampling_interval <- secs[2] - secs[1]
  archive$VV_ms <- c(0, diff(archive$depth) / diff(secs))
  consecutive <- c(TRUE, abs(diff(secs) - sampling_interval) < 1e-6)
  if ("long_gap" %in% gap_cols) {
    consecutive <- consecutive & !archive$long_gap & !c(FALSE, archive$long_gap[-nrow(archive)])
  }
  archive$VV_ms[!consecutive] <- NA

  # Records used for the statistics: not those filled in long gaps, and not
  # on days with too few real records (see regularise_archive())
  analysed <- function(a) {
    use <- rep(TRUE, nrow(a))
    if ("long_gap" %in% names(a)) use <- !a$long_gap
    days <- kept_days(original)
    if (!is.null(days)) use <- use & window_key(a$date_only, if (windowed) a$window) %in% days
    use
  }
  stats_archive <- archive[analysed(archive)]
  if (nrow(stats_archive) == 0) stop("No days have enough records to analyse.")

  # Perform aggregations using data.table
  depthStats <- stats_archive[, list(
    depth.mean = mean(depth),
    depth.sd = sd(depth),
    depth.min = min(depth),
    depth.max = max(depth),
    mean.abs_vv = mean(abs(VV_ms), na.rm = TRUE),
    max.dsc_vv = max(VV_ms, na.rm = TRUE),
    max.asc_vv = min(VV_ms, na.rm = TRUE) * -1, # This makes ascent VV positive for ease of comparison of variables.
    skewness_depth = skewness(depth),
    kurtosis_depth = kurtosis(depth)
  ), by = by_cols]

  # Depth above which records are near the surface
  surface_depth_threshold <- surface_threshold

  # Calculate proportion of time spent near the surface for each day
  surface_proportion <- stats_archive[, list(surface_proportion = mean(depth < surface_depth_threshold)), by = by_cols]
  depthStats$surface_proportion <- surface_proportion$surface_proportion

  # Function to convert time strings into POSIXct datetime objects for each
  # date in archive, as local times in the tag's time zone
  convert_time <- function(time_str, date) {
    as.POSIXct(paste(date, time_str), format = "%Y-%m-%d %H:%M:%S", tz = time_zone)
  }


  # Function to calculate diel difference statistics
  calculate_metrics <- function(daily_subset, daily_max_depth, surface_depth_threshold) {
    # Extract daytime and nighttime data using the 'daytime' column
    daytime_data <- daily_subset[daily_subset$daytime == 1, ]
    nighttime_data <- daily_subset[daily_subset$daytime == 0, ]

    # Define a helper function to calculate statistics
    calculate_stats <- function(data) {
      list(
        mean_depth = mean(data$depth),
        sd_depth = sd(data$depth),
        range_depth = diff(range(data$depth)),
        abs_VV = mean(abs(data$VV_ms), na.rm = TRUE),
        dsc_VV = max(data$VV_ms, na.rm = TRUE),
        asc_VV = -min(data$VV_ms, na.rm = TRUE), # This makes ascent VV positive for ease of comparison of variables.
        surf_prop = mean(data$depth < surface_depth_threshold)
      )
    }

    # Calculate statistics for daytime and nighttime
    day_stats <- calculate_stats(daytime_data)
    night_stats <- calculate_stats(nighttime_data)

    # Calculate diel differences
    diel_diff <- list(
      mean_diff = night_stats$mean_depth - day_stats$mean_depth,
      sd_diff = night_stats$sd_depth - day_stats$sd_depth,
      range_diff = night_stats$range_depth - day_stats$range_depth,
      absVV_diff = night_stats$abs_VV - day_stats$abs_VV,
      dscVV_diff = night_stats$dsc_VV - day_stats$dsc_VV,
      ascVV_diff = night_stats$asc_VV - day_stats$asc_VV,
      surf_prop_diff = night_stats$surf_prop - day_stats$surf_prop
    )

    # Calculate 'standardised' diel difference by dividing by maximum depth on that day
    st_diel_diff <- list(
      st_mean_diff = diel_diff$mean_diff / daily_max_depth,
      st_sd_diff = diel_diff$sd_diff / daily_max_depth,
      st_range_diff = diel_diff$range_diff / daily_max_depth,
      st_absVV_diff = diel_diff$absVV_diff / daily_max_depth,
      st_dscVV_diff = diel_diff$dscVV_diff / daily_max_depth,
      st_ascVV_diff = diel_diff$ascVV_diff / daily_max_depth,
      surf_prop_diff = diel_diff$surf_prop_diff
    )

    return(st_diel_diff)
  }

  # Calculate diel statistics if diel == TRUE
  if (diel) {
    # Check if using GPS co-ordinates for sunrise and sunset
    if (use_gps) {
      if (is.null(sunset_type) || is.null(sunrise_type)) {
        stop(
          "With a GPS file, choose sunrise_type and sunset_type: ",
          "'sunrise'/'sunset', 'civil', 'nautical' or 'astronomical'."
        )
      }
      # The events for the end and start of night (see sunlight_times())
      morning <- c(
        sunrise = "sunrise", sunset = "sunrise", civil = "dawn",
        nautical = "nauticalDawn", astronomical = "nightEnd"
      )[[sunrise_type]]
      evening <- c(
        sunrise = "sunset", sunset = "sunset", civil = "dusk",
        nautical = "nauticalDusk", astronomical = "night"
      )[[sunset_type]]

      if (verbose) {
        message(
          "Reading in GPS locations. Night is from ", sun_type_label(sunset_type, "sunset"),
          " to ", sun_type_label(sunrise_type, "sunrise"), "."
        )
      }

      # Read the daily positions, checking there is one per day and filling
      # short gaps if asked (see read_gps())
      gps <- read_gps(GPS, fill = fill_gps, verbose = verbose)
      gps <- gps[, c("date", "lat", "lon")]

      # Add a day before the first date and after the last date
      first_date <- min(gps$date) - 1
      last_date <- max(gps$date) + 1
      extra_dates <- data.frame(date = c(first_date, last_date), lat = c(gps$lat[1], gps$lat[nrow(gps)]), lon = c(gps$lon[1], gps$lon[nrow(gps)]))
      gps <- rbind(extra_dates[1, ], gps, extra_dates[2, ])

      # Every calendar date of the records needs a position
      no_gps <- setdiff(unique(archive$date_tz_adjusted), gps$date)
      if (length(no_gps) > 0) {
        no_gps <- sort(as.Date(no_gps, origin = "1970-01-01"))
        stop(
          "No GPS position for ", length(no_gps), " day(s) of the depth record, e.g. ", format(no_gps[1]),
          ". The GPS file runs from ", format(first_date + 1), " to ", format(last_date - 1), "."
        )
      }

      sun <- sunlight_times(gps$date, gps$lat, gps$lon, tz = time_zone, events = unique(c(morning, evening)))
      sun <- data.frame(date = sun$date, sunrise = sun[[morning]], sunset = sun[[evening]])

      # Near the poles the sun may not set, or not get far enough below the
      # horizon for night to start or end. Those days are all day (the sun
      # stays above that height) or all night (it stays below). An event just
      # past midnight is also missing for its date: the day then runs to (or
      # from) midnight.
      start_of_date <- as.POSIXct(day_start_times(sun$date, time_zone), origin = "1970-01-01", tz = time_zone)
      end_of_date <- as.POSIXct(day_start_times(sun$date + 1, time_zone), origin = "1970-01-01", tz = time_zone)
      no_rise <- is.na(sun$sunrise)
      no_set <- is.na(sun$sunset)
      rise_side <- sun_side(sun$date[no_rise], gps$lat[no_rise], gps$lon[no_rise], morning)
      set_side <- sun_side(sun$date[no_set], gps$lat[no_set], gps$lon[no_set], evening)
      sun$sunrise[no_rise] <- as.POSIXct(ifelse(rise_side < 0, end_of_date[no_rise], start_of_date[no_rise]), origin = "1970-01-01", tz = time_zone)
      sun$sunset[no_set] <- as.POSIXct(ifelse(set_side < 0, start_of_date[no_set], end_of_date[no_set]), origin = "1970-01-01", tz = time_zone)
      # Report the days of the record without a sunrise or sunset of the types
      # chosen: all day, all night, or (with different types for the start
      # and end of night) night only from or to midnight
      missing_event <- (no_rise | no_set) & sun$date %in% archive$date_tz_adjusted
      all_day <- missing_event & sun$sunrise <= start_of_date & sun$sunset >= end_of_date
      all_night <- missing_event & sun$sunset <= sun$sunrise
      part <- missing_event & !all_day & !all_night
      events <- paste(sun_type_label(sunset_type, "sunset"), "or", sun_type_label(sunrise_type, "sunrise"))
      if (any(all_day | all_night)) {
        first <- which(all_day | all_night)[1]
        warning(
          "The sun doesn't reach ", events, " at the GPS position on ", sum(all_day | all_night),
          " day(s), so they are all day (", sum(all_day), ") or all night (", sum(all_night), "), e.g. ",
          format(sun$date[first]), " (", if (all_day[first]) "day" else "night", "). ",
          "Days without both day and night have diel differences of 0.",
          call. = FALSE
        )
      }
      if (any(part)) {
        warning(
          "The sun doesn't reach ", events, " at the GPS position on ", sum(part), " day(s), e.g. ",
          format(sun$date[which(part)[1]]), ", so night starts or ends at midnight on those days.",
          call. = FALSE
        )
      }

      # Sunrise and sunset of each record's calendar date
      at <- match(archive$date_tz_adjusted, sun$date)
      archive$sunrise <- sun$sunrise[at]
      archive$sunset <- sun$sunset[at]
      archive <- as.data.frame(archive)
      archive <- archive[, c(setdiff(names(archive), "date_tz_adjusted"), "date_tz_adjusted")]

      # Convert to data.table for efficiency
      data.table::setDT(archive)

      # Assign daytime column and re-assign time_zome
      archive[, daytime := ifelse(date >= sunrise & date < sunset, 1, 0)]
      attr(archive, "time_zone") <- time_zone
      archive <- copy_regular_attrs(archive, original)

      # Save the 'tag_archive' object to output_folder
      if (output) {
        archive_path <- file.path(output_folder, tag_ID, "archive_days.rds")
        if (verbose && file.exists(archive_path)) message("Archive updated with diel periods based on GPS calculated times")
        dir.create(file.path(output_folder, tag_ID), recursive = TRUE, showWarnings = FALSE)
        saveRDS(object = archive, file = archive_path)
      }

    } else if (!is.null(sunrise_time) & !is.null(sunset_time)) {
      if (verbose) message("Using fixed sunrise and sunset times to calculate diel statistics")

      # Convert sunrise and sunset times for each date
      archive[, sunrise := convert_time(sunrise_time, date_tz_adjusted)]
      archive[, sunset := convert_time(sunset_time, date_tz_adjusted)]

      # Add 'daytime' column based on sunrise and sunset times
      archive[, daytime := as.integer(date >= sunrise & date < sunset)]

      # Reorder columns
      archive <- as.data.frame(archive)
      archive <- archive[, c("date", "depth", temp_col, "date_only", gap_cols, "VV_ms", "sunrise", "sunset", "date_tz_adjusted", "daytime")]

      # Convert to data.table for efficiency
      data.table::setDT(archive)

      # Reassign time zone
      attr(archive, "time_zone") <- time_zone
      archive <- copy_regular_attrs(archive, original)

      # Save the 'tag_archive' object to output_folder
      if (output) {
        archive_path <- file.path(output_folder, tag_ID, "archive_days.rds")
        if (verbose && file.exists(archive_path)) message("Archive updated with diel periods")
        dir.create(file.path(output_folder, tag_ID), recursive = TRUE, showWarnings = FALSE)
        saveRDS(object = archive, file = archive_path)
      }

    }

    # Create the lists of metrics, from the records analysed, one row per day
    stats_archive <- archive[analysed(archive)]
    diel_names <- c("st_mean_diff", "st_sd_diff", "st_range_diff", "st_absVV_diff", "st_dscVV_diff", "st_ascVV_diff", "surf_prop_diff")
    days <- unique(stats_archive$date_only)
    diel_metrics <- lapply(seq_along(days), function(d) {
      # Subset one day of depth data
      daily_subset <- stats_archive[stats_archive$date_only == days[d], ]

      # Calculate maximum depth on that day
      daily_max_depth <- max(daily_subset$depth)

      # A day spent at the surface has no difference between day and night
      # (its standardised differences would divide by a maximum depth of 0),
      # nor has a day that is all day or all night, e.g. near the poles
      if (daily_max_depth == 0 || all(daily_subset$daytime == 1) || all(daily_subset$daytime == 0)) {
        metrics_result <- as.data.frame(as.list(stats::setNames(rep(0, length(diel_names)), diel_names)))
      } else {
        # Calculate the daily metrics using 'calculate_metrics' function
        metrics_result <- as.data.frame(calculate_metrics(
          daily_subset = daily_subset,
          daily_max_depth = daily_max_depth,
          surface_depth_threshold = surface_depth_threshold
        ))
      }

      cbind(date_only = days[d], metrics_result)
    })
    diel_metrics <- do.call(rbind, diel_metrics)

    # Add the diel metrics to the depthStats data frame, matching days by date
    diel_metrics <- diel_metrics[match(depthStats$date_only, diel_metrics$date_only), , drop = FALSE]
    depthStats <- cbind(depthStats, diel_metrics[, setdiff(names(diel_metrics), "date_only"), drop = FALSE])

    # Assign value TRUE to 'diel' attribute
    attr(depthStats, "diel") <- TRUE
  }

  # The settings used, for the methods text (see methods_text())
  settings <- list(
    diel = diel,
    diel_source = if (!diel) "none" else if (use_gps) "GPS" else "fixed",
    sunset_type = if (diel && use_gps) sunset_type else NULL,
    sunrise_type = if (diel && use_gps) sunrise_type else NULL,
    sunrise_time = if (diel && !use_gps) sunrise_time else NULL,
    sunset_time = if (diel && !use_gps) sunset_time else NULL,
    fill_gps = fill_gps,
    gps_days_filled = if (diel && use_gps) sum(attr(gps, "gaps")$days) else 0,
    polar_days = if (diel && use_gps) c(day = sum(all_day), night = sum(all_night)) else c(day = 0, night = 0),
    surface_threshold = surface_threshold
  )
  attr(depthStats, "settings") <- settings

  if (output) {
    dir.create(file.path(output_folder, tag_ID, "3_Stats"), recursive = TRUE, showWarnings = FALSE)
    saveRDS(settings, file.path(output_folder, tag_ID, "3_Stats", "depth_stats_settings.rds"))
    # Create the directory if it doesn't exist
    dir.create(file.path(output_folder, tag_ID, "3_Stats"), recursive = TRUE, showWarnings = FALSE)

    utils::write.csv(depthStats, file = file.path(output_folder, tag_ID, "3_Stats", paste0(tag_ID, "_depthStats.csv")), row.names = FALSE)
    if (verbose) message(paste0("Output folder: ", output_folder, "/", tag_ID, "/3_Stats/", tag_ID, "_depthStats.csv"))
  }

  return(depthStats)
}
