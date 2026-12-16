#' Load time-depth series data from csv file
#'
#' `import_tag_data` processes the time-series depth data of marine animal tags.
#' Data to import should be a csv file with a 'date_time' column and a depth
#' column. Data is cropped by deployment and release times.
#'
#' @details
#' Data are cropped to full days from midnight to midnight in local time based on
#' the time zone supplied, or as set by \code{day_start} and
#' \code{solar_longitude}. All later steps use the same days. If
#' \code{output = TRUE}, the cropped data are saved as
#' \code{archive_days.rds} in the tag's folder within \code{output_folder},
#' with the settings used (archive, deployment and release times, columns and
#' time zone) in \code{import_settings.rds}. The app uses these to warn when a
#' tag's settings have changed since it was imported.
#'
#' The cropped data are then put on a regular time grid by
#' [regularise_archive()], as the wavelet analysis needs. Gaps of up to
#' \code{max_fill_mins} are filled by interpolation, with a warning. Longer
#' gaps are filled only so that the wavelet can run, and are left out of the
#' statistics. Days with less than \code{min_coverage} percent of their records
#' are left out of the statistics. The sampling check of the records before
#' they were put on the grid is kept as \code{attr(archive, "sampling_report")}.
#'
#' With \code{surface_offset}, the depths are corrected for the depth the tag
#' reads at the surface (zero-offset correction): a fixed offset, or one
#' estimated as it drifts with [surface_drift()]. Depths above the surface
#' (below 0) are usually small errors of the pressure sensor, and are set to 0
#' m. How many there were, and on which days, is kept
#' as \code{attr(archive, "depth_check")}. A warning is given if more than 1\%
#' of records are above the surface, or any by more than 5 m, which may show
#' the sensor drifting.
#'
#' A Wildlife Computers '-Series.csv' file, the depth time series of a
#' pop-up satellite archival tag (transmitted by satellite, or from the Data
#' Portal), is recognised by its column names and read with
#' [read_psat_series()]: \code{date_time_col}, \code{depth_col} and
#' \code{date_format} aren't used, and its temperatures are read if
#' \code{temp_col} is set. Its resolution is kept with the import settings.
#' Transmitted series are coarse and have gaps where messages weren't
#' received; see [read_psat_series()] for the settings to check.
#'
#' @name import_tag_data
#'
#' @importFrom data.table fread
#' @importFrom utils read.csv
#' @importFrom stats sd
#'
#' @param tag_ID Unique tag identification number in a vector of characters.
#'   E.g. "123456"
#' @param tag_deploy_UTC UTC deployment time in the allowed `POSIXct` format:
#'   E.g. "2013-10-25 02:46:00"
#' @param tag_release_UTC UTC release time in the allowed `POSIXct` format: E.g.
#'   "2014-04-23 23:17:35"
#' @param archive File path of the time-series depth archive. E.g. ("C:/Tag
#'   data/123456/123456-Archive.csv"), or of a Wildlife Computers Series
#'   file (see Details).
#' @param date_time_col Column number of the date time series. Date-times are
#'   in UTC, and their format is detected (see \code{date_format}).
#' @param date_format NULL (the default) to detect the format of the
#'   date-times, or a [strptime()] format, e.g. "%d/%m/%Y %H:%M:%S". Not
#'   used for a Wildlife Computers Series file. Detected
#'   formats are dates as year-month-day, day/month/year, month/day/year or day
#'   month-name year (e.g. 2024-03-05, 05/03/2024 or 05-Mar-2024), with times
#'   as hh:mm:ss or hh:mm, before or after the date, e.g. "00:01:00
#'   01-Jan-2000" (Wildlife Computers) or "2000-01-01T00:01:00Z". Where no
#'   day is above 12, the order of day and month is taken from the spacing of
#'   the records.
#' @param depth_col Column number of the depth series
#' @param temp_col (Optional) Column number of temperature series. For a
#'   Wildlife Computers Series file, set it to any number to read the
#'   'Temperature' column.
#' @param time_zone Time zone of the data. E.g. "Asia/Tokyo"
#' @param max_fill_mins The longest gap, in minutes, to fill by interpolation
#'   for analysis (default 5, at most 360). See [regularise_archive()].
#' @param min_coverage The percentage of a day's records that must be real (not
#'   filled) for the day to be analysed (default 70).
#' @param skip "auto" (the default) to find the column names below any lines
#'   of text at the top of the file (e.g. the tag's serial number and
#'   settings), or the number of lines to skip before the column names.
#' @param depth_sign "auto" (the default), "positive" or "negative": whether
#'   depths below the surface are recorded as positive or negative numbers.
#'   With "auto", depths are reversed if most of them are below 0, with a
#'   warning. Depths then above the surface (below 0, e.g. from the pressure
#'   sensor drifting) are set to 0 m; see Details.
#' @param surface_offset 0 (the default) to leave the depths as recorded; a
#'   depth in metres to subtract from every depth, e.g. 1.5 if the tag read
#'   1.5 m at the surface (or -0.8 if it read 0.8 m above it); or
#'   [surface_drift()], to estimate the offset as it drifts during the
#'   deployment, from the shallowest depths of each window of time. See
#'   Details.
#' @param day_start The hour each day starts: 0 (the default) for days from
#'   midnight to midnight, or 12 for days from noon to noon, which keep the
#'   nights of nocturnal animals whole. Each day is labelled with the date it
#'   starts on.
#' @param solar_longitude NULL (the default) for days in the tag's time zone,
#'   or for days in local solar time: a longitude (e.g. of the deployment), a
#'   data frame of 'date' and 'lon', or the path of a GPS csv file (as for
#'   [create_depth_stats()]). Days then start at solar midnight (or, with
#'   \code{day_start = 12}, solar noon) at each day's longitude, so they stay in
#'   step with the sun as the animal moves east or west.
#' @param window "day" (the default) to analyse whole days; a number of hours
#'   that divides a day evenly (e.g. 12 or 6), to split each day into windows
#'   of that length; or [diel_windows()], for windows from sunrise to sunset
#'   ("day") and sunset to sunrise ("night"), whose lengths change with the
#'   seasons. Each window is then analysed and clustered like a day: the
#'   archive and the statistics have a 'window' column with each window's
#'   label (its start time, e.g. "12:00", or "day" or "night") beside its
#'   date in 'date_only'. Diel statistics ([create_depth_stats()]'s `diel`)
#'   compare day and night within a day, so they can't be used with windows.
#' @param output Logical. If TRUE, output is saved to \code{output_folder}.
#'   Defaults to FALSE.
#' @param output_folder Output folder path. If \code{output = TRUE},
#'   \code{output_folder} must be provided. Defaults to NULL.
#' @param verbose Logical. If TRUE, progress messages are shown. Defaults to FALSE.
#'
#' @returns A data frame of processed tag data. Columns kept are:
#'   * 'date' a POSIXct date_time object in format "yyyy-mm-dd hh:mm:ss"
#'   * 'depth' numerical depth data
#'   * 'temp' numerical temperature data
#'   * 'date_only' an as.Date version of the 'date' column
#'   * 'window' with windows (see `window`), the label of each record's window
#'   * 'filled' and 'long_gap', marking records filled by interpolation, and
#'     those in gaps too long to analyse
#'   * An attribute 'time_zone' is added to the date frame containing the time zone of the 'date'
#'   * The attributes of [regularise_archive()], including each day's coverage
#'     and the gaps found
#'
#' @export
#'
#' @examples
#' # Set file path
#' filepath <- system.file("extdata", package = "FishDiveR")
#'
#' # Run import_tag_data function on tag archive csv file
#' archive_days <- import_tag_data(
#'   tag_ID = "data",
#'   tag_deploy_UTC = "2000-01-01 00:00:00",
#'   tag_release_UTC = "2000-01-11 23:59:00",
#'   archive = file.path(filepath, "data/data-Archive.csv"),
#'   date_time_col = 1,
#'   depth_col = 2,
#'   temp_col = NA,
#'   time_zone = "Asia/Tokyo",
#'   output = TRUE,
#'   output_folder = tempdir(),
#'   verbose = TRUE
#' )
#'
# Function to import tag data from csv file. Crop to deployment length then crop by desired time period (e.g. 24 hours)
import_tag_data <- function(tag_ID,
                            tag_deploy_UTC,
                            tag_release_UTC,
                            archive,
                            date_time_col = 1,
                            depth_col = 2,
                            temp_col = NA,
                            time_zone,
                            date_format = NULL,
                            max_fill_mins = 5,
                            min_coverage = 70,
                            skip = "auto",
                            depth_sign = "auto",
                            surface_offset = 0,
                            day_start = 0,
                            solar_longitude = NULL,
                            window = "day",
                            output = FALSE,
                            output_folder = NULL,
                            verbose = FALSE) {
  # Check format of inputs, on error stop
  if (!is.character(tag_ID)) {
    stop("tag_ID must be a character string.")
  }
  if (tryCatch(as.POSIXct(tag_deploy_UTC, format = "%Y-%m-%d %H:%M:%S"), error = function(e) TRUE) == TRUE) {
    stop("tag_deploy_UTC must be in 'yyyy-mm-dd hh:mm:ss' format or compatible.")
  }
  if (tryCatch(as.POSIXct(tag_release_UTC, format = "%Y-%m-%d %H:%M:%S"), error = function(e) TRUE) == TRUE) {
    stop("tag_release_UTC must be in 'yyyy-mm-dd hh:mm:ss' format or compatible.")
  }
  # Check if the user-specified file exists
  if (!file.exists(archive)) {
    stop(paste0("\nArchive: '", archive, "' cannot be found. Check folder and file names."))
  }
  if (!is.numeric(date_time_col) || date_time_col <= 0 || floor(date_time_col) != date_time_col) {
    stop("date_time_col must be a positive integer.")
  }
  if (!is.numeric(depth_col) || depth_col <= 0 || floor(depth_col) != depth_col) {
    stop("depth_col must be a positive integer.")
  }
  if (!is.na(temp_col) && (!is.numeric(temp_col) || temp_col <= 0 || floor(temp_col) != temp_col)) {
    stop("temp_col must be NA or a positive integer.")
  }
  if (!time_zone %in% OlsonNames()) {
    stop("time_zone must be an accepted R time zone.")
  }
  if (!is.null(date_format) && (!is.character(date_format) || length(date_format) != 1 || !grepl("%", date_format))) {
    stop("date_format must be NULL, to detect it, or a strptime() format such as '%d/%m/%Y %H:%M:%S'.")
  }
  if (!identical(skip, "auto") && (!is.numeric(skip) || length(skip) != 1 || is.na(skip) || skip < 0 || skip != round(skip))) {
    stop("skip must be \"auto\" or a number of lines to skip before the column names.")
  }
  if (!is.character(depth_sign) || length(depth_sign) != 1 || !depth_sign %in% c("auto", "positive", "negative")) {
    stop("depth_sign must be \"auto\", \"positive\" (depths below the surface are positive numbers) or \"negative\".")
  }
  surface_offset <- surface_offset_setting(surface_offset)
  # Longitudes for local solar time, from a GPS file if given one
  if (is.character(solar_longitude)) {
    if (length(solar_longitude) != 1 || !file.exists(solar_longitude)) stop("solar_longitude must be a longitude, a data frame of 'date' and 'lon', or the path of a GPS csv file.")
    solar_longitude <- suppressWarnings(read_gps(solar_longitude, fill = TRUE, max_gap_days = Inf))
  }
  day_def <- day_definition(day_start, solar_longitude, window)

  # A Wildlife Computers Series file (pop-up satellite tags) is read by its
  # column names
  series <- is_psat_series(archive)
  psat <- NULL
  if (series) {
    s <- read_psat_series(archive, verbose = verbose)
    if (!is.na(temp_col) && !"temp" %in% names(s)) stop("temp_col is set, but the Series file has no temperatures.")
    tag_archive <- data.table::data.table(date = s$date, depth = s$depth)
    if (!is.na(temp_col)) tag_archive$temp <- s$temp
    psat <- psat_series_info(s)
    skip <- psat_series_skip(archive)
    rm(s)
  } else {
    # Lines of text before the column names, e.g. the tag's serial number and
    # settings, are skipped
    if (identical(skip, "auto")) skip <- find_header_skip(archive, depth_col)
    if (skip > 0 && verbose) message("Skipped ", skip, " line(s) before the column names.")

    # Read the data using fread, with the date-times as text to read below
    cols <- if (is.na(temp_col)) c(date_time_col, depth_col) else c(date_time_col, depth_col, temp_col)
    tag_archive <- data.table::fread(
      archive,
      skip = if (skip > 0) skip else "__auto__",
      select = cols, col.names = c("date", "depth", if (!is.na(temp_col)) "temp"),
      colClasses = list(character = date_time_col)
    )
  }

  # Check that the number of rows is at least 1
  if (nrow(tag_archive) < 1) {
    stop("Error: The tag archive has no rows.")
  }

  # Print tag ID
  if (verbose) message(paste0("\nTag ID = ", tag_ID))

  # Remove rows where Depth column is NA
  tag_archive <- tag_archive[!is.na(tag_archive$depth), ]

  # Check that the number of rows is at least 1
  if (nrow(tag_archive) < 1) {
    stop("Error: The tag archive has no rows after removing NA values in the Depth column.")
  }

  # Read the date-times (UTC), detecting their format unless given
  if (!series && is.null(date_format)) {
    detected <- detect_date_format(tag_archive$date, what = paste0("date-time column (", date_time_col, ")"))
    date_format <- detected$format
    if (verbose) message("Date-times read as ", describe_date_format(detected))
    if (detected$ambiguous) {
      warning(
        "No day in the date-times is above 12, and the spacing of the records doesn't show which is the day: they ",
        "were read as ", detected$label, ". Give date_format if they are month/day.",
        call. = FALSE
      )
    }
  }
  dates <- if (series) tag_archive$date else parse_date_times(tag_archive$date, date_format)
  unread <- is.na(dates)
  if (all(unread)) {
    stop("Could not read any date-times in column ", date_time_col, " with the format '", date_format, "'.")
  }
  if (any(unread)) {
    warning(
      format(sum(unread), big.mark = ","), " date-time", if (sum(unread) > 1) "s", " could not be read and ",
      if (sum(unread) > 1) "were" else "was", " left out, e.g. '", tag_archive$date[which(unread)[1]], "'.",
      call. = FALSE
    )
    tag_archive <- tag_archive[!unread, ]
    dates <- dates[!unread]
  }
  tag_archive$date <- dates

  # Find the range of dates in tag_archive
  min_date <- min(tag_archive$date, na.rm = TRUE)
  max_date <- max(tag_archive$date, na.rm = TRUE)

  # Convert deployment and retrieval dates to POSIXct
  deploy_date <- as.POSIXct(tag_deploy_UTC, tz = "UTC")
  release_date <- as.POSIXct(tag_release_UTC, tz = "UTC")

  # Check if deploy_date and release_date are within the range
  if (deploy_date < min_date || release_date > max_date) {
    if (deploy_date < min_date && release_date > max_date) {
      stop("Both deploy and release dates are outside the archive range.")
    } else if (deploy_date < min_date) {
      stop("Deploy date is outside the archive range: ", min_date)
    } else {
      stop("Release date is outside the archive range: ", max_date)
    }
  }

  # Crop the data to the deployment and release dates (tag_archive must be a data.table object)
  tag_archive <- tag_archive[date >= as.POSIXct(tag_deploy_UTC, tz = "UTC") &
    date <= as.POSIXct(tag_release_UTC, tz = "UTC"), ]

  # Identifying duplicated dates (including the first occurrence)
  duplicated_dates <- tag_archive[duplicated(date) | duplicated(date, fromLast = TRUE)]

  if (nrow(duplicated_dates) > 0) {
    # Printing rows with duplicated dates
    warning("Duplicate date_time values detected after removing NA depths.")
    if (verbose) message("Number of duplicated timestamps: ", nrow(duplicated_dates))

    # Count the number of occurrences of each date
    date_counts <- table(tag_archive$date)

    # Check if any date has more than 2 occurrences
    if (any(date_counts > 2)) {
      stop("Multiple duplicates of one date_time found. Check tag archive")
    } else {
      # Identify indices of the second occurrence of duplicated dates
      duplicated_dates_indices <- which(duplicated(tag_archive$date))

      # Safely remove the second occurrence of each duplicate
      tag_archive <- tag_archive[-duplicated_dates_indices, ]

      warning("The second date_time has been removed. If this is a wildlife computers tag, this may be the corrosion release interval. Please check before continuing.")
    }
  }

  # Crop to full days: from the start of the first full day after deployment
  # to the end of the last full day before release. Days run from local
  # midnight unless day_start or solar_longitude say otherwise.
  bounds <- day_bounds(deploy_date, release_date, time_zone, day_def)
  start_full_day <- bounds$start[bounds$start >= deploy_date][1]
  end_full_day <- rev(bounds$start[bounds$start <= release_date])[1]
  if (is.na(start_full_day) || is.na(end_full_day) || end_full_day <= start_full_day) {
    stop("There is no full ", if (is.null(day_def$window)) "day" else "window", " between the deployment and release times.")
  }
  if (verbose && !is_default_days(day_def)) {
    message(if (is.null(day_def$window)) "Days run from " else "Windows: ", describe_days(day_def), ".")
  }

  # Filter the data directly using logical indexing
  tag_archive <- tag_archive[tag_archive$date >= start_full_day & tag_archive$date < end_full_day, ]

  # Set the local time zone
  tag_archive$date <- lubridate::with_tz(tag_archive$date, tzone = time_zone)

  # Metadata from tag deployment
  sampling_interval <- as.numeric(difftime(tag_archive$date[2], tag_archive$date[1], units = "secs"))
  if (verbose) message(paste0("Depth sampling interval is ", sampling_interval, " seconds"))

  # Check the depths: reverse them if recorded as negative numbers below the
  # surface, correct them for a surface offset, and set those above the
  # surface (below 0, e.g. from sensor drift) to 0
  tag_archive$date_only <- day_of(tag_archive$date, time_zone, day_def)
  if (!is.null(day_def$window)) {
    tag_archive$window <- window_of(tag_archive$date, time_zone, day_def)
    check_window_gps(day_def$window, tag_archive$date, time_zone)
  }
  depth_report <- check_depths(
    tag_archive$depth, tag_archive$date_only,
    depth_sign = depth_sign, verbose = verbose, date = tag_archive$date, surface_offset = surface_offset
  )
  tag_archive$depth <- attr(depth_report, "depth")
  attr(depth_report, "depth") <- NULL

  # Print mean, SD and maximum depths
  if (verbose) message(paste0(
    "Mean depth = ", round(mean(tag_archive$depth), 1),
    " SD = ", round(sd(tag_archive$depth), 1), "\n"
  ))

  if (verbose) message(paste0("Maximum depth = ", max(tag_archive$depth)))

  # Print mean, minimum and maximum temperatures
  if (verbose && "temp" %in% names(tag_archive)) {
    temp <- tag_archive$temp
    if (all(is.na(temp))) {
      message("No temperature values in the temperature column.")
    } else {
      message(paste0(
        "Mean temperature = ", round(mean(temp, na.rm = TRUE), 1),
        " Minimum = ", round(min(temp, na.rm = TRUE), 1),
        " Maximum = ", round(max(temp, na.rm = TRUE), 1), " (", intToUtf8(176), "C)",
        if (anyNA(temp)) paste0(". Records with no temperature: ", sum(is.na(temp)))
      ))
    }
  }

  # Print the number of full days (or windows) in the data set
  if (verbose) message(paste0(
    "Number of full ", if (is.null(day_def$window)) "days" else "windows", " in dataset: ",
    sum(bounds$start >= start_full_day & bounds$start < end_full_day)
  ))

  # Set time zone and day definition attributes
  attr(tag_archive, "time_zone") <- time_zone
  attr(tag_archive, "day_definition") <- day_def

  # Put the records on a regular time grid, filling short gaps
  tag_archive <- regularise_archive(
    tag_archive,
    max_fill_mins = max_fill_mins, min_coverage = min_coverage, verbose = verbose
  )
  attr(tag_archive, "depth_check") <- depth_report

  if (isTRUE(output)) {
    if (is.null(output_folder)) {
      stop("When output = TRUE, output_folder must be provided.")
    }

    dir.create(file.path(output_folder, tag_ID), recursive = TRUE, showWarnings = FALSE)

    # Save the 'tag_archive' object to output_folder
    saveRDS(tag_archive, file = file.path(output_folder, tag_ID, "archive_days.rds"))

    # Save the settings used, so later changes to them can be detected
    saveRDS(list(
      archive = normalizePath(archive, winslash = "/", mustWork = FALSE),
      tag_deploy_UTC = tag_deploy_UTC,
      tag_release_UTC = tag_release_UTC,
      date_time_col = date_time_col,
      depth_col = depth_col,
      temp_col = temp_col,
      time_zone = time_zone,
      max_fill_mins = max_fill_mins,
      min_coverage = min_coverage,
      skip = skip,
      depth_sign = depth_report$sign,
      surface_offset = surface_offset,
      day_start = day_start,
      solar_longitude = day_def$solar,
      window = window_setting(day_def$window),
      interval_s = attr(tag_archive, "interval_s"),
      days_kept = sum(attr(tag_archive, "day_coverage")$kept),
      days_total = nrow(attr(tag_archive, "day_coverage")),
      psat = psat,
      depth_check = c(
        depth_report[c("sign", "sign_detected", "records", "above_surface", "percent_above", "shallowest")],
        list(surface_offset = depth_report$surface_offset[c("found", "total", "min", "max")])
      )
    ), file = file.path(output_folder, tag_ID, "import_settings.rds"))

    if (verbose) message(paste0("Output file: ", output_folder, "/", tag_ID, "/archive_days.rds"))
  }

  # Return the cropped dataset
  return(tag_archive)
}

#' Plot the time-series depth dataset
#'
#' This function plots the time-series depth data from the imported tag.
#'
#' @name plot_TDR
#'
#' @import ggplot2
#'
#' @inheritParams import_tag_data
#' @inheritParams pca_data
#' @param rds_file Character vector file path of rds file.
#'   E.g. ("E:/data/archive_days.rds")
#' @param every_nth Numerical. Optional down-sampling of data points to plot.
#'   Defaults to 10, plotting every 10th record.
#' @param every_s  Numerical. Alternative to every_nth. Optional down-sampling
#'   of data points to plot by number of seconds, as opposed to records. E.g.
#'   plots every 60th second, rather than 10th row of data. Must be a multiple of the
#'   sampling frequency. Overrides every_nth if != 0.
#' @param minmax_bins Numerical. Alternative to every_nth and every_s for fast
#'   plotting of large archives. Splits the record into this many equal time
#'   bins and plots only the shallowest and deepest record in each, so dive
#'   extremes are kept. E.g. 2000. Overrides every_nth and every_s if != 0.
#'   Defaults to 0.
#' @param plot_size ggSave height and width for saving the output plot. Must be
#'   numeric, positive and 2 elements long. Default to 'c(12,6)'
#' @param X_lim Optional. Vector with two dates delimiting the time-depth record
#'   to plot. E.g. c("2000-01-01", "2000-11-23")
#' @param Y_lim Character vector with minimum depth, maximum depth, and sequence
#'   for ticks on Y-axis. Must be numeric, positive and 3 elements long. E.g.
#'   c(0,1500,100).
#' @param date_breaks X-axis ggplot2 date breaks. E.g, "24 hour, "3 day",
#'   "2 week".
#' @param dpi Numerical. DPI to use for 'ggsave()' output. E.g, 600
#' @param output Logical. If TRUE, a plot file is saved to \code{output_folder}. Defaults to FALSE.
#' @param output_folder Output folder path used when \code{output = TRUE}. Defaults to NULL.
#' @param verbose Logical. If TRUE, progress messages are shown. Defaults to FALSE.
#' @param colour_temp Logical. If TRUE, the depth record is coloured by
#'   temperature, from blue (cold) to red (warm). Needs a 'temp' column, i.e.
#'   the tag imported with \code{temp_col} in [import_tag_data()]. Defaults to
#'   FALSE.
#'
#' @returns A data frame of plot data. The ggplot object is attached as the
#'   attribute 'TDR_plot'.
#'
#' @export
#'
#' @examples
#' # Set file path
#' filepath <- system.file("extdata", package = "FishDiveR")
#'
#' # Run plot_TDR function
#' TDR_plot <- plot_TDR(
#'   rds_file = "data/archive_days.rds",
#'   data_folder = filepath,
#'   every_nth = 10,
#'   every_s = 0,
#'   plot_size = c(12, 6),
#'   X_lim = NULL,
#'   Y_lim = c(0, 300, 50),
#'   date_breaks = "24 hour",
#'   dpi = 100,
#'   output = TRUE,
#'   output_folder = tempdir(),
#'   verbose = TRUE
#' )
#'
# Utility function to combine the depth statistics and the pc scores for input to k-means clustering
plot_TDR <- function(rds_file,
                     data_folder = NULL,
                     every_nth = 20,
                     every_s = 0,
                     plot_size = c(12, 6),
                     X_lim = NULL,
                     Y_lim = c(0, 1500, 100),
                     date_breaks = "14 day",
                     dpi = 300,
                     output = FALSE,
                     output_folder = NULL,
                     verbose = FALSE,
                     minmax_bins = 0,
                     colour_temp = FALSE) {
  # Check format of inputs, on error stop
  if (!is.logical(colour_temp) || length(colour_temp) != 1 || is.na(colour_temp)) {
    stop("colour_temp must be TRUE or FALSE.")
  }
  if (!is.character(rds_file)) {
    stop("rds_file must be a character string.")
  }
  if (is.null(data_folder)) stop("data_folder must be provided.")
  if (!is.numeric(every_nth) || every_nth <= 0) {
    stop("every_nth must be a positive integer.")
  }
  if ((!is.numeric(every_s) || every_s < 0)) {
    stop("every_s must be a positive integer.")
  }
  if (!is.numeric(minmax_bins) || length(minmax_bins) != 1 || minmax_bins < 0) {
    stop("minmax_bins must be 0 or a positive integer.")
  }
  # Check that plot_size is numeric, positive and exactly 2 elements long
  if (!is.numeric(plot_size) || length(plot_size) != 2 || any(plot_size <= 0)) {
    stop("plot_size must be a numeric vector of length 2 with positive values.")
  }
  # Check X_lim if provided
  if (!is.null(X_lim)) {
    if (!is.character(X_lim) || length(X_lim) != 2) {
      stop("X_lim must be a character vector of two dates in 'YYYY-MM-DD' format.")
    }
    # Convert to Date format for subsetting
    X_lim <- as.Date(X_lim)
    if (any(is.na(X_lim))) {
      stop("Invalid dates in X_lim. Ensure they are in 'YYYY-MM-DD' format.")
    }
  }
  # Check that Y_lim is numeric, positive and exactly 3 elements long
  if (!is.numeric(Y_lim) || length(Y_lim) != 3 || any(Y_lim < 0)) {
    stop("Y_lim must be a numeric vector of length 3 with non-negative values.")
  }
  if ((!is.numeric(dpi) || dpi <= 0)) {
    stop("dpi must be a positive integer.")
  }
  if (isTRUE(output) && is.null(output_folder)) {
    stop("When output = TRUE, output_folder must be provided.")
  }

  # Read in tag archive
  archive_days <- readRDS(file = file.path(data_folder, rds_file))

  if (colour_temp && (!"temp" %in% names(archive_days) || all(is.na(archive_days$temp)))) {
    stop("colour_temp = TRUE needs temperature data: import the tag with temp_col in import_tag_data().")
  }

  # Calculate the time differences between consecutive records
  time_diffs <- diff(as.numeric(archive_days$date))

  if (length(unique(time_diffs)) != 1) {
    stop("Error: The original data does not have a consistent sampling frequency.")
  }

  # Check if the original sampling frequency is consistent
  sampling_interval <- unique(time_diffs)

  # Check X_lim if provided
  if (!is.null(X_lim)) {
    # Crop archive_days to the subset set by the limits
    archive_days <- subset(archive_days, date_only >= as.Date(X_lim[1]) & date_only <= as.Date(X_lim[2]))
    if (nrow(archive_days) == 0) {
      stop("No data available within the specified X_lim date range.")
    }
    if (verbose) message("Data has been filtered between X-axis limits")
  }

  # Print sampling interval
  if (verbose) message(paste0("Data sampling interval is ", sampling_interval, " seconds"))

  if (minmax_bins != 0) { # Keep the shallowest and deepest record in each time bin
    archive_days <- archive_days[minmax_rows(archive_days$date, archive_days$depth, minmax_bins), ]

    # Print sampling interval
    if (verbose) message("Plotting shallowest and deepest records in ", minmax_bins, " time bins \n")
  } else if (every_s != 0) { # Using time, rather than number of rows to plot data.
    # Check if every_s is a multiple of the original sampling frequency
    if (every_s %% sampling_interval != 0) {
      stop(paste("Error: The specified sampling interval (", every_s, " seconds) is not a multiple of the original sampling interval (", sampling_interval, " seconds).", sep = ""))
    }

    # Get the first timestamp as a numeric value
    start_time <- as.numeric(archive_days$date[1])

    # Filter the dataset by checking if the difference between the current timestamp
    # and the start time is divisible by every_s (the desired interval)
    archive_days <- archive_days[as.numeric(archive_days$date - start_time) %% every_s == 0, ]

    # Print sampling interval
    if (verbose) message("Plotting every ", every_s, " seconds \n")
  } else {
    if (every_nth != 1) {
      # Subset to every nth record
      crop_sq <- seq(every_nth, nrow(archive_days), by = every_nth)
      archive_days <- archive_days[crop_sq, ]

      # Print sampling interval
      if (verbose) message("Plotting every ", every_nth, " records \n")
    } else {
      # Print sampling interval
      if (verbose) message("Plotting every record \n")
    }
  }

  # Messages
  if (verbose) message("Maximum depth is ", max(archive_days$depth), " meters")

  # Select plot data
  plot_data <- as.data.frame(archive_days)[, c("date", "depth", if (colour_temp) "temp")]

  # Break the line at gaps too long to fill (see regularise_archive())
  if ("long_gap" %in% names(archive_days)) {
    plot_data$depth[as.logical(archive_days$long_gap)] <- NA
  }

  TDR_plot <- ggplot(plot_data, aes(x = date, y = depth)) +
    (if (colour_temp) geom_path(aes(colour = temp), na.rm = TRUE) else geom_path(na.rm = TRUE)) +
    scale_y_reverse(limits = c(Y_lim[2], Y_lim[1]), breaks = seq(Y_lim[1], Y_lim[2], Y_lim[3]), expand = c(0, 0)) +
    scale_x_datetime(date_breaks = date_breaks, date_labels = "%Y-%m-%d", expand = c(0, 0, 0, 0), position = "top") +
    labs(
      x = "Date",
      y = "Depth (m)"
    ) +
    theme_classic() +
    theme(
      axis.text = element_text(size = 14, colour = "black"),
      axis.title = element_text(size = 16), # Set font size and style for x-axis label
      # plot.margin = unit(c(0, 3, 0.1, 0.1), "lines") # top, right, bottom, left
    )

  if (colour_temp) {
    TDR_plot <- TDR_plot +
      temperature_scale() +
      labs(colour = temperature_label) +
      theme(legend.text = element_text(size = 12), legend.title = element_text(size = 14))
  }

  if (isTRUE(verbose) && interactive()) {
    print(TDR_plot)
  }

  if (isTRUE(output)) {
    if (is.null(output_folder)) {
      stop("When output = TRUE, output_folder must be provided.")
    }

    ggplot2::ggsave(
      file.path(output_folder, paste0("tag_archive.png")),
      plot = TDR_plot,
      width = plot_size[1],
      height = plot_size[2],
      dpi = dpi,
      create.dir = TRUE
    )

    if (verbose) message("Output file:", file.path(output_folder, paste0("tag_archive.png")))
  }

  # Attach the plot for callers that want to display it, e.g. run_app()
  attr(plot_data, "TDR_plot") <- TDR_plot

  return(plot_data)
}
