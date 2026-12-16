#' Read the depth time series of a pop-up satellite archival tag
#'
#' `read_psat_series` reads a Wildlife Computers '-Series.csv' file: the depth
#' (and temperature) time series of a pop-up satellite archival tag such as a
#' MiniPAT or sPAT, as sent by satellite or downloaded from the Wildlife
#' Computers Data Portal. [import_tag_data()] reads these files itself when
#' given one as its `archive`, so this is only needed to look at one first.
#'
#' @details
#' The columns are found by name: each record's time from 'Day' and 'Time'
#' (in UTC), its depth from 'Depth', and its temperature from 'Temperature'.
#' 'DRange' and 'TRange' are kept: each transmitted value is known to within
#' plus or minus this, as values are compressed to be sent by satellite, so
#' deep records are coarser. Records without a depth are left out, and a
#' second record at the same time (e.g. the same message received twice) is
#' left out.
#'
#' Transmitted series are coarse (one record every few minutes) and have gaps
#' where messages weren't received. [import_tag_data()] puts them on a regular
#' time grid as for any record, filling gaps of up to `max_fill_mins`; days
#' with less than `min_coverage` of their records are left out. The wavelet
#' can't show periods shorter than twice the sampling interval, so choose a
#' lower period of at least that in [create_wavelet()], e.g. 10 minutes for
#' records every 5 minutes.
#'
#' Other tags' files can be imported by column number as usual. Files with
#' pressure in decibars instead of depth, such as Lotek PSAT dive logs, can be
#' imported with the pressure column as the depth: 1 dbar is about 1 m of
#' seawater (0.99 m).
#'
#' @param file Path of a Wildlife Computers '-Series.csv' file of one tag.
#' @param verbose Logical. If TRUE, a summary of the file is shown. Defaults
#'   to FALSE.
#'
#' @returns A data frame in time order with 'date' (POSIXct, UTC), 'depth'
#'   (m), 'temp' (degrees C, if the file has temperatures), 'depth_range' and
#'   'temp_range' (the plus or minus of each value) and 'source' (as in the
#'   file, e.g. "Transmission"), with the tag's ID ('DeployID', or else 'Ptt')
#'   and instrument as the attributes 'tag' and 'instrument'.
#'
#' @export
#'
#' @examples
#' # A Series file of three records, as from the Wildlife Computers Data Portal
#' file <- tempfile(fileext = ".csv")
#' writeLines(c(
#'   paste0(
#'     "DeployID,Ptt,DepthSensor,Source,Instr,Day,Time,LocationQuality,Latitude,",
#'     "Longitude,Depth,DRange,Temperature,TRange"
#'   ),
#'   "15P1019,104659,,Transmission,MiniPAT,07-Aug-2016,08:10:00,,,,105.0,14.00,14.2,0.25",
#'   "15P1019,104659,,Transmission,MiniPAT,07-Aug-2016,08:15:00,,,,85.0,7.25,14.2,0.25",
#'   "15P1019,104659,,Transmission,MiniPAT,07-Aug-2016,08:20:00,,,,72.0,7.25,14.2,0.25"
#' ), file)
#' read_psat_series(file, verbose = TRUE)
#'
read_psat_series <- function(file, verbose = FALSE) {
  if (!is.character(file) || length(file) != 1 || !file.exists(file)) {
    stop("file must be the path of a Wildlife Computers '-Series.csv' file.")
  }
  skip <- psat_series_skip(file)
  if (is.na(skip)) {
    stop(
      "file isn't a Wildlife Computers Series file: it needs 'Day', 'Time', 'Depth' and 'DRange' columns, ",
      "as in the '-Series.csv' files of the Wildlife Computers Data Portal."
    )
  }
  x <- as.data.frame(data.table::fread(
    file, skip = skip, colClasses = list(character = c("Day", "Time")), showProgress = FALSE
  ))

  # One tag per file
  id_col <- intersect(c("DeployID", "Ptt"), names(x))
  ids <- if (length(id_col) > 0) unique(stats::na.omit(as.character(x[[id_col[1]]]))) else character()
  ids <- ids[nzchar(ids)]
  if (length(ids) > 1) {
    stop("file has ", length(ids), " tags (", id_col[1], " ", and_list(utils::head(ids, 5)), "): give the Series file of one tag.")
  }

  x <- x[!is.na(x$Depth), , drop = FALSE]
  if (nrow(x) == 0) stop("file has no depths.")
  text <- paste(trimws(x$Day), trimws(x$Time))
  detected <- detect_date_format(text, what = "Day and Time columns")
  date <- parse_date_times(text, detected$format)
  if (all(is.na(date))) stop("Could not read the dates in the Day and Time columns, e.g. '", text[1], "'.")
  numeric_col <- function(name) if (name %in% names(x)) suppressWarnings(as.numeric(x[[name]])) else rep(NA_real_, nrow(x))
  out <- data.frame(
    date = date,
    depth = numeric_col("Depth"),
    temp = numeric_col("Temperature"),
    depth_range = numeric_col("DRange"),
    temp_range = numeric_col("TRange"),
    source = if ("Source" %in% names(x)) as.character(x$Source) else NA_character_,
    stringsAsFactors = FALSE
  )
  unread <- is.na(out$date)
  out <- out[!unread, , drop = FALSE]
  out <- out[order(out$date), , drop = FALSE]
  repeated <- duplicated(out$date)
  out <- out[!repeated, , drop = FALSE]
  if (all(is.na(out$temp))) out$temp <- out$temp_range <- NULL
  rownames(out) <- NULL
  attr(out, "tag") <- if (length(ids) == 1) ids else NA_character_
  attr(out, "instrument") <- if ("Instr" %in% names(x)) paste(unique(stats::na.omit(x$Instr)), collapse = ", ") else NA_character_

  if (verbose) {
    step <- if (nrow(out) > 1) stats::median(diff(as.numeric(out$date))) else NA_real_
    span <- as.numeric(difftime(max(out$date), min(out$date), units = "secs")) + step
    message(
      "Wildlife Computers Series file", if (length(ids) == 1) paste0(" of tag ", ids), ": ",
      format(nrow(out), big.mark = ","), " records from ", format(min(out$date), "%Y-%m-%d %H:%M"), " to ",
      format(max(out$date), "%Y-%m-%d %H:%M"), " UTC",
      if (is.finite(step)) paste0(", every ", format_seconds(step), " (", round(100 * nrow(out) / (span / step)), "% of the records at that interval)"),
      "."
    )
    if (any(!is.na(out$depth_range))) {
      message(
        "Depths known to within +/- ", signif(stats::median(out$depth_range, na.rm = TRUE), 3), " m (median), up to +/- ",
        signif(max(out$depth_range, na.rm = TRUE), 3), " m."
      )
    }
    if (sum(unread) > 0) message(sum(unread), " records with dates that couldn't be read were left out.")
    if (sum(repeated) > 0) message(sum(repeated), " records at the same time as another were left out.")
  }
  out
}

#' The lines before the column names of a Wildlife Computers Series file, or
#' NA if the file isn't one
#' @noRd
psat_series_skip <- function(file) {
  lines <- tryCatch(readLines(file, n = 30, warn = FALSE), error = function(e) character())
  for (i in seq_along(lines)) {
    names <- trimws(gsub("\"", "", strsplit(lines[i], ",", fixed = TRUE)[[1]]))
    if (all(c("Day", "Time", "Depth", "DRange") %in% names)) return(i - 1L)
  }
  NA_integer_
}

#' Whether a file is a Wildlife Computers Series file
#' @noRd
is_psat_series <- function(file) {
  is.character(file) && length(file) == 1 && file.exists(file) && !is.na(psat_series_skip(file))
}

#' What the import settings keep of a Series file
#' @noRd
psat_series_info <- function(series) {
  range_of <- function(x) if (is.null(x) || all(is.na(x))) NA_real_ else c(median = stats::median(x, na.rm = TRUE), max = max(x, na.rm = TRUE))
  list(
    format = "Wildlife Computers Series",
    tag = attr(series, "tag"),
    instrument = attr(series, "instrument"),
    sources = unique(stats::na.omit(series$source)),
    records = nrow(series),
    depth_range = range_of(series$depth_range),
    temp_range = range_of(series$temp_range)
  )
}

#' The methods text on the tags read from Series files, or "" for none
#' @noRd
psat_methods <- function(import) {
  psat <- lapply(import, function(s) s$psat)
  psat <- psat[!vapply(psat, is.null, logical(1))]
  if (length(psat) == 0) return("")
  n <- length(psat)
  sources <- unique(unlist(lapply(psat, `[[`, "sources")))
  transmitted <- length(sources) > 0 && all(sources == "Transmission")
  instruments <- unique(stats::na.omit(unlist(lapply(psat, `[[`, "instrument"))))
  instruments <- instruments[nzchar(instruments)]
  interval <- unique(unlist(lapply(import[names(psat)], function(s) if (!is.null(s$interval_s)) format_seconds(s$interval_s))))
  depth_median <- vapply(psat, function(p) unname(p$depth_range["median"]), numeric(1))
  depth_max <- vapply(psat, function(p) unname(p$depth_range["max"]), numeric(1))
  pm <- intToUtf8(177)
  paste0(
    "The depth", if (any(vapply(import[names(psat)], function(s) !is.na(s$temp_col), logical(1)))) " and temperature",
    " records of ", if (n == 1) paste("tag", names(psat)) else paste("tags", and_list(names(psat))), " were the time series of ", if (n == 1) "a " else "",
    if (length(instruments) > 0) paste0(and_list(instruments), " ") else "", "pop-up satellite archival tag", if (n > 1) "s", " (Wildlife Computers)",
    if (transmitted) " transmitted by satellite" else "",
    if (length(interval) > 0) paste0(", at ", and_list(interval), " intervals") else "",
    if (any(!is.na(depth_median))) {
      paste0(
        ". Each depth was known to within a median of ", pm, "", and_list(unique(signif(depth_median[!is.na(depth_median)], 2))),
        " m (up to ", pm, signif(max(depth_max, na.rm = TRUE), 3), " m)",
        if (transmitted) ", as the values were compressed for transmission" else ""
      )
    } else {
      ""
    },
    "."
  )
}
