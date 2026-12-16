#' Estimate a drifting surface offset of the depths
#'
#' `surface_drift` is used as [import_tag_data()]'s `surface_offset`, to
#' correct the depths for drift of the tag's pressure sensor (zero-offset
#' correction): the depth the tag reads at the surface, which can move away
#' from 0 m over a deployment.
#'
#' @details
#' The record is split into windows of `hours`, from its first record. Each
#' window's surface reading is the `quantile` of its depths, after a running
#' median of 3 records removes single-record spikes. It is kept only if it is
#' between `bounds`: a window where the animal didn't come near the surface
#' has none. The offset is interpolated linearly between the middles of the
#' windows that have one, and kept constant before the first and after the
#' last, then subtracted from the depths. Depths then above the surface are set
#' to 0 m, as without a correction.
#'
#' This suits animals that reach the surface in most windows, such as
#' air-breathers, or fish that bask or feed at the surface. For animals that
#' stay deep for days, a window's shallowest depths are not the surface, and
#' `bounds` decide whether they are taken as it: keep the upper bound small, or
#' use a fixed offset instead (e.g. the depth the tag read on deck before
#' deployment). The windows, and the offset found in each, are kept in the
#' imported archive's `attr(archive, "depth_check")$surface_offset`.
#'
#' See Luque and Fried (2011) for zero-offset correction of dive records, and
#' the 'diveMove' package for other methods.
#'
#' @param hours Length of each window, in hours (default 24).
#' @param bounds The shallowest and deepest depths, in metres, that a
#'   window's surface reading can be (default -5 to 2). Readings outside them
#'   are taken to show the animal didn't reach the surface in that window.
#' @param quantile The quantile of each window's depths taken as its surface
#'   reading (default 0.02, the 2nd percentile), between 0 and 0.5.
#'
#' @returns A setting for [import_tag_data()]'s `surface_offset`.
#'
#' @references Luque, S. P., & Fried, R. (2011). Recursive filtering for zero
#'   offset correction of diving depth time series with GNU R package
#'   diveMove. PLoS ONE, 6(1), e15850.
#'   \doi{10.1371/journal.pone.0015850}
#'
#' @export
#'
#' @examples
#' surface_drift()
#' surface_drift(hours = 12, bounds = c(-3, 1))
#'
surface_drift <- function(hours = 24, bounds = c(-5, 2), quantile = 0.02) {
  if (!is.numeric(hours) || length(hours) != 1 || is.na(hours) || hours <= 0 || hours > 24 * 31) {
    stop("hours must be a number of hours above 0, up to 744 (31 days).")
  }
  if (!is.numeric(bounds) || length(bounds) != 2 || anyNA(bounds) || bounds[1] >= bounds[2]) {
    stop("bounds must be two depths in metres, the shallowest first, e.g. c(-5, 2).")
  }
  if (!is.numeric(quantile) || length(quantile) != 1 || is.na(quantile) || quantile < 0 || quantile > 0.5) {
    stop("quantile must be between 0 and 0.5.")
  }
  structure(list(hours = hours, bounds = bounds, quantile = quantile), class = "FishDiveR_surface_drift")
}

#' @export
print.FishDiveR_surface_drift <- function(x, ...) {
  cat("Surface offset estimated in", describe_surface_offset(x), "\n")
  invisible(x)
}

#' Check a surface_offset setting, and give it in the form saved with the
#' import settings: 0 (no correction), a number of metres, or a list of type
#' "drift" with the surface_drift() settings
#' @noRd
surface_offset_setting <- function(x) {
  if (is.null(x)) return(0)
  if (inherits(x, "FishDiveR_surface_drift") || (is.list(x) && identical(x$type, "drift"))) {
    x <- surface_drift(x$hours, x$bounds, x$quantile)
    return(list(type = "drift", hours = x$hours, bounds = x$bounds, quantile = x$quantile))
  }
  if (!is.numeric(x) || length(x) != 1 || !is.finite(x) || abs(x) > 100) {
    stop("surface_offset must be 0 (no correction), a depth offset in metres to subtract from every depth (e.g. 1.5), or surface_drift().")
  }
  x
}

#' Whether a saved setting corrects the depths
#' @noRd
corrects_surface <- function(setting) {
  is.list(setting) || (is.numeric(setting) && length(setting) == 1 && !is.na(setting) && setting != 0)
}

#' A surface offset setting as text, e.g. "1.5 m" or "24 h windows ..."
#' @noRd
describe_surface_offset <- function(setting) {
  setting <- surface_offset_setting(setting)
  if (is.list(setting)) {
    return(paste0(
      format(setting$hours), " h windows: the ", ordinal_percent(setting$quantile), " of each window's depths, ",
      "where between ", format(setting$bounds[1]), " and ", format(setting$bounds[2]), " m"
    ))
  }
  if (setting == 0) "none" else paste0(format(setting), " m")
}

#' "2nd percentile" for 0.02
#' @noRd
ordinal_percent <- function(q) {
  p <- signif(100 * q, 3)
  if (p == 50) return("median")
  suffix <- if (p %% 1 != 0) "th" else if (p %% 100 %in% 11:13) "th" else c("th", "st", "nd", "rd", rep("th", 6))[p %% 10 + 1]
  paste0(format(p), suffix, " percentile")
}

#' Correct depths for a surface offset
#'
#' @param depth Depths, positive below the surface.
#' @param date The records' times (POSIXct).
#' @param setting From surface_offset_setting().
#' @returns A list: depth, the corrected depths, and report, NULL without a
#'   correction, or a list of the setting, the offset (fixed) or the windows
#'   with their offset and whether one was found (drift), and the number of
#'   windows with one, and the range of the offsets applied.
#' @noRd
correct_surface_offset <- function(depth, date, setting, verbose = FALSE) {
  if (!corrects_surface(setting)) return(list(depth = depth, report = NULL))
  if (!is.list(setting)) {
    if (verbose) message("Surface offset: ", format(setting), " m subtracted from every depth.")
    return(list(depth = depth - setting, report = list(setting = setting, found = NA_integer_, total = NA_integer_, min = setting, max = setting)))
  }

  # A running median of 3 records removes single-record spikes
  smooth <- if (length(depth) >= 3) stats::runmed(depth, 3, endrule = "constant") else depth
  t <- as.numeric(date)
  width <- setting$hours * 3600
  start <- min(t)
  index <- floor((t - start) / width)
  n_windows <- max(index) + 1
  reading <- vapply(split(smooth, factor(index, levels = 0:(n_windows - 1))), function(d) {
    if (length(d) == 0) NA_real_ else unname(stats::quantile(d, setting$quantile, names = FALSE))
  }, numeric(1))
  found <- !is.na(reading) & reading >= setting$bounds[1] & reading <= setting$bounds[2]
  tz <- attr(date, "tzone")
  windows <- data.frame(
    start = as.POSIXct(start + (0:(n_windows - 1)) * width, origin = "1970-01-01", tz = if (is.null(tz)) "UTC" else tz),
    reading = reading,
    found = found
  )
  windows$end <- windows$start + width
  windows <- windows[, c("start", "end", "reading", "found")]
  rownames(windows) <- NULL

  if (!any(found)) {
    warning(
      "The surface offset couldn't be estimated: in no ", format(setting$hours), " h window was the ",
      ordinal_percent(setting$quantile), " of the depths between ", format(setting$bounds[1]), " and ",
      format(setting$bounds[2]), " m, so the animal may not have reached the surface. The depths were not corrected; ",
      "give a fixed surface_offset, or wider bounds in surface_drift().",
      call. = FALSE
    )
    windows$offset <- NA_real_
    return(list(depth = depth, report = list(setting = setting, windows = windows, found = 0L, total = n_windows, min = NA_real_, max = NA_real_)))
  }

  middle <- start + (which(found) - 0.5) * width
  offset <- if (sum(found) == 1) rep(reading[found], length(t)) else stats::approx(middle, reading[found], xout = t, rule = 2)$y
  window_middle <- start + (seq_len(n_windows) - 0.5) * width
  windows$offset <- if (sum(found) == 1) reading[found] else stats::approx(middle, reading[found], xout = window_middle, rule = 2)$y

  if (sum(found) < n_windows / 2) {
    warning(
      "The surface offset was found in only ", sum(found), " of ", n_windows, " ", format(setting$hours), " h windows; ",
      "it is interpolated for the others. Check that the animal reaches the surface, or give a fixed surface_offset.",
      call. = FALSE
    )
  }
  if (verbose) {
    message(
      "Surface offset: found in ", sum(found), " of ", n_windows, " ", format(setting$hours), " h windows, from ",
      round(min(reading[found]), 2), " to ", round(max(reading[found]), 2), " m, and subtracted from the depths."
    )
  }
  list(
    depth = depth - offset,
    report = list(
      setting = setting, windows = windows, found = sum(found), total = n_windows,
      min = min(offset), max = max(offset)
    )
  )
}

#' The surface_offset argument of import_tag_data() as R code for r_script(),
#' or NULL for no correction
#' @noRd
surface_offset_code <- function(setting) {
  if (is.null(setting) || !corrects_surface(setting)) return(NULL)
  if (!is.list(setting)) return(setting)
  script_code(paste0(
    "surface_drift(hours = ", script_value(setting$hours), ", bounds = ", script_value(setting$bounds),
    ", quantile = ", script_value(setting$quantile), ")"
  ))
}

#' Sentences of the methods text on the surface offset correction of tags'
#' import settings (a named list by tag), or "" for none
#' @noRd
surface_offset_methods <- function(import) {
  settings <- lapply(import, function(s) if (is.null(s$surface_offset)) 0 else s$surface_offset)
  corrected <- vapply(settings, corrects_surface, logical(1))
  if (!any(corrected)) return("")
  tag_list <- function(ids) {
    paste0(if (length(ids) > 1) "tags " else "tag ", if (length(ids) == 1) ids else paste(paste(ids[-length(ids)], collapse = ", "), "and", ids[length(ids)]))
  }
  keys <- vapply(settings[corrected], describe_surface_offset, character(1))
  all_tags <- all(corrected) && length(unique(keys)) == 1
  sentences <- vapply(unique(keys), function(key) {
    tags <- names(settings)[corrected][keys == key]
    setting <- settings[[tags[1]]]
    whose <- if (all_tags) "the depths" else paste("the depths of", tag_list(tags))
    if (!is.list(setting)) {
      return(paste0("A fixed surface offset of ", format(setting), " m (zero-offset correction) was subtracted from ", whose, "."))
    }
    found <- unlist(lapply(import[tags], function(s) s$depth_check$surface_offset$found))
    total <- unlist(lapply(import[tags], function(s) s$depth_check$surface_offset$total))
    lo <- unlist(lapply(import[tags], function(s) s$depth_check$surface_offset$min))
    hi <- unlist(lapply(import[tags], function(s) s$depth_check$surface_offset$max))
    result <- if (length(found) > 0 && length(lo) > 0 && any(!is.na(lo))) {
      paste0(
        " (found in ", sum(found), " of ", sum(total), " windows; offsets from ",
        format(round(min(lo, na.rm = TRUE), 2), nsmall = 2), " to ", format(round(max(hi, na.rm = TRUE), 2), nsmall = 2), " m)"
      )
    } else {
      ""
    }
    paste0(
      "To correct for drift of the pressure sensor (zero-offset correction; Luque and Fried 2011), the surface reading of ",
      whose, " was taken in ", format(setting$hours), " h windows as the ", ordinal_percent(setting$quantile),
      " of the depths, after a running median of 3 records, where it was between ", format(setting$bounds[1]), " and ",
      format(setting$bounds[2]), " m; it was interpolated linearly between windows and subtracted from the depths", result, "."
    )
  }, character(1))
  structure(paste(sentences, collapse = " "), drift = any(vapply(settings[corrected], is.list, logical(1))))
}
