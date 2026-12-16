# Checks of a tag archive file and its depths, used by import_tag_data()

#' Number of lines before the column names of an archive file
#'
#' Some tag software writes lines of text before the column names, e.g. the
#' tag's serial number and settings. The data start at the first run of three
#' lines with a number in the depth column; the line before them is taken as
#' the column names.
#' @noRd
find_header_skip <- function(file, depth_col, n = 500) {
  lines <- tryCatch(readLines(file, n = n, warn = FALSE), error = function(e) character())
  lines <- lines[nzchar(trimws(lines))]
  if (length(lines) < 4) return(0)

  # The separator: the one found the same number of times on the last lines
  last <- utils::tail(lines, 50)
  seps <- c(",", ";", "\t", "|")
  counts <- vapply(seps, function(s) {
    k <- lengths(regmatches(last, gregexpr(s, last, fixed = TRUE)))
    if (all(k == k[1])) k[1] else 0L
  }, integer(1))
  if (max(counts) == 0) return(0)
  sep <- seps[which.max(counts)]

  # Lines with a number in the depth column (with decimal commas after ';')
  fields <- strsplit(lines, sep, fixed = TRUE)
  value <- vapply(fields, function(f) {
    if (length(f) >= depth_col) trimws(gsub("\"", "", f[depth_col])) else NA_character_
  }, character(1))
  if (sep == ";") value <- sub(",", ".", value, fixed = TRUE)
  is_number <- !is.na(suppressWarnings(as.numeric(value)))
  starts_run <- vapply(seq_len(length(lines) - 2), function(i) all(is_number[i:(i + 2)]), logical(1))
  first_data <- which(starts_run)[1]
  if (is.na(first_data)) return(0)

  # Data lines without a depth just before, e.g. event notes, are data too:
  # they have as many separators as the data and an empty depth column
  n_seps <- nchar(lines) - nchar(gsub(sep, "", lines, fixed = TRUE))
  while (first_data > 1 && n_seps[first_data - 1] == n_seps[first_data] &&
    !is.na(value[first_data - 1]) && value[first_data - 1] %in% c("", "NA")) {
    first_data <- first_data - 1
  }
  if (first_data <= 2) return(0)

  # Lines skipped, in the file (counting blank lines), before the column names
  header <- lines[first_data - 1]
  all_lines <- readLines(file, n = n, warn = FALSE)
  max(0, match(header, all_lines) - 1)
}

#' Check the depths of an archive
#'
#' Depths recorded as negative numbers below the surface (as by some tags and
#' software) are reversed: with depth_sign = "auto", when most depths are below
#' 0. They are then corrected for a surface offset, if one is given (see
#' correct_surface_offset()). Depths then above the surface (below 0), e.g.
#' from the pressure sensor drifting, are set to 0, with a warning if there are
#' many of them or they are large.
#'
#' @returns A list of the sign of the depths in the file ("positive" or
#'   "negative"), whether it was detected, the number of records, and of those
#'   above the surface, their percentage and the shallowest depth, and a data
#'   frame of the days with depths above the surface, and the surface offset
#'   correction (NULL without one; see correct_surface_offset()). The corrected
#'   depths are its "depth" attribute.
#' @noRd
check_depths <- function(depth, day, depth_sign = "auto", verbose = FALSE, date = NULL, surface_offset = 0) {
  detected <- depth_sign == "auto"
  if (detected) {
    depth_sign <- if (stats::median(depth) < 0) "negative" else "positive"
    if (depth_sign == "negative") {
      warning(
        "Most depths are below 0, so depths are taken to be recorded as negative numbers below the surface, ",
        "and reversed. Set depth_sign = \"positive\" if they are not.",
        call. = FALSE
      )
    }
  }
  if (depth_sign == "negative") depth <- -depth

  # Subtract the depth the tag reads at the surface
  corrected <- correct_surface_offset(depth, date, surface_offset_setting(surface_offset), verbose = verbose)
  depth <- corrected$depth

  above <- depth < 0
  n_above <- sum(above)
  per_day <- if (n_above > 0) {
    out <- stats::aggregate(list(records = depth[above]), list(date = day[above]), length)
    out$shallowest <- stats::aggregate(depth[above], list(day[above]), min)$x
    out
  } else {
    data.frame(date = as.Date(character()), records = integer(), shallowest = numeric())
  }
  report <- list(
    sign = depth_sign,
    sign_detected = detected,
    records = length(depth),
    above_surface = n_above,
    percent_above = if (length(depth) > 0) 100 * n_above / length(depth) else 0,
    shallowest = if (n_above > 0) min(depth) else NA_real_,
    days = per_day,
    surface_offset = corrected$report
  )

  if (n_above > 0) {
    text <- paste0(
      format(n_above, big.mark = ","), " depth", if (n_above > 1) "s" else "", " (",
      signif(report$percent_above, 2), "% of records, on ", nrow(per_day), " day", if (nrow(per_day) > 1) "s",
      ") ", if (n_above > 1) "are" else "is", " above the surface, as shallow as ", round(report$shallowest, 2),
      " m, and set to 0 m."
    )
    if (!is.null(corrected$report)) {
      # A correction leaves the readings below the surface reading above 0
      if (report$shallowest < -5) {
        warning(text, " Some are still far above the surface after the surface offset correction.", call. = FALSE)
      } else if (verbose) {
        message(text)
      }
    } else if (report$percent_above > 1 || report$shallowest < -5) {
      warning(
        text, " Many or large negative depths may show the pressure sensor drifting. ",
        "Consider correcting them with surface_offset (zero-offset correction).",
        call. = FALSE
      )
    } else if (verbose) {
      message(text)
    }
    depth[above] <- 0
  } else if (verbose) {
    message("No depths above the surface.")
  }
  attr(report, "depth") <- depth
  report
}
