# Cluster of each of a tag's days in a k-means result from k_clustering(). By
# date, if the result has the days' dates (NA for days not clustered, e.g. left
# out for gaps); for older results without dates, in day order.
cluster_of_days <- function(kmeans_result, tag_ID, dates, verbose = FALSE, windows = NULL) {
  rows <- which(as.character(kmeans_result$tag_ID) == tag_ID)
  clusters <- kmeans_result$cluster[rows]
  if (!is.null(kmeans_result$date_only)) {
    result_windows <- if (!is.null(kmeans_result$window)) kmeans_result$window[rows]
    if (!is.null(windows) && is.null(result_windows)) {
      stop("The archive of tag ", tag_ID, " has windows (see import_tag_data()'s window) but the k-means result has whole days.", call. = FALSE)
    }
    if (is.null(windows) && !is.null(result_windows)) {
      stop("The k-means result has windows (see import_tag_data()'s window) but the archive of tag ", tag_ID, " has whole days.", call. = FALSE)
    }
    keys <- window_key(kmeans_result$date_only[rows], result_windows)
    return(unname(clusters[match(window_key(dates, windows), keys)]))
  }
  if (length(clusters) != length(dates) && verbose) {
    message(
      "The k-means result has ", length(clusters), " days for tag ", tag_ID, " but its archive has ", length(dates),
      ", and no dates to match them by. Run k_clustering() again to match days by date."
    )
  }
  unname(clusters[seq_along(dates)])
}

# Seconds since local midnight of each record ('day_secs'), and of its day's
# sunrise and sunset if present, to plot days on one time axis. Days with a
# clock change run 23 or 25 hours, rather than repeating or skipping an hour
# of clock time. Records filled in long gaps (see regularise_archive()) get no
# depth, so lines break there.
#
# For other day definitions (see import_tag_data()'s day_start and
# solar_longitude), 'day_secs' is the seconds since the start of the record's
# day plus the hour the day starts ('day_offset'), so the axis shows the time
# of day, e.g. from 12:00 for noon-to-noon days. Night is then shaded from the
# records' 'daytime' column, as a night can span two calendar dates.
add_day_times <- function(archive, time_zone, day_def = NULL) {
  if (is.null(time_zone) || !nzchar(time_zone)) time_zone <- "UTC"
  if (!is.null(day_def$window) && "window" %in% names(archive) && nrow(archive) > 0) {
    # Windows (see import_tag_data()'s window): the seconds since the start of
    # each record's window, as the windows of a cluster can start at different
    # times of day
    bounds <- as.numeric(day_bounds(min(archive$date), max(archive$date), time_zone, day_def)$start)
    i <- findInterval(as.numeric(archive$date), bounds)
    archive$day_secs <- as.numeric(archive$date) - bounds[i]
    archive$day_length <- bounds[i + 1] - bounds[i]
    archive$day_offset <- 0
    if ("long_gap" %in% names(archive)) {
      archive$depth[as.logical(archive$long_gap)] <- NA
    }
    return(archive)
  }
  if (!is_default_days(day_def) && "date_only" %in% names(archive)) {
    start <- day_start_times(archive$date_only, time_zone, day_def)
    offset <- day_def$day_start * 3600
    archive$day_secs <- as.numeric(archive$date) - start + offset
    archive$day_length <- day_start_times(archive$date_only + 1, time_zone, day_def) - start + offset
    archive$day_offset <- offset
    if ("long_gap" %in% names(archive)) {
      archive$depth[as.logical(archive$long_gap)] <- NA
    }
    return(archive)
  }
  midnight <- as.numeric(lubridate::floor_date(lubridate::with_tz(archive$date, time_zone), "day"))
  archive$day_secs <- as.numeric(archive$date) - midnight
  next_midnight <- as.numeric(lubridate::ceiling_date(
    lubridate::with_tz(archive$date, time_zone), "day", change_on_boundary = TRUE
  ))
  archive$day_length <- next_midnight - midnight
  if (all(c("sunrise", "sunset") %in% names(archive))) {
    archive$sunrise_secs <- as.numeric(archive$sunrise) - midnight
    archive$sunset_secs <- as.numeric(archive$sunset) - midnight
  }
  if ("long_gap" %in% names(archive)) {
    archive$depth[as.logical(archive$long_gap)] <- NA
  }
  archive
}

# Rows to keep to plot a depth record quickly: the shallowest and deepest record
# in each of 'bins' equal time bins, so dive extremes are kept. Used by
# plot_TDR() and plot_cluster_TDR().
minmax_rows <- function(date, depth, bins) {
  rows <- split(seq_along(depth), cut(as.numeric(date), breaks = bins, labels = FALSE))
  keep <- c(
    vapply(rows, function(i) i[which.min(depth[i])], integer(1)),
    vapply(rows, function(i) i[which.max(depth[i])], integer(1))
  )
  sort(unique(keep))
}

# Skewness and kurtosis of a depth record (moment coefficients, as in the
# 'moments' package, which create_depth_stats() used before)
skewness <- function(x) {
  n <- length(x)
  (sum((x - mean(x))^3) / n) / (sum((x - mean(x))^2) / n)^(3 / 2)
}
kurtosis <- function(x) {
  n <- length(x)
  n * sum((x - mean(x))^4) / (sum((x - mean(x))^2)^2)
}

# Name of the start ('sunset') or end ('sunrise') of night for a sunrise or
# sunset type of create_depth_stats(), e.g. "civil dusk"
sun_type_label <- function(type, event = c("sunset", "sunrise")) {
  event <- match.arg(event)
  if (type %in% c("sunrise", "sunset")) return(event)
  paste(type, if (event == "sunset") "dusk" else "dawn")
}

# Utility function for creating directory if it doesn't exist. Used in all 10 .R files
create_directory <- function(folder) {
  if (!dir.exists(folder)) {
    dir.create(folder, recursive = TRUE)
  }
}

# Colour scale for temperature, from blue (cold) to red (warm). Used by
# plot_TDR() and plot_time_at().
temperature_scale <- function(aesthetics = "colour", ...) {
  ggplot2::scale_colour_distiller(palette = "RdYlBu", aesthetics = aesthetics, ...)
}

# Axis and legend title for temperature, with a degree sign
temperature_label <- paste0("Temperature (", intToUtf8(176), "C)")

# Long format of a data frame: the columns other than 'id' stacked one after
# another (as tidyr::gather() did), or each row's values in turn (as
# tidyr::pivot_longer() does), with their names in 'names_to' and values in
# 'values_to'
stack_columns <- function(df, id, names_to, values_to) {
  value_cols <- setdiff(names(df), id)
  out <- data.frame(
    rep(df[[id]], times = length(value_cols)),
    rep(value_cols, each = nrow(df)),
    unlist(df[value_cols], use.names = FALSE),
    stringsAsFactors = FALSE
  )
  names(out) <- c(id, names_to, values_to)
  out
}
stack_rows <- function(df, id, names_to, values_to) {
  value_cols <- setdiff(names(df), id)
  out <- data.frame(
    rep(df[[id]], each = length(value_cols)),
    rep(value_cols, times = nrow(df)),
    as.vector(t(as.matrix(df[value_cols]))),
    stringsAsFactors = FALSE
  )
  names(out) <- c(id, names_to, values_to)
  out
}

# Display names of the wavelet statistics in plots, for a character vector or
# the levels of a factor
wavelet_stat_names <- function(x) {
  display <- c(
    "Amplitude_mean" = "Mean Amplitude",
    "Phase_mean" = "Mean Phase",
    "Phase_variance" = "Variance of Phase",
    "Power_mean" = "Mean Power",
    "Amplitude_variance" = "Variance of Amplitude",
    "Power_variance" = "Power Variance",
    "Mean_sq_power" = "Mean Squared Power"
  )
  rename <- function(v) {
    hit <- v %in% names(display)
    v[hit] <- display[v[hit]]
    v
  }
  if (is.factor(x)) {
    levels(x) <- rename(levels(x))
    x
  } else {
    rename(as.character(x))
  }
}

# Colours of k clusters, named "1" to "k".
# palette: "default", the colours FishDiveR has always used; "colourblind",
# the Okabe-Ito colours, which people with colour blindness can tell apart,
# for up to 8 clusters, and the viridis colours for more; or a vector of at
# least k colours.
cluster_palette <- function(k, palette = "default") {
  if (is.null(palette)) palette <- "default"
  k <- max(1, as.integer(k))
  if (length(palette) > 1) {
    if (length(palette) < k) stop("palette must have at least as many colours as clusters (", k, ").", call. = FALSE)
    colours <- palette[seq_len(k)]
  } else if (identical(palette, "colourblind") || identical(palette, "colorblind")) {
    okabe_ito <- c("#0072B2", "#D55E00", "#009E73", "#CC79A7", "#E69F00", "#56B4E9", "#F0E442", "#000000")
    colours <- if (k <= length(okabe_ito)) okabe_ito[seq_len(k)] else grDevices::hcl.colors(k, "viridis")
  } else if (identical(palette, "default")) {
    colours <- c(
      "#E41A1C", # Red
      "#377EB8", # Blue
      "#FF7F00", # Orange
      "#984EA3", # Purple
      "#4DAF4A", # Green
      "#00CED1", # Dark Turquoise
      "#A65628", # Brown
      "#F781BF", # Pink
      "#999999", # Grey
      "#344111", # Dark green
      "#8A2BE2", # Blue Violet
      "#FF69B4", # Hot Pink
      "#CD5C5C", # Indian Red
      "#7FFF00", # Chartreuse
      "#D2691E" # Chocolate
    )
    if (k > length(colours)) colours <- c(colours, grDevices::hcl.colors(k, "Set3")[(length(colours) + 1):k])
    colours <- colours[seq_len(k)]
  } else {
    stop("palette must be \"default\", \"colourblind\" or a vector of colours.", call. = FALSE)
  }
  stats::setNames(colours, as.character(seq_len(k)))
}

# The number of clusters of a k-means result from k_clustering(), or of the
# model that days classified by classify_days() are from. Some clusters of a
# model may have none of the days classified.
n_clusters <- function(kmeans_result) {
  k <- kmeans_result$settings$k
  if (is.numeric(k) && length(k) == 1) return(k)
  length(unique(kmeans_result$cluster))
}
