#' Temperature preference
#'
#' `temperature_preference` measures whether the animal spent more or less
#' time at each temperature than the water column it moved through offered,
#' by Manly's selection ratios, for each tag or for the days of each cluster.
#'
#' @details
#' Each day's temperature profile from [thermal_structure()] gives the water
#' available to the animal: its depth bins from the shallowest to the deepest
#' it reached that day, each counted once, with gaps of up to the profile's
#' `max_gap` filled by interpolation. Its use is the time it spent in each
#' bin (its records). Both are put in temperature classes `class_width`
#' degrees wide, by each bin's median temperature, and each day's
#' proportions of use and availability in each class found. Across days,
#' and then across tags, each day and each tag counts equally.
#'
#' A class's selection ratio is its proportion of use divided by its
#' proportion of availability (Manly et al. 2002): above 1, the animal spent
#' more time at that temperature than the water column offered, below 1
#' less. The standardised ratios (B) sum to 1 across the classes, and give the
#' chance a class would be chosen were all equally available. Consecutive
#' records aren't independent, so the confidence intervals come from
#' resampling days (and, with at least 5 tags, tags then their days), with a
#' Bonferroni correction for the number of classes. A class is "selected"
#' where its interval is above 1 and "avoided" where it is below 1.
#'
#' The water available is only what the animal reached each day, as the
#' profile covers only the depths it visited: the ratios show which of
#' those temperatures it spent its time at, not whether it avoided water it
#' never reached. Time at a temperature is also time at a depth, so a
#' preference may be for the depth, its light or its prey, rather than the
#' temperature itself. Classes rarely available have wide intervals.
#'
#' @references Manly, B. F. J., McDonald, L. L., Thomas, D. L., McDonald,
#'   T. L., & Erickson, W. P. (2002). Resource selection by animals:
#'   statistical design and analysis for field studies (2nd ed.). Kluwer
#'   Academic Publishers.
#'
#' @param thermal The result of [thermal_structure()] for a tag, or a list of
#'   them for several tags.
#' @param results Optional. A results table from [results_table()], with
#'   'tag_ID', 'date_only' and 'cluster', for `by = "cluster"`.
#' @param by "tag" (the default), for each tag and, with more than one, all
#'   tags together; or "cluster", for the days of each cluster, all tags
#'   together.
#' @param class_width The width of the temperature classes, in degrees C
#'   (default 1).
#' @param n_boot The number of resamples for the confidence intervals
#'   (default 999).
#' @param alpha The error rate of the intervals, before the Bonferroni
#'   correction for the number of classes (default 0.05).
#' @param min_days The fewest days a group needs for confidence intervals
#'   (default 5); groups with fewer get the ratios without intervals or a
#'   preference.
#' @param seed Optional. A seed for the resampling, for the same intervals
#'   every time.
#' @param output Logical. If TRUE, the selection ratios are saved as
#'   'Temperature_preference_by_tag.csv' (or '_by_cluster') in
#'   `output_folder`. Defaults to FALSE.
#' @param output_folder The folder to save the csv file in, if
#'   `output = TRUE`.
#'
#' @returns A list of:
#'   * selection: one row per group and temperature class: 'group' (the tag,
#'     "All tags" or the cluster), 'class' (its lowest temperature),
#'     'temperature' (e.g. "18 to 19"), 'available' and 'used' (the
#'     percentages of the water available and of the time in the class),
#'     'ratio' (the selection ratio), 'lower' and 'upper' (its confidence
#'     interval), 'B' (the standardised ratio) and 'preference' ("selected",
#'     "avoided" or "none"; NA for groups with fewer than `min_days` days).
#'   * groups: one row per group: 'group', 'tags', 'days', and 'resampled'
#'     ("days" or "tags and days").
#'   * settings: by, class_width, n_boot, alpha, min_days, seed and the
#'     interval's Bonferroni-corrected coverage.
#'
#' @seealso [plot_temperature_preference()] to plot them.
#'
#' @export
#'
#' @examples
#' # An example archive with temperature: 25 degrees C above a thermocline
#' # at about 40 m, and 18 degrees C below it
#' filepath <- system.file("extdata", package = "FishDiveR")
#' archive_days <- readRDS(file.path(filepath, "data/archive_days.rds"))
#' archive_days$temp <- 18 + 3.5 * (1 - tanh((archive_days$depth - 40) / 8))
#' thermal <- thermal_structure(archive_days, tag_ID = "data")
#' preference <- temperature_preference(thermal, class_width = 2, n_boot = 199, seed = 1)
#' preference$selection
temperature_preference <- function(thermal,
                                   results = NULL,
                                   by = c("tag", "cluster"),
                                   class_width = 1,
                                   n_boot = 999,
                                   alpha = 0.05,
                                   min_days = 5,
                                   seed = NULL,
                                   output = FALSE,
                                   output_folder = NULL) {
  by <- match.arg(by)
  if (is.list(thermal) && all(c("profiles", "daily", "settings") %in% names(thermal))) thermal <- list(thermal)
  ok <- is.list(thermal) && length(thermal) > 0 && all(vapply(thermal, function(x) {
    is.list(x) && all(c("profiles", "settings") %in% names(x))
  }, logical(1)))
  if (!ok) stop("thermal must be the result of thermal_structure(), or a list of them.")
  if (!is.numeric(class_width) || length(class_width) != 1 || is.na(class_width) || class_width <= 0) {
    stop("class_width must be a temperature difference above 0, e.g. 1.")
  }
  if (!is.numeric(n_boot) || length(n_boot) != 1 || is.na(n_boot) || n_boot < 99) stop("n_boot must be a number of 99 or more.")
  if (!is.numeric(alpha) || length(alpha) != 1 || is.na(alpha) || alpha <= 0 || alpha >= 1) stop("alpha must be between 0 and 1, e.g. 0.05.")
  if (!is.numeric(min_days) || length(min_days) != 1 || is.na(min_days) || min_days < 2) stop("min_days must be a number of days of 2 or more.")
  if (by == "cluster" && (is.null(results) || !all(c("tag_ID", "date_only", "cluster") %in% names(results)))) {
    stop("by = \"cluster\" needs results: a results table from results_table(), with 'tag_ID', 'date_only' and 'cluster'.")
  }
  if (isTRUE(output) && is.null(output_folder)) stop("When output = TRUE, output_folder must be provided.")

  # Each day's bins: available (each once) and used (its records)
  bins <- do.call(rbind, lapply(thermal, availability_bins))
  if (is.null(bins) || nrow(bins) == 0) stop("No temperature profiles in thermal.")
  bins$class <- floor(bins$temp / class_width + 1e-9) * class_width
  classes <- sort(unique(bins$class))

  # Each day's proportions in each class
  unit_id <- paste(bins$tag_ID, bins$day, sep = "\r")
  units <- unique(data.frame(id = unit_id, tag_ID = bins$tag_ID, day = bins$day, date_only = bins$date_only, window = bins$window, stringsAsFactors = FALSE))
  class_f <- factor(bins$class, levels = classes)
  unit_f <- factor(unit_id, levels = units$id)
  avail <- unclass(table(unit_f, class_f))
  used <- unclass(stats::xtabs(bins$records ~ unit_f + class_f))
  keep <- rowSums(used) > 0
  avail <- avail[keep, , drop = FALSE] / rowSums(avail[keep, , drop = FALSE])
  used <- used[keep, , drop = FALSE] / rowSums(used[keep, , drop = FALSE])
  units <- units[keep, , drop = FALSE]

  # The groups
  tags <- unique(units$tag_ID)
  group_rows <- if (by == "tag") {
    out <- lapply(stats::setNames(tags, tags), function(tag) which(units$tag_ID == tag))
    if (length(tags) > 1) out <- c(out, list(`All tags` = seq_len(nrow(units))))
    out
  } else {
    res <- as.data.frame(results)
    res_window <- if ("window" %in% names(res)) as.character(res$window) else rep(NA_character_, nrow(res))
    at <- match(paste(units$tag_ID, units$date_only, units$window), paste(as.character(res$tag_ID), as.Date(res$date_only), res_window))
    cluster <- res$cluster[at]
    if (all(is.na(cluster))) stop("None of the days with a temperature profile are in the results table.")
    k <- max(res$cluster, na.rm = TRUE)
    out <- lapply(stats::setNames(seq_len(k), seq_len(k)), function(j) which(cluster == j))
    out[lengths(out) > 0]
  }

  if (!is.null(seed)) {
    old_seed <- if (exists(".Random.seed", envir = globalenv())) get(".Random.seed", envir = globalenv())
    on.exit(if (is.null(old_seed)) rm(".Random.seed", envir = globalenv()) else assign(".Random.seed", old_seed, envir = globalenv()), add = TRUE)
    set.seed(seed)
  }
  n_classes <- length(classes)
  level <- alpha / (2 * n_classes)
  deg <- function(x) format(round(x, 2))
  label <- paste(deg(classes), "to", deg(classes + class_width))

  selection <- list()
  group_info <- list()
  for (g in names(group_rows)) {
    i <- group_rows[[g]]
    tag_of <- units$tag_ID[i]
    two_stage <- length(unique(tag_of)) >= 5
    est <- selection_estimate(used[i, , drop = FALSE], avail[i, , drop = FALSE], tag_of)
    boot <- if (length(i) < min_days) matrix(NA_real_, 1, n_classes) else t(replicate(n_boot, {
      j <- resample_units(tag_of, two_stage)
      r <- selection_estimate(used[i[j$rows], , drop = FALSE], avail[i[j$rows], , drop = FALSE], j$tags)
      r$ratio
    }))
    if (n_classes == 1 && length(i) >= min_days) boot <- t(boot)
    lower <- apply(boot, 2, function(x) if (all(is.na(x))) NA_real_ else stats::quantile(x, level, na.rm = TRUE, names = FALSE))
    upper <- apply(boot, 2, function(x) if (all(is.na(x))) NA_real_ else stats::quantile(x, 1 - level, na.rm = TRUE, names = FALSE))
    ratio <- est$ratio
    selection[[g]] <- data.frame(
      group = g, class = classes, temperature = label,
      available = 100 * est$available, used = 100 * est$used,
      ratio = ratio, lower = lower, upper = upper,
      B = ratio / sum(ratio, na.rm = TRUE),
      preference = ifelse(is.na(ratio) | length(i) < min_days, NA_character_, ifelse(!is.na(lower) & lower > 1, "selected", ifelse(!is.na(upper) & upper < 1, "avoided", "none"))),
      stringsAsFactors = FALSE
    )
    selection[[g]] <- selection[[g]][est$available > 0, , drop = FALSE]
    group_info[[g]] <- data.frame(
      group = g, tags = length(unique(tag_of)), days = length(i),
      resampled = if (two_stage) "tags and days" else "days", stringsAsFactors = FALSE
    )
  }
  selection <- do.call(rbind, selection)
  rownames(selection) <- NULL
  groups <- do.call(rbind, group_info)
  rownames(groups) <- NULL
  settings <- list(by = by, class_width = class_width, n_boot = n_boot, alpha = alpha, min_days = min_days, seed = seed, coverage = 1 - 2 * level, classes = n_classes)
  out <- list(selection = selection, groups = groups, settings = settings)
  if (isTRUE(output)) {
    dir.create(output_folder, recursive = TRUE, showWarnings = FALSE)
    utils::write.csv(selection, file.path(output_folder, paste0("Temperature_preference_by_", by, ".csv")), row.names = FALSE)
  }
  out
}

#' Each day's depth bins of one thermal_structure() result: from its
#' shallowest to its deepest bin, with gaps of up to max_gap filled by
#' interpolation (and no records), and larger gaps left out
#' @noRd
availability_bins <- function(thermal) {
  p <- thermal$profiles
  if (is.null(p) || nrow(p) == 0) return(NULL)
  width <- thermal$settings$bin_width
  max_gap <- thermal$settings$max_gap
  if (is.null(width)) width <- 2
  if (is.null(max_gap)) max_gap <- 10
  day <- if ("window" %in% names(p)) paste(p$date_only, p$window) else format(as.Date(p$date_only))
  rows <- lapply(split(seq_len(nrow(p)), factor(day, levels = unique(day))), function(i) {
    i <- i[order(p$depth[i])]
    z <- p$depth[i]
    t <- p$temp[i]
    n <- p$records[i]
    all_z <- seq(z[1], z[length(z)], by = width)
    known <- match(round(all_z, 6), round(z, 6))
    # A missing bin is filled if the gap around it is no more than max_gap
    gap_ok <- vapply(seq_along(all_z), function(j) {
      if (!is.na(known[j])) return(TRUE)
      above <- max(z[z < all_z[j]])
      below <- min(z[z > all_z[j]])
      below - above - width <= max_gap
    }, logical(1))
    all_z <- all_z[gap_ok]
    known <- known[gap_ok]
    data.frame(
      tag_ID = as.character(p$tag_ID[i[1]]), day = day[i[1]], date_only = as.Date(p$date_only[i[1]]),
      window = if ("window" %in% names(p)) as.character(p$window[i[1]]) else NA_character_,
      depth = all_z,
      temp = ifelse(is.na(known), stats::approx(z, t, xout = all_z)$y, t[known]),
      records = ifelse(is.na(known), 0, n[known]),
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, rows)
}

#' Selection ratios from days' proportions of use and availability (rows),
#' each day of a tag and each tag counting equally
#' @noRd
selection_estimate <- function(used, avail, tag_of) {
  tag_f <- factor(tag_of, levels = unique(tag_of))
  u <- colMeans(rowsum(used, tag_f) / as.numeric(table(tag_f)))
  a <- colMeans(rowsum(avail, tag_f) / as.numeric(table(tag_f)))
  list(used = u, available = a, ratio = ifelse(a > 0, u / a, NA_real_))
}

#' A resample of a group's days: of tags and then their days (two_stage), or
#' of each tag's days
#' @noRd
resample_units <- function(tag_of, two_stage) {
  by_tag <- split(seq_along(tag_of), factor(tag_of, levels = unique(tag_of)))
  pick <- function(x) x[sample.int(length(x), length(x), replace = TRUE)]
  chosen <- if (two_stage) pick(seq_along(by_tag)) else seq_along(by_tag)
  rows <- lapply(seq_along(chosen), function(j) pick(by_tag[[chosen[j]]]))
  # A tag drawn twice counts as two tags
  list(rows = unlist(rows), tags = rep(seq_along(chosen), lengths(rows)))
}

#' Plot temperature preference
#'
#' `plot_temperature_preference` plots the selection ratio of each
#' temperature class from [temperature_preference()], with its confidence
#' interval, for each tag or cluster: above the dashed line at 1, the animal
#' spent more time at that temperature than the water column offered.
#'
#' @param preference The result of [temperature_preference()].
#'
#' @returns A ggplot object.
#' @export
#'
#' @examples
#' filepath <- system.file("extdata", package = "FishDiveR")
#' archive_days <- readRDS(file.path(filepath, "data/archive_days.rds"))
#' archive_days$temp <- 18 + 3.5 * (1 - tanh((archive_days$depth - 40) / 8))
#' thermal <- thermal_structure(archive_days, tag_ID = "data")
#' preference <- temperature_preference(thermal, class_width = 2, n_boot = 199, seed = 1)
#' plot_temperature_preference(preference)
plot_temperature_preference <- function(preference) {
  if (!is.list(preference) || !all(c("selection", "groups", "settings") %in% names(preference))) {
    stop("preference must be the result of temperature_preference().")
  }
  s <- preference$selection
  set <- preference$settings
  groups <- preference$groups
  s$group <- factor(s$group, levels = groups$group)
  s$preference <- factor(s$preference, levels = c("selected", "none", "avoided"))
  s$mid <- s$class + set$class_width / 2
  facet_labels <- stats::setNames(
    paste0(
      if (set$by == "cluster") "Cluster " else "", groups$group, " (", groups$days, ifelse(groups$days == 1, " day", " days"),
      ifelse(groups$tags > 1, paste0(", ", groups$tags, " tags"), ""),
      ifelse(groups$days < set$min_days, "; too few for intervals", ""), ")"
    ),
    groups$group
  )
  ggplot2::ggplot(s, ggplot2::aes(x = mid, y = ratio, colour = preference)) +
    ggplot2::geom_hline(yintercept = 1, linetype = "22", colour = "grey40") +
    ggplot2::geom_linerange(ggplot2::aes(ymin = lower, ymax = upper), linewidth = 0.8, na.rm = TRUE) +
    ggplot2::geom_point(size = 2.2, na.rm = TRUE) +
    ggplot2::scale_colour_manual(
      values = c(selected = "#1b7837", none = "grey55", avoided = "#762a83"),
      labels = c(selected = "Selected", none = "No preference", avoided = "Avoided"),
      drop = FALSE, name = NULL
    ) +
    ggplot2::facet_wrap(~group, labeller = ggplot2::as_labeller(facet_labels), scales = "free_y") +
    ggplot2::labs(
      x = paste0("Temperature (", intToUtf8(176), "C, middle of each ", format(set$class_width), "-degree class)"),
      y = "Selection ratio (time / water available)",
      title = paste0("Temperature preference", if (set$by == "cluster") " by cluster" else ""),
      subtitle = paste0(
        "Above 1: more time at that temperature than the water column offered\nBars: ",
        round(100 * set$coverage, 1), "% intervals (Bonferroni for ", set$classes, " classes)"
      )
    ) +
    ggplot2::theme_bw() +
    ggplot2::theme(legend.position = "bottom")
}

#' The settings of temperature_preference() from TRUE (the defaults), FALSE
#' (NULL) or a list or named vector of them
#' @noRd
preference_settings <- function(preference) {
  if (is.null(preference) || isFALSE(preference)) return(NULL)
  defaults <- list(class_width = 1)
  if (isTRUE(preference)) return(defaults)
  if (is.numeric(preference) && !is.null(names(preference))) preference <- as.list(preference)
  if (is.list(preference) && all(names(preference) %in% names(defaults))) {
    defaults[names(preference)] <- preference
    return(defaults)
  }
  stop("preference must be TRUE, FALSE or a list of temperature_preference() settings, e.g. list(class_width = 2).")
}

#' The methods text on temperature preference
#' @noRd
preference_methods <- function(class_width = 1, windowed = FALSE) {
  unit <- if (windowed) "window" else "day"
  paste0(
    "Temperature preference was measured by Manly's selection ratios (Manly et al. 2002): the proportion of each ", unit,
    "'s time in each ", class_width, " ", intToUtf8(176), "C temperature class (its records in the depth bins of that class) divided by the ",
    "proportion of the water column available in it (the ", unit, "'s depth bins from the shallowest to the deepest reached, each counted ",
    "once, with gaps filled by interpolation), each ", unit, " and each tag counting equally. Confidence intervals came from resampling ",
    unit, "s (and, with at least 5 tags, tags and then their ", unit, "s), with a Bonferroni correction for the number of classes; a class ",
    "was selected where its interval was above 1, and avoided where below. The water available was only that reached, so the ratios ",
    "describe the use of the temperatures the animals reached."
  )
}
