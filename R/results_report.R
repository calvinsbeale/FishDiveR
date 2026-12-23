#' One HTML file of the results
#'
#' `results_report` writes the results of a clustering, or of days classified
#' with [classify_days()], as one HTML file to share or keep with the
#' analysis: the days of each tag in each cluster, the mean of each statistic
#' in each cluster, their dives, water temperature and the moon, how the clusters follow each
#' other, the cluster stability, figures
#' and the methods text, with a table of each day's cluster. The figures are inside the file, so it can
#' be opened anywhere, e.g. sent by email, without the project folder.
#'
#' The depth record of each tag, coloured by cluster, and the stability plot
#' are drawn for the report. The example days of each cluster and the wavelet
#' spectra are the figures already saved by [plot_clusters()] and
#' [create_wavelet()], if any.
#'
#' @inheritParams methods_text
#' @param GPS Optional. The GPS csv file of each tag, named by tag ID, for
#'   the percentage of the night when the moon was up (see [results_table()]).
#' @param moon Logical. If TRUE (the default), the report has the moon phase
#'   of the days in each cluster (see [moon_by_day()]).
#' @param sequences Logical. If TRUE (the default), the report has how the
#'   clusters follow each other (see [cluster_sequences()]).
#' @param consistency Logical. If TRUE (the default), the report has the
#'   consistency between individuals (see [individual_consistency()]), for
#'   more than one tag.
#' @param groups Logical. If TRUE (the default), the report has the
#'   differences between groups of tags (see [compare_groups()]) for each
#'   grouping in 'tag_groups.csv' in `data_folder` with at least 2 groups.
#' @param changes If TRUE (the default), the report has the change points in
#'   each tag's behaviour (see [change_points()]), for days rather than
#'   windows, with its default settings; or a list of its `penalty` and
#'   `min_days`, e.g. `list(penalty = 2)`; or FALSE to leave them out.
#' @param preference If TRUE (the default), the report has the temperature
#'   preference (see [temperature_preference()]) of tags with a water column,
#'   by tag and by cluster, with its default class width; or a list of its
#'   `class_width`, e.g. `list(class_width = 2)`; or FALSE to leave it out.
#' @param hmm Logical. If TRUE (the default), the report has a check of the
#'   clusters with a hidden Markov model (see [hmm_check()]), for k-means
#'   results of days.
#' @param sample_size If TRUE (the default), the report has the days and tags
#'   needed to describe the time budgets (see [sample_size()]), with its
#'   default target; or a list of its `target`, e.g. `list(target = 0.8)`; or
#'   FALSE to leave them out.
#' @param kmeans_data Optional. The data clustered, from [combine_data()], or
#'   saved by [classify_days()]; if NULL, the data saved in the '5_k-means'
#'   folder is used.
#' @param palette The cluster colours, as in [plot_cluster_TDR()].
#' @param figures The figures to include: any of "tdr" (each tag's depth
#'   record by cluster), "days" (example days of each cluster), "stability"
#'   and "wavelets" (each tag's wavelet power spectrum).
#' @param title The report's title.
#' @param file Optional. The file to write the report to.
#' @param output Logical. If TRUE and `file` is NULL, the report is saved as
#'   'Results_report_k=k.html' in the '5_k-means' folder. Defaults to FALSE.
#'
#' @returns The HTML of the report, as a character string, invisibly if it
#'   was written to a file.
#'
#' @export
#'
#' @examples
#' \donttest{
#' filepath <- system.file("extdata", package = "FishDiveR")
#' report <- results_report(filepath, "data", figures = "stability")
#' file <- file.path(tempdir(), "report.html")
#' writeLines(report, file)
#' }
results_report <- function(data_folder,
                           tag_vector,
                           kmeans_result = NULL,
                           kmeans_data = NULL,
                           seed = NULL,
                           stability = NULL,
                           GPS = NULL,
                           moon = TRUE,
                           sequences = TRUE,
                           consistency = TRUE,
                           groups = TRUE,
                           changes = TRUE,
                           preference = TRUE,
                           hmm = TRUE,
                           sample_size = TRUE,
                           palette = "default",
                           figures = c("tdr", "days", "stability", "wavelets"),
                           title = "FishDiveR results",
                           file = NULL,
                           output = FALSE) {
  if (!is.character(tag_vector) || length(tag_vector) == 0) stop("tag_vector must be a character vector of tag IDs.")
  figures <- match.arg(figures, several.ok = TRUE)
  classified <- inherits(kmeans_result, "FishDiveR_classified")
  group <- if (classified) "Classified" else if (length(tag_vector) > 1) "Combined_tags" else tag_vector
  results_folder <- file.path(data_folder, group, "5_k-means")
  read_if <- function(file) if (file.exists(file)) readRDS(file) else NULL

  if (is.null(kmeans_result)) kmeans_result <- read_if(file.path(results_folder, "kmeans_result.rds"))
  if (is.null(kmeans_data)) kmeans_data <- read_if(file.path(results_folder, "combined_stats.rds"))
  if (is.null(kmeans_result) || is.null(kmeans_data)) {
    stop("No k-means results found in ", results_folder, ". Give kmeans_result and kmeans_data.")
  }
  days <- results_table(kmeans_result, kmeans_data, data_folder = data_folder, GPS = GPS, moon = moon)
  k <- n_clusters(kmeans_result)
  if (is.null(stability) && !classified) {
    stability <- read_if(file.path(results_folder, paste0("cluster_stability_k=", k, ".rds")))
  }
  colours <- cluster_palette(k, palette)
  methods <- methods_text(data_folder, tag_vector, kmeans_result = kmeans_result, seed = seed, stability = stability, GPS = GPS, moon = moon, sequences = sequences, consistency = consistency, groups = groups, changes = changes, preference = preference, hmm = hmm, sample_size = sample_size)

  tags <- unique(days$tag_ID)
  sections <- c(
    report_counts(days, k, colours),
    report_profiles(days, k, colours),
    report_dives(cluster_dive_summary(days, data_folder, k), k, colours, days, data_folder),
    report_thermal(days, data_folder, k, colours, palette),
    report_preference(days, data_folder, preference_settings(preference)),
    report_twilight(days, data_folder, k, colours, palette),
    report_moon(days, k, colours, palette),
    if (isTRUE(sequences)) report_sequences(days, data_folder, k, colours, palette),
    if (isTRUE(consistency)) report_consistency(days, data_folder, k, colours, palette),
    if (isTRUE(groups)) report_groups(days, data_folder, k, colours, palette),
    report_change_points(days, k, palette, change_settings(changes)),
    report_sample_size(days, sample_size_settings(sample_size)),
    if (!is.null(stability)) report_stability(stability, colours),
    if (isTRUE(hmm) && !classified) report_hmm(kmeans_result, kmeans_data, k, colours, palette),
    report_figures(figures, data_folder, group, tags, kmeans_result, k, stability, palette),
    report_methods(methods),
    report_days(days, kmeans_result)
  )

  summary <- paste0(
    k, " clusters of ", nrow(days), " days from ", if (length(tags) > 1) "tags " else "tag ", and_list(tags), ", ",
    if (classified) "classified with a saved cluster model" else "clustered by k-means", "."
  )
  html <- paste(c(
    "<!DOCTYPE html>",
    "<html lang=\"en\">",
    "<head>",
    "<meta charset=\"utf-8\">",
    "<meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">",
    paste0("<title>", html_escape(title), "</title>"),
    paste0("<style>", report_css, "</style>"),
    "</head>",
    "<body>",
    "<main>",
    paste0("<h1>", html_escape(title), "</h1>"),
    paste0("<p class=\"lead\">", html_escape(summary), "</p>"),
    paste0(
      "<p class=\"meta\">Made ", sub("^0", "", format(Sys.time(), "%d %B %Y")), " with FishDiveR ",
      as.character(utils::packageVersion("FishDiveR")), ".</p>"
    ),
    sections,
    "</main>",
    "</body>",
    "</html>"
  ), collapse = "\n")

  if (is.null(file) && isTRUE(output)) {
    dir.create(results_folder, recursive = TRUE, showWarnings = FALSE)
    file <- file.path(results_folder, paste0("Results_report_k=", k, ".html"))
  }
  if (!is.null(file)) {
    con <- base::file(file, open = "w", encoding = "UTF-8")
    on.exit(close(con))
    writeLines(html, con, useBytes = TRUE)
    return(invisible(html))
  }
  html
}

# Styles of the report, light and dark, and for printing
report_css <- paste(
  ":root{--text:#1d2329;--muted:#5b6570;--line:#d9dee3;--bg:#fff;--head:#f3f5f7;--accent:#1f6f8b}",
  "@media (prefers-color-scheme:dark){:root{--text:#e4e8ec;--muted:#a3adb7;--line:#3a424a;--bg:#16191d;--head:#21262c;--accent:#7cc3dd}}",
  "body{margin:0;background:var(--bg);color:var(--text);font:16px/1.55 system-ui,-apple-system,'Segoe UI',Roboto,sans-serif}",
  "main{max-width:1100px;margin:0 auto;padding:24px 16px 64px}",
  "h1{font-size:1.9rem;margin:0 0 8px}h2{font-size:1.35rem;margin:40px 0 8px;padding-top:8px;border-top:1px solid var(--line)}",
  "h3{font-size:1.05rem;margin:24px 0 8px}",
  ".lead{font-size:1.1rem;margin:0}.meta,.note{color:var(--muted);font-size:.9rem}",
  ".table-wrap{overflow-x:auto;margin:8px 0}",
  "table{border-collapse:collapse;font-size:.9rem;font-variant-numeric:tabular-nums}",
  "th,td{padding:4px 10px;border-bottom:1px solid var(--line);text-align:right;white-space:nowrap}",
  "th{background:var(--head);font-weight:600}th:first-child,td:first-child{text-align:left}",
  "tr.total td{font-weight:600}",
  ".swatch{display:inline-block;width:.8em;height:.8em;border-radius:2px;margin-right:6px;vertical-align:-1px}",
  "figure{margin:16px 0}figure img{display:block;max-width:100%;height:auto;background:#fff;border:1px solid var(--line)}",
  "figcaption{color:var(--muted);font-size:.9rem;margin-top:4px}",
  "details{margin:8px 0}summary{cursor:pointer;color:var(--accent)}",
  ".methods p{max-width:75ch}.refs p{padding-left:2em;text-indent:-2em;margin:4px 0;font-size:.9rem}",
  "@media print{body{background:#fff;color:#000}h2{break-after:avoid}figure{break-inside:avoid}details>*{display:block}}"
)

#' Escape text for HTML
#' @noRd
html_escape <- function(x) {
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  gsub("\"", "&quot;", x, fixed = TRUE)
}

#' An HTML table from a data frame of text
#' @param header Optional HTML of the header cells, in place of the escaped
#'   column names.
#' @param total Whether the last row is a total.
#' @noRd
html_table <- function(df, header = NULL, total = FALSE) {
  if (is.null(header)) header <- html_escape(names(df))
  cells <- as.matrix(df)
  cells[] <- html_escape(ifelse(is.na(cells), "", cells))
  rows <- apply(cells, 1, function(row) paste0("<td>", row, "</td>", collapse = ""))
  row_class <- if (total) c(rep("", length(rows) - 1), " class=\"total\"") else rep("", length(rows))
  paste0(
    "<div class=\"table-wrap\"><table><thead><tr>", paste0("<th>", header, "</th>", collapse = ""), "</tr></thead><tbody>",
    paste0("<tr", row_class, ">", rows, "</tr>", collapse = ""), "</tbody></table></div>"
  )
}

#' Header cells of the clusters, with their colours
#' @noRd
cluster_headers <- function(k, colours) {
  paste0("<span class=\"swatch\" style=\"background:", colours[seq_len(k)], "\"></span>Cluster ", seq_len(k))
}

#' Base64 encoding of raw bytes
#' @noRd
base64_encode <- function(bytes) {
  if (length(bytes) == 0) return("")
  chars <- c(LETTERS, letters, 0:9, "+", "/")
  pad <- (3 - length(bytes) %% 3) %% 3
  b <- matrix(c(as.integer(bytes), integer(pad)), nrow = 3)
  v <- b[1, ] * 65536L + b[2, ] * 256L + b[3, ]
  out <- chars[rbind(v %/% 262144L, v %/% 4096L %% 64L, v %/% 64L %% 64L, v %% 64L) + 1L]
  if (pad > 0) out[length(out) - seq_len(pad) + 1L] <- "="
  paste(out, collapse = "")
}

#' A figure in the report, from a PNG file
#' @noRd
report_image <- function(file, caption, max_mb = 10) {
  size <- file.size(file)
  if (is.na(size)) return(NULL)
  if (size > max_mb * 1024^2) {
    return(paste0(
      "<p class=\"note\">", html_escape(caption), ": the figure (", format_bytes(size), ") is too large to include. ",
      "Make it with a lower resolution (dpi) to include it.</p>"
    ))
  }
  data <- base64_encode(readBin(file, "raw", size))
  paste0(
    "<figure><img src=\"data:image/png;base64,", data, "\" alt=\"", html_escape(caption), "\">",
    "<figcaption>", html_escape(caption), "</figcaption></figure>"
  )
}

#' A figure in the report, from a ggplot
#' @noRd
report_plot <- function(plot, caption, width, height, dpi = 110) {
  file <- tempfile(fileext = ".png")
  on.exit(unlink(file))
  ggplot2::ggsave(file, plot = plot, width = width, height = height, dpi = dpi)
  report_image(file, caption)
}

#' Days of each tag in each cluster
#' @noRd
report_counts <- function(days, k, colours) {
  tags <- unique(days$tag_ID)
  counts <- table(factor(days$tag_ID, levels = tags), factor(days$cluster, levels = seq_len(k)))
  counts <- unclass(counts)
  if (length(tags) > 1) counts <- rbind(counts, "All tags" = colSums(counts))
  totals <- rowSums(counts)
  cells <- sprintf("%d (%.0f%%)", counts, 100 * counts / pmax(totals, 1))
  df <- data.frame(
    Tag = rownames(counts),
    matrix(cells, nrow = nrow(counts)),
    Days = totals,
    check.names = FALSE
  )
  c(
    "<h2>Days in each cluster</h2>",
    "<p>The number of days of each tag in each cluster, and the percentage of the tag's days.</p>",
    html_table(df, header = c("Tag", cluster_headers(k, colours), "Days"), total = length(tags) > 1)
  )
}

#' Mean of each statistic in each cluster
#' @noRd
report_profiles <- function(days, k, colours) {
  skip <- c("tag_ID", "date_only", "cluster", "distance", "coverage", "lat", "lon", "gps_filled", "unusual", "percentile")
  vars <- names(days)[vapply(days, is.numeric, logical(1)) & !names(days) %in% skip & !grepl("^(dive|moon|thermal|twilight|dvm)_", names(days))]
  if (length(vars) == 0) return(NULL)
  cluster <- factor(days$cluster, levels = seq_len(k))
  means <- vapply(vars, function(v) {
    m <- as.numeric(tapply(days[[v]], cluster, mean, na.rm = TRUE))
    ifelse(is.finite(m), formatC(signif(m, 3), format = "fg", digits = 3), "")
  }, character(k))
  means <- matrix(means, nrow = k)
  df <- data.frame(Statistic = vars, t(means), check.names = FALSE)
  c(
    "<h2>Cluster profiles</h2>",
    paste(
      "<p>The mean of each statistic clustered over the days of each cluster, as in the results table",
      "(the principal components as scores).</p>"
    ),
    html_table(df, header = c("Statistic", cluster_headers(k, colours)))
  )
}

#' Dives of each cluster
#' @noRd
report_dives <- function(summary, k, colours, days = NULL, data_folder = NULL) {
  if (is.null(summary) || sum(summary$dives) == 0) return(NULL)
  fmt <- function(x) ifelse(is.finite(x), formatC(signif(x, 3), format = "fg", digits = 3), "")
  rows <- list(
    "Dives" = format(summary$dives, big.mark = ","),
    "Dives a day" = fmt(summary$dives_per_day),
    "Duration (min)" = fmt(summary$duration_min),
    "Maximum depth (m)" = fmt(summary$max_depth),
    "Bottom phase (fraction of the dive)" = fmt(summary$bottom_fraction),
    "Descent rate (m/s)" = fmt(summary$descent_rate),
    "Ascent rate (m/s)" = fmt(summary$ascent_rate),
    "Surface interval (min)" = fmt(summary$surface_min),
    "Time deeper than the dive threshold (%)" = fmt(summary$time_deep_pct)
  )
  shaped <- !is.null(summary$shaped) && sum(summary$shaped) > 0
  if (shaped) {
    rows <- c(rows, list(
      "Dives with a shape" = format(summary$shaped, big.mark = ","),
      "V-shaped (%)" = fmt(summary$v_pct),
      "U-shaped (%)" = fmt(summary$u_pct),
      "Square (%)" = fmt(summary$square_pct),
      "With wiggles (%)" = fmt(summary$wiggle_pct),
      "Wiggles a dive (mean)" = fmt(summary$wiggles_mean)
    ))
  }
  df <- data.frame(Dives = names(rows), do.call(rbind, rows), check.names = FALSE)
  figure <- if (shaped && !is.null(days) && !is.null(data_folder)) {
    tryCatch(
      report_plot(
        plot_dive_shapes(read_dives(data_folder, unique(days$tag_ID)), results = days),
        "The percentage of the complete dives with a shape in each cluster that are V-shaped, U-shaped and square, with the percentage with wiggles above each bar.",
        7, 4
      ),
      error = function(e) NULL
    )
  }
  c(
    "<h2>Dives in each cluster</h2>",
    paste(
      "<p>The complete dives (see <code>find_dives()</code>) of the days in each cluster: their number, the number a day, ",
      "the median of each measure, and the mean percentage of time deeper than the dive threshold",
      if (shaped) "; and of the dives with enough records for a shape, the percentages V-shaped, U-shaped, square and with wiggles, and the mean number of wiggles" else "",
      ". Dives were not clustered: they describe the clusters found from the wavelet and depth statistics.</p>",
      sep = ""
    ),
    html_table(df, header = c("Dives", cluster_headers(k, colours))),
    figure
  )
}

#' The water column in each cluster, with each tag's profiles by day
#' @noRd
report_thermal <- function(days, data_folder, k, colours, palette) {
  summary <- cluster_thermal_summary(days, k)
  if (is.null(summary) || sum(summary$profiles) == 0) return(NULL)
  unit <- if (!is.null(days$window)) "windows" else "days"
  fmt <- function(x) ifelse(is.finite(x), formatC(signif(x, 3), format = "fg", digits = 3), "")
  deg <- paste0(intToUtf8(176), "C")
  rows <- list(
    format(summary$profiles),
    fmt(summary$mean_temp),
    fmt(summary$ref_temp),
    fmt(summary$deep_temp),
    format(summary$mld_days),
    fmt(summary$mld),
    fmt(summary$thermocline_depth),
    fmt(summary$gradient_max),
    fmt(summary$deepest)
  )
  names(rows) <- c(
    paste0(toupper(substring(unit, 1, 1)), substring(unit, 2), " with a profile"), paste0("Mean temperature experienced (", deg, ")"),
    paste0("Temperature at the reference depth (", deg, ")"), paste0("Temperature at the deepest depth (", deg, ")"),
    paste0(toupper(substring(unit, 1, 1)), substring(unit, 2), " with a mixed layer depth"), "Mixed layer depth (m)",
    "Thermocline depth (m)", paste0("Steepest change (", deg, " per m)"), "Deepest depth of the profile (m)"
  )
  df <- data.frame("Water column" = names(rows), do.call(rbind, rows), check.names = FALSE)
  figures <- lapply(unique(days$tag_ID), function(tag) {
    thermal <- if (!is.null(data_folder)) read_thermal(data_folder, tag)
    if (is.null(thermal) || nrow(thermal$profiles) == 0) return(NULL)
    tryCatch(
      report_plot(
        plot_thermal_structure(thermal, results = days, palette = palette),
        paste0("The water column of tag ", tag, ": the median temperature at each depth on each ", sub("s$", "", unit),
               ", with the mixed layer depth, the thermocline and the cluster of each ", sub("s$", "", unit), " above."),
        9, 4.5
      ),
      error = function(e) NULL
    )
  })
  c(
    "<h2>Water temperature in each cluster</h2>",
    paste0(
      "<p>The water column of the ", unit, " in each cluster, from the temperature profile of each ", sub("s$", "", unit),
      " (see <code>thermal_structure()</code>): the number of ", unit, " with a profile, and the median of each measure. ",
      "The profiles cover only the depths the ", if (length(unique(days$tag_ID)) == 1) "animal" else "animals", " visited, and the ",
      "mixed layer depth is missing where a profile didn't reach the reference depth or leave the mixed layer, or ",
      "passed through its bottom too fast to record. The water column was not clustered: it describes the clusters.</p>"
    ),
    html_table(df, header = c("Water column", cluster_headers(k, colours))),
    unlist(figures)
  )
}

#' The days and tags needed to describe the time budgets
#' @noRd
report_sample_size <- function(days, settings) {
  if (is.null(settings)) return(NULL)
  heading <- "<h2>How many days and tags are needed</h2>"
  needed <- tryCatch(sample_size(days, target = settings$target, seed = 1), error = function(e) e)
  if (inherits(needed, "error")) return(c(heading, paste0("<p>Not measured: ", html_escape(conditionMessage(needed)), "</p>")))
  unit <- if (isTRUE(needed$settings$windowed)) "windows" else "days"
  Unit <- paste0(toupper(substring(unit, 1, 1)), substring(unit, 2))
  s <- needed$summary
  df <- data.frame(
    Tag = s$tag_ID, x = format(s$days),
    y = ifelse(is.na(s$days_needed), "not reached", s$days_needed),
    z = ifelse(is.na(s$days_needed_most), "not reached", s$days_needed_most),
    Clusters = format(s$clusters), check.names = FALSE, stringsAsFactors = FALSE
  )
  names(df)[2:4] <- c(Unit, paste(Unit, "needed on average"), paste(Unit, "needed in 95% of blocks"))
  tn <- needed$tags_needed
  tag_text <- if (!is.null(tn)) {
    paste0(
      "<p>For tags, the mean time budget of ", if (is.na(tn$tags_needed)) "no subset of fewer tags" else paste(tn$tags_needed, "tags"),
      " reached a PSi of ", settings$target, " with all ", tn$tags, " tags' on average",
      if (!is.na(tn$tags_needed_most)) paste0(", and ", tn$tags_needed_most, " in 95% of subsets") else "", ".</p>"
    )
  }
  figures <- c(
    tryCatch(report_plot(plot_sample_size(needed), paste0("The PSi of blocks of consecutive ", unit, " with each tag's whole record."), 7, 4.5), error = function(e) NULL),
    if (!is.null(needed$tags)) tryCatch(report_plot(plot_sample_size(needed, "tags"), "The PSi of subsets of tags with all tags.", 6, 4.5), error = function(e) NULL)
  )
  c(
    heading,
    paste0(
      "<p>How many ", unit, " of a record are needed to describe a tag's time budget, the percentage of its ", unit, " in each cluster ",
      "(see <code>sample_size()</code>): every block of consecutive ", unit, " was compared with the whole record by the proportional ",
      "similarity index (PSi; Bolnick et al. 2002; 1 for the same time budget), and the shortest block whose mean PSi, and whose 5% ",
      "quantile, reached ", settings$target, " found. The comparison is with the records in hand: where the ", unit, " needed are close ",
      "to the length of a record, longer records would probably have changed its time budget.</p>"
    ),
    html_table(df),
    tag_text,
    figures
  )
}

#' A check of the clusters with a hidden Markov model
#' @noRd
report_hmm <- function(kmeans_result, kmeans_data, k, colours, palette) {
  if ("window" %in% names(kmeans_data) && !all(is.na(kmeans_data$window))) return(NULL)
  heading <- "<h2>Check with a hidden Markov model</h2>"
  check <- tryCatch(hmm_check(kmeans_result, kmeans_data), error = function(e) e)
  if (inherits(check, "error")) return(c(heading, paste0("<p>Not made: ", html_escape(conditionMessage(check)), "</p>")))
  s <- check$summary
  cl <- check$clusters
  fmt <- function(x, d = 2) ifelse(is.finite(x), formatC(x, format = "f", digits = d), "")
  rows <- list(
    format(cl$days), fmt(cl$agree, 0), format(cl$state_days), fmt(cl$stay_kmeans), fmt(cl$stay_hmm), fmt(cl$duration_hmm, 1)
  )
  names(rows) <- c(
    "Days", "Days in its state (%)", "Days in the state", "Chance the next day is the same (clusters)",
    "Chance the next day is the same (HMM)", "Mean days in the state (HMM)"
  )
  df <- data.frame(" " = names(rows), do.call(rbind, rows), check.names = FALSE)
  n_tags <- s$tags
  figures <- c(
    tryCatch(report_plot(plot_hmm_check(check, palette = palette), "Each day's k-means cluster and HMM state.", 9, 1.6 + 1.2 * n_tags), error = function(e) NULL),
    tryCatch(report_plot(plot_hmm_check(check, "agreement", palette), "The percentage of each cluster's days in each HMM state.", 6, 5.5), error = function(e) NULL)
  )
  c(
    heading,
    paste0(
      "<p>K-means treats each day on its own. A hidden Markov model (see <code>hmm_check()</code>; Langrock et al. 2012) with as many ",
      "states as clusters allows for each day's behaviour depending on the day before. Fitted to the principal components of the ",
      "data clustered that explain ", round(100 * s$variance), "% of their variance (", s$components, " components), from the clusters, its ",
      "states agreed with the clusters on ", round(s$agree), "% of ", s$days, " days (adjusted Rand index ", fmt(s$adjusted_rand),
      ", 1 for the same groups of days). The Bayesian information criterion ", if (s$bic_hmm < s$bic_mixture) "favoured" else "did not favour",
      " the model with dependence between days over the same states without it (", fmt(s$bic_hmm, 1), " against ", fmt(s$bic_mixture, 1),
      ", lower is better)", if (s$bic_hmm < s$bic_mixture) ": the behaviours persist from day to day more than chance." else ".",
      if (!isTRUE(s$converged)) " The model hadn't converged." else "",
      " Where the two differ, neither is necessarily right: the HMM uses the days either side.</p>"
    ),
    html_table(df, header = c(" ", cluster_headers(k, colours))),
    figures
  )
}

#' Temperature preference of the tags with a water column, by tag and by
#' cluster
#' @noRd
report_preference <- function(days, data_folder, settings) {
  if (is.null(settings) || is.null(data_folder)) return(NULL)
  thermal <- lapply(unique(days$tag_ID), function(tag) read_thermal(data_folder, tag))
  thermal <- thermal[!vapply(thermal, function(x) is.null(x) || nrow(x$profiles) == 0, logical(1))]
  if (length(thermal) == 0) return(NULL)
  heading <- "<h2>Temperature preference</h2>"
  by_tag <- tryCatch(temperature_preference(thermal, class_width = settings$class_width, seed = 1), error = function(e) e)
  if (inherits(by_tag, "error")) return(c(heading, paste0("<p>Not measured: ", html_escape(conditionMessage(by_tag)), "</p>")))
  by_cluster <- tryCatch(temperature_preference(thermal, results = days, by = "cluster", class_width = settings$class_width, seed = 1), error = function(e) NULL)
  unit <- if (!is.null(days$window)) "window" else "day"
  deg <- paste0(intToUtf8(176), "C")
  fmt <- function(x, d = 2) ifelse(is.finite(x), formatC(x, format = "f", digits = d), "")
  s <- by_tag$selection
  overall <- if (length(thermal) > 1) "All tags" else s$group[1]
  s <- s[s$group == overall, , drop = FALSE]
  df <- data.frame(
    Temperature = paste(s$temperature, deg), `Water available (%)` = fmt(s$available, 1), `Time (%)` = fmt(s$used, 1),
    `Selection ratio` = fmt(s$ratio), `Interval` = ifelse(is.finite(s$lower), paste(fmt(s$lower), "to", fmt(s$upper)), ""),
    Preference = ifelse(is.na(s$preference), "", ifelse(s$preference == "none", "no preference", s$preference)),
    check.names = FALSE, stringsAsFactors = FALSE
  )
  n_groups <- nrow(by_tag$groups)
  figure_tag <- tryCatch(
    report_plot(
      plot_temperature_preference(by_tag),
      paste0("The selection ratio of each temperature class, ", if (n_groups > 1) "for each tag and all tags together" else "for the tag", ", with its interval."),
      min(10, 3 + 3.5 * min(n_groups, 3)), 3 + 2.6 * ceiling(n_groups / 3)
    ),
    error = function(e) NULL
  )
  figure_cluster <- if (!is.null(by_cluster)) {
    n <- nrow(by_cluster$groups)
    tryCatch(
      report_plot(
        plot_temperature_preference(by_cluster),
        paste0("The selection ratio of each temperature class for the ", unit, "s of each cluster, all tags together."),
        min(10, 3 + 3.5 * min(n, 3)), 3 + 2.6 * ceiling(n / 3)
      ),
      error = function(e) NULL
    )
  }
  c(
    heading,
    paste0(
      "<p>Whether the ", if (length(thermal) == 1) "animal" else "animals", " spent more or less time at each temperature than the water ",
      "column it moved through offered (see <code>temperature_preference()</code>): Manly's selection ratio (Manly et al. 2002) is each ",
      format(settings$class_width), "-degree class's share of the time divided by its share of the water available, the depth bins from the ",
      "shallowest to the deepest reached each ", unit, ". Above 1, more time at that temperature than it offered. A class is selected or ",
      "avoided where its ", round(100 * by_tag$settings$coverage, 1), "% interval, from resampling ", unit, "s, is above or below 1. ",
      "The water available is only what was reached, and time at a temperature is also time at a depth.</p>"
    ),
    if (length(thermal) > 1) paste0("<p>All tags together (", by_tag$groups$tags[by_tag$groups$group == "All tags"], " tags):</p>"),
    html_table(df),
    figure_tag,
    figure_cluster
  )
}

#' Dawn and dusk in each cluster, with the depth around them
#' @noRd
report_twilight <- function(days, data_folder, k, colours, palette) {
  summary <- cluster_twilight_summary(days, k)
  if (is.null(summary) || sum(summary$with_twilight) == 0) return(NULL)
  fmt <- function(x) ifelse(is.finite(x), formatC(signif(x, 3), format = "fg", digits = 3), "")
  fmt_pct <- function(x) ifelse(is.finite(x), formatC(x, format = "f", digits = 0), "")
  rows <- list(
    "Days with dawn and dusk" = format(summary$with_twilight),
    "Depth at night (m)" = fmt(summary$night_depth),
    "Depth at dawn (m)" = fmt(summary$dawn_depth),
    "Depth in the day (m)" = fmt(summary$day_depth),
    "Depth at dusk (m)" = fmt(summary$dusk_depth),
    "Change across dawn (m)" = fmt(summary$dawn_change),
    "Change across dusk (m)" = fmt(summary$dusk_change),
    "Dawns timed" = format(summary$dawn_timed),
    "Timing at dawn (min from sunrise)" = fmt(summary$dawn_time),
    "Dusks timed" = format(summary$dusk_timed),
    "Timing at dusk (min from sunset)" = fmt(summary$dusk_time),
    "Days with a migration type" = format(summary$dvm_typed),
    "Normal migration (% of days)" = fmt_pct(summary$dvm_normal),
    "Reverse migration (% of days)" = fmt_pct(summary$dvm_reverse),
    "No migration (% of days)" = fmt_pct(summary$dvm_none),
    "Day minus night depth (m)" = fmt(summary$dvm_difference)
  )
  if (sum(summary$dvm_typed) == 0) rows <- rows[!grepl("migration|Day minus", names(rows))]
  df <- data.frame("Dawn and dusk" = names(rows), do.call(rbind, rows), check.names = FALSE)
  twilight <- lapply(unique(days$tag_ID), function(tag) if (!is.null(data_folder)) read_twilight(data_folder, tag))
  twilight <- twilight[!vapply(twilight, is.null, logical(1))]
  figure <- if (length(twilight) > 0) {
    tryCatch(
      report_plot(
        plot_twilight(twilight, results = days, palette = palette),
        "The median depth around sunrise and sunset of the days in each cluster, with the median length of dawn and dusk shaded.",
        9, 4
      ),
      error = function(e) NULL
    )
  }
  dvm_figure <- if (length(twilight) > 0 && sum(summary$dvm_typed) > 0) {
    tryCatch(
      report_plot(
        plot_dvm(twilight, results = days),
        "The percentage of the days in each cluster with a normal (deeper by day), reverse (deeper by night) or no diel vertical migration.",
        max(5, 2 + 1.1 * k), 4.5
      ),
      error = function(e) NULL
    )
  }
  c(
    "<h2>Dawn and dusk in each cluster</h2>",
    paste(
      "<p>The median over the days in each cluster (see <code>twilight_stats()</code>) of the mean depth at night, at dawn, in",
      "the day and at dusk, of the change in depth across dawn and dusk (positive deeper), and of its timing, where the",
      "change was large enough to time (negative before sunrise or sunset). Dawn and dusk were not clustered: they",
      "describe the clusters.",
      if (sum(summary$dvm_typed) > 0) {
        paste(
          "Each day's diel vertical migration compares its mean depths in short bins (an hour by default) in the day with those at night, leaving out",
          "dawn and dusk: normal if deeper by day, reverse if deeper by night, and the median difference (positive deeper by day)."
        )
      },
      "</p>"
    ),
    html_table(df, header = c("Dawn and dusk", cluster_headers(k, colours))),
    figure,
    dvm_figure
  )
}

#' The moon in each cluster
#' @noRd
report_moon <- function(days, k, colours, palette) {
  summary <- cluster_moon_summary(days, k)
  if (is.null(summary) || sum(summary$counts) == 0) return(NULL)
  windowed <- !is.null(days$window)
  unit <- if (windowed) "windows" else "days"
  counts <- summary$counts
  totals <- colSums(counts)
  cells <- matrix(sprintf("%d (%.0f%%)", counts, 100 * counts / rep(pmax(totals, 1), each = nrow(counts))), nrow = nrow(counts))
  fmt <- function(x, digits) ifelse(is.finite(x), formatC(x, format = "f", digits = digits), "")
  df <- data.frame(Moon = c(rownames(counts), "Mean illumination (fraction lit)"), rbind(cells, fmt(summary$illumination, 2)), check.names = FALSE)
  if (!is.null(summary$up)) df <- rbind(df, stats::setNames(data.frame("Mean night with the moon up (%)", t(fmt(summary$up, 0))), names(df)))
  plot <- tryCatch(
    report_plot(plot_cluster_moon(days, palette), paste0("The percentage of ", unit, " of each moon phase in each cluster."), width = 7, height = 4),
    error = function(e) NULL
  )
  c(
    "<h2>The moon in each cluster</h2>",
    paste0(
      "<p>The ", unit, " of each cluster in each phase of the moon at their middle, and the percentage of the cluster's ", unit, ", ",
      "with the mean fraction of the moon lit",
      if (!is.null(summary$up)) " and, from GPS positions, the mean percentage of the night when the moon was up",
      " (see <code>moon_by_day()</code>). The moon was not clustered: it describes the clusters.</p>"
    ),
    html_table(df, header = c("Moon", cluster_headers(k, colours))),
    plot
  )
}

#' How the clusters follow each other
#' @noRd
report_sequences <- function(days, data_folder, k, colours, palette) {
  s <- tryCatch(cluster_sequences(days, data_folder = data_folder, k = k), error = function(e) NULL)
  if (is.null(s) || sum(s$transitions) == 0) return(NULL)
  unit <- if (s$settings$windowed) "window" else "day"
  p <- s$persistence
  fmt <- function(x, digits = 2) ifelse(is.finite(x), formatC(x, format = "f", digits = digits), "")
  rows <- list(
    format(p[[if (s$settings$windowed) "windows" else "days"]]),
    format(p$runs),
    format(p$complete_runs),
    fmt(p$mean_run, 1),
    fmt(p$median_run, 1),
    ifelse(is.finite(p$longest_run), format(p$longest_run), ""),
    fmt(p$stay),
    fmt(p$stay_expected)
  )
  names(rows) <- c(
    paste0(toupper(substring(unit, 1, 1)), substring(unit, 2), "s"), "Runs", "Complete runs", paste0("Mean complete run (", unit, "s)"),
    paste0("Median complete run (", unit, "s)"), paste0("Longest run (", unit, "s)"),
    paste("Chance of the same cluster the next", unit), paste0("Expected if ", unit, "s were independent")
  )
  persistence <- data.frame(Persistence = names(rows), do.call(rbind, rows), check.names = FALSE)
  probs <- data.frame(From = paste("Cluster", seq_len(k)), matrix(fmt(s$probabilities), nrow = k), check.names = FALSE)
  figure <- function(type, caption, width, height) {
    tryCatch(report_plot(plot_cluster_sequences(s, type, palette), caption, width = width, height = height), error = function(e) NULL)
  }
  c(
    "<h2>How the clusters follow each other</h2>",
    paste0(
      "<p>Runs of consecutive ", unit, "s in the same cluster, and the chance of the same cluster on the next ", unit,
      " compared with that expected if ", unit, "s were independent: more often than expected, the behaviour persists ",
      "(see <code>cluster_sequences()</code>). Runs at the ends of a record, or next to a ", unit, " without a cluster, ",
      "may have been longer, so the mean and median are of complete runs.</p>"
    ),
    html_table(persistence, header = c("Persistence", cluster_headers(k, colours))),
    paste0("<p>The chance of each cluster (columns) on the ", unit, " after each cluster (rows), from ", sum(s$transitions), " pairs of consecutive ", unit, "s.</p>"),
    html_table(probs, header = c("From", cluster_headers(k, colours))),
    figure("transitions", paste0("The chance of each cluster on the next ", unit, ", with the number of times in brackets."), 5.5, 4.5),
    if (length(unique(s$months$month)) > 1) figure("months", paste0("The percentage of ", unit, "s in each cluster in each month."), 7, 4)
  )
}

#' Consistency between individuals: each tag's days in each cluster and its
#' PSi, IS and Cramer's V, and the repeatability of the daily statistics
#' @noRd
report_consistency <- function(days, data_folder, k, colours, palette) {
  if (length(unique(days$tag_ID)) < 2) return(NULL)
  ic <- tryCatch(individual_consistency(days, data_folder = data_folder, k = k, seed = 1), error = function(e) e)
  heading <- "<h2>Consistency between individuals</h2>"
  if (inherits(ic, "error")) return(c(heading, paste0("<p>Not measured: ", html_escape(conditionMessage(ic)), "</p>")))
  unit <- if (ic$settings$windowed) "windows" else "days"
  fmt <- function(x, digits = 2) ifelse(is.finite(x), formatC(x, format = "f", digits = digits), "")
  pval <- function(p) vapply(p, format_p, character(1))
  t <- ic$tags
  tag_df <- data.frame(Tag = t$tag_ID, Days = format(t$days), check.names = FALSE, stringsAsFactors = FALSE)
  for (j in seq_len(k)) tag_df[[paste("Cluster", j)]] <- fmt(t[[paste0("cluster_", j)]], 0)
  tag_df$PSi <- fmt(t$psi)
  tag_df$`Expected by chance` <- fmt(t$psi_expected)
  tag_df$p <- pval(t$psi_p)
  names(tag_df)[2] <- if (ic$settings$windowed) "Windows" else "Days"
  s <- ic$summary
  summary_text <- paste0(
    "<p>IS, the mean PSi, was ", fmt(s$is), " (", fmt(s$is_expected), " expected by chance, p = ", html_escape(format_p(s$is_p)),
    "), and Cram&eacute;r's V ", fmt(s$cramers_v), " (", fmt(s$cramers_v_expected), " expected by chance, p = ",
    html_escape(format_p(s$cramers_v_p)), "), from ", s$tags, " tags and ", s$days, " ", unit, ".",
    if (length(ic$left_out) > 0) paste0(" Left out with fewer than ", ic$settings$min_days, " ", unit, ": ", html_escape(and_list(ic$left_out)), ".") else "",
    "</p>"
  )
  r <- ic$repeatability
  rep_table <- if (nrow(r) > 0) {
    c(
      paste0(
        "<p>The repeatability of daily statistics: the share of their variance between tags rather than between ", unit,
        " of the same tag (0 when the tags don't differ, 1 when each tag's ", unit, " are all alike), with its 95% confidence ",
        "interval from resampling the tags where there are at least 5.</p>"
      ),
      html_table(data.frame(
        Statistic = r$variable, Tags = format(r$tags), Days = format(r$days), Repeatability = fmt(r$r),
        `95% interval` = ifelse(is.finite(r$r_lower), paste(fmt(r$r_lower), "to", fmt(r$r_upper)), ""),
        check.names = FALSE
      ))
    )
  }
  figure <- tryCatch(
    report_plot(
      plot_individual_consistency(ic, palette),
      paste0("The percentage of each tag's ", unit, " in each cluster, and of all tags together, with each tag's PSi above its bar."),
      max(5, 1.2 + 0.6 * (nrow(t) + 1)), 4.5
    ),
    error = function(e) NULL
  )
  c(
    heading,
    paste0(
      "<p>Whether the animals use the clusters alike (see <code>individual_consistency()</code>). Each tag's proportional ",
      "similarity index (PSi; Bolnick et al. 2002) is 1 if it uses the clusters as all tags together do, and lower the more it ",
      "specialises. Each is compared with simulations in which each tag keeps its number of ", unit, " and ",
      if (ic$settings$null == "markov") paste0("behaviours last about as long as in the records, so a low p shows a difference that long runs of ", unit, " alone don't explain.") else paste0("each of its ", unit, " is drawn independently."),
      "</p>"
    ),
    html_table(tag_df, header = c("Tag", names(tag_df)[2], cluster_headers(k, colours), "PSi", "Expected by chance", "p")),
    summary_text,
    figure,
    rep_table
  )
}

#' Change points in each tag's behaviour, for days
#' @noRd
report_change_points <- function(days, k, palette, settings) {
  if (is.null(settings) || ("window" %in% names(days) && !all(is.na(days$window)))) return(NULL)
  heading <- "<h2>Change points</h2>"
  cp <- tryCatch(change_points(days, penalty = settings$penalty, min_days = settings$min_days), error = function(e) e)
  if (inherits(cp, "error")) return(c(heading, paste0("<p>Not found: ", html_escape(conditionMessage(cp)), "</p>")))
  ch <- cp$changes
  tags <- unique(cp$days$tag_ID)
  fmt <- function(x) formatC(signif(x, 3), format = "fg", digits = 3)
  n_by_tag <- table(factor(ch$tag_ID, levels = tags))
  intro <- paste0(
    "<p>The days on which each tag's daily statistics shifted to a new level and stayed there, such as the start of a ",
    "migration or a change of habitat (see <code>change_points()</code>): changes in the mean of ", html_escape(and_list(cp$settings$variables)),
    ", each scaled by its day-to-day noise, found by PELT (Killick et al. 2012), with segments of at least ", cp$settings$min_days,
    " days. ", nrow(ch), if (nrow(ch) == 1) " change" else " changes", " in ", length(tags), if (length(tags) == 1) " tag" else " tags",
    if (length(cp$settings$short) > 0) paste0("; too short for a change (fewer than ", 2 * cp$settings$min_days, " days): ", html_escape(and_list(cp$settings$short))) else "",
    ". A change is a shift in the average of the statistics, not of the cluster: it shows when the mix of behaviours changed.</p>"
  )
  table <- if (nrow(ch) > 0) {
    df <- data.frame(
      Tag = ch$tag_ID, `First day` = format(ch$date), `Days before` = format(ch$days_before), `Days after` = format(ch$days_after),
      `Largest shift` = ch$variable, Before = fmt(ch$before), After = fmt(ch$after),
      check.names = FALSE, stringsAsFactors = FALSE
    )
    if (k > 0 && "cluster_before" %in% names(ch)) {
      df$`Main cluster before` <- ifelse(is.na(ch$cluster_before), "", ch$cluster_before)
      df$`Main cluster after` <- ifelse(is.na(ch$cluster_after), "", ch$cluster_after)
    }
    html_table(df)
  }
  figures <- unlist(lapply(tags, function(tag) {
    tryCatch(
      report_plot(
        plot_change_points(cp, tag = tag, palette = palette),
        paste0("Tag ", html_escape(tag), ": the daily statistics, with each segment's mean and a dashed line at each change."),
        8, 1.3 + 1.1 * length(cp$settings$variables)
      ),
      error = function(e) NULL
    )
  }))
  c(heading, intro, table, figures)
}

#' Differences between groups of tags, for each grouping in tag_groups.csv
#' @noRd
report_groups <- function(days, data_folder, k, colours, palette) {
  tag_groups <- read_tag_groups(data_folder, unique(as.character(days$tag_ID)))
  if (is.null(tag_groups)) return(NULL)
  fmt <- function(x, digits = 2) ifelse(is.finite(x), formatC(x, format = "f", digits = digits), "")
  pval <- function(p) vapply(p, function(x) if (is.na(x)) "" else format_p(x), character(1))
  windowed <- "window" %in% names(days) && !all(is.na(days$window))
  unit <- if (windowed) "windows" else "days"
  sections <- lapply(attr(tag_groups, "groupings"), function(by) {
    heading <- paste0("<h3>By ", html_escape(by), "</h3>")
    cg <- tryCatch(compare_groups(days, tag_groups, by = by, k = k, seed = 1), error = function(e) e)
    if (inherits(cg, "error")) return(c(heading, paste0("<p>Not tested: ", html_escape(conditionMessage(cg)), "</p>")))
    g <- cg$groups
    variables <- cg$settings$variables
    group_df <- data.frame(Group = g$group, Tags = format(g$tags), Days = format(g$days), check.names = FALSE, stringsAsFactors = FALSE)
    for (j in seq_len(k)) group_df[[paste("Cluster", j)]] <- fmt(g[[paste0("cluster_", j)]], 0)
    for (v in variables) group_df[[v]] <- fmt(g[[v]])
    t <- cg$tests
    test_df <- data.frame(
      Test = ifelse(t$test == "clusters", "Use of the clusters (PERMANOVA)", t$test), Tags = format(t$tags),
      `Pseudo-F or F` = ifelse(is.na(t$statistic), "", vapply(t$statistic, format_f, character(1))), R2 = fmt(t$r2), p = pval(t$p), `Smallest possible p` = pval(t$min_p),
      check.names = FALSE, stringsAsFactors = FALSE
    )
    left <- cg$left_out
    figure <- function(type, caption, width, height) {
      tryCatch(report_plot(plot_compare_groups(cg, type, palette), caption, width, height), error = function(e) NULL)
    }
    c(
      heading,
      html_table(group_df, header = c("Group", "Tags", if (windowed) "Windows" else "Days", cluster_headers(k, colours), html_escape(variables))),
      paste0(
        "<p>The percentage of ", unit, " in each cluster and the daily statistics are the means of each group's tags.",
        if (nrow(left) > 0) paste0(" Left out: ", html_escape(and_list(paste0(left$tag_ID, " (", left$reason, ")"))), ".") else "",
        "</p>"
      ),
      html_table(test_df, header = c("Test", "Tags", "Pseudo-F or F", "R&sup2;", "p", "Smallest possible p")),
      figure("clusters", paste0("The mean percentage of the ", unit, " of each group's tags in each cluster."), max(5, 2 + 1.2 * nrow(g)), 4.5),
      if (length(variables) > 0) figure("statistics", "Each tag's mean of the daily statistics, with the mean of each group's tags.", 8, 5.5)
    )
  })
  c(
    "<h2>Differences between groups</h2>",
    paste0(
      "<p>Whether the groups of tags in <code>tag_groups.csv</code> differ (see <code>compare_groups()</code>), with each tag ",
      "as the unit, as ", unit, " of the same animal aren't independent. The use of the clusters is compared by PERMANOVA on the ",
      "Bray-Curtis dissimilarities between the tags' percentages of ", unit, " in each cluster, and each daily statistic by a ",
      "one-way analysis of variance of the tags' means. R&sup2; is the share of the variation between groups. The p-values come from ",
      "dividing the tags into groups of the same sizes in other ways, so with few tags p can't be small, however different the ",
      "groups: the smallest p each test could give is shown.</p>"
    ),
    unlist(sections)
  )
}

#' Cluster stability table
#' @noRd
report_stability <- function(stability, colours) {
  st <- stability$clusters
  pm <- intToUtf8(177) # plus-minus sign
  s <- stability$settings
  fmt <- function(m, sd) paste0(format(round(m, 2), nsmall = 2), " ", pm, " ", format(round(sd, 2), nsmall = 2))
  df <- data.frame(
    Cluster = paste("Cluster", st$cluster),
    `Mean F1` = fmt(st$f1_mean, st$f1_sd),
    `Mean Jaccard` = fmt(st$jaccard_mean, st$jaccard_sd),
    check.names = FALSE
  )
  header <- c("Cluster", paste0("Mean F1 (", pm, " SD)"), paste0("Mean Jaccard (", pm, " SD)"))
  c(
    "<h2>Cluster stability</h2>",
    paste0(
      "<p>K-means was repeated on ", s$n_resamples, " random subsets of ", round(100 * s$fraction),
      "% of the days and each cluster matched to the clusters of all the days. Mean Jaccard similarities above 0.75 ",
      "suggest a stable cluster, and below 0.5 one that dissolves (Hennig 2007). Mean accuracy ",
      format(round(stability$overall[["accuracy"]], 2), nsmall = 2), ", mean adjusted Rand index ",
      format(round(stability$overall[["adjusted_rand"]], 2), nsmall = 2), ".</p>"
    ),
    html_table(df, header = html_escape(header))
  )
}

#' The report's figures
#' @noRd
report_figures <- function(figures, data_folder, group, tags, kmeans_result, k, stability, palette) {
  out <- character()
  note <- function(text) paste0("<p class=\"note\">", html_escape(text), "</p>")
  # A figure that fails is left out with a note, not the whole report
  try_figure <- function(expr, what) {
    tryCatch(expr, error = function(e) note(paste0(what, " couldn't be drawn: ", conditionMessage(e))))
  }

  if ("tdr" %in% figures) {
    out <- c(out, "<h3>Depth record by cluster</h3>")
    for (tag in tags) {
      archive_file <- file.path(data_folder, tag, "archive_days.rds")
      if (!file.exists(archive_file)) {
        out <- c(out, note(paste("No imported record found for tag", tag)))
        next
      }
      out <- c(out, try_figure({
        info <- archive_summary(archive_file)
        axis <- default_depth_axis(info$max_depth)
        plot <- plot_cluster_TDR(
          tag_ID = tag, data_folder = data_folder, kmeans_result = kmeans_result, every_nth = 1, minmax_bins = 2000,
          Y_lim = c(0, axis[["max"]], axis[["step"]]), date_breaks = default_date_breaks(as.numeric(diff(info$dates)) + 1),
          palette = palette
        )
        report_plot(plot, paste("Depth record of tag", tag, "with each day coloured by its cluster"), 11, 5)
      }, paste("The depth record of tag", tag)))
    }
  }

  if ("days" %in% figures) {
    folders <- file.path(data_folder, group, paste0("6_Cluster-plots.K=", k, c("", "_shaded")))
    facet <- file.path(folders, "Cluster_facet.png")
    facet <- facet[file.exists(facet)]
    out <- c(out, "<h3>Example days of each cluster</h3>", if (length(facet) > 0) {
      report_image(facet[1], "The most typical days of each cluster: those nearest the cluster's centre")
    } else {
      note("No example day figures found. Make them with plot_clusters() (step 7 in the app) to include them.")
    })
  }

  if ("stability" %in% figures && !is.null(stability)) {
    out <- c(out, "<h3>Cluster stability</h3>", try_figure(
      report_plot(plot_stability(stability, palette), "F1 score of each cluster in each resample", 8, 4.5),
      "The stability plot"
    ))
  }

  if ("wavelets" %in% figures) {
    spectra <- file.path(data_folder, tags, "2_Wavelet_Figures", paste0(tags, "_wavelet_spectrum_no.p.png"))
    if (any(file.exists(spectra))) {
      out <- c(out, "<h3>Wavelet power spectra</h3>")
      for (i in which(file.exists(spectra))) {
        out <- c(out, report_image(spectra[i], paste("Wavelet power spectrum of tag", tags[i])))
      }
    }
  }

  if (length(out) == 0) return(NULL)
  c("<h2>Figures</h2>", out)
}

#' The methods text and references
#' @noRd
report_methods <- function(methods) {
  parts <- strsplit(methods, "\n\nReferences\n", fixed = TRUE)[[1]]
  refs <- if (length(parts) > 1) strsplit(trimws(parts[2]), "\n", fixed = TRUE)[[1]] else character()
  c(
    "<h2>Methods</h2>",
    "<p class=\"note\">Written from the settings saved by each step. Check and edit it before use.</p>",
    paste0("<div class=\"methods\"><p>", html_escape(trimws(parts[1])), "</p></div>"),
    if (length(refs) > 0) c("<h3>References</h3>", paste0("<div class=\"refs\">", paste0("<p>", html_escape(refs), "</p>", collapse = ""), "</div>"))
  )
}

#' Each day's cluster, folded away
#' @noRd
report_days <- function(days, kmeans_result) {
  df <- data.frame(
    Tag = days$tag_ID,
    Date = format(days$date_only),
    Cluster = days$cluster,
    `Distance from centre` = if (all(is.na(days$distance))) NA else formatC(days$distance, format = "f", digits = 2),
    check.names = FALSE
  )
  # Days split into windows (see import_tag_data()'s window)
  windowed <- !is.null(days$window)
  if (windowed) df <- cbind(df[1:2], Window = days$window, df[-(1:2)])
  if (!is.null(days$coverage)) df$`Real records (%)` <- round(days$coverage)
  # Days classified with a saved model farther from their centre than any of the model's days
  unusual <- kmeans_result$days$unusual
  if (!is.null(unusual) && length(unusual) == nrow(df)) df$Unusual <- ifelse(unusual, "Yes", "")
  c(
    "<h2>Days</h2>",
    paste0(
      "<details><summary>Show the cluster of each of the ", nrow(df), if (windowed) " windows" else " days", "</summary>",
      html_table(df), "</details>"
    )
  )
}
