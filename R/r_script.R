#' Write an R script of the analysis
#'
#' `r_script` writes the FishDiveR code that repeats an analysis, with the
#' settings each step saved in the tags' output folders: the same settings
#' [methods_text()] describes. Use it to repeat an analysis made in the app
#' ([run_app()]), to share with a paper so that readers and reviewers can
#' repeat it, or as a start for scripting, e.g. to change a setting for every
#' tag.
#'
#' The script is commented for readers who don't know FishDiveR: a header says
#' what the analysis does and how to run the script, and each step says what
#' it does and what its settings mean. File paths are written relative to one
#' folder of the tags' original files, set at the top, so the script runs on
#' another computer by changing that line and the results folder. It checks
#' the FishDiveR version, makes the main figures with FishDiveR's default
#' settings (figures' settings aren't saved), and ends with [utils::sessionInfo()].
#' Steps not run yet are left out.
#'
#' Settings that a step didn't save, e.g. from results made before FishDiveR
#' 1.4.0, are marked in the script with "CHECK" for you to fill in.
#'
#' @inheritParams methods_text
#' @param GPS Optional. GPS file paths named by tag ID, for local solar time
#'   and diel statistics. Defaults to those in the project's
#'   'tag_metadata.csv', if any.
#' @param output Logical. If TRUE, the script is saved as 'FishDiveR_script.R'
#'   in the folder of the tags' PCA and k-means results ('Combined_tags' for
#'   more than one tag). Defaults to FALSE.
#'
#' @returns The script, as a character string.
#'
#' @export
#'
#' @examples
#' filepath <- system.file("extdata", package = "FishDiveR")
#' cat(r_script(filepath, "data"))
r_script <- function(data_folder, tag_vector, kmeans_result = NULL, seed = NULL, GPS = NULL, output = FALSE) {
  if (!is.character(tag_vector) || length(tag_vector) == 0) stop("tag_vector must be a character vector of tag IDs.")
  group <- if (length(tag_vector) > 1) "Combined_tags" else tag_vector
  read_if <- function(...) {
    file <- file.path(...)
    if (file.exists(file)) readRDS(file) else NULL
  }
  if (is.null(GPS)) {
    meta_file <- file.path(data_folder, "tag_metadata.csv")
    if (file.exists(meta_file)) {
      meta <- utils::read.csv(meta_file, colClasses = "character")
      if ("GPS" %in% names(meta)) GPS <- stats::setNames(meta$GPS, meta$tag_ID)
    }
  }
  gps_of <- function(tag) {
    path <- if (tag %in% names(GPS)) GPS[[tag]] else NA
    if (length(path) != 1 || is.na(path) || !nzchar(path)) NULL else slashes(path)
  }
  known <- function(x) !is.null(x) && length(x) == 1 && !is.na(x)

  # Each tag's saved settings
  settings <- lapply(stats::setNames(tag_vector, tag_vector), function(tag) {
    list(
      import = read_if(data_folder, tag, "import_settings.rds"),
      wavelet = read_if(data_folder, tag, "1_Wavelets", "wavelet_meta.rds"),
      wave_stats = read_if(data_folder, tag, "3_Stats", "wavelet_stats_settings.rds"),
      depth = read_if(data_folder, tag, "3_Stats", "depth_stats_settings.rds")
    )
  })

  # The tags' original files are written relative to their common folder
  raw_files <- unlist(lapply(tag_vector, function(tag) {
    c(if (is.character(settings[[tag]]$import$archive)) settings[[tag]]$import$archive, gps_of(tag))
  }))
  raw_data <- common_folder(raw_files)
  raw_path <- function(path) {
    path <- slashes(path)
    if (!is.null(raw_data) && startsWith(path, paste0(raw_data, "/"))) {
      script_code(paste0("file.path(raw_data, ", deparse(substring(path, nchar(raw_data) + 2)), ")"))
    } else {
      path
    }
  }

  version <- as.character(utils::packageVersion("FishDiveR"))
  release <- grepl("^[0-9]+\\.[0-9]+\\.[0-9]+$", version)
  tag_names <- and_list(tag_vector)

  lines <- c(
    "# ==============================================================================",
    script_comment("FishDiveR analysis of ", if (length(tag_vector) > 1) "tags " else "tag ", tag_names),
    "# ==============================================================================",
    "#",
    script_comment(
      "This script repeats an analysis of animal diving behaviour with the FishDiveR R package ",
      "(Beale et al. 2026, Movement Ecology 14: 8, https://doi.org/10.1186/s40462-025-00622-w), ",
      "with the settings each step used. It was written by FishDiveR's r_script() on ", format(Sys.Date()),
      " with FishDiveR ", version, ", from the settings saved with the results."
    ),
    "#",
    "# What it does:",
    script_comment(
      "1. Imports each tag's depth record: whole days between deployment and release, on a regular time grid.",
      indent = 3
    ),
    script_comment(
      "2. Calculates a continuous wavelet transform of each record, which shows how strongly depth ",
      "varies at each period, e.g. dives every few minutes or a daily vertical migration.",
      indent = 3
    ),
    script_comment(
      "3. Summarises each day of each tag with wavelet statistics (at each period) and depth statistics.",
      indent = 3
    ),
    script_comment(
      "4. Reduces the wavelet statistics of all days to a few principal components (PCA).",
      indent = 3
    ),
    script_comment(
      "5. Groups the days into clusters of similar behaviour with k-means, from the principal components ",
      "and depth statistics, and tests how stable the clusters are.",
      indent = 3
    ),
    script_comment(
      "6. Writes a table of each day's cluster and statistics, a methods paragraph, and figures.",
      indent = 3
    ),
    "#",
    "# To run it:",
    script_comment(
      "1. Install R and FishDiveR ", version,
      if (release) paste0(" (see the version check below).") else ".",
      indent = 3
    ),
    script_comment(
      "2. Set raw_data to the folder of the tags' original files and project to a folder for the results ",
      "(both under 'Folders' below).",
      indent = 3
    ),
    script_comment(
      "3. Run the whole script, e.g. with source(). The wavelet step of long, finely sampled records ",
      "can take minutes and several GB of memory per tag.",
      indent = 3
    ),
    "#",
    script_comment(
      "Each function's help page explains its settings in full, e.g. ?create_wavelet. ",
      "Settings that weren't saved with the results are marked CHECK, to fill in before running."
    ),
    "",
    "library(FishDiveR)",
    "",
    "## FishDiveR version ----",
    "",
    script_comment("Results can differ between FishDiveR versions (see its NEWS), so check this is the version the script was written with."),
    if (release) {
      c(
        "# To install it:",
        paste0("# remotes::install_github(\"calvinsbeale/FishDiveR@v", version, "\")")
      )
    },
    paste0("if (packageVersion(\"FishDiveR\") != \"", version, "\") {"),
    paste0("  warning(\"This script was written with FishDiveR ", version, ", but \", packageVersion(\"FishDiveR\"), \" is installed: results may differ.\")"),
    "}",
    "",
    "## Folders ----",
    "",
    if (!is.null(raw_data)) {
      c(
        "# The tags' original files: depth archives and GPS files",
        paste0("raw_data <- ", script_value(raw_data)),
        ""
      )
    },
    script_comment(
      "The results, with a sub-folder per tag", if (length(tag_vector) > 1) " and 'Combined_tags' for all tags together", ". ",
      "Running the script writes over results already there: to keep them, use a new folder."
    ),
    paste0("project <- ", script_value(normalizePath(data_folder, winslash = "/", mustWork = FALSE))),
    ""
  )

  # Each tag: import, wavelet, statistics
  lines <- c(
    lines,
    "## Each tag: import, wavelet and daily statistics ----",
    "",
    "# For each tag in turn:",
    script_comment("- import_tag_data() reads the depth record and crops it to whole days between deployment and release.", indent = 2),
    script_comment("- create_wavelet() calculates the wavelet transform and saves it with figures of its power.", indent = 2),
    script_comment("- create_wavelet_stats() summarises the wavelet power, amplitude and phase at each period for each day.", indent = 2),
    script_comment("- create_depth_stats() calculates each day's depth statistics.", indent = 2),
    ""
  )
  for (tag in tag_vector) {
    import <- settings[[tag]]$import
    wavelet <- settings[[tag]]$wavelet
    wave_stats <- settings[[tag]]$wave_stats
    depth <- settings[[tag]]$depth
    has_wave_stats <- !is.null(wave_stats) || file.exists(file.path(data_folder, tag, "3_Stats", paste0(tag, "_waveStats.csv")))
    has_depth_stats <- !is.null(depth) || file.exists(file.path(data_folder, tag, "3_Stats", paste0(tag, "_depthStats.csv")))
    lines <- c(lines, paste0("### Tag ", tag, " ----"), "")

    if (is.null(import)) {
      lines <- c(
        lines,
        "# CHECK: the import settings weren't saved. Fill these in (see ?import_tag_data)",
        script_call("import_tag_data", list(
          tag_ID = tag, tag_deploy_UTC = script_code("\"CHECK\""), tag_release_UTC = script_code("\"CHECK\""),
          archive = script_code("\"CHECK\""), time_zone = script_code("\"CHECK\""),
          output = TRUE, output_folder = script_code("project"), verbose = TRUE
        ), "archive_days"),
        ""
      )
    } else {
      solar <- import$solar_longitude
      solar_arg <- if (is.null(solar)) {
        NULL
      } else if (is.numeric(solar) && length(solar) == 1) {
        solar
      } else if (!is.null(gps_of(tag))) {
        raw_path(gps_of(tag))
      } else {
        script_code("\"CHECK: the tag's GPS file\"")
      }
      day_start <- if (known(import$day_start)) import$day_start else 0
      lines <- c(
        lines,
        script_comment(
          "Import: keeps the whole days ",
          if (day_start == 12) "(noon to noon) " else if (day_start != 0) paste0("(from ", day_start, ":00) ") else "",
          "between deployment and release (both in UTC), ",
          if (!is.null(solar)) "in local solar time from the tag's longitude" else paste0("in the ", import$time_zone, " time zone"),
          ". The record is put on a regular time grid",
          if (known(import$interval_s)) paste0(" every ", import$interval_s, " s"),
          if (known(import$max_fill_mins)) paste0("; gaps of up to ", import$max_fill_mins, " min are filled by linear interpolation, and longer gaps are left out of the statistics"),
          ".",
          if (known(import$min_coverage)) paste0(" Days with less than ", import$min_coverage, "% real (not filled) records are left out of the statistics."),
          if (isTRUE(import$skip > 0)) paste0(" The archive's first ", import$skip, " lines, before its column names, are skipped."),
          if (known(import$depth_sign)) paste0(" Depths below the surface are ", import$depth_sign, " numbers in the archive; depths above the surface are set to 0 m."),
          if (known(import$days_kept) && known(import$days_total)) paste0(" When the script was written, this kept ", import$days_kept, " of ", import$days_total, " days.")
        ),
        script_call("import_tag_data", list(
          tag_ID = tag,
          tag_deploy_UTC = import$tag_deploy_UTC,
          tag_release_UTC = import$tag_release_UTC,
          archive = if (is.character(import$archive)) raw_path(import$archive) else import$archive,
          date_time_col = import$date_time_col,
          depth_col = import$depth_col,
          temp_col = if (!is.null(import$temp_col) && !is.na(import$temp_col)) import$temp_col,
          time_zone = import$time_zone,
          max_fill_mins = import$max_fill_mins,
          min_coverage = import$min_coverage,
          skip = if (isTRUE(import$skip > 0)) import$skip,
          depth_sign = import$depth_sign,
          day_start = if (day_start != 0) day_start,
          solar_longitude = solar_arg,
          output = TRUE, output_folder = script_code("project"), verbose = TRUE
        ), "archive_days"),
        ""
      )
    }

    if (!is.null(wavelet)) {
      # A wavelet sampled less often than the import was made from a thinned copy
      thin <- !is.null(wavelet$sampling_s) && !is.null(import$interval_s) && isTRUE(wavelet$sampling_s > import$interval_s)
      lines <- c(
        lines,
        script_comment(
          "Wavelet: a continuous wavelet transform (Morlet wavelet, from the WaveletComp package) for periods from ",
          wavelet$LP, " min to ", format(round(wavelet$UP * 24, 6)), " h, with ", wavelet$SO,
          " sub-octaves (periods in each doubling of the period).",
          if (thin) {
            paste0(
              " It is made from the record thinned to one record every ", wavelet$sampling_s, " s (thin_archive() averages each ",
              wavelet$sampling_s, " s block), which saves memory and time with little effect on the statistics; ",
              "the depth statistics use the full ", import$interval_s, " s record. See vignette(\"large-records\", package = \"FishDiveR\")."
            )
          }
        ),
        script_call("create_wavelet", list(
          archive = script_code(if (thin) paste0("thin_archive(archive_days, ", wavelet$sampling_s, ")") else "archive_days"),
          tag_ID = tag,
          lower_period_mins = wavelet$LP,
          upper_period_hours = round(wavelet$UP * 24, 6),
          suboctaves = wavelet$SO,
          output = TRUE, output_folder = script_code("project"), verbose = TRUE,
          plot_wavelet = TRUE, interactive_mode = FALSE
        ), "wavelet"),
        ""
      )
      if (has_wave_stats) {
        mask_ends <- isTRUE(wave_stats$mask_ends)
        lines <- c(
          lines,
          if (is.null(wave_stats)) {
            "# CHECK: the wavelet statistics settings weren't saved (see ?create_wavelet_stats)"
          } else {
            script_comment(
              "Wavelet statistics: the mean and variance of the wavelet power, amplitude and phase at each period for each day. ",
              "Power within the cone of influence of long gaps (about 1.35 periods either side)",
              if (mask_ends) " and of the start and end of the record", " is left out, as it is affected by the missing records."
            )
          },
          script_call("create_wavelet_stats", list(
            wavelet = script_code("wavelet"),
            tag_ID = tag,
            mask_ends = if (mask_ends) TRUE,
            min_coverage = if (!is.null(wave_stats$min_coverage) && !identical(as.numeric(wave_stats$min_coverage), as.numeric(import$min_coverage))) wave_stats$min_coverage,
            output = TRUE, output_folder = script_code("project"), verbose = TRUE
          ), "wave_stats"),
          ""
        )
      }
      lines <- c(lines, "# Free the wavelet's memory before the next tag", "rm(wavelet)", "")
    }

    if (has_depth_stats) {
      args <- list(archive = script_code("archive_days"), tag_ID = tag)
      diel_note <- NULL
      if (is.null(depth)) {
        lines <- c(lines, "# CHECK: the depth statistics settings weren't saved (see ?create_depth_stats)")
      } else if (isTRUE(depth$diel)) {
        args$diel <- TRUE
        if (identical(depth$diel_source, "GPS")) {
          args$GPS <- if (is.null(gps_of(tag))) script_code("\"CHECK: the tag's GPS file\"") else raw_path(gps_of(tag))
          args$sunset_type <- depth$sunset_type
          args$sunrise_type <- depth$sunrise_type
          if (isTRUE(depth$fill_gps)) args$fill_gps <- TRUE
          diel_note <- paste0(
            " Diel differences (night minus day) use night from ",
            sun_type_label(if (is.null(depth$sunset_type)) "sunset" else depth$sunset_type, "sunset"), " to ",
            sun_type_label(if (is.null(depth$sunrise_type)) "sunrise" else depth$sunrise_type, "sunrise"),
            ", worked out from the tag's daily GPS positions",
            if (isTRUE(depth$fill_gps)) "; days without a position are filled along a straight line between those either side",
            "."
          )
        } else {
          args$sunrise_time <- depth$sunrise_time
          args$sunset_time <- depth$sunset_time
          diel_note <- paste0(
            " Diel differences (night minus day) use day from ", depth$sunrise_time, " to ", depth$sunset_time, " local time",
            if (!is.null(gps_of(tag)) || length(tag_vector) == 1) "." else ", as the tag has no GPS file."
          )
        }
      }
      surface <- if (!is.null(depth$surface_threshold)) depth$surface_threshold else 7.5
      if (!isTRUE(all.equal(surface, 7.5))) args$surface_threshold <- surface
      lines <- c(
        lines,
        if (!is.null(depth)) {
          script_comment(
            "Depth statistics for each day: mean, standard deviation, minimum and maximum depth, mean absolute vertical velocity, ",
            "maximum descent and ascent rates, skewness and kurtosis of depth, and the proportion of time shallower than ",
            surface, " m.", diel_note
          )
        },
        script_call("create_depth_stats", c(args, list(
          output = TRUE, output_folder = script_code("project"), verbose = TRUE
        )), "depth_stats"),
        ""
      )
    }
  }

  # PCA of the tags together
  pc_results <- read_if(data_folder, group, "4_PCA", "pc_results.rds")
  if (!is.null(pc_results)) {
    pc_data <- read_if(data_folder, group, "4_PCA", "pc_data.rds")
    stat_args <- c(
      phase_mean = "mean phase", phase_variance = "phase variance", power_mean = "mean power",
      power_variance = "power variance", mean_sq_power = "mean squared power",
      amplitude_mean = "mean amplitude", amplitude_variance = "amplitude variance"
    )
    used <- if (is.null(pc_data)) character() else unique(tolower(gsub("^p[0-9]+_", "", names(pc_data))))
    flags <- if (length(intersect(used, names(stat_args))) == 0) {
      list()
    } else {
      stats::setNames(as.list(names(stat_args) %in% used), names(stat_args))
    }
    n_pcs <- ncol(pc_results$var$coord)
    standardise <- !identical(pc_results$call$scale.unit, FALSE)
    variance <- if (!is.null(pc_results$eig) && nrow(pc_results$eig) >= n_pcs) pc_results$eig[n_pcs, 3]
    lines <- c(
      lines,
      "## Principal component analysis (PCA) ----",
      "",
      if (length(flags) > 0) {
        script_comment(
          "pca_data() collects the wavelet statistics of every day of ", if (length(tag_vector) > 1) "the tags: " else "the tag: ",
          and_list(stat_args[names(stat_args) %in% used]), ", at each period."
        )
      } else {
        "# CHECK: which wavelet statistics were used wasn't saved (see ?pca_data)"
      },
      script_comment(
        "pca_results() reduces them to principal components",
        if (standardise) ", after scaling each statistic to unit variance (standardise = TRUE)",
        ", and keeps the first ", n_pcs,
        if (!is.null(variance)) paste0(", which explain ", round(variance, 1), "% of the variance"), "."
      ),
      "# pca_scores() gives each day's score on each kept component.",
      "# combine_data() adds each day's depth statistics to its scores, for clustering.",
      paste0("tags <- ", script_value(tag_vector)),
      script_call("pca_data", c(
        list(tag_vector = script_code("tags"), data_folder = script_code("project")),
        flags,
        list(output = TRUE, output_folder = script_code("project"), verbose = TRUE)
      ), "pc_data"),
      script_call("pca_results", list(
        pc_data = script_code("pc_data"),
        standardise = standardise,
        No_pcs = n_pcs,
        output = TRUE, output_folder = script_code("project"), verbose = TRUE, interactive_mode = FALSE
      ), "pc_results"),
      script_call("pca_scores", list(
        pc_results = script_code("pc_results"),
        output = TRUE, output_folder = script_code("project"), verbose = TRUE
      ), "pc_scores"),
      script_call("combine_data", list(
        tag_vector = script_code("tags"), data_folder = script_code("project"), pc_scores = script_code("pc_scores"),
        output = TRUE, output_folder = script_code("project"), verbose = TRUE
      ), "kmeans_data"),
      ""
    )

    # K-means and its stability
    if (is.null(kmeans_result)) kmeans_result <- read_if(data_folder, group, "5_k-means", "kmeans_result.rds")
    if (!is.null(kmeans_result)) {
      k <- length(unique(kmeans_result$cluster))
      s <- kmeans_result$settings
      k_standardise <- !identical(s$standardise, FALSE)
      nstart <- if (!is.null(s$nstart)) s$nstart
      lines <- c(
        lines,
        "## K-means clustering ----",
        "",
        script_comment(
          "select_k() plots the elbow (within-cluster sum of squares) and mean silhouette width for up to 15 clusters, ",
          "which help choose the number of clusters."
        ),
        script_call("select_k", list(
          kmeans_data = script_code("kmeans_data"),
          standardise = if (!k_standardise) FALSE,
          output = TRUE, output_folder = script_code("project"), verbose = TRUE
        )),
        "",
        if (is.null(s)) "# CHECK: the k-means settings weren't saved",
        script_comment(
          "k_clustering() groups the days into ", k, " clusters with k-means, from their principal component scores and depth statistics",
          if (k_standardise) " (each scaled to unit variance)",
          if (!is.null(nstart)) paste0(", keeping the best of ", nstart, " random starts"), ". ",
          "set.seed() makes the random starts, and so the clusters and their numbers, the same each time."
        ),
        if (is.null(seed)) "# CHECK: no random seed given, so the clusters may be numbered differently" else paste0("set.seed(", seed, ")"),
        script_call("k_clustering", list(
          kmeans_data = script_code("kmeans_data"),
          k = k,
          nstart = nstart,
          standardise = if (!k_standardise) FALSE,
          output = TRUE, output_folder = script_code("project"), verbose = TRUE
        ), "kmeans_result"),
        ""
      )
      stability <- read_if(data_folder, group, "5_k-means", paste0("cluster_stability_k=", k, ".rds"))
      if (!is.null(stability)) {
        st <- stability$settings
        lines <- c(
          lines,
          script_comment(
            "cluster_stability() reruns k-means on ", st$n_resamples, " random samples of ",
            if (known(st$fraction)) paste0(round(st$fraction * 100), "% of the days") else "the days",
            " and measures how often each cluster is found again: its mean Jaccard similarity and F1 score ",
            "(see ?cluster_stability for what values mean)."
          ),
          if (is.null(st$seed) && !is.null(seed)) paste0("set.seed(", seed, ")"),
          script_call("cluster_stability", list(
            kmeans_data = script_code("kmeans_data"),
            k = k,
            kmeans_result = script_code("kmeans_result"),
            standardise = if (identical(st$standardise, FALSE)) FALSE,
            nstart = st$nstart,
            n_resamples = st$n_resamples,
            fraction = st$fraction,
            seed = st$seed,
            output = TRUE, output_folder = script_code("project"), verbose = TRUE
          ), "stability"),
          ""
        )
      }

      gps <- unlist(lapply(stats::setNames(tag_vector, tag_vector), gps_of))
      lines <- c(
        lines,
        "## Results ----",
        "",
        script_comment(
          "results_table() writes one table with a row for each day: tag, date, cluster, ",
          if (length(gps) > 0) "position (from the GPS files), ", "statistics and principal component scores."
        ),
        script_comment(
          "methods_text() writes a methods paragraph describing the settings used, with references, ",
          "for a paper's methods section."
        ),
        script_call("results_table", list(
          kmeans_result = script_code("kmeans_result"),
          kmeans_data = script_code("kmeans_data"),
          data_folder = script_code("project"),
          GPS = if (length(gps) > 0) lapply(as.list(gps), raw_path),
          output = TRUE, output_folder = script_code("project")
        ), "results"),
        script_call("methods_text", list(
          data_folder = script_code("project"),
          tag_vector = script_code("tags"),
          kmeans_result = script_code("kmeans_result"),
          seed = seed,
          stability = if (!is.null(stability)) script_code("stability"),
          output = TRUE
        ), "methods"),
        "cat(methods)",
        "",
        "## Figures ----",
        "",
        script_comment(
          "Figures' settings aren't saved with the results, so these use FishDiveR's defaults, with the depth axis ",
          "from 0 m to below the deepest record. See ?plot_cluster_TDR and ?plot_clusters to change them, ",
          "and ?plot_TDR and ?plot_time_at for more figures."
        ),
        "",
        "# Depth axis from 0 m to below the deepest record of the tags, in round steps",
        "depth_axis <- function(tags) {",
        "  max_depth <- max(sapply(tags, function(tag) {",
        "    max(readRDS(file.path(project, tag, \"archive_days.rds\"))$depth, na.rm = TRUE)",
        "  }))",
        "  step <- if (max_depth <= 100) 10 else if (max_depth <= 500) 50 else 100",
        "  c(0, ceiling(max_depth / step) * step, step)",
        "}",
        "",
        "# Each tag's depth record, with each day coloured by its cluster",
        "for (tag in tags) {",
        "  plot_cluster_TDR(",
        "    tag_ID = tag,",
        "    data_folder = project,",
        "    kmeans_result = kmeans_result,",
        "    Y_lim = depth_axis(tag),",
        "    output = TRUE,",
        "    output_folder = project",
        "  )",
        "}",
        "",
        "# The most typical day of each cluster (the day nearest its centre)",
        "plot_clusters(",
        "  tag_vector = tags,",
        "  data_folder = project,",
        "  kmeans_result = kmeans_result,",
        "  Y_lim = depth_axis(tags),",
        "  output = TRUE,",
        "  output_folder = project",
        ")",
        ""
      )
    }
  }

  lines <- c(
    lines,
    "## Session information ----",
    "",
    "# The versions of R and of the packages used, to report with the results",
    "sessionInfo()",
    ""
  )

  script <- paste(lines, collapse = "\n")
  if (isTRUE(output)) {
    folder <- file.path(data_folder, group)
    dir.create(folder, recursive = TRUE, showWarnings = FALSE)
    writeLines(script, file.path(folder, "FishDiveR_script.R"))
  }
  script
}

#' Code to write into a script as it is, e.g. a variable name
#' @noRd
script_code <- function(text) structure(text, class = "script_code")

#' A value as R code
#' @noRd
script_value <- function(x) {
  if (inherits(x, "script_code")) return(unclass(x))
  if (is.list(x)) {
    return(paste0("c(", paste0(script_names(names(x)), " = ", vapply(x, script_value, character(1)), collapse = ", "), ")"))
  }
  # Whole numbers without an L
  if (is.integer(x)) x <- as.numeric(x)
  paste(deparse(unname(x), width.cutoff = 500L), collapse = " ")
}

#' Names usable on the left of = in c(), quoted if they need to be
#' @noRd
script_names <- function(x) ifelse(make.names(x) == x, x, paste0("`", x, "`"))

#' A function call as R code, one argument a line, leaving out NULL arguments
#' @noRd
script_call <- function(fun, args, assign = NULL) {
  args <- args[!vapply(args, is.null, logical(1))]
  arg_lines <- paste0("  ", names(args), " = ", vapply(args, script_value, character(1)))
  paste0(
    if (!is.null(assign)) paste0(assign, " <- "), fun, "(\n",
    paste(arg_lines, collapse = ",\n"), "\n)"
  )
}

#' A comment, wrapped to 80 characters
#'
#' @param ... Text, pasted together.
#' @param indent Spaces before the second and later lines, e.g. to line up
#'   with a list item's text.
#' @noRd
script_comment <- function(..., indent = 0) {
  text <- paste0(...)
  # Keep numbers with their units, e.g. "7.5 m", on one line
  text <- gsub("([0-9]) (m|s|min|h|days)\\b", "\\1\001\\2", text)
  gsub("\001", " ", paste0("# ", strwrap(text, width = 78, exdent = indent)), fixed = TRUE)
}

#' A list of words: "a", "a and b" or "a, b and c"
#' @noRd
and_list <- function(x) {
  x <- as.character(x)
  if (length(x) <= 1) return(paste(x, collapse = ""))
  paste(paste(x[-length(x)], collapse = ", "), "and", x[length(x)])
}

#' A path with forward slashes
#' @noRd
slashes <- function(path) gsub("\\\\", "/", path)

#' The deepest folder that all the files are in, or NULL if only a drive or
#' the root is shared
#' @noRd
common_folder <- function(paths) {
  paths <- paths[!is.na(paths) & nzchar(paths)]
  if (length(paths) == 0) return(NULL)
  parts <- strsplit(dirname(slashes(paths)), "/", fixed = TRUE)
  common <- character()
  for (i in seq_len(min(lengths(parts)))) {
    part <- unique(vapply(parts, `[`, character(1), i))
    if (length(part) != 1) break
    common <- c(common, part)
  }
  if (length(common) < 2 || all(!nzchar(common[-1]))) return(NULL)
  paste(common, collapse = "/")
}
