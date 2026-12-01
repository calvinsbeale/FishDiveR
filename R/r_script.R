#' Write an R script of the analysis
#'
#' `r_script` writes the FishDiveR code that repeats an analysis, with the
#' settings each step saved in the tags' output folders: the same settings
#' [methods_text()] describes. Use it to repeat an analysis made in the app
#' ([run_app()]), to keep with your results, or as a start for scripting,
#' e.g. to change a setting for every tag. Steps not run yet are left out, as
#' are the settings of figures, which aren't saved.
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
    if (length(path) != 1 || is.na(path) || !nzchar(path)) NULL else path
  }

  lines <- c(
    paste0("# FishDiveR analysis of ", paste(tag_vector, collapse = ", ")),
    paste0("# Written by r_script() on ", format(Sys.Date()), " with FishDiveR ", utils::packageVersion("FishDiveR"), ","),
    "# from the settings each step saved. File paths are as they were then.",
    "# Settings that weren't saved are marked CHECK. Figures' settings aren't saved:",
    "# see ?plot_TDR, ?plot_cluster_TDR and ?plot_clusters to draw them.",
    "",
    "library(FishDiveR)",
    "",
    "# Folder of the results, with a sub-folder per tag",
    paste0("project <- ", script_value(normalizePath(data_folder, winslash = "/", mustWork = FALSE))),
    ""
  )

  # Each tag: import, wavelet, statistics
  for (tag in tag_vector) {
    import <- read_if(data_folder, tag, "import_settings.rds")
    wavelet <- read_if(data_folder, tag, "1_Wavelets", "wavelet_meta.rds")
    wave_stats <- read_if(data_folder, tag, "3_Stats", "wavelet_stats_settings.rds")
    depth <- read_if(data_folder, tag, "3_Stats", "depth_stats_settings.rds")
    has_wave_stats <- !is.null(wave_stats) || file.exists(file.path(data_folder, tag, "3_Stats", paste0(tag, "_waveStats.csv")))
    has_depth_stats <- !is.null(depth) || file.exists(file.path(data_folder, tag, "3_Stats", paste0(tag, "_depthStats.csv")))
    lines <- c(lines, paste0("## Tag ", tag, " ----"), "")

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
        gps_of(tag)
      } else {
        script_code("\"CHECK: the tag's GPS file\"")
      }
      lines <- c(lines, script_call("import_tag_data", list(
        tag_ID = tag,
        tag_deploy_UTC = import$tag_deploy_UTC,
        tag_release_UTC = import$tag_release_UTC,
        archive = import$archive,
        date_time_col = import$date_time_col,
        depth_col = import$depth_col,
        temp_col = if (!is.null(import$temp_col) && !is.na(import$temp_col)) import$temp_col,
        time_zone = import$time_zone,
        max_fill_mins = import$max_fill_mins,
        min_coverage = import$min_coverage,
        skip = if (isTRUE(import$skip > 0)) import$skip,
        depth_sign = import$depth_sign,
        day_start = if (isTRUE(import$day_start != 0)) import$day_start,
        solar_longitude = solar_arg,
        output = TRUE, output_folder = script_code("project"), verbose = TRUE
      ), "archive_days"), "")
    }

    if (!is.null(wavelet)) {
      # A wavelet sampled less often than the import was made from a thinned copy
      thin <- !is.null(wavelet$sampling_s) && !is.null(import$interval_s) && isTRUE(wavelet$sampling_s > import$interval_s)
      lines <- c(
        lines,
        if (thin) paste0("# The wavelet is made from records thinned to ", wavelet$sampling_s, " s; the depth statistics use them all"),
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
        lines <- c(
          lines,
          if (is.null(wave_stats)) "# CHECK: the wavelet statistics settings weren't saved",
          script_call("create_wavelet_stats", list(
            wavelet = script_code("wavelet"),
            tag_ID = tag,
            mask_ends = if (isTRUE(wave_stats$mask_ends)) TRUE,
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
      if (is.null(depth)) {
        lines <- c(lines, "# CHECK: the depth statistics settings weren't saved (see ?create_depth_stats)")
      } else if (isTRUE(depth$diel)) {
        args$diel <- TRUE
        if (identical(depth$diel_source, "GPS")) {
          args$GPS <- if (is.null(gps_of(tag))) script_code("\"CHECK: the tag's GPS file\"") else gps_of(tag)
          args$sunset_type <- depth$sunset_type
          args$sunrise_type <- depth$sunrise_type
          if (isTRUE(depth$fill_gps)) args$fill_gps <- TRUE
        } else {
          args$sunrise_time <- depth$sunrise_time
          args$sunset_time <- depth$sunset_time
        }
      }
      if (!is.null(depth$surface_threshold) && !isTRUE(all.equal(depth$surface_threshold, 7.5))) {
        args$surface_threshold <- depth$surface_threshold
      }
      lines <- c(lines, script_call("create_depth_stats", c(args, list(
        output = TRUE, output_folder = script_code("project"), verbose = TRUE
      )), "depth_stats"), "")
    }
  }

  # PCA of the tags together
  pc_results <- read_if(data_folder, group, "4_PCA", "pc_results.rds")
  if (!is.null(pc_results)) {
    pc_data <- read_if(data_folder, group, "4_PCA", "pc_data.rds")
    stat_args <- c("phase_mean", "phase_variance", "power_mean", "power_variance", "mean_sq_power", "amplitude_mean", "amplitude_variance")
    used <- if (is.null(pc_data)) character() else unique(tolower(gsub("^p[0-9]+_", "", names(pc_data))))
    flags <- if (length(intersect(used, stat_args)) == 0) {
      list()
    } else {
      stats::setNames(as.list(stat_args %in% used), stat_args)
    }
    n_pcs <- ncol(pc_results$var$coord)
    lines <- c(
      lines,
      "## PCA ----",
      "",
      paste0("tags <- ", script_value(tag_vector)),
      if (length(flags) == 0) "# CHECK: which wavelet statistics were used wasn't saved (see ?pca_data)",
      script_call("pca_data", c(
        list(tag_vector = script_code("tags"), data_folder = script_code("project")),
        flags,
        list(output = TRUE, output_folder = script_code("project"), verbose = TRUE)
      ), "pc_data"),
      script_call("pca_results", list(
        pc_data = script_code("pc_data"),
        standardise = !identical(pc_results$call$scale.unit, FALSE),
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
      lines <- c(
        lines,
        "## K-means clustering ----",
        "",
        if (is.null(seed)) "# CHECK: no random seed given, so the clusters may be numbered differently" else paste0("set.seed(", seed, ")"),
        if (is.null(s)) "# CHECK: the k-means settings weren't saved",
        script_call("k_clustering", list(
          kmeans_data = script_code("kmeans_data"),
          k = k,
          nstart = if (!is.null(s$nstart)) s$nstart,
          standardise = if (identical(s$standardise, FALSE)) FALSE,
          output = TRUE, output_folder = script_code("project"), verbose = TRUE
        ), "kmeans_result"),
        ""
      )
      stability <- read_if(data_folder, group, "5_k-means", paste0("cluster_stability_k=", k, ".rds"))
      if (!is.null(stability)) {
        st <- stability$settings
        lines <- c(
          lines,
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
        script_call("results_table", list(
          kmeans_result = script_code("kmeans_result"),
          kmeans_data = script_code("kmeans_data"),
          data_folder = script_code("project"),
          GPS = if (length(gps) > 0) as.list(gps),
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
        ""
      )
    }
  }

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
