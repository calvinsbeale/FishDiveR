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
#' For days classified with a saved model ([classify_days()]), the script
#' classifies the tags with the model file instead of running the PCA and
#' k-means.
#'
#' @inheritParams methods_text
#' @param GPS Optional. GPS file paths named by tag ID, for local solar time
#'   and diel statistics. Defaults to those in the project's
#'   'tag_metadata.csv', if any.
#' @param moon Logical. If FALSE, the script leaves the moon out of the
#'   results table, methods text and report (see [results_table()]).
#' @param changes If TRUE (the default), the script finds the change points
#'   in each tag's behaviour (see [change_points()]), for days rather than
#'   windows; or a list of its `penalty` and `min_days`, e.g.
#'   `list(penalty = 2)`; or FALSE to leave them out.
#' @param preference If TRUE (the default), the script measures the
#'   temperature preference (see [temperature_preference()]) of tags with a
#'   water column; or a list of its `class_width`, e.g.
#'   `list(class_width = 2)`; or FALSE to leave it out.
#' @param hmm Logical. If TRUE (the default), the script checks the clusters
#'   with a hidden Markov model (see [hmm_check()]), for k-means results of
#'   days.
#' @param sample_size If TRUE (the default), the script finds the days and
#'   tags needed to describe the time budgets (see [sample_size()]); or a list
#'   of its `target`, e.g. `list(target = 0.8)`; or FALSE to leave them out.
#' @param output Logical. If TRUE, the script is saved as 'FishDiveR_script.R'
#'   in the folder of the tags' PCA and k-means results ('Combined_tags' for
#'   more than one tag, 'Classified' for days classified with a saved model).
#'   Defaults to FALSE.
#'
#' @returns The script, as a character string.
#'
#' @export
#'
#' @examples
#' filepath <- system.file("extdata", package = "FishDiveR")
#' cat(r_script(filepath, "data"))
r_script <- function(data_folder, tag_vector, kmeans_result = NULL, seed = NULL, GPS = NULL, moon = TRUE, changes = TRUE, preference = TRUE, hmm = TRUE, sample_size = TRUE, output = FALSE) {
  sample_set <- sample_size_settings(sample_size)
  sample_arg <- if (is.null(sample_set)) {
    FALSE
  } else if (sample_set$target != 0.9) {
    sample_set
  }
  change_set <- change_settings(changes)
  preference_set <- preference_settings(preference)
  preference_arg <- if (is.null(preference_set)) {
    FALSE
  } else if (preference_set$class_width != 1) {
    preference_set
  }
  # The settings for methods_text() and results_report(): those that aren't the defaults
  changes_arg <- if (is.null(change_set)) {
    FALSE
  } else {
    differ <- change_set[unlist(change_set) != unlist(change_settings(TRUE))]
    if (length(differ) > 0) differ
  }
  if (!is.character(tag_vector) || length(tag_vector) == 0) stop("tag_vector must be a character vector of tag IDs.")
  group <- if (length(tag_vector) > 1) "Combined_tags" else tag_vector
  # Groupings of the tags in tag_groups.csv to compare (see compare_groups())
  tag_groups <- read_tag_groups(data_folder, tag_vector)
  groupings <- if (is.null(tag_groups)) character() else attr(tag_groups, "groupings")
  # Days classified with a saved model (see classify_days()), rather than
  # clustered
  classified <- inherits(kmeans_result, "FishDiveR_classified")
  if (classified) {
    group <- "Classified"
    model_info <- kmeans_result$settings$model
  }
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
      depth = read_if(data_folder, tag, "3_Stats", "depth_stats_settings.rds"),
      dives = read_if(data_folder, tag, "3_Stats", "dive_settings.rds"),
      thermal = read_if(data_folder, tag, "3_Stats", "thermal_settings.rds"),
      twilight = read_if(data_folder, tag, "3_Stats", "twilight_settings.rds"),
      fate = read_if(data_folder, tag, "tag_fate.rds")
    )
  })

  # The tags' original files are written relative to their common folder
  raw_files <- unlist(lapply(tag_vector, function(tag) {
    window <- settings[[tag]]$import$window
    c(if (is.character(settings[[tag]]$import$archive)) settings[[tag]]$import$archive, gps_of(tag), if (is.list(window)) window$file)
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
    if (classified) {
      c(
        script_comment(
          "4. Puts each day into the clusters of a saved cluster model (made by cluster_model()), ",
          "by projecting its wavelet statistics onto the model's principal components and finding the nearest ",
          "cluster centre.",
          indent = 3
        ),
        script_comment(
          "5. Writes a table of each day's cluster and statistics, a methods paragraph, and figures.",
          indent = 3
        )
      )
    } else {
      c(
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
        )
      )
    },
    "#",
    "# To run it:",
    script_comment(
      "1. Install R and FishDiveR ", version,
      if (release) paste0(" (see the version check below).") else ".",
      indent = 3
    ),
    script_comment(
      "2. Set raw_data to the folder of the tags' original files and project to a folder for the results ",
      "(both under 'Folders' below)", if (classified) ", and model_file to the saved cluster model", ".",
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
      "The results, with a sub-folder per tag",
      if (classified) " and 'Classified' for the classification" else if (length(tag_vector) > 1) " and 'Combined_tags' for all tags together", ". ",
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
    if (any(vapply(settings, function(s) !is.null(s$fate), logical(1)))) {
      script_comment("- check_tag_fate() looks for signs that the tag came off, the animal died or was eaten: check these before analysis.", indent = 2)
    },
    script_comment("- create_wavelet() calculates the wavelet transform and saves it with figures of its power.", indent = 2),
    script_comment("- create_wavelet_stats() summarises the wavelet power, amplitude and phase at each period for each day.", indent = 2),
    script_comment("- create_depth_stats() calculates each day's depth statistics.", indent = 2),
    if (any(vapply(settings, function(s) !is.null(s$dives), logical(1)))) {
      script_comment("- find_dives() finds and measures each dive, with its shape and wiggles, and summarises each day's dives (they are not clustered).", indent = 2)
    },
    if (any(vapply(settings, function(s) !is.null(s$thermal), logical(1)))) {
      script_comment("- thermal_structure() makes each day's temperature profile and measures the mixed layer and thermocline (not clustered).", indent = 2)
    },
    if (any(vapply(settings, function(s) !is.null(s$twilight), logical(1)))) {
      script_comment("- twilight_stats() describes each day's dawn and dusk: depth, vertical speed, and the size and timing of each move, and its diel vertical migration (not clustered).", indent = 2)
    },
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
      # Days split into windows (see import_tag_data()'s window)
      window <- import$window
      window_arg <- if (is.null(window) || identical(window, "day")) {
        NULL
      } else if (is.numeric(window)) {
        window
      } else {
        window_args <- if (identical(window$source, "fixed")) {
          list(sunrise_time = window$sunrise_time, sunset_time = window$sunset_time)
        } else {
          list(
            GPS = if (!is.null(window$file)) raw_path(window$file) else script_code("\"CHECK: the tag's GPS file\""),
            sunrise_type = if (!identical(window$sunrise_type, "sunrise")) window$sunrise_type,
            sunset_type = if (!identical(window$sunset_type, "sunset")) window$sunset_type
          )
        }
        window_args <- window_args[!vapply(window_args, is.null, logical(1))]
        script_code(paste0("diel_windows(", paste0(names(window_args), " = ", vapply(window_args, script_value, character(1)), collapse = ", "), ")"))
      }
      window_text <- if (!is.null(window_arg)) {
        describe_window(if (is.list(window)) structure(window, class = "FishDiveR_diel_windows") else window)
      }
      lines <- c(
        lines,
        script_comment(
          "Import: keeps the whole days ",
          if (day_start == 12) "(noon to noon) " else if (day_start != 0) paste0("(from ", day_start, ":00) ") else "",
          if (!is.null(window_text)) paste0("split into windows (", window_text, "), each analysed as one unit, "),
          "between deployment and release (both in UTC), ",
          if (!is.null(solar)) "in local solar time from the tag's longitude" else paste0("in the ", import$time_zone, " time zone"),
          ". The record is put on a regular time grid",
          if (known(import$interval_s)) paste0(" every ", import$interval_s, " s"),
          if (known(import$max_fill_mins)) paste0("; gaps of up to ", import$max_fill_mins, " min are filled by linear interpolation, and longer gaps are left out of the statistics"),
          ".",
          if (known(import$min_coverage)) paste0(" Days with less than ", import$min_coverage, "% real (not filled) records are left out of the statistics."),
          if (!is.null(import$psat)) {
            " The archive is a Wildlife Computers Series file (the depth time series of a pop-up satellite tag), read by its column names."
          } else if (isTRUE(import$skip > 0)) {
            paste0(" The archive's first ", import$skip, " lines, before its column names, are skipped.")
          },
          if (known(import$depth_sign)) paste0(" Depths below the surface are ", import$depth_sign, " numbers in the archive"),
          if (!is.null(surface_offset_code(import$surface_offset))) paste0("; the depths are corrected for the depth the tag reads at the surface (surface offset: ", describe_surface_offset(import$surface_offset), ")"),
          if (known(import$depth_sign)) "; depths above the surface are set to 0 m.",
          if (known(import$days_kept) && known(import$days_total)) paste0(" When the script was written, this kept ", import$days_kept, " of ", import$days_total, " days.")
        ),
        script_call("import_tag_data", list(
          tag_ID = tag,
          tag_deploy_UTC = import$tag_deploy_UTC,
          tag_release_UTC = import$tag_release_UTC,
          archive = if (is.character(import$archive)) raw_path(import$archive) else import$archive,
          date_time_col = if (is.null(import$psat)) import$date_time_col,
          depth_col = if (is.null(import$psat)) import$depth_col,
          temp_col = if (!is.null(import$temp_col) && !is.na(import$temp_col)) import$temp_col,
          time_zone = import$time_zone,
          max_fill_mins = import$max_fill_mins,
          min_coverage = import$min_coverage,
          skip = if (isTRUE(import$skip > 0)) import$skip,
          depth_sign = import$depth_sign,
          surface_offset = surface_offset_code(import$surface_offset),
          day_start = if (day_start != 0) day_start,
          solar_longitude = solar_arg,
          window = window_arg,
          output = TRUE, output_folder = script_code("project"), verbose = TRUE
        ), "archive_days"),
        ""
      )
    }

    fate <- settings[[tag]]$fate
    if (!is.null(fate)) {
      fs <- fate$settings
      differs <- function(name, default) if (!isTRUE(all.equal(fs[[name]], default))) fs[[name]]
      lines <- c(
        lines,
        script_comment(
          "Tag fate: periods of at least ", fs$still_hours, " h with depths within ", fs$still_range, " m (at the surface if no deeper than ",
          fs$surface_depth, " m)", if (isTRUE(fs$temperature)) paste0(", and of at least ", fs$warm_hours, " h more than ", fs$warm_margin,
          " degrees C warmer than any water recorded on earlier days"), ". Check each period in the plot; if the record after one isn't the animal's, ",
          "set an earlier release time above and import again."
        ),
        script_call("check_tag_fate", list(
          archive = script_code("archive_days"), tag_ID = tag,
          still_range = differs("still_range", 5),
          still_hours = differs("still_hours", 24),
          surface_depth = differs("surface_depth", 2),
          warm_margin = differs("warm_margin", 2),
          warm_hours = differs("warm_hours", 3),
          output = TRUE, output_folder = script_code("project")
        ), "fate"),
        "fate",
        "plot_tag_fate(fate)",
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
          },
          if (identical(wavelet$saved, FALSE)) {
            " The wavelet itself isn't saved (save_wavelet = FALSE), to save disk space: its statistics are made from it next."
          }
        ),
        script_call("create_wavelet", list(
          archive = script_code(if (thin) paste0("thin_archive(archive_days, ", wavelet$sampling_s, ")") else "archive_days"),
          tag_ID = tag,
          lower_period_mins = wavelet$LP,
          upper_period_hours = round(wavelet$UP * 24, 6),
          suboctaves = wavelet$SO,
          save_wavelet = if (identical(wavelet$saved, FALSE)) FALSE,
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
            "# CHECK: wavelet statistics settings weren't saved (see ?create_wavelet_stats)"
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

    dives <- settings[[tag]]$dives
    if (!is.null(dives)) {
      default_shortest <- isTRUE(all.equal(dives$min_duration_s, 2 * dives$interval_s))
      lines <- c(
        lines,
        script_comment(
          "Dives: periods deeper than ", dives$threshold, " m lasting at least ", format_seconds(dives$min_duration_s),
          ", each with its bottom phase deeper than ", 100 * dives$bottom, "% of its maximum depth",
          if (!is.null(dives$shape_cutoffs)) {
            paste0(
              ", and its shape (V-shaped up to ", 100 * dives$shape_cutoffs[1], "% of the dive in the bottom phase, square above ",
              100 * dives$shape_cutoffs[2], "%) and wiggles of at least ", dives$wiggle_m, " m"
            )
          },
          ". Saved with a daily summary in the 3_Stats folder."
        ),
        script_call("find_dives", list(
          archive = script_code("archive_days"), tag_ID = tag,
          threshold = dives$threshold,
          bottom = if (!isTRUE(all.equal(dives$bottom, 0.8))) dives$bottom,
          min_duration_s = if (!default_shortest) dives$min_duration_s,
          shape_cutoffs = if (!is.null(dives$shape_cutoffs) && !isTRUE(all.equal(dives$shape_cutoffs, c(0.2, 0.5)))) script_code(paste0("c(", paste(dives$shape_cutoffs, collapse = ", "), ")")),
          wiggle_m = if (!is.null(dives$wiggle_m) && !isTRUE(all.equal(dives$wiggle_m, 1))) dives$wiggle_m,
          min_shape_records = if (!is.null(dives$min_shape_records) && !isTRUE(all.equal(dives$min_shape_records, 10))) dives$min_shape_records,
          output = TRUE, output_folder = script_code("project"), verbose = TRUE
        ), "dives"),
        if (!is.null(dives$shape_cutoffs)) "plot_dive_shapes(dives)",
        ""
      )
    }

    thermal <- settings[[tag]]$thermal
    if (!is.null(thermal)) {
      differs <- function(name, default) if (!isTRUE(all.equal(thermal[[name]], default))) thermal[[name]]
      lines <- c(
        lines,
        script_comment(
          "Water column: each day's temperature profile in ", thermal$bin_width, " m bins (at least ", thermal$min_records,
          " records each), the mixed layer depth (a change of ", thermal$delta_t, " degrees C from ", thermal$reference_depth,
          " m) and the thermocline (the steepest change, if at least ", thermal$min_gradient, " degrees C per m), not across gaps of more than ",
          thermal$max_gap, " m. Saved in the 3_Stats folder."
        ),
        script_call("thermal_structure", list(
          archive = script_code("archive_days"), tag_ID = tag,
          bin_width = differs("bin_width", 2),
          min_records = differs("min_records", 3),
          reference_depth = differs("reference_depth", 10),
          delta_t = differs("delta_t", 0.5),
          min_gradient = differs("min_gradient", 0.05),
          max_gap = differs("max_gap", 10),
          output = TRUE, output_folder = script_code("project"), verbose = TRUE
        ), "thermal"),
        "plot_thermal_structure(thermal)",
        ""
      )
    }

    twilight <- settings[[tag]]$twilight
    if (!is.null(twilight)) {
      differs <- function(name, default) if (!isTRUE(all.equal(twilight[[name]], default))) twilight[[name]]
      gps_twilight <- identical(twilight$source, "GPS")
      lines <- c(
        lines,
        script_comment(
          "Dawn and dusk: ",
          if (gps_twilight) paste0(twilight$twilight, " twilight, worked out from the tag's daily GPS positions") else
            paste0("the ", twilight$twilight_minutes, " minutes before a fixed sunrise and after a fixed sunset"),
          ". Each day's depth and vertical speed at night, dawn, day and dusk, and the change in depth across each dawn and dusk ",
          "(the mean over ", twilight$span_hours, " h after minus ", twilight$span_hours, " h before), timed where at least ",
          twilight$min_change, " m.",
          if (!is.null(twilight$dvm_min_difference)) {
            paste0(
              " Each day's diel vertical migration: normal (deeper by day) or reverse (deeper by night) where the ",
              twilight$dvm_bin_minutes, "-minute mean depths of the day and the night differ by at least ", twilight$dvm_min_difference,
              " m with p < ", twilight$dvm_alpha, ", otherwise none."
            )
          },
          " Saved in the 3_Stats folder."
        ),
        script_call("twilight_stats", list(
          archive = script_code("archive_days"), tag_ID = tag,
          GPS = if (gps_twilight) { if (is.null(gps_of(tag))) script_code("\"CHECK: the tag's GPS file\"") else raw_path(gps_of(tag)) },
          sunrise_time = if (!gps_twilight) twilight$sunrise_time,
          sunset_time = if (!gps_twilight) twilight$sunset_time,
          twilight = if (gps_twilight && !identical(twilight$twilight, "civil")) twilight$twilight,
          twilight_minutes = if (!gps_twilight) differs("twilight_minutes", 30),
          span_hours = differs("span_hours", 1),
          min_change = differs("min_change", 10),
          min_records = differs("min_records", 3),
          dvm_bin_minutes = differs("dvm_bin_minutes", 60),
          dvm_min_difference = differs("dvm_min_difference", 10),
          dvm_alpha = differs("dvm_alpha", 0.05),
          dvm_min_bins = differs("dvm_min_bins", 3),
          output = TRUE, output_folder = script_code("project"), verbose = TRUE
        ), "twilight"),
        "plot_twilight(twilight)",
        if (!is.null(twilight$dvm_min_difference)) "plot_dvm(twilight)",
        ""
      )
    }
  }

  # The results table, methods text and figures
  windowed <- any(vapply(tag_vector, function(tag) {
    window <- settings[[tag]]$import$window
    !is.null(window) && !identical(window, "day")
  }, logical(1)))
  thermal_tags <- tag_vector[vapply(settings, function(s) !is.null(s$thermal), logical(1))]
  results_lines <- function(stability) {
    gps <- unlist(lapply(stats::setNames(tag_vector, tag_vector), gps_of))
    gps_arg <- if (length(gps) > 0) script_code("gps_files")
    moon_arg <- if (!isTRUE(moon)) FALSE
    c(
      "## Results ----",
      "",
      script_comment(
        "results_table() writes one table with a row for each day: tag, date, cluster, ",
        if (length(gps) > 0) "position (from the GPS files), ", "statistics, principal component scores, ",
        "dives and the water column (if found)",
        if (isTRUE(moon)) {
          paste0(
            " and the moon's illumination and phase",
            if (length(gps) > 0) ", with the percentage of the night when the moon was up", ". The moon isn't clustered: it describes the clusters."
          )
        } else {
          "; the moon is left out (moon = FALSE)."
        }
      ),
      script_comment(
        "methods_text() writes a methods paragraph describing the settings used, with references, ",
        "for a paper's methods section."
      ),
      if (length(gps) > 0) paste0("gps_files <- ", script_value(lapply(as.list(gps), raw_path))),
      script_call("results_table", list(
        kmeans_result = script_code("kmeans_result"),
        kmeans_data = script_code("kmeans_data"),
        data_folder = script_code("project"),
        GPS = gps_arg,
        moon = moon_arg,
        output = TRUE, output_folder = script_code("project")
      ), "results"),
      script_comment(
        "cluster_sequences() describes how the clusters follow each other: the chance of each cluster on the ",
        "next day, runs of days in the same cluster, and the clusters in each month."
      ),
      script_call("cluster_sequences", list(
        results = script_code("results"),
        data_folder = script_code("project"),
        output = TRUE, output_folder = script_code("project")
      ), "sequences"),
      "sequences",
      "",
      if (length(unique(tag_vector)) > 1) {
        c(
          script_comment(
            "individual_consistency() describes whether the animals use the clusters alike: each tag's proportional ",
            "similarity index (1 = as all tags together), compared with simulations in which behaviours last as long as in ",
            "the records, and the repeatability of the daily depth statistics between tags."
          ),
          script_call("individual_consistency", list(
            results = script_code("results"),
            data_folder = script_code("project"),
            seed = 1,
            output = TRUE, output_folder = script_code("project")
          ), "consistency"),
          "consistency$tags",
          "consistency$summary",
          "consistency$repeatability",
          ""
        )
      },
      if (length(groupings) > 0) {
        c(
          script_comment(
            "compare_groups() tests whether the groups of tags in tag_groups.csv differ in their use of the clusters ",
            "and their daily statistics, with each tag as the unit."
          ),
          "tag_groups <- read.csv(file.path(project, \"tag_groups.csv\"), colClasses = \"character\", check.names = FALSE)",
          "group_comparisons <- list()",
          paste0("for (by in ", script_value(groupings), ") {"),
          "  group_comparisons[[by]] <- compare_groups(results, tag_groups, by = by, seed = 1, output = TRUE, output_folder = project)",
          "  print(group_comparisons[[by]]$tests)",
          "}",
          ""
        )
      },
      if (!windowed && !is.null(change_set)) {
        c(
          script_comment(
            "change_points() finds the days on which each tag's daily statistics shift to a new level and stay there, ",
            "such as the start of a migration, and splits each record into segments between them. A higher penalty finds fewer."
          ),
          script_call("change_points", list(
            results = script_code("results"),
            penalty = if (change_set$penalty != 1) change_set$penalty,
            min_days = if (change_set$min_days != 5) change_set$min_days,
            output = TRUE, output_folder = script_code("project")
          ), "changes"),
          "changes$changes",
          ""
        )
      },
      if (!is.null(sample_set)) {
        c(
          script_comment(
            "sample_size() finds how many days of each record, and how many tags, are needed to describe the time budgets ",
            "(the percentage of days in each cluster): how close blocks of consecutive days come to the whole record."
          ),
          script_call("sample_size", list(
            results = script_code("results"),
            target = if (sample_set$target != 0.9) sample_set$target,
            seed = 1,
            output = TRUE, output_folder = script_code("project")
          ), "needed"),
          "needed$summary",
          if (length(unique(tag_vector)) >= 3) "needed$tags_needed",
          ""
        )
      },
      if (isTRUE(hmm) && !windowed && !classified) {
        c(
          script_comment(
            "hmm_check() fits a hidden Markov model, which allows for each day depending on the day before, with as many ",
            "states as clusters, and compares its states with the clusters."
          ),
          script_call("hmm_check", list(
            kmeans_result = script_code("kmeans_result"),
            kmeans_data = script_code("kmeans_data"),
            output = TRUE, output_folder = script_code("project")
          ), "hmm"),
          "hmm$summary",
          "hmm$clusters",
          ""
        )
      },
      if (length(thermal_tags) > 0 && !is.null(preference_set)) {
        c(
          script_comment(
            "temperature_preference() measures whether the animals spent more or less time at each temperature than the water ",
            "column they moved through offered (Manly's selection ratios: above 1, more), for each tag and for the days of each cluster."
          ),
          paste0("thermal <- lapply(", script_value(thermal_tags), ", function(tag) read_thermal(project, tag))"),
          script_call("temperature_preference", list(
            thermal = script_code("thermal"),
            class_width = if (preference_set$class_width != 1) preference_set$class_width,
            seed = 1,
            output = TRUE, output_folder = script_code("project")
          ), "preference"),
          "preference$selection",
          script_call("temperature_preference", list(
            thermal = script_code("thermal"),
            results = script_code("results"),
            by = "cluster",
            class_width = if (preference_set$class_width != 1) preference_set$class_width,
            seed = 1,
            output = TRUE, output_folder = script_code("project")
          ), "preference_clusters"),
          ""
        )
      },
      script_call("methods_text", list(
        data_folder = script_code("project"),
        tag_vector = script_code("tags"),
        kmeans_result = script_code("kmeans_result"),
        seed = seed,
        stability = if (!is.null(stability)) script_code("stability"),
        GPS = gps_arg,
        moon = moon_arg,
        changes = changes_arg,
        preference = preference_arg,
        hmm = if (!isTRUE(hmm) && !classified) FALSE,
        sample_size = sample_arg,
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
      "",
      "# The chance of each cluster on the next day, and the clusters in each month",
      "plot_cluster_sequences(sequences)",
      "plot_cluster_sequences(sequences, type = \"months\")",
      "",
      if (length(unique(tag_vector)) > 1) c("# Each tag's days in each cluster, with its proportional similarity index", "plot_individual_consistency(consistency)", ""),
      if (length(groupings) > 0) {
        c(
          "# Each group's use of the clusters, and each tag's mean of the daily statistics",
          "for (comparison in group_comparisons) {",
          "  print(plot_compare_groups(comparison))",
          "  print(plot_compare_groups(comparison, type = \"statistics\"))",
          "}",
          ""
        )
      },
      if (!is.null(sample_set)) {
        c(
          "# How close blocks of days, and subsets of tags, come to the time budget",
          "plot_sample_size(needed)",
          if (length(unique(tag_vector)) >= 3) "plot_sample_size(needed, type = \"tags\")",
          ""
        )
      },
      if (isTRUE(hmm) && !windowed && !classified) {
        c(
          "# Each day's cluster and HMM state, and each cluster's days in each state",
          "plot_hmm_check(hmm)",
          "plot_hmm_check(hmm, type = \"agreement\")",
          ""
        )
      },
      if (length(thermal_tags) > 0 && !is.null(preference_set)) {
        c(
          "# The selection ratio of each temperature class, by tag and by cluster",
          "plot_temperature_preference(preference)",
          "plot_temperature_preference(preference_clusters)",
          ""
        )
      },
      if (!windowed && !is.null(change_set)) c("# Each tag's daily statistics, with the change points", "for (tag in tags) print(plot_change_points(changes, tag = tag))", ""),
      if (isTRUE(moon)) c("# The percentage of days of each moon phase in each cluster", "plot_cluster_moon(results)", ""),
      script_comment(
        "results_report() writes one HTML file to share or keep, with the results, the figures above and the ",
        "methods text, saved in the '5_k-means' folder."
      ),
      script_call("results_report", list(
        data_folder = script_code("project"),
        tag_vector = script_code("tags"),
        kmeans_result = script_code("kmeans_result"),
        kmeans_data = script_code("kmeans_data"),
        seed = seed,
        stability = if (!is.null(stability)) script_code("stability"),
        GPS = gps_arg,
        moon = moon_arg,
        changes = changes_arg,
        preference = preference_arg,
        hmm = if (!isTRUE(hmm) && !classified) FALSE,
        sample_size = sample_arg,
        output = TRUE
      )),
      ""
    )
  }

  # Classification with the saved model, then the results
  if (classified) {
    lines <- c(
      lines,
      "## Classify the days with a saved cluster model ----",
      "",
      script_comment(
        "The cluster model was made with cluster_model() from ", model_info$days, " days of ",
        if (length(model_info$tags) > 1) "tags " else "tag ", and_list(model_info$tags),
        if (!is.null(model_info$version)) paste0(" (FishDiveR ", model_info$version, ")"), ". ",
        "It holds the principal components of their wavelet statistics and the centres of their ",
        kmeans_result$settings$k, " k-means clusters."
      ),
      script_comment(
        "classify_days() projects each day's wavelet statistics onto the model's principal components and puts ",
        "the day in the cluster with the nearest centre, from those scores and its depth statistics. ",
        "Days farther from their cluster's centre than any day of the model are marked 'unusual'. ",
        "It warns if a tag was analysed with different settings from the model's tags."
      ),
      paste0("tags <- ", script_value(tag_vector)),
      if (is.null(model_info$file)) "# CHECK: the path of the model file wasn't saved",
      paste0("model_file <- ", script_value(if (is.null(model_info$file)) "cluster_model_k=4.rds" else model_info$file)),
      script_call("classify_days", list(
        model = script_code("model_file"),
        tag_vector = script_code("tags"),
        data_folder = script_code("project"),
        output = TRUE, output_folder = script_code("project"), verbose = TRUE
      ), "kmeans_result"),
      "",
      "# The classified days' depth statistics and principal component scores",
      "kmeans_data <- readRDS(file.path(project, \"Classified\", \"5_k-means\", \"combined_stats.rds\"))",
      "",
      results_lines(NULL)
    )
  }

  # PCA of the tags together
  pc_results <- if (!classified) read_if(data_folder, group, "4_PCA", "pc_results.rds")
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

      lines <- c(lines, results_lines(stability))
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
