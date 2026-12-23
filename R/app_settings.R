# Project settings and next-step hints for the app (run_app).

# Settings of each step kept in the project's settings file, by input ID, with
# their type. Each is saved when changed, and set again when the project is
# opened.
app_setting_inputs <- c(
  "import-max_fill" = "numeric",
  "import-min_coverage" = "numeric",
  "import-day_start" = "character",
  "import-day_clock" = "character",
  "import-depth_sign" = "character",
  "import-surface_offset" = "character",
  "import-offset_m" = "numeric",
  "import-drift_hours" = "numeric",
  "import-drift_min" = "numeric",
  "import-drift_max" = "numeric",
  "import-window" = "character",
  "import-win_source" = "character",
  "import-win_sunrise_type" = "character",
  "import-win_sunset_type" = "character",
  "import-win_sunrise_time" = "character",
  "import-win_sunset_time" = "character",
  "import-win_fill_gps" = "logical",
  "import-win_fixed_no_gps" = "logical",
  "import-fate_still_range" = "numeric",
  "import-fate_still_hours" = "numeric",
  "import-fate_surface" = "numeric",
  "import-fate_warm_margin" = "numeric",
  "import-fate_warm_hours" = "numeric",
  "wavelet-lower_period_mins" = "numeric",
  "wavelet-upper_period_hours" = "numeric",
  "wavelet-suboctaves" = "numeric",
  "wavelet-thin" = "logical",
  "wavelet-thin_s" = "numeric",
  "wavelet-keep_wavelet" = "logical",
  "stats-find_dives" = "logical",
  "stats-dive_threshold" = "numeric",
  "stats-dive_bottom" = "numeric",
  "stats-dive_min_s" = "numeric",
  "stats-dive_v_max" = "numeric",
  "stats-dive_square_min" = "numeric",
  "stats-dive_wiggle" = "numeric",
  "stats-dive_shape_records" = "numeric",
  "stats-find_thermal" = "logical",
  "stats-thermal_bin" = "numeric",
  "stats-thermal_min_records" = "numeric",
  "stats-thermal_ref" = "numeric",
  "stats-thermal_delta" = "numeric",
  "stats-thermal_gradient" = "numeric",
  "stats-thermal_gap" = "numeric",
  "stats-find_twilight" = "logical",
  "stats-twilight_type" = "character",
  "stats-twilight_sunrise" = "character",
  "stats-twilight_sunset" = "character",
  "stats-twilight_minutes" = "numeric",
  "stats-twilight_span" = "numeric",
  "stats-twilight_change" = "numeric",
  "stats-twilight_dvm_bin" = "numeric",
  "stats-twilight_dvm_diff" = "numeric",
  "stats-diel" = "logical",
  "stats-diel_source" = "character",
  "stats-sunset_type" = "character",
  "stats-sunrise_type" = "character",
  "stats-sunrise_time" = "character",
  "stats-sunset_time" = "character",
  "stats-fill_gps" = "logical",
  "stats-fixed_no_gps" = "logical",
  "stats-surface_threshold" = "numeric",
  "stats-mask_ends" = "logical",
  "pca-stats" = "multiple",
  "pca-standardise" = "logical",
  "cluster-standardise" = "logical",
  "cluster-seed" = "numeric",
  "cluster-max_k" = "numeric",
  "cluster-calc_gap" = "logical",
  "cluster-k" = "numeric",
  "cluster-nstart" = "numeric",
  "cluster-polygon" = "logical",
  "cluster-palette" = "character",
  "cluster-n_resamples" = "numeric",
  "cluster-fraction" = "numeric",
  "cluster-model_file" = "character",
  "results-moon" = "logical",
  "results-seq_type" = "character",
  "results-cp_penalty" = "numeric",
  "results-cp_min_days" = "numeric",
  "results-pref_by" = "character",
  "results-pref_width" = "numeric",
  "results-hmm_type" = "character",
  "results-ss_type" = "character",
  "results-ss_target" = "numeric"
)

# Name of the settings file in the project folder
app_settings_file <- "FishDiveR_settings.txt"

#' Read a project's settings file
#'
#' @returns A named list of setting values by input ID, converted to their
#'   types; empty if there is no settings file.
#' @noRd
read_project_settings <- function(project_folder) {
  file <- file.path(project_folder, app_settings_file)
  if (is.null(project_folder) || !file.exists(file)) return(list())
  lines <- tryCatch(readLines(file, warn = FALSE), error = function(e) character())
  lines <- lines[grepl("^[^#].*:", lines)]
  fields <- stats::setNames(
    trimws(sub("^[^:]*:", "", lines)),
    trimws(sub(":.*$", "", lines))
  )
  values <- list()
  for (id in intersect(names(fields), names(app_setting_inputs))) {
    text <- fields[[id]]
    values[[id]] <- switch(app_setting_inputs[[id]],
      numeric = suppressWarnings(as.numeric(text)),
      logical = identical(toupper(text), "TRUE"),
      multiple = if (nzchar(text)) trimws(strsplit(text, ",", fixed = TRUE)[[1]]) else character(),
      text
    )
  }
  values
}

#' Write a project's settings file
#' @noRd
write_project_settings <- function(project_folder, values) {
  text <- vapply(values, function(v) {
    if (length(v) == 0 || (length(v) == 1 && is.na(v))) "" else paste(as.character(v), collapse = ", ")
  }, character(1))
  lines <- c(
    "# FishDiveR app settings for this project, saved when changed and restored when the project is opened.",
    paste0(names(text), ": ", text)
  )
  tryCatch(writeLines(lines, file.path(project_folder, app_settings_file)), error = function(e) NULL)
  invisible(values)
}

#' Keep the project's settings file in step with the app's settings
#'
#' When a project is opened, its saved settings are set in the app. After
#' that, each change to a setting is saved.
#' @noRd
project_settings_server <- function(input, session, state) {
  ids <- names(app_setting_inputs)

  shiny::observeEvent(state$project, {
    values <- read_project_settings(state$project)
    for (id in names(values)) {
      value <- values[[id]]
      if (app_setting_inputs[[id]] == "numeric" && is.na(value)) next
      session$sendInputMessage(id, list(value = value))
      # Settings other modules use straight away
      if (id == "cluster-palette") state$palette <- value
    }
  })

  current <- shiny::reactive(stats::setNames(lapply(ids, function(id) input[[id]]), ids))
  shiny::observeEvent(current(), ignoreInit = TRUE, {
    shiny::req(state$project)
    values <- current()
    values <- values[!vapply(values, is.null, logical(1))]
    write_project_settings(state$project, values)
  })
}

#' Hint of what to do next on each step, from the outputs in the project
#' @noRd
step_hint <- function(step, project_folder, tags) {
  if (is.null(project_folder)) {
    return(if (step == "project") "Start by choosing a project folder: a new, empty folder for a new project." else "Open a project folder in step 1 first.")
  }
  n <- nrow(tags)
  if (n == 0) {
    return(if (step == "project") "Next: add each tag to the tag table, with its archive file, deployment and release times and time zone." else "Add tags in step 1 first.")
  }
  status <- tag_status(tags, project_folder)
  count <- function(x) paste0(sum(x), " of ", n, " tag", if (n > 1) "s")
  sources <- kmeans_sources(project_folder, tags$tag_ID)
  clustered <- length(sources) > 0 && any(file.exists(file.path(sources, "5_k-means", "kmeans_result.rds")))
  switch(step,
    project = paste0(
      n, " tag", if (n > 1) "s", " in the table. ",
      if (all(status$Imported)) "All imported: carry on from step 3." else "Next: import them in step 2."
    ),
    import = if (!all(status$Imported)) {
      paste0(count(status$Imported), " imported. Next: import the rest, then check each record's plot and gaps.")
    } else if (any(nzchar(status$Settings_changed))) {
      "Some tags' settings have changed since they were imported: import them again."
    } else {
      "All tags imported. Check each record's plot, then make the wavelets in step 3."
    },
    wavelets = if (!any(status$Imported)) {
      "Import tags in step 2 first."
    } else if (!all(status$Wavelet[status$Imported])) {
      paste0(count(status$Wavelet), " have a wavelet. Next: make the wavelets of the rest.")
    } else {
      "All imported tags have a wavelet. Next: daily statistics in step 4."
    },
    stats = if (!any(status$Wavelet)) {
      "Make wavelets in step 3 first."
    } else if (!all(status$Daily_stats[status$Wavelet])) {
      paste0(count(status$Daily_stats), " have daily statistics. Next: run the rest.")
    } else {
      "Daily statistics are ready. Next: principal component analysis in step 5."
    },
    pca = if (!any(status$Daily_stats)) {
      "Make daily statistics in step 4 first."
    } else if (length(sources) == 0) {
      "Next: choose the tags to analyse together, check the eigenvalues, and run the PCA."
    } else {
      "PCA results are ready. Next: clustering in step 6."
    },
    clustering = if (length(sources) == 0) {
      "Run the PCA in step 5 first."
    } else if (!clustered) {
      "Next: plot the elbow and silhouette to choose the number of clusters, then run k-means."
    } else {
      "Clusters are ready. Check their stability, then see the results in step 7."
    },
    results = if (!clustered) {
      "Run k-means in step 6 first."
    } else {
      "Plot each tag's record and example days of each cluster, then save the results table and methods text."
    },
    NULL
  )
}

#' Where a step's next-step hint is shown
#' @noRd
hint_output <- function(step) {
  shiny::div(class = "fd-hint", shiny::uiOutput(paste0("hint_", step)))
}

#' Show each step's hint, updated as outputs are made
#' @noRd
step_hints_server <- function(output, state) {
  for (step in app_steps) {
    local({
      s <- step
      output[[paste0("hint_", s)]] <- shiny::renderUI({
        state$refresh
        hint <- step_hint(s, state$project, state$tags)
        if (is.null(hint)) return(NULL)
        shiny::div(
          class = "alert alert-info py-2 px-3 mb-3 small",
          role = "status",
          shiny::icon("lightbulb"), " ", hint
        )
      })
    })
  }
}
