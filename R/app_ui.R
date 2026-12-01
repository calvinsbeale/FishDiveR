# User interface and top-level server for the FishDiveR app (run_app).
# Each pipeline step is a shiny module in its own app_mod_*.R file.

#' App user interface
#' @noRd
app_ui <- function() {
  bslib::page_navbar(
    title = "FishDiveR",
    window_title = "FishDiveR",
    id = "steps",
    theme = bslib::bs_theme(version = 5, primary = "#1B6A8F"),
    # Let pages grow and scroll, so stacked cards in narrow windows don't overlap
    fillable = FALSE,
    header = shiny::tagList(app_css(), job_panel_ui()),
    bslib::nav_panel(
      "1. Project & tags",
      value = "project",
      hint_output("project"),
      mod_project_ui("project"),
      next_button("project")
    ),
    bslib::nav_panel(
      "2. Import",
      value = "import",
      hint_output("import"),
      mod_import_ui("import"),
      next_button("import")
    ),
    bslib::nav_panel(
      "3. Wavelets",
      value = "wavelets",
      hint_output("wavelets"),
      mod_wavelet_ui("wavelet"),
      next_button("wavelets")
    ),
    bslib::nav_panel(
      "4. Daily stats",
      value = "stats",
      hint_output("stats"),
      mod_stats_ui("stats"),
      next_button("stats")
    ),
    bslib::nav_panel(
      "5. PCA",
      value = "pca",
      hint_output("pca"),
      mod_pca_ui("pca"),
      next_button("pca")
    ),
    bslib::nav_panel(
      "6. Clustering",
      value = "clustering",
      hint_output("clustering"),
      mod_cluster_ui("cluster"),
      next_button("clustering")
    ),
    bslib::nav_panel(
      "7. Results",
      value = "results",
      hint_output("results"),
      mod_results_ui("results")
    ),
    bslib::nav_spacer(),
    bslib::nav_item(shiny::textOutput("project_label", inline = TRUE))
  )
}

#' App server
#'
#' @param project_folder Optional project folder to open on launch.
#' @noRd
app_server <- function(project_folder = NULL) {
  function(input, output, session) {
    # Shared state across steps: the project folder, the tag table, and a
    # counter bumped whenever a step writes new outputs
    state <- shiny::reactiveValues(
      project = NULL,
      tags = empty_tag_metadata(),
      refresh = 0,
      palette = "default",
      # The running job, if any (start_job())
      job = NULL,
      # Which step of Run all is running, if any (run_all_server())
      run_all = NULL
    )

    if (!is.null(project_folder)) {
      project <- normalizePath(project_folder, winslash = "/")
      state$project <- project
      state$tags <- read_tag_metadata(file.path(project, "tag_metadata.csv"))
    }

    output$project_label <- shiny::renderText({
      if (is.null(state$project)) "No project folder open" else paste("Project:", state$project)
    })

    # Next buttons move to the following step
    lapply(seq_len(length(app_steps) - 1), function(i) {
      shiny::observeEvent(input[[paste0("next_", app_steps[i])]], {
        bslib::nav_select("steps", app_steps[i + 1])
      })
    })

    mod_project_server("project", state)
    # Steps 2 to 4 return how to run them for Run all
    import_step <- mod_import_server("import", state)
    wavelet_step <- mod_wavelet_server("wavelet", state)
    stats_step <- mod_stats_server("stats", state)
    mod_pca_server("pca", state)
    mod_cluster_server("cluster", state)
    mod_results_server("results", state)

    # Keep each step's settings in the project, and show what to do next
    project_settings_server(input, session, state)
    step_hints_server(output, state)

    # Long steps run in a separate R process, shown in a panel with a Stop button
    job_server(input, output, session, state)
    run_all_server(input, state, list(
      import = import_step$run_pending, wavelets = wavelet_step$run_pending, `daily stats` = stats_step$run_pending
    ))
  }
}
