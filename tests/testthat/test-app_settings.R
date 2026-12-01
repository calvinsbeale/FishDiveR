test_that("project settings are saved and read back with their types", {
  project <- file.path(tempdir(), "app_settings")
  unlink(project, recursive = TRUE)
  dir.create(project)
  expect_equal(read_project_settings(project), list())

  values <- list(
    "import-max_fill" = 10, "import-day_start" = "12", "stats-diel" = TRUE, "stats-sunrise_time" = "06:30:00",
    "pca-stats" = c("power_mean", "amplitude_mean"), "cluster-seed" = NA, "not-a-setting" = "x"
  )
  write_project_settings(project, values)
  expect_true(file.exists(file.path(project, app_settings_file)))
  read <- read_project_settings(project)
  expect_equal(read[["import-max_fill"]], 10)
  expect_equal(read[["import-day_start"]], "12")
  expect_true(read[["stats-diel"]])
  expect_equal(read[["stats-sunrise_time"]], "06:30:00")
  expect_equal(read[["pca-stats"]], c("power_mean", "amplitude_mean"))
  expect_true(is.na(read[["cluster-seed"]]))
  expect_null(read[["not-a-setting"]])
  unlink(project, recursive = TRUE)
})

test_that("the app restores a project's settings and saves changes", {
  skip_if_not_installed("shiny")
  project <- file.path(tempdir(), "app_settings_server")
  unlink(project, recursive = TRUE)
  dir.create(project)
  write_project_settings(project, list("cluster-palette" = "colourblind", "stats-surface_threshold" = 2))

  server <- function(input, output, session) {
    state <- shiny::reactiveValues(project = NULL, tags = empty_tag_metadata(), refresh = 0, palette = "default")
    project_settings_server(input, session, state)
    step_hints_server(output, state)
  }
  shiny::testServer(server, {
    session$setInputs("cluster-palette" = "default", "stats-surface_threshold" = 7.5)
    state$project <- project
    session$flushReact()
    # Restored as the project opens
    expect_equal(state$palette, "colourblind")
    # Changes are saved
    session$setInputs("stats-surface_threshold" = 3)
    expect_equal(read_project_settings(project)[["stats-surface_threshold"]], 3)
  })
  unlink(project, recursive = TRUE)
})

test_that("each step hints at what to do next", {
  expect_match(step_hint("project", NULL, empty_tag_metadata()), "choosing a project folder")
  expect_match(step_hint("import", NULL, empty_tag_metadata()), "Open a project folder")

  project <- file.path(tempdir(), "app_hints")
  unlink(project, recursive = TRUE)
  dir.create(project)
  expect_match(step_hint("project", project, empty_tag_metadata()), "add each tag")
  tag <- example_tag()
  expect_match(step_hint("import", project, tag), "0 of 1 tag imported")
  suppressMessages(import_tag_data(
    tag_ID = tag$tag_ID, tag_deploy_UTC = tag$tag_deploy_UTC, tag_release_UTC = tag$tag_release_UTC,
    archive = tag$archive, time_zone = tag$time_zone, output = TRUE, output_folder = project
  ))
  expect_match(step_hint("import", project, tag), "All tags imported")
  expect_match(step_hint("wavelets", project, tag), "0 of 1 tag have a wavelet")
  expect_match(step_hint("clustering", project, tag), "Run the PCA in step 5 first")
  unlink(project, recursive = TRUE)
})
