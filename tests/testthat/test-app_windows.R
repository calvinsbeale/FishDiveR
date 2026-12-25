test_that("the app's window settings are turned into import_tag_data()'s window", {
  gps <- example_tag()$GPS
  inputs <- list(
    window = "diel", source = "gps", sunrise_type = "civil", sunset_type = "sunset",
    sunrise_time = "06:00:00", sunset_time = "18:00:00", fixed_no_gps = FALSE, fill_gps = FALSE
  )
  expect_equal(app_window_setting(list(window = "day")), "day")
  expect_equal(app_window_setting(list()), "day")
  expect_equal(app_window_setting(list(window = "12")), 12)

  from_gps <- app_window_setting(inputs, gps)
  expect_equal(from_gps$source, "GPS")
  expect_equal(from_gps$file, gps)
  window <- app_window(from_gps)
  expect_s3_class(window, "FishDiveR_diel_windows")
  expect_equal(window$sunrise_type, "civil")

  # A tag without a GPS file needs fixed times
  expect_true(is.na(app_window_setting(inputs, NA)$source))
  inputs$fixed_no_gps <- TRUE
  expect_equal(app_window_setting(inputs, NA)$source, "fixed")
  expect_equal(app_window_setting(inputs, gps)$source, "GPS")
  inputs$source <- "fixed"
  fixed <- app_window_setting(inputs, gps)
  expect_equal(fixed[c("source", "sunrise_time", "sunset_time")], list(source = "fixed", sunrise_time = "06:00:00", sunset_time = "18:00:00"))
  expect_equal(app_window(fixed)$secs, c(6, 18) * 3600)

  # Compared with the settings saved by import_tag_data()
  expect_true(same_window(NULL, "day"))
  expect_true(same_window(12, 12))
  expect_false(same_window(12, 6))
  expect_false(same_window("day", fixed))
  saved <- window_setting(app_window(from_gps))
  expect_true(same_window(saved, from_gps))
  expect_false(same_window(saved, modifyList(from_gps, list(sunset_type = "civil"))))
  expect_false(same_window(saved, fixed))
  expect_true(same_window(window_setting(app_window(fixed)), fixed))

  expect_equal(day_word(TRUE), "windows")
  expect_equal(day_word(FALSE), "days")
})

test_that("the app imports tags with windows and marks them outdated when the windows change", {
  skip_on_cran()
  skip_if_not_installed("shiny")
  skip_if_not_installed("DT")

  project <- file.path(tempdir(), "app_windows")
  unlink(project, recursive = TRUE)
  dir.create(project)
  state <- shiny::reactiveValues(project = project, tags = example_tag(), refresh = 0)
  archive_file <- file.path(project, "example", "archive_days.rds")

  shiny::testServer(mod_import_server, args = list(state = state), {
    session$setInputs(window = "12", day_start = "0", day_clock = "zone")
    session$setInputs(import_all = 1)
    archive <- readRDS(archive_file)
    expect_equal(sort(unique(archive$window)), c("00:00", "12:00"))
    expect_true(tag_windowed(project, "example"))
    expect_equal(status()$Settings_changed, "")
    expect_match(paste(gap_summary_lines(tag_summary("example")), collapse = "\n"), "Windows kept: 21 of 21")

    session$setInputs(window = "6")
    expect_equal(status()$Settings_changed, "windows")

    # Day and night at the GPS positions; the day start doesn't apply
    session$setInputs(
      window = "diel", day_start = "12", win_source = "gps", win_sunrise_type = "civil", win_sunset_type = "civil",
      win_sunrise_time = "06:00:00", win_sunset_time = "18:00:00"
    )
    expect_equal(gap_settings()$day_start, 0)
    session$setInputs(import_all = 2)
    archive <- readRDS(archive_file)
    expect_equal(sort(unique(archive$window)), c("day", "night"))
    expect_equal(get_day_definition(archive)$window$sunrise_type, "civil")
    expect_equal(status()$Settings_changed, "")
    session$setInputs(win_sunset_type = "nautical")
    expect_equal(status()$Settings_changed, "windows")
    session$setInputs(win_sunset_type = "civil")

    # A tag without a GPS file is skipped, unless it uses fixed times
    tags <- state$tags
    tags$GPS <- NA
    state$tags <- tags
    session$flushReact()
    expect_equal(status()$Settings_changed, "windows")
    session$setInputs(import_all = 3)
    expect_match(paste(import_log(), collapse = "\n"), "example: skipped \\(day and night windows need the tag's GPS file")
    session$setInputs(win_fixed_no_gps = TRUE, win_sunrise_time = "18:00:00", win_sunset_time = "06:00:00")
    expect_false(import_tags(state$tags))
    session$setInputs(win_sunrise_time = "07:00:00", win_sunset_time = "19:00:00", import_all = 4)
    archive <- readRDS(archive_file)
    expect_equal(get_day_definition(archive)$window$source, "fixed")
    starts <- tapply(archive$date, paste(archive$date_only, archive$window), min)
    expect_equal(format(as.POSIXct(starts[["2000-01-01 day"]], origin = "1970-01-01", tz = "UTC"), "%H:%M"), "07:00")
    expect_equal(status()$Settings_changed, "")

    # Back to whole days, from midnight
    session$setInputs(window = "day", day_start = "0")
    expect_equal(status()$Settings_changed, "windows")
    session$setInputs(import_all = 5)
    expect_null(readRDS(archive_file)$window)
    expect_false(tag_windowed(project, "example"))
  })
})

test_that("step 4 says diel statistics can't be used with windows, nor tags mixed", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("DT")

  project <- file.path(tempdir(), "app_windows_stats")
  unlink(project, recursive = TRUE)
  dir.create(project)
  tags <- rbind(example_tag(), transform(example_tag(), tag_ID = "whole"))
  for (i in 1:2) {
    import_tag_data(
      tag_ID = tags$tag_ID[i], tag_deploy_UTC = tags$tag_deploy_UTC[i], tag_release_UTC = tags$tag_release_UTC[i],
      archive = tags$archive[i], time_zone = "UTC", window = if (i == 1) 12 else "day",
      output = TRUE, output_folder = project, verbose = FALSE
    )
  }
  state <- shiny::reactiveValues(project = project, tags = tags, refresh = 0)

  shiny::testServer(mod_stats_server, args = list(state = state), {
    session$setInputs(diel = TRUE, diel_source = "gps", fixed_no_gps = FALSE)
    expect_equal(tag_info()$windowed, c(TRUE, FALSE))
    expect_match(diel_problems(tag_info()), "can't be used with the windows of example", all = FALSE)
    expect_length(grep("windows", diel_problems(tag_info()[2, ])), 0)
    warnings <- paste(as.character(output$warnings), collapse = "")
    expect_match(warnings, "The days of example are split into windows and those of whole aren")
    session$setInputs(diel = FALSE)
    expect_length(diel_problems(tag_info()), 0)
  })
})
