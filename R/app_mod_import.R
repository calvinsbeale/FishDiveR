# App step 2: import tag archives and plot each tag's depth record.

# Time bins for the fast preview: about two points per pixel across the plot
preview_bins <- 2000

# Date break choices offered for the depth record plot; others can be typed
date_break_choices <- c("6 hour", "12 hour", "1 day", "2 day", "7 day", "14 day", "28 day", "1 month", "2 month", "3 month", "6 month")

# What to analyse: whole days, or windows (see import_tag_data()'s window)
window_choices <- c(
  "Whole days" = "day",
  "Day and night separately" = "diel",
  stats::setNames(as.character(c(12, 8, 6, 4, 3, 2, 1)), paste0(c(12, 8, 6, 4, 3, 2, 1), "-hour windows"))
)

#' @noRd
mod_import_ui <- function(id) {
  ns <- shiny::NS(id)

  bslib::layout_columns(
    col_widths = bslib::breakpoints(sm = 12, xl = c(4, 8)),
    bslib::card(
      bslib::card_header("Import tag archives"),
      shiny::p(
        "Crops each archive to full local days between deployment and release, puts it on a regular time grid, and",
        "saves it to the tag's folder."
      ),
      bslib::layout_column_wrap(
        width = "180px",
        fill = FALSE,
        shiny::numericInput(
          ns("max_fill"),
          shiny::tagList(
            "Fill gaps up to (min) ",
            help_tip(paste(
              "Gaps up to this long, from one record to the next, are filled by straight-line interpolation and analysed,",
              "with a warning. Longer gaps are left out of the statistics, as is the wavelet power near them",
              "(about 1.35 times each period either side). At most 360 minutes (6 hours)."
            ))
          ),
          value = 5, min = 0, max = 360, step = 1
        ),
        shiny::numericInput(
          ns("min_coverage"),
          shiny::tagList(
            "Keep days with at least (%) ",
            help_tip(paste(
              "Days with less than this percentage of real (not filled) records are left out of the statistics.",
              "A day with a 6 hour gap has 75%."
            ))
          ),
          value = 70, min = 0, max = 100, step = 5
        )
      ),
      bslib::layout_column_wrap(
        width = "180px",
        fill = FALSE,
        shiny::selectInput(
          ns("window"),
          shiny::tagList(
            "Analyse ",
            help_tip(paste(
              "Whole days, or shorter windows that are each analysed and clustered like a day, to find behaviour that",
              "changes within a day. Day and night windows run from sunrise to sunset and from sunset to the next",
              "sunrise, so their lengths change with the seasons; each night has the date it starts on. Diel",
              "statistics (step 4) can't be used with windows, and tags can only be clustered together if all are",
              "imported with the same windows."
            ), wide = TRUE)
          ),
          choices = window_choices
        ),
        shiny::selectInput(
          ns("depth_sign"),
          shiny::tagList(
            "Depths below the surface are ",
            help_tip(paste(
              "Most tags record depth as positive numbers, but some record it as negative numbers. 'Detected'",
              "reverses the depths if most are below 0, with a warning. Depths then above the surface,",
              "usually small errors of the pressure sensor, are set to 0 m and reported."
            ))
          ),
          choices = c("Detected" = "auto", "Positive numbers" = "positive", "Negative numbers" = "negative")
        ),
        shiny::selectInput(
          ns("surface_offset"),
          shiny::tagList(
            "Surface offset ",
            help_tip(paste(
              "Corrects the depths for the depth the tag reads at the surface, which can drift during a deployment",
              "(zero-offset correction). 'Fixed offset' subtracts one depth from every record, e.g. what the tag read",
              "on deck before deployment. 'Estimate drift' takes the surface reading of each window of time as the 2nd",
              "percentile of its depths, if it is within the range set, and subtracts it, interpolated between windows.",
              "It suits animals that reach the surface in most windows: for animals that stay deep for days, keep the",
              "range near 0 m or use a fixed offset. See ?surface_drift."
            ), wide = TRUE)
          ),
          choices = c("None" = "none", "Fixed offset" = "fixed", "Estimate drift" = "drift")
        )
      ),
      shiny::conditionalPanel(
        "input.surface_offset == 'fixed'",
        ns = ns,
        bslib::layout_column_wrap(
          width = "180px",
          fill = FALSE,
          shiny::numericInput(
            ns("offset_m"),
            shiny::tagList("Offset to subtract (m) ", help_tip("The depth the tag reads at the surface: positive if it reads below it, negative if above.")),
            value = 0, min = -100, max = 100, step = 0.1
          )
        )
      ),
      shiny::conditionalPanel(
        "input.surface_offset == 'drift'",
        ns = ns,
        bslib::layout_column_wrap(
          width = "180px",
          fill = FALSE,
          shiny::numericInput(ns("drift_hours"), "Window (hours)", value = 24, min = 1, max = 744, step = 1),
          shiny::numericInput(
            ns("drift_min"),
            shiny::tagList("Surface reading from (m) ", help_tip("The shallowest and deepest a window's surface reading can be. A window whose reading is outside them, as the animal didn't reach the surface, gets the offset of the windows either side.")),
            value = -5, step = 0.5
          ),
          shiny::numericInput(ns("drift_max"), "to (m)", value = 2, step = 0.5)
        )
      ),
      # Diel windows start at sunrise and sunset, not at a time of day
      shiny::conditionalPanel(
        "input.window != 'diel'",
        ns = ns,
        bslib::layout_column_wrap(
          width = "180px",
          fill = FALSE,
          shiny::selectInput(
            ns("day_start"),
            shiny::tagList(
              "Days run from ",
              help_tip(paste(
                "Noon-to-noon days keep each night whole, which suits nocturnal and crepuscular animals.",
                "Each day is labelled with the date it starts on. Every later step uses the same days."
              ))
            ),
            choices = c("Midnight to midnight" = "0", "Noon to noon" = "12")
          ),
          shiny::selectInput(
            ns("day_clock"),
            shiny::tagList(
              "Time of day ",
              help_tip(paste(
                "Local solar time starts each day at solar midnight (or noon), when the sun is lowest (or highest),",
                "at each day's longitude from the tag's GPS file. Days then stay in step with the sun as the animal",
                "moves east or west, which one time zone does not."
              ))
            ),
            choices = c("Tag's time zone" = "zone", "Local solar time (GPS file)" = "solar")
          )
        )
      ),
      shiny::conditionalPanel(
        "input.window == 'diel'",
        ns = ns,
        shiny::radioButtons(
          ns("win_source"), "Day and night windows from",
          choices = c("Each tag's GPS file" = "gps", "Fixed times for all tags" = "fixed"),
          inline = TRUE
        ),
        shiny::conditionalPanel(
          "input.win_source == 'gps'",
          ns = ns,
          bslib::layout_column_wrap(
            width = "200px",
            fill = FALSE,
            shiny::selectInput(
              ns("win_sunrise_type"),
              shiny::tagList("Day starts at ", help_tip(sun_type_tip("sunrise"), wide = TRUE)),
              choices = sun_type_choices("sunrise")
            ),
            shiny::selectInput(
              ns("win_sunset_type"),
              shiny::tagList("Night starts at ", help_tip(sun_type_tip("sunset"), wide = TRUE)),
              choices = sun_type_choices("sunset")
            )
          ),
          shiny::checkboxInput(
            ns("win_fill_gps"), width = "100%",
            shiny::tagList(
              "Fill gaps of up to 7 days in GPS files ",
              help_tip(paste(
                "Days without a position are filled along a straight line between the positions either side.",
                "Without this, a GPS file with missing days stops the tag's import with an error listing them."
              ))
            )
          ),
          shiny::checkboxInput(
            ns("win_fixed_no_gps"), width = "100%",
            shiny::tagList(
              "Tags without a GPS file use fixed times ",
              help_tip("Tags with a GPS file use it; tags without one use the fixed sunrise and sunset times below.")
            )
          )
        ),
        shiny::conditionalPanel(
          "input.win_source == 'fixed' || input.win_fixed_no_gps",
          ns = ns,
          bslib::layout_column_wrap(
            width = "160px",
            fill = FALSE,
            masked_input(ns("win_sunrise_time"), "Fixed sunrise (local)", pattern = "hh:mm:ss", value = "06:00:00"),
            masked_input(ns("win_sunset_time"), "Fixed sunset (local)", pattern = "hh:mm:ss", value = "18:00:00")
          )
        )
      ),
      shiny::uiOutput(ns("outdated_note")),
      DT::DTOutput(ns("tag_table"), fill = FALSE),
      shiny::div(
        shiny::actionButton(ns("import_selected"), "Import selected", class = "btn-primary"),
        shiny::actionButton(ns("import_all"), "Import all"),
        shiny::actionButton(ns("remove_selected"), "Remove selected")
      ),
      shiny::uiOutput(ns("sampling_details")),
      shiny::h6("Log", class = "mt-3"),
      shiny::verbatimTextOutput(ns("log"))
    ),
    bslib::navset_card_underline(
      bslib::nav_panel(
        "Depth record",
        depth_record_panel(ns)
      ),
      bslib::nav_panel(
        "Time at depth & temperature",
        time_at_panel(ns)
      ),
      bslib::nav_panel(
        "Tag fate",
        fate_panel(ns)
      )
    )
  )
}

#' Sidebar and plot of the depth record tab
#' @noRd
depth_record_panel <- function(ns) {
  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      width = 300,
      shiny::selectInput(ns("plot_tag"), "Tag", choices = NULL),
      shiny::radioButtons(
        ns("downsample"), "Points to plot",
        choiceNames = list(
          shiny::tagList(
            "Fast preview ",
            help_tip(paste0(
              "Splits the record into ", format(preview_bins, big.mark = ","), " time slices and plots only the ",
              "shallowest and deepest record in each. Every dive's extremes are kept, and long deployments plot ",
              "in about a second."
            ))
          ),
          "Every n records",
          "Every n seconds"
        ),
        choiceValues = c("minmax", "n", "s")
      ),
      shiny::conditionalPanel(
        "input.downsample != 'minmax'",
        ns = ns,
        shiny::numericInput(ns("every"), "n", value = 10, min = 1, step = 1)
      ),
      shiny::dateRangeInput(ns("x_lim"), "Dates"),
      bslib::layout_column_wrap(
        width = "120px",
        fill = FALSE,
        shiny::numericInput(ns("y_max"), "Max depth (m)", value = 250, min = 1),
        shiny::numericInput(ns("y_step"), "Depth ticks (m)", value = 50, min = 1)
      ),
      shiny::selectizeInput(
        ns("date_breaks"), "Date breaks",
        choices = date_break_choices, selected = "1 day",
        options = list(create = TRUE)
      ),
      shiny::checkboxInput(ns("colour_temp"), shiny::tagList(
        "Colour by temperature ",
        help_tip("Colours the depth record from blue (cold) to red (warm). Needs the tag's temperature column, set in step 1.")
      )),
      shiny::checkboxInput(ns("no_axis_titles"), "Remove axis titles"),
      shiny::actionButton(ns("create_plot"), "Create plot", class = "btn-primary"),
      shiny::actionButton(ns("save_plot"), "Save PNG to tag folder")
    ),
    shiny::uiOutput(ns("plot_note")),
    shiny::plotOutput(ns("tdr_plot"), height = "500px", fill = FALSE)
  )
}

#' Sidebar and plot of the time at depth and temperature tab
#' @noRd
time_at_panel <- function(ns) {
  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      width = 300,
      shiny::selectInput(ns("ta_tag"), "Tag", choices = NULL),
      shiny::radioButtons(ns("ta_variable"), "Time at", choices = c(Depth = "depth", Temperature = "temp")),
      shiny::radioButtons(ns("ta_by"), "For", choices = c("The whole record" = "all", "Each month" = "month", "Each day" = "day")),
      shiny::numericInput(
        ns("ta_width"),
        shiny::tagList(
          shiny::HTML("Range width (m or &deg;C) "),
          help_tip(paste(
            "Width of each depth or temperature range. Leave blank for about 12 ranges of round values covering the",
            "middle 99.8% of the record, with one wider range at each end for the rest."
          ))
        ),
        value = NA, min = 0
      ),
      shiny::checkboxInput(ns("ta_no_axis_titles"), "Remove axis titles"),
      shiny::actionButton(ns("ta_create"), "Create plot", class = "btn-primary"),
      shiny::actionButton(ns("ta_save"), "Save PNG to tag folder")
    ),
    shiny::uiOutput(ns("ta_note")),
    shiny::uiOutput(ns("ta_plot_ui"))
  )
}

#' Sidebar and plot of the tag fate tab
#' @noRd
fate_panel <- function(ns) {
  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      width = 300,
      shiny::selectInput(ns("fate_tag"), "Tag", choices = NULL),
      bslib::layout_column_wrap(
        width = "120px",
        fill = FALSE,
        shiny::numericInput(
          ns("fate_still_range"),
          shiny::tagList("Still within (m) ", help_tip("Depths that stay within this range count as not changing.")),
          value = 5, min = 0.1, step = 0.5
        ),
        shiny::numericInput(
          ns("fate_still_hours"),
          shiny::tagList("For (hours) ", help_tip("The fewest hours in a row for a period at the surface or still at depth.")),
          value = 24, min = 1, step = 1
        ),
        shiny::numericInput(
          ns("fate_surface"),
          shiny::tagList("Surface to (m) ", help_tip("A still period with a median depth no deeper than this is at the surface.")),
          value = 2, min = 0, step = 0.5
        ),
        shiny::numericInput(
          ns("fate_warm_margin"),
          shiny::tagList(shiny::HTML("Warmer by (&deg;C) "), help_tip(paste(
            "An hour is warm if every temperature in it is more than this much warmer than any the tag recorded on earlier days.",
            "Needs the tag's temperature column, set in step 1."
          ))),
          value = 2, min = 0, step = 0.5
        ),
        shiny::numericInput(
          ns("fate_warm_hours"),
          shiny::tagList("Warm for (hours) ", help_tip("The fewest warm hours in a row for a warm period.")),
          value = 3, min = 1, step = 1
        )
      ),
      shiny::actionButton(ns("fate_check"), "Check", class = "btn-primary"),
      shiny::actionButton(ns("fate_save"), "Save PNG to tag folder")
    ),
    shiny::p(
      class = "text-muted",
      "Looks for periods that may not be the animal's own behaviour: the tag floating at the surface after coming off, ",
      "staying at one depth (a dead animal, or a shed tag, on the bottom), or warmer than the water (eaten by a warm-bodied predator). ",
      "These are signs to check, not proof: animals also rest at the surface or on the bottom. The check is saved with the tag, ",
      "and described in the methods text. See ?check_tag_fate."
    ),
    shiny::tagAppendAttributes(shiny::verbatimTextOutput(ns("fate_summary")), style = "white-space: pre-wrap;"),
    shiny::plotOutput(ns("fate_plot"), height = "420px", fill = FALSE)
  )
}

#' @noRd
mod_import_server <- function(id, state) {
  shiny::moduleServer(id, function(input, output, session) {
    import_log <- shiny::reactiveVal(character())
    remove_tags <- remove_tags_server(input, session, state)

    # Gap settings, if valid (the import_tag_data() defaults until set)
    gap_settings <- shiny::reactive({
      max_fill <- if (is.null(input$max_fill)) 5 else input$max_fill
      min_coverage <- if (is.null(input$min_coverage)) 70 else input$min_coverage
      # Day and night windows start at sunrise and sunset, so the day start
      # and time of day don't apply (and are hidden)
      diel <- identical(input$window, "diel")
      list(
        max_fill = if (is.numeric(max_fill) && !is.na(max_fill) && max_fill >= 0 && max_fill <= 360) max_fill else NA,
        min_coverage = if (is.numeric(min_coverage) && !is.na(min_coverage) && min_coverage >= 0 && min_coverage <= 100) min_coverage else NA,
        day_start = if (is.null(input$day_start) || diel) 0 else as.numeric(input$day_start),
        solar = !diel && identical(input$day_clock, "solar"),
        depth_sign = if (is.null(input$depth_sign)) "auto" else input$depth_sign,
        surface_offset = app_surface_offset(input$surface_offset, input$offset_m, input$drift_hours, input$drift_min, input$drift_max),
        window = list(
          window = if (is.null(input$window)) "day" else input$window,
          source = if (is.null(input$win_source)) "gps" else input$win_source,
          sunrise_type = input$win_sunrise_type,
          sunset_type = input$win_sunset_type,
          sunrise_time = input$win_sunrise_time,
          sunset_time = input$win_sunset_time,
          fixed_no_gps = isTRUE(input$win_fixed_no_gps),
          fill_gps = isTRUE(input$win_fill_gps)
        )
      )
    })

    # Each tag's window setting (see app_window_setting())
    tag_window <- function(gaps, tag) {
      app_window_setting(gaps$window, state$tags$GPS[match(tag, state$tags$tag_ID)])
    }

    status <- shiny::reactive({
      state$refresh
      shiny::req(state$project)
      status <- tag_status(state$tags, state$project)
      # Also outdated if imported with other gap settings
      gaps <- gap_settings()
      if (!is.na(gaps$max_fill) && !is.na(gaps$min_coverage)) {
        gap_changed <- vapply(status$tag_ID, function(tag) {
          paste(changed_gap_settings(
            tag, state$project, gaps$max_fill, gaps$min_coverage, gaps$day_start, gaps$solar, gaps$depth_sign,
            window = tag_window(gaps, tag), surface_offset = gaps$surface_offset
          ), collapse = ", ")
        }, character(1))
        both <- nzchar(status$Settings_changed) & nzchar(gap_changed)
        status$Settings_changed <- paste0(status$Settings_changed, ifelse(both, ", ", ""), gap_changed)
      }
      status
    })

    output$tag_table <- DT::renderDT({
      shiny::validate(shiny::need(state$project, "Open a project folder in step 1."))
      shiny::validate(shiny::need(nrow(state$tags) > 0, "Add tags in step 1."))
      display <- data.frame(
        `Tag ID` = status()$tag_ID,
        Imported = ifelse(status()$Imported, ifelse(nzchar(status()$Settings_changed), "Outdated", "Yes"), ""),
        Sampling = vapply(seq_len(nrow(status())), function(i) {
          if (status()$Imported[i]) sampling_status(tag_sampling(status()$tag_ID[i])) else ""
        }, character(1)),
        `Days kept` = vapply(seq_len(nrow(status())), function(i) {
          if (status()$Imported[i]) days_kept_text(tag_summary(status()$tag_ID[i])) else ""
        }, character(1)),
        check.names = FALSE
      )
      DT::datatable(display, selection = "multiple", rownames = FALSE, fillContainer = FALSE, options = list(dom = "t", pageLength = 1000))
    })

    # Tags whose settings changed in step 1 since they were imported
    output$outdated_note <- shiny::renderUI({
      outdated <- status()[nzchar(status()$Settings_changed), , drop = FALSE]
      shiny::req(nrow(outdated) > 0)
      shiny::div(
        class = "alert alert-warning",
        shiny::strong("Re-import to use the current settings:"),
        shiny::tags$ul(lapply(seq_len(nrow(outdated)), function(i) {
          shiny::tags$li(paste0(outdated$tag_ID[i], ": ", outdated$Settings_changed[i], " changed since import"))
        }))
      )
    })

    # Summary and sampling report of an imported tag (cached)
    tag_summary <- function(tag) archive_summary(file.path(state$project, tag, "archive_days.rds"))
    tag_sampling <- function(tag) tag_summary(tag)$sampling

    output$sampling_details <- shiny::renderUI({
      rows <- input$tag_table_rows_selected
      shiny::req(length(rows) == 1, isTRUE(status()$Imported[rows]))
      tag <- status()$tag_ID[rows]
      shiny::tagList(
        shiny::h6(
          paste("Sampling check:", tag),
          help_tip(paste(
            "Checks the archive's records for a constant sampling interval, before they were put on a regular grid,",
            "then says how gaps were filled and which days are kept. See ?sampling_report and ?regularise_archive."
          )),
          class = "mt-3"
        ),
        shiny::tags$pre(paste(c(
          utils::capture.output(print(tag_sampling(tag), max_rows = 20)), "",
          gap_summary_lines(tag_summary(tag))
        ), collapse = "\n"))
      )
    })

    output$log <- shiny::renderText({
      log <- import_log()
      if (length(log) == 0) "Nothing imported yet this session." else paste(log, collapse = "\n")
    })

    selected_rows <- function() {
      rows <- input$tag_table_rows_selected
      if (length(rows) == 0) {
        shiny::showNotification("Select one or more tags in the table first.", type = "error")
      }
      rows
    }

    # Returns whether the import started. then: see start_job()
    import_tags <- function(tags, then = NULL) {
      if (job_running(state)) return(FALSE)
      gaps <- gap_settings()
      if (identical(gaps$surface_offset, NA)) {
        shiny::showNotification(
          "Enter a surface offset from -100 to 100 m, or for drift a window of 1 to 744 hours and a surface reading range with the shallowest first.",
          type = "error", duration = 10
        )
        return(FALSE)
      }
      if (is.na(gaps$max_fill) || is.na(gaps$min_coverage)) {
        shiny::showNotification(
          "Fill gaps up to 0 to 360 minutes, and keep days with 0 to 100% of their records.",
          type = "error", duration = 10
        )
        return(FALSE)
      }
      fixed_times <- vapply(tags$tag_ID, function(tag) {
        window <- tag_window(gaps, tag)
        is.list(window) && identical(window$source, "fixed")
      }, logical(1))
      is_time <- function(x) isTRUE(grepl("^\\d{2}:\\d{2}:\\d{2}$", x))
      if (any(fixed_times) && !(is_time(gaps$window$sunrise_time) && is_time(gaps$window$sunset_time) &&
        gaps$window$sunrise_time < gaps$window$sunset_time)) {
        shiny::showNotification("Enter fixed sunrise and sunset times as hh:mm:ss, with sunrise first.", type = "error", duration = 10)
        return(FALSE)
      }
      # Tags that can't be imported are listed in the log, and not run
      log <- character()
      units <- list()
      for (i in seq_len(nrow(tags))) {
        tag <- tags[i, ]
        problems <- validate_tag(tag)
        if (gaps$solar && (is.na(tag$GPS) || !nzchar(tag$GPS) || !file.exists(tag$GPS))) {
          problems <- c(problems, "local solar time needs the tag's GPS file")
        }
        window <- tag_window(gaps, tag$tag_ID)
        if (is.list(window) && is.na(window$source)) {
          problems <- c(problems, "day and night windows need the tag's GPS file, or fixed times for tags without one")
        }
        if (length(problems) > 0) {
          log <- c(log, paste0("== ", tag$tag_ID, ": skipped (", paste(problems, collapse = "; "), ")"), "")
          next
        }
        units[[length(units) + 1]] <- job_unit(
          tag$tag_ID,
          function(..., window_setting) {
            import_tag_data(..., window = app_window(window_setting))
            invisible(NULL)
          },
          args = list(
            window_setting = window,
            tag_ID = tag$tag_ID,
            tag_deploy_UTC = tag$tag_deploy_UTC,
            tag_release_UTC = tag$tag_release_UTC,
            archive = tag$archive,
            date_time_col = tag$date_time_col,
            depth_col = tag$depth_col,
            temp_col = tag$temp_col,
            time_zone = tag$time_zone,
            max_fill_mins = gaps$max_fill,
            min_coverage = gaps$min_coverage,
            depth_sign = gaps$depth_sign,
            surface_offset = gaps$surface_offset,
            day_start = gaps$day_start,
            solar_longitude = if (gaps$solar) tag$GPS else NULL,
            output = TRUE,
            output_folder = state$project,
            verbose = TRUE
          )
        )
      }
      import_log(log)
      if (length(units) == 0) return(FALSE)

      start_job(
        state, "Importing", units, unit_name = "tag", then = then,
        on_result = function(res) {
          import_log(c(import_log(), job_result_lines(res, "imported")))
          state$refresh <- state$refresh + 1
        },
        on_done = function(results, status, note) {
          import_log(c(import_log(), note))
          # A unit stopped part way may have changed its files
          if (status != "done") state$refresh <- state$refresh + 1
        }
      )
    }

    shiny::observeEvent(input$import_selected, {
      rows <- selected_rows()
      if (length(rows) > 0) import_tags(state$tags[rows, , drop = FALSE])
    })

    shiny::observeEvent(input$import_all, {
      shiny::req(state$project, nrow(state$tags) > 0)
      import_tags(state$tags)
    })

    shiny::observeEvent(input$remove_selected, {
      if (job_running(state)) return()
      rows <- selected_rows()
      if (length(rows) > 0) remove_tags(state$tags$tag_ID[rows])
    })

    ## Depth record plot
    imported_tags <- shiny::reactive(status()$tag_ID[status()$Imported])

    shiny::observe({
      choices <- imported_tags()
      current <- shiny::isolate(input$plot_tag)
      shiny::updateSelectInput(session, "plot_tag", choices = choices, selected = if (isTRUE(current %in% choices)) current else choices[1])
    })

    archive_info <- shiny::reactive({
      shiny::req(input$plot_tag)
      state$refresh
      archive <- readRDS(file.path(state$project, input$plot_tag, "archive_days.rds"))
      list(max_depth = max(archive$depth), dates = range(archive$date_only), has_temp = has_temperature(archive))
    })

    # Reset the plot settings to suit each tag
    shiny::observeEvent(archive_info(), {
      info <- archive_info()
      axis <- default_depth_axis(info$max_depth)
      shiny::updateNumericInput(session, "y_max", value = axis[["max"]])
      shiny::updateNumericInput(session, "y_step", value = axis[["step"]])
      shiny::updateDateRangeInput(session, "x_lim", start = info$dates[1], end = info$dates[2], min = info$dates[1], max = info$dates[2])
      breaks <- default_date_breaks(as.numeric(diff(info$dates)) + 1)
      shiny::updateSelectizeInput(session, "date_breaks", choices = union(date_break_choices, input$date_breaks), selected = breaks)
    })

    # Plot settings. The plot is only redrawn when Create plot is clicked, as
    # large archives can take a while to plot
    plot_settings <- shiny::reactive(list(
      tag = input$plot_tag,
      downsample = input$downsample,
      every = input$every,
      x_lim = input$x_lim,
      y_max = input$y_max,
      y_step = input$y_step,
      date_breaks = input$date_breaks,
      colour_temp = input$colour_temp,
      no_axis_titles = input$no_axis_titles
    ))
    plotted_settings <- shiny::reactiveVal(NULL)

    run_plot_TDR <- function(settings) {
      dates <- archive_info()$dates
      x_lim <- as.Date(settings$x_lim)
      x_lim <- if (length(x_lim) != 2 || anyNA(x_lim) || identical(x_lim, dates)) NULL else as.character(x_lim)

      run_logged(plot_TDR(
        rds_file = file.path(settings$tag, "archive_days.rds"),
        data_folder = state$project,
        every_nth = if (settings$downsample == "n") settings$every else 1,
        every_s = if (settings$downsample == "s") settings$every else 0,
        minmax_bins = if (settings$downsample == "minmax") preview_bins else 0,
        X_lim = x_lim,
        Y_lim = c(0, settings$y_max, settings$y_step),
        date_breaks = settings$date_breaks,
        colour_temp = isTRUE(settings$colour_temp)
      ))
    }

    tdr_plot <- shiny::bindEvent(shiny::reactive({
      settings <- plot_settings()
      plotted_settings(settings)
      shiny::validate(shiny::need(settings$tag, "Import a tag to plot its depth record."))
      shiny::validate(shiny::need(
        (settings$downsample == "minmax" || isTRUE(settings$every > 0)) &&
          isTRUE(settings$y_max > 0) && isTRUE(settings$y_step > 0) &&
          isTRUE(nzchar(settings$date_breaks)),
        "Fill in all the plot settings."
      ))
      shiny::validate(shiny::need(!isTRUE(settings$colour_temp) || archive_info()$has_temp, no_temperature_message))

      res <- run_plot_TDR(settings)
      shiny::validate(shiny::need(res$ok, paste(res$log, collapse = "\n")))

      plot <- attr(res$value, "TDR_plot")
      if (isTRUE(settings$no_axis_titles)) {
        plot <- plot + ggplot2::theme(axis.title = ggplot2::element_blank())
      }
      plot
    }), input$create_plot)

    output$plot_note <- shiny::renderUI({
      plotted <- plotted_settings()
      if (is.null(plotted)) {
        shiny::p(class = "text-muted", "Choose the plot settings, then click Create plot.")
      } else if (!identical(plotted, plot_settings())) {
        shiny::p(class = "text-warning", "Settings have changed. Click Create plot to update the plot.")
      }
    })

    output$tdr_plot <- shiny::renderPlot(
      {
        shiny::req(input$create_plot)
        tdr_plot()
      },
      res = 96
    )

    # Save the plot as shown, at the plot_TDR() default size
    shiny::observeEvent(input$save_plot, {
      plotted <- plotted_settings()
      if (is.null(plotted)) {
        shiny::showNotification("Create a plot first.", type = "error")
        return()
      }
      file <- file.path(state$project, plotted$tag, "tag_archive.png")
      saved <- tryCatch(
        {
          ggplot2::ggsave(file, plot = tdr_plot(), width = 12, height = 6, dpi = 300)
          TRUE
        },
        error = function(e) {
          shiny::showNotification(conditionMessage(e), type = "error", duration = 10)
          FALSE
        }
      )
      if (saved) shiny::showNotification(paste("Saved", file))
    })

    ## Time at depth and temperature
    shiny::observe({
      choices <- imported_tags()
      current <- shiny::isolate(input$ta_tag)
      shiny::updateSelectInput(session, "ta_tag", choices = choices, selected = if (isTRUE(current %in% choices)) current else choices[1])
    })

    ta_settings <- shiny::reactive(list(
      tag = input$ta_tag,
      variable = input$ta_variable,
      by = input$ta_by,
      width = input$ta_width,
      no_axis_titles = input$ta_no_axis_titles
    ))
    ta_plotted <- shiny::reactiveVal(NULL)

    time_at_plot <- shiny::bindEvent(shiny::reactive({
      s <- ta_settings()
      ta_plotted(s)
      shiny::validate(shiny::need(s$tag, "Import a tag to plot its time at depth or temperature."))
      shiny::validate(shiny::need(is.na(s$width) || isTRUE(s$width > 0), "The range width must be blank or a positive number."))

      archive <- readRDS(file.path(state$project, s$tag, "archive_days.rds"))
      if (s$variable == "temp") shiny::validate(shiny::need(has_temperature(archive), no_temperature_message))
      breaks <- if (is.na(s$width)) NULL else width_breaks(archive[[s$variable]], s$width, s$variable)
      shiny::validate(shiny::need(
        length(breaks) <= 201,
        paste("That range width gives", length(breaks) - 1, "ranges. Use a wider range for at most 200.")
      ))

      res <- run_logged(plot_time_at(archive, variable = s$variable, breaks = breaks, by = s$by))
      shiny::validate(shiny::need(res$ok, paste(res$log, collapse = "\n")))
      plot <- attr(res$value, "time_at_plot")
      if (isTRUE(s$no_axis_titles)) {
        plot <- plot + ggplot2::theme(axis.title = ggplot2::element_blank())
      }
      plot
    }), input$ta_create)

    # Size of the plot as shown and saved: taller for a panel per month
    ta_size <- function(by) if (identical(by, "month")) c(12, 9) else c(8, 6)

    output$ta_note <- shiny::renderUI({
      plotted <- ta_plotted()
      if (is.null(plotted)) {
        shiny::p(class = "text-muted", "Choose the plot settings, then click Create plot.")
      } else if (!identical(plotted, ta_settings())) {
        shiny::p(class = "text-warning", "Settings have changed. Click Create plot to update the plot.")
      }
    })

    output$ta_plot_ui <- shiny::renderUI({
      height <- if (identical(ta_plotted()$by, "month")) "750px" else "500px"
      shiny::plotOutput(session$ns("ta_plot"), height = height, fill = FALSE)
    })

    output$ta_plot <- shiny::renderPlot(
      {
        shiny::req(input$ta_create)
        time_at_plot()
      },
      res = 96
    )

    shiny::observeEvent(input$ta_save, {
      plotted <- ta_plotted()
      if (is.null(plotted)) {
        shiny::showNotification("Create a plot first.", type = "error")
        return()
      }
      file <- file.path(state$project, plotted$tag, time_at_file(plotted$variable, plotted$by))
      size <- ta_size(plotted$by)
      saved <- tryCatch(
        {
          ggplot2::ggsave(file, plot = time_at_plot(), width = size[1], height = size[2], dpi = 300)
          TRUE
        },
        error = function(e) {
          shiny::showNotification(conditionMessage(e), type = "error", duration = 10)
          FALSE
        }
      )
      if (saved) shiny::showNotification(paste("Saved", file))
    })

    ## Tag fate
    shiny::observe({
      choices <- imported_tags()
      current <- shiny::isolate(input$fate_tag)
      shiny::updateSelectInput(session, "fate_tag", choices = choices, selected = if (isTRUE(current %in% choices)) current else choices[1])
    })

    # The check of the selected tag: run with Check, or as saved
    fate_run <- shiny::reactiveVal(0)
    fate <- shiny::reactive({
      fate_run()
      state$refresh
      shiny::req(state$project, input$fate_tag)
      file <- file.path(state$project, input$fate_tag, "tag_fate.rds")
      if (file.exists(file)) readRDS(file)
    })

    shiny::observeEvent(input$fate_check, {
      tag <- input$fate_tag
      if (!isTRUE(nzchar(tag))) {
        shiny::showNotification("Import a tag first.", type = "error")
        return()
      }
      archive <- readRDS(file.path(state$project, tag, "archive_days.rds"))
      res <- run_logged(check_tag_fate(
        archive, tag,
        still_range = input$fate_still_range, still_hours = input$fate_still_hours,
        surface_depth = input$fate_surface, warm_margin = input$fate_warm_margin, warm_hours = input$fate_warm_hours,
        output = TRUE, output_folder = state$project
      ))
      if (!res$ok) {
        shiny::showNotification(paste(res$log, collapse = "\n"), type = "error", duration = 10)
        return()
      }
      fate_run(fate_run() + 1)
    })

    output$fate_summary <- shiny::renderText({
      f <- fate()
      if (is.null(f)) return("Not checked yet. Choose the settings, then click Check.")
      paste(c(
        fate_summary(f),
        if (!isTRUE(f$settings$temperature)) "This tag has no temperature, so warm periods weren't looked for."
      ), collapse = "\n")
    })

    fate_plot <- shiny::reactive({
      f <- fate()
      shiny::req(f)
      plot_tag_fate(f)
    })
    output$fate_plot <- shiny::renderPlot(fate_plot(), res = 96)

    shiny::observeEvent(input$fate_save, {
      if (is.null(fate())) {
        shiny::showNotification("Check the tag first.", type = "error")
        return()
      }
      file <- file.path(state$project, input$fate_tag, "tag_fate.png")
      saved <- tryCatch(
        {
          ggplot2::ggsave(file, plot = fate_plot(), width = 12, height = 5, dpi = 300)
          TRUE
        },
        error = function(e) {
          shiny::showNotification(conditionMessage(e), type = "error", duration = 10)
          FALSE
        }
      )
      if (saved) shiny::showNotification(paste("Saved", file))
    })

    # For Run all: import the tags not imported yet
    list(run_pending = function(then) {
      todo <- state$tags[!status()$Imported, , drop = FALSE]
      if (nrow(todo) == 0) {
        then()
        return(TRUE)
      }
      import_tags(todo, then = then)
    })
  })
}
