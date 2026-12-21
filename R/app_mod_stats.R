# App step 4: daily wavelet and depth statistics for each tag.

# Choices for when night starts ("sunset") or ends ("sunrise"), with how far
# the sun is below the horizon, for create_depth_stats()'s sunset_type and
# sunrise_type
#' @noRd
sun_type_choices <- function(event = c("sunset", "sunrise")) {
  event <- match.arg(event)
  deg <- intToUtf8(176)
  twilight <- if (event == "sunset") "dusk" else "dawn"
  stats::setNames(
    c(event, "civil", "nautical", "astronomical"),
    c(
      paste0(if (event == "sunset") "Sunset" else "Sunrise", " (sun at the horizon)"),
      paste0("Civil ", twilight, " (sun 6", deg, " below)"),
      paste0("Nautical ", twilight, " (sun 12", deg, " below)"),
      paste0("Astronomical ", twilight, " (sun 18", deg, " below)")
    )
  )
}

# Help for the sun type choices
#' @noRd
sun_type_tip <- function(event = c("sunset", "sunrise")) {
  event <- match.arg(event)
  deg <- intToUtf8(176)
  line <- function(name, text) shiny::p(class = "mb-1 text-start", shiny::strong(name), text)
  if (event == "sunset") {
    lines <- list(
      shiny::p(class = "mb-1 text-start", "When night starts each day, worked out from the tag's GPS position."),
      line("Sunset:", " the top of the sun goes below the horizon."),
      line(paste0("Civil dusk (6", deg, "):"), " the end of civil twilight. Until then there is enough light to see outdoors; the brightest stars appear."),
      line(paste0("Nautical dusk (12", deg, "):"), " the horizon at sea can no longer be seen, and only a faint glow is left in the sky."),
      line(paste0("Astronomical dusk (18", deg, "):"), " the sky is fully dark.")
    )
  } else {
    lines <- list(
      shiny::p(class = "mb-1 text-start", "When night ends each day, worked out from the tag's GPS position."),
      line(paste0("Astronomical dawn (18", deg, "):"), " the sky starts to lighten."),
      line(paste0("Nautical dawn (12", deg, "):"), " the horizon at sea can be seen again."),
      line(paste0("Civil dawn (6", deg, "):"), " the start of civil twilight: enough light to see outdoors."),
      line("Sunrise:", " the top of the sun comes above the horizon.")
    )
  }
  shiny::tagList(
    lines,
    shiny::p(
      class = "mb-0 text-start",
      paste0(
        "Near the equator each 6", deg, " step takes about 25 minutes, and longer towards the poles, ",
        "where in summer the sun may not get far enough below the horizon."
      )
    )
  )
}

#' @noRd
mod_stats_ui <- function(id) {
  ns <- shiny::NS(id)

  bslib::layout_columns(
    col_widths = bslib::breakpoints(sm = 12, xl = c(5, 7)),
    bslib::card(
      bslib::card_header("Create daily statistics"),
      shiny::p(
        "Summarises each day of each tag: wavelet statistics from the tag's wavelet, and depth statistics from the",
        "full-resolution depth record. Both are used to cluster the days in the next steps."
      ),
      shiny::checkboxInput(
        ns("diel"),
        shiny::tagList(
          "Include diel statistics ",
          help_tip("Diel means day and night. Adds the difference between night and day in depth, vertical speed and time near the surface, standardised by each day's maximum depth.")
        ),
        value = TRUE
      ),
      shiny::conditionalPanel(
        "input.diel",
        ns = ns,
        shiny::radioButtons(
          ns("diel_source"), "Day and night times from",
          choices = c(
            "Each tag's GPS file" = "gps",
            "Fixed times for all tags" = "fixed"
          )
        ),
        shiny::conditionalPanel(
          "input.diel_source == 'gps'",
          ns = ns,
          bslib::layout_column_wrap(
            width = "200px",
            fill = FALSE,
            shiny::selectInput(
              ns("sunset_type"),
              shiny::tagList("Night starts at ", help_tip(sun_type_tip("sunset"), wide = TRUE)),
              choices = sun_type_choices("sunset")
            ),
            shiny::selectInput(
              ns("sunrise_type"),
              shiny::tagList("Night ends at ", help_tip(sun_type_tip("sunrise"), wide = TRUE)),
              choices = sun_type_choices("sunrise")
            )
          ),
          shiny::checkboxInput(
            ns("fill_gps"),
            shiny::tagList(
              "Fill gaps of up to 7 days in GPS files ",
              help_tip(paste(
                "Days without a position are filled along a straight line between the positions either side, at the",
                "same speed throughout. The log gives the average speed needed, with a warning above 2 m/s.",
                "Without this, a GPS file with missing days stops with an error listing them."
              ))
            ),
            value = FALSE
          ),
          shiny::checkboxInput(
            ns("fixed_no_gps"),
            shiny::tagList(
              "Tags without a GPS file use fixed times ",
              help_tip(paste(
                "Tags with a GPS file use it; tags without one use the fixed sunrise and sunset times below.",
                "The methods text says which tags used which. Without this, a tag without a GPS file stops the step."
              ))
            ),
            value = FALSE
          )
        ),
        shiny::conditionalPanel(
          "input.diel_source == 'fixed' || input.fixed_no_gps",
          ns = ns,
          bslib::layout_column_wrap(
            width = "160px",
            fill = FALSE,
            masked_input(ns("sunrise_time"), "Fixed sunrise (local)", pattern = "hh:mm:ss", value = "06:00:00"),
            masked_input(ns("sunset_time"), "Fixed sunset (local)", pattern = "hh:mm:ss", value = "18:00:00")
          )
        )
      ),
      shiny::numericInput(
        ns("surface_threshold"),
        shiny::tagList(
          "Near the surface: shallower than (m) ",
          help_tip(paste(
            "Records shallower than this count as near the surface, for the proportion of time near the surface",
            "and its diel difference. 7.5 m suits large fish; shallow divers such as seabirds, turtles and seals",
            "may need less."
          ))
        ),
        value = 7.5, min = 0, step = 0.5
      ),
      shiny::checkboxInput(
        ns("mask_ends"),
        shiny::tagList(
          "Leave out wavelet power near the start and end of each tag ",
          help_tip(paste(
            "Wavelet power near the ends of a record is too low, as near a gap. This leaves it out as for gaps:",
            "within about 1.35 times each period of the ends, so about 1.4 days at each end for a 24 hour upper period.",
            "Days with less than the import's minimum coverage of valid power are left out."
          ))
        )
      ),
      shiny::checkboxInput(
        ns("find_dives"),
        shiny::tagList(
          "Find dives ",
          help_tip(paste(
            "Finds each dive, a period deeper than the depth set, and measures its duration, maximum depth, bottom phase,",
            "descent and ascent rates, the surface interval after it, its shape (V, U or square) and its wiggles, with a",
            "summary of each day's dives. Dives are",
            "not clustered: they describe the clusters in the results table and report (step 7). Dives from the surface",
            "suit animals that return to it; for animals that stay deep, a deeper threshold finds excursions below it.",
            "See ?find_dives."
          ), wide = TRUE)
        )
      ),
      shiny::conditionalPanel(
        "input.find_dives",
        ns = ns,
        bslib::layout_column_wrap(
          width = "200px",
          fill = FALSE,
          shiny::numericInput(
            ns("dive_threshold"),
            shiny::tagList("Dives deeper than (m) ", help_tip("A dive starts at the first record deeper than this and ends at the last. Correct any surface offset in step 2 first.")),
            value = 5, min = 0, step = 0.5
          ),
          shiny::numericInput(
            ns("dive_bottom"),
            shiny::tagList("Bottom phase (% of max.) ", help_tip("A dive's bottom phase runs from the first to the last record deeper than this percentage of its maximum depth; the descent is before it and the ascent after it.")),
            value = 80, min = 1, max = 99, step = 5
          ),
          shiny::numericInput(
            ns("dive_min_s"),
            shiny::tagList("Shortest dive (s) ", help_tip("Shorter dives are left out. Leave it empty to keep dives of at least 2 records.")),
            value = NA, min = 0, step = 10
          ),
          shiny::numericInput(
            ns("dive_v_max"),
            shiny::tagList("V-shaped up to (%) ", help_tip("Dives with up to this percentage of their duration in the bottom phase are V-shaped. 20% is the cut-off in Wildlife Computers' Behavior Log.")),
            value = 20, min = 1, max = 98, step = 5
          ),
          shiny::numericInput(
            ns("dive_square_min"),
            shiny::tagList("Square above (%) ", help_tip("Dives with more than this percentage of their duration in the bottom phase are square; those between the two cut-offs are U-shaped. 50% is the cut-off in Wildlife Computers' Behavior Log.")),
            value = 50, min = 2, max = 99, step = 5
          ),
          shiny::numericInput(
            ns("dive_wiggle"),
            shiny::tagList("Wiggle size (m) ", help_tip("A wiggle is a rise and then a fall of at least this much in the bottom phase. It needs depths measured to well under this size.")),
            value = 1, min = 0.1, step = 0.5
          ),
          shiny::numericInput(
            ns("dive_shape_records"),
            shiny::tagList("Records for a shape ", help_tip("Dives with fewer records are too coarse to have a shape, and are given none.")),
            value = 10, min = 2, step = 1
          )
        )
      ),
      shiny::checkboxInput(
        ns("find_thermal"),
        shiny::tagList(
          "Describe the water column (tags with temperature) ",
          help_tip(paste(
            "Makes a temperature profile of the water column for each day, from the median temperature at each depth,",
            "and measures the mixed layer depth, the thermocline and the temperature the animal experienced. The profile",
            "covers only the depths the animal visited. Not clustered: it describes the clusters in the results table and",
            "report (step 7). Tags without temperature are skipped. See ?thermal_structure."
          ), wide = TRUE)
        )
      ),
      shiny::conditionalPanel(
        "input.find_thermal",
        ns = ns,
        bslib::layout_column_wrap(
          width = "200px",
          fill = FALSE,
          shiny::numericInput(
            ns("thermal_bin"),
            shiny::tagList("Depth bins (m) ", help_tip("Each day's records are put in depth bins this deep; each bin's median temperature makes the profile.")),
            value = 2, min = 0.1, step = 1
          ),
          shiny::numericInput(
            ns("thermal_min_records"),
            shiny::tagList("Records a bin needs ", help_tip("Bins with fewer records a day are left out of that day's profile.")),
            value = 3, min = 1, step = 1
          ),
          shiny::numericInput(
            ns("thermal_ref"),
            shiny::tagList("Reference depth (m) ", help_tip("The mixed layer depth is measured from the temperature at this depth, deep enough to avoid daily surface warming.")),
            value = 10, min = 0, step = 1
          ),
          shiny::numericInput(
            ns("thermal_delta"),
            shiny::tagList(paste0("Mixed layer change (", intToUtf8(176), "C) "), help_tip("The bottom of the mixed layer is the first depth below the reference depth where the temperature differs from it by this much.")),
            value = 0.5, min = 0.01, step = 0.1
          ),
          shiny::numericInput(
            ns("thermal_gradient"),
            shiny::tagList(paste0("Thermocline (", intToUtf8(176), "C per m) "), help_tip("The steepest change in temperature with depth counts as a thermocline if at least this.")),
            value = 0.05, min = 0, step = 0.01
          ),
          shiny::numericInput(
            ns("thermal_gap"),
            shiny::tagList("Largest gap (m) ", help_tip("Depths an animal passed through too fast to record leave gaps in a profile. The mixed layer depth and thermocline aren't measured across larger gaps.")),
            value = 10, min = 0.1, step = 1
          )
        )
      ),
      shiny::checkboxInput(
        ns("find_twilight"),
        shiny::tagList(
          "Describe dawn, dusk and migration ",
          help_tip(paste(
            "Each day's mean depth and vertical speed at night, at dawn, in the day and at dusk, how far the depth changes",
            "across each dawn and dusk, and when, in minutes from sunrise or sunset, and each day's diel vertical migration:",
            "normal (deeper by day), reverse (deeper by night) or none. Dawn and dusk come from each tag's GPS",
            "file, or from fixed times for tags without one. Not clustered: it describes the clusters in the results table and",
            "report (step 7). Tags imported with windows are skipped. See ?twilight_stats."
          ), wide = TRUE)
        )
      ),
      shiny::conditionalPanel(
        "input.find_twilight",
        ns = ns,
        bslib::layout_column_wrap(
          width = "200px",
          fill = FALSE,
          shiny::selectInput(
            ns("twilight_type"),
            shiny::tagList("Twilight, from a GPS file ", help_tip("Dawn runs from the start of this twilight to sunrise, and dusk from sunset to its end: when the sun is 6, 12 or 18 degrees below the horizon.")),
            choices = stats::setNames(
              c("civil", "nautical", "astronomical"),
              paste0(c("Civil (sun ", "Nautical (", "Astronomical ("), c(6, 12, 18), intToUtf8(176), c(" below)", ")", ")"))
            )
          ),
          masked_input(ns("twilight_sunrise"), "Fixed sunrise, tags without GPS", pattern = "hh:mm:ss", value = "06:00:00"),
          masked_input(ns("twilight_sunset"), "Fixed sunset, tags without GPS", pattern = "hh:mm:ss", value = "18:00:00"),
          shiny::numericInput(
            ns("twilight_minutes"),
            shiny::tagList("Fixed twilight (min) ", help_tip("With fixed times, dawn is this long before sunrise and dusk this long after sunset.")),
            value = 30, min = 1, step = 5
          ),
          shiny::numericInput(
            ns("twilight_span"),
            shiny::tagList("Compare over (h) ", help_tip("The change across dawn or dusk is the mean depth over this long after it minus that over this long before it.")),
            value = 1, min = 0.25, step = 0.25
          ),
          shiny::numericInput(
            ns("twilight_change"),
            shiny::tagList("Smallest change to time (m) ", help_tip("Changes in depth across dawn or dusk this large or larger are timed: when the depth passes halfway.")),
            value = 10, min = 0, step = 5
          ),
          shiny::numericInput(
            ns("twilight_dvm_bin"),
            shiny::tagList("Migration bins (min) ", help_tip("The day's and the night's records are averaged in bins this long, and the bins compared, as consecutive records aren't independent.")),
            value = 60, min = 5, step = 15
          ),
          shiny::numericInput(
            ns("twilight_dvm_diff"),
            shiny::tagList("Smallest migration (m) ", help_tip("A day is a normal or reverse migration where the day and the night differ by at least this much in depth (and p < 0.05), otherwise none.")),
            value = 10, min = 0, step = 5
          )
        )
      ),
      DT::DTOutput(ns("tag_table"), fill = FALSE),
      shiny::uiOutput(ns("warnings")),
      shiny::div(
        shiny::actionButton(ns("run_selected"), "Run selected", class = "btn-primary"),
        shiny::actionButton(ns("run_all"), "Run all")
      ),
      shiny::h6("Log", class = "mt-3"),
      shiny::verbatimTextOutput(ns("log"))
    ),
    bslib::card(
      bslib::card_header("Daily statistics"),
      bslib::layout_column_wrap(
        width = "200px",
        fill = FALSE,
        shiny::selectInput(ns("view_tag"), "Tag", choices = NULL),
        shiny::radioButtons(
          ns("view_stats"), "Show",
          choices = c("Depth statistics" = "depth", "Wavelet statistics" = "wave", "Dives by day" = "dive_daily", "Each dive" = "dives", "Water column" = "thermal", "Dawn and dusk" = "twilight"),
          inline = TRUE
        )
      ),
      shiny::uiOutput(ns("view_note")),
      shiny::conditionalPanel(
        "input.view_stats == 'dive_daily'",
        ns = ns,
        shiny::plotOutput(ns("dive_shape_plot"), height = "340px"),
        shiny::div(class = "mb-2", shiny::actionButton(ns("save_dive_shapes"), "Save PNG to tag folder"))
      ),
      shiny::conditionalPanel(
        "input.view_stats == 'thermal'",
        ns = ns,
        shiny::plotOutput(ns("thermal_plot"), height = "380px"),
        shiny::div(class = "mb-2", shiny::actionButton(ns("save_thermal"), "Save PNG to tag folder"))
      ),
      shiny::conditionalPanel(
        "input.view_stats == 'twilight'",
        ns = ns,
        shiny::plotOutput(ns("twilight_plot"), height = "360px"),
        shiny::div(class = "mb-2", shiny::actionButton(ns("save_twilight"), "Save PNG to tag folder")),
        shiny::plotOutput(ns("dvm_plot"), height = "320px"),
        shiny::div(class = "mb-2", shiny::actionButton(ns("save_dvm"), "Save PNG to tag folder"))
      ),
      DT::DTOutput(ns("stats_table"), fill = FALSE)
    )
  )
}

#' Paths of a tag's daily statistics files
#' @noRd
stats_files <- function(project_folder, tag_ID) {
  list(
    wave = file.path(project_folder, tag_ID, "3_Stats", paste0(tag_ID, "_waveStats.csv")),
    depth = file.path(project_folder, tag_ID, "3_Stats", paste0(tag_ID, "_depthStats.csv")),
    dive_daily = file.path(project_folder, tag_ID, "3_Stats", "dive_stats.csv"),
    dives = file.path(project_folder, tag_ID, "3_Stats", "dives.csv"),
    thermal = file.path(project_folder, tag_ID, "3_Stats", "thermal_stats.csv"),
    twilight = file.path(project_folder, tag_ID, "3_Stats", "twilight_stats.csv")
  )
}

#' Number of days (rows) in a statistics file, or NA if it doesn't exist
#' @noRd
stats_days <- function(file) {
  if (!file.exists(file)) return(NA_integer_)
  length(readLines(file)) - 1L
}

#' @noRd
mod_stats_server <- function(id, state) {
  shiny::moduleServer(id, function(input, output, session) {
    stats_log <- shiny::reactiveVal(character())

    is_time <- function(x) isTRUE(grepl("^\\d{2}:\\d{2}:\\d{2}$", x))

    # The find_dives() settings: NULL when off, NA if not valid
    dive_settings <- function() {
      if (!isTRUE(input$find_dives)) return(NULL)
      number <- function(x) is.numeric(x) && length(x) == 1 && !is.na(x)
      threshold <- input$dive_threshold
      bottom <- input$dive_bottom
      shortest <- input$dive_min_s
      if (!number(threshold) || threshold < 0 || !number(bottom) || bottom < 1 || bottom > 99) return(NA)
      if (!is.null(shortest) && !is.na(shortest) && (!is.numeric(shortest) || shortest < 0)) return(NA)
      v_max <- input$dive_v_max
      square_min <- input$dive_square_min
      wiggle <- input$dive_wiggle
      records <- input$dive_shape_records
      if (!number(v_max) || !number(square_min) || v_max <= 0 || square_min >= 100 || v_max >= square_min ||
        !number(wiggle) || wiggle <= 0 || !number(records) || records < 2 || records != floor(records)) {
        return(NA)
      }
      list(
        threshold = threshold, bottom = bottom / 100, min_duration_s = if (number(shortest)) shortest,
        shape_cutoffs = c(v_max, square_min) / 100, wiggle_m = wiggle, min_shape_records = records
      )
    }

    # The thermal_structure() settings: NULL when off, NA if not valid
    thermal_settings <- function() {
      if (!isTRUE(input$find_thermal)) return(NULL)
      number <- function(x) is.numeric(x) && length(x) == 1 && !is.na(x)
      bin <- input$thermal_bin
      min_records <- input$thermal_min_records
      ref <- input$thermal_ref
      delta <- input$thermal_delta
      gradient <- input$thermal_gradient
      gap <- input$thermal_gap
      if (!number(bin) || bin <= 0 || !number(min_records) || min_records < 1 || min_records != floor(min_records) ||
        !number(ref) || ref < 0 || !number(delta) || delta <= 0 || !number(gradient) || gradient < 0 || !number(gap) || gap < bin) {
        return(NA)
      }
      list(bin_width = bin, min_records = min_records, reference_depth = ref, delta_t = delta, min_gradient = gradient, max_gap = gap)
    }

    # The twilight_stats() settings: NULL when off, NA if not valid. The
    # fixed times are checked for the tags that need them.
    twilight_settings <- function() {
      if (!isTRUE(input$find_twilight)) return(NULL)
      number <- function(x) is.numeric(x) && length(x) == 1 && !is.na(x)
      minutes <- input$twilight_minutes
      span <- input$twilight_span
      change <- input$twilight_change
      dvm_bin <- if (is.null(input$twilight_dvm_bin)) 60 else input$twilight_dvm_bin
      dvm_diff <- if (is.null(input$twilight_dvm_diff)) 10 else input$twilight_dvm_diff
      if (!number(minutes) || minutes <= 0 || !number(span) || span <= 0 || !number(change) || change < 0) return(NA)
      if (!number(dvm_bin) || dvm_bin <= 0 || !number(dvm_diff) || dvm_diff < 0) return(NA)
      list(
        twilight = if (is.null(input$twilight_type)) "civil" else input$twilight_type,
        sunrise_time = input$twilight_sunrise, sunset_time = input$twilight_sunset,
        twilight_minutes = minutes, span_hours = span, min_change = change,
        dvm_bin_minutes = dvm_bin, dvm_min_difference = dvm_diff
      )
    }

    # The surface threshold, the create_depth_stats() default until set
    surface_threshold <- function() {
      x <- input$surface_threshold
      if (is.numeric(x) && length(x) == 1 && !is.na(x) && x >= 0) x else 7.5
    }

    # One row per imported tag
    tag_info <- shiny::reactive({
      state$refresh
      shiny::req(state$project)
      status <- tag_status(state$tags, state$project)
      tags <- state$tags[status$Imported, , drop = FALSE]
      if (nrow(tags) == 0) {
        return(NULL)
      }
      files <- lapply(tags$tag_ID, stats_files, project_folder = state$project)
      data.frame(
        tag_ID = tags$tag_ID,
        wavelet = status$Wavelet[status$Imported],
        kept = status$Wavelet_kept[status$Imported],
        has_gps = !is.na(tags$GPS) & nzchar(tags$GPS) & file.exists(ifelse(is.na(tags$GPS), "", tags$GPS)),
        gps = tags$GPS,
        windowed = vapply(tags$tag_ID, tag_windowed, logical(1), project_folder = state$project, USE.NAMES = FALSE),
        wave_days = vapply(files, function(f) stats_days(f$wave), integer(1)),
        depth_days = vapply(files, function(f) stats_days(f$depth), integer(1)),
        dives = vapply(files, function(f) stats_days(f$dives), integer(1)),
        thermal_days = vapply(files, function(f) stats_days(f$thermal), integer(1)),
        twilight_days = vapply(files, function(f) stats_days(f$twilight), integer(1)),
        stringsAsFactors = FALSE
      )
    })

    # Where each tag's day and night times will come from
    diel_source <- function(info) {
      if (!isTRUE(input$diel)) return(rep("Not used", nrow(info)))
      if (input$diel_source == "fixed") return(rep("Fixed times", nrow(info)))
      ifelse(info$has_gps, "GPS file", if (isTRUE(input$fixed_no_gps)) "Fixed times" else "No GPS file")
    }

    # Problems with the diel settings for some tags, which stop them running
    diel_problems <- function(info) {
      msgs <- character()
      windowed <- info$tag_ID[info$windowed]
      if (isTRUE(input$diel) && length(windowed) > 0) {
        msgs <- c(msgs, paste0(
          "Diel statistics compare the day and night within each day, so they can't be used with the windows of ",
          paste(windowed, collapse = ", "), " (step 2). Untick 'Include diel statistics'."
        ))
      }
      source <- diel_source(info)
      if (any(source == "Fixed times") && !(is_time(input$sunrise_time) && is_time(input$sunset_time))) {
        msgs <- c(msgs, "Enter fixed sunrise and sunset times as hh:mm:ss.")
      }
      no_gps <- info$tag_ID[source == "No GPS file"]
      if (length(no_gps) > 0) {
        msgs <- c(msgs, paste0(
          "No GPS file for ", paste(no_gps, collapse = ", "), ". Add one in step 1, ",
          "tick 'Tags without a GPS file use fixed times', choose fixed times for all tags, or turn off diel statistics."
        ))
      }
      msgs
    }

    output$tag_table <- DT::renderDT({
      shiny::validate(shiny::need(state$project, "Open a project folder in step 1."))
      info <- tag_info()
      shiny::validate(shiny::need(!is.null(info), "Import tags in step 2 first."))
      unit <- ifelse(info$windowed, "windows", "days")
      display <- data.frame(
        `Tag ID` = info$tag_ID,
        Wavelet = ifelse(info$wavelet, "Yes", ""),
        `Wavelet stats` = ifelse(is.na(info$wave_days), "", paste(info$wave_days, unit)),
        `Depth stats` = ifelse(is.na(info$depth_days), "", paste(info$depth_days, unit)),
        `Day/night from` = diel_source(info),
        Dives = ifelse(is.na(info$dives), "", format(info$dives, big.mark = ",")),
        `Water column` = ifelse(is.na(info$thermal_days), "", paste(info$thermal_days, unit)),
        `Dawn/dusk` = ifelse(is.na(info$twilight_days), "", paste(info$twilight_days, unit)),
        check.names = FALSE
      )
      selection <- list(mode = "multiple", selected = shiny::isolate(input$tag_table_rows_selected))
      DT::datatable(display, selection = selection, rownames = FALSE, fillContainer = FALSE, options = list(dom = "t", pageLength = 1000))
    })

    output$warnings <- shiny::renderUI({
      info <- tag_info()
      if (is.null(info)) return(NULL)
      msgs <- diel_problems(info)
      if (any(info$windowed) && !all(info$windowed)) {
        msgs <- c(msgs, paste0(
          "The days of ", paste(info$tag_ID[info$windowed], collapse = ", "), " are split into windows and those of ",
          paste(info$tag_ID[!info$windowed], collapse = ", "), " aren't. Tags can only be clustered together if all are",
          " imported with the same windows (step 2)."
        ))
      }
      no_wavelet <- info$tag_ID[!info$wavelet]
      if (length(no_wavelet) > 0) {
        msgs <- c(msgs, paste0(
          "No wavelet yet for ", paste(no_wavelet, collapse = ", "),
          ", so only depth statistics can be made. Run the wavelet in step 3 first."
        ))
      }
      # The wavelet statistics can leave out days near gaps that the depth
      # statistics keep, but not the other way round
      mismatch <- info$tag_ID[!is.na(info$wave_days) & !is.na(info$depth_days) & info$wave_days > info$depth_days]
      if (length(mismatch) > 0) {
        msgs <- c(msgs, paste0(
          "The wavelet statistics cover more days than the depth statistics for ", paste(mismatch, collapse = ", "),
          ". They are matched day by day for clustering, so run both again."
        ))
      }

      if (length(msgs) > 0) {
        shiny::div(class = "alert alert-warning mt-2", lapply(msgs, shiny::p, class = "mb-1"))
      }
    })

    output$log <- shiny::renderText({
      log <- stats_log()
      if (length(log) == 0) "No statistics made yet this session." else paste(log, collapse = "\n")
    })

    # Returns whether the run started. then: see start_job()
    run_stats <- function(tag_IDs, then = NULL) {
      if (job_running(state)) return(FALSE)
      info <- tag_info()
      problems <- diel_problems(info[info$tag_ID %in% tag_IDs, , drop = FALSE])
      dive_args <- dive_settings()
      if (identical(dive_args, NA)) {
        problems <- c(problems, "Enter a dive depth of 0 m or more, a bottom phase from 1 to 99% and a shortest dive of 0 s or more (or empty).")
      }
      thermal_args <- thermal_settings()
      if (identical(thermal_args, NA)) {
        problems <- c(problems, paste(
          "Enter water column settings above 0: depth bins, a whole number of records, a reference depth (0 or more), a mixed layer",
          "change, a thermocline (0 or more) and a largest gap no smaller than the depth bins."
        ))
      }
      twilight_args <- twilight_settings()
      if (identical(twilight_args, NA)) {
        problems <- c(problems, "Enter dawn, dusk and migration settings: a fixed twilight, a time to compare over and migration bins above 0, and changes of 0 m or more.")
      } else if (!is.null(twilight_args)) {
        rows <- info[info$tag_ID %in% tag_IDs & !info$windowed, , drop = FALSE]
        if (any(!rows$has_gps) && !(is_time(twilight_args$sunrise_time) && is_time(twilight_args$sunset_time) &&
          clock_seconds(twilight_args$sunrise_time) < clock_seconds(twilight_args$sunset_time))) {
          problems <- c(problems, paste0(
            "Enter fixed sunrise and sunset times for dawn and dusk as hh:mm:ss, sunrise first: ",
            paste(rows$tag_ID[!rows$has_gps], collapse = ", "), " ha", if (sum(!rows$has_gps) == 1) "s" else "ve", " no GPS file."
          ))
        }
      }
      if (length(problems) > 0) {
        shiny::showNotification(paste(problems, collapse = " "), type = "error", duration = 10)
        return(FALSE)
      }

      # Each tag's wavelet statistics, then its depth statistics
      units <- lapply(tag_IDs, function(tag) {
        row <- info[info$tag_ID == tag, ]
        use_gps <- isTRUE(input$diel) && diel_source(row) == "GPS file"
        job_unit(
          tag,
          function(tag, project, wavelet, kept, mask_ends, depth_args, dive_args, thermal_args, twilight_args) {
            wave_res <- if (wavelet && !kept) {
              # Made with the wavelet in step 3, which wasn't kept
              stats_settings <- file.path(project, tag, "3_Stats", "wavelet_stats_settings.rds")
              made <- if (file.exists(stats_settings)) isTRUE(readRDS(stats_settings)$mask_ends) else NA
              if (identical(made, mask_ends)) {
                list(ok = TRUE, log = "Kept the wavelet statistics made with the wavelet in step 3 (the wavelet wasn't kept).")
              } else {
                list(ok = FALSE, log = paste(
                  "The wavelet wasn't kept, so its statistics can't be made again",
                  if (is.na(made)) "." else "with a different setting for the ends of the tag.",
                  "Run its wavelet again in step 3."
                ))
              }
            } else if (wavelet) {
              job_detail("Wavelet statistics")
              run_logged({
                wavelet <- readRDS(file.path(project, tag, "1_Wavelets", paste0(tag, "_wavelet.rds")))
                create_wavelet_stats(
                  wavelet, tag_ID = tag, output = TRUE, output_folder = project, verbose = TRUE,
                  mask_ends = mask_ends
                )
                invisible(NULL)
              })
            } else {
              list(ok = FALSE, log = "Skipped wavelet statistics: no wavelet yet.")
            }
            gc()

            job_detail("Depth statistics")
            depth_res <- run_logged({
              archive <- readRDS(file.path(project, tag, "archive_days.rds"))
              do.call(create_depth_stats, c(list(archive = archive, tag_ID = tag), depth_args))
              invisible(NULL)
            })

            # Dives, or else no dives left from earlier settings
            dive_files <- file.path(project, tag, "3_Stats", c("dives.csv", "dive_stats.csv", "dive_settings.rds"))
            dive_res <- if (!is.null(dive_args)) {
              job_detail("Dives")
              run_logged({
                archive <- readRDS(file.path(project, tag, "archive_days.rds"))
                do.call(find_dives, c(list(archive = archive, tag_ID = tag, output = TRUE, output_folder = project, verbose = TRUE), dive_args))
                invisible(NULL)
              })
            } else if (any(file.exists(dive_files))) {
              unlink(dive_files)
              list(ok = TRUE, log = "Removed the dives found before, as Find dives is off.")
            }
            # The water column, or else none left from earlier settings
            thermal_files <- file.path(project, tag, "3_Stats", c("thermal_profiles.csv", "thermal_stats.csv", "thermal_settings.rds"))
            thermal_res <- if (!is.null(thermal_args)) {
              job_detail("Water column")
              archive <- readRDS(file.path(project, tag, "archive_days.rds"))
              if (!has_temperature(archive)) {
                unlink(thermal_files)
                list(ok = TRUE, log = "Skipped the water column: the tag has no temperature data.")
              } else {
                run_logged({
                  do.call(thermal_structure, c(list(archive = archive, tag_ID = tag, output = TRUE, output_folder = project, verbose = TRUE), thermal_args))
                  invisible(NULL)
                })
              }
            } else if (any(file.exists(thermal_files))) {
              unlink(thermal_files)
              list(ok = TRUE, log = "Removed the water column made before, as Describe the water column is off.")
            }
            # Dawn and dusk, or else none left from earlier settings
            twilight_files <- file.path(project, tag, "3_Stats", c("twilight_stats.csv", "twilight_around.csv", "twilight_settings.rds"))
            twilight_res <- if (!is.null(twilight_args)) {
              job_detail("Dawn and dusk")
              archive <- readRDS(file.path(project, tag, "archive_days.rds"))
              if ("window" %in% names(archive)) {
                unlink(twilight_files)
                list(ok = TRUE, log = "Skipped dawn and dusk: the tag's days are split into windows.")
              } else {
                run_logged({
                  do.call(twilight_stats, c(list(archive = archive, tag_ID = tag, output = TRUE, output_folder = project, verbose = TRUE), twilight_args))
                  invisible(NULL)
                })
              }
            } else if (any(file.exists(twilight_files))) {
              unlink(twilight_files)
              list(ok = TRUE, log = "Removed dawn and dusk made before, as Describe dawn, dusk and migration is off.")
            }
            list(wave = wave_res, depth = depth_res, dives = dive_res, thermal = thermal_res, twilight = twilight_res)
          },
          args = list(
            tag = tag,
            project = state$project,
            wavelet = isTRUE(row$wavelet),
            kept = isTRUE(row$kept),
            mask_ends = isTRUE(input$mask_ends),
            dive_args = dive_args,
            thermal_args = thermal_args,
            twilight_args = if (!is.null(twilight_args)) {
              if (isTRUE(row$has_gps)) {
                c(list(GPS = row$gps), twilight_args[c("twilight", "span_hours", "min_change", "dvm_bin_minutes", "dvm_min_difference")])
              } else {
                twilight_args[c("sunrise_time", "sunset_time", "twilight_minutes", "span_hours", "min_change", "dvm_bin_minutes", "dvm_min_difference")]
              }
            },
            depth_args = list(
              diel = isTRUE(input$diel),
              sunrise_time = if (isTRUE(input$diel) && !use_gps) input$sunrise_time else NULL,
              sunset_time = if (isTRUE(input$diel) && !use_gps) input$sunset_time else NULL,
              GPS = if (use_gps) row$gps else FALSE,
              sunset_type = if (is.null(input$sunset_type)) "sunset" else input$sunset_type,
              sunrise_type = if (is.null(input$sunrise_type)) "sunrise" else input$sunrise_type,
              fill_gps = isTRUE(input$fill_gps),
              surface_threshold = surface_threshold(),
              output = TRUE,
              output_folder = state$project,
              verbose = TRUE
            )
          )
        )
      })

      stats_log(character())
      start_job(
        state, "Daily statistics", units, unit_name = "tag", then = then,
        on_result = function(res) {
          lines <- if (!res$ok) {
            job_result_lines(res, time = TRUE)
          } else {
            wave_res <- res$value$wave
            depth_res <- res$value$depth
            status <- if (wave_res$ok && depth_res$ok) "done" else if (depth_res$ok) "depth statistics only" else "FAILED"
            dive_res <- res$value$dives
            if (!is.null(dive_res) && !dive_res$ok && status == "done") status <- "dives FAILED"
            thermal_res <- res$value$thermal
            if (!is.null(thermal_res) && !thermal_res$ok && status == "done") status <- "water column FAILED"
            twilight_res <- res$value$twilight
            if (!is.null(twilight_res) && !twilight_res$ok && status == "done") status <- "dawn and dusk FAILED"
            c(paste0("== ", res$label, ": ", status, " (", format_duration(res$seconds), ")"), wave_res$log, depth_res$log, dive_res$log, thermal_res$log, twilight_res$log, "")
          }
          stats_log(c(stats_log(), lines))
          state$refresh <- state$refresh + 1
        },
        on_done = function(results, status, note) {
          stats_log(c(stats_log(), note))
          # A unit stopped part way may have changed its files
          if (status != "done") state$refresh <- state$refresh + 1
        }
      )
    }

    shiny::observeEvent(input$run_selected, {
      rows <- input$tag_table_rows_selected
      if (length(rows) == 0) {
        shiny::showNotification("Select one or more tags in the table first.", type = "error")
        return()
      }
      run_stats(tag_info()$tag_ID[rows])
    })

    shiny::observeEvent(input$run_all, {
      info <- tag_info()
      shiny::req(info)
      run_stats(info$tag_ID)
    })

    ## Statistics viewer
    stats_tags <- shiny::reactive({
      info <- tag_info()
      if (is.null(info)) character() else info$tag_ID[!is.na(info$wave_days) | !is.na(info$depth_days)]
    })

    shiny::observe({
      choices <- stats_tags()
      current <- shiny::isolate(input$view_tag)
      shiny::updateSelectInput(session, "view_tag", choices = choices, selected = if (isTRUE(current %in% choices)) current else choices[1])
    })

    view_file <- shiny::reactive({
      shiny::req(input$view_tag, input$view_stats)
      stats_files(state$project, input$view_tag)[[input$view_stats]]
    })

    output$view_note <- shiny::renderUI({
      if (length(stats_tags()) == 0) {
        shiny::p(class = "text-muted", "Create daily statistics to see them here, one row per day.")
      } else if (!file.exists(view_file())) {
        shiny::p(class = "text-muted", "These statistics haven't been made for this tag yet.")
      }
    })

    output$stats_table <- DT::renderDT({
      state$refresh
      file <- view_file()
      shiny::req(file.exists(file))
      stats <- utils::read.csv(file, check.names = FALSE)
      stats$tag_ID <- NULL
      numeric_cols <- vapply(stats, is.numeric, logical(1))
      stats[numeric_cols] <- lapply(stats[numeric_cols], signif, digits = 4)
      first <- intersect("date_only", names(stats))
      stats <- stats[, c(first, setdiff(names(stats), first)), drop = FALSE]
      DT::datatable(stats, rownames = FALSE, selection = "none", class = "display nowrap", options = list(scrollX = TRUE, pageLength = 10, dom = "tp"))
    })

    # The dive shapes of the tag shown, by day
    dive_shape_plot <- shiny::reactive({
      state$refresh
      shiny::req(input$view_tag, identical(input$view_stats, "dive_daily"))
      dives <- read_dives(state$project, input$view_tag)
      shiny::validate(shiny::need(!is.null(dives), "No dives for this tag yet: tick 'Find dives' and run its statistics."))
      shiny::validate(shiny::need("shape" %in% names(dives), "These dives were found before dive shapes were added: run the statistics again to add them."))
      shiny::validate(shiny::need(any(!is.na(dives$shape) & dives$complete & !dives$gap), "No complete dive has enough records for a shape."))
      plot_dive_shapes(dives)
    })
    output$dive_shape_plot <- shiny::renderPlot(dive_shape_plot(), res = 96)
    shiny::observeEvent(input$save_dive_shapes, {
      file <- file.path(state$project, input$view_tag, "3_Stats", "dive_shapes.png")
      saved <- tryCatch(
        {
          ggplot2::ggsave(file, plot = dive_shape_plot(), width = 9, height = 4.5, dpi = 300)
          TRUE
        },
        error = function(e) {
          shiny::showNotification(conditionMessage(e), type = "error", duration = 10)
          FALSE
        }
      )
      if (saved) shiny::showNotification(paste("Saved", file))
    })

    # The water column of the tag shown
    thermal_plot <- shiny::reactive({
      state$refresh
      shiny::req(input$view_tag, identical(input$view_stats, "thermal"))
      thermal <- read_thermal(state$project, input$view_tag)
      shiny::validate(shiny::need(!is.null(thermal), "No water column for this tag yet: tick 'Describe the water column' and run its statistics (it needs temperature data)."))
      shiny::validate(shiny::need(nrow(thermal$profiles) > 0, "No depth bin had enough records for a profile."))
      plot_thermal_structure(thermal)
    })
    output$thermal_plot <- shiny::renderPlot(thermal_plot(), res = 96)
    shiny::observeEvent(input$save_thermal, {
      file <- file.path(state$project, input$view_tag, "3_Stats", "water_column.png")
      saved <- tryCatch(
        {
          ggplot2::ggsave(file, plot = thermal_plot(), width = 10, height = 5, dpi = 300)
          TRUE
        },
        error = function(e) {
          shiny::showNotification(conditionMessage(e), type = "error", duration = 10)
          FALSE
        }
      )
      if (saved) shiny::showNotification(paste("Saved", file))
    })

    # Dawn and dusk of the tag shown
    twilight_plot <- shiny::reactive({
      state$refresh
      shiny::req(input$view_tag, identical(input$view_stats, "twilight"))
      twilight <- read_twilight(state$project, input$view_tag)
      shiny::validate(shiny::need(!is.null(twilight), "No dawn and dusk for this tag yet: tick 'Describe dawn, dusk and migration' and run its statistics."))
      shiny::validate(shiny::need(nrow(twilight$around) > 0, "No records around dawn or dusk."))
      plot_twilight(twilight)
    })
    output$twilight_plot <- shiny::renderPlot(twilight_plot(), res = 96)
    shiny::observeEvent(input$save_twilight, {
      file <- file.path(state$project, input$view_tag, "3_Stats", "dawn_dusk.png")
      saved <- tryCatch(
        {
          ggplot2::ggsave(file, plot = twilight_plot(), width = 10, height = 4.5, dpi = 300)
          TRUE
        },
        error = function(e) {
          shiny::showNotification(conditionMessage(e), type = "error", duration = 10)
          FALSE
        }
      )
      if (saved) shiny::showNotification(paste("Saved", file))
    })

    # Diel vertical migration of the tag shown
    dvm_plot <- shiny::reactive({
      state$refresh
      shiny::req(input$view_tag, identical(input$view_stats, "twilight"))
      twilight <- read_twilight(state$project, input$view_tag)
      shiny::req(!is.null(twilight))
      shiny::validate(shiny::need("dvm_type" %in% names(twilight$daily), "No migration types for this tag: run its statistics again to add them."))
      shiny::validate(shiny::need(any(!is.na(twilight$daily$dvm_type)), "No days with enough records in the day and the night for a migration type."))
      plot_dvm(twilight)
    })
    output$dvm_plot <- shiny::renderPlot(dvm_plot(), res = 96)
    shiny::observeEvent(input$save_dvm, {
      file <- file.path(state$project, input$view_tag, "3_Stats", "migration.png")
      saved <- tryCatch(
        {
          ggplot2::ggsave(file, plot = dvm_plot(), width = 9, height = 4, dpi = 300)
          TRUE
        },
        error = function(e) {
          shiny::showNotification(conditionMessage(e), type = "error", duration = 10)
          FALSE
        }
      )
      if (saved) shiny::showNotification(paste("Saved", file))
    })

    # For Run all: make the statistics the imported tags don't have yet
    list(run_pending = function(then) {
      info <- tag_info()
      todo <- if (is.null(info)) character() else info$tag_ID[is.na(info$depth_days) | (info$wavelet & is.na(info$wave_days))]
      if (length(todo) == 0) {
        then()
        return(TRUE)
      }
      run_stats(todo, then = then)
    })
  })
}
