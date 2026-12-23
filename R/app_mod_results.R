# App step 7: plot each tag's depth record coloured by cluster, and example
# days from each cluster.

#' @noRd
mod_results_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::tagList(
    bslib::card(
      bslib::card_header("Clustering results"),
      bslib::layout_column_wrap(
        width = "300px",
        fill = FALSE,
        results_source_input(ns("source"), "Results to plot"),
        shiny::uiOutput(ns("source_note"))
      )
    ),
    bslib::card(
      bslib::card_header("Depth record by cluster"),
      bslib::layout_sidebar(
        sidebar = bslib::sidebar(
          width = 300,
          shiny::selectInput(ns("tdr_tag"), "Tag", choices = NULL),
          shiny::radioButtons(
            ns("downsample"), "Points to plot",
            choiceNames = list(
              shiny::tagList("Fast preview ", help_tip(paste0(
                "Splits the record into ", format(preview_bins, big.mark = ","), " time slices and plots only the ",
                "shallowest and deepest record in each, so every dive's extremes are kept."
              ))),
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
          shiny::selectizeInput(ns("date_breaks"), "Date breaks", choices = date_break_choices, selected = "1 day", options = list(create = TRUE)),
          shiny::checkboxInput(ns("legend"), "Show legend", value = TRUE),
          shiny::actionButton(ns("create_tdr"), "Create plot", class = "btn-primary"),
          shiny::actionButton(ns("save_tdr"), "Save PNG")
        ),
        shiny::uiOutput(ns("tdr_note")),
        shiny::plotOutput(ns("tdr_plot"), height = "500px", fill = FALSE)
      )
    ),
    bslib::card(
      bslib::card_header("Example days from each cluster"),
      bslib::layout_sidebar(
        sidebar = bslib::sidebar(
          width = 300,
          shiny::numericInput(
            ns("no_days"),
            shiny::tagList("Days per cluster ", help_tip("The days closest to the centre of each cluster, i.e. the most typical days of that behaviour.")),
            value = 1, min = 1, step = 1
          ),
          shiny::numericInput(ns("days_every"), "Plot every n records", value = 1, min = 1, step = 1),
          bslib::layout_column_wrap(
            width = "120px",
            fill = FALSE,
            shiny::numericInput(ns("days_y_max"), "Max depth (m)", value = 250, min = 1),
            shiny::numericInput(ns("days_y_step"), "Depth ticks (m)", value = 50, min = 1)
          ),
          shiny::checkboxInput(
            ns("diel_shade"),
            shiny::tagList("Shade night ", help_tip("Shades night-time in grey. Needs diel statistics from step 4.")),
            value = FALSE
          ),
          shiny::numericInput(ns("dpi"), "Image resolution (dpi)", value = 150, min = 50, step = 50),
          shiny::actionButton(ns("create_days"), "Create plots", class = "btn-primary"),
          shiny::div(class = "text-muted small", shiny::textOutput(ns("days_time")))
        ),
        shiny::selectInput(ns("days_figure"), "Figure", choices = NULL, width = "100%"),
        shiny::uiOutput(ns("days_note")),
        shiny::imageOutput(ns("days_image"), height = "auto", fill = FALSE),
        shiny::h6("Log", class = "mt-3"),
        shiny::verbatimTextOutput(ns("log"))
      )
    ),
    bslib::card(
      bslib::card_header("How the clusters follow each other"),
      bslib::layout_sidebar(
        sidebar = bslib::sidebar(
          width = 300,
          shiny::radioButtons(
            ns("seq_type"), "Plot",
            choiceNames = list("Chance of each cluster on the next day", "Clusters in each month"),
            choiceValues = c("transitions", "months")
          ),
          shiny::actionButton(ns("save_seq"), "Save PNG"),
          shiny::downloadButton(ns("download_runs"), "Runs (csv)"),
          shiny::downloadButton(ns("download_transitions"), "Transitions (csv)")
        ),
        shiny::p(
          "How long the animal stays in each behaviour, and which follows which (see ?cluster_sequences). A day",
          "without a cluster, e.g. with too few records, breaks the sequence. Runs at the ends of a record or next to",
          "such a day may have been longer, so the mean and median are of complete runs. Staying in a cluster more",
          "often than expected if days were independent shows the behaviour persists."
        ),
        shiny::uiOutput(ns("seq_note")),
        shiny::plotOutput(ns("seq_plot"), height = "420px", fill = FALSE),
        shiny::h6("Persistence of each cluster", class = "mt-3"),
        shiny::p(
          class = "text-muted small",
          "Runs are in days (or windows). Complete runs have another cluster just before and after; the mean and median are of",
          "those. 'Chance it stays' is of the same cluster on the next day, and 'Expected by chance' that chance if",
          "days were independent."
        ),
        shiny::tableOutput(ns("seq_table"))
      )
    ),
    bslib::card(
      bslib::card_header("Consistency between individuals"),
      shiny::p(
        "Whether the tagged animals use the clusters alike (see ?individual_consistency). Each tag's proportional",
        "similarity index (PSi) is 1 if it uses the clusters as all tags together do, and lower the more it specialises;",
        "IS is their mean. Each is compared with simulations in which each tag keeps its number of days and behaviours",
        "last about as long as in the records, so a low p shows a difference that long runs alone don't explain. It needs",
        "at least 2 tags with 5 days each, and describes the clusters: it doesn't change them."
      ),
      shiny::div(
        class = "mb-2",
        shiny::actionButton(ns("save_consistency"), "Save PNG"),
        shiny::downloadButton(ns("download_consistency"), "Tags (csv)")
      ),
      shiny::uiOutput(ns("consistency_note")),
      shiny::plotOutput(ns("consistency_plot"), height = "400px", fill = FALSE),
      shiny::tableOutput(ns("consistency_table")),
      shiny::h6("Repeatability of the daily statistics", class = "mt-3"),
      shiny::p(
        class = "text-muted small",
        "The share of each statistic's variance between tags rather than between days of the same tag: 0 when the tags",
        "don't differ, 1 when each tag's days are all alike. Its 95% interval, from resampling the tags, needs at least 5 tags."
      ),
      shiny::tableOutput(ns("repeatability_table"))
    ),
    bslib::card(
      bslib::card_header("Differences between groups"),
      shiny::p(
        "Whether groups of tags, such as females and males, sites or seasons, use the clusters differently and differ in",
        "their daily statistics (see ?compare_groups). Each tag counts once, as days of the same animal aren't",
        "independent. With few tags p can't be small, however different the groups: the smallest p each test could give",
        "is shown."
      ),
      shiny::p(
        class = "text-muted small",
        "Add a grouping, then double-click a cell to type each tag's group and press Enter; leave it empty to leave the tag out. The groups",
        "are saved in tag_groups.csv in the project folder."
      ),
      shiny::div(
        class = "d-flex align-items-end gap-2 mb-2",
        shiny::textInput(ns("new_grouping"), "New grouping", placeholder = "e.g. sex"),
        shiny::div(class = "mb-3", shiny::actionButton(ns("add_grouping"), "Add"))
      ),
      DT::DTOutput(ns("groups_edit"), fill = FALSE),
      shiny::selectInput(ns("group_by"), "Compare by", choices = character()),
      shiny::div(
        class = "mb-2",
        shiny::actionButton(ns("save_groups"), "Save PNGs"),
        shiny::downloadButton(ns("download_groups"), "Tests (csv)")
      ),
      shiny::uiOutput(ns("groups_note")),
      shiny::plotOutput(ns("groups_plot"), height = "400px", fill = FALSE),
      shiny::tableOutput(ns("groups_table")),
      shiny::tableOutput(ns("groups_tests")),
      shiny::plotOutput(ns("groups_stats_plot"), height = "500px", fill = FALSE)
    ),
    bslib::card(
      bslib::card_header("Change points"),
      shiny::p(
        "The days on which each tag's daily statistics shift to a new level and stay there, such as the start of a migration",
        "or a change of habitat (see ?change_points). A change is a shift in the average of the statistics, not of the cluster:",
        "it shows when the mix of behaviours changed. Short runs of unusual days can also be found as changes, so look at the",
        "plot. It needs days, not windows, and describes the clusters: it doesn't change them."
      ),
      shiny::div(
        class = "d-flex flex-wrap align-items-end gap-3",
        shiny::numericInput(ns("cp_penalty"), shiny::tagList("Penalty ", help_tip("A multiple of the penalty for each change (1 is the Bayesian information criterion's). Higher finds fewer changes.")), value = 1, min = 0.1, step = 0.5, width = "130px"),
        shiny::numericInput(ns("cp_min_days"), shiny::tagList("Shortest segment (days) ", help_tip("No segment between changes is shorter than this.")), value = 5, min = 2, step = 1, width = "220px"),
        shiny::selectInput(ns("cp_tag"), "Tag", choices = NULL, width = "180px")
      ),
      shiny::div(
        class = "mb-2",
        shiny::actionButton(ns("save_cp"), "Save PNG"),
        shiny::downloadButton(ns("download_cp"), "Changes (csv)"),
        shiny::downloadButton(ns("download_segments"), "Segments (csv)")
      ),
      shiny::uiOutput(ns("cp_note")),
      shiny::plotOutput(ns("cp_plot"), height = "640px", fill = FALSE),
      shiny::tableOutput(ns("cp_table"))
    ),
    bslib::card(
      bslib::card_header("Check with a hidden Markov model"),
      shiny::p(
        "K-means treats each day on its own. A hidden Markov model (see ?hmm_check) allows for each day's behaviour",
        "depending on the day before. It is fitted with as many states as clusters, starting from them, and its states",
        "compared with the clusters: if they are mostly the same days, the clusters don't depend on treating days as",
        "independent. Where the two differ, neither is necessarily right. It needs days, not windows."
      ),
      shiny::radioButtons(ns("hmm_type"), NULL, choices = c("Each day" = "timeline", "Agreement" = "agreement"), inline = TRUE),
      shiny::div(
        class = "mb-2",
        shiny::actionButton(ns("save_hmm"), "Save PNG"),
        shiny::downloadButton(ns("download_hmm"), "Days (csv)")
      ),
      shiny::uiOutput(ns("hmm_note")),
      shiny::plotOutput(ns("hmm_plot"), height = "auto", fill = FALSE),
      shiny::tableOutput(ns("hmm_table"))
    ),
    bslib::card(
      bslib::card_header("How many days and tags are needed"),
      shiny::p(
        "How many days of a record, and how many tags, are needed to describe the time budget: the percentage of days in",
        "each cluster (see ?sample_size). Every block of consecutive days is compared with the whole record by the",
        "proportional similarity index (PSi, 1 for the same time budget), and subsets of tags with all tags. The comparison",
        "is with the records in hand: where the days needed are close to a record's length, a longer record would probably",
        "have changed its time budget."
      ),
      shiny::div(
        class = "d-flex flex-wrap align-items-end gap-3",
        shiny::radioButtons(ns("ss_type"), "For", choices = c("Days" = "days", "Tags" = "tags"), inline = TRUE),
        shiny::numericInput(
          ns("ss_target"),
          shiny::tagList("PSi to reach ", help_tip("How alike the time budget of fewer days or tags must be to the whole data's: 1 the same, 0 nothing in common.")),
          value = 0.9, min = 0.5, max = 1, step = 0.05, width = "150px"
        )
      ),
      shiny::div(
        class = "mb-2",
        shiny::actionButton(ns("save_ss"), "Save PNG"),
        shiny::downloadButton(ns("download_ss"), "Curves (csv)")
      ),
      shiny::uiOutput(ns("ss_note")),
      shiny::plotOutput(ns("ss_plot"), height = "420px", fill = FALSE),
      shiny::tableOutput(ns("ss_table"))
    ),
    bslib::card(
      bslib::card_header("Clusters by moon phase"),
      shiny::p(
        "The percentage of days of each moon phase in each cluster, to see whether a behaviour follows the moon.",
        "The phase is the moon's at the middle of each day. The moon isn't clustered: it describes the clusters."
      ),
      shiny::uiOutput(ns("moon_note")),
      shiny::plotOutput(ns("moon_plot"), height = "400px", fill = FALSE),
      shiny::div(shiny::actionButton(ns("save_moon"), "Save PNG"))
    ),
    bslib::card(
      bslib::card_header("Water column by cluster"),
      shiny::p(
        "Each day's temperature profile, with the mixed layer depth, the thermocline and the day's cluster above, to see",
        "whether a behaviour follows the water column (see ?thermal_structure). Made in step 4 for tags with temperature.",
        "The profile covers only the depths the animal visited. It isn't clustered: it describes the clusters."
      ),
      shiny::selectInput(ns("thermal_tag"), "Tag", choices = NULL),
      shiny::uiOutput(ns("thermal_note")),
      shiny::plotOutput(ns("thermal_plot"), height = "420px", fill = FALSE),
      shiny::div(shiny::actionButton(ns("save_thermal"), "Save PNG"))
    ),
    bslib::card(
      bslib::card_header("Temperature preference"),
      shiny::p(
        "Whether the animal spent more or less time at each temperature than the water column it moved through offered",
        "(see ?temperature_preference). Manly's selection ratio is each temperature class's share of the time divided by its",
        "share of the water available: each day's depth bins from the shallowest to the deepest it reached. Above 1, more time",
        "there than the water offered. The water available is only what it reached, and time at a temperature is also time",
        "at a depth. Made from the water column of step 4; it describes the clusters."
      ),
      shiny::div(
        class = "d-flex flex-wrap align-items-end gap-3",
        shiny::radioButtons(ns("pref_by"), "For", choices = c("Each tag" = "tag", "Each cluster" = "cluster"), inline = TRUE),
        shiny::numericInput(
          ns("pref_width"),
          shiny::tagList(paste0("Class width (", intToUtf8(176), "C) "), help_tip("The width of the temperature classes. Narrow classes give more detail but rarer, less certain ones.")),
          value = 1, min = 0.1, step = 0.5, width = "170px"
        )
      ),
      shiny::div(
        class = "mb-2",
        shiny::actionButton(ns("save_pref"), "Save PNG"),
        shiny::downloadButton(ns("download_pref"), "Selection ratios (csv)")
      ),
      shiny::uiOutput(ns("pref_note")),
      shiny::plotOutput(ns("pref_plot"), height = "460px", fill = FALSE),
      shiny::tableOutput(ns("pref_table"))
    ),
    bslib::card(
      bslib::card_header("Dive shapes by cluster"),
      shiny::p(
        "The percentage of the dives of the days in each cluster that are V-shaped, U-shaped and square, with the",
        "percentage with wiggles above each bar (see ?find_dives). Made in step 4 with Find dives. Shapes aren't clustered:",
        "they describe the clusters."
      ),
      shiny::uiOutput(ns("dive_shape_note")),
      shiny::plotOutput(ns("dive_shape_plot"), height = "360px", fill = FALSE),
      shiny::div(shiny::actionButton(ns("save_dive_shapes"), "Save PNG"))
    ),
    bslib::card(
      bslib::card_header("Dawn and dusk by cluster"),
      shiny::p(
        "The median depth around sunrise and sunset of the days in each cluster, with dawn and dusk shaded, to see how",
        "each behaviour moves at dawn and dusk (see ?twilight_stats). Made in step 4. It isn't clustered: it describes the clusters."
      ),
      shiny::uiOutput(ns("twilight_note")),
      shiny::plotOutput(ns("twilight_plot"), height = "380px", fill = FALSE),
      shiny::div(shiny::actionButton(ns("save_twilight"), "Save PNG"))
    ),
    bslib::card(
      bslib::card_header("Diel vertical migration by cluster"),
      shiny::p(
        "The percentage of the days in each cluster with a normal (deeper by day), reverse (deeper by night) or no diel",
        "vertical migration, from their mean depths in the day and at night, leaving out dawn and dusk (see ?twilight_stats).",
        "Made in step 4. It isn't clustered: it describes the clusters."
      ),
      shiny::uiOutput(ns("dvm_note")),
      shiny::plotOutput(ns("dvm_plot"), height = "380px", fill = FALSE),
      shiny::div(shiny::actionButton(ns("save_dvm"), "Save PNG"))
    ),
    bslib::card(
      bslib::card_header("Results table, methods and report"),
      shiny::p(
        "One table with a row per day: tag, date, cluster, distance from the cluster centre, the percentage of real",
        "records, the position (from GPS files), the depth statistics, the principal component scores, the dives,",
        "water column and dawn and dusk (if made in step 4) and the moon. The",
        "methods text describes the settings used in each step, with references: check and edit it before use.",
        "The R script has the FishDiveR code that repeats the analysis with those settings, to keep with your",
        "results or to carry on in R."
      ),
      shiny::checkboxInput(
        ns("moon"),
        shiny::tagList("Add the moon ", help_tip(paste(
          "Adds each day's moon illumination (the fraction of its disc lit) and phase to the results table, methods text,",
          "R script and report and, for tags with a GPS file, the percentage of the night when the moon was up."
        ))),
        value = TRUE
      ),
      shiny::div(
        shiny::downloadButton(ns("download_table"), "Download results table (csv)", class = "btn-primary"),
        shiny::downloadButton(ns("download_methods"), "Download methods text"),
        shiny::downloadButton(ns("download_script"), "Download R script"),
        shiny::downloadButton(ns("download_report"), "Download report (HTML)")
      ),
      shiny::p(
        class = "text-muted small mt-2",
        "The report is one HTML file to share or keep: the days of each tag in each cluster, each cluster's",
        "statistics, their dives, water temperature and temperature preference, and the moon, how the clusters follow each other, the consistency between individuals, the differences between groups, the change points, the cluster stability, a check with a hidden Markov model, the days and tags needed, the depth records by cluster, the example days and wavelet spectra",
        "made so far, the methods text and each day's cluster. It opens in any web browser."
      ),
      shiny::uiOutput(ns("methods_note")),
      shiny::verbatimTextOutput(ns("methods"))
    )
  )
}

#' @noRd
mod_results_server <- function(id, state) {
  shiny::moduleServer(id, function(input, output, session) {
    results_log <- shiny::reactiveVal(character())

    # Sources with a saved k-means result
    sources <- shiny::reactive({
      state$refresh
      shiny::req(state$project)
      s <- kmeans_sources(state$project, state$tags$tag_ID, classified = TRUE)
      s[file.exists(file.path(s, "5_k-means", "kmeans_result.rds"))]
    })

    shiny::observe({
      update_source_input(session, "source", sources(), shiny::isolate(input$source))
    })

    kmeans_result <- shiny::reactive({
      state$refresh
      shiny::req(input$source)
      file <- file.path(input$source, "5_k-means", "kmeans_result.rds")
      shiny::req(file.exists(file))
      readRDS(file)
    })

    k <- shiny::reactive(n_clusters(kmeans_result()))
    result_tags <- shiny::reactive(unique(as.character(kmeans_result()$tag_ID)))

    ## Results table and methods text
    gps_files <- shiny::reactive({
      tags <- state$tags
      has_gps <- !is.na(tags$GPS) & nzchar(tags$GPS)
      stats::setNames(tags$GPS[has_gps], tags$tag_ID[has_gps])
    })

    table_data <- shiny::reactive({
      file <- file.path(input$source, "5_k-means", "combined_stats.rds")
      shiny::req(file.exists(file))
      results_table(kmeans_result(), readRDS(file), data_folder = state$project, GPS = gps_files(), moon = isTRUE(input$moon))
    })

    # The seed set before k-means, if any
    kmeans_seed <- function() {
      seed <- read_project_settings(state$project)[["cluster-seed"]]
      if (isTRUE(seed >= 0)) round(seed) else NULL
    }

    cp_settings <- shiny::reactive({
      list(
        penalty = if (is.numeric(input$cp_penalty) && isTRUE(input$cp_penalty > 0)) input$cp_penalty else 1,
        min_days = if (is.numeric(input$cp_min_days) && isTRUE(input$cp_min_days >= 2)) round(input$cp_min_days) else 5
      )
    })

    methods <- shiny::reactive({
      state$refresh
      methods_text(
        state$project, result_tags(), kmeans_result = kmeans_result(), seed = kmeans_seed(),
        GPS = gps_files(), moon = isTRUE(input$moon), changes = cp_settings(), preference = pref_settings(),
        sample_size = ss_settings()
      )
    })

    output$download_table <- shiny::downloadHandler(
      filename = function() paste0("FishDiveR_results_k=", k(), ".csv"),
      content = function(file) utils::write.csv(table_data(), file, row.names = FALSE)
    )

    output$download_methods <- shiny::downloadHandler(
      filename = function() "FishDiveR_methods.txt",
      content = function(file) writeLines(methods(), file)
    )

    output$download_script <- shiny::downloadHandler(
      filename = function() "FishDiveR_script.R",
      content = function(file) {
        script <- r_script(
          state$project, result_tags(), kmeans_result = kmeans_result(), seed = kmeans_seed(),
          GPS = gps_files(), moon = isTRUE(input$moon), changes = cp_settings(), preference = pref_settings(),
          sample_size = ss_settings()
        )
        writeLines(script, file)
      }
    )

    output$download_report <- shiny::downloadHandler(
      filename = function() paste0("FishDiveR_report_k=", k(), ".html"),
      content = function(file) {
        results_report(
          state$project, result_tags(), kmeans_result = kmeans_result(),
          kmeans_data = readRDS(file.path(input$source, "5_k-means", "combined_stats.rds")),
          seed = kmeans_seed(), GPS = gps_files(), moon = isTRUE(input$moon), changes = cp_settings(), preference = pref_settings(),
          sample_size = ss_settings(),
          palette = if (is.null(state$palette)) "default" else state$palette, file = file
        )
      }
    )

    ## How the clusters follow each other
    sequences <- shiny::reactive({
      shiny::req(length(sources()) > 0)
      cluster_sequences(table_data(), data_folder = state$project, k = k())
    })

    seq_plot <- shiny::reactive({
      plot_cluster_sequences(
        sequences(), type = if (is.null(input$seq_type)) "transitions" else input$seq_type,
        palette = if (is.null(state$palette)) "default" else state$palette
      )
    })

    output$seq_note <- shiny::renderUI({
      if (length(sources()) == 0) return(shiny::p(class = "text-muted", "Run k-means in step 6 first."))
      s <- tryCatch(sequences(), error = function(e) e)
      if (inherits(s, "error")) return(shiny::p(class = "text-danger", conditionMessage(s)))
      unit <- if (s$settings$windowed) "windows" else "days"
      shiny::p(class = "text-muted", paste0(
        sum(s$transitions), " pairs of consecutive ", unit, ", ", nrow(s$runs), " runs (", sum(s$runs$complete), " complete)."
      ))
    })

    output$seq_plot <- shiny::renderPlot(seq_plot(), res = 96)

    output$seq_table <- shiny::renderTable(
      {
        s <- sequences()
        p <- s$persistence
        unit <- if (s$settings$windowed) "windows" else "days"
        out <- data.frame(
          Cluster = p$cluster,
          p[[if (s$settings$windowed) "windows" else "days"]],
          Runs = p$runs,
          Complete = p$complete_runs,
          p$mean_run, p$median_run, p$longest_run,
          `Chance it stays` = p$stay,
          `Expected by chance` = p$stay_expected,
          check.names = FALSE
        )
        names(out)[c(2, 5, 6, 7)] <- c(
          paste0(toupper(substring(unit, 1, 1)), substring(unit, 2)), "Mean run", "Median run", "Longest run"
        )
        out
      },
      digits = 2, na = ""
    )

    shiny::observeEvent(input$save_seq, {
      plot <- tryCatch(seq_plot(), error = function(e) NULL)
      if (is.null(plot)) {
        shiny::showNotification("Run k-means in step 6 first.", type = "error")
        return()
      }
      type <- if (identical(input$seq_type, "months")) "months" else "transitions"
      file <- file.path(input$source, "5_k-means", paste0("Cluster_", type, "_k=", k(), ".png"))
      saved <- tryCatch(
        {
          ggplot2::ggsave(file, plot = plot, width = if (type == "months") 8 else 6, height = 5, dpi = 300)
          TRUE
        },
        error = function(e) {
          shiny::showNotification(conditionMessage(e), type = "error", duration = 10)
          FALSE
        }
      )
      if (saved) shiny::showNotification(paste("Saved", file))
    })

    output$download_runs <- shiny::downloadHandler(
      filename = function() paste0("FishDiveR_runs_k=", k(), ".csv"),
      content = function(file) utils::write.csv(sequences()$runs, file, row.names = FALSE)
    )

    output$download_transitions <- shiny::downloadHandler(
      filename = function() paste0("FishDiveR_transitions_k=", k(), ".csv"),
      content = function(file) utils::write.csv(transitions_long(sequences()), file, row.names = FALSE)
    )

    ## Consistency between individuals
    consistency <- shiny::reactive({
      shiny::req(length(sources()) > 0)
      days <- table_data()
      shiny::validate(shiny::need(length(unique(days$tag_ID)) > 1, "Consistency between individuals needs more than one tag."))
      individual_consistency(days, data_folder = state$project, k = k(), seed = 1)
    })

    consistency_plot <- shiny::reactive({
      plot_individual_consistency(consistency(), palette = if (is.null(state$palette)) "default" else state$palette)
    })

    output$consistency_note <- shiny::renderUI({
      if (length(sources()) == 0) return(shiny::p(class = "text-muted", "Run k-means in step 6 first."))
      if (length(unique(table_data()$tag_ID)) < 2) {
        return(shiny::p(class = "text-muted", "These results have one tag: consistency between individuals needs more than one."))
      }
      ic <- tryCatch(consistency(), error = function(e) e)
      if (inherits(ic, "error")) return(shiny::p(class = "text-danger", conditionMessage(ic)))
      s <- ic$summary
      shiny::p(class = "text-muted", paste0(
        "IS ", sprintf("%.2f", s$is), " (", sprintf("%.2f", s$is_expected), " expected by chance, p = ", format_p(s$is_p),
        "); Cram", intToUtf8(233), "r's V ", sprintf("%.2f", s$cramers_v), " (p = ", format_p(s$cramers_v_p), "), from ",
        s$tags, " tags and ", s$days, if (ic$settings$windowed) " windows" else " days", ".",
        if (length(ic$left_out) > 0) paste0(" Left out with fewer than ", ic$settings$min_days, " days: ", and_list(ic$left_out), ".") else ""
      ))
    })

    output$consistency_plot <- shiny::renderPlot(consistency_plot(), res = 96)

    output$consistency_table <- shiny::renderTable(
      {
        t <- consistency()$tags
        out <- t[c("tag_ID", "days", paste0("cluster_", seq_len(k())), "psi", "psi_expected", "psi_p")]
        names(out) <- c("Tag", "Days", paste("Cluster", seq_len(k()), "(%)"), "PSi", "Expected by chance", "p")
        out$Days <- as.integer(out$Days)
        pct <- paste("Cluster", seq_len(k()), "(%)")
        out[pct] <- lapply(out[pct], function(x) sprintf("%.0f", x))
        out$p <- vapply(out$p, format_p, character(1))
        out
      },
      digits = 2, na = ""
    )

    output$repeatability_table <- shiny::renderTable(
      {
        r <- consistency()$repeatability
        shiny::req(nrow(r) > 0)
        data.frame(
          Statistic = r$variable, Tags = as.integer(r$tags), Days = as.integer(r$days), Repeatability = r$r,
          `95% interval` = ifelse(is.finite(r$r_lower), sprintf("%.2f to %.2f", r$r_lower, r$r_upper), ""),
          check.names = FALSE
        )
      },
      digits = 2, na = ""
    )

    shiny::observeEvent(input$save_consistency, {
      plot <- tryCatch(consistency_plot(), error = function(e) NULL)
      if (is.null(plot)) {
        shiny::showNotification("Consistency between individuals needs k-means results with more than one tag.", type = "error")
        return()
      }
      file <- file.path(input$source, "5_k-means", paste0("Individual_consistency_k=", k(), ".png"))
      saved <- tryCatch(
        {
          ggplot2::ggsave(file, plot = plot, width = max(6, 1.5 + 0.7 * (nrow(consistency()$tags) + 1)), height = 5, dpi = 300)
          TRUE
        },
        error = function(e) {
          shiny::showNotification(conditionMessage(e), type = "error", duration = 10)
          FALSE
        }
      )
      if (saved) shiny::showNotification(paste("Saved", file))
    })

    output$download_consistency <- shiny::downloadHandler(
      filename = function() paste0("FishDiveR_individuals_k=", k(), ".csv"),
      content = function(file) utils::write.csv(consistency()$tags, file, row.names = FALSE)
    )

    ## Differences between groups
    groups_file <- shiny::reactive({
      shiny::req(state$project)
      file.path(state$project, "tag_groups.csv")
    })
    tag_groups <- shiny::reactiveVal(data.frame(tag_ID = character(), stringsAsFactors = FALSE))

    shiny::observe({
      state$refresh
      file <- groups_file()
      groups <- if (file.exists(file)) {
        tryCatch(
          utils::read.csv(file, colClasses = "character", na.strings = c("", "NA"), check.names = FALSE),
          error = function(e) NULL
        )
      }
      if (is.null(groups) || !"tag_ID" %in% names(groups)) groups <- data.frame(tag_ID = character(), stringsAsFactors = FALSE)
      tag_groups(groups)
    })

    save_tag_groups <- function(groups) {
      tag_groups(groups)
      tryCatch(
        utils::write.csv(groups, groups_file(), row.names = FALSE, na = ""),
        error = function(e) shiny::showNotification(paste("Could not save tag_groups.csv:", conditionMessage(e)), type = "error")
      )
    }

    groupings <- shiny::reactive(setdiff(names(tag_groups()), "tag_ID"))

    shiny::observe({
      choices <- groupings()
      current <- shiny::isolate(input$group_by)
      shiny::updateSelectInput(session, "group_by", choices = choices, selected = if (!is.null(current) && current %in% choices) current else choices[1])
    })

    # The groups of the tags in these results, one column per grouping
    groups_shown <- shiny::reactive({
      groups <- tag_groups()
      tags <- sort(result_tags())
      shown <- data.frame(tag_ID = tags, stringsAsFactors = FALSE)
      for (g in groupings()) shown[[g]] <- groups[[g]][match(tags, groups$tag_ID)]
      shown
    })

    output$groups_edit <- DT::renderDT({
      shown <- groups_shown()
      names(shown)[1] <- "Tag"
      DT::datatable(
        shown,
        editable = list(target = "cell", disable = list(columns = 0)), selection = "none", rownames = FALSE,
        fillContainer = FALSE, options = list(dom = "t", pageLength = 1000, ordering = FALSE),
        # Enter saves the cell, as clicking away does
        callback = DT::JS("table.on('keydown', 'td input', function(e) { if (e.keyCode === 13) $(this).trigger('blur'); });")
      )
    })

    shiny::observeEvent(input$groups_edit_cell_edit, {
      info <- input$groups_edit_cell_edit
      shown <- groups_shown()
      tag <- shown$tag_ID[info$row]
      grouping <- names(shown)[info$col + 1]
      if (is.na(tag) || is.na(grouping) || grouping == "tag_ID") return()
      value <- trimws(as.character(info$value))
      groups <- tag_groups()
      if (!tag %in% groups$tag_ID) {
        new_row <- groups[NA_integer_, , drop = FALSE]
        new_row$tag_ID <- tag
        groups <- rbind(groups, new_row)
      }
      groups[[grouping]][groups$tag_ID == tag] <- if (nzchar(value)) value else NA_character_
      rownames(groups) <- NULL
      save_tag_groups(groups)
    })

    shiny::observeEvent(input$add_grouping, {
      name <- trimws(input$new_grouping)
      if (!nzchar(name)) return(shiny::showNotification("Type a name for the grouping, e.g. sex.", type = "warning"))
      if (name == "tag_ID" || name %in% groupings()) return(shiny::showNotification(paste0("There is already a grouping called ", name, "."), type = "warning"))
      groups <- tag_groups()
      groups[[name]] <- rep(NA_character_, nrow(groups))
      save_tag_groups(groups)
      shiny::updateTextInput(session, "new_grouping", value = "")
    })

    comparison <- shiny::reactive({
      shiny::req(length(sources()) > 0, input$group_by, input$group_by %in% groupings())
      compare_groups(table_data(), tag_groups(), by = input$group_by, k = k(), seed = 1)
    })

    output$groups_note <- shiny::renderUI({
      if (length(sources()) == 0) return(shiny::p(class = "text-muted", "Run k-means in step 6 first."))
      if (length(groupings()) == 0) return(shiny::p(class = "text-muted", "Add a grouping to compare groups of tags."))
      cg <- tryCatch(comparison(), error = function(e) e)
      if (inherits(cg, "error")) return(shiny::p(class = "text-danger", conditionMessage(cg)))
      t1 <- cg$tests[cg$tests$test == "clusters", ]
      left <- cg$left_out
      shiny::p(class = "text-muted", paste0(
        "Use of the clusters: pseudo-F ", format_f(t1$statistic), ", R", intToUtf8(178), " ", sprintf("%.2f", t1$r2),
        ", p = ", format_p(t1$p), " (smallest possible ", format_p(t1$min_p), "), from ", nrow(cg$tags), " tags in ",
        nrow(cg$groups), " groups.",
        if (nrow(left) > 0) paste0(" Left out: ", and_list(paste0(left$tag_ID, " (", left$reason, ")")), ".") else ""
      ))
    })

    palette_now <- function() if (is.null(state$palette)) "default" else state$palette
    groups_plot <- shiny::reactive(plot_compare_groups(comparison(), palette = palette_now()))
    groups_stats_plot <- shiny::reactive({
      shiny::req(length(comparison()$settings$variables) > 0)
      plot_compare_groups(comparison(), type = "statistics")
    })
    output$groups_plot <- shiny::renderPlot(groups_plot(), res = 96)
    output$groups_stats_plot <- shiny::renderPlot(groups_stats_plot(), res = 96)

    output$groups_table <- shiny::renderTable(
      {
        g <- comparison()$groups
        out <- g[c("group", "tags", "days", paste0("cluster_", seq_len(k())))]
        names(out) <- c("Group", "Tags", if (isTRUE(comparison()$settings$windowed)) "Windows" else "Days", paste("Cluster", seq_len(k()), "(%)"))
        out$Tags <- as.integer(out$Tags)
        out[[3]] <- as.integer(out[[3]])
        pct <- paste("Cluster", seq_len(k()), "(%)")
        out[pct] <- lapply(out[pct], function(x) sprintf("%.0f", x))
        out
      },
      na = ""
    )

    output$groups_tests <- shiny::renderTable(
      {
        t <- comparison()$tests
        data.frame(
          Test = ifelse(t$test == "clusters", "Use of the clusters", t$test), Tags = as.integer(t$tags),
          `Pseudo-F or F` = vapply(t$statistic, format_f, character(1)),
          R2 = sprintf("%.2f", t$r2), p = vapply(t$p, format_p, character(1)),
          `Smallest possible p` = vapply(t$min_p, format_p, character(1)),
          check.names = FALSE
        )
      },
      na = ""
    )

    shiny::observeEvent(input$save_groups, {
      cg <- tryCatch(comparison(), error = function(e) NULL)
      if (is.null(cg)) {
        shiny::showNotification("Comparing groups needs k-means results and a grouping with at least 2 groups.", type = "error")
        return()
      }
      name <- gsub("[^A-Za-z0-9_.-]", "_", cg$settings$by)
      folder <- file.path(input$source, "5_k-means")
      files <- c(
        file.path(folder, paste0("Group_clusters_", name, "_k=", k(), ".png")),
        if (length(cg$settings$variables) > 0) file.path(folder, paste0("Group_statistics_", name, "_k=", k(), ".png"))
      )
      saved <- tryCatch(
        {
          ggplot2::ggsave(files[1], plot = plot_compare_groups(cg, palette = palette_now()), width = max(5, 2 + 1.2 * nrow(cg$groups)), height = 5, dpi = 300)
          if (length(files) > 1) ggplot2::ggsave(files[2], plot = plot_compare_groups(cg, type = "statistics"), width = 8, height = 6, dpi = 300)
          TRUE
        },
        error = function(e) {
          shiny::showNotification(conditionMessage(e), type = "error", duration = 10)
          FALSE
        }
      )
      if (saved) shiny::showNotification(paste("Saved", paste(basename(files), collapse = " and "), "in", folder))
    })

    output$download_groups <- shiny::downloadHandler(
      filename = function() paste0("FishDiveR_groups_", gsub("[^A-Za-z0-9_.-]", "_", input$group_by), "_k=", k(), ".csv"),
      content = function(file) utils::write.csv(comparison()$tests, file, row.names = FALSE)
    )

    ## Change points
    cp_windowed <- shiny::reactive({
      days <- table_data()
      "window" %in% names(days) && !all(is.na(days$window))
    })

    changes <- shiny::reactive({
      shiny::req(length(sources()) > 0)
      shiny::validate(shiny::need(!cp_windowed(), "Change points are found between days, so they need results with days, not windows."))
      change_points(table_data(), penalty = cp_settings()$penalty, min_days = cp_settings()$min_days)
    })

    shiny::observe({
      choices <- if (length(sources()) > 0) unique(table_data()$tag_ID) else character()
      current <- shiny::isolate(input$cp_tag)
      shiny::updateSelectInput(session, "cp_tag", choices = choices, selected = if (isTRUE(current %in% choices)) current else choices[1])
    })

    cp_plot <- shiny::reactive({
      shiny::req(input$cp_tag)
      cp <- changes()
      shiny::req(input$cp_tag %in% cp$days$tag_ID)
      plot_change_points(cp, tag = input$cp_tag, palette = if (is.null(state$palette)) "default" else state$palette)
    })

    output$cp_note <- shiny::renderUI({
      if (length(sources()) == 0) return(shiny::p(class = "text-muted", "Run k-means in step 6 first."))
      if (cp_windowed()) return(shiny::p(class = "text-muted", "These results are of windows: change points are found between days, so they need results with days."))
      cp <- tryCatch(changes(), error = function(e) e)
      if (inherits(cp, "error")) return(shiny::p(class = "text-danger", conditionMessage(cp)))
      n <- table(factor(cp$changes$tag_ID, levels = unique(cp$days$tag_ID)))
      shiny::p(class = "text-muted", paste0(
        nrow(cp$changes), if (nrow(cp$changes) == 1) " change" else " changes", " in ", length(n), if (length(n) == 1) " tag" else " tags",
        if (length(n) > 1) paste0(" (", paste0(names(n), ": ", n, collapse = ", "), ")") else "", ".",
        if (length(cp$settings$short) > 0) paste0(" Too short for a change (fewer than ", 2 * cp$settings$min_days, " days): ", and_list(cp$settings$short), ".") else ""
      ))
    })

    output$cp_plot <- shiny::renderPlot(cp_plot(), res = 96)

    output$cp_table <- shiny::renderTable(
      {
        ch <- changes()$changes
        shiny::req(nrow(ch) > 0)
        out <- data.frame(
          Tag = ch$tag_ID, `First day` = format(ch$date), `Days before` = as.integer(ch$days_before), `Days after` = as.integer(ch$days_after),
          `Largest shift` = ch$variable, Before = signif(ch$before, 3), After = signif(ch$after, 3),
          check.names = FALSE
        )
        if ("cluster_before" %in% names(ch)) {
          out$`Main cluster before` <- as.integer(ch$cluster_before)
          out$`Main cluster after` <- as.integer(ch$cluster_after)
        }
        out
      },
      digits = 3, na = ""
    )

    shiny::observeEvent(input$save_cp, {
      plot <- tryCatch(cp_plot(), error = function(e) NULL)
      if (is.null(plot)) {
        shiny::showNotification("Change points need k-means results with days.", type = "error")
        return()
      }
      file <- file.path(input$source, "5_k-means", paste0("Change_points_", input$cp_tag, "_k=", k(), ".png"))
      saved <- tryCatch(
        {
          ggplot2::ggsave(file, plot = plot, width = 8, height = 1.3 + 1.1 * length(changes()$settings$variables), dpi = 300)
          TRUE
        },
        error = function(e) {
          shiny::showNotification(conditionMessage(e), type = "error", duration = 10)
          FALSE
        }
      )
      if (saved) shiny::showNotification(paste("Saved", file))
    })

    output$download_cp <- shiny::downloadHandler(
      filename = function() paste0("FishDiveR_change_points_k=", k(), ".csv"),
      content = function(file) utils::write.csv(changes()$changes, file, row.names = FALSE)
    )

    output$download_segments <- shiny::downloadHandler(
      filename = function() paste0("FishDiveR_segments_k=", k(), ".csv"),
      content = function(file) utils::write.csv(changes()$segments, file, row.names = FALSE)
    )

    ## Check with a hidden Markov model
    hmm <- shiny::reactive({
      shiny::req(length(sources()) > 0)
      shiny::validate(
        shiny::need(!inherits(kmeans_result(), "FishDiveR_classified"), "The HMM check is for k-means results, not days classified with a saved model."),
        shiny::need(!cp_windowed(), "The HMM follows days from one to the next, so it needs results with days, not windows.")
      )
      kmeans_data <- readRDS(file.path(input$source, "5_k-means", "combined_stats.rds"))
      hmm_check(kmeans_result(), kmeans_data)
    })

    hmm_plot <- shiny::reactive({
      plot_hmm_check(hmm(), type = if (identical(input$hmm_type, "agreement")) "agreement" else "timeline", palette = if (is.null(state$palette)) "default" else state$palette)
    })

    output$hmm_note <- shiny::renderUI({
      if (length(sources()) == 0) return(shiny::p(class = "text-muted", "Run k-means in step 6 first."))
      h <- tryCatch(hmm(), error = function(e) e)
      if (inherits(h, "error")) return(shiny::p(class = "text-danger", conditionMessage(h)))
      s <- h$summary
      shiny::p(class = "text-muted", paste0(
        "The HMM's states agree with the clusters on ", round(s$agree), "% of ", s$days, " days (adjusted Rand index ",
        sprintf("%.2f", s$adjusted_rand), "; 1 = the same groups of days). The BIC ",
        if (s$bic_hmm < s$bic_mixture) "favours" else "doesn't favour", " dependence between days (", sprintf("%.1f", s$bic_hmm),
        " against ", sprintf("%.1f", s$bic_mixture), " without; lower is better)",
        if (s$bic_hmm < s$bic_mixture) ": the behaviours persist from day to day more than chance." else ".",
        " From ", s$components, " principal components explaining ", round(100 * s$variance), "% of the variance.",
        if (!isTRUE(s$converged)) " The model hadn't converged." else ""
      ))
    })

    output$hmm_plot <- shiny::renderPlot(hmm_plot(), res = 96, height = function() {
      tags <- tryCatch(hmm()$summary$tags, error = function(e) 1)
      if (identical(input$hmm_type, "agreement")) 450 else max(250, 110 + 95 * tags)
    })

    output$hmm_table <- shiny::renderTable(
      {
        cl <- hmm()$clusters
        data.frame(
          Cluster = cl$cluster, Days = as.integer(cl$days), `Days in its state (%)` = sprintf("%.0f", cl$agree),
          `Days in the state` = as.integer(cl$state_days), `Chance the next day is the same (clusters)` = cl$stay_kmeans,
          `Chance the next day is the same (HMM)` = cl$stay_hmm, `Mean days in the state (HMM)` = cl$duration_hmm,
          check.names = FALSE
        )
      },
      digits = 2, na = ""
    )

    shiny::observeEvent(input$save_hmm, {
      plot <- tryCatch(hmm_plot(), error = function(e) NULL)
      if (is.null(plot)) {
        shiny::showNotification("The HMM check needs k-means results with days.", type = "error")
        return()
      }
      type <- if (identical(input$hmm_type, "agreement")) "agreement" else "timeline"
      file <- file.path(input$source, "5_k-means", paste0("HMM_", type, "_k=", k(), ".png"))
      saved <- tryCatch(
        {
          if (type == "agreement") {
            ggplot2::ggsave(file, plot = plot, width = 6, height = 5.5, dpi = 300)
          } else {
            ggplot2::ggsave(file, plot = plot, width = 9, height = 1.6 + 1.2 * hmm()$summary$tags, dpi = 300)
          }
          TRUE
        },
        error = function(e) {
          shiny::showNotification(conditionMessage(e), type = "error", duration = 10)
          FALSE
        }
      )
      if (saved) shiny::showNotification(paste("Saved", file))
    })

    output$download_hmm <- shiny::downloadHandler(
      filename = function() paste0("FishDiveR_HMM_states_k=", k(), ".csv"),
      content = function(file) utils::write.csv(hmm()$days, file, row.names = FALSE)
    )

    ## How many days and tags are needed
    ss_settings <- shiny::reactive({
      list(target = if (is.numeric(input$ss_target) && isTRUE(input$ss_target > 0 && input$ss_target <= 1)) input$ss_target else 0.9)
    })

    needed <- shiny::reactive({
      shiny::req(length(sources()) > 0)
      sample_size(table_data(), target = ss_settings()$target, seed = 1)
    })

    ss_type <- shiny::reactive({
      if (identical(input$ss_type, "tags") && !is.null(tryCatch(needed()$tags, error = function(e) NULL))) "tags" else "days"
    })

    ss_plot <- shiny::reactive(plot_sample_size(needed(), type = ss_type()))

    output$ss_note <- shiny::renderUI({
      if (length(sources()) == 0) return(shiny::p(class = "text-muted", "Run k-means in step 6 first."))
      n <- tryCatch(needed(), error = function(e) e)
      if (inherits(n, "error")) return(shiny::p(class = "text-danger", conditionMessage(n)))
      tn <- n$tags_needed
      shiny::p(class = "text-muted", paste0(
        if (identical(input$ss_type, "tags") && is.null(tn)) "The tags need at least 3 tags; showing days. " else "",
        if (!is.null(tn)) {
          paste0(
            "Tags needed for a PSi of ", n$settings$target, " with all ", tn$tags, ": ",
            if (is.na(tn$tags_needed)) "not reached" else tn$tags_needed, " on average",
            if (!is.na(tn$tags_needed_most)) paste0(", ", tn$tags_needed_most, " in 95% of subsets") else "", "."
          )
        } else {
          ""
        }
      ))
    })

    output$ss_plot <- shiny::renderPlot(ss_plot(), res = 96)

    output$ss_table <- shiny::renderTable(
      {
        s <- needed()$summary
        unit <- if (isTRUE(needed()$settings$windowed)) "Windows" else "Days"
        out <- data.frame(
          Tag = s$tag_ID, a = as.integer(s$days),
          b = ifelse(is.na(s$days_needed), "not reached", s$days_needed),
          c = ifelse(is.na(s$days_needed_most), "not reached", s$days_needed_most),
          Clusters = as.integer(s$clusters), check.names = FALSE
        )
        names(out)[2:4] <- c(unit, paste(unit, "needed on average"), paste(unit, "needed in 95% of blocks"))
        out
      },
      na = ""
    )

    shiny::observeEvent(input$save_ss, {
      plot <- tryCatch(ss_plot(), error = function(e) NULL)
      if (is.null(plot)) {
        shiny::showNotification("Run k-means in step 6 first.", type = "error")
        return()
      }
      file <- file.path(input$source, "5_k-means", paste0("Sample_size_", ss_type(), "_k=", k(), ".png"))
      saved <- tryCatch(
        {
          ggplot2::ggsave(file, plot = plot, width = 7, height = 4.5, dpi = 300)
          TRUE
        },
        error = function(e) {
          shiny::showNotification(conditionMessage(e), type = "error", duration = 10)
          FALSE
        }
      )
      if (saved) shiny::showNotification(paste("Saved", file))
    })

    output$download_ss <- shiny::downloadHandler(
      filename = function() paste0("FishDiveR_sample_size_", ss_type(), "_k=", k(), ".csv"),
      content = function(file) utils::write.csv(if (ss_type() == "tags") needed()$tags else needed()$days, file, row.names = FALSE)
    )

    ## Clusters by moon phase
    moon_plot <- shiny::reactive({
      shiny::req(length(sources()) > 0, isTRUE(input$moon))
      days <- table_data()
      shiny::req("moon_phase_name" %in% names(days), any(!is.na(days$moon_phase_name)))
      plot_cluster_moon(days, palette = if (is.null(state$palette)) "default" else state$palette)
    })

    output$moon_note <- shiny::renderUI({
      if (length(sources()) == 0) {
        shiny::p(class = "text-muted", "Run k-means in step 6 first.")
      } else if (!isTRUE(input$moon)) {
        shiny::p(class = "text-muted", "Tick 'Add the moon' below to plot the clusters by moon phase.")
      }
    })

    output$moon_plot <- shiny::renderPlot(moon_plot(), res = 96)

    shiny::observeEvent(input$save_moon, {
      plot <- tryCatch(moon_plot(), error = function(e) NULL)
      if (is.null(plot)) {
        shiny::showNotification("Run k-means in step 6 and tick 'Add the moon' first.", type = "error")
        return()
      }
      file <- file.path(input$source, "5_k-means", paste0("Clusters_by_moon_phase_k=", k(), ".png"))
      saved <- tryCatch(
        {
          ggplot2::ggsave(file, plot = plot, width = 8, height = 5, dpi = 300)
          TRUE
        },
        error = function(e) {
          shiny::showNotification(conditionMessage(e), type = "error", duration = 10)
          FALSE
        }
      )
      if (saved) shiny::showNotification(paste("Saved", file))
    })

    ## Water column by cluster
    thermal_tags <- shiny::reactive({
      state$refresh
      if (length(sources()) == 0) return(character())
      tags <- unique(table_data()$tag_ID)
      tags[file.exists(file.path(state$project, tags, "3_Stats", "thermal_stats.csv"))]
    })

    shiny::observe({
      choices <- thermal_tags()
      current <- shiny::isolate(input$thermal_tag)
      shiny::updateSelectInput(session, "thermal_tag", choices = choices, selected = if (isTRUE(current %in% choices)) current else choices[1])
    })

    thermal_plot <- shiny::reactive({
      shiny::req(length(sources()) > 0, input$thermal_tag)
      thermal <- read_thermal(state$project, input$thermal_tag)
      shiny::req(thermal, nrow(thermal$profiles) > 0)
      plot_thermal_structure(thermal, results = table_data(), palette = if (is.null(state$palette)) "default" else state$palette)
    })

    output$thermal_note <- shiny::renderUI({
      if (length(sources()) == 0) {
        shiny::p(class = "text-muted", "Run k-means in step 6 first.")
      } else if (length(thermal_tags()) == 0) {
        shiny::p(class = "text-muted", "Tick 'Describe the water column' in step 4 and run the statistics of tags with temperature to see it here.")
      }
    })

    output$thermal_plot <- shiny::renderPlot(thermal_plot(), res = 96)

    shiny::observeEvent(input$save_thermal, {
      plot <- tryCatch(thermal_plot(), error = function(e) NULL)
      if (is.null(plot)) {
        shiny::showNotification("Describe the water column in step 4 first.", type = "error")
        return()
      }
      file <- file.path(input$source, "5_k-means", paste0("Water_column_", input$thermal_tag, "_k=", k(), ".png"))
      saved <- tryCatch(
        {
          ggplot2::ggsave(file, plot = plot, width = 10, height = 5, dpi = 300)
          TRUE
        },
        error = function(e) {
          shiny::showNotification(conditionMessage(e), type = "error", duration = 10)
          FALSE
        }
      )
      if (saved) shiny::showNotification(paste("Saved", file))
    })

    ## Temperature preference
    pref_settings <- shiny::reactive({
      list(class_width = if (is.numeric(input$pref_width) && isTRUE(input$pref_width > 0)) input$pref_width else 1)
    })

    preference <- shiny::reactive({
      tags <- thermal_tags()
      shiny::validate(shiny::need(length(tags) > 0, "Describe the water column in step 4 first."))
      thermal <- lapply(tags, function(tag) read_thermal(state$project, tag))
      by <- if (identical(input$pref_by, "cluster")) "cluster" else "tag"
      temperature_preference(thermal, results = table_data(), by = by, class_width = pref_settings()$class_width, seed = 1)
    })

    pref_plot <- shiny::reactive(plot_temperature_preference(preference()))

    output$pref_note <- shiny::renderUI({
      if (length(sources()) == 0) return(shiny::p(class = "text-muted", "Run k-means in step 6 first."))
      if (length(thermal_tags()) == 0) {
        return(shiny::p(class = "text-muted", "Tick 'Describe the water column' in step 4 and run the statistics of tags with temperature to see it here."))
      }
      pr <- tryCatch(preference(), error = function(e) e)
      if (inherits(pr, "error")) return(shiny::p(class = "text-danger", conditionMessage(pr)))
      s <- pr$selection
      sel <- s[s$preference %in% "selected", ]
      avo <- s[s$preference %in% "avoided", ]
      small <- pr$groups$group[pr$groups$days < pr$settings$min_days]
      describe <- function(x) if (nrow(x) == 0) "none" else paste(unique(x$temperature), collapse = ", ")
      shiny::p(class = "text-muted", paste0(
        "Intervals cover ", round(100 * pr$settings$coverage, 1), "% (", pr$settings$classes, " classes), from resampling days. ",
        if (pr$settings$by == "tag" && length(unique(s$group)) == 1) {
          paste0("Selected: ", describe(sel), " ", intToUtf8(176), "C; avoided: ", describe(avo), ".")
        } else {
          ""
        },
        if (length(small) > 0) paste0(" Too few days for intervals: ", if (pr$settings$by == "cluster") "cluster " else "", and_list(small), ".") else ""
      ))
    })

    output$pref_plot <- shiny::renderPlot(pref_plot(), res = 96)

    output$pref_table <- shiny::renderTable(
      {
        s <- preference()$selection
        data.frame(
          check.names = FALSE,
          stats::setNames(list(s$group), if (preference()$settings$by == "cluster") "Cluster" else "Tag"),
          Temperature = s$temperature,
          `Water available (%)` = s$available, `Time (%)` = s$used, `Selection ratio` = s$ratio,
          Interval = ifelse(is.finite(s$lower), sprintf("%.2f to %.2f", s$lower, s$upper), ""),
          Preference = ifelse(is.na(s$preference), "", ifelse(s$preference == "none", "no preference", s$preference))
        )
      },
      digits = 2, na = ""
    )

    shiny::observeEvent(input$save_pref, {
      plot <- tryCatch(pref_plot(), error = function(e) NULL)
      if (is.null(plot)) {
        shiny::showNotification("Describe the water column in step 4 first.", type = "error")
        return()
      }
      n <- nrow(preference()$groups)
      file <- file.path(input$source, "5_k-means", paste0("Temperature_preference_by_", preference()$settings$by, "_k=", k(), ".png"))
      saved <- tryCatch(
        {
          ggplot2::ggsave(file, plot = plot, width = min(12, 3 + 3.5 * min(n, 3)), height = 3 + 2.6 * ceiling(n / 3), dpi = 300)
          TRUE
        },
        error = function(e) {
          shiny::showNotification(conditionMessage(e), type = "error", duration = 10)
          FALSE
        }
      )
      if (saved) shiny::showNotification(paste("Saved", file))
    })

    output$download_pref <- shiny::downloadHandler(
      filename = function() paste0("FishDiveR_temperature_preference_by_", preference()$settings$by, ".csv"),
      content = function(file) utils::write.csv(preference()$selection, file, row.names = FALSE)
    )

    ## Dive shapes by cluster
    dives_all <- shiny::reactive({
      state$refresh
      if (length(sources()) == 0) return(NULL)
      dives <- read_dives(state$project, unique(table_data()$tag_ID))
      if (is.null(dives) || !"shape" %in% names(dives)) return(NULL)
      dives
    })

    dive_shape_plot <- shiny::reactive({
      shiny::req(length(sources()) > 0, !is.null(dives_all()))
      plot_dive_shapes(dives_all(), results = table_data())
    })

    output$dive_shape_note <- shiny::renderUI({
      if (length(sources()) == 0) {
        shiny::p(class = "text-muted", "Run k-means in step 6 first.")
      } else if (is.null(dives_all())) {
        shiny::p(class = "text-muted", "Tick 'Find dives' in step 4 and run the statistics to see dive shapes here.")
      }
    })

    output$dive_shape_plot <- shiny::renderPlot(dive_shape_plot(), res = 96)

    shiny::observeEvent(input$save_dive_shapes, {
      plot <- tryCatch(dive_shape_plot(), error = function(e) NULL)
      if (is.null(plot)) {
        shiny::showNotification("Find dives with shapes in step 4 first.", type = "error")
        return()
      }
      file <- file.path(input$source, "5_k-means", paste0("Dive_shapes_k=", k(), ".png"))
      saved <- tryCatch(
        {
          ggplot2::ggsave(file, plot = plot, width = 8, height = 4.5, dpi = 300)
          TRUE
        },
        error = function(e) {
          shiny::showNotification(conditionMessage(e), type = "error", duration = 10)
          FALSE
        }
      )
      if (saved) shiny::showNotification(paste("Saved", file))
    })

    ## Dawn and dusk by cluster
    twilight_all <- shiny::reactive({
      state$refresh
      if (length(sources()) == 0) return(list())
      tags <- unique(table_data()$tag_ID)
      out <- lapply(tags, function(tag) read_twilight(state$project, tag))
      out[!vapply(out, is.null, logical(1))]
    })

    twilight_plot <- shiny::reactive({
      shiny::req(length(sources()) > 0, length(twilight_all()) > 0)
      plot_twilight(twilight_all(), results = table_data(), palette = if (is.null(state$palette)) "default" else state$palette)
    })

    output$twilight_note <- shiny::renderUI({
      if (length(sources()) == 0) {
        shiny::p(class = "text-muted", "Run k-means in step 6 first.")
      } else if (length(twilight_all()) == 0) {
        shiny::p(class = "text-muted", "Tick 'Describe dawn, dusk and migration' in step 4 and run the statistics to see it here.")
      }
    })

    output$twilight_plot <- shiny::renderPlot(twilight_plot(), res = 96)

    shiny::observeEvent(input$save_twilight, {
      plot <- tryCatch(twilight_plot(), error = function(e) NULL)
      if (is.null(plot)) {
        shiny::showNotification("Describe dawn, dusk and migration in step 4 first.", type = "error")
        return()
      }
      file <- file.path(input$source, "5_k-means", paste0("Dawn_dusk_k=", k(), ".png"))
      saved <- tryCatch(
        {
          ggplot2::ggsave(file, plot = plot, width = 10, height = 4.5, dpi = 300)
          TRUE
        },
        error = function(e) {
          shiny::showNotification(conditionMessage(e), type = "error", duration = 10)
          FALSE
        }
      )
      if (saved) shiny::showNotification(paste("Saved", file))
    })

    ## Diel vertical migration by cluster
    dvm_twilight <- shiny::reactive({
      Filter(function(x) "dvm_type" %in% names(x$daily) && any(!is.na(x$daily$dvm_type)), twilight_all())
    })

    dvm_plot <- shiny::reactive({
      shiny::req(length(sources()) > 0, length(dvm_twilight()) > 0)
      plot_dvm(dvm_twilight(), results = table_data())
    })

    output$dvm_note <- shiny::renderUI({
      if (length(sources()) == 0) {
        shiny::p(class = "text-muted", "Run k-means in step 6 first.")
      } else if (length(dvm_twilight()) == 0) {
        shiny::p(class = "text-muted", "Tick 'Describe dawn, dusk and migration' in step 4 and run the statistics to see it here.")
      }
    })

    output$dvm_plot <- shiny::renderPlot(dvm_plot(), res = 96)

    shiny::observeEvent(input$save_dvm, {
      plot <- tryCatch(dvm_plot(), error = function(e) NULL)
      if (is.null(plot)) {
        shiny::showNotification("Describe dawn, dusk and migration in step 4 first.", type = "error")
        return()
      }
      file <- file.path(input$source, "5_k-means", paste0("Migration_k=", k(), ".png"))
      saved <- tryCatch(
        {
          ggplot2::ggsave(file, plot = plot, width = max(6, 2 + 1.1 * k()), height = 5, dpi = 300)
          TRUE
        },
        error = function(e) {
          shiny::showNotification(conditionMessage(e), type = "error", duration = 10)
          FALSE
        }
      )
      if (saved) shiny::showNotification(paste("Saved", file))
    })

    output$methods_note <- shiny::renderUI({
      if (length(sources()) == 0) shiny::p(class = "text-muted mt-2", "Run k-means in step 6 first.")
    })

    output$methods <- shiny::renderText({
      shiny::req(length(sources()) > 0)
      methods()
    })

    output$source_note <- shiny::renderUI({
      if (length(sources()) == 0) {
        return(shiny::p(class = "text-muted", "Run k-means in step 6 first."))
      }
      shiny::p(class = "text-muted mt-4", paste0(
        k(), " clusters of ", length(kmeans_result()$cluster), " ", day_word(!is.null(kmeans_result()$window)), " from ", paste(result_tags(), collapse = ", "), "."
      ))
    })

    output$log <- shiny::renderText({
      log <- results_log()
      if (length(log) == 0) "No result plots made yet this session." else paste(log, collapse = "\n")
    })

    ## Depth record by cluster
    shiny::observe({
      tags <- result_tags()
      current <- shiny::isolate(input$tdr_tag)
      shiny::updateSelectInput(session, "tdr_tag", choices = tags, selected = if (isTRUE(current %in% tags)) current else tags[1])
    })

    tag_summary <- function(tag) archive_summary(file.path(state$project, tag, "archive_days.rds"))

    # Reset the plot settings to suit each tag
    shiny::observeEvent(input$tdr_tag, {
      shiny::req(input$tdr_tag %in% result_tags())
      info <- tag_summary(input$tdr_tag)
      axis <- default_depth_axis(info$max_depth)
      shiny::updateNumericInput(session, "y_max", value = axis[["max"]])
      shiny::updateNumericInput(session, "y_step", value = axis[["step"]])
      shiny::updateDateRangeInput(session, "x_lim", start = info$dates[1], end = info$dates[2], min = info$dates[1], max = info$dates[2])
      shiny::updateSelectizeInput(session, "date_breaks", choices = date_break_choices, selected = default_date_breaks(as.numeric(diff(info$dates)) + 1))
    })

    # Example day depth axis to suit the deepest tag
    shiny::observe({
      max_depth <- max(vapply(result_tags(), function(tag) tag_summary(tag)$max_depth, numeric(1)))
      axis <- default_depth_axis(max_depth)
      shiny::updateNumericInput(session, "days_y_max", value = axis[["max"]])
      shiny::updateNumericInput(session, "days_y_step", value = axis[["step"]])
    })

    tdr_settings <- shiny::reactive(list(
      source = input$source,
      tag = input$tdr_tag,
      downsample = input$downsample,
      every = input$every,
      x_lim = input$x_lim,
      y_max = input$y_max,
      y_step = input$y_step,
      date_breaks = input$date_breaks,
      legend = isTRUE(input$legend)
    ))
    plotted_settings <- shiny::reactiveVal(NULL)

    tdr_plot <- shiny::bindEvent(shiny::reactive({
      s <- tdr_settings()
      plotted_settings(s)
      shiny::validate(shiny::need(s$tag, "Run k-means in step 6 first."))
      shiny::validate(shiny::need(
        (s$downsample == "minmax" || isTRUE(s$every > 0)) && isTRUE(s$y_max > 0) && isTRUE(s$y_step > 0) && isTRUE(nzchar(s$date_breaks)),
        "Fill in all the plot settings."
      ))
      dates <- tag_summary(s$tag)$dates
      x_lim <- as.Date(s$x_lim)
      x_lim <- if (length(x_lim) != 2 || anyNA(x_lim) || identical(x_lim, dates)) NULL else as.character(x_lim)

      res <- run_logged(plot_cluster_TDR(
        tag_ID = s$tag,
        data_folder = state$project,
        kmeans_result = kmeans_result(),
        every_nth = if (s$downsample == "n") s$every else 1,
        every_s = if (s$downsample == "s") s$every else 0,
        minmax_bins = if (s$downsample == "minmax") preview_bins else 0,
        X_lim = x_lim,
        Y_lim = c(0, s$y_max, s$y_step),
        date_breaks = s$date_breaks,
        legend = s$legend,
        palette = state$palette
      ))
      shiny::validate(shiny::need(res$ok, paste(res$log, collapse = "\n")))
      res$value
    }), input$create_tdr)

    output$tdr_note <- shiny::renderUI({
      plotted <- plotted_settings()
      if (is.null(plotted)) {
        shiny::p(class = "text-muted", "Choose the plot settings, then click Create plot.")
      } else if (!identical(plotted, tdr_settings())) {
        shiny::p(class = "text-warning", "Settings have changed. Click Create plot to update the plot.")
      }
    })

    output$tdr_plot <- shiny::renderPlot(
      {
        shiny::req(input$create_tdr)
        tdr_plot()
      },
      res = 96
    )

    shiny::observeEvent(input$save_tdr, {
      plotted <- plotted_settings()
      if (is.null(plotted)) {
        shiny::showNotification("Create a plot first.", type = "error")
        return()
      }
      file <- file.path(plotted$source, "5_k-means", paste0(plotted$tag, "_TDR_k=", k(), ".png"))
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

    ## Example days from each cluster
    days_time <- shiny::reactiveVal(NULL)

    days_folder <- shiny::reactive({
      shiny::req(input$source)
      file.path(input$source, paste0("6_Cluster-plots.K=", k(), if (isTRUE(input$diel_shade)) "_shaded" else ""))
    })

    shiny::observeEvent(input$create_days, {
      if (job_running(state)) return()
      if (!isTRUE(input$no_days >= 1) || !isTRUE(input$days_every >= 1) || !isTRUE(input$days_y_max > 0) ||
        !isTRUE(input$days_y_step > 0) || !isTRUE(input$dpi > 0)) {
        shiny::showNotification("Fill in all the plot settings.", type = "error")
        return()
      }
      shaded <- isTRUE(input$diel_shade)
      unit <- job_unit(
        "Example days",
        function(...) {
          plot_clusters(...)
          invisible(NULL)
        },
        args = list(
          tag_vector = result_tags(),
          data_folder = state$project,
          kmeans_result = kmeans_result(),
          No_days = round(input$no_days),
          every_nth = round(input$days_every),
          Y_lim = c(0, input$days_y_max, input$days_y_step),
          diel_shade = shaded,
          dpi = input$dpi,
          output = TRUE,
          output_folder = state$project,
          verbose = TRUE,
          palette = state$palette
        )
      )
      start_job(
        state, "Plotting example days", list(unit),
        on_done = function(results, status, note) {
          if (length(results) == 0) {
            results_log(c("== Example days: stopped", note))
            return()
          }
          res <- results[[1]]
          took <- format_duration(res$seconds)
          days_time(paste0(if (res$ok) "Last plots took " else "Failed after ", took, if (shaded) " (with night shading)." else "."))
          results_log(c(paste0("== Example days: ", if (res$ok) "done" else "FAILED", " (", took, ")"), res$log, note))
          state$refresh <- state$refresh + 1
        }
      )
    })

    output$days_time <- shiny::renderText(days_time())

    days_files <- shiny::reactive({
      state$refresh
      files <- list.files(days_folder(), pattern = "\\.png$")
      first <- intersect(c("Cluster_facet.png", "Cluster_facet_freeY.png"), files)
      c(first, setdiff(sort(files), first))
    })

    shiny::observe({
      files <- days_files()
      names(files) <- gsub("[._]", " ", sub("\\.png$", "", files))
      current <- shiny::isolate(input$days_figure)
      shiny::updateSelectInput(session, "days_figure", choices = files, selected = if (isTRUE(current %in% files)) current else files[1])
    })

    output$days_note <- shiny::renderUI({
      if (length(days_files()) == 0) {
        shiny::p(class = "text-muted", "Click Create plots to plot the most typical days of each cluster.")
      }
    })

    output$days_image <- shiny::renderImage(
      {
        state$refresh
        shiny::req(input$days_figure)
        file <- file.path(days_folder(), input$days_figure)
        shiny::req(file.exists(file))
        list(src = file, contentType = "image/png", style = "max-width: 100%; max-height: 80vh;", alt = input$days_figure)
      },
      deleteFile = FALSE
    )
  })
}
