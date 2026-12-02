#' Datasets offered in the "Download datasets" menu: id -> label
#' @noRd
DOWNLOADS <- c(
  `sleep-binned` = "Sleep (binned, as plotted)",
  `sleep-binned-average` = "Sleep (binned, average of flies)",
  `sleep-scored` = "Sleep (scored, one row per window)",
  `raw-data` = "Raw data (Raw tab)",
  `bouts` = "Sleep bouts (as plotted)",
  `sleep-summary` = "Sleep summary",
  `bouts-summary` = "Sleep bouts summary",
  `sleep-latency` = "Sleep latency",
  `periodogram` = "Periodogram",
  `spectrogram` = "Spectrogram"
)

#' Details of every download, shown in the Download datasets tab
#'
#' title, description, row (what one row is) and the tab the data comes from (see DOWNLOADS)
#' @noRd
DOWNLOAD_DETAILS <- list(
  dbfiles = list(
    title = "Raw data files (.zip)",
    description = paste(
      "The original recordings of the loaded flies, as the machines wrote them: one SQLite database (.db) per ethoscope",
      "recording, or the DAM monitor files (.txt). Use them to analyse the data again outside FSLRetho, e.g. with the",
      "rethomics packages in R."
    ),
    row = "One file per ethoscope recording or DAM monitor",
    from = "Load tab"
  ),
  `sleep-binned` = list(
    title = "Sleep (binned)",
    description = paste(
      "Sleep and activity of every fly in time bins: the data of the first plot of the Sleep analysis tab, with its filters.",
      "The variable on the Y axis comes first, then fraction of time asleep, sleep_min (minutes asleep in the bin),",
      "P(Wake) and P(Doze) with the minutes they are computed on (n_inactive, n_active), interactions, movement,",
      "velocity, the fraction of windows filled in because the fly was not tracked, and sd_on.",
      "interval is sd for the bins of an SD scored with its own parameters."
    ),
    row = "One row per fly and bin (Sleep binning: 30 min by default); t is the start of the bin",
    from = "Sleep analysis tab"
  ),
  `sleep-binned-average` = list(
    title = "Sleep (binned, average of flies)",
    description = paste(
      "The average of all flies in every time bin, for each group of the first plot of the Sleep analysis tab: the variable",
      "on its Y axis in the Sleep (binned) file, averaged over the flies (every fly weighs the same).",
      "The groups are the metadata columns, day or phase used in the plot as color, fill, group, facet...: without any, it is one average of",
      "all flies. n_flies is the number of flies with data in the bin; sd (standard deviation) and sem (standard error) are",
      "those of the flies, empty if there is only one. interval is as in Sleep (binned)."
    ),
    row = "One row per group and bin (Sleep binning: 30 min by default); t is the start of the bin",
    from = "Sleep analysis tab"
  ),
  `sleep-scored` = list(
    title = "Sleep (scored)",
    description = paste(
      "Whether every fly was asleep in every time window, before binning: the scoring itself, with the",
      "Scoring parameters of the top bar. The largest table: use it to bin or score the data your own way."
    ),
    row = "One row per fly and window (Window length: 10 s by default)",
    from = "Load tab"
  ),
  `raw-data` = list(
    title = "Raw data",
    description = paste(
      "The tracking of the fly last plotted in the Raw tab: the position of the fly in its tube in every frame kept,",
      "relative to the size of the tube (x along the tube). The ethoscope frame rate is not constant, so the time",
      "between rows changes."
    ),
    row = "One row per frame kept (Keep 1 point every: 100 by default), in the time range plotted",
    from = "Raw tab"
  ),
  bouts = list(
    title = "Sleep bouts",
    description = paste(
      "The data of the Bout analysis plot, with its filters: the mean duration (in seconds) of the sleep bouts",
      "starting in every bin. Bins in which no bout starts have no row."
    ),
    row = "One row per fly and bin with a bout (Bout binning: 30 min by default)",
    from = "Bout analysis tab"
  ),
  `sleep-summary` = list(
    title = "Sleep summary",
    description = paste(
      "One value per fly, as in the bar plot below the Sleep analysis plot: the variable and the period chosen there",
      "(e.g. minutes of sleep over the whole period shown, per day, or in the light or dark phase).",
      "The column is named after them, e.g. sleep_min or sleep_per_day_min."
    ),
    row = "One row per fly",
    from = "Sleep analysis tab"
  ),
  `bouts-summary` = list(
    title = "Sleep bouts summary",
    description = paste(
      "One value per fly, as in the bar plot below the Bout analysis plot: the mean duration of the sleep bouts,",
      "in minutes, over the period chosen there."
    ),
    row = "One row per fly",
    from = "Bout analysis tab"
  ),
  `sleep-latency` = list(
    title = "Sleep latency",
    description = paste(
      "Minutes from lights off (ZT12) to the first sleep bout (or to the longest one, as chosen in the Sleep latency card),",
      "averaged over the nights shown in the Sleep analysis plot. nights is the number of nights averaged."
    ),
    row = "One row per fly",
    from = "Sleep analysis tab"
  ),
  periodogram = list(
    title = "Periodogram",
    description = paste(
      "The power of the rhythm of every fly at every period tested (period_h, in hours), from the Period analysis tab:",
      "press Run there first. The periods tested and the step between them depend on the algorithm and the period range."
    ),
    row = "One row per fly and period tested",
    from = "Period analysis tab"
  ),
  spectrogram = list(
    title = "Spectrogram",
    description = paste(
      "The power of every period (period_h, in hours) over time, for every fly, from the Period analysis tab:",
      "press Run there first. A large table: one row per fly, time and period."
    ),
    row = "One row per fly, bin of the sleep data and period",
    from = "Period analysis tab"
  )
)

#' Folder with the example tables of the Download datasets tab (made by make_examples.R)
#' @noRd
download_examples_dir <- function() {
  system.file("download_examples", package = "fslretho")
}

#' Example of a download, as written by make_examples.R; NULL if there is none
#' @noRd
read_download_example <- function(name, dir = download_examples_dir()) {
  path <- file.path(dir, paste0(name, ".csv"))
  if (!nzchar(dir) || !file.exists(path)) return(NULL)
  data.table::fread(path, colClasses = "character")
}

#' Format a number of seconds (or hours) for people, e.g. 1800 -> "30 min"
#' @noRd
format_seconds <- function(s) {
  if (s < 1) return(sprintf("%.2g s", s))
  if (s < 60) return(sprintf("%g s", signif(s, 3)))
  if (s < 3600) return(sprintf("%g min", signif(s / 60, 3)))
  sprintf("%g h", signif(s / 3600, 3))
}

#' Time between the rows of an example: t (seconds) or period_h (hours), within the first fly
#' @return a sentence, or NULL for a table with one row per fly
#' @noRd
example_sampling <- function(example) {
  if (is.null(example) || nrow(example) < 2) return(NULL)
  d <- if ("id" %in% names(example)) example[id == id[1]] else example
  step <- function(x) {
    x <- sort(unique(as.numeric(x)))
    if (length(x) < 2) return(NA)
    stats::median(diff(x))
  }
  if ("t" %in% names(d) && is.finite(dt <- step(d$t))) {
    irregular <- length(unique(round(diff(sort(unique(as.numeric(d$t)))), 1))) > 1
    return(sprintf("t every %s%s", if (irregular) "~" else "", format_seconds(dt)))
  }
  if ("period_h" %in% names(d) && is.finite(dp <- step(d$period_h))) {
    return(sprintf("period every %s", format_seconds(dp * 3600)))
  }
  NULL
}

#' Thumbnail of a download: the header and the first rows of its example
#' @noRd
example_thumbnail <- function(example) {
  if (is.null(example)) return(div(class = "fsl-thumb fsl-thumb-empty", "No example available."))
  div(
    class = "fsl-thumb",
    tags$table(
      tags$thead(tags$tr(lapply(names(example), tags$th))),
      tags$tbody(
        lapply(seq_len(nrow(example)), function(i) tags$tr(lapply(example[i], function(v) tags$td(v)))),
        tags$tr(class = "fsl-thumb-more", lapply(names(example), function(x) tags$td("\u22ee")))
      )
    )
  )
}

#' Thumbnail of the raw data files: what the .zip contains
#' @noRd
rawfiles_thumbnail <- function() {
  div(
    class = "fsl-thumb fsl-thumb-files",
    tags$table(
      tags$thead(tags$tr(tags$th("dataset-rawfiles.zip"))),
      tags$tbody(
        tags$tr(tags$td(icon("database"), " 2026-11-19_17-31-39_045aad42625f433eb4bd2b44f811738e.db")),
        tags$tr(class = "fsl-thumb-more", tags$td("\u22ee"))
      )
    )
  )
}

#' The menu of the top bar: one button per download
#' @noRd
downloadsUI <- function(id) {
  ns <- NS(id)
  div(
    class = "fsl-downloads",
    downloadButton(ns("dbfiles"), "Raw data files: ethoscope .db / DAM .txt (.zip)", class = "btn-block"),
    lapply(names(DOWNLOADS), function(name) downloadButton(ns(name), DOWNLOADS[[name]], class = "btn-block")),
    actionLink(ns("go_tab"), "What is in each file?", icon = icon("info-circle"), class = "fsl-downloads-more")
  )
}

#' The Download datasets tab: a card per download, with a description and an example of the table
#' @noRd
downloadCardsUI <- function(id) {
  ns <- NS(id)
  card <- function(name, button_label, thumbnail, sampling = NULL) {
    d <- DOWNLOAD_DETAILS[[name]]
    div(
      class = "fsl-download-card",
      div(
        class = "fsl-download-card-head",
        tags$h4(d$title),
        downloadButton(ns(paste0("card_", name)), button_label, class = "btn-primary btn-sm")
      ),
      tags$p(class = "fsl-download-card-from", icon("map-marker-alt"), d$from),
      tags$p(d$description),
      tags$ul(
        class = "fsl-download-card-facts",
        tags$li(tags$b("Rows: "), d$row),
        if (!is.null(sampling)) tags$li(tags$b("In the example: "), sampling)
      ),
      thumbnail
    )
  }
  tagList(
    tags$p(
      class = "fsl-download-intro",
      "Every table is computed from the data loaded and the settings of the tab it comes from, and downloaded as .csv. ",
      "Load data and open that tab first. Time series have the fly (id), or the groups averaged, and the time (t, in seconds since ZT0); ",
      "the examples below come from an ethoscope experiment, analysed with the default settings. ",
      "The same files are in the Download datasets menu of the top bar."
    ),
    div(
      class = "fsl-download-cards",
      card("dbfiles", "Download .zip", rawfiles_thumbnail()),
      lapply(names(DOWNLOADS), function(name) {
        example <- read_download_example(name)
        card(name, "Download .csv", example_thumbnail(example), example_sampling(example))
      })
    )
  )
}

#' Descriptive column name of a binned variable, e.g. fraction_of_time_asleep
#' @param var variable
#' @param fun summary function used to bin it (mean, median...)
#' @noRd
binned_column_name <- function(var, fun = "mean") {
  if (var %in% UNSUMMARISED_VARS) return(var)
  if (identical(fun, "mean")) {
    nice <- c(asleep = "fraction_of_time_asleep", moving = "fraction_of_time_moving",
              is_interpolated = "fraction_of_windows_interpolated",
              duration = "mean_bout_duration_s", activity = "mean_beam_crosses_per_minute",
              interactions = "mean_sd_interactions_per_window")
    if (var %in% names(nice)) return(nice[[var]])
  }
  paste0(fun, "_", var)
}

#' Variables of the binned sleep download, when present in the data (the plotted one comes first)
#' @noRd
SLEEP_BINNED_VARS <- c(
  "asleep", "sleep_min", "p_wake", "n_inactive", "p_doze", "n_active",
  "interactions", "moving", "activity", "max_velocity", "is_interpolated", "sd_on"
)

#' Binned variables that are not summarised with the summary function: their name does not change
#' @noRd
UNSUMMARISED_VARS <- c("p_wake", "p_doze", "n_inactive", "n_active", "sleep_min", "sd_on", "pareto")

#' Turn a label such as "Sleep per day (min)" into a column name such as sleep_per_day_min
#' @noRd
column_name <- function(label) {
  gsub("^_+|_+$", "", gsub("[^a-z0-9]+", "_", tolower(label)))
}

#' Groups of flies of a plot: the columns used as color, fill, facet... that are not measured
#' @param target variables on each element of the plot, as given by esquisse (dragvars)
#' @param data the data plotted
#' @noRd
plot_groups <- function(target, data) {
  vars <- unlist(target[setdiff(names(target), c("xvar", "yvar"))], use.names = FALSE)
  measured <- c("t", "pareto", Y_VARS, SLEEP_BINNED_VARS)
  setdiff(intersect(unique(as.character(vars)), names(data)), measured)
}

#' Average of the flies in each bin, for each group
#' @param d binned data of each fly
#' @param y variable averaged
#' @param groups columns with the groups
#' @return data.table with the groups, t, interval (if in d), the mean of y with the same name as in the binned
#' download, n_flies (flies with a value in the bin), sd and sem (NA with less than 2 flies)
#' @noRd
average_flies <- function(d, y, groups = character(0), fun = "mean") {
  if (is.null(y) || !y %in% names(d) || !(is.numeric(d[[y]]) || is.logical(d[[y]]))) {
    y <- intersect(SLEEP_BINNED_VARS, names(d))[1]
  }
  by <- unique(c(groups, "t", intersect("interval", names(d))))
  value <- as.numeric(d[[y]])
  out <- d[, {
    v <- value[.I]
    v <- v[!is.na(v)]
    n <- length(v)
    s <- if (n > 1) stats::sd(v) else NA_real_
    list(mean = if (n > 0) mean(v) else NA_real_, n_flies = n, sd = s, sem = s / sqrt(n))
  }, by = by]
  # column numbers and not names: a column of the metadata could have one of these names
  data.table::setorderv(out, names(out)[seq_along(by)])
  data.table::setnames(out, make.unique(c(by, binned_column_name(y, fun), "n_flies", "sd", "sem")))
  out[]
}

#' The columns of each download: id, t for time series, and the value with a descriptive name
#' @param name one of names(DOWNLOADS)
#' @param y variable on the Y axis of the plot the dataset comes from (binned data)
#' @param fun summary function of the binning
#' @param groups groups of flies to average (see plot_groups)
#' @return data.table
#' @noRd
export_table <- function(name, data, y = NULL, fun = "mean", groups = character(0)) {
  # a copy: the dataset is still used by the app
  d <- data.table::copy(data.table::as.data.table(data))
  keep <- function(cols, new_names = cols) {
    names(new_names) <- cols
    present <- intersect(cols, names(d))
    out <- d[, present, with = FALSE]
    data.table::setnames(out, present, unname(new_names[present]))
    out
  }
  switch(
    name,
    `sleep-binned` = {
      vars <- unique(c(if (!is.null(y) && y %in% names(d)) y, intersect(SLEEP_BINNED_VARS, names(d))))
      new_names <- vapply(vars, binned_column_name, character(1), fun = fun)
      # interval (default / sd), after the first variable: a bin across the start or end of the SD has one row per interval
      cols <- c("id", "t", vars[1], "interval", vars[-1])
      keep(cols, c("id", "t", new_names[1], "interval", new_names[-1]))
    },
    `sleep-binned-average` = average_flies(d, y, groups, fun),
    `bouts` = {
      if (is.null(y) || !y %in% names(d)) y <- "duration"
      keep(c("id", "t", y), c("id", "t", binned_column_name(y, fun)))
    },
    `sleep-scored` = keep(c("id", "t", "asleep")),
    `raw-data` = keep(c("id", "t", "x", "y"), c("id", "t", "x_position", "y_position")),
    `sleep-summary` = , `bouts-summary` = keep(c("id", "value"), c("id", column_name(attr(data, "value_label") %||% "value"))),
    `sleep-latency` = keep(c("id", "value", "nights"), c("id", column_name(attr(data, "value_label") %||% "value"), "nights")),
    `periodogram` = {
      d[, period_h := period / 3600]
      keep(c("id", "period_h", "power"))
    },
    `spectrogram` = {
      d[, period_h := period / 3600]
      keep(c("id", "t", "period_h", "power"))
    }
  )
}

#' @param datasets named list of datasets (reactiveValues with data and name),
#' with the names of DOWNLOADS
#' @param loaded the loaded dataset, whose .db files can be downloaded
#' @param plot_y named list of reactives: variable on the Y axis of the plot of a dataset
#' @param summary_fun named list of reactives: summary function used to bin a dataset
#' @param plot_target named list of reactives: variables on the elements of the plot of a dataset (see plot_groups)
#' @param parent_session session of the app, to open the Download datasets tab from the menu
#' @noRd
downloadsServer <- function(id, datasets, loaded, plot_y = list(), summary_fun = list(), plot_target = list(), parent_session = NULL) {
  moduleServer(
    id,
    function(input, output, session) {

      # Read the dataset when the user clicks, not when the app starts
      nothing_to_download <- function(label) {
        showNotification(
          sprintf("'%s' is not available yet. Load data and open the corresponding tab first.", label),
          type = "warning"
        )
        req(FALSE)
      }

      if (!is.null(parent_session)) {
        observeEvent(input$go_tab, shinydashboard::updateTabItems(parent_session, "tabs", "downloads"))
      }

      # every file can be downloaded from the menu (output name) and from its card (card_name)
      csv_handler <- function(name) {
        rv <- datasets[[name]]
        downloadHandler(
          filename = function() paste0(dataset_basename(rv$name), "-", name, ".csv"),
          content = function(file) {
            if (is.null(rv$data) || nrow(rv$data) == 0) nothing_to_download(DOWNLOADS[[name]])
            y <- if (!is.null(plot_y[[name]])) plot_y[[name]]()
            fun <- if (!is.null(summary_fun[[name]])) summary_fun[[name]]() else "mean"
            groups <- if (!is.null(plot_target[[name]])) plot_groups(plot_target[[name]](), rv$data) else character(0)
            data.table::fwrite(export_table(name, rv$data, y, if (is.null(fun)) "mean" else fun, groups), file)
          }
        )
      }
      for (name in names(DOWNLOADS)) {
        output[[name]] <- csv_handler(name)
        output[[paste0("card_", name)]] <- csv_handler(name)
      }

      zip_handler <- function() downloadHandler(
        filename = function() paste0(dataset_basename(loaded$name), "-rawfiles.zip"),
        content = function(file) {
          if (is.null(loaded$data)) nothing_to_download("Raw data files")
          dbfiles <- unique(as.character(unlist(behavr::meta(loaded$data)$file_info)))
          id <- showNotification(sprintf("Compressing %d file(s), please wait...", length(dbfiles)), duration = NULL)
          on.exit(removeNotification(id))
          # -j: store the files without their folders
          utils::zip(file, dbfiles, flags = "-j")
        },
        contentType = "application/zip"
      )
      output$dbfiles <- zip_handler()
      output$card_dbfiles <- zip_handler()
    }
  )
}
