#' Datasets offered in the "Download datasets" menu: id -> label
#' @noRd
DOWNLOADS <- c(
  `sleep-binned` = "Sleep (binned, as plotted)",
  `sleep-binned-average` = "Sleep (binned, average of flies)",
  `sleep-scored` = "Sleep (scored, one row per window)",
  `raw-data` = "Raw data (Raw tab)",
  `bouts` = "Sleep bouts (binned, as plotted)",
  `bouts-one-per-row` = "Sleep bouts (one row per bout)",
  `sleep-summary` = "Sleep summary (one row per fly and day)",
  `sleep-summary-flies` = "Sleep summary (one row per fly, as plotted)",
  `bouts-summary` = "Sleep bouts summary",
  `sleep-latency` = "Sleep latency",
  `periodogram` = "Periodogram",
  `spectrogram` = "Spectrogram"
)

#' Details of every download, shown in the Download datasets tab
#'
#' title, summary (one line), description, row (what one row is), the tab the data comes from (see DOWNLOADS)
#' and needs (what to do to get it, shown while it is not available)
#' @noRd
DOWNLOAD_DETAILS <- list(
  dbfiles = list(
    title = "Raw data files (.zip)",
    summary = "The original recordings of the loaded flies",
    needs = "Load data first",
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
    summary = "Sleep and activity of every fly in time bins",
    needs = "Open the Sleep analysis tab first",
    description = paste(
      "Sleep and activity of every fly in time bins: the data of the first plot of the Sleep analysis tab, with its filters.",
      "The variable on the Y axis comes first, then fraction of time asleep, sleep_minutes (minutes asleep in the bin),",
      "P(Wake) and P(Doze) with the minutes they are computed on (n_inactive, n_active), interactions, movement,",
      "velocity, the fraction of windows filled in because the fly was not tracked, and sd_on.",
      "interval is sd for the bins of an SD scored with its own parameters (for a bin across its start or end, if the SD",
      "covers at least half of it)."
    ),
    row = "One row per fly and bin (Sleep binning: 30 min by default); t is the start of the bin",
    from = "Sleep analysis tab"
  ),
  `sleep-binned-average` = list(
    title = "Sleep (binned, average of flies)",
    summary = "Mean, SD and SEM of the flies in time bins",
    needs = "Open the Sleep analysis tab first",
    description = paste(
      "The average of all flies in every time bin, for each group of the first plot of the Sleep analysis tab: the values of",
      "the Sleep (binned) file averaged over the flies (every fly weighs the same).",
      "The variable on the Y axis of the plot comes first, with n_flies, sd and sem.",
      "The groups are the metadata columns, day or phase used in the plot as color, fill, group, facet...: without any, it is one average of",
      "all flies. n_flies is the number of flies with data in the bin; sd (standard deviation) and sem (standard error) are",
      "those of the flies, empty if there is only one. interval is as in Sleep (binned): during an SD scored with its own parameters, the flies",
      "scored with them (sd) and the others of the group (default, e.g. controls) are averaged apart, and each fly counts once per bin.",
      "Then, whatever is plotted, the mean of movement (fraction of the windows of the bin in which the fly moved, 0 to 1),",
      "P(Wake) and P(Doze) (probabilities per minute, 0 to 1) and interactions (of the sleep depriver with the fly, mean number per",
      "window, not the total of the bin), those in the data, with the names of the Sleep (binned) file. Each has its own number of",
      "flies (_n), standard deviation (_sd) and standard error (_sem): flies that were never inactive in a bin have no P(Wake), those",
      "never active no P(Doze), and they are left out. The columns _n are the flies left. If one of the four is the variable plotted, its mean",
      "is only in the first columns. Movement and interactions follow the Summary function of Sleep binning",
      "(with the median, median_moving and median_interactions), P(Wake) and P(Doze) do not."
    ),
    row = "One row per group and bin (Sleep binning: 30 min by default); t is the start of the bin",
    from = "Sleep analysis tab"
  ),
  `sleep-scored` = list(
    title = "Sleep (scored)",
    summary = "Asleep, moving, distance, frames, midline crosses per window",
    needs = "Load data first",
    description = paste(
      "Whether every fly was asleep in every time window, before binning: the scoring itself, with the",
      "Scoring parameters of the top bar. The largest table: use it to bin or score the data your own way.",
      "For ethoscope data, also: moving, whether the fly moved in the window (as scored: max_velocity above 1);",
      "max_velocity, the largest distance moved between two consecutive frames of the window, as a fraction of the width of",
      "the region of interest (ROI, about 375 pixels), divided by the Velocity correction coefficient (0.0048 by default),",
      "so without unit: despite its name it is not a velocity (sleepr's velocity: the time between frames cancels out; the",
      "name is kept for the rest of rethomics), the 1 / ROI width stored with every distance is not taken off, and the first",
      "frame of the window is not counted;",
      "sum_distance (sum_velocity in 3.14.0), the distance moved in the window, as a fraction of the ROI width: the sum of the distances",
      "between consecutive frames of all its frames, the first one from the last frame before the window (xy_dist_log10x1000",
      "of the .db, 1000 x log10(1 / ROI width + distance), turned back into the distance; the time between frames is not used).",
      "Frames masked after an interaction of the sleep depriver count as 0 in both.",
      "In a window without frames (the fly was not tracked), moving is FALSE, max_velocity that of the window before",
      "and sum_distance empty. During an SD scored with its own parameters, the window carries the values of that scoring.",
      "max_distance: the largest of the distances that sum_distance adds up (same unit, so never more than sum_distance):",
      "max_velocity times the coefficient, but without the 1 / ROI width offset and with the step into the window.",
      "n_points: the number of frames of the fly in the window (rows of the .db whose time is in the window, frames masked",
      "after an interaction included, inferred frames not), 0 in a window without frames; a window with frames but",
      "removed by curate (20 frames or fewer in its minute) keeps its number.",
      "midline_crosses: the number of times the fly crossed the middle of its tube in the window. Its side is known only",
      "when it is more than the Midline margin (Scoring parameters, 0.02 of the ROI width by default, about 7 pixels) from",
      "the middle; in between, and in frames without a position, it keeps the last side known. A crossing is counted in",
      "the window where the fly reaches the other side of that band, once, also if it started in the window before;",
      "going into the band and back is not a crossing, nor a crossing reached in a frame masked after an interaction.",
      "max_distance, sum_distance and midline_crosses are empty in a window without frames.",
      "max_distance, sum_distance, n_points and midline_crosses are there only when Compute movement columns",
      "(Load tab) is on; moving and max_velocity always are.",
      "DAM data has none of max_velocity, max_distance, sum_distance, n_points and midline_crosses."
    ),
    row = "One row per fly and window (Window length: 10 s by default)",
    from = "Load tab"
  ),
  `raw-data` = list(
    title = "Raw data",
    summary = "Position of one fly in its tube, frame by frame",
    needs = "Plot a fly in the Raw tab first",
    description = paste(
      "The tracking of the fly last plotted in the Raw tab: the position of the fly in its tube in every frame kept,",
      "relative to the size of the tube (x along the tube). The ethoscope frame rate is not constant, so the time",
      "between rows changes."
    ),
    row = "One row per frame kept (Keep 1 point every: 100 by default), in the time range plotted",
    from = "Raw tab"
  ),
  bouts = list(
    title = "Sleep bouts (binned)",
    summary = "Mean duration of the sleep bouts in time bins",
    needs = "Open the Bout analysis tab first",
    description = paste(
      "The data of the Bout analysis plot, with its filters: the mean duration (in seconds) of the sleep bouts",
      "starting in every bin. Bins in which no bout starts have no row. Wake bouts are not counted."
    ),
    row = "One row per fly and bin with a bout (Bout binning: 30 min by default)",
    from = "Bout analysis tab"
  ),
  `bouts-one-per-row` = list(
    title = "Sleep bouts (one row per bout)",
    summary = "Start and duration of every sleep bout, not binned",
    needs = "Open the Bout analysis tab first",
    description = paste(
      "Every sleep bout of every fly: t is when it starts (not rounded to a bin) and bout_duration_s how long it lasts, both in seconds.",
      "They are the bouts in the bins of the Bout analysis plot, with its filters: averaged by the bin in which they start, they give",
      "Sleep bouts (binned). Bouts cut by the start or the end of the data are kept, so their real duration is longer:",
      "one under way when the recording (or the data kept by the alignment on the SD) starts has the first time of the data as t,",
      "and the last bout of a fly ends at the start of its last window."
    ),
    row = "One row per fly and sleep bout",
    from = "Bout analysis tab"
  ),
  `sleep-summary` = list(
    title = "Sleep summary",
    summary = "Minutes asleep per fly, day and phase",
    needs = "Open the Sleep analysis tab first",
    description = paste(
      "Minutes asleep of every fly in each day: sleep_minutes_L in the light phase (ZT 0-12 of that day), sleep_minutes_D in the dark phase",
      "(ZT 12-24) and sleep_minutes, their sum. Day 1 is ZT 0-24, day 2 is ZT 24-48..., as in the day filter of the plots (after the",
      "alignment on the SD, if any). The sum of sleep_minutes over the days of a fly is its total in the plot \"One value per fly\".",
      "It uses the data of the Sleep analysis plot, with its filters, and does not depend on the variable and period chosen below it.",
      "A phase without data is empty, not 0, and sleep_minutes is then that of the other one.",
      "data_minutes_L and data_minutes_D are the minutes of data of each phase: 720 if it is complete, less in the first and last day of",
      "most recordings, 0 without data. They count the windows scored (also those filled in because the fly was not tracked).",
      "As in the plot, a bin with part of its windows missing counts as a whole bin in the minutes asleep, so in a phase with few data they",
      "can be more than its minutes of data. The minutes asleep assume the mean as Summary function of Sleep binning."
    ),
    row = "One row per fly and day with data",
    from = "Sleep analysis tab"
  ),
  `sleep-summary-flies` = list(
    title = "Sleep summary, as plotted",
    summary = "One value per fly: that of the bar plot",
    needs = "Open the Sleep analysis tab first",
    description = paste(
      "One value per fly, as in the bar plot below the Sleep analysis plot: the variable and the period chosen there",
      "(e.g. minutes of sleep over the whole period shown, per day, or in the light or dark phase).",
      "The column is named after them, e.g. sleep_minutes or sleep_per_day_minutes."
    ),
    row = "One row per fly",
    from = "Sleep analysis tab"
  ),
  `bouts-summary` = list(
    title = "Sleep bouts summary",
    summary = "Mean, longest and shortest sleep bout of every fly",
    needs = "Open the Bout analysis tab first",
    description = paste(
      "Duration of the sleep bouts of every fly, in minutes, with the filters of the Bout analysis plot and over the period chosen below it.",
      "mean_bout_duration_minutes is the value of the bar plot: the mean of all the sleep bouts of the fly, those of the Sleep bouts",
      "(one row per bout) file, each weighing the same. max_bout_duration_minutes and min_bout_duration_minutes are the longest and the",
      "shortest of the same bouts. None of them depends on the length of the bins or the Summary function of Bout binning, so the mean is",
      "not the average of the Sleep bouts (binned) file (it was until version 3.6.0). With the light or the dark phase, a bout belongs to",
      "the phase in which it starts, even if it ends in the other one. Bouts cut by the start or the end of the data count with the part recorded.",
      "Flies without sleep bouts have empty values."
    ),
    row = "One row per fly",
    from = "Bout analysis tab"
  ),
  `sleep-latency` = list(
    title = "Sleep latency",
    summary = "Minutes from lights off to sleep",
    needs = "Open the Sleep analysis tab first",
    description = paste(
      "Minutes from lights off (ZT12) to the first sleep bout (or to the longest one, as chosen in the Sleep latency card),",
      "averaged over the nights shown in the Sleep analysis plot. nights is the number of nights averaged."
    ),
    row = "One row per fly",
    from = "Sleep analysis tab"
  ),
  periodogram = list(
    title = "Periodogram",
    summary = "Power of the rhythm at every period",
    needs = "Press Run in the Period analysis tab first",
    description = paste(
      "The power of the rhythm of every fly at every period tested (period_h, in hours), from the Period analysis tab:",
      "press Run there first. The periods tested and the step between them depend on the algorithm and the period range."
    ),
    row = "One row per fly and period tested",
    from = "Period analysis tab"
  ),
  spectrogram = list(
    title = "Spectrogram",
    summary = "Power of every period over time",
    needs = "Press Run in the Period analysis tab first",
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

#' Rows of the example shown in each card: the same in all of them, so that the cards are equally tall
#' @noRd
EXAMPLE_ROWS <- 4

#' Format a column of an example to be shown: numbers with the same decimals in all the rows
#'
#' Only for the preview: the file downloaded is not rounded
#' @param x character, as read by read_download_example
#' @return list with text and numeric (is it a column of numbers?)
#' @noRd
preview_column <- function(x) {
  empty <- is.na(x) | !nzchar(x)
  n <- suppressWarnings(as.numeric(x))
  if (all(empty) || anyNA(n[!empty])) return(list(text = ifelse(empty, "", x), numeric = all(empty)))
  top <- max(abs(n[!empty]))
  digits <- if (all(n[!empty] == round(n[!empty]))) 0 else if (top >= 100) 1 else if (top >= 1) 2 else 3
  list(text = ifelse(empty, "", formatC(n, format = "f", digits = digits)), numeric = TRUE)
}

#' Thumbnail of a download: the header and the first rows of its example
#'
#' Wide tables scroll inside the card. Long names are cut, and shown whole in a tooltip. The last column is empty: it takes
#' the space left, so that the others stay together
#' @noRd
example_thumbnail <- function(example) {
  if (is.null(example)) return(div(class = "fsl-thumb fsl-thumb-empty", "No example available."))
  columns <- lapply(utils::head(example, EXAMPLE_ROWS), preview_column)
  cell <- function(tag, text, numeric) tag(class = if (numeric) "fsl-num", title = if (nzchar(text)) text, text)
  filler <- function(tag) tag(class = "fsl-thumb-filler")
  div(
    class = "fsl-thumb", tabindex = "0",
    tags$table(
      tags$thead(tags$tr(lapply(names(columns), function(x) cell(tags$th, x, columns[[x]]$numeric)), filler(tags$th))),
      tags$tbody(lapply(seq_len(min(nrow(example), EXAMPLE_ROWS)), function(i) {
        tags$tr(lapply(unname(columns), function(x) cell(tags$td, x$text[i], x$numeric)), filler(tags$td))
      }))
    )
  )
}

#' Thumbnail of the raw data files: what the .zip contains
#' @noRd
rawfiles_thumbnail <- function() {
  files <- c("2026-11-19_17-31-39_045aad42625f433eb4bd2b44f811738e.db", "2026-11-19_17-32-10_046aad42625f433eb4bd2b44f811738e.db")
  div(
    class = "fsl-thumb fsl-thumb-files", tabindex = "0",
    tags$table(
      tags$thead(tags$tr(tags$th("dataset-rawfiles.zip"))),
      tags$tbody(lapply(files, function(f) tags$tr(tags$td(title = f, icon("database"), f))))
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
      tags$h4(d$title, title = d$title),
      tags$p(class = "fsl-download-card-summary", title = d$summary, d$summary),
      thumbnail,
      tags$details(
        tags$summary("Details"),
        tags$p(d$description),
        tags$ul(
          tags$li(tags$b("Rows: "), d$row),
          if (!is.null(sampling)) tags$li(tags$b("In the example: "), sampling)
        )
      ),
      div(
        class = "fsl-download-card-foot",
        div(
          class = "fsl-download-card-from",
          tags$span(icon("map-marker-alt"), d$from),
          uiOutput(ns(paste0("state_", name)), inline = TRUE)
        ),
        downloadButton(ns(paste0("card_", name)), button_label, class = "btn-primary btn-sm")
      )
    )
  }
  tagList(
    tags$p(
      class = "fsl-download-intro",
      "Every table is computed from the data loaded and the settings of the tab it comes from, and downloaded as .csv. ",
      "Time is t, in seconds since ZT0. The tables below are examples from another experiment, with rounded numbers: ",
      "the files have all the rows and decimals. The same files are in the Download datasets menu of the top bar."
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

#' Names in the downloads of the columns in minutes: "min" would be read as minimum (until 3.11.0 they were the names
#' used in the app, e.g. sleep_min, which the app still uses inside, as do saved sessions)
#' @noRd
MINUTES_COLUMNS <- c(sleep_min = "sleep_minutes", sleep_min_L = "sleep_minutes_L", sleep_min_D = "sleep_minutes_D",
                     data_min_L = "data_minutes_L", data_min_D = "data_minutes_D")

#' Columns of the downloads renamed in 3.11.0 ("min" was minutes): old name, new name and the files that have it.
#' Shown in the Help tab; the same table is in NEWS.md
#' @noRd
RENAMED_COLUMNS <- data.frame(
  old = c("sleep_min", "sleep_min_L", "sleep_min_D", "data_min_L", "data_min_D", "sleep_per_day_min",
          "sleep_in_the_light_phase_per_day_min", "sleep_in_the_dark_phase_per_day_min", "sleep_latency_min",
          "latency_to_the_longest_sleep_bout_min"),
  new = c("sleep_minutes", "sleep_minutes_L", "sleep_minutes_D", "data_minutes_L", "data_minutes_D", "sleep_per_day_minutes",
          "sleep_in_the_light_phase_per_day_minutes", "sleep_in_the_dark_phase_per_day_minutes", "sleep_latency_minutes",
          "latency_to_the_longest_sleep_bout_minutes"),
  files = c(
    paste("Sleep (binned); Sleep (binned, average of flies) when it is on the Y axis; Sleep summary;",
          "Sleep summary, as plotted (Sleep, whole period shown)"),
    rep("Sleep summary", 4),
    "Sleep summary, as plotted (Sleep, average per day)",
    "Sleep summary, as plotted (Sleep, light phase)",
    "Sleep summary, as plotted (Sleep, dark phase)",
    "Sleep latency (first sleep bout)",
    "Sleep latency (longest sleep bout)"
  ),
  stringsAsFactors = FALSE
)

#' Name of a column in the downloads (see MINUTES_COLUMNS)
#' @noRd
minutes_name <- function(x) ifelse(x %in% names(MINUTES_COLUMNS), MINUTES_COLUMNS[x], x)

#' Descriptive column name of a binned variable, e.g. fraction_of_time_asleep
#' @param var variable
#' @param fun summary function used to bin it (mean, median...)
#' @noRd
binned_column_name <- function(var, fun = "mean") {
  if (var %in% UNSUMMARISED_VARS) return(unname(minutes_name(var)))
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
  "interactions", "moving", "activity", "max_velocity", "is_interpolated", "sd_on",
  # since 3.15.0, with their own summary (see BIN_OWN_SUMMARY): their name does not change
  "max_distance", "sum_distance", "n_points", "midline_crosses"
)

#' Binned variables that are not summarised with the summary function: their name does not change
#' @noRd
UNSUMMARISED_VARS <- c("p_wake", "p_doze", "n_inactive", "n_active", "sleep_min", "sd_on", "pareto",
                       "max_distance", "sum_distance", "n_points", "midline_crosses")

#' Turn a label such as "Sleep per day (min)" into a column name such as sleep_per_day_minutes
#'
#' "(min)" in the labels means minutes: it is written out, so that the name is not read as a minimum
#' @noRd
column_name <- function(label) {
  label <- gsub("(min)", "(minutes)", label, fixed = TRUE)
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

#' Variables always averaged in the download of the average of the flies, whatever is on the Y axis of the plot
#' @noRd
AVERAGED_VARS <- c("moving", "p_wake", "p_doze", "interactions")

#' Average of the flies in each bin, for each group
#'
#' Every fly weighs the same: it has one value per bin. The flies without a value (e.g. P(Wake) of a fly that was never
#' inactive in the bin) are left out of the mean of that variable, and of its n, sd and sem.
#' @param d binned data of each fly
#' @param y variable on the Y axis of the plot
#' @param groups columns with the groups
#' @return data.table with the groups, t, interval (if in d), the mean of y with the same name as in the binned
#' download, n_flies (flies with a value in the bin), sd and sem (NA with less than 2 flies). Then, for each of
#' AVERAGED_VARS in d, its mean with the name of the binned download, and the same name with _n, _sd and _sem.
#' If y is one of them its mean is not repeated (it is before n_flies), but its _n, _sd and _sem are.
#' @noRd
average_flies <- function(d, y, groups = character(0), fun = "mean") {
  if (is.null(y) || !y %in% names(d) || !(is.numeric(d[[y]]) || is.logical(d[[y]]))) {
    y <- intersect(SLEEP_BINNED_VARS, names(d))[1]
  }
  by <- unique(c(groups, "t", intersect("interval", names(d))))
  vars <- unique(c(y, intersect(AVERAGED_VARS, names(d))))
  values <- lapply(d[, vars, with = FALSE], as.numeric)
  out <- d[, unlist(lapply(values, function(value) {
    v <- value[.I]
    v <- v[!is.na(v)]
    n <- length(v)
    s <- if (n > 1) stats::sd(v) else NA_real_
    list(mean = if (n > 0) mean(v) else NA_real_, n = n, sd = s, sem = s / sqrt(n))
  }), recursive = FALSE), by = by]
  # column numbers and not names: a column of the metadata could have one of these names
  data.table::setorderv(out, names(out)[seq_along(by)])

  stats_of <- function(var) paste0(binned_column_name(var, fun), c("", "_n", "_sd", "_sem"))
  columns <- c(by, binned_column_name(y, fun), "n_flies", "sd", "sem", unlist(lapply(vars[-1], stats_of)))
  if (y %in% AVERAGED_VARS) {
    # by its name too, so that the file always has the same columns
    first <- length(by) + 1
    out <- cbind(out, out[, first + 1:3, with = FALSE])
    columns <- c(columns, stats_of(y)[-1])
  }
  data.table::setnames(out, make.unique(columns))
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
      # interval (default / sd), after the first variable
      cols <- c("id", "t", vars[1], "interval", vars[-1])
      keep(cols, c("id", "t", new_names[1], "interval", new_names[-1]))
    },
    `sleep-binned-average` = average_flies(d, y, groups, fun),
    `bouts` = {
      if (is.null(y) || !y %in% names(d)) y <- "duration"
      keep(c("id", "t", y), c("id", "t", binned_column_name(y, fun)))
    },
    `bouts-one-per-row` = keep(c("id", "t", "duration"), c("id", "t", "bout_duration_s")),
    # moving, max_velocity and sum_distance (sum_velocity in 3.14.0): ethoscope data, not in DAM data
    # midline_crosses since 3.15.0
    `sleep-scored` = keep(c("id", "t", "asleep", "moving", "max_velocity", "max_distance", "sum_distance", "n_points",
                            "midline_crosses")),
    `raw-data` = keep(c("id", "t", "x", "y"), c("id", "t", "x_position", "y_position")),
    `sleep-summary` = {
      cols <- c("id", "day", "sleep_min_L", "sleep_min_D", "sleep_min", "data_min_L", "data_min_D")
      keep(cols, unname(minutes_name(cols)))
    },
    `bouts-summary` = keep(c("id", "mean", "max", "min"), c("id", paste0(c("mean", "max", "min"), "_bout_duration_minutes"))),
    `sleep-summary-flies` = keep(c("id", "value"), c("id", column_name(attr(data, "value_label") %||% "value"))),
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
      # shown in the card while there is nothing to download (its button is then disabled by the style sheet)
      card_state <- function(name) {
        rv <- if (name == "dbfiles") loaded else datasets[[name]]
        renderUI({
          if (is.null(loaded$data)) return(tags$span(class = "fsl-unavailable", "Load data first"))
          if (is.null(rv$data) || nrow(rv$data) == 0) tags$span(class = "fsl-unavailable", DOWNLOAD_DETAILS[[name]]$needs)
        })
      }
      for (name in names(DOWNLOADS)) {
        output[[name]] <- csv_handler(name)
        output[[paste0("card_", name)]] <- csv_handler(name)
        output[[paste0("state_", name)]] <- card_state(name)
      }
      output$state_dbfiles <- card_state("dbfiles")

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
