#' Functions available to summarise each time bin
#' (P(Wake) and P(Doze) are not summary functions: see transition_probabilities)
#' @noRd
SUMMARY_FUNCTIONS <- list(
  mean = mean,
  # the median of TRUE / FALSE values is logical or a number depending on how many there are, and data.table
  # stops if the type changes between bins
  median = function(x) as.numeric(stats::median(x)),
  max = max, min = min
)

#' Probability of leaving a state, as defined in Wiggin et al. 2020 (PNAS 117:10024)
#'
#' Every minute in state `from` that is followed by the next minute is an opportunity (denominator);
#' the numerator counts those followed by a minute in the other state.
#' A minute whose next minute is missing (the last one, or one before a gap in the data,
#' e.g. minutes removed by curation) is not an opportunity: there is no transition to see.
#' @param active logical, one value per minute: did the fly move in that minute?
#' @param from the state left: FALSE (inactive) for P(Wake), TRUE (active) for P(Doze)
#' @param t start of each minute (seconds), sorted. By default the minutes are consecutive.
#' @return list with p (NA if there are no opportunities) and n, the number of opportunities
#' @noRd
leave_probability <- function(active, from, t = 60 * seq_along(active)) {
  n <- length(active)
  if (n < 2) return(list(p = NA_real_, n = 0L))
  opportunities <- active[-n] == from & diff(t) == 60
  n_opp <- sum(opportunities)
  list(p = if (n_opp == 0) NA_real_ else sum(opportunities & active[-1] != from) / n_opp, n = n_opp)
}

#' P(Wake) and P(Doze) of each fly in each time bin
#'
#' Computed on 1 minute activity bins, as in Wiggin et al. 2020: a minute is active if the fly
#' moved in it (any moving window of an ethoscope; any beam cross of a DAM monitor).
#' * p_wake: probability that an inactive fly becomes active in the next minute
#' * p_doze: probability that an active fly becomes inactive in the next minute
#' @param d data.table with id, interval, t and moving
#' @param bin_length bin length in seconds
#' @param min_minutes bins where the fly spent fewer minutes in the starting state get NA,
#' because one or two transitions give extreme values (e.g. 1 out of 1). 0 keeps every value.
#' @return data.table with id, interval, t, p_wake, p_doze, n_inactive and n_active
#' @noRd
transition_probabilities <- function(d, bin_length, min_minutes = 5) {
  minutes <- d[, .(active = any(moving)), by = .(id, interval, minute = floor(t / 60) * 60)]
  data.table::setorderv(minutes, c("id", "interval", "minute"))
  out <- minutes[, {
    wake <- leave_probability(active, FALSE, minute)
    doze <- leave_probability(active, TRUE, minute)
    list(p_wake = wake$p, p_doze = doze$p, n_inactive = wake$n, n_active = doze$n)
  }, by = .(id, interval, t = floor(minute / bin_length) * bin_length)]
  out[n_inactive < min_minutes, p_wake := NA_real_]
  out[n_active < min_minutes, p_doze := NA_real_]
  out
}

#' Minutes of sleep of each fly in each time bin
#'
#' The sum of the length of the windows asleep (see window_lengths). Unlike the mean of asleep times the bin length,
#' it does not count missing data (e.g. removed by Curate, or the end of the recording) as sleep,
#' and it does not depend on the summary function.
#' @param d data.table with id, interval, t and asleep, one row per window
#' @param bin_length bin length in seconds
#' @param windows length of the window of each row, in seconds
#' @return data.table with id, interval, t and sleep_min
#' @noRd
sleep_minutes <- function(d, bin_length, windows = window_lengths(d)) {
  s <- data.table::data.table(id = d$id, interval = d$interval, t = floor(d$t / bin_length) * bin_length,
                              asleep = as.logical(d$asleep), window = windows)
  # the number of windows is multiplied by their length once per length, so that there are no rounding differences
  s <- s[, .(n = sum(asleep, na.rm = TRUE)), by = .(id, interval, t, window)]
  s[, .(sleep_min = sum(n * window / 60)), by = .(id, interval, t)]
}

#' One interval per fly and bin, for the bins across the start or end of an SD scored with its own parameters
#'
#' The interval of such a bin is the one that covers most of its data (sd if both cover the same).
#' @param d data.table with id, interval and t
#' @param bin_length bin length in seconds
#' @param windows length of the window of each row, in seconds
#' @return list with interval (one value per row) and mixed (is the row in a bin with two intervals?)
#' @noRd
bin_intervals <- function(d, bin_length, windows) {
  b <- data.table::data.table(id = d$id, t = floor(d$t / bin_length) * bin_length, interval = as.character(d$interval),
                              sd = d$interval == "sd", window = windows)
  b[, mixed := any(sd) & !all(sd), by = .(id, t)]
  b[mixed == TRUE, interval := if (sum(window[sd]) >= sum(window[!sd])) "sd" else "default", by = .(id, t)]
  list(interval = b$interval, mixed = b$mixed)
}

#' Repeat the windows in proportion to their length, so that every second of a bin weighs the same in its summary
#' @param rows row numbers
#' @param windows length of the window of those rows, in whole seconds
#' @noRd
weigh_windows <- function(rows, windows) {
  windows <- pmax(1, round(windows))
  lengths <- unique(windows)
  unit <- Find(function(u) all(lengths %% u == 0), seq(min(lengths), 1))
  rep(rows, windows / unit)
}

#' Variables that are summarised in each bin, if present in the data
#' @noRd
Y_VARS <- c(
  "asleep", "moving", "interactions", "is_interpolated",
  "microbehavior", "micromovement", "beam_crosses", "max_velocity",
  "duration", "body_movement", "activity",
  # distance annotation (3.16.1: it could not be loaded with the sleep one before)
  "sum_movement"
)

#' Variables of the scoring (since 3.15.0) binned with their own summary, whatever the summary function chosen: the
#' totals of the bin (sum_distance in ROI widths, n_points in frames, midline_crosses in crossings) and its largest
#' max_distance (ROI widths). They are computed on the windows of the bin, each once (not weighed by its length), and
#' the windows without frames (empty values) are left out; a bin without any value is empty.
#' @noRd
BIN_OWN_SUMMARY <- c(sum_distance = "sum", n_points = "sum", midline_crosses = "sum", max_distance = "max")

#' Y axis of the Sleep analysis plot: asleep in minutes per bin (with the mean), and the units of the variables with their
#' own summary (see BIN_OWN_SUMMARY), whatever the summary function
#' @param y variable on the Y axis
#' @param minutes length of the bins
#' @param fun name of the summary function
#' @return NULL or the list expected by y_rescale of esquisse (var, factor, label)
#' @noRd
sleep_y_axis <- function(y, minutes, fun) {
  if (is.null(y) || is.null(minutes) || length(y) != 1) return(NULL)
  bin <- sprintf("%s min bin", minutes)
  switch(
    y,
    asleep = if (identical(fun, "mean")) list(var = "asleep", factor = minutes, label = sprintf("Time asleep per %s (min)", bin)),
    sum_distance = list(var = y, label = sprintf("Distance moved per %s (ROI widths)", bin)),
    max_distance = list(var = y, label = sprintf("Largest step between frames in a %s (ROI widths)", bin)),
    n_points = list(var = y, label = sprintf("Frames per %s", bin)),
    midline_crosses = list(var = y, label = sprintf("Midline crosses per %s", bin)),
    NULL
  )
}

#' Bin a behavr table in time
#'
#' The binning of the app (Sleep analysis tab).
#'
#' If the SD was scored with its own parameters (see load_ethoscope_sd), a bin across its start or end is one bin, computed
#' on all its windows, each weighing its length. Its interval is the one that covers most of it.
#'
#' Within each fly and time bin:
#' * asleep, moving, interactions, max_velocity... are summarised with FUN (e.g. the fraction of time asleep if FUN = mean)
#' * sum_distance, n_points and midline_crosses are summed and max_distance is the largest (see BIN_OWN_SUMMARY)
#' * sd_on becomes TRUE if the SD was running during the whole bin
#' * x (position in the tube) becomes pareto: did the fly stay in a small part of the tube?
#' * p_wake and p_doze are added, the probabilities of leaving the inactive and the active state
#' * sleep_min is added (if sleep_minutes), the minutes asleep
#' * day (1 for ZT 0-24, 2 for ZT 24-48...) and phase (L for ZT 0-12, 24-36...; D for ZT 12-24, 36-48...)
#'   are added to filter the plots
#' @param data behavr table of scored data, with id, t (seconds since ZT0) and, if there is an SD, interval
#' @param minutes bin length in minutes
#' @param FUN summary function, e.g. mean
#' @param min_transition_minutes bins where the fly spent fewer minutes inactive (active) get no p_wake (p_doze)
#' @param sleep_minutes add sleep_min? Only for scored data (one row per window), not for bouts
#' @return behavr table, one row per fly and bin. t is the start of the bin.
#' @export
bin_dataset <- function(data, minutes, FUN, min_transition_minutes = 5, sleep_minutes = TRUE) {
  bin_length <- behavr::mins(minutes)
  d <- data.table::as.data.table(data)
  if (!"interval" %in% names(d)) d[, interval := "default"]

  # bouts are not weighed: their values are summarised per bout
  windows <- if (sleep_minutes) window_lengths(d) else rep(1, nrow(d))
  rows <- NULL
  if (has_sd_scoring(data) && any(d$interval == "sd")) {
    intervals <- bin_intervals(d, bin_length, windows)
    # a copy: the dataset is still used by the app
    d <- data.table::copy(d)[, interval := intervals$interval]
    if (any(intervals$mixed) && length(unique(windows[intervals$mixed])) > 1) {
      rows <- sort(c(which(!intervals$mixed), weigh_windows(which(intervals$mixed), windows[intervals$mixed])))
    }
  }

  vars <- intersect(Y_VARS, names(d))
  has_sd <- "sd_on" %in% names(d)
  has_x <- "x" %in% names(d)

  out <- (if (is.null(rows)) d else d[rows])[,
    c(
      lapply(.SD, FUN),
      if (has_sd) list(sd_on = all(sd_on)),
      if (has_x) list(pareto = pareto_sd(x))
    ),
    by = .(id, interval, t = floor(t / bin_length) * bin_length),
    .SDcols = vars
  ]
  own <- intersect(names(BIN_OWN_SUMMARY), names(d))
  if (length(own)) {
    summarise_own <- function(x, how) {
      x <- x[!is.na(x)]
      if (length(x) == 0) return(if (is.integer(x)) NA_integer_ else NA_real_)
      if (how == "sum") sum(x) else max(x)
    }
    totals <- d[, lapply(stats::setNames(own, own), function(col) summarise_own(get(col), BIN_OWN_SUMMARY[[col]])),
                by = .(id, interval, t = floor(t / bin_length) * bin_length)]
    out <- totals[out, on = c("id", "interval", "t")]
  }
  if ("moving" %in% names(d)) {
    out <- transition_probabilities(d, bin_length, min_transition_minutes)[out, on = c("id", "interval", "t")]
  }
  if (sleep_minutes && "asleep" %in% names(d)) {
    out <- sleep_minutes(d, bin_length, windows)[out, on = c("id", "interval", "t")]
  }
  add_day_phase(out)
  data.table::setkeyv(out, "id")
  behavr::setmeta(out, behavr::meta(data))
  out
}

#' Add the day (1 for ZT 0-24, 2 for ZT 24-48...) and the phase (L for ZT 0-12, 24-36...;
#' D for ZT 12-24, 36-48...) of each row, from t (seconds since ZT0)
#' @noRd
add_day_phase <- function(d) {
  d[, day := as.integer(floor(t / 86400) + 1)]
  d[, phase := ifelse((t %% 86400) < 43200, "L", "D")]
  d
}

#' Apply a function to each interval (default / SD) of a behavr table separately
#'
#' For data without SD scoring, whose interval is always default, and sessions saved before version 3.5.0.
#' @noRd
apply_by_interval <- function(data, FUN) {
  if (!"interval" %in% names(data)) return(FUN(data))
  parts <- lapply(unique(data$interval), function(interv) {
    d <- FUN(data[interval == interv])
    if (!is.null(d)) d[, interval := interv]
    d
  })
  # the same fly appears in every interval: stack the data and attach the metadata once
  out <- data.table::rbindlist(lapply(parts, data.table::as.data.table), use.names = TRUE, fill = TRUE)
  data.table::setkeyv(out, "id")
  behavr::setmeta(out, behavr::meta(data))
  out
}

binDataUI <- function(id) {
  ns <- NS(id)
  tagList(
    sliderInput(ns("summary_time_window"), label = "Bin length (minutes)", value = 30, min = 5, max = 120, step = 5),
    selectizeInput(ns("summary_FUN"), label = "Summary function", choices = names(SUMMARY_FUNCTIONS), selected = "mean"),
    helpText(paste("Applies to asleep, moving, max_velocity... sum_distance, n_points and midline_crosses are always the",
                   "totals of the bin, and max_distance its largest.")),
    numericInput(ns("min_transition_minutes"), label = "Minimum minutes for P(Wake) / P(Doze)", value = 5, min = 0, max = 60, step = 1),
    helpText("Bins where the fly was inactive (active) for fewer minutes get no P(Wake) (P(Doze)). 0 keeps all values.")
  )
}

#' Bin a dataset in time
#' @param summary_time_window,summary_FUN if given, they override the user inputs
#' @param preproc_FUN function applied to the data before binning, e.g. compute_bouts. Its result is then in the slot
#' unbinned of the dataset returned, and the length of the bins (seconds) in bin_length
#' @noRd
binDataServer <- function(id, input_rv, summary_time_window = NULL, summary_FUN = NULL, preproc_FUN = NULL) {
  moduleServer(
    id,
    function(input, output, session) {

      output_rv <- dataset_rv()

      observeEvent(c(input_rv$time, input$summary_FUN, input$summary_time_window, input$min_transition_minutes), {
        data <- req(input_rv$data)
        minutes <- if (is.null(summary_time_window)) req(input$summary_time_window) else summary_time_window
        fun_name <- if (is.null(summary_FUN)) req(input$summary_FUN) else summary_FUN

        safely(context = "binning the data", {
          if (!is.null(preproc_FUN)) {
            data <- preproc_FUN(data)
            output_rv$unbinned <- data
            output_rv$bin_length <- behavr::mins(minutes)
          }
          min_minutes <- if (is.null(input$min_transition_minutes) || is.na(input$min_transition_minutes)) 5 else input$min_transition_minutes
          binned <- bin_dataset(data, minutes, SUMMARY_FUNCTIONS[[fun_name]], min_minutes, sleep_minutes = is.null(preproc_FUN))
          set_dataset(output_rv, binned, input_rv$name)
        })
      })

      output_rv
    }
  )
}

#' Should the bout durations (in seconds) be plotted in minutes?
#'
#' Yes when the values plotted reach the 1000s: the largest mean over the flies
#' of a time bin (what pop_etho plots), or of all the values if there is no t
#' @param data data plotted, with a duration column
#' @noRd
duration_in_minutes <- function(data) {
  if (is.null(data) || !"duration" %in% names(data)) return(FALSE)
  d <- as.numeric(data$duration)
  if (all(is.na(d))) return(FALSE)
  m <- if ("t" %in% names(data)) max(tapply(d, data$t, mean, na.rm = TRUE), na.rm = TRUE) else max(d, na.rm = TRUE)
  is.finite(m) && m >= 1000
}

#' Sleep and wake bouts of a dataset, whether or not the SD was scored with its own parameters
#' @noRd
all_bouts <- function(data) {
  if (has_sd_scoring(data)) joined_bouts(data) else apply_by_interval(data, bout_analysis)
}

#' Sleep bouts of a dataset: one row per bout, with t (its start), duration (seconds) and interval
#'
#' The wake bouts are left out after finding all of them, as they separate the sleep bouts.
#' @noRd
compute_bouts <- function(data) {
  bouts <- all_bouts(data)
  bouts <- bouts[bouts$asleep %in% TRUE]
  bouts[, asleep := NULL]
  bouts[]
}

#' The sleep bouts in the bins shown in the bout plot, for the download with one row per bout
#' @param bouts see compute_bouts
#' @param shown data of the plot, with its filters: id and t (start of each bin)
#' @param bin_length length of those bins, in seconds
#' @return data.table with id, t (start of the bout) and duration, in seconds
#' @noRd
bouts_shown <- function(bouts, shown, bin_length) {
  b <- data.table::as.data.table(bouts)[, .(id = as.character(id), bin = floor(t / bin_length) * bin_length, t, duration)]
  shown <- unique(data.table::as.data.table(shown)[, .(id = as.character(id), bin = as.numeric(t))])
  b <- b[shown, on = c("id", "bin"), nomatch = NULL]
  data.table::setorderv(b, c("id", "t"))
  b[, bin := NULL]
  b[]
}

#' @param plot_rv dataset shown in the bout plot (filtered binned bouts)
#' @param bouts_rv the binned bouts (binDataServer with preproc_FUN)
#' @return dataset with the bouts shown, one row per bout
#' @noRd
boutsShownServer <- function(id, plot_rv, bouts_rv) {
  moduleServer(
    id,
    function(input, output, session) {
      output_rv <- dataset_rv()
      observeEvent(plot_rv$data, {
        req(bouts_rv$unbinned)
        safely(context = "listing the sleep bouts", {
          set_dataset(output_rv, bouts_shown(bouts_rv$unbinned, plot_rv$data, bouts_rv$bin_length), plot_rv$name)
        })
      }, priority = 1) # before the values per fly, which are computed from these bouts
      output_rv
    }
  )
}

#' Compute sleep bouts
#' @param data behavr table with a column called like `var`
#' @param var name of the binary variable whose bouts are computed
#' @seealso sleepr::bout_analysis
#' @export
bout_analysis <- function(data, var = "asleep") {
  sleepr::bout_analysis_standard(var_name = var, data = data)
}
