#' Plots with one value per fly: which fly is hovered, and which data gives the values
#'
#' Plots with one bar or point per fly (One value per fly, Groups, Sleep latency) send the browser where each fly is
#' drawn, in the units of the plot, with what to show about it (send_fly_layout). The browser (my_javascript.js) finds
#' the fly under the mouse with the coordinates of the plot that shiny sends with its image: it outlines that fly and dims
#' the others, in that plot and in the other plots of the tab where the fly is, and shows a tooltip. Nothing is drawn
#' again by R when the mouse moves.
#'
#' Below each of these plots, a line says which data the values come from (window_*_text): times, days and phases of
#' the data used, flies, the period chosen in Over, the filters of the plot above and the SD alignment.
#' @noRd
NULL

#' Columns of the metadata shown in the tooltip of a fly, when present, besides the fly, machine, ROI and date
#' @noRd
FLY_GROUP_COLUMNS <- c("genotype", "sex", "condition", "treatment")

#' What the tooltip of each fly shows
#'
#' @param s data.table with one row per fly: id, value and the metadata
#' @param value_label label of the value, with its unit (e.g. "Sleep (min)")
#' @param group_cols columns used to group or colour the flies in the plot, shown too
#' @param extra function of a row giving more rows (label, text) to show, e.g. the hours of data
#' @return named list (by fly id) of lists of c(label, text)
#' @noRd
fly_tips <- function(s, value_label, group_cols = character(0), extra = NULL) {
  s <- data.table::as.data.table(s)
  cols <- unique(c(group_cols[nzchar(group_cols)], FLY_GROUP_COLUMNS))
  cols <- intersect(cols, names(s))
  tips <- lapply(seq_len(nrow(s)), function(i) {
    fly <- s[i]
    text <- function(x) as.character(if (is.factor(x)) as.character(x) else x)
    rows <- list(
      c("Fly", text(fly$id)),
      if ("machine_name" %in% names(fly)) c("Machine", text(fly$machine_name))
      else if ("experiment_id" %in% names(fly)) c("Monitor", sub(".*\\|", "", text(fly$experiment_id))),
      if ("region_id" %in% names(fly)) c("ROI", text(fly$region_id)),
      if ("date" %in% names(fly)) c("Date", text(fly$date))
      else if ("datetime" %in% names(fly)) c("Date", substr(text(fly$datetime), 1, 10))
    )
    rows <- c(rows, lapply(cols, function(col) c(col, text(fly[[col]]))))
    rows <- c(rows, list(c(value_label, if (is.na(fly$value)) "NA" else format(signif(fly$value, 3)))))
    if (is.function(extra)) rows <- c(rows, extra(fly))
    rows[!vapply(rows, is.null, logical(1))]
  })
  stats::setNames(tips, as.character(s$id))
}

#' Where each fly is in a bar plot of one bar per fly (x: the bar, from y0 to y1)
#' @param s data.table with id (factor, in the order of the bars) and value
#' @noRd
fly_bars <- function(s) {
  s <- data.table::as.data.table(s)
  value <- ifelse(is.na(s$value), 0, s$value)
  data.frame(id = as.character(s$id), x = as.integer(s$id), y0 = pmin(0, value), y1 = pmax(0, value),
             stringsAsFactors = FALSE)
}

#' Where each fly is in a plot of group_boxplot (the points drawn by geom_sina, or by geom_point in the groups it cannot
#' spread)
#'
#' Built as when it is drawn (both have a fixed seed): the points of each group are matched with the flies of that
#' group in the order of their values (geom_sina moves the points up or down by less than 0.5 when all the values are
#' whole numbers, which keeps that order). The group of a point is the box it is drawn in (its x, rounded).
#' @param gg plot made by group_boxplot
#' @param s the data given to group_boxplot
#' @param x its column on the X axis (NULL: all flies in one group)
#' @noRd
fly_points <- function(gg, s, x) {
  none <- data.frame(id = character(0), x = numeric(0), y = numeric(0))
  s <- data.table::copy(data.table::as.data.table(s))[!is.na(value)]
  k <- which(vapply(gg$layers, function(l) {
    inherits(l$stat, "StatSina") || (inherits(l$geom, "GeomPoint") && inherits(l$position, "PositionJitter"))
  }, logical(1)))
  if (nrow(s) == 0 || length(k) == 0) return(none)
  s[, group__ := if (is.null(x)) factor("all") else factor(as.character(get(x)))]
  b <- ggplot2::ggplot_build(gg)
  points <- data.table::rbindlist(lapply(k, function(i) {
    p <- data.table::as.data.table(b$data[[i]])
    if (nrow(p) == 0 || !all(c("x", "y") %in% names(p))) return(NULL)
    p[, .(x = as.numeric(x), y = as.numeric(y))]
  }))
  if (nrow(points) == 0) return(none)
  points[, group := as.integer(round(x))]
  s[, group := as.integer(group__)]
  out <- lapply(unique(s$group), function(g) {
    flies <- s[group == g][order(value)]
    drawn <- points[group == g][order(y)]
    n <- min(nrow(flies), nrow(drawn))
    data.frame(id = as.character(flies$id[seq_len(n)]), x = drawn$x[seq_len(n)], y = drawn$y[seq_len(n)],
               stringsAsFactors = FALSE)
  })
  do.call(rbind, out)
}

#' Tell the browser where the flies of a plot are, and what to show about them (see the top of this file)
#' @param session session of the module of the plot
#' @param output_id id of the plot output in the module (e.g. "plot")
#' @param tab flies hovered in a plot are outlined in all the plots of the same tab
#' @param kind "bar" (positions of fly_bars) or "point" (positions of fly_points)
#' @param flies positions; NULL or no rows when there is nothing to hover
#' @param tips see fly_tips
#' @noRd
send_fly_layout <- function(session, output_id, tab, kind, flies, tips) {
  flies <- if (is.null(flies)) data.frame() else flies
  session$sendCustomMessage("fsl-fly-layout", list(
    plot = session$ns(output_id), tab = tab, kind = kind,
    flies = lapply(seq_len(nrow(flies)), function(i) as.list(flies[i, , drop = FALSE])),
    tips = if (length(tips)) lapply(tips, function(rows) lapply(rows, as.list)) else structure(list(), names = character(0))
  ))
}

# Window of the values ----

#' Where the line saying which data the values come from is shown (hidden while empty)
#' @noRd
window_output <- function(id) shiny::tagAppendAttributes(textOutput(id), class = "fsl-window")

#' Days as ranges, e.g. 1-3, 5
#' @noRd
day_ranges <- function(days) {
  days <- sort(unique(as.integer(days)))
  if (length(days) == 0) return("")
  breaks <- c(0, which(diff(days) != 1), length(days))
  parts <- vapply(seq_len(length(breaks) - 1), function(i) {
    a <- days[breaks[i] + 1]
    b <- days[breaks[i + 1]]
    if (a == b) as.character(a) else paste0(a, "-", b)
  }, character(1))
  paste(parts, collapse = ", ")
}

#' A number of hours, without needless decimals
#' @noRd
hours_text <- function(h) {
  h <- round(h, 2)
  format(h, trim = TRUE, drop0trailing = TRUE, scientific = FALSE)
}

#' The filters of a plot made in esquisse, in words, e.g. "day 1-3", "genotype: wt, mutant", "t (hours) 0-30"
#'
#' @param code filters of esquisse (code_filters): data %>% filter(...) %>% filter(...); NULL if none
#' @return character, one element per filter (in the order they were made); empty if none
#' @noRd
describe_filters <- function(code) {
  conditions <- list()
  while (is.call(code) && identical(code[[1]], as.name("%>%"))) {
    step <- code[[3]]
    if (is.call(step) && length(step) >= 2) conditions <- c(list(step[[2]]), conditions)
    code <- code[[2]]
  }
  vapply(conditions, describe_condition, character(1))
}

#' One filter of esquisse in words (see describe_filters)
#' @noRd
describe_condition <- function(cond) {
  name <- function(x) if (is.name(x)) as.character(x) else NULL
  value <- function(x) tryCatch(eval(x, baseenv()), error = function(e) NULL)
  num <- function(x) format(signif(x, 4), trim = TRUE, drop0trailing = TRUE, scientific = FALSE)
  # values listed: whole numbers (day, n_inactive...) as ranges in increasing order, e.g. "day 1-2, 4"
  listed <- function(var, values) {
    if (length(values) && all(grepl("^-?[0-9]+$", values))) return(paste(var, day_ranges(values)))
    paste0(var, ": ", paste(values, collapse = ", "))
  }
  # x %in% c(...): the values kept
  if (is.call(cond) && identical(cond[[1]], as.name("%in%")) && !is.null(name(cond[[2]]))) {
    var <- name(cond[[2]])
    values <- as.character(value(cond[[3]]))
    if (var == "phase") return(paste("phase", paste(sort(values, decreasing = TRUE), collapse = "+")))
    return(listed(var, values))
  }
  # !(x %in% c(...)), as datamods writes it when most values are kept (maybe with & !is.na(x)): the values left out
  if (is.call(cond) && identical(cond[[1]], as.name("&")) && length(cond) == 3 && is.call(cond[[3]]) &&
      identical(cond[[3]][[1]], as.name("!"))) {
    cond <- cond[[2]]
  }
  if (is.call(cond) && identical(cond[[1]], as.name("!")) && length(cond) == 2) {
    inner <- cond[[2]]
    if (is.call(inner) && identical(inner[[1]], as.name("("))) inner <- inner[[2]]
    if (is.call(inner) && identical(inner[[1]], as.name("%in%")) && !is.null(name(inner[[2]]))) {
      var <- name(inner[[2]])
      values <- as.character(value(inner[[3]]))
      if (length(values)) return(paste(listed(var, values), "left out"))
    }
  }
  # x >= a & x <= b: a range
  if (is.call(cond) && identical(cond[[1]], as.name("(")) && length(cond) == 2) cond <- cond[[2]]
  if (is.call(cond) && identical(cond[[1]], as.name("&")) && length(cond) == 3) {
    lo <- cond[[2]]
    hi <- cond[[3]]
    if (is.call(lo) && is.call(hi) && identical(lo[[1]], as.name(">=")) && identical(hi[[1]], as.name("<=")) &&
        !is.null(name(lo[[2]])) && identical(name(lo[[2]]), name(hi[[2]]))) {
      a <- value(lo[[3]])
      b <- value(hi[[3]])
      if (is.numeric(a) && is.numeric(b)) {
        var <- name(lo[[2]])
        if (var == "t (hours)") return(sprintf("ZT %s to ZT %s", num(a), num(b)))
        if (var == "t") return(sprintf("ZT %s to ZT %s", num(a / 3600), num(b / 3600)))
        return(sprintf("%s %s to %s", var, num(a), num(b)))
      }
    }
  }
  paste(deparse(cond, width.cutoff = 500L), collapse = " ")
}

#' The part of the window line on the filters and the SD alignment
#' @noRd
filters_sd_text <- function(code, sd_nights) {
  f <- describe_filters(code)
  out <- paste0("Filters of the plot above: ", if (length(f)) paste(f, collapse = "; ") else "none", ".")
  if (!is_empty_nights(sd_nights)) {
    out <- paste(out, sprintf("Times aligned on the first SD night (%s normal night%s kept before it).",
                              sd_nights, if (identical(as.numeric(sd_nights), 1)) "" else "s"))
  }
  out
}

#' Times, days and phases of data (t in seconds, start of each bin or bout), e.g. "ZT 0 to ZT 72 (days 1-3), light and
#' dark phases"
#' @param bin length of the bins (0 for bouts, whose start is given)
#' @noRd
span_text <- function(t, bin = 0) {
  if (length(t) == 0) return("no data")
  phases <- unique(ifelse((t %% 86400) < 43200, "L", "D"))
  phase <- if (length(phases) == 2) "light and dark phases" else if (phases == "L") "light phases only" else "dark phases only"
  sprintf("ZT %s to ZT %s (day%s %s), %s", hours_text(min(t) / 3600), hours_text((max(t) + bin) / 3600),
          if (length(unique(floor(t / 86400))) > 1) "s" else "", day_ranges(floor(t / 86400) + 1), phase)
}

#' Hours of data of each fly, e.g. "72 h of data per fly" or "48 to 72 h of data per fly"
#' @noRd
per_fly_hours <- function(hours) {
  hours <- hours[!is.na(hours)]
  if (length(hours) == 0) return("")
  r <- range(hours)
  if (r[1] == r[2]) sprintf("%s h of data per fly", hours_text(r[1]))
  else sprintf("%s to %s h of data per fly", hours_text(r[1]), hours_text(r[2]))
}

#' Line under the plots of one value per fly made from the binned data (summarise_flies)
#'
#' @param data binned data shown in the plot above (with its filters)
#' @param var,period as in summarise_flies
#' @param summary its result, for the flies and their hours of data
#' @param code filters of the plot above (code_filters)
#' @param sd_nights normal nights kept before the SD (sd_nights_kept), NULL if not aligned
#' @noRd
window_flies_text <- function(data, var, period, summary, code = NULL, sd_nights = NULL) {
  force(var) # see summarise_flies
  d <- data.table::as.data.table(data)
  if (!var %in% names(d)) return("")
  d <- d[!is.na(get(var))]
  bin <- if (nrow(d)) bin_spacing(d$t) else 0
  if (period %in% c("L", "D")) d <- d[((t %% 86400) < 43200) == (period == "L")]
  name <- summary_label(var, "total")
  name <- sub(" \\(min\\)$", "", name)
  hours <- if (!is.null(summary) && "hours" %in% names(summary)) summary$hours
  shown <- if (!is.null(summary) && "hours_shown" %in% names(summary)) summary$hours_shown
  phase_name <- c(L = "light", D = "dark")[period]
  if (isTRUE(attr(summary, "empty_phase"))) {
    return(paste0(
      name, ": no value. Over is the ", phase_name, " phase, but the phase filter of the plot above keeps no bin of the ",
      phase_name, " phase: the values are empty (not 0). ", filters_sd_text(code, sd_nights)
    ))
  }
  over <- if (var == "asleep") {
    switch(period,
           total = "Over: whole period shown, the total of each fly.",
           per_day = paste0("Over: average per day, the sleep in the bins shown divided by the days of data of each fly ",
                            "within the time and day filters (", per_fly_hours(hours), " in that span, divided by 24); ",
                            "phase and value filters do not change these days."),
           paste0("Over: ", phase_name, " phase, the sleep in the ", phase_name, " phases shown divided by the ", phase_name,
                  " phases of data of each fly within the time and day filters (", sub("of data", paste("of", phase_name, "data"), per_fly_hours(hours)),
                  " in that span, divided by 12); phase and value filters do not change these phases."))
  } else {
    switch(period,
           total = , per_day = "Over: the mean of the bins of each fly (the same for the whole period and per day).",
           L = "Over: light phase, the mean of the bins in the light phases.",
           D = "Over: dark phase, the mean of the bins in the dark phases.")
  }
  n <- if (is.null(summary)) 0 else nrow(summary)
  paste0(
    name, " from ", span_text(d$t, bin), ", ", n, " fl", if (n == 1) "y" else "ies",
    if (length(shown)) paste0(" (", sub("of data", "of data shown", per_fly_hours(shown)), ")"), ". ",
    over, " ", filters_sd_text(code, sd_nights)
  )
}

#' Line under the plots of the duration of the sleep bouts (summarise_bouts)
#' @param bouts the bouts shown (one row per bout: id, t, duration)
#' @noRd
window_bouts_text <- function(bouts, period, summary, code = NULL, sd_nights = NULL) {
  b <- data.table::as.data.table(bouts)
  if (period %in% c("L", "D")) b <- b[((t %% 86400) < 43200) == (period == "L")]
  over <- switch(period,
                 total = , per_day = "Over: all these bouts (the mean duration is the same for the whole period and per day).",
                 L = "Over: light phase, only the bouts that start in a light phase.",
                 D = "Over: dark phase, only the bouts that start in a dark phase.")
  n <- if (is.null(summary)) 0 else nrow(summary)
  paste0(
    "Sleep bouts starting from ", span_text(b$t), ", ", nrow(b), " bout", if (nrow(b) == 1) "" else "s", " of ",
    n, " fl", if (n == 1) "y" else "ies", ". ", over, " ", filters_sd_text(code, sd_nights)
  )
}

#' Line under the sleep latency plot
#' @param nights the nights used (attribute nights_used of sleep_latency): id and zt12 (lights off, in seconds)
#' @noRd
window_latency_text <- function(nights, summary, code = NULL, sd_nights = NULL) {
  n <- if (is.null(summary)) 0 else nrow(summary)
  if (is.null(nights) || nrow(nights) == 0) {
    return(paste("No night used.", filters_sd_text(code, sd_nights)))
  }
  zt12 <- sort(unique(nights$zt12))
  paste0(
    "Nights from lights off at ZT ", paste(hours_text(zt12 / 3600), collapse = ", "),
    " (night", if (length(zt12) > 1) "s" else "", " of day", if (length(zt12) > 1) "s" else "", " ", day_ranges(floor(zt12 / 86400) + 1),
    ", ZT 12 to 24 of each), ", n, " fl", if (n == 1) "y" else "ies", " with a latency. ",
    "A night is used if the plot above shows a bin in it (or the one just before lights off), and the whole night of the ",
    "recording is used, whatever the filters on times, phases or values; Over does not apply. ",
    filters_sd_text(code, sd_nights)
  )
}
