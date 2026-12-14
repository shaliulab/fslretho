#' Right-click a plot to download its data (since 3.16.0)
#'
#' A plot with a download of its data has a hidden link next to it (plot_data_link) whose data-plot attribute is the id of
#' the plot. my_javascript.js opens a small menu "Download data (CSV)" on a right-click of that plot, which clicks the
#' link; shift + right-click (or right-click on the menu itself) gives the menu of the browser. The file has what the
#' plot shows, one row per point or group (see esquisse_shown_data and fly_values_shown). The plots of one value per
#' fly by group (Groups, Sleep latency) have a second link and menu item, "Download group summary (CSV)" (3.17.3, see
#' group_summary_shown): one row per group, kept out of the file of the flies.
#' @name plot_data
#' @noRd
NULL

#' The hidden download link of a plot (see plot_data)
#' @param plot_id full id of the plot output (with its namespace)
#' @param link_id full id of the download output
#' @param label text of its item in the right-click menu (a plot can have several links, one item each)
#' @noRd
plot_data_link <- function(plot_id, link_id, label = "Download data (CSV)") {
  tags$a(id = link_id, class = "shiny-download-link fsl-plot-data-link", href = "", target = "_blank", download = NA,
         `data-plot` = plot_id, `data-label` = label, `aria-hidden` = "true", tabindex = "-1", style = "display: none;")
}

#' File name of the data of a plot: the plot, the variable and the date, e.g. sleep-analysis_asleep_2026-12-11.csv
#' @noRd
plot_data_filename <- function(plot, y = NULL) {
  parts <- c(plot, if (!is.null(y) && length(y) == 1 && nzchar(y)) y, format(Sys.Date(), "%Y-%m-%d"))
  paste0(paste(gsub("[^A-Za-z0-9_.-]+", "-", parts), collapse = "_"), ".csv")
}

#' Columns of the data used by the filters of esquisse (code_filters)
#' @noRd
filter_columns <- function(code, data) {
  if (is.null(code) || !is.language(code)) return(character(0))
  setdiff(intersect(all.vars(code), names(data)), "data")
}

#' Values of a column in a group: the value, or the values kept (sorted, separated by ";") if there are several
#' @noRd
kept_values <- function(x) {
  v <- sort(unique(as.character(x[!is.na(x)])))
  if (length(v) == 0) NA_character_ else paste(v, collapse = ";")
}

#' What an esquisse plot (the first plot of the Sleep or Bout tab) shows, one row per point or group
#'
#' With t on the X axis (pop_etho, line...), the values of the flies are averaged in each bin, as the plot does: one row
#' per group (the metadata columns used as colour, fill, group, facet...) and bin, with t in hours (as plotted) and
#' in seconds, the mean of the Y variable (in the unit plotted, see y_axis), its sd, sem and the number of flies. Otherwise
#' (e.g. a boxplot by genotype) one row per row of the data plotted, with the columns used. The columns of the active
#' filters are added (their values kept, in each group).
#' @param data the data plotted (filtered by esquisse)
#' @param target the variables of the plot (dragvars of esquisse: xvar, yvar, fill...)
#' @param y_axis NULL or the rescaling of Y (list(var, factor, divisor, label), see sleep_y_axis)
#' @param code the filters (code_filters of esquisse)
#' @param z the variable of the colour of the tiles (the Spectrogram: power), or NULL. With t on X, each tile is the mean
#' of z over the flies at its t and Y (period), as the plot colours it: one row per group, t and Y with the mean, sd and sem
#' (sd / sqrt(n_flies)) of z over the flies and their number. The Spectrogram has one row per fly, t and period (3.17.4); a fly
#' with several rows there counts once, with the mean of its rows
#' (3.17.3: the values on Y were no longer averaged; 3.17.4: one value per fly)
#' @return data.table
#' @noRd
esquisse_shown_data <- function(data, target, y_axis = NULL, code = NULL, z = NULL) {
  d <- data.table::as.data.table(data)
  x <- as.character(unlist(target$xvar))[1]
  y <- as.character(unlist(target$yvar))[1]
  groups <- plot_groups(target, d)
  filters <- setdiff(filter_columns(code, d), c(groups, x, y, z))
  if (!is.null(z) && z %in% names(d) && identical(x, "t") && !is.na(y) && y %in% names(d)) {
    d[, fsl_z := as.numeric(get(z))]
    # one value per fly at each t and Y (the mean of its rows, if it has several), then the mean, sd and sem over the flies
    if (!"id" %in% names(d)) d[, id := seq_len(.N)]
    d <- d[, c(list(fsl_z = if (any(!is.na(fsl_z))) mean(fsl_z, na.rm = TRUE) else NA_real_),
               lapply(stats::setNames(filters, filters), function(col) kept_values(get(col)))), by = c(groups, "t", y, "id")]
    out <- d[, c(
      list(n_flies = sum(!is.na(fsl_z)),
           mean = if (any(!is.na(fsl_z))) mean(fsl_z, na.rm = TRUE) else NA_real_,
           sd = if (sum(!is.na(fsl_z)) > 1) stats::sd(fsl_z, na.rm = TRUE) else NA_real_),
      lapply(stats::setNames(filters, filters), function(col) kept_values(unlist(strsplit(get(col), ";", fixed = TRUE))))
    ), by = c(groups, "t", y)]
    out[, sem := sd / sqrt(n_flies)]
    out[, `:=`(t_seconds = t, t = t / 3600, t_unit = "hours")]
    ycols <- y
    if (y == "period") {
      # as plotted: the period in hours
      out[, `:=`(period_seconds = period, period = period / 3600, period_unit = "hours")]
      ycols <- c("period", "period_unit", "period_seconds")
    }
    data.table::setnames(out, c("mean", "sd", "sem"), paste0(z, c("_mean", "_sd", "_sem")))
    first <- c(groups, "t", "t_unit", "t_seconds", ycols, paste0(z, c("_mean", "_sd", "_sem")), "n_flies")
    data.table::setcolorder(out, c(first, setdiff(names(out), first)))
    data.table::setorderv(out, c(groups, "t_seconds", ycols[length(ycols)]))
    return(out[])
  }
  scale <- 1
  unit <- NA_character_
  if (!is.null(y_axis) && identical(y_axis$var, y)) {
    if (is.numeric(y_axis$factor)) scale <- scale * y_axis$factor
    if (is.numeric(y_axis$divisor)) scale <- scale / y_axis$divisor
    unit <- y_axis$label %||% NA_character_
  }
  if (!is.na(x) && x == "t" && !is.na(y) && y %in% names(d) && (is.numeric(d[[y]]) || is.logical(d[[y]]))) {
    d[, fsl_y := as.numeric(get(y)) * scale]
    out <- d[, c(
      list(n_flies = data.table::uniqueN(id[!is.na(fsl_y)]),
           mean = if (any(!is.na(fsl_y))) mean(fsl_y, na.rm = TRUE) else NA_real_,
           sd = if (sum(!is.na(fsl_y)) > 1) stats::sd(fsl_y, na.rm = TRUE) else NA_real_),
      lapply(stats::setNames(filters, filters), function(col) kept_values(get(col)))
    ), by = c(groups, "t")]
    out[, sem := sd / sqrt(n_flies)]
    out[, `:=`(t_seconds = t, t = t / 3600, t_unit = "hours")]
    data.table::setnames(out, c("mean", "sd", "sem"), paste0(y, c("_mean", "_sd", "_sem")))
    out[, y_unit := unit]
    first <- c(groups, "t", "t_unit", "t_seconds", paste0(y, c("_mean", "_sd", "_sem")), "n_flies", "y_unit")
    data.table::setcolorder(out, c(first, setdiff(names(out), first)))
    data.table::setorderv(out, c(groups, "t"))
    if (all(is.na(out$y_unit))) out[, y_unit := NULL]
    return(out[])
  }
  cols <- unique(c("id", groups, stats::na.omit(c(x, y)), filters))
  out <- d[, intersect(cols, names(d)), with = FALSE]
  if ("t" %in% names(out)) out[, `:=`(t_seconds = t, t = t / 3600, t_unit = "hours")]
  if (!is.na(y) && y %in% names(out) && scale != 1 && is.numeric(out[[y]])) data.table::set(out, j = y, value = out[[y]] * scale)
  out[]
}

#' What a plot with one value per fly shows (One value per fly, Groups, Sleep latency): one row per fly, with its id, the
#' metadata columns used (X axis, colours, filters), then its own value (named after the variable), the data behind it (hours,
#' bouts or nights) and the label of the value (with the unit and period). No mean, sd or sem of the groups in it (3.17.3:
#' repeated on every row they were taken for the values of the flies): see group_summary_shown
#' @param s the values (see summarise_flies, summarise_bouts, sleep_latency), one row per fly, column value
#' @param value_name name of the variable, the name of the column of the values
#' @param group column on the X axis, NULL: one group of all flies; NA: no groups (the bar plot). With groups, flies
#' without a value (not plotted) are left out
#' @param fill column of the colours, or NULL
#' @param label label of the value (Y axis)
#' @param code the filters of the plot above (code_filters), for their columns
#' @noRd
fly_values_shown <- function(s, value_name, group = NA, fill = NULL, label = NULL, code = NULL) {
  d <- data.table::as.data.table(s)
  grouped <- is.null(group) || !is.na(group)
  if (!grouped || is.null(group)) group <- NULL
  if (grouped) d <- d[!is.na(value)]
  filters <- filter_columns(code, d)
  meta_cols <- intersect(unique(c(group, fill, filters)), names(d))
  meta_cols <- setdiff(meta_cols, c("id", "value"))
  extra <- intersect(c("hours", "hours_shown", "n_bouts", "nights"), names(d))
  out <- d[, c("id", meta_cols, "value", extra), with = FALSE]
  out[, id := as.character(id)]
  if (!is.null(label)) out[, value_label := label]
  data.table::setnames(out, "value", value_name)
  out[]
}

#' Groups of a plot of one value per fly (Groups, Sleep latency): one row per group (the X axis; all the flies when
#' there is none) with the number of flies, the mean, sd and sem of their values. Right-click "Download group summary (CSV)"
#' @inheritParams fly_values_shown
#' @noRd
group_summary_shown <- function(s, value_name, group = NULL, label = NULL, code = NULL) {
  d <- data.table::as.data.table(s)[!is.na(value)]
  if (is.null(group)) {
    d[, group := "All flies"]
    group <- "group"
  }
  out <- d[, .(n_flies = .N, mean = mean(value), sd = if (.N > 1) stats::sd(value) else NA_real_), by = group]
  out[, sem := sd / sqrt(n_flies)]
  data.table::setorderv(out, group)
  data.table::setnames(out, c("mean", "sd", "sem"), paste0(value_name, c("_mean", "_sd", "_sem")))
  if (!is.null(label)) out[, value_label := label]
  out[]
}
