# Time window (3.18.0): only the data from ZT `from` to ZT `to` hours is read from the .db files ----
#
# The window is in hours since ZT0 of each fly (the reference_hour of its metadata), the time of the data in the app. When the
# recordings are aligned on the SD (Normal nights to keep before the first SD night), it is the time after the alignment:
# the shift of each fly (whole days) is worked out from the SD schedule of its .db file before reading, and the window is
# moved by it, so that ZT 0-72 h is the same 3 days around the SD for every fly.
#
# Reading. For each fly the window is turned into seconds since its recording started (scopr's min_time and max_time, given
# fly by fly with map_arg), and scopr puts them in the SQL query: SELECT ... FROM ROI_n WHERE t >= min AND t < max. Rows
# outside are never read into R. The ROI tables have no index on t, so SQLite still goes through the table (the time to
# read the file shrinks less than the memory).
#
# The edges. The window is [from, to): a row at exactly `to` hours is left out, so 0-24 and 24-48 do not share a row.
# A run of windows without movement is sleep if it lasts min_time_immobile (5 min); then all of it is asleep. Reading from
# `from` would cut the runs there: a fly still since before `from` that moves again less than 5 min after it would be
# awake in those minutes (its run, cut, is too short), and the same before `to`. A margin is read on each side (time_window_margin:
# the longest minimum time immobile, plus the longest window, the masking after an interaction and 2 min, rounded up to
# whole minutes; 8 min with the default parameters), scored with the rest and dropped right after the scoring. So the
# windows inside are scored as in the whole recording: the same asleep, moving, max_velocity... The margin is the only data
# read outside the window. What can still differ: midline_crosses of the first minutes, if the fly stayed in the band
# around the midline during the whole margin (the side it comes from is not known).
#
# The distances (sum_distance, max_distance, with the movement columns) are measured from the step of a frame without
# movement, the smallest xy_dist_log10x1000 of the fly (see frame_distances). It is not always reached inside a window (OR88,
# 0-24 h: 3 flies of 61, whose distances were 0.1% shorter), so it is read from the .db file, over all the frames of the
# fly (SELECT MIN(...): one number), and given to the motion detector (distance_zero). During an SD scored with its own
# parameters the SD rows have their own, as in the whole recording (distance_zero_sd = NA: from the rows read); only an SD
# cut by the window can differ there.
#
# Scoring windows, bins and days are counted from ZT0 as before: with a `from` that is not a multiple of their length, the
# first one holds only the part inside the window.
#
# DAM data has one row per minute and damr reads the whole file of the monitor: the window is applied once it is loaded.

#' The map_arg giving scopr the limits of each fly (seconds since its recording started), columns of the metadata
#' @noRd
TIME_WINDOW_MAP_ARG <- list(min_time = "fsl_window_min", max_time = "fsl_window_max")

#' A time window: c(from, to), in hours since ZT0; NA for an open end
#' @noRd
time_window <- function(from = NA, to = NA) {
  num <- function(x) if (is.null(x) || length(x) == 0 || is.na(x[1])) NA_real_ else as.numeric(x[1])
  c(from = num(from), to = num(to))
}

#' Is it the whole recording (no window)?
#' @noRd
is_full_window <- function(window) is.null(window) || all(is.na(window))

#' Why a time window cannot be used ("" if it can)
#' @noRd
time_window_problem <- function(from, to) {
  bad <- function(x) !is.null(x) && length(x) > 0 && !is.na(x[1]) && (!is.numeric(x) || !is.finite(x[1]))
  if (bad(from) || bad(to)) return("The time window must be numbers of hours (e.g. 0 and 72), or empty.")
  w <- time_window(from, to)
  if (!is.na(w[["from"]]) && w[["from"]] < 0) return("The time window cannot start before ZT 0.")
  if (!is.na(w[["to"]]) && w[["to"]] <= 0) return("The end of the time window must be after ZT 0.")
  if (!any(is.na(w)) && w[["to"]] <= w[["from"]]) return("The end of the time window must be after its start.")
  ""
}

#' The time window in words, e.g. "ZT 0-72 h", "from ZT 24 h", "up to ZT 48 h"; NULL for the whole recording
#' @noRd
time_window_label <- function(window) {
  if (is_full_window(window)) return(NULL)
  h <- function(x) format(x, trim = TRUE, drop0trailing = TRUE, scientific = FALSE)
  f <- window[["from"]]
  t <- window[["to"]]
  if (is.na(t)) return(sprintf("from ZT %s h", h(f)))
  if (is.na(f)) return(sprintf("up to ZT %s h", h(t)))
  sprintf("ZT %s-%s h", h(f), h(t))
}

#' The time window a dataset was loaded with (NULL: all the data)
#' @noRd
data_time_window <- function(data) {
  w <- attr(data, "fsl_time_window")
  if (is_full_window(w)) NULL else time_window(w[["from"]], w[["to"]])
}

#' Seconds read before and after the window, so that the windows inside are scored as in the whole recording
#'
#' A run of immobility reaches back at most the minimum time immobile, the motion detector looks back the masking duration
#' (and the frame before the window), and curate counts the frames per minute: the longest of each (default and SD
#' parameters) plus 2 min, rounded up to whole minutes.
#' @param params scoring parameters (see scoringParamsServer)
#' @noRd
time_window_margin <- function(params) {
  pick <- function(names, default) {
    v <- suppressWarnings(as.numeric(unlist(params[intersect(names, names(params))])))
    v <- v[!is.na(v)]
    if (length(v) == 0) default else max(v)
  }
  reach <- pick(c("min_time_immobile", "min_time_immobile_sd"), 300) +
    pick(c("time_window_length", "time_window_length_sd"), 10) +
    pick(c("masking_duration", "masking_duration_sd"), DEFAULT_MASKING_DURATION) + 120
  ceiling(reach / 60) * 60
}

#' Seconds from ZT0 to the start of each recording, as scopr adds them to t (see scopr::get_ms_after_ref)
#' @param dbfile path of the .db file of each fly
#' @param reference_hour reference hour of each fly (NA: t since the recording started)
#' @noRd
recording_zt_offset <- function(dbfile, reference_hour) {
  files <- unique(dbfile)
  start <- vapply(files, function(f) as.numeric(suppressMessages(scopr::get_metadata(f))$date_time), numeric(1))
  start <- start[match(dbfile, files)]
  ref <- as.numeric(reference_hour)
  offset <- scopr::get_ms_after_ref(list(date_time = as.POSIXct(start, origin = "1970-01-01", tz = "GMT")), ref) / 1000
  offset[is.na(ref)] <- 0
  offset
}

#' The linked metadata with the limits of each fly for scopr (columns fsl_window_min and fsl_window_max, in seconds since
#' the recording started; see TIME_WINDOW_MAP_ARG)
#' @param metadata linked metadata (scopr::link_ethoscope_metadata), with reference_hour
#' @param window see time_window (hours since ZT0, after the alignment on the SD if any)
#' @param margin seconds read before and after (see time_window_margin)
#' @param shift_days days subtracted from the times of each fly by the alignment on the SD (see sd_alignment), 0 if none
#' @noRd
add_time_window_limits <- function(metadata, window, margin = 0, shift_days = 0) {
  metadata <- data.table::copy(metadata)
  ref <- if ("reference_hour" %in% names(metadata)) metadata$reference_hour else NA
  offset <- recording_zt_offset(fly_dbfile(metadata), rep_len(ref, nrow(metadata)))
  shift <- rep_len(as.numeric(shift_days), nrow(metadata)) * SECONDS_PER_DAY
  from <- if (is.na(window[["from"]])) -Inf else window[["from"]] * 3600 - margin
  to <- if (is.na(window[["to"]])) Inf else window[["to"]] * 3600 + margin
  # nothing before the start of the recording (t >= 0); an open end stays open
  metadata[, fsl_window_min := pmax(0, from + shift - offset)]
  metadata[, fsl_window_max := to + shift - offset]
  metadata[]
}

#' The linked metadata with the limits of each fly in a time window, for scopr::load_ethoscope (or load_ethoscope_sd)
#'
#' Load with `map_arg = list(min_time = "fsl_window_min", max_time = "fsl_window_max")`: only the rows of each fly from ZT
#' `from` - `margin` to ZT `to` + `margin` are read from its .db file. Then keep the window with crop_time_window (after
#' align_sd_nights, if the flies are aligned).
#' @param metadata linked metadata, with reference_hour
#' @param from,to hours since ZT0 (NA: from the start, to the end), after the alignment on the SD if sd_nights is given
#' @param margin seconds read before and after the window, to score its edges as in the whole recording (in the app: the
#' longest minimum time immobile + window length + masking duration + 120 s, rounded up to whole minutes)
#' @param sd_nights number of normal nights the flies will be aligned with (align_sd_nights); NULL if not aligned
#' @return the metadata with the columns fsl_window_min and fsl_window_max (seconds since the recording started)
#' @export
limit_time_window <- function(metadata, from = NA, to = NA, margin = 0, sd_nights = NULL) {
  shift <- 0
  if (!is_empty_nights(sd_nights)) {
    a <- sd_alignment(metadata, sd_nights)
    shift <- a$shift_days[match(as.character(metadata$id), a$id)]
  }
  add_time_window_limits(metadata, time_window(from, to), margin, shift)
}

#' The smallest xy_dist_log10x1000 of each fly in its .db file (a frame without movement, see frame_distances), over the
#' rows scopr reads (not inferred, unless the fly interacted); NA if the table has no such column
#' @param metadata linked metadata (file_info and region_id)
#' @noRd
recording_distance_zero <- function(metadata) {
  dbfile <- fly_dbfile(metadata)
  out <- rep(NA_real_, nrow(metadata))
  for (f in unique(dbfile)) {
    con <- RSQLite::dbConnect(RSQLite::SQLite(), f, flags = RSQLite::SQLITE_RO)
    tryCatch({
      for (i in which(dbfile == f)) {
        table <- sprintf("ROI_%d", as.integer(metadata$region_id[i]))
        if (!RSQLite::dbExistsTable(con, table)) next
        cols <- RSQLite::dbListFields(con, table)
        if (!"xy_dist_log10x1000" %in% cols) next
        keep <- if (all(c("is_inferred", "has_interacted") %in% cols)) " WHERE is_inferred = 0 OR has_interacted = 1"
                else if ("is_inferred" %in% cols) " WHERE is_inferred = 0" else ""
        out[i] <- as.numeric(RSQLite::dbGetQuery(con, sprintf("SELECT MIN(xy_dist_log10x1000) AS z FROM %s%s", table, keep))$z)
      }
    }, finally = RSQLite::dbDisconnect(con))
  }
  out
}

#' Keep the rows of a behavr table inside the time window, t in [from, to) (hours since ZT0); the flies left without rows
#' are dropped from its metadata
#' @param dt behavr table, with t in seconds since ZT0
#' @param window c(from, to), in hours since ZT0 (see limit_time_window); NA for an open end
#' @export
crop_time_window <- function(dt, window) {
  window <- time_window(window[1], window[2])
  if (is_full_window(window) || is.null(dt)) return(dt)
  from <- if (is.na(window[["from"]])) -Inf else window[["from"]] * 3600
  to <- if (is.na(window[["to"]])) Inf else window[["to"]] * 3600
  meta <- data.table::copy(behavr::meta(dt))
  d <- data.table::as.data.table(dt)[t >= from & t < to]
  meta <- meta[as.character(id) %in% as.character(unique(d$id))]
  data.table::setkeyv(d, "id")
  data.table::setkeyv(meta, "id")
  behavr::setbehavr(d, meta)
  d
}
