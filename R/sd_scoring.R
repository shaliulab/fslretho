# Different scoring parameters during the sleep deprivation (SD): one scoring per window ----
#
# scopr scores the whole recording with the default parameters (interval default) and the SD again with its own
# (interval sd). Only the SD scoring counts during the SD, so every window is kept once:
# * inside the SD, the window scored with the SD parameters. If there is none (too little data, or the fly was not
#   tracked), that part is left empty: the default scoring does not fill it
# * outside the SD, the window scored with the default parameters
#
# The borders. Windows start at multiples of their length, in seconds since ZT0. The scoring changes at times that are a
# multiple of both window lengths, so that there is no gap and no overlap when the lengths differ: the first one at or
# after the SD start, and the last one at or before the SD end. With an SD schedule on whole minutes and window lengths that
# divide 60 s these are the start and end of the SD: the window that starts at the SD start has the SD scoring, and the
# one that starts at the SD end the default scoring. Otherwise, less than one common multiple of the lengths at each edge
# of the SD keeps the default scoring (e.g. 15 and 25 s: less than 75 s). Without such a multiple inside the SD (an SD
# shorter than that), all of it keeps the default scoring.
#
# sleepr drops the first window of the SD scoring if no frame was read before it, which depends on the fraction of a second
# at which the recording started. There would be a gap of one window, so the scoring then changes at the next common
# multiple (with 10 s windows, the first 10 s of the SD have the default scoring).
#
# The rule applies to each date range of the SD schedule. scopr only scores the first one: the others are read apart.

#' Least common multiple of the two window lengths (whole seconds)
#' @noRd
common_multiple <- function(a, b) {
  gcd <- function(x, y) if (y == 0) x else gcd(y, x %% y)
  a * b / gcd(a, b)
}

#' SD ranges of the flies, in the schedule of their recordings
#' @param meta metadata of the flies, with id, file_info and reference_hour
#' @return data.table with id, dbfile, range (position in the schedule), start, end (seconds since ZT0, rounded as in
#' sd_alignment), rec_start and rec_end (seconds since the recording started, as scopr reads them). Flies without SD
#' schedule have no rows.
#' @noRd
sd_ranges <- function(meta) {
  dbfile <- fly_dbfile(meta)
  files <- unique(dbfile)
  ranges <- lapply(files, function(f) {
    s <- tryCatch(suppressMessages(recording_stimulation(f)), error = function(e) NULL)
    r <- s$date_range
    if (length(r) < 2 || anyNA(r)) return(NULL)
    i <- seq(1, length(r), 2)
    out <- data.table::data.table(
      dbfile = f, range = seq_along(i), epoch = floor(s$start), rec_start = r[i] - s$start, rec_end = r[i + 1] - s$start
    )
    out[, `:=`(start = r[i] - epoch, end = r[i + 1] - epoch)]
    out[end > start]
  })
  ranges <- data.table::rbindlist(ranges)
  if (nrow(ranges) == 0) {
    return(data.table::data.table(id = character(0), dbfile = character(0), range = integer(0), start = numeric(0),
                                  end = numeric(0), rec_start = numeric(0), rec_end = numeric(0)))
  }
  flies <- data.table::data.table(id = as.character(meta$id), dbfile = dbfile, reference_hour = as.numeric(meta$reference_hour))
  out <- merge(flies, ranges, by = "dbfile", allow.cartesian = TRUE)
  # seconds from ZT0 to the start of the recording
  zt <- scopr::get_ms_after_ref(
    list(date_time = as.POSIXct(out$epoch, origin = "1970-01-01", tz = "GMT")), out$reference_hour
  ) / 1000
  out[, `:=`(start = round(start + zt), end = round(end + zt))]
  data.table::setorderv(out, c("id", "range"))
  out[, c("id", "dbfile", "range", "start", "end", "rec_start", "rec_end"), with = FALSE]
}

#' Keep every window of a fly once: the SD scoring inside the SD, the default scoring outside
#'
#' See the rules at the top of this file.
#' @param dt behavr table with id, t and interval (default or sd)
#' @param ranges data.table with id, start and end (seconds since ZT0) of each SD range
#' @param windows length of the windows of the default and the SD scoring, in seconds
#' @return the behavr table, sorted by fly and time, and sd_scored in its metadata: does the fly have an SD, scored
#' with its own parameters?
#' @noRd
keep_one_scoring <- function(dt, ranges, windows) {
  meta <- data.table::copy(behavr::meta(dt))
  d <- data.table::as.data.table(dt)
  step <- common_multiple(windows[1], windows[2])
  borders <- data.table::data.table(
    id = as.character(ranges$id), from = ceiling(ranges$start / step) * step, to = floor(ranges$end / step) * step
  )
  borders <- borders[to > from]

  inside <- logical(nrow(d))
  rows <- data.table::data.table(id = as.character(d$id), t = as.numeric(d$t))
  # the first window of the SD scoring may have been dropped
  in_sd <- paste(rows$id, rows$t)[d$interval == "sd"]
  without_first <- !paste(borders$id, borders$from) %in% in_sd & paste(borders$id, borders$from + windows[2]) %in% in_sd
  borders[without_first, from := from + step]
  inside[rows[borders, on = .(id, t >= from, t < to), which = TRUE, nomatch = NULL, allow.cartesian = TRUE]] <- TRUE
  d <- d[inside == (interval == "sd")]
  # SD ranges that overlap: the first one counts
  d <- unique(d, by = c("id", "t"))
  data.table::setorderv(d, c("id", "t"))
  data.table::setkeyv(d, "id")

  meta[, sd_scored := as.character(id) %in% borders$id]
  data.table::setkeyv(meta, "id")
  behavr::setbehavr(d, meta)
  d
}

#' Load ethoscope data scored with other parameters during the sleep deprivation (SD)
#'
#' scopr::load_ethoscope scores the SD twice, with the default and with the SD parameters. Here every window of a fly
#' is in the result once: scored with the SD parameters during the SD, and with the default ones the rest of the time.
#' The SD is read from the schedule of each recording, and may have several date ranges.
#'
#' The window that starts at the SD start has the SD scoring, and the one that starts at the SD end the default
#' scoring. If the SD does not start or end at a multiple of both window lengths (in seconds since ZT0), the scoring
#' changes at the next multiple inside the SD, so that there are no gaps nor repeated windows. The same happens if the
#' first window of the SD scoring is missing (sleepr drops it when no frame was read before it).
#' The parts of the SD without data in the SD scoring are left empty.
#' @param metadata linked metadata, with a reference_hour column
#' @param ... arguments of scopr::load_ethoscope. Those ending in _sd are used during the SD
#' @param FUN annotation function, or list of them
#' @param time_window_length,time_window_length_sd window length (seconds) of the default and the SD scoring
#' @return behavr table. interval tells which parameters were used (default or sd). The metadata has the new column
#' sd_scored: TRUE for the flies with SD, FALSE for those without (controls).
#' @export
load_ethoscope_sd <- function(metadata, ..., FUN = sleepr::sleep_annotation, time_window_length = 10,
                              time_window_length_sd = time_window_length) {
  if (is.function(FUN)) FUN <- list(FUN)
  # The SD in-progress annotation is done here: scopr would merge it by time only, which repeats the windows scored
  # twice, and loses those that do not start at a multiple of 10 s
  after <- uses_meta(FUN)
  load <- function(metadata, interval) {
    args <- utils::modifyList(list(...), list(intervals = NULL))
    do.call(scopr::load_ethoscope, c(
      list(metadata = data.table::copy(metadata)), args,
      list(FUN = if (!all(after)) combine_annotations(FUN[!after]), time_window_length = time_window_length,
           time_window_length_sd = time_window_length_sd, intervals = list(interval_sd = interval))
    ))
  }

  # scopr scores the first range of the schedule of each recording
  dt <- load(metadata, "SD")
  if (is.null(dt) || nrow(dt) == 0) return(dt)
  ranges <- sd_ranges(metadata)

  others <- unique(ranges[range > 1, .(dbfile, range, rec_start, rec_end)])
  more <- lapply(seq_len(nrow(others)), function(i) {
    r <- others[i]
    d <- load(metadata[fly_dbfile(metadata) == r$dbfile], c(r$rec_start, r$rec_end))
    if (!is.null(d) && nrow(d) > 0) data.table::as.data.table(d)[interval == "sd"]
  })
  if (length(more) > 0) {
    meta <- behavr::meta(dt)
    dt <- data.table::rbindlist(c(list(data.table::as.data.table(dt)), more), use.names = TRUE, fill = TRUE)
    data.table::setkeyv(dt, "id")
    behavr::setbehavr(dt, meta)
  }

  dt <- keep_one_scoring(dt, ranges, c(time_window_length, time_window_length_sd))
  if (any(after)) {
    dt <- parse_sd_daterange(dt)
    dt[, sd_on := t > xmv(start_sd) & t < xmv(end_sd)]
  }
  dt
}

#' Which annotations need the metadata (the SD in-progress annotation): they are computed after the scoring
#' @param FUN list of annotation functions
#' @return logical, one per function
#' @noRd
uses_meta <- function(FUN) {
  vapply(FUN, function(f) is.function(attr(f, "use_meta")) && isTRUE(attr(f, "use_meta")()), logical(1))
}

#' Were the flies loaded with the SD scored with its own parameters, with every window once?
#' @noRd
has_sd_scoring <- function(data) behavr::is.behavr(data) && "sd_scored" %in% names(behavr::meta(data))

#' Was the data saved by a version before 3.5.0, with the windows of the SD in two intervals (default and sd)?
#' @noRd
has_double_sd_scoring <- function(data) {
  "interval" %in% names(data) && any(data$interval == "sd") && !has_sd_scoring(data)
}

#' May an ethoscope dataset (a saved session) lack windows, because it was scored with a window length that is not a multiple
#' of 10 s before 3.15.1?
#'
#' Until version 3.4.0 the window length could be 5, 15, 25... s, and the SD in-progress annotation, merged by time and
#' working in steps of 10 s, kept only the windows that start at a multiple of 10 s (repeated, with 5 s): data scored every
#' 15 s looks as if it was every 30 s. Since 3.15.1 sd_on is computed after the scoring and every window is kept, so
#' 5, 15, 25... s are offered again. The length is not in the session, but the windows lost leave a trace: the state
#' (asleep) can only change in a window where the fly moves, or after it, unless that window is missing; the windows
#' repeated have the same t. Complete data scored at any multiple of 5 s up to 60 s gives no warning.
#' @noRd
windows_incomplete <- function(data) {
  if (is.null(data) || !all(c("id", "t") %in% names(data)) || is_dam_dataset(data)) return(FALSE)
  d <- data.table::as.data.table(data)
  d <- d[, .(id = as.character(id), t, interval = if ("interval" %in% names(d)) interval else "default",
             asleep = if ("asleep" %in% names(d)) asleep else NA, moving = if ("moving" %in% names(d)) moving else NA)]
  d[, window := window_lengths(d)]
  # repeated windows (5 s before 3.15.1); 35, 45 and 55 s look like 70, 90 and 110 s, and the longest window is 60 s
  if (anyDuplicated(d, by = c("id", "interval", "t")) > 0) return(TRUE)
  if (any(d$window %% 5 != 0 | d$window > 60, na.rm = TRUE)) return(TRUE)
  changes <- d[, .(changed = asleep[-1] != asleep[-.N] & diff(t) <= 1.5 * window[-.N], still = !moving[-1] & !moving[-.N]),
               by = .(id, interval)][changed == TRUE]
  # none in complete data, 10-20% of the changes in data without half of the windows
  nrow(changes) > 0 && mean(changes$still, na.rm = TRUE) > 0.02
}

#' Length of the window of each row, in seconds
#'
#' It is the usual spacing of t of each fly and interval, as the SD can be scored with its own window length.
#' @param d data.table with id, interval and t
#' @return numeric, one value per row (NA if a fly has only one window)
#' @noRd
window_lengths <- function(d) {
  spacing <- function(t) {
    s <- sort(unique(t))
    if (length(s) > 1) stats::median(diff(s)) else NA_real_
  }
  windows <- d[, .(window = spacing(t)), by = .(id, interval)]
  if (anyNA(windows$window)) {
    # an interval with only one window
    windows[d[, .(all = spacing(t)), by = id], on = "id", window := ifelse(is.na(window), i.all, window)]
  }
  windows[d[, c("id", "interval"), with = FALSE], on = c("id", "interval"), window]
}

#' Seconds without data in the default scoring of a fly with SD that are taken as an SD left empty (see joined_bouts)
#' @noRd
EMPTY_SD_GAP <- 1800

#' Bouts of data whose SD was scored with its own parameters
#'
#' The default and SD scoring are joined in one timeline: a bout across the start or end of the SD is one bout, in the
#' interval where it starts.
#'
#' As in sleepr::bout_analysis, the last bout of a fly ends at the start of its last window, and windows missing within a
#' scoring (usually one or two, without enough frames) do not end a bout. The part of an SD left empty does: a gap
#' where the scoring changes or, as an SD without any SD scoring has the default one on both sides, a gap of
#' EMPTY_SD_GAP or longer in a fly with SD.
#' @param data behavr table, see load_ethoscope_sd
#' @param var name of the binary variable whose bouts are computed
#' @return behavr table with id, var, duration, t (start of the bout) and interval
#' @noRd
joined_bouts <- function(data, var = "asleep") {
  d <- data.table::as.data.table(data)[, c("id", "t", "interval", var), with = FALSE]
  data.table::setnames(d, var, "state__")
  data.table::setorderv(d, c("id", "t"))
  d[, window := window_lengths(d)]
  with_sd <- as.character(d$id) %in% as.character(behavr::meta(data)[sd_scored == TRUE, id])
  d[, `:=`(to_next = c(diff(t), 0), changes = c(interval[-1] != interval[-.N], FALSE)), by = id]
  d[, empty := with_sd & ((changes & to_next > 1.5 * window) | (interval == "default" & to_next - window >= EMPTY_SD_GAP))]
  d[, duration := ifelse(empty, window, to_next)]
  d[, bout := cumsum(c(TRUE, state__[-1] != state__[-.N] | empty[-.N])), by = id]
  out <- d[, .(state__ = state__[1], duration = sum(duration), t = t[1], interval = interval[1]), by = .(id, bout)]
  out[, bout := NULL]
  data.table::setnames(out, "state__", var)
  data.table::setkeyv(out, "id")
  behavr::setmeta(out, behavr::meta(data))
  out
}
