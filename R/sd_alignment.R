# Alignment of the recordings on the night of the first sleep deprivation (SD) ----
#
# Recordings with a different number of normal nights before the SD have their SD night on different days, so it is
# spread over several nights in the mean of the flies. Given the number of normal nights to keep (N), every recording
# with an SD schedule is shifted by whole days, so that its SD starts in the day after N nights, and what falls before
# the new ZT0 is dropped. Whole days keep the light and dark phases right. Recordings without SD schedule (controls)
# follow the SD recordings of the same date, if any was loaded with them.
#
# It is done after scoring (and after the cache of scopr): sleep is scored on all the data. The metadata of the flies
# keeps sd_nights_kept (N) and sd_shift_days (how many days earlier the times of the fly are; 0 if it was not shifted),
# so that the original times can be computed (see sd_shift_seconds).

SECONDS_PER_DAY <- 86400

#' SD schedule of a recording
#' @return list with problem ("" if none), sd_start (first SD start, seconds since the recording started; NA if
#' there is no SD schedule, or it cannot be used) and start (seconds since epoch, GMT, rounded down as scopr does)
#' @noRd
sd_schedule <- function(dbfile) {
  out <- list(problem = "", sd_start = NA_real_, start = NA_real_)
  s <- tryCatch(suppressMessages(recording_stimulation(dbfile)), error = conditionMessage)
  if (is.character(s)) {
    out$problem <- paste0("its SD schedule cannot be read (", s, ")")
    return(out)
  }
  out$start <- floor(s$start)
  r <- s$date_range
  if (length(r) == 0 || s$class %in% NO_STIMULATION) return(out)
  starts <- r[seq(1, length(r), 2)]
  ends <- r[seq(2, length(r), 2)]
  if (anyNA(r) || any(ends <= starts)) {
    out$problem <- "its SD schedule cannot be read (a date is not valid, or the SD ends before it starts)"
    return(out)
  }
  sd_start <- min(starts) - out$start
  length <- tryCatch(recording_length(dbfile), error = conditionMessage)
  if (is.character(length)) {
    out$problem <- paste0("its length cannot be read (", length, ")")
    return(out)
  }
  if (sd_start < 0 || sd_start > length) {
    out$problem <- sprintf("its SD starts outside the recording (%s GMT)",
                           format(as.POSIXct(min(starts), origin = "1970-01-01", tz = "GMT"), "%Y-%m-%d %H:%M"))
    return(out)
  }
  out$sd_start <- sd_start
  out
}

#' Time of the last frame of a recording in any ROI, in seconds since it started
#' @noRd
recording_length <- function(dbfile) {
  con <- RSQLite::dbConnect(RSQLite::SQLite(), dbfile, flags = RSQLite::SQLITE_RO)
  on.exit(RSQLite::dbDisconnect(con))
  tables <- grep("^ROI_[0-9]+$", RSQLite::dbListTables(con), value = TRUE)
  last <- unlist(lapply(tables, function(x) RSQLite::dbGetQuery(con, sprintf("SELECT t FROM %s ORDER BY rowid DESC LIMIT 1", x))$t))
  if (length(last) == 0) 0 else max(last) / 1000
}

#' Path of the .db file of each fly, whether or not file_info was simplified
#' @noRd
fly_dbfile <- function(meta) vapply(meta$file_info, function(x) as.character(if (is.list(x)) x$path else x)[1], character(1))

#' Name of the recording of each fly, e.g. ETHOSCOPE_044 2023-04-14
#' @noRd
recording_name <- function(meta, dbfile) {
  machine <- if ("machine_name" %in% names(meta)) as.character(meta$machine_name) else ""
  trimws(paste(machine, substr(basename(dbfile), 1, 10)))
}

#' Date of each fly, as in the metadata of the user (or that of the .db file, if there is none)
#' @noRd
recording_date <- function(meta, dbfile) {
  date <- if ("date" %in% names(meta)) as.character(meta$date) else rep(NA_character_, nrow(meta))
  substr(ifelse(is.na(date), basename(dbfile), date), 1, 10)
}

#' How each fly has to be shifted to keep a number of normal nights before its SD
#'
#' The flies of recordings without SD schedule (controls) follow the SD recordings of the same date in meta: the
#' nights before the SD are counted from their own ZT0 to the clock time when the SD of those recordings starts.
#' @param meta metadata of the flies, with id, file_info and reference_hour
#' @param nights number of nights to keep; NA only checks the SD schedules
#' @return data.table with id, dbfile, recording, problem (why the fly cannot be aligned, "" if it can), follows (the SD
#' recordings a control follows, "" if none), no_sd (control without SD recordings of its date to follow), t_sd (SD start,
#' in seconds since ZT0; NA if the fly is not aligned), nights_before and shift_days
#' @noRd
sd_alignment <- function(meta, nights) {
  dbfile <- fly_dbfile(meta)
  out <- data.table::data.table(id = as.character(meta$id), dbfile = dbfile, recording = recording_name(meta, dbfile))
  files <- unique(dbfile)
  schedules <- lapply(files, sd_schedule)
  get <- function(field) vapply(schedules, function(s) s[[field]], schedules[[1]][[field]])[match(dbfile, files)]
  start <- get("start")
  # seconds since epoch of ZT0. Rounded: it is computed from decimal hours, and an SD starting exactly at lights on
  # is after that night
  zt0 <- round(start - scopr::get_ms_after_ref(
    list(date_time = as.POSIXct(start, origin = "1970-01-01", tz = "GMT")), as.numeric(meta$reference_hour)
  ) / 1000)
  sd_clock <- start + get("sd_start")
  problem <- get("problem")
  out[, `:=`(problem = problem, follows = "", no_sd = FALSE, t_sd = round(sd_clock - zt0))]

  date <- recording_date(meta, dbfile)
  for (i in which(!nzchar(problem) & is.na(sd_clock))) {
    same_date <- which(date == date[i] & !is.na(sd_clock))
    sd <- unique(data.table::data.table(recording = out$recording[same_date], t_sd = round(sd_clock[same_date] - zt0[i])))
    if (nrow(sd) == 0) {
      data.table::set(out, i, "no_sd", TRUE)
      next
    }
    sd[, n := floor(t_sd / SECONDS_PER_DAY)]
    if (length(unique(sd$n)) > 1) {
      data.table::set(out, i, "problem", sprintf(
        "it has no SD, and the SD recordings of its date give different numbers of nights before the SD (%s)",
        paste(sprintf("%s: %d", sd$recording, as.integer(sd$n)), collapse = ", ")
      ))
    } else {
      data.table::set(out, i, c("follows", "t_sd"), list(paste(sd$recording, collapse = ", "), min(sd$t_sd)))
    }
  }
  out[, nights_before := floor(t_sd / SECONDS_PER_DAY)]
  out[, shift_days := ifelse(is.na(nights_before), 0, nights_before - nights)]
  out[]
}

#' Seconds subtracted from the times of each fly by align_sd_nights (0 if the flies were not aligned)
#' @noRd
sd_shift_seconds <- function(meta) {
  if ("sd_shift_days" %in% names(meta)) as.numeric(meta$sd_shift_days) * SECONDS_PER_DAY else rep(0, nrow(meta))
}

#' Number of nights kept before the SD in a dataset, NULL if it was not aligned
#' @noRd
sd_nights_kept <- function(data) {
  meta <- if (behavr::is.behavr(data)) behavr::meta(data) else data
  if ("sd_nights_kept" %in% names(meta) && nrow(meta) > 0) meta$sd_nights_kept[1]
}

#' Is it a valid number of nights to keep before the SD? (an empty input is NULL or NA: no alignment)
#' @noRd
is_empty_nights <- function(nights) is.null(nights) || length(nights) == 0 || is.na(nights)
valid_nights <- function(nights) is_empty_nights(nights) || (is.numeric(nights) && nights >= 0 && nights == round(nights))

#' Align the recordings on the night of their first sleep deprivation (SD)
#'
#' Every recording with an SD schedule (read from its .db file) is shifted by whole days, so that the first SD starts
#' after the same number of normal nights in all of them. The data before the new ZT0 is dropped. Recordings
#' with fewer nights are shifted to later days, and lose no data. Recordings without SD schedule (controls) follow
#' the SD recordings with the same date in the metadata: their nights are counted up to the SD of those recordings.
#' Recordings are not changed if there is no SD recording of the same date, if the SD recordings of the date give different
#' numbers of nights, or if their own schedule cannot be used.
#' @param data behavr table of ethoscope data, already scored, with the time since ZT0 (t, in seconds)
#' @param nights number of normal nights to keep before the first SD night
#' @param alignment the shifts worked out before loading (sd_alignment of the linked metadata), used instead of working
#' them out again from the flies loaded: with a time window they were used to read the data (see load_linked)
#' @return the aligned behavr table. Its metadata has the new columns sd_nights_kept and sd_shift_days (number of days
#' subtracted from the times of the fly). The attribute sd_alignment has one row per recording with what was done.
#' @export
align_sd_nights <- function(data, nights, alignment = NULL) {
  if (is_empty_nights(nights) || !valid_nights(nights)) stop("the number of nights to keep before the SD must be 0, 1, 2...")
  meta <- data.table::copy(behavr::meta(data))
  if ("sd_shift_days" %in% names(meta)) stop("these recordings are already aligned on the SD: load them again")
  a <- if (is.null(alignment)) sd_alignment(meta, nights) else alignment[match(as.character(meta$id), id)]
  d <- data.table::copy(data.table::as.data.table(data))
  shift <- a$shift_days[match(as.character(d$id), a$id)] * SECONDS_PER_DAY

  first <- d[, .(first = min(t), last = max(t)), by = .(id = as.character(id))]
  a <- first[a, on = "id"]
  d[, t := t - shift]
  # only what the shift moves before ZT0
  d <- d[!(shift > 0 & t < 0)]

  meta[, `:=`(sd_nights_kept = nights, sd_shift_days = a$shift_days)]
  for (col in intersect(c("start_sd", "end_sd"), names(meta))) {
    data.table::set(meta, j = col, value = meta[[col]] - sd_shift_seconds(meta))
  }
  # flies whose data is all before the new ZT0
  left <- as.character(meta$id) %in% as.character(unique(d$id))
  a[, lost := !left]
  meta <- meta[left]
  data.table::setkeyv(d, "id")
  data.table::setkeyv(meta, "id")
  behavr::setbehavr(d, meta)

  a[, nights_kept := nights]
  report <- a[, .(
    flies = .N, flies_lost = sum(lost),
    # hours of data dropped, from the first data of the recording to the new ZT0
    hours_dropped = if (shift_days[1] > 0) max(0, min(shift_days[1] * SECONDS_PER_DAY, max(last)) - min(first)) / 3600 else 0
  ), by = .(recording, dbfile, problem, follows, no_sd, t_sd, nights_before, shift_days, nights_kept)]
  data.table::setattr(d, "sd_alignment", report)
  data.table::setattr(d, "sd_lost", a[lost == TRUE, id])
  d
}

#' What was done with a recording, in words
#' @param r one row of the report of align_sd_nights
#' @noRd
describe_alignment <- function(r) {
  if (nzchar(r$problem)) return(paste0("Not changed: ", r$problem, "."))
  if (r$no_sd) return("Not changed: it has no SD (control), and no recording with SD was loaded with the same date.")
  days <- function(n) sprintf("%d day%s", as.integer(n), if (n == 1) "" else "s")
  paste0(
    if (nzchar(r$follows)) sprintf("Control: follows the SD of %s. ", r$follows),
    if (r$shift_days == 0) "Not changed: it already has this number of nights."
    else if (r$shift_days > 0) sprintf("Moved %s earlier: the first %.1f h of data were dropped.", days(r$shift_days), r$hours_dropped)
    else sprintf("It has fewer nights: moved %s later, no data dropped.", days(-r$shift_days)),
    if (r$flies_lost > 0) sprintf(" %d of its flies have no data left.", r$flies_lost)
  )
}

#' Table with what was done with each recording
#' @param report see align_sd_nights
#' @noRd
alignment_table <- function(report) {
  zt <- function(x) if (is.na(x)) "" else sprintf("ZT %.2f", x / 3600)
  nowrap <- function(x) tags$td(style = "white-space: nowrap;", x)
  tags$table(
    class = "table table-striped table-condensed fsl-sd-alignment",
    tags$thead(tags$tr(lapply(c("Recording", "Flies", "Nights before SD", "SD start", "SD start, aligned", "What was done"), tags$th))),
    tags$tbody(lapply(seq_len(nrow(report)), function(i) {
      r <- report[i]
      warn <- nzchar(r$problem) || r$no_sd || r$shift_days < 0 || r$flies_lost > 0
      tags$tr(
        nowrap(r$recording), tags$td(r$flies), tags$td(if (!is.na(r$nights_before)) r$nights_before),
        nowrap(zt(r$t_sd)), nowrap(zt(r$t_sd - r$shift_days * SECONDS_PER_DAY)),
        tags$td(class = if (warn) "fsl-warning-text", if (warn) icon("exclamation-triangle"), describe_alignment(r))
      )
    }))
  )
}

#' Warnings of a report: recordings with fewer nights, controls without SD to follow, or that cannot be aligned
#' @return character, one message per kind of warning
#' @noRd
alignment_warnings <- function(report) {
  fewer <- report[shift_days < 0]
  bad <- report[nzchar(problem)]
  alone <- report[no_sd == TRUE]
  c(
    if (nrow(fewer) > 0) sprintf(
      "Fewer than %d normal night(s) before the SD: %s. Moved to later days so that the SD night lines up; no data dropped.",
      as.integer(fewer$nights_kept[1]), paste(unique(fewer$recording), collapse = ", ")
    ),
    if (nrow(alone) > 0) sprintf(
      "Controls not aligned, as no recording with SD was loaded with the same date: %s.", paste(unique(alone$recording), collapse = ", ")
    ),
    if (nrow(bad) > 0) paste0("Not aligned on the SD: ", paste0(bad$recording, ", ", bad$problem, collapse = "; "), ".")
  )
}
