#' Metadata rows that describe the same fly (3.17.4)
#'
#' Two rows collide when they have the same machine_name, date and region_id (e.g. 20 flies registered in one sheet,
#' then swapped for 20 others registered in another sheet, on the same ethoscope and day). Only one of them can be
#' linked. The owner's rule: link every row to its recording (.db file), as scopr does, and keep the row whose
#' recording started latest. A row is linked:
#' * if it has a time (HH:MM:SS): to the recording of its ethoscope that started at its date and time, if any;
#' * otherwise: to the last recording of its ethoscope that day, if any.
#' When that cannot decide, no row of the collision is kept, and a warning says why:
#' * some rows are linked to a recording and others are not;
#' * none of them is linked;
#' * the latest recording is that of several rows (e.g. no time column: all go to the last recording of the day).
#' The order of the sheets and rows never matters. Every row left out is listed (see duplicates_message).
#' @noRd
NULL

#' Columns that make two metadata rows the same fly
#' @noRd
DUPLICATE_KEY <- c("machine_name", "date", "region_id")

#' Is x a time of day as written in the metadata (HH:MM:SS)?
#' @noRd
is_time_of_day <- function(x) !is.na(x) & grepl("^[0-9]{1,2}:[0-9]{2}:[0-9]{2}$", trimws(x))

no_recordings <- function() {
  data.table::data.table(machine_name = character(), date = character(), start = as.POSIXct(character(), tz = "UTC"))
}

#' The recordings (.db files) of some ethoscopes on some days in a local result directory
#' (<result_dir>/<machine_id>/<machine_name>/<YYYY-MM-DD_HH-MM-SS>/<...>.db), as scopr finds them
#' @param keys data.table with machine_name and date
#' @return data.table with machine_name, date and start (POSIXct, UTC), one row per recording
#' @noRd
local_recordings <- function(result_dir, keys) {
  if (is.null(result_dir) || !nzchar(result_dir) || !dir.exists(result_dir) || nrow(keys) == 0) return(no_recordings())
  keys <- unique(keys[, .(machine_name = trimws(machine_name), date = trimws(date))])
  out <- data.table::rbindlist(lapply(seq_len(nrow(keys)), function(i) {
    dbs <- Sys.glob(file.path(result_dir, "*", keys$machine_name[i], paste0(keys$date[i], "_*"), "*.db"))
    starts <- unique(as.POSIXct(basename(dirname(dbs)), format = "%Y-%m-%d_%H-%M-%S", tz = "UTC"))
    starts <- starts[!is.na(starts)]
    if (length(starts) == 0) return(NULL)
    data.table::data.table(machine_name = keys$machine_name[i], date = keys$date[i], start = starts)
  }))
  if (nrow(out) == 0) no_recordings() else out
}

#' The recordings of a remote database (its index), as local_recordings
#' @noRd
index_recordings <- function(remote_dir, index_file, keys) {
  files <- tryCatch(suppressMessages(scopr:::list_result_files(remote_dir, index_file)), error = function(e) NULL)
  if (is.null(files) || nrow(files) == 0) return(no_recordings())
  files <- data.table::as.data.table(files)
  out <- unique(data.table::data.table(machine_name = as.character(files$machine_name), date = as.character(files$date),
                                       start = as.POSIXct(files$datetime, tz = "UTC")))
  out[paste(machine_name, date) %in% paste(trimws(keys$machine_name), trimws(keys$date))]
}

#' The recording each row is linked to (see the top of this file)
#' @return list with start (POSIXct of the recording, NA if the row is not linked) and how (text)
#' @noRd
row_recordings <- function(metadata, recordings = NULL) {
  if (is.null(recordings)) recordings <- no_recordings()
  n <- nrow(metadata)
  machines <- trimws(as.character(metadata$machine_name))
  dates <- trimws(as.character(metadata$date))
  time <- if ("time" %in% names(metadata)) trimws(as.character(metadata$time)) else rep(NA_character_, n)
  timed <- is_time_of_day(time)
  start <- as.POSIXct(rep(NA_real_, n), origin = "1970-01-01", tz = "UTC")
  how <- character(n)
  hms <- function(x) format(x, "%H:%M:%S", tz = "UTC")
  for (i in seq_len(n)) {
    day <- recordings$start[recordings$machine_name == machines[i] & recordings$date == dates[i]]
    if (timed[i]) {
      t <- as.POSIXct(paste(dates[i], time[i]), format = "%Y-%m-%d %H:%M:%S", tz = "UTC")
      hit <- day[!is.na(t) & day == t]
      if (length(hit) > 0) {
        start[i] <- hit[1]
        how[i] <- sprintf("time %s: the recording started %s", time[i], hms(hit[1]))
      } else {
        how[i] <- sprintf("time %s: no recording started then", time[i])
      }
    } else if (length(day) > 0) {
      start[i] <- max(day)
      how[i] <- sprintf("no time: the last recording of the day, started %s", hms(max(day)))
    } else {
      how[i] <- "no recording that day"
    }
  }
  list(start = start, how = how)
}

#' The key of each row (see DUPLICATE_KEY), normalised: ethoscope in capitals, ROI as a number, no spaces
#' @noRd
duplicate_keys <- function(metadata) {
  key <- intersect(DUPLICATE_KEY, names(metadata))
  norm <- function(col) {
    x <- trimws(as.character(metadata[[col]]))
    if (col == "machine_name") x <- toupper(x)
    if (col == "region_id") { r <- suppressWarnings(as.integer(x)); x[!is.na(r)] <- as.character(r[!is.na(r)]) }
    x
  }
  do.call(paste, c(lapply(key, norm), sep = "|"))
}

#' Rows left out (see resolve_duplicates) whose fly is among some flies (e.g. those of a selection)
#' @noRd
dropped_for <- function(dropped, flies) {
  if (is.null(dropped)) return(NULL)
  if (nrow(dropped) == 0 || nrow(flies) == 0) return(dropped[0])
  keys <- duplicate_keys(flies)
  d <- if (all(is.na(dropped$region_id))) dropped[, .(machine_name, date)] else dropped[, .(machine_name, date, region_id)]
  dropped[duplicate_keys(d) %in% keys]
}

#' The rows of the metadata that collide (see DUPLICATE_KEY)
#' @noRd
colliding_rows <- function(metadata) {
  if (!all(c("machine_name", "date") %in% names(metadata)) || nrow(metadata) < 2) return(rep(FALSE, nrow(metadata)))
  k <- duplicate_keys(metadata)
  k %in% k[duplicated(k)]
}

#' Resolve the metadata rows that describe the same fly (see the top of this file)
#' @param metadata data.table (columns as text) with machine_name, date and, usually, region_id
#' @param recordings the recordings of their ethoscopes on their days (see local_recordings)
#' @param labels how each row is called in the messages (e.g. "high-res (row 1821)"); by default "row <n>"
#' @param unlinked why each row cannot be loaded (e.g. a problem found by the metadata check), NA for the rows
#' that can: such a row is not linked, whatever its recording
#' @return list with keep (logical, one per row) and dropped (data.table, one row per row left out: row, label,
#' machine_name, date, region_id, kept_row and kept_label (NA when no row of the fly is kept), decided (FALSE when
#' none could be kept), reason, and recordings: the start times of that day's recordings)
#' @noRd
resolve_duplicates <- function(metadata, recordings = NULL, labels = NULL, unlinked = NULL) {
  n <- nrow(metadata)
  dropped <- data.table::data.table(row = integer(), label = character(), machine_name = character(), date = character(),
                                    region_id = character(), kept_row = integer(), kept_label = character(),
                                    decided = logical(), reason = character(), recordings = character())
  if (!any(colliding_rows(metadata))) return(list(keep = rep(TRUE, n), dropped = dropped))
  if (is.null(recordings)) recordings <- no_recordings()
  if (is.null(labels)) labels <- sprintf("row %d", seq_len(n))
  key <- intersect(DUPLICATE_KEY, names(metadata))
  norm <- function(col) {
    x <- trimws(as.character(metadata[[col]]))
    if (col == "machine_name") x <- toupper(x)
    if (col == "region_id") { r <- suppressWarnings(as.integer(x)); x[!is.na(r)] <- as.character(r[!is.na(r)]) }
    x
  }
  groups <- split(seq_len(n), duplicate_keys(metadata))
  groups <- groups[lengths(groups) > 1]
  linked <- row_recordings(metadata, recordings)
  if (!is.null(unlinked)) {
    out <- !is.na(unlinked)
    linked$start[out] <- NA
    linked$how[out] <- unlinked[out]
  }
  hms <- function(x) format(x, "%H:%M:%S", tz = "UTC")
  day_recordings <- function(i) {
    s <- sort(recordings$start[recordings$machine_name == trimws(as.character(metadata$machine_name[i])) &
                                 recordings$date == trimws(as.character(metadata$date[i]))])
    if (length(s) == 0) "none" else paste(hms(s), collapse = ", ")
  }
  names_of <- function(rows) paste(sort(unique(labels[rows])), collapse = ", ")
  out <- lapply(groups, function(rows) {
    s <- linked$start[rows]
    ok <- !is.na(s)
    winner <- NA_integer_
    if (all(!ok)) {
      reason <- rep("none of the rows of this fly is linked to a recording, so none can be kept", length(rows))
    } else if (any(!ok)) {
      reason <- rep(sprintf("cannot decide: %s linked to a recording but %s not (%s), so none is kept",
                            names_of(rows[ok]), names_of(rows[!ok]), paste(unique(linked$how[rows[!ok]]), collapse = "; ")),
                    length(rows))
    } else {
      latest <- rows[s == max(s)]
      if (length(latest) == 1) {
        winner <- latest
        reason <- sprintf("its recording started earlier (%s) than that of the row kept (%s)",
                          linked$how[rows], linked$how[winner])
      } else {
        reason <- rep(sprintf("cannot decide: %s are linked to the same recording (%s), so none is kept; add a time column (HH:MM:SS, the start of the recording) to tell them apart",
                              names_of(latest), linked$how[latest[1]]), length(rows))
      }
    }
    lost <- setdiff(rows, winner)
    data.table::data.table(row = lost, label = labels[lost], machine_name = norm("machine_name")[lost], date = norm("date")[lost],
                           region_id = if ("region_id" %in% key) norm("region_id")[lost] else NA_character_,
                           kept_row = winner, kept_label = if (is.na(winner)) NA_character_ else labels[winner],
                           decided = !is.na(winner), reason = reason[match(lost, rows)],
                           recordings = vapply(lost, day_recordings, character(1)))
  })
  dropped <- data.table::rbindlist(c(list(dropped), out))
  keep <- rep(TRUE, n)
  keep[dropped$row] <- FALSE
  # ROIs in numeric order (1, 2, ..., 10), not as text
  dropped[, fsl_roi := suppressWarnings(as.integer(region_id))]
  data.table::setorderv(dropped, c("machine_name", "date", "fsl_roi", "row"))
  dropped[, fsl_roi := NULL]
  list(keep = keep, dropped = dropped[])
}

#' A message listing the rows left out (see resolve_duplicates), for a notification
#' @param max_rows rows listed in each part; the others are counted
#' @noRd
duplicates_message <- function(dropped, max_rows = 30) {
  if (is.null(dropped) || nrow(dropped) == 0) return(NULL)
  table <- function(d, kept) {
    shown <- utils::head(d, max_rows)
    roi <- ifelse(is.na(shown$region_id), "all ROIs", paste("ROI", shown$region_id))
    tagList(
      tags$table(
        class = "table table-condensed fsl-duplicates-table",
        tags$thead(tags$tr(tags$th("Left out"), tags$th("Ethoscope"), tags$th("ROI"), tags$th("Date"),
                           if (kept) tags$th("Kept"), tags$th("Why"), tags$th("Recordings that day"))),
        tags$tbody(lapply(seq_len(nrow(shown)), function(i) tags$tr(
          tags$td(shown$label[i]), tags$td(shown$machine_name[i]), tags$td(roi[i]), tags$td(shown$date[i]),
          if (kept) tags$td(shown$kept_label[i]), tags$td(shown$reason[i]), tags$td(shown$recordings[i])
        )))
      ),
      if (nrow(d) > max_rows) tags$p(sprintf("... and %d more.", nrow(d) - max_rows))
    )
  }
  decided <- dropped[decided == TRUE]
  undecided <- dropped[decided == FALSE]
  tags$div(
    class = "fsl-duplicates",
    if (nrow(undecided) > 0) tags$div(
      class = "fsl-duplicates-undecided",
      tags$b(sprintf("%d metadata row(s) were NOT loaded: they describe the same fly (same ethoscope, date and ROI) and it cannot be decided which one to keep.",
                     nrow(undecided))),
      table(undecided, kept = FALSE),
      tags$p("Add a time column (HH:MM:SS, the start of the recording of each row's flies) to tell them apart.")
    ),
    if (nrow(decided) > 0) tags$div(
      class = "fsl-duplicates-decided",
      tags$b(sprintf("%d metadata row(s) describe a fly also described by another row: the row whose recording started latest is kept.",
                     nrow(decided))),
      table(decided, kept = TRUE)
    )
  )
}

#' The same fly in several flyhostel experiments (3.17.4)
#'
#' The fly of an ethoscope ROI can also be in two flyhostel experiments on different nights: one row per
#' experiment, with the same machine_name, date and region_id. Those rows are not a collision when every one has a
#' flyhostel_date (YYYY-MM-DD), all different, and every other column filled in all of them (not empty, NA or NONE)
#' has the same value in all of them, except the flyhostel columns (FLYHOSTEL_COLUMNS) and the bookkeeping ones
#' (BOOKKEEPING_COLUMNS). The fly is loaded once, with one id: the row with the earliest flyhostel_date, whose
#' flyhostel columns get the values of all the rows in flyhostel_date order, separated by "; " (a single value if they
#' are all equal), and whose other columns get the values filled in any of them (joined by "; " if they differ).
#' @noRd
NULL

#' Columns that describe the flyhostel experiment of a row, not the ethoscope fly
#' @noRd
FLYHOSTEL_COLUMNS <- c("flyhostel_date", "flyhostel_time", "flyhostel_number", "basedir", "identity",
                       "number_of_animals", "arena", "framerate", "node")

#' Columns that say nothing about the fly (comments, links, who and where the row was written)
#' @noRd
BOOKKEEPING_COLUMNS <- c("comment", "row_id", "Dropbox_link", "status", "quality", "reason", "validated", "figure",
                         "user", "experimenter", "experiment_order", "sheet", "fsl_row")

#' Is a metadata cell filled (not empty, NA or NONE)?
#' @noRd
is_filled <- function(x) {
  x <- trimws(as.character(x))
  !is.na(x) & nzchar(x) & !toupper(x) %in% c("NONE", "NA")
}

#' The groups of rows that are the same fly in several flyhostel experiments (see above)
#' @return list of integer vectors (rows of metadata), each in flyhostel_date order
#' @noRd
flyhostel_groups <- function(metadata) {
  if (!"flyhostel_date" %in% names(metadata) || !any(colliding_rows(metadata))) return(list())
  groups <- split(seq_len(nrow(metadata)), duplicate_keys(metadata))
  groups <- unname(groups[lengths(groups) > 1])
  compared <- setdiff(names(metadata), c(DUPLICATE_KEY, FLYHOSTEL_COLUMNS, BOOKKEEPING_COLUMNS))
  out <- lapply(groups, function(rows) {
    d <- trimws(as.character(metadata$flyhostel_date[rows]))
    if (!all(is_iso_date(d)) || anyDuplicated(d)) return(NULL)
    for (col in compared) {
      v <- trimws(as.character(metadata[[col]][rows]))
      if (all(is_filled(v)) && length(unique(v)) > 1) return(NULL)
    }
    rows[order(d)]
  })
  Filter(Negate(is.null), out)
}

#' Load once the fly of each group of flyhostel_groups (see above)
#' @param labels how each row is called in the messages
#' @return list with metadata (one row per group left: the merged row in place of the first of flyhostel_date),
#' keep (logical, the rows of the metadata given that are left) and merged (NULL if no group; otherwise a data.table
#' with one row per fly: machine_name, date, region_id, rows (labels), flyhostel_date)
#' @noRd
merge_flyhostel <- function(metadata, labels = NULL) {
  n <- nrow(metadata)
  groups <- flyhostel_groups(metadata)
  if (length(groups) == 0) return(list(metadata = metadata, keep = rep(TRUE, n), merged = NULL))
  if (is.null(labels)) labels <- sprintf("row %d", seq_len(n))
  metadata <- data.table::copy(metadata)
  cols <- setdiff(names(metadata), DUPLICATE_KEY)
  for (rows in groups) {
    for (col in cols) {
      v <- trimws(as.character(metadata[[col]][rows]))
      value <- if (col %in% FLYHOSTEL_COLUMNS) {
        if (length(unique(v)) > 1) paste(v, collapse = "; ") else v[1]
      } else {
        filled <- unique(v[is_filled(v)])
        if (length(filled) == 0) v[1] else paste(filled, collapse = "; ")
      }
      if (!identical(value, v[1])) {
        if (!is.character(metadata[[col]])) data.table::set(metadata, j = col, value = as.character(metadata[[col]]))
        data.table::set(metadata, i = rows[1], j = col, value = value)
      }
    }
  }
  keep <- rep(TRUE, n)
  keep[unlist(lapply(groups, `[`, -1))] <- FALSE
  key <- function(col, i) if (col %in% names(metadata)) trimws(as.character(metadata[[col]][i])) else NA_character_
  merged <- data.table::rbindlist(lapply(groups, function(rows) data.table::data.table(
    machine_name = toupper(key("machine_name", rows[1])), date = key("date", rows[1]), region_id = key("region_id", rows[1]),
    rows = paste(labels[rows], collapse = "; "), flyhostel_date = key("flyhostel_date", rows[1])
  )))
  merged[, fsl_roi := suppressWarnings(as.integer(region_id))]
  data.table::setorderv(merged, c("machine_name", "date", "fsl_roi"))
  merged[, fsl_roi := NULL]
  list(metadata = metadata[keep], keep = keep, merged = merged[])
}

#' An info message listing the flies loaded once for several flyhostel experiments (see merge_flyhostel)
#' @noRd
flyhostel_message <- function(merged, max_rows = 30) {
  if (is.null(merged) || nrow(merged) == 0) return(NULL)
  shown <- utils::head(merged, max_rows)
  tags$div(
    class = "fsl-flyhostel",
    tags$b(sprintf(paste("%d fl%s of the ethoscopes %s in several flyhostel experiments (one row each, with different",
                         "flyhostel_date): each is loaded once, with the flyhostel columns of its rows joined by \"; \"."),
                   nrow(merged), if (nrow(merged) == 1) "y" else "ies", if (nrow(merged) == 1) "is" else "are")),
    tags$table(
      class = "table table-condensed fsl-flyhostel-table",
      tags$thead(tags$tr(tags$th("Ethoscope"), tags$th("ROI"), tags$th("Date"), tags$th("flyhostel_date"), tags$th("Rows"))),
      tags$tbody(lapply(seq_len(nrow(shown)), function(i) tags$tr(
        tags$td(shown$machine_name[i]), tags$td(shown$region_id[i]), tags$td(shown$date[i]),
        tags$td(shown$flyhostel_date[i]), tags$td(shown$rows[i])
      )))
    ),
    if (nrow(merged) > max_rows) tags$p(sprintf("... and %d more.", nrow(merged) - max_rows))
  )
}
