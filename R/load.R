#' Columns kept from the ethoscope data after scoring
#' @noRd
COLUMNS_TO_KEEP <- c(
  # micromovement and microbehavior: of the annotations removed in 3.16.2, never there now; kept, as part of scopr's cache key
  "t", "x", "y", "max_velocity", "max_distance", "sum_distance", "n_points", "midline_crosses", "body_movement", "micromovement", "microbehavior", "interactions",
  "beam_crosses", "moving", "asleep", "is_interpolated"
)

#' Load and score the ethoscope data of a linked metadata
#' @param metadata linked metadata (scopr::link_ethoscope_metadata)
#' @param params list of scoring parameters (see scoringParamsServer)
#' @param window time window (see time_window; NULL: all the data): only the rows inside it, and a margin to score its
#' edges (see time_window_margin), are read from the .db files. The margin is still there in the result (see load_linked)
#' @param shift_days days the alignment on the SD will subtract from the times of each fly (see sd_alignment), so that the
#' window is read where it will be once aligned; 0 if not aligned
#' @return behavr table
#' @noRd
load_ethoscope_data <- function(metadata, params, progress_file = NULL, window = NULL, shift_days = 0) {
  conf <- fslretho_conf()
  ncores <- conf$scopr$ncores
  # the limits of each fly, in seconds since its recording started, go to scopr (and its SQL query) fly by fly
  windowed <- !is_full_window(window)
  if (windowed) {
    metadata <- add_time_window_limits(metadata, window, time_window_margin(params), shift_days)
    params$map_arg <- TIME_WINDOW_MAP_ARG
    # the distances are measured from the frame without movement of the whole recording (see time_window.R)
    if (isTRUE(params$movement_columns)) {
      metadata[, fsl_distance_zero := recording_distance_zero(metadata)]
      params$map_arg <- c(params$map_arg, list(distance_zero = "fsl_distance_zero"))
      if (!is.null(params$intervals)) params$distance_zero_sd <- NA_real_
    }
  }

  # scopr calls back once per fly (and per interval, if the SD has its own parameters).
  # Flies may be loaded in parallel (ncores, in forked processes), so the count is kept in a file:
  # one byte per fly loaded
  steps <- nrow(metadata) * (1 + length(params$intervals))
  counter <- if (!is.null(progress_file)) paste0(progress_file, ".count")
  if (!is.null(counter)) on.exit(unlink(counter), add = TRUE)
  report_progress(progress_file, "Loading data to memory (R)", detail = sprintf("%d flies, %d core(s)", nrow(metadata), ncores), value = 0)
  callback <- function(detail = NULL) {
    if (is.null(counter)) return(invisible(NULL))
    cat("x", file = counter, append = TRUE)
    report_progress(progress_file, "Loading data to memory (R)", detail = detail, value = min(1, file.size(counter) / steps))
  }

  # with other parameters during the SD, every window is kept once: see load_ethoscope_sd
  load <- if (!is.null(params$intervals)) load_ethoscope_sd else scopr::load_ethoscope
  # Without them, the annotations that need the metadata (the SD in-progress annotation, sd_on) are computed after the
  # scoring, as load_ethoscope_sd does (3.15.1): scopr would merge them by time, and that annotation works in steps of
  # 10 s, so with 5, 15, 25... s windows half of the windows were lost (or repeated)
  sd_after <- FALSE
  if (is.null(params$intervals) && !is.null(params$FUN)) {
    fun <- if (is.function(params$FUN)) list(params$FUN) else params$FUN
    after <- uses_meta(fun)
    if (any(after)) {
      sd_after <- TRUE
      params$FUN <- if (!all(after)) fun[!after]
    }
  }
  run <- function(metadata) do.call(load, c(
    list(
      metadata = metadata,
      # reference_hour is taken from the metadata, fly by fly
      reference_hour = NA,
      ncores = ncores,
      cache = conf$scopr$folders$cache$path,
      verbose = TRUE,
      callback = callback,
      columns_to_keep = COLUMNS_TO_KEEP
    ),
    params
  ))

  # a .db file that cannot be read stops scopr: then every file is loaded on its own, and those that fail are left out
  damaged <- character(0)
  dt <- tryCatch(run(metadata), error = function(e) e)
  files <- fly_dbfile(metadata)
  if (inherits(dt, "error") && length(unique(files)) > 1) {
    message("Loading the files one by one, after this error: ", conditionMessage(dt))
    parts <- lapply(unique(files), function(f) tryCatch(run(metadata[files == f]), error = function(e) e))
    failed <- vapply(parts, inherits, logical(1), "error")
    damaged <- stats::setNames(vapply(parts[failed], conditionMessage, character(1)), unique(files)[failed])
    parts <- Filter(function(d) !is.null(d) && nrow(d) > 0, parts[!failed])
    dt <- if (length(parts) > 0) behavr::bind_behavr_list(parts) else NULL
  }
  if (inherits(dt, "error")) stop(dt)
  if (is.null(dt) || nrow(dt) == 0) {
    if (length(damaged) > 0) {
      stop("none of the .db files could be read: ", paste(sprintf("%s (%s)", basename(names(damaged)), damaged), collapse = "; "))
    }
    stop("none of the flies in the metadata have usable data", if (windowed) sprintf(" in the time window (%s)", time_window_label(window)))
  }
  if (windowed) {
    meta <- data.table::copy(behavr::meta(dt))
    meta[, intersect(c(unlist(TIME_WINDOW_MAP_ARG), "fsl_distance_zero"), names(meta)) := NULL]
    behavr::setmeta(dt, meta)
  }

  if (sd_after) {
    dt <- parse_sd_daterange(dt)
    dt[, sd_on := t > xmv(start_sd) & t < xmv(end_sd)]
  }
  # file_info is a list column; simplify it so the dataset can be saved
  dt <- behavr::simplify_behavr(dt, meta = TRUE)
  data.table::setattr(dt, "fsl_damaged", damaged)
  dt
}

#' Experiment start date of each row; the linked metadata has a datetime column instead of date
#' @noRd
fly_date <- function(m) {
  if ("date" %in% names(m)) as.character(m$date) else substr(as.character(m$datetime), 1, 10)
}

#' Load and score DAM data of a linked metadata
#' @param metadata linked metadata (damr::link_dam_metadata)
#' @param params list of scoring parameters: only min_time_immobile applies to DAM data
#' @return behavr table
#' @noRd
load_dam_data <- function(metadata, params) {
  dt <- damr::load_dam(metadata, FUN = sleepr::sleep_dam_annotation, min_time_immobile = params$min_time_immobile)
  if (is.null(dt) || nrow(dt) == 0) stop("none of the flies in the metadata have data")
  behavr::simplify_behavr(dt, meta = TRUE)
}

#' Is a dataset from DAM monitors (as opposed to ethoscopes)?
#' @noRd
is_dam_dataset <- function(data) {
  files <- as.character(unlist(behavr::meta(data)$file_info))
  length(files) > 0 && !any(grepl("\\.db$", files))
}

#' Size of a remote file, from the Content-Length of an HTTP HEAD request (NA if unknown)
#' @noRd
remote_file_size <- function(url) {
  headers <- tryCatch(curlGetHeaders(url), error = function(e) character(0))
  size <- sub("(?i)^content-length:\\s*", "", grep("(?i)^content-length:", headers, value = TRUE, perl = TRUE), perl = TRUE)
  if (length(size) == 0) NA_real_ else as.numeric(trimws(size[length(size)]))
}

#' Download one .db file
#' @noRd
download_db <- function(url, destfile) utils::download.file(url, destfile, mode = "wb", method = "libcurl", quiet = TRUE)

#' Link ethoscope metadata, keeping its date column
#'
#' scopr::link_ethoscope_metadata (and _remote) drop the date column of the metadata and add a datetime
#' column instead. The date is kept so that flies loaded on different days can be compared (batch effects).
#' @param metadata metadata with machine_name and date columns (e.g. from load_metadata)
#' @param ... passed to link
#' @param link the linking function: scopr::link_ethoscope_metadata or scopr::link_ethoscope_metadata_remote
#' @return the linked metadata, with the date column of the metadata
#' @export
link_ethoscope_keep_date <- function(metadata, ..., link = scopr::link_ethoscope_metadata) {
  if (!"date" %in% names(metadata)) return(link(metadata, ...))
  metadata <- data.table::copy(data.table::as.data.table(metadata))
  metadata[, .fsl_date := date]
  linked <- link(metadata, ...)
  linked[, date := .fsl_date]
  linked[, .fsl_date := NULL]
  linked[]
}

#' Link ethoscope metadata to a remote database, downloading the .db files that are needed
#'
#' The remote index (as for scopr::link_ethoscope_metadata_remote) is used to find the .db files.
#' They are copied to result_dir with the same folder structure, and only downloaded when they are
#' missing or their size differs from the remote file. The size is asked to the server rather than
#' read from the index, which is out of date for recordings that are still running.
#' A file that cannot be downloaded only leaves out its own flies, even if there is an older copy on this computer.
#' @return list with linked (the linked metadata), note (what was downloaded), remote (the address of each .db file,
#' named by its file name) and failed (the files that could not be downloaded: data.table with path (local), machine,
#' date, reason and flies)
#' @noRd
link_remote_ethoscope <- function(metadata, remote_dir, index_file, result_dir, progress_file = NULL) {
  if (file.access(result_dir, mode = 2) != 0) {
    stop(sprintf("the local result folder '%s' is not writable, so the .db files cannot be downloaded into it", result_dir))
  }
  old <- options(timeout = 3600)
  on.exit(options(old))

  files <- suppressMessages(scopr:::build_query(result_dir = remote_dir, query = metadata, index_file = index_file))
  relative <- unique(sub(paste0("^", remote_dir, "/?"), "", files$path))
  downloaded <- 0
  failed <- stats::setNames(character(0), character(0))
  for (i in seq_along(relative)) {
    url <- paste(remote_dir, relative[i], sep = "/")
    local <- file.path(result_dir, relative[i])
    reason <- tryCatch({
    remote_size <- remote_file_size(url)
    local_size <- if (file.exists(local)) file.size(local) else NA
    if (is.na(local_size) || is.na(remote_size) || local_size != remote_size) {
      report_progress(
        progress_file, sprintf("Downloading %s (%d of %d)", basename(local), i, length(relative)),
        detail = if (is.na(remote_size)) NULL else sprintf("%.0f MB from %s", remote_size / 1e6, remote_dir),
        value = (i - 1) / length(relative)
      )
      dir.create(dirname(local), recursive = TRUE, showWarnings = FALSE)
      # unique temporary name: two users may download the same file at the same time
      tmp <- tempfile(pattern = basename(local), tmpdir = dirname(local), fileext = ".part")
      on.exit(unlink(tmp), add = TRUE)
      download_db(url, tmp)
      if (!file.rename(tmp, local)) stop("could not write ", local)
      downloaded <- downloaded + 1
    }
    ""
    }, error = function(e) sprintf("it could not be downloaded (%s)", conditionMessage(e)))
    if (nzchar(reason)) failed[[local]] <- reason
  }
  in_files <- file.path(result_dir, sub(paste0("^", remote_dir, "/?"), "", files$path))
  recording <- db_recording(names(failed))
  list(
    linked = link_ethoscope_keep_date(metadata, result_dir = result_dir),
    note = sprintf("%d .db file(s) needed: %d downloaded from %s, %d already up to date%s",
                   length(relative), downloaded, remote_dir, length(relative) - downloaded - length(failed),
                   if (length(failed) > 0) sprintf(", %d could not be downloaded", length(failed)) else ""),
    remote = stats::setNames(paste(remote_dir, relative, sep = "/"), basename(relative)),
    failed = data.table::data.table(
      path = names(failed), machine = recording$machine, date = recording$date, reason = unname(failed),
      flies = vapply(names(failed), function(p) sum(in_files == p), integer(1))
    )
  )
}

#' When the raw data of each ethoscope fly starts and ends, how many rows (frames) it has and its frame rate
#' @param linked linked metadata of the loaded flies
#' @return data.table with id, machine, region_id, from, to (POSIXct, GMT), rows and fps. Its attribute damaged
#' tells why each .db file that could not be read failed (named by path): their flies are not in the table
#' @noRd
ethoscope_availability <- function(linked) {
  paths <- vapply(linked$file_info, function(x) as.character(x$path), character(1))
  damaged <- character(0)
  out <- data.table::rbindlist(lapply(unique(paths), function(path) {
    rows <- linked[paths == path]
    tryCatch(file_availability(path, rows), error = function(e) {
      damaged[[path]] <<- conditionMessage(e)
      NULL
    })
  }))
  if (nrow(out) == 0) out <- data.table::data.table(
    id = character(), machine = character(), region_id = integer(), from = as.POSIXct(character(), tz = "GMT"),
    to = as.POSIXct(character(), tz = "GMT"), rows = numeric(), fps = numeric()
  )
  data.table::setattr(out, "damaged", damaged)
  out
}

#' ethoscope_availability of the flies (rows) of one .db file
#' @noRd
file_availability <- function(path, rows) {
    start <- as.numeric(suppressMessages(scopr::get_metadata(path))$date_time)
    con <- RSQLite::dbConnect(RSQLite::SQLite(), path, flags = RSQLite::SQLITE_RO)
    on.exit(RSQLite::dbDisconnect(con))
    tables <- RSQLite::dbListTables(con)
    data.table::rbindlist(lapply(seq_len(nrow(rows)), function(i) {
      table <- paste0("ROI_", rows$region_id[i])
      if (!table %in% tables) return(NULL)
      q <- RSQLite::dbGetQuery(con, sprintf("SELECT COUNT(*) AS n, MIN(t) AS t0, MAX(t) AS t1 FROM %s", table))
      seconds <- (q$t1 - q$t0) / 1000
      data.table::data.table(
        id = as.character(rows$id[i]), machine = rows$machine_name[i], region_id = rows$region_id[i],
        from = as.POSIXct(start + q$t0 / 1000, origin = "1970-01-01", tz = "GMT"),
        to = as.POSIXct(start + q$t1 / 1000, origin = "1970-01-01", tz = "GMT"),
        rows = q$n, fps = if (isTRUE(seconds > 0)) q$n / seconds else NA_real_
      )
    }))
}

#' Same as ethoscope_availability, for DAM data: one row per minute
#' @noRd
dam_availability <- function(dt) {
  meta <- data.table::as.data.table(behavr::meta(dt))
  d <- data.table::as.data.table(dt)[, .(t0 = min(t), t1 = max(t), rows = .N), by = id]
  d <- meta[, .(id, file = basename(as.character(unlist(file_info))), region_id, start = as.POSIXct(start_datetime, tz = "GMT"))][d, on = "id"]
  d[, .(id = as.character(id), machine = file, region_id, from = start + t0, to = start + t1, rows, fps = 1 / 60)]
}

# Linking and loading ----
#
# Loading happens in two steps, so users can choose which flies to load:
# 1. link_dataset: check the metadata, find the recording of every fly (downloading it if needed)
#    and list the flies, with the reason why some of them cannot be loaded
# 2. load_linked: load and score the flies selected
# Both run without Shiny, so they can run in a background process (see in_background).

#' Why a fly found by flies_without_data cannot be loaded, and what to do about it
#' @noRd
NO_DATA_FIXES <- c(
  "no tracking data for this ROI in the .db file" = "The tube (ROI) was empty or not tracked, or the recording stopped before the fly was tracked.",
  "the .db file is incomplete (it has no ROI_MAP table)" = "The recording was probably stopped or copied before it was complete."
)

#' Message shown for flies that were linked but could not be scored
#' @noRd
TOO_LITTLE_DATA <- "Too little data to be scored: the fly was tracked for too short a time, or too sparsely."
#' The same, with a time window (%s: the window, e.g. ZT 0-72 h)
#' @noRd
TOO_LITTLE_DATA_WINDOW <- "No data in the time window (%s), or too little to be scored."

#' Capitalise the first letter of a sentence
#' @noRd
sentence <- function(x) paste0(toupper(substr(x, 1, 1)), substring(x, 2))

#' An empty table of flies (see link_dataset)
#' @noRd
no_flies <- function() {
  data.table::data.table(
    id = character(), fsl_row = integer(), machine = character(), region_id = integer(), date = character(),
    from = as.POSIXct(character(), tz = "GMT"), to = as.POSIXct(character(), tz = "GMT"),
    rows = numeric(), fps = numeric(), status = character(), message = character()
  )
}

#' The flies of a linked metadata, with the data available for each
#' @param linked linked metadata, with the column fsl_row (the metadata row of each fly)
#' @param damaged why some .db files cannot be read, named by path (e.g. they could not be downloaded)
#' @return table of flies as in link_dataset. For ethoscope data, its attribute damaged tells why each .db file that
#' cannot be read failed (named by path): their flies have an error
#' @noRd
linked_flies <- function(linked, monitor, progress_file = NULL, damaged = character(0)) {
  if (identical(monitor, "dam")) {
    # DAM files are only read when loading: until then, the period asked for in the metadata
    parse <- function(x) as.POSIXct(substr(as.character(x), 1, 19), tz = "GMT", tryFormats = c("%Y-%m-%d %H:%M:%S", "%Y-%m-%d"))
    return(data.table::data.table(
      id = as.character(linked$id), fsl_row = as.integer(linked$fsl_row),
      machine = sapply(linked$file_info, function(x) x$file), region_id = as.integer(linked$region_id),
      date = substr(as.character(linked$start_datetime), 1, 10),
      from = parse(linked$start_datetime), to = parse(linked$stop_datetime),
      rows = NA_real_, fps = NA_real_, status = "ok", message = ""
    ))
  }
  report_progress(progress_file, "Checking the data of each fly", value = 0.9)
  # a damaged .db file only leaves out its own flies
  paths <- vapply(linked$file_info, function(x) as.character(x$path), character(1))
  checked <- setdiff(unique(paths), names(damaged))
  reasons <- vapply(checked, db_damage, character(1))
  damaged <- c(damaged, reasons[nzchar(reasons)])
  readable <- !paths %in% names(damaged)
  missing <- flies_without_data(linked[readable])
  # an error while reading the tables (e.g. the file is malformed or cut short)
  unreadable <- grepl("^the .db file cannot be opened", missing$reason)
  if (any(unreadable)) {
    files <- paths[match(missing$id[unreadable], as.character(linked$id))]
    damaged <- c(damaged, stats::setNames(sub("^the .db file cannot be opened \\((.*)\\)$", "\\1", missing$reason[unreadable]), files)[!duplicated(files)])
    missing <- missing[!unreadable]
  }
  readable <- !paths %in% names(damaged)
  available <- ethoscope_availability(linked[readable & !as.character(id) %in% missing$id])
  damaged <- c(damaged, attr(available, "damaged"))
  flies <- data.table::data.table(
    id = as.character(linked$id), fsl_row = as.integer(linked$fsl_row), machine = linked$machine_name,
    region_id = as.integer(linked$region_id), date = fly_date(linked), status = "ok", message = ""
  )
  if (nrow(available) > 0) {
    flies <- available[, .(id, from, to, rows = as.numeric(rows), fps)][flies, on = "id"]
  } else {
    flies[, `:=`(from = as.POSIXct(NA, tz = "GMT"), to = as.POSIXct(NA, tz = "GMT"), rows = NA_real_, fps = NA_real_)]
  }
  for (i in seq_len(nrow(missing))) {
    reason <- missing$reason[i]
    fix <- if (reason %in% names(NO_DATA_FIXES)) NO_DATA_FIXES[[reason]] else ""
    flies[id == missing$id[i], `:=`(status = "error", message = trimws(paste0(sentence(reason), ". ", fix)))]
  }
  for (path in names(damaged)) {
    flies[id %in% as.character(linked$id)[paths == path], `:=`(status = "error", message = damaged_message(damaged[[path]]))]
  }
  flies <- flies[, names(no_flies()), with = FALSE]
  data.table::setattr(flies, "damaged", damaged)
  flies
}

#' Check a metadata, find the recording of each fly and list the flies
#'
#' Problems of the whole file (e.g. a missing column) stop everything. Problems of some rows only
#' (e.g. a date with no recording) only exclude those rows: they are listed with the reason,
#' and the other flies can be loaded.
#' @return list with
#' * problems: see check_metadata
#' * monitor: ethoscope or dam
#' * linked: the linked metadata of the flies that can be loaded (NULL if none), with a column fsl_row
#' * flies: one row per fly (or per metadata row that could not be linked), with id, fsl_row (metadata row),
#'   machine, region_id, date, from, to, rows, fps (the data available), status (ok, warning or error)
#'   and message (why the fly cannot be loaded, or a warning)
#' * note: what was downloaded from a remote database
#' * no_snapshots: the recordings without snapshots, or that could not be checked (see files_without_snapshots)
#' * damaged: the .db files that cannot be read, whose flies were left out (see damaged_files)
#' * title: why nothing can be loaded, if so
#' @param batches the batches (see metadata_batches) to link; NULL for all. Rows of other batches, and rows
#' whose date is not in YYYY-MM-DD format, are left out (see select_batch_rows), but rows keep their number
#' in the metadata file
#' @noRd
link_dataset <- function(metadata_paths, source, remote_dir, result_dir, result_dir_dam, progress_file = NULL, batches = NULL) {
  report_progress(progress_file, "Checking the metadata", value = 0)
  metadata <- read_metadata(metadata_paths)
  monitor <- metadata_monitor(metadata)
  # the row of the metadata file of each row kept
  file_rows <- select_batch_rows(metadata, batches)
  metadata <- metadata[file_rows]
  # how a row is called in the messages, e.g. "high-res (iso31, row 12)"
  row_labels <- function(m, rows) {
    labels <- sprintf("row %d", rows + 1)
    if ("genotype" %in% names(m)) labels <- sprintf("%s, %s", m$genotype, labels)
    if ("sheet" %in% names(m)) labels <- sprintf("%s (%s)", m$sheet, labels)
    labels
  }
  # the same ethoscope fly in several flyhostel experiments (one row each, different flyhostel_date): one row,
  # so it is loaded once (3.17.4, see merge_flyhostel)
  same_fly <- NULL
  if (identical(monitor, "ethoscope")) {
    fh <- merge_flyhostel(metadata, row_labels(metadata, file_rows))
    if (!is.null(fh$merged)) {
      metadata <- fh$metadata
      file_rows <- file_rows[fh$keep]
      same_fly <- fh$merged
    }
  }
  # problems are reported with the rows of the metadata file
  in_file <- function(problems) {
    problems <- data.table::copy(problems)
    if (nrow(problems) == 0) return(problems)
    problems[, row_ids := lapply(row_ids, function(r) file_rows[r])]
    problems[, rows := vapply(row_ids, format_rows, character(1))]
    problems
  }
  remote <- identical(monitor, "ethoscope") && identical(source, "remote")
  index_file <- fslretho_conf()$remote_results$index_file
  if (identical(monitor, "dam")) result_dir <- result_dir_dam
  # a remote database is checked against its index
  found <- if (remote) check_metadata(metadata, remote_dir, monitor, index_file)
           else check_metadata(metadata, result_dir, monitor)
  found_in_file <- in_file(found)
  errors <- found[level == "error"]
  if (any(lengths(errors$row_ids) == 0)) {
    return(list(problems = found_in_file, monitor = monitor, flies = no_flies(),
                title = sprintf("The metadata has %d problem(s) to fix before linking", nrow(errors))))
  }

  metadata[, fsl_row := seq_len(.N)]
  bad <- sort(unique(unlist(errors$row_ids)))
  # the same fly twice (same ethoscope, date and ROI; a warning for ethoscopes): the row started latest is used,
  # whatever the order of the rows (3.17.4; before, the first row). A row with a problem (e.g. no recording at its
  # time) is a row that cannot be linked: then none of the rows of that fly is used
  duplicates <- NULL
  duplicate <- integer(0)
  candidates <- seq_len(nrow(metadata))
  if (identical(monitor, "ethoscope") && all(c("machine_name", "date") %in% names(metadata))) {
    m <- metadata[candidates]
    k <- duplicate_keys(m)
    colliding <- m[k %in% k[duplicated(k)], .(machine_name, date)]
    if (nrow(colliding) > 0) {
      recordings <- if (remote) index_recordings(remote_dir, index_file, colliding) else local_recordings(result_dir, colliding)
      unlinked <- rep(NA_character_, length(candidates))
      for (r in bad) {
        p <- errors$problem[vapply(errors$row_ids, function(ids) r %in% ids, logical(1))]
        unlinked[r] <- sprintf("row %d: %s", file_rows[r] + 1, paste(p, collapse = "; "))
      }
      resolved <- resolve_duplicates(m, recordings, row_labels(m, file_rows[candidates]), unlinked)
      duplicates <- resolved$dropped
      # the rows with a problem are listed with it (and why the others of their fly are not used)
      duplicate <- setdiff(candidates[!resolved$keep], bad)
    }
  }

  to_link <- metadata[!fsl_row %in% c(bad, duplicate)]
  linked <- NULL
  note <- NULL
  remote_files <- character(0)
  failed <- NULL
  if (nrow(to_link) > 0) {
    report_progress(progress_file, "Linking the metadata to the recordings", value = 0.1)
    typed <- coerce_metadata(to_link)
    if (monitor == "dam") {
      linked <- damr::link_dam_metadata(typed, result_dir = result_dir)
    } else if (remote) {
      r <- suppressWarnings(link_remote_ethoscope(typed, remote_dir, index_file, result_dir, progress_file))
      linked <- r$linked
      note <- r$note
      remote_files <- r$remote
      failed <- r$failed
    } else {
      linked <- suppressWarnings(link_ethoscope_keep_date(typed, result_dir = result_dir))
    }
  }
  has_linked <- !is.null(linked) && nrow(linked) > 0
  failed_reasons <- character(0)
  if (!is.null(failed) && nrow(failed) > 0 && has_linked) {
    # the local copies are found by their file name, which has the ethoscope and the time of the recording
    linked_paths <- unique(vapply(linked$file_info, function(x) as.character(x$path), character(1)))
    local <- linked_paths[match(basename(failed$path), basename(linked_paths))]
    failed[!is.na(local), path := local[!is.na(local)]]
    failed_reasons <- stats::setNames(failed$reason[!is.na(local)], local[!is.na(local)])
  }
  flies <- if (has_linked) linked_flies(linked, monitor, progress_file, damaged = failed_reasons) else no_flies()
  damaged <- no_damaged_files()
  readable <- linked
  if (has_linked && identical(monitor, "ethoscope")) {
    reasons <- attr(flies, "damaged")
    damaged <- damaged_files(linked, reasons, remote_files)
    readable <- linked[!vapply(file_info, function(x) as.character(x$path), character(1)) %in% names(reasons)]
  }
  # files that could not be downloaded, and have no copy on this computer
  lost <- if (!is.null(failed)) failed[!path %in% damaged$path & flies > 0]
  if (!is.null(lost) && nrow(lost) > 0) {
    lost[, remote := unname(as.character(remote_files)[match(basename(path), names(remote_files))])]
    damaged <- rbind(damaged, lost[, names(no_damaged_files()), with = FALSE])
  }
  if (nrow(damaged) > 0) damaged <- damaged[order(date, machine)]

  # the .db files are on disk by now, also those of a remote database. This check never stops the linking
  no_snapshots <- if (!is.null(readable) && nrow(readable) > 0 && identical(monitor, "ethoscope")) {
    tryCatch(files_without_snapshots(readable, remote_files), error = function(e) {
      message("The snapshots of the recordings could not be checked: ", conditionMessage(e))
      NULL
    })
  }

  # metadata rows without any fly
  cell <- function(col, rows) if (col %in% names(metadata)) metadata[[col]][rows] else NA
  unlinked <- function(rows, message) {
    if (length(rows) == 0) return(NULL)
    data.table::data.table(
      id = NA_character_, fsl_row = as.integer(rows),
      machine = if (monitor == "dam") cell("file", rows) else cell("machine_name", rows),
      region_id = suppressWarnings(as.integer(cell("region_id", rows))),
      date = if (monitor == "dam") substr(cell("start_datetime", rows), 1, 10) else cell("date", rows),
      from = as.POSIXct(NA, tz = "GMT"), to = as.POSIXct(NA, tz = "GMT"), rows = NA_real_, fps = NA_real_,
      status = "error", message = message
    )
  }
  # every problem of a row, in the order of the metadata check
  row_messages <- function(problems, r) {
    p <- problems[sapply(row_ids, function(ids) r %in% ids)]
    paste(trimws(paste(p$problem, p$fix, sep = ". ")), collapse = " ")
  }
  # the rows of a file that could not be downloaded say so
  not_found <- setdiff(to_link$fsl_row, flies$fsl_row)
  not_found_message <- function(rows) {
    out <- rep("No recording was found for this row.", length(rows))
    if (!is.null(lost) && nrow(lost) > 0 && length(rows) > 0) {
      i <- match(paste(cell("machine_name", rows), cell("date", rows)), paste(lost$machine, lost$date))
      out[!is.na(i)] <- damaged_message(lost$reason[i[!is.na(i)]])
    }
    out
  }
  duplicate_message <- function(r) {
    d <- duplicates[candidates[row] == r]
    if (isTRUE(d$decided[1])) {
      sprintf("Same fly (ethoscope, date and ROI) as row %d, which is used instead: %s.",
              file_rows[candidates[d$kept_row[1]]] + 1, d$reason[1])
    } else {
      sprintf("Same fly (ethoscope, date and ROI) as other rows, and none of them is used: %s.", d$reason[1])
    }
  }
  flies <- data.table::rbindlist(c(
    list(flies),
    lapply(bad, function(r) unlinked(r, if (r %in% duplicates$row) paste(row_messages(errors, r), duplicate_message(r)) else row_messages(errors, r))),
    lapply(duplicate, function(r) unlinked(r, duplicate_message(r))),
    list(unlinked(not_found, not_found_message(not_found)))
  ), use.names = TRUE)

  # warnings about some rows are shown next to their flies, which can still be loaded
  warnings <- found[level == "warning" & lengths(row_ids) > 0]
  for (r in intersect(unlist(warnings$row_ids), flies[status != "error", fsl_row])) {
    flies[fsl_row == r & status != "error", `:=`(status = "warning", message = row_messages(warnings, r))]
  }
  flies[, fsl_row := file_rows[fsl_row]]
  data.table::setorderv(flies, c("fsl_row", "region_id"), na.last = TRUE)

  usable <- if (!is.null(linked)) linked[as.character(id) %in% flies[status != "error", id]]
  if (is.null(usable) || nrow(usable) == 0) {
    return(list(problems = found_in_file, monitor = monitor, flies = flies, note = note, no_snapshots = no_snapshots,
                damaged = damaged, duplicates = duplicates, same_fly = same_fly,
                title = "None of the flies in the metadata can be loaded: the reason is given for each row"))
  }
  list(problems = found_in_file, monitor = monitor, linked = usable, flies = flies, note = note, no_snapshots = no_snapshots,
       damaged = damaged, duplicates = duplicates, same_fly = same_fly)
}

#' Load and score the flies of a linked metadata (see link_dataset)
#' @param linked the linked metadata of the flies to load
#' @param sd_nights number of normal nights to keep before the first SD night (see align_sd_nights); NULL or NA
#' does not align the recordings. DAM data is never aligned
#' @param window time window (see time_window; NULL or NA: all the data), in hours since ZT0, after the alignment if
#' any. Only its rows are read from the .db files (see load_ethoscope_data); DAM data is cut once loaded
#' @return list with data (behavr table, with the attribute fsl_time_window if windowed), window (NULL if none),
#' not_loaded (ids of the flies that had too little data to be scored, or none in the window),
#' lost (ids of the flies without data after the alignment), alignment (see align_sd_nights; NULL if not aligned),
#' warnings (character), damaged (the .db files that could not be read, see damaged_files), left_out (id and reason of
#' their flies, which are not in not_loaded) and, for DAM data, availability (see dam_availability)
#' @noRd
load_linked <- function(linked, monitor, params, sd_nights = NULL, progress_file = NULL, window = NULL) {
  linked <- data.table::copy(linked)
  if (is_full_window(window)) window <- NULL
  # the metadata row is only needed to show the flies in the Load tab
  if ("fsl_row" %in% names(linked)) linked[, fsl_row := NULL]
  # the window and the scoring settings are kept with the data (and the sessions)
  finish <- function(dt) {
    data.table::setattr(dt, "fsl_scoring", scoring_settings(params))
    if (!is.null(window)) data.table::setattr(dt, "fsl_time_window", window)
    dt
  }
  if (identical(monitor, "dam")) {
    report_progress(progress_file, "Loading DAM data", value = 0.5)
    dt <- crop_time_window(load_dam_data(linked, params), window)
    if (nrow(dt) == 0) stop(sprintf("no data in the time window (%s)", time_window_label(window)))
    return(list(data = finish(dt), window = window, not_loaded = setdiff(as.character(linked$id), as.character(behavr::meta(dt)$id)),
                availability = dam_availability(dt)))
  }
  aligned <- !is_empty_nights(sd_nights)
  # with a window and the alignment, the shift of each fly is known before reading (from the SD schedules), so that the
  # window is read where it will be once aligned; the alignment then uses the same shifts
  alignment <- if (aligned && !is.null(window)) sd_alignment(linked, sd_nights)
  shift <- if (!is.null(alignment)) alignment$shift_days[match(as.character(linked$id), alignment$id)] else 0
  dt <- load_ethoscope_data(linked, params, progress_file, window = window, shift_days = shift)
  reasons <- attr(dt, "fsl_damaged")
  data.table::setattr(dt, "fsl_damaged", NULL)
  damaged <- damaged_files(linked, reasons)
  in_damaged <- fly_dbfile(linked) %in% names(reasons)
  left_out <- data.table::data.table(id = as.character(linked$id)[in_damaged], reason = unname(reasons[fly_dbfile(linked)[in_damaged]]))
  out <- list(damaged = damaged, left_out = left_out, window = window)
  if (nrow(damaged) > 0) message(damaged_log(damaged))
  if (!aligned) {
    problems <- unique(sd_alignment(behavr::meta(dt), NA)[grepl("cannot be read", problem), .(dbfile, problem)])
    if (nrow(problems) > 0) {
      out$warnings <- paste0("Loaded as if it had no SD: ", paste0(basename(problems$dbfile), ", ", problems$problem, collapse = "; "), ".")
    }
  } else {
    report_progress(progress_file, "Aligning the recordings on the SD", value = 1)
    dt <- align_sd_nights(dt, sd_nights, alignment)
    out$alignment <- attr(dt, "sd_alignment")
    out$lost <- attr(dt, "sd_lost")
    out$warnings <- alignment_warnings(out$alignment)
    if (nrow(dt) == 0) stop("no data is left after aligning the recordings on the SD")
    data.table::setattr(dt, "sd_alignment", NULL)
    data.table::setattr(dt, "sd_lost", NULL)
  }
  # the margin read around the window, to score its edges, is dropped
  if (!is.null(window)) {
    dt <- crop_time_window(dt, window)
    if (nrow(dt) == 0) stop(sprintf("no data in the time window (%s)", time_window_label(window)))
    # a fly with data in the window is not lost by the alignment
    out$lost <- setdiff(out$lost, as.character(behavr::meta(dt)$id))
  }
  out$data <- finish(dt)
  out$not_loaded <- setdiff(as.character(linked$id), c(as.character(behavr::meta(dt)$id), left_out$id, out$lost))
  out
}

#' The movement settings of a scoring (since 3.16.0): whether the movement columns were computed and, if so, the midline
#' margin
#' @param params scoring parameters (see scoringParamsServer and with_movement_settings)
#' @return list(movement_columns, midline_margin): the margin is NA without the movement columns
#' @noRd
scoring_settings <- function(params) {
  on <- isTRUE(params$movement_columns)
  list(movement_columns = on, midline_margin = if (on) params$midline_margin %||% DEFAULT_MIDLINE_MARGIN else NA_real_)
}

#' The movement settings a dataset was scored with: those kept with it since 3.16.0, otherwise from its columns (the
#' sessions of 3.14.0 and 3.15.0 have them, with the default margin)
#' @noRd
data_scoring_settings <- function(data) {
  s <- attr(data, "fsl_scoring")
  if (is.list(s) && !is.null(s$movement_columns)) return(s)
  on <- !is.null(data) && any(c("sum_distance", "midline_crosses") %in% names(data))
  list(movement_columns = on, midline_margin = if (on) DEFAULT_MIDLINE_MARGIN else NA_real_)
}

#' Scoring parameters with the movement settings of the Load tab (since 3.16.0)
#'
#' The movement columns are asked for only when the switch is on, and the midline margin applies only then: with the
#' switch off the parameters are those of a scoring without them (cached apart from the scorings with them).
#' @param params scoring parameters (see scoringParamsServer)
#' @param movement_columns the switch "Compute movement columns"
#' @noRd
with_movement_settings <- function(params, movement_columns) {
  if (isTRUE(movement_columns)) {
    params$movement_columns <- TRUE
  } else {
    params$movement_columns <- NULL
    params$midline_margin <- NULL
  }
  params
}

#' Message shown for flies whose data is all before the nights kept
#' @noRd
NO_DATA_AFTER_ALIGNMENT <- "Its data ends before the normal nights kept before the SD: no data is left after aligning it on the SD."

#' The table of flies after loading some of them
#' @param flies table of flies (see link_dataset)
#' @param result result of load_linked, or NULL if nothing was loaded
#' @return the same table, with status loaded for the flies loaded, and an error for those that could not be scored
#' @noRd
flies_after_load <- function(flies, result) {
  flies <- data.table::copy(flies)
  if (is.null(result)) return(flies)
  loaded <- as.character(behavr::meta(result$data)$id)
  flies[id %in% loaded, status := "loaded"]
  too_little <- if (is_full_window(result$window)) TOO_LITTLE_DATA else sprintf(TOO_LITTLE_DATA_WINDOW, time_window_label(result$window))
  flies[id %in% result$not_loaded, `:=`(status = "error", message = too_little)]
  d <- result$left_out
  if (!is.null(d) && nrow(d) > 0) flies[d, on = "id", `:=`(status = "error", message = damaged_message(i.reason))]
  # still selectable: it can be loaded with another number of nights
  flies[id %in% result$lost, `:=`(status = "warning", message = NO_DATA_AFTER_ALIGNMENT)]
  a <- result$availability
  if (!is.null(a) && nrow(a) > 0) {
    flies[a, on = "id", `:=`(from = i.from, to = i.to, rows = as.numeric(i.rows), fps = i.fps)]
  }
  flies
}

#' Link and load every fly of one or more metadata files (link_dataset, then load_linked)
#' @return list with problems, flies (see link_dataset), data (the scored behavr table, or NULL if
#' nothing could be loaded), note and title (why nothing was loaded)
#' @noRd
load_dataset <- function(metadata_paths, source, remote_dir, result_dir, result_dir_dam, params, progress_file = NULL, batches = NULL, sd_nights = NULL,
                         window = NULL) {
  l <- link_dataset(metadata_paths, source, remote_dir, result_dir, result_dir_dam, progress_file, batches)
  if (is.null(l$linked)) return(l)
  r <- load_linked(l$linked, l$monitor, params, sd_nights, progress_file, window = window)
  list(problems = l$problems, flies = flies_after_load(l$flies, r), data = r$data, note = l$note, window = r$window, alignment = r$alignment)
}

# Load tab ----

#' The table of flies, with a checkbox to select each fly that can be loaded
#' @param flies table of flies (see link_dataset and flies_after_load)
#' @param selected ids of the flies selected
#' @param input_id,token the selection is sent by my_javascript.js to the input input_id as list(token, ids)
#' @noRd
flies_table <- function(flies, selected, input_id, token) {
  time <- function(x) if (is.na(x)) "" else format(x, "%Y-%m-%d %H:%M")
  status_cell <- function(f) {
    switch(
      f$status,
      ok = tags$td(class = "fsl-status", tags$span(class = "text-muted", "Ready")),
      loaded = tags$td(class = "fsl-status", tags$span(class = "label label-success", "Loaded"),
                       if (nzchar(f$message)) tags$span(class = "fsl-warning-text", f$message)),
      warning = tags$td(class = "fsl-status fsl-warning-text", icon("exclamation-triangle"), f$message),
      error = tags$td(class = "fsl-status fsl-error-text", icon("times-circle"), f$message)
    )
  }
  tags$table(
    id = input_id, class = "table table-striped table-condensed fsl-flies",
    `data-input` = input_id, `data-token` = token,
    tags$thead(tags$tr(
      tags$th(""), tags$th("Row"), tags$th("Machine"), tags$th("ROI"), tags$th("Fly"), tags$th("From"), tags$th("To"),
      tags$th("Hours"), tags$th("Rows"), tags$th("Average frames per second (rows / (hours * 3600))"), tags$th("Status")
    )),
    tags$tbody(lapply(seq_len(nrow(flies)), function(i) {
      f <- flies[i]
      usable <- f$status != "error"
      hours <- as.numeric(difftime(f$to, f$from, units = "hours"))
      tags$tr(
        class = if (!usable) "fsl-fly-error",
        tags$td(if (usable) tags$input(
          type = "checkbox", class = "fsl-fly-select", value = f$id,
          checked = if (f$id %in% selected) NA, `aria-label` = paste("Load", f$id)
        )),
        tags$td(f$fsl_row + 1), tags$td(f$machine), tags$td(if (!is.na(f$region_id)) f$region_id),
        tags$td(if (!is.na(f$id)) tags$small(f$id)),
        tags$td(class = "fsl-nowrap", time(f$from)), tags$td(class = "fsl-nowrap", time(f$to)),
        tags$td(if (!is.na(hours)) format(round(hours, 1), nsmall = 1)),
        tags$td(if (!is.na(f$rows)) format(f$rows, big.mark = ",")),
        tags$td(if (!is.na(f$fps)) signif(f$fps, 3)),
        status_cell(f)
      )
    }))
  )
}

loadDataUI <- function(id) {
  ns <- NS(id)
  fluidRow(
    column(
      width = 6,
      shinydashboard::box(
        width = NULL, title = "Load ethoscope data", status = "primary", solidHeader = TRUE,
        fileInput(
          ns("metadata"), label = "Metadata (.csv)", multiple = TRUE,
          accept = c("text/csv", "text/comma-separated-values,text/plain", ".csv")
        ),
        uiOutput(ns("source_info")),
        radioButtons(ns("source"), label = "Ethoscope data", inline = TRUE,
                     choices = c("On this computer" = "local", "Remote (download what is needed)" = "remote"),
                     selected = "remote"),
        conditionalPanel(
          condition = sprintf("input['%s'] == 'remote'", ns("source")),
          textInput(ns("remote_dir"), label = "Remote ethoscope database (with an index.txt)", value = "")
        ),
        textInput(ns("result_dir"), label = "Ethoscope result folder (on this computer)", value = ""),
        textInput(ns("result_dir_dam"), label = "DAM result folder", value = ""),
        uiOutput(ns("batches_ui")),
        numericInput(ns("sd_nights"), label = "Normal nights to keep before the first SD night (optional)",
                     value = NA, min = 0, step = 1),
        helpText("Lines up the SD night of recordings with a different number of normal nights before it. With 1, a recording with",
                 "two normal nights loses its first day, up to ZT24, and the SD starts in the second night of all of them.",
                 "Recordings without SD (controls) follow the SD recordings of the same date. Empty: nothing is changed.",
                 "Used when the flies are loaded."),
        div(
          class = "fsl-time-window",
          tags$label(class = "control-label", "Time window (ZT hours, optional)"),
          div(
            class = "fsl-time-window-inputs",
            numericInput(ns("window_from"), label = "From ZT (h)", value = NA, min = 0, step = 1),
            numericInput(ns("window_to"), label = "To ZT (h)", value = NA, min = 0, step = 1)
          )
        ),
        helpText("Loads only the hours from ZT From to ZT To of each fly (e.g. 0 and 72: the first 3 days): the rest is not read",
                 "from the .db files, so loading needs less memory. ZT is that of the reference_hour of each fly, after the",
                 "alignment on the SD if any. A row at exactly To is left out. Empty: from the start, or to the end.",
                 "Used when the flies are loaded; kept in the sessions."),
        div(
          class = "fsl-movement-switch",
          shinyWidgets::materialSwitch(ns("movement_columns"), label = "Compute movement columns", value = FALSE,
                                       status = "primary", right = TRUE),
          tags$span(
            class = "fsl-help-tip", icon("question-circle"), tabindex = "0",
            title = paste(
              "Off (default): sleep is scored without these columns, which is lighter (smaller cache).",
              "On: each scored window also gets max_distance, sum_distance (distance moved), n_points (frames) and",
              "midline_crosses (with the Midline margin of the Scoring parameters), in Sleep (scored), Sleep (binned),",
              "the Sleep analysis plot and its filters. moving and max_velocity are there either way (scoring uses them).",
              "Changing it scores the loaded flies again."
            )
          )
        ),
        div(
          class = "fsl-link-buttons",
          actionButton(ns("link"), label = "Link", icon = icon("link"), class = "btn-primary"),
          actionButton(ns("link_load"), label = "Link & load", icon = icon("play"), class = "btn-primary",
                       title = "Link the metadata, then load every fly that can be loaded"),
          # enabled while linking or loading runs (see the server)
          actionButton(ns("stop"), label = "Stop", icon = icon("stop"), class = "btn-danger", disabled = "disabled",
                       title = "Stop the linking or loading that is running")
        ),
        helpText("Link finds the recording of every fly (and downloads it, if Remote) and lists the flies below. ",
                 "Link & load also loads all of them in one go. Stop ends the linking or loading that is running;",
                 "the data loaded before stays.")
      )
    ),
    column(
      width = 6,
      shinydashboard::box(
        width = NULL, title = "How to load data",
        tags$ol(
          tags$li("Upload a metadata .csv with one row per fly. For ethoscopes, it needs the columns",
                  tags$code("machine_name"), ",", tags$code("date"), ",", tags$code("region_id"), "and",
                  tags$code("reference_hour"), "; for DAM monitors,", tags$code("file"), ",",
                  tags$code("start_datetime"), ",", tags$code("stop_datetime"), "and", tags$code("region_id"), ".",
                  "Users with access to the metadata library (sign in from the Account menu) can instead select flies",
                  "from the metadata sheets kept on the server, in the My metadata library box below."),
          tags$li("If the metadata has several batches of flies (recordings started on different dates), ",
                  "untick the batches you don't want to link."),
          tags$li("Press Link. The metadata is checked and the flies are listed below, with the data available for each. ",
                  "Flies that cannot be loaded say why."),
          tags$li("Untick the flies you don't want, adjust the scoring parameters in the top bar if needed, ",
                  "and press Load selected flies. Or press Link & load to link and load all of them in one click.")
        ),
        tags$p("See the", actionLink(ns("go_help"), "Help"), "tab for details on every column and parameter.")
      )
    ),
    column(width = 12, libraryUI(ns("library"))),
    column(width = 12, uiOutput(ns("report"))),
    column(width = 12, uiOutput(ns("flies_ui"))),
    column(width = 12, uiOutput(ns("alignment_ui")))
  )
}

#' @param reload reactive, the reload button in the header
#' @param params reactive list of scoring parameters
#' @param user reactive, the username (NULL if not signed in), for the metadata library
#' @return list with dataset (reactiveValues with data, name, time, query), result_dir, result_dir_dam,
#' selected_ids (the ids of the flies loaded, if only some of the flies were selected; NULL otherwise)
#' restore_selection (function(query) showing a selection in the metadata library) and use_session (function(session_name,
#' data, name, query) making the flies of a saved session opened the metadata to link and reload)
#' @noRd
loadDataServer <- function(id, reload, params, parent_session, user = reactive(NULL)) {
  moduleServer(
    id,
    function(input, output, session) {

      output_rv <- dataset_rv()
      # the scoring parameters with the switch of the movement columns (see with_movement_settings)
      used_params <- reactive(with_movement_settings(params(), input$movement_columns))
      problems <- reactiveVal(NULL)
      # result of link_dataset, with the name of the metadata
      linked <- reactiveVal(NULL)
      # result of load_linked
      loaded <- reactiveVal(NULL)
      selected <- reactiveVal(character(0))
      # the selection sent by the browser is ignored if it belongs to a table of a previous link
      token <- reactiveVal(0)
      busy <- reactiveVal(FALSE)
      # new scoring parameters arrived while loading: score the flies again once loaded
      rescore <- reactiveVal(FALSE)

      updateTextInput(session, "result_dir", value = fslretho_conf()$scopr$folders$results$path)
      updateTextInput(session, "result_dir_dam", value = fslretho_conf()$damr$folders$results$path)
      updateTextInput(session, "remote_dir", value = fslretho_conf()$remote_results$path)
      observeEvent(input$go_help, shinydashboard::updateTabItems(parent_session, "tabs", "help"))

      usable_ids <- function(l) if (is.null(l)) character(0) else l$flies[status != "error", id]

      clear <- function() {
        linked(NULL)
        loaded(NULL)
        problems(NULL)
      }
      # The metadata to link (and to reload): list(paths, name, query, kind, label), from the last source of data:
      # the file uploaded, the metadata library or a saved session opened (query: the selection of the library, see
      # library.R; kind: file, library or session; label: what the reload button loads)
      metadata_source <- reactiveVal(NULL)
      # the time window of the inputs (see time_window); NULL if not valid
      window <- reactive({
        if (nzchar(time_window_problem(input$window_from, input$window_to))) return(NULL)
        w <- time_window(input$window_from, input$window_to)
        if (is_full_window(w)) NULL else w
      })
      library <- libraryServer("library", user, busy, load_window = window)
      observeEvent(input$metadata, {
        metadata_source(list(paths = input$metadata$datapath, name = input$metadata$name[1], query = NULL, kind = "file",
                             label = sprintf("the metadata file %s", input$metadata$name[1])))
      })
      observeEvent(library$chosen(), {
        chosen <- library$chosen()
        metadata_source(list(paths = chosen$path, name = chosen$name, query = chosen$query, kind = "library",
                             label = sprintf("the selection of my metadata library (%s)", describe_selection(chosen$query))))
        clear()
        # every batch of the selection (its dates are chosen in the library)
        selected_batches(names(batches()))
        if (chosen$load) {
          run_link(then_load = TRUE)
        } else {
          showNotification("The flies selected are the metadata now: press Link (or Link & load) above.", type = "message")
        }
      })
      # signing out forgets a selection of the library
      observeEvent(user(), ignoreInit = TRUE, ignoreNULL = FALSE, {
        if (identical(metadata_source()$kind, "library") && !library$access()) {
          metadata_source(NULL)
          clear()
        }
      })
      # A saved session opened: its flies are the metadata now, so that reload (and Link) loads them again,
      # instead of the metadata used before it. The file uploaded before is no longer shown as in use
      use_session <- function(session_name, data, name, query = NULL) isolate({
        m <- session_metadata(data)
        path <- NULL
        if (!is.null(m$metadata)) {
          path <- file.path(tempdir(), sprintf("session_%s.csv", clean_name(session_name)))
          data.table::fwrite(m$metadata, path)
        }
        clear()
        metadata_source(list(paths = path, name = name, query = query, kind = "session", session = session_name,
                             label = sprintf("the flies of the session %s", session_name), problem = m$problem))
        session$sendCustomMessage("fsl-clear-file-input", session$ns("metadata"))
        # the nights to keep it was aligned with (empty if not aligned), used by reload unless changed
        nights <- session_nights(data)
        updateNumericInput(session, "sd_nights", value = if (is.na(nights)) "" else nights)
        # and the movement settings it was scored with (since 3.16.0), used by reload unless changed
        settings <- data_scoring_settings(data)
        shinyWidgets::updateMaterialSwitch(session, "movement_columns", value = isTRUE(settings$movement_columns))
        # and the time window it was loaded with (3.18.0; empty: all the data), used by reload unless changed
        w <- data_time_window(data)
        for (end in c("from", "to")) {
          value <- if (is.null(w) || is.na(w[[end]])) "" else w[[end]]
          updateNumericInput(session, paste0("window_", end), value = value)
        }
        if (isTRUE(settings$movement_columns) && !is.null(parent_session)) {
          updateNumericInput(parent_session, "scoring-midline_margin", value = settings$midline_margin)
        }
      })
      # what the reload button (top bar) loads, in its tooltip
      observe({
        s <- metadata_source()
        title <- if (is.null(s)) {
          "Reload: nothing to reload yet (upload a metadata file, use my metadata library or open a session)"
        } else {
          sprintf("Reload: link again and load %s", s$label %||% "the current metadata")
        }
        session$sendCustomMessage("fsl-reload-title", title)
      })
      output$source_info <- renderUI({
        s <- metadata_source()
        if (identical(s$kind, "session")) {
          if (is.null(s$paths)) {
            return(helpText(icon("exclamation-triangle"), sprintf("Metadata: session %s, which cannot be linked again: %s.", s$session, s$problem)))
          }
          return(helpText(icon("folder-open"), sprintf(
            "Metadata: the %d flies of the session %s. Reload (top bar) or Link loads them again.", nrow(read_metadata(s$paths)), s$session
          )))
        }
        if (is.null(s) || is.null(s$query)) return(NULL)
        helpText(icon("table"), sprintf("Metadata: %d flies from my metadata library (%s).",
                                       nrow(read_metadata(s$paths)), describe_selection(s$query)))
      })

      # a new metadata (or data source) makes the list of flies out of date
      # (a selection of the library clears it when chosen, above)
      observeEvent(list(input$metadata, input$source), ignoreInit = TRUE, clear())

      metadata_read <- reactive({
        req(metadata_source())
        tryCatch(read_metadata(metadata_source()$paths), error = function(e) NULL)
      })
      # Batches of flies: the dates in the metadata (see metadata_batches) in YYYY-MM-DD format, with the
      # number of rows of each, oldest first. NULL if the metadata cannot be read or has no such dates
      batches <- reactive({
        m <- metadata_read()
        if (is.null(m)) return(NULL)
        b <- metadata_batches(m)
        if (is.null(b)) return(NULL)
        b <- b[is_iso_date(b)]
        if (length(b) == 0) return(NULL)
        counts <- table(b)
        counts[order(names(counts))]
      })
      selected_batches <- reactiveVal(character(0))
      # every batch is selected when a metadata is uploaded
      observeEvent(batches(), ignoreNULL = FALSE, selected_batches(names(batches())))
      set_batches <- function(x) {
        x <- as.character(x)
        if (setequal(x, selected_batches())) return()
        selected_batches(x)
        # the list of flies is of other batches
        clear()
      }
      observeEvent(input$batches, ignoreNULL = FALSE, ignoreInit = TRUE, set_batches(input$batches))
      choose_batches <- function(x) {
        set_batches(x)
        updateCheckboxGroupInput(session, "batches", selected = x)
      }
      observeEvent(input$batches_all, choose_batches(names(batches())))
      observeEvent(input$batches_none, choose_batches(character(0)))
      observeEvent(input$batches_last, choose_batches(utils::tail(names(batches()), 1)))

      output$batches_ui <- renderUI({
        b <- batches()
        if (is.null(b)) return(NULL)
        ns <- session$ns
        tags$div(
          class = "fsl-batches",
          checkboxGroupInput(
            ns("batches"), label = "Batches of flies (date the recording started)", inline = TRUE,
            choices = stats::setNames(names(b), sprintf("%s (%d row%s)", names(b), as.integer(b), ifelse(b == 1, "", "s"))),
            selected = names(b)
          ),
          if (length(b) > 1) tags$p(
            actionLink(ns("batches_all"), "Select all"), " | ",
            actionLink(ns("batches_none"), "Deselect all"), " | ",
            actionLink(ns("batches_last"), "Only the last batch")
          ),
          {
            m <- metadata_read()
            left_out <- setdiff(seq_len(nrow(m)), select_batch_rows(m))
            if (length(left_out) > 0) helpText(sprintf(
              "%d row(s) with a date not in YYYY-MM-DD format are left out (row %s).",
              length(left_out), format_rows(left_out)
            ))
          }
        )
      })

      # the batches to link: NULL for all of them (or when the metadata has no batches), character(0) for none
      batches_to_link <- function() isolate({
        b <- batches()
        if (is.null(b) || all(names(b) %in% selected_batches())) return(NULL)
        intersect(selected_batches(), names(b))
      })

      # the linking or loading running: running$task is list(stop = function that stops it (see in_process),
      # what = "Linking" or "Loading")
      running <- new.env()
      start <- function() {
        if (busy()) {
          showNotification("Your data is still being linked or loaded; the new request is ignored.", type = "warning")
          return(FALSE)
        }
        busy(TRUE)
        TRUE
      }
      # the Stop buttons of the Load tab and of the metadata library box: enabled together, and both stop the same task
      observeEvent(busy(), {
        for (id in c("stop", "library-stop")) session$sendCustomMessage("fsl-disable", list(id = session$ns(id), disabled = !busy()))
      })
      observeEvent(input$stop, stop_running())
      observeEvent(library$stop(), stop_running())
      stop_running <- function() {
        task <- running$task
        running$task <- NULL
        if (!isTRUE(busy()) || is.null(task$stop) || !task$stop()) {
          showNotification("Nothing to stop: no linking or loading is running.", type = "message")
          return()
        }
        busy(FALSE)
        rescore(FALSE)
        # the dataset of the app is only replaced once a load is complete: that of before stays
        showNotification(sprintf("%s stopped. The data loaded before, if any, is still the one in use.", task$what),
                         type = "warning", duration = 10, id = "fsl_stopped")
      }

      #' @param keep_selection keep the flies that were not selected unselected (reload)
      #' @param then_load load the selected flies once linked
      run_link <- function(keep_selection = FALSE, then_load = FALSE) isolate({
        # evaluated now: then_load usually depends on loaded(), which is reset once linked
        force(keep_selection)
        force(then_load)
        src <- metadata_source()
        if (is.null(src)) {
          showNotification("Upload a metadata file first.", type = "warning")
          return()
        }
        to_link <- batches_to_link()
        if (identical(to_link, character(0))) {
          showNotification("Select at least one batch of flies.", type = "warning")
          return()
        }
        if (!start()) return()
        unselected <- if (keep_selection) setdiff(usable_ids(linked()), selected()) else character(0)
        name <- src$name
        problems(NULL)
        running$task <- list(what = "Linking", stop = in_background(
          "link_dataset",
          list(
            metadata_paths = src$paths, source = input$source, remote_dir = input$remote_dir,
            result_dir = input$result_dir, result_dir_dam = input$result_dir_dam, batches = to_link
          ),
          context = "linking the metadata", progress = TRUE, cancellable = TRUE,
          on_failed = function() busy(FALSE),
          on_done = function(res) {
            busy(FALSE)
            problems(res$problems)
            if (!is.null(res$note)) showNotification(res$note, type = "message", duration = 10)
            # one warning with all the recordings, which replaces those of the previous link and load
            removeNotification("fsl_no_snapshots")
            removeNotification("fsl_damaged_load")
            warning <- recordings_warning(res$damaged, res$no_snapshots)
            if (!is.null(warning)) {
              message(recordings_log(res$damaged, res$no_snapshots))
              showNotification(warning, type = "warning", duration = NULL, id = "fsl_no_snapshots")
            }
            # rows of a fly described twice: the one started latest is used, the others are listed (3.17.4)
            removeNotification("fsl_duplicates")
            if (!is.null(res$duplicates) && nrow(res$duplicates) > 0) {
              message(sprintf("Metadata rows left out for another row of the same fly: %s",
                              paste(sprintf("%s %s ROI %s %s (kept: %s; %s)", res$duplicates$label, res$duplicates$machine_name,
                                            res$duplicates$region_id, res$duplicates$date, res$duplicates$kept_label,
                                            res$duplicates$reason), collapse = " | ")))
              showNotification(duplicates_message(res$duplicates), type = "warning", duration = NULL, id = "fsl_duplicates")
            }
            # the same fly in several flyhostel experiments: loaded once (3.17.4)
            removeNotification("fsl_flyhostel")
            if (!is.null(res$same_fly) && nrow(res$same_fly) > 0) {
              message(sprintf("Flies in several flyhostel experiments, loaded once: %s",
                              paste(sprintf("%s ROI %s %s (flyhostel_date %s; %s)", res$same_fly$machine_name, res$same_fly$region_id,
                                            res$same_fly$date, res$same_fly$flyhostel_date, res$same_fly$rows), collapse = " | ")))
              showNotification(flyhostel_message(res$same_fly), type = "message", duration = NULL, id = "fsl_flyhostel")
            }
            loaded(NULL)
            if (nrow(res$flies) == 0) {
              linked(NULL)
              show_problems_modal(res$problems, res$title)
              return()
            }
            res$name <- name
            res$query <- src$query
            token(isolate(token()) + 1)
            selected(setdiff(usable_ids(res), unselected))
            linked(res)
            if (is.null(res$linked)) {
              showNotification(res$title, type = "error", duration = NULL)
              return()
            }
            n_error <- sum(res$flies$status == "error")
            showNotification(
              sprintf("%d flies linked%s", length(usable_ids(res)),
                      if (n_error > 0) sprintf("; %d row(s) cannot be loaded (see the table)", n_error) else ""),
              type = if (n_error > 0) "warning" else "message"
            )
            if (then_load) run_load()
          }
        ))
      })

      run_load <- function() isolate({
        l <- linked()
        if (is.null(l) || is.null(l$linked)) {
          showNotification("Press Link first: there are no flies to load.", type = "warning")
          return()
        }
        ids <- intersect(selected(), usable_ids(l))
        if (length(ids) == 0) {
          showNotification("Select at least one fly to load.", type = "warning")
          return()
        }
        sd_nights <- input$sd_nights
        if (!valid_nights(sd_nights)) {
          showNotification("The normal nights to keep before the SD must be a whole number (0, 1, 2...), or empty.", type = "error")
          return()
        }
        window_problem <- time_window_problem(input$window_from, input$window_to)
        if (nzchar(window_problem)) {
          showNotification(window_problem, type = "error")
          return()
        }
        if (!start()) return()
        rescore(FALSE)
        running$task <- list(what = "Loading", stop = in_background(
          "load_linked",
          list(linked = l$linked[as.character(id) %in% ids], monitor = l$monitor, params = used_params(), sd_nights = sd_nights,
               window = window()),
          context = "loading the data", progress = TRUE, cancellable = TRUE,
          on_failed = function() {
            busy(FALSE)
            rescore_if_needed()
          },
          on_done = function(res) {
            busy(FALSE)
            loaded(res)
            # flies that could not be scored, or whose file could not be read, lose their checkbox
            selected(setdiff(isolate(selected()), c(res$not_loaded, res$left_out$id)))
            removeNotification("fsl_damaged_load")
            if (!is.null(res$damaged) && nrow(res$damaged) > 0) {
              showNotification(recordings_warning(res$damaged), type = "warning", duration = NULL, id = "fsl_damaged_load")
            }
            n <- nrow(behavr::meta(res$data))
            in_window <- if (is.null(res$window)) "" else sprintf(" (time window %s)", time_window_label(res$window))
            if (length(res$not_loaded) > 0) {
              showNotification(sprintf("Loaded %d flies%s; %d had too little data to be scored%s (see the table)", n, in_window,
                                       length(res$not_loaded), if (nzchar(in_window)) " in it" else ""),
                               type = "warning", duration = NULL)
            } else {
              showNotification(sprintf("Loaded %d flies%s", n, in_window), type = "message")
            }
            for (w in res$warnings) showNotification(w, type = "warning", duration = NULL)
            set_dataset(output_rv, res$data, l$name, l$query)
            rescore_if_needed()
          }
        ))
      })

      rescore_if_needed <- function() isolate({
        if (rescore()) {
          rescore(FALSE)
          run_load()
        }
      })

      observeEvent(input$link, run_link())
      observeEvent(input$link_load, run_link(then_load = TRUE))
      observeEvent(input$load, run_load())
      # reload: link again (downloading recordings that changed) and load the same selection
      # (the last source of data: a metadata file, the metadata library or a saved session)
      observeEvent(reload(), ignoreInit = TRUE, {
        s <- metadata_source()
        if (is.null(s)) {
          showNotification("Nothing to reload: upload a metadata file, use my metadata library or open a saved session first.", type = "warning")
          return()
        }
        if (identical(s$kind, "session") && is.null(s$paths)) {
          showNotification(sprintf("The session %s cannot be reloaded: %s. Nothing was loaded.", s$session, s$problem), type = "error", duration = NULL)
          return()
        }
        # a session is loaded again as a whole
        run_link(keep_selection = TRUE, then_load = !is.null(loaded()) || identical(s$kind, "session"))
      })
      # new scoring parameters: score the loaded flies again (once the current load is done, if busy)
      observeEvent(used_params(), ignoreInit = TRUE, {
        if (is.null(linked())) return()
        # busy: a load started with the previous parameters (a link is followed by a load
        # that takes the parameters when it starts, which clears rescore)
        if (busy()) rescore(TRUE) else if (!is.null(loaded())) run_load()
      })

      observeEvent(input$selection, {
        if (identical(as.character(input$selection$token), as.character(token()))) {
          selected(as.character(unlist(input$selection$ids)))
        }
      })

      flies <- reactive({
        l <- req(linked())
        flies_after_load(l$flies, loaded())
      })

      output$flies_ui <- renderUI({
        f <- flies()
        ns <- session$ns
        sel <- isolate(selected())
        all_selected <- all(f[status != "error", id] %in% sel)
        shinydashboard::box(
          width = NULL, title = "Flies", status = "primary", solidHeader = TRUE,
          tags$div(
            class = "fsl-flies-controls",
            actionButton(ns("load"), label = "Load selected flies", icon = icon("play"), class = "btn-primary"),
            tags$button(
              type = "button", id = ns("toggle_all"), class = "btn btn-default fsl-flies-toggle",
              `data-table` = ns("selection"), if (all_selected) "Deselect all" else "Select all"
            ),
            textOutput(ns("n_selected"), inline = TRUE)
          ),
          tags$div(style = "overflow-x: auto;", flies_table(f, sel, ns("selection"), token())),
          helpText("Times are in GMT, as recorded by the ethoscopes / DAM system. From, To, Hours and Rows describe the whole",
                   "recording, also when a time window is set. Rows are the raw observations",
                   "(ethoscope frames; DAM minutes, known once loaded); the average frames per second is the number of rows divided",
                   "by the time between the first and the last one. Row is the row of the metadata file, as numbered in Excel.")
        )
      })
      output$alignment_ui <- renderUI({
        a <- req(loaded())$alignment
        if (is.null(a)) return(NULL)
        shinydashboard::box(
          width = NULL, title = sprintf("Aligned on the SD: %d normal night(s) kept before it", as.integer(a$nights_kept[1])),
          status = "primary", solidHeader = TRUE,
          tags$div(style = "overflow-x: auto;", alignment_table(a)),
          helpText("Times are shifted by whole days, so ZT and the light and dark phases do not change. The table of flies above",
                   "describes the recordings before the alignment.")
        )
      })
      output$n_selected <- renderText({
        sprintf("%d of %d flies selected", length(selected()), sum(flies()$status != "error"))
      })

      output$report <- renderUI({
        p <- req(problems())
        if (nrow(p) == 0) return(NULL)
        shinydashboard::box(width = NULL, title = "Metadata check", status = "warning", solidHeader = TRUE, problems_table(p))
      })

      list(
        dataset = output_rv,
        result_dir = reactive(input$result_dir), result_dir_dam = reactive(input$result_dir_dam),
        restore_selection = library$restore,
        use_session = use_session,
        # the metadata that Link and reload use (see metadata_source)
        source = metadata_source,
        selected_ids = reactive({
          l <- loaded()
          if (is.null(l) || is.null(linked())) return(NULL)
          ids <- as.character(behavr::meta(l$data)$id)
          if (setequal(ids, usable_ids(linked()))) NULL else ids
        })
      )
    }
  )
}
