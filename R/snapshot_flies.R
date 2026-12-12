#' Flies in the snapshots (3.17.0): "Show flies" draws a circle around each tracked fly of the snapshot shown, and
#' "Show metadata on hover" shows the metadata of the loaded fly of that ROI
#'
#' Positions. In the ROI_n tables of a .db file, x and y are pixels from the top-left corner of the ROI (checked on the
#' high-resolution files of 2023 and 2026: x goes up to the ROI width, y up to its height), so the position in the frame is
#' x + roi_x, y + roi_y, with roi_x, roi_y the corner of the ROI in ROI_MAP. scopr gives x and y as fractions of the ROI
#' width: then it is x * roi_w + roi_x, y * roi_w + roi_y (the same place). The snapshots have the frame size of the
#' recording (METADATA frame_width x frame_height, 1280 x 960), the coordinates of ROI_MAP.
#'
#' Time. Only the rows whose t is the t of the snapshot exactly are used: the snapshot is a frame that was tracked, so
#' its time is in the ROI tables (for 99.7% of the ROIs of the snapshots of a 2026 recording). An ROI without a row at
#' that time gets no circle.
#'
#' Speed. The ROI tables have no index (and the .db files are only read: none is added). Their rows are in the order of
#' t, so the row of a time is found by an interpolation search on the rowid (one or two reads of the disk per ROI,
#' instead of reading the whole table); the times of many snapshots at once by one pass through each table. The
#' positions found are kept in the cache folder of the snapshots, next to the extracted pictures.
#' @name snapshot_flies
#' @noRd
NULL

#' Snapshots this far apart (seconds) or more: the positions of all the extracted snapshots are looked up at once after the
#' extraction (in the background); closer snapshots (faster than 1/60 Hz): only the snapshot shown, when it is shown
#' @noRd
SNAPSHOT_PRELOAD_MIN_INTERVAL <- 60

#' Position of a fly in the frame of the snapshot
#' @param x,y position as in the ROI table of the .db file (pixels from the top-left corner of the ROI), or as loaded by
#'   scopr (fractions of the ROI width) with fraction = TRUE
#' @param roi the ROI: list or one row of read_roi_map (x, y, w)
#' @return list(x, y) in pixels of the frame
#' @noRd
fly_frame_position <- function(x, y, roi, fraction = FALSE) {
  scale <- if (fraction) roi$w else 1
  list(x = roi$x + x * scale, y = roi$y + y * scale)
}

#' Radius of the circle around a fly: half its largest side (w, h of the ROI table), with a margin; a fixed size without them
#' @noRd
fly_circle_radius <- function(w = NA, h = NA) {
  size <- suppressWarnings(pmax(w, h, na.rm = TRUE))
  ifelse(is.na(size) | !is.finite(size), 12, pmax(8, size / 2 + 5))
}

#' Open a .db file read-only, without locks nor files beside it (immutable)
#' @noRd
db_read_only <- function(dbfile) {
  # as in snapshots_status: a URI, with the characters it reserves encoded
  path <- normalizePath(dbfile)
  for (special in c("%", "?", "#")) path <- gsub(special, utils::URLencode(special, reserved = TRUE), path, fixed = TRUE)
  SQLITE_OPEN_URI <- 64L
  RSQLite::dbConnect(RSQLite::SQLite(), sprintf("file:%s?immutable=1", path),
                     flags = bitwOr(RSQLite::SQLITE_RO, SQLITE_OPEN_URI), synchronous = NULL)
}

#' Rows read at a time by roi_row_at: about one disk page each side of the guess
#' @noRd
ROI_ROW_WINDOW <- 128L

#' The row of an ROI table whose t is exactly t
#'
#' The rows are in the order of t, about one per frame, so the rowid of a time is about proportional to it: the search
#' guesses the rowid from the times at both ends of the range left, reads the rows around the guess (one read of the
#' disk), and narrows the range to one side of them (interpolation search; every other step halves the range instead,
#' so it always ends). On real files it finds the row in the first or second read (a binary search needs about 22).
#' @param con connection to the .db file
#' @param table e.g. "ROI_1"
#' @param t time in ms since the recording started (as IMG_SNAPSHOTS.t)
#' @return data.frame with t, x, y and w, h if the table has them; no row if there is none at that time
#' @noRd
roi_row_at <- function(con, table, t) {
  keep <- roi_columns(con, table)
  none <- RSQLite::dbGetQuery(con, sprintf("SELECT %s FROM %s LIMIT 0", paste(keep, collapse = ", "), table))
  # the first and the last row: two queries (min(rowid), max(rowid) in one query reads the whole table)
  end_row <- function(order) {
    RSQLite::dbGetQuery(con, sprintf("SELECT rowid AS fsl_rowid, t FROM %s ORDER BY rowid %s LIMIT 1", table, order))
  }
  if (length(t) != 1 || is.na(t)) return(none)
  first <- end_row("ASC")
  last <- end_row("DESC")
  if (nrow(first) == 0 || t < first$t || t > last$t) return(none)
  lo <- first$fsl_rowid
  hi <- last$fsl_rowid
  t_lo <- first$t
  t_hi <- last$t
  rows_from <- function(rowid, n) {
    RSQLite::dbGetQuery(con, sprintf("SELECT rowid AS fsl_rowid, %s FROM %s WHERE rowid >= ? ORDER BY rowid LIMIT ?",
                                     paste(keep, collapse = ", "), table), params = list(rowid, n))
  }
  found <- function(w) {
    i <- which(w$t == t)
    if (length(i) > 0) w[i[1], keep, drop = FALSE] else none
  }
  step <- 0L
  repeat {
    step <- step + 1L
    if (hi - lo <= 2 * ROI_ROW_WINDOW) return(found(rows_from(lo, hi - lo + 1)))
    guess <- if (step %% 2L == 1L && t_hi > t_lo) lo + (t - t_lo) / (t_hi - t_lo) * (hi - lo) else lo + (hi - lo) / 2
    from <- max(lo, min(hi - 2 * ROI_ROW_WINDOW, floor(guess) - ROI_ROW_WINDOW))
    w <- rows_from(from, 2L * ROI_ROW_WINDOW + 1L)
    if (nrow(w) == 0) return(none)
    if (t >= min(w$t) && t <= max(w$t)) return(found(w))
    if (t < min(w$t)) {
      hi <- w$fsl_rowid[1] - 1
      t_hi <- min(w$t)
    } else {
      lo <- w$fsl_rowid[nrow(w)] + 1
      t_lo <- max(w$t)
    }
    if (lo > hi) return(none)
  }
}

#' The columns of an ROI table that are used: t, x, y and w, h if it has them
#' @noRd
roi_columns <- function(con, table) {
  intersect(c("t", "x", "y", "w", "h"), RSQLite::dbListFields(con, table))
}

#' One row of flies_at from the row of an ROI table
#' @noRd
fly_row <- function(r, roi) {
  pos <- fly_frame_position(r$x, r$y, roi)
  data.table::data.table(roi = roi$roi_value, t = r$t, x = r$x, y = r$y,
                         w = if ("w" %in% names(r)) r$w else NA_real_, h = if ("h" %in% names(r)) r$h else NA_real_,
                         frame_x = pos$x, frame_y = pos$y)
}

#' The flies tracked at the time of a snapshot
#' @param dbfile .db file
#' @param t time of the snapshot in ms since the recording started (IMG_SNAPSHOTS.t); several times: see flies_at_many
#' @param roi_map see read_roi_map
#' @return data.table with roi, t, x, y (as in the .db file), w, h (NA if absent), frame_x, frame_y (position in the
#'   frame), one row per ROI with a row at exactly t
#' @noRd
flies_at <- function(dbfile, t, roi_map) {
  con <- db_read_only(dbfile)
  on.exit(RSQLite::dbDisconnect(con))
  tables <- RSQLite::dbListTables(con)
  rows <- lapply(seq_len(nrow(roi_map)), function(i) {
    roi <- roi_map[i]
    table <- paste0("ROI_", roi$roi_value)
    if (!table %in% tables) return(NULL)
    r <- roi_row_at(con, table, t)
    if (nrow(r) == 0) return(NULL)
    fly_row(r, roi)
  })
  out <- data.table::rbindlist(rows)
  if (nrow(out) == 0) out <- flies_at_empty()
  out
}

#' The flies tracked at the times of many snapshots: one pass through each ROI table (reading it in the order it is on
#' the disk is faster than looking up each time once there are more than a few dozen)
#' @noRd
flies_at_many <- function(dbfile, t, roi_map) {
  t <- unique(t)
  if (length(t) == 0) return(flies_at_empty())
  con <- db_read_only(dbfile)
  on.exit(RSQLite::dbDisconnect(con))
  tables <- RSQLite::dbListTables(con)
  times <- paste(format(t, scientific = FALSE, trim = TRUE), collapse = ",")
  rows <- lapply(seq_len(nrow(roi_map)), function(i) {
    roi <- roi_map[i]
    table <- paste0("ROI_", roi$roi_value)
    if (!table %in% tables) return(NULL)
    r <- RSQLite::dbGetQuery(con, sprintf("SELECT %s FROM %s WHERE t IN (%s)",
                                          paste(roi_columns(con, table), collapse = ", "), table, times))
    if (nrow(r) == 0) return(NULL)
    # one row per time, the first, as roi_row_at
    r <- r[!duplicated(r$t), , drop = FALSE]
    fly_row(r, roi)
  })
  out <- data.table::rbindlist(rows)
  if (nrow(out) == 0) return(flies_at_empty())
  out[order(out$t, out$roi)]
}

#' Times looked up at once (flies_at_many) from this many on
#' @noRd
FLIES_SCAN_MIN_TIMES <- 50L

#' Are the snapshots of a recording far enough apart for their positions to be looked up all at once? (1/60 Hz or slower)
#' @param shots snapshots (list_snapshots), or their t in ms
#' @noRd
can_preload_flies <- function(shots) {
  t <- sort(if (is.data.frame(shots)) shots$t else shots)
  if (length(t) < 2) return(TRUE)
  stats::median(diff(t)) / 1000 >= SNAPSHOT_PRELOAD_MIN_INTERVAL
}

#' File of the positions of the flies of a recording, in the cache folder of the snapshots
#' @noRd
flies_cache_file <- function(dbfile) {
  link <- snapshot_workspace(dbfile)
  file.path(dirname(link), paste0(tools::file_path_sans_ext(basename(dbfile)), "_flies.rds"))
}

#' The positions kept for a recording: list(key, done (times looked up), flies); empty if the .db file changed since
#' @noRd
read_flies_cache <- function(dbfile) {
  key <- paste(file.info(dbfile)$size, as.numeric(file.info(dbfile)$mtime))
  file <- flies_cache_file(dbfile)
  cache <- if (file.exists(file)) tryCatch(readRDS(file), error = function(e) NULL)
  if (is.null(cache) || !identical(cache$key, key)) cache <- list(key = key, done = numeric(0), flies = flies_at_empty())
  cache
}

flies_at_empty <- function() {
  data.table::data.table(roi = integer(0), t = numeric(0), x = numeric(0), y = numeric(0), w = numeric(0), h = numeric(0),
                         frame_x = numeric(0), frame_y = numeric(0))
}

#' The flies of snapshots, from the cache or looked up (and then kept)
#' @param t times of the snapshots (ms since the recording started)
#' @return data.table as flies_at, for all the times
#' @noRd
cached_flies_at <- function(dbfile, t, roi_map = read_roi_map(dbfile)) {
  cache <- read_flies_cache(dbfile)
  todo <- setdiff(unique(t), cache$done)
  if (length(todo) > 0) {
    new <- if (length(todo) >= FLIES_SCAN_MIN_TIMES) flies_at_many(dbfile, todo, roi_map) else
      data.table::rbindlist(lapply(todo, function(x) flies_at(dbfile, x, roi_map)))
    # merged with the file as it is now: the background look-up may have written it meanwhile
    latest <- read_flies_cache(dbfile)
    if (identical(latest$key, cache$key)) cache <- latest
    todo <- setdiff(todo, cache$done)
    new <- new[new$t %in% todo]
    cache$flies <- data.table::rbindlist(list(cache$flies, new), use.names = TRUE)
    cache$done <- c(cache$done, todo)
    # written beside, then renamed: another session may read it meanwhile
    file <- flies_cache_file(dbfile)
    tmp <- paste0(file, ".", Sys.getpid(), ".tmp")
    saveRDS(cache, tmp)
    file.rename(tmp, file)
  }
  # computed outside [...]: inside it, t would be the column of the flies
  want <- unique(t)
  out <- cache$flies[cache$flies$t %in% want]
  out[order(out$t, out$roi)]
}

#' Look up the flies of extracted snapshots in the background (see SNAPSHOT_PRELOAD_MIN_INTERVAL)
#' @param files extracted snapshots, named <id>_<t in ms>.jpg
#' @return the number of positions found
#' @noRd
preload_snapshot_flies <- function(dbfile, files) {
  nrow(cached_flies_at(dbfile, snapshot_file_t(files)))
}

#' Time (ms since the recording started) of extracted snapshots, from their names <id>_<t in ms>.jpg
#' @noRd
snapshot_file_t <- function(files) {
  as.numeric(vapply(strsplit(tools::file_path_sans_ext(basename(files)), "_"), `[`, character(1), 2))
}

#' What the panel under the snapshot says of a fly hovered (Show metadata on hover): its ROI, position and time first (always seen), then the metadata of the loaded fly of
#' its ROI (or "not loaded", right after the ROI)
#' @param meta metadata of the loaded flies (behavr::meta), or NULL
#' @param dbfile .db file of the snapshot
#' @param fly one row of flies_at
#' @param start start of the recording (seconds since epoch, GMT)
#' @param roi_w width of the ROI (pixels), for the position in the ROI as a fraction of its width (as in the data)
#' @return list of c(name, value)
#' @noRd
fly_snapshot_tip <- function(meta, dbfile, fly, start, roi_w) {
  m <- NULL
  if (!is.null(meta) && nrow(meta) > 0 && "region_id" %in% names(meta)) {
    paths <- if ("file_info" %in% names(meta)) {
      vapply(meta$file_info, function(f) as.character(if (is.list(f)) f$path %||% NA_character_ else f)[1], character(1))
    } else rep(NA_character_, nrow(meta))
    m <- meta[!is.na(paths) & normalizePath(paths, mustWork = FALSE) == normalizePath(dbfile, mustWork = FALSE) &
                as.integer(meta$region_id) == as.integer(fly$roi)]
  }
  loaded <- !is.null(m) && nrow(m) > 0
  rows <- list(c("ROI", as.character(fly$roi)))
  if (!loaded) rows <- c(rows, list(c("Fly", "not loaded")))
  rows <- c(rows, list(
    c("x, y (pixels in the frame)", sprintf("%g, %g", fly$frame_x, fly$frame_y)),
    c("x, y (in the ROI, fraction of its width)", sprintf("%.3f, %.3f", fly$x / roi_w, fly$y / roi_w)),
    c("t", sprintf("%.1f s since the recording started (%s GMT)", fly$t / 1000,
                   format(as.POSIXct(start + fly$t / 1000, origin = "1970-01-01", tz = "GMT"), "%Y-%m-%d %H:%M:%S")))
  ))
  if (loaded) {
    m <- m[1]
    cols <- c(intersect(c("id", "region_id"), names(m)), setdiff(names(m), c("id", "region_id", "file_info")))
    for (col in cols) {
      v <- m[[col]]
      if (is.list(v)) next
      rows <- c(rows, list(c(col, if (is.na(v)) "" else format(v))))
    }
  }
  rows
}

#' Circles around the flies of a snapshot, for the svg of snapshot_with_rois
#' @param flies flies_at of the snapshot
#' @param banner height of the date banner above the frame (pixels)
#' @param hover TRUE with Show metadata on hover: hovering a circle shows its fly in the panel under the snapshot
#'   (fly_info_panel)
#' @noRd
fly_circles <- function(flies, banner = 0, hover = FALSE) {
  lapply(seq_len(nrow(flies)), function(i) {
    f <- flies[i]
    r <- fly_circle_radius(f$w, f$h)
    tags$g(
      class = paste(c("fsl-shot-fly", if (hover) "fsl-shot-hoverable"), collapse = " "), `data-roi` = f$roi,
      tags$circle(cx = f$frame_x, cy = f$frame_y + banner, r = r, class = "fsl-shot-circle"),
      tags$text(x = f$frame_x + r + 3, y = f$frame_y + banner - r + 4, class = "fsl-shot-label", f$roi)
    )
  })
}

#' Text shown when no fly is hovered
#' @noRd
FLY_INFO_PLACEHOLDER <- "Hover a fly to see its metadata"

#' The panel under the snapshot (Show metadata on hover): the fly hovered (its ROI, position and time, then its
#' metadata), or a short placeholder when none is
#'
#' It holds the text of every fly of the snapshot, one at a time visible, all in the same place: the panel has the height
#' of the longest, so it does not change size (and the page does not move) as the mouse goes from fly to fly.
#' @param flies the flies circled (flies_at)
#' @param tips fly_snapshot_tip of each, in the same order
#' @noRd
fly_info_panel <- function(flies, tips) {
  line <- function(r) div(title = r[2], tags$b(paste0(r[1], ":")), " ", r[2])
  items <- lapply(seq_len(nrow(flies)), function(i) {
    rows <- tips[[i]]
    head <- match("t", vapply(rows, `[`, character(1), 1))
    if (is.na(head)) head <- length(rows)
    rest <- rows[-seq_len(head)]
    div(
      class = "fsl-shot-info-item", `data-roi` = flies$roi[i],
      div(class = "fsl-shot-info-head", lapply(rows[seq_len(head)], line)),
      if (length(rest) > 0) div(class = paste(c("fsl-shot-info-meta", if (length(rest) > 10) "fsl-shot-info-cols"), collapse = " "),
                                lapply(rest, line))
    )
  })
  div(
    class = "fsl-shot-info", `aria-live` = "polite",
    div(class = "fsl-shot-info-item fsl-shot-info-empty fsl-shot-info-active", FLY_INFO_PLACEHOLDER),
    items
  )
}
