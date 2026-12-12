context("snapshot viewer: the flies and their metadata (3.17.0)")

# a .db file as the ethoscope writes it: ROI_MAP, ROI tables (x, y in pixels from the corner of the ROI; no index) and the
# times of the snapshots
write_fly_db <- function(path, roi_rows, shots_t, roi_map = data.frame(roi_idx = 1:3, roi_value = 1:3, x = c(177, 177, 177),
                                                                      y = c(338, 392, 442), w = 392, h = 42)) {
  con <- RSQLite::dbConnect(RSQLite::SQLite(), path)
  on.exit(RSQLite::dbDisconnect(con))
  RSQLite::dbWriteTable(con, "ROI_MAP", roi_map)
  for (roi in names(roi_rows)) RSQLite::dbWriteTable(con, paste0("ROI_", roi), roi_rows[[roi]])
  RSQLite::dbWriteTable(con, "IMG_SNAPSHOTS", data.frame(id = seq_along(shots_t), t = shots_t))
  path
}
frames <- function(t, x = 100, y = 20, w = 13, h = 9) {
  n <- length(t)
  data.frame(id = seq_len(n), t = t, x = rep(x, length.out = n), y = rep(y, length.out = n), w = rep(w, length.out = n),
             h = rep(h, length.out = n))
}

test_that("the position in the frame: pixels from the ROI corner, or fractions of the ROI width (scopr)", {
  roi <- list(x = 177, y = 338, w = 392, h = 42)
  expect_equal(fly_frame_position(312, 27, roi), list(x = 489, y = 365))
  # as loaded by scopr: fractions of the width, the same place
  expect_equal(fly_frame_position(312 / 392, 27 / 392, roi, fraction = TRUE), list(x = 489, y = 365))
  # vectors
  expect_equal(fly_frame_position(c(0, 392), c(0, 42), roi), list(x = c(177, 569), y = c(338, 380)))
  expect_equal(fly_circle_radius(13, 9), 11.5)
  expect_equal(fly_circle_radius(2, 1), 8)
  expect_equal(fly_circle_radius(NA, NA), 12)
})

test_that("only the row at exactly the time of the snapshot is used, found by a search on the rowid", {
  path <- write_fly_db(tempfile(fileext = ".db"), list(
    `1` = frames(seq(1000, 600000, by = 500), x = 312, y = 27),
    # no row at the time of the snapshot (the nearest is 1 ms away)
    `2` = frames(seq(1001, 600001, by = 500)),
    # one row only
    `3` = frames(150000, x = 5, y = 6)
  ), c(150000, 1000, 600000))
  rm <- read_roi_map(path)
  f <- flies_at(path, 150000, rm)
  expect_equal(f$roi, c(1L, 3L))
  expect_equal(f$t, c(150000, 150000))
  expect_equal(f$frame_x, c(177 + 312, 177 + 5))
  expect_equal(f$frame_y, c(338 + 27, 442 + 6))
  expect_equal(f$w, c(13, 13))
  # the first and the last row of a table
  expect_equal(flies_at(path, 1000, rm)$roi, 1L)
  expect_equal(flies_at(path, 600000, rm)$roi, 1L)
  # before the first row, after the last one, between two rows: nothing
  expect_equal(nrow(flies_at(path, 999, rm)), 0)
  expect_equal(nrow(flies_at(path, 700000, rm)), 0)
  expect_equal(nrow(flies_at(path, 150250, rm)), 0)
  # an ROI of ROI_MAP without its table, an empty table
  con <- RSQLite::dbConnect(RSQLite::SQLite(), path)
  RSQLite::dbExecute(con, "DROP TABLE ROI_3")
  RSQLite::dbWriteTable(con, "ROI_2", frames(numeric(0)), overwrite = TRUE)
  RSQLite::dbDisconnect(con)
  expect_equal(flies_at(path, 150000, rm)$roi, 1L)
  # the same as a scan of the whole table, for every time of a table
  scan <- function(t) {
    con <- RSQLite::dbConnect(RSQLite::SQLite(), path); on.exit(RSQLite::dbDisconnect(con))
    nrow(RSQLite::dbGetQuery(con, "SELECT * FROM ROI_1 WHERE t = ?", params = list(t))) > 0
  }
  set.seed(1)
  for (t in c(sample(seq(1000, 600000, by = 500), 20), sample(1000:600000, 20))) {
    expect_equal(nrow(flies_at(path, t, rm)) > 0, scan(t), info = t)
  }
})

test_that("the search finds the rows of irregular tables (pauses, changes of frame rate, gaps of rowid), as a scan does", {
  set.seed(2)
  # 10 fps, a pause of an hour, 2 fps, a burst at 50 fps, and missed frames
  t <- c(seq(0, 3e6, by = 100), seq(6.6e6, 9e6, by = 500), seq(9e6 + 20, 9.5e6, by = 20))
  t <- sort(sample(t, round(length(t) * 0.9)))
  rows <- frames(t, x = seq_along(t) %% 300, y = 7)
  # rowids with gaps (deleted rows), and one time twice
  rows$id <- cumsum(sample(1:3, nrow(rows), replace = TRUE))
  rows <- rbind(rows, transform(rows[5000, ], id = rows$id[5000] + 0.5))
  rows <- rows[order(rows$id), ]
  path <- tempfile(fileext = ".db")
  con <- RSQLite::dbConnect(RSQLite::SQLite(), path)
  RSQLite::dbWriteTable(con, "ROI_MAP", data.frame(roi_idx = 1, roi_value = 1, x = 177, y = 338, w = 392, h = 42))
  RSQLite::dbExecute(con, "CREATE TABLE ROI_1 (id INTEGER PRIMARY KEY, t INT, x INT, y INT, w INT, h INT)")
  rows$id <- seq_len(nrow(rows)) * 2 + sample(0:1, nrow(rows), replace = TRUE)
  RSQLite::dbAppendTable(con, "ROI_1", rows)
  RSQLite::dbWriteTable(con, "IMG_SNAPSHOTS", data.frame(id = 1, t = 0))
  RSQLite::dbDisconnect(con)
  rm <- read_roi_map(path)
  want <- c(sample(t, 60), sample(0:9.6e6, 60), t[c(1, length(t))], rows$t[5000], 3e6 + 50, 6.6e6 - 1, -1, 1e7)
  one <- data.table::rbindlist(lapply(want, function(x) flies_at(path, x, rm)))
  expect_equal(sort(one$t), sort(unique(want[want %in% t])))
  # the x of the first row of a time
  expect_equal(one$x, rows$x[match(one$t, rows$t)])
  # all at once: the same
  expect_equal(flies_at_many(path, want, rm), one[order(one$t, one$roi)])
  expect_equal(nrow(flies_at_many(path, numeric(0), rm)), 0)
})

test_that("the .db file is only read: no index, no change, no file beside it", {
  dir <- tempfile("db")
  dir.create(dir)
  path <- write_fly_db(file.path(dir, "rec.db"), list(`1` = frames(seq(1000, 60000, by = 500))), 1000)
  before <- tools::md5sum(path)
  flies_at(path, 1000, read_roi_map(path))
  expect_equal(tools::md5sum(path), before)
  expect_equal(list.files(dir), "rec.db")
  con <- RSQLite::dbConnect(RSQLite::SQLite(), path)
  expect_equal(nrow(RSQLite::dbGetQuery(con, "SELECT * FROM sqlite_master WHERE type = 'index'")), 0)
  RSQLite::dbDisconnect(con)
})

test_that("the positions are looked up all at once only for snapshots 1/60 Hz or slower", {
  expect_true(can_preload_flies(c(0, 60000, 120000)))
  expect_true(can_preload_flies(seq(0, 3e6, by = 300000)))
  expect_false(can_preload_flies(seq(0, 600000, by = 59999)))
  expect_false(can_preload_flies(seq(0, 600000, by = 10000)))
  # the typical spacing: a few irregular gaps do not change it
  expect_true(can_preload_flies(c(0, 300000, 600000, 600500, 900000, 1200000)))
  expect_true(can_preload_flies(data.frame(t = c(0, 120000))))
  expect_true(can_preload_flies(5000))
  expect_equal(SNAPSHOT_PRELOAD_MIN_INTERVAL, 60)
})

test_that("the positions found are kept in the cache folder of the snapshots, and found again after a change of the file", {
  results <- tempfile("results")
  cache <- tempfile("cache")
  dir.create(file.path(results, "001aaa", "E_001", "2024-01-01_10-00-00"), recursive = TRUE)
  path <- write_fly_db(file.path(results, "001aaa", "E_001", "2024-01-01_10-00-00", "2024-01-01_10-00-00_001aaa.db"),
                       list(`1` = frames(seq(1000, 600000, by = 500)), `2` = frames(seq(1001, 600001, by = 500))),
                       c(1000, 301000))
  with_conf(list(folders = list(snapshots = list(path = cache))), {
    f <- cached_flies_at(path, c(1000, 301000, 1001))
    expect_equal(f$t, c(1000, 1001, 301000))
    expect_equal(f$roi, c(1L, 2L, 1L))
    file <- flies_cache_file(path)
    expect_true(file.exists(file))
    expect_true(startsWith(normalizePath(file), normalizePath(cache)))
    expect_setequal(readRDS(file)$done, c(1000, 301000, 1001))
    # found in the cache: nothing to look up, the file is not written again
    stamp <- file.info(file)$mtime
    Sys.sleep(1.1)
    expect_equal(cached_flies_at(path, c(301000, 1000))$t, c(1000, 301000))
    expect_equal(file.info(file)$mtime, stamp)
    con <- RSQLite::dbConnect(RSQLite::SQLite(), path)
    RSQLite::dbExecute(con, "DELETE FROM ROI_1")
    RSQLite::dbDisconnect(con)
    # a changed file (size, time): looked up again
    expect_equal(nrow(cached_flies_at(path, 1000)), 0)
    expect_equal(preload_snapshot_flies(path, c("1_1000.jpg", "2_301000.jpg")), 0)
  })
  expect_equal(snapshot_file_t(c("/x/12_150354.jpg", "3_1000.jpg")), c(150354, 1000))
})

test_that("the tooltip: the metadata of the loaded fly of the ROI, or not loaded; position and time", {
  dbfile <- tempfile(fileext = ".db")
  file.create(dbfile)
  meta <- data.table::data.table(id = c("a|01", "a|02"), region_id = c(1L, 2L), genotype = c("wt", "mut"), sex = "F",
                                 file_info = list(list(path = dbfile), list(path = dbfile)))
  fly <- data.table::data.table(roi = 2L, t = 150354, x = 196, y = 21, w = 13, h = 9, frame_x = 373, frame_y = 413)
  start <- as.numeric(as.POSIXct("2026-12-10 17:26:40", tz = "GMT"))
  tip <- fly_snapshot_tip(meta, dbfile, fly, start, 392)
  rows <- stats::setNames(vapply(tip, `[`, character(1), 2), vapply(tip, `[`, character(1), 1))
  # the ROI, position and time first, then the metadata (id and region_id first)
  expect_equal(names(rows)[1:8], c("ROI", "x, y (pixels in the frame)", "x, y (in the ROI, fraction of its width)", "t",
                                   "id", "region_id", "genotype", "sex"))
  expect_equal(unname(rows[c("ROI", "id", "region_id", "genotype")]), c("2", "a|02", "2", "mut"))
  expect_false("file_info" %in% names(rows))
  expect_equal(unname(rows["x, y (pixels in the frame)"]), "373, 413")
  expect_equal(unname(rows["x, y (in the ROI, fraction of its width)"]), "0.500, 0.054")
  expect_equal(unname(rows["t"]), "150.4 s since the recording started (2026-12-10 17:29:10 GMT)")
  # the simplified metadata of a dataset (file_info a path) and another recording
  meta2 <- data.table::copy(meta)[, file_info := dbfile]
  expect_equal(fly_snapshot_tip(meta2, dbfile, fly, start, 392)[[5]], c("id", "a|02"))
  expect_equal(fly_snapshot_tip(meta, "/other.db", fly, start, 392)[[2]], c("Fly", "not loaded"))
  expect_equal(fly_snapshot_tip(NULL, dbfile, fly, start, 392)[[2]], c("Fly", "not loaded"))
  expect_equal(fly_snapshot_tip(meta, dbfile, data.table::copy(fly)[, roi := 7L], start, 392)[[2]], c("Fly", "not loaded"))
})

test_that("the circles: one per fly, labelled with its ROI, hoverable only with Show metadata on hover; none for blacked-out ROIs", {
  flies <- data.table::data.table(roi = c(1L, 3L), t = 1000, x = c(312, 5), y = c(27, 6), w = c(13, NA), h = c(9, NA),
                                  frame_x = c(489, 182), frame_y = c(365, 448))
  html <- as.character(tags$svg(fly_circles(flies, banner = 40)))
  expect_equal(lengths(regmatches(html, gregexpr("<circle", html))), 2)
  expect_match(html, 'cx="489" cy="405" r="11.5"', fixed = TRUE)
  expect_match(html, 'cx="182" cy="488" r="12"', fixed = TRUE)
  expect_match(html, ">1</text>", fixed = TRUE)
  expect_match(html, ">3</text>", fixed = TRUE)
  expect_false(grepl("fsl-shot-hoverable", html))
  # nothing floats over the picture: the circles carry no text of the fly
  expect_false(grepl("data-tip", html))
  expect_match(as.character(tags$svg(fly_circles(flies, 0, hover = TRUE))), 'class="fsl-shot-fly fsl-shot-hoverable" data-roi="3"', fixed = TRUE)
  # in the snapshot shown
  jpg <- file.path(tempdir(), "7_1000.jpg")
  writeBin(as.raw(c(0xFF, 0xD8, 0xFF, 0xC0, 0x00, 0x11, 0x08, 0x03, 0xE8, 0x05, 0x00, rep(0, 20))), jpg) # 1280 x 1000
  roi_map <- data.table::data.table(roi_value = 1:3, x = 177, y = c(338, 392, 442), w = 392, h = 42)
  stim <- list(class = "RobustSleepDepriver", rois = c(1L, 3L, 5L), date_range = numeric(0), start = 0, frame_height = 960, frame_width = 1280)
  shot <- function(...) as.character(snapshot_with_rois(jpg, roi_map, stim, ...))
  expect_false(grepl("<circle", shot()))
  expect_equal(lengths(regmatches(shot(flies = flies), gregexpr("<circle", shot(flies = flies)))), 2)
  # the banner of the date (40 px) moves them down
  expect_match(shot(flies = flies), 'cy="405"', fixed = TRUE)
  expect_false(grepl("<circle", shot("no_sd", flies = flies)))
  expect_equal(lengths(regmatches(shot("sd", flies = flies), gregexpr("<circle", shot("sd", flies = flies)))), 2)
  # the panel: only with Show metadata on hover, after the picture and before the line about the stimulator
  expect_false(grepl("fsl-shot-info", shot(flies = flies)))
  tips <- list(list(c("ROI", "1"), c("Fly", "not loaded"), c("t", "1.0 s")),
               list(c("ROI", "3"), c("t", "1.0 s"), c("id", "x<y"), c("genotype", "w1118")))
  html <- shot(flies = flies, tips = tips)
  expect_true(regexpr("fsl-shot-frame", html) < regexpr("fsl-shot-info", html) && regexpr("fsl-shot-info", html) < regexpr("Stimulator:", html))
  expect_match(html, 'class="fsl-shot-fly fsl-shot-hoverable"', fixed = TRUE)
  expect_false(grepl("<circle[^>]*title|data-tip", html))
})

test_that("the panel under the snapshot: a placeholder shown first, the text of each fly in the same place", {
  flies <- data.table::data.table(roi = c(1L, 3L), t = 1000, x = c(312, 5), y = c(27, 6), w = 13, h = 9,
                                  frame_x = c(489, 182), frame_y = c(365, 448))
  meta_rows <- lapply(1:12, function(k) c(paste0("col", k), paste0("v", k)))
  tips <- list(list(c("ROI", "1"), c("Fly", "not loaded"), c("x, y (pixels in the frame)", "489, 365"), c("t", "1.0 s")),
               c(list(c("ROI", "3"), c("x, y (pixels in the frame)", "182, 448"), c("t", "1.0 s"), c("id", "x<y")), meta_rows))
  html <- as.character(fly_info_panel(flies, tips))
  # the placeholder is the visible item; one item per fly, by ROI
  expect_match(html, '<div class="fsl-shot-info-item fsl-shot-info-empty fsl-shot-info-active">Hover a fly to see its metadata</div>', fixed = TRUE)
  expect_equal(lengths(regmatches(html, gregexpr("fsl-shot-info-active", html))), 1)
  expect_match(html, '<div class="fsl-shot-info-item" data-roi="1">', fixed = TRUE)
  expect_match(html, '<div class="fsl-shot-info-item" data-roi="3">', fixed = TRUE)
  # the ROI, position and time on top; the metadata under them, in columns when many (13 here); escaped
  expect_match(html, '<div class="fsl-shot-info-head">', fixed = TRUE)
  expect_match(html, '<b>Fly:</b>\\s+not loaded')
  expect_match(html, 'fsl-shot-info-meta fsl-shot-info-cols', fixed = TRUE)
  expect_match(html, "x&lt;y", fixed = TRUE)
  expect_false(grepl("x<y", html, fixed = TRUE))
  # the ROI not loaded: no metadata part
  roi1 <- regmatches(html, regexpr('(?s)data-roi="1">.*?data-roi="3"', html, perl = TRUE))
  expect_length(roi1, 1)
  expect_false(grepl("fsl-shot-info-meta", roi1))
  # a snapshot without flies: the placeholder only
  expect_match(as.character(fly_info_panel(flies_at_empty(), list())), "Hover a fly to see its metadata", fixed = TRUE)
})

test_that("the switches: off by default", {
  ui <- as.character(snapshotViewerUI("shots"))
  for (id in c("shots-show_flies", "shots-show_metadata")) {
    input <- regmatches(ui, regexpr(sprintf('<input[^>]*id="%s"[^>]*>', id), ui))
    expect_length(input, 1)
    expect_match(input, 'type="checkbox"', fixed = TRUE)
    expect_false(grepl("checked", input, fixed = TRUE))
  }
  expect_match(ui, "Show flies", fixed = TRUE)
  expect_match(ui, "Show metadata on hover", fixed = TRUE)
})
