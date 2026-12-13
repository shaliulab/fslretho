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

test_that("the panel text: the ROI, asleep, position and time first, then the metadata of the loaded fly", {
  dbfile <- tempfile(fileext = ".db")
  file.create(dbfile)
  meta <- data.table::data.table(id = c("a|01", "a|02"), region_id = c(1L, 2L), genotype = c("wt", "mut"), sex = "F",
                                 file_info = list(list(path = dbfile), list(path = dbfile)))
  fly <- data.table::data.table(roi = 2L, t = 150354, x = 196, y = 21, w = 13, h = 9, frame_x = 373, frame_y = 413)
  start <- as.numeric(as.POSIXct("2026-12-10 17:26:40", tz = "GMT"))
  m <- loaded_fly_meta(meta, dbfile, 2L)
  expect_equal(m$id, "a|02")
  sleep <- list(state = "asleep", why = NULL, window = c(19740, 19750))
  tip <- fly_snapshot_tip(m, 2L, 150354, start, 392, fly = fly, sleep = sleep)
  rows <- stats::setNames(vapply(tip, `[`, character(1), 2), vapply(tip, `[`, character(1), 1))
  expect_equal(names(rows)[1:9], c("ROI", "asleep", "x, y (pixels in the frame)", "x, y (in the ROI, fraction of its width)", "t",
                                   "id", "region_id", "genotype", "sex"))
  expect_equal(unname(rows[c("ROI", "id", "region_id", "genotype")]), c("2", "a|02", "2", "mut"))
  expect_equal(unname(rows["asleep"]), "yes (scoring window from 19740 to 19750 s since ZT0)")
  expect_false("file_info" %in% names(rows))
  expect_equal(unname(rows["x, y (pixels in the frame)"]), "373, 413")
  expect_equal(unname(rows["x, y (in the ROI, fraction of its width)"]), "0.500, 0.054")
  expect_equal(unname(rows["t"]), "150.4 s since the recording started (2026-12-10 17:29:10 GMT)")
  # awake; unknown with its reason
  expect_equal(fly_asleep_text(list(state = "awake", window = c(10, 20))), "no (scoring window from 10 to 20 s since ZT0)")
  expect_equal(fly_asleep_text(list(state = "unknown", why = "the time of the snapshot is outside the data of the fly")),
               "unknown (the time of the snapshot is outside the data of the fly)")
  # an ROI without a circle at that time: its ROI and metadata, no position
  tip <- fly_snapshot_tip(m, 2L, 150354, start, 392, fly = fly[0], sleep = sleep)
  expect_equal(tip[[3]], c("x, y", "not tracked at this time (no circle)"))
  expect_equal(tip[[5]], c("id", "a|02"))
  # the simplified metadata of a dataset (file_info a path); another recording, no data, another ROI: not loaded
  meta2 <- data.table::copy(meta)[, file_info := dbfile]
  expect_equal(loaded_fly_meta(meta2, dbfile, 2L)$id, "a|02")
  expect_null(loaded_fly_meta(meta, "/other.db", 2L))
  expect_null(loaded_fly_meta(NULL, dbfile, 2L))
  expect_null(loaded_fly_meta(meta, dbfile, 7L))
  tip <- fly_snapshot_tip(NULL, 7L, 150354, start, 392, fly = NULL, sleep = list(state = "unknown", why = "fly not loaded"))
  expect_equal(tip[1:3], list(c("ROI", "7"), c("Fly", "not loaded"), c("asleep", "unknown (fly not loaded)")))
})

test_that("asleep at the time of the snapshot: the scoring window that contains it, as in Sleep (scored)", {
  # 10 s windows, then 30 s windows (an SD scoring), a gap, NA
  d <- data.table::data.table(t = c(0, 10, 20, 30, 60, 90, 120, 500, 510, 520),
                              asleep = c(FALSE, TRUE, TRUE, FALSE, TRUE, TRUE, FALSE, NA, TRUE, TRUE))
  st <- function(t) fly_sleep_state(d, t)
  expect_equal(st(0)$state, "awake")
  expect_equal(st(9.99)$state, "awake")
  expect_equal(st(10)$state, "asleep")
  expect_equal(st(15)$window, c(10, 20))
  # the 30 s windows of the SD scoring
  expect_equal(st(75)$state, "asleep")
  expect_equal(st(75)$window, c(60, 90))
  expect_equal(st(35)$window, c(30, 60))
  # a gap of the data (after 120 + 30), before the first window, after the last one: outside
  expect_equal(st(200)$state, "unknown")
  expect_match(st(200)$why, "outside the data of the fly", fixed = TRUE)
  expect_equal(st(-1)$state, "unknown")
  expect_equal(st(530)$state, "unknown")
  expect_equal(st(529.9)$state, "asleep")
  # not scored
  expect_equal(st(505)$why, "not scored at this time")
  expect_equal(fly_sleep_state(d[0], 5)$state, "unknown")
  expect_equal(fly_sleep_state(d[, .(t)], 5)$why, "no sleep scoring in the data")
})

test_that("asleep of each ROI from the loaded data: the time of the snapshot in the time of the data (ZT0, SD shift)", {
  dbfile <- tempfile(fileext = ".db")
  con <- RSQLite::dbConnect(RSQLite::SQLite(), dbfile)
  # started at 17:26:40 GMT; ZT0 at 12:00: the data time is the time since the start + 5 h 26 min 40 s = 19600 s
  RSQLite::dbWriteTable(con, "METADATA", data.frame(
    field = c("machine_id", "machine_name", "date_time", "frame_width", "frame_height", "selected_options"),
    value = c("006aaa", "ETHOSCOPE_006", as.numeric(as.POSIXct("2026-12-10 17:26:40", tz = "GMT")), 1280, 960,
              "{'interactor': {'class': <class 'ethoscope.stimulators.DefaultStimulator'>, 'kwargs': {}, 'args': ()}}")))
  RSQLite::dbDisconnect(con)
  meta <- data.table::data.table(id = c("f|01", "f|02"), region_id = c(1L, 2L), reference_hour = 12, sd_shift_days = c(0, 1),
                                 file_info = list(list(path = dbfile), list(path = dbfile)), key = "id")
  t <- seq(19600, 19600 + 600, by = 10)
  raw <- data.table::data.table(id = rep(c("f|01", "f|02"), each = length(t)), t = c(t, t - 86400),
                                asleep = c(t >= 19900, t < 19900), key = "id")
  data <- behavr::behavr(raw, meta)
  # 150.354 s after the start: 19750.354 s since ZT0, the window from 19750
  s <- snapshot_sleep_states(data, dbfile, 1:3, 150354)
  expect_equal(names(s), c("1", "2", "3"))
  expect_equal(s[["1"]]$state, "awake")
  expect_equal(s[["1"]]$window, c(19750, 19760))
  # fly 02 is aligned on the SD one day earlier: its times are 86400 s less
  expect_equal(s[["2"]]$state, "asleep")
  expect_equal(s[["2"]]$window, c(19750, 19760) - 86400)
  expect_equal(s[["3"]]$why, "fly not loaded")
  expect_equal(snapshot_sleep_states(data, dbfile, 1, 450000)[["1"]]$state, "asleep")
  expect_match(snapshot_sleep_states(data, dbfile, 1, 700000)[["1"]]$why, "outside the data", fixed = TRUE)
  expect_equal(snapshot_sleep_states(NULL, dbfile, 1, 150354)[["1"]]$why, "fly not loaded")
  # 3.17.3: the index, made once for the data and the recording, gives the same at every snapshot
  idx <- snapshot_sleep_index(data, dbfile, 1:3)
  expect_equal(idx[["1"]]$m$id, "f|01")
  expect_null(idx[["3"]]$m)
  expect_equal(idx[["2"]]$offset, 19600 - 86400)
  for (t_ms in c(150354, 450000, 700000, -5000)) expect_identical(snapshot_sleep_states_at(idx, t_ms), snapshot_sleep_states(data, dbfile, 1:3, t_ms))
})

test_that("the circles: coloured by asleep, no ROI number; every visible ROI a hover target with Show metadata on hover", {
  flies <- data.table::data.table(roi = c(1L, 3L), t = 1000, x = c(312, 5), y = c(27, 6), w = c(13, NA), h = c(9, NA),
                                  frame_x = c(489, 182), frame_y = c(365, 448), state = c("asleep", "awake"))
  html <- as.character(tags$svg(fly_circles(flies, banner = 40)))
  expect_equal(lengths(regmatches(html, gregexpr('class="fsl-shot-circle"', html))), 2)
  expect_match(html, 'cx="489" cy="405" r="11.5" class="fsl-shot-circle" fill="none" stroke="#56B4E9" stroke-width="3" style="fill:none;stroke:#56B4E9;stroke-width:3;"></circle>', fixed = TRUE)
  expect_match(html, 'cx="182" cy="488" r="12" class="fsl-shot-circle" fill="none" stroke="#E69F00" stroke-width="3" style="fill:none;stroke:#E69F00;stroke-width:3;"></circle>', fixed = TRUE)
  # 3.17.2: fill, stroke and dashes are attributes, not only in styles.css: with an older stylesheet cached by the
  # browser the circles stay outlines (the default fill of svg is black)
  expect_match(html, 'class="fsl-shot-halo" fill="none" stroke="#000000" stroke-opacity="0.65" stroke-width="6" style="fill:none;stroke:#000000;stroke-opacity:0.65;stroke-width:6;"></circle>', fixed = TRUE)
  expect_false(grepl("<circle(?![^>]*fill=\"none\")", html, perl = TRUE))
  expect_match(html, 'class="fsl-shot-fly fsl-shot-asleep" data-roi="1" data-state="asleep"', fixed = TRUE)
  # no ROI number next to them
  expect_false(grepl("<text", html))
  # without a state: unknown (grey, dashed by its class)
  html <- as.character(tags$svg(fly_circles(flies[, !"state"])))
  expect_equal(lengths(regmatches(html, gregexpr('data-state="unknown"', html))), 2)
  expect_match(html, 'stroke="#A0A0A0" stroke-width="3" stroke-dasharray="4 3"', fixed = TRUE)
  expect_match(html, 'stroke-width="6" stroke-dasharray="4 3" style="fill:none;stroke:#000000;stroke-opacity:0.65;stroke-width:6;stroke-dasharray:4 3;"', fixed = TRUE)
  expect_false(grepl("<circle(?![^>]*fill=\"none\")", html, perl = TRUE))
  # the legend too
  html <- as.character(fly_state_legend())
  expect_equal(lengths(regmatches(html, gregexpr('fill="none"', html))), 6)
  expect_equal(lengths(regmatches(html, gregexpr('style="fill:none;', html))), 6)
  expect_equal(lengths(regmatches(html, gregexpr('stroke-dasharray="4 3"', html))), 2)
  # in the snapshot shown
  jpg <- file.path(tempdir(), "7_1000.jpg")
  writeBin(as.raw(c(0xFF, 0xD8, 0xFF, 0xC0, 0x00, 0x11, 0x08, 0x03, 0xE8, 0x05, 0x00, rep(0, 20))), jpg) # 1280 x 1000
  roi_map <- data.table::data.table(roi_value = 1:3, x = 177, y = c(338, 392, 442), w = 392, h = 42)
  stim <- list(class = "RobustSleepDepriver", rois = c(1L, 3L, 5L), date_range = numeric(0), start = 0, frame_height = 960, frame_width = 1280)
  shot <- function(...) as.character(snapshot_with_rois(jpg, roi_map, stim, ...))
  count <- function(html, what) lengths(regmatches(html, gregexpr(what, html, fixed = TRUE)))
  expect_equal(count(shot(), "fsl-shot-circle"), 0)
  expect_false(grepl("fsl-shot-legend", shot()))
  expect_equal(count(shot(flies = flies), 'class="fsl-shot-circle"'), 2)
  # the legend, with Show flies
  expect_match(shot(flies = flies), "fsl-shot-legend", fixed = TRUE)
  expect_match(shot(flies = flies[0]), "fsl-shot-legend", fixed = TRUE)
  # the banner of the date (40 px) moves them down
  expect_match(shot(flies = flies), 'cy="405"', fixed = TRUE)
  expect_equal(count(shot("no_sd", flies = flies), 'class="fsl-shot-circle"'), 0)
  expect_equal(count(shot("sd", flies = flies), 'class="fsl-shot-circle"'), 2)
  # no hover targets nor panel without Show metadata on hover
  expect_false(grepl("fsl-shot-roi-hit|fsl-shot-info", shot(flies = flies)))
  tips <- stats::setNames(lapply(1:3, function(r) list(c("ROI", as.character(r)), c("t", "1.0 s"))), 1:3)
  html <- shot(flies = flies, tips = tips)
  # every ROI is a target, ROI 2 too (no circle), with its rectangle
  expect_equal(count(html, 'class="fsl-shot-roi-hit"'), 3)
  expect_match(html, paste0('x="177" y="432" width="392" height="42" class="fsl-shot-roi-hit" data-roi="2" ',
                            'fill="#ffffff" fill-opacity="0.001" stroke="none" pointer-events="all" style="fill:#ffffff;fill-opacity:0.001;pointer-events:all;"></rect>'), fixed = TRUE)
  # every svg shape is transparent or an outline without the stylesheet, except the black of blacked-out ROIs
  expect_false(grepl('<(circle|rect)(?![^>]*fill="(none|#ffffff|black)")', html, perl = TRUE))
  expect_match(html, '<div class="fsl-shot-info-item" data-roi="2">', fixed = TRUE)
  # the panel after the picture and the legend, before the line about the stimulator
  expect_true(regexpr("fsl-shot-frame", html) < regexpr("fsl-shot-legend", html) &&
                regexpr("fsl-shot-legend", html) < regexpr("fsl-shot-info", html) && regexpr("fsl-shot-info", html) < regexpr("Stimulator:", html))
  # blacked-out ROIs: not targets, not in the panel
  html <- shot("no_sd", flies = flies, tips = tips)
  expect_equal(count(html, 'class="fsl-shot-roi-hit"'), 1)
  expect_false(grepl('fsl-shot-info-item" data-roi="1"', html, fixed = TRUE))
  expect_match(html, '<div class="fsl-shot-info-item" data-roi="2">', fixed = TRUE)
})

test_that("the panel under the snapshot: a placeholder shown first, the text of each ROI in the same place", {
  meta_rows <- lapply(1:12, function(k) c(paste0("col", k), paste0("v", k)))
  tips <- list(`1` = list(c("ROI", "1"), c("Fly", "not loaded"), c("asleep", "unknown (fly not loaded)"), c("t", "1.0 s")),
               `3` = c(list(c("ROI", "3"), c("asleep", "no"), c("t", "1.0 s"), c("id", "x<y")), meta_rows))
  html <- as.character(fly_info_panel(tips))
  # the placeholder is the visible item; one item per ROI
  expect_match(html, '<div class="fsl-shot-info-item fsl-shot-info-empty fsl-shot-info-active">Hover a fly to see its metadata</div>', fixed = TRUE)
  expect_equal(lengths(regmatches(html, gregexpr("fsl-shot-info-active", html))), 1)
  expect_match(html, '<div class="fsl-shot-info-item" data-roi="1">', fixed = TRUE)
  expect_match(html, '<div class="fsl-shot-info-item" data-roi="3">', fixed = TRUE)
  # the ROI, asleep, position and time on top; the metadata under them, in columns when many (13 here); escaped
  expect_match(html, '<div class="fsl-shot-info-head">', fixed = TRUE)
  expect_match(html, '<b>asleep:</b>\\s+no')
  expect_match(html, 'fsl-shot-info-meta fsl-shot-info-cols', fixed = TRUE)
  expect_match(html, "x&lt;y", fixed = TRUE)
  expect_false(grepl("x<y", html, fixed = TRUE))
  # the ROI not loaded: no metadata part
  roi1 <- regmatches(html, regexpr('(?s)data-roi="1">.*?data-roi="3"', html, perl = TRUE))
  expect_length(roi1, 1)
  expect_false(grepl("fsl-shot-info-meta", roi1))
  # no ROI: the placeholder only
  expect_match(as.character(fly_info_panel(list())), "Hover a fly to see its metadata", fixed = TRUE)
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

test_that("3.17.2: the files of the app are loaded with the version of the app in their URL (no older copy from the cache)", {
  v <- as.character(utils::packageVersion("fslretho"))
  expect_equal(fsl_asset("css/styles.css"), paste0("fslretho/css/styles.css?v=", v))
  r <- htmltools::renderTags(tagList(get_body(), header_title()))
  html <- paste(r$head, r$html)
  for (f in c("css/styles.css", "js/my_javascript.js", "static/icons/favicon.ico", "static/icons/favicon.png", "static/logos/logo1.png"))
    expect_match(html, paste0('"fslretho/', f, "?v=", v, '"'), fixed = TRUE)
  urls <- unlist(regmatches(html, gregexpr('"fslretho/[^"]+"', html)))
  expect_true(length(urls) >= 8)
  expect_true(all(grepl(paste0("\\?v=", v, '"$'), urls)))
  # no URL of a file of the app written without fsl_asset in the code
  src <- test_path("..", "..", "R")
  skip_if_not(dir.exists(src))
  code <- unlist(lapply(list.files(src, pattern = "[.]R$", full.names = TRUE), readLines), use.names = FALSE)
  expect_equal(grep('"fslretho/[a-z]', code, value = TRUE), character(0))
})
