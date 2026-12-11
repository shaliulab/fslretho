context("Sleep (scored): moving, max_velocity, sum_distance (3.14.0) and midline_crosses (3.15.0)")

# with the movement columns (the switch of the Load tab on, since 3.16.0)
scoring <- function(FUN, ...) {
  c(list(velocity_correction_coef = 0.0048, min_time_immobile = 300, time_window_length = 10, curate = TRUE, FUN = FUN,
         movement_columns = TRUE), list(...))
}
metadata_file <- function(lines) {
  m <- tempfile(fileext = ".csv")
  writeLines(lines, m)
  m
}
# A recording like those of the ethoscopes: a frame every ~0.2 s with jitter and gaps, some frames inferred, the distance
# stored as 1000 * log10(1 / ROI width + distance) (truncated), and interactions of a sleep depriver
write_realistic_recording <- function(result_dir, hours = 6, seed = 1) {
  set.seed(seed)
  start <- "2023-04-14_09-37-12"
  dir <- file.path(result_dir, "044aaa", "ETHOSCOPE_044", start)
  dir.create(dir, recursive = TRUE)
  date_time <- as.numeric(as.POSIXct(start, format = "%Y-%m-%d_%H-%M-%S", tz = "GMT")) + 0.09
  con <- RSQLite::dbConnect(RSQLite::SQLite(), file.path(dir, paste0(start, "_044aaa.db")))
  on.exit(RSQLite::dbDisconnect(con))
  RSQLite::dbWriteTable(con, "METADATA", data.frame(
    field = c("machine_id", "machine_name", "date_time", "frame_width", "frame_height", "selected_options"),
    value = c("044aaa", "ETHOSCOPE_044", sprintf("%.4f", date_time), 1280, 960,
              "{'interactor': {'class': <class 'ethoscope.stimulators.DefaultStimulator'>, 'kwargs': {}, 'args': ()}}")
  ))
  RSQLite::dbWriteTable(con, "VAR_MAP", data.frame(
    var_name = c("x", "y", "w", "h", "phi", "xy_dist_log10x1000", "is_inferred", "has_interacted"),
    sql_type = c(rep("SMALLINT", 6), "BOOLEAN", "SMALLINT"),
    functional_type = c(rep("distance", 4), "angle", "relative_distance_1e6", "bool", "interaction")
  ))
  RSQLite::dbWriteTable(con, "ROI_MAP", data.frame(roi_idx = 1:2, roi_value = 1:2, x = c(0, 600), y = 0, w = 375, h = 40))
  for (roi in 1:2) {
    t <- cumsum(stats::rexp(hours * 3600 * 5, 5))
    t <- t[t < hours * 3600 & !(t > 3000 & t < 3100)]
    # whole milliseconds, as stored, and no two frames at the same time (as in the ethoscope files)
    t <- unique(round(t * 1000)) / 1000
    n <- length(t)
    # still most of the time (sub-pixel noise), bursts of movement
    active <- stats::runif(n) < 0.03 | (floor(t / 600) %% 3 == 0 & stats::runif(n) < 0.5)
    distance <- ifelse(active, stats::rexp(n, 1 / 0.01), stats::rexp(n, 1 / 0.0002) * (stats::runif(n) < 0.7))
    inferred <- as.integer(stats::runif(n) < 0.001)
    RSQLite::dbWriteTable(con, paste0("ROI_", roi), data.frame(
      id = seq_len(n), t = round(t * 1000), x = round(stats::runif(n, 0, 375)), y = 20, w = 20, h = 10, phi = 0,
      xy_dist_log10x1000 = trunc(1000 * log10(1 / 375 + distance)),
      # an interaction is never on an inferred frame (scopr leaves the frame out but keeps its interaction)
      is_inferred = inferred, has_interacted = as.integer(stats::runif(n) < 0.0005 & inferred == 0L)
    ))
  }
  result_dir
}
load_realistic <- function(FUN, result_dir) {
  m <- metadata_file(c("machine_name,date,region_id,reference_hour", "ETHOSCOPE_044,2023-04-14,1,7", "ETHOSCOPE_044,2023-04-14,2,7"))
  suppressWarnings(load_dataset(m, "local", "", result_dir, "", scoring(FUN))$data)
}

# Distance moved in every window of a fly, read from its .db without scopr nor sleepr
db_window_distances <- function(path, roi, reference_hour, window = 10, masking_duration = 6) {
  con <- RSQLite::dbConnect(RSQLite::SQLite(), path, flags = RSQLite::SQLITE_RO)
  on.exit(RSQLite::dbDisconnect(con))
  md <- RSQLite::dbGetQuery(con, "SELECT field, value FROM METADATA")
  # scopr: the start of the recording in whole seconds, the time since ZT0 of its day
  start <- floor(as.numeric(md$value[md$field == "date_time"]))
  day <- format(as.POSIXct(start, origin = "1970-01-01", tz = "GMT"), "%Y-%m-%d")
  zt0 <- as.numeric(as.POSIXct(sprintf("%s %02d:00:00", day, reference_hour), tz = "GMT"))
  f <- data.table::as.data.table(RSQLite::dbGetQuery(con, sprintf("SELECT * FROM ROI_%d ORDER BY t", roi)))
  if ("is_inferred" %in% names(f)) f <- f[is_inferred == 0]
  if (!"has_interacted" %in% names(f)) f[, has_interacted := 0]
  f[, time := t / 1000 + start - zt0]
  # 1000 * log10(1 / ROI width + distance): the smallest value is a frame without movement
  f[, distance := pmax(0, 10^(xy_dist_log10x1000 / 1000) - 10^(min(xy_dist_log10x1000) / 1000))]
  f[, group := cumsum(has_interacted)]
  f[, masked := group > 0 & time < time[1] + masking_duration, by = group]
  f[masked == TRUE, distance := 0]
  f[, .(n_frames = .N, distance = sum(distance), max_distance = max(distance)), by = .(t = window * floor(time / window))]
}

test_that("asleep, moving and max_velocity are those of sleepr; sum_distance is the distance read from the .db", {
  results <- write_realistic_recording(tempfile("results"))
  new <- load_realistic(unname(ANNOTATIONS[c("sleep annotation", "SD in-progress annotation")]), results)
  old <- load_realistic(list(sleepr::sleep_annotation, sd_inprogress_annotation), results)
  n <- data.table::as.data.table(new)
  o <- data.table::as.data.table(old)
  for (col in c("id", "t", "asleep", "moving", "max_velocity", "is_interpolated")) expect_identical(n[[col]], o[[col]], info = col)
  expect_false("sum_distance" %in% names(o))
  expect_true(all(is.na(n[is_interpolated == TRUE, sum_distance])))
  expect_false(anyNA(n[is_interpolated == FALSE, sum_distance]))
  expect_gt(sum(n$is_interpolated), 0)
  # every window of both flies, against the .db
  meta <- behavr::meta(new)
  for (i in seq_len(nrow(meta))) {
    db <- db_window_distances(fly_dbfile(meta[i]), meta$region_id[i], 7)
    x <- n[id == meta$id[i] & is_interpolated == FALSE, .(t, sum_distance)][db, on = "t", nomatch = NULL]
    expect_gt(nrow(x), 1000)
    expect_equal(x$sum_distance, x$distance, tolerance = 1e-9)
    # max_distance: the largest of those distances; n_points: the frames of the window, in every window (0 without frames)
    y <- n[id == meta$id[i] & is_interpolated == FALSE, .(t, max_distance)][db, on = "t", nomatch = NULL]
    expect_equal(y$max_distance, y$i.max_distance, tolerance = 1e-9)
    all_windows <- n[id == meta$id[i], .(t, n_points, is_interpolated)]
    all_windows[, expected := db$n_frames[match(t, db$t)]]
    all_windows[is.na(expected), expected := 0L]
    expect_equal(all_windows$n_points, all_windows$expected)
    expect_true(all(all_windows[is_interpolated == TRUE & n_points == 0, .N] > 0))
  }
  expect_true(all(n$max_distance <= n$sum_distance + 1e-12, na.rm = TRUE))
  expect_true(all(is.na(n[is_interpolated == TRUE, max_distance])))
  # in the download, next to asleep
  out <- export_table("sleep-scored", new)
  expect_equal(names(out), c("id", "t", "asleep", "moving", "max_velocity", "max_distance", "sum_distance", "n_points",
                             "midline_crosses"))
  expect_equal(out$sum_distance, n$sum_distance)
  # a dataset scored before (a session): the columns it has
  expect_equal(names(export_table("sleep-scored", old)), c("id", "t", "asleep", "moving", "max_velocity"))
})

test_that("sum_distance of a recording made up: the distance of the frames that move, nothing at night", {
  result_dir <- tempfile("results")
  write_recording(result_dir, "101", "ETHOSCOPE_101", "2023-04-14_09-30-00", 30)
  m <- metadata_file(c("machine_name,date,region_id,reference_hour", "ETHOSCOPE_101,2023-04-14,1,7"))
  d <- data.table::as.data.table(suppressWarnings(load_dataset(m, "local", "", result_dir, "",
                                                               scoring(unname(ANNOTATIONS["sleep annotation"])))$data))
  # a frame every 2 s; in the day the fly moves in the frames at 0, 2 and 4 s of every 10 s (10^(-1000 / 1000) of the
  # ROI width), and stays still (-4000, the smallest value) in the others
  day <- d[(t %% 86400) >= 3600 & (t %% 86400) < 39600]
  expect_equal(unique(round(day$sum_distance, 10)), round(3 * (0.1 - 1e-4), 10))
  expect_true(all(day$moving))
  # at night it moves 1 minute in 20
  night <- d[(t %% 86400) >= 46800 & (t %% 86400) < 82800]
  expect_equal(sort(unique(round(night$sum_distance, 10))), round(c(0, 3 * (0.1 - 1e-4)), 10))
  expect_equal(night$sum_distance > 0, night$moving)
})

test_that("with the SD parameters: the window length and the coefficient of that scoring", {
  t <- seq(0, 3600, by = 0.5)
  frames <- data.table::data.table(t = t, x = 0.5, has_interacted = 0L,
                                   xy_dist_log10x1000 = ifelse(t %% 7 < 1, -1500, -2574))
  ten <- fsl_sleep_annotation(data.table::copy(frames), movement_columns = TRUE, time_window_length = 10, velocity_correction_coef = 0.0048)
  twenty <- fsl_sleep_annotation(data.table::copy(frames), movement_columns = TRUE, time_window_length = 20, velocity_correction_coef = 0.01)
  expect_equal(diff(twenty$t[1:3]), c(20, 20))
  # the distance of a 20 s window is that of its two 10 s windows; max_velocity is divided by its own coefficient
  pairs <- ten[, .(sum_distance = sum(sum_distance)), by = .(t = 20 * floor(t / 20))]
  x <- twenty[pairs, on = "t", nomatch = NULL]
  expect_equal(x$sum_distance, x$i.sum_distance)
  expect_equal(max(twenty$max_velocity), max(ten$max_velocity) * 0.0048 / 0.01)
  # sleepr gives the same asleep, moving and max_velocity
  old <- sleepr::sleep_annotation(data.table::copy(frames), time_window_length = 20, velocity_correction_coef = 0.01)
  for (col in c("t", "asleep", "moving", "max_velocity")) expect_identical(twenty[[col]], old[[col]], info = col)
  # masked after an interaction of the sleep depriver: 0, as max_velocity
  frames[t == 100, has_interacted := 1L]
  masked <- fsl_sleep_annotation(data.table::copy(frames), movement_columns = TRUE, time_window_length = 10, velocity_correction_coef = 0.0048)
  expect_equal(masked[t == 100, sum_distance], 0)
  expect_equal(masked[t == 100, max_distance], 0)
  # frames of every window: one every 0.5 s, masked ones included
  expect_true(all(ten$n_points == 20L))
  expect_true(all(masked$n_points == 20L))
  expect_true(all(twenty$n_points == 40L))
  expect_gt(ten[t == 100, sum_distance], 0)
})

test_that("DAM data: no max_velocity nor sum_distance, and no error", {
  m <- metadata_file(c("file,start_datetime,stop_datetime,region_id", "M064.txt,2017-07-01 08:00:00,2017-07-03,1"))
  dam <- load_dataset(m, "local", "", "", damr::damr_example_dir(), list(min_time_immobile = 300))$data
  out <- export_table("sleep-scored", dam)
  expect_equal(names(out), c("id", "t", "asleep", "moving"))
  expect_equal(nrow(out), nrow(dam))
})

# ---- midline_crosses (3.15.0)

# Midline crosses of every window of a fly, read from its .db without scopr nor sleepr: frame by frame, the side is known
# beyond 0.5 +/- d of the ROI width, and a crossing is counted where the known side changes (not in masked frames)
db_window_crosses <- function(path, roi, reference_hour, d = 0.02, window = 10, masking_duration = 6) {
  con <- RSQLite::dbConnect(RSQLite::SQLite(), path, flags = RSQLite::SQLITE_RO)
  on.exit(RSQLite::dbDisconnect(con))
  md <- RSQLite::dbGetQuery(con, "SELECT field, value FROM METADATA")
  start <- floor(as.numeric(md$value[md$field == "date_time"]))
  day <- format(as.POSIXct(start, origin = "1970-01-01", tz = "GMT"), "%Y-%m-%d")
  zt0 <- as.numeric(as.POSIXct(sprintf("%s %02d:00:00", day, reference_hour), tz = "GMT"))
  w <- RSQLite::dbGetQuery(con, sprintf("SELECT w, h FROM ROI_MAP WHERE roi_idx = %d", roi))
  f <- data.table::as.data.table(RSQLite::dbGetQuery(con, sprintf("SELECT * FROM ROI_%d ORDER BY t", roi)))
  f <- f[is_inferred == 0]
  f[, time := t / 1000 + start - zt0]
  f[, group := cumsum(has_interacted)]
  f[, masked := group > 0 & time < time[1] + masking_duration, by = group]
  side <- 0L
  cross <- logical(nrow(f))
  xr <- f$x / max(w$w, w$h)
  for (i in seq_len(nrow(f))) {
    now <- if (xr[i] < 0.5 - d) -1L else if (xr[i] > 0.5 + d) 1L else side
    if (side != 0L && now != side && !f$masked[i]) cross[i] <- TRUE
    side <- now
  }
  f[, cross := cross]
  f[, .(crosses = sum(cross)), by = .(t = window * floor(time / window))]
}

test_that("midline crossings: jitter inside the band, going back, starting in the band, d = 0", {
  d <- 0.02
  # jitter around the midline, never beyond the band: no crossing
  expect_false(any(midline_crossings(c(0.40, 0.49, 0.51, 0.49, 0.519, 0.481, 0.45), d)))
  # into the band and back to the same side: no crossing
  expect_false(any(midline_crossings(c(0.40, 0.51, 0.515, 0.40, 0.45, 0.519, 0.40), d)))
  # a crossing: counted in the frame that reaches the far edge of the band, once
  expect_equal(which(midline_crossings(c(0.40, 0.49, 0.51, 0.53, 0.60, 0.51), d)), 4L)
  # back and forth beyond the band: every change of side
  expect_equal(which(midline_crossings(c(0.4, 0.6, 0.4, 0.6), d)), 2:4)
  # the first side is that of the first frame outside the band
  expect_equal(which(midline_crossings(c(0.50, 0.51, 0.60, 0.49, 0.40), d)), 5L)
  expect_false(any(midline_crossings(c(0.5, 0.5, 0.51), d)))
  # frames without a position keep the side known
  expect_equal(which(midline_crossings(c(0.4, NA, 0.6, NA, NA, 0.4), d)), c(3L, 6L))
  # d = 0: every change of side, as sleepr's beam_cross, but a frame exactly on the midline keeps the side before
  x <- c(0.4, 0.6, 0.6, 0.3, 0.7)
  expect_equal(midline_crossings(x, 0), as.logical(abs(c(0, diff(sign(0.5 - x))))))
  expect_equal(which(midline_crossings(c(0.4, 0.5, 0.4, 0.5, 0.6), 0)), 5L)
  # a wider band leaves out more
  x <- c(rep(c(0.49, 0.51), 10), 0.6, rep(c(0.51, 0.49), 10), 0.4)
  # 19 changes of side in each half; with the margin, the side is first known at 0.6, then 0.4
  expect_equal(sum(midline_crossings(x, 0)), 38L)
  expect_equal(sum(midline_crossings(x, 0.04)), 1L)
  expect_equal(sum(midline_crossings(x, 0.15)), 0L)
})

test_that("midline_crosses in the windows: a crossing split across two windows, masked frames, the margin", {
  # a frame every 0.5 s; the fly leaves the left side at 8 s, is in the band until 12 s, reaches the right at 12.5 s
  t <- seq(0, 600, by = 0.5)
  x <- ifelse(t < 8, 0.3, ifelse(t < 12.5, 0.5, 0.7))
  frames <- data.table::data.table(t = t, x = x, has_interacted = 0L, xy_dist_log10x1000 = -2574L)
  w <- fsl_max_velocity_detector(data.table::copy(frames), 10, 0.0048, curate = FALSE)
  expect_equal(w[t == 0, midline_crosses], 0L)
  expect_equal(w[t == 10, midline_crosses], 1L)
  expect_equal(sum(w$midline_crosses), 1L)
  # sleepr's beam_crosses (d = 0, no band) counts it when the fly is on the midline: x = 0.5 is not a side there
  expect_equal(sum(w$beam_crosses), 2L)
  # jitter around the midline: no crossing with the margin, many without
  jitter <- data.table::copy(frames)[, x := 0.5 + ifelse(seq_along(t) %% 2 == 0, 0.004, -0.004)]
  expect_equal(sum(fsl_max_velocity_detector(data.table::copy(jitter), 10, 0.0048, curate = FALSE)$midline_crosses), 0L)
  expect_gt(sum(fsl_max_velocity_detector(data.table::copy(jitter), 10, 0.0048, curate = FALSE, midline_margin = 0)$midline_crosses), 1000)
  # reached in a frame masked after an interaction (the depriver moved the tube): not counted, now or later
  masked <- data.table::copy(frames)[t == 10, has_interacted := 1L]
  m <- fsl_max_velocity_detector(masked, 10, 0.0048, curate = FALSE)
  expect_equal(sum(m$midline_crosses), 0L)
  # the sleep annotation keeps it, empty without frames; a wrong margin stops
  gap <- frames[!(t > 100 & t < 140)]
  a <- fsl_sleep_annotation(data.table::copy(gap), movement_columns = TRUE, time_window_length = 10)
  expect_true("midline_crosses" %in% names(a))
  expect_true(all(is.na(a[is_interpolated == TRUE, midline_crosses])))
  expect_false(anyNA(a[is_interpolated == FALSE, midline_crosses]))
  expect_error(fsl_max_velocity_detector(data.table::copy(frames), 10, midline_margin = 0.5), "midline margin")
  expect_true("midline_margin" %in% attr(fsl_sleep_annotation, "parameters")())
})

test_that("midline_crosses of every window of two flies is that read from the .db, also with another margin", {
  results <- write_realistic_recording(tempfile("results"))
  m <- metadata_file(c("machine_name,date,region_id,reference_hour", "ETHOSCOPE_044,2023-04-14,1,7", "ETHOSCOPE_044,2023-04-14,2,7"))
  for (margin in c(DEFAULT_MIDLINE_MARGIN, 0.1)) {
    params <- scoring(unname(ANNOTATIONS[c("sleep annotation", "SD in-progress annotation")]))
    if (margin != DEFAULT_MIDLINE_MARGIN) params$midline_margin <- margin
    n <- data.table::as.data.table(suppressWarnings(load_dataset(m, "local", "", results, "", params)$data))
    expect_true(all(is.na(n[is_interpolated == TRUE, midline_crosses])))
    meta <- behavr::meta(n)
    for (i in seq_len(nrow(meta))) {
      db <- db_window_crosses(fly_dbfile(meta[i]), meta$region_id[i], 7, d = margin)
      x <- n[id == meta$id[i] & is_interpolated == FALSE, .(t, midline_crosses)][db, on = "t", nomatch = NULL]
      expect_gt(nrow(x), 1000)
      expect_equal(x$midline_crosses, x$crosses, info = paste(margin, i))
      expect_gt(sum(x$crosses), 100)
    }
    if (margin == DEFAULT_MIDLINE_MARGIN) default <- sum(n$midline_crosses, na.rm = TRUE) else expect_lt(sum(n$midline_crosses, na.rm = TRUE), default)
  }
})

test_that("the midline margin of the scoring parameters is passed only when changed", {
  testServer(scoringParamsServer, {
    session$setInputs(velocity_correction_coef = 0.0048, min_time_immobile = 300, time_window_length = 10,
                      curate = TRUE, FUN = "sleep annotation", differentiate_SD = FALSE, masking_duration = 6,
                      midline_margin = DEFAULT_MIDLINE_MARGIN)
    expect_null(session$returned()$midline_margin)
    session$setInputs(midline_margin = 0.04)
    expect_equal(session$returned()$midline_margin, 0.04)
    session$setInputs(midline_margin = 0)
    expect_equal(session$returned()$midline_margin, 0)
    # empty or out of range: the default
    session$setInputs(midline_margin = NA)
    expect_null(session$returned()$midline_margin)
    session$setInputs(midline_margin = 0.7)
    expect_null(session$returned()$midline_margin)
  })
})

test_that("sum_velocity of 3.14.0 is sum_distance: a session saved then opens with the new name only", {
  d <- data.table::data.table(id = "a", t = c(0, 10), asleep = FALSE, moving = TRUE, max_velocity = 2, sum_velocity = c(0.1, 0.2),
                              key = "id")
  behavr::setbehavr(d, data.table::data.table(id = "a", key = "id"))
  f <- tempfile(fileext = ".rds")
  saveRDS(list(data = d, name = "x", query = NULL), f)
  s <- readRDS(f)
  x <- rename_old_columns(s$data)
  expect_true(behavr::is.behavr(x))
  expect_equal(names(export_table("sleep-scored", x)), c("id", "t", "asleep", "moving", "max_velocity", "sum_distance"))
  expect_equal(x$sum_distance, c(0.1, 0.2))
  expect_false("sum_velocity" %in% names(x))
  # the file is not changed
  expect_true("sum_velocity" %in% names(readRDS(f)$data))
  # nothing to rename, or not a table: unchanged
  expect_identical(rename_old_columns(NULL), NULL)
  y <- data.table::copy(x)
  expect_equal(rename_old_columns(y), x)
  # the session loader renames them
  src <- file.path("..", "..", "R", "sessions.R")
  skip_if_not(file.exists(src))
  expect_true(any(grepl("d$data <- rename_old_columns(d$data)", readLines(src), fixed = TRUE)))
})
