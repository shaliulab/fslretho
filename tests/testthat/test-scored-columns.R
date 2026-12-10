context("Sleep (scored): moving, max_velocity and sum_velocity (3.14.0)")

scoring <- function(FUN, ...) {
  c(list(velocity_correction_coef = 0.0048, min_time_immobile = 300, time_window_length = 10, curate = TRUE, FUN = FUN), list(...))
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
  f[, .(n_frames = .N, distance = sum(distance)), by = .(t = window * floor(time / window))]
}

test_that("asleep, moving and max_velocity are those of sleepr; sum_velocity is the distance read from the .db", {
  results <- write_realistic_recording(tempfile("results"))
  new <- load_realistic(unname(ANNOTATIONS[c("sleep annotation", "SD in-progress annotation")]), results)
  old <- load_realistic(list(sleepr::sleep_annotation, sd_inprogress_annotation), results)
  n <- data.table::as.data.table(new)
  o <- data.table::as.data.table(old)
  for (col in c("id", "t", "asleep", "moving", "max_velocity", "is_interpolated")) expect_identical(n[[col]], o[[col]], info = col)
  expect_false("sum_velocity" %in% names(o))
  expect_true(all(is.na(n[is_interpolated == TRUE, sum_velocity])))
  expect_false(anyNA(n[is_interpolated == FALSE, sum_velocity]))
  expect_gt(sum(n$is_interpolated), 0)
  # every window of both flies, against the .db
  meta <- behavr::meta(new)
  for (i in seq_len(nrow(meta))) {
    db <- db_window_distances(fly_dbfile(meta[i]), meta$region_id[i], 7)
    x <- n[id == meta$id[i] & is_interpolated == FALSE, .(t, sum_velocity)][db, on = "t", nomatch = NULL]
    expect_gt(nrow(x), 1000)
    expect_equal(x$sum_velocity, x$distance, tolerance = 1e-9)
  }
  # in the download, next to asleep
  out <- export_table("sleep-scored", new)
  expect_equal(names(out), c("id", "t", "asleep", "moving", "max_velocity", "sum_velocity"))
  expect_equal(out$sum_velocity, n$sum_velocity)
  # a dataset scored before (a session): the columns it has
  expect_equal(names(export_table("sleep-scored", old)), c("id", "t", "asleep", "moving", "max_velocity"))
})

test_that("sum_velocity of a recording made up: the distance of the frames that move, nothing at night", {
  result_dir <- tempfile("results")
  write_recording(result_dir, "101", "ETHOSCOPE_101", "2023-04-14_09-30-00", 30)
  m <- metadata_file(c("machine_name,date,region_id,reference_hour", "ETHOSCOPE_101,2023-04-14,1,7"))
  d <- data.table::as.data.table(suppressWarnings(load_dataset(m, "local", "", result_dir, "",
                                                               scoring(unname(ANNOTATIONS["sleep annotation"])))$data))
  # a frame every 2 s; in the day the fly moves in the frames at 0, 2 and 4 s of every 10 s (10^(-1000 / 1000) of the
  # ROI width), and stays still (-4000, the smallest value) in the others
  day <- d[(t %% 86400) >= 3600 & (t %% 86400) < 39600]
  expect_equal(unique(round(day$sum_velocity, 10)), round(3 * (0.1 - 1e-4), 10))
  expect_true(all(day$moving))
  # at night it moves 1 minute in 20
  night <- d[(t %% 86400) >= 46800 & (t %% 86400) < 82800]
  expect_equal(sort(unique(round(night$sum_velocity, 10))), round(c(0, 3 * (0.1 - 1e-4)), 10))
  expect_equal(night$sum_velocity > 0, night$moving)
})

test_that("with the SD parameters: the window length and the coefficient of that scoring", {
  t <- seq(0, 3600, by = 0.5)
  frames <- data.table::data.table(t = t, x = 0.5, has_interacted = 0L,
                                   xy_dist_log10x1000 = ifelse(t %% 7 < 1, -1500, -2574))
  ten <- fsl_sleep_annotation(data.table::copy(frames), time_window_length = 10, velocity_correction_coef = 0.0048)
  twenty <- fsl_sleep_annotation(data.table::copy(frames), time_window_length = 20, velocity_correction_coef = 0.01)
  expect_equal(diff(twenty$t[1:3]), c(20, 20))
  # the distance of a 20 s window is that of its two 10 s windows; max_velocity is divided by its own coefficient
  pairs <- ten[, .(sum_velocity = sum(sum_velocity)), by = .(t = 20 * floor(t / 20))]
  x <- twenty[pairs, on = "t", nomatch = NULL]
  expect_equal(x$sum_velocity, x$i.sum_velocity)
  expect_equal(max(twenty$max_velocity), max(ten$max_velocity) * 0.0048 / 0.01)
  # sleepr gives the same asleep, moving and max_velocity
  old <- sleepr::sleep_annotation(data.table::copy(frames), time_window_length = 20, velocity_correction_coef = 0.01)
  for (col in c("t", "asleep", "moving", "max_velocity")) expect_identical(twenty[[col]], old[[col]], info = col)
  # masked after an interaction of the sleep depriver: 0, as max_velocity
  frames[t == 100, has_interacted := 1L]
  masked <- fsl_sleep_annotation(data.table::copy(frames), time_window_length = 10, velocity_correction_coef = 0.0048)
  expect_equal(masked[t == 100, sum_velocity], 0)
  expect_gt(ten[t == 100, sum_velocity], 0)
})

test_that("DAM data: no max_velocity nor sum_velocity, and no error", {
  m <- metadata_file(c("file,start_datetime,stop_datetime,region_id", "M064.txt,2017-07-01 08:00:00,2017-07-03,1"))
  dam <- load_dataset(m, "local", "", "", damr::damr_example_dir(), list(min_time_immobile = 300))$data
  out <- export_table("sleep-scored", dam)
  expect_equal(names(out), c("id", "t", "asleep", "moving"))
  expect_equal(nrow(out), nrow(dam))
})
