context("time window of the Load tab (3.18.0)")

# Two recordings (ZT0 at 07:00, reference_hour 7): ETHOSCOPE_101 starts at ZT 2.5 h + 7 s, with an SD from ZT 60 to 63.17
# (2023-04-16 19:00-22:10), ETHOSCOPE_102 (control) at ZT 2.67. The flies move all day and, at night (ZT 12-24), 1 minute
# in 20: runs of 19 min without movement, which cross the edges of the windows below.
# ROI 1 of ETHOSCOPE_101 moves in the minutes m (since its start) with (m + 7) %% 20 == 0: the first one of the night is
# m = 573 (3 min after ZT 12), the next m = 593. RUN_END: 2 min before that one, so a run of 19 min is cut there (2 min
# left after it)
RUN_END <- (9007 + 593 * 60 - 120) / 3600
window_fixture <- function() {
  result_dir <- tempfile("results")
  write_recording(result_dir, "101", "ETHOSCOPE_101", "2023-04-14_09-30-07", 63, "2023-04-16 19:00:00 > 2023-04-16 22:10:00")
  write_recording(result_dir, "102", "ETHOSCOPE_102", "2023-04-14_09-40-00", 63)
  metadata <- tempfile(fileext = ".csv")
  writeLines(c("machine_name,date,region_id,reference_hour,genotype",
               "ETHOSCOPE_101,2023-04-14,1,7,sd", "ETHOSCOPE_101,2023-04-14,2,7,sd", "ETHOSCOPE_102,2023-04-14,1,7,control"), metadata)
  list(result_dir = result_dir, metadata = metadata)
}

window_params <- function(...) {
  utils::modifyList(list(velocity_correction_coef = 0.0048, min_time_immobile = 300, time_window_length = 10, curate = TRUE,
                         FUN = unname(ANNOTATIONS[c("sleep annotation", "SD in-progress annotation")])), list(...))
}

load_fixture <- function(f, params = window_params(), sd_nights = NULL, window = NULL) {
  suppressWarnings(load_dataset(f$metadata, "local", "", f$result_dir, "", params, sd_nights = sd_nights, window = window))
}

# the rows of a full load inside the window, as a plain table sorted by fly and time
cropped <- function(d, from, to) {
  out <- data.table::as.data.table(d)[t >= from * 3600 & t < to * 3600]
  data.table::setorderv(out, c("id", "t"))
  out
}
plain_sorted <- function(d) {
  out <- data.table::as.data.table(d)
  data.table::setorderv(out, c("id", "t"))
  out
}

test_that("inside the window, the result is the full load cut to it: every column, also at edges inside a run of sleep", {
  f <- window_fixture()
  params <- with_movement_settings(window_params(), TRUE)
  full <- load_fixture(f, params)$data
  # 14.25: 2.25 h into the first night; 36.5: 30 min into the second. Both inside runs of 19 min without movement.
  # RUN_END: 2 min before the end of a run, to 5 min after the start of one
  run_start <- (9007 + 613 * 60 + 60 + 180) / 3600
  for (w in list(c(14.25, 36.5), c(RUN_END, run_start), c(0, 24), c(30, NA), c(NA, 20))) {
    res <- load_fixture(f, params, window = time_window(w[1], w[2]))
    win <- res$data
    from <- if (is.na(w[1])) -Inf else w[1]
    to <- if (is.na(w[2])) Inf else w[2]
    info <- paste(w, collapse = "-")
    a <- plain_sorted(win)
    b <- cropped(full, from, to)
    expect_equal(a[, !"midline_crosses"], b[, !"midline_crosses"], check.attributes = FALSE, info = info)
    # midline_crosses: the fly stood still in the band around the midline during the whole margin (at night this fly is
    # at x = 0.5), so the side it came from is not known: its first crossing after `from` may not be counted
    d <- a$midline_crosses - b$midline_crosses
    expect_true(all(d[!is.na(d)] %in% c(-1, 0)), info = info)
    expect_lte(max(tapply(d != 0, a$id, sum, na.rm = TRUE)), 1)
    expect_true(all(win$t >= from * 3600 & win$t < to * 3600))
    expect_equal(data_time_window(win), time_window(w[1], w[2]))
    expect_equal(res$window, time_window(w[1], w[2]))
    # the metadata has no columns of the limits
    expect_false(any(c("fsl_window_min", "fsl_window_max") %in% names(behavr::meta(win))))
    expect_equal(behavr::meta(win)$id, behavr::meta(full)$id)
  }
  # the edges are inside runs: something to compare (asleep from the first window of the night window)
  first <- data.table::as.data.table(load_fixture(f, params, window = time_window(14.25, 36.5))$data)[t == 14.25 * 3600]
  expect_true(all(first$asleep))
  # the movement columns are there
  expect_true(all(c("sum_distance", "midline_crosses", "n_points") %in% names(full)))
})

test_that("the distances are measured from the frame without movement of the whole recording, also when it is outside the window", {
  f <- window_fixture()
  # one frame of each fly (row 20000: 11.1 h after the start, ZT 13.6 h, before the window and its margin) with a smaller step
  # than any other (the fixture is written by the test)
  db <- list.files(f$result_dir, pattern = "[.]db$", recursive = TRUE, full.names = TRUE)
  for (path in db) {
    con <- RSQLite::dbConnect(RSQLite::SQLite(), path)
    for (roi in 1:2) RSQLite::dbExecute(con, sprintf("UPDATE ROI_%d SET xy_dist_log10x1000 = -5000 WHERE id = 20000", roi))
    RSQLite::dbDisconnect(con)
  }
  l <- link_dataset(f$metadata, "local", "", f$result_dir, "")
  expect_equal(recording_distance_zero(l$linked), rep(-5000, 3))
  for (sd in c(FALSE, TRUE)) {
    params <- window_params()
    if (sd) params <- c(params, list(velocity_correction_coef_sd = 0.0048, min_time_immobile_sd = 60, time_window_length_sd = 10,
                                     intervals = list(interval_sd = "SD")))
    params <- with_movement_settings(params, TRUE)
    full <- load_fixture(f, params)$data
    win <- load_fixture(f, params, window = time_window(14.25, 36.5))$data
    a <- plain_sorted(win)
    b <- cropped(full, 14.25, 36.5)
    expect_equal(a[, .(sum_distance, max_distance, asleep)], b[, .(sum_distance, max_distance, asleep)], info = paste("sd", sd))
    expect_gt(sum(a$sum_distance, na.rm = TRUE), 0)
  }
  # without it, the distances would be shorter: the smallest step inside the window is -4000
  expect_gt(frame_distances(c(-5000, -1000))[2], frame_distances(c(-4000, -1000))[2])
})

test_that("without the margin the first minutes of a run of sleep would be awake: the margin is needed", {
  f <- window_fixture()
  l <- link_dataset(f$metadata, "local", "", f$result_dir, "")
  params <- window_params()
  margin <- time_window_margin(params)
  expect_equal(margin, 480)
  # ROI 1 of ETHOSCOPE_101, still for 17 min before RUN_END and 2 min after it
  fly <- l$linked[machine_name == "ETHOSCOPE_101" & region_id == 1]
  run <- function(m) {
    meta <- add_time_window_limits(fly, time_window(RUN_END, 36.5), m)
    d <- suppressWarnings(scopr::load_ethoscope(meta, reference_hour = NA, FUN = fsl_sleep_annotation, map_arg = TIME_WINDOW_MAP_ARG,
                                                velocity_correction_coef = 0.0048, min_time_immobile = 300, time_window_length = 10))
    # the 11 windows before the one with the first moving frame (ZT 44587 s, in the window of 44580 s)
    data.table::as.data.table(d)[t >= RUN_END * 3600 & t < RUN_END * 3600 + 110]
  }
  expect_equal(nrow(run(margin)), 11)
  expect_true(all(run(margin)$asleep))
  expect_false(any(run(0)$asleep))
})

test_that("only the rows of the window and its margin are read from the .db files (the SQL query limits t)", {
  f <- window_fixture()
  l <- link_dataset(f$metadata, "local", "", f$result_dir, "")
  margin <- 480
  meta <- add_time_window_limits(l$linked, time_window(14.25, 36.5), margin)
  raw <- suppressWarnings(scopr::load_ethoscope(meta, reference_hour = NA, map_arg = TIME_WINDOW_MAP_ARG, verbose = FALSE))
  r <- data.table::as.data.table(raw)[, .(n = .N, first = min(t), last = max(t)), by = id]
  expect_true(all(r$first >= 14.25 * 3600 - margin & r$last < 36.5 * 3600 + margin))
  # the same number of rows as the SQL count of the window in each table
  for (i in seq_len(nrow(meta))) {
    con <- RSQLite::dbConnect(RSQLite::SQLite(), fly_dbfile(meta)[i], flags = RSQLite::SQLITE_RO)
    n <- RSQLite::dbGetQuery(con, sprintf("SELECT COUNT(*) AS n FROM ROI_%d WHERE t >= %.3f AND t < %.3f", meta$region_id[i],
                                          meta$fsl_window_min[i] * 1000, meta$fsl_window_max[i] * 1000))$n
    all_rows <- RSQLite::dbGetQuery(con, sprintf("SELECT COUNT(*) AS n FROM ROI_%d", meta$region_id[i]))$n
    RSQLite::dbDisconnect(con)
    expect_equal(r[id == meta$id[i], n], n)
    expect_lt(n, all_rows / 2)
  }
  # the limits are seconds since the recording started: ZT 14.25 h - margin - (ZT of the start: 2.5 h + 7 s, 2.67 h)
  expect_equal(meta$fsl_window_min, 14.25 * 3600 - margin - c(2.5 * 3600 + 7, 2.5 * 3600 + 7, 2 * 3600 + 40 * 60))
})

test_that("with SD parameters: the SD cut by the window is scored as in the full load", {
  f <- window_fixture()
  params <- window_params(velocity_correction_coef_sd = 0.0048, min_time_immobile_sd = 60, time_window_length_sd = 15,
                          intervals = list(interval_sd = "SD"))
  full <- load_fixture(f, params)$data
  # starts inside the SD (ZT 60-63.17) and ends after it; then one that ends inside it; then one without the SD
  for (w in list(c(61, NA), c(50, 62), c(20, 40))) {
    win <- load_fixture(f, params, window = time_window(w[1], w[2]))$data
    to <- if (is.na(w[2])) Inf else w[2]
    expect_equal(plain_sorted(win), cropped(full, w[1], to), check.attributes = FALSE, info = paste(w, collapse = "-"))
  }
  expect_true(any(data.table::as.data.table(win)$interval == "default"))
})

test_that("with the alignment on the SD, the window is in the aligned time, and equal to the aligned full load cut to it", {
  f <- window_fixture()
  # ETHOSCOPE_101 has 2 nights before its SD: with 1 kept it is moved 1 day earlier; the control follows it
  full <- load_fixture(f, sd_nights = 1)$data
  expect_equal(unique(behavr::meta(full)$sd_shift_days), 1)
  res <- load_fixture(f, sd_nights = 1, window = time_window(30, 40))
  expect_equal(plain_sorted(res$data), cropped(full, 30, 40), check.attributes = FALSE)
  expect_equal(unique(behavr::meta(res$data)$sd_shift_days), 1)
  expect_equal(sd_nights_kept(res$data), 1)
  expect_false(is.null(res$alignment))
  # the rows read were those of ZT 54-64 before the alignment (and the margin)
  l <- link_dataset(f$metadata, "local", "", f$result_dir, "")
  a <- sd_alignment(l$linked, 1)
  meta <- add_time_window_limits(l$linked, time_window(30, 40), 0, a$shift_days)
  expect_equal(meta$fsl_window_min + recording_zt_offset(fly_dbfile(meta), meta$reference_hour), rep(54 * 3600, 3))
  expect_equal(dataset_title("x", res$data), "x (ZT 30-40 h; SD after 1 normal night)")
})

test_that("flies without data in the window are not loaded, and say why; a window without data stops with a message", {
  f <- window_fixture()
  res <- load_fixture(f, window = time_window(0, 2.6))
  # ETHOSCOPE_102 starts at ZT 2.67: no data before 2.6 h. ETHOSCOPE_101 has 0.1 h (too little to be scored? it has 180 frames)
  expect_true(all(grepl("ETHOSCOPE_102|102", res$flies[status == "error", machine])))
  expect_match(res$flies[status == "error", message][1], "No data in the time window \\(ZT 0-2.6 h\\)")
  expect_error(suppressWarnings(load_linked(link_dataset(f$metadata, "local", "", f$result_dir, "")$linked, "ethoscope", window_params(),
                                            window = time_window(100, 120))), "time window \\(ZT 100-120 h\\)")
})

test_that("the cache of scopr keeps the full and the windowed loads apart", {
  f <- window_fixture()
  cache <- tempfile("cache")
  dir.create(cache)
  with_conf(list(scopr = list(folders = list(cache = list(path = cache)))), {
    full1 <- load_fixture(f)$data
    n_full <- length(list.files(cache))
    win <- load_fixture(f, window = time_window(14.25, 36.5))$data
    expect_gt(length(list.files(cache)), n_full)
    full2 <- load_fixture(f)$data
    win2 <- load_fixture(f, window = time_window(14.25, 36.5))$data
  })
  expect_equal(full2, full1)
  expect_equal(win2, win)
  expect_equal(range(full2$t)[2], range(full1$t)[2])
  expect_lt(max(win$t), 36.5 * 3600)
  expect_gt(max(full2$t), 60 * 3600)
})

test_that("the window is kept in a session and given back to the Load tab; it is not a column of the metadata", {
  f <- window_fixture()
  data <- load_fixture(f, window = time_window(24, 48))$data
  path <- tempfile(fileext = ".rds")
  saveRDS(list(data = data, name = "x"), path)
  back <- readRDS(path)$data
  expect_equal(data_time_window(back), time_window(24, 48))
  expect_null(data_time_window(load_fixture(f)$data))
  m <- session_metadata(back)
  expect_false(any(grepl("fsl_window", names(m$metadata))))
  expect_equal(dataset_title("x", back), "x (ZT 24-48 h)")
})

test_that("downloads and bins of a windowed load are inside the window", {
  f <- window_fixture()
  data <- load_fixture(f, window = time_window(13, 37))$data
  binned <- bin_dataset(data, 30, mean)
  expect_equal(range(data.table::as.data.table(binned)$t), c(13, 36.5) * 3600)
  out <- export_table("sleep-binned", binned, "asleep", "mean")
  expect_true(all(out$t >= 13 * 3600 & out$t < 37 * 3600))
  # a bin cut by the window holds only the part inside it: 1 h bins from ZT 13.5
  data2 <- load_fixture(f, window = time_window(13.5, 20))$data
  b <- data.table::as.data.table(bin_dataset(data2, 60, function(x) length(x)))
  expect_equal(min(b$t), 13 * 3600)
})

test_that("DAM data is cut to the window once loaded", {
  metadata <- tempfile(fileext = ".csv")
  writeLines(c("file,start_datetime,stop_datetime,region_id", "M064.txt,2017-07-01 08:00:00,2017-07-03,1"), metadata)
  full <- load_dataset(metadata, "local", "", "", damr::damr_example_dir(), list(min_time_immobile = 300))$data
  win <- load_dataset(metadata, "local", "", "", damr::damr_example_dir(), list(min_time_immobile = 300), window = time_window(6, 30))$data
  expect_equal(plain_sorted(win), cropped(full, 6, 30), check.attributes = FALSE)
  expect_equal(data_time_window(win), time_window(6, 30))
})

test_that("the window inputs are checked, and said in words", {
  expect_equal(time_window_problem(NA, NA), "")
  expect_equal(time_window_problem(0, 72), "")
  expect_equal(time_window_problem(NULL, 72), "")
  expect_equal(time_window_problem(24, NA), "")
  expect_match(time_window_problem(72, 24), "after its start")
  expect_match(time_window_problem(24, 24), "after its start")
  expect_match(time_window_problem(-1, 24), "before ZT 0")
  expect_match(time_window_problem(NA, 0), "after ZT 0")
  expect_match(time_window_problem("a", 3), "numbers of hours")
  expect_true(is_full_window(time_window(NA, NA)))
  expect_true(is_full_window(NULL))
  expect_equal(time_window_label(time_window(0, 72)), "ZT 0-72 h")
  expect_equal(time_window_label(time_window(1.5, NA)), "from ZT 1.5 h")
  expect_equal(time_window_label(time_window(NA, 48)), "up to ZT 48 h")
  expect_null(time_window_label(time_window()))
  # the margin follows the longest parameters
  expect_equal(time_window_margin(list(min_time_immobile = 300, time_window_length = 10)), 480)
  expect_equal(time_window_margin(list(min_time_immobile = 300, time_window_length = 10, min_time_immobile_sd = 600,
                                       time_window_length_sd = 60, masking_duration = 30)), 840)
})

test_that("the reproducibility script reads only the window (and runs to the end, as the app)", {
  params <- list(result_dir = "/ethoscope_data/results",
                 scoring = list(velocity_correction_coef = 0.0048, min_time_immobile = 300, time_window_length = 10, curate = TRUE),
                 summary_time_window = 30, summary_FUN = "mean", window = time_window(0, 72), sd_nights = 1)
  script <- reproducibility_script("metadata.csv", params)
  expect_silent(parse(text = script))
  expect_match(script, "fslretho::limit_time_window(metadata, from = window[['from']], to = window[['to']], margin = 480, sd_nights = 1)", fixed = TRUE)
  expect_match(script, "map_arg = list(min_time = 'fsl_window_min', max_time = 'fsl_window_max')", fixed = TRUE)
  expect_match(script, "dt <- fslretho::crop_time_window(dt, window)", fixed = TRUE)
  # the crop is after the alignment
  expect_lt(regexpr("align_sd_nights", script), regexpr("crop_time_window", script))
  expect_false(grepl("limit_time_window", reproducibility_script("metadata.csv", modifyList(params, list(window = NULL)))))
})

# Raw tab (3.18.1): only the hours of the time window are read from the .db file

test_that("Raw tab: the time range is kept inside the time window of the loaded data; the slider goes over the window", {
  expect_equal(raw_time_range(c(0, 168)), c(0, 168))
  expect_equal(raw_time_range(c(0, 168), time_window(24, 72)), c(24, 72))
  expect_equal(raw_time_range(c(30, 40), time_window(24, 72)), c(30, 40))
  expect_equal(raw_time_range(c(0, 168), time_window(24, NA)), c(24, 168))
  expect_equal(raw_time_range(c(0, 168), time_window(NA, 48)), c(0, 48))
  expect_null(raw_time_range(c(0, 10), time_window(24, 72)))
  expect_equal(raw_slider_bounds(NULL), c(0, 168))
  expect_equal(raw_slider_bounds(time_window(24, 72)), c(24, 72))
  expect_equal(raw_slider_bounds(time_window(24, NA)), c(24, 192))
  expect_equal(raw_slider_bounds(time_window(NA, 48)), c(0, 48))
})

# the raw data of a fly, read with the window, and read whole then cut to it
raw_pair <- function(f, sd_nights, window, downsample = 1) {
  full <- load_fixture(f, sd_nights = sd_nights)$data
  win <- load_fixture(f, sd_nights = sd_nights, window = window)$data
  fly <- behavr::meta(full)$id[1]
  list(
    whole = load_raw_fly(behavr::meta(full)[id == fly], c(0, 168), downsample),
    windowed = load_raw_fly(behavr::meta(win)[id == fly], c(0, 168), downsample, window = data_time_window(win))
  )
}

test_that("Raw tab: the raw data read with the time window is the whole raw data cut to it (also aligned on the SD)", {
  f <- window_fixture()
  for (case in list(list(nights = NULL, w = c(14.25, 36.5)), list(nights = NULL, w = c(30, NA)), list(nights = 1, w = c(30, 40)))) {
    info <- paste(c(case$nights, case$w), collapse = " ")
    r <- raw_pair(f, case$nights, time_window(case$w[1], case$w[2]))
    to <- if (is.na(case$w[2])) Inf else case$w[2]
    expect_gt(nrow(r$windowed), 1000)
    expect_true(all(r$windowed$t >= case$w[1] * 3600 & r$windowed$t < to * 3600), info = info)
    expect_equal(r$windowed, r$whole[t >= case$w[1] * 3600 & t < to * 3600], info = info)
    # the plots too: the same layers drawn
    p <- function(d) suppressWarnings(ggplot2::layer_data(raw_plot(d, "x", c(case$w[1], min(to, 63)) * 3600))[, c("x", "y")])
    expect_equal(p(r$windowed), p(r$whole[t >= case$w[1] * 3600 & t < to * 3600]), info = info)
  }
  # aligned: the SD (ZT 60-63.17 before, 36-39.17 after the alignment) is annotated in the aligned time
  r <- raw_pair(f, 1, time_window(30, 40))
  expect_true(any(r$windowed$sd_on))
  expect_true(all(r$windowed[sd_on == TRUE, t] > 36 * 3600 & r$windowed[sd_on == TRUE, t] < 39.2 * 3600))
})

test_that("Raw tab: only the window is read from the .db file (the limits of scopr, in seconds since the start)", {
  f <- window_fixture()
  win <- load_fixture(f, sd_nights = 1, window = time_window(30, 40))$data
  meta <- behavr::meta(win)[1]
  given <- NULL
  # a copy: with_mock changes the function in place
  load <- eval(call("function", formals(scopr::load_ethoscope), body(scopr::load_ethoscope)), environment(scopr::load_ethoscope))
  spy <- function(metadata, ...) {
    given <<- list(metadata = metadata, map_arg = list(...)$map_arg)
    load(metadata, ...)
  }
  offset <- recording_zt_offset(fly_dbfile(meta), meta$reference_hour)
  with_mock(`scopr::load_ethoscope` = spy, {
    d <- load_raw_fly(meta, c(0, 168), 1, window = data_time_window(win))
    expect_equal(given$map_arg, TIME_WINDOW_MAP_ARG)
    # ZT 30-40 h after the alignment (1 day): ZT 54-64 h of the recording
    expect_equal(given$metadata$fsl_window_min + offset, 54 * 3600)
    expect_equal(given$metadata$fsl_window_max + offset, 64 * 3600)
    # the time range of the tab narrows it further
    load_raw_fly(meta, c(32, 35), 1, window = data_time_window(win))
    expect_equal(given$metadata$fsl_window_min + offset, 56 * 3600)
    expect_equal(given$metadata$fsl_window_max + offset, 59 * 3600)
  })
  expect_false(any(c("fsl_window_min", "fsl_window_max") %in% names(d)))
  expect_error(load_raw_fly(meta, c(0, 10), 1, window = data_time_window(win)), "outside the time window of the loaded data \\(ZT 30-40 h\\)")
})

test_that("Raw tab: the slider follows the time window of the loaded data, and the task gets it", {
  f <- window_fixture()
  win <- load_fixture(f, window = time_window(24, 48))$data
  # as in the app: the window is that of the loaded dataset; the binned data given as sleep_data has not kept it
  binned <- data.table::copy(win)
  data.table::setattr(binned, "fsl_time_window", NULL)
  expect_null(data_time_window(binned))
  sleep <- reactiveValues(data = NULL, name = "x")
  loaded <- reactiveValues(data = NULL, name = "x")
  testServer(rawPlotsServer, args = list(sleep_data = sleep, interactions_data = reactiveValues(data = NULL), loaded_data = loaded), {
    session$setInputs(time_range = c(0, 168))
    loaded$data <- win
    sleep$data <- binned
    session$flushReact()
    expect_equal(loaded_window(), time_window(24, 48))
    expect_match(paste(as.character(output$window_note$html)), "ZT 24-48 h")
    loaded$data <- NULL
    session$flushReact()
    expect_null(loaded_window())
  })
  # the app gives the Raw tab the loaded dataset
  code <- gsub("\\s+", " ", paste(deparse(body(server)), collapse = " "))
  expect_match(code, 'rawPlotsServer("rawPlots", sleep_data, interactions_data, snapshot_request, session, loaded_data = loaded_data)', fixed = TRUE)
})
