context("SD scoring")

# What scopr returns: the whole recording with the default scoring, and the SD again with its own.
# default is asleep and sd awake, so that the scoring used can be told
double_scored <- function(hours = 4, sd = c(3600, 7200), w = c(10, 10), sd_data = sd, ids = "a") {
  one <- function(id) {
    t_sd <- seq(floor(sd_data[1] / w[2]) * w[2], sd_data[2] - 1, by = w[2])
    rbind(
      data.table::data.table(id = id, t = seq(0, hours * 3600 - 1, by = w[1]), asleep = TRUE, interval = "default"),
      if (id != "control") data.table::data.table(id = id, t = t_sd, asleep = FALSE, interval = "sd")
    )
  }
  d <- data.table::rbindlist(lapply(ids, one))
  d[, moving := !asleep]
  data.table::setkey(d, id)
  behavr::setbehavr(d, data.table::data.table(id = ids, key = "id"))
  d
}
ranges <- function(start, end, id = "a") data.table::data.table(id = id, start = start, end = end)
plain <- function(d) data.table::as.data.table(d)
# every window ends where the next one starts
expect_tiled <- function(d, w) {
  d <- plain(d)
  length <- ifelse(d$interval == "sd", w[2], w[1])
  testthat::expect_equal(diff(d$t), length[-nrow(d)])
}

test_that("every window is kept once: the SD scoring inside the SD, the default one outside", {
  out <- keep_one_scoring(double_scored(), ranges(3600, 7200), c(10, 10))
  expect_true(behavr::is.behavr(out))
  expect_tiled(out, c(10, 10))
  # the window that starts at the SD start is of the SD, the one that starts at its end is not
  expect_equal(range(plain(out)[interval == "sd", t]), c(3600, 7190))
  expect_equal(out$asleep, out$interval == "default")
  expect_true(behavr::meta(out)$sd_scored)
})

test_that("there is no gap nor repeated window at the borders when the window lengths differ", {
  for (w in list(c(10, 60), c(60, 10), c(15, 25), c(10, 5), c(25, 10), c(35, 60))) {
    for (sd in list(c(3600, 7200), c(3607, 7222), c(3590, 7205))) {
      out <- keep_one_scoring(double_scored(sd = sd, w = w), ranges(sd[1], sd[2]), w)
      expect_tiled(out, w)
      expect_equal(anyDuplicated(out$t), 0)
      s <- plain(out)[interval == "sd", t]
      # nothing outside the SD has the SD scoring, and less than one common multiple at each edge has the default one
      step <- common_multiple(w[1], w[2])
      expect_true(min(s) >= sd[1] && min(s) < sd[1] + step)
      expect_true(max(s) + w[2] <= sd[2] && max(s) + w[2] > sd[2] - step)
    }
  }
  # an SD shorter than the common multiple keeps the default scoring
  out <- keep_one_scoring(double_scored(sd = c(3610, 3650), w = c(60, 35)), ranges(3610, 3650), c(60, 35))
  expect_equal(unique(out$interval), "default")
  expect_false(behavr::meta(out)$sd_scored)
})

test_that("the part of the SD without SD scoring is left empty", {
  out <- plain(keep_one_scoring(double_scored(sd_data = c(4200, 6000)), ranges(3600, 7200), c(10, 10)))
  expect_equal(nrow(out[t >= 3600 & t < 4200]), 0)
  expect_equal(nrow(out[t >= 6000 & t < 7200]), 0)
  expect_equal(nrow(out[t >= 4200 & t < 6000]), 180)
  # only the first window is missing (sleepr drops it if no frame was read before it): the scoring changes one later
  for (w in list(c(10, 10), c(10, 60), c(10, 15))) {
    out <- keep_one_scoring(double_scored(sd = c(3600, 7200), sd_data = c(3600 + w[2], 7200), w = w), ranges(3600, 7200), w)
    expect_tiled(out, w)
    expect_equal(min(plain(out)[interval == "sd", t]), 3600 + common_multiple(w[1], w[2]))
  }
  # a fly without any SD scoring
  d <- double_scored()
  d <- d[interval == "default"]
  out <- keep_one_scoring(d, ranges(3600, 7200), c(10, 10))
  expect_equal(nrow(plain(out)[t >= 3600 & t < 7200]), 0)
  expect_equal(nrow(out), 3 * 360)
  # the gap is not part of a bout, nor of the minutes asleep
  bouts <- plain(all_bouts(out))
  expect_equal(bouts$t, c(0, 7200))
  expect_equal(bouts$duration, c(3600, 7190)) # the last bout of a fly ends at the start of its last window, as in sleepr
  expect_equal(sleep_bouts(out)$bouts$duration, c(3600, 7200))
  expect_equal(sum(bin_dataset(out, 30, mean)$sleep_min), 180)
})

test_that("SDs with several ranges, and flies without SD", {
  d <- rbind(plain(double_scored(hours = 6, sd = c(3600, 7200), ids = c("a", "control"))),
             plain(double_scored(hours = 6, sd = c(10800, 14400)))[interval == "sd"])
  data.table::setkey(d, id)
  behavr::setbehavr(d, data.table::data.table(id = c("a", "control"), key = "id"))
  out <- keep_one_scoring(d, ranges(c(3600, 10800), c(7200, 14400)), c(10, 10))
  expect_tiled(out[id == "a"], c(10, 10))
  expect_equal(plain(out)[id == "a" & interval == "sd", .N], 720)
  expect_equal(range(plain(out)[id == "a" & interval == "sd" & t > 7200, t]), c(10800, 14390))
  # the control does not change
  expect_equal(plain(out)[id == "control"], plain(d)[id == "control"], check.attributes = FALSE)
  expect_equal(behavr::meta(out)$sd_scored, c(TRUE, FALSE))
})

test_that("a bin across the start or end of the SD is one bin, and has no more sleep than its length", {
  for (w in list(c(10, 10), c(10, 60), c(60, 10))) {
    # the SD covers 2/3 of the second bin of 30 min and 1/3 of the fourth
    d <- double_scored(sd = c(2400, 6000), w = w)
    d[, `:=`(asleep = !asleep, moving = !moving, x = t %% 70 / 70)] # asleep in the SD only
    out <- keep_one_scoring(d, ranges(2400, 6000), w)
    b <- plain(bin_dataset(out, 30, mean))
    expect_equal(b$t, seq(0, 4 * 3600 - 1, by = 1800))
    expect_equal(b$interval, c("default", "sd", "sd", "default", rep("default", 4)))
    expect_equal(b$sleep_min, c(0, 20, 30, 10, 0, 0, 0, 0))
    # each window weighs its length
    expect_equal(b$asleep, b$sleep_min / 30)
    expect_equal(plain(bin_dataset(out, 30, SUMMARY_FUNCTIONS$median))$asleep, c(0, 1, 1, 0, 0, 0, 0, 0))
    expect_equal(plain(bin_dataset(out, 30, max))$asleep, c(0, 1, 1, 1, 0, 0, 0, 0))
    expect_equal(plain(summarise_flies(b, behavr::meta(out), "asleep"))$value, 60)
    expect_equal(plain(summarise_flies(b, behavr::meta(out), "asleep"))$hours, 4)
    # P(Wake) and P(Doze) see the change of state at the border
    expect_equal(b$p_doze[2], 1 / 10)
    expect_equal(b$p_wake[4], 1 / 10)
    # the dataset is not modified
    expect_equal(sum(out$interval == "sd"), 3600 / w[2])
    expect_false("window" %in% names(out))
  }
  # half and half: sd
  out <- keep_one_scoring(double_scored(sd = c(2700, 6000)), ranges(2700, 6000), c(10, 10))
  expect_equal(plain(bin_dataset(out, 30, mean))[t == 1800, interval], "sd")
})

test_that("a bout across the start or end of the SD is one bout", {
  for (w in list(c(10, 10), c(10, 60))) {
    d <- double_scored(sd = c(3600, 7200), w = w)
    d[, asleep := t >= 3000 & t < 9000 & !(t >= 5400 & t < 6000)]
    out <- keep_one_scoring(d, ranges(3600, 7200), w)
    b <- all_bouts(out)
    expect_true(behavr::is.behavr(b))
    expect_equal(b$t, c(0, 3000, 5400, 6000, 9000))
    expect_equal(b$duration, c(3000, 2400, 600, 3000, 5400 - 10))
    expect_equal(b$asleep, c(FALSE, TRUE, FALSE, TRUE, FALSE))
    expect_equal(b$interval, c("default", "default", "sd", "sd", "default"))
    expect_equal(anyDuplicated(bin_dataset(b, 60, mean, sleep_minutes = FALSE)$t), 0)
    s <- sleep_bouts(out)$bouts
    expect_equal(s$start, c(3000, 6000))
    expect_equal(s$duration, c(2400, 3000))
  }
})

test_that("joined bouts are those of sleepr when there are no gaps", {
  d <- suppressMessages(sleepr::sleep_annotation(behavr::toy_ethoscope_data(seed = 2, duration = behavr::days(2))))
  d[, interval := "default"]
  expected <- function(d) expect_equal(plain(joined_bouts(d))[, .(id, asleep, duration, t)],
                                       plain(bout_analysis(d))[, .(id, asleep, duration, t)], check.attributes = FALSE)
  meta <- data.table::copy(behavr::meta(d))[, sd_scored := FALSE]
  behavr::setmeta(d, meta)
  expected(d)
  # gaps: in a control of any length, in a fly with SD short ones
  expected(d[!(t >= 20000 & t < 30000)])
  behavr::setmeta(d, data.table::copy(meta)[, sd_scored := TRUE])
  expected(d[!(t >= 20000 & t < 20100)])
  expect_lt(sum(joined_bouts(d[!(t >= 20000 & t < 30000)])$duration), sum(bout_analysis(d[!(t >= 20000 & t < 30000)])$duration))
  # the SD scoring starts later than the SD: the bout ends there
  out <- keep_one_scoring(double_scored(sd_data = c(3700, 7200))[, asleep := TRUE], ranges(3600, 7200), c(10, 10))
  expect_equal(joined_bouts(out)$t, c(0, 3700))
  expect_equal(joined_bouts(out)$duration, c(3600, 10690))
})

test_that("data without SD scoring is binned as before, and old sessions are recognised", {
  d <- double_scored()
  expect_true(has_double_sd_scoring(d))
  expect_false(has_double_sd_scoring(keep_one_scoring(d, ranges(3600, 7200), c(10, 10))))
  expect_false(has_double_sd_scoring(d[interval == "default"]))
  expect_false(has_double_sd_scoring(NULL))
})

test_that("recordings are loaded with every window once", {
  result_dir <- tempfile("results")
  # two SD ranges; the recording has 2 s between frames
  write_recording(result_dir, "101", "ETHOSCOPE_101", "2023-04-14_09-30-07", 40,
                  "2023-04-14 19:00:00 > 2023-04-14 22:10:00, 2023-04-15 02:00:00 > 2023-04-15 04:00:00")
  write_recording(result_dir, "102", "ETHOSCOPE_102", "2023-04-14_09-40-00", 40)
  metadata <- tempfile(fileext = ".csv")
  writeLines(c("machine_name,date,region_id,reference_hour,genotype", "ETHOSCOPE_101,2023-04-14,1,7,sd",
               "ETHOSCOPE_101,2023-04-14,2,7,sd", "ETHOSCOPE_102,2023-04-14,1,7,control"), metadata)
  default <- list(velocity_correction_coef = 0.0048, min_time_immobile = 300, time_window_length = 10, curate = TRUE,
                  FUN = unname(ANNOTATIONS[c("sleep annotation", "SD in-progress annotation")]))
  load <- function(...) {
    suppressWarnings(load_dataset(metadata, "local", "", result_dir, "", utils::modifyList(default, list(...)))$data)
  }
  before <- load()
  expect_false("sd_scored" %in% names(behavr::meta(before)))
  zt <- function(h, m = 0) (h - 7) * 3600 + m * 60
  for (w in c(10, 15, 60)) {
    out <- load(velocity_correction_coef_sd = 0.0048, min_time_immobile_sd = 60, time_window_length_sd = w, intervals = list(interval_sd = "SD"))
    expect_equal(sort(names(out)), sort(names(before)))
    for (fly in as.character(behavr::meta(out)$id)) expect_tiled(out[id == fly], c(10, w))
    meta <- behavr::meta(out)
    expect_equal(meta$sd_scored, meta$genotype == "sd")
    # the control, and what is outside the SD, are the same as without the option
    both <- function(d) plain(d)[, names(before), with = FALSE][!((t >= zt(19) & t < zt(22, 10)) | (t >= zt(26) & t < zt(28))) |
                                                                  id %in% meta[genotype == "control", id]]
    expect_equal(both(out), both(before), check.attributes = FALSE)
    # no frame was read between the SD start and the first window, so sleepr drops it: it has the default scoring
    step <- common_multiple(10, w)
    expect_equal(plain(out)[interval == "sd", .(min(t), max(t) + w), by = .(id, t > zt(24))][, c(V1, V2)],
                 c(rep(c(zt(19), zt(26)) + step, 2), rep(c(zt(22, 10), zt(28)), 2)))
    expect_true(all(bin_dataset(out, 30, mean)$sleep_min <= 30))
  }
  # nor do window lengths that are not a multiple of 10 s (not offered by the app) lose windows here
  out <- load(time_window_length = 25, velocity_correction_coef_sd = 0.0048, min_time_immobile_sd = 60, time_window_length_sd = 15,
              intervals = list(interval_sd = "SD"))
  for (fly in as.character(behavr::meta(out)$id)) expect_tiled(out[id == fly], c(25, 15))
})

test_that("the window lengths offered lose no windows, and sessions with the others are recognised", {
  result_dir <- tempfile("results")
  write_recording(result_dir, "101", "ETHOSCOPE_101", "2023-04-14_09-30-00", 40, "2023-04-14 19:00:00 > 2023-04-14 22:10:00")
  metadata <- tempfile(fileext = ".csv")
  writeLines(c("machine_name,date,region_id,reference_hour", "ETHOSCOPE_101,2023-04-14,1,7", "ETHOSCOPE_101,2023-04-14,2,7"), metadata)
  load <- function(w, sd = NULL) {
    params <- list(velocity_correction_coef = 0.0048, min_time_immobile = 300, time_window_length = w, curate = TRUE,
                   FUN = unname(ANNOTATIONS[c("sleep annotation", "SD in-progress annotation")]))
    if (!is.null(sd)) params <- c(params, list(velocity_correction_coef_sd = 0.0048, min_time_immobile_sd = 60,
                                               time_window_length_sd = sd, intervals = list(interval_sd = "SD")))
    suppressWarnings(load_dataset(metadata, "local", "", result_dir, "", params)$data)
  }
  # every multiple of 5 s (3.15.1: 5, 15, 25... s lost or repeated half of the windows without SD parameters before)
  for (w in seq(5, 60, by = 5)) {
    out <- load(w)
    expect_equal(anyDuplicated(data.table::as.data.table(out), by = c("id", "t")), 0L)
    expect_true("sd_on" %in% names(out))
    for (fly in as.character(behavr::meta(out)$id)) expect_tiled(out[id == fly], c(w, w))
    expect_false(windows_incomplete(out))
    out <- load(10, w)
    for (fly in as.character(behavr::meta(out)$id)) expect_tiled(out[id == fly], c(10, w))
    expect_false(windows_incomplete(out))
  }
  # 35 s: complete since 3.15.1; data that looks like 70 s windows (35 s before 3.15.1) is not
  expect_false(windows_incomplete(load(35)))
  # scored every 10 s, without half of the windows: it looks as if it was every 20 s
  d <- suppressMessages(sleepr::sleep_annotation(behavr::toy_ethoscope_data(seed = 2, duration = behavr::days(2)), time_window_length = 10))
  expect_false(windows_incomplete(d))
  expect_true(windows_incomplete(d[t %% 20 == 0]))
  # 5 s windows repeated on a 10 s grid, as before 3.15.1
  d5 <- suppressMessages(sleepr::sleep_annotation(behavr::toy_ethoscope_data(seed = 2, duration = behavr::days(2)), time_window_length = 5))
  expect_false(windows_incomplete(d5))
  expect_true(windows_incomplete(d5[, .(id, t = floor(t / 10) * 10, asleep, moving)]))
  # windows longer than 60 s (35 s before 3.15.1 looked like 70 s)
  expect_true(windows_incomplete(d[t %% 70 == 0]))
  d15 <- suppressMessages(sleepr::sleep_annotation(behavr::toy_ethoscope_data(seed = 2, duration = behavr::days(2)), time_window_length = 15))
  expect_false(windows_incomplete(d15))
  expect_false(windows_incomplete(NULL))
  expect_false(windows_incomplete(d[, .(id, t)]))
})

test_that("the totals of a bin across the start of the SD count each window once, whatever its length (3.15.0)", {
  for (w in list(c(10, 10), c(10, 60), c(60, 10))) {
    d <- double_scored(sd = c(2400, 6000), w = w)
    out <- keep_one_scoring(d, ranges(2400, 6000), w)
    out[, `:=`(sum_distance = 0.5, n_points = 3L, midline_crosses = 1L, max_distance = t / 1e5)]
    rows <- plain(out)[, .(n = .N, last = max(max_distance) * 1e5), by = .(t = floor(t / 1800) * 1800)]
    for (fun in c("mean", "median", "max")) {
      b <- plain(bin_dataset(out, 30, SUMMARY_FUNCTIONS[[fun]]))
      expect_equal(b$t, rows$t)
      expect_equal(b$sum_distance, rows$n * 0.5)
      expect_equal(b$n_points, rows$n * 3L)
      expect_equal(b$midline_crosses, rows$n)
      expect_equal(b$max_distance, rows$last / 1e5)
    }
  }
})
