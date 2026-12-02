context("binning")

scored <- function() {
  dt <- behavr::toy_ethoscope_data(seed = 2, duration = behavr::days(2))
  suppressMessages(sleepr::sleep_annotation(dt))
}

test_that("bin_dataset gives the same result as behavr::bin_apply_all", {
  dt <- scored()
  for (fun in c("mean", "max", "median")) {
    new <- bin_dataset(dt, 30, SUMMARY_FUNCTIONS[[fun]])
    ref <- behavr::bin_apply_all(dt, y = "asleep", x = "t", x_bin_length = behavr::mins(30), FUN = SUMMARY_FUNCTIONS[[fun]])
    expect_true(behavr::is.behavr(new))
    expect_equal(nrow(new), nrow(ref))
    expect_equal(as.data.table(new)[order(t), asleep], as.data.table(ref)[order(t), asleep])
  }
})

test_that("bin_dataset summarises sd_on and the tube position", {
  dt <- scored()
  dt[, sd_on := t > behavr::hours(10) & t < behavr::hours(12)]
  binned <- bin_dataset(dt, 30, mean)
  expect_true(all(c("sd_on", "pareto", "interval") %in% names(binned)))
  expect_is(binned$sd_on, "logical")
  expect_equal(sum(binned$sd_on), 3) # 10:00-10:30 is not entirely under SD
})

test_that("bouts are computed separately in each interval (sessions saved before 3.5.0)", {
  dt <- scored()
  dt[, interval := ifelse(t > behavr::hours(10) & t < behavr::hours(14), "sd", "default")]
  bouts <- apply_by_interval(dt, bout_analysis)
  expect_setequal(unique(bouts$interval), c("default", "sd"))
  expect_true(all(bouts[interval == "sd", t] > behavr::hours(10) & bouts[interval == "sd", t] < behavr::hours(14)))
  expect_true(behavr::is.behavr(bouts))
})

test_that("P(Wake) and P(Doze) follow Wiggin et al. 2020", {
  # minutes: inactive, inactive, active, inactive, active, active
  active <- c(FALSE, FALSE, TRUE, FALSE, TRUE, TRUE)
  # inactive minutes except the last minute: 3, of which 2 are followed by an active minute
  expect_equal(leave_probability(active, FALSE), list(p = 2 / 3, n = 3L))
  # active minutes except the last minute: 2, of which 1 is followed by an inactive minute
  expect_equal(leave_probability(active, TRUE), list(p = 1 / 2, n = 2L))
  # no inactive minute: undefined
  expect_true(is.na(leave_probability(c(TRUE, TRUE), FALSE)$p))
})

test_that("P(Wake) is computed on 1 minute activity and left empty with too few minutes", {
  # 10 s windows: moving only in the first window of minutes 3 and 6
  d <- data.table::data.table(id = "a", interval = "default", t = seq(0, 3590, by = 10))
  d[, moving := t %in% c(120, 300)]
  p <- transition_probabilities(d, bin_length = 3600, min_minutes = 0)
  # 60 minutes, active at minutes 2 and 5: inactive minutes before the last = 57, 2 followed by activity
  expect_equal(p$n_inactive, 57L)
  expect_equal(p$p_wake, 2 / 57)
  expect_true(is.na(transition_probabilities(d, 3600, min_minutes = 5)$p_doze)) # only 2 active minutes
})

test_that("P(Wake) and P(Doze) do not count transitions across missing minutes", {
  # minutes 0, 1, 3, 4 (minute 2 missing, e.g. removed by curation): inactive, inactive, active, active
  active <- c(FALSE, FALSE, TRUE, TRUE)
  minute <- c(0, 60, 180, 240)
  # minute 1 is not followed by minute 2: only minute 0 is an opportunity, and it stays inactive
  expect_equal(leave_probability(active, FALSE, minute), list(p = 0, n = 1L))
  # without the times, minute 1 -> 3 would be counted as a wake transition
  expect_equal(leave_probability(active, FALSE), list(p = 1 / 2, n = 2L))

  d <- data.table::data.table(id = "a", interval = "default", t = seq(0, 290, by = 10))
  d[, moving := t >= 180]
  d <- d[!(t >= 120 & t < 180)] # remove minute 2
  p <- transition_probabilities(d, bin_length = 300, min_minutes = 0)
  expect_equal(p$p_wake, 0)
  expect_equal(p$n_inactive, 1L)
})

test_that("binned data has p_wake and p_doze", {
  binned <- bin_dataset(scored(), 30, mean)
  expect_true(all(c("p_wake", "p_doze", "n_inactive", "n_active") %in% names(binned)))
  expect_true(all(binned$p_wake >= 0 & binned$p_wake <= 1, na.rm = TRUE))
})

test_that("sleep_min counts the minutes asleep, not the missing data", {
  dt <- scored()
  binned <- data.table::as.data.table(bin_dataset(dt, 30, mean))
  expect_equal(binned$sleep_min, binned$asleep * 30) # full bins
  # the same with median: sleep_min does not depend on the summary function
  expect_equal(data.table::as.data.table(bin_dataset(dt, 30, stats::median))$sleep_min, binned$sleep_min)
  # half of a bin missing
  gap <- data.table::as.data.table(bin_dataset(dt[!(t >= behavr::hours(1) & t < behavr::hours(1.25))], 30, mean))
  full <- dt[t >= behavr::hours(1.25) & t < behavr::hours(1.5)]
  expect_equal(gap[t == behavr::hours(1), sleep_min], sum(full$asleep) * 10 / 60)
  # not for bouts (one row per bout)
  bouts <- bin_dataset(apply_by_interval(dt, bout_analysis), 30, mean, sleep_minutes = FALSE)
  expect_false("sleep_min" %in% names(bouts))
})

test_that("binned data has the day and phase of each bin", {
  binned <- data.table::as.data.table(bin_dataset(scored(), 30, mean))
  expect_equal(binned[t == behavr::hours(0), unique(day)], 1L)
  expect_equal(binned[t == behavr::hours(23.5), c(unique(day), unique(phase))], c("1", "D"))
  expect_equal(binned[t == behavr::hours(24), c(unique(day), unique(phase))], c("2", "L"))
  expect_equal(binned[t == behavr::hours(36), unique(phase)], "D")
})

test_that("the median of logical values works with any number of windows per bin", {
  # 3 windows in the first bin (median TRUE), 2 in the second (median 0.5)
  d <- data.table::data.table(id = "a", t = c(0, 10, 20, 300, 310), asleep = c(TRUE, TRUE, FALSE, TRUE, FALSE), key = "id")
  behavr::setbehavr(d, data.table::data.table(id = "a", key = "id"))
  expect_equal(bin_dataset(d, 5, SUMMARY_FUNCTIONS$median)$asleep, c(1, 0.5))
})

test_that("only the sleep bouts are used, and the wake bouts separate them", {
  d <- data.table::data.table(id = rep(c("a", "b"), each = 720), t = rep(seq(0, 7190, by = 10), 2), interval = "default")
  # a: asleep 0-600, 900-1500 and 3000-7200 (end of the data). b: never
  d[, asleep := id == "a" & (t < 600 | (t >= 900 & t < 1500) | t >= 3000)]
  data.table::setkey(d, id)
  behavr::setbehavr(d, data.table::data.table(id = c("a", "b"), key = "id"))
  expect_equal(nrow(all_bouts(d)), 6)
  for (sd_scored in c(FALSE, TRUE)) {
    if (sd_scored) behavr::setmeta(d, data.table::copy(behavr::meta(d))[, sd_scored := TRUE])
    b <- compute_bouts(d)
    expect_true(behavr::is.behavr(b))
    expect_equal(as.character(b$id), rep("a", 3))
    expect_equal(b$t, c(0, 900, 3000))
    # the last one is cut by the end of the data: up to the start of the last window
    expect_equal(b$duration, c(600, 600, 4190))
    expect_false("asleep" %in% names(b))
    binned <- bin_dataset(b, 30, mean, sleep_minutes = FALSE)
    expect_equal(binned$t, c(0, 1800))
    expect_equal(binned$duration, c(600, 4190))
  }
  # flies that never sleep
  none <- bin_dataset(compute_bouts(d[id == "b"]), 30, mean, sleep_minutes = FALSE)
  expect_equal(nrow(none), 0)
  expect_equal(nrow(bouts_shown(b, none, 1800)), 0)
})

test_that("the file with one row per bout gives the binned one", {
  dt <- scored()
  dt[, interval := "default"]
  bouts <- compute_bouts(dt)
  for (minutes in c(30, 45)) for (fun in c("mean", "median", "max")) {
    binned <- bin_dataset(bouts, minutes, SUMMARY_FUNCTIONS[[fun]], sleep_minutes = FALSE)
    # all, and with a filter of the plot
    for (shown in list(data.table::as.data.table(binned), data.table::as.data.table(binned)[day == 2 & phase == "D"])) {
      file <- export_table("bouts-one-per-row", bouts_shown(bouts, shown, minutes * 60))
      expect_equal(names(file), c("id", "t", "bout_duration_s"))
      again <- file[, .(x = SUMMARY_FUNCTIONS[[fun]](bout_duration_s)), by = .(id, t = floor(t / (minutes * 60)) * minutes * 60)]
      expected <- export_table("bouts", shown, y = "duration", fun = fun)
      data.table::setorderv(again, c("id", "t"))
      data.table::setorderv(expected, c("id", "t"))
      expect_equal(as.character(again$id), as.character(expected$id))
      expect_equal(again$t, expected$t)
      expect_equal(again$x, expected[[3]])
    }
  }
  expect_gt(nrow(file), 3)
})

test_that("the bouts listed follow the bout binning and the filters of the plot", {
  dt <- scored()
  dt[, interval := "default"]
  input_rv <- dataset_rv()
  testServer(function(id) {
    moduleServer(id, function(input, output, session) {
      binned <- binDataServer("bin", input_rv, preproc_FUN = compute_bouts)
      plot_rv <- dataset_rv()
      listed <- boutsShownServer("listed", plot_rv, binned)
    })
  }, {
    session$setInputs(`bin-summary_time_window` = 30, `bin-summary_FUN` = "mean")
    set_dataset(input_rv, dt, "my.csv")
    session$flushReact()
    expect_equal(binned$bin_length, 1800)
    set_dataset(plot_rv, data.table::as.data.table(binned$data), "my.csv")
    session$flushReact()
    expect_equal(nrow(listed$data), nrow(compute_bouts(dt)))
    set_dataset(plot_rv, data.table::as.data.table(binned$data)[day == 2], "my.csv")
    session$flushReact()
    expect_true(nrow(listed$data) > 0 && all(listed$data$t >= 86400))
  })
})
