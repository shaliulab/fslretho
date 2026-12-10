context("variables binned with their own summary (3.15.0)")

own_scored <- function() {
  d <- data.table::data.table(id = "a", t = seq(0, 3599, by = 10))
  d[, `:=`(asleep = t >= 1800, moving = t < 1800, max_velocity = (t %% 100) / 10,
           sum_distance = (t %% 70) / 100, max_distance = (t %% 70) / 200, n_points = as.integer(t %% 30 / 10) + 1L,
           midline_crosses = as.integer(t %% 300 == 0), is_interpolated = FALSE)]
  # a window without frames in the first bin, and a bin of 10 minutes without any
  d[t == 50, `:=`(sum_distance = NA, max_distance = NA, n_points = 0L, midline_crosses = NA, is_interpolated = TRUE)]
  d[t >= 1200 & t < 1800, `:=`(sum_distance = NA, max_distance = NA, n_points = 0L, midline_crosses = NA)]
  data.table::setkey(d, id)
  behavr::setbehavr(d, data.table::data.table(id = "a", key = "id"))
  d
}

test_that("sum_distance, n_points and midline_crosses are the totals of the bin and max_distance its largest, whatever the summary function", {
  d <- own_scored()
  ref <- data.table::as.data.table(d)[, .(
    sum_distance = if (all(is.na(sum_distance))) NA_real_ else sum(sum_distance, na.rm = TRUE),
    max_distance = if (all(is.na(max_distance))) NA_real_ else max(max_distance, na.rm = TRUE),
    n_points = sum(n_points),
    midline_crosses = if (all(is.na(midline_crosses))) NA_integer_ else sum(midline_crosses, na.rm = TRUE)
  ), by = .(t = floor(t / 600) * 600)]
  for (fun in names(SUMMARY_FUNCTIONS)) {
    b <- data.table::as.data.table(bin_dataset(d, 10, SUMMARY_FUNCTIONS[[fun]]))
    expect_equal(b$t, ref$t)
    expect_equal(b$sum_distance, ref$sum_distance)
    expect_equal(b$max_distance, ref$max_distance)
    expect_equal(b$n_points, ref$n_points)
    expect_equal(b$midline_crosses, ref$midline_crosses)
    # whole numbers stay whole numbers (the filters list them)
    expect_is(b$n_points, "integer")
    expect_is(b$midline_crosses, "integer")
    # the bin of 20-30 min has no frames: the distances and crosses are empty, n_points 0
    expect_true(is.na(b[t == 1200, sum_distance]) && is.na(b[t == 1200, midline_crosses]) && is.na(b[t == 1200, max_distance]))
    expect_equal(b[t == 1200, n_points], 0L)
    # the other variables follow the summary function
    expect_equal(b$max_velocity, data.table::as.data.table(d)[, .(v = SUMMARY_FUNCTIONS[[fun]](max_velocity)), by = .(t = floor(t / 600) * 600)]$v)
  }
  # max_distance <= sum_distance in every bin
  b <- data.table::as.data.table(bin_dataset(d, 30, mean))
  expect_true(all(b$max_distance <= b$sum_distance))
  expect_equal(sum(b$sum_distance), sum(d$sum_distance, na.rm = TRUE))
  expect_equal(sum(b$midline_crosses), sum(d$midline_crosses, na.rm = TRUE))
  expect_equal(sum(b$n_points), sum(d$n_points))
})

test_that("the binned download keeps their names, and the average of flies and one value per fly do not sum again", {
  d <- own_scored()
  b <- bin_dataset(d, 30, mean)
  for (fun in c("mean", "max")) {
    out <- export_table("sleep-binned", b, "sum_distance", fun)
    expect_equal(names(out)[1:4], c("id", "t", "sum_distance", "interval"))
    expect_true(all(c("max_distance", "n_points", "midline_crosses") %in% names(out)))
    expect_false(any(grepl("(mean|max)_(sum_distance|max_distance|n_points|midline_crosses)", names(out))))
    expect_equal(out$sum_distance, data.table::as.data.table(b)$sum_distance)
  }
  avg <- export_table("sleep-binned-average", b, "midline_crosses", "mean")
  expect_equal(avg$midline_crosses, data.table::as.data.table(b)$midline_crosses)
  expect_equal(avg$n_flies, c(1L, 1L))
  # one value per fly: the mean of the bin totals, not their sum
  s <- summarise_flies(b, behavr::meta(d), "sum_distance")
  expect_equal(s$value, mean(data.table::as.data.table(b)$sum_distance))
  s <- summarise_flies(b, behavr::meta(d), "midline_crosses")
  expect_equal(s$value, mean(data.table::as.data.table(b)$midline_crosses))
})

test_that("the Y axis of the Sleep analysis plot says the units", {
  expect_equal(sleep_y_axis("sum_distance", 30, "max")$label, "Distance moved per 30 min bin (ROI widths)")
  expect_equal(sleep_y_axis("max_distance", 30, "mean")$label, "Largest step between frames in a 30 min bin (ROI widths)")
  expect_equal(sleep_y_axis("n_points", 60, "mean")$label, "Frames per 60 min bin")
  expect_equal(sleep_y_axis("midline_crosses", 30, "median")$var, "midline_crosses")
  expect_null(sleep_y_axis("midline_crosses", 30, "median")$factor)
  # asleep as before 3.15.0: minutes per bin with the mean only
  expect_equal(sleep_y_axis("asleep", 30, "mean"), list(var = "asleep", factor = 30, label = "Time asleep per 30 min bin (min)"))
  expect_null(sleep_y_axis("asleep", 30, "max"))
  expect_null(sleep_y_axis("moving", 30, "mean"))
  expect_null(sleep_y_axis(NULL, 30, "mean"))
  expect_equal(summary_label("sum_distance", "total"), "Distance moved per bin (ROI widths)")
  expect_equal(summary_label("midline_crosses", "L"), "Midline crosses per bin, light phase")
})
