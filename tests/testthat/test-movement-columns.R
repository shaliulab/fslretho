context("movement columns optional (3.16.0)")

movement_frames <- function() {
  t <- seq(0, 3599, by = 0.5)
  d <- data.table::data.table(id = "a", t = t, x = 0.5 + 0.3 * sin(t / 40), y = 0.5,
                              xy_dist_log10x1000 = as.integer(1000 * log10(0.004 + 0.01 * abs(sin(t / 40)))),
                              has_interacted = 0L, key = "id")
  d
}

test_that("without the switch the scoring has no max_distance, sum_distance, n_points, midline_crosses, and the rest is the same", {
  off <- fsl_sleep_annotation(movement_frames(), time_window_length = 10, velocity_correction_coef = 0.0048)
  on <- fsl_sleep_annotation(movement_frames(), time_window_length = 10, velocity_correction_coef = 0.0048,
                             movement_columns = TRUE)
  extra <- c("max_distance", "sum_distance", "n_points", "midline_crosses")
  expect_false(any(extra %in% names(off)))
  expect_true(all(extra %in% names(on)))
  # moving and max_velocity (the scoring) are there either way, with the same values
  same <- setdiff(names(on), extra)
  expect_equal(names(off), same)
  expect_equal(off, on[, same, with = FALSE])
  expect_true(all(c("moving", "max_velocity", "asleep") %in% names(off)))
  # the detector alone, for those who call it (default: with the columns, as in 3.15.0)
  expect_false("sum_distance" %in% names(fsl_max_velocity_detector(movement_frames(), 10, 0.0048, movement_columns = FALSE)))
  expect_true("sum_distance" %in% names(fsl_max_velocity_detector(movement_frames(), 10, 0.0048)))
  # a parameter that scopr passes (and in the cache key)
  expect_true("movement_columns" %in% attr(fsl_sleep_annotation, "parameters")())
})

test_that("the switch adds movement_columns to the parameters, and the margin only with it", {
  p <- list(velocity_correction_coef = 0.0048, min_time_immobile = 300, midline_margin = 0.04)
  off <- with_movement_settings(p, FALSE)
  expect_null(off$movement_columns)
  expect_null(off$midline_margin)
  expect_equal(off[c("velocity_correction_coef", "min_time_immobile")], p[c("velocity_correction_coef", "min_time_immobile")])
  expect_identical(with_movement_settings(p, NULL), off)
  on <- with_movement_settings(p, TRUE)
  expect_true(on$movement_columns)
  expect_equal(on$midline_margin, 0.04)
  # what is kept with the data and the sessions
  expect_equal(scoring_settings(on), list(movement_columns = TRUE, midline_margin = 0.04))
  expect_equal(scoring_settings(with_movement_settings(p[1:2], TRUE)), list(movement_columns = TRUE, midline_margin = DEFAULT_MIDLINE_MARGIN))
  expect_equal(scoring_settings(off), list(movement_columns = FALSE, midline_margin = NA_real_))
})

test_that("the settings of a dataset: kept with it, or from its columns for the sessions of 3.14.0 and 3.15.0", {
  d <- data.table::data.table(id = "a", t = 0, asleep = TRUE)
  expect_equal(data_scoring_settings(d), list(movement_columns = FALSE, midline_margin = NA_real_))
  d315 <- data.table::data.table(id = "a", t = 0, asleep = TRUE, sum_distance = 0.1, midline_crosses = 0L)
  expect_equal(data_scoring_settings(d315), list(movement_columns = TRUE, midline_margin = DEFAULT_MIDLINE_MARGIN))
  data.table::setattr(d315, "fsl_scoring", list(movement_columns = TRUE, midline_margin = 0.06))
  # saved in a session file and read back
  f <- tempfile(fileext = ".rds"); saveRDS(list(data = d315), f)
  expect_equal(data_scoring_settings(readRDS(f)$data), list(movement_columns = TRUE, midline_margin = 0.06))
  expect_equal(data_scoring_settings(NULL), list(movement_columns = FALSE, midline_margin = NA_real_))
})

test_that("the Load tab: the switch changes the parameters used (and so the flies are scored again)", {
  scoring <- reactiveVal(list(velocity_correction_coef = 0.0048, min_time_immobile = 300, time_window_length = 10,
                              curate = TRUE, FUN = list(fsl_sleep_annotation), midline_margin = 0.04))
  shiny::testServer(loadDataServer, args = list(reload = reactive(0), params = scoring, parent_session = NULL), {
    session$setInputs(movement_columns = FALSE)
    expect_null(used_params()$movement_columns)
    expect_null(used_params()$midline_margin)
    session$setInputs(movement_columns = TRUE)
    expect_true(used_params()$movement_columns)
    expect_equal(used_params()$midline_margin, 0.04)
  })
})
