context("scoring parameters")

test_that("SD parameters are only passed when requested", {
  testServer(scoringParamsServer, {
    session$setInputs(
      velocity_correction_coef = 0.0048, min_time_immobile = 300, time_window_length = 10,
      curate = TRUE, FUN = "sleep annotation", differentiate_SD = FALSE,
      velocity_correction_coef_sd = 0.003, min_time_immobile_sd = 60, time_window_length_sd = 10
    )
    p <- session$returned()
    expect_null(p$intervals)
    expect_null(p$min_time_immobile_sd)
    # sleepr::sleep_annotation with sum_distance (3.14.0), and the SD in-progress annotation: fixed since 3.16.2
    expect_identical(p$FUN, list(fsl_sleep_annotation, sd_inprogress_annotation))

    session$setInputs(differentiate_SD = TRUE)
    p <- session$returned()
    expect_equal(p$intervals, list(interval_sd = "SD"))
    expect_equal(p$min_time_immobile_sd, 60)
  })
})

test_that("the masking after an interaction is only passed when changed", {
  testServer(scoringParamsServer, {
    session$setInputs(velocity_correction_coef = 0.0048, min_time_immobile = 300, time_window_length = 10,
                      curate = TRUE, FUN = "sleep annotation", differentiate_SD = FALSE, masking_duration = 6)
    expect_null(session$returned()$masking_duration)
    session$setInputs(masking_duration = 0)
    expect_equal(session$returned()$masking_duration, 0)
    session$setInputs(differentiate_SD = TRUE, velocity_correction_coef_sd = 0.0048, min_time_immobile_sd = 300,
                      time_window_length_sd = 10, masking_duration_sd = 6)
    expect_equal(session$returned()$masking_duration_sd, 6)
  })
})

test_that("window lengths: multiples of 5 s from 5 to 60 s (3.15.1)", {
  for (suffix in c("", "_sd")) {
    slider <- as.character(scoringInputs(function(x) x, suffix))
    slider <- regmatches(slider, regexpr(sprintf('<input[^>]*id="time_window_length%s"[^>]*>', suffix), slider))
    for (x in c('data-min="5"', 'data-max="60"', 'data-from="10"', 'data-step="5"')) expect_match(slider, x, fixed = TRUE)
  }
})
