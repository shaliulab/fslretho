context("every annotation of the Load tab, with the sleep one (3.16.1)")

plain_dt <- function(d) data.table::as.data.table(d)

# an SD fly and a control in one recording, another recording without SD; with or without body_movement
annotation_recordings <- function(body_movement) {
  result_dir <- tempfile("results")
  write_recording(result_dir, "101", "ETHOSCOPE_101", "2023-04-14_09-30-00", 30, "2023-04-14 19:00:00 > 2023-04-14 22:10:00",
                  body_movement = body_movement)
  write_recording(result_dir, "102", "ETHOSCOPE_102", "2023-04-14_09-40-00", 30, body_movement = body_movement)
  metadata <- tempfile(fileext = ".csv")
  writeLines(c("machine_name,date,region_id,reference_hour,genotype", "ETHOSCOPE_101,2023-04-14,1,7,sd",
               "ETHOSCOPE_101,2023-04-14,2,7,sd", "ETHOSCOPE_102,2023-04-14,1,7,control"), metadata)
  list(result_dir = result_dir, metadata = metadata)
}

load_annotations <- function(r, annotations, movement, w = 15, sd_w = NULL) {
  params <- list(velocity_correction_coef = 0.0048, min_time_immobile = 300, time_window_length = w, curate = TRUE,
                 FUN = unname(ANNOTATIONS[annotations]))
  if (!is.null(sd_w)) params <- c(params, list(velocity_correction_coef_sd = 0.0048, min_time_immobile_sd = 60,
                                               time_window_length_sd = sd_w, intervals = list(interval_sd = "SD")))
  params <- with_movement_settings(params, movement)
  l <- suppressMessages(link_dataset(r$metadata, "local", "", r$result_dir, ""))
  suppressWarnings(suppressMessages(load_linked(l$linked, l$monitor, params)))
}

test_that("the parameters of the annotations of the list differ in number: scopr failed with all of them but one", {
  n <- vapply(ANNOTATIONS, function(f) length(annotation_parameters(f)), integer(1))
  expect_true(length(unique(n)) > 1)
  # scopr (load_row) gathers them like this: a list, the cause of "invalid subscript type 'list'"
  expect_true(is.list(sapply(unname(ANNOTATIONS[c("sleep annotation", "distance annotation")]), function(f) attr(f, "parameters")())))
  # combined, they are one function with all the parameters
  combined <- combine_annotations(unname(ANNOTATIONS))
  expect_true(is.function(combined))
  expect_setequal(attr(combined, "parameters")(), unique(unlist(lapply(ANNOTATIONS, annotation_parameters))))
  expect_true(all(c("asleep", "sd_on", "microbehavior") %in% attr(combined, "variables")()))
  # one annotation, or none: as before (the same cache key)
  one <- unname(ANNOTATIONS["sleep annotation"])
  expect_identical(combine_annotations(one), one)
  expect_null(combine_annotations(NULL))
  expect_identical(combine_annotations(fsl_sleep_annotation), fsl_sleep_annotation)
})

for (body in c(FALSE, TRUE)) {
  test_that(sprintf("every annotation with the sleep one, %s body_movement: 15 s windows, SD fly, switch on and off", if (body) "with" else "without"), {
    r <- annotation_recordings(body)
    base <- c("sleep annotation", "SD in-progress annotation")
    for (movement in c(FALSE, TRUE)) for (sd_w in list(NULL, 15)) {
      ref <- load_annotations(r, base, movement, sd_w = sd_w)
      ref_dt <- plain_dt(ref$data)
      for (a in setdiff(names(ANNOTATIONS), base)) {
        label <- sprintf("%s, movement %s, SD scoring %s, body_movement %s", a, movement, !is.null(sd_w), body)
        out <- load_annotations(r, c(base, a), movement, sd_w = sd_w)
        d <- plain_dt(out$data)
        expect_equal(sort(as.character(unique(d$id))), sort(as.character(unique(ref_dt$id))), info = label)
        expect_equal(nrow(behavr::meta(out$data)), 3, info = label)
        expect_equal(anyDuplicated(d, by = c("id", "t")), 0L, info = label)
        expect_false(windows_incomplete(out$data), info = label)
        # every window of 15 s, the sleep the same as without the extra annotation
        expect_equal(d[, .(id, t, asleep, moving, sd_on)], ref_dt[, .(id, t, asleep, moving, sd_on)], info = label)
        expect_true(any(d$sd_on) && "sd" %in% as.character(behavr::meta(out$data)$genotype), info = label)
        expect_equal("max_distance" %in% names(d), movement, info = label)
        if (a == "distance annotation") {
          expect_true(all(c("sum_movement", "micromovement") %in% names(d)), info = label)
          expect_true(mean(!is.na(d$sum_movement)) > 0.95, info = label)
          expect_length(out$warnings[grepl("Microbehavior", out$warnings)], 0)
          # summarised in the bins too, so it can be plotted (Sleep tab)
          binned <- plain_dt(bin_dataset(out$data, 30, mean))
          expect_true("sum_movement" %in% names(binned), info = label)
          expect_true(all(binned$sum_movement >= 0, na.rm = TRUE) && any(binned$sum_movement > 0, na.rm = TRUE), info = label)
        }
        if (a == "Microbehavior annotation") {
          if (body) {
            expect_true(all(c("microbehavior", "micromovement") %in% names(d)), info = label)
            expect_true(mean(!is.na(d$microbehavior)) > 0.95, info = label)
            # integrated with the sleep: only while asleep
            expect_false(any(d$microbehavior & !d$asleep, na.rm = TRUE), info = label)
            expect_length(out$warnings[grepl("Microbehavior", out$warnings)], 0)
          } else {
            # the flies load, without it, and the Load tab says why
            expect_false("microbehavior" %in% names(d), info = label)
            expect_true(any(grepl("Microbehavior annotation was not computed", out$warnings)), info = label)
          }
        }
      }
      # all of them together
      out <- load_annotations(r, names(ANNOTATIONS), movement, sd_w = sd_w)
      d <- plain_dt(out$data)
      expect_equal(d[, .(id, t, asleep)], ref_dt[, .(id, t, asleep)])
      expect_true(all(c("sum_movement", if (body) "microbehavior") %in% names(d)))
    }
  })
}

test_that("an annotation alone: the distance one loads; the Microbehavior one without body_movement says why it cannot", {
  r <- annotation_recordings(FALSE)
  d <- plain_dt(load_annotations(r, "distance annotation", FALSE)$data)
  expect_true("sum_movement" %in% names(d))
  expect_error(load_annotations(r, "Microbehavior annotation", FALSE), "needs a body_movement column")
  expect_null(missing_annotations_warning(unname(ANNOTATIONS["sleep annotation"]), d))
})
