context("errors without message (3.16.0)")

test_that("a req() in the variable of the summary reaches shiny as a silent error, not as an error without message", {
  d <- data.table::data.table(id = "a", t = c(0, 1800), asleep = c(0.5, 1))
  meta <- data.table::data.table(id = "a", key = "id")
  not_ready <- function() shiny::req(NULL)
  # before 3.16.0 data.table turned it into a simpleError with an empty message
  e <- tryCatch(summarise_flies(d, meta, not_ready()), error = function(e) e)
  expect_true(inherits(e, "shiny.silent.error"))
  e <- tryCatch(window_flies_text(d, not_ready(), "total", NULL), error = function(e) e)
  expect_true(inherits(e, "shiny.silent.error"))
  # safely lets it through (shiny then cancels the output quietly)
  expect_error(safely(summarise_flies(d, meta, not_ready()), "summarising the flies"), class = "shiny.silent.error")
})

test_that("an error without message is shown with an error id, and the log has the id and where it was raised", {
  shown <- character(0)
  testthat::with_mock(
    `shiny::showNotification` = function(ui, ...) { shown <<- c(shown, ui); invisible() },
    {
      logged <- trimws(testthat::capture_messages(r <- safely(stop(""), "summarising the flies")))
      expect_null(r)
      logged2 <- trimws(testthat::capture_messages(safely(stop("boom"), "binning the data")))
    }
  )
  expect_match(shown[1], "^Error while summarising the flies \\(no details were given\\)\\. Error id E-[0-9]{6}-[0-9a-f]{4}")
  id <- regmatches(shown[1], regexpr("E-[0-9]{6}-[0-9a-f]{4}", shown[1]))
  expect_match(logged, paste0("^\\[", id, "\\] Error without message while summarising the flies: .* raised in: "))
  expect_match(shown[2], "^Error while binning the data: boom \\(error id E-[0-9]{6}-[0-9a-f]{4}\\)$")
  expect_match(logged2, "^\\[E-[0-9]{6}-[0-9a-f]{4}\\] Error while binning the data: boom$")
})

test_that("a plot with a layer without its position is drawn without that layer, and an unusable plot says why", {
  d <- data.frame(t = c(0, 3600, 7200), asleep = c(0.1, 0.5, 0.9))
  gg <- ggplot2::ggplot(d, ggplot2::aes(t, asleep)) + ggplot2::geom_line() + ggetho::stat_ld_annotations()
  build <- ggplot2::ggplot_build(gg)
  expect_null(drop_broken_layers(build))
  # the LD shading without xmin, as in the log of 11 Dec 2026
  build$data[[2]]$xmin <- NULL
  fixed <- drop_broken_layers(build)
  expect_length(fixed$plot$layers, 1)
  expect_equal(attr(fixed, "dropped"), "GeomLD")
  png(tempfile()); on.exit(dev.off())
  expect_error(grid::grid.draw(ggplot2::ggplot_gtable(build)), "'x' and 'units' must have length > 0")
  expect_silent(grid::grid.draw(ggplot2::ggplot_gtable(fixed)))
  # a plot that cannot be drawn at all: the message in its place, the error with an id in the log
  bad <- ggplot2::ggplot(d, ggplot2::aes(t, asleep)) + ggplot2::geom_line()
  logged <- trimws(testthat::capture_messages(r <- plot_failed(simpleError("boom"), bad)))
  expect_null(r)
  expect_match(logged, "^\\[E-[0-9]{6}-[0-9a-f]{4}\\] Error while drawing a plot: boom \\| call NULL \\| layers: GeomLine \\| rows: 3$")
})
