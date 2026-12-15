context("light and dark phases with any coordinates (3.17.5)")

ld_data <- function() {
  set.seed(1)
  d <- data.table::data.table(id = rep(1:5, each = 43), t = rep(seq(2.5 * 3600, by = 1800, length.out = 43), 5))
  d[, asleep := stats::runif(.N)]
  d
}

draws <- function(gg) {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  print(gg)
  TRUE
}

# the plot of the Sleep analysis tab (Pop etho) with the shading of the phases, as esquisse makes it
ld_plot <- function(d = ld_data(), height = 1) {
  ggplot2::ggplot(d, ggplot2::aes(t, asleep)) + ggetho::stat_pop_etho() +
    ggetho::stat_ld_annotations(color = NA, height = height, alpha = 0.2) + ggetho::scale_x_hours()
}

test_that("ggetho's GeomLD draws with ld_draw_panel once the package is loaded", {
  expect_identical(get("draw_panel", envir = get("GeomLD", envir = asNamespace("ggetho"))), ld_draw_panel)
  expect_true(is.function(ggetho_ld_draw_panel))
  expect_false(identical(ggetho_ld_draw_panel, ld_draw_panel))
  # loading it again changes nothing
  use_ld_draw_panel()
  expect_false(identical(ggetho_ld_draw_panel, ld_draw_panel))
})

test_that("the phases are drawn with flipped coordinates (the live error of 15 Dec 2026) and polar ones", {
  expect_true(draws(ld_plot() + ggplot2::coord_flip()))
  expect_true(draws(ld_plot(height = 0.05) + ggplot2::coord_flip()))
  expect_true(draws(ggplot2::ggplot(ld_data(), ggplot2::aes(t, asleep)) + ggplot2::geom_point() +
                      ggetho::stat_ld_annotations() + ggplot2::coord_flip()))
  expect_true(draws(ld_plot() + ggplot2::coord_polar()))
  # flipped: one box per phase, along the vertical axis
  b <- ggplot2::ggplot_build(ld_plot() + ggplot2::coord_flip())
  i <- which(vapply(b$plot$layers, function(l) inherits(l$geom, "GeomLD"), logical(1)))
  g <- ld_draw_panel(b$data[[i]], b$layout$panel_params[[1]], b$layout$coord, height = 1)
  expect_s3_class(g, "rect")
  expect_equal(length(g$y), nrow(b$data[[i]]))
  expect_equal(as.numeric(g$width), 1)
})

test_that("without flipped coordinates the phases are drawn by ggetho as before", {
  b <- ggplot2::ggplot_build(ld_plot())
  i <- which(vapply(b$plot$layers, function(l) inherits(l$geom, "GeomLD"), logical(1)))
  args <- list(b$data[[i]], b$layout$panel_params[[1]], b$layout$coord, ypos = "bottom", height = 1)
  ours <- do.call(ld_draw_panel, args)
  theirs <- do.call(ggetho_ld_draw_panel, args)
  ours$name <- theirs$name <- NULL
  expect_equal(ours, theirs)
})

test_that("a plot whose phases cannot be drawn is drawn without them", {
  geom <- get("GeomLD", envir = asNamespace("ggetho"))
  assign("draw_panel", function(...) stop("broken phases"), envir = geom)
  on.exit(assign("draw_panel", ld_draw_panel, envir = geom))
  expect_error(draws(ld_plot()), "broken phases")
  grDevices::pdf(NULL)
  out <- expect_message(print_on_screen(ld_plot()), "drawn without GeomLD: broken phases")
  grDevices::dev.off()
  expect_s3_class(out, "ggplot_build_gtable")
  expect_false(any(vapply(out$build$plot$layers, function(l) inherits(l$geom, "GeomLD"), logical(1))))
  expect_null(drop_ld_layers(ggplot2::ggplot_build(ggplot2::ggplot(ld_data(), ggplot2::aes(t, asleep)) + ggplot2::geom_point())))
})

test_that("X-axis limits of a time axis (hours) are kept: they were replaced by the hours axis", {
  call <- esquisse:::extend_gg_call(quote(ggplot2::ggplot(d)), x_unit = c(t = "hours"), x_limits = c(5, 10))
  expect_match(paste(deparse(call), collapse = ""), "scale_x_timeunit(limits = c(18000, 36000))", fixed = TRUE)
  call <- esquisse:::extend_gg_call(quote(ggplot2::ggplot(d)), x_unit = c(t = "hours"))
  expect_match(paste(deparse(call), collapse = ""), "scale_x_timeunit()", fixed = TRUE)
  gg <- ld_plot() + ggetho::scale_x_hours(limits = c(5, 10) * 3600)
  # the rows outside the limits are left out (warnings of ggplot2)
  b <- suppressWarnings(ggplot2::ggplot_build(gg))
  expect_equal(b$layout$panel_params[[1]]$x$limits, c(5, 10) * 3600)
  expect_true(suppressWarnings(draws(gg)))
  # esquisse: the rows left out by the limits are not reported (one message per layer at each render); other warnings are
  d <- ld_data()
  expect_silent(esquisse:::safe_ggplot(rlang::expr(ggplot2::ggplot(d, ggplot2::aes(t, asleep)) + ggplot2::geom_point() +
                                                    ggetho::scale_x_hours(limits = c(5, 10) * 3600)), data = list(d = d)))
  expect_warning(esquisse:::safe_ggplot(rlang::expr({ warning("something else"); ggplot2::ggplot(d) }), data = list(d = d)),
                 "something else")
})
