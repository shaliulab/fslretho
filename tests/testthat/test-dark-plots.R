context("plots in the dark theme")

# a session whose browser shows the given theme
theme_session <- function(theme) {
  s <- shiny::MockShinySession$new()
  if (!is.null(theme)) s$setInputs(fsl_theme = theme)
  s
}
# draw a plot as renderPlot does (shiny's custom_print.ggplot), in a session with the given theme
draw <- function(gg, theme) {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  shiny::withReactiveDomain(theme_session(theme), shiny::isolate(shiny:::custom_print.ggplot(gg)))
}
element <- function(build, name) ggplot2::calc_element(name, ggplot2::theme_get() + build$plot$theme)
# colour seen of a fill drawn with alpha over the background of the dark plots
seen <- function(fill, alpha, bg = DARK_PLOT$background) {
  luminance(grDevices::rgb(t(alpha * grDevices::col2rgb(fill) + (1 - alpha) * grDevices::col2rgb(bg)), maxColorValue = 255))
}

days <- function() {
  set.seed(1)
  d <- data.frame(t = seq(0, 3 * 86400, by = 1800), id = factor(1))
  d$asleep <- stats::runif(nrow(d))
  d$genotype <- rep(c("A", "B"), length.out = nrow(d))
  d
}

test_that("renderPlot draws the ggplots with print_on_screen, and keeps shiny's function for the light theme", {
  # shiny draws the plots of renderPlot this way: if it changes, the plots would be light in the dark theme
  expect_true(any(grepl("print.ggplot <- custom_print.ggplot", deparse(shiny:::drawPlot), fixed = TRUE)))
  expect_identical(get("custom_print.ggplot", envir = asNamespace("shiny")), print_on_screen)
  expect_true(is.function(shiny_print_ggplot))
  expect_identical(environmentName(environment(shiny_print_ggplot)), "shiny")
  # loading the package again does not lose shiny's method
  use_dark_plots()
  expect_identical(environmentName(environment(shiny_print_ggplot)), "shiny")
})

test_that("light theme (or no theme said, or no session): the plot is drawn exactly as before", {
  gg <- raw_plot(days(), "asleep", NULL, ggetho::geom_pop_etho())
  grDevices::pdf(NULL)
  before <- shiny_print_ggplot(gg)
  grDevices::dev.off()
  for (theme in list("light", NULL)) {
    now <- draw(gg, theme)
    expect_identical(now$build$data, before$build$data)
    expect_identical(now$build$plot$theme, before$build$plot$theme)
    expect_s3_class(now, "ggplot_build_gtable")
  }
  grDevices::pdf(NULL)
  expect_identical(print_on_screen(gg)$build$data, before$build$data)
  grDevices::dev.off()
})

test_that("dark theme: dark background, light text, axes and grid, with the plots of the app and esquisse's themes", {
  d <- days()
  plots <- list(
    raw = raw_plot(d, "asleep", NULL, ggetho::geom_pop_etho()),
    grey = ggplot2::ggplot(d, ggplot2::aes(t, asleep)) + ggplot2::geom_point() + ggplot2::facet_wrap("genotype"),
    minimal = ggplot2::ggplot(d, ggplot2::aes(t, asleep)) + ggplot2::geom_line() + ggplot2::theme_minimal() +
      ggplot2::labs(title = "a title"),
    bw = ggplot2::ggplot(d, ggplot2::aes(genotype, asleep)) + ggplot2::geom_boxplot() + ggplot2::theme_bw() +
      ggplot2::facet_wrap("id")
  )
  for (name in names(plots)) {
    b <- draw(plots[[name]], "dark")$build
    expect_identical(element(b, "plot.background")$fill, DARK_PLOT$background, info = name)
    for (text in c("axis.text.x", "axis.text.y", "axis.title.x", "axis.title.y", "plot.title", "legend.text", "strip.text.x")) {
      expect_identical(element(b, text)$colour, DARK_PLOT$text, info = paste(name, text))
    }
    grid <- element(b, "panel.grid.major.x")
    if (!inherits(grid, "element_blank")) expect_identical(grid$colour, DARK_PLOT$grid, info = name)
    panel <- element(b, "panel.background")
    if (!inherits(panel, "element_blank") && !is.na(panel$fill)) expect_identical(panel$fill, DARK_PLOT$background, info = name)
    # every colour of lines and text of the theme is light on dark
    th <- ggplot2::theme_get() + b$plot$theme
    for (el in names(th)) {
      e <- tryCatch(ggplot2::calc_element(el, th), error = function(e) NULL)
      if (inherits(e, c("element_text", "element_line")) && !is.null(e$colour) && !is.na(e$colour)) {
        # the grid subtle (lighter than the background), the rest light
        expect_gt(luminance(e$colour), if (grepl("grid", el)) luminance(DARK_PLOT$background) else 0.15, label = paste(name, el))
      }
    }
  }
  # the strips of the facets
  b <- draw(plots$grey, "dark")$build
  expect_identical(element(b, "strip.background")$fill, DARK_PLOT$strip)
})

test_that("dark theme: only colours change, not what is drawn (blank stays blank) nor the sizes", {
  gg <- ggplot2::ggplot(days(), ggplot2::aes(t, asleep)) + ggplot2::geom_line() + ggplot2::theme_minimal(base_size = 17)
  light <- draw(gg, "light")$build
  dark <- draw(gg, "dark")$build
  for (name in c("axis.ticks", "axis.ticks.x", "axis.line", "axis.line.x", "panel.border", "panel.background")) {
    expect_identical(inherits(element(dark, name), "element_blank"), inherits(element(light, name), "element_blank"), info = name)
  }
  expect_identical(element(dark, "axis.text.x")$size, element(light, "axis.text.x")$size)
  expect_identical(element(dark, "plot.title")$size, element(light, "plot.title")$size)
  # ggprism's axes (lines and ticks drawn) stay drawn, in light
  prism <- draw(raw_plot(days(), "asleep", NULL), "dark")$build
  expect_false(inherits(element(prism, "axis.line.x"), "element_blank"))
  expect_identical(element(prism, "axis.line.x")$colour, DARK_PLOT$line)
  expect_identical(element(prism, "axis.line.x")$size, element(draw(raw_plot(days(), "asleep", NULL), "light")$build, "axis.line.x")$size)
})

test_that("dark theme: nights are darker than days, and both differ from the background", {
  gg <- raw_plot(days(), "asleep", NULL, ggetho::geom_pop_etho())
  ld <- function(b) b$data[[which(vapply(b$plot$layers, function(l) inherits(l$geom, "GeomLD"), logical(1)))]]
  dark <- ld(draw(gg, "dark")$build)
  expect_setequal(unique(dark$ld), c("L", "D"))
  day <- dark[dark$ld == "L", ][1, ]
  night <- dark[dark$ld == "D", ][1, ]
  bg <- luminance(DARK_PLOT$background)
  expect_gt(seen(day$fill, day$alpha), bg)
  expect_lt(seen(night$fill, night$alpha), bg)
  # clearly: at least 1.3 times the contrast
  expect_gt((seen(day$fill, day$alpha) + 0.05) / (seen(night$fill, night$alpha) + 0.05), 1.3)
  # under the data in the dark theme (first layer), over them in the light one (as ggetho draws them)
  is_ld <- function(b) vapply(b$plot$layers, function(l) inherits(l$geom, "GeomLD"), logical(1))
  dark_build <- draw(gg, "dark")$build
  light_build <- draw(gg, "light")$build
  expect_identical(is_ld(dark_build), c(TRUE, FALSE))
  expect_identical(is_ld(light_build), c(FALSE, TRUE))
  # each layer keeps its own data
  expect_true(all(c("xmin", "xmax", "ld") %in% names(dark_build$data[[1]])))
  expect_identical(dark_build$data[[2]][, c("x", "y")], light_build$data[[1]][, c("x", "y")])
  # the light theme as before (white days, black nights, alpha of the plot)
  light <- ld(draw(gg, "light")$build)
  expect_identical(unique(light$fill[light$ld == "L"]), "white")
  expect_identical(unique(light$fill[light$ld == "D"]), "black")
  expect_identical(unique(light$alpha), 0.2)
  # opaque LD bars (e.g. at the bottom) are not changed: white days, black nights
  bar <- ggplot2::ggplot(days(), ggplot2::aes(t, asleep)) + ggplot2::geom_line() + ggetho::stat_ld_annotations()
  b <- ld(draw(bar, "dark")$build)
  expect_identical(b$fill, ld(draw(bar, "light")$build)$fill)
})

test_that("dark theme: what is black for lack of a colour is drawn light, dark given colours lighter; the colours of the data are kept", {
  d <- days()
  unmapped <- ggplot2::ggplot(d, ggplot2::aes(t, asleep)) + ggplot2::geom_point() + ggplot2::geom_text(ggplot2::aes(label = id))
  b <- draw(unmapped, "dark")$build
  expect_identical(unique(b$data[[1]]$colour), DARK_PLOT$data)
  expect_identical(unique(b$data[[2]]$colour), DARK_PLOT$data)
  # colours mapped to the data (also through the plot's mapping), and colours given (with a hue), as in the light theme
  mapped <- ggplot2::ggplot(d, ggplot2::aes(t, asleep, colour = genotype, fill = genotype)) +
    ggplot2::geom_point() + ggplot2::geom_line(colour = "#0C4C8A") +
    ggplot2::scale_colour_manual(values = c(A = "black", B = "#E41A1C")) + ggplot2::scale_fill_manual(values = c(A = "black", B = "red"))
  dark <- draw(mapped, "dark")$build
  light <- draw(mapped, "light")$build
  expect_identical(dark$data[[1]]$colour, light$data[[1]]$colour)
  expect_identical(dark$data[[1]]$fill, light$data[[1]]$fill)
  # a dark colour given to a layer (esquisse's default blue): lighter, same hue
  given <- unique(dark$data[[2]]$colour)
  expect_length(given, 1)
  expect_gt(luminance(given), 0.2)
  hue <- function(col) { lab <- grDevices::convertColor(t(grDevices::col2rgb(col)) / 255, from = "sRGB", to = "Lab"); atan2(lab[, 3], lab[, 2]) }
  expect_lt(abs(hue(given) - hue("#0C4C8A")), 0.1)
  expect_identical(unique(light$data[[2]]$colour), "#0C4C8A")
  # colours given that are readable already are kept
  red <- draw(ggplot2::ggplot(d, ggplot2::aes(t, asleep)) + ggplot2::geom_line(colour = "#E41A1C"), "dark")$build
  expect_identical(unique(red$data[[1]]$colour), "#E41A1C")
  # the default line of geom_pop_etho (blue) and its grey ribbon are kept
  pop <- draw(raw_plot(d, "asleep", NULL, ggetho::geom_pop_etho()), "dark")$build
  pop_light <- draw(raw_plot(d, "asleep", NULL, ggetho::geom_pop_etho()), "light")$build
  # (in the dark theme the layer of the phases is first, under the data)
  expect_identical(pop$data[[2]]$colour, pop_light$data[[1]]$colour)
  expect_identical(pop$data[[2]]$fill, pop_light$data[[1]]$fill)
})

test_that("the theme is read in the plot being drawn, so that the plot is drawn again when it changes", {
  s <- theme_session("light")
  r <- shiny::reactive(dark_plots_on(s))
  expect_false(shiny::isolate(r()))
  s$setInputs(fsl_theme = "dark")
  expect_true(shiny::isolate(r()))
  # from a module, it is the theme of the browser (the input of the whole session)
  shiny::testServer(function(input, output, session) NULL, {
    session$setInputs(fsl_theme = "dark")
    shiny::moduleServer("inner", function(input, output, session) {
      expect_true(dark_plots_on(session))
    })
  })
  expect_false(dark_plots_on(NULL))
})

test_that("downloaded plots stay light in the dark theme (ggsave does not draw with print_on_screen)", {
  gg <- raw_plot(days(), "asleep", NULL, ggetho::geom_pop_etho())
  dark_bg <- paste(sprintf("%.3f", grDevices::col2rgb(DARK_PLOT$background) / 255), collapse = " ")
  pdf_text <- function(f) paste(readLines(f, warn = FALSE), collapse = "\n")
  saved <- tempfile(fileext = ".pdf")
  shiny::withReactiveDomain(theme_session("dark"), shiny::isolate(
    ggplot2::ggsave(saved, gg, device = "pdf", width = 6, height = 4, compress = FALSE)
  ))
  expect_false(grepl(paste(dark_bg, "scn"), pdf_text(saved), fixed = TRUE, useBytes = TRUE))
  # while on screen it is dark
  shown <- tempfile(fileext = ".pdf")
  grDevices::pdf(shown, width = 6, height = 4, compress = FALSE)
  shiny::withReactiveDomain(theme_session("dark"), shiny::isolate(shiny:::custom_print.ggplot(gg)))
  grDevices::dev.off()
  expect_true(grepl(paste(dark_bg, "scn"), pdf_text(shown), fixed = TRUE, useBytes = TRUE))
})
