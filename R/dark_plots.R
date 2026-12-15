#' Plots in the dark theme
#'
#' The theme is chosen in the browser (button #theme_toggle, see my_javascript.js), which tells the server in the input
#' fsl_theme. Every plot shown on screen (renderPlot of this package and of esquisse) is drawn by shiny's function
#' custom_print.ggplot; it is replaced by print_on_screen (see use_dark_plots), which in the dark theme draws the plot with dark colours:
#' dark background, light text, axes and grid (dark_plot_theme), and in the layers (dark_plot_layers) light instead of
#' black for what has no colour of its own, and nights (D phase) darker than days (L phase). The colours of the data
#' (e.g. one per genotype) are kept. In the light theme the plot is drawn as by shiny.
#'
#' Downloaded plots are made by ggsave (esquisse) or by the code of the reproducibility script, not by
#' custom_print.ggplot: they stay light whatever the theme shown.
#' @noRd
NULL

#' Colours of the plots in the dark theme (those of the dark theme of the app, see styles.css)
#' @noRd
DARK_PLOT <- list(
  background = "#1f252c", # --fsl-surface: the boxes the plots are in
  strip = "#2a323b",      # facet titles
  text = "#e1e6eb",       # --fsl-text
  line = "#a9b4bf",       # axes, ticks, borders: --fsl-text-muted
  grid = "#38424d",
  data = "#e1e6eb",       # points and lines drawn black in the light theme
  day = c(fill = "#ffffff", alpha = 0.12),
  night = c(fill = "#000000", alpha = 0.45)
)

#' Is the dark theme shown in the browser of this session?
#'
#' Read in the plot being drawn, so that the plot is drawn again when the theme changes.
#' @noRd
dark_plots_on <- function(session = shiny::getDefaultReactiveDomain()) {
  if (is.null(session)) return(FALSE)
  theme <- tryCatch(session$rootScope()$input$fsl_theme, error = function(e) NULL)
  identical(theme, "dark")
}

#' Relative luminance (0 black, 1 white) of colours; NA for missing or transparent colours
#' @noRd
luminance <- function(colours) {
  out <- rep(NA_real_, length(colours))
  ok <- !is.na(colours)
  if (!any(ok)) return(out)
  rgb <- grDevices::col2rgb(colours[ok], alpha = TRUE) / 255
  lin <- ifelse(rgb[1:3, , drop = FALSE] <= 0.03928, rgb[1:3, , drop = FALSE] / 12.92, ((rgb[1:3, , drop = FALSE] + 0.055) / 1.055)^2.4)
  l <- 0.2126 * lin[1, ] + 0.7152 * lin[2, ] + 0.0722 * lin[3, ]
  l[rgb[4, ] == 0] <- NA
  out[ok] <- l
  out
}

#' Is each colour a grey (no hue) darker than `below`?
#' @noRd
dark_grey <- function(colours, below) {
  l <- luminance(colours)
  grey <- rep(FALSE, length(colours))
  ok <- !is.na(l)
  if (any(ok)) {
    rgb <- grDevices::col2rgb(colours[ok])
    grey[ok] <- (apply(rgb, 2, max) - apply(rgb, 2, min)) <= 16
  }
  !is.na(l) & grey & l < below
}

#' The theme of a plot with the colours of the dark theme
#'
#' Only colours change: what is drawn (and what is blank) and the sizes and fonts stay those of the theme of the plot
#' (e.g. that chosen in esquisse, or ggprism's).
#' @return a theme to add to the plot
#' @noRd
dark_plot_theme <- function(gg) {
  # the complete theme of the plot: that of the plot over the default one
  th <- ggplot2::theme_get() + gg$theme
  known <- tryCatch(names(ggplot2::get_element_tree()), error = function(e) names(th))
  elements <- list()
  for (name in intersect(names(th), known)) {
    el <- th[[name]]
    # elements only (not e.g. legend.position or sizes)
    if (!inherits(el, "element")) next
    blank <- isTRUE(el$inherit.blank)
    if (inherits(el, "element_blank")) {
      # the plot needs a background, also where the light theme leaves it to the white of the image
      if (name == "plot.background") elements[[name]] <- ggplot2::element_rect(fill = DARK_PLOT$background, colour = NA)
    } else if (inherits(el, "element_text")) {
      elements[[name]] <- ggplot2::element_text(colour = DARK_PLOT$text, inherit.blank = blank)
    } else if (inherits(el, "element_line")) {
      elements[[name]] <- ggplot2::element_line(colour = if (grepl("grid", name)) DARK_PLOT$grid else DARK_PLOT$line,
                                                inherit.blank = blank)
    } else if (inherits(el, "element_rect")) {
      fill <- if (is.null(el$fill) || is.na(el$fill)) el$fill else if (startsWith(name, "strip")) DARK_PLOT$strip else DARK_PLOT$background
      # light borders were the colour of the background (e.g. the white edge of theme_grey's plot), dark ones lines
      colour <- if (is.null(el$colour) || is.na(el$colour)) el$colour else
        if (isTRUE(luminance(el$colour) > 0.5)) (if (startsWith(name, "strip")) DARK_PLOT$strip else DARK_PLOT$background) else DARK_PLOT$line
      elements[[name]] <- ggplot2::element_rect(fill = fill, colour = colour, inherit.blank = blank)
    }
  }
  do.call(ggplot2::theme, elements)
}

#' A colour given to a whole layer (not mapped to the data), readable on the dark background
#'
#' Dark greys (e.g. the black of geom_point) become light; dark colours with a hue (e.g. esquisse's default blue
#' #0C4C8A) are made lighter, with the same hue. Missing colours and the others stay as they are.
#' @noRd
dark_unmapped <- function(colours, grey_below, below) {
  out <- colours
  out[dark_grey(colours, grey_below)] <- DARK_PLOT$data
  l <- luminance(out)
  hued <- which(!is.na(l) & l < below & !dark_grey(out, grey_below))
  for (i in hued) out[i] <- lighter(out[i])
  out
}

#' The same colour (hue and chroma, in CIE Lab) with the lightness L = 65, keeping its alpha
#' @noRd
lighter <- function(colour, L = 65) {
  rgba <- grDevices::col2rgb(colour, alpha = TRUE)
  lab <- grDevices::convertColor(t(rgba[1:3, , drop = FALSE]) / 255, from = "sRGB", to = "Lab")
  lab[, 1] <- L
  rgb <- pmin(pmax(grDevices::convertColor(lab, from = "Lab", to = "sRGB"), 0), 1)
  grDevices::rgb(rgb[, 1], rgb[, 2], rgb[, 3], alpha = rgba[4, ] / 255)
}

#' Aesthetics mapped to the data in a layer of a plot
#' @noRd
mapped_aes <- function(plot, layer) {
  mapping <- layer$mapping
  if (isTRUE(layer$inherit.aes)) mapping <- c(mapping, plot$mapping)
  # a colour given to the layer (e.g. geom_line(colour = "red")) replaces that of the mapping
  setdiff(names(mapping), names(layer$aes_params))
}

#' The layers of a built plot with the colours of the dark theme
#'
#' Phases (ggetho's LD annotations) shaded over the plot: days lighter and nights darker than the background, drawn
#' under the data. Points,
#' lines and text with a colour of their own (not mapped to the data) that would be hard to see on dark are drawn
#' lighter (see dark_unmapped); the colours mapped to the data stay as they are (as in their legend).
#' @noRd
dark_plot_layers <- function(build) {
  plot <- build$plot
  for (i in seq_along(build$data)) {
    layer <- plot$layers[[i]]
    d <- build$data[[i]]
    if (nrow(d) == 0) next
    if (inherits(layer$geom, "GeomLD")) {
      # shading over the panel (not opaque boxes, e.g. a bar at the bottom, which are white and black already)
      shading <- !is.null(d$alpha) & !is.na(d$alpha) & d$alpha < 1
      if (!is.null(d$ld) && any(shading)) {
        day <- shading & d$ld == "L"
        night <- shading & d$ld == "D"
        d$fill[day] <- DARK_PLOT$day[["fill"]]
        d$alpha[day] <- as.numeric(DARK_PLOT$day[["alpha"]])
        d$fill[night] <- DARK_PLOT$night[["fill"]]
        d$alpha[night] <- as.numeric(DARK_PLOT$night[["alpha"]])
      }
    } else {
      mapped <- mapped_aes(plot, layer)
      if ("colour" %in% names(d) && !"colour" %in% mapped) d$colour <- dark_unmapped(as.character(d$colour), grey_below = 0.25, below = 0.12)
      if ("fill" %in% names(d) && !"fill" %in% mapped) d$fill <- dark_unmapped(as.character(d$fill), grey_below = 0.1, below = 0.08)
    }
    build$data[[i]] <- d
  }
  # the shading of the phases under the data (ggetho draws it over them): the darker nights do not dim the lines
  shading <- vapply(seq_along(build$data), function(i) {
    inherits(plot$layers[[i]]$geom, "GeomLD") && any(build$data[[i]]$alpha < 1, na.rm = TRUE)
  }, logical(1))
  if (any(shading)) {
    order <- c(which(shading), which(!shading))
    build$data <- build$data[order]
    build$plot$layers <- build$plot$layers[order]
  }
  build
}

#' A ggplot with the colours of the dark theme, built
#' @noRd
dark_plot_build <- function(gg) {
  dark_plot_layers(ggplot2::ggplot_build(gg + dark_plot_theme(gg)))
}

#' shiny's custom_print.ggplot (how renderPlot draws a ggplot), kept when it is replaced by print_on_screen
#' @noRd
shiny_print_ggplot <- NULL

#' Draw a ggplot on screen, dark in the dark theme (see the top of this file)
#'
#' Returns what shiny's method returns (the built plot and its gtable, for the clicks and hovers on the plot).
#' @noRd
print_on_screen <- function(x) {
  # since 3.16.0 a plot that cannot be drawn says so in its place (see plot_failed), instead of shiny's
  # "An error has occurred" (or, with sanitized errors, nothing useful)
  tryCatch({
    if (!dark_plots_on()) {
      if (is.function(shiny_print_ggplot)) return(shiny_print_ggplot(x))
      grid::grid.newpage()
      build <- ggplot2::ggplot_build(x)
    } else {
      grid::grid.newpage()
      build <- dark_plot_build(x)
    }
    gtable <- ggplot2::ggplot_gtable(build)
    grid::grid.draw(gtable)
    structure(list(build = build, gtable = gtable), class = "ggplot_build_gtable")
  }, error = function(e) {
    if (inherits(e, "shiny.silent.error")) stop(e)
    # a layer with rows but without its position (e.g. the LD shading without xmin, seen once in 3.15.0 while the
    # .db files were being synced): the plot without that layer
    # 3.17.5: or, if that is not it, the plot without the shading of the light and dark phases (the layer drawn by
    # ggetho, the one that failed with flipped coordinates until 3.17.5), saying so
    retry <- tryCatch({
      build <- if (dark_plots_on()) dark_plot_build(x) else ggplot2::ggplot_build(x)
      fixed <- drop_broken_layers(build)
      if (is.null(fixed)) fixed <- drop_ld_layers(build)
      if (is.null(fixed)) stop(e)
      grid::grid.newpage()
      gtable <- ggplot2::ggplot_gtable(fixed)
      grid::grid.draw(gtable)
      id <- error_id()
      message(sprintf("[%s] A plot was drawn without %s: %s", id, attr(fixed, "dropped"), conditionMessage(e)))
      if (identical(attr(fixed, "dropped"), "GeomLD") && !is.null(shiny::getDefaultReactiveDomain())) {
        shiny::showNotification(sprintf(paste("The plot is drawn without the shading of the light and dark phases: it could",
                                              "not be drawn with these plot options (%s, error %s)."), conditionMessage(e), id),
                                type = "warning", duration = 15, id = "fsl_plot_without_ld")
      }
      structure(list(build = fixed, gtable = gtable), class = "ggplot_build_gtable")
    }, error = function(e2) NULL)
    if (!is.null(retry)) return(retry)
    plot_failed(e, x)
  })
}

#' A built plot without its layers that have rows but lack the columns of their position (xmin, xmax... as their geom
#' requires): NULL if there are none
#' @param build a ggplot_build result
#' @return the build without those layers, with the names of their geoms in attribute "dropped"; or NULL
#' @noRd
drop_broken_layers <- function(build) {
  broken <- vapply(seq_along(build$data), function(i) {
    d <- build$data[[i]]
    geom <- build$plot$layers[[i]]$geom
    need <- intersect(c("x", "xmin", "xmax", "y", "ymin", "ymax"), geom$required_aes)
    if (inherits(geom, "GeomRect") || inherits(geom, "GeomLD")) need <- union(need, c("xmin", "xmax"))
    nrow(d) > 0 && length(need) > 0 && !all(need %in% names(d))
  }, logical(1))
  if (!any(broken)) return(NULL)
  dropped <- paste(vapply(build$plot$layers[broken], function(l) class(l$geom)[1], character(1)), collapse = ", ")
  build$data <- build$data[!broken]
  build$plot$layers <- build$plot$layers[!broken]
  attr(build, "dropped") <- dropped
  build
}

#' A built plot without its layers of light and dark phases (ggetho's GeomLD): NULL if it has none
#' @noRd
drop_ld_layers <- function(build) {
  ld <- vapply(build$plot$layers, function(l) inherits(l$geom, "GeomLD"), logical(1))
  if (!any(ld)) return(NULL)
  build$data <- build$data[!ld]
  build$plot$layers <- build$plot$layers[!ld]
  attr(build, "dropped") <- "GeomLD"
  build
}

#' Draw, in place of a plot, why it cannot be drawn, and write the error to the log with an id (see error_id)
#'
#' The user reads the id; an admin finds the error and the layers of the plot in the log (Logs panel).
#' @param e the error
#' @param gg the plot
#' @return NULL, invisibly
#' @noRd
plot_failed <- function(e, gg = NULL) {
  id <- error_id()
  layers <- if (inherits(gg, "ggplot")) paste(vapply(gg$layers, function(l) class(l$geom)[1], character(1)), collapse = ", ")
  rows <- if (inherits(gg, "ggplot") && is.data.frame(gg$data)) nrow(gg$data)
  message(sprintf("[%s] Error while drawing a plot: %s | call %s | layers: %s | rows: %s", id, conditionMessage(e),
                  paste(deparse(conditionCall(e), nlines = 1), collapse = ""), if (is.null(layers)) "?" else layers,
                  if (is.null(rows)) "?" else rows))
  dark <- tryCatch(dark_plots_on(), error = function(e) FALSE)
  grid::grid.newpage()
  if (dark) grid::grid.rect(gp = grid::gpar(col = NA, fill = "#1e1e1e"))
  grid::grid.text(
    paste0("This plot cannot be drawn with the data shown.\n",
           "Try another variable, geometry or filter, or fewer facets.\n",
           sprintf("(error id %s: an admin can find the details in the logs)", id)),
    gp = grid::gpar(fontsize = 14, col = if (dark) "#e6e6e6" else "#333333")
  )
  invisible(NULL)
}

#' Make renderPlot draw ggplots with print_on_screen (called when the package is loaded)
#'
#' shiny's drawPlot prints the value of renderPlot with print.ggplot <- custom_print.ggplot, the function of that name in
#' the namespace of shiny: it is replaced there by print_on_screen, which uses it for the light theme.
#' @noRd
use_dark_plots <- function() {
  shiny_ns <- asNamespace("shiny")
  current <- get0("custom_print.ggplot", envir = shiny_ns, inherits = FALSE)
  if (!is.function(current)) return(invisible(FALSE))
  if (!identical(current, print_on_screen)) {
    utils::assignInMyNamespace("shiny_print_ggplot", current)
    # (R warns that it changes a locked binding of shiny: that is what is meant)
    withCallingHandlers(
      utils::assignInNamespace("custom_print.ggplot", print_on_screen, ns = "shiny"),
      warning = function(w) if (grepl("locked binding", conditionMessage(w))) invokeRestart("muffleWarning")
    )
  }
  invisible(TRUE)
}

.onLoad <- function(libname, pkgname) {
  use_dark_plots()
  use_ld_draw_panel()
}
