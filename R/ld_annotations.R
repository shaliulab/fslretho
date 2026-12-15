#' ggetho's draw_panel of the light and dark phases (GeomLD), kept when it is replaced by ld_draw_panel
#' @noRd
ggetho_ld_draw_panel <- NULL

#' The light and dark phases (ggetho's GeomLD) drawn with any coordinates
#'
#' ggetho draws the boxes of the phases from their xmin and xmax once the coordinates are applied. With the coordinates
#' flipped (Plot options of the plots, coord_flip), these are named ymin and ymax: grid got no position and the whole plot
#' failed ("'x' and 'units' must have length > 0", 15 Dec 2026). With polar coordinates ggetho needs plyr, which is not
#' installed. Flipped: the phases are drawn along the time axis, now vertical (a band on the left, or across the panel
#' when their height is 1). Polar: they are not drawn. Otherwise ggetho's drawing is used as it is.
#' @noRd
ld_draw_panel <- function(data, panel_params, coord, ypos = "bottom", height = 0.03) {
  if (inherits(coord, "CoordFlip")) {
    coords <- coord$transform(data, panel_params)
    # as ggetho: from the bottom (here the left) up to height, or down from the top (here the right)
    from <- if (ypos == "top") 1 - height else 0
    return(grid::rectGrob(
      grid::unit(from, "npc"), coords$ymin,
      width = grid::unit(height, "npc"), height = coords$ymax - coords$ymin,
      default.units = "native", just = c("left", "bottom"),
      gp = grid::gpar(col = coords$colour, fill = ggplot2::alpha(coords$fill, coords$alpha),
                      lwd = coords$size * ggplot2::.pt, lty = coords$linetype, lineend = "butt"),
      name = grid::grobName(prefix = "geom_ld")
    ))
  }
  if (!coord$is_linear()) return(ggplot2::zeroGrob())
  ggetho_ld_draw_panel(data, panel_params, coord, ypos = ypos, height = height)
}

#' Make ggetho's GeomLD draw with ld_draw_panel (called when the package is loaded)
#'
#' The plots of esquisse add the phases with ggetho::stat_ld_annotations: its GeomLD is changed in place, so that the plots
#' on screen and those downloaded (ggsave) both get it.
#' @noRd
use_ld_draw_panel <- function() {
  geom <- tryCatch(get("GeomLD", envir = asNamespace("ggetho")), error = function(e) NULL)
  if (!is.environment(geom)) return(invisible(FALSE))
  current <- get0("draw_panel", envir = geom, inherits = FALSE)
  if (!is.function(current)) return(invisible(FALSE))
  if (!identical(current, ld_draw_panel)) {
    utils::assignInMyNamespace("ggetho_ld_draw_panel", current)
    assign("draw_panel", ld_draw_panel, envir = geom)
  }
  invisible(TRUE)
}
