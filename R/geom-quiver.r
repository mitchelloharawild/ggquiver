#' Quiver plots for ggplot2
#'
#' @description
#' Displays the direction and length of vectors on a graph.
#'
#' @inheritParams ggplot2::layer
#' @param pivot The part of the arrow placed on the x and y position, as a proportion of its length: \code{0} (the default) for the tail, \code{0.5} for the middle, and \code{1} for the tip.
#' @param scale A multiplier for the length of the arrows, relative to the length set by \code{scale_to}. A value of \code{0} gives arrows of zero length.
#' @param scale_to What the arrows are scaled to when \code{scale = 1}:
#' \describe{
#' \item{\code{"auto"}}{(the default) uses \code{"spacing"} if the positions in every panel are regularly spaced along each axis, and \code{"data"} otherwise. Panels with a single position are ignored.}
#' \item{\code{"spacing"}}{makes the longest arrow in the layer as long as the smallest gap between x or y positions within any panel.}
#' \item{\code{"panel"}}{is like \code{"spacing"}, but calculated separately for each panel. The longest arrow in each panel fills that panel's smallest gap, so arrow lengths cannot be compared between panels.}
#' \item{\code{"data"}}{draws u and v in the units of the x and y axes.}
#' }
#' @param normalize If \code{FALSE} (the default), the length of each arrow is proportional to the magnitude of its vector. If \code{TRUE}, all arrows are drawn with equal length and keep their direction. Zero vectors always have zero length.
#' @param center,rescale,vecsize Deprecated, and replaced by other arguments. See the section on deprecated arguments.
#'
#' @section Scaling arrows across facets:
#' All panels of a faceted plot share one factor that converts the units of u and v into axis units, so vectors of 1 and 10 are drawn with lengths in the same ratio even if they are in different facets. The factor is measured in the units of the x and y axes, so panels with free scales can still show the same vector at different sizes. Use \code{scale_to = "panel"} to scale each panel separately.
#'
#' @section Vector fields from functions:
#' No special handling is needed to plot the vector field of a mathematical function: \code{u} and \code{v} are ordinary aesthetics, so a grid of coordinates from \code{expand.grid()} can be mapped through them directly, e.g. \code{aes(u = cos(x), v = sin(y))}. The automatic scaling (\code{scale_to = "auto"}) detects the spacing of the generated grid and sizes the arrows to fit, so the resolution of the grid can be changed freely without arrows overlapping. When \code{u} and \code{v} are more naturally computed together from a single \code{function(x, y)} (for example, a system of differential equations), evaluate it once over the grid and bind the result instead — see the spiral example below.
#'
#' @section Deprecated arguments:
#' These arguments give a warning, and cannot be used with the arguments that replace them.
#' \tabular{ll}{
#' \strong{Deprecated} \tab \strong{Replacement} \cr
#' \code{center = TRUE} \tab \code{pivot = 0.5} \cr
#' \code{center = FALSE} \tab \code{pivot = 0} \cr
#' \code{vecsize = NULL} \tab \code{scale_to = "auto"} \cr
#' \code{vecsize = 0} \tab \code{scale_to = "data"} \cr
#' \code{vecsize = k} \tab \code{scale_to = "spacing", scale = k} \cr
#' \code{rescale = TRUE} \tab No equivalent. Consider \code{normalize = TRUE}
#' }
#' \code{rescale = TRUE} standardises u and v with \code{\link[base]{scale}()}, which changes the direction of the arrows. \code{normalize = TRUE} gives arrows of equal length that keep their direction.
#'
#' @examples
#' library(ggplot2)
#' # Quiver plots of mathematical functions
#' field <- expand.grid(x=seq(0,pi,pi/12), y=seq(0,pi,pi/12))
#' ggplot(field, aes(x=x,y=y,u=cos(x),v=sin(y))) +
#'   geom_quiver()
#'
#' # Removing automatic scaling
#' ggplot(seals, aes(x=long, y=lat, u=delta_long, v=delta_lat)) +
#'   geom_quiver(scale_to="data") +
#'   borders("state")
#'
#' # Vector field from a joint function of x and y
#' spiral <- function(x, y) data.frame(u = -y - 0.3*x, v = x - 0.3*y)
#' field <- expand.grid(x=seq(-2,2,length.out=11), y=seq(-2,2,length.out=11))
#' field <- cbind(field, spiral(field$x, field$y))
#' ggplot(field, aes(x, y, u=u, v=v)) +
#'   geom_quiver()
#'
#' # Equal-length arrows centered on each point, coloured by speed
#' ggplot(field, aes(x, y, u=u, v=v, colour=after_stat(magnitude))) +
#'   geom_quiver(normalize=TRUE, pivot=0.5) +
#'   coord_equal()
#'
#' @importFrom ggplot2 layer
#'
#' @export
geom_quiver <- function(mapping = NULL, data = NULL,
                        stat = "quiver", position = "identity",
                        pivot = 0,
                        scale = 1,
                        scale_to = c("auto", "spacing", "panel", "data"),
                        normalize = FALSE,
                        na.rm = FALSE,
                        show.legend = NA,
                        inherit.aes = TRUE,
                        ...,
                        center = lifecycle::deprecated(),
                        rescale = lifecycle::deprecated(),
                        vecsize = lifecycle::deprecated()) {
  deprecated <- c(
    if (!missing(center)) list(center = center),
    if (!missing(rescale)) list(rescale = rescale),
    if (!missing(vecsize)) list(vecsize = vecsize)
  )
  supplied <- c(
    if (!missing(pivot)) "pivot", if (!missing(normalize)) "normalize",
    if (!missing(scale_to)) "scale_to", if (!missing(scale)) "scale"
  )
  check_deprecated("geom_quiver", deprecated, supplied, parent.frame())
  ggplot2::layer(
    data = data,
    mapping = mapping,
    stat = stat,
    geom = GeomQuiver,
    position = position,
    show.legend = show.legend,
    inherit.aes = inherit.aes,
    params = c(list(
      na.rm = na.rm,
      pivot = pivot,
      scale = scale,
      scale_to = match.arg(scale_to),
      normalize = normalize,
      ...
    ), deprecated)
  )
}

#' @rdname geom_quiver
#'
#' @export
GeomQuiver <- ggproto(
  "GeomQuiver", ggplot2::GeomSegment,
  draw_key = function(data, params, size) {
    # GeomSegment's draw_key already draws an arrowhead when an `arrow` is
    # present in params, but (unlike draw_panel) it never sees draw_panel's
    # default `arrow = grid::arrow()` unless the user set `arrow` explicitly
    # in the layer call. Fill in the same default here so quiver legend keys
    # look like arrows rather than plain lines.
    if (!"arrow" %in% names(params)) {
      params$arrow <- grid::arrow()
    }
    # The panel scales arrowhead length to each vector's length, but the key
    # has no such reference: an arrow sized for a full-length panel vector
    # (e.g. the default 0.25in) can dwarf the small legend key, especially
    # for "closed" arrowheads. Cap the key's arrowhead at a fraction of the
    # key size so it always reads as an arrow rather than a solid wedge.
    if (!is.null(params$arrow)) {
      max_length <- grid::unit(min(size) * 0.3, "mm")
      if (grid::convertUnit(params$arrow$length, "mm", valueOnly = TRUE) >
          grid::convertUnit(max_length, "mm", valueOnly = TRUE)) {
        params$arrow$length <- max_length
      }
    }
    ggplot2::GeomSegment$draw_key(data, params, size)
  },
  draw_panel = function(
    data, panel_params, coord,
    arrow = grid::arrow(),
    lineend = "butt"
  ) {
    # Arrow angles are only accurate for fixed-aspect coordinate systems.
    # Raise a console message if the angles are distorted by free aspect ratios.
    if (is.null(coord$aspect(panel_params))) {
      x_range <- panel_params$x.range
      y_range <- panel_params$y.range
      if (length(x_range) == 2 && length(y_range) == 2) {
        x_span <- diff(x_range)
        y_span <- diff(y_range)
        # Even a fairly small deviation from a 1:1 aspect ratio is enough to
        # visibly skew arrow angles, so this only tolerates spans that are
        # (nearly) equal rather than requiring some large mismatch.
        if (!is.na(x_span) && !is.na(y_span) && x_span > 0 && y_span > 0) {
          if (abs(x_span - y_span) > 0.01) {
            cli::cli_inform(c(
              "!" = "{.fn geom_quiver} arrow angles can be misleading with asymmetric aspect ratios.",
              "i" = "x and y are not drawn to the same scale, so on-screen arrow angles differ from the true angles.",
              "i" = "Use {.fn coord_fixed} or {.fn coord_equal} for accurate arrow angles."
            ))
          }
        }
      }
    }

    # Apply coordinate transformations to get proper arrow lengths
    if(inherits(coord, "CoordMap")) {
      # Workaround for CoordMap transform method not transforming xend and yend
      t_data <- coord$transform(data[c("x", "y")], panel_params)
      t_data[c("xend", "yend")] <- coord$transform(
        `colnames<-`(data[c("xend", "yend")], c("x", "y")),
        panel_params
      )
    } else {
      t_data <- coord$transform(data, panel_params)
    }
    
    arrow$length <- grid::unit(with(t_data, sqrt((x - xend) ^ 2 + (y - yend) ^ 2) * 0.5), "npc")

    # Re-use segments to produce arrows
    ggplot2::GeomSegment$draw_panel(
      data, panel_params, coord,
      arrow = arrow, lineend = lineend
    )
  }
)
