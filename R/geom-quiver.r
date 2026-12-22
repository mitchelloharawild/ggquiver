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
#' \item{\code{"auto"}}{(the default) uses \code{"spacing"} if the positions in every panel are regularly spaced along each axis (with gaps that differ by at most 2\%), and \code{"data"} otherwise. Panels with a single position are ignored.}
#' \item{\code{"spacing"}}{makes the longest arrow in the layer as long as the smallest gap between x or y positions within any panel.}
#' \item{\code{"panel"}}{is like \code{"spacing"}, but calculated separately for each panel. The longest arrow in each panel fills that panel's smallest gap, so arrow lengths cannot be compared between panels.}
#' \item{\code{"data"}}{draws u and v in the units of the x and y axes.}
#' }
#' @param normalize If \code{FALSE} (the default), the length of each arrow is proportional to the magnitude of its vector. If \code{TRUE}, all arrows are drawn with equal length and keep their direction. Zero vectors always have zero length.
#' @param head_size The length of the arrowheads, which is one of:
#' \itemize{
#' \item A number, as a multiple of the drawn line width. The default is \code{5}, so heads grow with the \code{linewidth} aesthetic.
#' \item A \code{\link[grid]{unit}()} for a fixed size, such as \code{unit(2, "mm")}.
#' \item \code{\link[ggplot2]{rel}()} for a proportion of each arrow's drawn length, such as \code{rel(0.3)}.
#' \item A \code{function(length, linewidth)} returning the size of each head in millimetres. It is called with the drawn length and line width of each arrow, also in millimetres.
#' }
#' Heads sized with a number or \code{unit()} are at most half the length of their arrow, so that short arrows keep their shape. The sizes from \code{rel()} and functions are used as given. The stats also accept \code{head_size}.
#' @param center,rescale,vecsize Deprecated, and replaced by other arguments. See the section on deprecated arguments.
#'
#' @section Scaling arrows across facets:
#' All panels of a faceted plot share one factor that converts the units of u and v into axis units, so vectors of 1 and 10 are drawn with lengths in the same ratio even if they are in different facets. The factor is measured in the units of the x and y axes, so panels with free scales can still show the same vector at different sizes. Use \code{scale_to = "panel"} to scale each panel separately.
#'
#' @section Date and time axes:
#' Positions on date, time and discrete axes are treated as numbers: days since 1970-01-01 for dates, seconds since 1970-01-01 UTC for date-times, seconds since midnight for times of day, and 1, 2, 3, ... for discrete values. Arrows can start and end between whole days.
#'
#' Arrows are measured in the same units, so \code{u = 2} is 2 days on a date axis when \code{scale_to = "data"}. The exception is date-times when arrows are scaled to the spacing of the data. Gaps and arrows along these axes are then measured in seconds, minutes, hours or days: the largest of these that is no longer than the smallest gap in any panel. For example, a gap in hourly data has a length of 1.
#'
#' @section Arrowheads:
#' The style of the arrowheads is set with \code{arrow = \link[grid]{arrow}()}, which controls their angle, which ends they are drawn on, and whether they are closed. Use \code{arrow = NULL} to draw lines without heads. The size of the heads is set with \code{head_size}, and the \code{length} given to \code{arrow()} is not used.
#'
#' Sizes are calculated when the plot is drawn, so they suit the size of the plot. The default is the same as \code{head_size = function(length, linewidth) pmin(5 * linewidth, 0.5 * length)}. Functions can describe other rules, such as heads that are a proportion of the arrow's length but always between 1 and 4 mm: \code{function(length, linewidth) pmin(pmax(0.2 * length, 1), 4)}.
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
                        head_size = 5,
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
      head_size = head_size,
      ...
    ), deprecated)
  )
}

#' @rdname geom_quiver
#'
#' @export
GeomQuiver <- ggproto(
  "GeomQuiver", ggplot2::GeomSegment,
  setup_params = function(data, params) {
    size <- params[["head_size"]]
    valid <- is.null(size) || is.function(size) ||
      (length(size) == 1 && (grid::is.unit(size) || (is.numeric(size) && is.finite(size) && size >= 0)))
    if (!valid) {
      cli::cli_abort("{.arg head_size} must be a single non-negative number, a {.fn unit}, {.fn rel}, or a {.code function(length, linewidth)}.", call = NULL)
    }
    params
  },
  draw_key = function(data, params, size) {
    # Draw the default arrow if `arrow` is not set in the layer
    if (!"arrow" %in% names(params)) {
      params$arrow <- grid::arrow()
    }
    # Limit the arrowhead to a proportion of the key's size
    if (!is.null(params$arrow)) {
      head_size <- if (is.null(params[["head_size"]])) 5 else params[["head_size"]]
      head <- arrowhead_length(head_size, min(size), data$linewidth)
      params$arrow$length <- grid::unit(min(head, min(size) * 0.3), "mm")
    }
    ggplot2::GeomSegment$draw_key(data, params, size)
  },
  draw_panel = function(
    data, panel_params, coord,
    arrow = grid::arrow(),
    lineend = "butt",
    head_size = 5,
    na.rm = FALSE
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

    data <- ggplot2::remove_missing(
      data, na.rm, c("x", "y", "xend", "yend", "linetype", "linewidth"),
      name = "geom_quiver"
    )
    if (nrow(data) == 0) return(ggplot2::zeroGrob())

    # Arrowheads are sized when drawn, once the size of the panel is known
    path <- data.frame(
      x = c(rbind(data$x, data$xend)), y = c(rbind(data$y, data$yend)),
      group = rep(seq_len(nrow(data)), each = 2)
    )
    grid::gTree(
      draw = function(arrow) {
        ggplot2::GeomSegment$draw_panel(data, panel_params, coord, arrow = arrow, lineend = lineend)
      },
      path = ggplot2::coord_munch(coord, path, panel_params),
      linewidth = data$linewidth, arrow = arrow, head_size = head_size,
      cl = "quiver_arrows"
    )
  }
)

#' @importFrom grid makeContent
#' @export
makeContent.quiver_arrows <- function(x) {
  arrow <- x$arrow
  if (!is.null(arrow)) {
    # Measure the drawn length of each arrow
    at_x <- grid::convertX(grid::unit(x$path$x, "native"), "mm", valueOnly = TRUE)
    at_y <- grid::convertY(grid::unit(x$path$y, "native"), "mm", valueOnly = TRUE)
    step <- c(0, sqrt(diff(at_x)^2 + diff(at_y)^2))
    step[!duplicated(x$path$group)] <- 0
    length <- unname(rowsum(step, x$path$group, na.rm = TRUE)[, 1])
    arrow$length <- grid::unit(arrowhead_length(x$head_size, length, x$linewidth), "mm")
  }
  grid::setChildren(x, grid::gList(x$draw(arrow)))
}

# Arrowhead lengths in mm, from arrow lengths in mm and the linewidth aesthetic
arrowhead_length <- function(head_size, length, linewidth) {
  # A linewidth of 1 is drawn as .pt pixels, with 96 pixels per inch
  linewidth <- linewidth * ggplot2::.pt / 96 * 25.4
  if (is.function(head_size)) {
    head <- head_size(length, linewidth)
    if (!is.numeric(head) || !length(head) %in% c(1, length(length))) {
      cli::cli_abort("{.arg head_size} must return a number for each arrow.", call = NULL)
    }
  } else if (grid::is.unit(head_size)) {
    head <- pmin(grid::convertUnit(head_size, "mm", valueOnly = TRUE), 0.5 * length)
  } else if (inherits(head_size, "rel")) {
    head <- as.numeric(head_size) * length
  } else {
    head <- pmin(head_size * linewidth, 0.5 * length)
  }
  # Arrows without length have no direction for an arrowhead to show
  ifelse(length > 0 & is.finite(head) & head > 0, head, 0)
}
