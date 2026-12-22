#' Quiver plots for ggplot2
#'
#' @description
#' Displays vectors in a dataset as arrows, showing their direction and length. Arrows can be straight, or curve along the vector field. Use \code{\link{stat_quiver_function}()} to draw the vector field of a function without data.
#'
#' @inheritParams ggplot2::layer
#' @param curve If \code{FALSE} (the default), arrows are straight. If \code{TRUE}, arrows follow the vector field from each point. This needs gridded data, \code{field}, or the \code{turn} aesthetic. See the section on curved arrows.
#' @param field A function giving the vector field at any position, or \code{NULL} (the default) to use the \code{u} and \code{v} aesthetics. It is called as \code{field(x, y)} with vectors of positions, which are always numbers (see the section on date and time axes) and must return a list or data frame containing \code{u} and \code{v}, each with a value for every position or a single value. Missing or infinite values mean that there is no vector at that position. See the section on fields.
#' @param grid_dim The number of points along each axis of a new grid to estimate vectors on, as one number for both axes or two for the x and y axes, such as \code{grid_dim = c(20, 10)}. \code{NULL} (the default) draws an arrow for every row of the data. This is an argument of the stat, and can also be given to \code{geom_quiver()}. See the section on estimating a grid.
#' @param pivot The part of the arrow placed on the x and y position, as a proportion of its length: \code{0} (the default) for the tail, \code{0.5} for the middle, and \code{1} for the tip. Values outside 0 to 1 move straight arrows away from the point, and are not allowed for curved arrows.
#' @param scale A multiplier for the length of the arrows, relative to the length set by \code{scale_to}. A value of \code{0} gives arrows of zero length, and negative values reverse the arrows: curved arrows then follow their path backwards from the point.
#' @param scale_to What the arrows are scaled to when \code{scale = 1}: \code{"auto"} (the default), \code{"spacing"}, \code{"panel"} or \code{"data"}. See the section on arrow length and scaling.
#' @param normalize If \code{FALSE} (the default), the length of each arrow is proportional to the magnitude of its vector. If \code{TRUE}, all arrows are drawn with equal length and keep their direction. Zero vectors always have zero length.
#' @param vertices The number of points drawn along each curved arrow, 2 or larger. More points give smoother curves, and stop arrows from ending early where the field turns sharply. At least 3 are used if \code{pivot} is between 0 and 1. Not used by straight arrows.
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
#' @section Arrow length and scaling:
#' The vectors in a panel are all multiplied by the same number to give the arrows, so arrow lengths show the relative size of the vectors. The number is also the same for \code{u} and \code{v}, which keeps the direction of each vector. It is chosen by \code{scale_to}, and then multiplied by \code{scale}:
#' \describe{
#' \item{\code{"spacing"}}{The longest arrow in the layer is as long as the smallest gap between x or y positions within any panel, so arrows on a grid fit the space between points.}
#' \item{\code{"panel"}}{Like \code{"spacing"}, but calculated separately for each panel. The longest arrow in each panel is as long as that panel's smallest gap.}
#' \item{\code{"data"}}{Vectors are drawn in the units of the x and y axes. A vector with \code{u = 2} covers 2 units of the x axis.}
#' \item{\code{"auto"}}{The default. Uses \code{"spacing"} if the positions in every panel are regularly spaced along each axis (with gaps that differ by at most 2\%), and \code{"data"} otherwise. Panels with a single position are ignored.}
#' }
#'
#' Panels of a faceted plot share one scale unless \code{scale_to = "panel"}, so vectors of 1 and 10 in separate facets are drawn with lengths in that ratio. With \code{"panel"}, arrow lengths cannot be compared between panels. Lengths are measured in the units of the axes (before any transformation), so facets with free scales can still show the same vector at different sizes.
#'
#' If \code{u} and \code{v} are speeds, \code{scale} is a length of time when \code{scale_to = "data"}. For example, with positions in kilometres and speeds in kilometres per hour, \code{scale = 24} draws the distance covered in 24 hours at that speed.
#'
#' With \code{normalize = TRUE}, every vector is given a length of 1 before scaling. The arrows then fill the smallest gap, or are \code{scale} axis units long when \code{scale_to = "data"}.
#'
#' Gaps are measured between the points of the new grid if \code{grid_dim} is used. If \code{"spacing"} or \code{"panel"} has no gap to measure, such as for a single point, the vectors are drawn in the units of the axes with a warning, and \code{scale} is ignored.
#'
#' @section Date and time axes:
#' Positions on date, time and discrete axes are treated as numbers: days since 1970-01-01 for dates, seconds since 1970-01-01 UTC for date-times, seconds since midnight for times of day, and 1, 2, 3, ... for discrete values. Functions given as \code{field} are called with these numbers. Arrows can start and end between whole days.
#'
#' Arrows are measured in the same units, so \code{u = 2} is 2 days on a date axis when \code{scale_to = "data"}. The exception is date-times when arrows are scaled to the spacing of the data. Gaps and arrows along these axes are then measured in seconds, minutes, hours or days: the largest of these that is no longer than the smallest gap in any panel. For example, a gap in hourly data has a length of 1.
#'
#' @section Aesthetics:
#' \describe{
#' \item{\code{x}, \code{y}}{(required) position of the arrow.}
#' \item{\code{u}, \code{v}}{(required, unless \code{field} is given) components of the vector along the x and y axes.}
#' \item{\code{turn}}{(optional) rate at which the vector turns, for curved arrows only. It is in radians per unit of time, using the same time unit as \code{u} and \code{v}, and positive values turn anticlockwise. The x and y axes must be in the same units, so project longitude and latitude first.}
#' }
#' The other aesthetics are those of \code{\link[ggplot2]{geom_segment}()}, such as \code{colour}, \code{linewidth} and \code{alpha}.
#'
#' @section Arrowheads:
#' The style of the arrowheads is set with \code{arrow = \link[grid]{arrow}()}, which controls their angle, which ends they are drawn on, and whether they are closed. Use \code{arrow = NULL} to draw lines without heads. The size of the heads is set with \code{head_size}, and the \code{length} given to \code{arrow()} is not used.
#'
#' Sizes are calculated when the plot is drawn, so they suit the size of the plot. The default is the same as \code{head_size = function(length, linewidth) pmin(5 * linewidth, 0.5 * length)}. Functions can describe other rules, such as heads that are a proportion of the arrow's length but always between 1 and 4 mm: \code{function(length, linewidth) pmin(pmax(0.2 * length, 1), 4)}.
#'
#' For other styles of arrow, use the geoms of the \pkg{ggarrow} package with \code{stat = "quiver"}: \code{geom_arrow_segment()} for straight arrows, and \code{geom_arrow()} for curved arrows. Set \code{force_arrow = TRUE} to keep arrows that are shorter than their heads. This also draws a head for vectors of zero, so leave them out of the data. See \code{vignette("ggquiver")} for examples.
#'
#' @section Curved arrows:
#' With \code{curve = TRUE}, each arrow is a path through its point. The path comes from the first of these that is available:
#' \enumerate{
#' \item The \code{turn} aesthetic, which draws an exact circular arc for each arrow. Its radius is the magnitude of the vector divided by its turn rate, so changing the arrow's length with \code{scale} or \code{normalize} extends or shortens the same arc.
#' \item The \code{field} function, which arrows follow from any position.
#' \item The data, if they have a vector at every combination of the x and y positions in the panel. The spacing can be irregular and vectors can be missing. Vectors between the data points are found with bilinear interpolation of all rows in the panel, including when \code{grid_dim} is used.
#' }
#' Scattered data therefore needs \code{field} or \code{turn}.
#'
#' A curved arrow is as long as the matching straight arrow, measured along the curve in axis units. Arrows that leave the grid follow the vectors at its edge, and arrows that reach a missing vector keep their direction. Arrows that reach a point where the field converges, or where the direction of a function jumps by 90 degrees or more, stop there, so they are shorter than their \code{length}. An arrow is removed with a warning if any part of it is outside the limits of a scale.
#'
#' @section Estimating a grid:
#' With \code{grid_dim}, the arrows of \code{geom_quiver()} and \code{stat_quiver()} are estimates at the points of a new grid, which can be between the positions in the data. Each panel has its own grid, covering the range of its data. The points are evenly spaced as drawn, including on transformed, date and time axes.
#'
#' Vectors are estimated with bilinear interpolation, so the data must have a row at every combination of the x and y positions in the panel. No arrow is drawn where the estimate depends on a missing vector. The \code{turn} aesthetic is interpolated in the same way. Discrete axes cannot be interpolated.
#'
#' If \code{field} is given and \code{u} and \code{v} are not both mapped, \code{field} is evaluated at the new points instead, and the data can be scattered. For scattered vectors, fit a model and use its predictions as the \code{field}.
#'
#' Other aesthetics are only used if they have a single value within every panel, or are calculated with \code{\link[ggplot2]{after_stat}()}.
#'
#' @section Fields:
#' The \code{field} argument evaluates a function at the positions in the data. The data then only needs \code{x} and \code{y}, which can be scattered, and \code{u} and \code{v} are calculated at each position.
#'
#' If \code{u} and \code{v} are both mapped as well, they are used in place of the values from \code{field}. Straight arrows then do not use \code{field}. The length of curved arrows comes from \code{u} and \code{v}, and their path from \code{field}: the direction of \code{u} and \code{v} is only used where \code{field} is missing or zero.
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
#' @seealso \code{\link{stat_quiver_function}()} for vector fields without data, and \code{\link{StatQuiver}} for adding new sources of vectors.
#'
#' @examples
#' library(ggplot2)
#' # Vectors on a grid of positions
#' grid <- expand.grid(x = seq(0, pi, pi / 12), y = seq(0, pi, pi / 12))
#' ggplot(grid, aes(x, y, u = cos(x), v = sin(y))) +
#'   geom_quiver() +
#'   coord_equal()
#'
#' # Vectors estimated on a coarser grid, scaled to fill the wider gaps
#' ggplot(grid, aes(x, y, u = cos(x), v = sin(y))) +
#'   geom_quiver(grid_dim = 7) +
#'   coord_equal()
#'
#' @examplesIf requireNamespace("maps", quietly = TRUE)
#' # Vectors in the units of the axes, on a map
#' ggplot(seals, aes(long, lat)) +
#'   geom_path(aes(group = group), data = map_data("state"), colour = "grey50") +
#'   geom_quiver(aes(u = delta_long, v = delta_lat), scale_to = "data") +
#'   coord_quickmap()
#'
#' @examples
#' # Equal-length arrows centred on each point, coloured by speed
#' ggplot(grid, aes(x, y, u = cos(x), v = sin(y))) +
#'   geom_quiver(aes(colour = after_stat(magnitude)), grid_dim = 7, normalize = TRUE, pivot = 0.5) +
#'   coord_equal()
#'
#' # Closed arrowheads that are 30% of the length of each arrow
#' ggplot(grid, aes(x, y, u = cos(x), v = sin(y))) +
#'   geom_quiver(grid_dim = 7, head_size = rel(0.3), arrow = grid::arrow(type = "closed")) +
#'   coord_equal()
#'
#' # Curved arrows that follow gridded data
#' ggplot(grid, aes(x, y, u = cos(x), v = sin(y))) +
#'   geom_quiver(curve = TRUE, grid_dim = 5) +
#'   coord_equal()
#'
#' # Curved arrows from scattered points, following a function
#' spiral <- function(x, y) list(u = -y - 0.3 * x, v = x - 0.3 * y)
#' points <- data.frame(x = c(-1.6, -0.9, 0.3, 0.8, 1.5), y = c(0.4, -1.2, 1.4, -0.5, 0.9))
#' ggplot(points, aes(x, y)) +
#'   geom_point() +
#'   geom_quiver(field = spiral, curve = TRUE) +
#'   coord_equal()
#'
#' # Circular arcs from the turn rate of each vector, in radians per unit of time
#' # Here the turn rate changes along the x axis, and the speed along the y axis
#' turns <- expand.grid(x = -2:2, y = 1:3)
#' ggplot(turns, aes(x, y, u = 0, v = y, turn = 3 * x)) +
#'   geom_quiver(curve = TRUE) +
#'   coord_equal()
#'
#' @importFrom ggplot2 layer
#'
#' @export
geom_quiver <- function(mapping = NULL, data = NULL,
                        stat = "quiver", position = "identity",
                        curve = FALSE,
                        field = NULL,
                        pivot = 0,
                        scale = 1,
                        scale_to = c("auto", "spacing", "panel", "data"),
                        normalize = FALSE,
                        vertices = 30,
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
      curve = curve,
      field = field,
      pivot = pivot,
      scale = scale,
      scale_to = match.arg(scale_to),
      normalize = normalize,
      vertices = vertices,
      head_size = head_size,
      ...
    ), deprecated)
  )
}

#' @rdname ggquiver-ggproto
#'
#' @export
GeomQuiver <- ggproto(
  "GeomQuiver", ggplot2::GeomSegment,
  required_aes = c("x", "y"),
  optional_aes = c("xend", "yend"),
  setup_params = function(data, params) {
    size <- params[["head_size"]]
    valid <- is.null(size) || is.function(size) ||
      (length(size) == 1 && (grid::is.unit(size) || (is.numeric(size) && is.finite(size) && size >= 0)))
    if (!valid) {
      cli::cli_abort("{.arg head_size} must be a single non-negative number, a {.fn unit}, {.fn rel}, or a {.code function(length, linewidth)}.", call = NULL)
    }
    params
  },
  handle_na = function(self, data, params) {
    if (any(c("xend", "yend") %in% names(data))) {
      return(ggproto_parent(ggplot2::GeomSegment, self)$handle_na(data, params))
    }
    # Remove every vertex of curves with any missing vertices
    aesthetics <- intersect(names(data), c(self$required_aes, self$non_missing_aes))
    arrow <- paste(data$PANEL, data$group)
    missing <- unique(arrow[rowSums(is.na(data[aesthetics])) > 0])
    if (length(missing) > 0 && !isTRUE(params$na.rm)) {
      cli::cli_warn("Removed {length(missing)} arrow{?s} containing missing values or values outside the scale range ({.fn geom_quiver}).")
    }
    data[!arrow %in% missing, , drop = FALSE]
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

    if (!any(c("xend", "yend") %in% names(data))) {
      # Drop curves without length, and repeated vertices that would misdirect the arrowhead
      data <- data[order(data$group), , drop = FALSE]
      t_data <- coord$transform(data, panel_params)
      step <- c(0, sqrt(diff(t_data$x)^2 + diff(t_data$y)^2))
      first <- !duplicated(data$group)
      step[first] <- 0
      step[!is.finite(step)] <- NA
      drawn <- rowsum(step, data$group, na.rm = TRUE)[, 1]
      data <- data[drawn[as.character(data$group)] > 0 & (first | is.na(step) | step > 0), , drop = FALSE]
      geom <- ggplot2::GeomPath
      path <- data[c("x", "y", "group")]
      linewidth <- data$linewidth[!duplicated(data$group, fromLast = TRUE)]
    } else {
      # Draw horizontal or vertical arrows if only one end position is given
      if (is.null(data[["xend"]])) data$xend <- data$x
      if (is.null(data[["yend"]])) data$yend <- data$y
      data <- ggplot2::remove_missing(
        data, na.rm, c("x", "y", "xend", "yend", "linetype", "linewidth"),
        name = "geom_quiver"
      )
      geom <- ggplot2::GeomSegment
      path <- data.frame(
        x = c(rbind(data$x, data$xend)), y = c(rbind(data$y, data$yend)),
        group = rep(seq_len(nrow(data)), each = 2)
      )
      linewidth <- data$linewidth
    }
    if (nrow(data) == 0) return(ggplot2::zeroGrob())

    # Arrowheads are sized when drawn, once the size of the panel is known
    grid::gTree(
      draw = function(arrow) {
        geom$draw_panel(data, panel_params, coord, arrow = arrow, lineend = lineend)
      },
      path = ggplot2::coord_munch(coord, path, panel_params),
      linewidth = linewidth, arrow = arrow, head_size = head_size,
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
