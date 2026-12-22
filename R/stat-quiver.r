#' @rdname geom_quiver
#' @inheritParams ggplot2::stat_identity
#' @param na.rm If \code{FALSE} (the default), removes missing values with a warning. If \code{TRUE} silently removes missing values.
#' @section Computed variables:
#' \describe{
#' \item{x, y}{start position of the arrow, or the position of each vertex if \code{curve = TRUE}}
#' \item{xend, yend}{end position of the arrow, only if \code{curve = FALSE}}
#' \item{group}{a number for each arrow within a panel, if \code{curve = TRUE}}
#' \item{magnitude}{magnitude of the vector (its speed, if u and v are velocities)}
#' \item{length}{length of the arrow in axis units, which is negative if \code{scale} is negative. See the section on date and time axes for their units.}
#' }
#' Straight arrows have one row per arrow. Curved arrows have one row per vertex, ordered from the tail to the tip of each arrow.
#' @export
stat_quiver <- function(mapping = NULL, data = NULL,
                        geom = "quiver", position = "identity",
                        curve = FALSE,
                        field = NULL,
                        grid_dim = NULL,
                        pivot = 0,
                        scale = 1,
                        scale_to = c("auto", "spacing", "panel", "data"),
                        normalize = FALSE,
                        vertices = 30,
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
  check_deprecated("stat_quiver", deprecated, supplied, parent.frame())
  ggplot2::layer(
    data = data,
    mapping = mapping,
    stat = StatQuiver,
    geom = geom,
    position = position,
    show.legend = show.legend,
    inherit.aes = inherit.aes,
    params = c(list(
      na.rm = na.rm,
      curve = curve,
      field = field,
      grid_dim = grid_dim,
      pivot = pivot,
      scale = scale,
      scale_to = match.arg(scale_to),
      normalize = normalize,
      vertices = vertices,
      ...
    ), deprecated)
  )
}


# Functions that turn numbers into the time classes used by position scales
time_classes <- list(
  Date = .Date,
  POSIXct = .POSIXct,
  hms = function(at) structure(at, units = "secs", class = c("hms", "difftime"))
)

# The function that turns numbers on the original scale into drawn positions
axis_transform <- function(scale, type) {
  if (is.null(scale) || type == "other") return(identity)
  if (type == "number") return(scale$transform)
  function(at) scale$transform(time_classes[[type]](at))
}

#' ggproto classes for quiver plots
#'
#' @description
#' \code{StatQuiver} calculates arrows for \code{\link{geom_quiver}()} and \code{\link{stat_quiver}()}, \code{StatQuiverFunction} does so for \code{\link{stat_quiver_function}()}, and \code{GeomQuiver} draws them. Extend \code{StatQuiver} to draw vectors from another source, such as a model fitted to the data.
#'
#' @section Adding new sources of vectors:
#' Create a \code{\link[ggplot2]{ggproto}()} object that inherits from \code{StatQuiver}, override its \code{source()} method, and use it with \code{geom_quiver(stat = )}. Grid estimation, scaling, curves and axis transformations then work as usual.
#'
#' \code{source(self, data, scales, params)} is called once for each panel, with:
#' \describe{
#' \item{\code{data}}{The rows of the layer's data in the panel, with \code{x} and \code{y} as numbers on the original scale. See the section on date and time axes in \code{\link{geom_quiver}()}.}
#' \item{\code{scales}}{A list containing the \code{x} and \code{y} scales of the panel.}
#' \item{\code{params}}{A list of the layer's parameters.}
#' }
#' It must return a list with two elements:
#' \describe{
#' \item{\code{data}}{A data frame with a row for each arrow, containing \code{x} and \code{y} in the same form, \code{PANEL}, and any other aesthetics. If \code{u} or \code{v} is missing, both are calculated with \code{field}.}
#' \item{\code{field}}{A \code{function(x, y)} as described for the \code{field} argument of \code{\link{geom_quiver}()}, or \code{NULL} if there isn't one. Curved arrows then need gridded data or \code{turn}.}
#' }
#'
#' List the names of any new arguments used by \code{source()} in \code{extra_params}, after \code{StatQuiver$extra_params}. Set \code{required_aes} if \code{source()} needs aesthetics other than \code{x} and \code{y}.
#'
#' @examples
#' library(ggplot2)
#' # Fit a linear model to the vectors in each panel
#' StatQuiverLm <- ggproto("StatQuiverLm", StatQuiver,
#'   required_aes = c("x", "y", "u", "v"),
#'   extra_params = c(StatQuiver$extra_params, "formula"),
#'   source = function(self, data, scales, params) {
#'     model <- lm(params$formula, data = data)
#'     field <- function(x, y) as.data.frame(predict(model, data.frame(x, y)))
#'     list(data = data, field = field)
#'   }
#' )
#' points <- data.frame(x = c(-1.6, -0.9, 0.3, 0.8, 1.5), y = c(0.4, -1.2, 1.4, -0.5, 0.9))
#' ggplot(points, aes(x, y, u = -y - 0.3 * x, v = x - 0.3 * y)) +
#'   geom_point() +
#'   geom_quiver(stat = StatQuiverLm, formula = cbind(u, v) ~ x + y, curve = TRUE) +
#'   coord_equal()
#'
#' @name ggquiver-ggproto
#' @export
StatQuiver <- ggplot2::ggproto(
  "StatQuiver", ggplot2::Stat,
  required_aes = c("x", "y"),
  optional_aes = c("u", "v", "turn"),
  non_missing_aes = c("u", "v"),
  dropped_aes = c("u", "v", "turn"),

  extra_params = c("na.rm", "field", "grid_dim", "scale", "scale_to", "normalize", "center", "rescale", "vecsize"),

  setup_params = function(data, params) {
    # Translate deprecated arguments
    if (!is.null(params$vecsize)) {
      params$scale_to <- if (params$vecsize == 0) "data" else "spacing"
      params$scale <- if (params$vecsize == 0) 1 else params$vecsize
    }
    if (!is.null(params$center)) {
      params$pivot <- if (params$center) 0.5 else 0
    }
    params$scale <- if (is.null(params[["scale"]])) 1 else params[["scale"]]
    if (!is.numeric(params$scale) || length(params$scale) != 1 || !is.finite(params$scale)) {
      cli::cli_abort("{.arg scale} must be a single finite number.", call = NULL)
    }
    params$scale_to <- match.arg(params$scale_to, c("auto", "spacing", "panel", "data"))
    if (!is.null(params[["grid_dim"]])) {
      dims <- params[["grid_dim"]]
      if (!is.numeric(dims) || !length(dims) %in% 1:2 || !all(is.finite(dims)) || any(dims < 1 | abs(dims - round(dims)) > 1e-8)) {
        cli::cli_abort("{.arg grid_dim} must be one or two whole numbers, 1 or larger.", call = NULL)
      }
      dims <- rep_len(round(dims), 2)
      params$grid_dim <- c(x = dims[[1]], y = dims[[2]])
    }
    for (arg in intersect(c("curve", "normalize"), names(params))) {
      value <- params[[arg]]
      if (!is.logical(value) || length(value) != 1 || is.na(value)) {
        cli::cli_abort("{.arg {arg}} must be {.code TRUE} or {.code FALSE}.", call = NULL)
      }
    }
    if (!is.null(params[["field"]]) && !is.function(params[["field"]])) {
      cli::cli_abort("{.arg field} must be a {.code function(x, y)} returning {.field u} and {.field v}, or {.code NULL}.", call = NULL)
    }
    if ("vertices" %in% names(params)) {
      vertices <- params[["vertices"]]
      if (!is.numeric(vertices) || length(vertices) != 1 || !is.finite(vertices) || vertices < 2 || abs(vertices - round(vertices)) > 1e-8) {
        cli::cli_abort("{.arg vertices} must be a single whole number, 2 or larger.", call = NULL)
      }
      params$vertices <- round(vertices)
    }
    if ("pivot" %in% names(params)) {
      pivot <- params[["pivot"]]
      valid <- is.numeric(pivot) && length(pivot) == 1 && all(is.finite(pivot))
      if (isTRUE(params[["curve"]]) && !(valid && pivot >= 0 && pivot <= 1)) {
        cli::cli_abort("{.arg pivot} must be a single number between 0 and 1 for curved arrows.", call = NULL)
      }
      if (!valid) {
        cli::cli_abort("{.arg pivot} must be a single finite number.", call = NULL)
      }
    }
    params
  },

  # Rows (one per arrow) and field for a single panel, on the original scale
  source = function(self, data, scales, params) {
    list(data = data, field = params[["field"]])
  },

  compute_layer = function(self, data, params, layout) {
    if (!all(self$required_aes %in% names(data))) {
      return(ggproto_parent(Stat, self)$compute_layer(data, params, layout))
    }

    params$types <- axis_types(layout$get_scales(data$PANEL[1]))

    panels <- lapply(split(data, data$PANEL, drop = TRUE), function(panel) {
      # Invert scaling on positional aesthetics, or use the scale's own numbers
      scales <- layout$get_scales(panel$PANEL[1])
      for (axis in intersect(c("x", "y"), names(panel))) {
        panel[[axis]][!is.finite(panel[[axis]])] <- NA
        panel[[axis]] <- merge_positions(panel[[axis]])
        if (params$types[[axis]] != "other") {
          panel[[axis]] <- scales[[axis]]$get_transformation()$inverse(panel[[axis]])
        }
        panel[[axis]] <- as.numeric(panel[[axis]])
      }
      source <- self$source(panel, scales, params)
      rows <- source$data
      field <- source[["field"]]

      unmapped <- is.null(rows[["u"]]) || is.null(rows[["v"]])
      if (unmapped && is.null(field)) {
        cli::cli_abort("{.fn stat_quiver} requires the aesthetics {.field u} and {.field v}, or a {.arg field} function.", call = NULL)
      }
      estimate <- !is.null(params[["grid_dim"]])
      arcs <- isTRUE(params[["curve"]]) && !is.null(rows[["turn"]])

      # Evaluate the field on a new grid or at each point, which gives any vectors that are not mapped
      if (!is.null(field)) {
        field <- field_check(field)
        if (unmapped && estimate) {
          rows <- grid_estimate(rows, field, arcs, scales, params)
        } else if (unmapped || isTRUE(params[["curve"]])) {
          uv <- field(rows$x, rows$y)
          if (unmapped) rows[c("u", "v")] <- uv
        }
      }

      # Treat vectors with a missing turn rate as missing
      if (arcs) rows$u[!is.finite(rows$turn)] <- NA

      # Find the rows that will be drawn
      ok <- is.finite(rows$x) & is.finite(rows$y) & is.finite(rows$u) & is.finite(rows$v)
      if (isTRUE(params$rescale)) {
        rows$u[ok] <- as.numeric(scale(rows$u[ok]))
        rows$v[ok] <- as.numeric(scale(rows$v[ok]))
      }

      # Find the field between data points from every row of the panel
      if (isTRUE(params[["curve"]]) && is.null(field) && !arcs && any(ok)) {
        field <- field_interpolate(rows)
      }

      # Interpolate mapped vectors on a new grid
      if (estimate && !unmapped) {
        rows <- grid_estimate(rows, NULL, arcs, scales, params)
        ok <- is.finite(rows$x) & is.finite(rows$y) & is.finite(rows$u) & is.finite(rows$v)
      }

      rows$magnitude <- sqrt(rows$u^2 + rows$v^2)
      rows$length <- if (isTRUE(params$normalize)) as.numeric(rows$magnitude > 0) else rows$magnitude

      list(
        data = rows,
        field = field,
        gaps = lapply(rows[c("x", "y")], function(at) diff(sort(unique(at[ok])))),
        longest = max(rows$length[ok], 0, na.rm = TRUE)
      )
    })

    # Leave out aesthetics that vary within a panel, which have no value on a new grid
    if (!is.null(params[["grid_dim"]])) {
      columns <- lapply(panels, function(panel) names(panel$data))
      shared <- Reduce(intersect, columns)
      panels <- lapply(panels, function(panel) {
        panel$data <- panel$data[shared]
        panel
      })
      dropped <- setdiff(names(data), c(shared, self$dropped_aes))
      if (length(dropped) > 0 && nrow(data) > 0) {
        cli::cli_warn(c(
          "!" = "{.arg grid_dim} leaves out aesthetics that vary within a panel: {.field {dropped}}.",
          "i" = "They have no value at the new grid points. Computed variables can be used instead, such as {.code after_stat(magnitude)}."
        ))
      }
    }

    # Convert arrow lengths from vector units to axis units
    scaling <- arrow_scaling(
      lapply(panels, `[[`, "gaps"), vapply(panels, `[[`, numeric(1), "longest"),
      params$types, params$scale, params$scale_to
    )
    data <- do.call(rbind, unname(Map(function(panel, factor) {
      panel$data$length <- panel$data$length * factor
      panel$data
    }, panels, scaling$factor)))
    params$fields <- lapply(panels, `[[`, "field")
    params$units <- scaling$units
    ggproto_parent(Stat, self)$compute_layer(data, params, layout)
  },

  compute_panel = function(data, scales, curve = FALSE, pivot = 0, vertices = 30, fields = NULL,
                           types = c(x = "number", y = "number"), units = c(x = 1, y = 1)) {
    if (nrow(data) == 0) return(data)

    # Use untransformed axes if nothing else in the plot has set them
    if (is.null(scales$x)) scales$x <- ggplot2::scale_x_continuous()
    if (is.null(scales$y)) scales$y <- ggplot2::scale_y_continuous()

    # Apply scale transformations, except to axes that already use the scale's own numbers
    transform <- lapply(c(x = "x", y = "y"), function(axis) axis_transform(scales[[axis]], types[[axis]]))

    # Scale vectors to their drawn length
    ratio <- ifelse(data$magnitude > 0, data$length / data$magnitude, 0)
    dx <- data$u * ratio
    dy <- data$v * ratio

    if (!curve) {
      # Compute arrow start and end positions
      data$xend <- transform$x(data$x + (1 - pivot) * dx * units[["x"]])
      data$yend <- transform$y(data$y + (1 - pivot) * dy * units[["y"]])
      data$x <- transform$x(data$x - pivot * dx * units[["x"]])
      data$y <- transform$y(data$y - pivot * dy * units[["y"]])
      return(data)
    }

    # Split the vertices either side of the one on the data point
    inside <- pivot > 0 && pivot < 1
    steps <- max(vertices - 1, if (inside) 2)
    back <- round(steps * pivot)
    if (inside) back <- min(max(back, 1), steps - 1)
    ahead <- steps - back
    if (!is.null(data[["turn"]])) {
      # Draw exact circular arcs, as chords rotated by half of the angle turned
      part <- c(-pivot * (rev(seq_len(back)) / back), 0, (1 - pivot) * (seq_len(ahead) / ahead))
      path <- lapply(part, function(s) {
        half <- data$turn * ratio * s / 2
        chord <- s * ifelse(half == 0, 1, sin(half) / half)
        cbind(
          data$x + chord * (dx * cos(half) - dy * sin(half)) * units[["x"]],
          data$y + chord * (dx * sin(half) + dy * cos(half)) * units[["y"]]
        )
      })
    } else {
      # Trace the field backwards and forwards
      field <- fields[[as.character(data$PANEL[1])]]
      path <- list(cbind(data$x, data$y))
      if (back > 0) {
        path <- rev(field_trace(data, field, data$length * pivot, back, sign = -1, units = units))
      }
      if (ahead > 0) {
        path <- c(path, field_trace(data, field, data$length * (1 - pivot), ahead, units = units)[-1])
      }
    }

    # Return one group per arrow, with vertices in drawing order
    arrows <- nrow(data)
    data$group <- seq_len(arrows)
    data <- data[rep(seq_len(arrows), times = length(path)), ]
    path <- do.call(rbind, path)
    data$x <- transform$x(path[, 1])
    data$y <- transform$y(path[, 2])
    data <- data[order(data$group), ]
    rownames(data) <- NULL
    data
  }
)

#' Quiver plots of functions
#'
#' @description
#' Draws the vector field of a \code{function(x, y)}, such as a system of differential equations or the predictions of a model. The function is evaluated on a grid of positions in each panel, so no data is needed. To evaluate a function at the positions in a dataset, use the \code{field} argument of \code{\link{geom_quiver}()}.
#'
#' @inheritParams geom_quiver
#' @param fun A function giving the vector at any position. It is called as \code{fun(x, y)} with vectors of positions, which are always numbers, and must return a list or data frame containing \code{u} and \code{v}, each with a value for every position or a single value. Missing or infinite values mean that there is no vector at that position.
#' @param xlim,ylim Two numbers giving the range of x and y positions to evaluate \code{fun} over, in either order. They can also be dates or date-times if the axis has a date or date-time scale, from another layer or \code{\link[ggplot2]{scale_x_date}()}. \code{NULL} (the default) uses the range of each panel's axis, from the other layers or the limits of the scales.
#' @param grid_dim The number of points along each axis of the grid, as one number for both axes or two for the x and y axes, such as \code{grid_dim = c(20, 10)}. A single point along an axis is placed at the lower limit.
#' @param args A list of additional arguments passed to \code{fun}.
#' @param curve If \code{FALSE} (the default), arrows are straight. If \code{TRUE}, arrows follow \code{fun} from each point.
#' @param ... Other arguments passed on to \code{\link[ggplot2]{layer}()}, such as \code{head_size}, \code{arrow} or a fixed aesthetic like \code{colour = "red"}.
#'
#' @details
#' Arrows are scaled to fit the gaps between points, whatever the value of \code{grid_dim}. On transformed axes the points are evenly spaced as drawn, and \code{fun} is given values on the original scale. The gaps between those values are irregular, so \code{scale_to = "auto"} then draws u and v in the units of the axes.
#'
#' Arrows that cross the limits of a scale are removed with a warning, which includes many of the arrows that start on its limits. Prefer the \code{xlim} and \code{ylim} arguments to \code{\link[ggplot2]{xlim}()} and \code{\link[ggplot2]{ylim}()}, because the axes then expand to fit every arrow.
#'
#' Mapped aesthetics are only used if they have a single value within every panel, or are calculated with \code{\link[ggplot2]{after_stat}()}. The computed variables are the same as for \code{\link{stat_quiver}()}.
#'
#' @seealso \code{\link{geom_quiver}()} for vectors in a dataset, and for details of arrow scaling, arrowheads and curved arrows.
#'
#' @examples
#' library(ggplot2)
#' spiral <- function(x, y) list(u = -y - 0.3 * x, v = x - 0.3 * y)
#' ggplot() +
#'   stat_quiver_function(fun = spiral, xlim = c(-2, 2), ylim = c(-2, 2), grid_dim = 11) +
#'   coord_equal()
#'
#' # Curved arrows that follow the function
#' ggplot() +
#'   stat_quiver_function(fun = spiral, xlim = c(-2, 2), ylim = c(-2, 2), grid_dim = 6, curve = TRUE) +
#'   coord_equal()
#'
#' # Additional arguments of the function
#' pendulum <- function(angle, velocity, damping) {
#'   list(u = velocity, v = -sin(angle) - damping * velocity)
#' }
#' ggplot() +
#'   stat_quiver_function(
#'     fun = pendulum, args = list(damping = 0.2),
#'     xlim = c(-pi, pi), ylim = c(-2, 2), grid_dim = c(15, 10)
#'   ) +
#'   coord_equal()
#'
#' @export
stat_quiver_function <- function(mapping = NULL, data = NULL,
                                 geom = "quiver", position = "identity",
                                 fun,
                                 xlim = NULL,
                                 ylim = NULL,
                                 grid_dim = 15,
                                 args = list(),
                                 curve = FALSE,
                                 pivot = 0,
                                 scale = 1,
                                 scale_to = c("auto", "spacing", "panel", "data"),
                                 normalize = FALSE,
                                 vertices = 30,
                                 na.rm = FALSE,
                                 show.legend = NA,
                                 inherit.aes = TRUE,
                                 ...) {
  # Use a single row if the plot has no data
  if (is.null(data)) {
    data <- function(data) {
      if (length(data) == 0 || nrow(data) == 0) data.frame(group = 1) else data
    }
  }
  ggplot2::layer(
    data = data,
    mapping = mapping,
    stat = StatQuiverFunction,
    geom = geom,
    position = position,
    show.legend = show.legend,
    inherit.aes = inherit.aes,
    params = list(
      na.rm = na.rm,
      fun = fun,
      xlim = xlim,
      ylim = ylim,
      grid_dim = grid_dim,
      args = args,
      curve = curve,
      pivot = pivot,
      scale = scale,
      scale_to = match.arg(scale_to),
      normalize = normalize,
      vertices = vertices,
      ...
    )
  )
}

#' @rdname ggquiver-ggproto
#'
#' @export
StatQuiverFunction <- ggplot2::ggproto(
  "StatQuiverFunction", StatQuiver,
  required_aes = character(),
  extra_params = c(StatQuiver$extra_params, "fun", "xlim", "ylim", "args"),

  setup_params = function(self, data, params) {
    if (!is.null(params[["field"]])) {
      cli::cli_abort("{.fn stat_quiver_function} uses {.arg fun} in place of {.arg field}.", call = NULL)
    }
    for (arg in c("center", "rescale", "vecsize")) {
      if (!is.null(params[[arg]])) {
        cli::cli_abort("{.fn stat_quiver_function} does not support the deprecated argument {.arg {arg}}.", call = NULL)
      }
    }
    if (!is.function(params[["fun"]])) {
      cli::cli_abort("{.arg fun} must be a {.code function(x, y)} returning {.field u} and {.field v}.", call = NULL)
    }
    if (is.null(params[["grid_dim"]])) {
      cli::cli_abort("{.arg grid_dim} must be one or two whole numbers, 1 or larger.", call = NULL)
    }
    for (arg in c("xlim", "ylim")) {
      limits <- params[[arg]]
      valid <- is.numeric(limits) || inherits(limits, c("Date", "POSIXct"))
      if (!is.null(limits) && !(valid && length(limits) == 2 && all(is.finite(limits)))) {
        cli::cli_abort("{.arg {arg}} must be two finite numbers, dates or date-times, or {.code NULL}.", call = NULL)
      }
    }
    ggproto_parent(StatQuiver, self)$setup_params(data, params)
  },

  # Keep one row per panel, with the aesthetics that have a single value in every panel
  setup_data = function(self, data, params) {
    panels <- !duplicated(data$PANEL)
    aesthetics <- setdiff(names(data), c("x", "y", "xend", "yend", "PANEL", self$dropped_aes))
    constant <- vapply(aesthetics, function(aes) {
      nrow(unique(data[c("PANEL", aes)])) == sum(panels)
    }, logical(1))
    data[panels, c("PANEL", aesthetics[constant]), drop = FALSE]
  },

  # The range of positions to draw a grid over, and the function to evaluate on it
  source = function(self, data, scales, params) {
    limits <- lapply(c(x = "x", y = "y"), function(axis) {
      scale <- scales[[axis]]
      type <- params$types[[axis]]
      arg <- paste0(axis, "lim")
      limits <- params[[arg]]
      if (is.null(limits)) {
        if (is.null(scale) || scale$is_empty()) {
          cli::cli_abort(c(
            "{.fn stat_quiver_function} needs to know the range of {.field {axis}} to draw arrows over.",
            "i" = "Set {.arg xlim} and {.arg ylim}, or add a layer with data."
          ), call = NULL)
        }
        limits <- scale$dimension()
      } else if (is.object(limits) && !type %in% c("Date", "POSIXct")) {
        cli::cli_abort(c(
          "{.arg {arg}} can only be dates or date-times if {.field {axis}} has a date or date-time scale.",
          "i" = "Add {.fn scale_{axis}_date} or {.fn scale_{axis}_datetime}, or a layer with dates or date-times."
        ), call = NULL)
      } else if (type != "other" && !is.null(scale)) {
        if (type != "number" && !is.object(limits)) limits <- time_classes[[type]](limits)
        limits <- suppressWarnings(scale$transform(limits))
        if (!all(is.finite(limits))) {
          cli::cli_abort("{.arg {arg}} must be within the values allowed by the {.field {axis}} scale's transformation.", call = NULL)
        }
      }
      if (!is.null(scale) && type != "other") limits <- scale$get_transformation()$inverse(limits)
      as.numeric(limits)
    })
    rows <- data.frame(limits)
    rows[names(data)] <- data[1, ]
    fun <- function(x, y) do.call(params[["fun"]], c(list(x, y), params[["args"]]))
    list(data = rows, field = field_check(fun, "fun"))
  }
)
