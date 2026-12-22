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
#' \code{StatQuiver} calculates arrows for \code{\link{geom_quiver}()} and \code{\link{stat_quiver}()}, and \code{GeomQuiver} draws them. Extend \code{StatQuiver} to draw vectors from another source, such as a model fitted to the data.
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
