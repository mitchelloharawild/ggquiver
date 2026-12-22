#' @rdname geom_quiver
#' @inheritParams ggplot2::stat_identity
#' @param na.rm If \code{FALSE} (the default), removes missing values with a warning. If \code{TRUE} silently removes missing values.
#' @section Computed variables:
#' \describe{
#' \item{x, y}{start position of the arrow}
#' \item{xend, yend}{end position of the arrow}
#' \item{magnitude}{magnitude of the vector (its speed, if u and v are velocities)}
#' \item{length}{drawn length of the arrow, in axis units}
#' }
#' @export
stat_quiver <- function(mapping = NULL, data = NULL,
                        geom = "quiver", position = "identity",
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
      pivot = pivot,
      scale = scale,
      scale_to = match.arg(scale_to),
      normalize = normalize,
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

#' @rdname geom_quiver
#'
#' @export
StatQuiver <- ggplot2::ggproto(
  "StatQuiver", ggplot2::Stat,
  required_aes = c("x", "y", "u", "v"),

  extra_params = c("na.rm", "scale", "scale_to", "normalize", "center", "rescale", "vecsize"),

  setup_params = function(data, params) {
    # Translate deprecated arguments
    if (!is.null(params$vecsize)) {
      params$scale_to <- if (params$vecsize == 0) "data" else "spacing"
      params$scale <- if (params$vecsize == 0) 1 else params$vecsize
    }
    if (!is.null(params$center)) {
      params$pivot <- if (params$center) 0.5 else 0
    }
    params$scale <- if (is.null(params$scale)) 1 else params$scale
    params$scale_to <- match.arg(params$scale_to, c("auto", "spacing", "panel", "data"))
    params
  },

  # Rows (one per arrow) and field for a single panel, on the original scale
  source = function(self, data, scales, params) {
    list(data = data, field = NULL)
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
      rows <- self$source(panel, scales, params)$data

      # Find the rows that will be drawn
      ok <- is.finite(rows$x) & is.finite(rows$y) & is.finite(rows$u) & is.finite(rows$v)
      if (isTRUE(params$rescale)) {
        rows$u[ok] <- as.numeric(scale(rows$u[ok]))
        rows$v[ok] <- as.numeric(scale(rows$v[ok]))
      }
      rows$magnitude <- sqrt(rows$u^2 + rows$v^2)
      rows$length <- if (isTRUE(params$normalize)) as.numeric(rows$magnitude > 0) else rows$magnitude

      list(
        data = rows,
        gaps = lapply(rows[c("x", "y")], function(at) diff(sort(unique(at[ok])))),
        longest = max(rows$length[ok], 0, na.rm = TRUE)
      )
    })

    # Convert arrow lengths from vector units to axis units
    scaling <- arrow_scaling(
      lapply(panels, `[[`, "gaps"), vapply(panels, `[[`, numeric(1), "longest"),
      params$types, params$scale, params$scale_to
    )
    data <- do.call(rbind, unname(Map(function(panel, factor) {
      panel$data$length <- panel$data$length * factor
      panel$data
    }, panels, scaling$factor)))
    params$units <- scaling$units
    ggproto_parent(Stat, self)$compute_layer(data, params, layout)
  },

  compute_panel = function(data, scales, pivot = 0,
                           types = c(x = "number", y = "number"), units = c(x = 1, y = 1)) {
    if (nrow(data) == 0) return(data)

    # Apply scale transformations, except to axes that already use the scale's own numbers
    transform <- lapply(c(x = "x", y = "y"), function(axis) axis_transform(scales[[axis]], types[[axis]]))

    # Compute arrow start and end positions
    ratio <- ifelse(data$magnitude > 0, data$length / data$magnitude, 0)
    dx <- data$u * ratio * units[["x"]]
    dy <- data$v * ratio * units[["y"]]
    data$xend <- transform$x(data$x + (1 - pivot) * dx)
    data$yend <- transform$y(data$y + (1 - pivot) * dy)
    data$x <- transform$x(data$x - pivot * dx)
    data$y <- transform$y(data$y - pivot * dy)
    data
  }
)
