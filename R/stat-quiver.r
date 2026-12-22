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

    panels <- lapply(split(data, data$PANEL, drop = TRUE), function(panel) {
      # Invert scaling on positional aesthetics
      scales <- layout$get_scales(panel$PANEL[1])
      panel$x[!is.finite(panel$x)] <- NA
      panel$y[!is.finite(panel$y)] <- NA
      panel$x <- scales$x$get_transformation()$inverse(panel$x)
      panel$y <- scales$y$get_transformation()$inverse(panel$y)
      rows <- self$source(panel, scales, params)$data

      # Find the rows that will be drawn
      ok <- is.finite(rows$x) & is.finite(rows$y) & is.finite(rows$u) & is.finite(rows$v)
      if (isTRUE(params$rescale)) {
        rows$u[ok] <- as.numeric(scale(rows$u[ok]))
        rows$v[ok] <- as.numeric(scale(rows$v[ok]))
      }
      rows$magnitude <- sqrt(rows$u^2 + rows$v^2)
      rows$length <- if (isTRUE(params$normalize)) as.numeric(rows$magnitude > 0) else rows$magnitude

      # Measure the smallest gap between positions, checking each axis for regular spacing
      x_gap <- diff(sort(unique(rows$x[ok])))
      y_gap <- diff(sort(unique(rows$y[ok])))
      gap <- if (length(c(x_gap, y_gap)) > 0) min(x_gap, y_gap) else NA_real_
      is_regular <- function(gap) length(unique(round(gap, 2))) <= 1
      list(
        data = rows,
        gap = gap,
        grid = is_regular(x_gap) && is_regular(y_gap),
        longest = max(rows$length[ok], 0, na.rm = TRUE)
      )
    })

    # Find the factor that converts vector units to axis units, shared by all panels unless scaling to each panel
    gap <- vapply(panels, `[[`, numeric(1), "gap")
    longest <- vapply(panels, `[[`, numeric(1), "longest")
    scale_to <- params$scale_to
    if (scale_to == "auto") {
      scale_to <- if (!all(is.na(gap)) && all(vapply(panels, `[[`, logical(1), "grid"))) "spacing" else "data"
    }
    if (scale_to == "spacing") {
      gap[] <- if (all(is.na(gap))) NA_real_ else min(gap, na.rm = TRUE)
      longest[] <- max(longest)
    }
    if (scale_to != "data" && any(is.na(gap) & longest > 0)) {
      cli::cli_warn(c(
        "!" = "{.fn stat_quiver} could not determine a grid size to scale arrows against.",
        "i" = "At least two distinct x or y values are needed; vectors will not be scaled."
      ))
    }
    factor <- if (scale_to == "data") {
      rep(params$scale, length(panels))
    } else {
      ifelse(is.na(gap) | longest == 0, 1, gap / longest * params$scale)
    }

    data <- do.call(rbind, unname(Map(function(panel, factor) {
      panel$data$length <- panel$data$length * factor
      panel$data
    }, panels, factor)))
    ggproto_parent(Stat, self)$compute_layer(data, params, layout)
  },

  compute_panel = function(data, scales, pivot = 0) {
    if (nrow(data) == 0) return(data)

    # Compute arrow start and end positions, and apply scale transformations
    ratio <- ifelse(data$magnitude > 0, data$length / data$magnitude, 0)
    dx <- data$u * ratio
    dy <- data$v * ratio
    data$xend <- scales$x$transform(data$x + (1 - pivot) * dx)
    data$yend <- scales$y$transform(data$y + (1 - pivot) * dy)
    data$x <- scales$x$transform(data$x - pivot * dx)
    data$y <- scales$y$transform(data$y - pivot * dy)
    data
  }
)
