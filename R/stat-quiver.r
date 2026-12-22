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
                        scale_to = c("auto", "spacing", "data"),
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

  extra_params = c("na.rm", "center", "vecsize"),

  setup_params = function(data, params) {
    # Translate deprecated arguments
    if (!is.null(params$vecsize)) {
      params$scale_to <- if (params$vecsize == 0) "data" else "spacing"
      params$scale <- if (params$vecsize == 0) 1 else params$vecsize
    }
    if (!is.null(params$center)) {
      params$pivot <- if (params$center) 0.5 else 0
    }
    params$scale_to <- match.arg(params$scale_to, c("auto", "spacing", "data"))
    params
  },

  compute_panel = function(data, scales, pivot = 0, scale = 1, scale_to = "auto",
                           normalize = FALSE, rescale = NULL) {
    if (isTRUE(rescale)) {
      data$u <- as.numeric(base::scale(data$u))
      data$v <- as.numeric(base::scale(data$v))
    }

    # Invert scaling on positional aesthetics
    data$x <- scales$x$get_transformation()$inverse(data$x)
    data$y <- scales$y$get_transformation()$inverse(data$y)

    # Compute vector lengths and displacements before scaling
    data$magnitude <- sqrt(data$u^2 + data$v^2)
    data$length <- if (normalize) as.numeric(data$magnitude > 0) else data$magnitude
    dx <- if (normalize) ifelse(data$magnitude > 0, data$u / data$magnitude, 0) else data$u
    dy <- if (normalize) ifelse(data$magnitude > 0, data$v / data$magnitude, 0) else data$v

    # Measure the smallest gap between positions, checking each axis for regular spacing
    x_gap <- diff(sort(unique(data$x)))
    y_gap <- diff(sort(unique(data$y)))
    gap <- if (length(c(x_gap, y_gap)) > 0) min(x_gap, y_gap) else NA_real_
    is_regular <- function(gap) length(unique(round(gap, 2))) <= 1
    if (scale_to == "auto") {
      scale_to <- if (!is.na(gap) && is_regular(x_gap) && is_regular(y_gap)) "spacing" else "data"
    }

    # Find the factor that converts vector units to axis units
    longest <- max(data$length, na.rm = TRUE)
    factor <- if (scale_to == "data") {
      scale
    } else if (longest == 0) {
      1
    } else if (is.na(gap)) {
      cli::cli_warn(c(
        "!" = "{.fn stat_quiver} could not determine a grid size to scale arrows against.",
        "i" = "At least two distinct x or y values are needed; vectors will not be scaled."
      ))
      1
    } else {
      gap / longest * scale
    }
    data$length <- data$length * factor

    # Compute arrow start and end positions, and apply scale transformations
    data$xend <- scales$x$transform(data$x + (1 - pivot) * dx * factor)
    data$yend <- scales$y$transform(data$y + (1 - pivot) * dy * factor)
    data$x <- scales$x$transform(data$x - pivot * dx * factor)
    data$y <- scales$y$transform(data$y - pivot * dy * factor)
    data
  }
)
