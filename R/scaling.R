# Merge positions that only differ by floating point error
merge_positions <- function(at) {
  known <- sort(unique(at[is.finite(at)]))
  if (length(known) < 2) return(at)
  tolerance <- max(1e-10 * (known[length(known)] - known[1]), 8 * .Machine$double.eps * max(abs(known)))
  group <- cumsum(c(TRUE, diff(known) > tolerance))
  known[!duplicated(group)][group[match(at, known)]]
}

# Whether positions are numbers, times or something else on the original scale of each axis
axis_types <- function(scales) {
  vapply(c(x = "x", y = "y"), function(axis) {
    scale <- scales[[axis]]
    if (is.null(scale)) return("number")
    transformation <- scale$get_transformation()
    if (is.null(transformation)) return("other")
    at <- if (scale$is_empty()) 0 else scale$dimension()
    value <- tryCatch(transformation$inverse(at), error = function(e) NULL)
    if (is.numeric(value) && !is.object(value)) return("number")
    c(intersect(names(time_classes), class(value)), "other")[1]
  }, character(1))
}

# The factor for each panel that converts vector units to axis units, and the units of each axis
arrow_scaling <- function(gaps, longest, types, scale = 1, scale_to = "auto") {
  # Measure date-times in seconds, minutes, hours or days, using the largest unit that fits every gap
  units <- c(x = 1, y = 1)
  for (axis in names(which(types == "POSIXct"))) {
    smallest <- min(unlist(lapply(gaps, `[[`, axis)), Inf)
    if (smallest >= 60 && is.finite(smallest)) {
      units[[axis]] <- c(60, 3600, 86400)[findInterval(smallest, c(60, 3600, 86400))]
    }
  }

  # Measure the smallest gap between positions, and check each axis for regular spacing within 2%
  gaps <- lapply(gaps, function(gap) Map(`/`, gap, units))
  gap <- vapply(gaps, function(gap) {
    if (length(unlist(gap)) > 0) min(unlist(gap)) else NA_real_
  }, numeric(1))
  regular <- vapply(unlist(gaps, recursive = FALSE), function(gap) {
    length(gap) == 0 || diff(range(gap)) <= 0.02 * max(gap)
  }, logical(1))

  if (scale_to == "auto") {
    scale_to <- if (!all(is.na(gap)) && all(regular)) "spacing" else "data"
  }
  if (scale_to == "data") {
    return(list(factor = rep(scale, length(gaps)), units = c(x = 1, y = 1)))
  }

  # Share one factor between all panels unless scaling to each panel
  if (scale_to == "spacing") {
    gap[] <- if (all(is.na(gap))) NA_real_ else min(gap, na.rm = TRUE)
    longest[] <- max(longest)
  }
  if (any(is.na(gap) & longest > 0)) {
    cli::cli_warn(c(
      "!" = "{.fn stat_quiver} could not determine a grid size to scale arrows against.",
      "i" = "At least two distinct x or y values are needed; vectors will not be scaled."
    ))
  }
  list(factor = ifelse(is.na(gap) | longest == 0, 1, gap / longest * scale), units = units)
}
