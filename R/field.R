# Bilinear interpolation of gridded values, holding edge values outside the grid
field_interpolate <- function(data, values = c("u", "v"), smallest = 2,
                              need = "Curved arrows need",
                              hint = "Supply {.arg field}, a {.code function(x, y)} returning {.field u} and {.field v}, or map the {.field turn} aesthetic.") {
  data <- data[is.finite(data$x) & is.finite(data$y), ]
  gx <- sort(unique(data$x))
  gy <- sort(unique(data$y))
  if (length(gx) < smallest || length(gy) < smallest || nrow(unique(data[c("x", "y")])) < length(gx) * length(gy)) {
    cli::cli_abort(c(
      paste(need, "to know the field between data points."),
      "x" = "{.field x} and {.field y} do not form a complete grid.",
      "i" = hint
    ), call = NULL)
  }
  if (anyDuplicated(data[c("x", "y")]) > 0) {
    cli::cli_abort(c(
      paste(need, "a single vector at each data point."),
      "x" = "Several rows share the same {.field x} and {.field y}.",
      "i" = "Use a separate layer for each field."
    ), call = NULL)
  }
  node <- cbind(match(data$x, gx), match(data$y, gy))
  nodes <- lapply(data[values], function(value) {
    z <- matrix(NA_real_, length(gx), length(gy))
    z[node] <- value
    z
  })
  function(x, y) {
    x <- pmin(pmax(x, gx[1]), gx[length(gx)])
    y <- pmin(pmax(y, gy[1]), gy[length(gy)])
    i <- pmin(findInterval(x, gx), max(length(gx) - 1, 1))
    j <- pmin(findInterval(y, gy), max(length(gy) - 1, 1))
    # Axes with a single position have no next point
    i1 <- pmin(i + 1, length(gx))
    j1 <- pmin(j + 1, length(gy))
    a <- ifelse(i1 > i, (x - gx[i]) / (gx[i1] - gx[i]), 0)
    b <- ifelse(j1 > j, (y - gy[j]) / (gy[j1] - gy[j]), 0)
    # Corners with zero weight are skipped, even if missing
    corner <- function(z, i, j, w) ifelse(w == 0, 0, z[cbind(i, j)] * w)
    bilinear <- function(z) {
      corner(z, i, j, (1 - a) * (1 - b)) + corner(z, i1, j, a * (1 - b)) +
        corner(z, i, j1, (1 - a) * b) + corner(z, i1, j1, a * b)
    }
    lapply(nodes, bilinear)
  }
}

# Estimate the vectors of a panel on an evenly spaced grid covering its positions
grid_estimate <- function(rows, field, arcs, scales, params) {
  placed <- is.finite(rows$x) & is.finite(rows$y)
  if (!is.null(field)) rows[c("u", "v")] <- NA_real_
  if (!any(placed)) return(rows)

  positions <- lapply(c(x = "x", y = "y"), function(axis) {
    scale <- scales[[axis]]
    if ((is.null(field) || arcs) && !is.null(scale) && scale$is_discrete()) {
      cli::cli_abort(c(
        "{.arg grid_dim} cannot be used with a discrete {.field {axis}} axis.",
        "x" = "Vectors cannot be interpolated between discrete values.",
        "i" = "Use {.arg field} in place of {.field u} and {.field v} to evaluate a function instead."
      ), call = NULL)
    }
    type <- params$types[[axis]]
    known <- sort(unique(rows[[axis]][placed]))
    drawn <- as.numeric(axis_transform(scale, type)(known))
    limits <- range(drawn[is.finite(drawn)])
    at <- unique(seq(limits[1], limits[2], length.out = params$grid_dim[[axis]]))
    # Use the exact position of data that a grid point falls on
    nearest <- vapply(at, function(value) which.min(abs(drawn - value)), integer(1))
    on_data <- abs(drawn[nearest] - at) <= 1e-8 * diff(limits)
    if (!is.null(scale) && type != "other") at <- as.numeric(scale$get_transformation()$inverse(at))
    ifelse(on_data, known[nearest], at)
  })
  grid <- expand.grid(positions, KEEP.OUT.ATTRS = FALSE)

  # Evaluate the field if there is one, and interpolate anything else
  if (!is.null(field)) grid[c("u", "v")] <- field(grid$x, grid$y)[c("u", "v")]
  values <- c(if (is.null(field)) c("u", "v"), if (arcs) "turn")
  if (length(values) > 0) {
    estimate <- field_interpolate(
      rows, values, smallest = 1, need = "{.arg grid_dim} needs",
      hint = "Use {.arg field} in place of {.field u} and {.field v}, such as the predictions of a model fitted to the data."
    )
    grid[values] <- estimate(grid$x, grid$y)
  }
  if (arcs) grid$u[!is.finite(grid$turn)] <- NA

  # Keep aesthetics with a single value, and any rows without a position
  others <- setdiff(names(rows), c("x", "y", "u", "v", "turn", "group"))
  constant <- others[vapply(others, function(aes) length(unique(rows[[aes]])) == 1, logical(1))]
  grid[constant] <- rows[1, constant]
  grid$group <- -1L
  rows$group <- -1L
  rbind(grid, rows[!placed, names(grid)])
}

# Check the vectors from a field function, recycling constants and leaving out missing positions
field_check <- function(field, arg = "field") {
  force(field)
  force(arg)
  function(x, y) {
    placed <- is.finite(x) & is.finite(y)
    out <- list(u = rep(NA_real_, length(x)), v = rep(NA_real_, length(x)))
    if (!any(placed)) return(out)
    uv <- field(x[placed], y[placed])
    if (!is.list(uv) || !all(c("u", "v") %in% names(uv))) {
      cli::cli_abort("{.arg {arg}} must return a list or data frame containing {.field u} and {.field v}.", call = NULL)
    }
    for (component in c("u", "v")) {
      value <- uv[[component]]
      if (!is.numeric(value) && !(is.logical(value) && all(is.na(value)))) {
        cli::cli_abort("{.arg {arg}} must return numbers for {.field {component}}, not {.cls {class(value)}}.", call = NULL)
      }
      if (!length(value) %in% c(1, sum(placed))) {
        cli::cli_abort(c(
          "{.arg {arg}} must return one value of {.field {component}} for each position, or a single value.",
          "x" = "It returned {length(value)} value{?s} for {sum(placed)} position{?s}.",
          "i" = "Check that {.arg {arg}} is vectorised over {.arg x} and {.arg y}."
        ), call = NULL)
      }
      out[[component]][placed] <- as.numeric(value)
    }
    out
  }
}

# Trace arrows of a given arc length through a field with RK4, returning one matrix of positions per step
field_trace <- function(data, field, length, steps, sign = 1, refine = TRUE, units = c(1, 1)) {
  pos <- cbind(data$x, data$y)
  last <- cbind(data$u, data$v) / pmax(sqrt(data$u^2 + data$v^2), .Machine$double.eps)
  distance <- rep_len(length / steps, nrow(pos))
  h <- sign * outer(distance, unname(units))
  active <- rep(TRUE, nrow(pos))
  heading <- function(pos, last) {
    uv <- field(pos[, 1], pos[, 2])
    out <- cbind(uv$u, uv$v) / sqrt(uv$u^2 + uv$v^2)
    # Hold the last direction where the field is missing or zero
    hold <- !is.finite(rowSums(out))
    out[hold, ] <- last[hold, ]
    out
  }
  # Start in the direction of the field, if it is known
  last <- heading(pos, last)
  path <- list(pos)
  for (step in seq_len(steps)) {
    k1 <- heading(pos, last)
    k2 <- heading(pos + h / 2 * k1, k1)
    k3 <- heading(pos + h / 2 * k2, k1)
    k4 <- heading(pos + h * k3, k1)
    k <- (k1 + 2 * k2 + 2 * k3 + k4) / 6
    # Stop at sinks, where the direction reverses within a step
    active <- active & rowSums(k1 * last) > 0
    active[is.na(active)] <- FALSE
    smooth <- rowSums(k * k1) > 0.5 & rowSums(k4 * k1) > 0
    bend <- active & !(smooth & !is.na(smooth))
    active <- active & !bend
    pos[active, ] <- (pos + h * k)[active, , drop = FALSE]
    last[active, ] <- k1[active, , drop = FALSE]
    # Retry sharp turns in smaller steps, which only stop at sinks
    if (refine && any(bend)) {
      start <- data.frame(x = pos[bend, 1], y = pos[bend, 2], u = k1[bend, 1], v = k1[bend, 2])
      part <- field_trace(start, field, distance[bend], 32, sign, refine = FALSE, units = units)
      pos[bend, ] <- part[[33]]
      last[bend, ] <- heading(part[[33]], k1[bend, , drop = FALSE])
      active[bend] <- rowSums(abs(part[[33]] - part[[32]])) > 0
    }
    path[[step + 1]] <- pos
  }
  path
}
