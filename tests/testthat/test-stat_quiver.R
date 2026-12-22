test_that("automatic scaling checks x/y spacing independently", {
  library(ggplot2)
  # x-spacing is irregular (0, 1, 3) while y-spacing is regular (0, 1, 2, 3).
  # Pooling both dimensions' spacings together previously misdetected this as
  # a grid, purely because the pooled set of spacings ({1, 2, 1, 1, 1})
  # happened to contain few unique values, and incorrectly rescaled the
  # vectors to fit the (non-existent) grid.
  df <- expand.grid(x = c(0, 1, 3), y = c(0, 1, 2, 3))
  df$u <- 3
  df$v <- 0

  d <- layer_data(ggplot(df, aes(x, y, u = u, v = v)) + geom_quiver())

  arrow_length <- sqrt((d$xend - d$x)^2 + (d$yend - d$y)^2)
  expect_equal(unique(arrow_length), 3)
})

test_that("all-zero vectors do not divide by zero", {
  library(ggplot2)
  # When every vector has zero magnitude, scaling by the longest
  # vector previously divided by zero, turning every position into NA with no
  # warning at all.
  df <- data.frame(x = 1:3, y = 1:3, u = 0, v = 0)

  d <- expect_no_warning(
    layer_data(ggplot(df, aes(x, y, u = u, v = v)) + geom_quiver())
  )

  expect_equal(d$x, 1:3)
  expect_equal(d$y, 1:3)
  expect_equal(d$xend, 1:3)
  expect_equal(d$yend, 1:3)
})

test_that("a single data point does not corrupt positions", {
  library(ggplot2)
  # With only one distinct x value and one distinct y value, no grid spacing
  # can be measured. This previously produced `min(): no non-missing
  # arguments to min; returning Inf`, whose Inf/NaN then corrupted even the
  # arrow's start position (x, y), not just its length.
  df <- data.frame(x = 1, y = 1, u = 1, v = 1)

  d <- expect_no_warning(
    layer_data(ggplot(df, aes(x, y, u = u, v = v)) + geom_quiver())
  )
  expect_equal(d$x, 1)
  expect_equal(d$y, 1)
  expect_equal(d$xend, 2)
  expect_equal(d$yend, 2)

  # `scale_to = "spacing"` cannot be honoured either (there is no
  # grid to scale against), but should warn and fall back gracefully rather
  # than producing Inf/NaN.
  expect_warning(
    d2 <- layer_data(ggplot(df, aes(x, y, u = u, v = v)) + geom_quiver(scale_to = "spacing", scale = 2)),
    "could not determine a grid size"
  )
  expect_equal(d2$xend, 2)
  expect_equal(d2$yend, 2)
})

test_that("missing x/y aesthetics give a clear error", {
  library(ggplot2)
  # x and y were missing from required_aes, so omitting them produced a
  # cryptic low-level error ("attempt to apply non-function") from deep
  # inside compute_panel() instead of ggplot2's standard missing-aesthetics
  # message.
  df <- data.frame(u = 1:3, v = 1:3)
  p <- ggplot(df, aes(u = u, v = v)) + geom_quiver()

  expect_error(layer_data(p), "requires the following missing aesthetics")
})

test_that("deprecated arguments warn", {
  for (fn in list(geom_quiver, stat_quiver)) {
    lifecycle::expect_deprecated(fn(vecsize = 2), "scale_to")
    lifecycle::expect_deprecated(fn(vecsize = 0), "scale_to")
    lifecycle::expect_deprecated(fn(center = TRUE), "pivot")
    lifecycle::expect_deprecated(fn(center = FALSE), "pivot")
    lifecycle::expect_deprecated(fn(rescale = TRUE), "not equivalent")
    lifecycle::expect_deprecated(fn(vecsize = NULL), "auto")
    lifecycle::expect_deprecated(fn(vecsize = 2), "scale = 2", fixed = TRUE)
    expect_no_warning(fn())
  }
})

test_that("deprecated arguments cannot be used with their replacements", {
  for (fn in list(geom_quiver, stat_quiver)) {
    expect_error(fn(vecsize = 2, scale = 3), "cannot be used with")
    expect_error(fn(vecsize = 2, scale_to = "data"), "cannot be used with")
    expect_error(fn(center = TRUE, pivot = 1), "cannot be used with")
    expect_error(fn(rescale = TRUE, normalize = TRUE), "cannot be used with")
  }
})

test_that("deprecated arguments match their replacements", {
  library(ggplot2)
  df <- expand.grid(x = 0:4, y = 0:4)
  df$u <- df$x - 1
  df$v <- df$y + 1
  p <- ggplot(df, aes(x, y, u = u, v = v))

  spellings <- list(
    list(old = list(vecsize = NULL), new = list(scale_to = "auto")),
    list(old = list(vecsize = 0), new = list(scale_to = "data")),
    list(old = list(vecsize = 2), new = list(scale_to = "spacing", scale = 2)),
    list(old = list(center = TRUE), new = list(pivot = 0.5)),
    list(old = list(center = FALSE), new = list(pivot = 0))
  )
  for (args in spellings) {
    new <- layer_data(p + do.call(geom_quiver, args$new))
    for (fn in list(geom_quiver, stat_quiver)) {
      old <- suppressWarnings(do.call(fn, args$old), classes = "lifecycle_warning_deprecated")
      expect_equal(layer_data(p + old), new)
    }
    expect_equal(
      layer_data(p + layer("quiver", StatQuiver, position = "identity", params = args$old)),
      new
    )
  }

  # `rescale` standardises u and v
  old <- suppressWarnings(geom_quiver(rescale = TRUE), classes = "lifecycle_warning_deprecated")
  d <- layer_data(p + old)
  expect_equal(d$u, as.numeric(scale(df$u)))
  expect_equal(d$v, as.numeric(scale(df$v)))
})

test_that("normalize draws equal-length arrows that keep their direction", {
  library(ggplot2)
  df <- expand.grid(x = 0:4, y = 0:4)
  df$u <- df$x - 2
  df$v <- df$y - 2
  zero <- df$u == 0 & df$v == 0

  d <- layer_data(ggplot(df, aes(x, y, u = u, v = v)) + geom_quiver(normalize = TRUE, scale = 0.5))
  dx <- d$xend - d$x
  dy <- d$yend - d$y
  expect_equal(sqrt(dx^2 + dy^2), ifelse(zero, 0, 0.5))
  expect_equal(d$length, ifelse(zero, 0, 0.5))
  expect_equal(d$magnitude, sqrt(df$u^2 + df$v^2))
  expect_equal(atan2(dy, dx)[!zero], atan2(df$v, df$u)[!zero])
})

test_that("pivot and scale position and size arrows", {
  library(ggplot2)
  df <- expand.grid(x = 0:2, y = 0:2)
  df$u <- 3
  df$v <- 4
  p <- ggplot(df, aes(x, y, u = u, v = v))

  # The tip is on the point
  d <- layer_data(p + geom_quiver(pivot = 1))
  expect_equal(d$xend, df$x)
  expect_equal(d$yend, df$y)
  expect_equal(d$x, df$x - 0.6)
  expect_equal(d$y, df$y - 0.8)

  # `length` is the drawn length in axis units
  d <- layer_data(p + geom_quiver(scale_to = "data", scale = 2))
  expect_equal(d$length, rep(10, 9))
  expect_equal(sqrt((d$xend - d$x)^2 + (d$yend - d$y)^2), d$length)

  for (scale_to in c("auto", "spacing", "data")) {
    d <- layer_data(p + geom_quiver(scale_to = scale_to, scale = 0))
    expect_equal(d$length, rep(0, 9))
    expect_equal(d$xend, d$x)
    expect_equal(d$yend, d$y)
  }
})

test_that("facets share one factor unless scale_to is panel", {
  library(ggplot2)
  grid <- expand.grid(x = 0:4, y = 0:4)
  df <- rbind(
    transform(grid, u = 1, v = 0, p = "a"),
    transform(grid, u = 10, v = 0, p = "b")
  )
  # Drawn length of the longest arrow in each panel
  panel_length <- function(data, ...) {
    d <- layer_data(ggplot(data, aes(x, y, u = u, v = v)) + geom_quiver(...) + facet_wrap(~p))
    expect_equal(d$length, sqrt((d$xend - d$x)^2 + (d$yend - d$y)^2))
    as.numeric(tapply(d$length, d$PANEL, max))
  }

  expect_equal(panel_length(df), c(0.1, 1))
  expect_equal(panel_length(df, scale_to = "spacing", scale = 2), c(0.2, 2))
  expect_equal(panel_length(df, scale_to = "panel"), c(1, 1))
  expect_equal(panel_length(df, scale_to = "panel", scale = 2), c(2, 2))
  expect_equal(panel_length(df, scale_to = "data", scale = 2), c(2, 20))
  expect_equal(panel_length(df, normalize = TRUE), c(1, 1))

  # Gaps are measured within panels, so offset grids do not shorten arrows
  offset <- transform(df, x = x + ifelse(p == "b", 0.5, 0))
  expect_equal(panel_length(offset), c(0.1, 1))

  # The smallest gap within any panel is used
  wide <- transform(df, x = x * ifelse(p == "b", 3, 1), y = y * ifelse(p == "b", 3, 1))
  expect_equal(panel_length(wide), c(0.1, 1))
  expect_equal(panel_length(wide, scale_to = "panel"), c(1, 3))

  # "auto" leaves the layer unscaled if any panel is not a grid
  irregular <- transform(df, x = ifelse(p == "b", x^2, x))
  expect_equal(panel_length(irregular), c(1, 10))
})

test_that("facets with a single point are drawn", {
  library(ggplot2)
  df <- rbind(
    transform(expand.grid(x = 0:4, y = 0:4), u = 2, v = 0, p = "a"),
    data.frame(x = 1, y = 1, u = 4, v = 0, p = "b")
  )
  p <- ggplot(df, aes(x, y, u = u, v = v)) + facet_wrap(~p)
  panel_length <- function(d) as.numeric(tapply(d$length, d$PANEL, max))

  # The gap is taken from the other panel
  for (scale_to in c("auto", "spacing")) {
    expect_no_warning(d <- layer_data(p + geom_quiver(scale_to = scale_to)))
    expect_equal(panel_length(d), c(0.5, 1))
  }

  expect_warning(
    d <- layer_data(p + geom_quiver(scale_to = "panel", scale = 0.5)),
    "could not determine a grid size"
  )
  expect_equal(panel_length(d), c(0.5, 4))
})

test_that("all-zero vectors in facets have zero length", {
  library(ggplot2)
  df <- rbind(
    transform(expand.grid(x = 0:4, y = 0:4), u = 2, v = 0, p = "a"),
    transform(expand.grid(x = 0:4, y = 0:4), u = 0, v = 0, p = "b")
  )
  for (scale_to in c("auto", "spacing", "panel")) {
    layers <- list(geom_quiver(scale_to = scale_to), facet_wrap(~p))
    expect_no_warning(d <- layer_data(ggplot(df, aes(x, y, u = u, v = v)) + layers))
    expect_equal(d$length, rep(c(1, 0), each = 25))
    expect_no_warning(d <- layer_data(ggplot(df, aes(x, y, u = 0, v = v)) + layers))
    expect_equal(d$length, rep(0, 50))
  }

  # A single zero vector has nothing to scale
  point <- data.frame(x = 1, y = 1, u = 0, v = 0)
  for (scale_to in c("spacing", "panel")) {
    expect_no_warning(
      d <- layer_data(ggplot(point, aes(x, y, u = u, v = v)) + geom_quiver(scale_to = scale_to))
    )
    expect_equal(d$xend, 1)
  }
})

test_that("missing values are removed with a warning and do not affect scaling", {
  library(ggplot2)
  df <- transform(expand.grid(x = 0:4, y = 0:4), u = 2, v = 0)
  extra <- data.frame(x = c(0.5, 0.5, NA, 1), y = c(0, 0, 0, NA), u = c(NA, 1, 1, 1), v = c(1, NA, 1, 1))
  p <- ggplot(rbind(df, extra), aes(x, y, u = u, v = v))

  expect_warning(d <- layer_data(p + geom_quiver()), "Removed 4 rows")
  expect_equal(d$length, rep(1, 25))
  expect_no_warning(d <- layer_data(p + geom_quiver(na.rm = TRUE)))
  expect_equal(d$length, rep(1, 25))

  # A panel with no complete vectors does not affect the others
  df <- rbind(transform(df, p = "a"), transform(df, u = NA, p = "b"))
  p <- ggplot(df, aes(x, y, u = u, v = v)) + facet_wrap(~p)
  expect_warning(d <- layer_data(p + geom_quiver()), "Removed 25 rows")
  expect_equal(d$length, rep(1, 25))

  # A layer with no complete vectors is empty
  p <- ggplot(transform(df, u = NA), aes(x, y, u = u, v = v))
  expect_no_warning(d <- layer_data(p + geom_quiver(na.rm = TRUE)))
  expect_equal(nrow(d), 0)
})

test_that("facets with free and transformed scales are drawn", {
  library(ggplot2)
  df <- expand.grid(x = 1:4, y = 1:4)
  df <- rbind(transform(df, u = 1, v = 0, p = "a"), transform(df, x = x * 10, u = 2, v = 0, p = "b"))
  p <- ggplot(df, aes(x, y, u = u, v = v)) + geom_quiver() + facet_wrap(~p, scales = "free_x")
  expect_equal(layer_data(p)$xend, df$x + df$u / 2)

  d <- layer_data(p + scale_x_log10())
  expect_equal(10^d$x, df$x)
  expect_equal(10^d$xend, df$x + df$u / 2)
})

test_that("arrows along an axis limit are kept", {
  library(ggplot2)
  p <- ggplot(expand.grid(x = 0:4, y = 0:4), aes(x, y, u = 0, v = 1)) + geom_quiver(pivot = 0.5)
  for (scale in list(xlim(0, 4), scale_x_sqrt())) {
    expect_no_warning(d <- layer_data(p + scale))
    expect_identical(d$xend, d$x)
    expect_equal(sum(is.na(d$x)), 0)
  }
})

test_that("grid_dim estimates vectors on an evenly spaced grid", {
  library(ggplot2)
  df <- transform(expand.grid(x = 0:9, y = 0:5), u = x + y, v = 2 * x - y)
  p <- ggplot(df, aes(x, y, u = u, v = v))

  # The number of points is exact, and can differ between axes
  for (n in 1:12) {
    d <- layer_data(p + geom_quiver(grid_dim = n))
    expect_equal(nrow(d), n^2)
  }
  d <- layer_data(p + geom_quiver(grid_dim = c(4, 3)))
  expect_equal(d$x, rep(c(0, 3, 6, 9), times = 3))
  expect_equal(d$y, rep(c(0, 2.5, 5), each = 4))
  expect_equal(d$u, d$x + d$y)
  expect_equal(d$v, 2 * d$x - d$y)
  expect_equal(max(d$length), 2.5)
  expect_equal(layer_data(p + stat_quiver(grid_dim = c(4, 3))), d)

  # The grid of the data gives the data, in any row order
  columns <- c("x", "y", "xend", "yend", "u", "v", "length")
  all <- layer_data(p + geom_quiver())
  expect_equal(layer_data(p + geom_quiver(grid_dim = c(10, 6)))[columns], all[columns])
  expect_equal(layer_data(ggplot(df[60:1, ], aes(x, y, u = u, v = v)) + geom_quiver(grid_dim = c(10, 6)))[columns], all[columns])

  # A single arrow has no gap to fill
  d <- suppressWarnings(layer_data(p + geom_quiver(grid_dim = 1, scale_to = "data")))
  expect_equal(c(d$x, d$y, d$length), c(0, 0, 0))

  # Data along a line can be estimated too
  line <- ggplot(data.frame(x = 0:4, y = 1, u = 0:4, v = 1), aes(x, y, u = u, v = v))
  d <- layer_data(line + geom_quiver(grid_dim = c(9, 3)))
  expect_equal(d$u, 0:8 / 2)
  expect_equal(d$y, rep(1, 9))
})

test_that("grid_dim is evenly spaced on transformed axes", {
  library(ggplot2)
  df <- transform(expand.grid(x = c(1, 10, 100, 1000), y = 0:3), u = x, v = 0)
  d <- layer_data(ggplot(df, aes(x, y, u = u, v = v)) + geom_quiver(grid_dim = c(7, 4)) + scale_x_log10())
  expect_equal(unique(d$x), 0:6 / 2)
  expect_equal(d$u, 10^d$x)
})

test_that("grid_dim covers the data of each panel", {
  library(ggplot2)
  df <- rbind(
    transform(expand.grid(x = 0:8, y = 0:8), u = 1, v = 0, p = "a"),
    transform(expand.grid(x = 0:2 + 0.5, y = 0:2), u = 1, v = 0, p = "b")
  )
  p <- ggplot(df, aes(x, y, u = u, v = v)) + facet_wrap(~p)
  d <- layer_data(p + geom_quiver(grid_dim = 3))
  expect_equal(unique(d$x[d$PANEL == 1]), c(0, 4, 8))
  expect_equal(unique(d$x[d$PANEL == 2]), c(0.5, 1.5, 2.5))
  expect_equal(d$length, rep(1, 18))

  d <- layer_data(p + geom_quiver(grid_dim = 3, scale_to = "panel"))
  expect_equal(d$length, rep(c(4, 1), each = 9))
})

test_that("grid_dim interpolates turn, and evaluates field at the new points", {
  library(ggplot2)
  df <- transform(expand.grid(x = 0:4, y = 0:4), u = 1, v = 0, w = x)
  p <- ggplot(df, aes(x, y, u = u, v = v, turn = w))
  d <- layer_data(p + geom_quiver(curve = TRUE, grid_dim = 9, vertices = 2))
  first <- d[!duplicated(d$group), ]
  expect_equal(first$turn, first$x)
  expect_equal(unique(first$x), 0:8 / 2)

  # Scattered data only needs a field
  points <- data.frame(x = c(0, 2, 1), y = c(1, 0, 2))
  f <- function(x, y) list(u = x^2, v = y)
  d <- layer_data(ggplot(points, aes(x, y)) + geom_quiver(field = f, grid_dim = 5))
  expect_equal(nrow(d), 25)
  expect_equal(d$u, d$x^2)

  # Mapped vectors are used in place of the field, as they are without grid_dim
  d <- layer_data(p + geom_quiver(field = f, grid_dim = 3))
  expect_equal(d$u, rep(1, 9))
})

test_that("grid_dim needs gridded data on continuous axes", {
  library(ggplot2)
  p <- ggplot(data.frame(x = c(0, 2, 1), y = c(1, 0, 2)), aes(x, y, u = 1, v = 1))
  expect_error(layer_data(p + geom_quiver(grid_dim = 3)), "complete grid")
  df <- expand.grid(x = c("a", "b"), y = 0:3)
  p <- ggplot(df, aes(x, y, u = 1, v = 1))
  expect_error(layer_data(p + geom_quiver(grid_dim = 3)), "discrete")
  p <- ggplot(rbind(df, df), aes(as.numeric(factor(x)), y, u = 1, v = 1))
  expect_error(layer_data(p + geom_quiver(grid_dim = 3)), "single vector")
})

test_that("grid_dim evaluates field on discrete axes", {
  library(ggplot2)
  p <- ggplot(data.frame(x = c("a", "b", "c"), y = c(2, 0, 4)), aes(x, y))
  field <- function(x, y) list(u = 0.1, v = x)
  d <- layer_data(p + geom_quiver(field = field, grid_dim = 3))
  expect_equal(as.numeric(d$x), rep(1:3, 3))
  expect_equal(d$y, rep(c(0, 2, 4), each = 3))
  expect_equal(d$v, rep(1:3, 3))
  # Turn rates still need to be interpolated
  expect_error(layer_data(p + geom_quiver(aes(turn = 1), field = field, curve = TRUE, grid_dim = 3)), "discrete")
})

test_that("grid_dim only evaluates field at the new points", {
  library(ggplot2)
  calls <- list()
  field <- function(x, y) {
    calls <<- c(calls, list(x))
    list(u = 1, v = 0)
  }
  p <- ggplot(data.frame(x = c(0, 1, 4, NA), y = c(0, 3, 4, 1)), aes(x, y))
  expect_warning(d <- layer_data(p + geom_quiver(field = field, grid_dim = 3)), "Removed 1 row")
  expect_equal(calls, list(rep(c(0, 2, 4), 3)))
  expect_equal(d$x, rep(c(0, 2, 4), 3))
})

test_that("grid_dim leaves out aesthetics that vary, with a warning", {
  library(ggplot2)
  df <- transform(expand.grid(x = 0:4, y = 0:4), p = x, q = "a")
  p <- ggplot(df, aes(x, y, u = 1, v = 1))
  expect_warning(d <- layer_data(p + geom_quiver(aes(colour = p, linetype = q), grid_dim = 3)), "colour")
  expect_equal(nrow(d), 9)
  expect_equal(unique(d$linetype), "solid")
  expect_no_warning(d <- layer_data(p + geom_quiver(aes(colour = after_stat(magnitude)), grid_dim = 3)))
  expect_true("colour" %in% names(d))
})

test_that("grid_dim keeps the warning for missing positions", {
  library(ggplot2)
  df <- transform(expand.grid(x = 0:5, y = 0:5), u = 1, v = 0)
  extra <- data.frame(x = c(NA, 1, NA), y = c(1, NA, NA), u = 1, v = 0)
  p <- ggplot(rbind(extra, df), aes(x, y, u = u, v = v))
  expect_warning(d <- layer_data(p + geom_quiver(grid_dim = 3)), "Removed 3 rows")
  expect_equal(nrow(d), 9)
  expect_equal(d$length, rep(2.5, 9))

  # There are no arrows next to missing vectors, unless they are on the data
  df$u[df$x == 2] <- NA
  p <- ggplot(df, aes(x, y, u = u, v = v))
  expect_warning(d <- layer_data(p + geom_quiver(grid_dim = 3)), "Removed 3 rows")
  expect_equal(sort(unique(d$x)), c(0, 5))
  expect_warning(d <- layer_data(p + geom_quiver(grid_dim = 6)), "Removed 6 rows")
  expect_equal(sort(unique(d$x)), c(0, 1, 3, 4, 5))

  # No positions at all
  p <- ggplot(transform(df, x = NA_real_), aes(x, y, u = u, v = v))
  expect_no_warning(d <- layer_data(p + geom_quiver(grid_dim = 3, na.rm = TRUE)))
  expect_equal(nrow(d), 0)
})

test_that("invalid grid_dim is an error", {
  library(ggplot2)
  p <- ggplot(expand.grid(x = 0:4, y = 0:4), aes(x, y, u = 1, v = 0))
  for (n in list(0, -1, 2.5, NA_real_, Inf, c(2, 0), 2:4, numeric(), "3", TRUE)) {
    expect_error(layer_data(p + geom_quiver(grid_dim = n)), "must be one or two whole numbers")
  }
  expect_equal(nrow(layer_data(p + geom_quiver(grid_dim = 0.3 / 0.1))), 9)
})

test_that("layers built directly from StatQuiver use the default scale", {
  library(ggplot2)
  p <- ggplot(expand.grid(x = 0:4, y = 0:4), aes(x, y, u = 2, v = 0))
  direct <- layer("quiver", StatQuiver, position = "identity", params = list(scale_to = "spacing"))
  expect_equal(layer_data(p + direct), layer_data(p + geom_quiver(scale_to = "spacing")))
})

vortex <- transform(
  expand.grid(x = seq(-3, 3, 0.25), y = seq(-3, 3, 0.25)),
  u = -y, v = x
)

# Length of each curve, measured along its vertices
curve_length <- function(d) {
  as.numeric(vapply(split(d, d$group), function(a) sum(sqrt(diff(a$x)^2 + diff(a$y)^2)), 0))
}

test_that("curves follow the field and keep straight arrow length", {
  library(ggplot2)
  p <- ggplot(vortex, aes(x, y, u = u, v = v))
  straight <- layer_data(p + geom_quiver(grid_dim = 7))
  d <- layer_data(p + geom_quiver(curve = TRUE, grid_dim = 7))
  expect_equal(layer_data(p + stat_quiver(curve = TRUE, grid_dim = 7)), d)

  # One row per vertex, with a group per arrow in the order of the data
  expect_equal(d$group, rep(1:49, each = 30))
  expect_false(any(c("xend", "yend") %in% names(d)))
  first <- !duplicated(d$group)
  expect_identical(d$x[first], straight$x)
  expect_identical(d$y[first], straight$y)
  expect_equal(d$length[first], straight$length)
  expect_equal(d$magnitude[first], straight$magnitude)
  expect_equal(curve_length(d), straight$length, tolerance = 1e-3)

  # Arrows inside the grid stay on circles
  r <- sqrt(d$x^2 + d$y^2)
  start <- rep(r[first], each = 30)
  expect_lt(max(abs(r - start)[start < 2.2]), 1e-6)

  expect_equal(nrow(layer_data(p + geom_quiver(curve = TRUE, grid_dim = 7, vertices = 5))), 49 * 5)
  normal <- layer_data(p + geom_quiver(curve = TRUE, grid_dim = 7, normalize = TRUE))
  expect_equal(curve_length(normal), as.numeric(straight$magnitude > 0), tolerance = 1e-3)
})

test_that("curves use the field between the points of grid_dim", {
  library(ggplot2)
  # The field turns between the grid points
  df <- transform(expand.grid(x = 0:4, y = 0:4), u = 1, v = ifelse(x %% 2 == 1, 1, 0))
  d <- layer_data(ggplot(df, aes(x, y, u = u, v = v)) + geom_quiver(curve = TRUE, grid_dim = 3))
  tip <- d[!duplicated(d$group, fromLast = TRUE), ]
  inside <- tip$group %% 3 != 0
  expect_true(all(tip$y[inside] > rep(c(0, 2, 4), each = 2) + 0.5))
})

test_that("curves in a constant field match straight arrows", {
  library(ggplot2)
  p <- ggplot(expand.grid(x = 0:4, y = 0:4), aes(x, y, u = 3, v = 4))
  for (pivot in c(0, 0.01, 0.3, 0.5, 0.99, 1)) {
    for (vertices in c(2, 3, 30)) {
      straight <- layer_data(p + geom_quiver(pivot = pivot))
      d <- layer_data(p + geom_quiver(curve = TRUE, pivot = pivot, vertices = vertices))
      tail <- d[!duplicated(d$group), ]
      tip <- d[!duplicated(d$group, fromLast = TRUE), ]
      expect_equal(tail$x, straight$x)
      expect_equal(tail$y, straight$y)
      expect_equal(tip$x, straight$xend)
      expect_equal(tip$y, straight$yend)
    }
  }

  # Negative scales reverse the arrows
  straight <- layer_data(p + geom_quiver(scale = -1))
  d <- layer_data(p + geom_quiver(curve = TRUE, scale = -1))
  tip <- d[!duplicated(d$group, fromLast = TRUE), ]
  expect_equal(tip$x, straight$xend)
  expect_equal(tip$y, straight$yend)
})

test_that("pivot places a vertex of the curve exactly on the point", {
  library(ggplot2)
  p <- ggplot(vortex, aes(x, y, u = u, v = v))
  points <- layer_data(p + geom_quiver(grid_dim = 7, scale = 0))
  for (at in list(c(0, 1), c(0.01, 2), c(0.5, 16), c(0.99, 30), c(1, 31))) {
    d <- layer_data(p + geom_quiver(curve = TRUE, grid_dim = 7, pivot = at[1], vertices = 31))
    expect_equal(nrow(d), 49 * 31)
    vertex <- d[ave(d$group, d$group, FUN = seq_along) == at[2], ]
    expect_identical(vertex$x, points$x)
    expect_identical(vertex$y, points$y)
    expect_equal(curve_length(d), d$length[!duplicated(d$group)], tolerance = 1e-3)
  }

  # A vertex is added if two cannot hold the tail, point and tip
  expect_equal(nrow(layer_data(p + geom_quiver(curve = TRUE, grid_dim = 7, pivot = 0.5, vertices = 2))), 49 * 3)
})

test_that("curved facets use the field of their own panel", {
  library(ggplot2)
  df <- rbind(
    transform(expand.grid(x = 0:4, y = 0:4), u = 1, v = 0, p = "a"),
    transform(expand.grid(x = 0:2 * 10, y = 0:4), u = 0, v = 2, p = "b")
  )
  p <- ggplot(df, aes(x, y, u = u, v = v)) + geom_quiver(curve = TRUE)
  for (scales in c("fixed", "free")) {
    d <- layer_data(p + facet_wrap(~p, scales = scales))
    tail <- d[!duplicated(d[c("PANEL", "group")]), ]
    tip <- d[!duplicated(d[c("PANEL", "group")], fromLast = TRUE), ]
    expect_equal(tail$group, c(1:25, 1:15))
    expect_equal(tip$x - tail$x, rep(c(0.5, 0), c(25, 15)))
    expect_equal(tip$y - tail$y, rep(c(0, 1), c(25, 15)))
  }
})

test_that("curves are traced before axes are transformed", {
  library(ggplot2)
  df <- transform(expand.grid(x = 1:9, y = 1:9), u = 1, v = y - 5)
  p <- ggplot(df, aes(x, y, u = u, v = v)) + geom_quiver(curve = TRUE)
  linear <- layer_data(p)
  d <- layer_data(p + scale_x_log10())
  expect_equal(10^d$x, linear$x)
  expect_equal(d$y, linear$y)
  expect_no_error(suppressMessages(ggplotGrob(p + scale_x_log10())))
})

test_that("curves stop at sinks", {
  library(ggplot2)
  sink <- transform(expand.grid(x = -4:4, y = -4:4), u = -x, v = -y)
  p <- ggplot(sink, aes(x, y, u = u, v = v))
  d <- layer_data(p + geom_quiver(curve = TRUE, scale = 9))
  tip <- d[!duplicated(d$group, fromLast = TRUE), ]
  expect_lt(max(abs(c(tip$x, tip$y))), 0.5)
})

test_that("missing rows are removed from curves with a warning", {
  library(ggplot2)
  df <- vortex
  df$u[1:30] <- NA
  p <- ggplot(df, aes(x, y, u = u, v = v))
  expect_warning(d <- layer_data(p + geom_quiver(curve = TRUE)), "Removed 30 rows")
  expect_false(anyNA(d$x))
  expect_equal(length(unique(d$group)), nrow(vortex) - 30)

  # Rows without a position are not part of the grid
  extra <- data.frame(x = c(NA, 1), y = c(1, NA), u = 1, v = 1)
  p <- ggplot(rbind(extra, vortex), aes(x, y, u = u, v = v))
  expect_warning(d <- layer_data(p + geom_quiver(curve = TRUE)), "Removed 2 rows")
  expect_equal(length(unique(d$group)), nrow(vortex))

  # Panels and layers without complete rows are empty
  df <- rbind(transform(vortex, p = "a"), transform(vortex, u = NA, p = "b"), transform(vortex, x = NA, p = "c"))
  p <- ggplot(df, aes(x, y, u = u, v = v)) + geom_quiver(curve = TRUE, grid_dim = 7, na.rm = TRUE) + facet_wrap(~p)
  expect_equal(unique(layer_data(p)$PANEL), factor(1, levels = 1:3))
  expect_no_warning(suppressMessages(ggplotGrob(p)))
  for (column in c("x", "u")) {
    empty <- vortex
    empty[[column]] <- NA_real_
    p <- ggplot(empty, aes(x, y, u = u, v = v)) + geom_quiver(curve = TRUE, na.rm = TRUE)
    expect_equal(nrow(expect_no_warning(layer_data(p))), 0)
  }
})

test_that("curves need gridded data", {
  library(ggplot2)
  df <- data.frame(x = c(0.1, 0.7, 0.3), y = c(0.2, 0.5, 0.9))
  p <- ggplot(df, aes(x, y, u = 1, v = 1))
  expect_error(layer_data(p + geom_quiver(curve = TRUE)), "between data points")
  expect_equal(nrow(layer_data(p + geom_quiver())), 3)
})

test_that("invalid curve arguments are errors", {
  library(ggplot2)
  p <- ggplot(expand.grid(x = 0:4, y = 0:4), aes(x, y, u = 1, v = 0))
  for (curve in list(NA, NULL, "TRUE", 1, c(TRUE, FALSE), logical())) {
    expect_error(layer_data(p + geom_quiver(curve = curve)), "curve.*must be")
  }
  for (vertices in list(1, 0, -3, 2.5, NA_real_, Inf, NULL, "30", c(2, 3), TRUE)) {
    expect_error(layer_data(p + geom_quiver(curve = TRUE, vertices = vertices)), "vertices.*must be a single whole number")
  }
  for (pivot in list(-0.1, 1.5, NA_real_, NULL, "0", c(0, 1))) {
    expect_error(layer_data(p + geom_quiver(curve = TRUE, pivot = pivot)), "pivot.*must be a single number")
  }
})

test_that("curves can be drawn by layers built directly from StatQuiver", {
  library(ggplot2)
  p <- ggplot(vortex, aes(x, y, u = u, v = v))
  direct <- layer("quiver", StatQuiver, position = "identity", params = list(curve = TRUE))
  expect_equal(layer_data(p + direct), layer_data(p + geom_quiver(curve = TRUE)))
})

spin <- function(x, y) list(u = -y, v = x)
scattered <- data.frame(x = c(0.1, 0.7, 0.3), y = c(0.2, 0.5, 0.9))

# First and last vertex of each curve
curve_tail <- function(d) d[!duplicated(d$group), ]
curve_tip <- function(d) d[!duplicated(d$group, fromLast = TRUE), ]

test_that("field supplies u and v", {
  library(ggplot2)
  mapped <- layer_data(ggplot(vortex, aes(x, y, u = u, v = v)) + geom_quiver(grid_dim = 7))
  p <- ggplot(vortex, aes(x, y))
  columns <- c("x", "y", "xend", "yend", "u", "v", "magnitude", "length")
  for (fn in list(geom_quiver, stat_quiver)) {
    expect_equal(layer_data(p + fn(field = spin, grid_dim = 7))[columns], mapped[columns])
  }

  # Fields can return data frames and constants, for any number of points
  d <- layer_data(p + geom_quiver(field = function(x, y) data.frame(u = 1, v = x)))
  expect_equal(d$u, rep(1, nrow(vortex)))
  expect_equal(d$v, vortex$x)
  constant <- function(x, y) list(u = 1, v = 0L)
  for (data in list(scattered, scattered[1, ])) {
    d <- layer_data(ggplot(data, aes(x, y)) + geom_quiver(field = constant, curve = TRUE))
    expect_equal(curve_tip(d)$x, data$x + 1)
    expect_equal(curve_tip(d)$y, data$y)
  }

  # Each panel and transformed axis uses the original positions
  df <- rbind(transform(scattered, x = x + 1, p = "a"), transform(scattered, x = x + 2, p = "b"))
  p <- ggplot(df, aes(x, y)) + geom_quiver(field = spin) + facet_wrap(~p) + scale_x_log10()
  expect_equal(layer_data(p)$v, df$x)
})

test_that("curves follow field from scattered points", {
  library(ggplot2)
  d <- layer_data(ggplot(scattered, aes(x, y)) + geom_quiver(field = spin, curve = TRUE, pivot = 0.3))
  expect_equal(unique(d$group), 1:3)
  radius <- sqrt(scattered$x^2 + scattered$y^2)
  expect_equal(sqrt(d$x^2 + d$y^2), rep(radius, each = 30), tolerance = 1e-6)
  expect_equal(curve_length(d), radius, tolerance = 1e-3)
})

test_that("mapped vectors set the length of arrows that follow field", {
  library(ggplot2)
  # The mapped directions are across and against the field
  p <- ggplot(scattered, aes(x, y, u = c(0, -2, 0), v = c(-1, 0, 0)))
  east <- function(x, y) list(u = 5, v = 0)
  straight <- layer_data(p + geom_quiver(field = east))
  expect_equal(straight, layer_data(p + geom_quiver()))

  d <- layer_data(p + geom_quiver(field = east, curve = TRUE))
  expect_equal(curve_tip(d)$x - curve_tail(d)$x, c(1, 2, 0))
  expect_equal(curve_tip(d)$y, scattered$y)

  # The mapped direction is used where the field is missing
  nowhere <- function(x, y) list(u = NA, v = NA)
  d <- layer_data(p + geom_quiver(field = nowhere, curve = TRUE))
  expect_equal(curve_tip(d)$x, straight$xend)
  expect_equal(curve_tip(d)$y, straight$yend)
})

test_that("field is only given finite positions, and can return missing vectors", {
  library(ggplot2)
  half <- function(x, y) {
    stopifnot(is.finite(x), is.finite(y), length(x) == length(y))
    list(u = ifelse(x > 0.2, 1, NA), v = ifelse(x > 0.5, Inf, 0))
  }
  df <- rbind(scattered, data.frame(x = c(NA, 1), y = c(1, NA)))
  for (curve in c(FALSE, TRUE)) {
    p <- ggplot(df, aes(x, y))
    expect_warning(d <- layer_data(p + geom_quiver(field = half, curve = curve)), "Removed 4 rows")
    expect_equal(unique(d$y), 0.9)
    expect_no_warning(layer_data(p + geom_quiver(field = half, curve = curve, na.rm = TRUE)))
  }
  p <- ggplot(transform(df, x = NA_real_), aes(x, y))
  expect_equal(nrow(layer_data(p + geom_quiver(field = half, na.rm = TRUE))), 0)
})

test_that("invalid fields are errors", {
  library(ggplot2)
  p <- ggplot(scattered, aes(x, y))
  for (field in list("spin", 1, list(u = 1, v = 1), ~ .x)) {
    expect_error(layer_data(p + geom_quiver(field = field)), "field.*must be a")
  }
  bad <- list(
    "list or data frame" = function(x, y) x,
    "list or data frame" = function(x, y) cbind(u = x, v = y),
    "list or data frame" = function(x, y) list(u = x, vee = y),
    "must return numbers for v" = function(x, y) list(u = x, v = "1"),
    "one value of u for each position" = function(x, y) list(u = 1:2, v = y),
    "one value of v for each position" = function(x, y) list(u = x, v = numeric())
  )
  # Errors stop the plot, even if the field is only used for the path
  for (i in seq_along(bad)) {
    expect_error(ggplot_build(p + geom_quiver(field = bad[[i]])), names(bad)[i])
    expect_error(ggplot_build(p + geom_quiver(aes(u = 1, v = 1), field = bad[[i]], curve = TRUE)), names(bad)[i])
  }
})

test_that("missing u and v aesthetics are an error without field", {
  library(ggplot2)
  p <- ggplot(scattered, aes(x, y))
  expect_error(ggplot_build(p + geom_quiver()), "aesthetics u and v")
  expect_error(ggplot_build(p + geom_quiver(aes(u = 1))), "aesthetics u and v")
  expect_error(ggplot_build(p + geom_quiver(aes(turn = 1), curve = TRUE)), "aesthetics u and v")
  expect_error(ggplot_build(ggplot(scattered, aes(x)) + geom_quiver(field = spin)), "missing aesthetics.*y")
})

test_that("turn draws arcs that close a circle", {
  library(ggplot2)
  df <- data.frame(x = 0, y = 0, u = 1, v = 0)
  p <- ggplot(df, aes(x, y, u = u, v = v))
  for (sign in c(1, -1)) {
    d <- layer_data(p + geom_quiver(aes(turn = sign), curve = TRUE, scale = 2 * pi, vertices = 101))
    expect_equal(c(d$x[101], d$y[101]), c(0, 0))
    # Anticlockwise circles are to the left of the vector
    expect_equal(d$x^2 + (d$y - sign)^2, rep(1, 101))
    expect_equal(d$x[26], sign * sign)
  }
})

test_that("arcs have the length, radius and pivot of their arrow", {
  library(ggplot2)
  df <- transform(scattered, u = c(1, 0, -3), v = c(0, 2, 4), turn = c(0.5, -1, 2))
  p <- ggplot(df, aes(x, y, u = u, v = v, turn = turn))
  speed <- sqrt(df$u^2 + df$v^2)
  centre_x <- df$x - df$v / df$turn
  centre_y <- df$y + df$u / df$turn
  for (normalize in c(FALSE, TRUE)) {
    for (scale in c(0.7, -0.7)) {
      for (at in list(c(0, 1), c(0.01, 2), c(0.5, 51), c(1, 101))) {
        d <- layer_data(p + geom_quiver(
          curve = TRUE, pivot = at[1], vertices = 101, normalize = normalize, scale = scale
        ))
        point <- d[ave(d$group, d$group, FUN = seq_along) == at[2], ]
        expect_identical(point$x, df$x)
        expect_identical(point$y, df$y)
        expect_equal(sqrt((d$x - centre_x[d$group])^2 + (d$y - centre_y[d$group])^2), (speed / abs(df$turn))[d$group])
        expect_equal(curve_length(d), 0.7 * (if (normalize) rep(1, 3) else speed), tolerance = 1e-3)
      }
    }
  }

  # Negative scales follow the arc backwards
  d <- layer_data(p + geom_quiver(curve = TRUE, scale = -0.7))
  back <- layer_data(p + geom_quiver(curve = TRUE, scale = 0.7, pivot = 1))
  expect_equal(curve_tip(d)$x, curve_tail(back)$x)
  expect_equal(curve_tip(d)$y, curve_tail(back)$y)
})

test_that("arrows with no turn are straight", {
  library(ggplot2)
  p <- ggplot(vortex, aes(x, y, u = u, v = v, turn = 0))
  for (pivot in c(0, 0.3, 1)) {
    straight <- layer_data(p + geom_quiver(pivot = pivot))
    d <- layer_data(p + geom_quiver(curve = TRUE, pivot = pivot))
    expect_identical(curve_tail(d)$x, straight$x)
    expect_identical(curve_tail(d)$y, straight$y)
    expect_identical(curve_tip(d)$x, straight$xend)
    expect_identical(curve_tip(d)$y, straight$yend)
  }

  # Arrows along an axis limit are kept
  p <- ggplot(expand.grid(x = 0:4, y = 0:4), aes(x, y, u = 0, v = 1, turn = 0)) + geom_quiver(curve = TRUE, pivot = 0.5)
  for (scale in list(xlim(0, 4), scale_x_sqrt())) {
    expect_no_warning(d <- layer_data(p + scale))
    expect_false(anyNA(d$x))
  }
})

test_that("turn is used before field, and only by curved arrows", {
  library(ggplot2)
  p <- ggplot(transform(vortex, w = 1), aes(x, y, u = u, v = v))
  arcs <- layer_data(p + geom_quiver(aes(turn = w), curve = TRUE, grid_dim = 7))
  east <- function(x, y) list(u = 1, v = 0)
  expect_equal(layer_data(p + geom_quiver(aes(turn = w), curve = TRUE, grid_dim = 7, field = east)), arcs)
  # A vortex turns at one radian per unit of time
  traced <- layer_data(p + geom_quiver(curve = TRUE, grid_dim = 7, field = spin))
  expect_equal(arcs[c("x", "y")], traced[c("x", "y")], tolerance = 1e-6)

  straight <- layer_data(p + geom_quiver())
  d <- layer_data(p + geom_quiver(aes(turn = w)))
  expect_equal(d[names(straight)], straight)

  # Zero vectors stay in place
  d <- layer_data(ggplot(scattered, aes(x, y, u = 0, v = 0, turn = 1)) + geom_quiver(curve = TRUE))
  expect_equal(d$x, rep(scattered$x, each = 30))
})

test_that("missing vectors and turn rates are reported", {
  library(ggplot2)
  df <- transform(scattered, u = c(1, NA, 1), v = 1, w = c(NA, 1, 1))
  p <- ggplot(df, aes(x, y, u = u, v = v, turn = w))
  expect_warning(d <- layer_data(p + geom_quiver(curve = TRUE)), "Removed 2 rows")
  expect_equal(unique(d$group), 1)
  expect_equal(d$x[1], 0.3)
  expect_no_warning(layer_data(p + geom_quiver(curve = TRUE, na.rm = TRUE)))

  # Straight arrows do not need a turn rate
  expect_warning(d <- layer_data(p + geom_quiver()), "Removed 1 row ")
  expect_equal(d$x, c(0.1, 0.3))
})

test_that("arcs are drawn in facets and on transformed axes", {
  library(ggplot2)
  df <- rbind(transform(scattered, w = 1, p = "a"), transform(scattered[1:2, ], w = -2, p = "b"))
  p <- ggplot(transform(df, x = x + 3), aes(x, y, u = 1, v = 1, turn = w)) + geom_quiver(curve = TRUE) + facet_wrap(~p)
  linear <- layer_data(p)
  expect_equal(unique(linear[c("PANEL", "group")])$group, c(1:3, 1:2))
  d <- layer_data(p + scale_x_log10())
  expect_equal(10^d$x, linear$x)
  expect_equal(d$y, linear$y)
})

test_that("invalid scale, pivot and normalize are errors", {
  library(ggplot2)
  p <- ggplot(expand.grid(x = 0:4, y = 0:4), aes(x, y, u = 1, v = 0))
  for (value in list(NA_real_, Inf, "1", c(1, 2), numeric(), TRUE)) {
    expect_error(layer_data(p + geom_quiver(scale = value)), "scale.*must be a single finite number")
    expect_error(layer_data(p + geom_quiver(pivot = value)), "pivot.*must be a single finite number")
  }
  for (value in list(NA, NULL, "TRUE", 1, c(TRUE, FALSE), logical())) {
    expect_error(layer_data(p + geom_quiver(normalize = value)), "normalize.*must be")
  }

  # Straight arrows can be moved away from their point
  d <- layer_data(p + geom_quiver(pivot = -0.5))
  expect_equal(d$x, rep(0:4 + 0.5, 5))
  expect_equal(d$xend - d$x, rep(1, 25))
})

test_that("sources do not need positions in the data", {
  library(ggplot2)
  stat <- ggproto(
    NULL, StatQuiver,
    required_aes = character(),
    source = function(self, data, scales, params) {
      list(data = data.frame(x = 1:3, y = 1:3, u = 1, v = 1, PANEL = data$PANEL[1], group = 1L))
    }
  )
  p <- ggplot(data.frame(z = 1)) + xlim(0, 5) + ylim(0, 5) +
    layer(stat = stat, geom = "quiver", position = "identity")
  expect_equal(layer_data(p)$x, 1:3)
})

test_that("field is only used by straight arrows without u and v", {
  library(ggplot2)
  p <- ggplot(expand.grid(x = 1:3, y = 1:3), aes(x, y, u = 1, v = 1))
  broken <- function(x, y) stop("not used")
  expect_equal(layer_data(p + geom_quiver(field = broken)), layer_data(p + geom_quiver()))
  expect_error(layer_data(p + geom_quiver(field = broken, curve = TRUE)), "not used")
})

test_that("functions need no data", {
  library(ggplot2)
  f <- function(x, y, k = 1) list(u = -k * y, v = x)
  p <- ggplot() + xlim(-3, 3) + ylim(-3, 3)
  d <- layer_data(p + stat_quiver_function(fun = f, grid_dim = 5, args = list(k = 2), curve = TRUE))
  expect_equal(length(unique(d$group)), 25)
  tail <- d[!duplicated(d$group), ]
  expect_equal(tail$magnitude, sqrt(4 * tail$y^2 + tail$x^2))

  # The limits can be given to the layer, and the axes expand to fit every arrow
  for (curve in c(FALSE, TRUE)) {
    p <- ggplot() + stat_quiver_function(fun = f, xlim = c(-3, 3), ylim = c(2, 0), curve = curve)
    expect_no_warning(d <- layer_data(p))
    expect_false(anyNA(d[c("x", "y")]))
    start <- if (curve) curve_tail(d) else d
    expect_equal(sort(unique(start$x)), seq(-3, 3, length.out = 15))
    expect_equal(sort(unique(start$y)), seq(0, 2, length.out = 15))
    expect_gt(max(layer_scales(p)$y$range$range), 2)
  }
})

test_that("functions are the same as fields on a grid", {
  library(ggplot2)
  grid <- expand.grid(x = seq(-3, 3, length.out = 7), y = seq(-3, 3, length.out = 7))
  for (args in list(list(), list(curve = TRUE), list(curve = TRUE, pivot = 0.5, normalize = TRUE, scale = 2))) {
    a <- layer_data(ggplot() + do.call(stat_quiver_function, c(list(fun = spin, xlim = c(-3, 3), ylim = c(-3, 3), grid_dim = 7), args)))
    b <- layer_data(ggplot(grid, aes(x, y)) + do.call(geom_quiver, c(list(field = spin), args)))
    expect_equal(a[names(b)], b)
  }
})

test_that("functions have an exact number of arrows", {
  library(ggplot2)
  for (n in c(1, 2, 7, 16)) {
    d <- layer_data(ggplot() + stat_quiver_function(fun = spin, xlim = c(1, 3), ylim = c(1, 3), grid_dim = n))
    expect_equal(nrow(d), n^2)
    expect_equal(c(d$x[1], d$y[1]), c(1, 1))
  }
  # Positions are not repeated if the range is a single value
  p <- ggplot(data.frame(x = 1, y = 1:3), aes(x, y)) + geom_point()
  d <- layer_data(ggplot() + stat_quiver_function(fun = spin, xlim = c(0, 1), ylim = c(0, 1), grid_dim = c(4, 2)))
  expect_equal(c(length(unique(d$x)), length(unique(d$y))), c(4, 2))
  expect_equal(nrow(layer_data(p + stat_quiver_function(fun = spin, grid_dim = 5), 2)), 5)
})

test_that("functions draw the same grid when limits are in either order", {
  library(ggplot2)
  draw <- function(xlim, ...) layer_data(ggplot() + stat_quiver_function(fun = spin, xlim = xlim, ylim = c(0, 1), ...))
  expect_equal(draw(c(3, 1), grid_dim = 4), draw(c(1, 3), grid_dim = 4))
  expect_equal(draw(c(3, 1), grid_dim = c(1, 2))$x, c(1, 1))
})

test_that("functions work with discrete axes", {
  library(ggplot2)
  p <- ggplot(data.frame(x = c("a", "b", "c"), y = 1:3), aes(x, y)) + geom_point()
  d <- layer_data(p + stat_quiver_function(fun = function(x, y) list(u = 0.1, v = x), grid_dim = 3), 2)
  expect_equal(as.numeric(d$x), rep(1:3, 3))
  expect_equal(d$v, rep(1:3, 3))
})

test_that("functions cover the data in each panel", {
  library(ggplot2)
  p <- ggplot(vortex, aes(x, y)) + geom_point() + stat_quiver_function(fun = spin, grid_dim = 5)
  expect_equal(range(layer_data(p, 2)$x), c(-3, 3))
  expect_no_warning(suppressMessages(ggplotGrob(p)))

  # Inherited aesthetics do not repeat or remove arrows
  p <- ggplot(mpg, aes(displ, hwy, colour = class, group = drv, u = 1, v = 1, turn = 2, label = model)) + geom_point()
  layer <- stat_quiver_function(fun = function(x, y) list(u = 0.1, v = x), grid_dim = 4)
  expect_no_warning(d <- layer_data(p + layer, 2))
  expect_equal(nrow(d), 16)
  for (scales in c("fixed", "free")) {
    expect_no_warning(d <- layer_data(p + layer + facet_wrap(~class, scales = scales), 2))
    expect_equal(as.numeric(table(d$PANEL)), rep(16, 7))
    expect_length(unique(d$colour), 7)
    range <- if (scales == "free") range(mpg$displ[mpg$class == "2seater"]) else range(mpg$displ)
    expect_equal(range(d$x[d$PANEL == 1]), range)
  }

  # Aesthetics that vary within any panel are left out
  expect_no_warning(d <- layer_data(p + layer + facet_wrap(~drv), 2))
  expect_length(unique(d$colour), 1)

  # Aesthetics can be set for the layer
  p <- ggplot() + stat_quiver_function(aes(linetype = "a", colour = after_stat(magnitude)), fun = spin, xlim = c(0, 1), ylim = c(0, 1), grid_dim = 3)
  expect_length(unique(layer_data(p)$colour), 6)
})

test_that("functions use the original scale of transformed axes", {
  library(ggplot2)
  at <- NULL
  f <- function(x, y) {
    at <<- unique(x)
    list(u = 0, v = 1)
  }
  layer <- stat_quiver_function(fun = f, xlim = c(1, 100), ylim = c(0, 1), grid_dim = 3)
  d <- layer_data(ggplot() + layer + scale_x_log10())
  expect_equal(at, c(1, 10, 100))
  expect_equal(unique(d$x), 0:2)
  d <- layer_data(ggplot() + layer + scale_x_reverse())
  expect_equal(sort(at), c(1, 50.5, 100))
  expect_equal(unique(d$x), -at)

  # Limits from the scale
  layer <- stat_quiver_function(fun = f, ylim = c(0, 1), grid_dim = 3)
  layer_data(ggplot() + layer + scale_x_log10(limits = c(1, 100)))
  expect_equal(at, c(1, 10, 100))
})

test_that("curved arrows follow functions outside the limits", {
  library(ggplot2)
  d <- layer_data(ggplot() + stat_quiver_function(fun = spin, xlim = c(-3, 3), ylim = c(-3, 3), grid_dim = 7, curve = TRUE, scale = 3))
  radius <- sqrt(d$x^2 + d$y^2)
  expect_equal(radius, ave(radius, d$group, FUN = function(r) r[1]), tolerance = 1e-5)
  expect_gt(max(d$y), 3)
})

test_that("invalid functions and limits are errors", {
  library(ggplot2)
  p <- function(..., xlim = c(0, 1), ylim = c(0, 1)) {
    ggplotGrob(ggplot() + stat_quiver_function(..., xlim = xlim, ylim = ylim))
  }
  expect_error(p(), "fun")
  expect_error(p(fun = "spin"), "fun.*must be a")
  expect_error(p(fun = function(x, y) x), "fun.*must return a list")
  expect_error(p(fun = function(x, y) list(u = 1:2, v = 1)), "fun.*must return one value")
  expect_error(p(fun = spin, field = spin), "in place of")
  expect_error(p(fun = spin, grid_dim = NULL), "must be one or two whole numbers")
  expect_error(p(fun = spin, grid_dim = 0), "must be one or two whole numbers")
  for (limits in list(1, c(0, NA), c(0, Inf), 1:3, c("a", "b"))) {
    expect_error(p(fun = spin, xlim = limits), "xlim.*must be two finite numbers")
    expect_error(p(fun = spin, ylim = limits), "ylim.*must be two finite numbers")
  }
  expect_error(p(fun = spin, xlim = NULL), "range of x")
  expect_error(p(fun = spin, ylim = NULL), "range of y")
  expect_error(ggplotGrob(ggplot() + scale_x_continuous() + stat_quiver_function(fun = spin)), "range of x")
  expect_error(
    ggplotGrob(ggplot() + scale_x_log10() + stat_quiver_function(fun = spin, xlim = c(0, 1), ylim = c(0, 1))),
    "xlim.*transformation"
  )
})

test_that("arrows on Date axes do not snap to whole days", {
  library(ggplot2)
  start <- as.Date("2024-01-01")
  for (by in c(1, 7)) {
    df <- expand.grid(x = start + by * 0:4, y = by * 0:3)
    p <- ggplot(df, aes(x, y, u = 1, v = 0.5))
    span <- by * c(1, 0.5) / sqrt(1.25)

    d <- layer_data(p + geom_quiver())
    expect_equal(d$x, as.numeric(df$x))
    expect_equal(d$xend - d$x, rep(span[1], 20))
    expect_equal(d$yend - d$y, rep(span[2], 20))
    expect_equal(d$length, rep(by, 20))

    d <- layer_data(p + geom_quiver(pivot = 0.5))
    expect_equal(as.numeric(df$x) - d$x, rep(span[1] / 2, 20))
    expect_equal(d$xend - as.numeric(df$x), rep(span[1] / 2, 20))
  }

  d <- layer_data(p + geom_quiver(scale_to = "data", scale = 0.5))
  expect_equal(d$xend - d$x, rep(0.5, 20))

  # Dates on the y axis, and on both axes
  d <- layer_data(ggplot(df, aes(y, x, u = 0.5, v = 1)) + geom_quiver())
  expect_equal(d$yend - d$y, rep(span[1], 20))
  both <- expand.grid(x = start + 0:2, y = start + 0:2)
  d <- layer_data(ggplot(both, aes(x, y, u = 3, v = 4)) + geom_quiver())
  expect_equal(d$xend - d$x, rep(0.6, 9))
  expect_equal(d$yend - d$y, rep(0.8, 9))
})

test_that("date-time gaps are measured in the unit that suits them", {
  library(ggplot2)
  start <- as.POSIXct("2024-01-01", tz = "UTC")
  # The gap in seconds, and the unit it is measured in
  gaps <- list(c(30, 1), c(600, 60), c(3600, 3600), c(6 * 3600, 3600), c(86400, 86400), c(7 * 86400, 86400))
  for (gap in gaps) {
    df <- expand.grid(x = start + gap[1] * 0:4, y = 0:3)
    p <- ggplot(df, aes(x, y, u = 1, v = 0.5))
    for (scale_to in c("auto", "spacing", "panel")) {
      d <- layer_data(p + geom_quiver(scale_to = scale_to))
      expect_equal(d$xend - d$x, rep(gap[2] / sqrt(1.25), 20), tolerance = 1e-6)
      expect_equal(d$yend - d$y, rep(0.5 / sqrt(1.25), 20))
      expect_equal(d$length, rep(1, 20))
    }

    d <- layer_data(p + geom_quiver(scale_to = "data"))
    expect_equal(d$xend - d$x, rep(1, 20), tolerance = 1e-6)
    expect_equal(d$yend - d$y, rep(0.5, 20))
    d <- suppressWarnings(layer_data(p + geom_quiver(vecsize = 0)), classes = "lifecycle_warning_deprecated")
    expect_equal(d$xend - d$x, rep(1, 20), tolerance = 1e-6)
  }

  # Seconds are used if the gaps are irregular
  df <- expand.grid(x = start + 3600 * c(0, 1, 3, 7), y = 0:3)
  d <- layer_data(ggplot(df, aes(x, y, u = 1, v = 0.5)) + geom_quiver())
  expect_equal(d$xend - d$x, rep(1, 16), tolerance = 1e-6)

  # Each axis has its own unit
  df <- expand.grid(x = start + 3600 * 0:2, y = start + 86400 * 0:2)
  d <- layer_data(ggplot(df, aes(x, y, u = 3, v = 4)) + geom_quiver())
  expect_equal(d$xend - d$x, rep(0.6 * 3600, 9), tolerance = 1e-6)
  expect_equal(d$yend - d$y, rep(0.8 * 86400, 9), tolerance = 1e-6)
})

test_that("facets share the unit of the smallest date-time gap", {
  library(ggplot2)
  start <- as.POSIXct("2024-01-01", tz = "UTC")
  df <- rbind(
    cbind(expand.grid(x = start + 3600 * 0:3, y = 0:2), panel = "a"),
    cbind(expand.grid(x = start + 86400 * 0:3, y = 0:2), panel = "b")
  )
  p <- ggplot(df, aes(x, y, u = 1, v = 0))
  for (scales in c("fixed", "free")) {
    d <- layer_data(p + geom_quiver() + facet_wrap(~panel, scales = scales))
    expect_equal(d$xend - d$x, rep(3600, 24), tolerance = 1e-6)
  }

  # Gaps are measured on the new grid
  hourly <- expand.grid(x = start + 1800 * 0:6, y = 0:3)
  d <- layer_data(ggplot(hourly, aes(x, y, u = 1, v = 0)) + geom_quiver(grid_dim = 4))
  expect_equal(unique(d$x), as.numeric(start) + 3600 * 0:3)
  expect_equal(d$xend - d$x, rep(3600, nrow(d)), tolerance = 1e-6)

  # Grid points can fall between dates
  daily <- expand.grid(x = as.Date("2024-01-01") + 0:2, y = 0:2)
  d <- layer_data(ggplot(daily, aes(x, y, u = as.numeric(x), v = 0)) + geom_quiver(grid_dim = 5))
  expect_equal(unique(d$x), as.numeric(daily$x[1]) + 0:4 / 2)
  expect_equal(d$u, d$x)
})

test_that("curves work on date and date-time axes", {
  library(ggplot2)
  starts <- list(as.Date("2024-01-01") + 0:4, as.POSIXct("2024-01-01", tz = "UTC") + 3600 * 0:4)
  for (x in starts) {
    unit <- as.numeric(x[2]) - as.numeric(x[1])
    df <- expand.grid(x = x, y = 0:4)
    df$hour <- as.numeric(df$x - x[1], units = if (unit == 1) "days" else "hours") - 2

    # A constant field gives the same arrows as straight arrows
    p <- ggplot(df, aes(x, y, u = 1, v = 0.5))
    for (pivot in c(0, 0.5, 1)) {
      straight <- layer_data(p + geom_quiver(pivot = pivot))
      for (curve in list(layer_data(p + geom_quiver(curve = TRUE, pivot = pivot)),
                         layer_data(p + geom_quiver(aes(turn = 0), curve = TRUE, pivot = pivot)))) {
        first <- !duplicated(curve$group)
        last <- !duplicated(curve$group, fromLast = TRUE)
        origin <- as.numeric(x[1])
        expect_equal((curve$x[first] - origin) / unit, (straight$x - origin) / unit, tolerance = 1e-6)
        expect_equal((curve$x[last] - origin) / unit, (straight$xend - origin) / unit, tolerance = 1e-6)
        expect_equal(curve$y[first], straight$y, tolerance = 1e-6)
        expect_equal(curve$y[last], straight$yend, tolerance = 1e-6)
      }
    }

    # Other fields and arcs are the same as on a numeric axis
    df$turn <- 1
    for (mapping in list(aes(x, y, u = -(y - 2), v = hour), aes(x, y, u = 1, v = 0, turn = turn))) {
      timed <- layer_data(ggplot(df, mapping) + geom_quiver(curve = TRUE, grid_dim = 3))
      mapping$x <- quote(hour)
      number <- layer_data(ggplot(df, mapping) + geom_quiver(curve = TRUE, grid_dim = 3))
      expect_equal((timed$x - as.numeric(x[1])) / unit - 2, number$x, tolerance = 1e-6)
      expect_equal(timed$y, number$y, tolerance = 1e-6)
      expect_equal(timed$length, number$length)
    }
  }
})

test_that("field is given numbers on date and date-time axes", {
  library(ggplot2)
  for (x in list(as.Date("2024-01-01") + 0:3, as.POSIXct("2024-01-01", tz = "UTC") + 3600 * 0:3)) {
    df <- expand.grid(x = x, y = 0:3)
    seen <- NULL
    field <- function(x, y) {
      expect_false(is.object(x))
      seen <<- range(seen, x)
      list(u = 1, v = 0)
    }
    d <- layer_data(ggplot(df, aes(x, y)) + geom_quiver(field = field))
    expect_equal(seen, as.numeric(range(x)))
    layer_data(ggplot(df, aes(x, y)) + geom_quiver(field = field, curve = TRUE))
    # Curves call the field along each arrow, in the scale's own numbers
    expect_equal(seen[2] - as.numeric(x[4]), as.numeric(x[2]) - as.numeric(x[1]), tolerance = 1e-6)
  }
})

test_that("missing dates are removed with a warning", {
  library(ggplot2)
  df <- expand.grid(x = as.Date("2024-01-01") + 0:3, y = 0:3)
  df$x[1] <- NA
  p <- ggplot(df, aes(x, y, u = 1, v = 0))
  expect_warning(d <- layer_data(p + geom_quiver()), "1 row")
  expect_equal(d$xend - d$x, rep(1, 15))
  expect_warning(d <- layer_data(p + geom_quiver(field = function(x, y) list(u = 1, v = 0), curve = TRUE)), "1 row")
  expect_equal(length(unique(d$group)), 15)
})

test_that("arrows can be drawn on discrete axes", {
  library(ggplot2)
  df <- expand.grid(x = c("a", "b", "c"), y = 0:3)
  p <- ggplot(df, aes(x, y, u = 3, v = 4))
  d <- layer_data(p + geom_quiver())
  expect_equal(as.numeric(d$x), rep(c(1, 2, 3), 4))
  expect_equal(as.numeric(d$xend - d$x), rep(0.6, 12))
  expect_equal(d$yend - d$y, rep(0.8, 12))

  d <- layer_data(p + geom_quiver(curve = TRUE))
  last <- !duplicated(d$group, fromLast = TRUE)
  expect_equal(as.numeric(d$x[last]), rep(c(1, 2, 3), 4) + 0.6)
})

test_that("functions work with date and date-time axes", {
  library(ggplot2)
  dates <- data.frame(x = as.Date("2024-01-01") + c(0, 10), y = c(0, 10))
  limits <- as.numeric(dates$x)
  seen <- NULL
  fun <- function(x, y) {
    seen <<- range(x)
    list(u = 1, v = 0)
  }

  # The range of another layer, and limits as dates or numbers
  p <- ggplot(dates, aes(x, y)) + geom_point()
  for (arrows in list(
    stat_quiver_function(fun = fun, grid_dim = 5),
    stat_quiver_function(fun = fun, grid_dim = 5, xlim = dates$x),
    stat_quiver_function(fun = fun, grid_dim = 5, xlim = limits)
  )) {
    d <- layer_data(p + arrows, 2)
    expect_equal(seen, limits)
    expect_equal(unique(d$x), limits[1] + 2.5 * 0:4)
    expect_equal(d$xend - d$x, rep(2.5, 25))
  }
  d <- layer_data(p + stat_quiver_function(fun = fun, grid_dim = 5, curve = TRUE), 2)
  expect_equal(max(d$x), limits[2] + 2.5)

  # The scale can be set without a layer
  d <- layer_data(ggplot() + scale_x_date() +
    stat_quiver_function(fun = fun, grid_dim = 5, xlim = dates$x, ylim = c(0, 10)))
  expect_equal(unique(d$x), limits[1] + 2.5 * 0:4)

  times <- as.POSIXct("2024-01-01", tz = "UTC") + 3600 * c(0, 4)
  d <- layer_data(ggplot() + scale_x_datetime() +
    stat_quiver_function(fun = fun, grid_dim = 5, xlim = times, ylim = c(0, 4)))
  expect_equal(seen, as.numeric(times))
  expect_equal(d$xend - d$x, rep(3600, 25), tolerance = 1e-6)

  # Dates need a matching scale
  invalid <- stat_quiver_function(fun = fun, xlim = dates$x, ylim = c(0, 10))
  expect_error(layer_data(ggplot() + invalid), "scale_x_date")
  expect_error(layer_data(ggplot(data.frame(x = 1:2, y = 1:2), aes(x, y)) + geom_point() + invalid, 2), "scale_x_date")
  expect_error(layer_data(ggplot(data.frame(x = c("a", "b"), y = 1:2), aes(x, y)) + geom_point() + invalid, 2), "scale_x_date")
  expect_error(layer_data(p + stat_quiver_function(fun = fun, xlim = as.Date(c("2024-01-01", NA))), 2), "xlim")
})

test_that("even gaps on a rounding boundary are recognised as a grid", {
  library(ggplot2)
  at <- seq(-0.9, 0.9, length.out = 9)
  df <- expand.grid(x = at, y = at)
  d <- layer_data(ggplot(df, aes(x, y, u = 1, v = 0)) + geom_quiver())
  expect_equal(d$xend - d$x, rep(0.225, 81))

  d <- layer_data(ggplot() + stat_quiver_function(
    fun = function(x, y) list(u = 1, v = 0), xlim = c(-0.9, 0.9), ylim = c(-0.9, 0.9), grid_dim = 9
  ))
  expect_equal(d$xend - d$x, rep(0.225, 81))

  # Irregular gaps are still drawn in the units of the axes
  df <- expand.grid(x = c(0, 0.225, 0.46), y = c(0, 0.225, 0.45))
  d <- layer_data(ggplot(df, aes(x, y, u = 1, v = 0)) + geom_quiver())
  expect_equal(d$xend - d$x, rep(1, 9))
})

test_that("reversed time axes keep the direction of arrows", {
  library(ggplot2)
  grid <- expand.grid(i = 0:4, y = 0:4)
  starts <- list(date = as.Date("2026-01-01"), time = as.POSIXct("2026-01-01", tz = "UTC"))
  for (type in names(starts)) {
    df <- transform(grid, x = starts[[type]] + i * if (type == "date") 1 else 3600)
    p <- ggplot(df, aes(x, y, u = 1, v = 0.5))
    for (curve in c(FALSE, TRUE)) {
      field <- function(x, y) {
        expect_true(all(x > 0))
        list(u = 1, v = 0.5)
      }
      layer <- geom_quiver(field = field, curve = curve)
      forward <- layer_data(p + layer)
      reversed <- layer_data(p + layer + scale_x_continuous(transform = c(type, "reverse")))
      expect_equal(as.numeric(reversed$x), -as.numeric(forward$x))
      if (!curve) expect_equal(as.numeric(reversed$xend), -as.numeric(forward$xend))
    }
  }
})

test_that("stat_quiver_function does not accept deprecated arguments", {
  library(ggplot2)
  fun <- function(x, y) list(u = 1, v = 0)
  for (args in list(list(center = TRUE), list(rescale = TRUE), list(vecsize = 2))) {
    layer <- do.call(stat_quiver_function, c(list(fun = fun, xlim = 0:1, ylim = 0:1), args))
    expect_error(layer_data(ggplot() + layer), names(args))
  }
})
