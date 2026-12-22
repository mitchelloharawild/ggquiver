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
