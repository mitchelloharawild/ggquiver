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
