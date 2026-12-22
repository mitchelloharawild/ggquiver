linear <- transform(
  expand.grid(x = c(0, 1, 3, 4), y = c(-1, 0, 2)),
  u = 1 + 2 * x - y, v = 3 - x + 0.5 * y
)
vortex <- transform(
  expand.grid(x = seq(-3, 3, 0.25), y = seq(-3, 3, 0.25)),
  u = -y, v = x
)

# One matrix of x (or y) positions, with a row per arrow and a column per step
positions <- function(path, column) {
  matrix(unlist(lapply(path, function(p) p[, column])), ncol = length(path))
}

test_that("interpolation is exact on grid nodes", {
  field <- field_interpolate(linear)
  expect_equal(field(linear$x, linear$y), list(u = linear$u, v = linear$v))

  set.seed(1)
  irregular <- transform(linear, u = rnorm(12), v = rnorm(12))
  field <- field_interpolate(irregular[sample(nrow(irregular)), ])
  expect_equal(field(irregular$x, irregular$y), list(u = irregular$u, v = irregular$v))
})

test_that("interpolation is bilinear between grid nodes", {
  field <- field_interpolate(linear)
  x <- c(0.5, 2.2, 3.9, 1)
  y <- c(-0.3, 1.1, 0.4, 1.7)
  expect_equal(field(x, y), list(u = 1 + 2 * x - y, v = 3 - x + 0.5 * y))

  corners <- data.frame(x = c(0, 1, 0, 1), y = c(0, 0, 1, 1), u = c(1, 2, 3, 8), v = 0)
  expect_equal(field_interpolate(corners)(0.5, 0.25)$u, 2.5)
})

test_that("interpolation holds edge values outside the grid", {
  field <- field_interpolate(linear)
  expect_equal(
    field(c(-10, 9, 2, 2, 100), c(0.5, 0.5, -7, 50, 100)),
    field(c(0, 4, 2, 2, 4), c(0.5, 0.5, -1, 2, 2))
  )
})

test_that("missing vectors leave neighbouring grid nodes known", {
  missing <- transform(expand.grid(x = 0:4, y = 0:4), u = x + 1, v = y + 1)
  missing$u[missing$x == 2 & missing$y == 2] <- NA
  missing$v[missing$x == 2 & missing$y == 2] <- NA
  field <- field_interpolate(missing)
  expect_equal(field(missing$x, missing$y), list(u = missing$u, v = missing$v))
  expect_true(is.na(field(1.5, 1.5)$u))
})

test_that("rows with missing positions are left out of the grid", {
  extra <- data.frame(x = c(NA, 1, NA), y = c(0, NA, NA), u = 9, v = 9)
  field <- field_interpolate(rbind(extra, linear))
  expect_equal(field(linear$x, linear$y), list(u = linear$u, v = linear$v))
  expect_error(field_interpolate(rbind(extra, linear[-5, ])), "complete grid")
})

test_that("incomplete grids are an error", {
  expect_error(field_interpolate(linear[-5, ]), "complete grid")
  expect_error(field_interpolate(linear[linear$y == 0, ]), "complete grid")
  expect_error(
    field_interpolate(data.frame(x = c(0.1, 0.7, 0.3), y = c(0.2, 0.5, 0.9), u = 1, v = 1)),
    "between data points"
  )
})

test_that("duplicate positions are an error", {
  expect_error(field_interpolate(rbind(linear, linear)), "separate layer")
  expect_error(field_interpolate(linear[c(1:12, 5), ]), "share the same")
})

test_that("arrows follow circles in a vortex", {
  start <- vortex[vortex$x %in% c(0.5, 1, 1.5) & vortex$y == 0, ]
  arc <- c(1, 2, 3)
  field <- field_interpolate(vortex)
  for (sign in c(1, -1)) {
    path <- field_trace(start, field, arc, steps = 100, sign = sign)
    x <- positions(path, 1)
    y <- positions(path, 2)
    expect_equal(dim(x), c(3, 101))
    expect_equal(x[, 1], start$x)
    expect_equal(sqrt(x^2 + y^2), matrix(start$x, 3, 101), tolerance = 1e-6)
    travelled <- rowSums(sqrt((x[, -1] - x[, -101])^2 + (y[, -1] - y[, -101])^2))
    expect_equal(travelled, arc, tolerance = 1e-3)
    expect_equal(atan2(y[, 101], x[, 101]), sign * arc / start$x, tolerance = 1e-6)
  }
})

test_that("arrows stop at sinks", {
  sink <- transform(expand.grid(x = -4:4, y = -4:4), u = -x, v = -y)
  start <- sink[sink$x != 0 | sink$y != 0, ]
  steps <- 29
  path <- field_trace(start, field_interpolate(sink), rep(9, nrow(start)), steps)
  distance <- sqrt(positions(path, 1)^2 + positions(path, 2)^2)
  expect_true(all(distance[, -1] - distance[, -(steps + 1)] < 1e-8))
  expect_lt(max(distance[, steps + 1]), 9 / steps)
  expect_equal(path[[steps + 1]], path[[steps]])
})

test_that("arrows hold their direction through missing cells", {
  gap <- transform(expand.grid(x = 0:6, y = 0:6), u = 1, v = 1)
  gap$u[gap$x == 3 & gap$y == 3] <- NA
  start <- gap[gap$x == 1 & gap$y == 1, ]
  path <- field_trace(start, field_interpolate(gap), 4 * sqrt(2), steps = 20)
  expect_false(anyNA(unlist(path)))
  expect_equal(positions(path, 1)[1, ], seq(1, 5, length.out = 21))
  expect_equal(positions(path, 2)[1, ], seq(1, 5, length.out = 21))

  # Arrows without a vector of their own stay in place
  path <- field_trace(gap, field_interpolate(gap), rep(2, nrow(gap)), steps = 20)
  expect_false(anyNA(unlist(path)))
  expect_equal(path[[21]][is.na(gap$u), ], c(3, 3))
})

test_that("zero vectors do not move", {
  still <- transform(linear, u = 0, v = 0)
  path <- field_trace(still, field_interpolate(still), rep(1, 12), steps = 5)
  expect_equal(path, rep(list(cbind(still$x, still$y)), 6))

  # The centre of a vortex is still, even with a length to travel
  centre <- vortex[vortex$x == 0 & vortex$y == 0, ]
  path <- field_trace(centre, field_interpolate(vortex), 1, steps = 5)
  expect_equal(path[[6]], cbind(0, 0))
})

test_that("arrows follow sharp turns that are not sinks", {
  # A Van der Pol oscillator turns sharply where fast flow meets a slow curve
  vdp <- function(x, y) list(u = y, v = 5 * (1 - x^2) * y - x)
  start <- expand.grid(x = seq(-3, 3, 0.5), y = seq(-3, 3, 0.5))
  start[c("u", "v")] <- vdp(start$x, start$y)
  start <- start[start$x != 0 | start$y != 0, ]
  travelled <- function(length, steps) {
    path <- field_trace(start, vdp, rep(length, nrow(start)), steps)
    Reduce(`+`, Map(function(a, b) sqrt(rowSums((b - a)^2)), path[-length(path)], path[-1]))
  }
  expect_gt(min(travelled(0.5, 29)), 0.4)

  # Coarse steps around a vortex still reach the end of the arrow
  start <- vortex[vortex$x != 0 | vortex$y != 0, ]
  path <- field_trace(start, function(x, y) list(u = -y, v = x), rep(0.75, nrow(start)), 1)
  expect_gt(min(rowSums(abs(path[[2]] - path[[1]]))), 0)
})
