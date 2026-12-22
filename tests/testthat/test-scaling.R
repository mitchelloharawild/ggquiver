gaps <- function(...) list(`1` = list(x = c(...), y = c(...)))
number <- c(x = "number", y = "number")

test_that("positions that differ by rounding error are merged", {
  expect_identical(merge_positions(c(0.1 * 3, NA, 0.3, 0)), c(0.3, NA, 0.3, 0))
  expect_identical(merge_positions(c(-1, 5e-17, 0, 1)), c(-1, 0, 0, 1))

  # Distinct positions are not changed, even if they are small or far from zero
  distinct <- list(c(1e-9, 2e-9), 1.7e9 + c(0, 1e-3), c(-6, 0, 6), 5, c(NA, NA), numeric())
  for (at in distinct) expect_identical(merge_positions(at), at)
})

test_that("gaps are regular if they are within 2% of each other", {
  factor <- function(...) arrow_scaling(gaps(...), c(`1` = 2), number)$factor[[1]]
  expect_equal(factor(1, 1), 0.5)
  expect_equal(factor(0.083, 0.084), 0.083 / 2)
  expect_equal(factor(0.001, 0.004), 1)
  expect_equal(factor(1, 1.1), 1)
})

test_that("scale_to sets the factor of each panel", {
  panels <- list(`1` = list(x = 1, y = 1), `2` = list(x = 4, y = 4))
  factor <- function(scale_to) unname(arrow_scaling(panels, c(1, 10), number, 2, scale_to)$factor)
  expect_equal(factor("data"), c(2, 2))
  expect_equal(factor("spacing"), c(0.2, 0.2))
  expect_equal(factor("panel"), c(2, 0.8))
  expect_warning(
    expect_equal(arrow_scaling(gaps(), c(`1` = 1), number, 2, "spacing")$factor[[1]], 1),
    "could not determine a grid size"
  )
})

test_that("date-times are only given units if arrows are scaled to gaps", {
  times <- c(x = "POSIXct", y = "number")
  hourly <- list(`1` = list(x = c(3600, 3600), y = 1))
  expect_equal(arrow_scaling(hourly, 1, times)$units, c(x = 3600, y = 1))
  expect_equal(arrow_scaling(hourly, 1, times, scale_to = "data")$units, c(x = 1, y = 1))
})

test_that("grids with rounding error are drawn like exact grids", {
  library(ggplot2)
  exact <- expand.grid(x = 0:4 / 10, y = 0:4 / 10)
  noisy <- exact
  noisy$x[4] <- 0.1 * 3
  expect_equal(length(unique(noisy$x)), 6)
  for (args in list(list(), list(scale_to = "spacing"), list(curve = TRUE), list(grid_dim = 3))) {
    layer <- do.call(geom_quiver, args)
    expect_equal(
      layer_data(ggplot(noisy, aes(x, y, u = 1, v = y)) + layer),
      layer_data(ggplot(exact, aes(x, y, u = 1, v = y)) + layer)
    )
  }
})

test_that("closely spaced irregular points are not a grid", {
  library(ggplot2)
  df <- data.frame(x = c(0, 1, 4, 5) / 1000, y = c(0, 3, 4, 9) / 1000)
  d <- layer_data(ggplot(df, aes(x, y, u = 1, v = 0)) + geom_quiver())
  expect_equal(d$xend - d$x, rep(1, 4))
})
