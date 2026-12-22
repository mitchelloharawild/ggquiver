# The arrows of a plot's first layer, as drawn in a panel of a given size in mm
drawn_arrows <- function(p, width = 100, height = 100) {
  grob <- ggplot2::layer_grob(p)[[1]]
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  grid::pushViewport(grid::viewport(width = grid::unit(width, "mm"), height = grid::unit(height, "mm")))
  grid::makeContent(grob)$children[[1]]
}

test_that("Simple trig quiver plot", {
  skip_if_not_installed("vdiffr")
  library(ggplot2)
  plotdata <- expand.grid(x = seq(0, pi, pi / 12), y = seq(0, pi, pi / 12))
  plotdata$u <- cos(plotdata$x)
  plotdata$v <- sin(plotdata$y)

  p1 <- plotdata |>
    ggplot(aes(x = x, y = y, u = u, v = v)) +
    geom_quiver()
  vdiffr::expect_doppelganger("basic quiver plot", p1)

  lifecycle::expect_deprecated(
    p2 <- plotdata |>
      ggplot(aes(x = x, y = y, u = u, v = v)) +
      geom_quiver(rescale = TRUE)
  )
  vdiffr::expect_doppelganger("quiver plot with rescale", p2)

  p3 <- plotdata |>
    ggplot(aes(x = x, y = y, u = u, v = v)) +
    geom_quiver(pivot = 0.5)
  vdiffr::expect_doppelganger("quiver plot with center", p3)

  p4 <- plotdata |>
    ggplot(aes(x = x, y = y, u = u, v = v)) +
    geom_quiver(scale_to = "data")
  vdiffr::expect_doppelganger("quiver plot with vecsize 0", p4)

  set.seed(123)
  randdata <- data.frame(x = rnorm(10), y = rnorm(10))
  randdata$u <- cos(randdata$x)
  randdata$v <- sin(randdata$y)
  
  p5 <- randdata |>
    ggplot(aes(x = x, y = y, u = u, v = v)) +
    geom_quiver()
  vdiffr::expect_doppelganger("quiver plot with random data", p5)
})

test_that("Warns when coord isn't fixed and x/y aspect ratio isn't ~1:1", {
  library(ggplot2)
  d <- data.frame(x = c(0, 1000), y = c(0, 1), u = c(1, 1), v = c(1, 1))

  p <- ggplot(d, aes(x = x, y = y, u = u, v = v)) +
    geom_quiver()
  expect_message(
    ggplotGrob(p),
    "arrow angles can be misleading"
  )

  # coord_fixed() enforces a fixed aspect ratio, so no warning is needed
  p_fixed <- p + coord_fixed()
  expect_no_message(
    ggplotGrob(p_fixed),
    message = "arrow angles can be misleading"
  )

  # Even a fairly small (~20%) deviation from a 1:1 aspect ratio is enough
  # to visibly skew arrow angles, so it should still be flagged.
  d_small <- data.frame(x = c(0, 12), y = c(0, 10), u = c(1, 1), v = c(1, 1))
  p_small <- ggplot(d_small, aes(x = x, y = y, u = u, v = v)) +
    geom_quiver()
  expect_message(
    ggplotGrob(p_small),
    "arrow angles can be misleading"
  )
})

test_that("Legend key shows an arrowhead", {
  skip_if_not_installed("vdiffr")
  library(ggplot2)
  plotdata <- expand.grid(x = seq(0, pi, pi / 12), y = seq(0, pi, pi / 12))
  plotdata$u <- cos(plotdata$x)
  plotdata$v <- sin(plotdata$y)
  plotdata$g <- ifelse(plotdata$x < pi / 2, "a", "b")

  p <- plotdata |>
    ggplot(aes(x = x, y = y, u = u, v = v, colour = g)) +
    geom_quiver()
  vdiffr::expect_doppelganger("quiver plot with legend arrowhead", p)
})

test_that("Custom arrows with grid::arrow", {
  skip_if_not_installed("vdiffr")
  library(ggplot2)
  plotdata <- expand.grid(x = seq(0, pi, pi / 12), y = seq(0, pi, pi / 12))
  plotdata$u <- cos(plotdata$x)
  plotdata$v <- sin(plotdata$y)

  p <- plotdata |>
    ggplot(aes(x = x, y = y, u = u, v = v)) +
    geom_quiver(arrow = grid::arrow(type = "closed"))
  vdiffr::expect_doppelganger("quiver plot with closed arrow", p)
})

vortex <- transform(
  expand.grid(x = seq(-3, 3, 0.25), y = seq(-3, 3, 0.25)),
  u = -y, v = x
)

test_that("Arrowheads are sized with head_size", {
  library(ggplot2)
  # Arrows are 0, 25, 50 and 100 mm long in a 100 mm panel
  df <- data.frame(x = 0, y = 1:4, u = c(0, 1, 2, 4), v = 0)
  mm <- .pt / 96 * 25.4
  draw <- function(...) {
    p <- ggplot(df, aes(x, y, u = u, v = v)) +
      geom_quiver(scale_to = "data", ...) +
      scale_x_continuous(limits = c(0, 4), expand = c(0, 0))
    function(width = 100) {
      as.numeric(suppressMessages(drawn_arrows(p, width = width))$arrow$length)
    }
  }
  expect_equal(draw()(), c(0, 1, 1, 1) * 5 * 0.5 * mm)
  expect_equal(draw(head_size = 8, linewidth = 1)(), c(0, 1, 1, 1) * 8 * mm)
  expect_equal(draw(head_size = unit(2, "cm"))(), c(0, 12.5, 20, 20))
  expect_equal(draw(head_size = rel(0.3))(), c(0, 7.5, 15, 30))
  expect_equal(draw(head_size = function(length, linewidth) 3)(), c(0, 3, 3, 3))
  expect_equal(
    draw(head_size = function(length, linewidth) sqrt(length) + linewidth)(),
    c(0, 5 + 0.5 * mm, sqrt(50) + 0.5 * mm, 10 + 0.5 * mm)
  )
  # Heads follow the drawn size of the panel, and are never more than half of short arrows
  expect_equal(draw(head_size = rel(0.3))(width = 200), c(0, 15, 30, 60))
  expect_equal(draw()(width = 4), pmin(c(0, 0.5, 1, 2), 5 * 0.5 * mm))
  # The length of arrow() is not used
  expect_equal(draw(arrow = arrow(length = unit(9, "mm")))(), draw()())
  expect_null(suppressMessages(drawn_arrows(
    ggplot(df, aes(x, y, u = u, v = v)) +
      geom_quiver(scale_to = "data", arrow = NULL)
  ))$arrow)
})

test_that("Arrowheads match their arrows when others are removed", {
  library(ggplot2)
  df <- data.frame(x = 0, y = 1:3, u = c(1, 9, 2), v = 0)
  p <- ggplot(df, aes(x, y, u = u, v = v)) +
    scale_x_continuous(limits = c(0, 4), expand = c(0, 0))
  expect_warning(
    grob <- suppressMessages(drawn_arrows(p + geom_quiver(scale_to = "data", head_size = rel(0.1)))),
    "Removed 1 row"
  )
  expect_equal(as.numeric(grob$arrow$length), c(2.5, 5))
  expect_no_warning(suppressMessages(drawn_arrows(p + geom_quiver(scale_to = "data", na.rm = TRUE))))
})

test_that("Invalid head_size values are errors", {
  library(ggplot2)
  p <- ggplot(vortex, aes(x, y, u = u, v = v)) + coord_equal()
  for (head_size in list("a", -1, c(1, 2), NA_real_, unit(1:2, "mm"))) {
    expect_error(layer_grob(p + geom_quiver(head_size = head_size)), "head_size")
  }
  expect_error(
    drawn_arrows(p + geom_quiver(head_size = function(length, linewidth) 1:2)),
    "must return a number"
  )
})
