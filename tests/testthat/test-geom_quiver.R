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
saddle <- transform(expand.grid(x = -4:4, y = -4:4), u = x, v = -y)

test_that("Curved quiver plots", {
  skip_if_not_installed("vdiffr")
  library(ggplot2)
  p1 <- ggplot(vortex, aes(x, y, u = u, v = v)) +
    geom_quiver(curve = TRUE, grid_dim = 7) +
    coord_equal()
  vdiffr::expect_doppelganger("curved quiver plot", p1)

  p2 <- ggplot(saddle, aes(x, y, u = u, v = v, colour = after_stat(magnitude))) +
    geom_quiver(curve = TRUE, pivot = 0.5, scale = 2, grid_dim = 5) +
    coord_equal()
  vdiffr::expect_doppelganger("curved quiver plot with pivot and colour", p2)

  facets <- rbind(
    transform(vortex, p = "vortex"),
    transform(vortex, u = 2 * x, v = -2 * y, p = "saddle")
  )
  p3 <- ggplot(facets, aes(x, y, u = u, v = v)) +
    geom_quiver(curve = TRUE, grid_dim = 5) +
    facet_wrap(~p) +
    coord_equal()
  vdiffr::expect_doppelganger("curved quiver plot with facets", p3)
})

test_that("Quiver plots of functions and turn rates", {
  skip_if_not_installed("vdiffr")
  library(ggplot2)
  pendulum <- function(x, y) list(u = y, v = -sin(x))
  points <- data.frame(x = c(-2.6, -1.9, -0.8, -0.2, 0.7, 1.4, 2.3, 2.9), y = c(0.9, -0.6, 1.3, 0.5, -1.2, 0.8, -0.4, 1.6))
  p1 <- ggplot(points, aes(x, y)) +
    geom_point() +
    geom_quiver(field = pendulum, curve = TRUE) +
    coord_equal()
  vdiffr::expect_doppelganger("curved quiver plot with field", p1)

  turns <- data.frame(x = 1:7 * 2, y = 0, u = 0, v = 1, turn = -3:3)
  p2 <- ggplot(turns, aes(x, y, u = u, v = v, turn = turn, colour = turn)) +
    geom_quiver(curve = TRUE, scale_to = "data", scale = 1.5) +
    coord_equal()
  vdiffr::expect_doppelganger("curved quiver plot with turn", p2)
})

test_that("Curved arrows draw with each coord", {
  library(ggplot2)
  p <- ggplot(vortex, aes(x, y, u = u, v = v, colour = after_stat(magnitude))) +
    geom_quiver(curve = TRUE, grid_dim = 7)
  coords <- list(coord_polar(), coord_equal(), coord_flip())
  if (requireNamespace("mapproj", quietly = TRUE)) {
    coords <- c(coords, coord_map(), coord_map("orthographic", orientation = c(0, 0, 0)))
  }
  if (requireNamespace("sf", quietly = TRUE) && packageVersion("sf") >= "1.1-0") {
    coords <- c(coords, coord_sf(), coord_sf(crs = 3857, default_crs = sf::st_crs(4326)))
  }
  for (coord in coords) {
    # One arrow for each vector, apart from the still centre
    grob <- suppressMessages(drawn_arrows(p + coord))
    expect_s3_class(grob, "polyline")
    expect_length(unique(grob$id), 48)
    expect_length(grob$arrow$length, 48)
  }
})

test_that("Curved arrowheads are sized from their own arrow", {
  library(ggplot2)
  # Zero vectors, missing vectors and arrows outside the limits are not drawn
  df <- transform(expand.grid(x = 4:0, y = 0:2), u = x, v = 0)
  df$u[df$x == 1 & df$y == 1] <- NA
  p <- ggplot(df, aes(x, y, u = u, v = v)) + geom_quiver(curve = TRUE, head_size = rel(0.3))
  arrow_ratio <- function(p) {
    grob <- suppressMessages(suppressWarnings(drawn_arrows(p)))
    drawn <- tapply(as.numeric(grob$x), grob$id, function(x) diff(range(x)))
    expect_length(drawn, length(grob$arrow$length))
    as.numeric(grob$arrow$length) / (as.numeric(drawn) * 100)
  }
  expect_equal(arrow_ratio(p), rep(0.3, 11))
  expect_equal(arrow_ratio(p + xlim(0, 4.5)), rep(0.3, 8))

  # Straight arrows have the same heads
  straight <- suppressMessages(suppressWarnings(drawn_arrows(
    ggplot(df, aes(x, y, u = u, v = v)) + geom_quiver(head_size = rel(0.3))
  )))
  curved <- suppressMessages(suppressWarnings(drawn_arrows(p)))
  size <- as.numeric(straight$arrow$length)
  expect_equal(as.numeric(curved$arrow$length), size[size > 0])
  expect_equal(curved$gp$lwd[1], straight$gp$lwd[1])
  expect_equal(curved$gp$fill[1], straight$gp$fill[1])
  expect_equal(curved$gp$lineend, straight$gp$lineend)
  expect_equal(curved$gp$linejoin, straight$gp$linejoin)

  # A layer of zero vectors draws nothing
  still <- ggplot(saddle, aes(x, y, u = 0, v = 0)) + geom_quiver(curve = TRUE)
  expect_s3_class(suppressMessages(layer_grob(still))[[1]], "zeroGrob")
})

test_that("Curved arrows partly outside the limits are removed", {
  library(ggplot2)
  df <- transform(expand.grid(x = 0:4, y = 0:4), u = 1, v = 0)
  p <- ggplot(df, aes(x, y, u = u, v = v)) + xlim(0, 4.5)
  expect_warning(
    grob <- suppressMessages(drawn_arrows(p + geom_quiver(curve = TRUE))),
    "Removed 5 arrows"
  )
  expect_length(unique(grob$id), 20)
  expect_no_warning(suppressMessages(layer_grob(p + geom_quiver(curve = TRUE, na.rm = TRUE))))

  # Arrows along a limit are kept
  p <- ggplot(df, aes(x, y, u = 0, v = 1)) + geom_quiver(curve = TRUE, pivot = 0.5)
  for (scale in list(xlim(0, 4), scale_x_sqrt())) {
    grob <- expect_no_warning(suppressMessages(drawn_arrows(p + scale)))
    expect_length(unique(grob$id), 25)
  }
})

test_that("Arrowheads point along curves that stop at sinks", {
  library(ggplot2)
  sink <- transform(expand.grid(x = -3:3, y = -3:3), u = -x, v = -y)
  p <- ggplot(sink, aes(x, y, u = u, v = v)) + geom_quiver(curve = TRUE, scale = 5) + coord_equal()
  grob <- drawn_arrows(p)
  ends <- lapply(split(seq_along(grob$id), grob$id), function(i) {
    x <- as.numeric(grob$x)[i]
    y <- as.numeric(grob$y)[i]
    n <- length(i)
    c(atan2(y[2] - y[1], x[2] - x[1]), atan2(y[n] - y[n - 1], x[n] - x[n - 1]))
  })
  heading <- do.call(rbind, ends)
  expect_equal(cos(heading[, 2]), cos(heading[, 1]))
  expect_equal(sin(heading[, 2]), sin(heading[, 1]))
})

test_that("Curved plots warn about aspect ratios and accept arrow settings", {
  library(ggplot2)
  p <- ggplot(transform(vortex, x = x * 10), aes(x, y, u = u, v = v))
  expect_message(
    ggplotGrob(p + geom_quiver(curve = TRUE, grid_dim = 7)),
    "arrow angles can be misleading"
  )
  expect_no_message(
    ggplotGrob(p + geom_quiver(curve = TRUE, grid_dim = 7) + coord_equal()),
    message = "arrow angles can be misleading"
  )

  custom <- grid::arrow(angle = 15, type = "closed", ends = "both")
  layer <- geom_quiver(curve = TRUE, grid_dim = 7, arrow = custom, linewidth = 1, alpha = 0.5, colour = "red")
  grob <- drawn_arrows(p + layer + coord_equal())
  for (setting in c("angle", "ends", "type")) {
    expect_equal(grob$arrow[[setting]], custom[[setting]])
  }
  expect_equal(unique(grob$gp$fill), "#FF000080")
})


test_that("GeomQuiver draws segments if either end position is given", {
  library(ggplot2)
  p <- ggplot(data.frame(x = 1:3, y = 1:3), aes(x, y, yend = y + 1)) + coord_equal()
  grob <- drawn_arrows(p + layer("quiver", "identity", position = "identity"))
  expect_s3_class(grob, "segments")
  expect_equal(as.numeric(grob$x0), as.numeric(grob$x1))
})

test_that("Function quiver plots can be created without data", {
  library(ggplot2)
  p <- ggplot() +
    stat_quiver_function(
      aes(colour = after_stat(magnitude)),
      fun = function(x, y, k) list(u = y, v = -k * sin(x)), args = list(k = 2),
      xlim = c(-3, 3), ylim = c(-2, 2), grid_dim = 9, curve = TRUE, pivot = 0.5
    ) +
    coord_equal()
  vdiffr::expect_doppelganger("Function quiver plot", p)
})

test_that("Arrowheads are sized with head_size", {
  library(ggplot2)
  # Arrows are 0, 25, 50 and 100 mm long in a 100 mm panel
  df <- data.frame(x = 0, y = 1:4, u = c(0, 1, 2, 4), v = 0)
  mm <- .pt / 96 * 25.4
  for (curve in c(FALSE, TRUE)) {
    # Curves without length are not drawn
    keep <- if (curve) 2:4 else 1:4
    if (curve) df$turn <- 0
    draw <- function(...) {
      p <- ggplot(df, if (curve) aes(x, y, u = u, v = v, turn = turn) else aes(x, y, u = u, v = v)) +
        geom_quiver(scale_to = "data", curve = curve, ...) +
        scale_x_continuous(limits = c(0, 4), expand = c(0, 0))
      function(width = 100) {
        as.numeric(suppressMessages(drawn_arrows(p, width = width))$arrow$length)
      }
    }
    expect_equal(draw()(), c(0, 1, 1, 1)[keep] * 5 * 0.5 * mm)
    expect_equal(draw(head_size = 8, linewidth = 1)(), c(0, 1, 1, 1)[keep] * 8 * mm)
    expect_equal(draw(head_size = unit(2, "cm"))(), c(0, 12.5, 20, 20)[keep])
    expect_equal(draw(head_size = rel(0.3))(), c(0, 7.5, 15, 30)[keep])
    expect_equal(draw(head_size = function(length, linewidth) 3)(), c(0, 3, 3, 3)[keep])
    expect_equal(
      draw(head_size = function(length, linewidth) sqrt(length) + linewidth)(),
      c(0, 5 + 0.5 * mm, sqrt(50) + 0.5 * mm, 10 + 0.5 * mm)[keep]
    )
    # Heads follow the drawn size of the panel, and are never more than half of short arrows
    expect_equal(draw(head_size = rel(0.3))(width = 200), c(0, 15, 30, 60)[keep])
    expect_equal(draw()(width = 4), pmin(c(0, 0.5, 1, 2), 5 * 0.5 * mm)[keep])
    # The length of arrow() is not used
    expect_equal(draw(arrow = arrow(length = unit(9, "mm")))(), draw()())
    expect_null(suppressMessages(drawn_arrows(
      ggplot(df, aes(x, y, u = u, v = v)) +
        geom_quiver(scale_to = "data", field = function(x, y) list(u = 1, v = 0), curve = curve, arrow = NULL)
    ))$arrow)
  }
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
