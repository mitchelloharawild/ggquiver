test_that("ggarrow draws straight and curved quiver arrows", {
  skip_if_not_installed("ggarrow")
  grid <- expand.grid(x = 1:4, y = 1:4)
  p <- ggplot2::ggplot(grid, ggplot2::aes(x, y, u = -y, v = x)) +
    ggplot2::coord_equal()
  plots <- list(
    straight = p + ggarrow::geom_arrow_segment(stat = StatQuiver, force_arrow = TRUE),
    curved = p + ggarrow::geom_arrow(stat = StatQuiver, curve = TRUE, vertices = 5, force_arrow = TRUE)
  )

  # ggarrow receives the same arrows as geom_quiver()
  columns <- c("x", "y", "xend", "yend")
  expect_equal(
    ggplot2::layer_data(plots$straight)[columns],
    ggplot2::layer_data(p + geom_quiver())[columns]
  )
  columns <- c("x", "y", "group")
  expect_equal(
    ggplot2::layer_data(plots$curved)[columns],
    ggplot2::layer_data(p + geom_quiver(curve = TRUE, vertices = 5))[columns]
  )

  # The arrows are only shaped when drawn
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  for (plot in plots) {
    expect_no_error(print(plot))
  }
})
