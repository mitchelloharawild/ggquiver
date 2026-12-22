
<!-- README.md is generated from README.Rmd. Please edit that file -->

<!-- badges: start -->

[![R-CMD-check](https://github.com/mitchelloharawild/ggquiver/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/mitchelloharawild/ggquiver/actions/workflows/R-CMD-check.yaml)
[![CRAN_Status_Badge](https://www.r-pkg.org/badges/version/ggquiver)](https://cran.r-project.org/package=ggquiver)
[![Downloads](https://cranlogs.r-pkg.org/badges/ggquiver?color=brightgreen)](https://cran.r-project.org/package=ggquiver)
<!-- badges: end -->

# ggquiver <a href="https://pkg.mitchelloharawild.com/ggquiver/"><img src="man/figures/logo.svg" align="right" height="139" style="height: 139px; width: auto;" alt="ggquiver website" /></a>

Quiver plots for ggplot2. An extension of ‘ggplot2’ to provide quiver
plots to visualise vector fields. This functionality is implemented
using a geom to produce a new graphical layer, which allows aesthetic
options. This layer can be overlaid on a map to improve visualisation of
mapped data.

## Installation

The **stable** version can be installed from CRAN:

``` r
install.packages("ggquiver")
```

The **development** version can be installed from GitHub using:

``` r
# install.packages("remotes")
remotes::install_github("mitchelloharawild/ggquiver")
```

## Usage

*ggquiver* provides `geom_quiver()`, which draws each vector as an
arrow. The arrow starts at `x` and `y`, and `u` and `v` are the
components of the vector along each axis.

### Straight arrows

Arrows are straight by default. This spiral is evaluated on a regular
grid, so the arrows are automatically scaled to fit within the grid
spacing.

``` r
library(ggplot2)
library(ggquiver)
spiral <- expand.grid(x = seq(-2, 2, 0.4), y = seq(-2, 2, 0.4)) |>
  transform(u = -y - 0.3 * x, v = x - 0.3 * y)

ggplot(spiral, aes(x = x, y = y, u = u, v = v)) +
  geom_quiver() +
  coord_equal()
```

![](man/figures/README-straight-1.png)<!-- -->

The usual aesthetics of line geoms are available, and
`after_stat(magnitude)` gives the size of each vector. Arrowheads are
customised with `arrow()`, for example to close them. Their size is a
multiple of the line width by default, and `head_size` changes it. Here
`rel(0.3)` makes each head 30% of the length of its arrow.

``` r
ggplot(spiral, aes(x = x, y = y, u = u, v = v)) +
  geom_quiver(
    aes(colour = after_stat(magnitude)),
    arrow = arrow(type = "closed"), head_size = rel(0.3)
  ) +
  coord_equal()
```

![](man/figures/README-straight-custom-1.png)<!-- -->

Vectors that are already in the units of the axes, such as the seal
movements in *ggplot2*, can be drawn at their actual size with
`scale_to = "data"`. Here `pivot = 0.5` centres each arrow on its
position, instead of starting it there.

``` r
library(maps)
world <- sf::st_as_sf(map('world', plot = FALSE, fill = TRUE))

ggplot(seals) + 
  geom_quiver(
    aes(x = long, y = lat, u = delta_long, v = delta_lat),
    scale_to = "data", pivot = 0.5
  ) + 
  geom_sf(data = world) +
  coord_sf(xlim = c(-173.8, -117.8), ylim = c(28.7, 50.7), expand = FALSE) + 
  labs(title = "Seal movements", x = NULL, y = NULL)
```

![](man/figures/README-sealplot-1.png)<!-- -->

### Curved arrows

A straight arrow only shows the direction at one point, so a long one
can cut across a field that turns. With `curve = TRUE`, arrows bend to
follow the field. Each is as long as the matching straight arrow,
measured along the curve.

This is the same spiral. Longer arrows show more of the curve, so
`grid_dim = 6` uses a coarser grid of 6 by 6 arrows to make room for
them, and `scale = 1.5` makes them 1.5 times their default length.

``` r
ggplot(spiral, aes(x = x, y = y, u = u, v = v)) +
  geom_quiver(curve = TRUE, grid_dim = 6, scale = 1.5, pivot = 0.5) +
  coord_equal()
```

![](man/figures/README-curved-1.png)<!-- -->

On a grid, the field between the data points is interpolated. For
scattered points, give the field as a function of `x` and `y` instead.
The vectors are then calculated from the function, so `u` and `v` are
not needed.

``` r
spiral_field <- function(x, y) {
  data.frame(u = -y - 0.3 * x, v = x - 0.3 * y)
}

set.seed(2267)
points <- data.frame(x = runif(15, -2, 2), y = runif(15, -2, 2))

ggplot(points, aes(x = x, y = y)) +
  geom_point() +
  geom_quiver(field = spiral_field, curve = TRUE, scale = 0.5) +
  coord_equal()
```

![](man/figures/README-curved-field-1.png)<!-- -->

Scattered points have no grid spacing to fit, so arrows are drawn in the
units of the axes. If the vectors are velocities, `scale = 0.5` shows
the movement over half a unit of time.

See the [`geom_quiver()` help
page](https://pkg.mitchelloharawild.com/ggquiver/reference/geom_quiver.html)
for the other options, including arrows that curve at a known turn rate,
and `stat_quiver_function()` for drawing a function without any data.
