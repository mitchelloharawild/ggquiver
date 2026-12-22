# ggquiver (development version)

## Changes to faceted plots

* Arrow lengths can now be compared between facets, which changes existing
  faceted plots. Arrows scaled to the spacing of the data (the default for
  gridded data) now share one scale across all panels. Previously each panel was
  scaled separately, so vectors of 1 and 10 in separate facets were drawn at the
  same length. They are now drawn at 0.1 and 1 times the grid spacing. Use
  `scale_to = "panel"` to restore the old behaviour for gridded data. Plots
  without facets are not affected by this change.

## Changes to arrowheads

* Arrowheads are now 5 times the line width, and at most half the length of the
  arrow, which changes the appearance of existing plots. Previously they were
  always half the length of the arrow, so long arrows had very large heads, and
  sizes were incorrect in panels that weren't square. Use `head_size = rel(0.5)`
  for heads that are always half the length of the arrow.
* Added the `head_size` argument to `geom_quiver()`. It accepts a multiple of the
  line width, a `unit()` for a fixed size, `rel()` for a proportion of the arrow's
  length, or a `function(length, linewidth)` for any other rule.
* Fixed arrowheads having the wrong size when other arrows in the layer were
  removed for being outside the limits.
* `arrow = NULL` now draws lines without arrowheads instead of giving an error,
  and `na.rm = TRUE` now silences the warning about straight arrows that end
  outside the limits.

## New features

* Added curved arrows to `geom_quiver()` and `stat_quiver()`. With
  `curve = TRUE`, arrows on gridded data follow the vector field instead of
  being drawn straight, and are as long as the matching straight arrows.
  `vertices` sets the number of points drawn along each curve.
* Added `stat_quiver_function()`, which draws the vector field of a
  `function(x, y)` without any data. It draws a grid of arrows over `xlim` and
  `ylim`, or over the range of the other layers.
* Added the `field` argument to `geom_quiver()` and `stat_quiver()`, a
  `function(x, y)` returning `u` and `v`. The `u` and `v` aesthetics are optional
  when it is given, and curved arrows follow it from any position, including
  scattered data.
* Added the `turn` aesthetic, the turn rate of each vector in radians per unit of
  time. With `curve = TRUE`, these arrows are drawn as circular arcs.
* Added the `grid_dim` argument to `stat_quiver()` and `stat_quiver_function()`,
  the number of grid points along each axis, such as `grid_dim = 7` or
  `grid_dim = c(20, 10)`. `stat_quiver()` interpolates gridded data to estimate
  vectors at these points, and arrows are scaled to fit the new grid. It can also
  be given to `geom_quiver()`. Every row is still drawn by default.
* Added the `scale`, `scale_to`, `pivot` and `normalize` arguments, which control
  the length and placement of arrows. `normalize = TRUE` draws arrows of equal
  length that keep their direction.
* Added the computed variables `magnitude` (vector speed) and `length` (drawn
  length in axis units), for example `aes(colour = after_stat(magnitude))`. They
  replace the undocumented `veclength` and `vectorsize` variables.
* New sources of vectors can be added by extending `StatQuiver` with a `source()`
  method. See `?StatQuiver` for an example.
* Quiver plots can be drawn with the arrow styles of the ggarrow package, by using
  `stat = "quiver"` in `ggarrow::geom_arrow_segment()` or `ggarrow::geom_arrow()`
  (#11).
* Added an introductory vignette, see `vignette("ggquiver")`.

## Deprecated arguments

* These arguments of `geom_quiver()` and `stat_quiver()` still work, with a
  warning that shows the code to use instead. It is an error to use them with the
  arguments that replace them:
  * `vecsize` is replaced by `scale_to` and `scale`. Use `scale_to = "data"` for
    `vecsize = 0`, and `scale_to = "spacing", scale = k` for `vecsize = k`.
  * `center` is replaced by `pivot`, the part of the arrow placed on the point.
    Use `pivot = 0.5` for `center = TRUE`. `pivot = 1` places the arrow's tip.
  * `rescale` has no equivalent, because it changes the direction of arrows.
    Consider `normalize = TRUE` for equal-length arrows that keep their direction.

## Other changes

* The deprecated arguments are now after `...`, so they must be named in full.
  Unnamed arguments after `position` are now matched to the new arguments.
* `StatQuiver` now scales arrows in `compute_layer()`, so its `compute_panel()`
  method no longer accepts `center`, `rescale` or `vecsize`. Its required
  aesthetics are now only `x` and `y`.
* Arrows on `Date` axes no longer snap to whole days, so they have their true
  length and direction, and centred arrows keep their horizontal part. The same
  applies to the whole periods of other time axes, such as those of the ggtime
  package. Date-time axes keep their existing units.
* `geom_quiver()` and `stat_quiver()` now work with discrete axes.
* Automatic grid detection now compares the gaps between positions relative to
  their size, and accepts differences of up to 2%. Closely spaced irregular
  points, such as positions within 0.01 units, are no longer treated as a grid,
  and evenly spaced data are recognised whatever their gaps.
* Positions that only differ by floating point error, such as `0.3` and
  `0.1 * 3`, are now treated as the same position. Previously arrows scaled to the
  gap between them were too short to see.
* `GeomQuiver` now draws data without `xend` and `yend` as paths, with one arrow
  for each `group`.

# ggquiver 0.5.0
* Fixed automatic `vecsize` grid detection incorrectly rescaling arrows for 
  irregularly spaced data (e.g. GPS coordinates) whenever the x- and y-spacings
  happened to coincide.
* Automatic `vecsize` grid detection now warns instead of erroring when a grid 
  size can't be determined (e.g. a single data point), leaving arrows unscaled.
* `geom_quiver()` now hints to use `coord_fixed()`/`coord_equal()` if needed (#10).
* Legend keys now show an arrowhead, matching the arrows drawn in the panel.


# ggquiver 0.4.0
* Arrows now respect scale transformations on x/y aesthetics (#13).
* Arrows now support `grid::arrow()` appearance options (#14).

# ggquiver 0.3.3
* Remove suggest for ggmap due to upstream api requirements.

# ggquiver 0.3.2 (6 December 2021)
* Improve usage of plot coordinate system when scaling arrow size (#9).
* Fixed angle of line when centered arrows are used.

# ggquiver 0.3.1 (25 November 2021)
* Fixed issue with plotting resized vectors using the `vecsize` option (#8).

# ggquiver 0.3.0 (29 October 2021)
* Improved handling of non cartesian coordinate systems.
* Fixed issue with plotting arrows on `ggmap::qmplot()` (#7).
* Performance improvements.

# Version 0.2.0 (5 February 2019)
* Changed ggplot2 to import
* Updated README to reflect ggmap changes

# Version 0.1.0 (9 August 2017)
* Added automatic grid detection
* Added a `NEWS.md`.
* Added `geom_quiver()` and `stat_quiver()`
* Added unit tests
