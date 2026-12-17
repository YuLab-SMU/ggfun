# ggfun 0.2.3.001

* New `coord_spiral()` draws a series on a multi-revolution Archimedean spiral. `theta` chooses the aesthetic wound onto the angle (`"x"` by default, as in `coord_polar()`), `turns` and `pitch` set the revolutions and the radial distance between whorls, ranges come from the panel scales, and `distance()` makes straight-edge geoms follow the curve.

# ggfun 0.2.3

* New `geom_batman()` draws the Batman logo as a scatter glyph. Map `fill`, `colour`, `size` and `angle` to throw a barrage of batarangs at your plot.
* `geom_triangle()` keeps its shape in panels of any aspect ratio. Two layers with `slash = "up"` and `slash = "down"` can split each heatmap cell into two data channels.

# ggfun 0.2.2

* New `geom_bezier()` draws smooth cubic Bezier curves; `ggtangle` uses it for circular network edges.
* `volplot()` and `geom_volpoint()` have been removed. Use `ivolcano` for volcano plots.
* `set_font()` now works through the ggplot2 theme and also restyles layer text such as `geom_text()` and `ggtree::geom_tiplab()`. It returns the plot, so you can keep adding layers, and `size` is now in points.
* `%<+%` no longer drops data when the plot has no `node` column.

# ggfun 0.2.1

* `geom_segment_c()` is faster, handles vertical and reversed segments, and gains `nsplit` to control how many pieces a segment is split into.
* New `geom_hist()` and `stat_hist()` for histograms drawn the way `hist()` draws them.
* `get_aes_var()` understands rlang's `.data[[var]]` and `.data$var`.
* `element_blinds()` no longer fails when `id.lengths` is missing, and `%<+%` gives a clearer error when annotation data is missing.

# ggfun 0.2.0

* New `geom_xspline()` for smooth spline lines.

# ggfun 0.1.9

* Compatible with ggplot2 4.0.0; `facet_grid()` is re-exported.

# ggfun 0.1.8

* `get_aes_var()` supports quoted complex expressions.

# ggfun 0.1.7

* `td_filter()`, `td_mutate()` and `td_unnest()` moved in from `ggtree`.
* `%<+%` works with `ggtangle` objects.

# ggfun 0.1.6

* New `geom_scatter_rect()` for rectangle markers.
* `%<+%` works with `ggflow` objects.

# ggfun 0.1.5

* `%<+%` is now an S3 operator, with methods for `ggtree` and `ggsc` objects.

# ggfun 0.1.4

* `keybox()` is deprecated; use `element_roundrect()` instead.
* New `theme_noaxis()` hides both axes.

# ggfun 0.1.3

* New `set_point_legend_shape()` to change the shape in a point legend.
* New `get_plot_data()` to extract the data from a ggplot.

# ggfun 0.1.2

* New `get_legend()` to extract a plot's legend.

# ggfun 0.1.1

* `theme_no_margin()` and `theme_fp()` moved in from `aplot` and `ggbreak`.

# ggfun 0.1.0

* `theme_blinds()` replaces `theme_stamp()`.
* `geom_cake()`, `geom_triangle()` and `geom_segment_c()` moved in from `gglayer`.
* New `volplot()` and `geom_volpoint()` for volcano plots (removed in 0.2.2).

# ggfun 0.0.5 – 0.0.9

* New themes: `theme_noxaxis()`, `theme_transparent()`, `theme_nothing()`.
* `identify.gg()`, `ggrange()`, `xrange()` and `yrange()` moved in from `ggtree` and `aplot`.
* Compatible with ggplot2 3.4.0.

# ggfun 0.0.2 – 0.0.4

* New `element_roundrect()` for rounded legend backgrounds.
* `facet_set()` for custom facet labels; `ggbreak2ggplot()`, `is.ggbreak()` and `is.ggtree()` moved in from `aplot`.
* `gglegend()` and `set_font()` moved in from `yyplot`; `get_aes_var()` from `rvcheck`.

# ggfun 0.0.1

* `keybox()` adds a rounded background to ggplot legends.
