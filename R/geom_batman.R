#' Batman logo as a scatter glyph
#'
#' Draw the Batman logo from the six curves of the Batman equation as a filled
#' polygon at each `(x, y)` position. All glyphs are drawn in one
#' `grid::polygonGrob()` call: the outline is rotated and scaled in `snpc`
#' units (isotropic in physical space), so it keeps its shape even when the
#' panel is not square. `size` is in hundredths of the smaller panel dimension.
#'
#' @param mapping Set of aesthetic mappings created by [ggplot2::aes()].
#' @param data A data frame. If `NULL`, the plot's default data is used.
#' @param stat The statistical transformation used to process the layer data.
#' @param position Position adjustment used to avoid overplotting.
#' @param na.rm If `FALSE`, the default, missing values are removed with a
#'   warning. If `TRUE`, they are silently removed.
#' @param show.legend Whether this layer should be drawn in the legends.
#' @param inherit.aes Whether to inherit the aesthetic mappings of the plot.
#' @param ... Other arguments passed to [ggplot2::layer()].
#' @return A ggplot2 layer.
#' @importFrom ggplot2 layer ggproto Geom aes draw_key_blank
#' @export
#' @examples
#' library(ggplot2)
#' ggplot(mtcars, aes(mpg, disp)) +
#'     geom_batman(aes(size = hp, fill = factor(cyl)), colour = "grey20")
geom_batman <- function(mapping = NULL, data = NULL,
                        stat = "identity", position = "identity",
                        na.rm = FALSE, show.legend = NA, inherit.aes = TRUE, ...) {
    layer(
        data = data,
        mapping = mapping,
        stat = stat,
        geom = GeomBatman,
        position = position,
        show.legend = show.legend,
        inherit.aes = inherit.aes,
        params = list(na.rm = na.rm, ...)
    )
}

# The six curves of the Batman equation, traced as one closed outline:
# head (f5) -> ears (f4/f3) -> inner wing (f6) -> ellipse upper ->
# ellipse lower -> scalloped body (f2) -> mirrored left half.
# Both axes are divided by 14 (the width) so the logo keeps its 14:6 aspect
# ratio; the outline spans [-0.5, 0.5] x [-3/14, 3/14].
.batman_polygon <- local({
    n <- 50
    x6 <- seq(1, 3, length.out = n)
    y6 <- 6 * sqrt(10) / 7 + (1.5 - .5 * x6) -
        (3 * sqrt(10) / 7) * sqrt(4 - (x6 - 1)^2)

    xu <- seq(3, 7, length.out = n)
    yu <- 3 * sqrt(1 - (xu / 7)^2)
    xl <- seq(7, 4, length.out = 40)
    yl <- -3 * sqrt(1 - (xl / 7)^2)

    xb <- seq(4, 0, length.out = 80)
    yb <- xb / 2 - (3 * sqrt(33) - 7) * xb^2 / 112 - 3 +
        sqrt(1 - (abs(xb - 2) - 1)^2)

    right <- rbind(
        c(0, 2.25),
        c(.5, 2.25),
        c(.75, 3),
        c(1, 1),
        cbind(x6, y6),
        cbind(xu, yu),
        cbind(xl, yl),
        cbind(xb, yb)
    )
    left <- right[seq(nrow(right) - 1, 2), , drop = FALSE]
    left[, 1] <- -left[, 1]
    poly <- rbind(right, left)
    poly[, 1] <- poly[, 1] / 14
    poly[, 2] <- poly[, 2] / 14
    poly
})

#' @rdname geom_batman
#' @format NULL
#' @usage NULL
#' @export
GeomBatman <- ggproto("GeomBatman", Geom,
    required_aes = c("x", "y"),
    non_missing_aes = c("size", "angle"),
    default_aes = aes(
        fill = "grey20", colour = NA, size = 16, linetype = 1,
        linewidth = 0.5, alpha = 1, angle = 0
    ),
    draw_panel = function(data, panel_params, coord) {
        coords <- coord$transform(data, panel_params)
        if (nrow(coords) == 0) {
            return(grid::nullGrob())
        }

        m <- nrow(.batman_polygon)
        id <- rep(seq_len(nrow(coords)), each = m)
        theta <- coords$angle[id] * pi / 180
        s <- coords$size[id] / 100
        px <- rep(.batman_polygon[, 1], nrow(coords))
        py <- rep(.batman_polygon[, 2], nrow(coords))

        dx <- s * (px * cos(theta) - py * sin(theta))
        dy <- s * (px * sin(theta) + py * cos(theta))
        grob <- grid::polygonGrob(
            x = grid::unit(coords$x[id], "npc") + grid::unit(dx, "snpc"),
            y = grid::unit(coords$y[id], "npc") + grid::unit(dy, "snpc"),
            id = id,
            gp = grid::gpar(
                fill = coords$fill, col = coords$colour,
                alpha = coords$alpha, lty = coords$linetype,
                lwd = coords$linewidth * ggplot2::.pt
            ),
            default.units = "native"
        )
        ggplot2:::ggname("geom_batman", grob)
    },
    draw_key = draw_key_blank
)
