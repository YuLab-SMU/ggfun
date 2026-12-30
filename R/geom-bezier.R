#' Cubic Bezier edge geometry
#'
#' Draw grouped cubic Bezier paths from four control points per group.
#'
#' @param mapping Set of aesthetic mappings created by `aes()`.
#' @param data A data frame containing `x`, `y`, and `group`.
#' @param n Number of points sampled along each Bezier path.
#' @param stat The statistical transformation used to process the layer data.
#' @param position Position adjustment used to avoid overplotting.
#' @param na.rm If `FALSE`, the default, missing values are removed with a
#'   warning. If `TRUE`, they are silently removed.
#' @param show.legend Whether this layer should be drawn in the legends.
#' @param inherit.aes Whether to inherit the aesthetic mappings of the plot.
#'   Defaults to `FALSE`, since each group must supply exactly the four
#'   control points of one Bezier curve.
#' @param ... Additional parameters passed to the layer.
#' @importFrom ggplot2 layer aes draw_key_path
#' @importFrom rlang .data
#' @export
#' @examples
#' library(ggplot2)
#' edges <- data.frame(
#'     x = c(0, 0.4, 1.6, 2),
#'     y = c(0, 1.2, 1.2, 0),
#'     group = 1
#' )
#' ggplot() + geom_bezier(aes(x, y, group = group), data = edges)
geom_bezier <- function(mapping = NULL, data = NULL, n = 100,
                        stat = "identity", position = "identity",
                        na.rm = FALSE, show.legend = NA,
                        inherit.aes = FALSE, ...) {
    layer(
        data = data,
        mapping = mapping,
        stat = stat,
        geom = GeomBezier,
        position = position,
        show.legend = show.legend,
        inherit.aes = inherit.aes,
        params = list(n = n, na.rm = na.rm, ...)
    )
}

#' @rdname geom_bezier
#' @format NULL
#' @usage NULL
#' @export
GeomBezier <- ggplot2::ggproto("GeomBezier", ggplot2::Geom,
    required_aes = c("x", "y", "group"),
    default_aes = ggplot2::aes(
        colour = "black", linewidth = 0.5, linetype = 1,
        alpha = NA
    ),
    draw_panel = function(data, panel_params, coord, n = 100) {
        coords <- coord$transform(data, panel_params)
        if (is.null(coords) || nrow(coords) == 0L) {
            return(grid::nullGrob())
        }
        n <- max(2L, as.integer(n[1L]))
        grp <- coords$group
        ord <- order(grp)
        coords <- coords[ord, , drop = FALSE]
        rle_g <- rle(coords$group)
        if (any(rle_g$lengths != 4L)) {
            stop("geom_bezier() requires exactly four control points per group.")
        }
        n_grp <- length(rle_g$lengths)
        t <- seq(0, 1, length.out = n)
        basis <- rbind((1 - t)^3, 3 * (1 - t)^2 * t, 3 * (1 - t) * t^2, t^3)

        x_mat <- matrix(coords$x, nrow = 4L, ncol = n_grp)
        y_mat <- matrix(coords$y, nrow = 4L, ncol = n_grp)
        x_pts <- as.vector(crossprod(basis, x_mat))
        y_pts <- as.vector(crossprod(basis, y_mat))

        first_idx <- seq.int(1L, by = 4L, length.out = n_grp)
        grob <- grid::polylineGrob(
            x = x_pts,
            y = y_pts,
            id.lengths = rep.int(n, n_grp),
            default.units = "native",
            gp = grid::gpar(
                col = scales::alpha(coords$colour[first_idx], coords$alpha[first_idx]),
                lwd = coords$linewidth[first_idx] * ggplot2::.pt,
                lty = coords$linetype[first_idx]
            )
        )
        ggname("geom_bezier", grob)
    },
    draw_key = ggplot2::draw_key_path
)
