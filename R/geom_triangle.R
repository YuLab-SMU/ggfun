##' ggplot2 layer of triangle
##'
##'
##' @title geom_triangle
##' @param mapping aes mapping
##' @param data data
##' @param ... additional parameters
##' @return ggplot2 layer
##' @importFrom ggplot2 layer
##' @export
##' @examples
##' library(ggplot2)
##' ggplot(mtcars, aes(mpg, disp)) + geom_triangle()
##' @author Shipeng Guo
geom_triangle <- function(mapping = NULL, data = NULL, ...) {
  layer(
    data = data,
    mapping = mapping,
    stat = "identity",
    geom = GeomTriangle,
    position = "identity",
    params = list(...)
  )
}

##' @importFrom ggplot2 ggproto
##' @importFrom ggplot2 Geom
##' @importFrom ggplot2 draw_key_blank
##' @importFrom ggplot2 aes
GeomTriangle <- ggproto("GeomTriangle", Geom,
  draw_panel = function(data, panel_params, coord, slash = "up") {
    slash <- match.arg(slash, c("up", "down"))
    coords <- coord$transform(data, panel_params)
    if (nrow(coords) == 0) {
      return(grid::nullGrob())
    }

    xy <- if (slash == "up") {
      rbind(c(-.5, -.5), c(-.5, .5), c(.5, .5))
    } else {
      rbind(c(-.5, .5), c(.5, .5), c(.5, -.5))
    }

    n <- nrow(coords)
    id <- rep(seq_len(n), each = 3)
    theta <- coords$angle[id] * pi / 180
    s <- coords$size[id] / 100
    px <- rep(xy[, 1], n)
    py <- rep(xy[, 2], n)

    grob <- grid::polygonGrob(
      x = grid::unit(coords$x[id], "npc") +
          grid::unit(s * (px * cos(theta) - py * sin(theta)), "snpc"),
      y = grid::unit(coords$y[id], "npc") +
          grid::unit(s * (px * sin(theta) + py * cos(theta)), "snpc"),
      id = id,
      gp = grid::gpar(fill = coords$fill, col = coords$colour,
                      alpha = coords$alpha),
      default.units = "native"
    )
    ggplot2:::ggname("geom_triangle", grob)
  },

  default_aes = aes(colour = NA, fill = "red", size = 9, linetype = 1,
                    alpha = 1, angle = 0, slash = "up"),
  required_aes = c("x", "y"),
  draw_key = draw_key_blank
)
