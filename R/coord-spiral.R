##' @title Spiral coordinate
##'
##' @description
##' `coord_spiral()` is a polar coordinate that keeps winding after one turn,
##' so that a series or a tree is drawn on an Archimedean spiral instead of a
##' circle:
##'
##' \deqn{\theta = 2\pi \cdot turns \cdot t}{theta = 2*pi*turns*t}
##' \deqn{r = R + pitch \cdot turns \cdot t}{r = R + pitch*turns*t}
##'
##' where `t` is the angular variable rescaled to `[0, 1]` and `R` is the
##' radial variable rescaled to `[0, 1]`. `theta` chooses the aesthetic that
##' is mapped to the angle: `"x"` (the default, as in
##' [ggplot2::coord_polar()]) or `"y"`; the other aesthetic becomes the
##' radius. `turns` is the number of revolutions covered by the angular
##' variable, and `pitch` is the radial distance gained per revolution, in
##' units of the span of the radial variable; 1 puts one radial span between
##' two whorls and 0 draws a circle.
##'
##' The ranges of both variables are read from the panel scales when the
##' plot is drawn, so the coordinate composes with scale limits,
##' transformations and facets like [ggplot2::coord_polar()]. Setting
##' `theta.range` or `r.range` pins a range explicitly.  The resulting
##' radius is rescaled to the `[0, 0.4]` donut of `coord_polar()` by
##' dividing by `1 + pitch * turns`.
##'
##' The coordinate reports its own `distance()`, which ggplot2 uses to
##' subdivide straight-edge geoms into short pieces, so `geom_path()`,
##' `geom_line()`, polygons and rectangles follow the spiral without
##' touching the layer data.
##'
##' @param theta the aesthetic mapped to the angle, `"x"` or `"y"`
##' @param turns number of revolutions, a positive number
##' @param pitch radial distance gained per revolution, in units of the span
##'   of the radial variable; 0 draws a circle
##' @param start starting angle in radians, as in [ggplot2::coord_polar()]
##' @param direction 1 or -1, winding direction
##' @param clip should drawing be clipped to the panel, defaults to `"off"`
##' @param theta.range,r.range optional numeric vector of length 2 pinning the
##'   range of the angular and radial variables; `NULL` reads the ranges from
##'   the panel scales at draw time
##' @return a `CoordSpiral` object to be added to a plot
##' @seealso [ggplot2::coord_polar()]
##' @export
##' @examples
##' library(ggplot2)
##' ## four periods, one whorl per period
##' d <- data.frame(x = 1:1000, y = sin(2 * pi * (1:1000) / 250))
##' ggplot(d, aes(x, y)) + geom_path() + coord_spiral(turns = 4)
coord_spiral <- function(theta = "x", turns = 3, pitch = 1,
                         start = -pi/2, direction = 1, clip = "off",
                         theta.range = NULL, r.range = NULL) {
    if (!is.character(theta) || length(theta) != 1L ||
        !theta %in% c("x", "y"))
        stop("`theta` must be \"x\" or \"y\"")
    if (!is.numeric(turns) || length(turns) != 1L || is.na(turns) ||
        turns <= 0)
        stop("`turns` must be a single positive number")
    if (!is.numeric(pitch) || length(pitch) != 1L || is.na(pitch) ||
        pitch < 0)
        stop("`pitch` must be a single non-negative number")
    if (!is.numeric(direction) || length(direction) != 1L ||
        is.na(direction) || !direction %in% c(-1, 1))
        stop("`direction` must be 1 or -1")
    check_range <- function(x, name) {
        if (is.null(x)) return(invisible())
        if (!is.numeric(x) || length(x) != 2L || anyNA(x) || diff(x) <= 0)
            stop(sprintf("`%s` must be a numeric vector of length 2 with the second value larger than the first",
                         name))
        invisible()
    }
    check_range(theta.range, "theta.range")
    check_range(r.range, "r.range")

    ggplot2::ggproto(NULL, CoordSpiral,
        theta = theta,
        r = if (theta == "x") "y" else "x",
        turns = turns, pitch = pitch, start = start,
        direction = direction, clip = clip,
        theta.range = theta.range, r.range = r.range)
}

##' @importFrom ggplot2 ggproto
CoordSpiral <- ggplot2::ggproto("CoordSpiral", ggplot2::CoordPolar,
    theta = "x",
    r = "y",
    turns = 3,
    pitch = 1,
    start = -pi/2,
    direction = 1,
    clip = "off",
    theta.range = NULL,
    r.range = NULL,

    transform = function(self, data, panel_params) {
        if (inherits(data$x, "AsIs") && inherits(data$y, "AsIs"))
            return(data)

        if (self$theta == "x") {
            th <- data$x
            rv <- data$y
        } else {
            th <- data$y
            rv <- data$x
        }
        tr <- self$theta.range
        if (is.null(tr)) tr <- panel_params$theta.range
        rr <- self$r.range
        if (is.null(rr)) rr <- panel_params$r.range

        dt <- diff(tr)
        t <- if (dt > 0) (th - tr[1L]) / dt else rep(0, length(th))
        dr <- diff(rr)
        R <- if (dr > 0) (rv - rr[1L]) / dr else rep(0, length(rv))

        th <- 2 * pi * self$turns * t * self$direction + self$start
        re <- (R + self$pitch * abs(self$turns * t)) /
              (1 + self$pitch * self$turns)
        re <- pmax(re, 0)

        ## keep `r` (0..0.4, like CoordPolar's donut) and `theta` (radians);
        ## layers such as ggtree's geom_taxalink() read them back
        data$r <- 0.4 * re
        data$theta <- th
        data$x <- data$r * sin(data$theta) + 0.5
        data$y <- data$r * cos(data$theta) + 0.5
        data
    },

    ## arc length in panel space.  coord_munch() subdivides a segment into
    ## `distance()/0.01` pieces, so this is what makes straight-edge geoms
    ## follow the spiral.  Each segment is sampled: the straight chord between
    ## two far apart points underestimates a spiral arc badly.
    distance = function(self, x, y, details, ...) {
        n <- length(x)
        if (n < 2) return(numeric(0))
        k <- 16L
        tt <- seq(0, 1, length.out = k + 1L)
        xs <- outer(x[-n], 1 - tt) + outer(x[-n + 1L], tt)
        ys <- outer(y[-n], 1 - tt) + outer(y[-n + 1L], tt)
        tr <- self$transform(data.frame(x = as.vector(xs), y = as.vector(ys)),
                             details)
        px <- matrix(tr$x, nrow = n - 1L, ncol = k + 1L, byrow = TRUE)
        py <- matrix(tr$y, nrow = n - 1L, ncol = k + 1L, byrow = TRUE)
        rowSums(sqrt((px[, -1L, drop = FALSE] - px[, -k - 1L, drop = FALSE])^2 +
                     (py[, -1L, drop = FALSE] - py[, -k - 1L, drop = FALSE])^2))
    }
)
