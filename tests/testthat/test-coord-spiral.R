test_that("coord_spiral() winds the theta variable past one turn", {
    co <- coord_spiral(theta = "x", turns = 2, pitch = 1, start = 0,
                       theta.range = c(0, 10), r.range = c(0, 5))
    tr <- co$transform(data.frame(x = c(0, 5, 10), y = c(5, 5, 5)), NULL)

    expect_equal(tr$theta, c(0, 2 * pi, 4 * pi))
    ## r = (R + pitch*turns*t) / (1 + pitch*turns), scaled to 0..0.4
    expect_equal(tr$r, 0.4 * (1 + c(0, 1, 2)) / 3)
    ## two revolutions later the point is back on the same ray, further out
    expect_equal(tr$x[3], 0.5)
    expect_gt(tr$y[3], 0.5)
})

test_that("theta chooses which aesthetic is wound", {
    cox <- coord_spiral(theta = "x", turns = 1, pitch = 0, start = 0,
                        theta.range = c(0, 10), r.range = c(0, 10))
    trx <- cox$transform(data.frame(x = c(0, 5, 10), y = c(5, 5, 5)), NULL)
    expect_equal(trx$theta, c(0, pi, 2 * pi))

    coy <- coord_spiral(theta = "y", turns = 1, pitch = 0, start = 0,
                        theta.range = c(0, 10), r.range = c(0, 10))
    try <- coy$transform(data.frame(x = c(5, 5, 5), y = c(0, 5, 10)), NULL)
    expect_equal(try$theta, c(0, pi, 2 * pi))
})

test_that("pitch = 0 gives a circle and direction = -1 only flips the winding", {
    ccw <- coord_spiral(theta = "x", turns = 1, pitch = 0, start = 0,
                        theta.range = c(0, 10), r.range = c(0, 10))
    tr <- ccw$transform(data.frame(x = c(1, 9), y = c(5, 5)), NULL)
    expect_equal(tr$r[1], tr$r[2])

    cw <- coord_spiral(theta = "x", turns = 2, pitch = 1, start = 0,
                       direction = -1, theta.range = c(0, 10),
                       r.range = c(0, 10))
    tr2 <- cw$transform(data.frame(x = c(0, 5), y = c(5, 5)), NULL)
    expect_equal(tr2$theta, c(0, -2 * pi))
    expect_gt(tr2$r[2], tr2$r[1])
})

test_that("ranges are read from the panel scales", {
    d <- data.frame(x = 1:200, y = sin(2 * pi * (1:200) / 50))
    p <- ggplot2::ggplot(d, ggplot2::aes(x, y)) +
        ggplot2::geom_path() +
        ggplot2::scale_x_continuous(expand = ggplot2::expansion(mult = 0.1)) +
        coord_spiral(turns = 4)
    b <- ggplot2::ggplot_build(p)
    pp <- b$layout$panel_params[[1]]

    tr <- p$coordinates$transform(data.frame(x = c(1, 100.5, 200),
                                             y = c(0, 0, 0)), pp)
    span <- diff(pp$theta.range)
    expect_equal(tr$theta,
                 2 * pi * 4 * (c(1, 100.5, 200) - pp$theta.range[1]) / span -
                 pi / 2)
})

test_that("straight edges follow the spiral", {
    d <- data.frame(x = 1:200, y = sin(2 * pi * (1:200) / 50))
    p <- ggplot2::ggplot(d, ggplot2::aes(x, y)) +
        ggplot2::geom_path() + coord_spiral(turns = 2)
    b <- ggplot2::ggplot_build(p)
    pp <- b$layout$panel_params[[1]]
    co <- p$coordinates

    dist <- co$distance(c(1, 200), c(0, 1), pp)
    expect_length(dist, 1L)
    expect_true(is.finite(dist) && dist > 0)

    ## the subdivided path has many more vertices than the data
    munched <- ggplot2:::coord_munch(co,
        data.frame(x = c(1, 200, 200, 1), y = c(0, 0, 1, 1)), pp)
    expect_gt(nrow(munched), 100)
    expect_true(all(is.finite(c(munched$x, munched$y))))
    expect_silent(ggplot2::ggplot_gtable(b))
})

test_that("bad arguments are rejected", {
    expect_error(coord_spiral(theta = "z"), "theta")
    expect_error(coord_spiral(turns = 0), "turns")
    expect_error(coord_spiral(turns = -1), "turns")
    expect_error(coord_spiral(pitch = -1), "pitch")
    expect_error(coord_spiral(direction = 2), "direction")
    expect_error(coord_spiral(theta.range = c(1, 1)), "theta.range")
    expect_error(coord_spiral(r.range = 1), "r.range")
})
