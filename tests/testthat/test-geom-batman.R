test_that("geom_batman builds one row per point with glyph aesthetics", {
    df <- data.frame(x = 1:3, y = c(1, 3, 2))
    p <- ggplot2::ggplot(df, ggplot2::aes(x, y)) + geom_batman()
    built <- ggplot2::ggplot_build(p)$data[[1]]

    expect_equal(nrow(built), 3)
    expect_true(all(c("x", "y", "fill", "colour", "size", "angle") %in% names(built)))
    expect_equal(built$size, rep(16, 3))
    expect_equal(built$angle, rep(0, 3))
})

test_that("geom_batman maps fill, size and angle", {
    df <- data.frame(
        x = 1:2, y = 1:2,
        fill = c("tomato", "steelblue"),
        size = c(20, 40),
        angle = c(0, 90)
    )
    p <- ggplot2::ggplot(df, ggplot2::aes(x, y, fill = fill, size = I(size), angle = angle)) +
        geom_batman(colour = "black")
    built <- ggplot2::ggplot_build(p)$data[[1]]

    expect_equal(as.numeric(built$size), df$size)
    expect_equal(built$angle, df$angle)
    expect_equal(built$colour, rep("black", 2))
})

test_that("geom_batman draws one grouped polygon grob for all points", {
    df <- data.frame(x = 1:2, y = 1:2, angle = c(0, 90))
    p <- ggplot2::ggplot(df, ggplot2::aes(x, y, angle = angle)) +
        geom_batman(fill = "grey20", size = 40)
    b <- ggplot2::ggplot_build(p)
    grob <- GeomBatman$draw_panel(
        b$data[[1]], b$layout$panel_params[[1]], b$layout$coord
    )

    expect_s3_class(grob, "polygon")
    expect_equal(max(grob$id), 2)
    expect_equal(length(unique(grob$id)), 2)
    expect_equal(grob$gp$fill, rep("grey20", 2))
    expect_true(all(is.finite(unlist(grob$x))) && all(is.finite(unlist(grob$y))))
    expect_null(grob$vp)
})

test_that("the outline follows the six curves of the Batman equation", {
    expect_equal(max(.batman_polygon[, 1]), 0.5)
    expect_equal(min(.batman_polygon[, 1]), -0.5)
    expect_equal(max(.batman_polygon[, 2]), 3 / 14)   # ear tips, y = 3
    expect_equal(min(.batman_polygon[, 2]), -3 / 14)  # tail, y = -3
    expect_equal(
        diff(range(.batman_polygon[, 1])) / diff(range(.batman_polygon[, 2])),
        14 / 6
    )
    expect_true(any(abs(.batman_polygon[, 1] * 14 - 3) < 1e-6))  # ellipse joins wing at x = 3
})

test_that("the rendered glyph keeps its aspect ratio in a wide panel", {
    p <- ggplot2::ggplot(data.frame(x = 0, y = 0), ggplot2::aes(x, y)) +
        geom_batman(size = 40)
    b <- ggplot2::ggplot_build(p)
    grob <- GeomBatman$draw_panel(
        b$data[[1]], b$layout$panel_params[[1]], b$layout$coord
    )

    grDevices::png(tempfile(fileext = ".png"), width = 800, height = 300)
    on.exit(grDevices::dev.off(), add = TRUE)
    grid::grid.newpage()
    w <- diff(range(grid::convertX(grob$x, "mm", valueOnly = TRUE)))
    h <- diff(range(grid::convertY(grob$y, "mm", valueOnly = TRUE)))

    expect_equal(w / h, 14 / 6, tolerance = 1e-3)
})
