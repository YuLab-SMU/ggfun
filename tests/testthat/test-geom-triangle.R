test_that("geom_triangle builds one row per point with glyph aesthetics", {
    df <- data.frame(x = 1:3, y = c(1, 3, 2))
    p <- ggplot2::ggplot(df, ggplot2::aes(x, y)) + geom_triangle()
    built <- ggplot2::ggplot_build(p)$data[[1]]

    expect_equal(nrow(built), 3)
    expect_equal(built$size, rep(9, 3))
    expect_equal(built$angle, rep(0, 3))
})

test_that("geom_triangle maps fill, size and angle", {
    df <- data.frame(
        x = 1:2, y = 1:2,
        fill = c("tomato", "steelblue"),
        size = c(10, 20),
        angle = c(0, 90)
    )
    p <- ggplot2::ggplot(df, ggplot2::aes(x, y, fill = fill, size = I(size), angle = angle)) +
        geom_triangle(colour = "black")
    built <- ggplot2::ggplot_build(p)$data[[1]]

    expect_equal(as.numeric(built$size), df$size)
    expect_equal(built$angle, df$angle)
    expect_equal(built$colour, rep("black", 2))
})

test_that("geom_triangle draws one grouped polygon grob without viewports", {
    df <- data.frame(x = 1:2, y = 1:2, angle = c(0, 90))
    p <- ggplot2::ggplot(df, ggplot2::aes(x, y, angle = angle)) +
        geom_triangle(fill = "tomato", size = 20)
    b <- ggplot2::ggplot_build(p)
    grob <- GeomTriangle$draw_panel(
        b$data[[1]], b$layout$panel_params[[1]], b$layout$coord
    )

    expect_s3_class(grob, "polygon")
    expect_equal(max(grob$id), 2)
    expect_equal(length(unique(grob$id)), 2)
    expect_equal(grob$gp$fill, rep("tomato", 2))
    expect_null(grob$vp)
    expect_true(all(is.finite(unlist(grob$x))))
})

test_that("geom_triangle supports both slash directions and rejects others", {
    df <- data.frame(x = 1:2, y = 1:2)
    b <- ggplot2::ggplot_build(
        ggplot2::ggplot(df, ggplot2::aes(x, y)) + geom_triangle(slash = "down")
    )
    grob <- GeomTriangle$draw_panel(
        b$data[[1]], b$layout$panel_params[[1]], b$layout$coord
    )
    expect_s3_class(grob, "polygon")

    bad <- ggplot2::ggplot(df, ggplot2::aes(x, y)) + geom_triangle(slash = "left")
    expect_error(ggplot2::ggplotGrob(bad), "should be one of")
})
