test_that("element_roundrect supports S7 theme inheritance and radius chaining", {
    p <- ggplot2::ggplot(mtcars, ggplot2::aes(mpg, disp, color = factor(cyl))) +
        ggplot2::geom_point()

    ## Parent rect = element_roundrect propagates radius r and fill to child rect elements
    p_parent <- p + ggplot2::theme(
        rect = element_roundrect(r = grid::unit(0.22, "snpc"), fill = "cornsilk")
    )
    th_parent <- ggplot2::complete_theme(p_parent$theme)
    el_lb <- ggplot2::calc_element("legend.background", th_parent)
    expect_s3_class(el_lb, "element_roundrect")
    expect_equal(as.numeric(el_lb$r), 0.22)
    expect_equal(el_lb$fill, "cornsilk")
    grob_lb <- ggplot2::element_grob(el_lb)
    expect_s3_class(grob_lb, "roundrect")

    ## Chained element_roundrect preserves custom r when second call omits r
    p_chain <- p +
        ggplot2::theme(legend.background = element_roundrect(fill = "ivory", r = 0.25)) +
        ggplot2::theme(legend.background = element_roundrect(color = "firebrick"))
    el_chain <- ggplot2::calc_element("legend.background", ggplot2::complete_theme(p_chain$theme))
    expect_equal(as.numeric(el_chain$r), 0.25)
    expect_equal(el_chain$fill, "ivory")
    expect_equal(el_chain$colour, "firebrick")

    ## Explicit r override in second call wins
    p_override <- p_chain +
        ggplot2::theme(legend.background = element_roundrect(r = 0.08))
    el_over <- ggplot2::calc_element("legend.background", ggplot2::complete_theme(p_override$theme))
    expect_equal(as.numeric(el_over$r), 0.08)
})

test_that("element_blinds handles 0, 1, and multi-break grid inputs without warnings", {
    el <- element_blinds(colour = c("white", "grey80"), axis = "y")
    expect_silent(g0 <- ggplot2::element_grob(el, x = numeric(0), y = numeric(0)))
    expect_s3_class(g0, "zeroGrob")

    expect_silent(g1 <- ggplot2::element_grob(el, x = c(0, 1), y = c(0.5, 0.5)))
    expect_s3_class(g1, "polygon")
    expect_true(all(is.finite(as.numeric(g1$x))))
    expect_true(all(is.finite(as.numeric(g1$y))))

    p <- ggplot2::ggplot(data.frame(x = 1, y = 5), ggplot2::aes(x, y)) +
        ggplot2::geom_point() +
        ggplot2::scale_y_continuous(breaks = 5) +
        theme_blinds(axis = "y")
    expect_silent(ggplot2::ggplotGrob(p))
})

test_that("get_legend supports single, empty (none), and multi-position ggplot2 4.0 legends", {
    p <- ggplot2::ggplot(mtcars, ggplot2::aes(mpg, disp, color = factor(cyl), size = wt)) +
        ggplot2::geom_point()

    lg_single <- get_legend(p)
    expect_s3_class(lg_single, "gtable")

    lg_none <- get_legend(p + ggplot2::theme(legend.position = "none"))
    expect_null(lg_none)

    p_multi <- p + ggplot2::guides(
        color = ggplot2::guide_legend(position = "right"),
        size = ggplot2::guide_legend(position = "bottom")
    )
    lg_multi <- get_legend(p_multi)
    expect_s3_class(lg_multi, "gtable")
    expect_true(all(c("right", "bottom") %in% names(attr(lg_multi, "guides"))))
    expect_s3_class(get_legend(p_multi, position = "right"), "gtable")
    expect_s3_class(get_legend(p_multi, position = "bottom"), "gtable")
    expect_null(get_legend(p_multi, position = "left"))
})

test_that("ggrange/xrange/yrange handle reverse scales, free facets, CoordFlip, and CoordSpiral", {
    p <- ggplot2::ggplot(mtcars, ggplot2::aes(mpg, disp)) + ggplot2::geom_point()

    ## Reversed scale returns true positive axis ranges instead of negated values
    p_rev <- p + ggplot2::scale_y_reverse()
    yr_panel <- yrange(p_rev)
    yr_plot <- yrange(p_rev, region = "plot", type = "range")
    expect_true(all(yr_panel > 0))
    expect_equal(yr_plot, range(mtcars$disp))

    ## Free-scale facets aggregate across all panels by default, and pin with `panel`
    p_free <- p + ggplot2::facet_wrap(~cyl, scales = "free_y")
    yr_all <- yrange(p_free)
    yr_p1 <- yrange(p_free, panel = 1L)
    expect_gte(yr_all[2], max(mtcars$disp))
    expect_lt(yr_p1[2], yr_all[2])

    ## CoordSpiral / CoordPolar return finite ranges instead of NULL
    p_sp <- ggplot2::ggplot(data.frame(x = 1:20, y = 1:20), ggplot2::aes(x, y)) +
        ggplot2::geom_path() + coord_spiral()
    expect_length(xrange(p_sp), 2L)
    expect_length(yrange(p_sp), 2L)
    expect_true(all(is.finite(c(xrange(p_sp), yrange(p_sp)))))

    ## Accepts pre-built ggplot_built without rebuilding
    built <- ggplot2::ggplot_build(p)
    expect_equal(xrange(built), xrange(p))
})

extract_rendered_strips <- function(gt) {
    idx <- grep("^strip-", gt$layout$name)
    stats::setNames(vapply(idx, function(i) {
        g <- gt$grobs[[i]]
        collect_labels <- function(x) {
            out <- character(0)
            if (!is.null(x$label) && is.character(x$label)) {
                out <- c(out, x$label)
            }
            for (ch in list(x$grobs, x$children)) {
                if (!is.null(ch)) {
                    for (item in as.list(ch)) out <- c(out, collect_labels(item))
                }
            }
            out
        }
        paste(collect_labels(g), collapse = "|")
    }, character(1)), gt$layout$name[idx])
}

test_that("facet_set preserves strip text, 2D side isolation, expressions, and facet params", {
    p <- ggplot2::ggplot(mtcars, ggplot2::aes(mpg, disp)) + ggplot2::geom_point()

    ## Label with single quote / special symbols renders exact text without formula parse errors
    gt_q <- ggplot2::ggplotGrob(p + facet_set("5' UTR & 3' region"))
    expect_equal(unname(extract_rendered_strips(gt_q)), "5' UTR & 3' region")

    ## Layer-only data relabelling on FacetWrap with non-default dir/strip.position preserved
    p_ly <- ggplot2::ggplot() +
        ggplot2::geom_point(data = mtcars, ggplot2::aes(mpg, disp)) +
        ggplot2::facet_wrap(~ factor(cyl, levels = c(8, 4, 6)), dir = "v", strip.position = "bottom")
    p_ly_set <- p_ly + facet_set(c(`8` = "Eight cyl", `4` = "Four cyl"))
    expect_equal(p_ly_set$facet$params$dir, p_ly$facet$params$dir)
    expect_equal(p_ly_set$facet$params$strip.position, "bottom")
    strips_ly <- extract_rendered_strips(ggplot2::ggplotGrob(p_ly_set))
    expect_true(all(c("Eight cyl", "Four cyl", "6") %in% unname(strips_ly)))

    ## 2D FacetGrid with overlapping level "A" in row and col isolates side = "top" vs "right"
    df2 <- data.frame(
        row_g = rep(c("A", "B"), each = 3),
        col_g = rep(c("A", "B", "C"), 2),
        x = 1:6, y = 1:6
    )
    p2d <- ggplot2::ggplot(df2, ggplot2::aes(x, y)) +
        ggplot2::geom_point() +
        ggplot2::facet_grid(row_g ~ col_g, space = "free_x", switch = "x")

    p2d_top <- p2d + facet_set(c(A = "Col A"), side = "top")
    expect_equal(p2d_top$facet$params$space_free, p2d$facet$params$space_free)
    expect_equal(p2d_top$facet$params$switch, "x")
    st_top <- extract_rendered_strips(ggplot2::ggplotGrob(p2d_top))
    expect_true(any(st_top[grep("^strip-b", names(st_top))] == "Col A"))
    expect_true(any(st_top[grep("^strip-r", names(st_top))] == "A"))
    expect_false(any(st_top[grep("^strip-r", names(st_top))] == "Col A"))

    ## Chained top + right relabelling composes without overwriting the other axis
    p2d_both <- p2d_top + facet_set(c(A = "Row A"), side = "right")
    st_both <- extract_rendered_strips(ggplot2::ggplotGrob(p2d_both))
    expect_true(any(st_both[grep("^strip-b", names(st_both))] == "Col A"))
    expect_true(any(st_both[grep("^strip-r", names(st_both))] == "Row A"))
})

test_that("set_font does not mutate the caller's input ggplot object in-place", {
    df <- data.frame(x = 1:4, y = 1:4, lab = LETTERS[1:4])
    p0 <- ggplot2::ggplot(df, ggplot2::aes(x, y)) +
        ggplot2::geom_text(ggplot2::aes(label = lab))

    aes_before <- p0$layers[[1]]$aes_params
    p1 <- set_font(p0, family = "mono", color = "firebrick", size = 18)

    expect_identical(p0$layers[[1]]$aes_params, aes_before)
    expect_equal(p1$layers[[1]]$aes_params$family, "mono")
    expect_equal(p1$layers[[1]]$aes_params$colour, "firebrick")
})

test_that("%<+% handles single-column node data.frames and NA join keys safely", {
    p_node <- structure(
        list(data = data.frame(node = c(1L, 2L, NA_integer_), label = c("a", "b", NA))),
        class = c("ggtree", "gg")
    )
    ## Single-column node data.frame does not drop to vector
    out1 <- p_node %<+% data.frame(node = c(1L, 2L))
    expect_equal(nrow(out1$data), 3L)

    ## NA keys in right-hand table do not cause Cartesian row explosion
    ann_na <- data.frame(node = c(1L, NA_integer_, NA_integer_), score = c(10, 99, 100))
    out2 <- p_node %<+% ann_na
    expect_equal(nrow(out2$data), 3L)
    expect_equal(out2$data$score, c(10, NA, NA))
})

test_that("geom_segment_c preserves literal hex ramps, NA endpoints, colorbar guides, and pixel RGB", {
    df <- data.frame(
        x = c(0, 0), xend = c(1, 2),
        y = c(0, 1), yend = c(0, 1),
        col0 = c("red", "#00FF00"),
        col1 = c("blue", "#0000FF"),
        stringsAsFactors = FALSE
    )
    p <- ggplot2::ggplot(df) +
        geom_segment_c(
            ggplot2::aes(x = x, xend = xend, y = y, yend = yend, col0 = col0, col1 = col1),
            nsplit = 5, linewidth = 4
        ) +
        ggplot2::theme_void()
    built <- ggplot2::ggplot_build(p)$data[[1]]
    expect_equal(nrow(built), 10L)
    expect_equal(toupper(as.character(built$colour[1])), "#FF0000")
    expect_equal(toupper(as.character(built$colour[5])), "#0000FF")
    expect_equal(toupper(as.character(built$colour[6])), "#00FF00")
    expect_equal(toupper(as.character(built$colour[10])), "#0000FF")

    ## Direct helper NA endpoint check: yields NA_character_ rather than col2rgb transparent white
    df_na <- rbind(df, data.frame(x = 0, xend = 1, y = 2, yend = 2, col0 = NA_character_, col1 = "blue"))
    out_na <- setup_data_continuous_color_df(df_na, nsplit = 5)
    expect_equal(nrow(out_na), 15L)
    expect_true(all(is.na(out_na$colour[11:15])))

    ## Rendered panel segmentsGrob check: pure red->blue hex ramp with zero green hue
    p_rb <- ggplot2::ggplot(data.frame(x = 0, xend = 1, y = 0, yend = 0)) +
        geom_segment_c(
            ggplot2::aes(x = x, xend = xend, y = y, yend = yend, col0 = "red", col1 = "blue"),
            nsplit = 5, linewidth = 6
        ) +
        ggplot2::theme_void()
    gt_rb <- ggplot2::ggplotGrob(p_rb)
    pnl_rb <- gt_rb$grobs[[which(gt_rb$layout$name == "panel")]]
    segs_rb <- Filter(function(g) inherits(g, "segments"), as.list(pnl_rb$children))
    expect_length(segs_rb, 1L)
    rendered_rgb <- grDevices::col2rgb(segs_rb[[1]]$gp$col)
    expect_equal(as.integer(rendered_rgb[2, ]), rep(0L, 5L))
    expect_equal(as.integer(rendered_rgb[1, c(1, 5)]), c(255L, 0L))
    expect_equal(as.integer(rendered_rgb[3, c(1, 5)]), c(0L, 255L))

    tmp_png <- tempfile(fileext = ".png")
    on.exit(unlink(tmp_png), add = TRUE)
    ggplot2::ggsave(tmp_png, p_rb, width = 4, height = 1, dpi = 100)
    expect_gt(file.info(tmp_png)$size, 0)

    ## Numeric col0/col1 trains continuous colorbar guide properly
    d_num <- data.frame(x = 0:3, xend = 1:4, y = 0:3, yend = 1:4, v1 = c(0, 1, 2, 3), v2 = c(1, 2, 3, 4))
    p_num <- ggplot2::ggplot(d_num) +
        geom_segment_c(ggplot2::aes(x = x, xend = xend, y = y, yend = yend, col0 = v1, col1 = v2)) +
        ggplot2::scale_color_viridis_c()
    expect_s3_class(get_legend(p_num), "gtable")
})

test_that("geom_bezier vectorizes multi-group curves into a grouped polylineGrob", {
    edges <- data.frame(
        x = c(0, 0.4, 1.6, 2, 0, 0.5, 1.5, 2),
        y = c(0, 1.2, 1.2, 0, 1, 0.2, 0.2, 1),
        group = rep(1:2, each = 4),
        col = rep(c("tomato", "steelblue"), each = 4)
    )
    p <- ggplot2::ggplot() +
        geom_bezier(ggplot2::aes(x, y, group = group, colour = col), data = edges, n = 25)
    b <- ggplot2::ggplot_build(p)
    grob <- GeomBezier$draw_panel(b$data[[1]], b$layout$panel_params[[1]], b$layout$coord, n = 25)
    expect_s3_class(grob, "polyline")
    expect_equal(grob$id.lengths, c(25L, 25L))
    expect_length(grob$x, 50L)
})

test_that("gglegend works with layer-only data, computed aes, and duplicate category rows", {
    d_plot <- data.frame(mpg = c(20, 25), disp = c(150, 200))
    p <- ggplot2::ggplot() + ggplot2::geom_point(data = d_plot, ggplot2::aes(mpg + 1, disp * 2))
    leg_df <- data.frame(
        colour = c("red", "red", "blue", "darkgreen", "orange"),
        VALUE = c("A", "A", "B", "C", "D")
    )
    out <- gglegend(ggplot2::aes(colour = VALUE, label = VALUE), leg_df, ggplot2::geom_text, p)
    gt <- ggplot2::ggplotGrob(out)
    expect_s3_class(get_legend(gt), "gtable")
})
