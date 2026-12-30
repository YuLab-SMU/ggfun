##' geom_segment_c supports coloring segment with continuous colors
##'
##'
##' @title geom_segment_c
##' @param mapping aes mapping
##' @param data data
##' @param position position
##' @param lineend lineend
##' @param na.rm logical
##' @param show.legend logical
##' @param inherit.aes logical
##' @param arrow specification for arrow heads, as created by arrow().
##' @param arrow.fill fill color to usse for the arrow head (if closed). `NULL` means use `colour` aesthetic.
##' @param nsplit number of pieces used to split each segment for continuous colouring.
##' @param ... additional parameter
##' @importFrom ggplot2 layer
##' @export
##' @seealso
##' \link[ggplot2]{geom_segment}
##' @return add segment layer
##' @examples
##' set.seed(2019-06-28)
##' d = data.frame(x = rnorm(10),
##'               xend = rnorm(10),
##'               y = rnorm(10),
##'               yend = rnorm(10),
##'               v1 = rnorm(10),
##'               v2 = rnorm(10))
##' library(ggplot2)
##' ggplot(d) + geom_segment_c(aes(x = x, xend = xend, y=y, yend =yend, col0 = v1, col1 = v2)) +
##'    scale_color_viridis_c(name = "continuous colored lines") + 
##'    theme_minimal() + theme(legend.position=c(.2, .85)) + xlab(NULL) + ylab(NULL)
##' @author Guangchuang Yu
geom_segment_c <- function(mapping = NULL, data = NULL, 
                           position = 'identity', lineend = "butt",
                           na.rm = FALSE, show.legend = NA, inherit.aes = TRUE,
                           arrow = NULL, arrow.fill = NULL, 
                           nsplit = 20, ...) {

    params <- list(
        arrow = arrow,
        lineend = lineend,
        na.rm = na.rm,
        nsplit = nsplit,
        ...
    )
    if (!is.null(arrow.fill)) {
        params$arrow.fill <- arrow.fill
    }

    structure(list(
        data = data,
        mapping = mapping,
        position = position,
        show.legend = show.legend,
        inherit.aes = inherit.aes,
        params = params
    ), class = "segmentC")
}

Stat <- getFromNamespace("Stat", "ggplot2")

##' @importFrom ggplot2 ggplot_add after_stat
##' @importFrom rlang .data
##' @method ggplot_add segmentC
##' @export
ggplot_add.segmentC <- function(object, plot, object_name, ...) {
    mapping <- object$mapping
    default_aes <- aes(colour = ggplot2::after_stat(.data[["colour"]]))
    if (is.null(mapping)) {
        mapping <- default_aes
    } else if (!any(c("colour", "color") %in% names(mapping))) {
        mapping <- modifyList(default_aes, mapping)
    }

    ly <- layer(
        data = object$data,
        mapping = mapping,
        stat = StatSegmentC,
        geom = "segment",
        position = object$position,
        show.legend = object$show.legend,
        inherit.aes = object$inherit.aes,
        params = object$params,
        check.aes = FALSE
    )

    ggplot_add(ly, plot, object_name, ...)
}

##' @importFrom ggplot2 Stat
StatSegmentC <- ggproto("StatSegmentC", Stat,
                        required_aes = c("x", "y", "xend", "yend", "col0", "col1"),
                        compute_group = function(data, params) {
                            data
                        },
                        compute_panel = function(self, data, scales, params, lineend, nsplit = 20, extend = 0.002) {
                            setup_data_continuous_color_df(data, nsplit = nsplit, extend = extend)
                        }
                        )


setup_data_continuous_color_df <- function(df, nsplit = 100, extend = 0.002, pool = FALSE) {
    n_rows <- nrow(df)
    if (is.null(n_rows) || n_rows == 0L) {
        df$colour <- numeric(0)
        return(df)
    }

    nsplit <- max(1L, as.integer(nsplit[1L]))
    xdiff <- df$xend - df$x
    ydiff <- df$yend - df$y
    is_zero <- !is.na(xdiff) & !is.na(ydiff) & xdiff == 0 & ydiff == 0

    col0 <- if (is.factor(df$col0)) as.character(df$col0) else df$col0
    col1 <- if (is.factor(df$col1)) as.character(df$col1) else df$col1
    is_num <- is.numeric(col0) && is.numeric(col1)
    is_chr <- is.character(col0) && is.character(col1)
    if (!is_num && !is_chr) {
        stop("col and col2 should be both numeric or character...")
    }

    ## Fast vectorized path: expand all segments in a single C-level matrix/index pass
    n_vec <- ifelse(is_zero, 1L, nsplit)
    row_idx <- rep.int(seq_len(n_rows), n_vec)
    res <- df[row_idx, , drop = FALSE]

    if (nsplit == 1L || all(is_zero)) {
        res$colour <- if (is_chr) I(.lerp_hex_endpoints(col0, col1, rep(0, n_rows))) else as.numeric(col0)
        return(res)
    }

    t0_template <- seq(0, 1, length.out = nsplit)
    t1_template <- pmin(pmax(c(t0_template[-1L] * (1 + extend), 1), 0), 1)

    if (!any(is_zero)) {
        t0_all <- rep.int(t0_template, n_rows)
        t1_all <- rep.int(t1_template, n_rows)
    } else {
        t0_list <- ifelse(is_zero, list(0), list(t0_template))
        t1_list <- ifelse(is_zero, list(1), list(t1_template))
        t0_all <- unlist(t0_list, use.names = FALSE)
        t1_all <- unlist(t1_list, use.names = FALSE)
    }

    x0_rep <- df$x[row_idx]
    y0_rep <- df$y[row_idx]
    xd_rep <- xdiff[row_idx]
    yd_rep <- ydiff[row_idx]

    res$x <- x0_rep + t0_all * xd_rep
    res$xend <- x0_rep + t1_all * xd_rep
    res$y <- y0_rep + t0_all * yd_rep
    res$yend <- y0_rep + t1_all * yd_rep

    if (is_num) {
        c0_rep <- col0[row_idx]
        cd_rep <- (col1 - col0)[row_idx]
        res$colour <- c0_rep + t0_all * cd_rep
    } else {
        res$colour <- I(.lerp_hex_colors_vec(col0, col1, row_idx, t0_all))
    }

    rownames(res) <- NULL
    res
}

.lerp_hex_endpoints <- function(col0, col1, t_val) {
    bad <- is.na(col0) | is.na(col1)
    if (all(bad)) {
        return(rep(NA_character_, length(col0)))
    }
    c0 <- col0; c1 <- col1
    if (any(bad)) {
        c0[bad] <- "black"
        c1[bad] <- "black"
    }
    rgb0 <- grDevices::col2rgb(c0, alpha = TRUE)
    rgb1 <- grDevices::col2rgb(c1, alpha = TRUE)
    r <- rgb0[1L, ] + t_val * (rgb1[1L, ] - rgb0[1L, ])
    g <- rgb0[2L, ] + t_val * (rgb1[2L, ] - rgb0[2L, ])
    b <- rgb0[3L, ] + t_val * (rgb1[3L, ] - rgb0[3L, ])
    a0 <- rgb0[4L, ]; a1 <- rgb1[4L, ]
    out <- if (any(a0 < 255L | a1 < 255L)) {
        a <- a0 + t_val * (a1 - a0)
        grDevices::rgb(r, g, b, a, maxColorValue = 255)
    } else {
        grDevices::rgb(r, g, b, maxColorValue = 255)
    }
    if (any(bad)) out[bad] <- NA_character_
    out
}

.lerp_hex_colors_vec <- function(col0, col1, row_idx, t_all) {
    bad <- is.na(col0) | is.na(col1)
    if (all(bad)) {
        return(rep(NA_character_, length(row_idx)))
    }
    c0 <- col0; c1 <- col1
    if (any(bad)) {
        c0[bad] <- "black"
        c1[bad] <- "black"
    }
    rgb0 <- grDevices::col2rgb(c0, alpha = TRUE)
    rgb1 <- grDevices::col2rgb(c1, alpha = TRUE)
    r0 <- rgb0[1L, row_idx]; g0 <- rgb0[2L, row_idx]; b0 <- rgb0[3L, row_idx]
    r1 <- rgb1[1L, row_idx]; g1 <- rgb1[2L, row_idx]; b1 <- rgb1[3L, row_idx]
    r <- r0 + t_all * (r1 - r0)
    g <- g0 + t_all * (g1 - g0)
    b <- b0 + t_all * (b1 - b0)
    a0 <- rgb0[4L, ]; a1 <- rgb1[4L, ]
    out <- if (any(a0 < 255L | a1 < 255L)) {
        a <- a0[row_idx] + t_all * (a1[row_idx] - a0[row_idx])
        grDevices::rgb(r, g, b, a, maxColorValue = 255)
    } else {
        grDevices::rgb(r, g, b, maxColorValue = 255)
    }
    if (any(bad)) {
        bad_rep <- bad[row_idx]
        out[bad_rep] <- NA_character_
    }
    out
}


setup_data_continuous_color <- function(x, xend, y, yend, col, col2,
                                        xrange = NULL, nsplit = 100, extend = 0.002) {
    if (is.null(xrange))
        xrange <- c(x, xend)

    ydiff <- yend - y
    xdiff <- xend - x

    nsplit <- max(1, as.integer(nsplit[1]))

    if (xdiff == 0 && ydiff == 0) {
        n <- 1
    } else {
        n <- nsplit
    }

    if (n > 1) {
        t0 <- seq(0, 1, length.out = n)
        t1 <- c(t0[-1] * (1 + extend), 1)
        t1[t1 > 1] <- 1
        t1[t1 < 0] <- 0

        x0 <- x
        y0 <- y
        x <- x0 + t0 * xdiff
        xend <- x0 + t1 * xdiff
        y <- y0 + t0 * ydiff
        yend <- y0 + t1 * ydiff
    }

    n <- length(x)
    if (is.numeric(col) && is.numeric(col2)) {
        colour <- seq(col, col2, length.out = n)
    } else if (is.character(col) && is.character(col2)) {
        colour <- grDevices::colorRampPalette(c(col, col2))(n)
    } else {
        stop("col and col2 should be both numeric or character..." )
    }

    data.frame(x = x,
               xend = xend,
               y = y,
               yend = yend,
               colour = colour)
}


