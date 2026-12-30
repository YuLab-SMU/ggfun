
##' @rdname ggrange
##' @export
yrange <- function(gg, type = "limit", region = "panel", panel = NULL) {
    ggrange(gg, var = "y", type = type, region = region, panel = panel)
}

##' @rdname ggrange
##' @export
xrange <- function(gg, type = "limit", region = "panel", panel = NULL) {
    ggrange(gg, var = "x", type = type, region = region, panel = panel)
}

##' extract x or y ranges of a ggplot
##'
##' 
##' @title plot range of a ggplot object
##' @rdname ggrange
##' @param gg a ggplot object (or a built \code{ggplot_built} object)
##' @param var either 'x' or 'y'
##' @param type one of 'limit' or 'range', if 'region == "plot"',
##' to extract plot limit or plot data range
##' @param region one of 'panel' or 'plot' to indicate extracting range
##' based on the plot panel (scale expand will be counted) or
##' plot data (scale expand will not be counted)
##' @param panel optional integer vector selecting specific panel indices;
##'   \code{NULL} (the default) aggregates across all panels so free-scale
##'   facets are not truncated to panel 1.
##' @return range of selected axis
##' @importFrom ggplot2 ggplot_build
##' @export
##' @author Guangchuang Yu
ggrange <- function(gg, var, type = "limit", region = "panel", panel = NULL) {
    var <- match.arg(var, c("x", "y"))
    type <- match.arg(type, c("limit", "range"))
    region <- match.arg(region, c("panel", "plot"))

    built <- if (inherits(gg, "ggplot_built") || (is.list(gg) && !inherits(gg, "gg") && !is.null(gg$layout))) {
        gg
    } else {
        ggplot_build(gg)
    }

    pps <- built$layout[["panel_params"]]
    if (is.null(pps) || length(pps) == 0L) {
        return(NULL)
    }

    idx <- if (is.null(panel)) seq_along(pps) else as.integer(panel)
    idx <- idx[idx >= 1L & idx <= length(pps)]
    if (length(idx) == 0L) {
        return(NULL)
    }

    extract_one <- function(k) {
        pp <- pps[[k]]
        vs <- pp[[var]]
        sc <- .resolve_panel_scale(built$layout, pp, var, k)
        is_rev <- !is.null(sc) && !is.null(sc$trans) && identical(sc$trans$name, "reverse")

        if (region == "panel") {
            r <- .extract_panel_var_range(pp, built$layout$coord, var)
            if (is.numeric(r) && is_rev) {
                r <- sort(-r)
            }
            return(r)
        }

        res <- if (type == "limit") {
            if (!is.null(vs) && !is.null(vs$limits)) {
                vs$limits
            } else if (!is.null(vs) && is.function(vs$get_limits)) {
                vs$get_limits()
            } else if (!is.null(sc)) {
                if (!is.null(sc$limits)) sc$limits else sc$get_limits()
            } else {
                .extract_panel_var_range(pp, built$layout$coord, var)
            }
        } else {
            if (!is.null(vs) && !is.null(vs$scale) && !is.null(vs$scale$range$range)) {
                vs$scale$range$range
            } else if (!is.null(sc) && !is.null(sc$range$range)) {
                sc$range$range
            } else {
                .extract_panel_var_range(pp, built$layout$coord, var)
            }
        }

        if (is.numeric(res) && is_rev) {
            res <- sort(-res)
        }
        res
    }

    vals <- lapply(idx, extract_one)
    vals <- vals[!vapply(vals, is.null, logical(1))]
    if (length(vals) == 0L) {
        return(NULL)
    }
    if (length(vals) == 1L) {
        return(vals[[1L]])
    }

    if (all(vapply(vals, is.numeric, logical(1)))) {
        num <- unlist(vals, use.names = FALSE)
        num <- num[is.finite(num)]
        if (length(num) == 0L) return(vals[[1L]])
        return(range(num))
    }

    unique(unlist(vals, use.names = FALSE))
}

.resolve_panel_scale <- function(layout, pp, var, k) {
    if (!is.null(pp[[var]]) && !is.null(pp[[var]]$scale)) {
        return(pp[[var]]$scale)
    }
    is_flip <- inherits(layout$coord, "CoordFlip")
    scale_var <- if (is_flip) setdiff(c("x", "y"), var) else var
    scales_list <- layout[[paste0("panel_scales_", scale_var)]]
    if (is.null(scales_list) || length(scales_list) == 0L) {
        return(NULL)
    }
    scales_list[[min(k, length(scales_list))]]
}

.extract_panel_var_range <- function(pp, coord, var) {
    direct <- pp[[paste0(var, ".range")]]
    if (!is.null(direct)) {
        return(direct)
    }
    ## CoordSf uses x_range / y_range
    sf_rng <- pp[[paste0(var, "_range")]]
    if (!is.null(sf_rng)) {
        return(sf_rng)
    }
    ## CoordPolar / CoordSpiral store theta.range and r.range
    if (!is.null(pp$theta.range) || !is.null(pp$r.range)) {
        theta_aes <- if (!is.null(coord$theta)) coord$theta else "x"
        if (identical(var, theta_aes)) {
            return(pp$theta.range)
        }
        return(pp$r.range)
    }
    if (!is.null(pp[[var]]) && is.function(pp[[var]]$dimension)) {
        return(pp[[var]]$dimension())
    }
    NULL
}
