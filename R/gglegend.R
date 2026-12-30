##' add manual setting legend
##'
##' add additional legend to a ggplot
##' @title gglegend
##' @param mapping aes mapping for the 'geom'. The first mapping should be the one for the legend,
##' while others maybe needed for the 'geom' (e.g., label for geom_text). 
##' @param data input data frame. If users want to mapping 'VALUE' to 'colour',
##' the input data should contains 'VALUE' and 'colour' (actual value, e.g., 'red' and 'blue') variable.
##' @param geom a geom to plot the data for generating the legend and the geom will be plotted invisible.
##' @param p a ggplot object. If NULL, the 'last_plot()' will be used.
##' @return a ggplot object
##' @importFrom utils modifyList
##' @importFrom grid grid.draw
##' @importFrom ggplot2 guides
##' @importFrom ggplot2 guide_legend
##' @export
##' @examples
##' library(ggplot2)
##' p <- ggplot(mtcars, aes(mpg, disp)) + geom_point()
##' data <- data.frame(colour = c("red",  "blue"), VALUE = c("A", "B"))
##' gglegend(aes(colour = VALUE, label=VALUE), data, geom_text, p)
##' @author Guangchuang Yu
gglegend <- function(mapping, data, geom, p = NULL) {
    if (is.null(p)) p <- ggplot2::last_plot()

    ref_data <- p$data
    ref_mapping <- p$mapping
    if (!is.data.frame(ref_data) || nrow(ref_data) == 0L ||
        is.null(ref_mapping$x) || is.null(ref_mapping$y)) {
        for (ly in p$layers) {
            cand_df <- if (is.data.frame(ly$data) && nrow(ly$data) > 0L) ly$data else if (is.data.frame(p$data)) p$data else NULL
            cand_map <- if (is.null(ly$mapping)) p$mapping else modifyList(p$mapping, ly$mapping)
            if (!is.null(cand_df) && nrow(cand_df) > 0L &&
                !is.null(cand_map$x) && !is.null(cand_map$y)) {
                ref_data <- cand_df
                ref_mapping <- cand_map
                break
            }
        }
    }

    n_out <- nrow(data)
    if (is.data.frame(ref_data) && nrow(ref_data) > 0L &&
        !is.null(ref_mapping$x) && !is.null(ref_mapping$y)) {
        idx <- rep(seq_len(nrow(ref_data)), length.out = n_out)
        xvar <- get_aes_var(ref_mapping, "x")
        yvar <- get_aes_var(ref_mapping, "y")
        if (xvar %in% names(ref_data) && yvar %in% names(ref_data)) {
            xy_df <- ref_data[idx, unique(c(xvar, yvar)), drop = FALSE]
            xy_map <- ref_mapping[c("x", "y")]
        } else {
            xv <- rlang::eval_tidy(ref_mapping$x, ref_data)[idx]
            yv <- rlang::eval_tidy(ref_mapping$y, ref_data)[idx]
            xy_df <- data.frame(.gglegend_x = xv, .gglegend_y = yv)
            xy_map <- ggplot2::aes(x = .data[[".gglegend_x"]], y = .data[[".gglegend_y"]])
        }
        keep_cols <- setdiff(names(xy_df), names(data))
        dd <- if (length(keep_cols) > 0L) cbind(data, xy_df[, keep_cols, drop = FALSE]) else data
    } else {
        dd <- cbind(data, data.frame(.gglegend_x = rep(0, n_out), .gglegend_y = rep(0, n_out)))
        xy_map <- ggplot2::aes(x = .data[[".gglegend_x"]], y = .data[[".gglegend_y"]])
    }

    m <- names(mapping[1])
    var <- data[[m]]
    key_vals <- as.character(data[[get_aes_var(mapping, m)]])
    keep_u <- !is.na(key_vals) & !duplicated(key_vals)
    var <- var[keep_u]
    names(var) <- key_vals[keep_u]

    a <- list(var, alpha = 1)
    names(a)[1] <- m
    leg <- guide_legend(override.aes = a)
    gleg <- list(1)
    names(gleg) <- m
    gleg[[1]] <- leg
    gleg <- do.call(guides, gleg)

    mapping <- modifyList(mapping, xy_map)
    p + geom(mapping = mapping, data = dd, alpha = 0, inherit.aes = FALSE) + gleg
}


