
##' identify node by interactive click
##'
##'
##' @rdname identify
##' @title identify
##' @param x tree view
##' @param col selected columns to extract. Default is "auto" which will select all columns for 'ggplot' object and 'node' column for 'ggtree' object
##' @param ... additional parameters, normally ignored
##' @return closest data point
##' @importFrom grid convertX
##' @importFrom grid convertY
##' @importFrom grid pushViewport
##' @importFrom grid grid.locator
##' @importFrom grid unit
##' @importFrom grid dataViewport
##' @importFrom graphics identify
##' @importFrom ggplot2 last_plot
##' @method identify gg
##' @export
##' @author Guangchuang Yu
identify.gg <- function(x = last_plot(), col = "auto", ...) {
    ## tree_view <- x
    ## x=NULL, it will call graphics::identify

    ## x <- tree_view$data$x
    ## y <- tree_view$data$y

    plot <- x
    built <- ggplot2::ggplot_build(plot)

    dat <- plot$data
    mapping <- plot$mapping
    if ((inherits(dat, "waiver") || length(dat) == 0L) && length(plot$layers) > 0L) {
        for (ly in plot$layers) {
            if (!inherits(ly$data, "waiver") && is.data.frame(ly$data) && nrow(ly$data) > 0L) {
                dat <- ly$data
                mapping <- if (is.null(ly$mapping)) mapping else modifyList(mapping, ly$mapping)
                break
            }
        }
    }

    xvar <- get_aes_var(mapping, 'x')
    yvar <- get_aes_var(mapping, 'y')
    x <- dat[[xvar]]
    y <- dat[[yvar]]

    xlim <- rep(xrange(built), times = 2)
    ylim <- rep(yrange(built), each = 2)

    pushViewport(dataViewport(xlim, ylim))
    loc <- as.numeric(grid.locator('in'))

    xx <- as.numeric(convertX( unit(x,'native'), 'in' ))
    yy <- as.numeric(convertY( unit(y,'native'), 'in' ))

    idx <- which.min( (xx-loc[1])^2 + (yy-loc[2])^2 )
    res <- dat[idx, , drop = FALSE]
    if (col == "auto" && inherits(plot, 'ggtree')) {
        col <- 'node'
    }
    if (length(col) == 1 && col == "auto") {
        return(res)
    }

    res <- res[,col]
    if (length(col) == 1) {
        res <- res[[1]]
    }
    return(res)
}

##' @importFrom graphics identify
##' @export
graphics::identify

