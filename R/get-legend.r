##' extract legend from a plot
##'
##' 
##' @title get_legend
##' @rdname get-legend
##' @param plot a gg or gtable object
##' @param position optional character specifying which guide box to extract
##'   when multiple legend positions are present (e.g., \code{"right"},
##'   \code{"bottom"}, \code{"left"}, \code{"top"}, \code{"inside"}).
##'   \code{NULL} returns the single active guide box, or a named list of
##'   active guide boxes if multiple positions are populated.
##' @return a 'gtable' object of the legend (or \code{NULL} if the plot draws no legend)
##' @importFrom ggplot2 ggplot_gtable
##' @importFrom ggplot2 ggplot_build
##' @export
##' @author Guangchuang Yu
get_legend <- function(plot, position = NULL) {
    if (inherits(plot, "gg")) {
        gt <- ggplot_gtable(ggplot_build(plot))
    } else if (inherits(plot, "gtable")) {
        gt <- plot
    } else {
        gt <- ggplotify::as.grob(plot)
    }

    if (!inherits(gt, "gtable") || length(gt$grobs) == 0L) {
        return(NULL)
    }

    lay_names <- if (!is.null(gt$layout$name)) as.character(gt$layout$name) else character(0)
    cand <- which(grepl("^guide-box(-|$)", lay_names))
    if (length(cand) == 0L) {
        gname <- vapply(gt$grobs, function(x) {
            if (is.null(x$name)) "" else as.character(x$name)[1L]
        }, FUN.VALUE = character(1))
        cand <- which(grepl("^guide-box(-|$)", gname))
        cand_pos <- sub("^guide-box-?", "", gname[cand])
    } else {
        cand_pos <- sub("^guide-box-?", "", lay_names[cand])
    }

    if (length(cand) == 0L) {
        return(NULL)
    }

    keep <- vapply(cand, function(i) .is_nonempty_guide_grob(gt$grobs[[i]]), logical(1))
    cand <- cand[keep]
    cand_pos <- cand_pos[keep]

    if (length(cand) == 0L) {
        return(NULL)
    }

    if (!is.null(position)) {
        position <- match.arg(position, c("right", "left", "bottom", "top", "inside"))
        hit <- which(cand_pos == position)
        if (length(hit) == 0L) {
            return(NULL)
        }
        return(gt$grobs[[cand[hit[1L]]]])
    }

    if (length(cand) == 1L) {
        return(gt$grobs[[cand[1L]]])
    }

    ## Multiple guide positions populated simultaneously (ggplot2 >= 3.5 / 4.0):
    ## wrap them into a single gtable preserving all active legends, and attach
    ## individual boxes on attr(..., "guides") so both single-grob callers (grid.draw)
    ## and position-aware callers work seamlessly.
    boxes <- lapply(cand, function(i) gt$grobs[[i]])
    names(boxes) <- ifelse(nzchar(cand_pos), cand_pos, paste0("guide_", seq_along(cand_pos)))
    combined <- .combine_guide_boxes(boxes)
    attr(combined, "guides") <- boxes
    combined
}

.is_nonempty_guide_grob <- function(g) {
    if (is.null(g) || inherits(g, "zeroGrob") || inherits(g, "null")) {
        return(FALSE)
    }
    if (inherits(g, "gtable")) {
        if (length(g$grobs) == 0L) return(FALSE)
        return(any(vapply(g$grobs, .is_nonempty_guide_grob, logical(1))))
    }
    if (inherits(g, "gTree") && length(g$children) > 0L) {
        return(any(vapply(as.list(g$children), .is_nonempty_guide_grob, logical(1))))
    }
    TRUE
}

.combine_guide_boxes <- function(boxes) {
    widths <- lapply(boxes, function(b) sum(b$widths))
    heights <- lapply(boxes, function(b) sum(b$heights))
    max_h <- do.call(grid::unit.pmax, heights)
    spacer <- grid::unit(5.5, "pt")
    col_widths <- vector("list", length(boxes) * 2L - 1L)
    for (i in seq_along(boxes)) {
        col_widths[[2L * i - 1L]] <- widths[[i]]
        if (i < length(boxes)) col_widths[[2L * i]] <- spacer
    }
    out <- gtable::gtable(
        widths = do.call(grid::unit.c, col_widths),
        heights = max_h,
        name = "guide-box"
    )
    for (i in seq_along(boxes)) {
        out <- gtable::gtable_add_grob(
            out, boxes[[i]], t = 1L, l = 2L * i - 1L,
            clip = "off", name = paste0("guide-box-", names(boxes)[i])
        )
    }
    out
}
