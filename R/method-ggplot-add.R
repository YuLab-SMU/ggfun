#' @importFrom ggplot2 ggplot_add
#' @method ggplot_add facet_set
#' @export
ggplot_add.facet_set <- function(object, plot, object_name, ...){
    object$angle_explicit <- !is.null(object$angle)
    if (object$side == 'right' && is.null(object$angle)) {
        object$angle <- -90
    }
    plot <- build_new_plot(object=object, plot=plot)
    return(plot)
}


.resolve_callable_labeller <- function(lb) {
    if (is.null(lb)) {
        return(ggplot2::label_value)
    }
    if (is.character(lb) && length(lb) == 1L) {
        return(match.fun(lb))
    }
    if (is.function(lb)) {
        return(lb)
    }
    ggplot2::as_labeller(lb)
}

.compose_facet_set_labeller <- function(orig_labeller, new_label, target_type = NULL) {
    orig_fn <- .resolve_callable_labeller(orig_labeller)
    is_fn_label <- inherits(new_label, "labeller") || is.function(new_label)
    fn_label <- if (is_fn_label) .resolve_callable_labeller(new_label) else NULL
    label_map <- if (!is_fn_label) as.character(new_label) else NULL
    if (!is.null(label_map)) {
        names(label_map) <- names(new_label)
    }

    structure(function(labels) {
        ltype <- attr(labels, "type")
        if (!is.null(target_type) && !is.null(ltype) && !identical(ltype, target_type)) {
            return(orig_fn(labels))
        }
        if (is_fn_label) {
            return(fn_label(labels))
        }
        base_out <- orig_fn(labels)
        lapply(base_out, function(col_vec) {
            chr <- as.character(col_vec)
            idx <- match(chr, names(label_map))
            hit <- !is.na(idx)
            chr[hit] <- unname(label_map[idx[hit]])
            chr
        })
    }, class = c("function", "labeller"))
}


##' @importFrom ggplot2 element_text
##' @importFrom ggplot2 margin
##' @importFrom ggplot2 rel
##' @importFrom ggplot2 facet_grid
##' @importFrom ggplot2 vars
build_new_plot <- function(object, plot){
    flag.params <- TRUE
    if (!inherits(plot$facet, "FacetNull")){
        if (inherits(object$label, "labeller") || is.function(object$label) || !is.null(names(object$label))){
            params_copy <- plot$facet$params
            has_cols <- length(params_copy$cols) > 0L
            has_rows <- length(params_copy$rows) > 0L
            target_type <- NULL
            if (inherits(plot$facet, "FacetGrid") && has_cols && has_rows && isTRUE(object$side_explicit)) {
                target_type <- if (identical(object$side, "top")) "cols" else "rows"
            }
            params_copy$labeller <- .compose_facet_set_labeller(
                orig_labeller = params_copy$labeller,
                new_label = object$label,
                target_type = target_type
            )
            facet.obj <- copy_ggproto_obj(plot$facet)
            facet.obj$params <- params_copy
            flag.params <- FALSE
        } else {
            plot <- ggplotify::as.ggplot(plot)
        }
    }
    if (flag.params){
        lb <- as.character(eval(object$label[1]))
        facet.layer <- if (object$side == 'top') {
            facet_grid(cols = ggplot2::vars(!!lb))
        } else {
            facet_grid(rows = ggplot2::vars(!!lb))
        }
        strip_txt <- element_text(
            colour = 'grey10',
            size = rel(0.8),
            angle = object$angle,
            margin = margin(4.4, 4.4, 4.4, 4.4)
        )
        strip_bg <- element_rect(fill = 'grey85', colour = NA)
        th <- if (object$side == 'top') {
            theme(strip.background = strip_bg,
                  strip.background.x = strip_bg,
                  strip.text.x = strip_txt)
        } else {
            theme(strip.background = strip_bg,
                  strip.background.y = strip_bg,
                  strip.text.y = strip_txt)
        }
        plot <- plot + facet.layer + th
    } else {
        plot <- plot + facet.obj
        if (isTRUE(object$angle_explicit)) {
            use_y <- identical(object$side, "right") ||
                (inherits(plot$facet, "FacetGrid") &&
                 length(plot$facet$params$cols) == 0L &&
                 length(plot$facet$params$rows) > 0L)
            th_ang <- if (use_y) {
                theme(strip.text.y = element_text(angle = object$angle))
            } else {
                theme(strip.text.x = element_text(angle = object$angle))
            }
            plot <- plot + th_ang
        }
    }
    return(plot)
}

# #' set the theme of ggplot object with the striped background style.
# #' @param colour character the color of the striped background, 
# #' default is c('grey90', 'white').
# #' @param axis character which grid of axis will be filled, default is 'y'.
# #' @param ... additional parameter, see also 'theme' of 'ggplot2'.
# #' @export
# #' @examples
# #' library(ggplot2)
# #' iris |> tidyr::pivot_longer(
# #'     cols = !Species, 
# #'     names_to = 'var', 
# #'     values_to = 'value'
# #'   ) |>
# #' ggplot(
# #'   aes(x=var, y=Species, color=value, size=value)
# #' ) + 
# #' geom_point() -> p
# #' p +
# #' theme_stamp(
# #'   colour = c('grey90', 'white'), 
# #'   axis = 'y',
# #'   axis.line.y=element_line()
# #' )
# #' p +
# #' theme_stamp(
# #'   colour = c('grey90', 'white'),
# #'   axis = 'x',
# #'   axis.line.x = element_line()
# #' )
#theme_stamp <- function(colour=c('grey90', 'white'), axis = 'y', ...){
#    params <- list(...)
#    axis <- match.arg(axis, c('x', 'y'))
#    if ('color' %in% names(params)){
#        colour <- params$color
#        params$color <- NULL
#    }
#    if (length(colour)!=2){
#        message('The colour is not a vector contained two length.')
#        #colour <- c('white', 'grey90')
#    }
#    structure(
#      list(
#        colour = colour, 
#        axis = axis, 
#        params = params
#      ), 
#      class = 'theme_stamp'
#    )
#}
#
# #' @method ggplot_add theme_stamp 
# #' @export
# #' @importFrom ggplot2 element_line geom_tile aes element_blank 
#ggplot_add.theme_stamp <- function(object, plot, object_name){
#    gb <- ggplot2::ggplot_build(plot)
#    axis <- paste0('panel_scales_', object$axis)
#    df <- data.frame(AXIS=gb$layout[[axis]][[1]]$get_labels())
#    len.ind <- length(object$colour)
#    axis.num <- nrow(df)
#    df$GROUP.GRID <- rep(object$colour, ceiling(axis.num/len.ind))[seq_len(axis.num)]
#    if (object$axis == 'y'){
#        grid.tile <- geom_tile(
#                       data = df,
#                       mapping = aes(x = 1, 
#                                     y = !!as.symbol("AXIS"), 
#                                     fill = I(!!as.symbol("GROUP.GRID")), 
#                                     height = 1,
#                                     width=Inf
#                                ),
#                       inherit.aes = FALSE
#                     )
#    }else{
#        grid.tile <- geom_tile(
#                       data = df, 
#                       mapping = aes(x = !!as.symbol("AXIS"),
#                                     y = 1, 
#                                     fill = I(!!as.symbol("GROUP.GRID")), 
#                                     height = Inf,
#                                     width = 1
#                                 ), 
#                       inherit.aes = FALSE
#                     )
#    }
#    plot <- plot + ggnewscale::new_scale_fill() + grid.tile
#    plot$layers <- c(plot$layers[[length(plot$layers)]], plot$layers[-length(plot$layers)])
#    axis.keep <- paste0('axis.line.', setdiff(c('x', 'y'), object$axis))
#    default.theme <- list(element_blank(), element_line())
#    names(default.theme) <- c('panel.background', axis.keep)
#    if (axis.keep %in% names(object$params)){
#        object$params <- c(object$params, default.theme[[-2]])
#    }else{
#        object$params <- c(object$params, default.theme)
#    }
#    th <- do.call("theme", object$params)
#    plot <- plot + th
#    return(plot)
#}
