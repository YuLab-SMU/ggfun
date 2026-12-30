.s7_element_env <- new.env(parent = emptyenv())

.has_s7_elements <- function() {
  requireNamespace("S7", quietly = TRUE) &&
    inherits(ggplot2::element_rect, "S7_class")
}

.el_prop <- function(el, name) {
  if (.has_s7_elements() && S7::S7_inherits(el)) {
    pnames <- names(S7::props(el))
    if (name %in% pnames) {
      return(S7::prop(el, name))
    }
    return(attr(el, name, exact = TRUE))
  }
  el[[name]]
}

.merge_s7_base_props <- function(target, source) {
  t_props <- S7::props(target)
  s_props <- S7::props(source)
  shared <- intersect(names(t_props), names(s_props))
  empty_idx <- shared[lengths(t_props[shared]) == 0L]
  if (length(empty_idx) > 0L) {
    S7::props(target)[empty_idx] <- s_props[empty_idx]
  }
  target
}

.resolve_merged_r <- function(new_r, old_r) {
  if (is.null(new_r) || isTRUE(attr(new_r, "ggfun_default_r"))) {
    if (!is.null(old_r)) return(old_r)
  }
  new_r
}

.init_s7_elements <- function() {
  if (!.has_s7_elements()) {
    return(invisible(NULL))
  }

  el_rr <- S7::new_class(
    "element_roundrect",
    parent = ggplot2::element_rect,
    package = NULL,
    properties = list(r = S7::class_any),
    constructor = function(fill = NULL, colour = NULL, linewidth = NULL,
                           linetype = NULL, color = NULL,
                           r = grid::unit(0.1, "snpc"),
                           inherit.blank = FALSE, .default_r = FALSE) {
      if (!is.null(color)) colour <- color
      if (!grid::is.unit(r)) r <- grid::unit(r, "snpc")
      if (isTRUE(.default_r)) attr(r, "ggfun_default_r") <- TRUE
      S7::new_object(
        ggplot2::element_rect(
          fill = fill, colour = colour, linewidth = linewidth,
          linetype = linetype, inherit.blank = inherit.blank
        ),
        r = r
      )
    }
  )

  el_bl <- S7::new_class(
    "element_blinds",
    parent = ggplot2::element_line,
    package = NULL,
    properties = list(axis = S7::class_character),
    constructor = function(colour = c("white", "grey60"), axis = "y",
                           color = NULL, inherit.blank = FALSE) {
      if (!is.null(color)) colour <- color
      S7::new_object(
        ggplot2::element_line(colour = colour, inherit.blank = inherit.blank),
        axis = axis
      )
    }
  )

  merge_el <- ggplot2::merge_element

  S7::method(merge_el, list(el_rr, el_rr)) <- function(new, old, ...) {
    new <- .merge_s7_base_props(new, old)
    S7::prop(new, "r") <- .resolve_merged_r(S7::prop(new, "r"), S7::prop(old, "r"))
    new
  }

  S7::method(merge_el, list(el_rr, ggplot2::element_rect)) <- function(new, old, ...) {
    .merge_s7_base_props(new, old)
  }

  S7::method(merge_el, list(ggplot2::element_rect, el_rr)) <- function(new, old, ...) {
    merged <- .merge_s7_base_props(new, old)
    out <- el_rr(
      fill = S7::prop(merged, "fill"),
      colour = S7::prop(merged, "colour"),
      linewidth = S7::prop(merged, "linewidth"),
      linetype = S7::prop(merged, "linetype"),
      r = S7::prop(old, "r"),
      inherit.blank = isTRUE(S7::prop(merged, "inherit.blank"))
    )
    if ("linejoin" %in% names(S7::props(merged))) {
      S7::prop(out, "linejoin") <- S7::prop(merged, "linejoin")
    }
    out
  }

  S7::method(merge_el, list(el_bl, el_bl)) <- function(new, old, ...) {
    new <- .merge_s7_base_props(new, old)
    if (length(S7::prop(new, "axis")) == 0L) {
      S7::prop(new, "axis") <- S7::prop(old, "axis")
    }
    new
  }

  S7::method(merge_el, list(el_bl, ggplot2::element_line)) <- function(new, old, ...) {
    .merge_s7_base_props(new, old)
  }

  S7::method(merge_el, list(ggplot2::element_line, el_bl)) <- function(new, old, ...) {
    merged <- .merge_s7_base_props(new, old)
    el_bl(
      colour = S7::prop(merged, "colour"),
      axis = S7::prop(old, "axis"),
      inherit.blank = isTRUE(S7::prop(merged, "inherit.blank"))
    )
  }

  assign("element_roundrect", el_rr, envir = .s7_element_env)
  assign("element_blinds", el_bl, envir = .s7_element_env)
  invisible(NULL)
}

#' round rectangle borders and backgrounds
#' @inheritParams ggplot2::element_rect
#' @param linewidth Line/border size in mm
#' @param linetype  Line type for lines and borders respectively. An
#' integer (0:8), a name (blank, solid, dashed, dotted, dotdash, 
#' longdash, twodash), or a string with an even number (up to eight) 
#' of hexadecimal digits which give the lengths in consecutive positions
#' in the string.
#' @param r the radius of the rounded corners, a \code{unit} object,
#' default is unit(0.1, 'snpc').
#' @export
#' @examples
#' library(ggplot2)
#' p <- ggplot(mpg, aes(displ, cty)) + geom_point()
#' p <- p + facet_grid(cols = vars(cyl))
#' p <- p + theme(strip.background=element_roundrect(fill="grey40", color=NA, r=0.15))
#' p
#' p2 <- ggplot(mtcars, aes(mpg, disp, color=factor(cyl), size=cyl)) + 
#'       geom_point()
#' p2 + theme(legend.background=element_roundrect(color="#808080", linetype=2))
element_roundrect <- function(fill = NULL, colour = NULL, linewidth = NULL,
  linetype = NULL, color = NULL, r = grid::unit(0.1, "snpc"), inherit.blank = FALSE) {
  default_r <- missing(r)
  if (!is.null(color)) colour <- color
  if (!grid::is.unit(r)) r <- grid::unit(r, "snpc")

  if (.has_s7_elements()) {
    if (!exists("element_roundrect", envir = .s7_element_env, inherits = FALSE)) {
      .init_s7_elements()
    }
    cls <- get("element_roundrect", envir = .s7_element_env, inherits = FALSE)
    return(cls(
      fill = fill, colour = colour, linewidth = linewidth,
      linetype = linetype, r = r, inherit.blank = inherit.blank,
      .default_r = default_r
    ))
  }

  if (default_r) attr(r, "ggfun_default_r") <- TRUE
  structure(
    list(fill = fill, 
         colour = colour, 
         linewidth = linewidth, 
         linetype = linetype,
         r = r,
         inherit.blank = inherit.blank),
    class = c("element_roundrect", "element_rect", "element")
  )
}

#' @importFrom ggplot2 merge_element
#' @method merge_element element_roundrect
#' @export
merge_element.element_roundrect <- function(new, old, ...) {
  old_r <- .el_prop(old, "r")
  new_r <- .resolve_merged_r(.el_prop(new, "r"), old_r)
  out <- NextMethod()
  out$r <- new_r
  out
}

#' @importFrom ggplot2 element_grob
#' @importFrom ggplot2 .pt
#' @method element_grob element_roundrect
#' @export
element_grob.element_roundrect <- function(element, 
  x = 0.5, y = 0.5, width = 1, height = 1,
  fill = NULL, colour = NULL, linewidth = NULL, linetype = NULL, 
  ...) {

  el_lw <- .el_prop(element, "linewidth")
  el_col <- .el_prop(element, "colour")
  el_fill <- .el_prop(element, "fill")
  el_lty <- .el_prop(element, "linetype")
  el_r <- .el_prop(element, "r")
  if (is.null(el_r)) el_r <- grid::unit(0.1, "snpc")

  gp <- grid::gpar(lwd = len0_null(linewidth * .pt),
                   col = len0_null(colour),
                   fill = len0_null(fill),
                   lty = len0_null(linetype)
        )
  element_gp <- grid::gpar(lwd = len0_null(el_lw * .pt),
                           col = len0_null(el_col),
                           fill = len0_null(el_fill),
                           lty = len0_null(el_lty)
                )

  grid::roundrectGrob(x, y, width, height, r = el_r, gp = modify_list(element_gp, gp), ...)
}


#' this element is used to control the line color of panel.grid.major/minor.x
#' or panel.grid.major/minor.y
#' @param colour the colour of rectangular, default is c('white', 'grey60').
#' @param axis character, require, option is \code{y} or \code{x}.
#' @param color, Color is an alias for colour
#' @param inherit.blank Should this element inherit the existence of an
#' \code{element_blank} among its parents? If \code{TRUE} the existence of
#' a blank element among its parents will cause this element to be blank as
#' well. If \code{FALSE} any blank parent element will be ignored when
#' calculating final element state.
#' @export
#' @examples
#' library(ggplot2)
#' df <- data.frame(
#'          x = rep(c(2, 5, 7, 9, 12), 2),
#'          y = rep(c(1, 2), each = 5),
#'          z = factor(rep(1:5, each = 2)),
#'          w = rep(diff(c(0, 4, 6, 8, 10, 14)), 2)
#'        )
#' ggplot(df, aes(x, y)) + geom_tile(aes(fill = z), colour = 'grey50') +
#' theme(panel.grid.major.y = element_blinds(color= c('white', 'grey'), axis='y'))
element_blinds <- function(colour = c('white', 'grey60'),
                           axis,
                           color = NULL,
                           inherit.blank = FALSE){
  if (missing(axis)){
    stop("'axis' must be specified as 'x' or 'y'.", call. = FALSE)
  }
  axis <- match.arg(axis, c("x", "y"))
  if (!is.null(color)) colour <- color

  if (.has_s7_elements()) {
    if (!exists("element_blinds", envir = .s7_element_env, inherits = FALSE)) {
      .init_s7_elements()
    }
    cls <- get("element_blinds", envir = .s7_element_env, inherits = FALSE)
    return(cls(colour = colour, axis = axis, inherit.blank = inherit.blank))
  }

  structure(
    list(
         colour = colour,
         axis = axis,
         inherit.blank = inherit.blank),
    class = c("element_blinds", "element_line", "element")
  )
}

#' @method merge_element element_blinds
#' @export
merge_element.element_blinds <- function(new, old, ...) {
  axis <- .el_prop(new, "axis")
  if (is.null(axis) || length(axis) == 0L) axis <- .el_prop(old, "axis")
  out <- NextMethod()
  out$axis <- axis
  out
}

#' @importFrom grid gpar polygonGrob
#' @method element_grob element_blinds
#' @export
element_grob.element_blinds <- function(element, x = 0:1, y = 0:1,
                                        colour = NULL,
                                        default.units = "npc",
                                        id.lengths = NULL,
                                        ...){
  el_col <- .el_prop(element, "colour")
  el_axis <- .el_prop(element, "axis")
  if (length(x) == 0L || length(y) == 0L) {
    return(ggplot2::zeroGrob())
  }

  gp <- gpar(
    col = len0_null(colour)
  )
  element_gp <- gpar(
    col = len0_null(el_col),
    fill = len0_null(el_col)
  )

  xy.coord <- .convert_line_to_poly_coord(x, y, el_axis)
  if (length(xy.coord$x) == 0L) {
    return(ggplot2::zeroGrob())
  }
  x <- xy.coord$x
  y <- xy.coord$y

  n_poly <- as.integer(length(x) / 4L)
  if (is.null(id.lengths)) {
    id.lengths <- rep(4L, n_poly)
  } else {
    id.lengths <- rep(4L, n_poly)
  }
  
  polygonGrob(
     x, y, default.units = default.units,
     gp = modify_list(element_gp, gp),
     id.lengths = id.lengths, ...
  )

}

.convert_line_to_poly_coord <- function(x, y, axis){
  if (axis == 'x'){
     tmp <- x
     x <- y
     y <- tmp
  }

  x_num <- as.numeric(x)
  y_num <- as.numeric(y)
  if (length(x_num) == 0L || length(y_num) == 0L) {
    return(list(x = numeric(0), y = numeric(0)))
  }

  ## ggplot2 passes 2 endpoints per grid line (e.g. x = c(0,1,0,1), y = c(y1,y1,y2,y2)),
  ## while direct callers may pass x = 0:1, y = 0:1.
  if (length(x_num) == 1L) x_num <- c(0, 1)
  if (length(y_num) == 1L) y_num <- c(y_num, y_num)

  dy <- abs(diff(y_num))
  pos_dy <- dy[is.finite(dy) & dy > 1e-9]
  tmp.range <- if (length(pos_dy) > 0L) max(pos_dy) / 2 else 0.25

  ## Pair endpoints into segments of length 2 so length(x_rep) is always a multiple of 4.
  if (length(x_num) %% 2L != 0L) x_num <- rep(c(min(x_num), max(x_num)), length.out = length(y_num) * 2L)
  if (length(y_num) %% 2L != 0L) y_num <- rep(y_num, each = 2L)
  if (length(x_num) != length(y_num)) {
    n_pair <- max(length(x_num), length(y_num))
    x_num <- rep(x_num, length.out = n_pair)
    y_num <- rep(y_num, length.out = n_pair)
  }

  x_out <- rep(x_num, each = 2L)
  y_out <- rep(y_num, each = 2L)
  y_out <- y_out + rep(c(-1, 1, 1, -1) * tmp.range, length(x_out) / 4L)
  y_out[y_out < 0] <- 0
  y_out[y_out > 1] <- 1

  if (axis == 'x'){
     tmp <- x_out
     x_out <- y_out
     y_out <- tmp
  }
  return(list(x = x_out, y = y_out))
}

len0_null <- function (x){
    if (length(x) == 0)
        NULL
    else x
}

modify_list <- function (old, new){
    for (i in names(new)) old[[i]] <- new[[i]]
    old
}
