#' @title Theme extensions
#' @name theme_extensions
#'
#' @description \pkg{ggh4x} registers a theme element for nesting lines in
#' facet strips.
#'
#' @usage NULL
#'
#' @param ggh4x.facet.nestline An [`element_line()`][ggplot2::element_line]
#'   used as the parent for the `nest_line` argument in [`facet_nested()`] and
#'   [`facet_nested_wrap()`]. Inherits directly from the '`line`' theme element.
ggh4x_theme_elements <- function() {
  register_theme_elements(
    ggh4x.facet.nestline = element_blank(),
    element_tree = list(
      ggh4x.facet.nestline  = el_def("element_line", "line")
    )
  )
}
