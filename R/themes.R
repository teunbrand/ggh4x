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
#'
#' @details
#' The axis theme extensions were removed. Remove settings such as
#' `ggh4x.axis.nestline.x` from `theme()`.
#' Use [`legendry::guide_axis_nested()`](https://teunbrand.github.io/legendry/reference/guide_axis_nested.html)
#' for nested axes. For a plot `p` with x-axis labels separated by `"&"`, set
#' `key` to the separator and set the bracket style in the guide's `theme`.
#'
#' ```r
#' p + ggplot2::guides(x = legendry::guide_axis_nested(
#'   key = "&",
#'   angle = 70,
#'   theme = legendry::theme_guide(
#'     bracket = ggplot2::element_line(colour = "black", linewidth = 1)
#'   )
#' ))
#' ```
#'
#' Use `levels_text` to style labels by nesting level.
ggh4x_theme_elements <- function() {
  register_theme_elements(
    ggh4x.facet.nestline = element_blank(),
    element_tree = list(
      ggh4x.facet.nestline  = el_def("element_line", "line")
    )
  )
}
