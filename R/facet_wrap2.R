# Constructor -------------------------------------------------------------

## External ---------------------------------------------------------------

#' Extended wrapped facets
#'
#' This function behaves like [ggplot2::facet_wrap()], but has a few
#' extra options on axis drawing when scales are fixed.
#'
#' @inheritParams ggplot2::facet_wrap
#' @param scales A `character(1)` or `logical(1)` whether scales are shared
#'   across facets or allowed to vary. One of the following:
#'   \describe{
#'     \item{`"fixed"` or `FALSE`}{Scales are shared across all facets
#'     (default).}
#'     \item{`"free_x"`}{x-scales are allowed to vary.}
#'     \item{`"free_y"`}{y-scales are allowed to vary.}
#'     \item{`"free"` or `TRUE`}{Both scales can vary}
#'   }
#' @param axes A `character(1)` or `logical(1)` where axes should be drawn. One
#'   of the following:
#'   \describe{
#'     \item{`"margins"` or `FALSE`}{Only draw axes at the outer margins
#'       (default).}
#'     \item{`"x"`}{Draw axes at the outer margins and all inner x-axes too.}
#'     \item{`"y"`}{Draw axes at the outer margins and all inner y-axes too.}
#'     \item{`"all"` or `TRUE`}{Draw the axes for every panel.}
#'   }
#' @param remove_labels A `character(1)` or `logical(1)` determining whether
#'   axis text is displayed at inner panels. One of the following:
#'   \describe{
#'     \item{`"none"` or `FALSE`}{Display axis text at all axes (default).}
#'     \item{`"x"`}{Display axis text at outer margins and all inner y-axes.}
#'     \item{`"y"`}{Display axis text at outer margins and all inner x-axes.}
#'     \item{`"all"` or `TRUE`}{Only display axis text at the outer margins.}
#'   }
#' @param trim_blank A `logical(1)`. When `TRUE` (default), does not draw rows
#'   and columns containing no panels. When `FALSE`, the `nrow` and `ncol`
#'   arguments are taken literally, even when there are more than needed to
#'   fit all panels.
#' @param strip A strip specification as one of the following:
#'   * An object inheriting from `<Strip>`, such as an object created with
#'     `strip_vanilla()`.
#'   * A strip function, i.e. `strip_vanilla`.
#'   * A string giving such function without the `strip_`-prefix,
#'     i.e. `"vanilla"`.
#'
#' @return A `Facet` ggproto object that can be added to a plot.
#' @export
#' @family facetting functions
#' @md
#'
#' @examples
#' p <- ggplot(mpg, aes(displ, hwy)) + geom_point()
#'
#' # Repeat all axes for every facet
#' p + facet_wrap2(vars(class), axes = "all")
#'
#' # Repeat only y-axes
#' p + facet_wrap2(vars(class), axes = "y")
#'
#' # Repeat axes without labels
#' p + facet_wrap2(vars(class), axes = "all", remove_labels = "all")
#'
#' # Repeat axes without x-axis labels
#' p + facet_wrap2(vars(class), axes = "all", remove_labels = "x")
facet_wrap2 <- function(
  facets, nrow = NULL, ncol = NULL,
  scales = "fixed", space = "fixed",
  axes = "margins",
  axis.labels = "all",
  shrink = TRUE, labeller = "label_value",
  as.table = TRUE, drop = TRUE,
  dir = "h", strip.position = "top",
  trim_blank = TRUE,
  strip = "vanilla",
  remove_labels = deprecated()
) {
  new_wrap_facets(
    facets = facets, nrow = nrow, ncol = ncol,
    scales = scales, space = space,
    axes = axes, axis_labels = axis.labels,
    shrink = shrink, labeller = labeller,
    as.table = as.table, drop = drop, dir = dir,
    strip.position = strip.position, strip = strip,
    trim_blank = trim_blank,
    rmlab = remove_labels,
    super = FacetWrap2
  )
}

## Internal ---------------------------------------------------------------

new_wrap_facets <- function(
  facets, nrow, ncol,
  scales, space, axes, axis_labels,
  shrink, labeller,
  as.table, drop, dir,
  strip.position, strip,
  trim_blank,
  params = list(), rmlab = deprecated(),
  super = FacetWrap2,
  call = caller_env()
) {


  # Deal with deprecations
  if (axes %in% c("x", "y")) {
    lifecycle::deprecate_soft(
      "0.4.0",
      I('The `"x"` and `"y"` option for the `axes` argument'),
      I('`"all_x"` or `"all_y"`'), env = call, user_env = caller_env(2)
    )
    axes <- switch(axes, x = "all_x", y = "all_y", axes)
  }
  if (lifecycle::is_present(rmlab)) {
    lifecycle::deprecate_soft(
      "0.4.0",
      I("The `remove_labels` argument"),
      I("`axis.labels`"), env = call, user_env = caller_env(2)
    )
    if (is.character(rmlab)) {
      axis_labels <- switch(rmlab, none = "all", x = "all_y", y = "all_x", all = "margins")
    } else if (is.logical(rmlab)) {
      axis_labels <- !rmlab
    }
  }

  prototype <- facet_wrap(
    facets = facets, nrow = nrow, ncol = ncol,
    scales = scales, space = space, shrink = shrink, labeller = labeller,
    as.table = as.table, drop = drop, dir = dir, axes = axes,
    axis.labels = axis_labels,
    strip.position = strip.position
  )$params

  strip <- resolve_strip(strip)

  dim <- if (trim_blank) NULL else c(prototype$nrow %||% NA, prototype$ncol %||% NA)

  # Make list of parameters
  params <- c(prototype, params, list(dim = dim))

  ggproto(
    NULL, super,
    shrink = shrink,
    strip = strip,
    params = params
  )
}

# ggproto -----------------------------------------------------------------

# This is just like FacetWrap, just the 'draw_panels()' method has been
# refactored for my own understanding. The draw_panels() method was just a beast
# of a function to deal with, so I chunked it up into smaller portions with
# dedicated tasks.
#' @usage NULL
#' @format NULL
#' @export
#' @rdname ggh4x_extensions
FacetWrap2 <- ggproto(
  "FacetWrap2", FacetWrap,

  attach_strips = function(self, table, layout, params, theme) {
    strip <- self$strip
    strip$setup(layout, params, theme, type = "wrap")
    clip <- calc_element("strip.clip", theme) %||% "inherit"
    table <- strip$incorporate_wrap(
      table, params$strip.position, clip = clip
    )
    self$finish_panels(table, layout, params, theme)
  },

  finish_panels = function(self, panels, layout, params, theme) {
    panels
  }
)
