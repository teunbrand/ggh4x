#' @include strip_themed.R
NULL
# Constructor -------------------------------------------------------------

#' Nested strips
#'
#' This strip style groups strips on the same layer that share a label. It is
#' the default strip for [`facet_nested()`][facet_nested()] and
#' [`facet_nested_wrap()`][facet_nested_wrap()].
#'
#' @inheritParams strip_vanilla
#' @param bleed A `logical(1)` indicating whether merging of lower-layer
#'   variables is allowed when the higher-layer variables are separate. See
#'   details.
#' @param stretch A `logical(1)` indicating whether missing labels
#'   (empty strings or `"NA"` labels) mark additional area for higher-layer
#'   strips to stretch into. Lower-layer strips do not stretch into area
#'   of higher level strips. See details.
#' @param text_x,text_y A `list()` with
#'   [`element_text()`][ggplot2::element_text()] elements. See the details
#'   section in [`strip_themed()`][strip_themed()].
#' @param background_x,background_y A `list()` with
#'   [`element_rect()`][ggplot2::element_rect()] elements. See the details
#'   section in [`strip_themed()`][strip_themed()].
#' @param by_layer_x,by_layer_y A `logical(1)` that when `TRUE`, maps the
#'   different elements to different layers of the strip. When `FALSE`, maps the
#'   different elements to individual strips, possibly repeating the elements to
#'   match the number of strips through `rep_len()`.
#'
#' @details The display order is always such that the outermost
#'   variable is placed the furthest away from the panels. Strips are
#'   automatically grouped when they span a nested variable.
#'
#'   The `bleed` argument controls whether lower-layer strips are allowed
#'   to be merged when higher-layer strips are different, i.e. they can bleed
#'   over hierarchies. Suppose the `strip_vanilla()` behaviour would be the
#'   following for strips:
#'
#'   `[_1_][_2_][_2_]` \cr `[_3_][_3_][_4_]`
#'
#'   In such case, the default `bleed = FALSE` argument would result in the
#'   following:
#'
#'   `[_1_][___2____]` \cr `[_3_][_3_][_4_]`
#'
#'   Whereas `bleed = TRUE` would allow the following:
#'
#'   `[_1_][___2____]` \cr `[___3____][_4_]`
#'
#'   The `stretch` argument determines what happens with missing labels that
#'   get `"NA"` due to factor levels or empty labels `""` due to missing
#'   variables in layer-level data. For example a strip with
#'   `stretch = FALSE` (default) can render like so:
#'
#'   `[___1____][_2__][_NA_]` \cr `[_3_][_4_][_NA_][_5__]`
#'
#'   The strip changes to the following with `stretch = TRUE`, where `2*` is
#'   stretching space for the `2` label.
#'
#'   `[___1____][_2__][_NA_]` \cr `[_3_][_4_][_2*_][_5__]`
#'
#' @return A `StripNested` ggproto object that can be given as an argument to
#'   facets in ggh4x.
#' @export
#' @md
#' @family strips
#'
#' @examples
#' # A standard plot
#' p <- ggplot(mpg, aes(displ, hwy)) +
#'   geom_point()
#'
#' # Combine the strips
#' p + facet_wrap2(vars(cyl, drv), strip = strip_nested())
#'
#' # The facet_nested and facet_nested_wrap functions have nested strips
#' # automatically
#' p + facet_nested_wrap(vars(cyl, drv))
#'
#' # Changing the bleed argument merges the "f" labels in the top-right
#' p + facet_wrap2(vars(cyl, drv), strip = strip_nested(bleed = TRUE))
strip_nested <- function(
  clip = NULL,
  size = "constant",
  bleed = FALSE,
  stretch = FALSE,
  text_x = NULL,
  text_y = NULL,
  background_x = NULL,
  background_y = NULL,
  by_layer_x = FALSE,
  by_layer_y = FALSE
) {
  check_option(clip, c("on", "off", "inherit"), allow_null = TRUE)
  check_option(size, c("constant", "variable"))
  params <- list(
    clip = clip,
    size = size,
    bleed = isTRUE(bleed),
    stretch = isTRUE(stretch)
  )

  given_elements = list(
    text_x = validate_element_list(text_x, "element_text"),
    text_y = validate_element_list(text_y, "element_text"),
    background_x = validate_element_list(background_x, "element_rect"),
    background_y = validate_element_list(background_y, "element_rect"),
    by_layer_x = isTRUE(by_layer_x),
    by_layer_y = isTRUE(by_layer_y)
  )

  ggproto(
    NULL, StripNested,
    params = params,
    given_elements = given_elements
  )
}

# ggproto class -----------------------------------------------------------

#' @usage NULL
#' @format NULL
#' @export
#' @rdname ggh4x_extensions
StripNested <- ggproto(
  "StripNested", StripThemed,

  params = list(bleed = FALSE, stretch = FALSE),

  assemble_strip = function(self, labels, position, elements,
                            params, layout) {
    # Use regular strip assembly if strip is monolayered
    if({nlayers <- ncol(labels)} == 1) {
      out <- ggproto_parent(Strip, self)$assemble_strip(
        labels, position, elements, params, layout
      )
      return(out)
    }
    aes <- if (position %in% c("top", "bottom")) "x" else "y"
    # Do merging of adjacent labels
    bleed <- self$params$bleed
    if (position %in% c("right")) {
      labels <- labels[, rev(seq_ncol(labels)), drop = FALSE]
    }
    if (aes == "x") {
      o <- order(layout$ROW, layout$COL)
      sepvar <- "ROW"
    } else {
      o <- order(layout$COL, layout$ROW)
      sepvar <- "COL"
    }
    labels <- labels[o, , drop = FALSE]
    layout <- layout[o, , drop = FALSE]

    # Dummy label dataframe
    tmp <- as.data.frame(labels)
    tmp[] <- lapply(tmp, paste0, layout[[sepvar]])
    if (!bleed) {
      # Paste labels with previous layers to prevent bleeding
      tmp[-1] <- lapply(seq_ncol(labels)[-1], function(i) {
        do.call(paste0, tmp[, seq(i), drop = FALSE])
      })
    }
    # Determine merges with run length encoding
    lens <- lapply(tmp, function(x) {rle(x)$lengths})
    ends <- unlist(lapply(lens, cumsum), use.names = FALSE)
    starts <- ends - unlist(lens, use.names = FALSE) + 1

    # Redefine layout
    panel <- as.integer(layout$PANEL)
    layout <- data_frame0(
      t = panel[starts], b = panel[ends],
      l = panel[starts], r = panel[ends],
      layer = rep(seq_along(lens), lengths(lens)),
      layer_end = rep(seq_along(lens), lengths(lens))
    )
    index  <- layout$layer
    labels <- labels[cbind(starts, index)]

    if (isTRUE(params$stretch)) {
      missing_labels <- labels %in% c("NA", "", NA_character_)
      layout <- stretch_strips(layout, missing_labels)
      keep <- !is.na(layout$layer)
      labels <- labels[keep]
      layout <- vec_slice(layout, keep)
      index <- layout$layer
    }

    # Business as usual
    elems  <- self$init_strip(elements, position, index)
    strips <- self$draw_labels(labels, elems, position, layer_id = index,
                               size = params$size)
    width  <- rep(attr(strips, "width"),  length.out = nlayers)
    height <- rep(attr(strips, "height"), length.out = nlayers)

    self$finish_strip(unname(strips), width, height, position, layout,
                      dim = c(nrow(layout), nlayers), params$clip)
  },

  finish_strip = function(strip, width, height, position, layout, dim,
                          clip = "inherit") {
    if (!("layer" %in% names(layout))) {
      out <- Strip$finish_strip(strip, width, height, position,
                                layout, dim, clip)
      return(out)
    }
    layout$grobs <- strip

    empty_strips <- length(strip) == 0 ||
      all(vapply(strip, is.zero, logical(1)))
    if (empty_strips) {
      return(layout)
    }
    index <- layout$layer
    stretch <- layout$layer_end
    if (position %in% c("bottom", "right")) {
      # Bottom-to-top and right-to-left strip arrangements
      # re-index to top-to-bottom/left-to-right cells
      index   <- dim[2] - index + 1
      stretch <- dim[2] - stretch + 1
      width  <- rev(width)
      height <- rev(height)
    }
    t <- r <- b <- l <- rep(1L, length(index))
    if (position %in% c("top", "bottom")) {
      width <- width[1]
      t <- pmin(index, stretch)
      b <- pmax(index, stretch)
    } else {
      height <- height[1]
      r <- pmin(index, stretch)
      l <- pmax(index, stretch)
    }
    template <- gtable(widths = width, heights = height)
    layout$grobs <- Map(
      gtable_add_grob,
      grobs = strip,
      t = t,
      r = r,
      b = b,
      l = l,
      MoreArgs = list(x = template, clip = clip)
    )
    layout
  }
)

stretch_strips <- function(layout, missing_labels) {
  if (!any(missing_labels)) {
    return(layout)
  }
  position <- c("t", "b", "l", "r")
  missing_index <- which(missing_labels)
  missing <- vec_slice(layout, i = missing_index)
  for (i in seq_len(nrow(missing))) {
    layer <- missing$layer[i]
    # We're looking for strips at the same panel(s) with a lower layer index
    matched <- vec_in(layout[, position], missing[i, position])
    matched <- matched & layout$layer < layer
    matched <- which(matched & !missing_labels)
    if (length(matched) == 0) {
      next
    }
    if (length(matched) > 1) {
      matched <- matched[which.max(layout$layer[matched])][[1]]
    }
    layout$layer_end[matched] <- missing$layer[i]
    layout[missing_index[i], ] <- NA
  }
  layout
}
