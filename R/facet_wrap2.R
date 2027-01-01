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

  draw_panels = function (self, panels, layout, x_scales, y_scales, ranges, coord,
                          data, theme, params) {

    nrow <- panel_nrow(params$dim, layout)
    ncol <- panel_ncol(params$dim, layout)
    empty <- which(empty_cells(layout, nrow, ncol), arr.ind = TRUE)

    if (nrow(empty) > 0) {
      dummy_layout <- layout[0, ]
      dummy_layout[seq_nrow(empty), ] <- NA
      dummy_layout[, c("ROW", "COL")] <- empty[, c("row", "col")]
      layout <- vec_rbind(layout, dummy_layout)
      panels <- c(panels, rep(list(zeroGrob()), nrow(empty)))
    }

    ggproto_parent(FacetWrap, self)$draw_panels(
      panels = panels,
      layout = layout, ranges = ranges, coord = coord, theme = theme,
      params = params
    )
  },

  attach_axes = function(table, layout, ranges, coord, theme, params) {

    draw_axes   <- params$draw_axes   %||% list(x = FALSE, y = FALSE)
    axis_labels <- params$axis_labels %||% list(x = TRUE,  y = TRUE)
    free <- params$free %||% list(x = FALSE, y = FALSE)
    zero <- list(zeroGrob())

    ranges <- censor_labels(ranges, layout, axis_labels)
    original <- render_axes(ranges, ranges, coord, theme, transpose = TRUE)

    # Sort axes
    x_order <- if (axis_labels$x) layout$SCALE_X else seq_len(nrow(layout))
    y_order <- if (axis_labels$y) layout$SCALE_Y else seq_len(nrow(layout))
    original$x <- lapply(original$x, `[`, i = x_order)
    original$y <- lapply(original$y, `[`, i = y_order)

    # Setup matrices for axes
    nrow <- panel_nrow(params$dim, layout)
    ncol <- panel_ncol(params$dim, layout)
    index <- convertInd(layout$ROW, layout$COL, nrow)
    empty <- matrix(zero, nrow, ncol)
    top <- bottom <- left <- right <- empty

    # Fill axis matrices
    top[index]    <- replace_null(original$x$top, zero)
    bottom[index] <- replace_null(original$x$bottom, zero)
    left[index]   <- replace_null(original$y$left, zero)
    right[index]  <- replace_null(original$y$right, zero)

    # Suppress interior axes
    if (!(free$x || draw_axes$x)) {
      rows <- row(empty)[index]
      top[-min(rows), ] <- zero
      bottom[-max(rows), ] <- zero
    }
    if (!(free$y || draw_axes$y)) {
      cols <- col(empty)[index]
      left[, -min(cols)] <- zero
      right[, -max(cols)] <- zero
    }

    z <- 3L
    if (!isTRUE(calc_element("axis.ontop", theme) %||% TRUE)) {
      z <- 0L
    }

    empty <- matrix(TRUE, nrow, ncol)
    empty[index[!is.na(layout$PANEL)]] <- FALSE

    if (!any(empty)) {
      axes <- list(top = top, bottom = bottom, left = left, right = right)
      return(weave_axes(table, axes, empty, z = z))
    }

    matched <- vec_match(
      data_frame0(ROW = as.vector(row(empty)), COL = as.vector(col(empty))),
      layout[, c("ROW", "COL")]
    )

    empty_bottom <- which(apply(empty,   2, function(x) c(diff(x) == 1, FALSE)))
    empty_top    <- which(apply(empty,   2, function(x) c(FALSE, diff(x) == -1)))
    empty_right  <- which(t(apply(empty, 1, function(x) c(diff(x) == 1, FALSE))))
    empty_left   <- which(t(apply(empty, 1, function(x) c(FALSE, diff(x) == -1))))

    inside <- (theme$strip.placement %||% "inside") == "inside"
    strip <- params$strip.position %||% "top"
    clash <- c(top = FALSE, bottom = FALSE, left = FALSE, right = FALSE)

    if (length(empty_bottom) > 0) {
      x_axes <- original$x$bottom[matched[empty_bottom]]
      clash["bottom"] <- strip == "bottom" &&
        !inside &&
        !free$x &&
        !all(vapply(x_axes, is_zero, logical(1)))
      if (!clash["bottom"]) {
        bottom[empty_bottom] <- x_axes
      }
    }

    if (length(empty_top) > 0) {
      x_axes <- original$x$top[matched[empty_top]]
      clash["top"] <- strip == "top" &&
        !inside &&
        !free$x &&
        !all(vapply(x_axes, is_zero, logical(1)))
      if (!clash["top"]) {
        top[empty_top] <- x_axes
      }
    }

    if (length(empty_right) > 0) {
      y_axes <- original$y$right[matched[empty_right]]
      clash["right"] <- strip == "right" &&
        !inside &&
        !free$y &&
        !all(vapply(y_axes, is_zero, logical(1)))
      if (!clash["right"]) {
        right[empty_right] <- y_axes
      }
    }

    if (length(empty_left) > 0) {
      y_axes <- original$y$left[matched[empty_left]]
      clash["left"] <- strip == "left" &&
        !inside &&
        !free$y &&
        !all(vapply(y_axes, is_zero, logical(1)))
      if (!clash["left"]) {
        left[empty_left] <- y_axes
      }
    }

    if (any(clash)) {
      cli::cli_warn(
        "Suppressing axis rendering when \\
        {.code strip.position =\"{strip}\"} and \\
        {.code strip.placement = \"outside\".}"
      )
    }
    axes <- list(top = top, bottom = bottom, left = left, right = right)
    weave_axes(table, axes, empty, z = z)
  },

  init_gtable = function(panels, layout, theme, ranges, params,
                         aspect_ratio = NULL) {
    aspect <- abs(aspect_ratio %||% 1)

    # The `trim_blank` trick is to literally grab the dimensions from the params
    nrow <- panel_nrow(params$dim, layout)
    ncol <- panel_ncol(params$dim, layout)

    widths <- unit(rep(1, ncol), "null")
    heights <- unit(rep(aspect, nrow), "null")
    space <- params$space_free %||% list(x = FALSE, y = FALSE)

    if (space$x) {
      # Because we want to accommodate FacetManual,
      # we take not ROW == 1, but the smallest row.
      idx <- vapply(
        split(seq_along(layout$PANEL), layout$COL),
        function(i) i[which.min(layout$ROW[i])],
        integer(1), USE.NAMES = FALSE
      )
      widths <- vapply(idx, function(i) diff(ranges[[i]]$x.range), numeric(1))
      widths <- unit(widths, "null")
    }
    if (space$y) {
      # Ditto for COL == 1
      idx <- vapply(
        split(seq_along(layout$PANEL), layout$ROW),
        function(i) i[which.min(layout$COL[i])],
        integer(1), USE.NAMES = FALSE
      )
      heights <- vapply(idx, function(i) diff(ranges[[i]]$y.range), numeric(1))
      heights <- unit(heights * aspect, "null")
    }

    table <- gtable(
      widths = widths, heights = heights,
      respect = !is.null(aspect_ratio)
    )
    table <- gtable_add_grob(
      table, panels,
      t = layout$.TOP    %||% layout$ROW,
      b = layout$.BOTTOM %||% layout$ROW,
      l = layout$.LEFT   %||% layout$COL,
      r = layout$.RIGHT  %||% layout$COL,
      z = rep(1, length(panels)), clip = "off",
      name = paste(
        "panel", layout$COL, layout$ROW, sep = "-"
      )
    )
    table <- gtable_add_col_space(
      table, calc_element("panel.spacing.x", theme)
    )
    table <- gtable_add_row_space(
      table, calc_element("panel.spacing.y", theme)
    )
    table
  },

  attach_strips = function(self, table, layout, params, theme) {
    # Strip layout logic need panel IDs in layout space, not in data space.
    keep <- !is.na(layout$PANEL)
    layout$PANEL <- seq_nrow(layout)
    layout <- layout[keep, ]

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

# The main difference in axis treatment between FacetWrap and FacetWrap2 is that
# we preventively bookkeep more accurately for FacetManual
empty_cells <- function(layout, nrow, ncol) {
  empty <- matrix(TRUE, nrow, ncol)
  t <- layout$.TOP    %||% layout$ROW
  b <- layout$.BOTTOM %||% layout$ROW
  l <- layout$.LEFT   %||% layout$COL
  r <- layout$.RIGHT  %||% layout$COL
  for (i in seq_nrow(layout)) {
    j <- t[i]:b[i]
    k <- l[i]:r[i]
    empty[j, k] <- FALSE
  }
  empty
}

replace_null <- function(x, replacement) {
  x[vapply(x, is.null, logical(1))] <- replacement
  x
}

panel_nrow <- function(dim, layout) {
  if (!is.null(dim[1]) && !is.na(dim[1])) {
    return(dim[1])
  }
  max(layout$.TOP, layout$.BOTTOM, layout$ROW)
}

panel_ncol <- function(dim, layout) {
  if (!is.null(dim[2]) && !is.na(dim[2])) {
    return(dim[2])
  }
  max(layout$.LEFT, layout$.RIGHT, layout$COL)
}

