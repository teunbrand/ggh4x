# Constructor -------------------------------------------------------------

## External ---------------------------------------------------------------

#' Extended grid facets
#'
#' This function behaves like [ggplot2::facet_grid] with default arguments, but
#' has a few extra options. It can draw partial or full axis guides at inner
#' panels, and position scales can be independent.
#'
#' @inheritParams ggplot2::facet_grid
#' @param scales A `character(1)` or `logical(1)` whether scales are shared
#'   across facets or allowed to vary. Interacts with the `independent`
#'   argument. One of the following:
#'   \describe{
#'     \item{`"fixed"` or `FALSE`}{Scales are shared across all facets
#'     (default).}
#'     \item{`"free_x"`}{x-scales are allowed to vary across rows.}
#'     \item{`"free_y"`}{y-scales are allowed to vary across columns.}
#'     \item{`"free"` or `TRUE`}{Scales can vary across rows and columns.}
#'   }
#' @param space A `character(1)` or `logical(1)` determining whether the size of
#'   panels are proportional to the length of the scales. When the `independent`
#'   argument allows for free scales in a dimension, the panel sizes cannot be
#'   proportional. Note that the `scales` argument must be free in the same
#'   dimension as the `space` argument to have an effect.One of the following:
#'   \describe{
#'     \item{`"fixed"` or `FALSE`}{All panels have the same size (default).}
#'     \item{`"free_x"`}{Panel widths are proportional to the x-scales.}
#'     \item{`"free_y"`}{Panel heights are proportional to the y-scales.}
#'     \item{`"free"` or `TRUE`}{Both the widths and heights vary according to
#'     scales.}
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
#' @param independent A `character(1)` or `logical(1)` determining whether
#'   scales can vary within a row or column of panels, like they can be in
#'   [ggplot2::facet_wrap]. The `scales` argument must be free for the same
#'   dimension before they can be set to independent. One of the following:
#'   \describe{
#'     \item{`"none"` or `FALSE`}{All y-scales should be fixed in a row and all
#'     x-scales are fixed in a column (default).}
#'     \item{`"x"`}{x-scales are allowed to vary within a column.}
#'     \item{`"y"`}{y-scales are allowed to vary within a row.}
#'     \item{`"all"` or `TRUE`}{Both x- and y-scales are allowed to vary within
#'     a column or row respectively.}
#'   }
#' @param render_empty A `logical(1)`: whether to draw panels without any data
#'   (`TRUE`, default) or display these as blanks (`FALSE`).
#'
#' @param strip A strip specification as one of the following:
#'   * An object inheriting from `<Strip>`, such as an object created with
#'     `strip_vanilla()`.
#'   * A strip function, i.e. `strip_vanilla`.
#'   * A string giving such function without the `strip_`-prefix,
#'     i.e. `"vanilla"`.
#'
#' An object created by a call to a strip function, such as
#'   [`strip_vanilla`][strip_vanilla()].
#'
#' @details Both the `independent` and `space` arguments only have an effect
#'   when the `scales` argument in a dimension is free. However, the
#'   `independent` and `space` arguments can *not* be used to simultaneously set
#'   an independent scale and have the panel size be proportional to that scale.
#'
#' @family facetting functions
#' @return A `Facet` ggproto object that can be added to a plot.
#' @export
#' @md
#'
#' @examples
#' p <- ggplot(mpg, aes(displ, hwy)) + geom_point()
#'
#' # Repeat all axes for every facet
#' p + facet_grid2(cyl ~ drv, axes = "all")
#'
#' # Repeat only y-axes
#' p + facet_grid2(cyl ~  drv, axes = "y")
#'
#' # Repeat axes without x-labels
#' p + facet_grid2(cyl ~ drv, axes = "all", remove_labels = "x")
#'
#' # Grid facets with independent axes for every panel
#' p + facet_grid2(cyl ~ drv, scales = "free", independent = "all")
facet_grid2 <- function(
  rows = NULL,
  cols = NULL,
  scales = "fixed",
  space  = "fixed",
  axes   = "margins",
  axis.labels = "all",
  independent = "none",
  shrink   = TRUE,
  labeller = "label_value",
  as.table = TRUE,
  switch  = NULL,
  drop    = TRUE,
  margins = FALSE,
  empty_panels = "show",
  strip = "vanilla",
  render_empty = deprecated(),
  remove_labels = deprecated()
) {
  new_grid_facets(
    rows = rows, cols = cols,
    scales = scales, space = space, axes = axes, axis_labels = axis.labels,
    indy = independent,
    shrink = shrink, labeller = labeller, as.table = as.table, switch = switch,
    drop = drop, margins = margins, empty_panels = empty_panels, strip = strip,
    rmlab = remove_labels, render_empty = render_empty,
    super = FacetGrid2
  )
}

# Internal ----------------------------------------------------------------

new_grid_facets <- function(
  rows, cols,
  scales, space, axes, axis_labels, indy,
  shrink, labeller, as.table, switch,
  drop, margins, empty_panels, strip,
  params = list(), rmlab = deprecated(), super = FacetGrid2,
  render_empty = deprecated(),
  call = caller_env()
) {
  # Deprecations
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
  if (lifecycle::is_present(render_empty)) {
    lifecycle::deprecate_soft(
      "0.4.0",
      I("The `render_empty` argument"),
      I("`empty_panels`"), env = call, user_env = caller_env(2)
    )
    if (isTRUE(render_empty)) {
      empty_panels <- "show"
    } else if (isFALSE(render_empty)) {
      empty_panels <- "hide"
    }
  }
  check_option(empty_panels, c("show", "hide", "snap"), call = call)

  prototype <- facet_grid(rows = rows, cols = cols)$params

  # Check arguments
  switch <- switch %||% "none"
  switch <- arg_match0(switch, c("none", "both", "x", "y"))
  labeller <- check_labeller(labeller)
  free  <- .match_facet_arg(scales, c("fixed", "free_x", "free_y", "free"), call = call)
  space <- .match_facet_arg(space,  c("fixed", "free_x", "free_y", "free"), call = call)
  indy  <- .match_facet_arg(indy,   c("none", "x", "y", "all"), call = call)
  axes  <- .match_facet_arg(axes, c("margins", "all_x", "all_y", "all"))
  axis_labels <- .match_facet_arg(axis_labels, c("margins", "all_x", "all_y", "all"))
  strip <- resolve_strip(strip)

  # Validate axes drawing parameters
  axis_params <- .validate_independent(indy, free, space, axes, axis_labels, call = call)


  # Setup facet variables
  facets <- prototype[c("rows", "cols")]

  # Make list of parameters
  params <- c(params, axis_params, list(
    rows = facets$rows,
    cols = facets$cols,
    margins = margins,
    labeller = labeller,
    as.table = as.table,
    switch = switch,
    drop = drop,
    empty_panels = empty_panels
  ))

  ggproto(
    NULL, super,
    shrink = shrink,
    strip  = strip,
    params = params
  )
}

# ggproto -----------------------------------------------------------------

# Important differences with FacetGrid:
# 1) `.$compute_layout()` uses the `self$vars_combine()` instead of the default
# `combine_vars()`. This makes it easier to substitute this function in
# `facet_nested()` that inherits from this.
# 2) `.$compute_layout()` supports the `independent` argument by setting
# 3) The `.$draw_panels()` method has been refactored for my understanding.
# 4) The drawing of axes is now more like FacetWrap2 instead of FacetGrid, to
# support the drawing of inner axes.

#' @usage NULL
#' @format NULL
#' @export
#' @rdname ggh4x_extensions
FacetGrid2 <- ggproto(
  "FacetGrid2", FacetGrid,
  vars_combine = function(...) {
    combine_vars(...)
  },
  compute_layout = function(self, data, params) {
    rows <- params$rows
    cols <- params$cols

    check_facet_vars(names(rows), names(cols), name = snake_class(self))

    dups <- intersect(names(rows), names(cols))
    if (length(dups) > 0) {
      cli::cli_abort(c(
        "Faceting variables can only appear in {.arg rows} or {.arg cols}, not both.",
        "i" = "Duplicated variables: {.val {dups}}"
      ), call = call2(snake_class(self)))
    }

    base_rows <- self$vars_combine(data, params$plot_env, rows, drop = params$drop)
    if (!params$as.table) {
      rev_order <- function(x) factor(x, levels = rev(ulevels(x)))
      base_rows[] <- lapply(base_rows, rev_order)
    }
    base_cols <- self$vars_combine(data, params$plot_env, cols, drop = params$drop)
    base <- df.grid(base_rows, base_cols)

    if (nrow(base) == 0) {
      return(data_frame0(
        PANEL   = factor(1L),
        ROW     = 1L,
        COL     = 1L,
        SCALE_X = 1L,
        SCALE_Y = 1L
      ))
    }

    # Add margins
    base <- reshape_add_margins(base, list(names(rows), names(cols)), params$margins)
    base <- unique0(base)

    # Handle empty rendering
    if (isTRUE(params$empty_panels %in% c("snap", "hide"))) {
      universe <- self$vars_combine(data, params$plot_env, c(rows, cols), drop = params$drop)
      render <- vec_in(base, universe)
    } else {
      render <- rep(TRUE, nrow(base))
    }

    # Create panel info
    panel <- id(base)
    panel <- factor(panel, levels = seq_len(attr(panel, "n", exact = TRUE)))

    rows <- if (!length(names(rows))) {
      rep(1L, length(panel))
    } else {
      id(base[names(rows)])
    }
    cols <- if (!length(names(cols))) {
      rep(1L, length(panel))
    } else {
      id(base[names(cols)])
    }

    panels <- data_frame0(PANEL = panel, ROW = rows, COL = cols, base, .render = render)
    panels <- panels[order(panels$PANEL), , drop = FALSE]
    rownames(panels) <- NULL

    # Support for independent argument
    panels$SCALE_X <- 1L
    if (params$free$x) {
      panels$SCALE_X <- if (params$independent$x) seq_nrow(panels) else panels$COL
    }
    panels$SCALE_Y <- 1L
    if (params$free$y) {
      panels$SCALE_Y <- if (params$independent$y) seq_nrow(panels) else panels$ROW
    }
    panels
  },

  attach_strips = function(self, table, layout, params, theme) {
    layout <- layout[order(layout$ROW, layout$COL), ]
    strip <- self$strip
    strip$setup(layout, params, theme, type = "grid")
    table <- strip$incorporate_grid(table, params$switch)
    self$finish_panels(table, layout, params, theme)
  },

  attach_axes = function(table, layout, ranges, coord, theme, params) {
    # Setup parameters
    draw_axes <- params$draw_axes %||% list(x = FALSE, y = FALSE)
    axis_labels <- params$axis_labels %||% list(x = TRUE, y = TRUE)
    independent <- params$independent %||% list(x = FALSE, y = FALSE)

    dim <- c(max(layout$ROW), max(layout$COL))

    if (axis_labels$x && !independent$x) {
      cols <- which(layout$ROW == 1)
      x_order <- layout$COL
    } else {
      cols <- seq_len(nrow(layout))
      x_order <- as.integer(layout$PANEL[order(layout$ROW, layout$COL)])
    }
    if (axis_labels$y && !independent$y) {
      rows <- which(layout$COL == 1)
      y_order <- layout$ROW
    } else {
      rows <- seq_len(nrow(layout))
      y_order <- as.integer(layout$PANEL[order(layout$ROW, layout$COL)])
    }

    ranges <- censor_labels(ranges, layout, axis_labels)
    axes <- render_axes(ranges[cols], ranges[rows], coord, theme, transpose = TRUE)

    z <- 3L
    if (!isTRUE(calc_element("axis.ontop", theme) %||% TRUE)) {
      z <- 0L
    }
    mtx <- function(x, o) matrix(x[o], dim[1], dim[2], byrow = TRUE)
    if (draw_axes$x) {
      table <- weave_axes(table , lapply(axes$x, mtx, o = x_order), z = z)
    } else {
      table <- seam_table(table, axes$x$top, side = "top", name = "axis-t", z = z)
      table <- seam_table(table, axes$x$bottom, side = "bottom", name = "axis-b", z =z)
    }

    if (draw_axes$y) {
      table <- weave_axes(table, lapply(axes$y, mtx, o = y_order), z = z)
    } else {
      table <- seam_table(table, axes$y$left, side = "left", name = "axis-l", z = z)
      table <- seam_table(table, axes$y$right, side = "right", name = "axis-r", z = z)
    }
    if (identical(params$empty_panels, "snap")) {
      table <- snap_axes(table)
    }

    table
  },

  init_gtable = function(self, panels, layout, theme, ranges, params,
                         aspect_ratio = NULL) {
    panels[!layout$.render] <- list(zeroGrob())
    ggproto_parent(FacetGrid, self)$init_gtable(
      panels = panels, layout = layout, theme = theme, ranges = ranges,
      params = params, aspect_ratio = aspect_ratio
    )
  },

  finish_panels = function(self, panels, layout, params, theme) {
    panels
  }
)

# Helpers -----------------------------------------------------------------

.validate_independent <- function(independent, free, space_free, axes, axis_labels, call = caller_env()) {
  if (independent$x) {
    if (!free$x) {
      cli::cli_abort(
        "{.field x} cannot be independent if scales are not free.",
        call = call
      )
    }
    if (space_free$x) {
      cli::cli_warn(c(
        "{.field x} cannot have free space if axes are independent.",
        i = "Overriding {.arg space} for {.field x} to {.val FALSE}."
      ), call = call)
      space_free$x <- FALSE
    }
    if (!axis_labels$x) {
      cli::cli_warn(c(
        "x-axes must be labelled if they are independent.",
        i = "Overriding {.arg axis.labels} for {.field x} to {.val TRUE}."
      ), call = call)
      axis_labels$x <- TRUE
    }
    axes$x <- TRUE
  }
  if (independent$y) {
    if (!free$y) {
      cli::cli_abort(
        "{.field y} cannot be independent if scales are not free.",
        call = call
      )
    }
    if (space_free$y) {
      cli::cli_warn(c(
        "{.field y} cannot have free space if axes are independent.",
        i = "Overriding {.arg space} for {.field y} to {.val FALSE}."
      ), call = call)
      space_free$y <- FALSE
    }
    if (!axis_labels$y) {
      cli::cli_warn(c(
        "y-axes must be labelled if they are independent.",
        i = "Overriding {.arg axis.labels} for {.field y} to {.val TRUE}."
      ), call = call)
      axis_labels$y <- TRUE
    }
    axes$y <- TRUE
  }
  list(independent = independent,
       free = free,
       space_free = space_free,
       draw_axes = axes,
       axis_labels = axis_labels)
}

purge_guide_labels <- function(guide) {
  if (is.zero(guide)) {
    return(guide)
  }

  is_axis <- which(names(guide$children) == "axis")
  axis <- guide$children[[is_axis]]

  dim <- dim(axis)
  is_label <- vapply(axis$grobs, inherits, logical(1),
                     what = c("titleGrob", "richtext_grob", "zeroGrob"))

  axis$layout <- axis$layout[!is_label, , drop = FALSE]
  axis$grobs <- axis$grobs[!is_label]
  axis <- gtable_trim(axis)

  guide$children[[is_axis]] <- axis
  guide$width  <- guide$vp$width  <- sum(axis$widths)
  guide$height <- guide$vp$height <- sum(axis$heights)
  guide
}

.match_facet_arg <- function(value, options, x = 2, y = 3, both = 4, neither = 1,
                             nm = deparse(substitute(value)), call = caller_env()) {
  if (is.logical(value) && length(value) == 1 && !is.na(value)) {
    if (value) {
      value <- options[both]
    } else {
      value <- options[neither]
    }
  } else {
    value <- rlang::arg_match0(value, options, arg_nm = nm, error_call = call)
  }
  list(
    x = any(value %in% options[c(x, both)]),
    y = any(value %in% options[c(y, both)])
  )
}

.measure_axes <- function(axes) {
  top    <- unit(apply(axes$top,    1, max_height, value_only = TRUE), "cm")
  bottom <- unit(apply(axes$bottom, 1, max_height, value_only = TRUE), "cm")
  left   <- unit(apply(axes$left,   2, max_width,  value_only = TRUE), "cm")
  right  <- unit(apply(axes$right,  2, max_width,  value_only = TRUE), "cm")
  list(top = top, bottom = bottom, left = left, right = right)
}

seam_table <- function(table, grobs = NULL, side, shift = 1, name, z = 1,
                       clip = "off", spacing = NULL) {
  if (is.null(grobs)) {
    return(table)
  }
  panel_col <- panel_cols(table)
  panel_row <- panel_rows(table)
  row <- switch(
    side,
    bottom = max(panel_row$b) + shift - 1L,
    top    = min(panel_row$t) - shift,
    panel_row$t
  )
  col <- switch(
    side,
    right = max(panel_col$r) + shift - 1L,
    left  = min(panel_col$l) - shift,
    panel_col$l
  )
  if (!is.null(spacing)) {
    table <- switch(
      side,
      bottom = , top = gtable_add_rows(table, spacing, row),
      left = , right = gtable_add_cols(table, spacing, col)
    )
    row <- row + as.numeric(side == "bottom")
    col <- col + as.numeric(side == "right")
  }
  table <- switch(
    side,
    bottom = , top = gtable_add_rows(table, max_height(grobs), row),
    left = , right = gtable_add_cols(table, max_width(grobs), col)
  )
  name <- paste(name, seq_along(grobs), sep = "-")
  row <- row + as.numeric(side %in% c("top", "bottom"))
  col <- col + as.numeric(side %in% c("left", "right"))
  gtable_add_grob(
    table, grobs,
    t = row, l = col, name = name, z = z, clip = clip
  )
}

snap_axes <- function(table) {
  layout <- table$layout
  empty <- vapply(table$grobs, is.zero, logical(1))

  panels <- layout[!empty & startsWith(layout$name, "panel"), ]

  rows <- sort(unique(panels$t))
  cols <- sort(unique(panels$l))

  # Figure out extent of each row/column
  t <- vapply(split(panels$t, panels$l), min, numeric(1))[as.character(cols)]
  b <- vapply(split(panels$b, panels$l), max, numeric(1))[as.character(cols)]
  l <- vapply(split(panels$l, panels$t), min, numeric(1))[as.character(rows)]
  r <- vapply(split(panels$r, panels$t), max, numeric(1))[as.character(rows)]

  # Handle bottom axes
  idx <- startsWith(layout$name, "axis-b")
  for (col in cols) {
    layout[idx & layout$l == col, c("t", "b")] <- b[as.character(col)] + 1
  }

  idx <- startsWith(layout$name, "axis-t")
  for (col in cols) {
    layout[idx & layout$l == col, c("t", "b")] <- t[as.character(col)] - 1
  }

  idx <- startsWith(layout$name, "axis-l")
  for (row in rows) {
    layout[idx & layout$t == row, c("l", "r")] <- l[as.character(row)] - 1
  }

  idx <- startsWith(layout$name, "axis-r")
  for (row in rows) {
    layout[idx & layout$t == row, c("l", "r")] <- r[as.character(row)] + 1
  }

  table$layout <- layout
  table
}
