
strip_layout <- function(p) {
  data <- ggplot_build(p)
  plot <- data$plot
  layout <- data$layout
  data <- data$data
  theme <- ggplot2:::plot_theme(plot)

  geom_grobs <- Map(function(l, d) { l$draw_geom(d, layout) },
                    plot$layers, data)


  facet <- layout$render(geom_grobs, data, theme, plot$labels)
  layout <- facet$layout
  strip_layout <- layout[grepl("^strip", layout$name), 1:4]
  as.list(strip_layout)
}

p <- ggplot(mtcars, aes(disp, drat)) + geom_point()

test_that("facet_wrap2() builds correct output", {
  wrap <- p + facet_wrap2(~cyl, axes = "all", remove_labels = "y")

  wrap_expected <- list(
    t = c(3, 3, 3),
    l = c(3, 7, 11),
    b = c(3, 3, 3),
    r = c(3, 7, 11)
  )

  expect_equal(strip_layout(wrap), wrap_expected)
})

grab_axis <- function(gt, where = "b") {
  gt$grobs[grepl(paste0("^axis-", where), gt$layout$name)]
}

nchildren <- function(gt, where) {
  axis <- grab_axis(gt, where)
  vapply(axis, function(x){
    if (!length(x$children)) {
      return(0L)
    }
    x <- x$children
    x <- x[names(x) == "axis"][[1]]
    length(x$grobs)
  }, integer(1))
}

test_that("facet_wrap2() can some repeat axes", {
  case <- p + facet_wrap2(am ~ cyl, axes = "x", dir = "v", ncol = 2)
  ctrl <- p + facet_wrap2(am ~ cyl, axes = "margins", dir = "v", ncol = 2)

  case <- ggplotGrob(case)
  ctrl <- ggplotGrob(ctrl)

  case <- grab_axis(case, "b")
  ctrl <- grab_axis(ctrl, "b")

  case <- vapply(case, is.zero, logical(1))
  ctrl <- vapply(ctrl, is.zero, logical(1))

  expect_equal(sum(case), 0L)
  expect_equal(sum(ctrl), 4L)
})

test_that("facet_wrap2 respects aspect ratio", {
  case_null <- p + facet_wrap2(~ vs)
  case_asp  <- case_null + theme(aspect.ratio = 2)

  case_null <- ggplotGrob(case_null)
  case_asp  <- ggplotGrob(case_asp)

  panel_col <- panel_cols(case_null)$l
  panel_row <- panel_rows(case_null)$t

  expect_equal(as.character(case_null$widths[panel_col]), c("1null", "1null"))
  expect_equal(as.character(case_asp$widths[panel_col]),  c("1null", "1null"))

  expect_equal(as.character(case_null$heights[panel_row]), "1null")
  expect_equal(as.character(case_asp$heights[panel_row]),  "2null")

  expect_false(case_null$respect)
  expect_true(case_asp$respect)
})

test_that("axes follow their panels in every wrap direction", {
  d <- data.frame(group = rep(1:4, each = 2), x = c(0, 1, 0, 2, 0, 3, 0, 4))
  p <- ggplot(d, aes(x, x)) + geom_point() +
    scale_x_continuous(expand = c(0, 0), breaks = max) +
    scale_y_continuous(expand = c(0, 0), breaks = max)

  axis_label <- function(axis) {
    grobs <- axis$children$axis$grobs
    title <- Filter(function(g) inherits(g, "titleGrob"), grobs)
    as.numeric(title[[1]]$children[[1]]$label)
  }

  for (dir in c("lt", "rt", "lb", "rb", "tl", "bl", "tr", "br")) {
    g <- ggplotGrob(p + facet_wrap2(~group, ncol = 2, dir = dir, scales = "free"))
    z <- g$layout
    panel <- z[startsWith(z$name, "panel-"), ]
    bottom <- which(startsWith(z$name, "axis-b-"))
    left <- which(startsWith(z$name, "axis-l-"))
    cells <- paste(panel$t, panel$l)
    x <- match(cells, paste(z$t[bottom] - 1L, z$l[bottom]))
    y <- match(cells, paste(z$t[left], z$l[left] + 1L))
    expect_equal(vapply(g$grobs[bottom[x]], axis_label, numeric(1)), 1:4)
    expect_equal(vapply(g$grobs[left[y]], axis_label, numeric(1)), 1:4)
  }
})

test_that("free space follows scale ranges in physical panel order", {
  data <- data.frame(
    group = rep(1:3, each = 2),
    x = c(0, 1, 0, 2, 0, 4), y = c(0, 3, 0, 5, 0, 2)
  )
  p <- ggplot(data, aes(x, y)) + geom_point() +
    scale_x_continuous(expand = c(0, 0)) +
    scale_y_continuous(expand = c(0, 0))

  for (wrap in list(facet_wrap2, facet_nested_wrap)) {
    x <- ggplotGrob(p + wrap(~group, scales = "free_x", space = "free_x",
                             dir = "rt"))
    y <- ggplotGrob(p + wrap(~group, scales = "free_y", space = "free_y",
                             dir = "bl"))
    expect_equal(nrow(panel_rows(x)), 1L)
    expect_equal(nrow(panel_cols(y)), 1L)
    expect_equal(as.numeric(x$widths[sort(panel_cols(x)$l)]), c(4, 2, 1))
    expect_equal(as.numeric(y$heights[sort(panel_rows(y)$t)]), c(2, 5, 3))
  }
})

test_that("facet_wrap2 applies the ggplot2 free space constraints", {
  expect_warning(facet_wrap2(~cyl, nrow = 2, space = "free_x"), "nrow")
  expect_warning(facet_wrap2(~cyl, ncol = 2, space = "free_y"), "ncol")
  fixed <- p + facet_wrap2(~cyl, space = "free_y") + theme(aspect.ratio = 1)
  expect_error(ggplotGrob(fixed), "fixed aspect ratio")

  for (space in c("free_x", "free_y")) {
    fixed <- p + coord_fixed() + facet_wrap2(~cyl, space = space)
    table <- ggplotGrob(fixed)
    width <- as.numeric(table$widths[panel_cols(table)$l[1]])
    height <- as.numeric(table$heights[panel_rows(table)$t[1]])
    ratio <- diff(range(mtcars$drat)) / diff(range(mtcars$disp))
    expect_equal(height / width, ratio)
  }
})

test_that("facet_wrap2() can remove some labels", {
  case1 <- p + facet_wrap2(am~cyl, axes = "all", remove_labels = "y")
  case2 <- p + facet_wrap2(am~cyl, axes = "all", remove_labels = "x")
  ctrl1 <- p + facet_wrap2(am~cyl, axes = "margins")
  ctrl2 <- p + facet_wrap2(am~cyl, axes = "all", remove_labels = "none")

  # Convert to gtables
  case1 <- ggplotGrob(case1)
  case2 <- ggplotGrob(case2)
  ctrl1 <- ggplotGrob(ctrl1)
  ctrl2 <- ggplotGrob(ctrl2)

  # Compare x-axis
  if (!new_guide_system) {
    expect_equal(nchildren(case1, "b"), rep(2L, 6))
    expect_equal(nchildren(case2, "b"), c(2L, 2L, 2L, 1L, 1L, 1L))
    expect_equal(nchildren(ctrl1, "b"), c(2L, 2L, 2L, 0L, 0L, 0L))
    expect_equal(nchildren(ctrl2, "b"), rep(2L, 6))
  } else {
    expect_equal(nchildren(case1, "b"), rep(3L, 6))
    expect_equal(nchildren(case2, "b"), c(3L, 3L, 3L, 1L, 1L, 1L))
    expect_equal(nchildren(ctrl1, "b"), c(3L, 3L, 3L, 0L, 0L, 0L))
    expect_equal(nchildren(ctrl2, "b"), rep(3L, 6))
  }

  # Compare y-axis
  if (!new_guide_system) {
    expect_equal(nchildren(case1, "l"), c(1L, 1L, 1L, 1L, 2L, 2L))
    expect_equal(nchildren(case2, "l"), rep(2L, 6))
    expect_equal(nchildren(ctrl1, "l"), c(0L, 0L, 0L, 0L, 2L, 2L))
    expect_equal(nchildren(ctrl2, "l"), rep(2L, 6))
  } else {
    expect_equal(nchildren(case1, "l"), c(1L, 1L, 1L, 1L, 3L, 3L))
    expect_equal(nchildren(case2, "l"), rep(3L, 6))
    expect_equal(nchildren(ctrl1, "l"), c(0L, 0L, 0L, 0L, 3L, 3L))
    expect_equal(nchildren(ctrl2, "l"), rep(3L, 6))
  }
})
