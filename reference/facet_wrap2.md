# Extended wrapped facets

This function behaves like
[`ggplot2::facet_wrap()`](https://ggplot2.tidyverse.org/reference/facet_wrap.html),
but has a few extra options on axis drawing when scales are fixed.

## Usage

``` r
facet_wrap2(
  facets,
  nrow = NULL,
  ncol = NULL,
  scales = "fixed",
  axes = "margins",
  remove_labels = "none",
  shrink = TRUE,
  labeller = "label_value",
  as.table = TRUE,
  drop = TRUE,
  dir = "h",
  strip.position = "top",
  trim_blank = TRUE,
  strip = "vanilla"
)
```

## Arguments

- facets:

  A set of variables or expressions quoted by
  [`vars()`](https://ggplot2.tidyverse.org/reference/vars.html) and
  defining faceting groups on the rows or columns dimension. The
  variables can be named (the names are passed to `labeller`).

  For compatibility with the classic interface, can also be a formula or
  character vector. Use either a one sided formula, `~a + b`, or a
  character vector, `c("a", "b")`.

- nrow, ncol:

  Number of rows and columns.

- scales:

  A `character(1)` or `logical(1)` whether scales are shared across
  facets or allowed to vary. One of the following:

  `"fixed"` or `FALSE`

  :   Scales are shared across all facets (default).

  `"free_x"`

  :   x-scales are allowed to vary.

  `"free_y"`

  :   y-scales are allowed to vary.

  `"free"` or `TRUE`

  :   Both scales can vary

- axes:

  A `character(1)` or `logical(1)` where axes should be drawn. One of
  the following:

  `"margins"` or `FALSE`

  :   Only draw axes at the outer margins (default).

  `"x"`

  :   Draw axes at the outer margins and all inner x-axes too.

  `"y"`

  :   Draw axes at the outer margins and all inner y-axes too.

  `"all"` or `TRUE`

  :   Draw the axes for every panel.

- remove_labels:

  A `character(1)` or `logical(1)` determining whether axis text is
  displayed at inner panels. One of the following:

  `"none"` or `FALSE`

  :   Display axis text at all axes (default).

  `"x"`

  :   Display axis text at outer margins and all inner y-axes.

  `"y"`

  :   Display axis text at outer margins and all inner x-axes.

  `"all"` or `TRUE`

  :   Only display axis text at the outer margins.

- shrink:

  If `TRUE`, will shrink scales to fit output of statistics, not raw
  data. If `FALSE`, will be range of raw data before statistical
  summary.

- labeller:

  A function that takes one data frame of labels and returns a list or
  data frame of character vectors. Each input column corresponds to one
  factor. Thus there will be more than one with `vars(cyl, am)`. Each
  output column gets displayed as one separate line in the strip label.
  This function should inherit from the "labeller" S3 class for
  compatibility with
  [`labeller()`](https://ggplot2.tidyverse.org/reference/labeller.html).
  You can use different labeling functions for different kind of labels,
  for example use
  [`label_parsed()`](https://ggplot2.tidyverse.org/reference/labellers.html)
  for formatting facet labels.
  [`label_value()`](https://ggplot2.tidyverse.org/reference/labellers.html)
  is used by default, check it for more details and pointers to other
  options.

- as.table:

  **\[superseded\]** The `as.table` argument is now absorbed into the
  `dir` argument via the two letter options. If `TRUE`, the facets are
  laid out like a table with highest values at the bottom-right. If
  `FALSE`, the facets are laid out like a plot with the highest value at
  the top-right.

- drop:

  If `TRUE`, the default, all factor levels not used in the data will
  automatically be dropped. If `FALSE`, all factor levels will be shown,
  regardless of whether or not they appear in the data.

- dir:

  Direction: either `"h"` for horizontal, the default, or `"v"`, for
  vertical. When `"h"` or `"v"` will be combined with `as.table` to set
  final layout. Alternatively, a combination of `"t"` (top) or `"b"`
  (bottom) with `"l"` (left) or `"r"` (right) to set a layout directly.
  These two letters give the starting position and the first letter
  gives the growing direction. For example `"rt"` will place the first
  panel in the top-right and starts filling in panels right-to-left.

- strip.position:

  By default, the labels are displayed on the top of the plot. Using
  `strip.position` it is possible to place the labels on either of the
  four sides by setting
  `strip.position = c("top", "bottom", "left", "right")`

- trim_blank:

  A `logical(1)`. When `TRUE` (default), does not draw rows and columns
  containing no panels. When `FALSE`, the `nrow` and `ncol` arguments
  are taken literally, even when there are more than needed to fit all
  panels.

- strip:

  A strip specification as one of the following:

  - An object inheriting from `<Strip>`, such as an object created with
    [`strip_vanilla()`](https://teunbrand.github.io/ggh4x/reference/strip_vanilla.md).

  - A strip function, i.e. `strip_vanilla`.

  - A string giving such function without the `strip_`-prefix, i.e.
    `"vanilla"`.

## Value

A `Facet` ggproto object that can be added to a plot.

## See also

Other facetting functions:
[`facet_grid2()`](https://teunbrand.github.io/ggh4x/reference/facet_grid2.md),
[`facet_manual()`](https://teunbrand.github.io/ggh4x/reference/facet_manual.md),
[`facet_nested()`](https://teunbrand.github.io/ggh4x/reference/facet_nested.md),
[`facet_nested_wrap()`](https://teunbrand.github.io/ggh4x/reference/facet_nested_wrap.md)

## Examples

``` r
p <- ggplot(mpg, aes(displ, hwy)) + geom_point()

# Repeat all axes for every facet
p + facet_wrap2(vars(class), axes = "all")


# Repeat only y-axes
p + facet_wrap2(vars(class), axes = "y")


# Repeat axes without labels
p + facet_wrap2(vars(class), axes = "all", remove_labels = "all")


# Repeat axes without x-axis labels
p + facet_wrap2(vars(class), axes = "all", remove_labels = "x")
```
