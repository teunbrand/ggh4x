# Rolling Kernel

A rolling kernel moves along one of the axes and assigns weights to
datapoints depending on the distance to the kernel's location. It then
calculates a weighted average on the y-values of the datapoints,
creating a trendline. In contrast to (weighted) rolling averages, the
interval between datapoints do not need to be constant.

## Usage

``` r
stat_rollingkernel(
  mapping = NULL,
  data = NULL,
  geom = "line",
  position = "identity",
  ...,
  bw = "nrd",
  kernel = "gaussian",
  n = 256,
  expand = 0.1,
  na.rm = FALSE,
  orientation = "x",
  show.legend = NA,
  inherit.aes = TRUE
)
```

## Arguments

- mapping:

  Set of aesthetic mappings created by
  [`aes()`](https://ggplot2.tidyverse.org/reference/aes.html). If
  specified and `inherit.aes = TRUE` (the default), it is combined with
  the default mapping at the top level of the plot. You must supply
  `mapping` if there is no plot mapping.

- data:

  The data to be displayed in this layer. There are three options:

  If `NULL`, the default, the data is inherited from the plot data as
  specified in the call to
  [`ggplot()`](https://ggplot2.tidyverse.org/reference/ggplot.html).

  A `data.frame`, or other object, will override the plot data. All
  objects will be fortified to produce a data frame. See
  [`fortify()`](https://ggplot2.tidyverse.org/reference/fortify.html)
  for which variables will be created.

  A `function` will be called with a single argument, the plot data. The
  return value must be a `data.frame`, and will be used as the layer
  data. A `function` can be created from a `formula` (e.g.
  `~ head(.x, 10)`).

- geom:

  Use to override the default geom (`"line"`).

- position:

  A position adjustment to use on the data for this layer. This can be
  used in various ways, including to prevent overplotting and improving
  the display. The `position` argument accepts the following:

  - The result of calling a position function, such as
    [`position_jitter()`](https://ggplot2.tidyverse.org/reference/position_jitter.html).
    This method allows for passing extra arguments to the position.

  - A string naming the position adjustment. To give the position as a
    string, strip the function name of the `position_` prefix. For
    example, to use
    [`position_jitter()`](https://ggplot2.tidyverse.org/reference/position_jitter.html),
    give the position as `"jitter"`.

  - For more information and other ways to specify the position, see the
    [layer
    position](https://ggplot2.tidyverse.org/reference/layer_positions.html)
    documentation.

- ...:

  Other arguments passed on to
  [`layer()`](https://ggplot2.tidyverse.org/reference/layer.html)'s
  `params` argument. These arguments broadly fall into one of 4
  categories below. Notably, further arguments to the `position`
  argument, or aesthetics that are required can *not* be passed through
  `...`. Unknown arguments that are not part of the 4 categories below
  are ignored.

  - Static aesthetics that are not mapped to a scale, but are at a fixed
    value and apply to the layer as a whole. For example,
    `colour = "red"` or `linewidth = 3`. The geom's documentation has an
    **Aesthetics** section that lists the available options. The
    'required' aesthetics cannot be passed on to the `params`. Please
    note that while passing unmapped aesthetics as vectors is
    technically possible, the order and required length is not
    guaranteed to be parallel to the input data.

  - When constructing a layer using a `stat_*()` function, the `...`
    argument can be used to pass on parameters to the `geom` part of the
    layer. An example of this is
    `stat_density(geom = "area", outline.type = "both")`. The geom's
    documentation lists which parameters it can accept.

  - Inversely, when constructing a layer using a `geom_*()` function,
    the `...` argument can be used to pass on parameters to the `stat`
    part of the layer. An example of this is
    `geom_area(stat = "density", adjust = 0.5)`. The stat's
    documentation lists which parameters it can accept.

  - The `key_glyph` argument of
    [`layer()`](https://ggplot2.tidyverse.org/reference/layer.html) may
    also be passed on through `...`. This can be one of the functions
    described as [key
    glyphs](https://ggplot2.tidyverse.org/reference/draw_key.html), to
    change the display of the layer in the legend.

- bw:

  A bandwidth, which can be one of the following:

  - A `numeric` of length one indicating a measure of kernel width, in
    data units.

  - A `rel` object of length one constructed for setting a bandwidth
    relative to the group data range. Can be constructed with the
    [`rel()`](https://ggplot2.tidyverse.org/reference/element.html)
    function.

  - A `character` of length one, naming one of the functions documented
    in [`bw.nrd()`](https://rdrr.io/r/stats/bandwidth.html).

- kernel:

  One of the following:

  - A `function` that takes a vector of distances as first argument, a
    numeric bandwidth as second argument and returns relative weights.

  - A `character` of length one that can take one of the following
    values:

    `"gaussian"` or `"norm"`

    :   A kernel that follows a normal distribution with 0 mean and
        bandwidth as standard deviation.

    `"mean"` or `"unif"`

    :   A kernel that follows a uniform distribution with \\bandwidth \*
        -0.5\\ and \\bandwidth \* 0.5\\ as minimum and maximum. This is
        similar to a simple, unweighted moving average.

    `"cauchy"`

    :   A kernel that follows a Cauchy distribution with 0 as location
        and bandwidth as scale parameters. The Cauchy distribution has
        fatter tails than the normal distribution.

- n:

  An `integer` of length one: how many points to return per group.

- expand:

  A `numeric` of length one: how much to expand the range for which the
  rolling kernel is calculated beyond the most extreme datapoints.

- na.rm:

  If `FALSE`, the default, missing values are removed with a warning. If
  `TRUE`, missing values are silently removed.

- orientation:

  A `character` of length one, either `"x"` (default) or `"y"`, setting
  the axis along which the rolling should occur.

- show.legend:

  logical. Should this layer be included in the legends? `NA`, the
  default, includes if any aesthetics are mapped. `FALSE` never
  includes, and `TRUE` always includes. It can also be a named logical
  vector to finely select the aesthetics to display. To include legend
  keys for all levels, even when no data exists, use `TRUE`. If `NA`,
  all levels are shown in legend, but unobserved levels are omitted.

- inherit.aes:

  If `FALSE`, overrides the default aesthetics, rather than combining
  with them. This is most useful for helper functions that define both
  data and aesthetics and shouldn't inherit behaviour from the default
  plot specification, e.g.
  [`annotation_borders()`](https://ggplot2.tidyverse.org/reference/annotation_borders.html).

## Value

A *Layer* ggproto object.

## Aesthetics

`stat_rollingkernel()` understands the following aesthetics (required
aesthetics are in bold)

- **x**

- **y**

- group

## Computed variables

- `x`:

  A sequence of ordered x positions.

- `y`:

  The weighted value of the rolling kernel.

- `weight`:

  The sum of weight strengths at a position.

- `scaled`:

  The fraction of weight strengths at a position. This is the same as
  `weight / sum(weight)` by group.

## Examples

``` r
ggplot(mpg, aes(displ, hwy, colour = class)) +
  geom_point() +
  stat_rollingkernel()


# The (scaled) weights can be used to emphasise data-dense areas
ggplot(mpg, aes(displ, hwy, colour = class)) +
  geom_point() +
  stat_rollingkernel(aes(alpha = after_stat(scaled)))
```
