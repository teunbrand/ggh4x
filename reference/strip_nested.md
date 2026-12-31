# Nested strips

This strip style groups strips on the same layer that share a label. It
is the default strip for
[`facet_nested()`](https://teunbrand.github.io/ggh4x/reference/facet_nested.md)
and
[`facet_nested_wrap()`](https://teunbrand.github.io/ggh4x/reference/facet_nested_wrap.md).

## Usage

``` r
strip_nested(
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
)
```

## Arguments

- clip:

  A `character(1)` that controls whether text labels are clipped to the
  background boxes. Can be either `"inherit"`, `"on"` or `"off"`. `NULL`
  (default) will lookup the theme's `strip.clip` setting.

- size:

  A `character(1)` stating that the strip margins in different layers
  remain `"constant"` or are `"variable"`.

- bleed:

  A `logical(1)` indicating whether merging of lower-layer variables is
  allowed when the higher-layer variables are separate. See details.

- stretch:

  A `logical(1)` indicating whether missing labels (empty strings or
  `"NA"` labels) mark additional area for higher-layer strips to stretch
  into. Lower-layer strips do not stretch into area of higher level
  strips. See details.

- text_x, text_y:

  A [`list()`](https://rdrr.io/r/base/list.html) with
  [`element_text()`](https://ggplot2.tidyverse.org/reference/element.html)
  elements. See the details section in
  [`strip_themed()`](https://teunbrand.github.io/ggh4x/reference/strip_themed.md).

- background_x, background_y:

  A [`list()`](https://rdrr.io/r/base/list.html) with
  [`element_rect()`](https://ggplot2.tidyverse.org/reference/element.html)
  elements. See the details section in
  [`strip_themed()`](https://teunbrand.github.io/ggh4x/reference/strip_themed.md).

- by_layer_x, by_layer_y:

  A `logical(1)` that when `TRUE`, maps the different elements to
  different layers of the strip. When `FALSE`, maps the different
  elements to individual strips, possibly repeating the elements to
  match the number of strips through
  [`rep_len()`](https://rdrr.io/r/base/rep.html).

## Value

A `StripNested` ggproto object that can be given as an argument to
facets in ggh4x.

## Details

The display order is always such that the outermost variable is placed
the furthest away from the panels. Strips are automatically grouped when
they span a nested variable.

The `bleed` argument controls whether lower-layer strips are allowed to
be merged when higher-layer strips are different, i.e. they can bleed
over hierarchies. Suppose the
[`strip_vanilla()`](https://teunbrand.github.io/ggh4x/reference/strip_vanilla.md)
behaviour would be the following for strips:

`[_1_][_2_][_2_]`  
`[_3_][_3_][_4_]`

In such case, the default `bleed = FALSE` argument would result in the
following:

`[_1_][___2____]`  
`[_3_][_3_][_4_]`

Whereas `bleed = TRUE` would allow the following:

`[_1_][___2____]`  
`[___3____][_4_]`

The `stretch` argument determines what happens with missing labels that
get `"NA"` due to factor levels or empty labels `""` due to missing
variables in layer-level data. For example a strip with
`stretch = FALSE` (default) can render like so:

`[___1____][_2__][_NA_]`  
`[_3_][_4_][_NA_][_5__]`

The strip changes to the following with `stretch = TRUE`, where `2*` is
stretching space for the `2` label.

`[___1____][_2__][_NA_]`  
`[_3_][_4_][_2*_][_5__]`

## See also

Other strips:
[`strip_split()`](https://teunbrand.github.io/ggh4x/reference/strip_split.md),
[`strip_tag()`](https://teunbrand.github.io/ggh4x/reference/strip_tag.md),
[`strip_themed()`](https://teunbrand.github.io/ggh4x/reference/strip_themed.md),
[`strip_vanilla()`](https://teunbrand.github.io/ggh4x/reference/strip_vanilla.md)

## Examples

``` r
# A standard plot
p <- ggplot(mpg, aes(displ, hwy)) +
  geom_point()

# Combine the strips
p + facet_wrap2(vars(cyl, drv), strip = strip_nested())


# The facet_nested and facet_nested_wrap functions have nested strips
# automatically
p + facet_nested_wrap(vars(cyl, drv))


# Changing the bleed argument merges the "f" labels in the top-right
p + facet_wrap2(vars(cyl, drv), strip = strip_nested(bleed = TRUE))
```
