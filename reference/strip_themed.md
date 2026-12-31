# Strip with themed boxes and texts

A style of strips with individually themed strips.

## Usage

``` r
strip_themed(
  clip = NULL,
  size = "constant",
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

- text_x, text_y:

  A [`list()`](https://rdrr.io/r/base/list.html) with
  [`element_text()`](https://ggplot2.tidyverse.org/reference/element.html)
  elements. See details.

- background_x, background_y:

  A [`list()`](https://rdrr.io/r/base/list.html) with
  [`element_rect()`](https://ggplot2.tidyverse.org/reference/element.html)
  elements. See details.

- by_layer_x, by_layer_y:

  A `logical(1)` that when `TRUE`, maps the different elements to
  different layers of the strip. When `FALSE`, maps the different
  elements to individual strips, possibly repeating the elements to
  match the number of strips through
  [`rep_len()`](https://rdrr.io/r/base/rep.html).

## Value

A `StripThemed` ggproto object that can be given as an argument to
facets in ggh4x.

## Details

With respect to the `text_*` and `background_*` arguments, they can be a
list with (a mix of) the following objects:

- `NULL` indicates that the global plot theme applies.

- [`element_blank()`](https://ggplot2.tidyverse.org/reference/element.html)
  omits drawing the background or text.

- An `element` class object inheriting from the `element_text` or
  `element_rect` classes.

For constructing homogeneous lists of elements, the
[`elem_list_text()`](https://teunbrand.github.io/ggh4x/reference/distribute_args.md)
and
[`elem_list_rect()`](https://teunbrand.github.io/ggh4x/reference/distribute_args.md)
are provided for convenience.

## See also

Other strips:
[`strip_nested()`](https://teunbrand.github.io/ggh4x/reference/strip_nested.md),
[`strip_split()`](https://teunbrand.github.io/ggh4x/reference/strip_split.md),
[`strip_tag()`](https://teunbrand.github.io/ggh4x/reference/strip_tag.md),
[`strip_vanilla()`](https://teunbrand.github.io/ggh4x/reference/strip_vanilla.md)

## Examples

``` r
# Some simple plot
p <- ggplot(mpg, aes(displ, hwy)) +
  geom_point()

# Set some theming options, we can use `element_blank()`
backgrounds <- list(element_blank(), element_rect(fill = "dodgerblue"))
# Or we could use `NULL` to use the global theme
texts <- list(element_text(colour = "red"), NULL, element_text(face = "bold"))

# Elements are repeated until the fit the number of facets
p + facet_wrap2(
  vars(drv, year),
  strip = strip_themed(
    background_x = backgrounds,
    text_x = texts
  )
)


# Except when applied to each layer instead of every strip
p + facet_wrap2(
  vars(drv, year),
  strip = strip_themed(
    background_x = backgrounds,
    text_x = texts,
    by_layer_x = TRUE
  )
)


# To conveniently distribute arguments over a list of the same elements,
# you can use the following wrappers:
p + facet_wrap2(
  vars(drv, year),
  strip = strip_themed(
    text_x = elem_list_text(colour = c("blue", "red")),
    background_x = elem_list_rect(fill = c("white", "grey80")),
    by_layer_x = TRUE
  )
)
```
