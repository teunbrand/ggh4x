# Default strips

Strips with the style of vanilla ggplot2.

## Usage

``` r
strip_vanilla(clip = NULL, size = "constant")
```

## Arguments

- clip:

  A `character(1)` that controls whether text labels are clipped to the
  background boxes. Can be either `"inherit"`, `"on"` or `"off"`. `NULL`
  (default) will lookup the theme's `strip.clip` setting.

- size:

  A `character(1)` stating that the strip margins in different layers
  remain `"constant"` or are `"variable"`.

## Value

A `Strip` ggproto object that can be used ggh4x facets.

## See also

Other strips:
[`strip_nested()`](https://teunbrand.github.io/ggh4x/reference/strip_nested.md),
[`strip_split()`](https://teunbrand.github.io/ggh4x/reference/strip_split.md),
[`strip_tag()`](https://teunbrand.github.io/ggh4x/reference/strip_tag.md),
[`strip_themed()`](https://teunbrand.github.io/ggh4x/reference/strip_themed.md)

## Examples

``` r
# Some dummy data with a long string
df <- data.frame(
  short = "X",
  long  = "A very long string that takes up a lot of space",
  value = 1
)
# Simple plot
p <- ggplot(df, aes(value, value)) +
  geom_point() +
  theme(strip.text.y.right = element_text(angle = 0))

# Short titles take up as much space as long titles
p + facet_grid2(
  vars(short, long),
  strip = strip_vanilla(size = "constant")
)


# Short titles take up less space
p + facet_grid2(
  vars(short, long),
  strip = strip_vanilla(size = "variable")
)
```
