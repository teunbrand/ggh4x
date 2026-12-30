# Center limits

This a function factory that allows the centering of scales around a
certain value while still including all values. Convenient for centering
log2 fold change limits around zero.

## Usage

``` r
center_limits(around = 0)
```

## Arguments

- around:

  A `numeric` of length 1 indicating around which value to center the
  limits.

## Value

A `function` that takes limits and returns expanded limits centered at
the `around` argument.

## Examples

``` r
center_limits(5)(c(3,8))
#> [1] 2 8

g <- ggplot(iris,
            aes(Sepal.Width, Sepal.Length,
                colour = log2(Petal.Width / Petal.Length))) +
  geom_point() +
  scale_colour_gradient2(limits = center_limits())
```
