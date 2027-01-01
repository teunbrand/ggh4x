# Changelog

## ggh4x (development version)

- `facet_grid2(empty_panels)` replaces the now deprecated
  `facet_grid2(render_empty)`. In particular `empty_panels = "snap"` is
  a new option to move the axes along with disappearing panels
  ([\#205](https://github.com/teunbrand/ggh4x/issues/205)).
- [`facet_wrap2()`](https://teunbrand.github.io/ggh4x/reference/facet_wrap2.md),
  [`facet_grid2()`](https://teunbrand.github.io/ggh4x/reference/facet_grid2.md)
  and their children are now more aligned with ggplot2
  ([\#204](https://github.com/teunbrand/ggh4x/issues/204)).
  - The `remove_labels` argument is reworked as `axis.labels`.
  - The `axis` argument options are now the same.
  - Wrap layouts now get invisible panels, which allows patchwork to
    better align `trim_blank = FALSE` plots (patchwork#442,
    [\#202](https://github.com/teunbrand/ggh4x/issues/202)).
  - The `dir` argument logic is delegated to ggplot2’s innards.
  - The `facet_wrap2(space)` argument is ported.
- [`facet_manual()`](https://teunbrand.github.io/ggh4x/reference/facet_manual.md)
  and
  [`facet_nested()`](https://teunbrand.github.io/ggh4x/reference/facet_nested.md)
  now treat `layer(layout)` settings similar to
  [`facet_wrap()`](https://ggplot2.tidyverse.org/reference/facet_wrap.html)
  and
  [`facet_grid()`](https://ggplot2.tidyverse.org/reference/facet_grid.html)
  respectively.
- [`facet_manual()`](https://teunbrand.github.io/ggh4x/reference/facet_manual.md)
  now works when the theme leaves `strip.placement` unset, as in
  [`theme_void()`](https://ggplot2.tidyverse.org/reference/ggtheme.html)
  ([\#217](https://github.com/teunbrand/ggh4x/issues/217)).
- Incorporated
  [`from_theme()`](https://ggplot2.tidyverse.org/reference/aes_eval.html)
  in many default aesthetics, allow the new layer defaults to be
  controlled from the theme
  ([\#210](https://github.com/teunbrand/ggh4x/issues/210))
- Most strips now have `clip = NULL` defaults that inherit from the
  theme ([\#212](https://github.com/teunbrand/ggh4x/issues/212)).
- New
  [`save_plot()`](https://teunbrand.github.io/ggh4x/reference/save_plot.md)
  function that wraps
  [`ggsave()`](https://ggplot2.tidyverse.org/reference/ggsave.html) but
  automatically defaults its size to innate dimensions set by
  [`force_panelsizes()`](https://teunbrand.github.io/ggh4x/reference/force_panelsizes.md)
  or the new `theme(panel.widths, panel.heights)` settings
  ([\#187](https://github.com/teunbrand/ggh4x/issues/187)).
- [`weave_factors()`](https://teunbrand.github.io/ggh4x/reference/weave_factors.md)
  keeps factor codes integer when replacing missing values and reuses
  existing empty levels
  ([\#223](https://github.com/teunbrand/ggh4x/issues/223)).
- New argument `strip_nested(stretch)` to control stretching of
  non-missing strip cells over missing strip cells that have empty
  strings or ‘NA’ as labels
  ([\#215](https://github.com/teunbrand/ggh4x/issues/215)).

## ggh4x 0.3.1

CRAN release: 2025-05-30

This is a patch release with no new features or bug fixes.

- Maintaining compatibility with ggplot2
- The functions that were deprecated in 0.3.0 now return ‘unflavoured’
  variants. For example
  [`guide_axis_nested()`](https://teunbrand.github.io/ggh4x/reference/deprecated.md)
  will just return
  [`guide_axis()`](https://ggplot2.tidyverse.org/reference/guide_axis.html).

## ggh4x 0.3.0

CRAN release: 2024-12-15

This is a new minor release, introducing a few small features, bug fixes
and deprecating the position guides in favour of the legendry package.

### Improvements

- Added
  [`at_panel()`](https://teunbrand.github.io/ggh4x/reference/at_panel.md)
  for annotating specific panels in facets
  ([\#162](https://github.com/teunbrand/ggh4x/issues/162)).
- New
  [`strip_tag()`](https://teunbrand.github.io/ggh4x/reference/strip_tag.md)
  strip function
  ([\#149](https://github.com/teunbrand/ggh4x/issues/149)).
- [`guide_stringlegend()`](https://teunbrand.github.io/ggh4x/reference/guide_stringlegend.md)
  has been modernised to use the ggplot2 3.5.0 guide system instead of
  the old S3 system.
- Facets allow take the `strip` as strings and functions too.
- `coord_axis_inside(labels_inside)` now supports independent `"x"` and
  `"y"` ([\#167](https://github.com/teunbrand/ggh4x/issues/167)).
- [`help_secondary()`](https://teunbrand.github.io/ggh4x/reference/help_secondary.md)
  has a new `na.rm` argument
  ([\#146](https://github.com/teunbrand/ggh4x/issues/146), thanks
  [@jrmuirhead](https://github.com/jrmuirhead)!).

### Bug fixes

- Fixed bug in label remover
  ([\#158](https://github.com/teunbrand/ggh4x/issues/158)).
- Fixed bug in axis `check.overlap` setting
  ([\#165](https://github.com/teunbrand/ggh4x/issues/165)).
- Future-proofing of wrapped facets.
- Fixed a bug when using facets with extension elements
  ([\#151](https://github.com/teunbrand/ggh4x/issues/151)).
- Tweaked test for upcoming release of fitdistrplus
  ([\#176](https://github.com/teunbrand/ggh4x/issues/176))

### Deprecations

- The following functions have been deprecated in favour of both base
  ggplot2 and the legendry package. They are scheduled to be removed in
  the next non-hotfix update.
  - [`scale_x_dendrogram()`](https://teunbrand.github.io/ggh4x/reference/deprecated.md)
    and
    [`scale_y_dendrogram()`](https://teunbrand.github.io/ggh4x/reference/deprecated.md)
    in favour of `legendry::scale_x_dendro()` and
    `legendry::scale_y_dendro()`.
  - [`guide_dendro()`](https://teunbrand.github.io/ggh4x/reference/deprecated.md)
    in favour of `legendry::guide_axis_dendro()`.
  - [`guide_axis_truncated()`](https://teunbrand.github.io/ggh4x/reference/deprecated.md)
    in favour of `ggplot2::guide_axis(cap = TRUE)`.
  - [`guide_axis_colour()`](https://teunbrand.github.io/ggh4x/reference/deprecated.md)
    in favour of `ggplot2::guide_axis(theme = ...)`.
  - [`guide_axis_minor()`](https://teunbrand.github.io/ggh4x/reference/deprecated.md)
    in favour of `ggplot2::guide_axis(minor.ticks = TRUE)`.
  - [`guide_axis_logticks()`](https://teunbrand.github.io/ggh4x/reference/deprecated.md)
    in favour of
    [`ggplot2::guide_axis_logticks()`](https://ggplot2.tidyverse.org/reference/guide_axis_logticks.html).
  - [`guide_axis_nested()`](https://teunbrand.github.io/ggh4x/reference/deprecated.md)
    in favour of `legendry::guide_axis_nested()`.
  - [`guide_axis_manual()`](https://teunbrand.github.io/ggh4x/reference/deprecated.md)
    in favour of `legendry::guide_axis_base(key = ...)`.
  - [`guide_axis_scalebar()`](https://teunbrand.github.io/ggh4x/reference/deprecated.md)
    in favour of `legendry::primitive_bracket()`.

## ggh4x 0.2.8

CRAN release: 2024-01-23

This is a small release fixing a NOTE by request. In addition, there are
two bugfixes.

- Fixed a bug in the `strip_vanilla(size)` argument
  ([\#143](https://github.com/teunbrand/ggh4x/issues/143))
- Fixed a bug in axis layout in
  [`facet_wrap2()`](https://teunbrand.github.io/ggh4x/reference/facet_wrap2.md)
  ([\#140](https://github.com/teunbrand/ggh4x/issues/140))

## ggh4x 0.2.7

CRAN release: 2023-12-22

This is a small release for future compatibility with ggplot2, along
with some bugfixes.

- Anticipatory changes for ggplot2 3.5.0.
- [`force_panelsizes()`](https://teunbrand.github.io/ggh4x/reference/force_panelsizes.md)
  can now take ‘bigpts’ units as `total_width` or `total_height`
  arguments ([\#118](https://github.com/teunbrand/ggh4x/issues/118))
- Fixed bug in
  [`facet_nested()`](https://teunbrand.github.io/ggh4x/reference/facet_nested.md)
  when `margins = TRUE`
  ([\#121](https://github.com/teunbrand/ggh4x/issues/121))
- Fix bug related to mixing standard scales and facetted scales
  ([\#137](https://github.com/teunbrand/ggh4x/issues/137))

## ggh4x 0.2.6

CRAN release: 2023-08-30

Hot fix for release of ggplot2 3.4.3. There are no user-visible changes.

## ggh4x 0.2.5

CRAN release: 2023-07-15

This is a small release for future compatibility with ggplot2, along
with some minor improvements. Moreover, the life cycle of guides has
been set to ‘questioning’ because they might be migrated to a new
package using an upcoming overhaul of the guide system. The guides won’t
be deprecated until alternatives are available.

### New features

- [`facet_grid2()`](https://teunbrand.github.io/ggh4x/reference/facet_grid2.md),
  and by extension
  [`facet_nested()`](https://teunbrand.github.io/ggh4x/reference/facet_nested.md)
  too, gains a `render_empty` argument that can leave panels without
  data blank ([\#69](https://github.com/teunbrand/ggh4x/issues/69)).
- Added the `solo_line` argument to nested facets
  ([\#90](https://github.com/teunbrand/ggh4x/issues/90)).
- [`force_panelsizes()`](https://teunbrand.github.io/ggh4x/reference/force_panelsizes.md)
  gains a `total_width` and `total_height` argument to set the size of
  the total panel area.

### Improvements

- Swapped inheritance of the `nest_line` in nested facets: it is now a
  line element that inherits from blank elements, and the theme default
  is a blank element. This makes it more responsive to the theme setting
  ([\#89](https://github.com/teunbrand/ggh4x/issues/89)).
- Anticipated compatibility with future ggplot2 \> 3.4.2.
- [`stat_difference()`](https://teunbrand.github.io/ggh4x/reference/stat_difference.md)
  is now more performant, particularly for larger data.
- [`stat_difference()`](https://teunbrand.github.io/ggh4x/reference/stat_difference.md)
  no longer outputs a 0-level.
- [`stat_rle()`](https://teunbrand.github.io/ggh4x/reference/stat_rle.md)
  now considers `NA`s as equivalent values, unlike
  [`base::rle()`](https://rdrr.io/r/base/rle.html).
- Curb back overzealous whitespace removal in
  [`facet_manual()`](https://teunbrand.github.io/ggh4x/reference/facet_manual.md)
  ([\#106](https://github.com/teunbrand/ggh4x/issues/106)).
- `scale_{x/y}_facet()` now uses quosures instead of expressions
  ([\#101](https://github.com/teunbrand/ggh4x/issues/101)).

## ggh4x 0.2.4

CRAN release: 2023-04-04

This is a small release for compatibility with ggplot2 3.4.2, along with
some minor improvements and bug fixes.

### New features

- `scale_{x/y}_manual()` is a semi-discrete scale that accepts
  categorical input and maps this a continuous output
  ([\#94](https://github.com/teunbrand/ggh4x/issues/94)).

### Improvements

- [`facet_manual()`](https://teunbrand.github.io/ggh4x/reference/facet_manual.md)
  can now not only omit axes when panels occupy 1 cell in the axes’
  direction, but also when all panels in the same rows/columns occupy
  the same range of cells, when scales are not free.
- [`facet_manual()`](https://teunbrand.github.io/ggh4x/reference/facet_manual.md)
  now tries to omit white space introduced by axis placement when scales
  are not free ([\#86](https://github.com/teunbrand/ggh4x/issues/86))
- Added `inv` option to invert the label order from outer to inner in
  [`guide_axis_nested()`](https://teunbrand.github.io/ggh4x/reference/deprecated.md).

### Bug fixes

- Avoid spurious warning in
  [`guide_axis_nested()`](https://teunbrand.github.io/ggh4x/reference/deprecated.md)
  ([\#97](https://github.com/teunbrand/ggh4x/issues/97)).
- Compatibility with ggplot2 3.4.2
  ([\#95](https://github.com/teunbrand/ggh4x/issues/95)).
- Improved error messages
  ([\#91](https://github.com/teunbrand/ggh4x/issues/91)).
- Fixed `annotate(geom = "pointpath")`
  ([\#83](https://github.com/teunbrand/ggh4x/issues/83)).
- Fixed bug in
  [`geom_box()`](https://teunbrand.github.io/ggh4x/reference/geom_box.md)
  where `radius` is now properly handed off to the grob.

## ggh4x 0.2.3

CRAN release: 2022-11-09

This is a small release updating some of the internals to better use the
public interface to ggplot2 and play well with the latest release of
ggplot2 (3.4.0).

### New features

- New `scale_{x/y}_facet()` to provide a more convenient syntax for
  [`facetted_pos_scales()`](https://teunbrand.github.io/ggh4x/reference/facetted_pos_scales.md)
  ([\#76](https://github.com/teunbrand/ggh4x/issues/76)).
- New
  [`geom_box()`](https://teunbrand.github.io/ggh4x/reference/geom_box.md),
  as a more flexible variant of
  [`geom_rect()`](https://ggplot2.tidyverse.org/reference/geom_tile.html)/[`geom_tile()`](https://ggplot2.tidyverse.org/reference/geom_tile.html)
  that can take any two of x/y, width/height, xmin/ymin or xmax/ymax,
  and supports rounded corners.

## ggh4x 0.2.2

CRAN release: 2022-08-14

This is a small release updating the documentation to be compatible with
HTML5, compatibility for upcoming ggplot2 3.4.0, along with four small
features.

### New features

- New experimental
  [`strip_split()`](https://teunbrand.github.io/ggh4x/reference/strip_split.md)
  strip style for facets. This function might still give unexpected
  results. Feel free to leave feedback!
- New
  [`guide_axis_scalebar()`](https://teunbrand.github.io/ggh4x/reference/deprecated.md)
  for drawing scale bars
  ([\#63](https://github.com/teunbrand/ggh4x/issues/63)).
- New `geom_outline_points()` to draw overlapping points with outlines.
- New
  [`coord_axes_inside()`](https://teunbrand.github.io/ggh4x/reference/coord_axes_inside.md)
  function that moves axes from outside the panel to inside the panel.

### Tweaks and bugfixes

- Documented
  [`?theme_extensions`](https://teunbrand.github.io/ggh4x/reference/theme_extensions.md)
  to collect information about extra theme elements in a single place.
- Deprecated
  [`ggsubset()`](https://teunbrand.github.io/ggh4x/reference/deprecated.md).
  Use `data = ~ subset(.x, ...)` instead.
- `geom_*()` and `stat_*()` functions now allow dynamic dots.
- Fixed bug wherein facet label purging didn’t recognise rich text grobs
  as the axis text part of an axis
  ([\#67](https://github.com/teunbrand/ggh4x/issues/67)).
- To be more compatible with future ggplot2, the `linesize` aesthetic in
  [`geom_pointpath()`](https://teunbrand.github.io/ggh4x/reference/geom_pointpath.md)
  has been renamed to `linewidth`.

## ggh4x 0.2.1

CRAN release: 2021-11-24

This is a patch release fixing a few bugs and a broken unit test.

- Fixed misplacement of nest lines in vertical strips
  ([\#50](https://github.com/teunbrand/ggh4x/issues/50)).
- Fixed bug in setting aspect ratio in
  [`facet_grid2()`](https://teunbrand.github.io/ggh4x/reference/facet_grid2.md)
  and family ([\#56](https://github.com/teunbrand/ggh4x/issues/56)).

## ggh4x 0.2.0

CRAN release: 2021-08-21

### Facets

Facets have largely been refactored. Accordingly, the
[vignette](https://teunbrand.github.io/ggh4x/articles/Facets.html) has
been updated to reflect the latest changes.

#### Wrap

The previously existing
[`facet_wrap2()`](https://teunbrand.github.io/ggh4x/reference/facet_wrap2.md)
now has the `trim_blank` option to force `nrow` and `ncol` argument if
these exceed the number of rows or columns needed to place all the
panels. Thanks to [@coolbutuseless](https://github.com/coolbutuseless)
for letting me steal the idea from the
[{facetious}](https://github.com/coolbutuseless/facetious) package. The
[`facet_wrap2()`](https://teunbrand.github.io/ggh4x/reference/facet_wrap2.md)
function was already used to offer more options over axis drawing.

#### Grid

In addition, the cousin
[`facet_grid2()`](https://teunbrand.github.io/ggh4x/reference/facet_grid2.md)
makes an entrance. It offers the same axis drawing extensions as
[`facet_wrap2()`](https://teunbrand.github.io/ggh4x/reference/facet_wrap2.md),
but for the grid layout. Moreover, it allows for independent scales
across rows and columns, which is a constraint in
[`ggplot2::facet_grid()`](https://ggplot2.tidyverse.org/reference/facet_grid.html).

#### Nested facets

Besides
[`facet_nested_wrap()`](https://teunbrand.github.io/ggh4x/reference/facet_nested_wrap.md)
inheriting from
[`facet_wrap2()`](https://teunbrand.github.io/ggh4x/reference/facet_wrap2.md),
which was already the case, now
[`facet_nested()`](https://teunbrand.github.io/ggh4x/reference/facet_nested.md)
also inherits from
[`facet_grid2()`](https://teunbrand.github.io/ggh4x/reference/facet_grid2.md)
to make use of the extended axis drawing options. Also, the `nest_line`
argument now takes a
[`element_line()`](https://ggplot2.tidyverse.org/reference/element.html)
or
[`element_blank()`](https://ggplot2.tidyverse.org/reference/element.html)
to draw the indicator instead of the `logical(1)` argument it took
previously. The `bleed` argument has been moved from the nested facet to
the new
[`strip_nested()`](https://teunbrand.github.io/ggh4x/reference/strip_nested.md)
function (see below).

#### Manual

New in the family of facets is now
[`facet_manual()`](https://teunbrand.github.io/ggh4x/reference/facet_manual.md):
a facet that can take a user specified design for a layout and populate
the panels accordingly.

#### Strips

The facet functions in ggh4x now have `strip` arguments, which can be
used with new `strip_*()` functions that control how the strips are
drawn. For now, they come in the following three variants:

- [`strip_vanilla()`](https://teunbrand.github.io/ggh4x/reference/strip_vanilla.md)
  which draws normal strips, but allows you to control whether labels
  should be clipped and has the `size` argument that can let strips on
  different layers have different sizes. This can be convenient when the
  strip labels have very different sizes.
- [`strip_themed()`](https://teunbrand.github.io/ggh4x/reference/strip_themed.md)
  does all of the above, but also let’s you assign
  [`element_text()`](https://ggplot2.tidyverse.org/reference/element.html)
  and
  [`element_rect()`](https://ggplot2.tidyverse.org/reference/element.html)
  to different strips, allowing you to have greater control of their
  styling. These elements can be assigned independently for the
  horizontal and vertical strips and can be applied to single strips or
  layers of strips.
- [`strip_nested()`](https://teunbrand.github.io/ggh4x/reference/strip_nested.md)
  again does all of the above, but also merges the strips with the same
  labels if they are next to one another. This means that the core
  functionality of
  [`facet_nested()`](https://teunbrand.github.io/ggh4x/reference/facet_nested.md)
  and
  [`facet_nested()`](https://teunbrand.github.io/ggh4x/reference/facet_nested.md)
  wrap has been moved and is now powered by the `strip` argument. They
  can still be convenient to draw nesting indicators.

### Other changes

- Fixed spelling in README
  ([\#32](https://github.com/teunbrand/ggh4x/issues/32), thanks
  [@vikatti](https://github.com/vikatti)!)
- Added helper for secondary axes: help_secondary()
- Added stat_difference() for shading a ribbon based on the sign of
  difference.
- Included ‘colour’/‘color’ arguments for axis guides for recolouring
  the whole axis in one go (instead of editing 3-5 theme elements).
- Fix bug in facetted_pos_scales() with date scales
  ([\#37](https://github.com/teunbrand/ggh4x/issues/37))
- Fix bug in nested facets when `strip.text = element_blank`. Requires
  ggplot2 \>3.3.0, or the dev version at time of writing.
  ([\#35](https://github.com/teunbrand/ggh4x/issues/35))
- Changed facet_wrap2()/facet_nested_wrap() ‘free’, ‘axes’ and
  ‘remove_labels’ arguments to be less ambiguous.
- Fix bug in truncated axes with discrete scales
  ([\#39](https://github.com/teunbrand/ggh4x/issues/39)).
- Fix bug in geom_pointpath() with 1-member groups
  ([\#43](https://github.com/teunbrand/ggh4x/issues/43)).
- New axis function
  [`guide_axis_manual()`](https://teunbrand.github.io/ggh4x/reference/deprecated.md).

## ggh4x 0.1.2.1

CRAN release: 2021-02-11

- Updated functions for ggplot2 v3.3.0
  ([\#1](https://github.com/teunbrand/ggh4x/issues/1))
- Fixed compatibility issue for facet_nested() and patchwork
  ([\#4](https://github.com/teunbrand/ggh4x/issues/4))
- Fixed bug in facet_nested(bleed = FALSE)
  ([\#7](https://github.com/teunbrand/ggh4x/issues/7))
- Added scale\_(x/y)\_dendrogram() and associated guide guide_dendro()
  ([\#1](https://github.com/teunbrand/ggh4x/issues/1))
- Added guide_axis_nested() and convenience function weave_factors()
  ([\#3](https://github.com/teunbrand/ggh4x/issues/3))
- Added guide_axis_minor() for minor break tickmarks
- Added guide_axis_logticks for logarithmic tickmarks
- Added element_part_rect() for using rectangles with a subset of edges
  as theme element
  ([\#13](https://github.com/teunbrand/ggh4x/issues/13)).
- Added stat_rollingkernel() for different smoothing lines.
- Added stat_rle() for runlength calculation.
- Fixed bug in geom_pointpath()
  ([\#15](https://github.com/teunbrand/ggh4x/issues/15))
- Fixed scale\_(x/y)\_dendrogram so that labels are passed from scale
  ([\#17](https://github.com/teunbrand/ggh4x/issues/17))
- geom_pointpath() now curves with nonlinear coordinates
  ([\#15](https://github.com/teunbrand/ggh4x/issues/15)).
- Added stat_funxy(), stat_centroid() and stat_midpoint()
  ([\#16](https://github.com/teunbrand/ggh4x/issues/16)).
- Added facet_wrap2() with few extensions.
- Added facet_nested_wrap() for merging strips
  ([\#19](https://github.com/teunbrand/ggh4x/issues/19))
- Alternative specification of facet scales in `facetted_pos_scales`
  through formulas
  ([\#25](https://github.com/teunbrand/ggh4x/issues/25)).
- Added option to discard dendrogram labels
  ([\#23](https://github.com/teunbrand/ggh4x/issues/23)).
- Added coloured text legend (stringlegend,
  [\#31](https://github.com/teunbrand/ggh4x/issues/31)).
- Added truncated axis guide.
- Supported axis truncation in other position guides too.

## ggh4x 0.1.1

- Package should be in usable state
- Added facet_nested()
- Added facetted_pos_scales()
- Added geom_pointpath()
- Added geom_rectrug()
- Added position_disjoint_ranges()
- Added position_lineartrans()
- Added scale_listed()
- Added scale\_(fill/colour)\_multi()
- Added stat_theodensity()

## ggh4x 0.0.1

- Added a `NEWS.md` file to track changes to the package.
- Initialised repository skeleton
