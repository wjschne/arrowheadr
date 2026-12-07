# Changelog

## arrowheadr (development version)

## arrowheadr 1.1.1 *2026-12-03*

CRAN release: 2026-12-06

- [`arrow_head_reuleaux()`](https://wjschne.github.io/arrowheadr/reference/arrow_head_reuleaux.md)
  now names its first argument `sides` instead of `n`, so that `n`
  always means a number of points. Positional calls are unaffected. `n`
  still works but is deprecated and gives a warning.
- [`arrow_head_default()`](https://wjschne.github.io/arrowheadr/reference/arrow_head_default.md)
  is no longer exported. It did nothing and existed only to share
  argument documentation.
- Documented the default `transformations` of each function, and how the
  default order in
  [`transformer()`](https://wjschne.github.io/arrowheadr/reference/transformer.md)
  differs from the `arrow_head_*()` functions.
- Added examples for
  [`plot_arrowhead()`](https://wjschne.github.io/arrowheadr/reference/plot_arrowhead.md)
  and for every icon in
  [`arrow_head_icon()`](https://wjschne.github.io/arrowheadr/reference/arrow_head_icon.md).
- The tutorial is now a package vignette
  ([`vignette("arrowheadr")`](https://wjschne.github.io/arrowheadr/articles/arrowheadr.md))
  instead of a website-only article.

## arrowheadr 1.1.0 *2026-10-13*

- Reorganized Tutorial
- Added function to make reuleaux polygons
- Added new icons and make them available as the `arrowheads` list
  object

## arrowheadr 1.0.2 *2025-05-12*

CRAN release: 2025-05-13

- Removed function shorthand instances and native pipe to remain
  compatible with older versions of R. Thanks [Frédéric
  Chevalier](https://github.com/fdchevalier)!
  [\#2](https://github.com/wjschne/arrowheadr/issues/2)

## arrowheadr 1.0.1 *2024-06-06*

CRAN release: 2024-06-10

- Compliance with CRAN fixes.

## arrowheadr 1.0.0 *2024-06-06*

- Initial CRAN submission.

## arrowheadr 0.1.0.9000

- Internal changes only.
