# Make reuleaux polygons

Make reuleaux polygons

## Usage

``` r
arrow_head_reuleaux(
  sides = 3,
  rotate = 0,
  rescale = c(1, 1),
  nudge = c(0, 0),
  transformations = c("unitizer", "rotater", "rescaler", "nudger"),
  plot = FALSE,
  n = NULL
)
```

## Arguments

- sides:

  number of vertices (sides) of the polygon

- rotate:

  rotation angle in radians

- rescale:

  a single value or 2-length vector for scaling in x and y

- nudge:

  a single value or 2-length vector for nudging in x and y

- transformations:

  a vector of transformation functions, applied in the order given.
  Functions whose shapes are already in unit coordinates
  ([`arrow_head_bezier()`](https://wjschne.github.io/arrowheadr/reference/arrow_head_bezier.md),
  [`arrow_head_catenary()`](https://wjschne.github.io/arrowheadr/reference/arrow_head_catenary.md),
  [`arrow_head_function()`](https://wjschne.github.io/arrowheadr/reference/arrow_head_function.md),
  [`arrow_head_icon()`](https://wjschne.github.io/arrowheadr/reference/arrow_head_icon.md),
  [`arrow_head_latex()`](https://wjschne.github.io/arrowheadr/reference/arrow_head_latex.md))
  omit `"unitizer"` by default.

- plot:

  plot arrowhead if TRUE

- n:

  Deprecated. Use `sides` instead. If supplied, a warning is given and
  its value is used for `sides`.

## Value

a matrix

## Examples

``` r
triangle <- arrow_head_reuleaux(plot = TRUE)

diamond <- arrow_head_reuleaux(sides = 4, plot = TRUE)

acute_triangle <- triangle <- arrow_head_reuleaux(rescale = c(1, .5), plot = TRUE)

sharp_diamond <- arrow_head_reuleaux(sides = 4, rescale = c(1, .4), plot = TRUE)
```
