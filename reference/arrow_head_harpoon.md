# Make a harpoon arrowhead

Make a harpoon arrowhead

## Usage

``` r
arrow_head_harpoon(
  point_angle = 30,
  barb_angle = 20,
  degrees = TRUE,
  rotate = 0,
  rescale = c(1, 1),
  nudge = c(0, 0),
  transformations = c("unitizer", "rotater", "rescaler", "nudger"),
  plot = FALSE
)
```

## Arguments

- point_angle:

  angle of harpoon point

- barb_angle:

  angle of harpoon barb

- degrees:

  if TRUE, angles are in degrees instead of radians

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

## Value

a matrix

## Examples

``` r
xy <- arrow_head_harpoon(plot = TRUE)
```
