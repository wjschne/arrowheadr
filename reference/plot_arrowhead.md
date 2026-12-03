# Plot arrowhead

Plot arrowhead

## Usage

``` r
plot_arrowhead(x, displayline = TRUE, displaypoints = TRUE)
```

## Arguments

- x:

  2-column matrix

- displayline:

  plot the display line

- displaypoints:

  plot the 0,0 point and the 1,0 point

## Value

plot

## Examples

``` r
plot_arrowhead(arrow_head_reuleaux())

plot_arrowhead(arrow_head_icon("leaf"),
               displayline = FALSE,
               displaypoints = FALSE)
```
