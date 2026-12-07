# arrowheadr (development version)

# arrowheadr 1.1.1 _2026-12-03_

* `arrow_head_reuleaux()` now names its first argument `sides` instead of `n`, so that `n` always means a number of points. Positional calls are unaffected. `n` still works but is deprecated and gives a warning.
* `arrow_head_default()` is no longer exported. It did nothing and existed only to share argument documentation.
* Documented the default `transformations` of each function, and how the default order in `transformer()` differs from the `arrow_head_*()` functions.
* Added examples for `plot_arrowhead()` and for every icon in `arrow_head_icon()`.
* The tutorial is now a package vignette (`vignette("arrowheadr")`) instead of a website-only article.

# arrowheadr 1.1.0 _2026-10-13_

* Reorganized Tutorial
* Added function to make reuleaux polygons
* Added new icons and make them available as the `arrowheads` list object 

# arrowheadr 1.0.2 _2025-05-12_

* Removed function shorthand instances and native pipe to remain compatible with older versions of R. Thanks [Frédéric Chevalier](https://github.com/fdchevalier)! [#2](https://github.com/wjschne/arrowheadr/issues/2)

# arrowheadr 1.0.1 _2024-06-06_

* Compliance with CRAN fixes.

# arrowheadr 1.0.0 _2024-06-06_

* Initial CRAN submission.


# arrowheadr 0.1.0.9000

- Internal changes only.





