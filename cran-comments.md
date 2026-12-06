## Resubmission

This is a resubmission. The incoming pretest gave a NOTE: "Package has a
VignetteBuilder field but no prebuilt vignette index." The tutorial had been
excluded from the build by `.Rbuildignore`. It is now a Quarto vignette in
`vignettes/`, and the Quarto CLI is declared in `SystemRequirements`.

## R CMD check results

0 errors ✔ | 0 warnings ✔ | 0 notes ✔

## Test environments

* Local Windows 11, R 4.6.2 (`devtools::check()`, including vignettes)
* GitHub Actions (R-CMD-check): macOS (release), Windows (release), Ubuntu
  (release, devel, oldrel-1)

## Changes in this version

* `arrow_head_reuleaux()`: the first argument is renamed from `n` to `sides`.
  `n` still works but is deprecated and gives a warning. Positional calls are
  unaffected.
* `arrow_head_default()` is no longer exported. It had an empty body and
  existed only to share argument documentation, which is still inherited
  internally.
* Documentation improvements (defaults of `transformations`, new examples,
  typo fixes).

## Reverse dependencies

`ggdiagram` and `unusualprofile` use arrowheadr;
neither calls `arrow_head_default()` or `arrow_head_reuleaux()`.
