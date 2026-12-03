# arrowheadr Conventions

The rules arrowheadr follows, so that new functions look and behave like the
existing ones. Each rule has an ID (e.g., ARG-4) that commits, NEWS
entries, and reviews can refer to.

**Keeping this document current**

* A change that sets or changes a convention updates this file in the same
  commit.
* Rules marked *Checked* are enforced by `tests/testthat/test-conventions.R`
  (ARG-1, ARG-2, ARG-4, RET-1, RET-4, RET-5, DOC-5). Others rely on review. Prefer adding a check over adding prose.
* Before each CRAN release, review this file against the code (see
  `dev/priorities.md`).
* Known departures from a rule are listed under [Open
  inconsistencies](#open-inconsistencies) until they are fixed or accepted
  as exceptions.

## New-function checklist

For a new `arrow_head_*()` function:

- [ ] Arguments follow [ARG](#arguments): shape parameters first, then the shared transformation arguments, then `n`, then `plot`
- [ ] Returns a 2-column numeric matrix named `x`, `y` ([RET](#return-values))
- [ ] Passes its points through `transformer()` ([RET-3](#return-values))
- [ ] Draws with `plot_arrowhead()` when `plot = TRUE` ([RET-4](#return-values))
- [ ] Documentation follows [DOC](#documentation): `@inheritParams arrow_head_default`, `@return a matrix`, `@export`, runnable `@examples` that use `plot = TRUE`
- [ ] Test in `tests/testthat/test-arrowheads.R` using `expect_arrowhead()` ([TEST](#tests))
- [ ] Listed in `_pkgdown.yml` reference section, if one exists
- [ ] NEWS.md entry under the development version ([NEWS](#news))
- [ ] `devtools::document()` run, so `NAMESPACE` and `man/` are current

For a new preset icon: add rows to `data-raw/icons.csv`, rerun
`data-raw/DATASET.R` (which rebuilds `R/sysdata.rda` and `data/arrowheads.rda`),
add the name to the `@param x` list of `arrow_head_icon()`, and add an example.

## Arguments

* **ARG-1.** Every `arrow_head_*()` function takes its shape parameters first,
  in the order a user would most likely set them, followed by `rotate`,
  `rescale`, `nudge`, `transformations`, `n` (when the function has one), and
  `plot`. Extra display options that only matter when plotting (such as
  `show_controls` in `arrow_head_bezier()`) may follow `plot`, as may a deprecated argument kept for
  backward compatibility (`n` in `arrow_head_reuleaux()`).
* **ARG-2.** The shared arguments keep one meaning and one default everywhere:
  `rotate = 0` (radians), `rescale = c(1, 1)`, `nudge = c(0, 0)`,
  `plot = FALSE`. They are documented once in `arrow_head_default()` and
  inherited with `@inheritParams arrow_head_default`. Exception (decided
  2026-12-03): `arrow_head_deltoid()` defaults to `rotate = pi` and
  `rescale = c(1, .5)`, because its default orientation and proportions are chosen to
  look like an arrowhead. The conventions test exempts its `rescale`.
* **ARG-3.** `rescale` and `nudge` accept a single value or a length-2 vector
  (x and y). Matrix helpers (`rescaler()`, `nudger()`) accept a single value or
  one value per column, and say so in an error message when the length is
  wrong.
* **ARG-4.** `transformations` is a character vector of function names, applied
  in the order given. Functions that build a shape centered on the origin and
  sized arbitrarily include `"unitizer"` first; functions whose shape is
  already in unit coordinates (Bezier, LaTeX, icons, `arrow_head_function()`)
  omit it (decided 2026-12-03; documented under `transformations` in
  `arrow_head_default()` and pinned by a test). `transformer()` keeps its own default order (`unitizer`, `rescaler`,
  `nudger`, `rotater`), which differs from the `arrow_head_*()` default
  (decided 2026-12-03: leave as is, to avoid changing results for existing
  callers); the difference is documented in `?transformer` and pinned by a
  test. See [Open inconsistencies](#open-inconsistencies) for departures.
* **ARG-5.** Angles are in radians unless the function has a `degrees`
  argument (`arrow_head_harpoon()`, `rotater()`), which defaults to the
  documented unit.
* **ARG-6.** Matrix helpers take the matrix as their first argument (`x`), so
  they pipe naturally.
* **ARG-7.** `n` is the number of points used to draw a curve. A different
  quantity (such as the number of sides of a Reuleaux polygon) gets a
  different name (`sides` in `arrow_head_reuleaux()`, renamed from `n` on
  2026-12-03; the old name still works with a deprecation warning, to be
  removed in a later release).
* **ARG-8.** Do not use the native pipe (`|>`) or the `\(x)` function
  shorthand in package code. The package supports R >= 3.5. Scripts in
  `data-raw/` and vignettes are exempt.

## Return values

* **RET-1.** Arrowhead functions return a numeric matrix with two columns
  named `x` and `y`, one row per polygon vertex.
* **RET-2.** The arrowhead points to the right: the tip is at (1, 0) before
  transformations, and the line it is attached to enters from the left.
  `plot_arrowhead()` draws this convention (arrow line as a rectangle ending
  at the origin, tip marked at (1, 0)).
* **RET-3.** Every function applies its transformations through
  `transformer()`, never by calling `rotater()`, `rescaler()`, etc. directly,
  so the order in `transformations` is respected.
* **RET-4.** When `plot = TRUE`, the function draws with `plot_arrowhead()`
  and still returns the matrix. Extra diagnostic drawing (control points) uses
  `graphics::` calls and the same transformations as the shape.
* **RET-5.** Helpers that change a matrix preserve its column names.

## Documentation

* **DOC-1.** All user-facing functions use roxygen2 with Markdown
  (`Roxygen: list(markdown = TRUE)`). Edit the roxygen comments, then run
  `devtools::document()`. Never edit `NAMESPACE` or `man/` by hand.
* **DOC-2.** Each function has a title in sentence case, `@return`, `@export`
  (or `@keywords internal`), and `@examples`.
* **DOC-3.** Examples must run without optional packages unless wrapped in
  `if (requireNamespace(...))`. Examples that draw use `plot = TRUE`.
* **DOC-4.** Argument documentation that is shared lives in
  `arrow_head_default()` and is inherited, not copied. That function is
  internal (not exported, `@keywords internal`), and it must keep its help
  page, because `@inheritParams` does not work with `@noRd`. Decided
  2026-12-03; it was exported through 1.1.0 but does nothing.
* **DOC-5.** The list of preset icon names in `arrow_head_icon()` must match
  the `icon` column of `data-raw/icons.csv` and the names of `arrowheads`.
* **DOC-6.** Function names, package names, and arguments are in backticks in
  prose. Package names in DESCRIPTION are in single quotes (CRAN rule).
* **DOC-7.** New words that the spell checker flags go in `inst/WORDLIST`.
* **DOC-8.** Document with the latest released roxygen2 (decided 2026-12-03).
  When `devtools::document()` bumps `Config/roxygen2/version` in `DESCRIPTION`,
  commit the bump together with the regenerated `man/` files, rather than
  reverting it.

## Tests

* **TEST-1.** Tests use testthat edition 3 and live in `tests/testthat/`:
  `test-main.R` for matrix helpers, `test-arrowheads.R` for `arrow_head_*()`.
* **TEST-2.** Every `arrow_head_*()` function has a test that its result
  passes `expect_arrowhead()` (a matrix, two columns, named `x` and `y`).
* **TEST-3.** Tests that use `plot = TRUE` open a temporary PDF device with the
  `with_pdf()` helper so they leave no files behind.
* **TEST-4.** A bug fix gets a test that fails without the fix.
* **TEST-5.** Packages in Suggests (`ggarrow`, `ggplot2`, etc.) are used in
  tests only behind `testthat::skip_if_not_installed()`.

## Code

* **CODE-1.** Follow the surrounding style: two-space indentation, `<-` for
  assignment, `snake_case` names, arguments aligned under the first one when a
  signature wraps.
* **CODE-2.** Call functions from Imports with `pkg::fun()` unless imported in
  `NAMESPACE`. `graphics::` and `grDevices::` are always qualified.
* **CODE-3.** New dependencies need a reason. Prefer base R. Put packages used
  only in examples, vignettes, or tests in Suggests.
* **CODE-4.** Within `R/main.R`, helpers (matrix functions) come before the
  `arrow_head_*()` functions that use them, and `arrow_head_default()` comes
  before the functions that inherit from it.
* **CODE-5.** Do not commit generated or scratch files (`.Rhistory`,
  `.Rproj.user`, rendered vignette output).

## NEWS

* **NEWS-1.** Every user-visible change gets a bullet under
  `# arrowheadr (development version)` in `NEWS.md`: new functions, new icons,
  changed output, changed defaults, and bug fixes. Internal-only changes may
  share a single "Internal changes only." bullet.
* **NEWS-2.** Bullets are short, in the past tense, and name the function.
  Credit outside reporters with a link to the issue.
* **NEWS-3.** At release, the development heading becomes
  `# arrowheadr X.Y.Z _YYYY-MM-DD_` and a new empty development heading is
  added.

## Open inconsistencies

Departures found in existing code. Decide each one (fix it, or accept it and
rewrite the rule), then delete the row.

None at present. Add a table here (columns: #, Rule, Where, Departure) when a
departure is found.
