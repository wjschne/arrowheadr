# arrowheadr Development Priorities

Working checklist for arrowheadr development. Check items off (`- [x]`) as they are finished, and add new items under the right section. Keep finished items in place until the next release, then move them to the **Done** section (and to NEWS.md).

Last reviewed: 2026-12-03

## Before the next CRAN release

- [ ] Review `dev/CONVENTIONS.md` against the code, and decide or fix its open inconsistencies (every release). The table was started 2026-12-03 and none of its rows have been decided yet.
- [ ] Add a NEWS.md entry for every change since 1.1.0 under `# arrowheadr (development version)` (the heading is currently empty). Check `git log` since the 1.1.0 release: new arrowhead types (`c74e9ff`), favicon update.
- [ ] `devtools::document()`, then `devtools::check()` with no errors, warnings, or notes
- [ ] `devtools::spell_check()` (add legitimate words to `inst/WORDLIST`)
- [ ] `urlchecker::url_check()`
- [ ] Rebuild `data/arrowheads.rda` and `R/sysdata.rda` with `data-raw/DATASET.R` if `data-raw/icons.csv` changed
- [ ] Check that the icon names listed in `arrow_head_icon()` match `names(arrowheads)`
- [ ] Rebuild the README (`README.qmd` to `README.md`) and the pkgdown site (`pkgdown::build_site()`)
- [ ] Update `cran-comments.md` and the version in `DESCRIPTION`
- [ ] `devtools::check_win_devel()` and `rhub::rhub_check()`
- [ ] Confirm the Quarto tutorial in `vignettes/articles/arrowheadr.qmd` still renders

## Package quality

- [ ] Add tests for the arrowhead functions that do not yet have one (compare `NAMESPACE` exports against `tests/testthat/test-arrowheads.R`)
- [ ] Decide the "Open inconsistencies" in `dev/CONVENTIONS.md`, starting with the `transformations` defaults (rows 1 and 2)
- [ ] Add a `tests/testthat/test-conventions.R` that checks the *Checked* rules (shared argument defaults, return structure of every `arrow_head_*()` function, icon names match `arrowheads`)

## Backlog

Ideas, in no particular order. Move an item up when it has an owner and a date.

- [ ] More preset icons (add rows to `data-raw/icons.csv`, rerun `data-raw/DATASET.R`, document, add examples)
- [ ] More parametric shapes beyond those in `R/main.R`
- [ ] Gallery of presets on the pkgdown site

## Done

Move finished items here at each release, and copy them to NEWS.md.

- [x] Added `arrow_head_reuleaux()` and new icons; icons available as the `arrowheads` list (1.1.0)
- [x] Reorganized the tutorial (1.1.0)
- [x] Removed the native pipe and function shorthand for compatibility with older versions of R (1.0.2)
