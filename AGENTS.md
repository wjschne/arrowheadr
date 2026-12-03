# arrowheadr

R package that makes custom arrowheads (polygon matrices) for use with
`ggarrow` and `ggplot2`.

## Conventions

Read `dev/CONVENTIONS.md` before adding or changing a function. It lists
the rules arrowheadr follows (arguments, return values, documentation,
tests, code, NEWS) and a checklist for new functions.

- Follow those rules. Refer to them by ID (e.g., ARG-2) in commit
  messages when relevant.
- When a decision sets or changes a convention, update
  `dev/CONVENTIONS.md` in the same commit.
- If a request conflicts with a rule, point out the rule and ask before
  breaking it.
- Departures found in existing code go in the “Open inconsistencies”
  table rather than being fixed silently.

## Other project files

- `dev/priorities.md`: roadmap, release checklist, and backlog.
- `NEWS.md`: add an entry under the development version for every
  user-visible change.

## Working in this repository

- Edit roxygen comments in `R/`, then run `devtools::document()`. Do not
  edit `NAMESPACE` or `man/` by hand.
- Do not use the native pipe (`|>`) or `\(x)` shorthand in package code
  (the package supports R \>= 3.5).
- Preset icons come from `data-raw/icons.csv` via `data-raw/DATASET.R`.
  Do not edit `data/arrowheads.rda` or `R/sysdata.rda` directly.
