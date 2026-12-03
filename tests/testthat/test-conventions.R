library(testthat)

# Checks the rules in dev/CONVENTIONS.md marked as enforced by a test.
# When a rule changes, change this file in the same commit.

arrowhead_functions <- setdiff(
  grep("^arrow_head_", getNamespaceExports("arrowheadr"), value = TRUE),
  "arrow_head_default"
)

# Calls that work with default arguments (arrow_head_bezier() needs `x`).
default_calls <- function(f) {
  if (f == "arrow_head_bezier") {
    return(arrow_head_bezier(list(
      c(1, 0, 0.5, 0.5, 0, 1),
      c(0, 1, -0.5, 0.5, -1, 0)
    )))
  }
  get(f, envir = asNamespace("arrowheadr"))()
}

test_that("every arrow_head_*() function is covered by this file", {
  expect_gte(length(arrowhead_functions), 12)
})

# ── ARG-1, ARG-2 ──────────────────────────────────────────────────────────────

test_that("ARG-2: shared arguments exist with the shared defaults", {
  for (f in arrowhead_functions) {
    fm <- formals(get(f, envir = asNamespace("arrowheadr")))
    expect_true(all(c("rotate", "rescale", "nudge", "transformations", "plot") %in% names(fm)),
                info = f)
    expect_identical(fm$plot, FALSE, info = f)
    expect_identical(eval(fm$nudge), c(0, 0), info = f)
    # arrow_head_deltoid() is a known exception (Open inconsistencies, row 4)
    if (f != "arrow_head_deltoid") {
      expect_identical(eval(fm$rescale), c(1, 1), info = f)
    }
  }
})

test_that("ARG-1: shared arguments come in the standard order", {
  for (f in arrowhead_functions) {
    nm <- names(formals(get(f, envir = asNamespace("arrowheadr"))))
    pos <- match(c("rotate", "rescale", "nudge", "transformations", "plot"), nm)
    expect_false(is.unsorted(pos), info = f)
    # shape parameters come first: `rotate` is never the first argument unless
    # the function has no shape parameters
    # arrow_head_reuleaux() is a known exception: its `n` is the number of
    # sides and comes first (Open inconsistencies, row 3)
    if ("n" %in% nm && f != "arrow_head_reuleaux") {
      expect_true(match("transformations", nm) < match("n", nm), info = f)
      expect_true(match("n", nm) < match("plot", nm), info = f)
    }
  }
})

test_that("ARG-4: transformations are valid transformer() steps", {
  valid <- c("unitizer", "rotater", "rescaler", "nudger")
  for (f in arrowhead_functions) {
    tr <- eval(formals(get(f, envir = asNamespace("arrowheadr")))$transformations)
    expect_true(all(tr %in% valid), info = f)
    expect_false(anyDuplicated(tr) > 0, info = f)
  }
})

test_that("ARG-4: only unit-coordinate shapes omit unitizer by default", {
  unit_shapes <- c("arrow_head_bezier", "arrow_head_catenary",
                   "arrow_head_function", "arrow_head_icon",
                   "arrow_head_latex")
  for (f in arrowhead_functions) {
    tr <- eval(formals(get(f, envir = asNamespace("arrowheadr")))$transformations)
    expect_equal("unitizer" %in% tr, !(f %in% unit_shapes), info = f)
  }
})

test_that("ARG-4: transformer() keeps its documented default order", {
  expect_identical(
    eval(formals(transformer)$transformations),
    c("unitizer", "rescaler", "nudger", "rotater")
  )
})

# ── RET-1, RET-4 ──────────────────────────────────────────────────────────────

test_that("RET-1: every arrowhead function returns a numeric x, y matrix", {
  for (f in arrowhead_functions) {
    xy <- default_calls(f)
    expect_true(is.matrix(xy), info = f)
    expect_true(is.numeric(xy), info = f)
    expect_identical(colnames(xy), c("x", "y"), info = f)
    expect_false(anyNA(xy), info = f)
    expect_gte(nrow(xy), 3)
  }
})

test_that("RET-4: plot = TRUE draws and still returns the matrix", {
  pdf_path <- tempfile(fileext = ".pdf")
  grDevices::pdf(pdf_path)
  on.exit({
    grDevices::dev.off()
    unlink(pdf_path)
  })
  for (f in setdiff(arrowhead_functions, "arrow_head_bezier")) {
    fun <- get(f, envir = asNamespace("arrowheadr"))
    xy <- fun(plot = TRUE)
    expect_identical(colnames(xy), c("x", "y"), info = f)
  }
})

# ── RET-5 ─────────────────────────────────────────────────────────────────────

test_that("RET-5: matrix helpers preserve column names", {
  A <- matrix(c(1, 2, 3, 4, 5, 6), ncol = 2, byrow = TRUE,
              dimnames = list(NULL, c("x", "y")))
  expect_identical(colnames(unitizer(A)), c("x", "y"))
  expect_identical(colnames(nudger(A, 1)), c("x", "y"))
  expect_identical(colnames(rescaler(A, 2)), c("x", "y"))
  expect_identical(colnames(rotater(A, pi / 2)), c("x", "y"))
  expect_identical(colnames(transformer(A)), c("x", "y"))
})

# ── DOC-5 ─────────────────────────────────────────────────────────────────────

test_that("DOC-5: icon names match the arrowheads list and the icon data", {
  icon_names <- sort(unique(arrowheadr:::icons$icon))
  expect_identical(sort(names(arrowheads)), icon_names)
})

test_that("DOC-5: arrow_head_icon() works for every icon", {
  for (i in names(arrowheads)) {
    xy <- arrow_head_icon(i)
    expect_identical(colnames(xy), c("x", "y"), info = i)
    expect_gte(nrow(xy), 3)
  }
})

test_that("DOC-5: arrowheads list holds x, y matrices", {
  for (i in names(arrowheads)) {
    expect_true(is.matrix(arrowheads[[i]]), info = i)
    expect_identical(colnames(arrowheads[[i]]), c("x", "y"), info = i)
  }
})
