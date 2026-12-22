expect_equal(
  mtcars %>% relocate(drat),
  mtcars[, c("drat", colnames(mtcars)[!colnames(mtcars) %in% "drat"])],
  info = "Test default relocate() moves column to the start of the data.frame"
)

expect_equal(
  mtcars %>% relocate(drat, .before = cyl),
  mtcars[, c("mpg", "drat", "cyl", "disp", "hp", "wt", "qsec", "vs", "am", "gear", "carb")],
  info = "Test .before functionality for single variable"
)

expect_equal(
  mtcars %>% relocate(drat, .after = cyl),
  mtcars[, c("mpg", "cyl", "drat", "disp", "hp", "wt", "qsec", "vs", "am", "gear", "carb")],
  info = "Test .after functionality for single variable"
)

expect_equal(
  mtcars %>% relocate(drat, gear, .after = cyl),
  mtcars[, c("mpg", "cyl", "drat", "gear", "disp", "hp", "wt", "qsec", "vs", "am", "carb")],
  info = "Test .after functionality for multiple variables"
)

expect_equal(
  iris %>% relocate(contains("Petal"), .after = Species),
  iris[, c("Sepal.Length", "Sepal.Width", "Species", "Petal.Length", "Petal.Width")],
  info = "Test .after works when .after is the last column"
)

expect_equal(
  mtcars %>% relocate(gear, .before = 1),
  mtcars[, c("gear", "mpg", "cyl", "disp", "hp", "drat", "wt", "qsec", "vs", "am", "carb")],
  info = ".before works with a numeric value"
)

expect_equal(
  mtcars %>% relocate(gear, .after = 1),
  mtcars[, c("mpg", "gear", "cyl", "disp", "hp", "drat", "wt", "qsec", "vs", "am", "carb")],
  info = ".after works with a numeric value"
)

expect_error(
  mtcars %>% relocate(gear, .after = mpg, .before = cyl),
  info = "relocate() fails when .after and .before are both given"
)

dup_df <- data.frame(a = 1, b = 2, a = 3, check.names = FALSE)
expect_error(
  relocate(dup_df, a),
  "Names must be unique.\nx These names are duplicated:\n  * \"a\" at locations 1 and 2.",
  fixed = TRUE,
  info = "relocate() errors when relocating columns with duplicate names"
)
expect_error(
  relocate(dup_df, b, .before = a),
  "Names must be unique.",
  fixed = TRUE,
  info = "relocate() errors when .before selects columns with duplicate names"
)
expect_identical(
  relocate(dup_df, b),
  structure(list(b = 2, a = 1, a = 3), names = c("b", "a", "a"), class = "data.frame", row.names = 1L),
  info = "relocate() preserves duplicate names on unselected columns"
)
expect_identical(
  relocate(dup_df, b, .after = 3),
  structure(list(a = 1, a = 3, b = 2), names = c("a", "a", "b"), class = "data.frame", row.names = 1L),
  info = "relocate() uses integer .after position on data frames with duplicate names"
)
expect_identical(
  relocate(dup_df, 2, .before = 3),
  structure(list(a = 1, b = 2, a = 3), names = c("a", "b", "a"), class = "data.frame", row.names = 1L),
  info = "relocate() uses integer .before position on data frames with duplicate names"
)
expect_identical(
  relocate(dup_df, 1, .after = 3),
  structure(list(b = 2, a = 3, a = 1), names = c("b", "a", "a"), class = "data.frame", row.names = 1L),
  info = "relocate() moves a duplicate column after a later duplicate position"
)
rm(dup_df)
