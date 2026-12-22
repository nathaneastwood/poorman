expect_equal(
  mtcars %>% rename(MilesPerGallon = mpg),
  {
    res <- mtcars
    colnames(res)[1] <- "MilesPerGallon"
    res
  },
  info = "Test renaming a single column"
)

expect_warning(
  mtcars %>% rename(),
  info = "Test that a warning is given when no new names are passed to rename()"
)

expect_warning(
  mtcars %>% rename(Cyls = cyl, mpg),
  info = "Test that a warning is given when a column is not provided a new name in rename()"
)

# Grouped Operations
expect_equal(
  mtcars %>% rename(Gears = gear, Auto = am),
  {
    res <- mtcars
    colnames(res)[which(colnames(res) %in% c("am", "gear"))] <- c("Auto", "Gears")
    res
  },
  info = "Test renaming multiple columns"
)

ce_nm <- "tot"
expect_equal(
  names(rename(data.frame(x = 1, y = 2), z := x, "{ce_nm}" := y)), # nolint: object_name_linter.
  c("z", "tot"),
  info = "rename() supports :="
)

dup_df <- data.frame(a = 1, b = 2, a = 3, check.names = FALSE)
expect_error(
  rename(dup_df, c = b),
  "Names must be unique.\nx These names are duplicated:\n  * \"a\" at locations 1 and 3.",
  fixed = TRUE,
  info = "rename() errors when duplicate names remain"
)
expect_error(
  rename(data.frame(a = 1, b = 2), a = b),
  "Names must be unique.\nx These names are duplicated:\n  * \"a\" at locations 1 and 2.",
  fixed = TRUE,
  info = "rename() errors when renaming creates duplicate names"
)
expect_error(
  rename(dup_df, c = a, d = b),
  "Can't rename duplicate variables to `c`.",
  fixed = TRUE,
  info = "rename() rejects a duplicate target symbol without recycling"
)
expect_error(
  rename(dup_df),
  "Names must be unique.\nx These names are duplicated:\n  * \"a\" at locations 1 and 3.",
  fixed = TRUE,
  info = "empty rename() errors on data frames with duplicate column names"
)
rm(dup_df)
