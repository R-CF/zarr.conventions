# Selecting, appending and updating rows of a table

# ==== Selection ===============================================================

test_that("there is no selection initially", {
  expect_null(full_table()$selection)
})

test_that("select() selects rows from their contents", {
  tbl <- full_table()
  tbl$select(int > 1)
  expect_equal(tbl$selection, 3L)
  tbl$select(id != "b")
  expect_equal(tbl$selection, c(1L, 3L))
})

test_that("select() gives no rows where the expression is NA", {
  tbl <- full_table()
  tbl$select(num > 0)
  expect_equal(tbl$selection, c(1L, 3L))
})

test_that("select() uses variables from the calling environment", {
  tbl <- full_table()
  limit <- 2
  tbl$select(num > limit)
  expect_equal(tbl$selection, 3L)
})

test_that("select() can use matrix, factor and geometry columns", {
  tbl <- full_table()
  tbl$select(pt[, "x"] > 2)
  expect_equal(tbl$selection, 2:3)
  tbl$select(cat == "y")
  expect_equal(tbl$selection, 3L)
  tbl$select(lengths(poly) > 1)
  expect_equal(tbl$selection, 1L)
})

test_that("select() accepts a single value for all rows", {
  tbl <- full_table()
  tbl$select(TRUE)
  expect_equal(tbl$selection, 1:3)
  tbl$select(FALSE)
  expect_equal(tbl$selection, integer(0))
})

test_that("select() can refine the selection", {
  tbl <- full_table()
  tbl$select(int > 0)
  tbl$select(id != "a", within = TRUE)
  expect_equal(tbl$selection, 3L)
  tbl$selection <- NULL
  tbl$select(id != "a", within = TRUE)
  expect_equal(tbl$selection, 2:3)
})

test_that("select() works in blocks over many rows", {
  tbl <- new_table()
  tbl$chunk_rows <- 1000
  tbl$add_column("a", 1:10000)
  tbl$select(a %% 1000 == 0)
  expect_equal(tbl$selection, seq(1000L, 10000L, by = 1000L))
})

test_that("select() skips deleted rows", {
  tbl <- long_table()
  tbl$delete(1:5)
  tbl$select(i <= 7)
  expect_equal(tbl$selection, 1:2)
})

test_that("select() on an empty selection selects nothing", {
  tbl <- full_table()
  tbl$select(FALSE)
  tbl$select(TRUE, within = TRUE)
  expect_equal(tbl$selection, integer(0))
})

test_that("select() requires a logical result for each row", {
  tbl <- full_table()
  expect_error(tbl$select(int), "logical value for each row")
  expect_error(tbl$select(c(TRUE, FALSE)), "logical value for each row")
  expect_error(new_table()$select(TRUE), "does not hold a table")
})

test_that("methods act on the selection by default", {
  tbl <- full_table()
  tbl$selection <- c(3, 1)
  expect_equal(tbl$read_column("id"), c("c", "a"))
  expect_equal(tbl$read("id")$id, c("c", "a"))
  tbl$update(list(int = 0L))
  expect_equal(tbl$read_column("int", rows = NULL), c(0L, NA, 0L))
})

test_that("the selection can be set and cleared", {
  tbl <- full_table()
  tbl$selection <- c(2, 3)
  expect_identical(tbl$selection, 2:3)
  expect_error(tbl$selection <- 4, "between 1 and 3")
  tbl$selection <- NULL
  expect_null(tbl$selection)
  tbl2 <- new_table()
  expect_error(tbl2$selection <- 1, "does not hold a table")
})

test_that("deleting adjusts the selection", {
  tbl <- long_table()
  tbl$selection <- c(10, 2, 5, 20)
  tbl$delete(c(5, 1, 3))
  expect_equal(tbl$selection, c(7L, 1L, 17L))
})

test_that("delete() deletes the selection", {
  tbl <- full_table()
  tbl$select(int > 0)
  tbl$delete()
  expect_equal(tbl$read_column("id"), "b")
  expect_null(tbl$selection)
})

test_that("delete() requires rows or a selection", {
  expect_error(full_table()$delete(), "No rows given or selected")
})

test_that("compacting adjusts the selection when keeping the order", {
  tbl <- long_table()
  tbl$delete(c(2, 4))
  tbl$selection <- c(1, 5, 18)
  ids <- tbl$read_column("i")
  tbl$compact()
  expect_equal(tbl$selection, c(1L, 5L, 18L))
  expect_equal(tbl$read_column("i"), ids)
})

test_that("compacting adjusts the selection when rows are moved", {
  tbl <- long_table()
  tbl$delete(c(2, 5, 19))
  tbl$selection <- c(16, 1, 17)
  ids <- tbl$read_column("i")
  tbl$compact(keep_order = FALSE)
  expect_equal(tbl$read_column("i"), ids)
  expect_equal(tbl$selection, c(2L, 1L, 5L))
})

# ==== Appending ===============================================================

full_rows <- function() {
  list(id = c("d", "e"), num = c(NA, 5.5), int = c(4L, NA), flag = c(NA, TRUE),
       cat = factor(c("y", NA)),
       cat2 = c("z", "x"),
       pt = matrix(c(7.5, 8.5, 9.5, 10.5), 2),
       line = list(NULL, matrix(1:6 + 0.5, 3)),
       poly = list(list(square + 10), NULL),
       hourly = matrix(as.numeric(13:20), 2))
}

test_that("append() adds rows to every column", {
  tbl <- full_table()
  tbl$append(full_rows())
  expect_equal(tbl$nrow, 5L)
  df <- tbl$read(rows = 4:5)
  expect_equal(df$id, c("d", "e"))
  expect_equal(df$num, c(NA, 5.5))
  expect_equal(df$int, c(4L, NA))
  expect_equal(df$flag, c(NA, TRUE))
  expect_equal(df$cat, factor(c("y", NA), levels = c("x", "y")))
  expect_equal(as.character(df$cat2), c("z", "x"))
  expect_equal(unname(df$pt), matrix(c(7.5, 8.5, 9.5, 10.5), 2))
  expect_equal(dim(df$line[[1L]]), c(0L, 2L))
  expect_equal(unname(df$line[[2L]]), matrix(1:6 + 0.5, 3))
  expect_equal(unname(df$poly[[1L]][[1L]]), square + 10)
  expect_length(df$poly[[2L]], 0L)
  expect_equal(df$hourly, matrix(as.numeric(13:20), 2))
})

test_that("append() leaves the existing rows alone", {
  tbl <- full_table()
  before <- tbl$read()
  tbl$append(full_rows())
  expect_equal(tbl$read(rows = 1:3), before)
})

test_that("append() grows the arrays", {
  tbl <- full_table()
  tbl$append(full_rows())
  expect_equal(tbl$column_node("id")$shape, 5L)
  expect_equal(tbl$column_node("hourly")$shape, c(5L, 4L))
  expect_equal(tbl$column_node("line")$children$geom_offsets$shape, 6L)
  expect_equal(tbl$column_node("poly")$children$ring_offsets$shape, 5L)
})

test_that("append() accepts a data.frame", {
  tbl <- full_table()
  tbl$append(tbl$read(rows = c(3, 1)))
  expect_equal(tbl$read(rows = 4:5), tbl$read(rows = c(3, 1)))
})

test_that("append() accepts the columns in any order", {
  tbl <- new_table()
  tbl$add_column("a", 1:2)
  tbl$add_column("b", c("x", "y"))
  tbl$append(list(b = "z", a = 3L))
  expect_equal(tbl$read()$b, c("x", "y", "z"))
})

test_that("append() adds new categories", {
  tbl <- full_table()
  tbl$append(full_rows())
  expect_equal(as.character(tbl$column_node("cat2")$children$categories$read()), c("x", "y", "z"))
  tbl$append(lapply(tbl$read(rows = 1), function(x) x))
  tbl2 <- new_table()
  tbl2$add_column("f", factor(c("a", "b")))
  tbl2$append(list(f = factor("c")))
  expect_equal(as.character(tbl2$column_node("f")$attribute("table:categories")), c("a", "b", "c"))
  expect_equal(tbl2$read_column("f"), factor(c("a", "b", "c")))
})

test_that("append() rejects new categories for ordered categories", {
  tbl <- new_table()
  tbl$add_column("f", factor("a", levels = c("a", "b"), ordered = TRUE))
  tbl$append(list(f = "b"))
  expect_error(tbl$append(list(f = "c")), "ordered categories")
  expect_equal(tbl$nrow, 2L)
})

test_that("append() extends the deletion vector", {
  tbl <- full_table()
  tbl$delete(2)
  tbl$append(full_rows())
  expect_equal(tbl$nrow, 4L)
  expect_equal(tbl$node$children[["_deleted"]]$shape, 5L)
  expect_equal(tbl$read_column("id"), c("a", "c", "d", "e"))
})

test_that("append() of no rows does nothing", {
  tbl <- full_table()
  rows <- lapply(full_rows(), function(x) .rows_take(x, integer(0)))
  tbl$append(rows)
  expect_equal(tbl$nrow, 3L)
})

test_that("append() validates all columns before writing", {
  tbl <- full_table()
  rows <- full_rows()
  rows$hourly <- matrix(1, 2, 3)
  expect_error(tbl$append(rows), "Column \"hourly\" needs data with dimensions \\(rows, 4\\)")
  expect_equal(tbl$column_node("id")$shape, 3L)
})

test_that("append() requires exactly the columns of the table", {
  tbl <- full_table()
  rows <- full_rows()
  expect_error(tbl$append(rows[-1L]), "exactly the columns of the table")
  expect_error(tbl$append(c(rows, list(x = 1:2))), "exactly the columns")
  expect_error(tbl$append(unname(rows)), "exactly the columns")
  expect_error(tbl$append(1:3), "exactly the columns")
  expect_error(new_table()$append(rows), "does not hold a table")
})

test_that("append() requires the same number of rows in every column", {
  tbl <- full_table()
  rows <- full_rows()
  rows$num <- 1
  expect_error(tbl$append(rows), "Column \"num\" must have 2 rows")
})

test_that("append() requires a missing value for NA", {
  tbl <- new_table()
  tbl$add_column("l", c(TRUE, FALSE))
  expect_error(tbl$append(list(l = NA)), "Column \"l\" has no missing value")
})

test_that("append() requires data that fits the column", {
  tbl <- new_table()
  tbl$add_column("i", 1:2)
  tbl$add_column("s", c("a", "b"))
  tbl$add_column("l", c(TRUE, FALSE))
  ok <- list(i = 3L, s = "c", l = TRUE)
  with <- function(nm, x) { ok[[nm]] <- x; ok }
  expect_error(tbl$append(with("i", 1.5)), "cannot store numeric data in data type int32")
  expect_error(tbl$append(with("i", "a")), "cannot store character data")
  expect_error(tbl$append(with("s", 1)), "cannot store numeric data in data type string")
  expect_error(tbl$append(with("l", 1)), "cannot store numeric data in data type bool")
  expect_error(tbl$append(with("i", factor("a"))), "cannot store factor data")
  tbl$append(with("i", 3))
  expect_equal(tbl$read_column("i"), 1:3)
})

# full_rows() with column `nm` replaced by `x`
rows_with <- function(nm, x) {
  rows <- full_rows()
  rows[[nm]] <- x
  rows
}

test_that("append() accepts a logical NA in any column with a missing value", {
  tbl <- new_table()
  tbl$add_column("i", 1:2)
  tbl$add_column("d", c(1.5, 2.5))
  tbl$add_column("s", c("a", NA))
  tbl$append(list(i = NA, d = NA, s = NA))
  expect_equal(tbl$read(rows = 3), data.frame(i = NA_integer_, d = NA_real_, s = NA_character_))
})

test_that("append() requires valid geometries", {
  tbl <- full_table()
  expect_error(tbl$append(rows_with("line", 1:2)), "needs a list of geometries")
  expect_error(tbl$append(rows_with("line", list(matrix(1:3, 1), NULL))), "needs vertices with 2 coordinates")
  expect_error(tbl$append(rows_with("line", list(matrix(c(1, NA), 1), NULL))), "numeric matrices without missing values")
  expect_error(tbl$append(rows_with("poly", 1:2)), "needs a list of geometries")
  expect_error(tbl$append(rows_with("poly", list(square, NULL))), "polygons as lists of rings")
  expect_error(tbl$append(rows_with("poly", list(list(square[-5, ]), NULL))), "must be closed")
  expect_equal(tbl$nrow, 3L)
})

test_that("append() orders coordinates by the axes of the column", {
  tbl <- new_table()
  tbl$add_column("p", cbind(1, 2), axes = c("x", "y"))
  tbl$add_column("l", list(cbind(1:2, 3:4)), axes = c("x", "y"))
  tbl$append(list(p = cbind(y = 20, x = 10), l = list(cbind(y = 3:4 + 0, x = 1:2 + 0))))
  expect_equal(unname(tbl$read_column("p")[2, ]), c(10, 20))
  expect_equal(unname(tbl$read_column("l")[[2L]]), cbind(1:2, 3:4) + 0)
})

test_that("append() to a categorical column checks the data type of the codes", {
  tbl <- new_table()
  tbl$add_column("f", factor(sprintf("c%03d", 1:127)), encoding = "categorical")
  tbl$append(list(f = "new1"))
  expect_error(tbl$append(list(f = "new2")), "too many categories for data type int8")
  tbl2 <- new_table()
  tbl2$add_column("f", factor(sprintf("c%03d", 1:127)))
  expect_error(tbl2$append(list(f = c("new1", "new2"))), "too many categories for data type int8")
})

test_that("append() requires factor or character data for categories", {
  tbl <- new_table()
  tbl$add_column("f", factor("a"))
  expect_error(tbl$append(list(f = 1)), "needs factor or character data")
})

test_that("columns with an unknown encoding cannot be appended to", {
  grp <- zarr::create_zarr()$add_group("/", "t")
  raw_array(grp, "w", 1:2, "int32", list(`table:encoding-type` = "wkb"))
  tbl <- raw_table(grp, "w")
  expect_error(tbl$append(list(w = 3L)), "unknown encoding and cannot be written")
})

test_that("NA is written as the missing value of the column", {
  grp <- zarr::create_zarr()$add_group("/", "t")
  raw_array(grp, "a", c(1L, 2L), "int32", list(`table:missing_value` = 99L))
  raw_array(grp, "b", c(1, 2), "float64", list(`table:missing_value` = "NaN"))
  tbl <- raw_table(grp, c("a", "b"))
  tbl$append(list(a = NA_integer_, b = 3))
  expect_equal(as.integer(grp$children$a$read()), c(1L, 2L, 99L))
  expect_equal(tbl$read_column("a"), c(1L, 2L, NA))
  expect_error(tbl$append(list(a = 1L, b = NA)), "missing value NaN but another fill value")
})

test_that("NA is written as the missing value of an int64 column", {
  skip_if_not_installed("bit64")
  grp <- zarr::create_zarr()$add_group("/", "t")
  raw_array(grp, "a", bit64::as.integer64(1:2), "int64", list(`table:missing_value` = -1L))
  tbl <- raw_table(grp, "a")
  tbl$append(list(a = c(NA, 7)))
  expect_equal(as.numeric(grp$children$a$read()), c(1, 2, -1, 7))
})

test_that("inline categories may hold the values themselves when appending", {
  grp <- zarr::create_zarr()$add_group("/", "t")
  raw_array(grp, "a", c("wet", "dry"), "string", list(`table:categories` = list("dry", "wet")))
  tbl <- raw_table(grp, "a")
  tbl$append(list(a = "hot"))
  expect_equal(as.character(grp$children$a$read()), c("wet", "dry", "hot"))
  expect_equal(tbl$read_column("a"), factor(c("wet", "dry", "hot"), levels = c("dry", "wet", "hot")))
})

# ==== Updating ================================================================

test_that("update() changes values of rows", {
  tbl <- full_table()
  tbl$update(list(id = c("C", "A"), num = c(NA, 9)), rows = c(3, 1))
  expect_equal(tbl$read_column("id"), c("A", "b", "C"))
  expect_equal(tbl$read_column("num"), c(9, NA, NA))
})

test_that("update() recycles a single value", {
  tbl <- long_table()
  tbl$update(list(d = 0, m = matrix(c(1, 2), 1)), rows = c(2, 9, 10))
  expect_equal(tbl$read_column("d")[c(1, 2, 9, 10)], c(0.5, 0, 0, 0))
  expect_equal(tbl$read_column("m", rows = 9), matrix(c(1, 2), 1))
})

test_that("update() changes every kind of column", {
  tbl <- full_table()
  tbl$update(list(flag = TRUE, cat = "z", cat2 = factor("y"), pt = cbind(x = 0, y = 0),
                  hourly = matrix(0, 1, 4)), rows = 2)
  df <- tbl$read(rows = 2)
  expect_true(df$flag)
  expect_equal(as.character(df$cat), "z")
  expect_equal(as.character(df$cat2), "y")
  expect_equal(unname(df$pt[1, ]), c(0, 0))
  expect_equal(df$hourly, matrix(0, 1, 4))
})

test_that("update() writes geometries of the same size in place", {
  tbl <- long_table(ragged = TRUE)
  before <- tbl$read(c("l", "g"))
  coords <- tbl$column_node("l")$children$coords$shape
  new_l <- lapply(before$l[c(2, 7)], function(m) m * 10)
  new_g <- lapply(before$g[c(2, 7)], function(p) lapply(p, function(r) r + 100))
  tbl$update(list(l = new_l, g = new_g), rows = c(2, 7))
  after <- tbl$read(c("l", "g"))
  expect_equal(unname(after$l[[7L]]), unname(new_l[[2L]]))
  expect_equal(unname(after$g[[2L]][[1L]]), unname(new_g[[1L]][[1L]]))
  expect_equal(after$l[-c(2, 7)], before$l[-c(2, 7)])
  expect_equal(tbl$column_node("l")$children$coords$shape, coords)
})

test_that("update() rewrites geometries of another size", {
  tbl <- long_table(ragged = TRUE)
  before <- tbl$read(c("l", "g"))
  tbl$update(list(l = list(matrix(0, 10, 2), NULL), g = list(NULL, list(square, square + 1, triangle))),
             rows = c(3, 12))
  after <- tbl$read(c("l", "g"))
  expect_equal(dim(after$l[[3L]]), c(10L, 2L))
  expect_equal(dim(after$l[[12L]]), c(0L, 2L))
  expect_length(after$g[[3L]], 0L)
  expect_length(after$g[[12L]], 3L)
  expect_equal(after$l[-c(3, 12)], before$l[-c(3, 12)])
  expect_equal(after$g[-c(3, 12)], before$g[-c(3, 12)])
  expect_equal(tbl$column_node("l")$children$coords$shape[1L],
               sum(vapply(after$l, nrow, integer(1))))
})

test_that("update() of geometries can shrink the coordinates", {
  tbl <- long_table(ragged = TRUE)
  tbl$update(list(l = list(matrix(0, 2, 2)), g = list(NULL)), rows = 1:20)
  expect_equal(tbl$column_node("l")$children$coords$shape[1L], 40L)
  expect_equal(tbl$column_node("g")$children$coords$shape[1L], 1L)
  expect_equal(tbl$column_node("g")$children$ring_offsets$shape, 1L)
})

test_that("update() skips deleted rows", {
  tbl <- long_table()
  tbl$delete(1)
  tbl$update(list(i = 0L), rows = 1)
  expect_equal(tbl$read_column("i", rows = 1:2), c(0L, 3L))
})

test_that("update() validates all columns before writing", {
  tbl <- full_table()
  expect_error(tbl$update(list(id = "z", int = "x"), rows = 1), "Column \"int\" cannot store")
  expect_equal(tbl$read_column("id", rows = 1), "a")
})

test_that("update() validates its arguments", {
  tbl <- full_table()
  expect_error(tbl$update(1), "named list or a data.frame")
  expect_error(tbl$update(list(1)), "named list or a data.frame")
  expect_error(tbl$update(list(nope = 1)), "Column \"nope\" is not in the table")
  expect_error(tbl$update(list(id = c("a", "b")), rows = 1:3), "must have 3 rows")
  expect_error(tbl$update(list(id = "a"), rows = 4), "between 1 and 3")
  expect_error(new_table()$update(list(a = 1)), "does not hold a table")
})

test_that("update() of no rows does nothing", {
  tbl <- full_table()
  tbl$update(list(id = character(0)), rows = integer(0))
  expect_equal(tbl$read_column("id"), c("a", "b", "c"))
})

test_that("update() of a nullable column sets the mask", {
  tbl <- full_table()
  tbl$update(list(flag = c(NA, FALSE)), rows = c(1, 2))
  expect_equal(tbl$read_column("flag"), c(NA, FALSE, FALSE))
})

# ==== Version =================================================================

test_that("the version counts changes to rows and columns", {
  tbl <- new_table()
  expect_equal(tbl$version, 0L)
  tbl$add_column("a", 1:3)
  tbl$add_column("b", 1:3)
  tbl$append(list(a = 4L, b = 4L))
  tbl$delete(1)
  tbl$compact()
  tbl$remove_column("b")
  expect_equal(tbl$version, 6L)
  tbl$update(list(a = 0L), rows = 1)
  tbl$select(a > 0)
  expect_equal(tbl$version, 6L)
})
