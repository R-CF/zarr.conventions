# Printing tables and cursors

# The printed lines of an object
printed <- function(x, ...) {
  capture.output(print(x, ...))
}

# The printed lines of a table below its header: names, types, rows, footer
body <- function(x, ...) {
  out <- printed(x, ...)
  out[!grepl("^# (Zarr|Index|Primary|Selection|Deleted|Claimed)", out)]
}

test_that("print() shows the size of the table", {
  out <- printed(full_table())
  expect_equal(out[1L], "# Zarr table /t: 3 rows x 10 columns")
})

test_that("print() shows the names and types of the columns", {
  old <- options(width = 200)
  on.exit(options(old))
  out <- body(full_table())
  expect_match(out[1L], "id\\s+num\\s+int\\s+flag\\s+cat\\s+cat2\\s+pt\\s+line\\s+poly\\s+hourly")
  expect_match(out[2L], "<string>\\s+<float64>\\s+<int32>\\s+<bool>\\s+<cat>\\s+<ord>\\s+<point xy>\\s+<linestring xy>\\s+<polygon xy>\\s+<float64\\[4\\]>")
})

test_that("print() shows the values of the rows", {
  old <- options(width = 200)
  on.exit(options(old))
  out <- body(full_table())
  expect_match(out[3L], "^1 a\\s+1.5\\s+1\\s+TRUE\\s+x\\s+x\\s+\\(1.5 4.5\\)\\s+<3 vertices>\\s+<2 rings, 9 vertices>\\s+\\(1 4 7 10\\)$")
  expect_match(out[4L], "^2 b\\s+NA\\s+NA\\s+NA\\s+NA\\s+y\\s+\\(2.5 5.5\\)\\s+EMPTY\\s+EMPTY")
  expect_match(out[5L], "<2 vertices>\\s+<1 ring, 4 vertices>")
})

test_that("print() shows a single vertex", {
  tbl <- new_table()
  tbl$add_column("l", list(cbind(1, 2)))
  expect_match(body(tbl)[3L], "<1 vertex>")
})

test_that("print() shows the first and last rows of a long table", {
  tbl <- new_table()
  tbl$add_column("i", 1:30)
  out <- body(tbl)
  expect_length(out, 2L + 11L)
  expect_match(out[3L], "^\\s+1\\s+1$")
  expect_match(out[8L], "^\\.\\.\\.$")
  expect_match(out[13L], "^\\s30\\s+30$")
  expect_length(body(tbl, n = 30), 2L + 30L)
})

test_that("print() lists the columns that do not fit", {
  old <- options(width = 30)
  on.exit(options(old))
  out <- body(full_table())
  expect_match(out[length(out)], "^# \\d+ more columns: .*hourly <float64\\[4\\]>$")
  expect_true(all(nchar(out[1:5]) <= 30L))
})

test_that("print() shows the first column even when it is wide", {
  old <- options(width = 10)
  on.exit(options(old))
  tbl <- new_table()
  tbl$add_column("a_long_column_name", 1:2)
  tbl$add_column("b", 1:2)
  out <- body(tbl)
  expect_match(out[1L], "a_long_column_name")
  expect_equal(out[length(out)], "# 1 more column: b <int32>")
})

test_that("print() cuts long cells", {
  tbl <- new_table()
  tbl$add_column("s", strrep("x", 40))
  out <- body(tbl)
  expect_match(out[3L], paste0("^1 ", strrep("x", 21), "\\.\\.\\.$"))
})

test_that("print() shows the properties of the table", {
  tbl <- full_table()
  tbl$index <- "id"
  tbl$primary_geometry <- "pt"
  tbl$select(int > 0)
  tbl$delete(2)
  out <- printed(tbl)
  expect_equal(out[1:6], c("# Zarr table /t: 2 rows x 10 columns", "# Index: id",
                           "# Primary geometry: pt", "# Selection: 2 rows",
                           "# Deleted, not yet compacted: 1 row", "# Claimed by this R session"))
})

test_that("print() shows the claim of another writer", {
  tbl <- full_table()
  tbl$node$set_attribute("table:writer", foreign_claim)
  tbl$node$save()
  expect_true("# Claimed by another writer: someone else, since 2026-01-01T00:00:00Z" %in% printed(tbl))
})

test_that("print() of a table with one row and one column", {
  tbl <- new_table()
  tbl$add_column("a", "x")
  tbl$release()
  expect_equal(printed(tbl), c("# Zarr table /t: 1 row x 1 column", "  a", "  <string>", "1 x"))
})

test_that("print() shows inline and nullable types", {
  tbl <- new_table()
  tbl$add_column("f", factor("a", ordered = TRUE))
  tbl$add_column("n", NA_integer_, encoding = "nullable", data_type = "int16")
  expect_match(body(tbl)[2L], "<ord>\\s+<int16>")
})

test_that("print() shows columns that cannot be read", {
  grp <- zarr::create_zarr()$add_group("/", "t")
  raw_array(grp, "a", 1:2, "int32")
  raw_array(grp, "w", 1:2, "int32", list(`table:encoding-type` = "wkb"))
  tbl <- raw_table(grp, c("a", "w"))
  grp$set_attribute("table:columns", list(list(name = "a", node = "a"), list(name = "w", node = "w"),
                                          list(name = "m", node = "gone")))
  grp$save()
  out <- body(tbl)
  expect_match(out[2L], "<int32>\\s+<wkb\\?>\\s+<missing>")
  expect_match(out[3L], "^1\\s+1 \\?\\s+\\?$")
})

test_that("print() of a table without rows", {
  tbl <- raw_table(zarr::create_zarr()$add_group("/", "t"), list())
  expect_equal(printed(tbl), "# Zarr table /t: 0 rows x 0 columns")
})

test_that("print() of an instance without a table", {
  expect_equal(printed(zarr_table$new()), "# Zarr table without a group")
  expect_equal(printed(new_table()), "# Zarr group /t without a table")
})

test_that("print() returns the table invisibly", {
  tbl <- full_table()
  capture.output(expect_invisible(print(tbl)))
  capture.output(res <- print(tbl))
  expect_identical(res, tbl)
})

test_that("ztable() prints like the table it creates", {
  grp <- zarr::create_zarr()$add_group("/", "z")
  tbl <- ztable(grp)
  expect_s3_class(tbl, "zarr_table")
  tbl$add_column("a", 1:2)
  expect_equal(printed(tbl)[1L], "# Zarr table /z: 2 rows x 1 column")
})

# ==== Cursor ==================================================================

test_that("print() shows the cursor before the first row", {
  cur <- full_table()$cursor(c("id", "num"))
  expect_equal(printed(cur), c("# Cursor on Zarr table /t: 3 rows, columns id, num",
                               "# Before the first row"))
})

test_that("print() shows the current row of the cursor", {
  tbl <- full_table()
  cur <- tbl$cursor("id", rows = c(3, 2))
  cur$move_next()
  expect_equal(printed(cur), c("# Cursor on Zarr table /t: 2 rows, column id",
                               "# On row 1 of 2: row 3 of the table",
                               "  id", "  <string>", "3 c"))
})

test_that("print() shows the rows marked for deletion", {
  cur <- full_table()$cursor("id")
  cur$move_next()
  cur$delete()
  expect_true("# Marked for deletion: 1 row" %in% printed(cur))
  cur$move_next()
  cur$delete()
  expect_true("# Marked for deletion: 2 rows" %in% printed(cur))
})

test_that("print() shows the cursor after the last row", {
  cur <- full_table()$cursor("id", rows = 1)
  cur$move_next()
  cur$move_next()
  expect_equal(printed(cur)[2L], "# After the last row")
})

test_that("print() shows a closed cursor", {
  cur <- full_table()$cursor("id")
  cur$move_next()
  cur$delete()
  cur$close()
  expect_equal(printed(cur), c("# Cursor on Zarr table /t: 3 rows, column id", "# Closed"))
})

test_that("print() shows an invalid cursor", {
  tbl <- full_table()
  cur <- tbl$cursor("id")
  cur$move_next()
  tbl$delete(3)
  expect_equal(printed(cur)[2L], "# Invalid: the rows or columns of the table have changed")
  expect_length(printed(cur), 2L)
})

test_that("print() shows geometries of the current row", {
  cur <- full_table()$cursor(c("line", "poly"))
  cur$move_next()
  expect_match(printed(cur)[5L], "^1 <3 vertices>\\s+<2 rings, 9 vertices>$")
})

test_that("print() returns the cursor invisibly", {
  cur <- full_table()$cursor()
  capture.output(expect_invisible(print(cur)))
})
