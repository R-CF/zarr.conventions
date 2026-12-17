# Cursors on a table

test_that("a cursor steps through all rows", {
  tbl <- full_table()
  cur <- tbl$cursor()
  expect_s3_class(cur, "zarr_table_cursor")
  expect_equal(cur$length, 3L)
  expect_equal(cur$position, 0L)
  ids <- character(0)
  while (cur$move_next()) ids <- c(ids, cur$values$id)
  expect_equal(ids, c("a", "b", "c"))
  expect_equal(cur$position, 4L)
  expect_false(cur$move_next())
  expect_equal(cur$position, 4L)
})

test_that("a cursor reads the given columns", {
  tbl <- full_table()
  cur <- tbl$cursor(c("num", "line"))
  cur$move_next()
  v <- cur$values
  expect_equal(names(v), c("num", "line"))
  expect_equal(nrow(v), 1L)
  expect_equal(v$num, 1.5)
})

test_that("a cursor steps through the selection by default", {
  tbl <- full_table()
  tbl$selection <- c(3, 1)
  cur <- tbl$cursor("id")
  cur$move_next()
  expect_equal(cur$row, 3L)
  expect_equal(cur$values$id, "c")
})

test_that("a cursor steps through given rows", {
  tbl <- full_table()
  cur <- tbl$cursor("id", rows = c(2, 3))
  cur$move_next()
  cur$move_next()
  expect_equal(cur$values$id, "c")
})

test_that("a cursor reads rows across blocks", {
  tbl <- long_table()
  cur <- tbl$cursor("i")
  i <- integer(0)
  while (cur$move_next()) i <- c(i, cur$values$i)
  expect_equal(i, 1:20)
})

test_that("row is NA when the cursor is not on a row", {
  tbl <- full_table()
  cur <- tbl$cursor()
  expect_true(is.na(cur$row))
  expect_error(cur$values, "not on a row")
  expect_error(cur$update(list(id = "x")), "not on a row")
  expect_error(cur$delete(), "not on a row")
})

test_that("reset() moves the cursor before the first row", {
  tbl <- full_table()
  cur <- tbl$cursor("id")
  cur$move_next()
  cur$move_next()
  cur$reset()
  expect_equal(cur$position, 0L)
  cur$move_next()
  expect_equal(cur$values$id, "a")
})

test_that("fetch() reads the next rows", {
  tbl <- long_table()
  cur <- tbl$cursor("i")
  expect_equal(cur$fetch(4)$i, 1:4)
  expect_equal(cur$position, 4L)
  expect_equal(cur$values$i, 4L)
  expect_equal(cur$fetch()$i, 5L)
  expect_equal(cur$fetch(100)$i, 6:20)
  expect_equal(nrow(cur$fetch()), 0L)
  expect_equal(cur$position, 20L)
  expect_error(cur$fetch(0), "positive number")
})

test_that("update() changes the current row", {
  tbl <- full_table()
  cur <- tbl$cursor(c("id", "num"))
  cur$move_next()
  cur$move_next()
  cur$update(list(num = 2.5))
  expect_equal(cur$values$num, 2.5)
  expect_equal(tbl$read_column("num"), c(1.5, 2.5, 3))
})

test_that("delete() marks rows that are deleted on close()", {
  tbl <- full_table()
  cur <- tbl$cursor("id")
  while (cur$move_next())
    if (cur$values$id != "b") cur$delete()
  expect_equal(cur$marked, c(1L, 3L))
  expect_equal(tbl$nrow, 3L)
  cur$close()
  expect_true(cur$closed)
  expect_equal(tbl$read_column("id"), "b")
})

test_that("a row is marked only once", {
  tbl <- full_table()
  cur <- tbl$cursor("id")
  cur$move_next()
  cur$delete()
  cur$delete()
  expect_equal(cur$marked, 1L)
})

test_that("a closed cursor cannot be used", {
  tbl <- full_table()
  cur <- tbl$cursor()
  cur$close()
  expect_error(cur$move_next(), "cursor is closed")
  expect_error(cur$values, "cursor is closed")
  expect_silent(cur$close())
})

test_that("a cursor becomes invalid when the table changes", {
  tbl <- full_table()
  cur <- tbl$cursor("id")
  cur$move_next()
  tbl$delete(3)
  expect_error(cur$move_next(), "have changed since the cursor was created")
  expect_error(cur$reset(), "have changed")
  expect_error(cur$fetch(), "have changed")
  expect_silent(cur$close())
})

test_that("marked rows are not deleted when the table has changed", {
  tbl <- full_table()
  cur <- tbl$cursor("id")
  cur$move_next()
  cur$delete()
  tbl$append(tbl$read(rows = 1))
  expect_error(cur$close(), "have changed")
  expect_equal(tbl$nrow, 4L)
})

test_that("changing values through the table does not invalidate a cursor", {
  tbl <- full_table()
  cur <- tbl$cursor("id")
  tbl$update(list(id = "z"), rows = 1)
  expect_true(cur$move_next())
})

test_that("cursor() validates its arguments", {
  tbl <- full_table()
  expect_error(tbl$cursor("nope"), "is not in the table")
  expect_error(tbl$cursor(rows = 4), "between 1 and 3")
  expect_error(new_table()$cursor(), "does not hold a table")
})
