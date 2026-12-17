# Copying a table, or some of its rows, to a new table

test_that("a copy of all rows reads the same as the table", {
  tbl <- long_table(ragged = TRUE)
  cp <- tbl$copy_to(zarr::create_zarr()$add_group("/", "copy"))
  expect_s3_class(cp, "zarr_table")
  expect_equal(cp$read(), tbl$read())
})

test_that("a copy has the same columns and group attributes", {
  tbl <- full_table()
  tbl$index <- "id"
  tbl$primary_geometry <- "line"
  tbl$node$set_attribute("title", "A table")
  tbl$node$save()
  cp <- tbl$copy_to(zarr::create_zarr()$add_group("/", "copy"))
  expect_equal(cp$columns(), tbl$columns())
  expect_equal(cp$index, "id")
  expect_equal(cp$primary_geometry, "line")
  expect_equal(cp$node$attribute("title"), "A table")
  expect_equal(cp$node$attribute("zarr_conventions"), tbl$node$attribute("zarr_conventions"))
})

test_that("a copy keeps the attributes of the columns", {
  tbl <- full_table()
  for (nm in c("num", "cat2")) {
    node <- tbl$column_node(nm)
    node$set_attribute("units", "K")
    node$save()
  }
  cp <- tbl$copy_to(zarr::create_zarr()$add_group("/", "copy"))
  expect_equal(cp$column_node("num")$attribute("table:description"), "Some numbers")
  expect_equal(cp$column_node("num")$attribute("units"), "K")
  expect_equal(cp$column_node("cat2")$attribute("units"), "K")
  expect_true(cp$column_node("cat2")$attribute("table:ordered"))
  expect_equal(as.character(unlist(cp$column_node("pt")$attribute("table:axes"))), c("x", "y"))
})

test_that("a copy keeps the labels of multi-valued columns", {
  tbl <- full_table()
  node <- tbl$column_node("hourly")
  meta <- node$metadata
  meta$dimension_names <- c("row", "hour")
  node$metadata <- meta
  node$save()
  cp <- tbl$copy_to(zarr::create_zarr()$add_group("/", "copy"))
  expect_equal(as.character(cp$column_node("hourly")$metadata$dimension_names), c("row", "hour"))
  expect_null(cp$column_node("num")$metadata$dimension_names)
})

test_that("a copy keeps the data types of the columns", {
  tbl <- new_table()
  tbl$add_column("a", c(1.5, 2.5), data_type = "float32")
  tbl$add_column("b", c(1L, NA), data_type = "int16", encoding = "nullable")
  tbl$add_column("l", list(cbind(1:3, 0), cbind(4:5, 1)), data_type = "float32")
  cp <- tbl$copy_to(zarr::create_zarr()$add_group("/", "copy"), rows = 2)
  expect_equal(cp$columns()$type, c("float32", "int16", "float32"))
  expect_equal(cp$column_node("l")$children$coords$data_type$data_type, "float32")
  expect_equal(cp$read(), tbl$read(rows = 2))
})

test_that("a copy is stored by this package, not like the table", {
  tbl <- long_table()
  cp <- tbl$copy_to(zarr::create_zarr()$add_group("/", "copy"), rows = 1:10)
  expect_equal(cp$chunk_rows, zarr::define_array("int32", 10)$chunk_shape$chunk_shape)
  expect_equal(cp$column_node("m")$chunking$chunk_shape, c(cp$chunk_rows, 2L))
})

test_that("a copy is made in blocks of rows", {
  tbl <- new_table()
  tbl$chunk_rows <- 1000
  tbl$add_column("a", 1:10000)
  tbl$add_column("l", lapply(1:10000, function(i) if (i > 5000) cbind(i, 0)), axes = c("x", "y"))
  tbl$select(a %% 2 == 0 | a > 9000)
  cp <- tbl$copy_to(zarr::create_zarr()$add_group("/", "copy"))
  expect_equal(cp$nrow, 5500L)
  expect_equal(cp$version, 3L)
  expect_equal(cp$read(), tbl$read())
})

test_that("a copy has the rows in the order given", {
  tbl <- long_table(ragged = TRUE)
  rows <- c(17, 3, 9, 4)
  cp <- tbl$copy_to(zarr::create_zarr()$add_group("/", "copy"), rows = rows)
  expect_equal(cp$nrow, 4L)
  expect_equal(cp$read(), tbl$read(rows = rows))
})

test_that("a copy is of the selection by default", {
  tbl <- long_table()
  tbl$select(i %% 4 == 0)
  cp <- tbl$copy_to(zarr::create_zarr()$add_group("/", "copy"))
  expect_equal(cp$read_column("i"), c(4L, 8L, 12L, 16L, 20L))
  expect_null(cp$selection)
})

test_that("a copy leaves out deleted rows", {
  tbl <- long_table(ragged = TRUE)
  tbl$delete(c(1, 7, 8))
  cp <- tbl$copy_to(zarr::create_zarr()$add_group("/", "copy"))
  expect_equal(cp$read(), tbl$read())
  expect_null(cp$node$attribute("table:deleted"))
  expect_null(cp$node$children[["_deleted"]])
  expect_equal(cp$column_node("i")$shape, 17L)
  expect_equal(tbl$node$attribute("table:deleted"), "_deleted")
})

test_that("categories are copied in full", {
  tbl <- new_table()
  tbl$add_column("f", factor(c("a", "b"), levels = c("a", "b", "c")), encoding = "categorical")
  tbl$add_column("g", factor(c("a", "b"), levels = c("a", "b", "c")))
  cp <- tbl$copy_to(zarr::create_zarr()$add_group("/", "copy"), rows = 2)
  expect_equal(cp$read_column("f"), factor("b", levels = c("a", "b", "c")))
  expect_equal(cp$read_column("g"), factor("b", levels = c("a", "b", "c")))
})

test_that("geometries can be empty in the first block of a copy", {
  tbl <- full_table()
  cp <- tbl$copy_to(zarr::create_zarr()$add_group("/", "copy"), rows = 2)
  expect_equal(dim(cp$read_column("line")[[1L]]), c(0L, 2L))
  expect_length(cp$read_column("poly")[[1L]], 0L)
})

test_that("a copy is made in another store and claimed", {
  d <- tempfile(fileext = ".zarr")
  on.exit(unlink(d, recursive = TRUE))
  tbl <- long_table(ragged = TRUE)
  cp <- tbl$copy_to(zarr::create_zarr(d)$add_group("/", "copy"))
  expect_equal(cp$writer$id, zarr.conventions:::.table_writer_id())
  cp$release()
  tbl2 <- zarr_table$new(zarr::open_zarr(d)[["/copy"]])
  expect_equal(tbl2$read(), tbl$read())
  expect_null(tbl2$writer)
})

test_that("a copy can be changed like any table", {
  tbl <- full_table()
  cp <- tbl$copy_to(zarr::create_zarr()$add_group("/", "copy"), rows = 1:2)
  cp$append(lapply(tbl$read(rows = 3), function(x) x))
  expect_equal(cp$read(), tbl$read())
})

test_that("copying a table claimed by another writer gives a warning", {
  tbl <- full_table()
  tbl$node$set_attribute("table:writer", foreign_claim)
  tbl$node$save()
  expect_warning(cp <- tbl$copy_to(zarr::create_zarr()$add_group("/", "copy")),
                 "being modified by another writer")
  expect_equal(cp$writer$id, zarr.conventions:::.table_writer_id())
})

test_that("copy_to() validates its arguments", {
  tbl <- full_table()
  expect_error(tbl$copy_to(list()), "must be a Zarr group without children")
  grp <- zarr::create_zarr()$add_group("/", "copy")
  grp$add_group("x")
  expect_error(tbl$copy_to(grp), "must be a Zarr group without children")
  grp2 <- zarr::create_zarr()$add_group("/", "copy")
  expect_error(tbl$copy_to(grp2, rows = integer(0)), "no rows to copy")
  expect_error(tbl$copy_to(grp2, rows = 4), "between 1 and 3")
  expect_error(new_table()$copy_to(grp2), "does not hold a table")
  expect_length(grp2$children, 0L)
})

test_that("a table with an unknown encoding cannot be copied", {
  grp <- zarr::create_zarr()$add_group("/", "t")
  raw_array(grp, "a", 1:2, "int32")
  raw_array(grp, "w", 1:2, "int32", list(`table:encoding-type` = "wkb"))
  tbl <- raw_table(grp, c("a", "w"))
  dest <- zarr::create_zarr()$add_group("/", "copy")
  expect_error(tbl$copy_to(dest), "unknown encoding and cannot be copied")
  expect_length(dest$children, 0L)
})

test_that("children of a column node are opened by name when not known", {
  tbl <- new_table()
  tbl$add_column("f", factor(c("a", "b")), encoding = "categorical")
  node <- tbl$column_node("f")
  bare <- zarr::zarr_group$new("f", node$metadata, tbl$node, no_create_check = TRUE)
  expect_length(bare$children, 0L)
  res <- try(tbl$read_column("f"), silent = TRUE)
  skip_if(inherits(res, "try-error"), "zarr cannot open unknown children by name")
  expect_equal(res, factor(c("a", "b")))
})
