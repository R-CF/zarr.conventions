# ==== Identity and registration ===============================================

test_that("table convention has its identity", {
  tbl <- zarr_table$new()
  expect_equal(tbl$name, "table")
  expect_equal(tbl$uuid, "d517ea5f-92bb-4df1-8bbf-db736286a307")
  expect_match(tbl$schema, "zarr_convention_table/.*/schema.json$")
  expect_match(tbl$spec, "zarr_convention_table/.*/README.md$")
  expect_null(tbl$node)
})

test_that("table is registered with zarr by this package", {
  cv <- zarr::zarr_conventions(details = TRUE)
  expect_equal(cv$owner[cv$name == "table"], "zarr.conventions")
})

test_that("new() accepts a group and rejects anything else", {
  grp <- zarr::create_zarr()$add_group("/", "t")
  expect_identical(zarr_table$new(grp)$node, grp)
  expect_error(zarr_table$new(list()), "must be a Zarr group")
  arr <- grp$add_array("a", zarr::define_array("int32", 3))
  expect_error(zarr_table$new(arr), "must be a Zarr group")
})

test_that("methods require a group", {
  tbl <- zarr_table$new()
  expect_error(tbl$columns(), "no group")
  expect_error(tbl$add_column("a", 1:3), "no group")
  expect_error(tbl$read(), "no group")
  expect_error(tbl$is_table, "no group")
  expect_error(tbl$chunk_rows, "no group")
})

test_that("methods that read require a table", {
  tbl <- new_table()
  expect_false(tbl$is_table)
  expect_equal(nrow(tbl$columns()), 0L)
  expect_error(tbl$read(), "does not hold a table")
  expect_error(tbl$read_column("a"), "does not hold a table")
  expect_error(tbl$column_node("a"), "does not hold a table")
  expect_error(tbl$remove_column("a"), "does not hold a table")
  expect_error(tbl$nrow, "does not hold a table")
  expect_error(tbl$index, "does not hold a table")
  expect_error(tbl$primary_geometry, "does not hold a table")
})

# ==== Creating a table ========================================================

test_that("the first column declares the convention on the group", {
  tbl <- new_table()
  tbl$add_column("a", 1:3)
  expect_true(tbl$is_table)
  atts <- tbl$node$attributes
  expect_equal(atts$zarr_conventions[[1L]]$uuid, tbl$uuid)
  expect_equal(atts[["table:columns"]], list(list(name = "a", node = "a")))
})

test_that("column nodes declare the convention and carry type and description", {
  tbl <- full_table()
  node <- tbl$column_node("num")
  expect_equal(node$attribute("zarr_conventions/1/uuid"), tbl$uuid)
  expect_equal(node$attribute("table:type"), "float64")
  expect_equal(node$attribute("table:description"), "Some numbers")
  expect_null(tbl$column_node("id")$attribute("table:description"))
})

test_that("the convention is registered with the URLs of its version", {
  tbl <- zarr_table$new()
  expect_match(tbl$schema, "^https://raw.githubusercontent.com/R-CF/zarr_convention_table/refs/tags/v1\\.\\d+\\.\\d+/schema.json$")
  expect_match(tbl$spec, "^https://github.com/R-CF/zarr_convention_table/blob/v1\\.\\d+\\.\\d+/README.md$")
})

test_that("the properties of a column are prefixed", {
  tbl <- full_table()
  for (nm in tbl$columns()$name) {
    atts <- names(tbl$column_node(nm)$attributes)
    expect_true(all(atts == "zarr_conventions" | startsWith(atts, "table:")), info = nm)
  }
  expect_named(tbl$column_node("pt")$attributes,
               c("table:type", "table:encoding-type", "table:axes", "table:missing_value", "zarr_conventions"),
               ignore.order = TRUE)
})

test_that("unprefixed attributes are not properties of the convention", {
  grp <- zarr::create_zarr()$add_group("/", "t")
  raw_array(grp, "a", c(1L, 7L), "int32", list(missing_value = 7L, axes = "time"))
  tbl <- raw_table(grp, "a")
  expect_equal(tbl$read_column("a"), c(1L, 7L))
  expect_equal(tbl$columns()$encoding, "array")
})

test_that("columns() lists name, node, encoding and type", {
  cols <- full_table()$columns()
  expect_equal(cols$name, c("id", "num", "int", "flag", "cat", "cat2", "pt", "line", "poly", "hourly"))
  expect_equal(cols$node, cols$name)
  expect_equal(cols$encoding, c("array", "array", "array", "nullable", "array", "categorical",
                                "point", "linestring", "polygon", "array"))
  expect_equal(cols$type, c("string", "float64", "int32", "bool", "string", "string",
                            "float64", "float64", "float64", "float64"))
})

test_that("a column can be stored in a node with another name", {
  tbl <- new_table()
  tbl$add_column("Temperature (K)", c(280, 290), node = "temp")
  expect_equal(tbl$columns()$node, "temp")
  expect_equal(tbl$read_column("Temperature (K)"), c(280, 290))
  expect_identical(tbl$column_node("Temperature (K)"), tbl$node$children$temp)
})

test_that("data_type sets the Zarr data type", {
  tbl <- new_table()
  tbl$add_column("a", c(1.5, 2.5), data_type = "float32")
  tbl$add_column("b", c(1L, 2L), data_type = "int16")
  expect_equal(tbl$column_node("a")$data_type$data_type, "float32")
  expect_equal(tbl$columns()$type, c("float32", "int16"))
  expect_equal(tbl$read_column("b"), c(1L, 2L))
})

test_that("missing values in numeric columns use a missing_value", {
  tbl <- full_table()
  expect_equal(tbl$column_node("num")$attribute("table:missing_value"), "NaN")
  expect_equal(tbl$column_node("int")$attribute("table:missing_value"), -2147483647L)
  expect_null(tbl$column_node("id")$attribute("table:missing_value"))
  expect_equal(tbl$read_column("num"), c(1.5, NA, 3))
  expect_equal(tbl$read_column("int"), c(1L, NA, 3L))
})

test_that("numeric columns always have a missing_value", {
  tbl <- new_table()
  tbl$add_column("d", c(1.5, 2.5))
  tbl$add_column("i", 1:2)
  tbl$add_column("s", c(1L, 2L), data_type = "int16")
  tbl$add_column("l", c(TRUE, FALSE))
  tbl$add_column("f", factor(c("a", "b")))
  expect_equal(tbl$column_node("d")$attribute("table:missing_value"), "NaN")
  expect_true(is.nan(tbl$column_node("d")$data_type$fill_value))
  expect_equal(tbl$column_node("i")$attribute("table:missing_value"), -2147483647L)
  expect_equal(tbl$column_node("s")$attribute("table:missing_value"), -32767L)
  expect_null(tbl$column_node("l")$attribute("table:missing_value"))
  expect_equal(tbl$column_node("f")$attribute("table:missing_value"), -1L)
})

test_that("missing values in logical and character columns make a nullable column", {
  tbl <- new_table()
  tbl$add_column("s", c("a", NA))
  expect_equal(tbl$columns()$encoding, "nullable")
  expect_equal(names(tbl$column_node("s")$children), c("values", "mask"))
  expect_equal(tbl$read_column("s"), c("a", NA))
  expect_error(tbl$add_column("l", c(NA, TRUE), encoding = "array"), "need the \"nullable\" encoding")
})

test_that("any vector can be made nullable", {
  tbl <- new_table()
  tbl$add_column("n", c(1L, NA, 3L), encoding = "nullable")
  expect_equal(tbl$column_node("n")$attribute("table:type"), "int32")
  expect_equal(tbl$read_column("n"), c(1L, NA, 3L))
})

test_that("factors have inline categories by default", {
  tbl <- full_table()
  node <- tbl$column_node("cat")
  expect_equal(as.character(node$attribute("table:categories")), c("x", "y"))
  expect_false(node$attribute("table:ordered"))
  expect_equal(node$attribute("table:missing_value"), -1L)
  expect_equal(node$data_type$data_type, "int8")
  expect_equal(tbl$read_column("cat"), factor(c("x", NA, "y")))
})

test_that("an inline category list of one element is a JSON array", {
  tbl <- new_table()
  tbl$add_column("f", factor(c("x", "x")))
  expect_equal(tbl$read_column("f"), factor(c("x", "x")))
  expect_true(inherits(tbl$column_node("f")$attribute("table:categories"), "AsIs") ||
              is.list(tbl$column_node("f")$attribute("table:categories")))
})

test_that("large factors get wider codes", {
  tbl <- new_table()
  tbl$add_column("f", factor(sprintf("c%04d", 1:200)))
  tbl$add_column("g", factor(sprintf("c%05d", 1:200), levels = sprintf("c%05d", 1:40000)))
  expect_equal(tbl$column_node("f")$data_type$data_type, "int16")
  expect_equal(tbl$column_node("g")$data_type$data_type, "int32")
  expect_equal(tbl$read_column("g", rows = c(199, 200)),
               factor(c("c00199", "c00200"), levels = sprintf("c%05d", 1:40000)))
})

test_that("factors can be a categorical sub-group", {
  tbl <- full_table()
  node <- tbl$column_node("cat2")
  expect_s3_class(node, "zarr_group")
  expect_setequal(names(node$children), c("categories", "codes"))
  expect_true(node$attribute("table:ordered"))
  expect_equal(tbl$read_column("cat2"),
               factor(c("x", "y", "x"), levels = c("x", "y", "z"), ordered = TRUE))
})

test_that("point columns are matrices with axes", {
  tbl <- full_table()
  expect_equal(as.character(tbl$column_node("pt")$attribute("table:axes")), c("x", "y"))
  pt <- tbl$read_column("pt")
  expect_equal(dim(pt), c(3L, 2L))
  expect_equal(colnames(pt), c("x", "y"))
  expect_equal(unname(pt[, 1L]), 1:3 + 0.5)
})

test_that("a point column can be made without axes", {
  tbl <- new_table()
  tbl$add_column("p", cbind(1:2 + 0, 3:4 + 0, 5:6 + 0), encoding = "point")
  expect_equal(colnames(tbl$read_column("p")), c("x", "y", "z"))
})

test_that("fixed multi-valued columns are plain arrays", {
  tbl <- full_table()
  node <- tbl$column_node("hourly")
  expect_s3_class(node, "zarr_array")
  expect_equal(node$shape, c(3L, 4L))
  expect_equal(tbl$read_column("hourly"), matrix(as.numeric(1:12), 3))
  expect_equal(tbl$read_column("hourly", rows = c(2, 3)), matrix(as.numeric(1:12), 3)[2:3, ])
})

test_that("linestring columns are a sub-group with offsets", {
  tbl <- full_table()
  node <- tbl$column_node("line")
  expect_setequal(names(node$children), c("coords", "geom_offsets"))
  expect_equal(as.integer(node$children$geom_offsets$read()), c(0L, 3L, 3L, 5L))
  line <- tbl$read_column("line")
  expect_length(line, 3L)
  expect_equal(unname(line[[1L]]), matrix(1:6 + 0, 3))
  expect_equal(dim(line[[2L]]), c(0L, 2L))
  expect_equal(colnames(line[[3L]]), c("x", "y"))
})

test_that("polygon columns are a sub-group with ring and geometry offsets", {
  tbl <- full_table()
  node <- tbl$column_node("poly")
  expect_setequal(names(node$children), c("coords", "ring_offsets", "geom_offsets"))
  expect_equal(as.integer(node$children$ring_offsets$read()), c(0L, 5L, 9L, 13L))
  expect_equal(as.integer(node$children$geom_offsets$read()), c(0L, 2L, 2L, 3L))
  poly <- tbl$read_column("poly")
  expect_equal(lengths(poly), c(2L, 0L, 1L))
  expect_equal(unname(poly[[1L]][[2L]]), hole)
})

test_that("geometry rows can be read in part", {
  tbl <- full_table()
  expect_equal(unname(tbl$read_column("line", rows = 3)[[1L]]), matrix(1:4 + 0, 2))
  poly <- tbl$read_column("poly", rows = c(2, 3))
  expect_equal(lengths(poly), c(0L, 1L))
  expect_equal(unname(poly[[2L]][[1L]]), triangle)
  expect_equal(dim(tbl$read_column("line", rows = 2)[[1L]]), c(0L, 2L))
})

test_that("polygon rings must be closed", {
  tbl <- new_table()
  expect_error(tbl$add_column("p", list(list(square[-5L, ]))), "must be closed")
  expect_error(tbl$add_column("p", list(list(square, hole[-4L, ]))), "must be closed")
  expect_error(tbl$add_column("p", list(list(square[c(1L, 2L, 1L), ]))), "at least 4 vertices")
  expect_false(tbl$is_table)
})

test_that("a geometry column can be without vertices", {
  tbl <- new_table()
  tbl$add_column("l", list(NULL, matrix(numeric(0), 0, 3)))
  tbl$add_column("g", list(NULL, list()), axes = c("x", "y"))
  tbl$add_column("e", list(NULL, NULL), encoding = "linestring", axes = c("x", "y", "m"))
  expect_equal(tbl$column_node("l")$children$coords$shape, c(1L, 3L))
  expect_equal(tbl$column_node("g")$children$coords$shape, c(1L, 2L))
  expect_equal(dim(tbl$read_column("l")[[2L]]), c(0L, 3L))
  expect_length(tbl$read_column("g")[[1L]], 0L)
  expect_equal(colnames(tbl$read_column("e")[[1L]]), c("x", "y", "m"))
  tbl$update(list(l = list(matrix(1, 2, 3))), rows = 1)
  expect_equal(tbl$read_column("l")[[1L]], matrix(1, 2, 3, dimnames = list(NULL, c("x", "y", "z"))))
})

test_that("geometry axes can be given", {
  tbl <- new_table()
  tbl$add_column("l", list(cbind(1:2, 3:4, 5:6)), axes = c("x", "y", "m"))
  expect_equal(colnames(tbl$read_column("l")[[1L]]), c("x", "y", "m"))
})

test_that("geometry data is validated", {
  tbl <- new_table()
  expect_error(tbl$add_column("l", list(matrix(1:6, 3), matrix(1:3, 1))), "same number of columns")
  expect_error(tbl$add_column("l", list(matrix(c(1, NA), 1))), "no missing values")
  expect_error(tbl$add_column("l", list(NULL)), "`axes` must be given")
  expect_error(tbl$add_column("l", list(matrix(1:5, 1))), "2 to 4 coordinates")
  expect_error(tbl$add_column("l", list(matrix(1:2, 1)), axes = c("x", "x")), "unique axis")
  expect_error(tbl$add_column("l", list(matrix(1:2, 1)), axes = c("x", "t")), "unique axis")
  expect_false(tbl$is_table)
})

# ==== Validation of add_column() ==============================================

test_that("add_column() validates its arguments", {
  tbl <- new_table()
  tbl$add_column("a", 1:3)
  expect_error(tbl$add_column(NA, 1:3), "must be a column name")
  expect_error(tbl$add_column("", 1:3), "must be a column name")
  expect_error(tbl$add_column("a", 1:3, node = "b"), "already has a column")
  expect_error(tbl$add_column("b", 1:3, node = "a"), "already has a node")
  expect_error(tbl$add_column("a b", 1:3), "valid node name")
  expect_error(tbl$add_column("b", 1:3, description = 1), "must be a character string")
  expect_error(tbl$add_column("b", 1:4), "must have 3 rows")
})

test_that("add_column() validates the data and encoding", {
  tbl <- new_table()
  expect_error(tbl$add_column("a", 1:3, encoding = "blob"), "must be one of")
  expect_error(tbl$add_column("a", Sys.Date()), "Unsupported column data")
  expect_error(tbl$add_column("a", integer(0)), "Unsupported column data")
  expect_error(tbl$add_column("a", 1:3, encoding = "categorical"), "not supported for this column data")
  expect_error(tbl$add_column("a", 1:3, encoding = "point"), "not supported for this column data")
  expect_error(tbl$add_column("a", factor("x"), encoding = "nullable"), "not supported for this column data")
  expect_error(tbl$add_column("a", 1:3, axes = c("x", "y")), "not supported for this column data")
  expect_error(tbl$add_column("a", 1:3, encoding = "array", axes = c("x", "y")), "only used for geometry columns")
  expect_error(tbl$add_column("a", as.complex(1:3)), "Unsupported type")
})

# ==== Chunking ================================================================

test_that("all row-aligned arrays share the chunk length of the table", {
  tbl <- new_table()
  tbl$chunk_rows <- 4
  tbl$add_column("a", 1:10)
  tbl$add_column("m", matrix(1:30, 10))
  tbl$add_column("s", c(letters[1:9], NA))
  tbl$add_column("f", factor(letters[1:10]), encoding = "categorical")
  expect_equal(tbl$chunk_rows, 4L)
  expect_equal(tbl$column_node("a")$chunking$chunk_shape, 4L)
  expect_equal(tbl$column_node("m")$chunking$chunk_shape, c(4L, 3L))
  expect_equal(tbl$column_node("s")$children$mask$chunking$chunk_shape, 4L)
  expect_equal(tbl$column_node("f")$children$codes$chunking$chunk_shape, 4L)
})

test_that("chunk_rows defaults to the automatic chunking of zarr", {
  tbl <- new_table()
  expect_true(is.na(tbl$chunk_rows))
  tbl$add_column("a", 1:10)
  expect_equal(tbl$chunk_rows, zarr::define_array("int32", 10)$chunk_shape$chunk_shape)
})

test_that("chunk_rows is taken from an existing table", {
  tbl <- new_table()
  tbl$chunk_rows <- 3
  tbl$add_column("a", 1:10)
  tbl2 <- zarr_table$new(tbl$node)
  expect_equal(tbl2$chunk_rows, 3L)
  tbl2$add_column("b", 1:10)
  expect_equal(tbl2$column_node("b")$chunking$chunk_shape, 3L)
})

test_that("rows and chunking are found from sub-group columns", {
  for (enc in c("nullable", "categorical")) {
    tbl <- new_table()
    tbl$chunk_rows <- 2
    data <- if (enc == "nullable") c(1L, NA, 3L) else factor(c("a", "b", "a"))
    tbl$add_column("a", data, encoding = enc)
    tbl2 <- zarr_table$new(tbl$node)
    expect_equal(tbl2$nrow, 3L)
    tbl2$add_column("b", 1:3)
    expect_equal(tbl2$column_node("b")$chunking$chunk_shape, 2L)
  }
})

test_that("chunk_rows cannot be changed once there are row-aligned columns", {
  tbl <- new_table()
  tbl$add_column("l", list(matrix(1:4 + 0, 2)))
  tbl$chunk_rows <- 5
  tbl$add_column("a", 1L)
  expect_error(tbl$chunk_rows <- 2, "cannot be changed")
  tbl2 <- new_table()
  expect_error(tbl2$chunk_rows <- 0, "positive integer")
})

# ==== Reading =================================================================

test_that("nrow is the number of rows", {
  expect_equal(full_table()$nrow, 3L)
  tbl <- new_table()
  tbl$add_column("l", list(matrix(1:4 + 0, 2), NULL))
  expect_equal(tbl$nrow, 2L)
})

test_that("read() returns a data.frame of all columns", {
  df <- full_table()$read()
  expect_s3_class(df, "data.frame")
  expect_equal(dim(df), c(3L, 10L))
  expect_equal(df$id, c("a", "b", "c"))
  expect_equal(dim(df$pt), c(3L, 2L))
  expect_type(df$line, "list")
  expect_length(df$poly, 3L)
})

test_that("read() selects columns and rows", {
  df <- full_table()$read(c("num", "cat", "line"), rows = c(2, 3))
  expect_equal(names(df), c("num", "cat", "line"))
  expect_equal(df$num, c(NA, 3))
  expect_equal(df$cat, factor(c(NA, "y"), levels = c("x", "y")))
  expect_length(df$line, 2L)
})

test_that("rows are returned in the order given", {
  tbl <- full_table()
  expect_equal(tbl$read_column("id", rows = c(3, 1)), c("c", "a"))
  expect_equal(tbl$read_column("cat", rows = c(3, 1, 2)), factor(c("y", "x", NA)))
  expect_equal(unname(tbl$read_column("pt", rows = c(2, 1))[, "x"]), c(2.5, 1.5))
  expect_equal(lengths(tbl$read_column("poly", rows = c(3, 1))), c(1L, 2L))
  expect_equal(tbl$read(c("id", "num"), rows = 2)$id, "b")
})

test_that("no rows can be read", {
  tbl <- full_table()
  expect_equal(tbl$read_column("num", rows = integer(0)), numeric(0))
  expect_length(tbl$read_column("line", rows = integer(0)), 0L)
  expect_equal(dim(tbl$read_column("hourly", rows = integer(0))), c(0L, 4L))
  expect_equal(nrow(tbl$read(rows = integer(0))), 0L)
})

test_that("rows must be unique row numbers of the table", {
  tbl <- full_table()
  expect_error(tbl$read(rows = c(0, 2)), "unique row numbers between 1 and 3")
  expect_error(tbl$read(rows = c(1, 1)), "unique row numbers")
  expect_error(tbl$read(rows = 1.5), "unique row numbers")
  expect_error(tbl$read(rows = NA), "unique row numbers")
  expect_error(tbl$read(rows = "1"), "unique row numbers")
  expect_error(tbl$read_column("id", rows = 4), "between 1 and 3")
})

test_that("rows are read across chunks", {
  tbl <- new_table()
  tbl$chunk_rows <- 3
  tbl$add_column("a", 1:20)
  tbl$add_column("m", matrix(as.numeric(1:40), 20))
  tbl$add_column("l", lapply(1:20, function(i) cbind(c(i, i), c(0, 1))))
  rows <- c(2, 3, 9, 10, 11, 19)
  expect_equal(tbl$read_column("a", rows = rows), rows)
  expect_equal(tbl$read_column("m", rows = rows), matrix(as.numeric(1:40), 20)[rows, ])
  expect_equal(vapply(tbl$read_column("l", rows = rows), function(m) m[1L, 1L], numeric(1)), rows)
})

test_that("reading unknown columns is an error", {
  tbl <- full_table()
  expect_error(tbl$read_column("nope"), "is not in the table")
  expect_error(tbl$read("nope"), "is not in the table")
  expect_error(tbl$read_column(1), "must be a column name")
})

test_that("a column whose node is missing is reported", {
  tbl <- full_table()
  tbl$node$set_attribute("table:columns/1/node", "gone")
  expect_true(is.na(tbl$columns()$encoding[1L]))
  expect_error(tbl$read_column("id"), "is not in the group")
})

test_that("a table is read from a store on disk", {
  d <- tempfile()
  on.exit(unlink(d, recursive = TRUE))
  z <- zarr::create_zarr(file.path(d, "t.zarr"))
  tbl <- zarr_table$new(z$add_group("/", "t"))
  tbl$add_column("a", c(1.5, NA))
  tbl$add_column("f", factor(c("x", "y")), encoding = "categorical")
  tbl$index <- "a"
  z2 <- zarr::open_zarr(file.path(d, "t.zarr"))
  tbl2 <- zarr_table$new(z2[["/t"]])
  expect_true(tbl2$is_table)
  expect_equal(tbl2$index, "a")
  expect_equal(tbl2$read(), tbl$read())
})

# ==== Tables written by other software ========================================

test_that("only the missing_value is read as missing, not the fill value", {
  grp <- zarr::create_zarr()$add_group("/", "t")
  raw_array(grp, "a", c(1L, -2147483647L, 7L), "int32")
  raw_array(grp, "b", c(1L, 7L, 3L), "int32", list(`table:missing_value` = 7L))
  raw_array(grp, "c", c("x", "n/a", "y"), "string", list(`table:missing_value` = "n/a"))
  tbl <- raw_table(grp, c("a", "b", "c"))
  expect_equal(tbl$read_column("a"), c(1L, -2147483647L, 7L))
  expect_equal(tbl$read_column("b"), c(1L, NA, 3L))
  expect_equal(tbl$read_column("c"), c("x", NA, "y"))
})

test_that("special floating point missing values are recognised", {
  grp <- zarr::create_zarr()$add_group("/", "t")
  raw_array(grp, "a", c(1, Inf, -Inf), "float64", list(`table:missing_value` = "Infinity"))
  raw_array(grp, "b", c(1, Inf, -Inf), "float64", list(`table:missing_value` = "-Infinity"))
  tbl <- raw_table(grp, c("a", "b"))
  expect_equal(tbl$read_column("a"), c(1, NA, -Inf))
  expect_equal(tbl$read_column("b"), c(1, Inf, NA))
})

test_that("inline categories may hold the values themselves", {
  grp <- zarr::create_zarr()$add_group("/", "t")
  raw_array(grp, "a", c("wet", "dry", "hot"), "string",
            list(`table:categories` = list("dry", "wet"), `table:ordered` = TRUE))
  tbl <- raw_table(grp, "a")
  expect_equal(tbl$read_column("a"), factor(c("wet", "dry", NA), levels = c("dry", "wet"), ordered = TRUE))
})

test_that("codes outside the categories are missing", {
  grp <- zarr::create_zarr()$add_group("/", "t")
  raw_array(grp, "a", c(0L, 1L, 5L, -1L), "int32", list(`table:categories` = list("p", "q")))
  tbl <- raw_table(grp, "a")
  expect_equal(tbl$read_column("a"), factor(c("p", "q", NA, NA), levels = c("p", "q")))
})

test_that("int64 offsets are read", {
  skip_if_not_installed("bit64")
  grp <- zarr::create_zarr()$add_group("/", "t")
  sub <- grp$add_group("l")
  raw_array(sub, "coords", matrix(1:6 + 0, 3), "float64")
  raw_array(sub, "geom_offsets", bit64::as.integer64(c(0, 1, 3)), "int64")
  sub$set_attribute("table:encoding-type", "linestring")
  sub$set_attribute("table:axes", list("x", "y"))
  sub$save()
  tbl <- raw_table(grp, "l")
  expect_equal(tbl$nrow, 2L)
  expect_equal(unname(tbl$read_column("l")[[2L]]), matrix(c(2, 3, 5, 6), 2))
})

test_that("columns with an unknown encoding are left out with a warning", {
  grp <- zarr::create_zarr()$add_group("/", "t")
  raw_array(grp, "a", 1:2, "int32")
  raw_array(grp, "w", 1:2, "int32", list(`table:encoding-type` = "wkb"))
  tbl <- raw_table(grp, c("w", "a"))
  expect_null(tbl$read_column("w"))
  expect_equal(tbl$nrow, 2L)
  expect_warning(df <- tbl$read(), "unknown encoding")
  expect_equal(names(df), "a")
})

test_that("a table without columns has no rows", {
  tbl <- raw_table(zarr::create_zarr()$add_group("/", "t"), list())
  expect_true(tbl$is_table)
  expect_true(is.na(tbl$nrow))
  expect_true(is.na(tbl$chunk_rows))
})

test_that("the convention may be declared without a uuid", {
  grp <- zarr::create_zarr()$add_group("/", "t")
  grp$set_attribute("zarr_conventions", list(list(schema_url = zarr_table$new()$schema, name = "table")))
  grp$set_attribute("table:columns", list())
  expect_true(zarr_table$new(grp)$is_table)
})

test_that("a table without columns reads as an empty data.frame", {
  tbl <- raw_table(zarr::create_zarr()$add_group("/", "t"), list())
  expect_equal(dim(tbl$read()), c(0L, 0L))
})

test_that("the rows of a table without readable columns come from the deletion vector", {
  grp <- zarr::create_zarr()$add_group("/", "t")
  raw_array(grp, "w", 1:3, "int32", list(`table:encoding-type` = "wkb"))
  tbl <- raw_table(grp, "w")
  raw_array(grp, "_deleted", c(TRUE, FALSE, FALSE), "bool")
  grp$set_attribute("table:deleted", "_deleted")
  grp$save()
  expect_equal(tbl$nrow, 2L)
})

test_that("unknown columns are skipped when finding the chunk length", {
  grp <- zarr::create_zarr()$add_group("/", "t")
  raw_array(grp, "w", 1:2, "int32", list(`table:encoding-type` = "wkb"))
  arr <- grp$add_array("a", {ab <- zarr::define_array("int32", 2); ab$chunk_shape <- 1; ab})
  arr$write(1:2)
  tbl <- raw_table(grp, c("w", "a"))
  expect_equal(tbl$chunk_rows, 1L)
  expect_null(tbl$read_column("w", rows = c(2, 1)))
})

test_that("a group that declares the convention without columns is not a table", {
  grp <- zarr::create_zarr()$add_group("/", "t")
  grp$set_attribute("zarr_conventions", zarr_table$new()$register(list())$zarr_conventions)
  expect_false(zarr_table$new(grp)$is_table)
})

# ==== Index and primary geometry ==============================================

test_that("the index can be set and removed", {
  tbl <- full_table()
  expect_null(tbl$index)
  tbl$index <- "id"
  expect_equal(tbl$node$attribute("table:index"), "id")
  expect_error(tbl$index <- "nope", "is not in the table")
  tbl$index <- NULL
  expect_null(tbl$index)
})

test_that("the primary geometry must be a geometry column", {
  tbl <- full_table()
  expect_null(tbl$primary_geometry)
  tbl$primary_geometry <- "line"
  expect_equal(tbl$primary_geometry, "line")
  tbl$primary_geometry <- "pt"
  expect_equal(tbl$primary_geometry, "pt")
  expect_error(tbl$primary_geometry <- "num", "not a geometry column")
  tbl$primary_geometry <- NULL
  expect_null(tbl$node$attribute("table:primary_geometry"))
})

# ==== Removing columns ========================================================

test_that("remove_column() deletes an array column", {
  tbl <- full_table()
  tbl$remove_column("num")
  expect_false("num" %in% tbl$columns()$name)
  expect_null(tbl$node$children$num)
  expect_equal(tbl$nrow, 3L)
})

test_that("remove_column() deletes a sub-group column", {
  tbl <- full_table()
  tbl$remove_column("poly")
  expect_null(tbl$node$children$poly)
  expect_false("poly" %in% tbl$columns()$name)
})

test_that("remove_column() clears the index and primary geometry", {
  tbl <- full_table()
  tbl$index <- "id"
  tbl$primary_geometry <- "pt"
  tbl$remove_column("id")
  tbl$remove_column("pt")
  expect_null(tbl$index)
  expect_null(tbl$primary_geometry)
})

test_that("remove_column() of a column whose node is missing updates the list", {
  tbl <- full_table()
  tbl$node$set_attribute("table:columns/1/node", "gone")
  tbl$remove_column("id")
  expect_equal(tbl$columns()$name[1L], "num")
})

test_that("remove_column() requires a column of the table", {
  expect_error(full_table()$remove_column("nope"), "is not in the table")
})

test_that("the last column cannot be removed", {
  tbl <- new_table()
  tbl$add_column("a", 1:2)
  expect_error(tbl$remove_column("a"), "last column of a table cannot be removed")
  expect_equal(tbl$columns()$name, "a")
})

# ==== Deleting rows ===========================================================

test_that("deleted rows are no longer part of the table", {
  tbl <- full_table()
  tbl$delete(2)
  expect_equal(tbl$nrow, 2L)
  expect_equal(tbl$read_column("id"), c("a", "c"))
  expect_equal(tbl$read_column("int", rows = 2), 3L)
  expect_equal(lengths(tbl$read_column("poly")), c(2L, 1L))
  expect_equal(nrow(tbl$read()), 2L)
})

test_that("deleting creates the deletion vector", {
  tbl <- long_table()
  tbl$delete(c(5, 2))
  expect_equal(tbl$node$attribute("table:deleted"), "_deleted")
  dv <- tbl$node$children[["_deleted"]]
  expect_equal(dv$data_type$data_type, "bool")
  expect_equal(dv$shape, 20L)
  expect_equal(dv$chunking$chunk_shape, 3L)
  expect_equal(which(dv$read()), c(2L, 5L))
  expect_false("_deleted" %in% tbl$columns()$node)
})

test_that("row numbers refer to the rows that are not deleted", {
  tbl <- long_table()
  tbl$delete(c(1, 2))
  tbl$delete(1)
  expect_equal(tbl$nrow, 17L)
  expect_equal(tbl$read_column("i", rows = 1:2), 4:5)
})

test_that("deleting no rows does nothing", {
  tbl <- full_table()
  tbl$delete(integer(0))
  expect_null(tbl$node$attribute("table:deleted"))
})

test_that("deleted rows are excluded when the table is reopened", {
  tbl <- long_table()
  tbl$delete(c(3, 4))
  tbl2 <- zarr_table$new(tbl$node)
  expect_equal(tbl2$nrow, 18L)
  expect_equal(tbl2$read_column("i")[1:3], c(1L, 2L, 5L))
})

test_that("delete() validates its arguments", {
  tbl <- full_table()
  expect_error(tbl$delete(4), "between 1 and 3")
  expect_error(new_table()$delete(1), "does not hold a table")
  tbl$node$add_group("_deleted")
  expect_error(tbl$delete(1), "already has a node")
})

test_that("columns cannot be added while rows are deleted", {
  tbl <- full_table()
  tbl$delete(1)
  expect_error(tbl$add_column("x", 1:2), "use `compact\\(\\)`")
})

# ==== Compacting ==============================================================

test_that("compacting a table without deleted rows does nothing", {
  tbl <- full_table()
  before <- tbl$read()
  tbl$compact()
  expect_equal(tbl$read(), before)
})

test_that("a deletion vector without deleted rows is removed", {
  tbl <- full_table()
  tbl$delete(1)
  tbl$node$children[["_deleted"]]$write(rep(FALSE, 3))
  tbl2 <- zarr_table$new(tbl$node)
  tbl2$compact()
  expect_null(tbl2$node$attribute("table:deleted"))
  expect_equal(tbl2$nrow, 3L)
})

test_that("compacting preserves the rows and their order", {
  tbl <- long_table(ragged = TRUE)
  tbl$delete(c(2, 7, 8, 9, 15))
  before <- tbl$read()
  tbl$compact()
  expect_null(tbl$node$attribute("table:deleted"))
  expect_null(tbl$node$children[["_deleted"]])
  expect_equal(tbl$nrow, 15L)
  expect_equal(tbl$column_node("i")$shape, 15L)
  expect_equal(tbl$column_node("m")$shape, c(15L, 2L))
  expect_equal(tbl$read(), before)
})

test_that("compacting shrinks the geometry arrays", {
  tbl <- long_table(ragged = TRUE)
  tbl$delete(1:4)
  before <- tbl$read(c("l", "g"))
  tbl$compact()
  l <- tbl$column_node("l")$children
  g <- tbl$column_node("g")$children
  expect_equal(l$geom_offsets$shape, 17L)
  expect_equal(l$coords$shape[1L], sum(vapply(before$l, nrow, integer(1))))
  expect_equal(g$ring_offsets$shape, sum(lengths(before$g)) + 1L)
  expect_equal(tbl$read(c("l", "g")), before)
})

test_that("deleted rows at the end are removed by shrinking", {
  tbl <- long_table(ragged = TRUE)
  tbl$delete(18:20)
  before <- tbl$read()
  tbl$compact(keep_order = FALSE)
  expect_equal(tbl$read(), before)
  expect_equal(tbl$column_node("i")$shape, 17L)
})

test_that("rows from the end fill deleted rows when the order may change", {
  tbl <- long_table()
  tbl$delete(c(2, 5, 19))
  tbl$compact(keep_order = FALSE)
  expect_equal(tbl$read_column("i"), c(1L, 18L, 3L, 4L, 20L, 6:17))
  expect_equal(tbl$read_column("s")[c(2, 5)], c("x", "z"))
  expect_equal(as.character(tbl$read_column("f")[c(2, 5)]), c("b", "b"))
  expect_equal(tbl$read_column("m")[2, ], c(18, 38))
  expect_equal(unname(tbl$read_column("p")[5, ]), c(20, 40))
  expect_equal(tbl$column_node("i")$shape, 17L)
})

test_that("rows that share a chunk are moved together", {
  tbl <- long_table()
  tbl$delete(c(1, 3, 20))
  tbl$compact(keep_order = FALSE)
  expect_equal(tbl$read_column("i")[1:3], c(18L, 2L, 19L))
  expect_equal(tbl$read_column("m")[1:3, 2L], c(38, 22, 39))
  expect_equal(unname(tbl$read_column("p")[3, ]), c(19, 39))
})

test_that("geometry columns keep the order of the rows", {
  tbl <- long_table(ragged = TRUE)
  tbl$delete(c(2, 5))
  before <- tbl$read()
  tbl$compact(keep_order = FALSE)
  expect_equal(tbl$read(), before)
})

test_that("compacting moves rows in blocks", {
  tbl <- long_table(ragged = TRUE)
  tbl$delete(1)
  before <- tbl$read()
  tbl$compact()
  expect_equal(tbl$read(), before)
})

test_that("a table cannot be compacted to no rows", {
  tbl <- full_table()
  tbl$delete(1:3)
  expect_error(tbl$compact(), "All rows of the table are deleted")
})

test_that("geometry columns keep one vertex when no rows have any", {
  tbl <- new_table()
  tbl$add_column("l", list(matrix(1:4 + 0, 2), NULL))
  tbl$add_column("g", list(list(square), NULL))
  tbl$delete(1)
  tbl$compact()
  expect_equal(tbl$column_node("l")$children$coords$shape, c(1L, 2L))
  expect_equal(tbl$column_node("g")$children$coords$shape, c(1L, 2L))
  expect_equal(tbl$column_node("g")$children$ring_offsets$shape, 1L)
  expect_equal(dim(tbl$read_column("l")[[1L]]), c(0L, 2L))
  expect_length(tbl$read_column("g")[[1L]], 0L)
})

test_that("a table with an unknown encoding cannot be compacted", {
  grp <- zarr::create_zarr()$add_group("/", "t")
  raw_array(grp, "a", 1:2, "int32")
  raw_array(grp, "w", 1:2, "int32", list(`table:encoding-type` = "wkb"))
  tbl <- raw_table(grp, c("a", "w"))
  tbl$delete(1)
  expect_error(tbl$compact(), "unknown encoding and cannot be compacted")
})

test_that("int64 offsets are rewritten when compacting", {
  skip_if_not_installed("bit64")
  grp <- zarr::create_zarr()$add_group("/", "t")
  sub <- grp$add_group("l")
  raw_array(sub, "coords", matrix(1:10 + 0, 5), "float64")
  raw_array(sub, "geom_offsets", bit64::as.integer64(c(0, 2, 3, 5)), "int64")
  sub$set_attribute("table:encoding-type", "linestring")
  sub$set_attribute("table:axes", list("x", "y"))
  sub$save()
  tbl <- raw_table(grp, "l")
  tbl$delete(1)
  before <- tbl$read_column("l")
  tbl$compact()
  expect_equal(tbl$read_column("l"), before)
  expect_equal(as.numeric(sub$children$geom_offsets$read()), c(0, 1, 3))
})

test_that("a compacted table is read back from a store on disk", {
  d <- tempfile()
  on.exit(unlink(d, recursive = TRUE))
  z <- zarr::create_zarr(file.path(d, "t.zarr"))
  tbl <- zarr_table$new(z$add_group("/", "t"))
  tbl$chunk_rows <- 2
  tbl$add_column("a", as.numeric(1:7))
  tbl$add_column("l", lapply(1:7, function(i) cbind(1:2 + i, 0)))
  tbl$delete(c(2, 4))
  tbl$compact()
  tbl$release()
  tbl2 <- zarr_table$new(zarr::open_zarr(file.path(d, "t.zarr"))[["/t"]])
  expect_equal(tbl2$read_column("a"), c(1, 3, 5, 6, 7))
  expect_equal(tbl2$read_column("l")[[5L]][, 1L], c(8, 9))
})

# ==== Writer claim ============================================================

test_that("modifying a table claims it", {
  tbl <- new_table()
  expect_null(tbl$writer)
  tbl$add_column("a", 1:3)
  w <- tbl$writer
  expect_equal(w$id, zarr.conventions:::.table_writer_id())
  expect_match(w$since, "^\\d{4}-\\d\\d-\\d\\dT\\d\\d:\\d\\d:\\d\\dZ$")
  expect_match(w$agent, "^zarr.conventions ")
})

test_that("instances in the same session share the claim", {
  tbl <- full_table()
  tbl2 <- zarr_table$new(tbl$node)
  expect_silent(tbl2$delete(1))
})

test_that("release() removes the claim", {
  tbl <- full_table()
  tbl$release()
  expect_null(tbl$writer)
  expect_null(tbl$node$attribute("table:writer"))
  expect_silent(tbl$release())
})

test_that("a table claimed by another writer cannot be modified", {
  tbl <- full_table()
  tbl$delete(3)
  tbl$node$set_attribute("table:writer", foreign_claim)
  tbl$node$save()
  expect_error(tbl$remove_column("id"), "another writer \\(someone else, since 2026-01-01")
  expect_error(tbl$delete(1), "another writer")
  expect_error(tbl$compact(), "another writer")
  expect_error(tbl$index <- "id", "another writer")
  expect_error(tbl$release(), "use `force = TRUE`")
  tbl$release(force = TRUE)
  expect_null(tbl$writer)
  expect_silent(tbl$delete(1))
})

test_that("columns cannot be added to a table claimed by another writer", {
  tbl <- full_table()
  tbl$node$set_attribute("table:writer", foreign_claim)
  tbl$node$save()
  expect_error(tbl$add_column("x", 1:3), "another writer")
  expect_false("x" %in% tbl$columns()$name)
})

test_that("a claim without agent names the writer by its id", {
  tbl <- full_table()
  tbl$node$set_attribute("table:writer", list(id = "other", since = "now"))
  tbl$node$save()
  expect_error(tbl$delete(1), "another writer \\(other, since now")
  expect_error(tbl$release(), "\\(other, since now")
})

test_that("reading a claimed table is allowed", {
  tbl <- full_table()
  tbl$node$set_attribute("table:writer", foreign_claim)
  tbl$node$save()
  expect_equal(tbl$nrow, 3L)
  expect_equal(tbl$read_column("id"), c("a", "b", "c"))
})

test_that("the claim is released when the instance is garbage-collected", {
  grp <- zarr::create_zarr()$add_group("/", "t")
  local({
    tbl <- zarr_table$new(grp)
    tbl$add_column("a", 1:3)
  })
  gc()
  expect_null(zarr_table$new(grp)$writer)
})

test_that("release() requires a group", {
  expect_error(zarr_table$new()$release(), "no group")
  expect_error(zarr_table$new()$writer, "no group")
})
