# Helpers for the tests of the table convention

# A new, empty table in a memory store
new_table <- function(name = "t") {
  zarr_table$new(zarr::create_zarr()$add_group("/", name))
}

# Closed polygon rings
square   <- matrix(c(0, 1, 1, 0, 0,  0, 0, 1, 1, 0), 5)
hole     <- matrix(c(.2, .4, .4, .2,  .2, .2, .4, .2), 4)
triangle <- matrix(c(5, 6, 6, 5,  5, 5, 6, 5), 4)

# A table with three rows and a column of each kind
full_table <- function() {
  tbl <- new_table()
  tbl$add_column("id", c("a", "b", "c"))
  tbl$add_column("num", c(1.5, NA, 3), description = "Some numbers")
  tbl$add_column("int", c(1L, NA, 3L))
  tbl$add_column("flag", c(TRUE, NA, FALSE))
  tbl$add_column("cat", factor(c("x", NA, "y")))
  tbl$add_column("cat2", factor(c("x", "y", "x"), levels = c("x", "y", "z"), ordered = TRUE),
                 encoding = "categorical")
  tbl$add_column("pt", cbind(1:3 + 0.5, 4:6 + 0.5), axes = c("x", "y"))
  tbl$add_column("line", list(matrix(1:6 + 0, 3), NULL, matrix(1:4 + 0, 2)))
  tbl$add_column("poly", list(list(square, hole), NULL, list(triangle)))
  tbl$add_column("hourly", matrix(as.numeric(1:12), 3))
  tbl
}

# Write an array with given attributes into a group, for tables written by
# other software
raw_array <- function(grp, name, data, data_type, atts = list()) {
  arr <- grp$add_array(name, zarr::define_array(data_type, dim(data) %||% length(data)))
  arr$write(data)
  for (nm in names(atts)) arr$set_attribute(nm, atts[[nm]])
  arr$save()
  arr
}

# Declare the table convention on a group with the given columns, all with
# node equal to name
raw_table <- function(grp, cols) {
  conv <- zarr_table$new()
  grp$set_attribute("zarr_conventions", conv$register(list())$zarr_conventions)
  grp$set_attribute("table:columns", lapply(cols, function(c) list(name = c, node = c)))
  grp$save()
  zarr_table$new(grp)
}

# A table of 20 rows in chunks of 3, with a column of each row-aligned kind
long_table <- function(ragged = FALSE) {
  tbl <- new_table()
  tbl$chunk_rows <- 3
  tbl$add_column("i", 1:20)
  tbl$add_column("d", as.numeric(1:20) / 2)
  tbl$add_column("s", c(letters, NA)[1:20 + 6])
  tbl$add_column("f", factor(rep(c("a", "b"), 10)), encoding = "categorical")
  tbl$add_column("m", matrix(as.numeric(1:40), 20))
  tbl$add_column("p", cbind(1:20 + 0, 21:40 + 0), axes = c("x", "y"))
  if (ragged) {
    tbl$add_column("l", lapply(1:20, function(i) if (i %% 5) cbind(seq_len(i %% 4 + 2) + i, i)))
    tbl$add_column("g", lapply(1:20, function(i) if (i %% 6) list(square + i, triangle + i)[seq_len(i %% 2 + 1)]))
  }
  tbl
}

# A claim of another writer
foreign_claim <- list(id = "other", since = "2026-01-01T00:00:00Z", agent = "someone else")

