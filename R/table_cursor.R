#' Cursor on a table
#'
#' @description A cursor steps through rows of a table of the "table" convention
#'   one at a time, in the sense of a cursor of a relational database. It is
#'   created with the `cursor()` method of a [zarr_table] instance, for a set of
#'   rows and columns, and is positioned before the first of these rows.
#'   `move_next()` moves it to the next row, whose values are then available in
#'   the `values` field. The current row can be changed with `update()` and
#'   marked for deletion with `delete()`. Rows marked for deletion are deleted
#'   from the table when the cursor is closed with `close()`, so that the rows
#'   of the cursor keep their numbers while it is open.
#'
#'   The rows are read from the table in blocks, so stepping through rows one at
#'   a time reads each chunk of the table only once. Changes to the rows or
#'   columns of the table, other than through the cursor, made with the instance
#'   that created the cursor make the cursor invalid: any further use of the
#'   cursor then throws an error.
#' @docType class
#' @export
#' @examples
#' z <- zarr::create_zarr()
#' tbl <- zarr_table$new(z$add_group("/", "t"))
#' tbl$add_column("id", 1:5)
#' tbl$add_column("value", c(1.5, 20, 3.5, 40, 5.5))
#' cur <- tbl$cursor()
#' while (cur$move_next()) {
#'   v <- cur$values$value
#'   if (v > 10) cur$delete() else cur$update(list(value = v * 2))
#' }
#' cur$close()
#' tbl$read()
zarr_table_cursor <- R6::R6Class('zarr_table_cursor',
  cloneable = FALSE,
  private = list(
    .table = NULL,             # The table agent
    .columns = character(0),   # Names of the columns to read
    .rows = integer(0),        # Row numbers to step through
    .pos = 0L,                 # Position in .rows; 0 = before the first row
    .version = NA_integer_,    # Version of the table at creation
    .cache = NULL,             # A block of rows, as a data.frame
    .cache_start = NA_integer_,# Position of the first row of the cache
    .marked = integer(0),      # Row numbers marked for deletion
    .closed = FALSE,

    # Error if the cursor is closed or the table has changed
    check = function() {
      if (private$.closed)
        stop('The cursor is closed', call. = FALSE)
      if (!identical(private$.table$version, private$.version))
        stop('The rows or columns of the table have changed since the cursor was created', call. = FALSE)
    },

    # Error if the cursor is not on a row
    need_row = function() {
      if (is.na(self$row))
        stop('The cursor is not on a row: use `move_next()`', call. = FALSE)
    }
  ),
  public = list(
    #' @description Create a new cursor. Use the `cursor()` method of a
    #'   [zarr_table] instance instead.
    #' @param table The [zarr_table] instance of the table.
    #' @param columns Character vector with the names of the columns to read.
    #' @param rows Integer vector with the numbers of the rows to step through.
    #' @return A new cursor.
    initialize = function(table, columns, rows) {
      private$.table <- table
      private$.columns <- columns
      private$.rows <- rows
      private$.version <- table$version
    },

    #' @description Print a summary of the cursor to the console: its table
    #'   and columns, its position or state, the rows marked for deletion and,
    #'   when the cursor is on a row, the values of that row, printed as for a
    #'   [zarr_table].
    #' @param ... Ignored.
    #' @return Self, invisibly.
    print = function(...) {
      tbl <- private$.table
      n <- length(private$.rows)
      lines <- sprintf('# Cursor on Zarr table %s: %d row%s, column%s %s', tbl$node$path, n,
                       if (n == 1L) '' else 's', if (length(private$.columns) == 1L) '' else 's',
                       paste(private$.columns, collapse = ', '))
      valid <- !private$.closed && identical(tbl$version, private$.version)
      pos <- private$.pos
      lines <- c(lines,
        if (private$.closed) '# Closed'
        else if (!valid) '# Invalid: the rows or columns of the table have changed'
        else if (pos < 1L) '# Before the first row'
        else if (pos > n) '# After the last row'
        else sprintf('# On row %d of %d: row %d of the table', pos, n, self$row))
      if (!private$.closed && length(m <- private$.marked))
        lines <- c(lines, sprintf('# Marked for deletion: %d row%s', length(m), if (length(m) == 1L) '' else 's'))
      if (valid && !is.na(self$row)) {
        types <- vapply(private$.columns, function(nm) .table_type_label(tbl$column_node(nm)), character(1L))
        lines <- c(lines, .table_format_rows(as.list(self$values), types, as.character(self$row)))
      }
      cat(lines, sep = '\n')
      invisible(self)
    },

    #' @description Move the cursor to the next row.
    #' @details An error is thrown when the cursor is closed or the table has
    #'   changed.
    #' @return `TRUE` when the cursor is on a row, `FALSE` when it has moved
    #'   past the last row.
    move_next = function() {
      private$check()
      private$.pos <- min(private$.pos + 1L, length(private$.rows) + 1L)
      private$.pos <= length(private$.rows)
    },

    #' @description Move the cursor back to before the first row.
    #' @details An error is thrown when the cursor is closed or the table has
    #'   changed.
    #' @return Self, invisibly.
    reset = function() {
      private$check()
      private$.pos <- 0L
      invisible(self)
    },

    #' @description Read the next rows and move the cursor to the last of
    #'   them.
    #' @details An error is thrown when the cursor is closed, the table has
    #'   changed, or `n` is not a positive number.
    #' @param n The number of rows to read. Default is 1.
    #' @return A `data.frame` with the next `n` rows, or fewer when the cursor
    #'   reaches the last row; without rows when the cursor is on, or past,
    #'   the last row.
    fetch = function(n = 1L) {
      private$check()
      if (!is.numeric(n) || length(n) != 1L || is.na(n) || n < 1)
        stop('Argument `n` must be a positive number', call. = FALSE)
      left <- max(length(private$.rows) - private$.pos, 0L)
      i <- private$.pos + seq_len(min(n, left))
      if (length(i)) private$.pos <- i[length(i)]
      private$.table$read(private$.columns, rows = private$.rows[i])
    },

    #' @description Change values of the current row of the table.
    #' @details An error is thrown when the cursor is closed, the table has
    #'   changed, the cursor is not on a row, or for any of the reasons given
    #'   for the `update()` method of [zarr_table].
    #' @param values A named list with a value for each column to change.
    #' @return Self, invisibly.
    update = function(values) {
      private$check()
      private$need_row()
      private$.table$update(values, rows = self$row)
      private$.cache <- NULL
      invisible(self)
    },

    #' @description Mark the current row for deletion. The row is deleted
    #'   from the table when the cursor is closed.
    #' @details An error is thrown when the cursor is closed, the table has
    #'   changed, or the cursor is not on a row.
    #' @return Self, invisibly.
    delete = function() {
      private$check()
      private$need_row()
      private$.marked <- union(private$.marked, self$row)
      invisible(self)
    },

    #' @description Close the cursor, deleting the rows marked for deletion
    #'   from the table. A closed cursor cannot be used anymore. Nothing
    #'   happens when the cursor is closed already.
    #' @details An error is thrown when the table has changed while there are
    #'   rows marked for deletion, since these rows may now be other rows.
    #' @return Self, invisibly.
    close = function() {
      if (private$.closed) return(invisible(self))
      if (length(private$.marked)) {
        private$check()
        private$.table$delete(private$.marked)
      }
      private$.closed <- TRUE
      private$.cache <- NULL
      invisible(self)
    }
  ),
  active = list(
    #' @field values (read-only) The current row, as a `data.frame` with one
    #'   row. An error is thrown when the cursor is closed, the table has
    #'   changed, or the cursor is not on a row.
    values = function(value) {
      if (missing(value)) {
        private$check()
        private$need_row()
        pos <- private$.pos
        start <- private$.cache_start
        if (is.null(private$.cache) || pos < start || pos >= start + nrow(private$.cache)) {
          tbl <- private$.table
          n <- max(tbl$chunk_rows %|NA|% 1L, 1L)
          i <- pos:min(pos + n - 1L, length(private$.rows))
          private$.cache <- tbl$read(private$.columns, rows = private$.rows[i])
          private$.cache_start <- start <- pos
        }
        row <- private$.cache[pos - start + 1L, , drop = FALSE]
        rownames(row) <- NULL
        row
      }
    },

    #' @field row (read-only) The number of the current row in the table, or
    #'   `NA` when the cursor is not on a row.
    row = function(value) {
      if (missing(value)) {
        pos <- private$.pos
        if (pos >= 1L && pos <= length(private$.rows)) private$.rows[pos] else NA_integer_
      }
    },

    #' @field position (read-only) The position of the cursor in its rows: 0
    #'   before the first row, `length + 1` after the last row.
    position = function(value) {
      if (missing(value))
        private$.pos
    },

    #' @field length (read-only) The number of rows of the cursor.
    length = function(value) {
      if (missing(value))
        length(private$.rows)
    },

    #' @field marked (read-only) The numbers of the rows marked for deletion.
    marked = function(value) {
      if (missing(value))
        private$.marked
    },

    #' @field closed (read-only) Is the cursor closed?
    closed = function(value) {
      if (missing(value))
        private$.closed
    }
  )
)
