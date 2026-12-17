# Cursor on a table

A cursor steps through rows of a table of the "table" convention one at
a time, in the sense of a cursor of a relational database. It is created
with the `cursor()` method of a
[zarr_table](https://r-cf.github.io/zarr.conventions/reference/zarr_table.md)
instance, for a set of rows and columns, and is positioned before the
first of these rows. `move_next()` moves it to the next row, whose
values are then available in the `values` field. The current row can be
changed with [`update()`](https://rdrr.io/r/stats/update.html) and
marked for deletion with `delete()`. Rows marked for deletion are
deleted from the table when the cursor is closed with
[`close()`](https://rdrr.io/r/base/connections.html), so that the rows
of the cursor keep their numbers while it is open.

The rows are read from the table in blocks, so stepping through rows one
at a time reads each chunk of the table only once. Changes to the rows
or columns of the table, other than through the cursor, made with the
instance that created the cursor make the cursor invalid: any further
use of the cursor then throws an error.

## Active bindings

- `values`:

  (read-only) The current row, as a `data.frame` with one row. An error
  is thrown when the cursor is closed, the table has changed, or the
  cursor is not on a row.

- `row`:

  (read-only) The number of the current row in the table, or `NA` when
  the cursor is not on a row.

- `position`:

  (read-only) The position of the cursor in its rows: 0 before the first
  row, `length + 1` after the last row.

- `length`:

  (read-only) The number of rows of the cursor.

- `marked`:

  (read-only) The numbers of the rows marked for deletion.

- `closed`:

  (read-only) Is the cursor closed?

## Methods

### Public methods

- [`zarr_table_cursor$new()`](#method-zarr_table_cursor-initialize)

- [`zarr_table_cursor$print()`](#method-zarr_table_cursor-print)

- [`zarr_table_cursor$move_next()`](#method-zarr_table_cursor-move_next)

- [`zarr_table_cursor$reset()`](#method-zarr_table_cursor-reset)

- [`zarr_table_cursor$fetch()`](#method-zarr_table_cursor-fetch)

- [`zarr_table_cursor$update()`](#method-zarr_table_cursor-update)

- [`zarr_table_cursor$delete()`](#method-zarr_table_cursor-delete)

- [`zarr_table_cursor$close()`](#method-zarr_table_cursor-close)

------------------------------------------------------------------------

### `zarr_table_cursor$new()`

Create a new cursor. Use the `cursor()` method of a
[zarr_table](https://r-cf.github.io/zarr.conventions/reference/zarr_table.md)
instance instead.

#### Usage

    zarr_table_cursor$new(table, columns, rows)

#### Arguments

- `table`:

  The
  [zarr_table](https://r-cf.github.io/zarr.conventions/reference/zarr_table.md)
  instance of the table.

- `columns`:

  Character vector with the names of the columns to read.

- `rows`:

  Integer vector with the numbers of the rows to step through.

#### Returns

A new cursor.

------------------------------------------------------------------------

### `zarr_table_cursor$print()`

Print a summary of the cursor to the console: its table and columns, its
position or state, the rows marked for deletion and, when the cursor is
on a row, the values of that row, printed as for a
[zarr_table](https://r-cf.github.io/zarr.conventions/reference/zarr_table.md).

#### Usage

    zarr_table_cursor$print(...)

#### Arguments

- `...`:

  Ignored.

#### Returns

Self, invisibly.

------------------------------------------------------------------------

### `zarr_table_cursor$move_next()`

Move the cursor to the next row.

#### Usage

    zarr_table_cursor$move_next()

#### Details

An error is thrown when the cursor is closed or the table has changed.

#### Returns

`TRUE` when the cursor is on a row, `FALSE` when it has moved past the
last row.

------------------------------------------------------------------------

### `zarr_table_cursor$reset()`

Move the cursor back to before the first row.

#### Usage

    zarr_table_cursor$reset()

#### Details

An error is thrown when the cursor is closed or the table has changed.

#### Returns

Self, invisibly.

------------------------------------------------------------------------

### `zarr_table_cursor$fetch()`

Read the next rows and move the cursor to the last of them.

#### Usage

    zarr_table_cursor$fetch(n = 1L)

#### Arguments

- `n`:

  The number of rows to read. Default is 1.

#### Details

An error is thrown when the cursor is closed, the table has changed, or
`n` is not a positive number.

#### Returns

A `data.frame` with the next `n` rows, or fewer when the cursor reaches
the last row; without rows when the cursor is on, or past, the last row.

------------------------------------------------------------------------

### `zarr_table_cursor$update()`

Change values of the current row of the table.

#### Usage

    zarr_table_cursor$update(values)

#### Arguments

- `values`:

  A named list with a value for each column to change.

#### Details

An error is thrown when the cursor is closed, the table has changed, the
cursor is not on a row, or for any of the reasons given for the
[`update()`](https://rdrr.io/r/stats/update.html) method of
[zarr_table](https://r-cf.github.io/zarr.conventions/reference/zarr_table.md).

#### Returns

Self, invisibly.

------------------------------------------------------------------------

### `zarr_table_cursor$delete()`

Mark the current row for deletion. The row is deleted from the table
when the cursor is closed.

#### Usage

    zarr_table_cursor$delete()

#### Details

An error is thrown when the cursor is closed, the table has changed, or
the cursor is not on a row.

#### Returns

Self, invisibly.

------------------------------------------------------------------------

### `zarr_table_cursor$close()`

Close the cursor, deleting the rows marked for deletion from the table.
A closed cursor cannot be used anymore. Nothing happens when the cursor
is closed already.

#### Usage

    zarr_table_cursor$close()

#### Details

An error is thrown when the table has changed while there are rows
marked for deletion, since these rows may now be other rows.

#### Returns

Self, invisibly.

## Examples

``` r
z <- zarr::create_zarr()
tbl <- zarr_table$new(z$add_group("/", "t"))
tbl$add_column("id", 1:5)
tbl$add_column("value", c(1.5, 20, 3.5, 40, 5.5))
cur <- tbl$cursor()
while (cur$move_next()) {
  v <- cur$values$value
  if (v > 10) cur$delete() else cur$update(list(value = v * 2))
}
cur$close()
tbl$read()
#>   id value
#> 1  1     3
#> 2  3     7
#> 3  5    11
```
