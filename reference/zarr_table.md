# Zarr table

This class implements the "table" convention. This convention stores
tabular data in a Zarr group, with each column of the table in its own
row-aligned Zarr array or, where the structure of the column requires
it, in a small sub-group of arrays. In particular, the following
convention is implemented here:

    {
      "schema_url": "https://raw.githubusercontent.com/R-CF/zarr_convention_table/refs/tags/v1.0.0/schema.json",
      "spec_url": "https://github.com/R-CF/zarr_convention_table/blob/v1.0.0/README.md",
      "uuid": "d517ea5f-92bb-4df1-8bbf-db736286a307",
      "name": "table",
      "description": "Tabular data as a group of row-aligned column arrays"
    }

An instance of this class reads and writes the table in the Zarr group
that it is created with. The group may already hold a table, or it may
be a new group to which columns are added with `add_column()`. The first
column added registers the use of this convention in the attributes of
the group.

Columns are read as R objects, decoded according to the encoding of the
column:

- A plain column is read as a vector, or as a matrix or array for a
  column with a fixed number of values per row. Values equal to the
  `table:missing_value` of the column are `NA`; no other value is
  treated as missing.

- A categorical column, with an inline list of categories or as a
  sub-group, is read as a `factor`, or an `ordered` factor when the
  categories are ordered.

- A nullable column is read as a vector with `NA` where the mask is set.

- A point geometry column is read as a matrix with a row for each row of
  the table and a column for each coordinate axis, with the axes as
  column names.

- A linestring geometry column is read as a list with, for each row of
  the table, a matrix of vertices, as for points.

- A polygon geometry column is read as a list with, for each row of the
  table, a list of rings, each a matrix of vertices. The first ring of a
  polygon is its exterior ring, any further rings are holes. Rings are
  closed: the last vertex of a ring is equal to its first vertex.

Column data passed to `add_column()` takes the same forms. Logical,
integer, double and character vectors, matrices and arrays are
supported, as well as factors and lists of geometries; other classes of
data, such as `Date`, must be converted to one of these first.

Rows are identified by their position in the table, from 1 to `nrow`.
Methods that take an argument `rows` take a vector of such row numbers.
Rows deleted with `delete()` are no longer part of the table: the rows
after them move up. Deleted rows remain in the arrays of the table,
marked in a deletion vector, until the table is compacted with
`compact()`.

The instance keeps a *selection* of rows, set with `select()` from the
contents of the rows or directly through the `selection` field. Methods
that read, update or delete rows act on the selection by default. The
selection is adjusted when rows are deleted or the table is compacted.
Rows are added with [`append()`](https://rdrr.io/r/base/append.html) and
changed with [`update()`](https://rdrr.io/r/stats/update.html). A
cursor, from `cursor()`, steps through rows one at a time; see
[zarr_table_cursor](https://r-cf.github.io/zarr.conventions/reference/zarr_table_cursor.md).

Changes to the table are written to the store immediately. The first
change claims the table for this R session in the `table:writer`
attribute of the group, so that other writers can see that the table is
being modified. The claim is released with `release()`, or when the
instance is garbage-collected. A table claimed by another writer cannot
be changed. All instances of this class in an R session share the claim.

Attributes other than those of this convention can be set on the group
and on the nodes of the columns, available through `column_node()`.

An instance created without a node only carries the identity of the
convention. This package uses such an instance to register the
convention with the `zarr` package; it has no other use.

## Super class

[`zarr::zarr_convention`](https://r-cf.github.io/zarr/reference/zarr_convention.html)
-\> `zarr_table`

## Active bindings

- `node`:

  (read-only) The Zarr group holding the table, or `NULL`.

- `is_table`:

  (read-only) `TRUE` when the group holds a table, i.e. its attributes
  declare this convention and list the columns of the table, `FALSE`
  otherwise.

- `nrow`:

  (read-only) The number of rows of the table, not counting deleted
  rows, or `NA` when the table has no columns. An error is thrown when
  the instance has no group or the group holds no table.

- `selection`:

  The selected rows: a vector of row numbers, or `NULL` when no rows are
  selected, i.e. all rows. Set to a vector of row numbers, or to `NULL`
  to clear the selection. An error is thrown when the group holds no
  table or the row numbers are not valid.

- `version`:

  (read-only) A counter of the changes to the rows and columns of the
  table made through this instance: adding or removing columns or rows,
  and compacting. Changing the values of rows does not count. Cursors
  use it to detect changes to the table.

- `writer`:

  (read-only) The claim on the table of the writer that is modifying it,
  as a list with elements "id", "since" and "agent", read from the
  store; or `NULL` when the table is not claimed. An error is thrown
  when the instance has no group.

- `chunk_rows`:

  The chunk length along the rows of all row-aligned arrays of the
  table. It is taken from the arrays of an existing table or, for a new
  table, set with the first column added, using the automatic chunking
  of `zarr`. It can be set before the first row-aligned column is added,
  but not after. `NA` when not yet known.

- `index`:

  The name of the column that is the row index of the table, or `NULL`
  if the table has none. Set to `NULL` to remove the index. The table
  must have the column; an error is thrown otherwise, or when the table
  is claimed by another writer.

- `primary_geometry`:

  The name of the column that is the primary geometry of the table, or
  `NULL` if not set. Set to `NULL` to remove it. The table must have the
  column and it must be a geometry column; an error is thrown otherwise,
  or when the table is claimed by another writer.

## Methods

### Public methods

- [`zarr_table$new()`](#method-zarr_table-initialize)

- [`zarr_table$print()`](#method-zarr_table-print)

- [`zarr_table$columns()`](#method-zarr_table-columns)

- [`zarr_table$column_node()`](#method-zarr_table-column_node)

- [`zarr_table$read_column()`](#method-zarr_table-read_column)

- [`zarr_table$read()`](#method-zarr_table-read)

- [`zarr_table$add_column()`](#method-zarr_table-add_column)

- [`zarr_table$remove_column()`](#method-zarr_table-remove_column)

- [`zarr_table$select()`](#method-zarr_table-select)

- [`zarr_table$append()`](#method-zarr_table-append)

- [`zarr_table$update()`](#method-zarr_table-update)

- [`zarr_table$cursor()`](#method-zarr_table-cursor)

- [`zarr_table$copy_to()`](#method-zarr_table-copy_to)

- [`zarr_table$delete()`](#method-zarr_table-delete)

- [`zarr_table$compact()`](#method-zarr_table-compact)

- [`zarr_table$claim()`](#method-zarr_table-claim)

- [`zarr_table$release()`](#method-zarr_table-release)

Inherited methods

- [`zarr::zarr_convention$as_list()`](https://r-cf.github.io/zarr/reference/zarr_convention.html#method-as_list)
- [`zarr::zarr_convention$clear()`](https://r-cf.github.io/zarr/reference/zarr_convention.html#method-clear)
- [`zarr::zarr_convention$register()`](https://r-cf.github.io/zarr/reference/zarr_convention.html#method-register)
- [`zarr::zarr_convention$set()`](https://r-cf.github.io/zarr/reference/zarr_convention.html#method-set)

------------------------------------------------------------------------

### `zarr_table$new()`

Create a new instance of a Zarr table.

#### Usage

    zarr_table$new(node = NULL)

#### Arguments

- `node`:

  A Zarr group that holds a table, or a group to which columns will be
  added. Omit only to create the instance that registers the convention
  with `zarr`: without a group, the methods for tables throw an error.

#### Details

An error is thrown when `node` is not a Zarr group.

#### Returns

A new instance of `zarr_table`.

------------------------------------------------------------------------

### `zarr_table$print()`

Print a summary of the table and its rows to the console.

#### Usage

    zarr_table$print(n = 20L, ...)

#### Arguments

- `n`:

  The largest number of rows of a table that is printed in full. Default
  is 20.

- `...`:

  Ignored.

#### Details

The summary lists the path of the group of the table, the number of rows
and columns, and, where set, the index and primary geometry of the
table, the selection, the number of deleted rows that have not been
compacted, and the claim of a writer. Below the summary, the rows of the
table are printed, with the type of each column under its name: the Zarr
data type of plain columns, "cat" or "ord" for categorical columns, and
the geometry type and axes of geometry columns. A table with more than
`n` rows is printed with its first and last 5 rows. Only the printed
rows are read from the store. Cells are cut to 24 characters; columns
that do not fit the width of the console are listed after the rows.
Point geometries are printed as their coordinates, linestring and
polygon geometries by their number of vertices.

#### Returns

Self, invisibly.

------------------------------------------------------------------------

### `zarr_table$columns()`

List the columns of the table.

#### Usage

    zarr_table$columns()

#### Details

An error is thrown when the instance has no group.

#### Returns

A `data.frame` with columns "name", "node", "encoding" and "type", with
one row for each column of the table, in the order of the table. The
encoding of a column whose node is missing, and absent types, are `NA`.
There are no rows when the group holds no table.

------------------------------------------------------------------------

### `zarr_table$column_node()`

Retrieve the node of a column, to read or write any of its attributes
other than those of this convention.

#### Usage

    zarr_table$column_node(name)

#### Arguments

- `name`:

  The name of the column.

#### Details

An error is thrown when the instance has no group, when the group holds
no table, or when the table has no column `name` or the node of the
column is missing.

#### Returns

The Zarr array or group of the column.

------------------------------------------------------------------------

### `zarr_table$read_column()`

Read the data of a column of the table.

#### Usage

    zarr_table$read_column(name, rows = self$selection)

#### Arguments

- `name`:

  The name of the column.

- `rows`:

  Optional, a vector with the numbers of the rows to read, in the order
  in which they are returned. Default is the selection, or all rows when
  there is no selection.

#### Details

An error is thrown when the instance has no group, when the group holds
no table, when the table has no column `name` or the node of the column
is missing, or when `rows` is not valid.

#### Returns

The data of the column, as described for this class, or `NULL` when the
column has an encoding that this class does not know.

------------------------------------------------------------------------

### `zarr_table$read()`

Read the table, or some of its columns and rows, as a `data.frame`.

#### Usage

    zarr_table$read(columns = NULL, rows = self$selection)

#### Arguments

- `columns`:

  Optional, a character vector with the names of the columns to read.
  Default is to read all columns.

- `rows`:

  Optional, a vector with the numbers of the rows to read, in the order
  in which they are returned. Default is the selection, or all rows when
  there is no selection.

#### Details

Columns with a fixed number of values per row, including point geometry
columns, are matrix columns of the `data.frame`; linestring and polygon
geometry columns are list columns. Columns with an encoding that this
class does not know are left out, with a warning. The index column of
the table, if any, is a column like any other.

An error is thrown when the instance has no group, when the group holds
no table, when `columns` has a name that is not a column of the table or
a column whose node is missing, or when `rows` is not valid.

#### Returns

A `data.frame`.

------------------------------------------------------------------------

### `zarr_table$add_column()`

Add a column to the table. When the group holds no table yet, the column
is its first column and the table is created.

#### Usage

    zarr_table$add_column(
      name,
      data,
      node = name,
      description = NULL,
      encoding = NULL,
      axes = NULL,
      data_type = NULL
    )

#### Arguments

- `name`:

  The name of the column.

- `data`:

  The data of the column.

- `node`:

  Optional, the name of the Zarr array or group that will hold the
  column. Default is `name`, which must then be a valid node name.

- `description`:

  Optional, a description of the column.

- `encoding`:

  Optional, one of "array", "nullable", "categorical", "point",
  "linestring" or "polygon" to override the encoding that follows from
  `data`, as described above.

- `axes`:

  Optional, for a geometry column, the coordinate axes of the vertices,
  from "x", "y", "z" and "m". Default is "x", "y", "z" and "m", in that
  order, for as many axes as the vertices have.

- `data_type`:

  Optional, the Zarr data type of the data of the column, e.g. "float32"
  or "int16". It must fit the R type of `data`. Default follows from
  `data`. Not used for factors.

#### Details

The encoding of the column follows from `data` and the arguments:

- A factor is encoded with an inline list of categories, or as a
  categorical sub-group when `encoding` is "categorical". Categories
  with their order are stored for an ordered factor.

- A list of matrices of vertices is a linestring geometry column, a list
  of lists of such matrices a polygon geometry column. `NULL` elements
  in the list are empty geometries. Polygon rings must be closed, with
  at least 4 vertices and the last vertex equal to the first. When all
  geometries are empty, `axes` must be given.

- A matrix with `axes` given, or with `encoding` "point", is a point
  geometry column.

- Any other vector, matrix or array is a plain column. Numeric columns,
  and columns with inline categories, are given a `table:missing_value`,
  so that missing values (`NA`) can be stored, also in rows added later:
  `NaN` for floating point data, the default fill value of the data type
  for integer data, and -1 for the codes of categories. A logical or
  character column with missing values, or any vector, matrix or array
  when `encoding` is "nullable", is encoded as a nullable sub-group with
  a mask.

The number of rows of the column, the length of a vector or list or the
number of rows of a matrix or array, must equal that of the other
columns of the table. All row-aligned arrays of the table are chunked
with the same length along the rows, see the `chunk_rows` field.

An error is thrown when the instance has no group, when the table is
claimed by another writer, when the table has deleted rows that have not
been removed with `compact()`, when the table already has a column
`name` or the group already has a node `node`, when the number of rows
does not match the table, when a polygon ring is not closed, or when
`data`, `encoding` or `axes` is not valid or the combination is not
supported.

#### Returns

Self, invisibly.

------------------------------------------------------------------------

### `zarr_table$remove_column()`

Remove a column from the table, deleting its node from the group.
**Warning:** this operation is irreversible for many stores!

#### Usage

    zarr_table$remove_column(name)

#### Arguments

- `name`:

  The name of the column.

#### Details

When the column is the index or the primary geometry of the table, that
property of the table is removed as well.

An error is thrown when the instance has no group, when the group holds
no table, when the table is claimed by another writer, when the table
has no column `name`, or when it is the last column of the table: a
table cannot be without columns, delete the group of the table instead.

#### Returns

Self, invisibly.

------------------------------------------------------------------------

### `zarr_table$select()`

Select rows of the table from their contents. The selection is used by
default by the methods that read, update and delete rows.

#### Usage

    zarr_table$select(expr, within = FALSE)

#### Arguments

- `expr`:

  An expression in the columns of the table, e.g.
  `elevation > 100 & climate == "arid"`.

- `within`:

  Logical, default `FALSE`. Select only from the rows of the current
  selection?

#### Details

The expression is evaluated with the columns of the table as variables,
in blocks of rows, so that only the columns used in the expression are
read and memory use is limited. Other variables are taken from the
environment in which `select()` is called. Use backticks for column
names that are not syntactic names. Columns with a fixed number of
values per row are matrices, so e.g. `m[, 1] > 0` tests the first value
of each row; geometry columns are lists. The expression must give a
logical vector with a value for each row, or a single value for all
rows; rows for which it gives `NA` are not selected.

An error is thrown when the instance has no group, when the group holds
no table, or when the expression does not give logical values.

#### Returns

Self, invisibly. The selection is in the `selection` field.

------------------------------------------------------------------------

### `zarr_table$append()`

Append rows to the table.

#### Usage

    zarr_table$append(data)

#### Arguments

- `data`:

  A `data.frame`, or a named list, with the data of the rows, with names
  equal to the names of the columns of the table.

#### Details

`data` must have a value for every column of the table, in the forms
described for this class, e.g. a vector for a plain column, a matrix for
a point column or a list of geometries for a linestring column. A
`data.frame` with such columns, including matrix columns and list
columns, is suitable. All columns are validated before any data is
written. Values for categorical columns may be factors or character
data; values that are not yet categories of the column are added as new
categories, unless the categories are ordered. `NA` can be appended to
columns that have a `table:missing_value`, or that are nullable.

The arrays of the table grow for each call, so appending many rows at
once is much more efficient than appending rows one at a time.

An error is thrown when the instance has no group, when the group holds
no table, when the table is claimed by another writer, when `data` does
not have exactly the columns of the table, or when the data of a column
does not have the same number of rows as the other columns or cannot be
stored in the column.

#### Returns

Self, invisibly.

------------------------------------------------------------------------

### `zarr_table$update()`

Change the values of rows of the table.

#### Usage

    zarr_table$update(values, rows = self$selection)

#### Arguments

- `values`:

  A named list, or a `data.frame`, with the new values.

- `rows`:

  A vector with the numbers of the rows to change, in the order of the
  values. Default is the selection, or all rows when there is no
  selection.

#### Details

`values` has an element for each column to change, in the forms
described for [`append()`](https://rdrr.io/r/base/append.html), with a
value for each of the rows, or a single value that is used for all rows.
All columns are validated before any data is written.

Only the chunks of the changed rows are written. An exception are
linestring and polygon columns where a new geometry has a different
number of vertices or rings than the geometry it replaces: then the
coordinates of the column are rewritten from the first changed row.

An error is thrown when the instance has no group, when the group holds
no table, when the table is claimed by another writer, when `values` has
a name that is not a column of the table, when `rows` is not valid, or
when a value does not have the right number of rows or cannot be stored
in its column.

#### Returns

Self, invisibly.

------------------------------------------------------------------------

### `zarr_table$cursor()`

Create a cursor to step through rows of the table one at a time.

#### Usage

    zarr_table$cursor(columns = NULL, rows = self$selection)

#### Arguments

- `columns`:

  Optional, a character vector with the names of the columns to read.
  Default is all columns.

- `rows`:

  Optional, a vector with the numbers of the rows to step through, in
  that order. Default is the selection, or all rows when there is no
  selection.

#### Details

An error is thrown when the instance has no group, when the group holds
no table, when `columns` has a name that is not a column of the table,
or when `rows` is not valid.

#### Returns

A
[zarr_table_cursor](https://r-cf.github.io/zarr.conventions/reference/zarr_table_cursor.md).

------------------------------------------------------------------------

### `zarr_table$copy_to()`

Copy the table, or some of its rows, to a new table in another group,
e.g. to copy a selection of rows from a large table in a remote store to
a local store.

#### Usage

    zarr_table$copy_to(dest, rows = self$selection)

#### Arguments

- `dest`:

  A Zarr group without children, in any writable store, that will hold
  the new table.

- `rows`:

  A vector with the numbers of the rows to copy, in the order of the new
  table. Default is the selection, or all rows when there is no
  selection.

#### Details

The new table is the same table as this one, with only the copied rows:
it has the same columns, in the same order and with the same nodes,
encodings, data types, categories, geometry axes, descriptions and other
attributes, and the same attributes of the group, including the index
and primary geometry of the table. The rows are those of `rows`, in that
order, without deleted rows: copying all rows of a table with deleted
rows gives a compacted copy, while this table is not changed.

How the new table is stored is decided by this package, as for any new
table, independent of how this table is stored: chunking, codecs and
missing values are those that `add_column()` uses. The `chunk_rows` of
the new table is the automatic chunk length of `zarr` for the number of
copied rows.

Rows are copied in blocks, so memory use is limited. The group
attributes of the new table are completed last, and the new table is
claimed for this R session.

A warning is given when this table is claimed by another writer, since
it may then be copied in an inconsistent state.

An error is thrown when the instance has no group, when the group holds
no table, when `dest` is not a Zarr group without children, when `rows`
is not valid or has no rows, or when the table has a column whose node
is missing or that has an unknown encoding.

#### Returns

A `zarr_table` instance for the new table.

------------------------------------------------------------------------

### `zarr_table$delete()`

Delete rows from the table. The rows are marked as deleted in the
deletion vector of the table, which is created when needed; the data of
the rows remains in the arrays of the table until it is compacted with
`compact()`. The rows after the deleted rows move up. The selection is
adjusted: deleted rows are removed from it, and the other rows get their
new numbers. When no rows of the selection remain, e.g. after deleting
the selection, the selection is cleared.

#### Usage

    zarr_table$delete(rows = self$selection)

#### Arguments

- `rows`:

  A vector with the numbers of the rows to delete. Default is the
  selection. Unlike other methods, there is no default to all rows.

#### Details

An error is thrown when the instance has no group, when the group holds
no table, when the table is claimed by another writer, when `rows` is
not valid, or when no rows are given and there is no selection.

#### Returns

Self, invisibly.

------------------------------------------------------------------------

### `zarr_table$compact()`

Remove the deleted rows from the arrays of the table, and the deletion
vector from the table. The rows that remain are moved in the arrays to
fill the space of the deleted rows, after which the arrays are shrunk.
**Warning:** this operation is irreversible for many stores, and the
table is inconsistent until it has completed!

#### Usage

    zarr_table$compact(keep_order = TRUE)

#### Arguments

- `keep_order`:

  Logical, default `TRUE`. Must the order of the rows be preserved?

#### Details

The rows are moved in the way that writes the least data for the
situation:

- When all deleted rows are at the end of the table, the arrays are only
  shrunk.

- When `keep_order` is `FALSE`, the deleted rows are filled with the
  last rows of the table, so only the chunks of the deleted rows and the
  last chunks of the table are written. The order of the rows changes:
  the moved rows take the place of the deleted rows.

- Otherwise, all rows after the first deleted row move up, preserving
  the order of the rows. This is also done when `keep_order` is `FALSE`
  but the table has a linestring or polygon column, since the
  coordinates of such a column must be rewritten from the first deleted
  row in any case.

The data is moved in blocks of rows, so memory use is limited to a chunk
of each column. The selection is adjusted to the new positions of its
rows.

An error is thrown when the instance has no group, when the group holds
no table, when the table is claimed by another writer, when all rows of
the table are deleted, or when the table has a column with an unknown
encoding. Zarr arrays cannot be empty in the `zarr` package, so a table
cannot be compacted to no rows, and the coordinates of a geometry column
keep one vertex when no rows have any.

#### Returns

Self, invisibly.

------------------------------------------------------------------------

### `zarr_table$claim()`

Claim the table for this R session, unless it is claimed by this session
already. Methods that change the table claim it themselves, so this
method is only needed to claim a table before a series of changes, e.g.
to make sure that no other writer starts changing it in the meantime.

#### Usage

    zarr_table$claim()

#### Details

An error is thrown when the instance has no group, or when the table is
claimed by another writer.

#### Returns

Self, invisibly.

------------------------------------------------------------------------

### `zarr_table$release()`

Release the claim of this R session on the table, so that other writers
can modify it. Use `force = TRUE` to remove the claim of another writer
that is no longer active, e.g. after a crash.

#### Usage

    zarr_table$release(force = FALSE)

#### Arguments

- `force`:

  Logical, default `FALSE`. Remove the claim of another writer?

#### Details

Nothing happens when the table is not claimed. An error is thrown when
the instance has no group, or when the table is claimed by another
writer and `force` is `FALSE`.

#### Returns

Self, invisibly.

## Examples

``` r
z <- zarr::create_zarr()
tbl <- zarr_table$new(z$add_group("/", "stations"))
tbl$add_column("station_id", c("A01", "A02", "B17"))
tbl$add_column("elevation", c(12.5, NA, 340), description = "Elevation (m)")
tbl$add_column("climate", factor(c("temperate", "arid", "temperate")))
tbl$add_column("location", cbind(c(4.9, 5.1, 2.3), c(52.4, 52.0, 41.4)),
               axes = c("x", "y"))
tbl$index <- "station_id"
tbl$columns()
#>         name       node encoding    type
#> 1 station_id station_id    array  string
#> 2  elevation  elevation    array float64
#> 3    climate    climate    array  string
#> 4   location   location    point float64
tbl$read()
#>   station_id elevation   climate location.x location.y
#> 1        A01      12.5 temperate        4.9       52.4
#> 2        A02        NA      arid        5.1       52.0
#> 3        B17     340.0 temperate        2.3       41.4
tbl$read_column("location", rows = c(3, 1))
#>        x    y
#> [1,] 2.3 41.4
#> [2,] 4.9 52.4
tbl$append(data.frame(station_id = "C02", elevation = 75,
                      climate = factor("polar"),
                      location = I(matrix(c(3.1, 50.2), 1))))
tbl$select(elevation > 50)
tbl$read()
#>   station_id elevation   climate location.x location.y
#> 1        B17       340 temperate        2.3       41.4
#> 2        C02        75     polar        3.1       50.2
tbl$update(list(climate = "temperate"))
tbl$delete()
tbl$selection
#> NULL
tbl$nrow
#> [1] 2
tbl$compact()
tbl$release()
```
