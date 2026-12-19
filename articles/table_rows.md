# Working with the rows of a table

The `table` convention stores a table in a Zarr group, with each column
in its own row-aligned array, or a small sub-group of arrays. This
layout is *columnar*: reading one column of many rows is cheap, but the
values of a single row are spread over as many arrays as the table has
columns. The `zarr_table` class nevertheless offers the familiar
operations on rows: selecting rows by their contents, appending,
updating and deleting rows, and stepping through rows with a cursor.
This article shows how they work, what they cost in a columnar store,
and what to keep in mind when a table is written.

``` r

library(zarr.conventions)
```

## A table to work with

The examples use a small table of weather stations, in a Zarr store in
memory. The chunk length along the rows is set to 4 so that even this
small table spans several chunks.

``` r

z <- zarr::create_zarr()
grp <- z$add_group("/", "stations")
tbl <- ztable(grp)
tbl$chunk_rows <- 4
tbl$add_column("id", sprintf("S%02d", 1:10))
tbl$add_column("elevation", c(12, 340, NA, 1250, 85, 610, 2210, 45, NA, 930))
tbl$add_column("climate", factor(c("coastal", "mountain", "coastal", "mountain", "coastal",
                                   "inland", "mountain", "coastal", "inland", "inland")))
tbl$add_column("location", cbind(x = c(2.1, 1.8, 3.2, 1.5, 2.9, 0.6, 1.2, 3.1, 0.4, 0.9),
                                 y = c(41.4, 42.3, 41.9, 42.5, 41.6, 41.6, 42.6, 41.8, 41.2, 41.9)),
               axes = c("x", "y"))
tbl$index <- "id"
tbl
#> # Zarr table /stations: 10 rows x 4 columns
#> # Index: id
#> # Claimed by this R session
#>    id       elevation climate    location
#>    <string> <float64> <cat>    <point xy>
#>  1 S01             12 coastal  (2.1 41.4)
#>  2 S02            340 mountain (1.8 42.3)
#>  3 S03             NA coastal  (3.2 41.9)
#>  4 S04           1250 mountain (1.5 42.5)
#>  5 S05             85 coastal  (2.9 41.6)
#>  6 S06            610 inland   (0.6 41.6)
#>  7 S07           2210 mountain (1.2 42.6)
#>  8 S08             45 coastal  (3.1 41.8)
#>  9 S09             NA inland   (0.4 41.2)
#> 10 S10            930 inland   (0.9 41.9)
```

## Rows and row numbers

Rows are identified by their position in the table, from 1 to `nrow`.
Methods that take an argument `rows` take a vector of such row numbers,
in any order; rows are returned in the order given:

``` r

tbl$read(c("id", "elevation"), rows = c(7, 2, 4))
#>    id elevation
#> 1 S07      2210
#> 2 S02       340
#> 3 S04      1250
```

The table has no other identity for its rows unless it has an index
column, here `id`. Row numbers change when rows are deleted, as shown
below, while the values of the index column do not. Use the index column
to refer to rows over a longer time.

## Selecting rows

`select()` selects rows from their contents, with an expression in the
columns of the table:

``` r

tbl$select(elevation > 500)
tbl$selection
#> [1]  4  6  7 10
```

The selection is a vector of row numbers kept by the instance. `read()`,
`read_column()`, [`update()`](https://rdrr.io/r/stats/update.html),
`delete()` and `cursor()` act on the selection when no rows are given:

``` r

tbl$read(c("id", "elevation", "climate"))
#>    id elevation  climate
#> 1 S04      1250 mountain
#> 2 S06       610   inland
#> 3 S07      2210 mountain
#> 4 S10       930   inland
```

The expression is evaluated with the columns as variables. Columns with
several values per row, such as point geometries, are matrices, and
variables that are not columns are taken from the environment in which
`select()` is called. Rows for which the expression is `NA`, like the
stations without an elevation, are not selected. `within = TRUE` narrows
the current selection instead of selecting from all rows:

``` r

west <- 1.5
tbl$select(location[, "x"] < west, within = TRUE)
tbl$read_column("id")
#> [1] "S06" "S07" "S10"
```

The selection can also be set directly, and is cleared by setting it to
`NULL`:

``` r

tbl$selection <- c(1, 3, 5)
tbl$read_column("id")
#> [1] "S01" "S03" "S05"
tbl$selection <- NULL
```

`select()` reads only the columns used in the expression, in blocks of
rows, so it can be used on tables that do not fit in memory.

## Appending rows

[`append()`](https://rdrr.io/r/base/append.html) adds rows at the end of
the table. It takes a `data.frame` or a named list with a value for
every column, in the same forms as returned by `read()`. Values that are
not yet categories of a categorical column are added as new categories,
and `NA` is stored as the missing value of the column:

``` r

tbl$append(data.frame(
  id = c("S11", "S12"),
  elevation = c(1580, NA),
  climate = c("alpine", "coastal"),
  location = I(matrix(c(1.0, 2.6, 42.4, 41.5), 2))
))
tbl$nrow
#> [1] 12
tbl$read(rows = 9:12)
#>    id elevation climate location.x location.y
#> 1 S09        NA  inland        0.4       41.2
#> 2 S10       930  inland        0.9       41.9
#> 3 S11      1580  alpine        1.0       42.4
#> 4 S12        NA coastal        2.6       41.5
levels(tbl$read_column("climate"))
#> [1] "coastal"  "inland"   "mountain" "alpine"
```

All columns are validated before anything is written, so a value that
does not fit leaves the table as it was:

``` r

tbl$append(list(id = "S13", elevation = "high", climate = "inland", location = cbind(1, 42)))
#> Error:
#> ! Column "elevation" cannot store character data in data type float64
tbl$nrow
#> [1] 12
```

Each call to [`append()`](https://rdrr.io/r/base/append.html) grows
every array of the table and rewrites its last chunk. Appending many
rows at once is therefore much more efficient than appending rows one at
a time.

## Updating rows

[`update()`](https://rdrr.io/r/stats/update.html) changes the values of
rows, for the columns given. A single value is used for all rows:

``` r

tbl$update(list(elevation = c(30, 55)), rows = c(3, 9))
tbl$select(climate == "inland")
tbl$update(list(climate = "interior"))
tbl$read(c("id", "elevation", "climate"))
#>    id elevation  climate
#> 1 S06       610 interior
#> 2 S09        55 interior
#> 3 S10       930 interior
tbl$selection <- NULL
```

Only the chunks that hold the changed rows are written. Geometry columns
with a variable number of vertices per row, `linestring` and `polygon`,
are an exception: when a new geometry has a different number of vertices
than the one it replaces, the coordinates of the column are rewritten
from the first changed row.

## Deleting rows

`delete()` deletes rows. The rows after them move up, so their row
numbers change:

``` r

tbl$delete(c(2, 4))
tbl$nrow
#> [1] 10
tbl$read_column("id")
#>  [1] "S01" "S03" "S05" "S06" "S07" "S08" "S09" "S10" "S11" "S12"
```

The selection is adjusted to the new row numbers, and deleting the
selected rows clears it:

``` r

tbl$select(is.na(elevation))
tbl$read_column("id")
#> [1] "S12"
tbl$delete()
tbl$selection
#> NULL
tbl$nrow
#> [1] 9
```

### The deletion vector

Removing rows from a columnar store means moving the data of all rows
after them, in every column. `delete()` therefore does not remove the
data. It marks the rows as deleted in a *deletion vector*, a boolean
array with a value for each row in the arrays of the table, that is part
of the table convention. Readers of the table, in any language, must
skip the rows marked in it. Only the chunks of the deletion vector that
hold the deleted rows are written, whatever the columns of the table.

``` r

tbl$node$attribute("table:deleted")
#> [1] "_deleted"
dv <- tbl$node$children[["_deleted"]]
which(dv$read())
#> [1]  2  4 12
```

### Compacting

The data of deleted rows remains in the arrays until the table is
compacted with `compact()`. This moves the data of the remaining rows
into the space of the deleted rows, shrinks the arrays and removes the
deletion vector:

``` r

tbl$compact()
tbl$column_node("id")$shape
#> [1] 9
tbl$node$attribute("table:deleted")
#> NULL
```

`compact()` chooses how to move the rows:

- When all deleted rows are at the end of the table, the arrays are only
  shrunk.
- By default, all rows after the first deleted row move up, which
  preserves the order of the rows but writes all chunks after the first
  deleted row.
- With `keep_order = FALSE`, the deleted rows are filled with the last
  rows of the table, so only the chunks of the deleted rows and the last
  chunks are written. The order of the rows changes. This is not done
  when the table has `linestring` or `polygon` columns, because their
  coordinates must be rewritten from the first deleted row anyway.

Compacting is an expensive operation on a large table, so it is best
done occasionally, after many rows have been deleted, rather than after
every deletion. Columns cannot be added to a table while it has deleted
rows, so compact the table first.

## Copying rows to a new table

`copy_to()` copies the table, or some of its rows, to a new table in
another group, which may be in another store. A typical use is to copy a
selection of rows from a large table in a remote, read-only store, such
as an HTTP store, to a local store:

``` r

local <- zarr::create_zarr()
tbl$select(climate == "coastal")
coastal <- tbl$copy_to(local$add_group("/", "coastal"))
coastal$read()
#>    id elevation climate location.x location.y
#> 1 S01        12 coastal        2.1       41.4
#> 2 S03        30 coastal        3.2       41.9
#> 3 S05        85 coastal        2.9       41.6
#> 4 S08        45 coastal        3.1       41.8
```

The new table is the same table as the original, with only the copied
rows: it has the same columns, with the same encodings, data types,
categories, descriptions and other attributes, and the same attributes
of the group, such as the index column. The rows are those of `rows`
(here the selection), in that order, without any deleted rows. How the
new table is stored, its chunking and compression, is decided by this
package as for any new table, independent of how the original is stored.
The rows are copied in blocks, so the selection does not need to fit in
memory.

Copying all rows of a table with deleted rows gives a compacted copy,
while the original table is not changed. For a table with many deleted
rows this is an alternative to `compact()` that never leaves the
original in an inconsistent state.

``` r

coastal$release()
tbl$selection <- NULL
```

## Cursors

A cursor steps through rows one at a time, in the sense of a cursor in a
relational database. It is created with `cursor()`, for some or all
columns and for the selection or all rows, and starts before the first
row. `move_next()` moves it to the next row, whose values are then in
the `values` field. The current row can be changed with
[`update()`](https://rdrr.io/r/stats/update.html), and marked for
deletion with `delete()`:

``` r

cur <- tbl$cursor(c("id", "elevation"))
while (cur$move_next()) {
  v <- cur$values
  if (v$elevation > 2000) cur$delete()
  else if (v$elevation < 50) cur$update(list(elevation = 50))
}
cur$marked
#> [1] 5
cur$close()
tbl$read(c("id", "elevation"))
#>    id elevation
#> 1 S01        50
#> 2 S03        50
#> 3 S05        85
#> 4 S06       610
#> 5 S08        50
#> 6 S09        55
#> 7 S10       930
#> 8 S11      1580
```

The rows marked for deletion are deleted when the cursor is closed, so
that the rows of the cursor keep their numbers while it is open.
`fetch(n)` reads the next `n` rows as a `data.frame`:

``` r

cur <- tbl$cursor("id")
cur$fetch(3)
#>    id
#> 1 S01
#> 2 S03
#> 3 S05
cur$fetch(3)
#>    id
#> 1 S06
#> 2 S08
#> 3 S09
cur$close()
```

The cursor reads rows from the table a chunk at a time, so each chunk is
read only once while stepping through the rows. A cursor becomes invalid
when rows or columns are added to or removed from the table, or the
table is compacted, through the instance that created it; any further
use then gives an error. Changing values with
[`update()`](https://rdrr.io/r/stats/update.html) does not invalidate a
cursor.

``` r

cur <- tbl$cursor("id")
cur$move_next()
#> [1] TRUE
tbl$append(list(id = "S14", elevation = 300, climate = "inland", location = cbind(0.8, 41.7)))
cur$move_next()
#> Error:
#> ! The rows or columns of the table have changed since the cursor was created
```

## Writing and concurrency

The operations above change several arrays for a single change to the
table: appending a row grows every column, and deleting rows changes the
deletion vector. Zarr itself has no transactions: there is no way to
change several arrays, or even several chunks of one array, so that the
change becomes visible all at once. Two consequences follow:

- **A table that is read while it is written may be read in an
  inconsistent state**, e.g. with some columns already appended to and
  others not.
- **Two processes that write the same table at the same time may leave
  it inconsistent**, e.g. when both append rows, or one deletes rows
  while the other compacts the table.

The table convention therefore assumes a single writer, and offers a way
for writers and readers to recognise each other: the `table:writer`
attribute of the table.

### The writer claim

The first change to a table through this package claims the table for
the R session, by setting the `table:writer` attribute to an identifier
of the session, the time of the claim and a description of the writer:

``` r

str(tbl$writer)
#> List of 3
#>  $ id   : chr "ip-10-0-130-180-7757-1e4dc1deaf9"
#>  $ since: chr "2026-12-19T13:53:23Z"
#>  $ agent: chr "zarr.conventions 0.0.0.9000, R 4.6.2, ip-10-0-130-180"
```

The claim remains in place, while the session keeps changing the table,
until it is released with `release()`, or the instance of `zarr_table`
is garbage-collected or the R session ends. All instances in a session
share the claim, so a table can be changed through several instances in
the same session.

``` r

tbl$release()
tbl$writer
#> NULL
```

A table that is claimed by another writer, in another R session or by
other software that follows the convention, cannot be changed. Reading
it is allowed, but the reader should keep in mind that the table may be
in the middle of a change.

``` r

grp <- tbl$node
grp$set_attribute("table:writer", list(id = "other", since = "2026-12-13T09:00:00Z",
                                       agent = "another R session on host xyz"))
grp$save()
tbl$delete(1)
#> Error:
#> ! The table is being modified by another writer (another R session on host xyz, since 2026-12-13T09:00:00Z). Use `release(force = TRUE)` only if that writer is no longer active
tbl$nrow
#> [1] 9
```

A claim is removed by the writer that set it. A claim may remain after a
crash of its writer; it can then be removed with
`release(force = TRUE)`, but only after making sure that the writer is
no longer active:

``` r

tbl$release(force = TRUE)
tbl$writer
#> NULL
```

### What the claim does and does not do

The claim is a cooperative protocol, not a lock. Setting it is not
atomic: two writers that claim a table at almost the same moment may
both succeed. What it reliably catches are the conflicts that occur in
practice: a second R session that opens a table that is being changed, a
background job that is still running, a script that is run twice. These
conflicts last as long as the writing session, not for the few
milliseconds in which a claim is set.

Some guidelines follow from this:

- **Release the claim when you are done.** A claim that is left in place
  blocks all other writers until it is released. Call `release()` at the
  end of a script that changes a table, rather than relying on garbage
  collection.
- **Do not force a release lightly.** `release(force = TRUE)` removes
  the claim of another writer that may still be active, and so removes
  the only protection against concurrent changes.
- **Keep reading and writing apart in time** where possible: read a
  table after its writer has finished, e.g. when its claim has gone.
- **Prefer few large operations over many small ones.** Each call to
  [`append()`](https://rdrr.io/r/base/append.html), `delete()` or
  `compact()` changes the table step by step; fewer calls leave fewer
  moments at which the table is inconsistent.
- **Compaction is the most sensitive operation.** It rewrites the data
  of many rows in all columns. If it is interrupted, the rows of the
  columns may no longer line up, and the table must be restored from a
  copy. Make a copy of a valuable table first, or copy the remaining
  rows to a new table with `copy_to()` instead.

### Atomic changes need a transactional store

The convention deliberately does not try to make changes atomic: that
cannot be done reliably with the plain reading and writing of keys that
every Zarr store offers, on every operating system and in every
language. Atomicity and isolation are properties of the store. A
transactional Zarr store, such as [Icechunk](https://icechunk.io), makes
a set of changes visible at once, as a new snapshot of the store, and
lets readers keep reading the previous snapshot in the meantime. The
`zarr` package does not offer such a store at this time; the stores it
offers write each key on its own. With a transactional store, the writer
claim would still be useful to coordinate writers.
