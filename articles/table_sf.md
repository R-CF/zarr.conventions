# Simple features with the table convention

The `table` convention stores tabular data in a Zarr group, with one
node per column. Three of its column encodings hold geometries,
following the OGC Simple Features model: `point`, `linestring` and
`polygon`. In R, simple features are mostly handled with the
[sf](https://r-spatial.github.io/sf/) package, but `sf` depends on the
GDAL, PROJ and GEOS system libraries. This package does not depend on
`sf`, so it reads and writes geometries as plain R structures of
coordinates instead.

These structures are the same ones `sf` uses inside its geometry
objects, so converting between the two takes only a few lines of code.
This article shows how, and how the attribute data in the other columns
of the table comes along.

``` r

library(zarr.conventions)
library(sf)
```

## Geometries in a table

A `zarr_table` reads a geometry column as follows:

| Encoding | R structure | `sf` geometry |
|----|----|----|
| `point` | a matrix with a row per table row and a column per axis | `POINT` |
| `linestring` | a list with a matrix of vertices for each table row | `LINESTRING` |
| `polygon` | a list with a list of rings for each table row, each ring a matrix of vertices | `POLYGON` |

The columns of the matrices are named after the `table:axes` property of
the column, from “x”, “y”, “z” and “m”. An empty geometry is a matrix
without rows (`linestring`) or an empty list (`polygon`). Polygon rings
are closed: the last vertex of each ring equals the first. The first
ring of a polygon is its exterior ring and any further rings are holes.
This is exactly how `sf` stores them.

As an example, here is a small table of trajectories. Each has an
identifier, the type of platform, its starting position as a `point`
column and its track as a `linestring` column. The track is the primary
geometry of the table.

``` r

z <- zarr::create_zarr()
grp <- z$add_group("/", "trajectories")
tbl <- ztable(grp)
tbl$add_column("id", c("T1", "T2", "T3"))
tbl$add_column("platform", factor(c("glider", "ship", "glider")))
tbl$add_column("start", cbind(c(2.1, 3.0, 2.5), c(41.2, 41.0, 41.6)), axes = c("x", "y"))
tbl$add_column("track", list(
  cbind(c(2.1, 2.3, 2.6, 2.8), c(41.2, 41.3, 41.3, 41.5)),
  cbind(c(3.0, 3.4), c(41.0, 40.8)),
  cbind(c(2.5, 2.4, 2.2), c(41.6, 41.8, 41.9))
))
tbl$index <- "id"
tbl$primary_geometry <- "track"
tbl$columns()
#>       name     node   encoding    type
#> 1       id       id      array  string
#> 2 platform platform      array  string
#> 3    start    start      point float64
#> 4    track    track linestring float64
str(tbl$read_column("track"))
#> List of 3
#>  $ : num [1:4, 1:2] 2.1 2.3 2.6 2.8 41.2 41.3 41.3 41.5
#>   ..- attr(*, "dimnames")=List of 2
#>   .. ..$ : NULL
#>   .. ..$ : chr [1:2] "x" "y"
#>  $ : num [1:2, 1:2] 3 3.4 41 40.8
#>   ..- attr(*, "dimnames")=List of 2
#>   .. ..$ : NULL
#>   .. ..$ : chr [1:2] "x" "y"
#>  $ : num [1:3, 1:2] 2.5 2.4 2.2 41.6 41.8 41.9
#>   ..- attr(*, "dimnames")=List of 2
#>   .. ..$ : NULL
#>   .. ..$ : chr [1:2] "x" "y"
```

## From a table to `sf`

### Geometry columns

An `sf` geometry column is an `sfc` object: a list of `sfg` geometries,
one per row. The constructors
[`st_point()`](https://r-spatial.github.io/sf/reference/st.html),
[`st_linestring()`](https://r-spatial.github.io/sf/reference/st.html)
and [`st_polygon()`](https://r-spatial.github.io/sf/reference/st.html)
take the same structures that the table returns, one row at a time. Two
details need attention:

- `sf` needs the axes in the order x, y, z, m, but the convention allows
  any order, e.g. `c("y", "x")`. The coordinates are therefore put in
  that order first.
- `sf` reads three coordinates as x, y, z unless told otherwise. The
  `dim` argument, such as “XYM”, is therefore always given, taken from
  the axes of the column.

The function below converts the data of a geometry column into an `sfc`
object, given its encoding and axes:

``` r

as_sfc <- function(x, encoding, axes) {
  keep <- match(intersect(c("x", "y", "z", "m"), axes), axes)
  d <- toupper(paste(axes[keep], collapse = ""))
  sfc <- switch(encoding,
    point      = lapply(seq_len(nrow(x)), function(i) st_point(x[i, keep], dim = d)),
    linestring = lapply(x, function(m) st_linestring(m[, keep, drop = FALSE], dim = d)),
    polygon    = lapply(x, function(p)
                   st_polygon(lapply(p, function(r) r[, keep, drop = FALSE]), dim = d)))
  st_sfc(sfc)
}
```

Taking `d` from the axes, rather than from the vertices of each
geometry, means empty geometries get the same dimension as the others.

### Attribute data

An `sf` object is a `data.frame` with one or more `sfc` columns, one of
which is the *active* geometry column. Spatial operations use the active
column. Any other column, of any type, holds attribute data that belongs
to the geometry in the same row.
[`st_sf()`](https://r-spatial.github.io/sf/reference/sf.html) makes an
`sf` object from a `data.frame`, and its argument `sf_column_name` sets
the active geometry column.

This model maps directly onto the table convention: the table is read as
a `data.frame` with `read()`, each geometry column is replaced by its
`sfc` conversion, and the primary geometry of the table becomes the
active geometry column. If the table has no primary geometry, its first
geometry column is used.

``` r

table_to_sf <- function(tbl, columns = NULL, rows = NULL) {
  df <- tbl$read(columns, rows)
  cols <- tbl$columns()
  geom <- cols[cols$encoding %in% c("point", "linestring", "polygon") & cols$name %in% names(df), ]
  for (i in seq_len(nrow(geom))) {
    axes <- as.character(tbl$column_node(geom$name[i])$attribute("table:axes"))
    df[[geom$name[i]]] <- as_sfc(df[[geom$name[i]]], geom$encoding[i], axes)
  }
  active <- tbl$primary_geometry
  if (is.null(active) || !active %in% geom$name) active <- geom$name[1L]
  st_sf(df, sf_column_name = active)
}

x <- table_to_sf(tbl)
x
#> Simple feature collection with 3 features and 2 fields
#> Active geometry column: track
#> Geometry type: LINESTRING
#> Dimension:     XY
#> Bounding box:  xmin: 2.1 ymin: 40.8 xmax: 3.4 ymax: 41.9
#> CRS:           NA
#>   id platform            start                          track
#> 1 T1   glider POINT (2.1 41.2) LINESTRING (2.1 41.2, 2.3 4...
#> 2 T2     ship     POINT (3 41)    LINESTRING (3 41, 3.4 40.8)
#> 3 T3   glider POINT (2.5 41.6) LINESTRING (2.5 41.6, 2.4 4...
```

The result is an ordinary `sf` object, with the identifier and platform
as attribute data and the track as the active geometry. Columns and rows
can be selected when reading, just as with `read()`:

``` r

table_to_sf(tbl, columns = c("id", "start"), rows = c(2, 3))
#> Simple feature collection with 2 features and 1 field
#> Geometry type: POINT
#> Dimension:     XY
#> Bounding box:  xmin: 2.5 ymin: 41 xmax: 3 ymax: 41.6
#> CRS:           NA
#>   id            start
#> 1 T2     POINT (3 41)
#> 2 T3 POINT (2.5 41.6)
```

### Coordinate reference system

The table convention does not record the coordinate reference system
(CRS) of a geometry column. That is left to the `proj` convention. The
CRS of the `sf` object is therefore not set, and has to be assigned
before any computation that needs it:

``` r

st_crs(x) <- 4326
st_length(x)
#> Units: [m]
#> [1] 72941.32 40308.78 43689.77
```

### More than one geometry column

`sf` allows several geometry columns, of which one is active at any
time, just like the primary geometry of a table. The active geometry
column can be changed with
[`st_geometry()`](https://r-spatial.github.io/sf/reference/st_geometry.html):

``` r

st_geometry(x) <- "start"
st_geometry_type(x)
#> [1] POINT POINT POINT
#> 18 Levels: GEOMETRY POINT LINESTRING POLYGON MULTIPOINT ... TRIANGLE
```

## From `sf` to a table

Converting the other way is even simpler, because the class of an `sfg`
geometry is the only thing that sets it apart from the structure that
`add_column()` expects. Removing the class with
[`unclass()`](https://rdrr.io/r/base/class.html) leaves a numeric vector
for a point, a matrix for a linestring and a list of matrices for a
polygon. The class also gives the axes: an `sfg` has class
`c("XYM", "LINESTRING", "sfg")` for a linestring with measures, for
instance.

The `sf` object is written column by column. Attribute columns are
written as they are, and the active geometry column becomes the primary
geometry of the table. The convention supports only `POINT`,
`LINESTRING` and `POLYGON` geometries, so the geometry columns are
checked before anything is written: otherwise an unsupported geometry
type would leave a partially written table.

``` r

sf_to_table <- function(x, tbl) {
  geom <- names(x)[vapply(x, inherits, logical(1L), "sfc")]
  types <- vapply(x[geom], function(g) class(g)[1L], character(1L))
  bad <- !types %in% c("sfc_POINT", "sfc_LINESTRING", "sfc_POLYGON")
  if (any(bad))
    stop("Unsupported geometry type: ", paste(unique(types[bad]), collapse = ", "), call. = FALSE)

  for (nm in names(x)) {
    col <- x[[nm]]
    if (nm %in% geom) {
      axes <- tolower(strsplit(class(col[[1L]])[1L], "")[[1L]])
      data <- if (types[nm] == "sfc_POINT") do.call(rbind, lapply(col, unclass))
              else lapply(col, unclass)
      tbl$add_column(nm, data, axes = axes)
    } else
      tbl$add_column(nm, col)
  }
  tbl$primary_geometry <- attr(x, "sf_column")
  invisible(tbl)
}
```

As an example, take the counties of North Carolina that come with `sf`.
Their geometries are `MULTIPOLYGON`s, which the convention does not
support:

``` r

nc <- st_read(system.file("shape/nc.shp", package = "sf"), quiet = TRUE)
sf_to_table(nc, zarr_table$new(z$add_group("/", "nc_multi")))
#> Error:
#> ! Unsupported geometry type: sfc_MULTIPOLYGON
```

[`st_cast()`](https://r-spatial.github.io/sf/reference/st_cast.html)
splits each multipolygon into its polygons, one per row, repeating the
attribute data of the county on each of these rows (hence the warning).
The result can be written to a table:

``` r

nc_poly <- st_cast(nc, "POLYGON")
#> Warning in st_cast.sf(nc, "POLYGON"): repeating attributes for all
#> sub-geometries for which they may not be constant
nct <- sf_to_table(nc_poly, zarr_table$new(z$add_group("/", "nc")))
nct$nrow
#> [1] 108
head(nct$columns())
#>        name      node encoding    type
#> 1      AREA      AREA    array float64
#> 2 PERIMETER PERIMETER    array float64
#> 3     CNTY_     CNTY_    array float64
#> 4   CNTY_ID   CNTY_ID    array float64
#> 5      NAME      NAME    array  string
#> 6      FIPS      FIPS    array  string
nct$primary_geometry
#> [1] "geometry"
```

Reading the table back gives the same attribute data and geometries,
once the CRS has been set again:

``` r

back <- table_to_sf(nct)
st_crs(back) <- st_crs(nc_poly)
all.equal(st_drop_geometry(back), st_drop_geometry(nc_poly), check.attributes = FALSE)
#> [1] TRUE
all(diag(st_equals_exact(back, nc_poly, par = 0, sparse = FALSE)))
#> [1] TRUE
```

## Caveats

- Column names become node names in the Zarr group by default, so they
  must be valid node names. A column with another name can be written
  with the `node` argument of `add_column()`.
- `add_column()` accepts logical, integer, double and character data,
  and factors. Other classes, such as `Date` or `POSIXct`, must be
  converted first, e.g. to a number or a character string.
- An empty `POINT` in `sf` has `NA` coordinates. A `point` column has no
  empty geometries, so such points cannot be written.
- Multi-geometries and mixed geometry types (`sfc_GEOMETRY`) are not
  supported by the convention. Multi-geometries can be split with
  [`st_cast()`](https://r-spatial.github.io/sf/reference/st_cast.html),
  as shown above.
- The CRS is lost both ways. Record it with the `proj` convention when
  the table has to carry it.
