# Internal classes for the columns of a "table" convention table, one class
# for each encoding. A column object wraps the node of the column and knows how
# to decode and encode its data and how to write, move and truncate its rows.
# Encoding is split from writing: `prepare()` validates and encodes the data of
# a column, so that all columns can be validated before any is written. Rows
# are always
# physical rows: positions along the row axis of the arrays, including deleted
# rows. Arguments with rows are sorted, unique integer vectors.

# Base class for columns whose data is held in row-aligned arrays
table_column <- R6::R6Class('table_column',
  cloneable = FALSE,
  private = list(
    # The node of the column
    .node = NULL,

    # The names of the fixed child arrays of a column that is a group
    parts = character(0),

    # The child arrays of the column node. Children that the node does not
    # know yet, e.g. in a store that cannot list its contents, are opened by
    # their names.
    children = function() {
      node <- private$.node
      for (nm in setdiff(private$parts, names(node$children)))
        node$get_node(nm)
      node$children
    },

    # The arrays of the column whose first dimension is the row axis
    row_arrays = function() {
      list(private$.node)
    },

    # The decoded data of the physical rows from:to
    read_span = function(from, to) {
      stop('Not implemented', call. = FALSE) # nocov
    },

    # Add new categories to the column
    add_categories = function(new) {
      stop('Not implemented', call. = FALSE) # nocov
    }
  ),
  public = list(
    # Create the column object for the node of a column
    initialize = function(node) {
      private$.node <- node
    },

    # The decoded data of physical rows `rows`, read by chunk
    read = function(rows) {
      if (!length(rows))
        return(.rows_take(private$read_span(1L, 1L), integer(0)))
      parts <- lapply(.table_clusters(rows, self$chunk_length), function(r)
        .rows_take(private$read_span(r[1L], r[length(r)]), r - r[1L] + 1L))
      .rows_bind(parts)
    },

    # The decoded data of physical rows `rows`, in any order
    read_any = function(rows) {
      if (!is.unsorted(rows)) return(self$read(rows))
      sorted <- sort(rows)
      x <- self$read(sorted)
      if (is.null(x)) x else .rows_take(x, match(rows, sorted))
    },

    # Validate and encode the data `x` of `n` rows for column `name`. Returns a
    # list with the encoded data of each of the row arrays, and any new
    # categories.
    prepare = function(x, n, name) {
      stop('Not implemented', call. = FALSE) # nocov
    },

    # Append encoded data to the column
    append = function(enc) {
      if (length(enc$categories)) private$add_categories(enc$categories)
      arrs <- private$row_arrays()
      n <- self$nrow
      for (i in seq_along(arrs)) {
        .arr_grow(arrs[[i]], NROW(enc$arrays[[i]]))
        .arr_write_span(arrs[[i]], enc$arrays[[i]], n + 1)
      }
    },

    # Write encoded data to physical rows `rows`
    write_rows = function(enc, rows) {
      if (length(enc$categories)) private$add_categories(enc$categories)
      arrs <- private$row_arrays()
      for (i in seq_along(arrs))
        .arr_write_rows(arrs[[i]], enc$arrays[[i]], rows)
    },

    # Move the data of rows `src` to rows `dst`, of the same length, with
    # dst < src for every element.
    move_rows = function(src, dst) {
      for (arr in private$row_arrays())
        .arr_write_rows(arr, .arr_read_rows(arr, src), dst)
    },

    # Can the column be truncated to the physical rows `keep`? An error with a
    # reason if not.
    check_compact = function(keep) {
      invisible(TRUE)
    },

    # Shrink the column to its first `n` rows
    truncate = function(n) {
      for (arr in private$row_arrays())
        .arr_truncate(arr, n)
    }
  ),
  active = list(
    # Is the column held in row-aligned arrays?
    row_aligned = function(value) {
      TRUE
    },

    # The Zarr data type of the values of the column
    data_type = function(value) {
      private$row_arrays()[[1L]]$data_type$data_type
    },

    # The number of physical rows of the column
    nrow = function(value) {
      private$row_arrays()[[1L]]$shape[1L]
    },

    # The chunk length along the row axis
    chunk_length = function(value) {
      private$row_arrays()[[1L]]$chunking$chunk_shape[1L]
    }
  )
)

# A plain array column, with an optional missing value and inline categories
table_column_array <- R6::R6Class('table_column_array',
  inherit = table_column,
  cloneable = FALSE,
  private = list(
    read_span = function(from, to) {
      node <- private$.node
      x <- .table_read_raw(node, from, to)
      mv <- node$attribute('table:missing_value')
      if (!is.null(mv)) {
        mv <- .table_missing_value(mv)
        if (is.nan(mv)) x[is.nan(x)] <- NA
        else x[!is.na(x) & x == mv] <- NA
      }
      cats <- node$attribute('table:categories')
      if (is.null(cats)) x
      else .table_factor(x, unlist(cats), node$attribute('table:ordered'))
    },

    add_categories = function(new) {
      node <- private$.node
      node$set_attribute('table:categories', I(c(as.character(unlist(node$attribute('table:categories'))), new)))
      node$save()
    }
  ),
  public = list(
    prepare = function(x, n, name) {
      .table_check_n(x, n, name)
      node <- private$.node
      cats <- node$attribute('table:categories')
      new <- NULL
      if (!is.null(cats)) {
        r <- .table_categories(x, as.character(unlist(cats)), node$attribute('table:ordered'), name)
        new <- r$new
        x <- if (node$data_type$Rtype == 'character') r$values
             else .table_check_codes(r$codes, node, name)
      }
      x <- .table_encode_missing(.table_coerce(x, node, name), node, name)
      .table_check_shape(x, node, name)
      list(arrays = list(x), categories = new)
    }
  )
)

# A point geometry column: a plain array with named coordinate axes
table_column_point <- R6::R6Class('table_column_point',
  inherit = table_column_array,
  cloneable = FALSE,
  private = list(
    read_span = function(from, to) {
      x <- super$read_span(from, to)
      colnames(x) <- as.character(unlist(private$.node$attribute('table:axes')))
      x
    }
  ),
  public = list(
    prepare = function(x, n, name) {
      axes <- as.character(unlist(private$.node$attribute('table:axes')))
      if (is.matrix(x) && !is.null(colnames(x)) && setequal(colnames(x), axes))
        x <- unname(x[, axes, drop = FALSE])
      super$prepare(x, n, name)
    }
  )
)

# A nullable column: values and mask
table_column_nullable <- R6::R6Class('table_column_nullable',
  inherit = table_column,
  cloneable = FALSE,
  private = list(
    parts = c('values', 'mask'),

    row_arrays = function() {
      ch <- private$children()
      list(ch$values, ch$mask)
    },

    read_span = function(from, to) {
      ch <- private$children()
      x <- .table_read_raw(ch$values, from, to)
      x[.table_read_raw(ch$mask, from, to)] <- NA
      x
    }
  ),
  public = list(
    prepare = function(x, n, name) {
      .table_check_n(x, n, name)
      values <- private$children()$values
      x <- .table_coerce(x, values, name)
      .table_check_shape(x, values, name)
      list(arrays = list(x, is.na(x)))
    }
  )
)

# A categorical column: categories and codes
table_column_categorical <- R6::R6Class('table_column_categorical',
  inherit = table_column,
  cloneable = FALSE,
  private = list(
    parts = c('categories', 'codes'),

    row_arrays = function() {
      list(private$children()$codes)
    },

    read_span = function(from, to) {
      ch <- private$children()
      .table_factor(.table_read_raw(ch$codes, from, to),
                    .table_read_raw(ch$categories),
                    private$.node$attribute('table:ordered'))
    },

    add_categories = function(new) {
      cats <- private$children()$categories
      n <- cats$shape[1L]
      .arr_grow(cats, length(new))
      .arr_write_span(cats, new, n + 1)
    }
  ),
  public = list(
    prepare = function(x, n, name) {
      .table_check_n(x, n, name)
      ch <- private$children()
      r <- .table_categories(x, as.character(.table_read_raw(ch$categories)),
                             private$.node$attribute('table:ordered'), name)
      codes <- r$codes
      codes[is.na(codes)] <- -1L
      codes <- .table_coerce(.table_check_codes(codes, ch$codes, name), ch$codes, name)
      list(arrays = list(codes), categories = r$new)
    }
  )
)

# A linestring geometry column: coords and geom_offsets. Rows are moved by
# rewriting the coordinates from the first moved row, so `move_rows()` requires
# `dst` to be contiguous and calls to follow the order of the rows.
table_column_linestring <- R6::R6Class('table_column_linestring',
  inherit = table_column,
  cloneable = FALSE,
  private = list(
    parts = c('coords', 'geom_offsets'),

    # The offsets for rows from:to, relative to the first, and the coordinates
    # of these rows
    read_offsets = function(from, to) {
      ch <- private$children()
      go <- as.numeric(.table_read_raw(ch$geom_offsets, from, to + 1L))
      list(go = go - go[1L], coords = private$read_coords(go[1L], go[length(go)]))
    },

    # Coordinates from offset `start` up to, but excluding, offset `end`
    read_coords = function(start, end) {
      axes <- as.character(unlist(private$.node$attribute('table:axes')))
      coords <- if (end > start)
        .table_read_raw(private$children()$coords, start + 1, end)
      else
        matrix(numeric(0), 0L, length(axes))
      colnames(coords) <- axes
      coords
    },

    read_span = function(from, to) {
      o <- private$read_offsets(from, to)
      .table_split(o$coords, o$go)
    },

    # Value `i` of an offsets array
    offset = function(arr, i) {
      as.numeric(.table_read_raw(arr, i, i))
    },

    # The vertex matrix of a list of geometries
    flatten = function(geoms) {
      unname(do.call(rbind, geoms))
    },

    # The structure of a list of geometries: the number of vertices of each
    shape_of = function(geoms) {
      vapply(geoms, nrow, integer(1L))
    },

    # The offsets into the coordinates of the first vertex of rows `rows`
    vertex_starts = function(rows) {
      go <- private$children()$geom_offsets
      vapply(rows, function(r) private$offset(go, r), numeric(1L))
    },

    # Write the geometries of rows first, first + 1, ..., growing the
    # coordinates where needed. Everything after the written rows is left
    # alone, so the rows after them must follow, or `fit()` must be called.
    write_geoms = function(first, geoms) {
      ch <- private$children()
      vp <- private$offset(ch$geom_offsets, first)
      nv <- vapply(geoms, nrow, integer(1L))
      if (sum(nv)) {
        .arr_ensure(ch$coords, vp + sum(nv))
        .arr_write_span(ch$coords, private$flatten(geoms), vp + 1)
      }
      .arr_write_span(ch$geom_offsets, vp + cumsum(nv), first + 1L)
    },

    # Shrink the coordinates to the vertices of the rows of the column. The
    # `zarr` package cannot make empty arrays, so at least one vertex is kept.
    fit = function() {
      ch <- private$children()
      go <- ch$geom_offsets
      .arr_truncate(ch$coords, max(private$offset(go, go$shape[1L]), 1))
    }
  ),
  public = list(
    prepare = function(x, n, name) {
      if (!is.list(x) || is.data.frame(x))
        stop('Column "', name, '" needs a list of geometries', call. = FALSE)
      .table_check_n(x, n, name)
      axes <- as.character(unlist(private$.node$attribute('table:axes')))
      list(geoms = lapply(x, .table_vertices, axes = axes, name = name))
    },

    append = function(enc) {
      n <- self$nrow
      .arr_grow(private$children()$geom_offsets, length(enc$geoms))
      private$write_geoms(n + 1L, enc$geoms)
    },

    write_rows = function(enc, rows) {
      old <- self$read(rows)
      if (identical(private$shape_of(old), private$shape_of(enc$geoms))) {
        starts <- private$vertex_starts(rows)
        coords <- private$children()$coords
        for (i in seq_along(rows)) {
          v <- private$flatten(enc$geoms[i])
          if (NROW(v)) .arr_write_span(coords, v, starts[i] + 1)
        }
      } else {
        first <- rows[1L]
        geoms <- self$read(first:self$nrow)
        geoms[rows - first + 1L] <- enc$geoms
        private$write_geoms(first, geoms)
        private$fit()
      }
    },

    move_rows = function(src, dst) {
      private$write_geoms(dst[1L], self$read(src))
    },

    truncate = function(n) {
      .arr_truncate(private$children()$geom_offsets, n + 1L)
      private$fit()
    }
  ),
  active = list(
    row_aligned = function(value) {
      FALSE
    },

    data_type = function(value) {
      private$children()$coords$data_type$data_type
    },

    nrow = function(value) {
      private$children()$geom_offsets$shape[1L] - 1L
    },

    chunk_length = function(value) {
      private$children()$geom_offsets$chunking$chunk_shape[1L]
    }
  )
)

# A polygon geometry column: coords, ring_offsets and geom_offsets
table_column_polygon <- R6::R6Class('table_column_polygon',
  inherit = table_column_linestring,
  cloneable = FALSE,
  private = list(
    parts = c('coords', 'ring_offsets', 'geom_offsets'),

    read_span = function(from, to) {
      ch <- private$children()
      go <- as.numeric(.table_read_raw(ch$geom_offsets, from, to + 1L))
      ro <- as.numeric(.table_read_raw(ch$ring_offsets, go[1L] + 1, go[length(go)] + 1))
      rings <- .table_split(private$read_coords(ro[1L], ro[length(ro)]), ro - ro[1L])
      go <- go - go[1L]
      lapply(seq_len(length(go) - 1L), function(i)
        rings[go[i] + seq_len(go[i + 1L] - go[i])])
    },

    flatten = function(geoms) {
      unname(do.call(rbind, unlist(geoms, recursive = FALSE)))
    },

    shape_of = function(geoms) {
      lapply(geoms, function(p) vapply(p, nrow, integer(1L)))
    },

    vertex_starts = function(rows) {
      ch <- private$children()
      vapply(rows, function(r)
        private$offset(ch$ring_offsets, private$offset(ch$geom_offsets, r) + 1), numeric(1L))
    },

    write_geoms = function(first, geoms) {
      ch <- private$children()
      rp <- private$offset(ch$geom_offsets, first)
      vp <- private$offset(ch$ring_offsets, rp + 1)
      rings <- unlist(geoms, recursive = FALSE)
      nv <- vapply(rings, nrow, integer(1L))
      if (sum(nv)) {
        .arr_ensure(ch$coords, vp + sum(nv))
        .arr_write_span(ch$coords, unname(do.call(rbind, rings)), vp + 1)
      }
      if (length(rings)) {
        .arr_ensure(ch$ring_offsets, rp + 1 + length(rings))
        .arr_write_span(ch$ring_offsets, vp + cumsum(nv), rp + 2)
      }
      .arr_write_span(ch$geom_offsets, rp + cumsum(lengths(geoms)), first + 1L)
    },

    fit = function() {
      ch <- private$children()
      go <- ch$geom_offsets
      rp <- private$offset(go, go$shape[1L])
      .arr_truncate(ch$ring_offsets, rp + 1)
      .arr_truncate(ch$coords, max(private$offset(ch$ring_offsets, rp + 1), 1))
    }
  ),
  public = list(
    prepare = function(x, n, name) {
      if (!is.list(x) || is.data.frame(x))
        stop('Column "', name, '" needs a list of geometries', call. = FALSE)
      .table_check_n(x, n, name)
      axes <- as.character(unlist(private$.node$attribute('table:axes')))
      geoms <- lapply(x, function(p) {
        if (is.null(p)) return(list())
        if (!is.list(p) || is.data.frame(p))
          stop('Column "', name, '" needs polygons as lists of rings', call. = FALSE)
        rings <- lapply(p, .table_vertices, axes = axes, name = name)
        .table_check_rings(rings)
        rings
      })
      list(geoms = geoms)
    }
  )
)

# A column with an encoding that is not known: it cannot be read or changed
table_column_unknown <- R6::R6Class('table_column_unknown',
  inherit = table_column,
  cloneable = FALSE,
  public = list(
    read = function(rows) {
      NULL
    },

    prepare = function(x, n, name) {
      stop('Column "', name, '" has an unknown encoding and cannot be written', call. = FALSE)
    },


    check_compact = function(keep) {
      stop('Column "', private$.node$name, '" has an unknown encoding and cannot be compacted', call. = FALSE)
    }
  ),
  active = list(
    row_aligned = function(value) {
      FALSE
    },

    nrow = function(value) {
      NA_integer_
    }
  )
)

# The column object for the node of a column
.table_column <- function(node) {
  cls <- switch(node$attribute('table:encoding-type') %||% 'array',
                'array'       = table_column_array,
                'point'       = table_column_point,
                'nullable'    = table_column_nullable,
                'categorical' = table_column_categorical,
                'linestring'  = table_column_linestring,
                'polygon'     = table_column_polygon,
                table_column_unknown)
  cls$new(node)
}

# ==== Helpers for rows and arrays =============================================

# Read rows from:to of an array, or all of it, without fill value replacement.
# All of the other dimensions are read.
.table_read_raw <- function(arr, from = NULL, to = NULL) {
  old <- arr$raw_read
  arr$raw_read <- TRUE
  on.exit(arr$raw_read <- old)
  shape <- arr$shape
  sel <- if (!is.null(from)) c(list(c(from, to)), lapply(shape[-1L], function(d) c(1L, d)))
  x <- arr$read(sel)
  if (length(shape) == 1L) dim(x) <- NULL
  x
}

# Split sorted rows into clusters that do not share a chunk of length `gap`
.table_clusters <- function(rows, gap) {
  unname(split(rows, cumsum(c(1L, diff(rows) >= gap))))
}

# Rows `i` of a vector, factor, list, matrix or array
.rows_take <- function(x, i) {
  if (is.null(dim(x))) x[i]
  else do.call(`[`, c(list(x, i), lapply(dim(x)[-1L], seq_len), list(drop = FALSE)))
}

# Assign `value` to rows `i` of a vector, matrix or array
.rows_assign <- function(x, i, value) {
  d <- dim(x)
  if (is.null(d)) {
    x[i] <- value
    return(x)
  }
  dim(x) <- c(d[1L], prod(d[-1L]))
  x[i, ] <- value
  dim(x) <- d
  x
}

# Bind pieces of rows of the same kind of data
.rows_bind <- function(parts) {
  if (length(parts) == 1L) return(parts[[1L]])
  d <- dim(parts[[1L]])
  if (is.null(d)) return(do.call(c, parts))
  dn <- dimnames(parts[[1L]])
  x <- do.call(rbind, lapply(parts, function(p) {
    dim(p) <- c(dim(p)[1L], prod(d[-1L]))
    p
  }))
  dim(x) <- c(nrow(x), d[-1L])
  if (!is.null(dn)) dimnames(x) <- c(list(NULL), dn[-1L])
  x
}

# Raw data of rows `rows` of an array
.arr_read_rows <- function(arr, rows) {
  parts <- lapply(.table_clusters(rows, arr$chunking$chunk_shape[1L]), function(r)
    .rows_take(.table_read_raw(arr, r[1L], r[length(r)]), r - r[1L] + 1L))
  .rows_bind(parts)
}

# Write raw `data` to rows `rows` of an array. Chunks that are only partly
# written are read first.
.arr_write_rows <- function(arr, data, rows) {
  i <- 0L
  for (r in .table_clusters(rows, arr$chunking$chunk_shape[1L])) {
    n <- length(r)
    part <- .rows_take(data, i + seq_len(n))
    i <- i + n
    from <- r[1L]
    to <- r[n]
    if (to - from + 1L > n)
      part <- .rows_assign(.table_read_raw(arr, from, to), r - from + 1L, part)
    .arr_write_span(arr, part, from)
  }
}

# Write `data` to an array starting at row `from`. Numeric data is converted to
# the R type of the array.
.arr_write_span <- function(arr, data, from) {
  if (is.numeric(data)) {
    d <- dim(data)
    data <- switch(arr$data_type$Rtype,
                   'integer64' = bit64::as.integer64(data),
                   'integer'   = as.integer(data),
                   'double'    = as.numeric(data),
                   data)
    dim(data) <- d
  }
  shape <- arr$shape
  sel <- c(list(c(from, from + NROW(data) - 1)), lapply(shape[-1L], function(d) c(1L, d)))
  arr$write(data, sel)
}

# Index vectors of consecutive blocks of `block` elements of 1:n
.table_blocks <- function(n, block) {
  unname(split(seq_len(n), (seq_len(n) - 1L) %/% block))
}

# Grow an array by `n` rows
.arr_grow <- function(arr, n) {
  high <- integer(length(arr$shape))
  high[1L] <- as.integer(n)
  if (n > 0) arr$resize(high = high)
}

# Grow an array to at least `n` rows
.arr_ensure <- function(arr, n) {
  .arr_grow(arr, n - arr$shape[1L])
}

# Shrink an array to its first `n` rows
.arr_truncate <- function(arr, n) {
  high <- integer(length(arr$shape))
  high[1L] <- as.integer(n - arr$shape[1L])
  if (high[1L] < 0L) arr$resize(high = high)
}

# ==== Helpers for encoding data ===============================================

# The number of rows of column data
.table_nrows <- function(x) {
  if (is.list(x) && !is.data.frame(x)) length(x) else NROW(x)
}

# Error unless column data `x` of column `name` has `n` rows
.table_check_n <- function(x, n, name) {
  if (.table_nrows(x) != n)
    stop('Column "', name, '" must have ', n, ' rows', call. = FALSE)
}

# Error unless `x` has the dimensions of array `arr`, other than the rows
.table_check_shape <- function(x, arr, name) {
  d <- dim(x) %||% length(x)
  s <- arr$shape
  if (length(d) != length(s) || any(d[-1L] != s[-1L]))
    stop('Column "', name, '" needs data with ', if (length(s) == 1L) 'one value per row'
         else paste0('dimensions (rows, ', paste(s[-1L], collapse = ', '), ')'), call. = FALSE)
}

# `x` converted to the R type of array `arr`. Error when `x` does not fit.
.table_coerce <- function(x, arr, name) {
  dt <- arr$data_type
  bad <- function()
    stop('Column "', name, '" cannot store ', class(x)[1L], ' data in data type ', dt$data_type, call. = FALSE)
  if (is.factor(x) || is.list(x)) bad()
  d <- dim(x)
  if (is.logical(x) && all(is.na(x)) && dt$Rtype != 'logical')
    x <- if (dt$Rtype == 'character') as.character(x) else as.numeric(x)
  y <- switch(dt$Rtype,
    'logical'   = if (is.logical(x)) x else bad(),
    'character' = if (is.character(x)) x else bad(),
    'double'    = if (is.numeric(x)) as.numeric(x) else bad(),
    'integer'   = if (is.numeric(x) && all(is.na(x) | x == trunc(x))) as.integer(x) else bad(),
    'integer64' = if (is.numeric(x)) bit64::as.integer64(x) else bad())
  dim(y) <- d
  y
}

# `x` with missing values replaced by the missing value of array `arr`. Error
# when `x` has missing values that the array cannot store.
.table_encode_missing <- function(x, arr, name) {
  na <- is.na(x)
  if (!any(na)) return(x)
  mv <- arr$attribute('table:missing_value')
  if (is.null(mv))
    stop('Column "', name, '" has no missing value: it cannot store NA', call. = FALSE)
  mv <- .table_missing_value(mv)
  if (is.numeric(mv) && is.nan(mv)) {
    fill <- arr$data_type$fill_value
    if (!(is.numeric(fill) && is.nan(fill)))
      stop('Column "', name, '" has missing value NaN but another fill value: it cannot store NA', call. = FALSE)
    return(x)
  }
  x[na] <- if (inherits(x, 'integer64')) bit64::as.integer64(mv) else as.vector(mv, storage.mode(x))
  x
}

# Category codes and values of factor or character data `x`, given the
# existing categories, and the new categories in `x`. Error when `x` is not a
# factor or character data, or when it has new categories for ordered
# categories.
.table_categories <- function(x, cats, ordered, name) {
  if (!is.factor(x) && !is.character(x))
    stop('Column "', name, '" needs factor or character data', call. = FALSE)
  vals <- as.character(x)
  new <- setdiff(unique(vals[!is.na(vals)]), cats)
  if (length(new) && isTRUE(ordered))
    stop('Column "', name, '" has ordered categories: new categories cannot be added', call. = FALSE)
  list(codes = match(vals, c(cats, new)) - 1L, values = vals, new = new)
}

# Error when category codes do not fit in the data type of array `arr`
.table_check_codes <- function(codes, arr, name) {
  max <- switch(arr$data_type$data_type, 'int8' = 127L, 'uint8' = 255L, 'int16' = 32767L,
                'uint16' = 65535L, .Machine$integer.max)
  if (any(codes > max, na.rm = TRUE))
    stop('Column "', name, '" has too many categories for data type ', arr$data_type$data_type, call. = FALSE)
  codes
}

# A vertex matrix in the order of `axes`, from a matrix or NULL. Error when not
# a valid vertex matrix.
.table_vertices <- function(m, axes, name) {
  if (is.null(m)) return(matrix(numeric(0), 0L, length(axes)))
  if (!is.matrix(m) || !is.numeric(m) || anyNA(m))
    stop('Column "', name, '" needs vertices as numeric matrices without missing values', call. = FALSE)
  if (!is.null(colnames(m)) && setequal(colnames(m), axes))
    m <- m[, axes, drop = FALSE]
  if (ncol(m) != length(axes))
    stop('Column "', name, '" needs vertices with ', length(axes), ' coordinates', call. = FALSE)
  storage.mode(m) <- 'double'
  unname(m)
}
