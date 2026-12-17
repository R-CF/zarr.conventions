#' Zarr table
#'
#' @description This class implements the "table" convention. This convention
#'   stores tabular data in a Zarr group, with each column of the table in its
#'   own row-aligned Zarr array or, where the structure of the column requires
#'   it, in a small sub-group of arrays. In particular, the following convention
#'   is implemented here:
#'
#' ```{r schema, eval = FALSE}
#' {
#'   "schema_url": "https://raw.githubusercontent.com/R-CF/zarr_convention_table/refs/tags/v1.0.0/schema.json",
#'   "spec_url": "https://github.com/R-CF/zarr_convention_table/blob/v1.0.0/README.md",
#'   "uuid": "d517ea5f-92bb-4df1-8bbf-db736286a307",
#'   "name": "table",
#'   "description": "Tabular data as a group of row-aligned column arrays"
#' }
#' ```
#'
#'   An instance of this class reads and writes the table in the Zarr group
#'   that it is created with. The group may already hold a table, or it may be
#'   a new group to which columns are added with `add_column()`. The first
#'   column added registers the use of this convention in the attributes of the
#'   group.
#'
#'   Columns are read as R objects, decoded according to the encoding of the
#'   column:
#'
#'   * A plain column is read as a vector, or as a matrix or array for a column
#'   with a fixed number of values per row. Values equal to the `table:missing_value`
#'   of the column are `NA`; no other value is treated as missing.
#'   * A categorical column, with an inline list of categories or as a
#'   sub-group, is read as a `factor`, or an `ordered` factor when the
#'   categories are ordered.
#'   * A nullable column is read as a vector with `NA` where the mask is set.
#'   * A point geometry column is read as a matrix with a row for each row of
#'   the table and a column for each coordinate axis, with the axes as column
#'   names.
#'   * A linestring geometry column is read as a list with, for each row of the
#'   table, a matrix of vertices, as for points.
#'   * A polygon geometry column is read as a list with, for each row of the
#'   table, a list of rings, each a matrix of vertices. The first ring of a
#'   polygon is its exterior ring, any further rings are holes. Rings are
#'   closed: the last vertex of a ring is equal to its first vertex.
#'
#'   Column data passed to `add_column()` takes the same forms. Logical,
#'   integer, double and character vectors, matrices and arrays are supported,
#'   as well as factors and lists of geometries; other classes of data, such as
#'   `Date`, must be converted to one of these first.
#'
#'   Rows are identified by their position in the table, from 1 to `nrow`.
#'   Methods that take an argument `rows` take a vector of such row numbers.
#'   Rows deleted with `delete()` are no longer part of the table: the rows
#'   after them move up. Deleted rows remain in the arrays of the table, marked
#'   in a deletion vector, until the table is compacted with `compact()`.
#'
#'   The instance keeps a *selection* of rows, set with `select()` from the
#'   contents of the rows or directly through the `selection` field. Methods
#'   that read, update or delete rows act on the selection by default. The
#'   selection is adjusted when rows are deleted or the table is compacted.
#'   Rows are added with `append()` and changed with `update()`. A cursor,
#'   from `cursor()`, steps through rows one at a time; see
#'   [zarr_table_cursor].
#'
#'   Changes to the table are written to the store immediately. The first
#'   change claims the table for this R session in the `table:writer`
#'   attribute of the group, so that other writers can see that the table is
#'   being modified. The claim is released with `release()`, or when the
#'   instance is garbage-collected. A table claimed by another writer cannot
#'   be changed. All instances of this class in an R session share the claim.
#'
#'   Attributes other than those of this convention can be set on the group
#'   and on the nodes of the columns, available through `column_node()`.
#'
#'   An instance created without a node only carries the identity of the
#'   convention. This package uses such an instance to register the convention
#'   with the `zarr` package; it has no other use.
#' @docType class
#' @export
#' @importFrom utils packageVersion
#' @examples
#' z <- zarr::create_zarr()
#' tbl <- zarr_table$new(z$add_group("/", "stations"))
#' tbl$add_column("station_id", c("A01", "A02", "B17"))
#' tbl$add_column("elevation", c(12.5, NA, 340), description = "Elevation (m)")
#' tbl$add_column("climate", factor(c("temperate", "arid", "temperate")))
#' tbl$add_column("location", cbind(c(4.9, 5.1, 2.3), c(52.4, 52.0, 41.4)),
#'                axes = c("x", "y"))
#' tbl$index <- "station_id"
#' tbl$columns()
#' tbl$read()
#' tbl$read_column("location", rows = c(3, 1))
#' tbl$append(data.frame(station_id = "C02", elevation = 75,
#'                       climate = factor("polar"),
#'                       location = I(matrix(c(3.1, 50.2), 1))))
#' tbl$select(elevation > 50)
#' tbl$read()
#' tbl$update(list(climate = "temperate"))
#' tbl$delete()
#' tbl$selection
#' tbl$nrow
#' tbl$compact()
#' tbl$release()
zarr_table <- R6::R6Class('zarr_table',
  inherit = zarr::zarr_convention,
  cloneable = FALSE,
  private = list(
    # The `zarr_group` holding the table
    .node = NULL,

    # The chunk length along the row axis of all row-aligned arrays, or NA if
    # not yet known
    .chunk_rows = NA_integer_,

    # The deletion vector, as a logical vector, or NULL when not read yet
    .deleted = NULL,

    # The selection: a vector of row numbers, or NULL for all rows
    .selection = NULL,

    # Counter of changes to the rows and columns of the table
    .version = 0L,

    # A column object for each of the columns `names`
    objects_for = function(names) {
      lapply(names, function(nm) .table_column(private$get_column(nm)))
    },

    # Release the claim of this session when the instance is garbage-collected
    finalize = function() {
      if (!is.null(private$.node))
        try(if (identical(self$writer$id, .table_writer_id())) self$release(), silent = TRUE)
    },

    # Error if this instance has no node
    need_node = function() {
      if (is.null(private$.node))
        stop('This instance has no group to read or write a table', call. = FALSE)
    },

    # Error if the node does not hold a table
    need_table = function() {
      private$need_node()
      if (!self$is_table)
        stop('The group does not hold a table', call. = FALSE)
    },

    # Does the attribute list declare this convention? Identified by uuid, or
    # by schema_url when there is no uuid, as in `register()`.
    declared = function(atts) {
      any(vapply(atts$zarr_conventions %||% list(), function(c) {
        if (is.null(c$uuid)) identical(c$schema_url, self$schema)
        else identical(c$uuid, self$uuid)
      }, logical(1L)))
    },

    # The column objects of the table
    column_list = function() {
      private$.node$attribute('table:columns') %||% list()
    },

    # The node of column `name`. Error when there is no such column or node.
    get_column = function(name) {
      if (!is.character(name) || length(name) != 1L || is.na(name))
        stop('Argument `name` must be a column name', call. = FALSE)
      for (c in private$column_list()) {
        if (identical(c$name, name)) {
          node <- .table_node(private$.node, c$node)
          if (is.null(node))
            stop('Node "', c$node, '" of column "', name, '" is not in the group', call. = FALSE)
          return(node)
        }
      }
      stop('Column "', name, '" is not in the table', call. = FALSE)
    },

    # The column objects of all columns whose node is present
    column_objects = function() {
      nodes <- lapply(private$column_list(), function(c) .table_node(private$.node, c$node))
      lapply(Filter(Negate(is.null), nodes), .table_column)
    },

    # The first row-aligned column object of the table, or NULL
    first_row_aligned = function() {
      Find(function(col) col$row_aligned, private$column_objects())
    },

    # The deletion vector array, or NULL
    deletion_array = function() {
      nm <- private$.node$attribute('table:deleted')
      if (!is.null(nm)) .table_node(private$.node, nm)
    },

    # The deletion vector as a logical vector, or NULL if the table has none
    deleted = function() {
      if (is.null(private$.deleted)) {
        arr <- private$deletion_array()
        private$.deleted <- if (is.null(arr)) NA else .table_read_raw(arr)
      }
      if (!anyNA(private$.deleted)) private$.deleted
    },

    # The number of physical rows, or NA when unknown
    physical_rows = function() {
      for (col in private$column_objects())
        if (!is.na(n <- col$nrow)) return(n)
      if (!is.null(arr <- private$deletion_array())) arr$shape[1L]
      else NA_integer_
    },

    # The physical rows of the rows of the table
    visible = function() {
      del <- private$deleted()
      if (!is.null(del)) return(which(!del))
      n <- private$physical_rows()
      if (is.na(n)) integer(0) else seq_len(n)
    },

    # Validate `rows` and return their physical rows, or all physical rows of
    # the table when NULL
    check_rows = function(rows) {
      vis <- private$visible()
      if (is.null(rows)) return(vis)
      n <- length(vis)
      if (!is.numeric(rows) || anyNA(rows) || any(rows != trunc(rows)) ||
          any(rows < 1) || any(rows > n) || anyDuplicated(rows))
        stop('Argument `rows` must have unique row numbers between 1 and ', n, call. = FALSE)
      vis[rows]
    },

    # Decode physical rows `phys`, in any order, of a column object
    read_rows = function(col, phys) {
      col$read_any(phys)
    },

    # The chunk length along the row axis for a table of `n` rows: that of the
    # existing row-aligned arrays, else the automatic chunk length of `zarr`.
    chunk_rows_for = function(n) {
      if (is.na(private$.chunk_rows) && !is.null(col <- private$first_row_aligned()))
        private$.chunk_rows <- col$chunk_length
      if (is.na(private$.chunk_rows))
        private$.chunk_rows <- zarr::define_array('int32', n)$chunk_shape$chunk_shape
      private$.chunk_rows
    },

    # Set or delete a table property naming a column, a geometry column when
    # `geometry` is TRUE.
    set_column_property = function(prop, value, geometry) {
      self$claim()
      grp <- private$.node
      if (is.null(value))
        grp$delete_attribute(prop)
      else {
        node <- private$get_column(value)
        if (geometry && !(node$attribute('table:encoding-type') %||% '') %in% c('point', 'linestring', 'polygon'))
          stop('Column "', value, '" is not a geometry column', call. = FALSE)
        grp$set_attribute(prop, value)
      }
      grp$save()
    },

    # Create an array `name` in `parent` and write `data` to it, if given. A
    # row-aligned array gets the chunk length of the table along its first
    # dimension and its full length along the other dimensions.
    write_array = function(parent, name, data, data_type, row_aligned = TRUE, fill_value = NULL,
                           shape = dim(data) %||% length(data)) {
      ab <- zarr::define_array(data_type, shape)
      if (!is.null(fill_value)) ab$fill_value <- fill_value
      if (row_aligned) ab$chunk_shape <- c(private$chunk_rows_for(shape[1L]), shape[-1L])
      arr <- parent$add_array(name, ab)
      if (!missing(data)) arr$write(data)
      arr
    },

    # Set the properties of a new column node, given without their "table:"
    # prefix, registering this convention.
    finish_column = function(node, atts) {
      for (nm in names(atts))
        if (!is.null(atts[[nm]])) node$set_attribute(paste0('table:', nm), atts[[nm]])
      node$set_attribute('zarr_conventions', self$register(node$attributes)$zarr_conventions)
      node$save()
    },

    # Write a column node `node` from `data`. Returns the attributes for the
    # node.
    write_column = function(node, data, encoding, axes, data_type) {
      grp <- private$.node
      if (is.factor(data)) {
        lev <- levels(data)
        codes <- as.integer(data) - 1L
        codes[is.na(codes)] <- -1L
        ct <- if (length(lev) <= 127L) 'int8' else if (length(lev) <= 32767L) 'int16' else 'int32'
        atts <- list(type = 'string', ordered = is.ordered(data))
        if (encoding == 'categorical') {
          sub <- grp$add_group(node)
          private$write_array(sub, 'categories', lev, 'string', row_aligned = FALSE)
          private$write_array(sub, 'codes', codes, ct)
          return(c(atts, list(`encoding-type` = 'categorical', node = sub)))
        }
        arr <- private$write_array(grp, node, codes, ct)
        return(c(atts, list(categories = I(lev), missing_value = -1L, node = arr)))
      }

      if (encoding %in% c('linestring', 'polygon')) {
        if (encoding == 'polygon') {
          rings <- unlist(lapply(data, function(p) if (is.null(p)) list() else p), recursive = FALSE)
          go <- c(0L, cumsum(lengths(lapply(data, function(p) p %||% list()))))
        } else
          rings <- Filter(Negate(is.null), data)
        d <- if (!is.null(axes)) length(axes) else if (length(rings)) NCOL(rings[[1L]])
             else stop('Argument `axes` must be given for a geometry column without vertices', call. = FALSE)
        if (encoding == 'linestring')
          rings <- lapply(data, function(m) m %||% matrix(numeric(0), 0L, d))
        .table_check_vertices(rings)
        if (encoding == 'polygon') .table_check_rings(rings)
        nv <- vapply(rings, nrow, integer(1L))
        coords <- do.call(rbind, rings) %||% matrix(numeric(0), 0L, d)
        storage.mode(coords) <- 'double'
        axes <- .table_axes(axes, ncol(coords))
        sub <- grp$add_group(node)
        # The `zarr` package cannot make empty arrays: without vertices, the
        # coordinates have a single unused vertex.
        if (nrow(coords))
          private$write_array(sub, 'coords', unname(coords), data_type %||% 'float64', row_aligned = FALSE)
        else
          private$write_array(sub, 'coords', data_type = data_type %||% 'float64', row_aligned = FALSE,
                              shape = c(1L, d))
        if (encoding == 'polygon') {
          private$write_array(sub, 'ring_offsets', c(0L, cumsum(nv)), 'int32', row_aligned = FALSE)
          private$write_array(sub, 'geom_offsets', go, 'int32', row_aligned = FALSE)
        } else
          private$write_array(sub, 'geom_offsets', c(0L, cumsum(nv)), 'int32', row_aligned = FALSE)
        return(list(type = data_type %||% 'float64', `encoding-type` = encoding,
                    axes = axes, node = sub))
      }

      dt <- data_type %||% .table_data_type(data)
      if (encoding == 'nullable') {
        sub <- grp$add_group(node)
        private$write_array(sub, 'values', data, dt)
        private$write_array(sub, 'mask', is.na(data), 'bool')
        return(list(type = dt, `encoding-type` = 'nullable', node = sub))
      }

      atts <- list(type = dt)
      fill <- NULL
      if (encoding == 'point') {
        atts$`encoding-type` <- 'point'
        atts$axes <- .table_axes(axes, ncol(data))
      }
      if (dt %in% c('float32', 'float64')) {
        fill <- NaN
        atts$missing_value <- 'NaN'
      } else if (!dt %in% c('bool', 'string')) {
        mv <- zarr::define_array(dt, 1L)$fill_value
        if (!is.na(mv)) atts$missing_value <- mv
      }
      atts$node <- private$write_array(grp, node, data, dt, fill_value = fill)
      atts
    }
  ),
  public = list(
    #' @description Create a new instance of a Zarr table.
    #' @details An error is thrown when `node` is not a Zarr group.
    #' @param node A Zarr group that holds a table, or a group to which
    #'   columns will be added. Omit only to create the instance that registers
    #'   the convention with `zarr`: without a group, the methods for tables
    #'   throw an error.
    #' @return A new instance of `zarr_table`.
    initialize = function(node = NULL) {
      super$initialize(name   = 'table',
                       schema = 'https://raw.githubusercontent.com/R-CF/zarr_convention_table/refs/tags/v1.0.0/schema.json',
                       uuid   = 'd517ea5f-92bb-4df1-8bbf-db736286a307')
      private$.spec <- 'https://github.com/R-CF/zarr_convention_table/blob/v1.0.0/README.md'
      private$.description <- 'Tabular data as a group of row-aligned column arrays'

      if (!is.null(node)) {
        if (!inherits(node, 'zarr_group'))
          stop('Argument `node` must be a Zarr group', call. = FALSE)
        private$.node <- node
      }
    },

    #' @description Print a summary of the table and its rows to the console.
    #' @details The summary lists the path of the group of the table, the
    #'   number of rows and columns, and, where set, the index and primary
    #'   geometry of the table, the selection, the number of deleted rows that
    #'   have not been compacted, and the claim of a writer. Below the summary,
    #'   the rows of the table are printed, with the type of each column under
    #'   its name: the Zarr data type of plain columns, "cat" or "ord" for
    #'   categorical columns, and the geometry type and axes of geometry columns.
    #'   A table with more than `n` rows is printed with its first and last 5
    #'   rows. Only the printed rows are read from the store. Cells are cut to
    #'   24 characters; columns that do not fit the width of the console are
    #'   listed after the rows. Point geometries are printed as their
    #'   coordinates, linestring and polygon geometries by their number of
    #'   vertices.
    #' @param n The largest number of rows of a table that is printed in full.
    #'   Default is 20.
    #' @param ... Ignored.
    #' @return Self, invisibly.
    print = function(n = 20L, ...) {
      grp <- private$.node
      if (is.null(grp)) {
        cat('# Zarr table without a group\n')
        return(invisible(self))
      }
      if (!self$is_table) {
        cat('# Zarr group ', grp$path, ' without a table\n', sep = '')
        return(invisible(self))
      }
      plural <- function(k, what) sprintf('%d %s%s', k, what, if (k == 1L) '' else 's')
      cols <- self$columns()
      nr <- self$nrow %|NA|% 0L
      lines <- sprintf('# Zarr table %s: %s x %s', grp$path, plural(nr, 'row'), plural(nrow(cols), 'column'))
      if (!is.null(x <- self$index)) lines <- c(lines, paste('# Index:', x))
      if (!is.null(x <- self$primary_geometry)) lines <- c(lines, paste('# Primary geometry:', x))
      if (!is.null(x <- private$.selection)) lines <- c(lines, paste('# Selection:', plural(length(x), 'row')))
      if (x <- sum(private$deleted())) lines <- c(lines, paste('# Deleted, not yet compacted:', plural(x, 'row')))
      if (!is.null(w <- self$writer))
        lines <- c(lines, if (identical(w$id, .table_writer_id())) '# Claimed by this R session'
                          else paste0('# Claimed by another writer: ', w$agent %||% w$id, ', since ', w$since))
      if (nr > 0L) {
        rows <- if (nr <= n) seq_len(nr) else c(1:5, (nr - 4L):nr)
        labels <- as.character(rows)
        if (nr > n) labels <- append(labels, NA, after = 5L)
        phys <- private$visible()[rows]
        nodes <- lapply(cols$node, function(nm) .table_node(grp, nm))
        data <- lapply(nodes, function(node) if (!is.null(node)) private$read_rows(.table_column(node), phys))
        names(data) <- cols$name
        types <- vapply(nodes, function(node) if (is.null(node)) 'missing' else .table_type_label(node), character(1L))
        lines <- c(lines, .table_format_rows(data, types, labels))
      }
      cat(lines, sep = '\n')
      invisible(self)
    },

    #' @description List the columns of the table.
    #' @details An error is thrown when the instance has no group.
    #' @return A `data.frame` with columns "name", "node", "encoding" and
    #'   "type", with one row for each column of the table, in the order of
    #'   the table. The encoding of a column whose node is missing, and absent
    #'   types, are `NA`. There are no rows when the group holds no table.
    columns = function() {
      private$need_node()
      cols <- if (self$is_table) private$column_list() else list()
      fld <- function(f) vapply(cols, function(c) c[[f]], character(1L))
      att <- function(a, default) vapply(cols, function(c) {
        node <- .table_node(private$.node, c$node)
        if (is.null(node)) NA_character_ else node$attribute(a) %||% default
      }, character(1L))
      data.frame(name = fld('name'), node = fld('node'),
                 encoding = att('table:encoding-type', 'array'), type = att('table:type', NA_character_))
    },

    #' @description Retrieve the node of a column, to read or write any of its
    #'   attributes other than those of this convention.
    #' @details An error is thrown when the instance has no group, when the
    #'   group holds no table, or when the table has no column `name` or the
    #'   node of the column is missing.
    #' @param name The name of the column.
    #' @return The Zarr array or group of the column.
    column_node = function(name) {
      private$need_table()
      private$get_column(name)
    },

    #' @description Read the data of a column of the table.
    #' @details An error is thrown when the instance has no group, when the
    #'   group holds no table, when the table has no column `name` or the node
    #'   of the column is missing, or when `rows` is not valid.
    #' @param name The name of the column.
    #' @param rows Optional, a vector with the numbers of the rows to read, in
    #'   the order in which they are returned. Default is the selection, or all
    #'   rows when there is no selection.
    #' @return The data of the column, as described for this class, or `NULL`
    #'   when the column has an encoding that this class does not know.
    read_column = function(name, rows = self$selection) {
      private$need_table()
      col <- .table_column(private$get_column(name))
      private$read_rows(col, private$check_rows(rows))
    },

    #' @description Read the table, or some of its columns and rows, as a
    #'   `data.frame`.
    #' @details Columns with a fixed number of values per row, including point
    #'   geometry columns, are matrix columns of the `data.frame`; linestring
    #'   and polygon geometry columns are list columns. Columns with an
    #'   encoding that this class does not know are left out, with a warning.
    #'   The index column of the table, if any, is a column like any other.
    #'
    #'   An error is thrown when the instance has no group, when the group holds
    #'   no table, when `columns` has a name that is not a column of the table
    #'   or a column whose node is missing, or when `rows` is not valid.
    #' @param columns Optional, a character vector with the names of the
    #'   columns to read. Default is to read all columns.
    #' @param rows Optional, a vector with the numbers of the rows to read, in
    #'   the order in which they are returned. Default is the selection, or all
    #'   rows when there is no selection.
    #' @return A `data.frame`.
    read = function(columns = NULL, rows = self$selection) {
      private$need_table()
      columns <- columns %||% self$columns()$name
      phys <- private$check_rows(rows)
      out <- lapply(columns, function(nm) {
        x <- private$read_rows(.table_column(private$get_column(nm)), phys)
        if (is.null(x))
          warning('Column "', nm, '" has an unknown encoding and is left out', call. = FALSE)
        x
      })
      names(out) <- columns
      out <- out[!vapply(out, is.null, logical(1L))]
      df <- data.frame(row.names = seq_along(phys))
      for (nm in names(out))
        df[[nm]] <- if (is.list(out[[nm]]) && !is.factor(out[[nm]])) I(out[[nm]]) else out[[nm]]
      df
    },

    #' @description Add a column to the table. When the group holds no table
    #'   yet, the column is its first column and the table is created.
    #' @details The encoding of the column follows from `data` and the
    #'   arguments:
    #'
    #'   * A factor is encoded with an inline list of categories, or as a
    #'   categorical sub-group when `encoding` is "categorical". Categories with
    #'   their order are stored for an ordered factor.
    #'   * A list of matrices of vertices is a linestring geometry column, a
    #'   list of lists of such matrices a polygon geometry column. `NULL`
    #'   elements in the list are empty geometries. Polygon rings must be
    #'   closed, with at least 4 vertices and the last vertex equal to the
    #'   first. When all geometries are empty, `axes` must be given.
    #'   * A matrix with `axes` given, or with `encoding` "point", is a point
    #'   geometry column.
    #'   * Any other vector, matrix or array is a plain column. Numeric columns,
    #'   and columns with inline categories, are given a `table:missing_value`, so
    #'   that missing values (`NA`) can be stored, also in rows added later:
    #'   `NaN` for floating point data, the default fill value of the data type
    #'   for integer data, and -1 for the codes of categories. A logical or
    #'   character column with missing values, or any vector, matrix or array
    #'   when `encoding` is "nullable", is encoded as a nullable sub-group with
    #'   a mask.
    #'
    #'   The number of rows of the column, the length of a vector or list or
    #'   the number of rows of a matrix or array, must equal that of the other
    #'   columns of the table. All row-aligned arrays of the table are chunked
    #'   with the same length along the rows, see the `chunk_rows` field.
    #'
    #'   An error is thrown when the instance has no group, when the table is
    #'   claimed by another writer, when the table has deleted rows that have
    #'   not been removed with `compact()`, when the table already has a column
    #'   `name` or the group already has a node `node`, when the number of rows
    #'   does not match the table, when a polygon ring is not closed, or when
    #'   `data`, `encoding` or `axes` is not valid or the combination is not
    #'   supported.
    #' @param name The name of the column.
    #' @param data The data of the column.
    #' @param node Optional, the name of the Zarr array or group that will hold
    #'   the column. Default is `name`, which must then be a valid node name.
    #' @param description Optional, a description of the column.
    #' @param encoding Optional, one of "array", "nullable", "categorical",
    #'   "point", "linestring" or "polygon" to override the encoding that
    #'   follows from `data`, as described above.
    #' @param axes Optional, for a geometry column, the coordinate axes of the
    #'   vertices, from "x", "y", "z" and "m". Default is "x", "y", "z" and "m",
    #'   in that order, for as many axes as the vertices have.
    #' @param data_type Optional, the Zarr data type of the data of the column,
    #'   e.g. "float32" or "int16". It must fit the R type of `data`. Default
    #'   follows from `data`. Not used for factors.
    #' @return Self, invisibly.
    add_column = function(name, data, node = name, description = NULL, encoding = NULL,
                          axes = NULL, data_type = NULL) {
      private$need_node()
      grp <- private$.node
      is_table <- self$is_table
      if (!is.character(name) || length(name) != 1L || is.na(name) || !nzchar(name))
        stop('Argument `name` must be a column name', call. = FALSE)
      if (is_table && name %in% self$columns()$name)
        stop('The table already has a column "', name, '"', call. = FALSE)
      if (!is.character(node) || length(node) != 1L || !zarr::is_valid_node_name(node))
        stop('Argument `node` must be a valid node name', call. = FALSE)
      if (!is.null(grp$children[[node]]))
        stop('The group already has a node "', node, '"', call. = FALSE)
      if (!is.null(description) && (!is.character(description) || length(description) != 1L))
        stop('Argument `description` must be a character string', call. = FALSE)
      if (is_table && any(private$deleted()))
        stop('The table has deleted rows: use `compact()` before adding a column', call. = FALSE)

      encoding <- .table_encoding(data, encoding, axes)
      n <- if (is.list(data) && !is.data.frame(data)) length(data) else NROW(data)
      if (is_table && !is.na(nr <- private$physical_rows()) && n != nr)
        stop('The column must have ', nr, ' rows', call. = FALSE)

      self$claim()
      res <- private$write_column(node, data, encoding, axes, data_type)
      private$finish_column(res$node, c(res[setdiff(names(res), 'node')],
                                        list(description = description)))

      if (!is_table)
        grp$set_attribute('zarr_conventions', self$register(grp$attributes)$zarr_conventions)
      cols <- if (is_table) private$column_list() else list()
      grp$set_attribute('table:columns', c(cols, list(list(name = name, node = node))))
      grp$save()
      private$.version <- private$.version + 1L
      invisible(self)
    },

    #' @description Remove a column from the table, deleting its node from the
    #'   group. **Warning:** this operation is irreversible for many stores!
    #' @details When the column is the index or the primary geometry of the
    #'   table, that property of the table is removed as well.
    #'
    #'   An error is thrown when the instance has no group, when the group
    #'   holds no table, when the table is claimed by another writer, when the
    #'   table has no column `name`, or when it is the last column of the
    #'   table: a table cannot be without columns, delete the group of the
    #'   table instead.
    #' @param name The name of the column.
    #' @return Self, invisibly.
    remove_column = function(name) {
      private$need_table()
      grp <- private$.node
      cols <- private$column_list()
      i <- match(name, vapply(cols, function(c) c$name, character(1L)))
      if (is.na(i))
        stop('Column "', name, '" is not in the table', call. = FALSE)
      if (length(cols) == 1L)
        stop('The last column of a table cannot be removed: delete the group of the table instead', call. = FALSE)
      self$claim()
      .table_delete_node(grp, cols[[i]]$node)
      grp$set_attribute('table:columns', cols[-i])
      for (p in c('table:index', 'table:primary_geometry'))
        if (identical(grp$attribute(p), name)) grp$delete_attribute(p)
      grp$save()
      private$.version <- private$.version + 1L
      invisible(self)
    },

    #' @description Select rows of the table from their contents. The
    #'   selection is used by default by the methods that read, update and
    #'   delete rows.
    #' @details The expression is evaluated with the columns of the table as
    #'   variables, in blocks of rows, so that only the columns used in the
    #'   expression are read and memory use is limited. Other variables are
    #'   taken from the environment in which `select()` is called. Use
    #'   backticks for column names that are not syntactic names. Columns with
    #'   a fixed number of values per row are matrices, so e.g. `m[, 1] > 0`
    #'   tests the first value of each row; geometry columns are lists. The
    #'   expression must give a logical vector with a value for each row, or a
    #'   single value for all rows; rows for which it gives `NA` are not
    #'   selected.
    #'
    #'   An error is thrown when the instance has no group, when the group holds
    #'   no table, or when the expression does not give logical values.
    #' @param expr An expression in the columns of the table, e.g.
    #'   `elevation > 100 & climate == "arid"`.
    #' @param within Logical, default `FALSE`. Select only from the rows of the
    #'   current selection?
    #' @return Self, invisibly. The selection is in the `selection` field.
    select = function(expr, within = FALSE) {
      private$need_table()
      e <- substitute(expr)
      env <- parent.frame()
      cand <- if (isTRUE(within) && !is.null(private$.selection)) private$.selection
              else seq_len(self$nrow)
      names <- intersect(all.vars(e), self$columns()$name)
      objs <- private$objects_for(names)
      names(objs) <- names
      vis <- private$visible()
      block <- max(self$chunk_rows %|NA|% 1L, 4096L)
      keep <- logical(length(cand))
      starts <- if (length(cand)) seq(1L, length(cand), by = block) else integer(0)
      for (i in starts) {
        j <- i:min(i + block - 1L, length(cand))
        phys <- vis[cand[j]]
        r <- eval(e, lapply(objs, private$read_rows, phys = phys), env)
        if (!is.logical(r) || !length(r) %in% c(1L, length(j)))
          stop('The expression must give a logical value for each row', call. = FALSE)
        keep[j] <- rep_len(r, length(j)) %in% TRUE
      }
      private$.selection <- cand[keep]
      invisible(self)
    },

    #' @description Append rows to the table.
    #' @details `data` must have a value for every column of the table, in the
    #'   forms described for this class, e.g. a vector for a plain column, a
    #'   matrix for a point column or a list of geometries for a linestring
    #'   column. A `data.frame` with such columns, including matrix columns and
    #'   list columns, is suitable. All columns are validated before any data is
    #'   written. Values for categorical columns may be factors or character
    #'   data; values that are not yet categories of the column are added as new
    #'   categories, unless the categories are ordered. `NA` can be appended to
    #'   columns that have a `table:missing_value`, or that are nullable.
    #'
    #'   The arrays of the table grow for each call, so appending many rows at
    #'   once is much more efficient than appending rows one at a time.
    #'
    #'   An error is thrown when the instance has no group, when the group holds
    #'   no table, when the table is claimed by another writer, when `data`
    #'   does not have exactly the columns of the table, or when the data of a
    #'   column does not have the same number of rows as the other columns or
    #'   cannot be stored in the column.
    #' @param data A `data.frame`, or a named list, with the data of the rows,
    #'   with names equal to the names of the columns of the table.
    #' @return Self, invisibly.
    append = function(data) {
      private$need_table()
      cols <- self$columns()$name
      if (!is.list(data) || is.null(names(data)) || anyDuplicated(names(data)) ||
          !setequal(names(data), cols))
        stop('Argument `data` must have exactly the columns of the table: ',
             paste(cols, collapse = ', '), call. = FALSE)
      data <- lapply(data[cols], .table_unwrap)
      n <- .table_nrows(data[[1L]])
      if (!n) return(invisible(self))
      objs <- private$objects_for(cols)
      encs <- Map(function(col, x, nm) col$prepare(x, n, nm), objs, data, cols)
      self$claim()
      for (i in seq_along(objs)) objs[[i]]$append(encs[[i]])
      if (!is.null(arr <- private$deletion_array())) {
        m <- arr$shape[1L]
        .arr_grow(arr, n)
        .arr_write_span(arr, rep(FALSE, n), m + 1)
        private$.deleted <- NULL
      }
      private$.version <- private$.version + 1L
      invisible(self)
    },

    #' @description Change the values of rows of the table.
    #' @details `values` has an element for each column to change, in the forms
    #'   described for `append()`, with a value for each of the rows, or a
    #'   single value that is used for all rows. All columns are validated
    #'   before any data is written.
    #'
    #'   Only the chunks of the changed rows are written. An exception are
    #'   linestring and polygon columns where a new geometry has a different
    #'   number of vertices or rings than the geometry it replaces: then the
    #'   coordinates of the column are rewritten from the first changed row.
    #'
    #'   An error is thrown when the instance has no group, when the group holds
    #'   no table, when the table is claimed by another writer, when `values`
    #'   has a name that is not a column of the table, when `rows` is not
    #'   valid, or when a value does not have the right number of rows or
    #'   cannot be stored in its column.
    #' @param values A named list, or a `data.frame`, with the new values.
    #' @param rows A vector with the numbers of the rows to change, in the order
    #'   of the values. Default is the selection, or all rows when there is no
    #'   selection.
    #' @return Self, invisibly.
    update = function(values, rows = self$selection) {
      private$need_table()
      if (!is.list(values) || is.null(names(values)) || anyDuplicated(names(values)))
        stop('Argument `values` must be a named list or a data.frame', call. = FALSE)
      bad <- setdiff(names(values), self$columns()$name)
      if (length(bad))
        stop('Column "', bad[1L], '" is not in the table', call. = FALSE)
      phys <- private$check_rows(rows)
      n <- length(phys)
      if (!n) return(invisible(self))
      o <- order(phys)
      objs <- private$objects_for(names(values))
      encs <- Map(function(col, x, nm) {
        x <- .table_unwrap(x)
        if (n > 1L && .table_nrows(x) == 1L) x <- .rows_take(x, rep(1L, n))
        if (.table_nrows(x) == n) x <- .rows_take(x, o)
        col$prepare(x, n, nm)
      }, objs, values, names(values))
      self$claim()
      for (i in seq_along(objs)) objs[[i]]$write_rows(encs[[i]], phys[o])
      invisible(self)
    },

    #' @description Create a cursor to step through rows of the table one at a
    #'   time.
    #' @details An error is thrown when the instance has no group, when the
    #'   group holds no table, when `columns` has a name that is not a column
    #'   of the table, or when `rows` is not valid.
    #' @param columns Optional, a character vector with the names of the
    #'   columns to read. Default is all columns.
    #' @param rows Optional, a vector with the numbers of the rows to step
    #'   through, in that order. Default is the selection, or all rows when
    #'   there is no selection.
    #' @return A [zarr_table_cursor].
    cursor = function(columns = NULL, rows = self$selection) {
      private$need_table()
      columns <- columns %||% self$columns()$name
      for (nm in columns) private$get_column(nm)
      private$check_rows(rows)
      zarr_table_cursor$new(self, columns, as.integer(rows %||% seq_len(self$nrow)))
    },

    #' @description Copy the table, or some of its rows, to a new table in
    #'   another group, e.g. to copy a selection of rows from a large table in a
    #'   remote store to a local store.
    #' @details The new table is the same table as this one, with only the
    #'   copied rows: it has the same columns, in the same order and with the
    #'   same nodes, encodings, data types, categories, geometry axes,
    #'   descriptions and other attributes, and the same attributes of the
    #'   group, including the index and primary geometry of the table. The rows
    #'   are those of `rows`, in that order, without deleted rows: copying all
    #'   rows of a table with deleted rows gives a compacted copy, while this
    #'   table is not changed.
    #'
    #'   How the new table is stored is decided by this package, as for any new
    #'   table, independent of how this table is stored: chunking, codecs and
    #'   missing values are those that `add_column()` uses. The `chunk_rows` of
    #'   the new table is the automatic chunk length of `zarr` for the number
    #'   of copied rows.
    #'
    #'   Rows are copied in blocks, so memory use is limited. The group
    #'   attributes of the new table are completed last, and the new table is
    #'   claimed for this R session.
    #'
    #'   A warning is given when this table is claimed by another writer, since
    #'   it may then be copied in an inconsistent state.
    #'
    #'   An error is thrown when the instance has no group, when the group holds
    #'   no table, when `dest` is not a Zarr group without children, when `rows`
    #'   is not valid or has no rows, or when the table has a column whose node
    #'   is missing or that has an unknown encoding.
    #' @param dest A Zarr group without children, in any writable store, that
    #'   will hold the new table.
    #' @param rows A vector with the numbers of the rows to copy, in the order
    #'   of the new table. Default is the selection, or all rows when there is
    #'   no selection.
    #' @return A `zarr_table` instance for the new table.
    copy_to = function(dest, rows = self$selection) {
      private$need_table()
      if (!inherits(dest, 'zarr_group') || length(dest$children))
        stop('Argument `dest` must be a Zarr group without children', call. = FALSE)
      phys <- private$check_rows(rows)
      if (!length(phys))
        stop('There are no rows to copy', call. = FALSE)
      cols <- self$columns()
      nodes <- lapply(cols$name, private$get_column)
      objs <- lapply(nodes, .table_column)
      if (any(vapply(objs, inherits, logical(1L), 'table_column_unknown')))
        stop('The table has a column with an unknown encoding and cannot be copied', call. = FALSE)
      w <- self$writer
      if (!is.null(w) && !identical(w$id, .table_writer_id()))
        warning('The table is being modified by another writer (', w$agent %||% w$id,
                '): the copy may be inconsistent', call. = FALSE)

      out <- zarr_table$new(dest)
      out$chunk_rows <- zarr::define_array('int32', length(phys))$chunk_shape$chunk_shape
      cr <- self$chunk_rows %|NA|% 4096L
      blocks <- .table_blocks(length(phys), cr * max(1L, ceiling(4096 / cr)))
      for (k in seq_along(blocks)) {
        data <- lapply(objs, function(col) col$read_any(phys[blocks[[k]]]))
        if (k > 1L) {
          names(data) <- cols$name
          out$append(data)
        } else for (i in seq_along(objs)) {
          axes <- nodes[[i]]$attribute('table:axes')
          out$add_column(cols$name[i], data[[i]], node = cols$node[i],
                         description = nodes[[i]]$attribute('table:description'),
                         encoding = cols$encoding[i],
                         axes = if (!is.null(axes)) as.character(unlist(axes)),
                         data_type = objs[[i]]$data_type)
        }
      }

      # Other attributes of the columns, and labels of multi-valued columns
      for (i in seq_along(nodes)) {
        src <- nodes[[i]]
        dst <- out$column_node(cols$name[i])
        meta <- dst$metadata
        meta$attributes <- c(meta$attributes,
                             src$attributes[setdiff(names(src$attributes), .table_column_attributes)])
        if (inherits(src, 'zarr_array') && !is.null(src$metadata$dimension_names))
          meta$dimension_names <- src$metadata$dimension_names
        dst$metadata <- meta
        dst$save()
      }

      atts <- private$.node$attributes
      atts[['table:writer']] <- dest$attributes[['table:writer']]
      atts[['table:deleted']] <- NULL
      meta <- dest$metadata
      meta$attributes <- atts
      dest$metadata <- meta
      dest$save()
      out
    },

    #' @description Delete rows from the table. The rows are marked as deleted
    #'   in the deletion vector of the table, which is created when needed; the
    #'   data of the rows remains in the arrays of the table until it is
    #'   compacted with `compact()`. The rows after the deleted rows move up.
    #'   The selection is adjusted: deleted rows are removed from it, and the
    #'   other rows get their new numbers. When no rows of the selection remain,
    #'   e.g. after deleting the selection, the selection is cleared.
    #' @details An error is thrown when the instance has no group, when the
    #'   group holds no table, when the table is claimed by another writer,
    #'   when `rows` is not valid, or when no rows are given and there is no
    #'   selection.
    #' @param rows A vector with the numbers of the rows to delete. Default is
    #'   the selection. Unlike other methods, there is no default to all rows.
    #' @return Self, invisibly.
    delete = function(rows = self$selection) {
      private$need_table()
      if (is.null(rows))
        stop('No rows given or selected to delete', call. = FALSE)
      phys <- sort(private$check_rows(rows))
      if (!length(phys)) return(invisible(self))
      self$claim()
      grp <- private$.node
      arr <- private$deletion_array()
      if (is.null(arr)) {
        if (!is.null(grp$children[[.table_deleted_node]]))
          stop('The group already has a node "', .table_deleted_node, '"', call. = FALSE)
        n <- private$physical_rows()
        arr <- private$write_array(grp, .table_deleted_node, data_type = 'bool', shape = n)
        grp$set_attribute('table:deleted', .table_deleted_node)
        grp$save()
      }
      .arr_write_rows(arr, rep(TRUE, length(phys)), phys)
      private$.deleted <- NULL
      if (!is.null(sel <- private$.selection)) {
        sel <- sel[!sel %in% rows]
        private$.selection <- if (length(sel)) sel - findInterval(sel, sort(rows))
      }
      private$.version <- private$.version + 1L
      invisible(self)
    },

    #' @description Remove the deleted rows from the arrays of the table, and
    #'   the deletion vector from the table. The rows that remain are moved in
    #'   the arrays to fill the space of the deleted rows, after which the
    #'   arrays are shrunk. **Warning:** this operation is irreversible for many
    #'   stores, and the table is inconsistent until it has completed!
    #' @details The rows are moved in the way that writes the least data for
    #'   the situation:
    #'
    #'   * When all deleted rows are at the end of the table, the arrays are
    #'   only shrunk.
    #'   * When `keep_order` is `FALSE`, the deleted rows are filled with the
    #'   last rows of the table, so only the chunks of the deleted rows and the
    #'   last chunks of the table are written. The order of the rows changes:
    #'   the moved rows take the place of the deleted rows.
    #'   * Otherwise, all rows after the first deleted row move up, preserving
    #'   the order of the rows. This is also done when `keep_order` is `FALSE`
    #'   but the table has a linestring or polygon column, since the
    #'   coordinates of such a column must be rewritten from the first deleted
    #'   row in any case.
    #'
    #'   The data is moved in blocks of rows, so memory use is limited to a
    #'   chunk of each column. The selection is adjusted to the new positions
    #'   of its rows.
    #'
    #'   An error is thrown when the instance has no group, when the group holds
    #'   no table, when the table is claimed by another writer, when all rows
    #'   of the table are deleted, or when the table has a column with an
    #'   unknown encoding. Zarr arrays cannot be empty in the `zarr` package,
    #'   so a table cannot be compacted to no rows, and the coordinates of a
    #'   geometry column keep one vertex when no rows have any.
    #' @param keep_order Logical, default `TRUE`. Must the order of the rows be
    #'   preserved?
    #' @return Self, invisibly.
    compact = function(keep_order = TRUE) {
      private$need_table()
      del <- private$deleted()
      if (is.null(del)) return(invisible(self))
      cols <- private$column_objects()
      keep <- which(!del)
      if (any(del)) {
        if (!length(keep))
          stop('All rows of the table are deleted: a table cannot be compacted to no rows', call. = FALSE)
        for (col in cols) col$check_compact(keep)
      }
      self$claim()

      n <- length(keep)
      first <- which(del)[1L]
      src <- dst <- integer(0)
      if (!is.na(first) && first <= n) {
        if (keep_order || !all(vapply(cols, function(col) col$row_aligned, logical(1L)))) {
          src <- keep[keep > first]
          dst <- first - 1L + seq_along(src)
        } else {
          dst <- which(del[seq_len(n)])
          src <- keep[keep > n]
        }
        block <- private$chunk_rows_for(n)
        for (i in seq(1L, length(src), by = block)) {
          j <- i:min(i + block - 1L, length(src))
          for (col in cols) col$move_rows(src[j], dst[j])
        }
      }
      for (col in cols) col$truncate(n)
      if (!is.null(sel <- private$.selection)) {
        sel <- keep[sel]
        i <- match(sel, src)
        sel[!is.na(i)] <- dst[i[!is.na(i)]]
        private$.selection <- sel
      }
      private$.version <- private$.version + 1L

      grp <- private$.node
      .table_delete_node(grp, grp$attribute('table:deleted'))
      grp$delete_attribute('table:deleted')
      grp$save()
      private$.deleted <- NULL
      invisible(self)
    },

    #' @description Claim the table for this R session, unless it is claimed by
    #'   this session already. Methods that change the table claim it
    #'   themselves, so this method is only needed to claim a table before a
    #'   series of changes, e.g. to make sure that no other writer starts
    #'   changing it in the meantime.
    #' @details An error is thrown when the instance has no group, or when the
    #'   table is claimed by another writer.
    #' @return Self, invisibly.
    claim = function() {
      private$need_node()
      w <- self$writer
      id <- .table_writer_id()
      if (!is.null(w)) {
        if (identical(w$id, id)) return(invisible(self))
        stop('The table is being modified by another writer (', w$agent %||% w$id,
             ', since ', w$since, '). Use `release(force = TRUE)` only if that writer is no longer active',
             call. = FALSE)
      }
      grp <- private$.node
      grp$set_attribute('table:writer', list(
        id = id,
        since = format(Sys.time(), '%Y-%m-%dT%H:%M:%SZ', tz = 'UTC'),
        agent = sprintf('zarr.conventions %s, R %s, %s', packageVersion('zarr.conventions'),
                        getRversion(), Sys.info()[['nodename']])))
      grp$save()
      invisible(self)
    },

    #' @description Release the claim of this R session on the table, so that
    #'   other writers can modify it. Use `force = TRUE` to remove the claim of
    #'   another writer that is no longer active, e.g. after a crash.
    #' @details Nothing happens when the table is not claimed. An error is
    #'   thrown when the instance has no group, or when the table is claimed
    #'   by another writer and `force` is `FALSE`.
    #' @param force Logical, default `FALSE`. Remove the claim of another
    #'   writer?
    #' @return Self, invisibly.
    release = function(force = FALSE) {
      private$need_node()
      w <- self$writer
      if (is.null(w)) return(invisible(self))
      if (!identical(w$id, .table_writer_id()) && !isTRUE(force))
        stop('The table is claimed by another writer (', w$agent %||% w$id, ', since ', w$since,
             '): use `force = TRUE` to remove the claim', call. = FALSE)
      grp <- private$.node
      grp$delete_attribute('table:writer')
      grp$save()
      invisible(self)
    }
  ),
  active = list(
    #' @field node (read-only) The Zarr group holding the table, or `NULL`.
    node = function(value) {
      if (missing(value))
        private$.node
    },

    #' @field is_table (read-only) `TRUE` when the group holds a table, i.e.
    #'   its attributes declare this convention and list the columns of the
    #'   table, `FALSE` otherwise.
    is_table = function(value) {
      if (missing(value)) {
        private$need_node()
        atts <- private$.node$attributes
        private$declared(atts) && !is.null(atts[['table:columns']])
      }
    },

    #' @field nrow (read-only) The number of rows of the table, not counting
    #'   deleted rows, or `NA` when the table has no columns. An error is
    #'   thrown when the instance has no group or the group holds no table.
    nrow = function(value) {
      if (missing(value)) {
        private$need_table()
        n <- private$physical_rows()
        if (is.na(n)) n else n - sum(private$deleted())
      }
    },

    #' @field selection The selected rows: a vector of row numbers, or `NULL`
    #'   when no rows are selected, i.e. all rows. Set to a vector of row
    #'   numbers, or to `NULL` to clear the selection. An error is thrown when
    #'   the group holds no table or the row numbers are not valid.
    selection = function(value) {
      if (missing(value)) private$.selection
      else {
        private$need_table()
        if (!is.null(value)) {
          private$check_rows(value)
          value <- as.integer(value)
        }
        private$.selection <- value
      }
    },

    #' @field version (read-only) A counter of the changes to the rows and
    #'   columns of the table made through this instance: adding or removing
    #'   columns or rows, and compacting. Changing the values of rows does not
    #'   count. Cursors use it to detect changes to the table.
    version = function(value) {
      if (missing(value))
        private$.version
    },

    #' @field writer (read-only) The claim on the table of the writer that is
    #'   modifying it, as a list with elements "id", "since" and "agent", read
    #'   from the store; or `NULL` when the table is not claimed. An error is
    #'   thrown when the instance has no group.
    writer = function(value) {
      if (missing(value)) {
        private$need_node()
        grp <- private$.node
        meta <- grp$store$get_metadata(grp$prefix)
        meta$attributes[['table:writer']]
      }
    },

    #' @field chunk_rows The chunk length along the rows of all row-aligned
    #'   arrays of the table. It is taken from the arrays of an existing table
    #'   or, for a new table, set with the first column added, using the
    #'   automatic chunking of `zarr`. It can be set before the first
    #'   row-aligned column is added, but not after. `NA` when not yet known.
    chunk_rows = function(value) {
      private$need_node()
      col <- if (self$is_table) private$first_row_aligned()
      if (missing(value)) {
        if (is.na(private$.chunk_rows) && !is.null(col))
          private$.chunk_rows <- col$chunk_length
        private$.chunk_rows
      } else {
        if (!is.null(col))
          stop('The chunk length cannot be changed once the table has row-aligned columns', call. = FALSE)
        if (!is.numeric(value) || length(value) != 1L || is.na(value) || value < 1)
          stop('The chunk length must be a positive integer', call. = FALSE)
        private$.chunk_rows <- as.integer(value)
      }
    },

    #' @field index The name of the column that is the row index of the
    #'   table, or `NULL` if the table has none. Set to `NULL` to remove the
    #'   index. The table must have the column; an error is thrown otherwise,
    #'   or when the table is claimed by another writer.
    index = function(value) {
      private$need_table()
      if (missing(value)) private$.node$attribute('table:index')
      else private$set_column_property('table:index', value, FALSE)
    },

    #' @field primary_geometry The name of the column that is the primary
    #'   geometry of the table, or `NULL` if not set. Set to `NULL` to remove
    #'   it. The table must have the column and it must be a geometry column;
    #'   an error is thrown otherwise, or when the table is claimed by another
    #'   writer.
    primary_geometry = function(value) {
      private$need_table()
      if (missing(value)) private$.node$attribute('table:primary_geometry')
      else private$set_column_property('table:primary_geometry', value, TRUE)
    }
  )
)

# =============== Helper functions =============================================

# The name of the node of the deletion vector created by this package
.table_deleted_node <- '_deleted'

# The identifier of this R session as a writer of tables
.table_writer_id <- local({
  id <- NULL
  function() {
    if (is.null(id))
      id <<- sprintf('%s-%d-%s', Sys.info()[['nodename']], Sys.getpid(), basename(tempfile('')))
    id
  }
})

# Column data from a data.frame or list, without the AsIs class
.table_unwrap <- function(x) {
  if (inherits(x, 'AsIs')) class(x) <- setdiff(class(x), 'AsIs')
  x
}

# The attributes of column nodes that this package manages
.table_column_attributes <- c('zarr_conventions', 'table:type', 'table:description', 'table:encoding-type',
                              'table:missing_value', 'table:categories', 'table:ordered', 'table:axes')

# Child node `name` of group `grp`, or NULL. A child that the group does not
# know yet, e.g. in a store that cannot list its contents, is opened by its
# name.
.table_node <- function(grp, name) {
  grp$children[[name]] %||% grp$get_node(name)
}

# Delete node `name` of group `grp`, with its children if it is a group
.table_delete_node <- function(grp, name) {
  node <- grp$children[[name]]
  if (inherits(node, 'zarr_group'))
    for (child in names(node$children)) node$delete(child)
  if (!is.null(node)) grp$delete(name)
}

# The value of a `missing_value` attribute: JSON strings for special floating
# point values are converted to numbers.
.table_missing_value <- function(mv) {
  if (is.character(mv))
    switch(mv, 'NaN' = NaN, 'Infinity' = Inf, '-Infinity' = -Inf, mv)
  else mv
}

# A factor from categories and either zero-based integer codes, -1 or NA for a
# missing value, or the category values themselves.
.table_factor <- function(x, cats, ordered) {
  cats <- as.character(cats)
  i <- if (is.numeric(x)) {
    x <- as.integer(x)
    x[!is.na(x) & (x < 0L | x >= length(cats))] <- NA
    x + 1L
  } else match(as.character(x), cats)
  structure(i, levels = cats, class = c(if (isTRUE(ordered)) 'ordered', 'factor'))
}

# Split the rows of a coordinate matrix by zero-based offsets
.table_split <- function(coords, offsets) {
  lapply(seq_len(length(offsets) - 1L), function(i)
    coords[offsets[i] + seq_len(offsets[i + 1L] - offsets[i]), , drop = FALSE])
}

# The Zarr data type for the storage mode of `data`
.table_data_type <- function(data) {
  switch(storage.mode(data),
         'logical' = 'bool', 'integer' = 'int32', 'double' = 'float64', 'character' = 'string',
         stop('Unsupported type of column data: ', storage.mode(data), call. = FALSE))
}

# The geometry axes from argument `axes`, for vertices with `d` coordinates.
# Error when invalid.
.table_axes <- function(axes, d) {
  if (is.null(axes)) {
    if (d < 2L || d > 4L)
      stop('Geometry vertices must have 2 to 4 coordinates', call. = FALSE)
    axes <- c('x', 'y', 'z', 'm')[seq_len(d)]
  }
  if (!is.character(axes) || length(axes) != d || anyDuplicated(axes) ||
      !all(axes %in% c('x', 'y', 'z', 'm')))
    stop('Argument `axes` must have a unique axis from "x", "y", "z" and "m" for each coordinate', call. = FALSE)
  I(axes)
}

# Error unless all elements are numeric matrices with the same number of
# columns, without missing values.
.table_check_vertices <- function(rings) {
  ok <- vapply(rings, function(m) is.matrix(m) && is.numeric(m) && !anyNA(m), logical(1L))
  if (!all(ok) || length(unique(vapply(rings, ncol, integer(1L)))) > 1L)
    stop('Geometry vertices must be numeric matrices, all with the same number of columns and no missing values', call. = FALSE)
}

# Error unless all polygon rings are closed, with at least 4 vertices
.table_check_rings <- function(rings) {
  ok <- vapply(rings, function(r) {
    n <- nrow(r)
    n >= 4L && all(r[1L, ] == r[n, ])
  }, logical(1L))
  if (!all(ok))
    stop('Polygon rings must be closed, with at least 4 vertices and the last vertex equal to the first', call. = FALSE)
}

# The encoding of column data from the data and arguments `encoding` and
# `axes`. Error for an invalid or unsupported combination.
.table_encoding <- function(data, encoding, axes) {
  encs <- c('array', 'nullable', 'categorical', 'point', 'linestring', 'polygon')
  if (!is.null(encoding) && (!is.character(encoding) || length(encoding) != 1L || !encoding %in% encs))
    stop('Argument `encoding` must be one of "', paste(encs, collapse = '", "'), '"', call. = FALSE)

  if (is.factor(data)) {
    inferred <- 'array'
    allowed <- c('array', 'categorical')
  } else if (is.list(data) && !is.data.frame(data)) {
    is_poly <- length(data) && all(vapply(data, function(p) is.null(p) || (is.list(p) && !is.data.frame(p)), logical(1L)))
    inferred <- if (is_poly) 'polygon' else 'linestring'
    allowed <- if (all(vapply(data, is.null, logical(1L)))) c('linestring', 'polygon') else inferred
  } else if (is.atomic(data) && !is.object(data) && length(data)) {
    inferred <- if (!is.null(axes)) 'point'
                else if (anyNA(data) && storage.mode(data) %in% c('logical', 'character')) 'nullable'
                else 'array'
    allowed <- c('array', 'nullable', if (is.matrix(data)) 'point')
  } else
    stop('Unsupported column data: use a vector, matrix, array, factor or list of geometries', call. = FALSE)

  encoding <- encoding %||% inferred
  if (!encoding %in% allowed)
    stop('Encoding "', encoding, '" is not supported for this column data', call. = FALSE)
  if (encoding == 'array' && anyNA(data) && storage.mode(data) %in% c('logical', 'character'))
    stop('Missing values in logical or character data need the "nullable" encoding', call. = FALSE)
  if (!is.null(axes) && !encoding %in% c('point', 'linestring', 'polygon'))
    stop('Argument `axes` is only used for geometry columns', call. = FALSE)
  encoding
}

# ================ API functions ===============================================

#' Create a Zarr table from a Zarr group
#'
#' This function creates an instance of `zarr_table`, with which a Zarr group
#' encoded with the `table` convention can be accessed and manipulated.
#' @param node An instance of `zarr_group` on which the `table` convention is
#'   declared.
#' @return An instance of `zarr_table`
#' @export
#' @examples
#' z <- zarr::create_zarr()
#' grp <- z$add_group("/", "my_table")
#' tbl <- ztable(grp)
#' tbl$add_column("id", sprintf("S%02d", 1:10))
#' tbl$add_column("elevation", c(12, 340, 127, 1250, 85, 610, 2210, 45, 632, 930))
#' tbl
ztable <- function(node) {
  zarr_table$new(node)
}
