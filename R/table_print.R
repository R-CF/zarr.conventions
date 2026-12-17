# Helpers to print tables and cursors

# The widest a cell is printed, in characters
.table_cell_width <- 24L

# The type label of the node of a column, for printing
.table_type_label <- function(node) {
  enc <- node$attribute('table:encoding-type') %||% 'array'
  axes <- paste(as.character(unlist(node$attribute('table:axes'))), collapse = '')
  cat_label <- function() if (isTRUE(node$attribute('table:ordered'))) 'ord' else 'cat'
  switch(enc,
    'array' = {
      if (!is.null(node$attribute('table:categories'))) cat_label()
      else {
        shape <- node$shape
        dt <- node$data_type$data_type
        if (length(shape) > 1L) paste0(dt, '[', paste(shape[-1L], collapse = 'x'), ']') else dt
      }
    },
    'point'       = paste('point', axes),
    'nullable'    = .table_column(node)$data_type,
    'categorical' = cat_label(),
    'linestring'  = paste('linestring', axes),
    'polygon'     = paste('polygon', axes),
    paste0(enc, '?'))
}

# Cut strings to at most `width` characters
.table_trunc <- function(x, width = .table_cell_width) {
  long <- nchar(x) > width
  x[long] <- paste0(substr(x[long], 1L, width - 3L), '...')
  x
}

# The cells of a column of decoded table data, as strings
.table_cells <- function(x) {
  if (inherits(x, 'AsIs')) class(x) <- setdiff(class(x), 'AsIs')
  if (is.factor(x))
    return(ifelse(is.na(x), 'NA', as.character(x)))
  if (is.list(x))
    return(vapply(x, function(g) {
      if (is.matrix(g)) {
        if (nrow(g)) sprintf('<%d %s>', nrow(g), if (nrow(g) == 1L) 'vertex' else 'vertices') else 'EMPTY'
      } else if (length(g)) {
        nv <- sum(vapply(g, nrow, integer(1L)))
        sprintf('<%d ring%s, %d vertices>', length(g), if (length(g) > 1L) 's' else '', nv)
      } else 'EMPTY'
    }, character(1L)))
  if (!is.null(dim(x))) {
    d <- dim(x)
    dim(x) <- c(d[1L], prod(d[-1L]))
    v <- format(x, digits = 4L, trim = TRUE)
    dim(v) <- dim(x)
    return(apply(v, 1L, function(r) paste0('(', paste(r, collapse = ' '), ')')))
  }
  if (is.numeric(x)) return(format(x, digits = getOption('digits'), trim = TRUE))
  ifelse(is.na(x), 'NA', as.character(x))
}

# Lines that print rows of a table. `data` is a list with the decoded data of
# the columns, NULL for a column that cannot be read, `types` their type labels
# and `labels` the label of each row, with NA for a line "..." between rows.
# Columns that do not fit in `width` are listed after the rows.
.table_format_rows <- function(data, types, labels, width = getOption('width')) {
  nms <- names(data)
  sep <- is.na(labels)
  labels[sep] <- '...'
  rn <- formatC(labels, width = max(nchar(labels), 1L))
  used <- nchar(rn[1L])
  cols <- list()
  more <- character(0)
  for (i in seq_along(data)) {
    cells <- character(length(labels))
    cells[!sep] <- if (is.null(data[[i]])) '?' else .table_trunc(.table_cells(data[[i]]))
    head <- c(.table_trunc(nms[i]), paste0('<', types[i], '>'))
    w <- max(nchar(c(head, cells)))
    if (length(cols) && used + 1L + w > width) {
      more <- c(more, paste0(nms[i], ' <', types[i], '>'))
      next
    }
    used <- used + 1L + w
    right <- is.numeric(data[[i]]) || is.logical(data[[i]])
    pad <- function(s) formatC(s, width = w, flag = if (right) '' else '-')
    cols[[length(cols) + 1L]] <- c(pad(head), pad(cells))
  }
  blank <- strrep(' ', nchar(rn[1L]))
  lines <- do.call(paste, c(list(c(blank, blank, rn)), cols))
  lines <- sub('\\s+$', '', lines)
  if (length(more))
    lines <- c(lines, paste0('# ', length(more), ' more column', if (length(more) > 1L) 's', ': ',
                             paste(more, collapse = ', ')))
  lines
}
