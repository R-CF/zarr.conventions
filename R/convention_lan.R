#' Convention "lan"
#'
#' @description This class implements the "lan" convention. This convention
#'   lets a Zarr group or array carry its natural-language attribute values in
#'   several languages, following the classes `PT_Locale` and `PT_FreeText` of
#'   ISO 19115-1. In particular, the following convention is implemented here:
#'
#' ```{r schema, eval = FALSE}
#' {
#'   "schema_url": "https://raw.githubusercontent.com/R-CF/zarr_convention_lan/refs/tags/v1.0.0/schema.json",
#'   "spec_url": "https://github.com/R-CF/zarr_convention_lan/blob/v1.0.0/README.md",
#'   "uuid": "6df0d0c6-c26e-4580-94e9-7c6adff481a4",
#'   "name": "lan",
#'   "description": "Multilingual attribute values based on ISO 19115-1 PT_Locale and PT_FreeText"
#' }
#' ```
#'
#'   An instance of this class reads and writes the attributes of the Zarr
#'   group or array that it is created with, in any of the locales of that
#'   node. A locale is the combination of a language with an optional country
#'   and script. Each locale of a node has a locale identifier, which is
#'   passed to the methods that read and write attribute values: the empty
#'   string `""` for the default locale, in which the ordinary attribute values
#'   are written, and a short string such as "FR" for any other locale. The
#'   identifier of a locale is returned by `add_locale()` and `locale_id()`,
#'   and `locales()` lists all locales of the node.
#'
#'   Attributes with a single string value are translated as a whole. Attributes
#'   whose value is an array are translated element by element: each string
#'   element can have its own translations. An element is addressed with its
#'   1-based index in the path, e.g. "keywords/2", and the whole array with the
#'   path of the attribute. A vector of length 1 is a single value: give an
#'   array with one element as a `list` or mark it with `I()`, e.g.
#'   `list("satellite")` or `I("satellite")`, as `zarr` does when it reads one.
#'
#'   An instance created without a node only carries the identity of the
#'   convention. This package uses such an instance to register the convention
#'   with the `zarr` package; it has no other use.
#' @docType class
#' @export
#' @examples
#' node <- zarr::create_zarr()$root
#' lan <- zarr_convention_lan$new(node)
#' lan$add_locale("eng", "CA")                 # The default locale
#' fr <- lan$add_locale("fra", "CA")           # Another locale, returns "FR"
#' lan$set_attribute("title", "Sea surface temperature")
#' lan$set_attribute("title", "Température de surface de la mer", fr)
#' lan$localise_attribute("title", lan$locale_id("fra", "CA"))
#' lan$set_attribute("keywords", c("sea surface temperature", "satellite"))
#' lan$set_attribute("keywords", c("température de surface de la mer", NA), fr)
#' lan$localise_attribute("keywords", fr)
#' lan$locales()
zarr_convention_lan <- R6::R6Class('zarr_convention_lan',
  inherit = zarr::zarr_convention,
  cloneable = FALSE,
  private = list(
    # The `zarr_node` whose attributes are read and written
    .node = NULL,

    # Error if this instance has no node
    need_node = function() {
      if (is.null(private$.node))
        stop('This instance has no node to read or write attributes', call. = FALSE)
    },

    # Does the node declare this convention? Identified by uuid, or by
    # schema_url when there is no uuid, as in `register()`.
    declared = function() {
      any(vapply(private$.node$attribute('zarr_conventions') %||% list(), function(c) {
        if (is.null(c$uuid)) identical(c$schema_url, self$schema)
        else identical(c$uuid, self$uuid)
      }, logical(1L)))
    },

    # The locale objects of the node, the default locale first with id "", or
    # an empty list when the node does not declare this convention.
    locale_list = function() {
      default <- private$.node$attribute('lan:defaultLocale')
      if (is.null(default) || !private$declared()) return(list())
      default$id <- ''
      c(list(default), private$.node$attribute('lan:otherLocale') %||% list())
    },

    # Validate a locale identifier: TRUE for the default locale "", FALSE for
    # an other locale of the node. Error for anything else.
    check_id = function(id) {
      if (!is.character(id) || length(id) != 1L || is.na(id))
        stop('Argument `id` must be a locale identifier', call. = FALSE)
      if (!nzchar(id)) return(TRUE)
      ids <- vapply(private$locale_list(), function(l) l$id, character(1L))
      if (!id %in% ids)
        stop('Locale "', id, '" is not a locale of the node', call. = FALSE)
      FALSE
    },

    # Split an attribute path into its parent path segments and the name of the
    # attribute. Error for paths into the properties of conventions.
    split_path = function(path) {
      if (!is.character(path) || length(path) != 1L || is.na(path))
        stop('Argument `path` must be a character string', call. = FALSE)
      seg <- strsplit(path, '/', fixed = TRUE)[[1L]]
      seg <- seg[nzchar(seg)]
      if (!length(seg))
        stop('Argument `path` must name an attribute', call. = FALSE)
      if (seg[1L] == 'zarr_conventions' || any(startsWith(seg, 'lan:')))
        stop('Argument `path` must not refer to the properties of a convention', call. = FALSE)
      list(parent = seg[-length(seg)], name = seg[length(seg)])
    },

    # Is the attribute at the path segments a JSON object, which may have a
    # lan:freeText member?
    is_object = function(segs) {
      x <- if (length(segs)) private$.node$attribute(paste(segs, collapse = '/'))
           else private$.node$attributes
      is.list(x) && !is.null(names(x))
    },

    # The lan:freeText member of the JSON object at the path segments, or an
    # empty list.
    free_text = function(segs) {
      private$.node$attribute(paste(c(segs, 'lan:freeText'), collapse = '/')) %||% list()
    },

    # Write the lan:freeText member of the JSON object at the path segments,
    # without its NULL entries, or delete it when no entries remain.
    put_free_text = function(segs, ft) {
      ft <- Filter(Negate(is.null), ft)
      path <- paste(c(segs, 'lan:freeText'), collapse = '/')
      if (length(ft)) private$.node$set_attribute(path, ft)
      else private$.node$delete_attribute(path)
    },

    # Replace the translations of attribute `name` of the JSON object at the
    # path segments; NULL removes them.
    put_entry = function(segs, name, entry) {
      ft <- private$free_text(segs)
      ft[[name]] <- entry
      private$put_free_text(segs, ft)
    },

    # Locate the attribute at `path`: the path segments of the JSON object
    # that contains the attribute, the name of the attribute and, for an
    # element of an array-valued attribute, the index of the element. NULL
    # when the path cannot have translations.
    locate = function(path) {
      p <- private$split_path(path)
      if (private$is_object(p$parent))
        return(list(parent = p$parent, name = p$name, elem = NULL))
      n <- length(p$parent)
      i <- suppressWarnings(as.integer(p$name))
      if (n && !is.na(i) && i >= 1L && private$is_object(p$parent[-n])) {
        t <- list(parent = p$parent[-n], name = p$parent[n], elem = i)
        if (.lan_is_array(private$.node$attribute(paste(p$parent, collapse = '/'))))
          return(t)
      }
      NULL
    },

    # The path segments of all JSON objects in the attributes that have a
    # lan:freeText member.
    free_text_objects = function() {
      out <- list()
      walk <- function(x, segs) {
        if (!is.list(x)) return()
        if (is.null(names(x))) {
          for (i in seq_along(x)) walk(x[[i]], c(segs, i))
        } else {
          if (!is.null(x[['lan:freeText']])) out[[length(out) + 1L]] <<- segs
          for (nm in setdiff(names(x), 'lan:freeText')) walk(x[[nm]], c(segs, nm))
        }
      }
      walk(private$.node$attributes, character(0))
      out
    }
  ),
  public = list(
    #' @description Create a new instance of a "lan" convention agent.
    #' @details An error is thrown when `node` is not a Zarr group or array.
    #' @param node A Zarr group or array whose attributes are read and written.
    #'   Omit only to create the instance that registers the convention with
    #'   `zarr`: without a node, the methods for locales and attributes throw
    #'   an error.
    #' @return A new instance of a "lan" convention agent.
    initialize = function(node = NULL) {
      super$initialize(name   = 'lan',
                       schema = 'https://raw.githubusercontent.com/R-CF/zarr_convention_lan/refs/tags/v1.0.0/schema.json',
                       uuid   = '6df0d0c6-c26e-4580-94e9-7c6adff481a4')
      private$.spec <- 'https://github.com/R-CF/zarr_convention_lan/blob/v1.0.0/README.md'
      private$.description <- 'Multilingual attribute values based on ISO 19115-1 PT_Locale and PT_FreeText'

      if (!is.null(node)) {
        if (!inherits(node, 'zarr_node'))
          stop('Argument `node` must be a Zarr group or array', call. = FALSE)
        private$.node <- node
      }
    },

    #' @description List the locales of the node.
    #' @return A `data.frame` with columns "id", "language", "country" and
    #'   "script", with one row for each locale. The first row is the default
    #'   locale, with id `""`. Absent fields are `NA`. There are no rows when
    #'   the node does not use this convention.
    locales = function() {
      private$need_node()
      locs <- private$locale_list()
      fld <- function(f) vapply(locs, function(l) l[[f]] %||% NA_character_, character(1L))
      data.frame(id = fld('id'), language = fld('language'),
                 country = fld('country'), script = fld('script'))
    },

    #' @description Retrieve the identifier of a locale of the node.
    #' @details The locale must match all of `language`, `country` and
    #'   `script`: a locale that has a country or script does not match when
    #'   these arguments are `NULL`, and vice versa. The language may be given
    #'   as an ISO 639-1, ISO 639-2/T, ISO 639-2/B or ISO 639-3 code; the
    #'   country and script are matched irrespective of case.
    #'
    #'   An error is thrown when the arguments are not valid codes.
    #' @param language A two- or three-letter ISO 639 language code.
    #' @param country Optional, a two-letter ISO 3166-1 country code.
    #' @param script Optional, a four-letter ISO 15924 script code.
    #' @return The locale identifier: `""` for the default locale, a character
    #'   string for another locale, or `NA` when the node has no such locale.
    locale_id = function(language, country = NULL, script = NULL) {
      private$need_node()
      want <- .lan_locale(language, country, script)
      for (l in private$locale_list()) {
        if (identical(.lan_language(l$language), want$language) &&
            identical(toupper(l$country %||% ''), toupper(want$country %||% '')) &&
            identical(tolower(l$script %||% ''), tolower(want$script %||% '')))
          return(l$id)
      }
      NA_character_
    },

    #' @description Add a locale to the node. The first locale added is the
    #'   default locale, in which the ordinary attribute values are written,
    #'   and it registers the use of this convention in the attributes of the
    #'   node. Any further locales are other locales, for translations.
    #' @details The language is stored as its ISO 639-2/T code (ISO 639-3 for
    #'   languages without an ISO 639-2 code), the country in upper case and
    #'   the script in title case.
    #'
    #'   An error is thrown when the arguments are not valid codes, when the
    #'   node already has this locale, when `id` is given for the default
    #'   locale, or when `id` is not a valid identifier or is already used.
    #'
    #'   An other locale should only remain on a node that has translations in
    #'   it.
    #' @param language A two- or three-letter ISO 639 language code.
    #' @param country Optional, a two-letter ISO 3166-1 country code.
    #' @param script Optional, a four-letter ISO 15924 script code.
    #' @param id Optional, the identifier of an other locale: a letter followed
    #'   by letters, digits, "_" or "-". If not given, an identifier is made
    #'   from the language code, in upper case, with the country or script
    #'   added if needed to make it unique.
    #' @return The locale identifier, invisibly: `""` for the default locale.
    add_locale = function(language, country = NULL, script = NULL, id = NULL) {
      private$need_node()
      loc <- .lan_locale(language, country, script)
      if (!is.na(self$locale_id(language, country, script)))
        stop('The node already has this locale', call. = FALSE)
      loc$characterEncoding <- 'utf8'
      node <- private$.node
      locs <- private$locale_list()

      if (!length(locs)) {
        if (!is.null(id))
          stop('The default locale does not have an `id`', call. = FALSE)
        node$set_attribute('zarr_conventions', self$register(node$attributes)$zarr_conventions)
        node$set_attribute('lan:defaultLocale', loc)
        return(invisible(''))
      }

      ids <- vapply(locs, function(l) l$id, character(1L))
      if (is.null(id)) {
        base <- toupper(unname(.iso639_1[loc$language]) %|NA|% loc$language)
        cand <- c(base, paste(c(base, loc$script, loc$country), collapse = '-'))
        id <- setdiff(c(cand, paste(cand[2L], seq_along(ids), sep = '_')), ids)[1L]
      } else {
        if (!is.character(id) || length(id) != 1L || !grepl('^[A-Za-z][A-Za-z0-9_-]*$', id))
          stop('Argument `id` must start with a letter, followed by letters, digits, "_" or "-"', call. = FALSE)
        if (id %in% ids)
          stop('Locale identifier "', id, '" is already used', call. = FALSE)
      }
      other <- node$attribute('lan:otherLocale') %||% list()
      node$set_attribute('lan:otherLocale', c(other, list(c(list(id = id), loc))))
      invisible(id)
    },

    #' @description Remove a locale other than the default locale from the
    #'   node, together with all translations in that locale.
    #' @details When the last other locale is removed, the node has no
    #'   translations left and the convention only records the default locale.
    #'   The identifiers of the remaining locales do not change.
    #'
    #'   An error is thrown when the instance has no node, when `id` is the
    #'   default locale, or when `id` is not a locale identifier of the node.
    #' @param id The identifier of the locale to remove.
    #' @return Self, invisibly.
    remove_locale = function(id) {
      private$need_node()
      if (private$check_id(id))
        stop('The default locale cannot be removed', call. = FALSE)
      for (segs in private$free_text_objects())
        private$put_free_text(segs, lapply(private$free_text(segs), .lan_drop, id = id))
      node <- private$.node
      other <- Filter(function(l) l$id != id, node$attribute('lan:otherLocale'))
      if (length(other)) node$set_attribute('lan:otherLocale', other)
      else node$delete_attribute('lan:otherLocale')
      invisible(self)
    },

    #' @description Retrieve the value of an attribute of the node in a
    #'   locale.
    #' @details The translations of the attribute are taken from the object
    #'   that contains the attribute. For an attribute with a single string
    #'   value, its translation is returned. For an array-valued attribute, the
    #'   array is returned with each string element that has a translation
    #'   replaced by it; an element of the array can also be retrieved by
    #'   itself. The ordinary attribute value is returned for the default
    #'   locale, and for any attribute or element that has no translation in
    #'   the locale or that is not a string.
    #'
    #'   An error is thrown when the instance has no node, when `path` is not a
    #'   character string naming an attribute, or refers to the properties of a
    #'   convention, or when `id` is not a locale identifier of the node.
    #' @param path The path of the attribute, using "/" as separator for nested
    #'   attributes and 1-based indices for elements of arrays, as in the
    #'   `attribute()` method of the node.
    #' @param id The identifier of the locale. Default is `""`, the default
    #'   locale.
    #' @return The attribute value, or `NULL` if the attribute does not exist.
    localise_attribute = function(path, id = '') {
      private$need_node()
      t <- private$locate(path)
      value <- private$.node$attribute(path)
      if (private$check_id(id) || is.null(t)) return(value)
      entry <- private$free_text(t$parent)[[t$name]]
      if (is.null(t$elem)) return(.lan_localise(value, entry, id))
      if (.lan_is_string(value)) .lan_at(entry, t$elem)[[id]] %||% value else value
    },

    #' @description Write the value of an attribute of the node in a locale.
    #' @details In the default locale, the value is written as an ordinary
    #'   attribute value. In another locale, the value is written as a
    #'   translation:
    #'
    #'   * For an attribute with a single string value, `value` is a single
    #'   non-empty string.
    #'   * For an array-valued attribute, `value` is a vector or list of the
    #'   same length as the array, with a non-empty string for each element
    #'   that is translated and `NA` (or `NULL` in a list) for each element that
    #'   is not. Existing translations in the locale of elements given as `NA`
    #'   are removed. Only string elements can be translated.
    #'   * For an element of an array-valued attribute, `value` is a single
    #'   non-empty string.
    #'
    #'   The attribute must exist in the default locale before it can be
    #'   translated, and it must be a member of a JSON object. The translations
    #'   are not changed when the attribute is written in the default locale,
    #'   but the new value must still fit them: a single string for an
    #'   attribute with translations, an array of the same length with strings
    #'   for the translated elements, or a string for a translated element.
    #'
    #'   An error is thrown when the instance has no node, when `path` is not a
    #'   character string naming an attribute, or refers to the properties of a
    #'   convention, when `id` is not a locale identifier of the node, when a
    #'   value in the default locale does not fit the translations, or when a
    #'   translation does not meet the requirements above.
    #' @param path The path of the attribute, using "/" as separator for nested
    #'   attributes and 1-based indices for elements of arrays, as in the
    #'   `set_attribute()` method of the node.
    #' @param value The value of the attribute.
    #' @param id The identifier of the locale. Default is `""`, the default
    #'   locale.
    #' @return Self, invisibly.
    set_attribute = function(path, value, id = '') {
      private$need_node()
      t <- private$locate(path)
      node <- private$.node

      if (private$check_id(id)) {
        if (!is.null(t)) {
          entry <- private$free_text(t$parent)[[t$name]]
          fits <- if (is.null(t$elem)) .lan_fits(value, entry)
                  else !length(.lan_at(entry, t$elem)) || .lan_is_string(value)
          if (!fits)
            stop('The value does not fit the translations of the attribute: delete these first', call. = FALSE)
        }
        node$set_attribute(path, value)
        return(invisible(self))
      }

      if (is.null(t))
        stop('Only attributes that are members of a JSON object, or their elements, can be translated', call. = FALSE)
      ordinary <- node$attribute(path)
      entry <- private$free_text(t$parent)[[t$name]]
      if (!is.null(t$elem)) {
        if (!.lan_is_string(ordinary))
          stop('Only string elements of an array can be translated', call. = FALSE)
        .lan_check_translation(value)
        array <- node$attribute(paste(c(t$parent, t$name), collapse = '/'))
        entry <- .lan_set_elem(entry, length(array), t$elem, id, value)
      } else if (.lan_is_array(ordinary)) {
        if (!(is.atomic(value) || (is.list(value) && is.null(names(value)))) ||
            length(value) != length(ordinary))
          stop('The translation of an array must have the same length as the array', call. = FALSE)
        for (i in seq_along(ordinary)) {
          v <- .lan_elem(value, i)
          if (is.null(v) || (length(v) == 1L && is.na(v))) v <- NULL
          else {
            if (!.lan_is_string(.lan_elem(ordinary, i)))
              stop('Only string elements of an array can be translated', call. = FALSE)
            .lan_check_translation(v)
          }
          entry <- .lan_set_elem(entry, length(ordinary), i, id, v)
        }
        if (.lan_empty(entry)) entry <- NULL
      } else if (.lan_is_string(ordinary)) {
        .lan_check_translation(value)
        entry <- entry %||% list()
        entry[[id]] <- value
      } else
        stop('Only an attribute with a string value or an array value can be translated', call. = FALSE)

      private$put_entry(t$parent, t$name, entry)
      invisible(self)
    },

    #' @description Delete an attribute of the node, or its translation in a
    #'   locale.
    #' @details In the default locale, the attribute is deleted together with
    #'   all its translations; an element of an array-valued attribute is
    #'   deleted together with its translations, and the translations of the
    #'   other elements are kept. In another locale, only the translation in
    #'   that locale is deleted: of the attribute, of all elements of an array,
    #'   or of one element. Nothing happens when the attribute or the
    #'   translation does not exist.
    #'
    #'   An error is thrown when the instance has no node, when `path` is not a
    #'   character string naming an attribute, or refers to the properties of a
    #'   convention, or when `id` is not a locale identifier of the node.
    #' @param path The path of the attribute, using "/" as separator for nested
    #'   attributes and 1-based indices for elements of arrays, as in the
    #'   `delete_attribute()` method of the node.
    #' @param id The identifier of the locale. Default is `""`, the default
    #'   locale.
    #' @return Self, invisibly.
    delete_attribute = function(path, id = '') {
      private$need_node()
      t <- private$locate(path)
      node <- private$.node
      default <- private$check_id(id)
      if (is.null(t)) {
        if (default) node$delete_attribute(path)
        return(invisible(self))
      }

      entry <- private$free_text(t$parent)[[t$name]]
      if (!default) {
        entry <- if (is.null(t$elem)) .lan_drop(entry, id)
                 else if (length(.lan_at(entry, t$elem))) .lan_set_elem(entry, length(entry), t$elem, id, NULL)
                 else entry
        if (is.list(entry) && is.null(names(entry)) && .lan_empty(entry)) entry <- NULL
        private$put_entry(t$parent, t$name, entry)
      } else if (is.null(t$elem)) {
        private$put_entry(t$parent, t$name, NULL)
        node$delete_attribute(path)
      } else {
        # Remove the element from its translations too, so that the remaining
        # translations stay aligned with their elements.
        array <- node$attribute(paste(c(t$parent, t$name), collapse = '/'))
        if (t$elem <= length(array)) {
          if (is.list(entry) && is.null(names(entry)) && length(entry) == length(array)) {
            entry <- entry[-t$elem]
            private$put_entry(t$parent, t$name, if (!.lan_empty(entry)) entry)
          }
          node$delete_attribute(path)
        }
      }
      invisible(self)
    }
  ),
  active = list(
    #' @field node (read-only) The Zarr group or array whose attributes are
    #'   read and written, or `NULL`.
    node = function(value) {
      if (missing(value))
        private$.node
    }
  )
)

# `y` when `x` is NA
`%|NA|%` <- function(x, y) if (is.na(x)) y else x

# The ISO 639-2/T (or ISO 639-3) code of an ISO 639 language code. Error for
# an invalid code.
.lan_language <- function(language) {
  if (!is.character(language) || length(language) != 1L || !grepl('^[A-Za-z]{2,3}$', language))
    stop('The language must be a two- or three-letter ISO 639 code', call. = FALSE)
  language <- tolower(language)
  if (nchar(language) == 2L) {
    t <- names(.iso639_1)[match(language, .iso639_1)]
    if (is.na(t)) stop('Unknown ISO 639-1 language code "', language, '"', call. = FALSE)
    t
  } else unname(.iso639_b[language]) %|NA|% language
}

# A locale object from the arguments, with the language as an ISO 639-2/T
# code. Error for invalid codes.
.lan_locale <- function(language, country, script) {
  ok <- function(x, pattern)
    is.null(x) || (is.character(x) && length(x) == 1L && grepl(pattern, x))
  if (!ok(country, '^[A-Za-z]{2}$'))
    stop('The country must be a two-letter ISO 3166-1 code', call. = FALSE)
  if (!ok(script, '^[A-Za-z]{4}$'))
    stop('The script must be a four-letter ISO 15924 code', call. = FALSE)
  loc <- list(language = .lan_language(language))
  if (!is.null(country)) loc$country <- toupper(country)
  if (!is.null(script)) loc$script <- paste0(toupper(substr(script, 1L, 1L)), tolower(substr(script, 2L, 4L)))
  loc
}

# Is `x` a single string?
.lan_is_string <- function(x) {
  is.character(x) && length(x) == 1L && !is.na(x)
}

# Error unless `value` is a single non-empty string
.lan_check_translation <- function(value) {
  if (!.lan_is_string(value) || !nzchar(value))
    stop('A translation must be a single non-empty string', call. = FALSE)
}

# Element `i` of an array value, held in a vector or a list
.lan_elem <- function(x, i) {
  if (is.list(x)) x[[i]] else x[i]
}

# Is an attribute value an array? A vector with a single element is an array
# when it is marked with I(), as zarr does when it reads a JSON array with a
# single element.
.lan_is_array <- function(value) {
  (is.atomic(value) && !is.null(value) && (length(value) != 1L || inherits(value, 'AsIs'))) ||
    (is.list(value) && is.null(names(value)))
}

# The locale map of element `i` in the translations of an array, or NULL
.lan_at <- function(entry, i) {
  if (is.list(entry) && is.null(names(entry)) && i <= length(entry)) entry[[i]]
}

# Do the translations of an array have no locale map left?
.lan_empty <- function(entry) {
  all(vapply(entry, function(e) !length(e), logical(1L)))
}

# Set the translation in locale `id` of element `i` of an array with `n`
# elements, or remove it when `value` is NULL. An empty locale map becomes
# NULL, i.e. JSON null.
.lan_set_elem <- function(entry, n, i, id, value) {
  if (!length(entry)) entry <- vector('list', n)
  else if (!is.list(entry) || !is.null(names(entry)) || length(entry) != n)
    stop('The translations of the array do not match its elements', call. = FALSE)
  m <- entry[[i]]
  if (!length(m)) m <- list()
  m[[id]] <- value
  entry[i] <- list(if (length(m)) m)
  entry
}

# Remove locale `id` from the translations of an attribute: a locale map, or
# an array of locale maps. NULL when no translations remain.
.lan_drop <- function(entry, id) {
  if (!is.list(entry) || !length(entry)) return(NULL)
  if (!is.null(names(entry))) {
    entry[[id]] <- NULL
    return(if (length(entry)) entry)
  }
  for (i in seq_along(entry)) {
    m <- entry[[i]]
    if (length(m)) m[[id]] <- NULL
    entry[i] <- list(if (length(m)) m)
  }
  if (!.lan_empty(entry)) entry
}

# The value of an attribute in locale `id`, given its translations
.lan_localise <- function(value, entry, id) {
  if (!is.list(entry) || !length(entry)) return(value)
  if (!is.null(names(entry)))
    return(if (.lan_is_string(value)) entry[[id]] %||% value else value)
  if (is.null(value) || !is.null(names(value)) || length(value) != length(entry))
    return(value)
  for (i in seq_along(value)) {
    tr <- .lan_at(entry, i)[[id]]
    if (!is.null(tr) && .lan_is_string(.lan_elem(value, i))) {
      if (is.list(value)) value[[i]] <- tr else value[i] <- tr
    }
  }
  value
}

# Does a value in the default locale fit the existing translations of the
# attribute?
.lan_fits <- function(value, entry) {
  if (!is.list(entry) || !length(entry)) return(TRUE)
  if (!is.null(names(entry))) return(.lan_is_string(value))
  !is.null(value) && (is.atomic(value) || (is.list(value) && is.null(names(value)))) &&
    length(value) == length(entry) &&
    all(vapply(seq_along(entry), function(i)
      !length(entry[[i]]) || .lan_is_string(.lan_elem(value, i)), logical(1L)))
}
