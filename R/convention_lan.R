#' Convention "lan"
#'
#' @description This class implements the "lan" convention. This convention
#'   lets a Zarr group or array carry its natural-language attribute values in
#'   several languages, following the classes `PT_Locale` and `PT_FreeText` of
#'   ISO 19115-1. In particular, the following convention is implemented here:
#'
#' ```{r schema, eval = FALSE}
#' {
#'   "schema_url": "https://raw.githubusercontent.com/R-CF/zarr_convention_lan/refs/heads/main/schema.json",
#'   "spec_url": "https://github.com/R-CF/zarr_convention_lan/blob/main/README.md",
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

    # Path to the translations of an attribute, or to its translation in
    # locale `id`
    free_text_path = function(p, id = NULL) {
      paste(c(p$parent, 'lan:freeText', p$name, id), collapse = '/')
    },

    # Is the parent of the attribute a JSON object, which may have a
    # lan:freeText member? An element of a JSON array cannot be translated.
    in_object = function(p) {
      parent <- if (length(p$parent)) private$.node$attribute(paste(p$parent, collapse = '/'))
                else private$.node$attributes
      is.list(parent) && !is.null(names(parent))
    },

    # The attributes that have a translation in locale `id`, as split paths.
    translated = function(id) {
      out <- list()
      walk <- function(x, segs) {
        if (!is.list(x)) return()
        if (is.null(names(x))) {
          for (i in seq_along(x)) walk(x[[i]], c(segs, i))
        } else {
          for (nm in names(x[['lan:freeText']]))
            if (!is.null(x[['lan:freeText']][[nm]][[id]]))
              out[[length(out) + 1L]] <<- list(parent = segs, name = nm)
          for (nm in setdiff(names(x), 'lan:freeText')) walk(x[[nm]], c(segs, nm))
        }
      }
      walk(private$.node$attributes, character(0))
      out
    },

    # Delete translations of an attribute, in locale `id` or all of them, and
    # remove the lan:freeText member of the parent object when it is empty.
    delete_translations = function(p, id = NULL) {
      node <- private$.node
      node$delete_attribute(private$free_text_path(p, id))
      ft_path <- paste(c(p$parent, 'lan:freeText'), collapse = '/')
      if (!length(node$attribute(private$free_text_path(p))))
        node$delete_attribute(private$free_text_path(p))
      if (!length(node$attribute(ft_path)))
        node$delete_attribute(ft_path)
    }
  ),
  public = list(
    #' @description Create a new instance of a "lan" convention agent.
    #' @details An error is thrown when `node` is not a Zarr group or array.
    #' @param node A Zarr group or array whose attributes are read and written.
    #'   Without a node, the instance only provides the identity of the
    #'   convention.
    #' @return A new instance of a "lan" convention agent.
    initialize = function(node = NULL) {
      super$initialize(name   = 'lan',
                       schema = 'https://raw.githubusercontent.com/R-CF/zarr_convention_lan/refs/heads/main/schema.json',
                       uuid   = '6df0d0c6-c26e-4580-94e9-7c6adff481a4')
      private$.spec <- 'https://github.com/R-CF/zarr_convention_lan/blob/main/README.md'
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
      for (p in private$translated(id))
        private$delete_translations(p, id)
      node <- private$.node
      other <- Filter(function(l) l$id != id, node$attribute('lan:otherLocale'))
      if (length(other)) node$set_attribute('lan:otherLocale', other)
      else node$delete_attribute('lan:otherLocale')
      invisible(self)
    },

    #' @description Retrieve the value of an attribute of the node in a
    #'   locale.
    #' @details The translation of the attribute is taken from the object that
    #'   contains the attribute. The ordinary attribute value is returned for
    #'   the default locale, when the attribute has no translation in the
    #'   locale, or when its value is not a single string.
    #'
    #'   An error is thrown when the instance has no node, when `path` is not a
    #'   character string naming an attribute, or refers to the properties of a
    #'   convention, or when `id` is not a locale identifier of the node.
    #' @param path The path of the attribute, using "/" as separator for nested
    #'   attributes, as in the `attribute()` method of the node.
    #' @param id The identifier of the locale. Default is `""`, the default
    #'   locale.
    #' @return The attribute value, or `NULL` if the attribute does not exist.
    localise_attribute = function(path, id = '') {
      private$need_node()
      p <- private$split_path(path)
      value <- private$.node$attribute(path)
      if (private$check_id(id)) return(value)
      if (!is.character(value) || length(value) != 1L) return(value)
      private$.node$attribute(private$free_text_path(p, id)) %||% value
    },

    #' @description Write the value of an attribute of the node in a locale.
    #' @details In the default locale, the attribute value is written as an
    #'   ordinary attribute. In another locale, the value is written as a
    #'   translation of the attribute, which must already have a string value
    #'   in the default locale. Only attributes that are members of a JSON
    #'   object can be translated, not elements of a JSON array.
    #'
    #'   An error is thrown when the instance has no node, when `path` is not a
    #'   character string naming an attribute, or refers to the properties of a
    #'   convention, when `id` is not a locale identifier of the node, when the
    #'   attribute has translations and `value` is not a single string, or,
    #'   for a translation, when `value` is not a single non-empty string or
    #'   when the attribute does not have a single string value in the default
    #'   locale or is an element of a JSON array.
    #' @param path The path of the attribute, using "/" as separator for nested
    #'   attributes, as in the `set_attribute()` method of the node.
    #' @param value The value of the attribute.
    #' @param id The identifier of the locale. Default is `""`, the default
    #'   locale.
    #' @return Self, invisibly.
    set_attribute = function(path, value, id = '') {
      private$need_node()
      p <- private$split_path(path)
      node <- private$.node
      single <- is.character(value) && length(value) == 1L && !is.na(value)

      if (private$check_id(id)) {
        if (!single && length(node$attribute(private$free_text_path(p))))
          stop('An attribute with translations must have a single string value', call. = FALSE)
        node$set_attribute(path, value)
      } else {
        if (!single || !nzchar(value))
          stop('A translation must be a single non-empty string', call. = FALSE)
        ordinary <- node$attribute(path)
        if (!is.character(ordinary) || length(ordinary) != 1L || !private$in_object(p))
          stop('Only an attribute with a single string value in the default locale, in a JSON object, can be translated', call. = FALSE)
        node$set_attribute(private$free_text_path(p, id), value)
      }
      invisible(self)
    },

    #' @description Delete an attribute of the node, or its translation in a
    #'   locale.
    #' @details In the default locale, the attribute is deleted together with
    #'   all its translations. In another locale, only the translation in that
    #'   locale is deleted. Nothing happens when the attribute or the
    #'   translation does not exist.
    #'
    #'   An error is thrown when the instance has no node, when `path` is not a
    #'   character string naming an attribute, or refers to the properties of a
    #'   convention, or when `id` is not a locale identifier of the node.
    #' @param path The path of the attribute, using "/" as separator for nested
    #'   attributes, as in the `delete_attribute()` method of the node.
    #' @param id The identifier of the locale. Default is `""`, the default
    #'   locale.
    #' @return Self, invisibly.
    delete_attribute = function(path, id = '') {
      private$need_node()
      p <- private$split_path(path)
      if (private$check_id(id)) {
        if (private$in_object(p)) private$delete_translations(p)
        private$.node$delete_attribute(path)
      } else
        private$delete_translations(p, id)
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
