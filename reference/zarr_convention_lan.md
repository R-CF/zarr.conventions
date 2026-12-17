# Convention "lan"

This class implements the "lan" convention. This convention lets a Zarr
group or array carry its natural-language attribute values in several
languages, following the classes `PT_Locale` and `PT_FreeText` of ISO
19115-1. In particular, the following convention is implemented here:

    {
      "schema_url": "https://raw.githubusercontent.com/R-CF/zarr_convention_lan/refs/tags/v1.0.0/schema.json",
      "spec_url": "https://github.com/R-CF/zarr_convention_lan/blob/v1.0.0/README.md",
      "uuid": "6df0d0c6-c26e-4580-94e9-7c6adff481a4",
      "name": "lan",
      "description": "Multilingual attribute values based on ISO 19115-1 PT_Locale and PT_FreeText"
    }

An instance of this class reads and writes the attributes of the Zarr
group or array that it is created with, in any of the locales of that
node. A locale is the combination of a language with an optional country
and script. Each locale of a node has a locale identifier, which is
passed to the methods that read and write attribute values: the empty
string `""` for the default locale, in which the ordinary attribute
values are written, and a short string such as "FR" for any other
locale. The identifier of a locale is returned by `add_locale()` and
`locale_id()`, and `locales()` lists all locales of the node.

Attributes with a single string value are translated as a whole.
Attributes whose value is an array are translated element by element:
each string element can have its own translations. An element is
addressed with its 1-based index in the path, e.g. "keywords/2", and the
whole array with the path of the attribute. A vector of length 1 is a
single value: give an array with one element as a `list` or mark it with
[`I()`](https://rdrr.io/r/base/AsIs.html), e.g. `list("satellite")` or
`I("satellite")`, as `zarr` does when it reads one.

An instance created without a node only carries the identity of the
convention. This package uses such an instance to register the
convention with the `zarr` package; it has no other use.

## Super class

[`zarr::zarr_convention`](https://r-cf.github.io/zarr/reference/zarr_convention.html)
-\> `zarr_convention_lan`

## Active bindings

- `node`:

  (read-only) The Zarr group or array whose attributes are read and
  written, or `NULL`.

## Methods

### Public methods

- [`zarr_convention_lan$new()`](#method-zarr_convention_lan-initialize)

- [`zarr_convention_lan$locales()`](#method-zarr_convention_lan-locales)

- [`zarr_convention_lan$locale_id()`](#method-zarr_convention_lan-locale_id)

- [`zarr_convention_lan$add_locale()`](#method-zarr_convention_lan-add_locale)

- [`zarr_convention_lan$remove_locale()`](#method-zarr_convention_lan-remove_locale)

- [`zarr_convention_lan$localise_attribute()`](#method-zarr_convention_lan-localise_attribute)

- [`zarr_convention_lan$set_attribute()`](#method-zarr_convention_lan-set_attribute)

- [`zarr_convention_lan$delete_attribute()`](#method-zarr_convention_lan-delete_attribute)

Inherited methods

- [`zarr::zarr_convention$as_list()`](https://r-cf.github.io/zarr/reference/zarr_convention.html#method-as_list)
- [`zarr::zarr_convention$clear()`](https://r-cf.github.io/zarr/reference/zarr_convention.html#method-clear)
- [`zarr::zarr_convention$register()`](https://r-cf.github.io/zarr/reference/zarr_convention.html#method-register)
- [`zarr::zarr_convention$set()`](https://r-cf.github.io/zarr/reference/zarr_convention.html#method-set)

------------------------------------------------------------------------

### `zarr_convention_lan$new()`

Create a new instance of a "lan" convention agent.

#### Usage

    zarr_convention_lan$new(node = NULL)

#### Arguments

- `node`:

  A Zarr group or array whose attributes are read and written. Omit only
  to create the instance that registers the convention with `zarr`:
  without a node, the methods for locales and attributes throw an error.

#### Details

An error is thrown when `node` is not a Zarr group or array.

#### Returns

A new instance of a "lan" convention agent.

------------------------------------------------------------------------

### `zarr_convention_lan$locales()`

List the locales of the node.

#### Usage

    zarr_convention_lan$locales()

#### Returns

A `data.frame` with columns "id", "language", "country" and "script",
with one row for each locale. The first row is the default locale, with
id `""`. Absent fields are `NA`. There are no rows when the node does
not use this convention.

------------------------------------------------------------------------

### `zarr_convention_lan$locale_id()`

Retrieve the identifier of a locale of the node.

#### Usage

    zarr_convention_lan$locale_id(language, country = NULL, script = NULL)

#### Arguments

- `language`:

  A two- or three-letter ISO 639 language code.

- `country`:

  Optional, a two-letter ISO 3166-1 country code.

- `script`:

  Optional, a four-letter ISO 15924 script code.

#### Details

The locale must match all of `language`, `country` and `script`: a
locale that has a country or script does not match when these arguments
are `NULL`, and vice versa. The language may be given as an ISO 639-1,
ISO 639-2/T, ISO 639-2/B or ISO 639-3 code; the country and script are
matched irrespective of case.

An error is thrown when the arguments are not valid codes.

#### Returns

The locale identifier: `""` for the default locale, a character string
for another locale, or `NA` when the node has no such locale.

------------------------------------------------------------------------

### `zarr_convention_lan$add_locale()`

Add a locale to the node. The first locale added is the default locale,
in which the ordinary attribute values are written, and it registers the
use of this convention in the attributes of the node. Any further
locales are other locales, for translations.

#### Usage

    zarr_convention_lan$add_locale(
      language,
      country = NULL,
      script = NULL,
      id = NULL
    )

#### Arguments

- `language`:

  A two- or three-letter ISO 639 language code.

- `country`:

  Optional, a two-letter ISO 3166-1 country code.

- `script`:

  Optional, a four-letter ISO 15924 script code.

- `id`:

  Optional, the identifier of an other locale: a letter followed by
  letters, digits, "\_" or "-". If not given, an identifier is made from
  the language code, in upper case, with the country or script added if
  needed to make it unique.

#### Details

The language is stored as its ISO 639-2/T code (ISO 639-3 for languages
without an ISO 639-2 code), the country in upper case and the script in
title case.

An error is thrown when the arguments are not valid codes, when the node
already has this locale, when `id` is given for the default locale, or
when `id` is not a valid identifier or is already used.

An other locale should only remain on a node that has translations in
it.

#### Returns

The locale identifier, invisibly: `""` for the default locale.

------------------------------------------------------------------------

### `zarr_convention_lan$remove_locale()`

Remove a locale other than the default locale from the node, together
with all translations in that locale.

#### Usage

    zarr_convention_lan$remove_locale(id)

#### Arguments

- `id`:

  The identifier of the locale to remove.

#### Details

When the last other locale is removed, the node has no translations left
and the convention only records the default locale. The identifiers of
the remaining locales do not change.

An error is thrown when the instance has no node, when `id` is the
default locale, or when `id` is not a locale identifier of the node.

#### Returns

Self, invisibly.

------------------------------------------------------------------------

### `zarr_convention_lan$localise_attribute()`

Retrieve the value of an attribute of the node in a locale.

#### Usage

    zarr_convention_lan$localise_attribute(path, id = "")

#### Arguments

- `path`:

  The path of the attribute, using "/" as separator for nested
  attributes and 1-based indices for elements of arrays, as in the
  `attribute()` method of the node.

- `id`:

  The identifier of the locale. Default is `""`, the default locale.

#### Details

The translations of the attribute are taken from the object that
contains the attribute. For an attribute with a single string value, its
translation is returned. For an array-valued attribute, the array is
returned with each string element that has a translation replaced by it;
an element of the array can also be retrieved by itself. The ordinary
attribute value is returned for the default locale, and for any
attribute or element that has no translation in the locale or that is
not a string.

An error is thrown when the instance has no node, when `path` is not a
character string naming an attribute, or refers to the properties of a
convention, or when `id` is not a locale identifier of the node.

#### Returns

The attribute value, or `NULL` if the attribute does not exist.

------------------------------------------------------------------------

### `zarr_convention_lan$set_attribute()`

Write the value of an attribute of the node in a locale.

#### Usage

    zarr_convention_lan$set_attribute(path, value, id = "")

#### Arguments

- `path`:

  The path of the attribute, using "/" as separator for nested
  attributes and 1-based indices for elements of arrays, as in the
  `set_attribute()` method of the node.

- `value`:

  The value of the attribute.

- `id`:

  The identifier of the locale. Default is `""`, the default locale.

#### Details

In the default locale, the value is written as an ordinary attribute
value. In another locale, the value is written as a translation:

- For an attribute with a single string value, `value` is a single
  non-empty string.

- For an array-valued attribute, `value` is a vector or list of the same
  length as the array, with a non-empty string for each element that is
  translated and `NA` (or `NULL` in a list) for each element that is
  not. Existing translations in the locale of elements given as `NA` are
  removed. Only string elements can be translated.

- For an element of an array-valued attribute, `value` is a single
  non-empty string.

The attribute must exist in the default locale before it can be
translated, and it must be a member of a JSON object. The translations
are not changed when the attribute is written in the default locale, but
the new value must still fit them: a single string for an attribute with
translations, an array of the same length with strings for the
translated elements, or a string for a translated element.

An error is thrown when the instance has no node, when `path` is not a
character string naming an attribute, or refers to the properties of a
convention, when `id` is not a locale identifier of the node, when a
value in the default locale does not fit the translations, or when a
translation does not meet the requirements above.

#### Returns

Self, invisibly.

------------------------------------------------------------------------

### `zarr_convention_lan$delete_attribute()`

Delete an attribute of the node, or its translation in a locale.

#### Usage

    zarr_convention_lan$delete_attribute(path, id = "")

#### Arguments

- `path`:

  The path of the attribute, using "/" as separator for nested
  attributes and 1-based indices for elements of arrays, as in the
  `delete_attribute()` method of the node.

- `id`:

  The identifier of the locale. Default is `""`, the default locale.

#### Details

In the default locale, the attribute is deleted together with all its
translations; an element of an array-valued attribute is deleted
together with its translations, and the translations of the other
elements are kept. In another locale, only the translation in that
locale is deleted: of the attribute, of all elements of an array, or of
one element. Nothing happens when the attribute or the translation does
not exist.

An error is thrown when the instance has no node, when `path` is not a
character string naming an attribute, or refers to the properties of a
convention, or when `id` is not a locale identifier of the node.

#### Returns

Self, invisibly.

## Examples

``` r
node <- zarr::create_zarr()$root
lan <- zarr_convention_lan$new(node)
lan$add_locale("eng", "CA")                 # The default locale
fr <- lan$add_locale("fra", "CA")           # Another locale, returns "FR"
lan$set_attribute("title", "Sea surface temperature")
lan$set_attribute("title", "Température de surface de la mer", fr)
lan$localise_attribute("title", lan$locale_id("fra", "CA"))
#> [1] "Température de surface de la mer"
lan$set_attribute("keywords", c("sea surface temperature", "satellite"))
lan$set_attribute("keywords", c("température de surface de la mer", NA), fr)
lan$localise_attribute("keywords", fr)
#> [1] "température de surface de la mer" "satellite"                       
lan$locales()
#>   id language country script
#> 1         eng      CA   <NA>
#> 2 FR      fra      CA   <NA>
```
