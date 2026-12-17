# Multilingual attributes with the lan convention

Several jurisdictions require metadata in more than one language: the
official languages of Canada, of the member states of the European
Union, or of the United Nations. ISO 19115, the international standard
for geographic metadata, has long supported this through its classes
`PT_Locale` and `PT_FreeText`. The [`lan`
convention](https://github.com/R-CF/zarr_convention_lan) brings the same
model to the attributes of Zarr groups and arrays, and this package
implements it in the class `zarr_convention_lan`.

The convention leaves the value of every attribute in its ordinary
place, in the *default* language of the node, and adds the translations
in a separate structure. Software that does not know the convention
therefore still sees a complete and valid set of attributes, in the
default language.

``` r

library(zarr.conventions)
```

## Locales

A *locale* is a language, optionally with a country and a script:
Canadian French (`fra`, `CA`), or Chinese in simplified script (`zho`,
`Hans`). Every node that uses the convention has a default locale, in
which its ordinary attribute values are written, and any number of other
locales, in which they are translated.

An instance of `zarr_convention_lan` reads and writes the attributes of
one node. The first locale added is the default locale; it also
registers the convention on the node:

``` r

z <- zarr::create_zarr()
grp <- z$add_group("/", "sst")
lan <- zarr_convention_lan$new(grp)
lan$add_locale("eng", "CA")
fr <- lan$add_locale("fra", "CA")
zh <- lan$add_locale("zho", script = "Hans")
fr
#> [1] "FR"
lan$locales()
#>   id language country script
#> 1         eng      CA   <NA>
#> 2 FR      fra      CA   <NA>
#> 3 ZH      zho    <NA>   Hans
```

Every other locale has an *identifier*, which is used to read and write
values in that locale. `add_locale()` returns it: a short code made from
the language, such as “FR”, unless an identifier is given with the
argument `id`. The default locale has the identifier `""`, the empty
string, which is also the default of every method that takes a locale
identifier.

Languages are stored as ISO 639-2/T codes, as ISO 19115 requires, but
any ISO 639 code can be used to add or find a locale. The two-letter ISO
639-1 code “fr” and the bibliographic code “fre” both find Canadian
French:

``` r

lan$locale_id("fr", "CA")
#> [1] "FR"
lan$locale_id("fre", "ca")
#> [1] "FR"
lan$locale_id("fra")
#> [1] NA
```

The last call gives `NA`: a locale must match the country and script as
well, and the node has no French locale without a country.

## Writing and reading values

An attribute is first written in the default locale, as an ordinary
attribute, and then translated into other locales. Writing in the
default locale is the same as setting the attribute on the node:

``` r

lan$set_attribute("title", "Sea surface temperature, Gulf of St. Lawrence")
lan$set_attribute("title", "Température de surface de la mer, golfe du Saint-Laurent", fr)
lan$set_attribute("title", "圣劳伦斯湾海表温度", zh)
lan$set_attribute("summary", "Daily gridded SST from satellite observations.")
lan$set_attribute("summary", "TSM quotidienne sur grille issue d'observations satellitaires.", fr)
```

`localise_attribute()` reads the value of an attribute in a locale. When
the attribute has no translation in that locale, the value in the
default locale is returned, so a reader always gets a value:

``` r

lan$localise_attribute("title", fr)
#> [1] "Température de surface de la mer, golfe du Saint-Laurent"
lan$localise_attribute("title", zh)
#> [1] "圣劳伦斯湾海表温度"
lan$localise_attribute("summary", zh)
#> [1] "Daily gridded SST from satellite observations."
lan$localise_attribute("title")
#> [1] "Sea surface temperature, Gulf of St. Lawrence"
```

Translations do not have to be complete: not every attribute needs a
translation in every locale.

### How the values are stored

The translations are stored in the `lan:freeText` property, next to the
attributes that they translate, and the locales in `lan:defaultLocale`
and `lan:otherLocale`. You do not need to write these properties
yourself, but it helps to see what the convention puts in the
attributes:

``` r

cat(jsonlite::toJSON(grp$attributes[c("title", "lan:defaultLocale", "lan:otherLocale", "lan:freeText")],
                     auto_unbox = TRUE, pretty = TRUE))
#> {
#>   "title": "Sea surface temperature, Gulf of St. Lawrence",
#>   "lan:defaultLocale": {
#>     "language": "eng",
#>     "country": "CA",
#>     "characterEncoding": "utf8"
#>   },
#>   "lan:otherLocale": [
#>     {
#>       "id": "FR",
#>       "language": "fra",
#>       "country": "CA",
#>       "characterEncoding": "utf8"
#>     },
#>     {
#>       "id": "ZH",
#>       "language": "zho",
#>       "script": "Hans",
#>       "characterEncoding": "utf8"
#>     }
#>   ],
#>   "lan:freeText": {
#>     "title": {
#>       "FR": "Température de surface de la mer, golfe du Saint-Laurent",
#>       "ZH": "圣劳伦斯湾海表温度"
#>     },
#>     "summary": {
#>       "FR": "TSM quotidienne sur grille issue d'observations satellitaires."
#>     }
#>   }
#> }
```

The ordinary `title` attribute is untouched. A reader that does not know
the convention sees the English title, and the `lan:` properties, which
it can safely ignore.

## Arrays of values

An attribute whose value is an array, such as a list of keywords, is
translated element by element. Its translation is a vector of the same
length, with `NA` for an element that has no translation:

``` r

lan$set_attribute("keywords", c("sea surface temperature", "remote sensing", "Gulf of St. Lawrence"))
lan$set_attribute("keywords", c("température de surface de la mer", NA, "golfe du Saint-Laurent"), fr)
lan$localise_attribute("keywords", fr)
#> [1] "température de surface de la mer" "remote sensing"                  
#> [3] "golfe du Saint-Laurent"
```

The element “remote sensing” has no French translation yet, so the
English value is returned in its place. A single element is addressed
with its index in the path, starting at 1:

``` r

lan$set_attribute("keywords/2", "télédétection", fr)
lan$localise_attribute("keywords", fr)
#> [1] "température de surface de la mer" "télédétection"                   
#> [3] "golfe du Saint-Laurent"
```

A vector with a single element is a single value in R. To write an array
with one element, give it as a list or mark it with
[`I()`](https://rdrr.io/r/base/AsIs.html):

``` r

lan$set_attribute("regions", I("Atlantic Canada"))
lan$set_attribute("regions", I("Canada atlantique"), fr)
lan$localise_attribute("regions", fr)
#> [1] "Canada atlantique"
```

## Nested attributes

Attributes can hold objects, and arrays of objects. Their values are
addressed with a path, using “/” as separator, and their translations
are stored in a `lan:freeText` property inside the object, next to the
value that is translated:

``` r

lan$set_attribute("creator", list(name = "Fisheries and Oceans Canada", role = "Distributor"))
lan$set_attribute("creator/name", "Pêches et Océans Canada", fr)
lan$set_attribute("creator/role", "Distributeur", fr)
lan$localise_attribute("creator/name", fr)
#> [1] "Pêches et Océans Canada"
str(grp$attribute("creator"))
#> List of 3
#>  $ name        : chr "Fisheries and Oceans Canada"
#>  $ role        : chr "Distributor"
#>  $ lan:freeText:List of 2
#>   ..$ name:List of 1
#>   .. ..$ FR: chr "Pêches et Océans Canada"
#>   ..$ role:List of 1
#>   .. ..$ FR: chr "Distributeur"
```

## What is translated

Only attribute values that are natural-language text are translated:
titles, descriptions, keywords, names of organisations. Identifiers and
controlled values are never translated, even when they look like words:
units, standard names, codes from a code list, CRS identifiers, and any
other value that software reads rather than shows to a person. Attribute
*names* are never translated either; they are identifiers in a
vocabulary.

The convention does not list which attributes may be translated: that is
decided by the convention or vocabulary that defines each attribute, and
by the application that writes them. This class translates any attribute
with a string value, or the string elements of an array, that it is
asked to translate, and leaves this choice to you.

Only strings can be translated:

``` r

lan$set_attribute("resolution", 0.25)
lan$set_attribute("resolution", "0,25", fr)
#> Error:
#> ! Only an attribute with a string value or an array value can be translated
```

## Changing and deleting values

The value of an attribute in the default locale can be changed at any
time, as long as it still fits its translations: a single string for an
attribute with translations, and an array of the same length for an
array with translations. A value that does not fit gives an error,
because its translations would no longer translate it:

``` r

lan$set_attribute("title", "SST, Gulf of St. Lawrence")
lan$set_attribute("keywords", c("SST", "satellite"))
#> Error:
#> ! The value does not fit the translations of the attribute: delete these first
```

The translations are not changed when the default value changes; keeping
them in step with the default value is the responsibility of whoever
writes the attributes.

`delete_attribute()` deletes the translation of an attribute in one
locale, or, in the default locale, the attribute itself together with
all its translations:

``` r

lan$delete_attribute("title", zh)
lan$localise_attribute("title", zh)
#> [1] "SST, Gulf of St. Lawrence"
lan$delete_attribute("regions")
grp$attribute("regions")
#> NULL
```

A locale is removed, with all translations in that locale, with
`remove_locale()`. The default locale cannot be removed.

``` r

lan$remove_locale(zh)
lan$locales()
#>   id language country script
#> 1         eng      CA   <NA>
#> 2 FR      fra      CA   <NA>
```

## Locales belong to a node

The convention applies to each node on its own: there is no inheritance
from a group to its arrays. Locale identifiers are only meaningful
within the node that declares them, so that a node that is opened on its
own, without its group, can still be read in all its languages. An array
of the group needs its own locales:

``` r

arr <- grp$add_array("sst", zarr::define_array("float32", c(10, 10)))
lan_arr <- zarr_convention_lan$new(arr)
lan_arr$add_locale("eng", "CA")
fr_arr <- lan_arr$add_locale("fra", "CA")
lan_arr$set_attribute("long_name", "Sea surface temperature")
lan_arr$set_attribute("long_name", "Température de surface de la mer", fr_arr)
lan_arr$set_attribute("units", "K")
lan_arr$localise_attribute("units", fr_arr)
#> [1] "K"
```

The `units` attribute is not translated, as explained above, so its
value is the same in every locale. Use the same locale identifiers on
all nodes of a hierarchy, so that a reader can use one identifier for
all of them; `add_locale()` gives the same identifier for the same
locale when the locales are added in the same order.

## Saving and reopening

The methods of `zarr_convention_lan` change the attributes of the node
in memory, like the `set_attribute()` method of the node itself. To
write them to the store, save the node:

``` r

d <- tempfile(fileext = ".zarr")
z <- zarr::create_zarr(d)
grp <- z$add_group("/", "sst")
lan <- zarr_convention_lan$new(grp)
lan$add_locale("eng", "CA")
fr <- lan$add_locale("fra", "CA")
lan$set_attribute("title", "Sea surface temperature")
lan$set_attribute("title", "Température de surface de la mer", fr)
grp$save()
```

When the store is opened again, a new instance reads the locales and
translations from the attributes of the node:

``` r

z2 <- zarr::open_zarr(d)
lan2 <- zarr_convention_lan$new(z2[["/sst"]])
lan2$locales()
#>   id language country script
#> 1         eng      CA   <NA>
#> 2 FR      fra      CA   <NA>
lan2$localise_attribute("title", lan2$locale_id("fra", "CA"))
#> [1] "Température de surface de la mer"
```

## Relation to ISO 19115

The convention is a direct encoding of the language localisation package
of ISO 19115-1, so that metadata can be converted to and from ISO
19115-3 XML without loss. Locales are encoded as `PT_Locale` in ISO/TR
19115-4, the JSON implementation of ISO 19115, with two additions: the
identifier `id` of a locale, which ISO 19115-3 also uses, and the
`script`, which ISO 19115 does not have but which is needed to tell
apart, for example, simplified and traditional Chinese. Each entry in
`lan:freeText` corresponds to a `PT_FreeText` element in ISO 19115-3,
and the ordinary attribute value to its `CharacterString`. The details
are in the [specification of the
convention](https://github.com/R-CF/zarr_convention_lan/blob/v1.0.0/README.md).
