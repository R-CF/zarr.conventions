# A group with the lan convention: English (Canada) by default, translations in
# French (Canada) and Simplified Chinese at the root, in an array of objects
# and in a nested object.
lan_node <- function() {
  lan <- zarr_convention_lan$new(zarr::create_zarr()$root)
  lan$add_locale("eng", "CA")
  lan$add_locale("fra", "CA")
  lan$add_locale("zho", script = "Hans")
  lan$set_attribute("title", "Sea surface temperature")
  lan$set_attribute("title", "Température de surface de la mer", "FR")
  lan$set_attribute("title", "海表温度", "ZH")
  lan$set_attribute("contacts", list(list(role = "Distributor")))
  lan$set_attribute("contacts/1/role", "Distributeur", "FR")
  lan$set_attribute("keywords", list(theme = "Oceans", place = "Gulf"))
  lan$set_attribute("keywords/theme", "Océans", "FR")
  lan$set_attribute("units", "K")
  lan
}

# ==== Identity and registration ===============================================

test_that("lan convention has its identity", {
  lan <- zarr_convention_lan$new()
  expect_equal(lan$name, "lan")
  expect_equal(lan$uuid, "6df0d0c6-c26e-4580-94e9-7c6adff481a4")
  expect_match(lan$schema, "zarr_convention_lan/.*/schema.json$")
  expect_match(lan$spec, "zarr_convention_lan/.*/README.md$")
  expect_equal(lan$description, "Multilingual attribute values based on ISO 19115-1 PT_Locale and PT_FreeText")
  expect_null(lan$node)
})

test_that("lan is registered with zarr by this package", {
  cv <- zarr::zarr_conventions(details = TRUE)
  expect_equal(cv$owner[cv$name == "lan"], "zarr.conventions")
  expect_equal(cv$uuid[cv$name == "lan"], zarr_convention_lan$new()$uuid)
})

test_that("new() accepts a node and rejects anything else", {
  node <- zarr::create_zarr()$root
  expect_identical(zarr_convention_lan$new(node)$node, node)
  expect_error(zarr_convention_lan$new(list()), "must be a Zarr group or array")
})

test_that("methods require a node", {
  lan <- zarr_convention_lan$new()
  expect_error(lan$locales(), "no node")
  expect_error(lan$locale_id("eng"), "no node")
  expect_error(lan$add_locale("eng"), "no node")
  expect_error(lan$remove_locale("FR"), "no node")
  expect_error(lan$localise_attribute("title"), "no node")
  expect_error(lan$set_attribute("title", "x"), "no node")
  expect_error(lan$delete_attribute("title"), "no node")
})

# ==== Locales =================================================================

test_that("the first locale is the default locale and declares the convention", {
  lan <- zarr_convention_lan$new(zarr::create_zarr()$root)
  expect_equal(lan$add_locale("eng", "CA"), "")
  atts <- lan$node$attributes
  expect_equal(atts[["lan:defaultLocale"]],
               list(language = "eng", country = "CA", characterEncoding = "utf8"))
  expect_equal(atts$zarr_conventions[[1L]]$uuid, lan$uuid)
  expect_null(atts[["lan:otherLocale"]])
})

test_that("further locales are other locales with generated identifiers", {
  lan <- zarr_convention_lan$new(zarr::create_zarr()$root)
  lan$add_locale("eng")
  expect_equal(lan$add_locale("fra", "CA"), "FR")
  expect_equal(lan$add_locale("fra", "FR"), "FR-FR")
  expect_equal(lan$add_locale("zho", script = "Hans"), "ZH")
  expect_equal(lan$add_locale("haw"), "HAW")
  expect_equal(lan$node$attribute("lan:otherLocale/1"),
               list(id = "FR", language = "fra", country = "CA", characterEncoding = "utf8"))
})

test_that("generated identifiers get a number when needed", {
  lan <- zarr_convention_lan$new(zarr::create_zarr()$root)
  lan$add_locale("eng")
  lan$add_locale("fra", id = "FR-CA")
  lan$add_locale("fra", "BE", id = "FR")
  expect_equal(lan$add_locale("fra", "CA"), "FR-CA_1")
})

test_that("add_locale() uses a given identifier", {
  lan <- zarr_convention_lan$new(zarr::create_zarr()$root)
  lan$add_locale("eng")
  expect_invisible(lan$add_locale("fra", id = "francais"))
  expect_equal(lan$locale_id("fra"), "francais")
})

test_that("add_locale() normalises the codes", {
  lan <- zarr_convention_lan$new(zarr::create_zarr()$root)
  lan$add_locale("EN", "ca")
  lan$add_locale("fre", "ca")
  lan$add_locale("zh", script = "HANS")
  loc <- lan$locales()
  expect_equal(loc$language, c("eng", "fra", "zho"))
  expect_equal(loc$country, c("CA", "CA", NA))
  expect_equal(loc$script, c(NA, NA, "Hans"))
})

test_that("add_locale() validates its arguments", {
  lan <- zarr_convention_lan$new(zarr::create_zarr()$root)
  expect_error(lan$add_locale("eng", id = "EN"), "default locale does not have an `id`")
  lan$add_locale("eng")
  expect_error(lan$add_locale("english"), "two- or three-letter ISO 639 code")
  expect_error(lan$add_locale(1), "two- or three-letter ISO 639 code")
  expect_error(lan$add_locale("xx"), "Unknown ISO 639-1 language code")
  expect_error(lan$add_locale("fra", "CAN"), "two-letter ISO 3166-1 code")
  expect_error(lan$add_locale("zho", script = "Han"), "four-letter ISO 15924 code")
  expect_error(lan$add_locale("eng"), "already has this locale")
  expect_error(lan$add_locale("fra", id = "1FR"), "must start with a letter")
  expect_error(lan$add_locale("fra", id = c("A", "B")), "must start with a letter")
  lan$add_locale("fra")
  expect_error(lan$add_locale("fra", "CA", id = "FR"), "already used")
})

test_that("locales() lists the locales, the default locale first", {
  loc <- lan_node()$locales()
  expect_equal(loc$id, c("", "FR", "ZH"))
  expect_equal(loc$language, c("eng", "fra", "zho"))
})

test_that("locales() is empty when the node does not use the convention", {
  lan <- zarr_convention_lan$new(zarr::create_zarr()$root)
  expect_equal(nrow(lan$locales()), 0L)
  expect_named(lan$locales(), c("id", "language", "country", "script"))
})

test_that("locale_id() matches language, country and script exactly", {
  lan <- lan_node()
  expect_equal(lan$locale_id("eng", "CA"), "")
  expect_equal(lan$locale_id("fra", "CA"), "FR")
  expect_equal(lan$locale_id("zho", script = "Hans"), "ZH")
  expect_equal(lan$locale_id("fra"), NA_character_)
  expect_equal(lan$locale_id("fra", "FR"), NA_character_)
  expect_equal(lan$locale_id("zho"), NA_character_)
  expect_equal(lan$locale_id("zho", "CN", "Hans"), NA_character_)
})

test_that("locale_id() accepts all ISO 639 forms and any case", {
  lan <- lan_node()
  expect_equal(lan$locale_id("fr", "ca"), "FR")
  expect_equal(lan$locale_id("FRE", "CA"), "FR")
  expect_equal(lan$locale_id("chi", script = "hans"), "ZH")
})

test_that("locale_id() matches locales written with an ISO 639-2/B code", {
  lan <- zarr_convention_lan$new(zarr::create_zarr()$root)
  lan$add_locale("eng")
  lan$node$set_attribute("lan:otherLocale", list(list(id = "F", language = "fre", characterEncoding = "utf8")))
  expect_equal(lan$locale_id("fra"), "F")
})

test_that("locale_id() finds nothing when the node does not declare the convention", {
  lan <- lan_node()
  lan$node$delete_attribute("zarr_conventions")
  expect_equal(lan$locale_id("eng", "CA"), NA_character_)
})

test_that("a node declaring the convention by schema_url only is recognised", {
  lan <- lan_node()
  lan$node$set_attribute("zarr_conventions", list(list(schema_url = lan$schema)))
  expect_equal(lan$locale_id("fra", "CA"), "FR")
  expect_equal(lan$localise_attribute("title", "FR"), "Température de surface de la mer")
})

test_that("remove_locale() removes the locale and its translations everywhere", {
  lan <- lan_node()
  expect_invisible(lan$remove_locale("FR"))
  expect_equal(lan$locales()$id, c("", "ZH"))
  expect_equal(lan$locale_id("fra", "CA"), NA_character_)
  expect_equal(lan$node$attribute("lan:freeText"), list(title = list(ZH = "海表温度")))
  expect_null(lan$node$attribute("keywords/lan:freeText"))
  expect_null(lan$node$attribute("contacts/1/lan:freeText"))
  expect_equal(lan$localise_attribute("title", "ZH"), "海表温度")
})

test_that("remove_locale() of the last other locale leaves only the default locale", {
  lan <- lan_node()
  lan$remove_locale("ZH")
  lan$remove_locale("FR")
  atts <- lan$node$attributes
  expect_null(atts[["lan:otherLocale"]])
  expect_null(atts[["lan:freeText"]])
  expect_equal(lan$locales()$id, "")
  expect_equal(lan$localise_attribute("title"), "Sea surface temperature")
})

test_that("remove_locale() keeps the identifiers of the other locales", {
  lan <- lan_node()
  lan$remove_locale("FR")
  expect_equal(lan$add_locale("fra", "CA"), "FR")
  expect_equal(lan$locale_id("zho", script = "Hans"), "ZH")
})

test_that("remove_locale() refuses the default locale and unknown locales", {
  lan <- lan_node()
  expect_error(lan$remove_locale(""), "default locale cannot be removed")
  expect_error(lan$remove_locale("DE"), "not a locale of the node")
  expect_error(lan$remove_locale(NA_character_), "must be a locale identifier")
  expect_equal(lan$locales()$id, c("", "FR", "ZH"))
})

# ==== Reading =================================================================

test_that("localise_attribute() returns the ordinary value in the default locale", {
  lan <- lan_node()
  expect_equal(lan$localise_attribute("title"), "Sea surface temperature")
  expect_equal(lan$localise_attribute("title", ""), "Sea surface temperature")
})

test_that("localise_attribute() returns translations of root attributes", {
  lan <- lan_node()
  expect_equal(lan$localise_attribute("title", "FR"), "Température de surface de la mer")
  expect_equal(lan$localise_attribute("title", "ZH"), "海表温度")
})

test_that("localise_attribute() returns translations of nested attributes", {
  lan <- lan_node()
  expect_equal(lan$localise_attribute("contacts/1/role", "FR"), "Distributeur")
  expect_equal(lan$localise_attribute("keywords/theme", "FR"), "Océans")
  expect_equal(lan$localise_attribute("/keywords/theme/", "FR"), "Océans")
})

test_that("localise_attribute() works with several locales side by side", {
  lan <- lan_node()
  ids <- lan$locales()$id
  expect_equal(vapply(ids, function(id) lan$localise_attribute("title", id), character(1L), USE.NAMES = FALSE),
               c("Sea surface temperature", "Température de surface de la mer", "海表温度"))
})

test_that("localise_attribute() falls back to the ordinary value of untranslated attributes", {
  lan <- lan_node()
  expect_equal(lan$localise_attribute("keywords/place", "FR"), "Gulf")
  expect_equal(lan$localise_attribute("units", "FR"), "K")
  expect_equal(lan$localise_attribute("keywords/theme", "ZH"), "Oceans")
})

test_that("localise_attribute() returns non-string and missing attributes as they are", {
  lan <- lan_node()
  expect_type(lan$localise_attribute("keywords", "FR"), "list")
  expect_null(lan$localise_attribute("nothing", "FR"))
})

test_that("localise_attribute() reads the default locale of a node without the convention", {
  node <- zarr::create_zarr()$root
  node$set_attribute("title", "Sea")
  expect_equal(zarr_convention_lan$new(node)$localise_attribute("title"), "Sea")
})

test_that("localise_attribute() validates its arguments", {
  lan <- lan_node()
  expect_error(lan$localise_attribute(1), "must be a character string")
  expect_error(lan$localise_attribute(c("a", "b")), "must be a character string")
  expect_error(lan$localise_attribute("/"), "must name an attribute")
  expect_error(lan$localise_attribute("lan:freeText"), "properties of a convention")
  expect_error(lan$localise_attribute("zarr_conventions/1/name"), "properties of a convention")
  expect_error(lan$localise_attribute("title", "DE"), 'Locale "DE" is not a locale of the node')
  expect_error(lan$localise_attribute("title", NA_character_), "must be a locale identifier")
  expect_error(lan$localise_attribute("title", NULL), "must be a locale identifier")
})

# ==== Writing =================================================================

test_that("set_attribute() writes translations next to the attribute", {
  lan <- lan_node()
  atts <- lan$node$attributes
  expect_equal(atts[["lan:freeText"]]$title,
               list(FR = "Température de surface de la mer", ZH = "海表温度"))
  expect_equal(atts$keywords[["lan:freeText"]], list(theme = list(FR = "Océans")))
  expect_equal(atts$contacts[[1L]][["lan:freeText"]], list(role = list(FR = "Distributeur")))
})

test_that("set_attribute() replaces an existing translation", {
  lan <- lan_node()
  expect_invisible(lan$set_attribute("title", "Température de la mer", "FR"))
  expect_equal(lan$localise_attribute("title", "FR"), "Température de la mer")
})

test_that("set_attribute() writes ordinary values of any type without translations", {
  lan <- lan_node()
  lan$set_attribute("valid_range", c(270, 310))
  expect_equal(lan$localise_attribute("valid_range", "FR"), c(270, 310))
})

test_that("set_attribute() keeps translations when the ordinary value changes", {
  lan <- lan_node()
  lan$set_attribute("title", "SST")
  expect_equal(lan$localise_attribute("title", "FR"), "Température de surface de la mer")
})

test_that("set_attribute() refuses a non-string value for a translated attribute", {
  lan <- lan_node()
  expect_error(lan$set_attribute("title", 1), "does not fit the translations")
  expect_error(lan$set_attribute("title", c("a", "b")), "does not fit the translations")
  expect_equal(lan$localise_attribute("title"), "Sea surface temperature")
})

test_that("set_attribute() requires a string in the default locale for a translation", {
  lan <- lan_node()
  expect_error(lan$set_attribute("summary", "Résumé", "FR"), "can be translated")
  lan$set_attribute("valid_range", c(270, 310))
  expect_error(lan$set_attribute("valid_range", c("a", "b"), "FR"), "Only string elements")
  expect_error(lan$set_attribute("valid_range/1", "a", "FR"), "Only string elements")
})

test_that("set_attribute() validates translations", {
  lan <- lan_node()
  expect_error(lan$set_attribute("title", "", "FR"), "single non-empty string")
  expect_error(lan$set_attribute("title", NA_character_, "FR"), "single non-empty string")
  expect_error(lan$set_attribute("title", c("a", "b"), "FR"), "single non-empty string")
  expect_error(lan$set_attribute("title", "Titel", "DE"), "not a locale of the node")
  expect_error(lan$set_attribute("lan:defaultLocale", list(language = "fra")), "properties of a convention")
})

test_that("delete_attribute() deletes a translation and empty containers", {
  lan <- lan_node()
  expect_invisible(lan$delete_attribute("keywords/theme", "FR"))
  expect_null(lan$node$attribute("keywords/lan:freeText"))
  expect_equal(lan$localise_attribute("keywords/theme", "FR"), "Oceans")
  lan$delete_attribute("title", "ZH")
  expect_equal(lan$node$attribute("lan:freeText/title"), list(FR = "Température de surface de la mer"))
})

test_that("delete_attribute() in the default locale deletes the attribute with its translations", {
  lan <- lan_node()
  lan$delete_attribute("title")
  expect_null(lan$node$attribute("title"))
  expect_null(lan$node$attribute("lan:freeText"))
  lan$delete_attribute("contacts/1/role")
  expect_null(lan$node$attribute("contacts/1/role"))
  expect_null(lan$node$attribute("contacts/1/lan:freeText"))
})

test_that("delete_attribute() keeps translations of other attributes", {
  lan <- lan_node()
  lan$set_attribute("units", "kelvin", "FR")
  lan$delete_attribute("title")
  expect_equal(lan$localise_attribute("units", "FR"), "kelvin")
})

test_that("delete_attribute() deletes array elements and ignores absent attributes", {
  lan <- lan_node()
  lan$set_attribute("tags", list("sst", "ocean"))
  lan$delete_attribute("tags/1")
  expect_equal(lan$node$attribute("tags"), list("ocean"))
  expect_no_error(lan$delete_attribute("nothing"))
  expect_no_error(lan$delete_attribute("units", "FR"))
})

test_that("delete_attribute() validates its arguments", {
  lan <- lan_node()
  expect_error(lan$delete_attribute("lan:freeText"), "properties of a convention")
  expect_error(lan$delete_attribute("title", "DE"), "not a locale of the node")
})

# ==== Array-valued attributes =================================================

# A group with translated array attributes: a string array translated in French
# (CA) and Spanish, and a mixed array with a string, a number and an object
# with its own translations.
arr_node <- function(node = zarr::create_zarr()$root) {
  lan <- zarr_convention_lan$new(node)
  lan$add_locale("eng", "CA")
  lan$add_locale("fra", "CA")
  lan$add_locale("spa")
  lan$set_attribute("keywords", c("sea surface temperature", "satellite", "Gulf of St. Lawrence"))
  lan$set_attribute("keywords", c("température de surface de la mer", NA, "golfe du Saint-Laurent"), "FR")
  lan$set_attribute("keywords/1", "temperatura de la superficie del mar", "ES")
  lan$set_attribute("notes", list("Provisional data.", 42L, list(text = "Calibrated.")))
  lan$set_attribute("notes/1", "Données provisoires.", "FR")
  lan$set_attribute("notes/3/text", "Étalonné.", "FR")
  lan
}

kw_en <- c("sea surface temperature", "satellite", "Gulf of St. Lawrence")
kw_fr <- c("température de surface de la mer", "satellite", "golfe du Saint-Laurent")

test_that("array translations are stored element by element", {
  ft <- arr_node()$node$attribute("lan:freeText")
  expect_equal(ft$keywords, list(list(FR = "température de surface de la mer",
                                      ES = "temperatura de la superficie del mar"),
                                 NULL,
                                 list(FR = "golfe du Saint-Laurent")))
  expect_equal(ft$notes, list(list(FR = "Données provisoires."), NULL, NULL))
})

test_that("an object in an array has its own translations", {
  lan <- arr_node()
  expect_equal(lan$node$attribute("notes/3/lan:freeText"), list(text = list(FR = "Étalonné.")))
  expect_equal(lan$localise_attribute("notes/3/text", "FR"), "Étalonné.")
})

test_that("localise_attribute() localises an array element by element", {
  lan <- arr_node()
  expect_equal(lan$localise_attribute("keywords", "FR"), kw_fr)
  expect_equal(lan$localise_attribute("keywords", "ES"),
               c("temperatura de la superficie del mar", "satellite", "Gulf of St. Lawrence"))
  expect_equal(lan$localise_attribute("keywords"), kw_en)
})

test_that("localise_attribute() localises a mixed array only in its strings", {
  lan <- arr_node()
  notes <- lan$localise_attribute("notes", "FR")
  expect_equal(notes[1:2], list("Données provisoires.", 42L))
  expect_equal(notes[[3]]$text, "Calibrated.")
})

test_that("localise_attribute() localises a single array element", {
  lan <- arr_node()
  expect_equal(lan$localise_attribute("keywords/1", "FR"), "température de surface de la mer")
  expect_equal(lan$localise_attribute("keywords/2", "FR"), "satellite")
  expect_equal(lan$localise_attribute("keywords/3", "ES"), "Gulf of St. Lawrence")
  expect_equal(lan$localise_attribute("notes/2", "FR"), 42L)
})

test_that("a whole-array translation with NA removes translations in that locale only", {
  lan <- arr_node()
  lan$set_attribute("keywords", c(NA, NA, "golfe du Saint-Laurent"), "FR")
  expect_equal(lan$localise_attribute("keywords", "FR"),
               c("sea surface temperature", "satellite", "golfe du Saint-Laurent"))
  expect_equal(lan$localise_attribute("keywords/1", "ES"), "temperatura de la superficie del mar")
})

test_that("a whole-array translation without any string removes the translations", {
  lan <- arr_node()
  lan$set_attribute("notes", list(NULL, NULL, NULL), "FR")
  expect_null(lan$node$attribute("lan:freeText/notes"))
  expect_equal(lan$localise_attribute("notes/3/text", "FR"), "Étalonné.")
})

test_that("set_attribute() validates array translations", {
  lan <- arr_node()
  expect_error(lan$set_attribute("keywords", c("a", "b"), "FR"), "same length as the array")
  expect_error(lan$set_attribute("keywords", list(a = "x", b = "y", c = "z"), "FR"), "same length as the array")
  expect_error(lan$set_attribute("keywords", c("a", "", NA), "FR"), "single non-empty string")
  expect_error(lan$set_attribute("notes", list(NULL, "quarante-deux", NULL), "FR"), "Only string elements")
  expect_error(lan$set_attribute("notes/2", "quarante-deux", "FR"), "Only string elements")
  expect_error(lan$set_attribute("keywords/2", 1, "FR"), "single non-empty string")
  expect_equal(lan$localise_attribute("keywords", "FR"), kw_fr)
})

test_that("set_attribute() refuses translations that do not match the array", {
  lan <- arr_node()
  lan$node$set_attribute("keywords", c("a", "b"))
  expect_error(lan$set_attribute("keywords/1", "x", "FR"), "do not match its elements")
})

test_that("set_attribute() in the default locale must fit the array translations", {
  lan <- arr_node()
  expect_error(lan$set_attribute("keywords", c("a", "b")), "does not fit the translations")
  expect_error(lan$set_attribute("keywords", c("a", "b", NA)), "does not fit the translations")
  expect_error(lan$set_attribute("keywords/1", 5), "does not fit the translations")
  lan$set_attribute("keywords", c("SST", "satellite", "Gulf"))
  expect_equal(lan$localise_attribute("keywords", "FR"), kw_fr)
  lan$set_attribute("keywords/2", "orbit")
  expect_equal(lan$localise_attribute("keywords/2", "FR"), "orbit")
})

test_that("delete_attribute() deletes the translation of an element in a locale", {
  lan <- arr_node()
  lan$delete_attribute("keywords/1", "FR")
  expect_equal(lan$localise_attribute("keywords/1", "FR"), "sea surface temperature")
  expect_equal(lan$localise_attribute("keywords/1", "ES"), "temperatura de la superficie del mar")
  expect_no_error(lan$delete_attribute("keywords/2", "FR"))
})

test_that("delete_attribute() deletes the translations of all elements in a locale", {
  lan <- arr_node()
  lan$delete_attribute("keywords", "FR")
  expect_equal(lan$localise_attribute("keywords", "FR"), kw_en)
  expect_equal(lan$node$attribute("lan:freeText/keywords"),
               list(list(ES = "temperatura de la superficie del mar"), NULL, NULL))
  lan$delete_attribute("keywords", "ES")
  expect_null(lan$node$attribute("lan:freeText/keywords"))
})

test_that("delete_attribute() of an element keeps the other translations aligned", {
  lan <- arr_node()
  lan$delete_attribute("keywords/2")
  expect_equal(lan$node$attribute("keywords"), c("sea surface temperature", "Gulf of St. Lawrence"))
  expect_equal(lan$localise_attribute("keywords", "FR"),
               c("température de surface de la mer", "golfe du Saint-Laurent"))
  lan$delete_attribute("keywords/1")
  expect_equal(lan$node$attribute("keywords"), I("Gulf of St. Lawrence"))
  expect_equal(lan$localise_attribute("keywords", "FR"), I("golfe du Saint-Laurent"))
  lan$delete_attribute("keywords/1")
  expect_null(lan$node$attribute("lan:freeText/keywords"))
  expect_no_error(lan$delete_attribute("keywords/5"))
})

test_that("delete_attribute() of an untranslated array element", {
  lan <- arr_node()
  lan$set_attribute("tags", list("sst", "ocean"))
  lan$delete_attribute("tags/1")
  expect_equal(lan$node$attribute("tags"), list("ocean"))
})

test_that("delete_attribute() of an array deletes its translations", {
  lan <- arr_node()
  lan$delete_attribute("keywords")
  expect_null(lan$node$attribute("keywords"))
  expect_null(lan$node$attribute("lan:freeText/keywords"))
  expect_equal(lan$localise_attribute("notes/1", "FR"), "Données provisoires.")
})

test_that("remove_locale() removes translations of array elements", {
  lan <- arr_node()
  lan$remove_locale("FR")
  expect_equal(lan$node$attribute("lan:freeText"),
               list(keywords = list(list(ES = "temperatura de la superficie del mar"), NULL, NULL)))
  expect_null(lan$node$attribute("notes/3/lan:freeText"))
})

test_that("a one-element array is translated as an array", {
  lan <- arr_node()
  lan$set_attribute("platform", list("satellite"))
  lan$set_attribute("platform", "satellite", "FR")
  expect_equal(lan$node$attribute("lan:freeText/platform"), list(list(FR = "satellite")))
  lan$set_attribute("platform", list("Aqua"))
  lan$set_attribute("platform", "Aqua (satellite)", "FR")
  expect_equal(lan$localise_attribute("platform", "FR"), list("Aqua (satellite)"))
  lan$set_attribute("sensor", I("MODIS"))
  lan$set_attribute("sensor", "MODIS (capteur)", "FR")
  expect_equal(lan$node$attribute("lan:freeText/sensor"), list(list(FR = "MODIS (capteur)")))
})

test_that("array translations survive writing to and reading from a store", {
  fn <- tempfile(fileext = ".zarr")
  on.exit(unlink(fn, recursive = TRUE))
  z <- zarr::create_zarr(fn)
  lan <- arr_node(z$root)
  lan$set_attribute("platform", list("satellite"))
  lan$set_attribute("platform", "satellite", "FR")
  z$root$save()

  lan2 <- zarr_convention_lan$new(zarr::open_zarr(fn)$root)
  expect_equal(lan2$localise_attribute("keywords", "FR"), kw_fr)
  expect_equal(lan2$localise_attribute("notes", "FR")[1:2], list("Données provisoires.", 42L))
  # zarr reads an array with one element marked with I()
  expect_equal(lan2$localise_attribute("platform", "FR"), I("satellite"))
  expect_equal(lan2$localise_attribute("platform/1", "FR"), "satellite")
})

test_that("deleting the last element translation removes the array translations", {
  lan <- arr_node()
  lan$delete_attribute("notes/1", "FR")
  expect_null(lan$node$attribute("lan:freeText/notes"))
})

test_that("paths that cannot be translated", {
  lan <- arr_node()
  lan$set_attribute("title", "Sea surface temperature")
  expect_error(lan$set_attribute("title/1", "x", "FR"), "can be translated")
  expect_error(lan$set_attribute("keywords/1/x", "x", "FR"), "can be translated")
  expect_equal(lan$localise_attribute("title/1", "FR"), "Sea surface temperature")
  expect_no_error(lan$delete_attribute("title/1", "FR"))
  lan$set_attribute("tags", c("a", "b"))
  lan$delete_attribute("tags/x")
  expect_equal(lan$node$attribute("tags"), c("a", "b"))
})

test_that("an array whose translations do not match is returned as it is", {
  lan <- arr_node()
  lan$node$set_attribute("keywords", c("a", "b"))
  expect_equal(lan$localise_attribute("keywords", "FR"), c("a", "b"))
})
