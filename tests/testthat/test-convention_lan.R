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
  expect_error(lan$set_attribute("title", 1), "must have a single string value")
  expect_error(lan$set_attribute("title", c("a", "b")), "must have a single string value")
  expect_equal(lan$localise_attribute("title"), "Sea surface temperature")
})

test_that("set_attribute() requires a string in the default locale for a translation", {
  lan <- lan_node()
  expect_error(lan$set_attribute("summary", "Résumé", "FR"), "can be translated")
  lan$set_attribute("valid_range", c(270, 310))
  expect_error(lan$set_attribute("valid_range", "x", "FR"), "can be translated")
})

test_that("set_attribute() refuses translations of array elements", {
  lan <- lan_node()
  lan$set_attribute("tags", c("sst", "ocean"))
  expect_error(lan$set_attribute("tags/1", "tsm", "FR"), "can be translated")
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
