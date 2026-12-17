
# zarr.conventions

<!-- badges: start -->
[![R-CMD-check](https://github.com/R-CF/zarr.conventions/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/R-CF/zarr.conventions/actions/workflows/R-CMD-check.yaml)
[![Codecov test coverage](https://codecov.io/gh/R-CF/zarr.conventions/graph/badge.svg)](https://app.codecov.io/gh/R-CF/zarr.conventions)
<!-- badges: end -->

The `zarr.conventions` package is a collection of Zarr conventions to enrich the description and meaning of Zarr groups and arrays. It builds on the `zarr` package. The Zarr conventions included in this package are those that do not belong to a domain, such as GeoZarr (whose conventions are available through the `geozarr` package), and which tend to have a broader application.

The following conventions are included in this package:

| Convention | Description |
| ----- | ----------------------------------------------------------- |
| [lan](https://github.com/R-CF/zarr_convention_lan) | This convention lets a Zarr node carry its natural-language attribute values in several languages. It encodes the language localisation package of the ISO 19115-1 conceptual model, specifically the classes `PT_Locale` and `PT_FreeText`. |
| [table](https://github.com/R-CF/zarr_convention_table) | Create and open column-based tables, optionally with geometric columns. |

## Installation

You can install the development version of zarr.conventions from [GitHub](https://github.com/) with:

``` r
# install.packages("pak")
pak::pak("R-CF/zarr.conventions")
```
