# Create a Zarr table from a Zarr group

This function creates an instance of `zarr_table`, with which a Zarr
group encoded with the `table` convention can be accessed and
manipulated.

## Usage

``` r
ztable(node)
```

## Arguments

- node:

  An instance of `zarr_group` on which the `table` convention is
  declared.

## Value

An instance of `zarr_table`

## Examples

``` r
z <- zarr::create_zarr()
grp <- z$add_group("/", "my_table")
tbl <- ztable(grp)
tbl$add_column("id", sprintf("S%02d", 1:10))
tbl$add_column("elevation", c(12, 340, 127, 1250, 85, 610, 2210, 45, 632, 930))
tbl
#> # Zarr table /my_table: 10 rows x 2 columns
#> # Claimed by this R session
#>    id       elevation
#>    <string> <float64>
#>  1 S01             12
#>  2 S02            340
#>  3 S03            127
#>  4 S04           1250
#>  5 S05             85
#>  6 S06            610
#>  7 S07           2210
#>  8 S08             45
#>  9 S09            632
#> 10 S10            930
```
