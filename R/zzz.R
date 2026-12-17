#nocov start
.onLoad <- function(libname, pkgname) {
  # Register the conventions of this package with zarr
  zarr::zarr_register_conventions('zarr.conventions', list(zarr_convention_lan$new(), zarr_table$new()))
}

.onUnload <- function(libpath) {
  zarr::zarr_unregister_conventions('zarr.conventions')
}
#nocov end
