#' Load the Bundled Crete Virtual Flora Environmental and Relief Rasters
#'
#' Convenience loader for the synthetic 1 km environmental predictors
#' (`crete_env_current.tif`), four 1 km future climate scenarios
#' (`crete_env_future.tif` combined with the four static topographic, edaphic,
#' and accessibility layers), and optionally the 250 m Copernicus DEM GLO-90
#' elevation surface (`crete_relief.tif`) shipped inside `esmverse`.
#'
#' All biological occurrences, climate projections, and reserves in the Crete
#' Virtual Flora are simulated for reproducible teaching examples. The coastline
#' follows the DEM land mask. The 250 m relief and the
#' elevation-derived layers in the 1 km environmental grids use modified
#' Copernicus data. For the licence link and Article 6(e) conditions, see
#' `system.file("COPYRIGHTS", package = "esmverse")`.
#'
#' produced using Copernicus WorldDEM™-90 © DLR e.V. 2010-2014 and © Airbus Defence and Space GmbH 2014-2018 provided under COPERNICUS by the European Union and ESA; all rights reserved.
#'
#' The organisations in charge of the Copernicus programme by law or by delegation do not incur any liability for any use of the Copernicus WorldDEM™-90.
#'
#' GPL-3 covers the package code. The Copernicus licence governs the elevation data and their derivatives. If you grant others the right to distribute the original or modified data or communicate them to the public, you must bind them to Article 6(a)–(d), including the applicable source and liability notices and the prohibition on implying official endorsement.
#'
#' @param include_relief Logical; if `TRUE` (default), includes `$relief`, the
#'   single-layer 250 m `terra::SpatRaster` (`elevation`, EPSG:2100) suitable
#'   for `fastrelief::biodiv_relief()`. Set to `FALSE` to load only the 1 km
#'   environmental rasters.
#'
#' @return A named `list` containing:
#' \describe{
#'   \item{`current`}{An 8-layer 1 km `terra::SpatRaster` (EPSG:2100) with
#'     layers `temp`, `temp_warm`, `prec`, `aridity`, `slope`, `northness`,
#'     `soil_ph`, and `dist_road`.}
#'   \item{`scenarios`}{A named `list` of four complete 8-layer 1 km
#'     `terra::SpatRaster` objects (`gcm1_ssp245`, `gcm2_ssp245`,
#'     `gcm1_ssp585`, `gcm2_ssp585`), each pairing the four projected climate
#'     layers with the four static layers from `current` in identical layer
#'     order.}
#'   \item{`relief`}{Included when `include_relief = TRUE`: a single-layer
#'     250 m `terra::SpatRaster` (`elevation`, EPSG:2100; sea cells are `NA`).}
#' }
#'
#' @examples
#' if (requireNamespace("terra", quietly = TRUE)) {
#'   env <- crete_load_env(include_relief = TRUE)
#'   names(env$current)
#'   names(env$scenarios)
#'   terra::res(env$relief)
#' }
#' @export
crete_load_env <- function(include_relief = TRUE) {
  if (!is.logical(include_relief) || length(include_relief) != 1L || is.na(include_relief)) {
    stop("`include_relief` must be a single logical value (`TRUE` or `FALSE`).", call. = FALSE)
  }
  if (!requireNamespace("terra", quietly = TRUE)) {
    stop("Package 'terra' is required to load the Crete Virtual Flora rasters.", call. = FALSE)
  }

  cur_path <- system.file("extdata", "crete_env_current.tif", package = "esmverse")
  fut_path <- system.file("extdata", "crete_env_future.tif", package = "esmverse")
  if (!nzchar(cur_path) || !file.exists(cur_path) || !nzchar(fut_path) || !file.exists(fut_path)) {
    stop("Bundled Crete Virtual Flora GeoTIFF files were not found in 'esmverse'.", call. = FALSE)
  }

  r_cur <- terra::rast(cur_path)
  r_fut <- terra::rast(fut_path)

  clim_vars <- c("temp", "temp_warm", "prec", "aridity")
  static_vars <- setdiff(names(r_cur), clim_vars)
  r_static <- r_cur[[static_vars]]

  scen_names <- c("gcm1_ssp245", "gcm2_ssp245", "gcm1_ssp585", "gcm2_ssp585")
  scenarios <- lapply(scen_names, function(sc) {
    prefixed <- paste0(sc, "__", clim_vars)
    r_clim <- r_fut[[prefixed]]
    names(r_clim) <- clim_vars
    r_full <- c(r_clim, r_static)
    r_full[[names(r_cur)]]
  })
  names(scenarios) <- scen_names

  out <- list(
    current = r_cur,
    scenarios = scenarios
  )

  if (isTRUE(include_relief)) {
    rel_path <- system.file("extdata", "crete_relief.tif", package = "esmverse")
    if (!nzchar(rel_path) || !file.exists(rel_path)) {
      stop("Bundled Crete relief GeoTIFF ('crete_relief.tif') was not found in 'esmverse'.", call. = FALSE)
    }
    out$relief <- terra::rast(rel_path)
  }

  out
}
