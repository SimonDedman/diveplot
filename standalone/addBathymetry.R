#' Append seafloor depth and shelf flag from a bathymetry grid
#'
#' Standalone extraction of the core machinery of `R/NAtlanticBathy.R`. For each
#' row, looks up the nearest cell of a gridded bathymetry product (GEBCO in the
#' original pipeline) and returns the seafloor depth beneath the animal.
#'
#' All the pipeline scaffolding (machine paths, `setwd`, `readRDS`/`saveRDS`,
#' the loadlist/savelist incremental-merge block, parallel cluster setup, beeps)
#' has been stripped: this takes a data frame in and returns the same data frame
#' with the new columns appended.
#'
#' @param df Data frame with latitude and longitude columns.
#' @param lat Character, name of the latitude column, decimal degrees. Default
#'   `"lat"`.
#' @param lon Character, name of the longitude column, decimal degrees, same
#'   convention as `bathyLon` (i.e. -180/180 for GEBCO). Default `"lon"`.
#' @param z Numeric matrix of elevations, rows indexed by longitude and columns
#'   by latitude, as produced by `ncdf4::ncvar_get()` on a GEBCO NetCDF.
#'   Elevations are negative below sea level (the GEBCO convention).
#' @param bathyLon Numeric vector, the longitude values of `nrow(z)`, ascending.
#' @param bathyLat Numeric vector, the latitude values of `ncol(z)`, ascending.
#' @param shelfDepth Numeric, depth in metres at or shallower than which a
#'   location counts as continental shelf. Default `130`.
#' @param zeroLand Logical. Satellite geolocation error can put a fish on land,
#'   where the grid correctly reports a positive elevation (a mountain). `TRUE`
#'   (default) sets those to `0` m rather than dropping them, matching the
#'   original; `FALSE` leaves them as negative ocean depths.
#' @param outCols Character vector of length 2, names of the columns to write.
#'   Default `c("OceanDepth", "Shelf")`.
#'
#' @return `df` with two extra columns: `OceanDepth` (numeric, metres
#'   positive-down, so larger = deeper, matching the animal's own depth column)
#'   and `Shelf` (logical). Rows with `NA` or out-of-range latitude/longitude
#'   get `NA`. Row order is unchanged.
#'
#' @section Required input columns:
#' `lat`, `lon`.
#'
#' @section Produced columns:
#' `OceanDepth`, `Shelf`.
#'
#' @section External data required:
#' A gridded bathymetry product covering the track. The original used GEBCO
#' 2019 subset to the North Atlantic (-98 to 36 degrees longitude, 8 to 65
#' degrees latitude), saved as three `.Rds` objects (`GEBCO_z.Rds`, `lon.Rds`,
#' `lat.Rds`). Newer GEBCO releases are at
#' <https://www.gebco.net/data_and_products/gridded_bathymetry_data/>.
#'
#' @details Requires geolocation to have been added upstream (the
#'   state-space-model track interpolation step of the pipeline). Latitudes
#'   outside [-90, 90] are treated as missing.
#'
#'   The original looked each row up with `pbapply(..., 1, getz)`, one
#'   `which.min(abs(grid - value))` call per row, which is slow for millions of
#'   rows. This version does the same nearest-cell lookup vectorised over the
#'   whole column via [findInterval()], which needs no parallel cluster.
#'
#' @examples
#' \dontrun{
#' z        <- readRDS("GEBCO_z.Rds")
#' bathyLon <- readRDS("lon.Rds")
#' bathyLat <- readRDS("lat.Rds")
#' daily <- addBathymetry(daily, z = z, bathyLon = bathyLon, bathyLat = bathyLat)
#' }
#'
#' @seealso `R/NAtlanticBathy.R` for the original pipeline version.
#' @export
addBathymetry <- function(df,
                          lat = "lat",
                          lon = "lon",
                          z,
                          bathyLon,
                          bathyLat,
                          shelfDepth = 130,
                          zeroLand = TRUE,
                          outCols = c("OceanDepth", "Shelf")) {

  fnName <- "addBathymetry"
  checkCols(df, c(latitude = lat, longitude = lon), fnName)
  warnOverwrite(df, outCols, fnName)

  if (missing(z) || missing(bathyLon) || missing(bathyLat)) {
    stop(fnName, ": `z`, `bathyLon` and `bathyLat` are all required. ",
         "See the External data section of ?addBathymetry.")
  }
  if (!is.matrix(z)) stop(fnName, ": `z` must be a matrix.")
  if (nrow(z) != length(bathyLon) || ncol(z) != length(bathyLat)) {
    stop(fnName, ": dim(z) = ", nrow(z), "x", ncol(z),
         " does not match length(bathyLon) = ", length(bathyLon),
         " and length(bathyLat) = ", length(bathyLat), ".")
  }

  y <- as.numeric(df[[lat]])
  x <- as.numeric(df[[lon]])
  y[!is.na(y) & (y > 90 | y < -90)] <- NA_real_   # impossible values, fixed upstream one day

  ok <- !is.na(x) & !is.na(y)
  oceanDepth <- rep(NA_real_, nrow(df))

  if (any(ok)) {
    zi <- z[cbind(nearestIndex(x[ok], bathyLon),
                  nearestIndex(y[ok], bathyLat))]
    # invert: GEBCO elevations are negative below sea level, but we want deeper =
    # larger positive, to match the animal's own depth column
    oceanDepth[ok] <- -zi
  }

  if (zeroLand) oceanDepth[!is.na(oceanDepth) & oceanDepth < 0] <- 0

  df[[outCols[1]]] <- oceanDepth
  df[[outCols[2]]] <- oceanDepth <= shelfDepth
  df
}


#' Index of the nearest value in an ascending grid
#'
#' Vectorised equivalent of `which.min(abs(grid - x))` for a sorted `grid`.
#'
#' @param x Numeric vector of query values.
#' @param grid Numeric vector, ascending.
#'
#' @return Integer vector of indices into `grid`, same length as `x`.
#' @keywords internal
nearestIndex <- function(x, grid) {
  n <- length(grid)
  lo <- findInterval(x, grid, all.inside = TRUE)   # clamps to [1, n - 1]
  hi <- lo + 1L
  ifelse(abs(x - grid[lo]) <= abs(grid[hi] - x), lo, hi)
}
