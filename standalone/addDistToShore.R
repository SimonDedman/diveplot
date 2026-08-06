#' Append distance from each position to the nearest shore
#'
#' Standalone extraction of the core machinery of
#' `Blocklab-work/DistToShoreAppend.R` (step 9 of the pipeline). For each row,
#' returns the distance in kilometres from the animal's position to the nearest
#' land, read either from a precomputed distance-to-coast raster or, more
#' slowly and more precisely, measured against a coastline geometry.
#'
#' All the pipeline scaffolding (the `machine` path argument, `setwd`,
#' `readRDS`/`saveRDS`, the loadlist/savelist incremental-merge block and the
#' `AllDailies` / `savetarget` data.table update-by-reference dance, the `<<-`
#' superassignment, `stop("Success: ...")`, `options(error = beep)`, package
#' loading and unloading) has been stripped: this takes a data frame in and
#' returns the same data frame with the new column appended.
#'
#' @param df Data frame with latitude and longitude columns.
#' @param lat Character, name of the latitude column, decimal degrees. Default
#'   `"lat"`.
#' @param lon Character, name of the longitude column, decimal degrees, in the
#'   same convention as `coast`. Default `"lon"`.
#' @param coast The land reference, in either of two forms. Raster form (what
#'   the original used): a `terra::SpatRaster` or `raster::RasterLayer` whose
#'   cell values are distance to the nearest land cell, in the units given by
#'   `metresPerUnit`. Geometry form: an `sf` or `sfc` object holding coastline
#'   or landmass geometries, in which case geodesic distance to the nearest
#'   feature is computed directly.
#' @param layer Integer, which layer of a multi-layer raster to read. Default
#'   `1`. Ignored for geometry input.
#' @param metresPerUnit Numeric, divisor converting the raster's values (or the
#'   computed geodesic distances) to the output unit. Default `1000`, metres to
#'   kilometres, as in the original. Pass `1` if the raster is already in km.
#' @param crs Numeric or character CRS assumed for `df`'s coordinates, and for
#'   `coast` if it carries none. Default `4326` (WGS84 lon/lat). Geometry form
#'   only.
#' @param outCol Character, name of the column to write. Default
#'   `"DistanceToShoreKm"`.
#'
#' @return `df` with one extra column, `outCol`, numeric, kilometres to the
#'   nearest land, `0` for positions on land. Rows with a missing or impossible
#'   latitude or longitude, and positions off the edge of the raster, get `NA`.
#'   Row count and row order are unchanged.
#'
#' @section Required input columns:
#' `lat`, `lon`.
#'
#' @section Produced columns:
#' `DistanceToShoreKm`.
#'
#' @section External data required:
#' Either a distance-to-coast raster or a coastline geometry, passed as `coast`.
#' The original used `DST_NAtl_05Deg.tif`, built once and cached: the
#' `maptools::wrld_simpl` global country polygons rasterised onto a 0.5 degree
#' North Atlantic template (-100 to 40 degrees longitude, 0 to 65 degrees
#' latitude, land 1 and ocean `NA`), then passed through `raster::distance()`,
#' which returns each cell's distance in metres to the nearest non-`NA` (land)
#' cell. The commented-out build block is preserved at the top of the original
#' script; finer resolutions were tried and abandoned because `distance()` hung.
#' `maptools` is retired, so rebuild from `rnaturalearth::ne_countries()` or
#' `rnaturalearth::ne_coastline()` instead, or pass that coastline straight in
#' as the geometry form.
#'
#' @section Granularity:
#' Either. The original ran on the daily frame (`AllDailies_Lunar.Rds`), and the
#' pipeline README notes "do daily then interpolate" for this step, since the
#' geolocation the distance is measured from is itself a daily state-space-model
#' position interpolated onto the high-frequency record. Nothing stops it being
#' run on the 2-minutely record; it just repeats the same value all day.
#'
#' @details Requires geolocation to have been added upstream (the
#'   state-space-model track interpolation step of the pipeline). Latitudes
#'   outside [-90, 90] are treated as missing.
#'
#'   Raster form is a cell lookup, so distances inherit the raster's resolution:
#'   at the original's 0.5 degrees, distance is measured to the centre of the
#'   nearest land *cell*, quantised in steps of tens of kilometres, and a
#'   position anywhere in a land cell reads exactly `0`. Geometry form measures
#'   to the coastline itself and is exact, at the cost of an
#'   [sf::st_nearest_feature()] search per position; for a few hundred thousand
#'   daily rows against a simplified world coastline that is a minute or so, but
#'   it does not scale to the high-frequency record.
#'
#'   This is deliberately *not* built on [gridLookup()], unlike its neighbours
#'   [addDO2()] and [addSSH()]. Its external data is a georeferenced object that
#'   carries its own CRS, extent, and resolution, and the lookup is delegated to
#'   `terra`/`raster`/`sf` so that georeferencing is honoured rather than
#'   discarded in favour of bare axis vectors.
#'
#' @section Corrected behaviour:
#' The original decided which rows to process by sorting the whole data frame
#' descending by latitude, finding the first `NA` latitude with
#' `match(NA, df$lat) - 1`, and processing rows 1 to that. Two things go wrong.
#' If no latitude is missing, `match()` returns `NA`, and the guard
#' `if (!lastgood == 0)` then fails with "missing value where TRUE/FALSE needed":
#' a complete data frame crashes the script. And validity was decided on
#' latitude alone, so a row with a latitude but no longitude was still handed to
#' the extractor. This version selects rows with `!is.na(lat) & !is.na(lon)` and
#' never reorders the data frame, so it also drops the original's sort-and-
#' restore-by-`Index` round trip. No `legacy` argument is offered because the
#' original's behaviour in these cases was an error, not a different number.
#'
#' @examples
#' \dontrun{
#' # raster form, as the original
#' d     <- terra::rast("DST_NAtl_05Deg.tif")
#' daily <- addDistToShore(daily, coast = d)
#'
#' # geometry form, exact distance to a real coastline
#' coast <- rnaturalearth::ne_coastline(scale = "medium", returnclass = "sf")
#' daily <- addDistToShore(daily, coast = coast)
#' }
#'
#' @seealso `Blocklab-work/DistToShoreAppend.R` for the original pipeline
#'   version; [addBathymetry()] for the other seafloor-geometry covariate;
#'   [addDO2()] and [addSSH()] for the gridded-product lookups.
#' @export
addDistToShore <- function(df,
                           lat = "lat",
                           lon = "lon",
                           coast,
                           layer = 1L,
                           metresPerUnit = 1000,
                           crs = 4326,
                           outCol = "DistanceToShoreKm") {

  fnName <- "addDistToShore"
  checkCols(df, c(latitude = lat, longitude = lon), fnName)
  warnOverwrite(df, outCol, fnName)

  if (missing(coast)) {
    stop(fnName, ": `coast` is required. See the External data section of ?addDistToShore.")
  }

  y <- as.numeric(df[[lat]])
  x <- as.numeric(df[[lon]])
  y[!is.na(y) & (y > 90 | y < -90)] <- NA_real_   # impossible values, fixed upstream one day

  ok <- !is.na(x) & !is.na(y)
  dist <- rep(NA_real_, nrow(df))

  if (!any(ok)) {
    message(fnName, ": all rows are missing latitude or longitude; nothing to do.")
    df[[outCol]] <- dist
    return(df)
  }

  xy <- cbind(x[ok], y[ok])

  if (inherits(coast, "SpatRaster")) {

    needPkgs("terra", fnName)
    got <- terra::extract(coast, xy)
    got <- got[, setdiff(names(got), "ID"), drop = FALSE]   # absent for matrix input, belt and braces
    if (layer > ncol(got)) stop(fnName, ": `coast` has only ", ncol(got), " layer(s).")
    dist[ok] <- as.numeric(got[[layer]])

  } else if (inherits(coast, "BasicRaster")) {

    needPkgs("raster", fnName)
    got <- raster::extract(coast, xy)
    dist[ok] <- if (is.matrix(got)) as.numeric(got[, layer]) else as.numeric(got)

  } else if (inherits(coast, "sf") || inherits(coast, "sfc")) {

    needPkgs("sf", fnName)
    pts <- sf::st_as_sf(data.frame(.lon = x[ok], .lat = y[ok]),
                        coords = c(".lon", ".lat"), crs = crs)
    land <- sf::st_geometry(coast)
    if (is.na(sf::st_crs(land))) sf::st_crs(land) <- crs
    # nearest feature first, so st_distance is n x 1 rather than n x features
    nearest <- sf::st_nearest_feature(pts, land)
    dist[ok] <- as.numeric(sf::st_distance(pts, land[nearest], by_element = TRUE))

  } else {

    stop(fnName, ": `coast` must be a terra SpatRaster, a raster RasterLayer, ",
         "or an sf / sfc coastline geometry; got class ",
         paste(class(coast), collapse = "/"), ".")
  }

  df[[outCol]] <- dist / metresPerUnit
  df
}
