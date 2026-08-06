#' Append dissolved oxygen from a World Ocean Atlas climatology
#'
#' Standalone extraction of the core machinery of `Blocklab-work/DO2Append.R`
#' (step 10 of the pipeline). For each row, snaps the animal's month, latitude,
#' longitude, and depth to the nearest cell of a gridded dissolved-oxygen
#' climatology and returns the oxygen concentration there.
#'
#' All the pipeline scaffolding (machine paths, `setwd`, the WOA download and
#' unzip block, `readRDS`/`saveRDS`, the per-fish file loop, the
#' loadlist/savelist incremental-merge block, the `makeCluster`/`parSapply`
#' depth-binning cluster, `gc()`, beeps, package loading and unloading) has been
#' stripped: this takes a data frame in and returns the same data frame with the
#' new column appended.
#'
#' @param df Data frame with date, position, and (optionally) depth columns.
#' @param date Character, name of the date or date-time column, used only to
#'   derive the month. `Date`, `POSIXct`, and parseable character are all
#'   accepted, as is a numeric column already holding months 1-12. Default
#'   `"DateTimeUTCmin5"`; pass `"Date"` for a daily frame.
#' @param lat Character, name of the latitude column, decimal degrees. Default
#'   `"lat"`.
#' @param lon Character, name of the longitude column, decimal degrees, in the
#'   same convention as the product's longitudes (-180/180 for the North
#'   Atlantic WOA subset the original used). Default `"lon"`.
#' @param depth Character, name of the animal's depth column, metres
#'   positive-down. Default `"Depth.m."`. Pass `NULL` for a daily frame with no
#'   depth of interest, in which case every row is looked up at `surfaceDepth`.
#' @param do2 Long-format data frame of the oxygen climatology: one row per
#'   month / latitude / longitude / depth-bin combination, with the
#'   concentration in its own column. See the External data section.
#' @param do2Month,do2Lat,do2Lon,do2Depth,do2Value Character, the column names
#'   of `do2`. Defaults `"Month"`, `"Latitude"`, `"Longitude"`, `"depbin"`, and
#'   `"DO2"`, matching the original's pivoted WOA table.
#' @param surfaceDepth Numeric, the depth in metres looked up when `depth` is
#'   `NULL`. Default `0`.
#' @param maxGridDist Numeric, the furthest in degrees a position may be from
#'   the nearest grid node and still be given that node's value. `NULL`
#'   (default) means half a grid cell, so positions outside the product's extent
#'   return `NA` rather than being pinned to the edge. Pass `Inf` to clamp to
#'   the edge instead. Depth is always clamped, since a dive can legitimately go
#'   below the product's deepest bin.
#' @param outCol Character, name of the column to write. Default `"DO2"`.
#' @param legacyFloorLatLon Logical. `FALSE` (default) snaps latitude and
#'   longitude to the nearest grid node. `TRUE` reproduces the original's
#'   [findInterval()] behaviour, which snapped to the node at or below the
#'   position. See "Corrected behaviour" below.
#'
#' @return `df` with one extra column, `outCol`, numeric, in the units of the
#'   product (ml/l for WOA `o_an`). Rows whose month, position, or depth cannot
#'   be matched to the product get `NA`. Row count and row order are unchanged.
#'
#' @section Required input columns:
#' `date`, `lat`, `lon`; `depth` unless it is `NULL`.
#'
#' @section Produced columns:
#' `DO2`.
#'
#' @section External data required:
#' A gridded dissolved-oxygen climatology, passed as `do2` in long format. The
#' original used the World Ocean Atlas 2018 all-decades statistical-mean oxygen
#' field at 1 degree resolution, twelve monthly files
#' (`woa18_all_o<mm>an01.csv.gz`, from
#' <https://www.ncei.noaa.gov/products/world-ocean-atlas>), row-bound with a
#' `Month` column added and subset to the North Atlantic (8 to 65 degrees
#' latitude, -98 to 36 degrees longitude) as `do2_NAtl.Rds`. The WOA CSVs are
#' wide, one column per depth bin (0-100 m every 5 m, 125-500 m every 25 m,
#' 550-1500 m every 50 m); pivot them long before passing them in, as in the
#' examples. Cell centres sit on the half degree, so latitudes and longitudes
#' are ...5.
#'
#' @section Granularity:
#' Either. The original ran on the high-frequency record (one row per tag
#' sample, roughly 2-minutely), which is why `depth` defaults to `Depth.m.`. The
#' product itself is a monthly 1-degree climatology, so its value is constant
#' across a fish-day at a given depth; the pipeline README accordingly notes "do
#' daily then interpolate" for this step. To work daily, pass `date = "Date"`
#' and either a daily depth column (`DailyMeanDepth`) or `depth = NULL` for the
#' surface.
#'
#' @details Requires geolocation to have been added upstream (the
#'   state-space-model track interpolation step of the pipeline). Latitudes
#'   outside [-90, 90] are treated as missing.
#'
#'   The original binned depth with `parSapply(cl, ..., function(d)
#'   depthbins[which.min(abs(depthbins - d))])` across an eight-core cluster.
#'   The lookup here is vectorised over all axes at once via [gridLookup()], so
#'   no cluster is needed.
#'
#'   The original attached the values with `dplyr::left_join()`. That returns
#'   more rows than it was given if the product contains a duplicated
#'   month/lat/lon/depth tuple. This version looks the values up by index, so
#'   the row count cannot change; where the product does hold duplicates, the
#'   first matching row wins.
#'
#' @section Corrected behaviour:
#' The original binned latitude and longitude with `findInterval()`, which
#' returns the index of the largest grid value at or below the query, then took
#' the grid value there. On the WOA 1-degree grid, whose cell centres are on the
#' half degree, a fish at 42.4 N was therefore assigned the 41.5 N cell rather
#' than the 42.5 N cell one tenth of a degree away: a systematic bias of up to a
#' full cell, always southward and westward. Depth, in the same script, was
#' binned to the *nearest* bin, so the two conventions disagreed. The default
#' now snaps every axis to the nearest node. Set `legacyFloorLatLon = TRUE` to
#' reproduce the original binning.
#'
#' A second consequence of `findInterval()` is that positions below the
#' product's first latitude or longitude returned index 0, and indexing a vector
#' with a zero silently *drops* that element, so the binned column came back
#' shorter than the data frame: an error at best, and misaligned bins at worst.
#' Positions off the edge of the product now return `NA` in both the default and
#' the legacy path, since there is no sensible value to reproduce.
#'
#' @references
#' Garcia HE, Weathers KW, Paver CR, et al. (2019) *World Ocean Atlas 2018,
#' Volume 3: Dissolved Oxygen, Apparent Oxygen Utilization, and Dissolved Oxygen
#' Saturation.* NOAA Atlas NESDIS 83.
#'
#' @examples
#' \dontrun{
#' # wide WOA table (Month, Latitude, Longitude, then one column per depth bin)
#' do2wide <- readRDS("do2_NAtl.Rds")
#' do2long <- tidyr::pivot_longer(do2wide,
#'                                cols = names(do2wide)[4:ncol(do2wide)],
#'                                names_to = "depbin", values_to = "DO2")
#' do2long$depbin <- as.numeric(do2long$depbin)
#'
#' rec   <- addDO2(rec, do2 = do2long)                    # 2-minutely record
#' daily <- addDO2(daily, date = "Date", depth = NULL, do2 = do2long)   # surface
#' }
#'
#' @seealso `Blocklab-work/DO2Append.R` for the original pipeline version;
#'   [gridLookup()] for the shared lookup machinery; [addSSH()] for the same
#'   pattern against a sea-level product; [addBathymetry()] for a two-axis
#'   raster lookup.
#' @export
addDO2 <- function(df,
                   date = "DateTimeUTCmin5",
                   lat = "lat",
                   lon = "lon",
                   depth = "Depth.m.",
                   do2,
                   do2Month = "Month",
                   do2Lat = "Latitude",
                   do2Lon = "Longitude",
                   do2Depth = "depbin",
                   do2Value = "DO2",
                   surfaceDepth = 0,
                   maxGridDist = NULL,
                   outCol = "DO2",
                   legacyFloorLatLon = FALSE) {

  fnName <- "addDO2"
  checkCols(df, c(date = date, latitude = lat, longitude = lon, depth = depth), fnName)
  warnOverwrite(df, outCol, fnName)

  if (missing(do2)) {
    stop(fnName, ": `do2` is required. See the External data section of ?addDO2.")
  }
  if (!is.data.frame(do2)) {
    stop(fnName, ": `do2` must be a long-format data frame with one row per ",
         "month / latitude / longitude / depth-bin combination.")
  }
  checkCols(do2, c(month = do2Month, latitude = do2Lat, longitude = do2Lon,
                   `depth bin` = do2Depth, oxygen = do2Value),
            paste0(fnName, " (`do2`)"))

  y <- as.numeric(df[[lat]])
  x <- as.numeric(df[[lon]])
  y[!is.na(y) & (y > 90 | y < -90)] <- NA_real_   # impossible values, fixed upstream one day

  mth <- monthIndex(df[[date]], fnName)
  dep <- if (is.null(depth)) rep(surfaceDepth, nrow(df)) else as.numeric(df[[depth]])

  # legacy binning clamped to the product edge, so no horizontal tolerance there
  horizTol <- if (legacyFloorLatLon) Inf else if (is.null(maxGridDist)) NA_real_ else maxGridDist
  horizMethod <- if (legacyFloorLatLon) "floor" else "nearest"

  queries <- list(mth, y, x, dep)
  names(queries) <- c(do2Month, do2Lat, do2Lon, do2Depth)

  # month must match exactly; depth clamps, because a dive can go below the
  # product's deepest bin and the original assigned it that bin
  tol <- c(0, horizTol, horizTol, Inf)
  method <- c("nearest", horizMethod, horizMethod, "nearest")
  names(tol) <- names(method) <- names(queries)

  got <- gridLookup(queries = queries, grid = do2, values = do2Value,
                    tol = tol, method = method, fnName = fnName)

  df[[outCol]] <- got[[do2Value]]
  df
}


#' Month number from a date, date-time, or month column
#'
#' @param x Vector: `Date`, `POSIXt`, character parseable by [as.Date()], or
#'   numeric already holding months 1-12.
#' @param fnName Character, name of the calling function, used in the error.
#'
#' @return Integer vector of months, 1-12, `NA` preserved.
#' @keywords internal
monthIndex <- function(x, fnName = "function") {
  if (inherits(x, "POSIXt") || inherits(x, "Date")) return(as.integer(format(x, "%m")))
  if (is.numeric(x)) {
    if (all(is.na(x) | (x >= 1 & x <= 12))) return(as.integer(x))
    stop(fnName, ": numeric `date` column is not a month (values outside 1-12).")
  }
  as.integer(format(as.Date(x), "%m"))
}
