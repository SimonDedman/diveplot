#' Append sea surface height from a gridded altimetry product
#'
#' Standalone extraction of the core machinery of `Blocklab-work/SSHappend.R`.
#' For each row, snaps the animal's date, latitude, and longitude to the nearest
#' cell of a gridded sea-level product and returns the absolute dynamic
#' topography and sea level anomaly there.
#'
#' All the pipeline scaffolding has been stripped, and here that means most of
#' the original script: the `CMEMSdl()` function that wrote one `motuclient`
#' download command per row of the data frame to a CSV for pasting into a
#' terminal, the manual wait, the `CMEMScollate()` function that re-opened each
#' of those single-cell NetCDF files in turn behind a progress bar, the CSV
#' writes, the hard-coded Copernicus username and password, the 1993-2020
#' multi-year versus near-real-time split, and the final `left_join`. What is
#' left is the lookup itself, against a product the caller supplies.
#'
#' @param df Data frame with date and position columns.
#' @param date Character, name of the date column (`Date`, `POSIXct`, or
#'   parseable character). Default `"Date"`.
#' @param lat Character, name of the latitude column, decimal degrees. Default
#'   `"lat"`.
#' @param lon Character, name of the longitude column, decimal degrees, in the
#'   same convention as the product's longitudes. Default `"lon"`.
#' @param ssh The sea-level product, in either of two forms. Array form: a named
#'   list of numeric arrays, one per variable, each with dimensions longitude x
#'   latitude x time, as returned by `ncdf4::ncvar_get()`; a single bare array
#'   is accepted when `vars` names one variable. Table form: a long-format data
#'   frame with longitude, latitude, and date columns plus one column per
#'   variable.
#' @param sshLon,sshLat Numeric vectors of the product's longitude and latitude
#'   node values, ascending. Array form only.
#' @param sshTime Vector of the product's time steps, `Date` or parseable
#'   character, ascending. Array form only.
#' @param sshCols Named character vector giving the longitude, latitude, and
#'   time column names of `ssh`. Table form only. Default
#'   `c(lon = "lon", lat = "lat", time = "Date")`.
#' @param vars Character vector of variable names to look up: array names in the
#'   array form, column names in the table form. Default `c("adt", "sla")`, the
#'   CMEMS DUACS names for absolute dynamic topography and sea level anomaly.
#' @param outCols Character vector the same length as `vars`, names of the
#'   columns to write. Default `c("ssh_adt", "ssh_sla")`, matching the names the
#'   original gave them on the way into `AllDailies`.
#' @param maxDaysDiff Numeric, the furthest in days a row's date may be from a
#'   product time step and still take its value. Default `0`, an exact-day
#'   match, which is right for the daily (P1D) DUACS products the original used
#'   and stops a gap in the series being filled silently from a neighbouring
#'   day. Raise it for a weekly or monthly product.
#' @param maxGridDist Numeric, the furthest in degrees a position may be from
#'   the nearest grid node and still take its value. `NULL` (default) means half
#'   a grid cell, so positions outside the product's extent return `NA` rather
#'   than being pinned to the edge. Pass `Inf` to clamp to the edge instead.
#'
#' @return `df` with one extra column per element of `vars`, named by `outCols`,
#'   numeric, in the units of the product (metres for DUACS `adt` and `sla`).
#'   Rows whose date or position falls outside the product, and rows over land
#'   where the product is masked, get `NA`. Row count and row order are
#'   unchanged.
#'
#' @section Required input columns:
#' `date`, `lat`, `lon`.
#'
#' @section Produced columns:
#' `ssh_adt`, `ssh_sla`.
#'
#' @section External data required:
#' A gridded sea-level product covering the track's dates and positions. The
#' original used two Copernicus Marine (CMEMS) L4 DUACS products at 0.25 degrees
#' and daily resolution, switching between them at the end of the multi-year
#' reanalysis period: `SEALEVEL_GLO_PHY_L4_MY_008_047`
#' (`cmems_obs-sl_glo_phy-ssh_my_allsat-l4-duacs-0.25deg_P1D`) for 1993-01-01 to
#' 2020-12-31, and `SEALEVEL_GLO_PHY_L4_NRT_OBSERVATIONS_008_046`
#' (`dataset-duacs-nrt-global-merged-allsat-phy-l4`) after that. Both carry
#' `adt`, sea surface height above the geoid, and `sla`, sea level anomaly
#' relative to the 1993-2012 mean surface. Download the subset covering the
#' track once as NetCDF, read it with `ncdf4`, and pass the arrays in. Where the
#' two products must be spliced, call `addSSH()` once per product on the
#' relevant rows: the function does no splicing of its own.
#'
#' @section Granularity:
#' Either, but daily summary is the natural fit and is what the original ran on.
#' The products are daily, so every high-frequency row within a fish-day resolves
#' to the same value; running on the 2-minutely record multiplies the work
#' several hundred-fold for no extra information.
#'
#' @details Requires geolocation to have been added upstream (the
#'   state-space-model track interpolation step of the pipeline). Latitudes
#'   outside [-90, 90] are treated as missing.
#'
#'   Longitude convention is the caller's responsibility, as it is in
#'   [addBathymetry()]: some DUACS releases are gridded 0-360 rather than
#'   -180/180. A mismatch would otherwise show up only as a column of `NA`, so
#'   one is warned about.
#'
#'   The original downloaded one NetCDF file per row, each a degenerate
#'   single-cell bounding box (`--longitude-min` equal to `--longitude-max`), so
#'   a 100,000-row daily frame meant 100,000 HTTP requests, and any that failed
#'   became `NA` without comment. It then attached the results with
#'   `dplyr::left_join()` on date and animal, which returns more rows than it was
#'   given against a duplicated key and suffixes every other shared column. This
#'   version reads a local product by index, so the row count cannot change.
#'
#' @references
#' Copernicus Marine Service. Global Ocean Gridded L4 Sea Surface Heights and
#' Derived Variables. <https://marine.copernicus.eu/>
#'
#' @examples
#' \dontrun{
#' nc  <- ncdf4::nc_open("cmems_duacs_NAtl.nc")
#' ssh <- list(adt = ncdf4::ncvar_get(nc, "adt"),
#'             sla = ncdf4::ncvar_get(nc, "sla"))
#' lonv <- ncdf4::ncvar_get(nc, "longitude")
#' latv <- ncdf4::ncvar_get(nc, "latitude")
#' # DUACS time is days since 1950-01-01
#' timev <- as.Date(ncdf4::ncvar_get(nc, "time"), origin = "1950-01-01")
#' ncdf4::nc_close(nc)
#'
#' daily <- addSSH(daily, ssh = ssh, sshLon = lonv, sshLat = latv, sshTime = timev)
#' }
#'
#' @seealso `Blocklab-work/SSHappend.R` for the original pipeline version;
#'   [gridLookup()] for the shared lookup machinery; [addDO2()] for the same
#'   pattern against an oxygen climatology; [addBathymetry()] for a two-axis
#'   raster lookup.
#' @export
addSSH <- function(df,
                   date = "Date",
                   lat = "lat",
                   lon = "lon",
                   ssh,
                   sshLon = NULL,
                   sshLat = NULL,
                   sshTime = NULL,
                   sshCols = c(lon = "lon", lat = "lat", time = "Date"),
                   vars = c("adt", "sla"),
                   outCols = c("ssh_adt", "ssh_sla"),
                   maxDaysDiff = 0,
                   maxGridDist = NULL) {

  fnName <- "addSSH"
  checkCols(df, c(date = date, latitude = lat, longitude = lon), fnName)
  if (length(outCols) != length(vars)) {
    stop(fnName, ": `outCols` (", length(outCols), ") must be the same length as `vars` (",
         length(vars), ").")
  }
  warnOverwrite(df, outCols, fnName)

  if (missing(ssh)) {
    stop(fnName, ": `ssh` is required. See the External data section of ?addSSH.")
  }

  y <- as.numeric(df[[lat]])
  x <- as.numeric(df[[lon]])
  y[!is.na(y) & (y > 90 | y < -90)] <- NA_real_   # impossible values, fixed upstream one day
  when <- as.numeric(asDateSafe(df[[date]], date, fnName))   # days since 1970-01-01

  horizTol <- if (is.null(maxGridDist)) NA_real_ else maxGridDist

  if (is.data.frame(ssh)) {

    axisCols <- c(lon = unname(sshCols[["lon"]]),
                  lat = unname(sshCols[["lat"]]),
                  time = unname(sshCols[["time"]]))
    checkCols(ssh, c(longitude = axisCols[["lon"]], latitude = axisCols[["lat"]],
                     time = axisCols[["time"]]), paste0(fnName, " (`ssh`)"))
    checkCols(ssh, vars, paste0(fnName, " (`ssh`)"))

    product <- as.data.frame(ssh, stringsAsFactors = FALSE)
    product[[axisCols[["time"]]]] <-
      as.numeric(asDateSafe(product[[axisCols[["time"]]]], axisCols[["time"]], fnName))
    axes <- NULL
    gridLon <- sort(unique(as.numeric(product[[axisCols[["lon"]]]])))
    queries <- list(x, y, when)
    names(queries) <- unname(axisCols[c("lon", "lat", "time")])

  } else {

    if (is.null(sshLon) || is.null(sshLat) || is.null(sshTime)) {
      stop(fnName, ": `sshLon`, `sshLat`, and `sshTime` are all required when ",
           "`ssh` is an array. See the External data section of ?addSSH.")
    }
    product <- if (is.list(ssh)) ssh else {
      if (length(vars) != 1L) {
        stop(fnName, ": a bare array can carry only one variable, but `vars` names ",
             length(vars), ". Pass a named list of arrays instead.")
      }
      stats::setNames(list(ssh), vars)
    }
    if (is.null(names(product))) {
      stop(fnName, ": the list passed as `ssh` must be named, one name per variable.")
    }
    axes <- list(lon = as.numeric(sshLon),
                 lat = as.numeric(sshLat),
                 time = as.numeric(asDateSafe(sshTime, "sshTime", fnName)))
    gridLon <- axes$lon
    queries <- list(lon = x, lat = y, time = when)
  }

  if (any(!is.na(x) & x < 0) && length(gridLon) &&
      min(gridLon, na.rm = TRUE) >= 0 && max(gridLon, na.rm = TRUE) > 180) {
    warning(fnName, ": `ssh` looks like a 0-360 longitude grid but `df` has negative ",
            "longitudes; shift one convention to match or every lookup will be NA.",
            call. = FALSE)
  }

  tol <- c(horizTol, horizTol, maxDaysDiff)
  names(tol) <- names(queries)

  got <- gridLookup(queries = queries, grid = product, values = vars,
                    axes = axes, tol = tol, method = "nearest", fnName = fnName)

  for (k in seq_along(vars)) df[[outCols[k]]] <- got[[vars[k]]]
  df
}


#' Coerce a date-ish vector to `Date`, with an informative error
#'
#' @param x Vector: `Date`, `POSIXt`, or character parseable by [as.Date()].
#' @param what Character, what `x` is, used in the error message.
#' @param fnName Character, name of the calling function.
#'
#' @return A `Date` vector.
#' @keywords internal
asDateSafe <- function(x, what = "date", fnName = "function") {
  if (inherits(x, "Date")) return(x)
  if (inherits(x, "POSIXt")) return(as.Date(x, tz = "UTC"))
  out <- try(as.Date(x), silent = TRUE)
  if (inherits(out, "try-error")) {
    stop(fnName, ": could not read `", what, "` as a date. Supply Date, POSIXct, ",
         "or YYYY-MM-DD character.")
  }
  out
}
